#' Match feature pairs against pairwise adduct-mass differences
#' @include coerce_utils.R
#' @keywords internal
match_pairs_to_adduct_diffs <- function(pairs, adduct_diffs) {
  empty_out <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    adduct_dest = character(),
    feature_id_dest = character()
  )
  if (nrow(pairs) == 0L || nrow(adduct_diffs) == 0L) {
    return(empty_out)
  }
  p_dmin <- as.numeric(pairs$delta_min)
  p_dmax <- as.numeric(pairs$delta_max)
  # A pair that could also be a 13C isotopologue is not adduct evidence
  keep_p <- is.finite(p_dmin) &
    is.finite(p_dmax) &
    !(p_dmin <= ISOTOPE_MASS_SHIFT_DALTONS &
      p_dmax >= ISOTOPE_MASS_SHIFT_DALTONS)
  if (!any(keep_p)) {
    return(empty_out)
  }
  p_idx <- which(keep_p)
  p_dmin <- p_dmin[p_idx]
  p_dmax <- p_dmax[p_idx]

  d_dist <- as.numeric(adduct_diffs$Distance)
  d_dist[is.na(adduct_diffs$Group1)] <- NA_real_
  ord_d <- order(d_dist, na.last = NA, method = "radix")
  if (length(ord_d) == 0L) {
    return(empty_out)
  }
  d_dist_s <- d_dist[ord_d]
  d_g1_s <- adduct_diffs$Group1[ord_d]
  d_g2_s <- adduct_diffs$Group2[ord_d]

  lo <- findInterval(p_dmin, d_dist_s, left.open = TRUE) + 1L
  hi <- findInterval(p_dmax, d_dist_s, left.open = FALSE)
  valid <- which(lo <= hi)
  if (length(valid) == 0L) {
    return(empty_out)
  }
  cnt <- hi[valid] - lo[valid] + 1L
  hit_p <- rep.int(p_idx[valid], cnt)
  hit_d <- sequence(cnt, from = lo[valid])
  tidytable::tidytable(
    feature_id = pairs$feature_id[hit_p],
    adduct = d_g1_s[hit_d],
    adduct_dest = d_g2_s[hit_d],
    feature_id_dest = pairs$feature_id_dest[hit_p]
  ) |>
    tidytable::distinct()
}

#' Match feature pairs against a single-mass diffs table (clusters or losses).
#'
#' Implementation note: `join_couples_with_neutral_losses()` is used as a
#' generic delta matcher. The output columns are renamed so that whatever
#' `diff_col` is (`loss` or `cluster`) appears as a column of that name.
#' @keywords internal
match_pairs_to_mass_diffs <- function(pairs, diffs, diff_col) {
  if (nrow(pairs) == 0L || nrow(diffs) == 0L) {
    return(
      tidytable::tidytable(
        feature_id = character(),
        mass = numeric(),
        feature_id_dest = character()
      ) |>
        tidytable::mutate(!!as.name(diff_col) := character())
    )
  }
  diffs_norm <- diffs |>
    tidytable::rename(loss = !!as.name(diff_col))
  out <- join_couples_with_neutral_losses(
    df_couples_diff = pairs,
    neutral_losses = diffs_norm
  )
  if (diff_col != "loss") {
    out <- out |> tidytable::rename(!!as.name(diff_col) := loss)
  }
  out
}

#' Fast per-group median using radix sort and midpoint indexing
#' @noRd
.fast_group_median <- function(vals, groups) {
  n <- length(vals)
  u_g <- unique(groups)
  g_id <- .fast_match(groups, u_g)
  ord <- order(g_id, vals, method = "radix")
  g_sorted <- g_id[ord]
  v_sorted <- vals[ord]
  is_start <- if (n > 1L) c(TRUE, g_sorted[-1L] != g_sorted[-n]) else TRUE
  starts <- which(is_start)
  ends <- c(starts[-1L] - 1L, n)
  med_sorted <- 0.5 *
    (v_sorted[(starts + ends) %/% 2L] + v_sorted[(starts + ends + 1L) %/% 2L])
  med_lut <- numeric(length(u_g))
  med_lut[g_sorted[starts]] <- med_sorted
  list(
    groups = u_g,
    medians = med_lut,
    per_obs = med_lut[g_id]
  )
}

#' Solve M-consistency constraints in adduct edges
#'
#' For each adduct edge, the two endpoints must have the same neutral mass M.
#' This function:
#' 1. Builds a constraint graph where edges connect features that share adduct relationships
#' 2. For each connected component, solves for consistent M assignments
#' 3. Returns only edges where the implied M values are consistent
#' 4. Also returns the inferred M value for each feature in each component
#'
#' @details The consistency check accepts an edge if EITHER the ppm tolerance OR the
#' dalton tolerance is satisfied (whichever is less restrictive at that mass range).
#'
#' @keywords internal
solve_consistent_adduct_assignments <- function(
  adduct_edges,
  features_table,
  tolerance_ppm,
  tolerance_dalton,
  adduct_lookup = NULL,
  preassigned = NULL
) {
  empty_result <- function(edges_tbl) {
    list(
      consistent_edges = edges_tbl[0L, ],
      feature_m_map = tidytable::tidytable(
        feature_id = character(),
        neutral_mass = numeric(),
        component_id = character()
      ),
      component_membership = tidytable::tidytable(
        feature_id = character(),
        component_id = character()
      )
    )
  }

  if (nrow(adduct_edges) == 0L || nrow(features_table) == 0L) {
    return(empty_result(adduct_edges))
  }

  keep_f <- !duplicated(features_table$feature_id)
  f_ids_min <- features_table$feature_id[keep_f]
  f_mzs_min <- as.numeric(features_table$mz[keep_f])
  m_src_idx <- fastmatch::fmatch(adduct_edges$feature_id, f_ids_min)
  m_dest_idx <- fastmatch::fmatch(adduct_edges$feature_id_dest, f_ids_min)
  mz_src_vec <- f_mzs_min[m_src_idx]
  mz_dest_vec <- f_mzs_min[m_dest_idx]
  valid_mz <- !is.na(mz_src_vec) & !is.na(mz_dest_vec)
  edges <- adduct_edges[which(valid_mz), , drop = FALSE]
  edges$mz_src <- mz_src_vec[valid_mz]
  edges$mz_dest <- mz_dest_vec[valid_mz]

  if (nrow(edges) == 0L) {
    return(empty_result(adduct_edges))
  }

  m_src <- calculate_neutral_mass_from_lookup(
    mzs = as.numeric(edges$mz_src),
    adducts = edges$adduct,
    adduct_lookup = adduct_lookup
  )
  m_dest <- calculate_neutral_mass_from_lookup(
    mzs = as.numeric(edges$mz_dest),
    adducts = edges$adduct_dest,
    adduct_lookup = adduct_lookup
  )
  m_diff <- abs(m_src - m_dest)
  ppm_consistent <- m_diff <=
    (tolerance_ppm * 1e-6 * pmax(m_src, m_dest, na.rm = TRUE))
  dalton_consistent <- if (is.null(tolerance_dalton)) {
    FALSE
  } else {
    (m_diff <= tolerance_dalton)
  }
  m_consistent <- !is.na(ppm_consistent | dalton_consistent) &
    (ppm_consistent | dalton_consistent)

  # Keep only consistent edges
  consistent <- edges[
    which(m_consistent),
    c("feature_id", "adduct", "feature_id_dest", "adduct_dest"),
    drop = FALSE
  ]

  # IMPORTANT: Enforce global M-consistency
  # This removes edges that cause conflicts when a feature has multiple edges
  # Example: F2 cannot be both M+Na (M≈100) and M-H2O (M≈200) simultaneously
  consistent <- enforce_global_m_consistency(
    consistent_edges = consistent,
    features_table = features_table,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    adduct_lookup = adduct_lookup,
    preassigned = preassigned
  )

  if (nrow(consistent) == 0L) {
    return(empty_result(consistent))
  }

  # Find connected components using igraph (O(V + E))
  g <- igraph::graph_from_data_frame(
    d = consistent[, c("feature_id", "feature_id_dest"), drop = FALSE],
    directed = FALSE
  )
  comp_info <- igraph::components(g)
  all_nodes <- names(comp_info$membership)
  comp_labels <- paste0("comp_", comp_info$membership)

  # Vectorized neutral mass computation across all consistent edges using fmatch
  src_ids <- as.character(consistent$feature_id)
  dest_ids <- as.character(consistent$feature_id_dest)
  src_mz <- f_mzs_min[fastmatch::fmatch(src_ids, f_ids_min)]
  dest_mz <- f_mzs_min[fastmatch::fmatch(dest_ids, f_ids_min)]

  all_f_ids <- c(src_ids, dest_ids)
  all_m_vals <- c(
    calculate_neutral_mass_from_lookup(
      mzs = src_mz,
      adducts = consistent$adduct,
      adduct_lookup = adduct_lookup
    ),
    calculate_neutral_mass_from_lookup(
      mzs = dest_mz,
      adducts = consistent$adduct_dest,
      adduct_lookup = adduct_lookup
    )
  )
  valid_m <- !is.na(all_m_vals)
  med_res <- .fast_group_median(all_m_vals[valid_m], all_f_ids[valid_m])
  m_values <- tidytable::tidytable(
    feature_id = med_res$groups,
    neutral_mass = med_res$medians
  )

  feature_m_map <- m_values |>
    tidytable::mutate(
      component_id = comp_labels[fastmatch::fmatch(
        as.character(feature_id),
        all_nodes
      )]
    )

  component_membership <- feature_m_map |>
    tidytable::distinct(feature_id, component_id)

  list(
    consistent_edges = consistent,
    feature_m_map = feature_m_map,
    component_membership = component_membership
  )
}

#' Enforce global M-consistency: all edges incident to a feature must agree on M
#'
#' This ensures that when multiple edges share a feature, they all imply the same
#' neutral mass M for that feature (within tolerance). If a feature has conflicting
#' M values from different edges, those conflicting edges are identified and removed,
#' which may split connected components into smaller consistent subcomponents.
#'
#' Algorithm:
#' 1. For each feature, group its edges by the M they imply (within tolerance)
#' 2. Join co-eluting ions that agree on M to groups
#' 3. For each feature, keep the M of the group with the most ions, then with the
#'    most adducts stated by the input, then with the simplest (shortest)
#'    adducts, then with the smallest mass error. The pair `[M+H]+`/`[M+Na]+`
#'    also fits `[2M+H]+`/`[2M+Na]+` of half the mass
#' 4. Remove the other edges and repeat until global consistency is achieved
#'
#' @keywords internal
enforce_global_m_consistency <- function(
  consistent_edges,
  features_table,
  tolerance_ppm,
  tolerance_dalton,
  adduct_lookup = NULL,
  preassigned = NULL
) {
  if (nrow(consistent_edges) == 0L) {
    return(consistent_edges)
  }

  keep_f <- !duplicated(features_table$feature_id)
  f_ids_min <- features_table$feature_id[keep_f]
  f_mzs_min <- as.numeric(features_table$mz[keep_f])
  m_src_idx <- fastmatch::fmatch(consistent_edges$feature_id, f_ids_min)
  m_dest_idx <- fastmatch::fmatch(consistent_edges$feature_id_dest, f_ids_min)
  mz_src_vec <- f_mzs_min[m_src_idx]
  mz_dest_vec <- f_mzs_min[m_dest_idx]
  valid_mz <- !is.na(mz_src_vec) & !is.na(mz_dest_vec)
  edge_with_m <- tidytable::as_tidytable(
    consistent_edges[which(valid_mz), , drop = FALSE]
  )
  edge_with_m$mz_src <- mz_src_vec[valid_mz]
  edge_with_m$mz_dest <- mz_dest_vec[valid_mz]

  edge_with_m$m_src <- calculate_neutral_mass_from_lookup(
    mzs = as.numeric(edge_with_m$mz_src),
    adducts = edge_with_m$adduct,
    adduct_lookup = adduct_lookup
  )
  edge_with_m$m_dest <- calculate_neutral_mass_from_lookup(
    mzs = as.numeric(edge_with_m$mz_dest),
    adducts = edge_with_m$adduct_dest,
    adduct_lookup = adduct_lookup
  )
  valid_m <- !is.na(edge_with_m$m_src) & !is.na(edge_with_m$m_dest)
  edge_with_m <- edge_with_m[which(valid_m), , drop = FALSE]
  if (nrow(edge_with_m) == 0L) {
    return(consistent_edges[0L, , drop = FALSE])
  }

  dalton_tol <- tolerance_dalton %||% 0.0025
  ppm_scale <- if (
    is.null(tolerance_ppm) || is.na(tolerance_ppm) || tolerance_ppm <= 0
  ) {
    0
  } else {
    tolerance_ppm * 1e-6
  }

  # Iteratively filter until global consistency achieved
  prev_n_edges <- nrow(edge_with_m) + 1L
  iteration <- 0L
  max_iterations <- 10L

  while (
    nrow(edge_with_m) > 0L &&
      nrow(edge_with_m) < prev_n_edges &&
      iteration < max_iterations
  ) {
    iteration <- iteration + 1L
    prev_n_edges <- nrow(edge_with_m)

    # One reading of a feature: its edges that agree on M
    n_edges <- nrow(edge_with_m)
    feature_ids <- c(edge_with_m$feature_id, edge_with_m$feature_id_dest)
    adducts <- c(edge_with_m$adduct, edge_with_m$adduct_dest)
    m_values <- c(edge_with_m$m_src, edge_with_m$m_dest)
    f_id <- fastmatch::fmatch(feature_ids, unique(feature_ids))
    ord <- order(f_id, m_values)
    f_s <- f_id[ord]
    m_s <- m_values[ord]
    n_s <- length(ord)
    tol_s <- pmax(dalton_tol, ppm_scale * abs(m_s))
    reading <- integer(n_s)
    reading[ord] <- cumsum(
      c(TRUE, f_s[-1L] != f_s[-n_s] | (m_s[-1L] - m_s[-n_s]) > tol_s[-1L])
    )

    # Edges join the readings of co-eluting ions to groups of the same M
    src <- reading[seq_len(n_edges)]
    dest <- reading[n_edges + seq_len(n_edges)]
    group <- igraph::components(
      igraph::make_undirected_graph(rbind(src, dest), n = max(reading))
    )$membership
    first <- which(!duplicated(reading))
    first <- first[order(reading[first])]
    reading_f <- f_id[first]
    gr_key <- .make_composite_key(
      group,
      reading_f,
      dims = c(max(group), max(reading_f))
    )
    n_ions <- tabulate(group[!duplicated(gr_key)])
    stated <- unique(reading[
      paste(feature_ids, adducts) %in%
        paste(preassigned$feature_id, preassigned$adduct)
    ])
    n_stated <- tabulate(group[stated], nbins = length(n_ions))
    notation <- rowsum.default(nchar(adducts[first]), group)[, 1L]
    edge_err <- abs(edge_with_m$m_src - edge_with_m$m_dest)
    group_err <- rowsum.default(edge_err, group[src])[, 1L] /
      tabulate(group[src])

    ord_r <- order(
      reading_f,
      -n_ions[group],
      -n_stated[group],
      notation[group],
      group_err[group]
    )
    best <- ord_r[!duplicated(reading_f[ord_r])]
    edge_with_m <- edge_with_m[src %in% best & dest %in% best, , drop = FALSE]
  }

  # Return cleaned edges (drop calculation columns, keep original structure)
  edge_with_m |>
    tidytable::select(
      feature_id,
      adduct,
      feature_id_dest,
      adduct_dest
    ) |>
    tidytable::distinct()
}

#' Build the per-feature adduct hypotheses from the edge sets
#'
#' Hypotheses come from four sources, in priority order:
#'   - `pair`: an adduct edge directly named this feature with this adduct
#'   - `cluster`: a cluster edge implies a `+cluster` suffix on the dest node
#'   - `loss`: a neutral-loss edge implies a `-loss` suffix on the precursor
#'   - `preassigned`: an upstream tool assigned this feature this adduct
#'   - `baseline`: every feature is always tested under `[M+H]+` / `[M-H]-`
#'
#' IMPORTANT: This version ensures M-consistency by:
#' 1. First solving for consistent M assignments across adduct edges
#' 2. Only collecting hypotheses that correspond to inferred M values
#' 3. Expanding clusters/losses only on M-consistent base adducts
#'
#' @keywords internal
collect_node_adduct_hypotheses <- function(
  adduct_edges,
  cluster_edges,
  loss_edges,
  evidence_hypotheses,
  preassigned,
  baseline_adducts,
  features_table,
  adduct_lookup = NULL,
  tolerance_ppm = 5,
  tolerance_dalton = 0.0025,
  covariance_edges = NULL,
  consistency_result = NULL
) {
  if (length(baseline_adducts) == 0L || all(is.na(baseline_adducts))) {
    baseline_adducts <- "[M+H]+"
  }
  baseline_adducts <- unique(stats::na.omit(as.character(baseline_adducts)))

  if (is.null(consistency_result)) {
    consistency_result <- solve_consistent_adduct_assignments(
      adduct_edges = adduct_edges,
      features_table = features_table,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton,
      adduct_lookup = adduct_lookup,
      preassigned = preassigned
    )
  }
  consistent_edges <- consistency_result$consistent_edges
  feature_m_map <- consistency_result$feature_m_map
  component_membership <- consistency_result$component_membership

  if (missing(evidence_hypotheses) || is.null(evidence_hypotheses)) {
    evidence_hypotheses <- tidytable::tidytable(
      feature_id = character(),
      adduct = character(),
      source = character(),
      is_preassigned = logical(),
      adduct_support = integer(),
      candidate_adduct_origin = character()
    )
  }

  base_hyps <- .collect_base_node_hypotheses(
    consistent_edges = consistent_edges,
    preassigned = preassigned,
    evidence_hypotheses = evidence_hypotheses,
    baseline_adducts = baseline_adducts,
    feature_m_map = feature_m_map,
    features_table = features_table,
    adduct_lookup = adduct_lookup,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    covariance_edges = covariance_edges
  )

  cluster_hyps <- .collect_modifier_node_hypotheses(
    base_hyps = base_hyps,
    edges = cluster_edges,
    mod_col = "cluster",
    source_label = "cluster"
  )
  loss_hyps <- .collect_modifier_node_hypotheses(
    base_hyps = base_hyps,
    edges = loss_edges,
    mod_col = "loss",
    source_label = "loss"
  )

  all_hyps <- tidytable::bind_rows(base_hyps, cluster_hyps, loss_hyps) |>
    tidytable::mutate(adduct = trimws(adduct)) |>
    tidytable::filter(!is.na(adduct) & nzchar(adduct)) |>
    tidytable::filter(is.na(fastmatch::fmatch(adduct, adducts_forbidden)))

  fea_meta <- features_table |>
    tidytable::distinct(feature_id, mz, rt)
  result <- all_hyps |>
    tidytable::left_join(fea_meta, by = "feature_id") |>
    dedupe_node_hypotheses()

  attr(result, "component_membership") <- component_membership
  attr(result, "feature_m_map") <- feature_m_map
  result
}

#' @noRd
.filter_m_compatible_hyps <- function(
  hyps_dt,
  feature_m_map,
  features_table,
  adduct_lookup,
  tolerance_ppm,
  tolerance_dalton,
  join_mz = TRUE
) {
  if (nrow(hyps_dt) == 0L || nrow(feature_m_map) == 0L) {
    return(
      hyps_dt |>
        tidytable::select(
          feature_id,
          adduct,
          source,
          is_preassigned,
          candidate_adduct_origin
        )
    )
  }
  if (join_mz) {
    hyps_dt <- hyps_dt |>
      tidytable::left_join(
        features_table |> tidytable::distinct(feature_id, mz),
        by = "feature_id"
      )
  }
  hyps_dt |>
    tidytable::left_join(
      feature_m_map |> tidytable::select(feature_id, neutral_mass),
      by = "feature_id"
    ) |>
    tidytable::mutate(
      implied_m = calculate_neutral_mass_from_lookup(
        mzs = as.numeric(mz),
        adducts = adduct,
        adduct_lookup = adduct_lookup
      ),
      compatible = is.na(neutral_mass) |
        abs(implied_m - neutral_mass) <=
          pmax(
            tolerance_ppm * 1e-6 * neutral_mass,
            tolerance_dalton %||% 0
          )
    ) |>
    tidytable::filter(compatible) |>
    tidytable::select(
      feature_id,
      adduct,
      source,
      is_preassigned,
      candidate_adduct_origin
    )
}

#' @noRd
.collect_base_node_hypotheses <- function(
  consistent_edges,
  preassigned,
  evidence_hypotheses,
  baseline_adducts,
  feature_m_map,
  features_table,
  adduct_lookup,
  tolerance_ppm,
  tolerance_dalton,
  covariance_edges
) {
  pair_a <- consistent_edges |>
    tidytable::distinct(feature_id, adduct)
  pair_b <- consistent_edges |>
    tidytable::distinct(feature_id_dest, adduct_dest) |>
    tidytable::rename(feature_id = feature_id_dest, adduct = adduct_dest)
  pair_hyps <- tidytable::bind_rows(pair_a, pair_b) |>
    tidytable::distinct() |>
    tidytable::mutate(
      source = "pair",
      is_preassigned = FALSE,
      candidate_adduct_origin = "supported"
    )

  pre_propagated <- propagate_preassigned_over_adduct_edges(
    adduct_edges = consistent_edges,
    preassigned = preassigned
  )
  pre_hyps <- preassigned |>
    tidytable::distinct(feature_id, adduct) |>
    tidytable::mutate(
      source = "preassigned",
      is_preassigned = TRUE,
      candidate_adduct_origin = "supported"
    ) |>
    .filter_m_compatible_hyps(
      feature_m_map = feature_m_map,
      features_table = features_table,
      adduct_lookup = adduct_lookup,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton
    )
  pre_prop_hyps <- pre_propagated |>
    tidytable::distinct(feature_id, adduct) |>
    tidytable::mutate(
      source = "preassigned_propagated",
      is_preassigned = TRUE,
      candidate_adduct_origin = "supported"
    ) |>
    .filter_m_compatible_hyps(
      feature_m_map = feature_m_map,
      features_table = features_table,
      adduct_lookup = adduct_lookup,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton
    )

  if (!"source" %in% colnames(evidence_hypotheses)) {
    evidence_hypotheses <- evidence_hypotheses |>
      tidytable::mutate(source = "evidence")
  }
  if (!"is_preassigned" %in% colnames(evidence_hypotheses)) {
    evidence_hypotheses <- evidence_hypotheses |>
      tidytable::mutate(is_preassigned = FALSE)
  }
  if (!"adduct_support" %in% colnames(evidence_hypotheses)) {
    evidence_hypotheses <- evidence_hypotheses |>
      tidytable::mutate(adduct_support = 0L)
  }
  if (!"candidate_adduct_origin" %in% colnames(evidence_hypotheses)) {
    evidence_hypotheses <- evidence_hypotheses |>
      tidytable::mutate(candidate_adduct_origin = "supported")
  }

  # Evidence whose edges belong to another mass is weak
  evidence_hyps <- evidence_hypotheses |>
    tidytable::filter(candidate_adduct_origin == "supported") |>
    tidytable::distinct(feature_id, adduct, source, is_preassigned) |>
    tidytable::mutate(
      candidate_adduct_origin = ifelse(
        paste(feature_id, adduct) %in%
          paste(pair_hyps$feature_id, pair_hyps$adduct),
        "supported",
        "supported_weak"
      )
    )
  supported_seed <- tidytable::bind_rows(
    pair_hyps,
    evidence_hyps,
    pre_hyps,
    pre_prop_hyps
  ) |>
    tidytable::distinct()

  unsupported_features <- features_table |>
    tidytable::distinct(feature_id, mz) |>
    tidytable::anti_join(
      supported_seed |> tidytable::distinct(feature_id),
      by = "feature_id"
    )

  baseline_hyps <- unsupported_features |>
    tidytable::cross_join(tidytable::tidytable(adduct = baseline_adducts)) |>
    tidytable::mutate(
      source = "baseline",
      is_preassigned = FALSE,
      candidate_adduct_origin = "baseline"
    ) |>
    .filter_m_compatible_hyps(
      feature_m_map = feature_m_map,
      features_table = features_table,
      adduct_lookup = adduct_lookup,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton,
      join_mz = FALSE
    )

  base_hyps <- tidytable::bind_rows(supported_seed, baseline_hyps) |>
    tidytable::distinct() |>
    harmonize_adducts(adducts_translations = adducts_translations)

  support <- compute_feature_adduct_support(
    consistent_edges,
    covariance_edges = covariance_edges
  )
  base_hyps |>
    tidytable::left_join(support, by = c("feature_id", "adduct")) |>
    tidytable::mutate(
      is_preassigned = tidytable::if_else(
        is.na(is_preassigned),
        FALSE,
        is_preassigned
      ),
      adduct_support = tidytable::if_else(
        is.na(adduct_support),
        0L,
        as.integer(adduct_support)
      ),
      candidate_adduct_origin = tidytable::if_else(
        is.na(candidate_adduct_origin),
        "supported",
        candidate_adduct_origin
      )
    )
}

#' @noRd
.collect_modifier_node_hypotheses <- function(
  base_hyps,
  edges,
  mod_col,
  source_label
) {
  is_loss <- identical(source_label, "loss")
  if (all(c("adduct", "adduct_dest") %in% colnames(edges))) {
    if (is_loss) {
      return(
        tidytable::bind_rows(
          edges |>
            tidytable::transmute(
              feature_id,
              adduct,
              source = "loss",
              is_preassigned = FALSE,
              candidate_adduct_origin = "supported",
              loss_term = loss
            ),
          edges |>
            tidytable::transmute(
              feature_id = feature_id_dest,
              adduct = adduct_dest,
              source = "loss",
              is_preassigned = FALSE,
              candidate_adduct_origin = "supported",
              loss_term = loss
            )
        ) |>
          tidytable::distinct()
      )
    }
    return(
      tidytable::bind_rows(
        edges |>
          tidytable::transmute(
            feature_id,
            adduct,
            source = source_label,
            is_preassigned = FALSE,
            candidate_adduct_origin = "supported"
          ),
        edges |>
          tidytable::transmute(
            feature_id = feature_id_dest,
            adduct = adduct_dest,
            source = source_label,
            is_preassigned = FALSE,
            candidate_adduct_origin = "supported"
          )
      ) |>
        tidytable::distinct()
    )
  }

  # An m/z difference equals the mass of the loss or cluster for one charge only
  support_base <- base_hyps |>
    tidytable::filter(
      candidate_adduct_origin == "supported",
      is_singly_charged(adduct)
    )
  baseline_plain <- base_hyps |>
    tidytable::filter(
      candidate_adduct_origin == "baseline",
      is_plain_monomer_ion(adduct)
    )
  base_sign <- if (is_loss) "-" else "+"

  tidytable::bind_rows(
    tidytable::bind_rows(
      propagate_modifier(
        base_hyps = support_base,
        edges = edges,
        mod_col = mod_col,
        mod_sign = "-",
        direction = "dest_to_src",
        strip_label = is_loss,
        source_label = source_label
      ),
      propagate_modifier(
        base_hyps = support_base,
        edges = edges,
        mod_col = mod_col,
        mod_sign = "+",
        direction = "src_to_dest",
        strip_label = is_loss,
        source_label = source_label
      )
    ) |>
      tidytable::mutate(candidate_adduct_origin = "supported"),
    if (is_loss) {
      propagate_modifier(
        base_hyps = baseline_plain,
        edges = edges,
        mod_col = mod_col,
        mod_sign = base_sign,
        direction = "dest_to_src",
        strip_label = TRUE,
        source_label = source_label
      ) |>
        tidytable::mutate(candidate_adduct_origin = "baseline")
    } else {
      propagate_modifier(
        base_hyps = baseline_plain,
        edges = edges,
        mod_col = mod_col,
        mod_sign = base_sign,
        direction = "src_to_dest"
      ) |>
        tidytable::mutate(candidate_adduct_origin = "baseline")
    }
  )
}


#' Resolve duplicate hypotheses for the same (feature, adduct), keeping the
#' highest-priority source and the maximum support count.
#'
#' Source priority (lower = higher priority):
#'   pair < cluster/loss < preassigned < baseline < multi
#' @keywords internal
dedupe_node_hypotheses <- function(node_hypotheses) {
  n_rows <- nrow(node_hypotheses)
  if (n_rows == 0L) {
    return(node_hypotheses)
  }
  is_pre <- node_hypotheses$is_preassigned
  if (is.null(is_pre)) {
    is_pre <- logical(n_rows)
  } else {
    is_pre <- as.logical(is_pre)
    is_pre[is.na(is_pre)] <- FALSE
  }
  ranks <- c(
    pair = 1L,
    evidence = 1L,
    cluster = 2L,
    loss = 2L,
    preassigned = 3L,
    preassigned_propagated = 3L,
    baseline = 4L,
    multi = 5L
  )
  src_rank <- unname(ranks[as.character(node_hypotheses$source)])
  src_rank[is.na(src_rank)] <- 99L

  add_supp <- as.integer(node_hypotheses$adduct_support)
  add_supp[is.na(add_supp)] <- 0L

  orig <- if ("candidate_adduct_origin" %in% colnames(node_hypotheses)) {
    as.character(node_hypotheses$candidate_adduct_origin)
  } else {
    rep("supported", n_rows)
  }
  orig[is.na(orig)] <- "supported"
  orig_code <- rep(3L, n_rows)
  orig_code[orig == "supported_weak"] <- 2L
  orig_code[orig == "supported"] <- 1L

  f_col <- node_hypotheses$feature_id
  a_col <- node_hypotheses$adduct
  u_f <- unique(f_col)
  u_a <- unique(a_col)
  f_id <- match(f_col, u_f)
  a_id <- match(a_col, u_a)
  n_a <- length(u_a)
  pair_key <- as.double(f_id - 1L) * n_a + a_id

  ord <- order(src_rank, -add_supp, method = "radix")
  pair_key_ord <- pair_key[ord]
  is_dup <- duplicated(pair_key_ord)

  if (any(is_dup)) {
    kept_pos <- which(!is_dup)
    dup_pos <- which(is_dup)
    win_idx <- ord[kept_pos]
    dup_idx <- ord[dup_pos]
    kept_keys <- pair_key_ord[kept_pos]
    kept_pre <- is_pre[win_idx]
    kept_orig <- orig_code[win_idx]

    dup_pre <- dup_idx[is_pre[dup_idx]]
    if (length(dup_pre) > 0L) {
      m_pre <- fastmatch::fmatch(unique(pair_key[dup_pre]), kept_keys)
      kept_pre[m_pre[!is.na(m_pre)]] <- TRUE
    }
    dup_1 <- dup_idx[orig_code[dup_idx] == 1L]
    if (length(dup_1) > 0L) {
      m_1 <- fastmatch::fmatch(unique(pair_key[dup_1]), kept_keys)
      kept_orig[m_1[!is.na(m_1)]] <- 1L
    }
    dup_2 <- dup_idx[orig_code[dup_idx] == 2L]
    if (length(dup_2) > 0L) {
      m_2 <- fastmatch::fmatch(unique(pair_key[dup_2]), kept_keys)
      m_2 <- m_2[!is.na(m_2)]
      kept_orig[m_2] <- pmin.int(kept_orig[m_2], 2L)
    }
    add_supp <- add_supp[win_idx]
  } else {
    win_idx <- ord
    kept_pre <- is_pre[win_idx]
    kept_orig <- orig_code[win_idx]
    add_supp <- add_supp[win_idx]
  }

  cols <- lapply(as.list(node_hypotheses), `[`, win_idx)
  cols$is_preassigned <- kept_pre
  cols$adduct_support <- add_supp
  cols$candidate_adduct_origin <- c(
    "supported",
    "supported_weak",
    "baseline"
  )[kept_orig]
  tidytable::as_tidytable(cols)
}
