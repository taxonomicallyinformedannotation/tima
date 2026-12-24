#' @include annotate_masses_hypothesis.R
#' @include annotate_masses_modifiers.R
NULL

#' Discover additional ion-species hypotheses/edges via typed-universe evidence
#'
#' This closes a key blind spot of pure delta-edge matching: species such as
#' multicharged ions (`[M+2H]2+`) or multimers can be supported by neutral-mass
#' agreement even when no explicit monocharged pair delta is available.
#' @keywords internal
discover_evidence_adduct_signal <- function(
  features_table,
  universe = NULL,
  adducts,
  candidate_adducts = NULL,
  clusters,
  neutral_losses,
  ms_mode,
  tolerance_ppm,
  tolerance_dalton = NULL,
  tolerance_rt,
  exact_masses
) {
  invisible(tolerance_dalton)
  invisible(clusters)
  invisible(neutral_losses)
  empty_hyp <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    source = character(),
    is_preassigned = logical(),
    adduct_support = integer()
  )
  empty_edges <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    feature_id_dest = character(),
    adduct_dest = character()
  )
  if (nrow(features_table) == 0L || length(adducts) == 0L) {
    return(list(hypotheses = empty_hyp, edges = empty_edges))
  }

  if (is.null(candidate_adducts)) {
    candidate_adducts <- adducts
  }
  candidate_adducts <- unique(as.character(candidate_adducts))
  candidate_adducts <- candidate_adducts[
    !is.na(candidate_adducts) & nzchar(candidate_adducts)
  ]
  if (length(candidate_adducts) == 0L) {
    return(list(hypotheses = empty_hyp, edges = empty_edges))
  }

  if (is.null(universe)) {
    universe <- build_adduct_universe(
      adducts_list = list(pos = candidate_adducts, neg = candidate_adducts),
      clusters_list = list(pos = character(), neg = character()),
      neutral_losses_list = character(),
      polarity = ms_mode
    )
  }
  if (nrow(universe) == 0L) {
    return(list(hypotheses = empty_hyp, edges = empty_edges))
  }

  feats_min <- features_table |>
    tidytable::distinct(feature_id, rt, mz, sample)
  hyps <- build_evidence_supported_hypotheses(
    df_fea_min = feats_min,
    universe = universe,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = tolerance_rt,
    ms_mode = ms_mode,
    exact_masses = exact_masses,
    max_hypotheses_per_feature = Inf
  )

  supported <- hyps |>
    tidytable::filter(candidate_adduct_origin == "supported")
  evidence_hyp <- supported |>
    tidytable::transmute(
      feature_id,
      adduct,
      source = "evidence",
      is_preassigned = FALSE,
      candidate_adduct_origin = "supported",
      adduct_support = as.integer(evidence_count)
    ) |>
    tidytable::distinct()

  evidence_edges <- build_evidence_edges(
    supported,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  ) |>
    tidytable::distinct()
  list(hypotheses = evidence_hyp, edges = evidence_edges)
}

#' Keep modifier-bearing evidence hypotheses only when directly pairwise-backed
#'
#' Evidence is useful for recovering multicharged / multimer states that legacy
#' delta matching cannot see directly. In contrast, solvent/salt/loss-bearing
#' states are prone to overexpansion when inferred from evidence alone, so they
#' must also be supported by the direct pairwise mass-difference graph.
#' @keywords internal
filter_modifier_evidence_by_pairwise_support <- function(
  evidence_signal,
  universe,
  adduct_edges,
  cluster_edges,
  loss_edges,
  baseline_adduct,
  features_table,
  tolerance_ppm = 5,
  tolerance_dalton = 0.0025
) {
  if (
    is.null(evidence_signal) ||
      !is.list(evidence_signal) ||
      nrow(evidence_signal$hypotheses) == 0L
  ) {
    return(evidence_signal)
  }
  invisible(universe)

  adduct_requires_pairwise_map <- tidytable::tidytable(
    adduct = unique(evidence_signal$hypotheses$adduct)
  ) |>
    tidytable::mutate(
      evidence_requires_pairwise = vapply(
        X = adduct,
        FUN = evidence_adduct_requires_pairwise_support,
        FUN.VALUE = logical(1L)
      )
    )

  hyps <- evidence_signal$hypotheses |>
    tidytable::left_join(adduct_requires_pairwise_map, by = "adduct") |>
    tidytable::mutate(
      evidence_requires_pairwise = tidytable::coalesce(
        evidence_requires_pairwise,
        FALSE
      )
    )
  if (!any(hyps$evidence_requires_pairwise)) {
    return(evidence_signal)
  }

  pairwise_supported <- collect_node_adduct_hypotheses(
    adduct_edges = adduct_edges,
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    evidence_hypotheses = tidytable::tidytable(
      feature_id = character(),
      adduct = character(),
      source = character(),
      is_preassigned = logical(),
      adduct_support = integer()
    ),
    preassigned = tidytable::tidytable(
      feature_id = character(),
      adduct = character()
    ),
    baseline_adducts = baseline_adduct,
    features_table = features_table,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  ) |>
    tidytable::filter(source %in% c("pair", "cluster", "loss")) |>
    tidytable::distinct(feature_id, adduct)

  state_map <- build_adduct_state_key_map(unique(c(
    hyps$adduct,
    pairwise_supported$adduct
  ))) |>
    tidytable::rename(adduct_state_key = state_key)

  pairwise_keys <- pairwise_supported |>
    tidytable::left_join(state_map, by = "adduct") |>
    tidytable::mutate(
      adduct_state_key = tidytable::coalesce(adduct_state_key, adduct)
    ) |>
    tidytable::distinct(feature_id, adduct_state_key)

  kept_hyps <- hyps |>
    tidytable::left_join(state_map, by = "adduct") |>
    tidytable::mutate(
      adduct_state_key = tidytable::coalesce(adduct_state_key, adduct)
    ) |>
    tidytable::left_join(
      pairwise_keys |>
        tidytable::mutate(pairwise_supported = TRUE),
      by = c("feature_id", "adduct_state_key")
    ) |>
    tidytable::mutate(
      pairwise_supported = tidytable::if_else(
        is.na(pairwise_supported),
        FALSE,
        pairwise_supported
      ),
      keep = !evidence_requires_pairwise | pairwise_supported
    )

  dropped_hyps <- kept_hyps |>
    tidytable::filter(!keep)
  if (nrow(dropped_hyps) > 0L) {
    log_info(
      paste0(
        "Pairwise-support filter removed %d modifier-bearing evidence ",
        "hypothesis row(s) lacking direct adduct/cluster/loss support."
      ),
      nrow(dropped_hyps)
    )
  }

  kept_hyps <- kept_hyps |>
    tidytable::filter(keep) |>
    tidytable::select(
      -evidence_requires_pairwise,
      -adduct_state_key,
      -pairwise_supported,
      -keep
    )

  if (nrow(evidence_signal$edges) == 0L) {
    return(list(hypotheses = kept_hyps, edges = evidence_signal$edges))
  }

  kept_state_keys <- kept_hyps |>
    tidytable::left_join(state_map, by = "adduct") |>
    tidytable::mutate(
      adduct_state_key = tidytable::coalesce(adduct_state_key, adduct)
    ) |>
    tidytable::distinct(feature_id, adduct_state_key)

  kept_edges <- evidence_signal$edges |>
    tidytable::left_join(
      state_map |>
        tidytable::rename(adduct_left_key = adduct_state_key),
      by = "adduct"
    ) |>
    tidytable::left_join(
      state_map |>
        tidytable::rename(
          adduct_dest = adduct,
          adduct_right_key = adduct_state_key
        ),
      by = "adduct_dest"
    ) |>
    tidytable::mutate(
      adduct_left_key = tidytable::coalesce(adduct_left_key, adduct),
      adduct_right_key = tidytable::coalesce(adduct_right_key, adduct_dest)
    ) |>
    tidytable::inner_join(
      kept_state_keys |>
        tidytable::rename(adduct_left_key = adduct_state_key),
      by = c("feature_id", "adduct_left_key")
    ) |>
    tidytable::inner_join(
      kept_state_keys |>
        tidytable::rename(
          feature_id_dest = feature_id,
          adduct_right_key = adduct_state_key
        ),
      by = c("feature_id_dest", "adduct_right_key")
    ) |>
    tidytable::select(feature_id, adduct, feature_id_dest, adduct_dest) |>
    tidytable::distinct()

  list(hypotheses = kept_hyps, edges = kept_edges)
}

#' Detect whether an evidence-derived adduct should require direct pairwise support
#'
#' Carrier-only states such as `[M+H]+`, `[M+Na]+`, `[M+2H]2+`, `[2M+H]+`, or
#' `[M+Fe-H2]+` remain eligible for evidence-only recovery. States containing
#' non-carrier modifiers (e.g. ACN/DMSO/NaCl/H2O losses) are considered
#' modifier-bearing and must also be backed by the pairwise mass-difference graph.
#' @keywords internal
evidence_adduct_requires_pairwise_support <- function(adduct) {
  if (is.null(adduct) || is.na(adduct) || !nzchar(adduct)) {
    return(FALSE)
  }
  adduct_norm <- tryCatch(
    normalize_adduct_string(adduct),
    error = function(.err) {
      invisible(.err)
      as.character(adduct)
    }
  )
  inner <- sub("^\\[(.*)\\][0-9]*[+-]+$", "\\1", adduct_norm, perl = TRUE)
  mods <- sub("^[0-9]*M[0-9]*", "", inner, perl = TRUE)
  if (!nzchar(mods)) {
    return(FALSE)
  }
  parsed <- parse_modification_components(mods)
  if (
    is.null(parsed) || !isTRUE(parsed$valid) || length(parsed$elements) == 0L
  ) {
    return(FALSE)
  }
  elems <- parsed$elements
  carrier_like <- elems %in%
    names(CARRIER_INTRINSIC_CHARGE) |
    grepl("^H[0-9]*$", elems)
  !all(carrier_like)
}

#' Generate multi-adduct hypotheses constrained by node-inferred neutral masses
#'
#' Expands `(feature, adduct)` only for multi adducts whose implied neutral mass
#' is within `tolerance_ppm` of at least one neutral mass already inferred for
#' that same feature from non-multi hypotheses.
#' @keywords internal
generate_multi_hypotheses_from_node_masses <- function(
  node_hypotheses,
  multi_adducts,
  adduct_lookup = NULL,
  tolerance_ppm,
  tolerance_dalton
) {
  empty_out <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    source = character(),
    is_preassigned = logical(),
    adduct_support = integer(),
    mz = numeric(),
    rt = numeric(),
    mass = numeric()
  )
  if (nrow(node_hypotheses) == 0L || nrow(multi_adducts) == 0L) {
    return(empty_out)
  }

  nh_src <- node_hypotheses$source
  nh_mass <- node_hypotheses$mass
  keep_bm <- which(
    (is.na(nh_src) | nh_src != "multi") &
      !is.na(nh_mass) &
      is.finite(nh_mass) &
      nh_mass > 0
  )
  if (length(keep_bm) == 0L) {
    return(empty_out)
  }
  bm_fids <- node_hypotheses$feature_id[keep_bm]
  bm_masses <- nh_mass[keep_bm]
  keep_u_bm <- !duplicated(paste(bm_fids, bm_masses, sep = "\r"))
  bm_fids <- bm_fids[keep_u_bm]
  bm_masses <- bm_masses[keep_u_bm]

  u_ma <- unique(multi_adducts$adduct)
  n_ma <- length(u_ma)

  nh_fids <- node_hypotheses$feature_id
  nh_mz <- node_hypotheses$mz
  nh_rt <- node_hypotheses$rt
  first_f <- !duplicated(nh_fids)
  fm_fids <- nh_fids[first_f]
  fm_mz <- nh_mz[first_f]
  fm_rt <- nh_rt[first_f]

  in_bm <- which(!is.na(fastmatch::fmatch(fm_fids, bm_fids)))
  fm_fids <- fm_fids[in_bm]
  fm_mz <- fm_mz[in_bm]
  fm_rt <- fm_rt[in_bm]
  fm_mz_num <- as.numeric(fm_mz)
  n_fm <- length(fm_fids)

  all_m <- calculate_neutral_mass_from_lookup(
    mzs = rep(fm_mz_num, each = n_ma),
    adducts = rep(u_ma, times = n_fm),
    adduct_lookup = adduct_lookup
  )
  bm_fm_id <- fastmatch::fmatch(bm_fids, fm_fids)
  ord_bm <- order(bm_fm_id, method = "radix")
  bm_fm_id <- bm_fm_id[ord_bm]
  bm_masses <- bm_masses[ord_bm]

  n_bm <- length(bm_fm_id)
  cand_idx <- rep(as.double(bm_fm_id - 1L) * n_ma, each = n_ma) +
    rep.int(seq_len(n_ma), n_bm)
  cand_m <- all_m[cand_idx]
  ref_m <- rep(bm_masses, each = n_ma)

  valid_m <- !is.na(cand_m) & is.finite(cand_m) & cand_m > 0
  diff <- abs(cand_m - ref_m)
  ppm <- diff * 1e6 / ref_m
  ppm_pass <- is.finite(ppm) & ppm <= tolerance_ppm
  dalton_pass <- if (is.null(tolerance_dalton)) {
    FALSE
  } else {
    !is.na(diff) & diff <= tolerance_dalton
  }
  pass <- which(valid_m & (ppm_pass | dalton_pass))
  if (length(pass) == 0L) {
    return(empty_out)
  }
  hit_cand_idx <- sort(unique(cand_idx[pass]))
  hit_fm <- as.integer(floor((hit_cand_idx - 1) / n_ma)) + 1L
  hit_ma <- as.integer((hit_cand_idx - 1) %% n_ma) + 1L

  tidytable::tidytable(
    feature_id = fm_fids[hit_fm],
    adduct = u_ma[hit_ma],
    source = "multi",
    adduct_support = 0L,
    mz = fm_mz[hit_fm],
    rt = fm_rt[hit_fm],
    mass = all_m[hit_cand_idx]
  ) |>
    tidytable::distinct()
}

#' Match candidate (feature, adduct, mass) rows against the library
#' @keywords internal
match_candidates_to_library <- function(
  candidates,
  library_em,
  tolerance_ppm,
  tolerance_dalton
) {
  invisible(c(tolerance_ppm, tolerance_dalton))
  empty_out <- tidytable::tidytable(
    feature_id = character(),
    rt = numeric(),
    mz = numeric(),
    adduct = character(),
    mass = numeric(),
    source = character(),
    is_preassigned = logical(),
    candidate_adduct_origin = character(),
    adduct_support = integer(),
    loss_term = character(),
    structure_exact_mass = numeric(),
    error_mz = numeric()
  )
  if (nrow(candidates) == 0L || nrow(library_em) == 0L) {
    return(empty_out)
  }

  # Ensure all required columns exist (single pass)
  has_ppm <- !is.null(tolerance_ppm) && is.finite(tolerance_ppm)
  has_dalton <- !is.null(tolerance_dalton) && is.finite(tolerance_dalton)
  has_loss_term <- "loss_term" %in% colnames(candidates)
  has_is_preassigned <- "is_preassigned" %in% colnames(candidates)
  has_origin <- "candidate_adduct_origin" %in% colnames(candidates)

  if (!has_is_preassigned) {
    candidates <- candidates |>
      tidytable::mutate(is_preassigned = FALSE)
  }
  if (!has_origin) {
    candidates <- candidates |>
      tidytable::mutate(candidate_adduct_origin = "supported")
  }
  if (!has_loss_term) {
    candidates <- candidates |>
      tidytable::mutate(loss_term = NA_character_)
  }

  cand_t <- tidytable::as_tidytable(candidates)[,
    .(
      src_feature_id = feature_id,
      src_rt = rt,
      src_mz = mz,
      src_adduct = adduct,
      src_mass = mass,
      src_mass_out = mass,
      src_source = source,
      src_is_preassigned = is_preassigned,
      src_origin = candidate_adduct_origin,
      src_support = adduct_support,
      src_loss_term = loss_term
    )
  ]

  em_t <- tidytable::as_tidytable(library_em)[,
    .(value_min, value_max, exact_mass)
  ]

  # Single efficient non-equi join with direct output formatting
  em_t[
    cand_t,
    on = .(value_min <= src_mass, value_max >= src_mass),
    nomatch = NA_real_,
    allow.cartesian = TRUE
  ][
    !is.na(exact_mass),
    .(
      feature_id = src_feature_id,
      rt = src_rt,
      mz = src_mz,
      adduct = src_adduct,
      mass = src_mass_out,
      source = src_source,
      is_preassigned = src_is_preassigned,
      candidate_adduct_origin = src_origin,
      adduct_support = src_support,
      loss_term = src_loss_term,
      structure_exact_mass = exact_mass,
      error_mz = exact_mass - src_mass_out
    )
  ] |>
    tidytable::as_tidytable() |>
    tidytable::mutate(
      .abs_error = abs(as.numeric(error_mz)),
      # Same denominator as the library window (structure exact mass)
      .ppm_error = .abs_error * 1e6 / as.numeric(structure_exact_mass),
      .ppm_ok = if (has_ppm) {
        is.finite(.ppm_error) & .ppm_error <= as.numeric(tolerance_ppm)
      } else {
        !has_dalton
      },
      .dalton_ok = if (has_dalton) {
        is.finite(.abs_error) & .abs_error <= as.numeric(tolerance_dalton)
      } else {
        !has_ppm
      }
    ) |>
    # A match within EITHER tolerance is accepted, i.e. the effective window
    # is max(ppm, Da), the same window used to pre-filter the library in
    # annotate_masses_features.R. With the defaults (10 ppm, 0.0025 Da) the
    # Da floor applies below m/z 250 and the ppm window above it.
    tidytable::filter(.ppm_ok | .dalton_ok) |>
    tidytable::select(-.abs_error, -.ppm_error, -.ppm_ok, -.dalton_ok) |>
    tidytable::distinct()
}

#' Network-consensus pruning of multi-candidate annotations.
#'
#' When a feature has several library hits, drop only those whose adduct has
#' zero adduct-graph support, *provided* at least one supported alternative
#' survives. Ties (both supported, both unsupported) are kept. Drops are
#' logged.
#'
#' Pre-assigned and baseline hypotheses are always kept regardless of support,
#' so a wrong pre-assignment cannot silently block annotation.
#' @keywords internal
prune_candidates_by_network_consensus <- function(
  matched,
  adduct_edges,
  baseline_adduct = NULL
) {
  n_in <- nrow(matched)
  if (n_in == 0L) {
    return(matched)
  }
  if (!"is_preassigned" %in% colnames(matched)) {
    matched$is_preassigned <- rep(FALSE, n_in)
  }
  state_map <- build_adduct_state_key_map(unique(c(
    matched$adduct,
    adduct_edges$adduct,
    adduct_edges$adduct_dest
  )))
  sm_add <- as.character(state_map$adduct)
  sm_key <- as.character(state_map$state_key)
  sm_key[is.na(sm_key)] <- sm_add[is.na(sm_key)]

  supp_raw <- compute_feature_adduct_support(adduct_edges)
  net_support <- integer(n_in)
  if (nrow(supp_raw) > 0L) {
    s_m <- fastmatch::fmatch(supp_raw$adduct, sm_add)
    supp_raw$adduct_state_key <- ifelse(
      is.na(s_m),
      as.character(supp_raw$adduct),
      sm_key[s_m]
    )
    support <- supp_raw |>
      tidytable::summarize(
        net_support = as.integer(max(adduct_support, na.rm = TRUE)),
        .by = c(feature_id, adduct_state_key)
      )
    in_supp_f <- !is.na(fastmatch::fmatch(
      matched$feature_id,
      support$feature_id
    ))
    if (any(in_supp_f)) {
      idx_sf <- which(in_supp_f)
      m_add_sf <- fastmatch::fmatch(matched$adduct[idx_sf], sm_add)
      row_sk_sf <- ifelse(
        is.na(m_add_sf),
        as.character(matched$adduct[idx_sf]),
        sm_key[m_add_sf]
      )
      supp_keys <- paste(
        support$feature_id,
        support$adduct_state_key,
        sep = "\r"
      )
      m_supp <- fastmatch::fmatch(
        paste(matched$feature_id[idx_sf], row_sk_sf, sep = "\r"),
        supp_keys
      )
      valid_s <- !is.na(m_supp)
      net_support[idx_sf[valid_s]] <- as.integer(
        support$net_support[m_supp[valid_s]]
      )
    }
  }

  f_col <- matched$feature_id
  u_f <- unique(f_col)
  n_f <- length(u_f)
  f_id <- match(f_col, u_f)

  # Feature has max_support == 0L iff no row for that feature has net_support > 0L
  feat_has_pos_supp <- logical(n_f)
  feat_has_pos_supp[f_id[net_support > 0L]] <- TRUE
  max_support_zero <- !feat_has_pos_supp[f_id]

  # Feature has >1 distinct adduct iff some row has adduct != first adduct of feature
  add_col <- matched$adduct
  u_a <- unique(add_col)
  a_id <- match(add_col, u_a)
  first_idx <- which(!duplicated(f_id))
  first_a_per_f <- integer(n_f)
  first_a_per_f[f_id[first_idx]] <- a_id[first_idx]
  feat_multi_cand <- logical(n_f)
  feat_multi_cand[f_id[a_id != first_a_per_f[f_id]]] <- TRUE
  multi_candidates <- feat_multi_cand[f_id]

  # Flag features that have at least one non-"multi" library hit
  src_col <- as.character(matched$source)
  feat_has_non_multi <- logical(n_f)
  feat_has_non_multi[f_id[!is.na(src_col) & src_col != "multi"]] <- TRUE
  has_non_multi <- feat_has_non_multi[f_id]

  is_pre <- as.logical(matched$is_preassigned)
  is_pre[is.na(is_pre)] <- FALSE

  baseline_match <- if (is.null(baseline_adduct)) {
    logical(n_in)
  } else {
    !is.na(add_col) & add_col == baseline_adduct
  }
  feat_has_baseline_match <- logical(n_f)
  feat_has_baseline_match[f_id[baseline_match]] <- TRUE
  has_baseline_match <- feat_has_baseline_match[f_id]
  is_non_primary_baseline <- !baseline_match &
    !is.na(src_col) &
    src_col == "baseline" &
    has_baseline_match

  is_safe <- baseline_match |
    is_pre |
    (!is.na(src_col) &
      src_col %in% c("preassigned", "baseline") &
      !is_non_primary_baseline) |
    (net_support > 0L) |
    (max_support_zero &
      !is_non_primary_baseline &
      !(!is.na(src_col) & src_col == "multi" & has_non_multi))

  drop <- !is_safe & multi_candidates

  if (any(drop)) {
    drop_idx <- which(drop)
    n_a <- max(1L, length(u_a))
    pair_code <- as.double(f_id[drop_idx] - 1L) * n_a + a_id[drop_idx]
    n_unique <- sum(!duplicated(pair_code))
    log_info(
      paste0(
        "Network-consensus pruning dropped %d (feature, adduct) ",
        "candidate(s) with zero adduct-graph support when a supported ",
        "alternative existed."
      ),
      n_unique
    )
    keep_idx <- which(!drop)
    return(tidytable::as_tidytable(lapply(as.list(matched), `[`, keep_idx)))
  }

  tidytable::as_tidytable(matched)
}

#' Propagate annotations across M-consistent cliques
#'
#' When a feature in an M-consistent clique receives a library match, propagate
#' that annotation to all other features in the same clique. This ensures that
#' if one feature is confidently annotated to a structure, the same structure is
#' suggested for all linked features with the same neutral mass.
#'
#' @include logs_utils.R
#' @include adduct_universe.R
#' @include adduct_universe_formula.R
#' @include adduct_universe_matching.R
#' @include mass_evidence.R
#' @include harmonize_adducts.R
#' @include parse_adduct.R
#' @include annotate_masses_consistency.R
#' @include annotate_masses_features.R
#' @include mass_evidence_hypothesis.R
#' @param annotations Annotation table with structure_exact_mass, feature_id, etc.
#' @param node_hypotheses Node hypotheses table (should have component_membership
#'   and feature_m_map as attributes)
#'
#' @return Updated annotation table with propagated rows
#'
#' @keywords internal
propagate_annotations_across_m_cliques <- function(
  annotations,
  node_hypotheses,
  tolerance_ppm = 10,
  tolerance_dalton = 0.0025
) {
  if (nrow(annotations) == 0L) {
    return(annotations)
  }

  component_membership <- attr(node_hypotheses, "component_membership")
  feature_m_map <- attr(node_hypotheses, "feature_m_map")

  if (is.null(component_membership) || nrow(component_membership) == 0L) {
    return(annotations)
  }

  # Only components with >= 2 distinct features can propagate across features
  comp_mem_u <- component_membership |>
    tidytable::distinct(feature_id, component_id) |>
    tidytable::filter(!is.na(component_id))
  dup_comps <- unique(comp_mem_u$component_id[duplicated(
    comp_mem_u$component_id
  )])
  if (length(dup_comps) == 0L) {
    return(annotations)
  }
  comp_mem_multi <- comp_mem_u[
    !is.na(fastmatch::fmatch(comp_mem_u$component_id, dup_comps)),
  ]
  multi_features <- unique(comp_mem_multi$feature_id)

  # Pre-filter annotations to multi-feature components with matched structures
  # before selecting or deduplicating (avoids copying 9M rows)
  idx_match <- which(
    !is.na(annotations$structure_exact_mass) &
      !is.na(fastmatch::fmatch(annotations$feature_id, multi_features))
  )
  if (length(idx_match) == 0L) {
    return(annotations)
  }

  cov_audit <- attr(annotations, "coverage_audit")

  matched <- tidytable::tidytable(
    feature_id = annotations$feature_id[idx_match],
    mz = annotations$mz[idx_match],
    rt = annotations$rt[idx_match],
    adduct = annotations$adduct[idx_match],
    mass = annotations$mass[idx_match],
    structure_exact_mass = annotations$structure_exact_mass[idx_match]
  ) |>
    tidytable::distinct()

  matched_with_component <- matched |>
    tidytable::inner_join(
      comp_mem_multi |>
        tidytable::rename(source_component = component_id),
      by = "feature_id"
    )

  source_comps <- unique(matched_with_component$source_component)
  component_features <- comp_mem_multi[
    !is.na(fastmatch::fmatch(comp_mem_multi$component_id, source_comps)),
  ]

  # Create source->target mapping via equijoin on component_id (not cross_join)
  propagation_map <- matched_with_component |>
    tidytable::select(
      source_feature = feature_id,
      source_component,
      adduct
    ) |>
    tidytable::distinct() |>
    tidytable::inner_join(
      component_features |>
        tidytable::rename(
          target_feature = feature_id,
          source_component = component_id
        ),
      by = "source_component"
    ) |>
    tidytable::filter(source_feature != target_feature) |>
    tidytable::select(source_feature, target_feature, source_component, adduct)

  # Get target metadata and M values in single operations
  target_meta <- node_hypotheses |>
    tidytable::distinct(feature_id, mz, rt) |>
    tidytable::rename(
      target_feature = feature_id,
      target_mz = mz,
      target_rt = rt
    )

  target_m_map <- feature_m_map |>
    tidytable::rename(target_feature = feature_id) |>
    tidytable::select(
      target_feature,
      source_component = component_id,
      neutral_mass
    )

  # Get target adduct hypotheses for compatibility check
  target_hyp <- node_hypotheses |>
    tidytable::select(feature_id, adduct, mass) |>
    tidytable::rename(target_feature = feature_id, target_mass = mass)

  # Combine all data in single join operation
  propagation_combined <- propagation_map |>
    tidytable::left_join(
      matched |>
        tidytable::select(
          source_feature = feature_id,
          adduct,
          mz,
          rt,
          mass,
          structure_exact_mass
        ),
      by = c("source_feature", "adduct")
    ) |>
    tidytable::left_join(target_meta, by = "target_feature") |>
    tidytable::left_join(
      target_m_map,
      by = c("target_feature", "source_component")
    ) |>
    tidytable::left_join(
      target_hyp,
      by = c("target_feature", "adduct")
    ) |>
    tidytable::mutate(
      target_mass = .parse_numeric_vector(target_mass),
      mass = .parse_numeric_vector(mass),
      structure_exact_mass = .parse_numeric_vector(structure_exact_mass)
    ) |>
    tidytable::filter(
      !is.na(target_mass) & !is.na(mass) & !is.na(structure_exact_mass)
    )

  if (nrow(propagation_combined) == 0L) {
    return(annotations)
  }

  # Mass compatibility check
  propagation_combined <- propagation_combined |>
    tidytable::mutate(
      mass_diff = abs(target_mass - mass),
      ppm_window = tolerance_ppm * 1e-6 * mass,
      dalton_ok = if (is.null(tolerance_dalton)) {
        FALSE
      } else {
        mass_diff <= tolerance_dalton
      },
      mass_compatible = (mass_diff <= ppm_window) | dalton_ok
    ) |>
    tidytable::filter(mass_compatible) |>
    tidytable::select(
      -mass_diff,
      -ppm_window,
      -dalton_ok,
      -mass_compatible
    )

  if (nrow(propagation_combined) == 0L) {
    return(annotations)
  }

  propagated_annotations <- propagation_combined |>
    tidytable::transmute(
      feature_id = target_feature,
      rt = target_rt,
      mz = target_mz,
      adduct = adduct,
      mass = target_mass,
      structure_exact_mass = structure_exact_mass,
      error_mz = structure_exact_mass - target_mass,
      source = "propagated_clique_supported",
      is_preassigned = FALSE,
      candidate_adduct_origin = "supported",
      adduct_support = 0L
    ) |>
    tidytable::distinct()

  if ("source" %in% colnames(annotations)) {
    existing_prop_idx <- which(
      !is.na(annotations$source) &
        annotations$source == "propagated_clique_supported"
    )
    if (length(existing_prop_idx) > 0L) {
      propagated_annotations <- propagated_annotations |>
        tidytable::anti_join(
          annotations[existing_prop_idx, ],
          by = intersect(
            colnames(propagated_annotations),
            colnames(annotations)
          )
        )
    }
  }
  if (nrow(propagated_annotations) == 0L) {
    return(annotations)
  }

  result <- tidytable::bind_rows(annotations, propagated_annotations)
  if (!is.null(cov_audit)) {
    attr(result, "coverage_audit") <- cov_audit
  }

  result
}
