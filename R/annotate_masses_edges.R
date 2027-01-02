#' @include annotate_masses_ions.R
#' @include annotate_masses_hypothesis.R
#' @include annotate_masses_modifiers.R
#' @include annotate_masses_library.R
NULL

#' Enforce one primary ion species per feature while keeping non-conflicting
#' secondary alternatives.
#' @keywords internal
derive_primary_secondary_annotations <- function(
  annotations,
  baseline_adducts
) {
  n <- nrow(annotations)
  if (n == 0L) {
    return(annotations)
  }
  cov_audit <- attr(annotations, "coverage_audit")
  out <- tidytable::as_tidytable(annotations)

  if (!"source" %in% colnames(out)) {
    data.table::set(out, j = "source", value = rep(NA_character_, n))
  }
  if (!"adduct_support" %in% colnames(out)) {
    data.table::set(out, j = "adduct_support", value = rep(0L, n))
  }
  if (!"error_mz" %in% colnames(out)) {
    data.table::set(out, j = "error_mz", value = rep(NA_real_, n))
  }
  if (!"candidate_adduct_origin" %in% colnames(out)) {
    orig_v <- ifelse(
      (!is.na(out$source) & out$source == "baseline") |
        !is.na(fastmatch::fmatch(out$adduct, baseline_adducts)),
      "baseline",
      "supported"
    )
    data.table::set(out, j = "candidate_adduct_origin", value = orig_v)
  }

  orig_col <- out$candidate_adduct_origin
  ev_tier <- rep("baseline", n)
  ev_tier[!is.na(orig_col) & orig_col == "supported_weak"] <- "supported_weak"
  ev_tier[!is.na(orig_col) & orig_col == "supported"] <- "supported_strong"
  data.table::set(out, j = "evidence_tier", value = ev_tier)

  supp_rank <- rep(3L, n)
  supp_rank[ev_tier == "supported_weak"] <- 2L
  supp_rank[ev_tier == "supported_strong"] <- 1L

  src_ranks <- c(
    pair = 1L,
    evidence = 2L,
    loss = 3L,
    cluster = 4L,
    preassigned = 5L,
    preassigned_propagated = 6L,
    multi = 7L,
    baseline = 8L,
    weak_component = 9L,
    weak_component_loss = 10L,
    weak_component_cluster = 11L
  )
  src_rank <- unname(src_ranks[as.character(out$source)])
  src_rank[is.na(src_rank)] <- 12L

  has_str <- !is.na(out$structure_exact_mass)
  supp_v <- as.integer(out$adduct_support)
  abs_err <- abs(as.numeric(out$error_mz))
  abs_err_inf <- ifelse(is.finite(abs_err), abs_err, Inf)

  u_f <- unique(out$feature_id)
  u_a <- sort(unique(out$adduct), na.last = TRUE)
  f_id <- match(out$feature_id, u_f)
  a_id <- match(out$adduct, u_a)

  same_prev <- if (n > 1L) {
    c(
      FALSE,
      f_id[-1L] == f_id[-n] &
        a_id[-1L] == a_id[-n] &
        has_str[-1L] == has_str[-n] &
        supp_rank[-1L] == supp_rank[-n] &
        (is.na(supp_v[-1L]) == is.na(supp_v[-n]) &
          (is.na(supp_v[-1L]) | supp_v[-1L] == supp_v[-n])) &
        src_rank[-1L] == src_rank[-n] &
        abs_err_inf[-1L] == abs_err_inf[-n]
    )
  } else {
    FALSE
  }
  keep_sub <- which(!same_prev)
  f_s <- f_id[keep_sub]
  a_s <- a_id[keep_sub]
  hs_s <- has_str[keep_sub]
  sr_s <- supp_rank[keep_sub]
  sp_s <- supp_v[keep_sub]
  sp_s[is.na(sp_s)] <- -999999L
  src_s <- src_rank[keep_sub]
  err_s <- abs_err_inf[keep_sub]

  n_a <- length(u_a)
  fa_key <- as.double(f_s - 1L) * n_a + a_s

  if (anyDuplicated(fa_key) > 0L) {
    u_fa <- unique(fa_key)
    fa_id <- fastmatch::fmatch(fa_key, u_fa)
    n_fa <- length(u_fa)
    first_pos <- which(!duplicated(fa_id))
    f_fa <- f_s[first_pos]
    a_fa <- a_s[first_pos]

    any_str_fa <- logical(n_fa)
    any_str_fa[fa_id[hs_s]] <- TRUE

    best_sr_fa <- rep(3L, n_fa)
    best_sr_fa[fa_id[sr_s == 2L]] <- 2L
    best_sr_fa[fa_id[sr_s == 1L]] <- 1L

    max_sp_fa <- sp_s[first_pos]
    best_src_fa <- src_s[first_pos]
    min_err_fa <- err_s[first_pos]

    is_multi_fa <- logical(n_fa)
    is_multi_fa[fa_id[duplicated(fa_id)]] <- TRUE
    m_idx <- which(is_multi_fa[fa_id])
    if (length(m_idx) > 0L) {
      ord_sp <- m_idx[order(-sp_s[m_idx], method = "radix")]
      win_sp <- ord_sp[!duplicated(fa_id[ord_sp])]
      max_sp_fa[fa_id[win_sp]] <- sp_s[win_sp]

      ord_src <- m_idx[order(src_s[m_idx], method = "radix")]
      win_src <- ord_src[!duplicated(fa_id[ord_src])]
      best_src_fa[fa_id[win_src]] <- src_s[win_src]

      ord_err <- m_idx[order(err_s[m_idx], method = "radix")]
      win_err <- ord_err[!duplicated(fa_id[ord_err])]
      min_err_fa[fa_id[win_err]] <- err_s[win_err]
    }
  } else {
    f_fa <- f_s
    a_fa <- a_s
    any_str_fa <- hs_s
    best_sr_fa <- sr_s
    max_sp_fa <- sp_s
    best_src_fa <- src_s
    min_err_fa <- err_s
  }

  # Without evidence, a cation and an isomeric neutral structure tie: the ion
  # with a charge carrier is the usual one
  own_ion_fa <- best_src_fa == src_ranks[["baseline"]] &
    u_a[a_fa] %in% c("[M]+", "[M]-")

  ord_fa <- order(
    f_fa,
    !any_str_fa,
    best_sr_fa,
    -max_sp_fa,
    best_src_fa,
    own_ion_fa,
    min_err_fa,
    a_fa,
    method = "radix"
  )
  win_fa <- ord_fa[!duplicated(f_fa[ord_fa])]
  prim_a_lut <- rep(NA_integer_, length(u_f))
  prim_a_lut[f_fa[win_fa]] <- a_fa[win_fa]
  prim_adduct_vec <- u_a[prim_a_lut[f_id]]

  ann_level <- ifelse(
    !is.na(prim_adduct_vec) &
      !is.na(out$adduct) &
      out$adduct == prim_adduct_vec,
    "primary",
    "secondary"
  )
  data.table::set(out, j = "annotation_level", value = ann_level)
  if (!is.null(cov_audit)) {
    attr(out, "coverage_audit") <- cov_audit
  }
  out
}

#' Weaken adducts that rest on the mass of a neutral molecule alone
#'
#' @description The pairs `[M+H4N]+`/`[M+H]+` and `[M+H]+`/`[M-H3N+H]+` have the
#'   same `m/z` difference, as have `[M+Cl]-`/`[M-H]-` and `[M-H]-`/`[M-HCl-H]-`.
#'   Such a pair cannot tell the two readings apart, so ions without any other
#'   pair become `supported_weak`, unless the input states their adduct.
#'
#' @param annotations Annotations with `annotation_level` and `evidence_tier`
#' @param adduct_edges Edges with the adducts of both ions
#'
#' @return `annotations` with an updated `evidence_tier`
#' @keywords internal
demote_neutral_difference_evidence <- function(annotations, adduct_edges) {
  edges <- adduct_edges |>
    tidytable::filter(!is.na(adduct) & !is.na(adduct_dest))
  if (nrow(annotations) == 0L || nrow(edges) == 0L) {
    return(annotations)
  }
  pairs <- tidytable::distinct(edges, adduct, adduct_dest)
  pairs$neutral <- mapply(
    .differ_by_neutral_molecule,
    pairs$adduct,
    pairs$adduct_dest
  )
  edges <- tidytable::left_join(
    edges,
    pairs,
    by = c("adduct", "adduct_dest")
  )
  states <- build_adduct_state_key_map(c(
    annotations$adduct,
    pairs$adduct,
    pairs$adduct_dest
  ))
  key <- function(feature_id, adduct) {
    paste(feature_id, states$state_key[match(adduct, states$adduct)])
  }
  ions <- c(
    key(edges$feature_id, edges$adduct),
    key(edges$feature_id_dest, edges$adduct_dest)
  )
  neutral <- rep(edges$neutral, 2L)
  weak <- setdiff(ions[neutral], ions[!neutral])

  tier <- annotations$evidence_tier
  tier[
    tier == "supported_strong" &
      !annotations$is_preassigned &
      key(annotations$feature_id, annotations$adduct) %in% weak
  ] <- "supported_weak"
  tidytable::mutate(annotations, evidence_tier = tier)
}

#' Weaken adducts that the co-eluting ions do not settle
#'
#' @description The ions `[M+H2]2+`, `[M+H]+`, and `[M+Na]+` have the same `m/z`
#'   as `[M+H]+`, `[2M+H]+`, and `[2M+Na]+` of half the mass. Unless all ions are
#'   singly charged monomers, or the input states an adduct, such ions and
#'   those they lost a neutral to or form a cluster with become
#'   `supported_weak`. So do ions left without any edge, because the ions that
#'   supported their adduct belong to another mass.
#'
#' @param annotations Annotations with `annotation_level` and `evidence_tier`
#' @param adduct_edges Edges with the adducts of both ions
#' @param modifier_edges Cluster and loss edges
#' @param candidate_edges Adduct edges of all readings of the ions
#' @param features_table Table with `feature_id` and `mz`
#' @inheritParams enforce_global_m_consistency
#'
#' @return `annotations` with an updated `evidence_tier`
#' @keywords internal
demote_uncertain_mass_evidence <- function(
  annotations,
  adduct_edges,
  modifier_edges,
  candidate_edges,
  features_table,
  adduct_lookup,
  tolerance_ppm,
  tolerance_dalton
) {
  if (nrow(annotations) == 0L) {
    return(annotations)
  }
  edges <- adduct_edges |>
    tidytable::filter(!is.na(adduct) & !is.na(adduct_dest))
  linked <- as.character(c(edges$feature_id, edges$feature_id_dest))
  ambiguous <- .ions_of_multiple_masses(
    edges = edges,
    candidate_edges = candidate_edges,
    stated = annotations$feature_id[annotations$is_preassigned],
    features_table = features_table,
    adduct_lookup = adduct_lookup,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  )
  src <- as.character(modifier_edges$feature_id)
  dest <- as.character(modifier_edges$feature_id_dest)
  partners <- c(dest[src %in% ambiguous], src[dest %in% ambiguous])

  feature_id <- as.character(annotations$feature_id)
  weak <- feature_id %in%
    c(ambiguous, setdiff(partners, linked)) |
    !feature_id %in% c(linked, src, dest)
  tier <- annotations$evidence_tier
  tier[
    tier == "supported_strong" & !annotations$is_preassigned & weak
  ] <- "supported_weak"
  tidytable::mutate(annotations, evidence_tier = tier)
}

#' Ions of which all co-eluting ones of the same mass also fit half or twice it
#' @noRd
.ions_of_multiple_masses <- function(
  edges,
  candidate_edges,
  stated,
  features_table,
  adduct_lookup,
  tolerance_ppm,
  tolerance_dalton
) {
  if (nrow(edges) == 0L) {
    return(character())
  }
  ions_of <- function(edges) {
    ions <- data.frame(
      feature_id = as.character(c(edges$feature_id, edges$feature_id_dest)),
      adduct = c(edges$adduct, edges$adduct_dest)
    )
    ions$mass <- calculate_neutral_mass_from_lookup(
      mzs = features_table$mz[match(
        ions$feature_id,
        features_table$feature_id
      )],
      adducts = ions$adduct,
      adduct_lookup = adduct_lookup
    )
    ions
  }

  ions <- ions_of(edges)
  group_of <- igraph::components(igraph::graph_from_data_frame(
    matrix(ions$feature_id, ncol = 2L),
    directed = FALSE
  ))$membership
  group <- unname(group_of[ions$feature_id])
  group_mass <- tapply(ions$mass, group, stats::median)
  group_size <- tabulate(group_of)
  simple <- startsWith(ions$adduct, "[M") & is_singly_charged(ions$adduct)
  possible <- setdiff(group[!simple], group_of[as.character(stated)])

  src <- group_of[as.character(candidate_edges$feature_id)]
  dest <- group_of[as.character(candidate_edges$feature_id_dest)]
  readings <- candidate_edges |>
    tidytable::filter(
      !is.na(adduct) & !is.na(adduct_dest) & src %in% possible & src == dest
    ) |>
    ions_of()
  reading_group <- unname(group_of[readings$feature_id])
  fitting <- lapply(c(0.5, 2), function(multiple) {
    mass <- multiple * group_mass[reading_group]
    fits <- abs(readings$mass - mass) <=
      max(1, multiple) *
        pmax(tolerance_ppm * 1e-6 * mass, tolerance_dalton %||% 0)
    # Both ions of an edge
    fits <- which(rep(rowSums(matrix(fits, ncol = 2L)) == 2, 2L))
    fits <- fits[!duplicated(readings$feature_id[fits])]
    which(
      tabulate(reading_group[fits], nbins = length(group_size)) == group_size
    )
  })
  names(group_of)[group_of %in% unlist(fitting)]
}

#' Whether two ions of the same charge and multimer differ by a whole neutral
#' molecule: one has all atoms of the other and more, which are non-metals with
#' an even sum of valences
#' @noRd
.differ_by_neutral_molecule <- function(adduct, adduct_dest) {
  ions <- lapply(c(adduct, adduct_dest), parse_adduct)
  if (!identical(ions[[1L]][c(1L, 4L, 5L)], ions[[2L]][c(1L, 4L, 5L)])) {
    return(FALSE)
  }
  atoms <- c(
    .adduct_atoms(adduct, "+"),
    -.adduct_atoms(adduct, "-"),
    -.adduct_atoms(adduct_dest, "+"),
    .adduct_atoms(adduct_dest, "-")
  )
  net <- tapply(atoms, names(atoms), sum)
  net <- net[net != 0L]
  odd_valence <- c("H", "N", "P", "F", "Cl", "Br", "I")
  length(net) > 0L &&
    length(unique(sign(net))) == 1L &&
    all(names(net) %in% c("C", "O", "S", odd_valence)) &&
    sum(net[names(net) %in% odd_valence]) %% 2L == 0L
}

#' Recover weak (component-M coherent) hypotheses for unresolved nodes
#' @keywords internal
append_component_weak_hypotheses <- function(
  node_hypotheses,
  features_table,
  neutral_losses_list,
  clusters,
  baseline_adducts,
  adduct_lookup,
  tolerance_ppm,
  tolerance_dalton
) {
  if (nrow(node_hypotheses) == 0L) {
    return(node_hypotheses)
  }
  component_membership <- attr(node_hypotheses, "component_membership")
  feature_m_map <- attr(node_hypotheses, "feature_m_map")
  if (is.null(component_membership) || nrow(component_membership) == 0L) {
    return(node_hypotheses)
  }
  if (is.null(feature_m_map) || nrow(feature_m_map) == 0L) {
    return(node_hypotheses)
  }

  baseline_adducts <- unique(stats::na.omit(as.character(baseline_adducts)))
  if (length(baseline_adducts) == 0L) {
    return(node_hypotheses)
  }

  fm_nm <- feature_m_map$neutral_mass
  valid_fm <- which(!is.na(fm_nm) & is.finite(fm_nm) & fm_nm > 0)
  if (length(valid_fm) == 0L) {
    return(node_hypotheses)
  }
  med_c <- .fast_group_median(
    fm_nm[valid_fm],
    feature_m_map$component_id[valid_fm]
  )

  nh_orig <- tidytable::coalesce(
    node_hypotheses$candidate_adduct_origin,
    "supported"
  )
  supp_fids <- unique(node_hypotheses$feature_id[nh_orig == "supported"])

  cm_fids <- component_membership$feature_id
  keep_unres <- is.na(fastmatch::fmatch(cm_fids, supp_fids))
  if (!any(keep_unres)) {
    return(node_hypotheses)
  }
  idx_unres <- which(keep_unres)
  u_fids <- cm_fids[idx_unres]
  u_cids <- component_membership$component_id[idx_unres]
  u_cmass <- med_c$medians[fastmatch::fmatch(u_cids, med_c$groups)]

  keep_ft <- !duplicated(features_table$feature_id)
  ft_fids <- features_table$feature_id[keep_ft]
  ft_mz <- features_table$mz[keep_ft]
  ft_rt <- features_table$rt[keep_ft]
  m_ft <- fastmatch::fmatch(u_fids, ft_fids)
  u_mz <- as.numeric(ft_mz[m_ft])
  u_rt <- as.numeric(ft_rt[m_ft])

  valid_u <- which(!is.na(u_cmass) & !is.na(u_mz) & is.finite(u_mz))
  if (length(valid_u) == 0L) {
    return(node_hypotheses)
  }
  u_fids <- u_fids[valid_u]
  u_cmass <- as.numeric(u_cmass[valid_u])
  u_mz <- u_mz[valid_u]
  u_rt <- u_rt[valid_u]
  n_u <- length(u_fids)

  base_parts <- sub("M(?![a-z]).*", "M", baseline_adducts, perl = TRUE)
  char_parts <- sub(".*M(?![a-z])", "", baseline_adducts, perl = TRUE)
  tpl_adduct <- baseline_adducts
  tpl_source <- rep.int("weak_component", length(baseline_adducts))

  loss_terms <- unique(gsub(" .*", "", as.character(neutral_losses_list)))
  loss_terms <- loss_terms[!is.na(loss_terms) & nzchar(loss_terms)]
  if (length(loss_terms) > 0L) {
    n_b <- length(baseline_adducts)
    n_l <- length(loss_terms)
    l_ads <- paste0(
      rep(base_parts, each = n_l),
      "-",
      rep(loss_terms, times = n_b),
      rep(char_parts, each = n_l)
    )
    tpl_adduct <- c(tpl_adduct, l_ads)
    tpl_source <- c(tpl_source, rep.int("weak_component_loss", length(l_ads)))
  }

  cluster_terms <- unique(as.character(clusters))
  cluster_terms <- cluster_terms[!is.na(cluster_terms) & nzchar(cluster_terms)]
  if (length(cluster_terms) > 0L) {
    n_b <- length(baseline_adducts)
    n_c <- length(cluster_terms)
    c_ads <- paste0(
      rep(base_parts, each = n_c),
      "+",
      rep(cluster_terms, times = n_b),
      rep(char_parts, each = n_c)
    )
    tpl_adduct <- c(tpl_adduct, c_ads)
    tpl_source <- c(
      tpl_source,
      rep.int("weak_component_cluster", length(c_ads))
    )
  }

  tpl_df <- harmonize_adducts(
    tidytable::tidytable(adduct = tpl_adduct, source = tpl_source),
    adducts_translations = adducts_translations
  )
  keep_tpl <- !duplicated(paste(tpl_df$adduct, tpl_df$source, sep = "\r"))
  tpl_adduct <- tpl_df$adduct[keep_tpl]
  tpl_source <- tpl_df$source[keep_tpl]
  n_tpl <- length(tpl_adduct)

  u_tpl_ads <- unique(tpl_adduct)
  n_uta <- length(u_tpl_ads)
  tol_da <- tolerance_dalton %||% -1
  tpl_groups <- split(seq_len(n_tpl), fastmatch::fmatch(tpl_adduct, u_tpl_ads))
  hit_chunks <- lapply(seq_len(n_uta), function(a_idx) {
    mz_exp <- as.numeric(calculate_mz_from_lookup(
      neutral_mass = u_cmass,
      adducts = rep.int(u_tpl_ads[[a_idx]], n_u),
      adduct_lookup = adduct_lookup
    ))
    mz_diff <- abs(u_mz - mz_exp)
    ppm_diff <- mz_diff * 1e6 / pmax(u_mz, mz_exp)
    ok_u <- which(
      (is.finite(ppm_diff) & ppm_diff <= tolerance_ppm) |
        (!is.na(mz_diff) & mz_diff <= tol_da)
    )
    t_idxs <- tpl_groups[[a_idx]]
    list(
      u = rep.int(ok_u, length(t_idxs)),
      t = rep(t_idxs, each = length(ok_u))
    )
  })
  hit_u <- unlist(lapply(hit_chunks, `[[`, "u"), use.names = FALSE)
  if (length(hit_u) == 0L) {
    return(node_hypotheses)
  }
  hit_t <- unlist(lapply(hit_chunks, `[[`, "t"), use.names = FALSE)

  weak_all <- tidytable::tidytable(
    feature_id = u_fids[hit_u],
    adduct = tpl_adduct[hit_t],
    source = tpl_source[hit_t],
    is_preassigned = FALSE,
    adduct_support = 0L,
    candidate_adduct_origin = "supported_weak",
    mz = u_mz[hit_u],
    rt = u_rt[hit_u],
    mass = u_cmass[hit_u]
  ) |>
    tidytable::distinct()

  out <- tidytable::bind_rows(node_hypotheses, weak_all) |>
    dedupe_node_hypotheses()
  attr(out, "component_membership") <- component_membership
  attr(out, "feature_m_map") <- feature_m_map
  out
}

#' Keep only supported edges that are coherent with a single neutral M
#' @keywords internal
retain_supported_single_m_edges <- function(
  adduct_edges,
  cluster_edges,
  loss_edges,
  annotations,
  tolerance_ppm,
  tolerance_dalton
) {
  invisible(c(tolerance_ppm, tolerance_dalton))
  if (
    nrow(adduct_edges) == 0L &&
      nrow(cluster_edges) == 0L &&
      nrow(loss_edges) == 0L
  ) {
    return(list(
      adduct_edges = adduct_edges[0L, ],
      cluster_edges = cluster_edges[0L, ],
      loss_edges = loss_edges[0L, ],
      annotations = annotations
    ))
  }
  adduct_kept <- .edges_between_annotated_states(
    adduct_edges = adduct_edges,
    annotations = annotations
  ) |>
    enforce_graph_adduct_consistency() |>
    tidytable::distinct(feature_id, adduct, feature_id_dest, adduct_dest)

  assigned_nodes <- tidytable::bind_rows(
    adduct_kept |>
      tidytable::transmute(feature_id, adduct),
    adduct_kept |>
      tidytable::transmute(feature_id = feature_id_dest, adduct = adduct_dest)
  ) |>
    tidytable::distinct()

  if (nrow(adduct_kept) == 0L) {
    modifier_filtered <- filter_modifier_edges_by_assigned_adducts(
      cluster_edges = cluster_edges,
      loss_edges = loss_edges,
      assigned_nodes = assigned_nodes
    )
    return(list(
      adduct_edges = adduct_kept,
      cluster_edges = modifier_filtered$cluster_edges,
      loss_edges = modifier_filtered$loss_edges,
      annotations = annotations
    ))
  }

  undirected <- tidytable::bind_rows(
    adduct_kept |>
      tidytable::transmute(src = feature_id, dest = feature_id_dest),
    adduct_kept |>
      tidytable::transmute(src = feature_id_dest, dest = feature_id)
  ) |>
    tidytable::distinct()

  # Use igraph to compute connected components (faster and vectorized)
  graph_df <- data.frame(
    from = undirected$src,
    to = undirected$dest,
    stringsAsFactors = FALSE
  )
  g <- igraph::graph_from_data_frame(graph_df, directed = FALSE)
  comps <- igraph::components(g, mode = "weak")
  membership <- comps$membership
  names(membership) <- igraph::V(g)$name
  comp_ids <- paste0("M_", as.integer(membership))
  comp_members <- tidytable::as_tidytable(data.frame(
    feature_id = names(membership),
    component_id = comp_ids,
    stringsAsFactors = FALSE
  ))

  # Keep directly matched modifier edges; avoid over-pruning by adduct-component
  # membership and enforce coherence with assigned adduct states below.
  cluster_kept <- cluster_edges |>
    tidytable::distinct()

  loss_kept <- loss_edges |>
    tidytable::distinct()

  # Keep modifier edges aligned with currently assigned primary supported adducts
  # whenever both endpoints have such assignments; otherwise keep the edge.
  modifier_filtered <- filter_modifier_edges_by_assigned_adducts(
    cluster_edges = cluster_kept,
    loss_edges = loss_kept,
    assigned_nodes = assigned_nodes
  )
  cluster_kept <- modifier_filtered$cluster_edges
  loss_kept <- modifier_filtered$loss_edges

  if (nrow(annotations) > 0L) {
    cov_audit <- attr(annotations, "coverage_audit")
    annotations <- tidytable::as_tidytable(annotations)
    u_f <- unique(annotations$feature_id)
    m_comp <- fastmatch::fmatch(u_f, comp_members$feature_id)
    u_comp_id <- comp_members$component_id[m_comp]
    na_comp <- is.na(u_comp_id)
    if (any(na_comp)) {
      u_comp_id[na_comp] <- paste0("M_singleton_", u_f[na_comp])
    }
    f_idx <- match(annotations$feature_id, u_f)
    data.table::set(
      annotations,
      j = "component_id",
      value = u_comp_id[f_idx]
    )
    if (!is.null(cov_audit)) {
      attr(annotations, "coverage_audit") <- cov_audit
    }
  }

  list(
    adduct_edges = adduct_kept,
    cluster_edges = cluster_kept,
    loss_edges = loss_kept,
    annotations = annotations
  )
}

#' Keep only modifier edges coherent with assigned primary supported adducts
#'
#' An edge is kept if:
#' - one or both endpoints lack assigned nodes (insufficient evidence to reject), or
#' - at least one assigned adduct combination supports the modifier relation.
#' An m/z difference equals the mass of the cluster or loss for singly charged
#' ions only, so features assigned to other charges have no such edge.
#' @keywords internal
filter_modifier_edges_by_assigned_adducts <- function(
  cluster_edges,
  loss_edges,
  assigned_nodes
) {
  if (nrow(assigned_nodes) > 0L) {
    keep_an <- !duplicated(paste(
      assigned_nodes$feature_id,
      assigned_nodes$adduct,
      sep = "\r"
    ))
    assigned_nodes <- assigned_nodes[which(keep_an), , drop = FALSE]
  }
  multiply_charged <- !is.na(assigned_nodes$adduct) &
    !is_singly_charged(assigned_nodes$adduct)
  only_multiply_charged <- setdiff(
    assigned_nodes$feature_id[multiply_charged],
    assigned_nodes$feature_id[!multiply_charged]
  )
  assigned_nodes <- assigned_nodes[!multiply_charged, , drop = FALSE]
  drop_multiply_charged <- function(edges) {
    edges[
      !edges$feature_id %in%
        only_multiply_charged &
        !edges$feature_id_dest %in% only_multiply_charged,
      ,
      drop = FALSE
    ]
  }
  cluster_edges <- drop_multiply_charged(cluster_edges)
  loss_edges <- drop_multiply_charged(loss_edges)

  state_map <- build_adduct_state_key_map(unique(c(
    assigned_nodes$adduct,
    cluster_edges$adduct,
    cluster_edges$adduct_dest,
    loss_edges$adduct,
    loss_edges$adduct_dest
  )))
  map_adducts <- state_map$adduct
  map_keys <- state_map$state_key

  filter_state_labeled_edges <- function(edges) {
    if (
      nrow(edges) == 0L ||
        nrow(assigned_nodes) == 0L ||
        !all(c("adduct", "adduct_dest") %in% colnames(edges))
    ) {
      return(edges)
    }

    an_keys <- map_keys[fastmatch::fmatch(assigned_nodes$adduct, map_adducts)]
    valid_an <- which(!is.na(an_keys))
    an_fids <- assigned_nodes$feature_id[valid_an]
    an_keys <- an_keys[valid_an]
    keep_ak <- !duplicated(paste(an_fids, an_keys, sep = "\r"))
    an_fids <- an_fids[keep_ak]
    an_keys <- an_keys[keep_ak]

    if (anyDuplicated(an_fids) == 0L) {
      e_src_key <- map_keys[fastmatch::fmatch(edges$adduct, map_adducts)]
      e_dest_key <- map_keys[fastmatch::fmatch(edges$adduct_dest, map_adducts)]
      src_assigned <- an_keys[fastmatch::fmatch(edges$feature_id, an_fids)]
      dest_assigned <- an_keys[fastmatch::fmatch(
        edges$feature_id_dest,
        an_fids
      )]
      keep <- is.na(src_assigned) |
        is.na(dest_assigned) |
        (!is.na(e_src_key) &
          !is.na(e_dest_key) &
          e_src_key == src_assigned &
          e_dest_key == dest_assigned)
      return(edges[which(keep), , drop = FALSE])
    }

    src_keys <- tidytable::tidytable(
      feature_id = an_fids,
      src_assigned_key = an_keys
    )
    dest_keys <- tidytable::tidytable(
      feature_id_dest = an_fids,
      dest_assigned_key = an_keys
    )

    edges |>
      tidytable::mutate(
        adduct_state_key = map_keys[fastmatch::fmatch(adduct, map_adducts)],
        adduct_dest_state_key = map_keys[fastmatch::fmatch(
          adduct_dest,
          map_adducts
        )]
      ) |>
      tidytable::left_join(src_keys, by = c("feature_id")) |>
      tidytable::left_join(dest_keys, by = c("feature_id_dest")) |>
      tidytable::filter(
        is.na(src_assigned_key) |
          is.na(dest_assigned_key) |
          (adduct_state_key == src_assigned_key &
            adduct_dest_state_key == dest_assigned_key)
      ) |>
      tidytable::select(
        -tidyselect::any_of(c(
          "adduct_state_key",
          "adduct_dest_state_key",
          "src_assigned_key",
          "dest_assigned_key"
        ))
      )
  }

  cluster_labeled <- filter_state_labeled_edges(cluster_edges)
  loss_labeled <- filter_state_labeled_edges(loss_edges)
  if (
    all(c("adduct", "adduct_dest") %in% colnames(cluster_edges)) ||
      all(c("adduct", "adduct_dest") %in% colnames(loss_edges))
  ) {
    return(list(cluster_edges = cluster_labeled, loss_edges = loss_labeled))
  }

  edge_supported_any_combo <- function(
    src_adducts,
    dest_adducts,
    modifier,
    relation
  ) {
    src_adducts <- unique(stats::na.omit(as.character(src_adducts)))
    dest_adducts <- unique(stats::na.omit(as.character(dest_adducts)))
    modifier <- normalize_modifier_formula_term(modifier)

    if (identical(relation, "cluster")) {
      expected_dest <- unique(apply_modifier_to_adducts(
        src_adducts,
        modifier,
        "+"
      ))
      state_map <- build_adduct_state_key_map(unique(c(
        expected_dest,
        dest_adducts
      )))
      key_lookup <- stats::setNames(state_map$state_key, state_map$adduct)
      return(any(
        unname(key_lookup[expected_dest]) %in% unname(key_lookup[dest_adducts])
      ))
    }

    expected_product <- unique(apply_modifier_to_adducts(
      dest_adducts,
      modifier,
      "-"
    ))
    state_map <- build_adduct_state_key_map(unique(c(
      expected_product,
      src_adducts
    )))
    key_lookup <- stats::setNames(state_map$state_key, state_map$adduct)
    any(
      unname(key_lookup[expected_product]) %in%
        unname(key_lookup[src_adducts])
    )
  }

  assigned_by_fid <- if (nrow(assigned_nodes) > 0L) {
    split(assigned_nodes$adduct, assigned_nodes$feature_id)
  } else {
    list()
  }
  an_names <- names(assigned_by_fid)

  filter_edges <- function(edges, relation, modifier_col) {
    if (nrow(edges) == 0L || nrow(assigned_nodes) == 0L) {
      return(edges)
    }

    m_src <- fastmatch::fmatch(edges$feature_id, an_names)
    m_dest <- fastmatch::fmatch(edges$feature_id_dest, an_names)
    mods <- edges[[modifier_col]]
    n_e <- nrow(edges)
    keep_flag <- rep.int(TRUE, n_e)
    chk_idx <- which(!is.na(m_src) & !is.na(m_dest))
    if (length(chk_idx) > 0L) {
      s_list <- assigned_by_fid[m_src[chk_idx]]
      d_list <- assigned_by_fid[m_dest[chk_idx]]
      has_both <- lengths(s_list) > 0L & lengths(d_list) > 0L
      if (any(has_both)) {
        idx_eval <- chk_idx[has_both]
        keep_flag[idx_eval] <- vapply(
          idx_eval,
          function(i) {
            edge_supported_any_combo(
              src_adducts = assigned_by_fid[[m_src[[i]]]],
              dest_adducts = assigned_by_fid[[m_dest[[i]]]],
              modifier = mods[[i]],
              relation = relation
            )
          },
          logical(1L)
        )
      }
    }

    edges[keep_flag, , drop = FALSE]
  }

  cluster_kept <- filter_edges(
    cluster_edges,
    relation = "cluster",
    modifier_col = "cluster"
  )
  loss_kept <- filter_edges(
    loss_edges,
    relation = "loss",
    modifier_col = "loss"
  )

  list(cluster_edges = cluster_kept, loss_edges = loss_kept)
}


#' Discover all edge classes used by annotate_masses
#' @keywords internal
discover_annotate_masses_edge_sets <- function(
  pairs,
  features_table,
  transition_tables,
  adducts,
  evidence_seed_adducts,
  clusters,
  neutral_losses_list,
  ms_mode,
  tolerance_ppm,
  tolerance_rt,
  tolerance_dalton,
  exact_masses,
  correlation_p_threshold = 0.05
) {
  invisible(tolerance_dalton)
  adduct_diffs <- transition_tables$adduct_diffs
  adduct_edges <- match_pairs_to_adduct_diffs(pairs, adduct_diffs)

  cluster_edges <- match_pairs_to_mass_diffs(
    pairs = pairs,
    diffs = transition_tables$cluster_transitions,
    diff_col = "cluster"
  )

  loss_edges <- match_pairs_to_mass_diffs(
    pairs = pairs,
    diffs = transition_tables$loss_transitions,
    diff_col = "loss"
  )

  adduct_edges <- apply_adduct_consistency_filter(df_add = adduct_edges)

  evidence_candidate_adducts <- unique(stats::na.omit(c(
    evidence_seed_adducts,
    adduct_edges$adduct,
    adduct_edges$adduct_dest
  )))

  evidence_signal <- discover_evidence_adduct_signal(
    features_table = features_table,
    adducts = adducts,
    candidate_adducts = evidence_candidate_adducts,
    clusters = clusters,
    neutral_losses = neutral_losses_list,
    ms_mode = ms_mode,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = tolerance_rt,
    exact_masses = exact_masses
  ) |>
    filter_modifier_evidence_by_pairwise_support(
      universe = NULL,
      adduct_edges = adduct_edges,
      cluster_edges = cluster_edges,
      loss_edges = loss_edges,
      baseline_adduct = switch(ms_mode, "pos" = "[M+H]+", "neg" = "[M-H]-"),
      features_table = features_table,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton
    )

  adduct_edges_combined <- tidytable::bind_rows(
    adduct_edges,
    evidence_signal$edges
  ) |>
    tidytable::distinct()
  if (nrow(evidence_signal$edges) > 0L) {
    log_info(
      "Evidence-based discovery added %d adduct edge(s)",
      nrow(evidence_signal$edges)
    )
  }

  # Compute intensity co-variance edges within RT windows
  covariance_edges <- compute_intensity_covariance_edges(
    features_table = features_table,
    tolerance_rt = tolerance_rt,
    correlation_p_threshold = correlation_p_threshold
  )

  # intensity_all is only needed for the covariance step above.
  if ("intensity_all" %in% names(features_table)) {
    features_table$intensity_all <- NULL
  }

  # NOTE: Covariance edges are NOT added to adduct_edges_combined because they lack
  # adduct/adduct_dest columns. They're returned separately and added to output at the final stage.

  list(
    adduct_edges = adduct_edges,
    adduct_edges_combined = adduct_edges_combined,
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    evidence_signal = evidence_signal,
    covariance_edges = covariance_edges
  )
}


#' Score a node-level hypothesis row for modifier-interpretation support
#' @keywords internal
score_modifier_hypothesis_row <- function(
  source,
  candidate_adduct_origin,
  adduct_support
) {
  source <- tidytable::coalesce(as.character(source), "")
  candidate_adduct_origin <- tidytable::coalesce(
    as.character(candidate_adduct_origin),
    "baseline"
  )
  adduct_support <- ifelse(
    is.na(adduct_support),
    0L,
    as.integer(adduct_support)
  )

  origin_weight <- tidytable::case_when(
    candidate_adduct_origin == "supported" ~ 100L,
    candidate_adduct_origin == "supported_weak" ~ 25L,
    TRUE ~ 0L
  )
  source_weight <- tidytable::case_when(
    source %in% c("pair", "evidence") ~ 40L,
    source %in% c("preassigned", "preassigned_propagated") ~ 35L,
    source %in% c("cluster", "loss") ~ 25L,
    source %in% c("weak_component_cluster", "weak_component_loss") ~ 10L,
    source == "weak_component" ~ 5L,
    source == "baseline" ~ 0L,
    TRUE ~ 0L
  )

  as.integer(origin_weight + source_weight + pmax(adduct_support, 0L))
}

#' Score how well node hypotheses support one modifier interpretation
#' @keywords internal
score_modifier_relation_from_hypotheses <- function(
  src_hypotheses,
  dest_hypotheses,
  modifier,
  relation
) {
  if (nrow(src_hypotheses) == 0L || nrow(dest_hypotheses) == 0L) {
    return(0L)
  }
  modifier <- normalize_modifier_formula_term(modifier)

  if (identical(relation, "cluster")) {
    keep_dest <- vapply(
      dest_hypotheses$adduct,
      adduct_has_explicit_cluster,
      logical(1L),
      cluster_formula = modifier,
      USE.NAMES = FALSE
    )
    dest_hypotheses <- dest_hypotheses[which(keep_dest), , drop = FALSE]
    if (nrow(dest_hypotheses) == 0L) {
      return(0L)
    }
    expected <- apply_modifier_to_adducts(src_hypotheses$adduct, modifier, "+")
    state_map <- build_adduct_state_key_map(unique(c(
      expected,
      dest_hypotheses$adduct
    )))
    key_lookup <- stats::setNames(state_map$state_key, state_map$adduct)

    src_keys <- unname(key_lookup[expected])
    dest_keys <- unname(key_lookup[dest_hypotheses$adduct])
  } else {
    keep_src <- vapply(
      src_hypotheses$adduct,
      adduct_has_explicit_loss,
      logical(1L),
      loss_formula = modifier,
      USE.NAMES = FALSE
    )
    src_hypotheses <- src_hypotheses[which(keep_src), , drop = FALSE]
    if (nrow(src_hypotheses) == 0L) {
      return(0L)
    }
    expected <- apply_modifier_to_adducts(dest_hypotheses$adduct, modifier, "-")
    state_map <- build_adduct_state_key_map(unique(c(
      expected,
      src_hypotheses$adduct
    )))
    key_lookup <- stats::setNames(state_map$state_key, state_map$adduct)

    src_keys <- unname(key_lookup[src_hypotheses$adduct])
    dest_keys <- unname(key_lookup[expected])
  }

  valid_s <- which(!is.na(src_keys))
  valid_d <- which(!is.na(dest_keys))
  sk_s <- src_keys[valid_s]
  sk_d <- dest_keys[valid_d]
  common_keys <- intersect(sk_s, sk_d)
  if (length(common_keys) == 0L) {
    return(0L)
  }
  w_s <- src_hypotheses$.row_weight[valid_s]
  w_d <- dest_hypotheses$.row_weight[valid_d]
  ord_s <- order(-w_s)
  sk_s_u <- sk_s[ord_s]
  keep_s <- !duplicated(sk_s_u)
  max_w_s <- w_s[ord_s[keep_s]][fastmatch::fmatch(common_keys, sk_s_u[keep_s])]

  ord_d <- order(-w_d)
  sk_d_u <- sk_d[ord_d]
  keep_d <- !duplicated(sk_d_u)
  max_w_d <- w_d[ord_d[keep_d]][fastmatch::fmatch(common_keys, sk_d_u[keep_d])]

  as.integer(sum(as.integer(max_w_s) + as.integer(max_w_d)))
}

#' Resolve competing cluster/loss interpretations using node hypotheses
#'
#' For pairs that match both a cluster and a neutral-loss explanation with the
#' same underlying modifier formula, score both interpretations directly from the
#' current node hypotheses. Neighboring same-modifier edges are used only as a
#' fallback tie-breaker when hypothesis scores are equal or absent.
#' @keywords internal
resolve_competing_cluster_loss_edges_by_hypotheses <- function(
  cluster_edges,
  loss_edges,
  node_hypotheses,
  ms_mode
) {
  if (
    nrow(cluster_edges) == 0L ||
      nrow(loss_edges) == 0L ||
      nrow(node_hypotheses) == 0L
  ) {
    return(list(
      cluster_edges = cluster_edges,
      loss_edges = loss_edges,
      n_cluster_dropped = 0L,
      n_loss_dropped = 0L
    ))
  }

  if (
    all(c("adduct", "adduct_dest") %in% colnames(cluster_edges)) &&
      all(c("adduct", "adduct_dest") %in% colnames(loss_edges))
  ) {
    return(.resolve_modifier_edges_direct(
      cluster_edges = cluster_edges,
      loss_edges = loss_edges,
      node_hypotheses = node_hypotheses
    ))
  }

  .resolve_modifier_edges_by_pair_hypotheses(
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    node_hypotheses = node_hypotheses,
    ms_mode = ms_mode
  )
}

#' @noRd
.resolve_modifier_edges_direct <- function(
  cluster_edges,
  loss_edges,
  node_hypotheses
) {
  nh_orig <- tidytable::coalesce(
    node_hypotheses$candidate_adduct_origin,
    "baseline"
  )
  nh_src <- tidytable::coalesce(node_hypotheses$source, "baseline")
  nh_sup <- ifelse(
    is.na(node_hypotheses$adduct_support),
    0L,
    as.integer(node_hypotheses$adduct_support)
  )
  nh_rw <- score_modifier_hypothesis_row(
    source = nh_src,
    candidate_adduct_origin = nh_orig,
    adduct_support = nh_sup
  )
  u_f <- unique(c(
    node_hypotheses$feature_id,
    cluster_edges$feature_id,
    cluster_edges$feature_id_dest,
    loss_edges$feature_id,
    loss_edges$feature_id_dest
  ))
  u_a <- unique(c(
    node_hypotheses$adduct,
    cluster_edges$adduct,
    cluster_edges$adduct_dest,
    loss_edges$adduct,
    loss_edges$adduct_dest
  ))
  n_a <- length(u_a)
  dims_fa <- c(length(u_f), max(1L, n_a))
  nh_key <- .make_composite_key(
    fastmatch::fmatch(node_hypotheses$feature_id, u_f),
    fastmatch::fmatch(node_hypotheses$adduct, u_a),
    dims = dims_fa
  )
  ord_nh <- order(-nh_rw, na.last = TRUE, method = "radix")
  nh_key_ord <- nh_key[ord_nh]
  keep_nh <- !duplicated(nh_key_ord)
  u_nh_key <- nh_key_ord[keep_nh]
  u_nh_rw <- nh_rw[ord_nh[keep_nh]]

  score_edge_vec <- function(f_src_id, f_dest_id, a_src_id, a_dest_id) {
    s_sc <- u_nh_rw[fastmatch::fmatch(
      .make_composite_key(f_src_id, a_src_id, dims = dims_fa),
      u_nh_key
    )]
    d_sc <- u_nh_rw[fastmatch::fmatch(
      .make_composite_key(f_dest_id, a_dest_id, dims = dims_fa),
      u_nh_key
    )]
    s_sc[is.na(s_sc)] <- 0L
    d_sc[is.na(d_sc)] <- 0L
    as.integer(s_sc + d_sc)
  }

  c_fs <- fastmatch::fmatch(cluster_edges$feature_id, u_f)
  c_fd <- fastmatch::fmatch(cluster_edges$feature_id_dest, u_f)
  c_edge_score <- score_edge_vec(
    c_fs,
    c_fd,
    fastmatch::fmatch(cluster_edges$adduct, u_a),
    fastmatch::fmatch(cluster_edges$adduct_dest, u_a)
  )

  l_fs <- fastmatch::fmatch(loss_edges$feature_id, u_f)
  l_fd <- fastmatch::fmatch(loss_edges$feature_id_dest, u_f)
  l_edge_score <- score_edge_vec(
    l_fs,
    l_fd,
    fastmatch::fmatch(loss_edges$adduct, u_a),
    fastmatch::fmatch(loss_edges$adduct_dest, u_a)
  )

  c_mod_key <- normalize_modifier_formula_terms(cluster_edges$cluster)
  l_mod_key <- normalize_modifier_formula_terms(loss_edges$loss)
  u_m <- unique(c(c_mod_key, l_mod_key))
  dims_ffm <- c(length(u_f), length(u_f), max(1L, length(u_m)))
  c_key <- .make_composite_key(
    c_fs,
    c_fd,
    fastmatch::fmatch(c_mod_key, u_m),
    dims = dims_ffm
  )
  l_key <- .make_composite_key(
    l_fs,
    l_fd,
    fastmatch::fmatch(l_mod_key, u_m),
    dims = dims_ffm
  )

  # Sort by descending edge score before deduplicating so row order cannot
  # change which score represents a competing (src, dest, modifier) triple.
  ord_c <- order(-c_edge_score, na.last = TRUE, method = "radix")
  c_key_ord <- c_key[ord_c]
  first_c <- !duplicated(c_key_ord)
  u_c_key <- c_key_ord[first_c]
  u_c_sc <- c_edge_score[ord_c[first_c]]

  ord_l <- order(-l_edge_score, na.last = TRUE, method = "radix")
  l_key_ord <- l_key[ord_l]
  first_l <- !duplicated(l_key_ord)
  u_l_key <- l_key_ord[first_l]
  u_l_sc <- l_edge_score[ord_l[first_l]]

  m_cl <- fastmatch::fmatch(u_c_key, u_l_key)
  l_sc_for_c <- ifelse(is.na(m_cl), 0L, u_l_sc[m_cl])
  u_keep_c <- u_c_sc >= l_sc_for_c
  u_keep_l <- l_sc_for_c >= u_c_sc

  keep_c_rows <- u_keep_c[fastmatch::fmatch(c_key, u_c_key)]
  keep_c_rows[is.na(keep_c_rows)] <- TRUE
  keep_l_rows <- u_keep_l[fastmatch::fmatch(l_key, u_c_key)]
  keep_l_rows[is.na(keep_l_rows)] <- TRUE

  cluster_edges_kept <- cluster_edges[which(keep_c_rows), , drop = FALSE]
  loss_edges_kept <- loss_edges[which(keep_l_rows), , drop = FALSE]

  list(
    cluster_edges = cluster_edges_kept,
    loss_edges = loss_edges_kept,
    n_cluster_dropped = nrow(cluster_edges) - nrow(cluster_edges_kept),
    n_loss_dropped = nrow(loss_edges) - nrow(loss_edges_kept)
  )
}

#' @noRd
.count_modifier_neighbor_edges <- function(cmp_df, m_q, s_q, d_q) {
  ms_k <- paste(cmp_df$.modifier_key, cmp_df$feature_id, sep = "\r")
  md_k <- paste(cmp_df$.modifier_key, cmp_df$feature_id_dest, sep = "\r")
  msd_k <- paste(ms_k, cmp_df$feature_id_dest, sep = "\r")
  u_ms <- unique(ms_k)
  u_md <- unique(md_k)
  u_msd <- unique(msd_k)
  c_ms <- tabulate(fastmatch::fmatch(ms_k, u_ms), nbins = length(u_ms))
  c_md <- tabulate(fastmatch::fmatch(md_k, u_md), nbins = length(u_md))
  c_msd <- tabulate(fastmatch::fmatch(msd_k, u_msd), nbins = length(u_msd))
  q_ms <- paste(m_q, s_q, sep = "\r")
  q_md <- paste(m_q, d_q, sep = "\r")
  q_msd <- paste(q_ms, d_q, sep = "\r")
  n_ms <- c_ms[fastmatch::fmatch(q_ms, u_ms)]
  n_md <- c_md[fastmatch::fmatch(q_md, u_md)]
  n_msd <- c_msd[fastmatch::fmatch(q_msd, u_msd)]
  n_ms[is.na(n_ms)] <- 0L
  n_md[is.na(n_md)] <- 0L
  n_msd[is.na(n_msd)] <- 0L
  n_ms + n_md - 2L * n_msd
}

#' @noRd
.resolve_modifier_edges_by_pair_hypotheses <- function(
  cluster_edges,
  loss_edges,
  node_hypotheses,
  ms_mode
) {
  hyp_min <- node_hypotheses |>
    tidytable::mutate(
      candidate_adduct_origin = tidytable::coalesce(
        candidate_adduct_origin,
        "baseline"
      ),
      source = tidytable::coalesce(source, "baseline"),
      adduct_support = tidytable::if_else(
        is.na(adduct_support),
        0L,
        as.integer(adduct_support)
      )
    ) |>
    tidytable::distinct(
      feature_id,
      adduct,
      source,
      candidate_adduct_origin,
      adduct_support
    )

  cluster_cmp <- cluster_edges |>
    tidytable::mutate(
      .modifier_key = normalize_modifier_formula_terms(cluster)
    )
  loss_cmp <- loss_edges |>
    tidytable::mutate(
      .modifier_key = normalize_modifier_formula_terms(loss)
    )

  ambiguous_pairs <- cluster_cmp |>
    tidytable::select(feature_id, feature_id_dest, .modifier_key) |>
    tidytable::distinct() |>
    tidytable::inner_join(
      loss_cmp |>
        tidytable::select(feature_id, feature_id_dest, .modifier_key) |>
        tidytable::distinct(),
      by = c("feature_id", "feature_id_dest", ".modifier_key")
    )

  if (nrow(ambiguous_pairs) == 0L) {
    return(list(
      cluster_edges = cluster_edges,
      loss_edges = loss_edges,
      n_cluster_dropped = 0L,
      n_loss_dropped = 0L
    ))
  }

  ambig_feats <- unique(c(
    ambiguous_pairs$feature_id,
    ambiguous_pairs$feature_id_dest
  ))
  hyp_sub <- hyp_min[
    which(!is.na(fastmatch::fmatch(hyp_min$feature_id, ambig_feats))),
    ,
    drop = FALSE
  ]
  hyp_sub$.row_weight <- score_modifier_hypothesis_row(
    source = hyp_sub$source,
    candidate_adduct_origin = hyp_sub$candidate_adduct_origin,
    adduct_support = hyp_sub$adduct_support
  )
  amb_src <- ambiguous_pairs$feature_id
  amb_dest <- ambiguous_pairs$feature_id_dest
  amb_mod <- ambiguous_pairs$.modifier_key
  u_mods <- unique(amb_mod)
  u_adds <- unique(hyp_sub$adduct)
  n_ambig <- nrow(ambiguous_pairs)

  # Precompute explicit modifier flags and canonical state keys once per
  # unique (adduct, modifier) pair instead of re-parsing per ambiguous edge.
  u_am_a <- rep(u_adds, times = length(u_mods))
  u_am_m <- rep(u_mods, each = length(u_adds))
  am_dims <- c(max(1L, length(u_adds)), max(1L, length(u_mods)))
  has_c_lut <- vapply(
    seq_along(u_am_a),
    function(k) adduct_has_explicit_cluster(u_am_a[[k]], u_am_m[[k]]),
    logical(1L)
  )
  has_l_lut <- vapply(
    seq_along(u_am_a),
    function(k) adduct_has_explicit_loss(u_am_a[[k]], u_am_m[[k]]),
    logical(1L)
  )
  exp_c_lut <- apply_modifier_to_adducts(u_am_a, u_am_m, "+")
  exp_l_lut <- apply_modifier_to_adducts(u_am_a, u_am_m, "-")
  all_sk_map <- build_adduct_state_key_map(unique(c(
    u_adds,
    exp_c_lut,
    exp_l_lut
  )))
  sk_for_add <- all_sk_map$state_key[fastmatch::fmatch(
    u_adds,
    all_sk_map$adduct
  )]
  sk_exp_c <- all_sk_map$state_key[fastmatch::fmatch(
    exp_c_lut,
    all_sk_map$adduct
  )]
  sk_exp_l <- all_sk_map$state_key[fastmatch::fmatch(
    exp_l_lut,
    all_sk_map$adduct
  )]

  hyp_sub$.add_id <- fastmatch::fmatch(hyp_sub$adduct, u_adds)
  hyp_by_feature <- split(hyp_sub, hyp_sub$feature_id)
  hyp_f_names <- names(hyp_by_feature)
  hyp_by_feature[[length(hyp_f_names) + 1L]] <- hyp_sub[0L, ]
  empty_pos <- length(hyp_by_feature)
  src_pos <- fastmatch::fmatch(amb_src, hyp_f_names, nomatch = empty_pos)
  dest_pos <- fastmatch::fmatch(amb_dest, hyp_f_names, nomatch = empty_pos)
  mod_pos <- fastmatch::fmatch(amb_mod, u_mods)

  max_w_by_key <- function(keys, weights) {
    ord <- order(-weights, na.last = TRUE, method = "radix")
    k_o <- keys[ord]
    keep <- !duplicated(k_o)
    list(keys = k_o[keep], w = as.integer(weights[ord[keep]]))
  }

  score_pair_fast <- function(i, rel) {
    sh <- hyp_by_feature[[src_pos[[i]]]]
    dh <- hyp_by_feature[[dest_pos[[i]]]]
    if (nrow(sh) == 0L || nrow(dh) == 0L) {
      return(0L)
    }
    mi <- mod_pos[[i]]
    s_lut <- (mi - 1L) * am_dims[[1L]] + sh$.add_id
    d_lut <- (mi - 1L) * am_dims[[1L]] + dh$.add_id
    if (identical(rel, "cluster")) {
      keep_d <- which(has_c_lut[d_lut])
      if (length(keep_d) == 0L) {
        return(0L)
      }
      ms <- max_w_by_key(sk_exp_c[s_lut], sh$.row_weight)
      md <- max_w_by_key(
        sk_for_add[dh$.add_id[keep_d]],
        dh$.row_weight[keep_d]
      )
    } else {
      keep_s <- which(has_l_lut[s_lut])
      if (length(keep_s) == 0L) {
        return(0L)
      }
      ms <- max_w_by_key(
        sk_for_add[sh$.add_id[keep_s]],
        sh$.row_weight[keep_s]
      )
      md <- max_w_by_key(sk_exp_l[d_lut], dh$.row_weight)
    }
    m_common <- fastmatch::fmatch(ms$keys, md$keys)
    hit <- which(!is.na(m_common))
    if (length(hit) == 0L) {
      return(0L)
    }
    as.integer(sum(ms$w[hit] + md$w[m_common[hit]]))
  }

  c_scores <- vapply(seq_len(n_ambig), score_pair_fast, integer(1L), "cluster")
  l_scores <- vapply(seq_len(n_ambig), score_pair_fast, integer(1L), "loss")
  keep_c_vec <- c_scores >= l_scores
  keep_l_vec <- l_scores >= c_scores

  tie_idx <- which(c_scores == l_scores)
  if (length(tie_idx) > 0L) {
    c_nbr <- .count_modifier_neighbor_edges(
      cluster_cmp,
      amb_mod[tie_idx],
      amb_src[tie_idx],
      amb_dest[tie_idx]
    )
    l_nbr <- .count_modifier_neighbor_edges(
      loss_cmp,
      amb_mod[tie_idx],
      amb_src[tie_idx],
      amb_dest[tie_idx]
    )
    keep_c_vec[tie_idx] <- c_nbr >= l_nbr
    keep_l_vec[tie_idx] <- l_nbr >= c_nbr
  }

  decisions <- tidytable::tidytable(
    feature_id = amb_src,
    feature_id_dest = amb_dest,
    .modifier_key = amb_mod,
    cluster_score = c_scores,
    loss_score = l_scores,
    keep_cluster = keep_c_vec,
    keep_loss = keep_l_vec
  )

  log_info(
    paste0(
      "Modifier ambiguity resolution: %d pair(s)%s; ",
      "cluster=%d, loss=%d, unresolved=%d"
    ),
    nrow(ambiguous_pairs),
    if (identical(ms_mode, "pos")) " in positive mode" else "",
    sum(decisions$keep_cluster & !decisions$keep_loss, na.rm = TRUE),
    sum(!decisions$keep_cluster & decisions$keep_loss, na.rm = TRUE),
    sum(decisions$keep_cluster & decisions$keep_loss, na.rm = TRUE)
  )

  cluster_edges_kept <- cluster_cmp |>
    tidytable::left_join(
      decisions,
      by = c("feature_id", "feature_id_dest", ".modifier_key")
    ) |>
    tidytable::mutate(keep_cluster = tidytable::coalesce(keep_cluster, TRUE)) |>
    tidytable::filter(keep_cluster) |>
    tidytable::select(-.modifier_key, -keep_cluster, -keep_loss)

  loss_edges_kept <- loss_cmp |>
    tidytable::left_join(
      decisions,
      by = c("feature_id", "feature_id_dest", ".modifier_key")
    ) |>
    tidytable::mutate(keep_loss = tidytable::coalesce(keep_loss, TRUE)) |>
    tidytable::filter(keep_loss) |>
    tidytable::select(-.modifier_key, -keep_cluster, -keep_loss)

  n_cluster_dropped <- nrow(cluster_edges) - nrow(cluster_edges_kept)
  n_loss_dropped <- nrow(loss_edges) - nrow(loss_edges_kept)
  if (n_cluster_dropped > 0L || n_loss_dropped > 0L) {
    log_info(
      paste0(
        "Resolved %d ambiguous cluster edge(s) and %d ambiguous loss edge(s) ",
        "using hypothesis-level modifier scoring%s."
      ),
      n_cluster_dropped,
      n_loss_dropped,
      if (identical(ms_mode, "pos")) " in positive mode" else ""
    )
  }

  list(
    cluster_edges = cluster_edges_kept,
    loss_edges = loss_edges_kept,
    n_cluster_dropped = n_cluster_dropped,
    n_loss_dropped = n_loss_dropped
  )
}
