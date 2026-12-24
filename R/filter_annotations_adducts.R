#' Filter MS1 Annotations
#'
#' @description Internal helper to remove MS1 annotations that have
#'     quality spectral matches. Only suppresses MS1 when the spectral
#'     evidence is genuinely informative (similarity > threshold and
#'     at least `min_peaks` matched peaks). Experimental library matches
#'     (e.g. GNPS) suppress MS1 more readily than in-silico matches
#'     (e.g. SIRIUS).
#'
#' @param annotation_tables_list Named list of annotation tables
#' @param similarity_threshold Minimum spectral similarity for a spectral
#'     match to suppress the corresponding MS1 annotation (default 0.3)
#' @param min_peaks Minimum matched peaks for a spectral match to suppress
#'     the corresponding MS1 annotation (default 2)
#'
#' @return Data frame with filtered annotations
#' @keywords internal
filter_ms1_redundancy <- function(
  annotation_tables_list,
  similarity_threshold = 0.3,
  min_peaks = 2L
) {
  if (!"ms1" %in% names(annotation_tables_list)) {
    log_debug("No MS1 annotations to filter, combining all annotations")
    return(tidytable::bind_rows(annotation_tables_list))
  }

  log_info("Removing MS1 annotations superseded by quality spectral matches")

  ms1_tbl <- annotation_tables_list[["ms1"]]
  annotation_tables_list[["ms1"]] <- NULL
  annotations_tables_spectral <- tidytable::bind_rows(annotation_tables_list)

  n_spectral <- nrow(annotations_tables_spectral)
  log_debug("Found %d spectral annotations", n_spectral)

  has_no_stereo <- "candidate_structure_inchikey_no_stereo" %in%
    names(annotations_tables_spectral)
  anti_join_cols <- if (has_no_stereo) {
    c("feature_id", "candidate_structure_inchikey_no_stereo")
  } else {
    c("feature_id", "candidate_structure_inchikey_connectivity_layer")
  }

  qual_mask <- rep.int(TRUE, n_spectral)
  zero_mask <- rep.int(FALSE, n_spectral)
  if (
    "candidate_score_similarity" %in%
      names(annotations_tables_spectral) &&
      n_spectral > 0L
  ) {
    sim_col <- annotations_tables_spectral$candidate_score_similarity
    sim_num <- .parse_numeric_vector(sim_col)
    qual_mask <- qual_mask &
      (is.na(sim_col) | (!is.na(sim_num) & sim_num >= similarity_threshold))
    zero_mask <- !is.na(sim_num) & sim_num <= 0
  }
  if (
    "candidate_count_similarity_peaks_matched" %in%
      names(annotations_tables_spectral) &&
      n_spectral > 0L
  ) {
    pks_col <- annotations_tables_spectral$candidate_count_similarity_peaks_matched
    pks_num <- .parse_numeric_vector(pks_col)
    qual_mask <- qual_mask &
      (is.na(pks_col) | (!is.na(pks_num) & as.integer(pks_num) >= min_peaks))
  }
  zero_mask <- zero_mask & !qual_mask

  qual_idx <- which(qual_mask)
  n_quality <- length(qual_idx)
  log_debug(
    "Quality-gated spectral annotations for MS1 suppression: %d / %d",
    n_quality,
    n_spectral
  )

  n_ms1_before <- nrow(ms1_tbl)
  join_cols <- intersect(
    anti_join_cols,
    intersect(names(ms1_tbl), names(annotations_tables_spectral))
  )

  ms1_tbl <- .suppress_ms1_by_quality_spectral(
    ms1_tbl = ms1_tbl,
    spectral_tbl = annotations_tables_spectral,
    qual_idx = qual_idx,
    join_cols = join_cols
  )

  log_info("Removed %d redundant MS1 annotations", n_ms1_before - nrow(ms1_tbl))

  if (any(zero_mask)) {
    ms1_tbl <- .transfer_zero_sim_to_ms1(
      ms1_tbl = ms1_tbl,
      spectral_tbl = annotations_tables_spectral,
      zero_idx = which(zero_mask),
      join_cols = join_cols
    )
    annotations_tables_spectral <- annotations_tables_spectral[!zero_mask, ]
  }

  tidytable::bind_rows(ms1_tbl, annotations_tables_spectral)
}

.suppress_ms1_by_quality_spectral <- function(
  ms1_tbl,
  spectral_tbl,
  qual_idx,
  join_cols
) {
  n_ms1_before <- nrow(ms1_tbl)
  n_quality <- length(qual_idx)
  if (n_ms1_before == 0L || n_quality == 0L || length(join_cols) == 0L) {
    return(ms1_tbl)
  }
  if (length(join_cols) != 2L) {
    spectral_keys <- tidytable::as_tidytable(as.list(spectral_tbl)[join_cols])[
      qual_idx,
    ] |>
      tidytable::distinct()
    return(tidytable::anti_join(ms1_tbl, y = spectral_keys, by = join_cols))
  }

  c1 <- join_cols[[1L]]
  c2 <- join_cols[[2L]]
  s1 <- spectral_tbl[[c1]][qual_idx]
  s2 <- spectral_tbl[[c2]][qual_idx]
  u_fids <- unique(s1)
  m_fid <- if (anyNA(u_fids)) {
    match(ms1_tbl[[c1]], u_fids)
  } else {
    fastmatch::fmatch(ms1_tbl[[c1]], u_fids)
  }
  idx_cand <- which(!is.na(m_fid))
  if (length(idx_cand) == 0L) {
    return(ms1_tbl)
  }
  u_iks <- unique(s2)
  m_ik <- if (anyNA(u_iks)) {
    match(ms1_tbl[[c2]][idx_cand], u_iks)
  } else {
    fastmatch::fmatch(ms1_tbl[[c2]][idx_cand], u_iks)
  }
  in_both <- which(!is.na(m_ik))
  if (length(in_both) == 0L) {
    return(ms1_tbl)
  }
  idx_sub <- idx_cand[in_both]
  fid_id_s <- if (anyNA(u_fids)) {
    match(s1, u_fids)
  } else {
    fastmatch::fmatch(s1, u_fids)
  }
  ik_id_s <- if (anyNA(u_iks)) {
    match(s2, u_iks)
  } else {
    fastmatch::fmatch(s2, u_iks)
  }
  n_ik <- length(u_iks)
  spec_k <- unique(as.double(fid_id_s - 1L) * n_ik + ik_id_s)
  ms1_k <- as.double(m_fid[idx_sub] - 1L) * n_ik + m_ik[in_both]
  matched <- !is.na(fastmatch::fmatch(ms1_k, spec_k))
  if (!any(matched)) {
    return(ms1_tbl)
  }
  keep_mask <- !logical(n_ms1_before)
  keep_mask[idx_sub[matched]] <- FALSE
  ms1_tbl[keep_mask, ]
}

.transfer_zero_sim_to_ms1 <- function(
  ms1_tbl,
  spectral_tbl,
  zero_idx,
  join_cols
) {
  if (nrow(ms1_tbl) == 0L || length(join_cols) != 2L) {
    return(ms1_tbl)
  }
  c1 <- join_cols[[1L]]
  c2 <- join_cols[[2L]]
  z1 <- spectral_tbl[[c1]][zero_idx]
  z2 <- spectral_tbl[[c2]][zero_idx]
  u_zf <- unique(z1)
  m_zf <- fastmatch::fmatch(ms1_tbl[[c1]], u_zf)
  z_cand <- which(!is.na(m_zf))
  if (length(z_cand) == 0L) {
    return(ms1_tbl)
  }
  u_zi <- unique(z2)
  m_zi <- fastmatch::fmatch(ms1_tbl[[c2]][z_cand], u_zi)
  z_both <- which(!is.na(m_zi))
  if (length(z_both) == 0L) {
    return(ms1_tbl)
  }
  z_sub <- z_cand[z_both]
  n_zi <- length(u_zi)
  z_spec_k <- as.double(fastmatch::fmatch(z1, u_zf) - 1L) *
    n_zi +
    fastmatch::fmatch(z2, u_zi)
  z_ms1_k <- as.double(m_zf[z_sub] - 1L) * n_zi + m_zi[z_both]
  z_match <- fastmatch::fmatch(z_ms1_k, z_spec_k)
  has_z_match <- !is.na(z_match)
  if (!any(has_z_match)) {
    return(ms1_tbl)
  }
  ms1_hit_rows <- z_sub[has_z_match]
  spec_hit_rows <- zero_idx[z_match[has_z_match]]
  ms1_tbl <- tidytable::as_tidytable(as.list(ms1_tbl))
  z_cols <- intersect(
    c(
      "candidate_score_similarity",
      "candidate_score_similarity_forward",
      "candidate_score_similarity_reverse",
      "candidate_count_similarity_peaks_matched",
      "candidate_spectrum_id",
      "candidate_spectrum_entropy"
    ),
    names(spectral_tbl)
  )
  if (length(z_cols) > 0L) {
    n_ms1_rows <- nrow(ms1_tbl)
    ms1_names <- names(ms1_tbl)
    data.table::set(
      ms1_tbl,
      j = z_cols,
      value = lapply(z_cols, function(z_col) {
        spec_v <- spectral_tbl[[z_col]][spec_hit_rows]
        if (z_col %in% ms1_names) {
          cur_v <- ms1_tbl[[z_col]]
          na_rel <- is.na(cur_v[ms1_hit_rows])
          if (any(na_rel)) {
            cur_v[ms1_hit_rows[na_rel]] <- as.vector(
              spec_v[na_rel],
              mode = typeof(cur_v)
            )
          }
          cur_v
        } else {
          new_v <- spec_v[rep.int(NA_integer_, n_ms1_rows)]
          new_v[ms1_hit_rows] <- spec_v
          new_v
        }
      })
    )
  }
  ms1_tbl
}

#' Apply RT Filtering
#'
#' @description Internal helper to join RT library information onto
#'     annotations. Computes the RT error but does NOT apply a hard cutoff;
#'     \code{candidate_structure_error_rt} is evaluated downstream during
#'     high-evidence filtering, tie-breaking, and cross-RT disambiguation.
#'
#' @param features_annotated_table Data frame with features and annotations
#' @param rt_table Data frame with RT standards
#'
#' @return Data frame with `candidate_structure_error_rt` column added
#' @keywords internal
apply_rt_filter <- function(features_annotated_table, rt_table) {
  log_info("Joining RT library and computing RT deltas")

  ik_col <- "candidate_structure_inchikey_connectivity_layer"
  if (
    nrow(rt_table) == 0L ||
      !ik_col %in% names(features_annotated_table) ||
      !ik_col %in% names(rt_table)
  ) {
    features_annotated_table$candidate_structure_error_rt <- NA_real_
    log_info(
      "RT deltas computed for 0 annotations (no hard cutoff applied; evaluated downstream)"
    )
    return(
      features_annotated_table |>
        tidytable::select(-tidyselect::any_of(x = c("rt_target", "type")))
    )
  }

  # A predicted time only serves structures without a measured standard
  if ("type" %in% names(rt_table)) {
    measured <- rt_table[[ik_col]][rt_table$type %in% "experimental"]
    superseded <- rt_table$type %in%
      "predicted" &
      rt_table[[ik_col]] %in% measured
    rt_table <- rt_table[!superseded, ]
  }

  rt_iks <- rt_table[[ik_col]]
  if (!anyDuplicated(rt_iks)) {
    rt_idx <- fastmatch::fmatch(features_annotated_table[[ik_col]], rt_iks)
    err_rt <- if (!all(is.na(rt_idx))) {
      .parse_numeric_vector(features_annotated_table$rt) -
        .parse_numeric_vector(rt_table$rt_target)[rt_idx]
    } else {
      rep(NA_real_, nrow(features_annotated_table))
    }
    features_annotated_table$candidate_structure_error_rt <- err_rt
    log_info(
      "RT deltas computed for %d annotations (no hard cutoff applied; evaluated downstream)",
      sum(!is.na(err_rt))
    )
    drop_rt_cols <- intersect(
      c("rt_target", "type"),
      names(features_annotated_table)
    )
    if (length(drop_rt_cols) > 0L) {
      features_annotated_table <- features_annotated_table |>
        tidytable::select(-tidyselect::any_of(x = drop_rt_cols))
    }
    return(features_annotated_table)
  }

  extra_rt_cols <- setdiff(names(rt_table), c(ik_col, "rt_target", "type"))
  if (length(extra_rt_cols) == 0L && !anyNA(rt_iks)) {
    return(.apply_rt_filter_dup_standards(
      features_annotated_table,
      rt_table,
      ik_col
    ))
  }

  joined <- features_annotated_table |>
    tidytable::left_join(
      y = rt_table,
      by = "candidate_structure_inchikey_connectivity_layer"
    ) |>
    tidytable::mutate(
      candidate_structure_error_rt = .parse_numeric_vector(rt) -
        .parse_numeric_vector(rt_target)
    )

  n_before_dedup <- nrow(joined)
  dedup_cols <- intersect(
    c(
      "feature_id",
      "candidate_structure_inchikey_connectivity_layer",
      "candidate_library"
    ),
    names(joined)
  )
  if (length(dedup_cols) > 0L) {
    joined <- joined |>
      tidytable::arrange(abs(candidate_structure_error_rt)) |>
      tidytable::distinct(
        tidyselect::all_of(dedup_cols),
        .keep_all = TRUE
      )
  }
  n_dedup <- n_before_dedup - nrow(joined)
  if (n_dedup > 0L) {
    log_info(
      "Removed %d duplicate RT library matches (keeping best match per annotation)",
      n_dedup
    )
  }
  log_info(
    "RT deltas computed for %d annotations (no hard cutoff applied; evaluated downstream)",
    sum(!is.na(joined$candidate_structure_error_rt))
  )
  joined |> tidytable::select(-tidyselect::any_of(x = c("rt_target", "type")))
}

.apply_rt_filter_dup_standards <- function(
  features_annotated_table,
  rt_table,
  ik_col
) {
  rt_iks <- rt_table[[ik_col]]
  ann_iks <- features_annotated_table[[ik_col]]
  ann_rt_num <- .parse_numeric_vector(features_annotated_table$rt)
  rt_target_num <- .parse_numeric_vector(rt_table$rt_target)

  dup_iks <- unique(rt_iks[duplicated(rt_iks)])
  is_dup_rt <- !is.na(fastmatch::fmatch(rt_iks, dup_iks))

  single_iks <- rt_iks[!is_dup_rt]
  single_targets <- rt_target_num[!is_dup_rt]
  m_single <- fastmatch::fmatch(ann_iks, single_iks)
  err_rt <- ann_rt_num - single_targets[m_single]

  m_dup <- fastmatch::fmatch(ann_iks, dup_iks)
  idx_in_dup <- which(!is.na(m_dup))
  n_extra_join <- 0L
  if (length(idx_in_dup) > 0L) {
    dup_rt_idx <- which(is_dup_rt)
    dup_grp <- fastmatch::fmatch(rt_iks[dup_rt_idx], dup_iks)
    targets_by_dup <- split(rt_target_num[dup_rt_idx], dup_grp)
    counts_by_dup <- lengths(targets_by_dup, use.names = FALSE)

    sub_rt <- ann_rt_num[idx_in_dup]
    sub_d <- m_dup[idx_in_dup]
    n_extra_join <- sum(counts_by_dup[sub_d] - 1L)

    u_rt_vals <- unique(sub_rt)
    pair_key <- as.double(sub_d - 1L) *
      length(u_rt_vals) +
      match(sub_rt, u_rt_vals)
    u_pos <- which(!duplicated(pair_key))
    u_grp <- fastmatch::fmatch(pair_key, pair_key[u_pos])

    u_rt <- sub_rt[u_pos]
    u_d <- sub_d[u_pos]
    u_err <- vapply(
      seq_along(u_pos),
      function(i) {
        r_val <- u_rt[[i]]
        if (is.na(r_val)) {
          return(NA_real_)
        }
        diffs <- r_val - targets_by_dup[[u_d[[i]]]]
        adiffs <- abs(diffs)
        if (all(is.na(adiffs))) {
          return(NA_real_)
        }
        diffs[[which.min(adiffs)]]
      },
      numeric(1L)
    )
    err_rt[idx_in_dup] <- u_err[u_grp]
  }

  dedup_cols <- intersect(
    c(
      "feature_id",
      "candidate_structure_inchikey_connectivity_layer",
      "candidate_library"
    ),
    names(features_annotated_table)
  )
  out <- features_annotated_table
  out$candidate_structure_error_rt <- err_rt
  n_pre_dup <- 0L
  if (length(dedup_cols) > 0L && nrow(out) > 1L) {
    c1 <- out[[dedup_cols[[1L]]]]
    u1 <- unique(c1)
    comp_key <- as.double(.fast_match(c1, u1) - 1L)
    if (length(dedup_cols) >= 2L) {
      comp_key <- Reduce(
        function(cur_k, k_i) {
          ck <- out[[dedup_cols[[k_i]]]]
          uk <- unique(ck)
          idk <- .fast_match(ck, uk)
          cur_k * (length(uk) + 1L) + (idk - 1L)
        },
        2:length(dedup_cols),
        init = comp_key
      )
    }
    if (anyDuplicated(comp_key) > 0L) {
      n_before_out <- nrow(out)
      ord <- order(abs(err_rt), na.last = TRUE, method = "radix")
      out <- out[ord[!duplicated(comp_key[ord])], ]
      n_pre_dup <- n_before_out - nrow(out)
    }
  }
  n_dedup <- n_extra_join + n_pre_dup
  if (n_dedup > 0L) {
    log_info(
      "Removed %d duplicate RT library matches (keeping best match per annotation)",
      n_dedup
    )
  }
  log_info(
    "RT deltas computed for %d annotations (no hard cutoff applied; evaluated downstream)",
    sum(!is.na(out$candidate_structure_error_rt))
  )
  drop_rt_cols <- intersect(c("rt_target", "type"), names(out))
  if (length(drop_rt_cols) > 0L) {
    out <- out |> tidytable::select(-tidyselect::any_of(x = drop_rt_cols))
  }
  out
}

#' Enforce strong MS1 adduct semantics on non-MS1 annotations
#'
#' @description If a feature has a strong primary MS1 adduct assignment,
#' non-MS1 candidates are constrained to either the same adduct state
#' (`exact_adduct`) or a neutral-mass-consistent rescue (`m_delta_rescued`).
#'
#' @param features_annotated_table Data frame resulting from feature/annotation join
#' @param tolerance_ppm Numeric ppm tolerance for neutral-mass rescue
#' @param tolerance_dalton Numeric absolute tolerance for neutral-mass rescue
#'
#' @return Filtered data frame with `candidate_adduct_match_mode`
#' @keywords internal
enforce_ms1_adduct_semantics <- function(
  features_annotated_table,
  tolerance_ppm = 10,
  tolerance_dalton = 0.0025
) {
  n_total <- nrow(features_annotated_table)
  if (
    n_total == 0L ||
      !all(
        c("feature_id", "candidate_adduct") %in% names(features_annotated_table)
      )
  ) {
    return(features_annotated_table)
  }

  out <- features_annotated_table
  if (!"candidate_adduct_match_mode" %in% names(out)) {
    data.table::set(
      out,
      j = "candidate_adduct_match_mode",
      value = rep.int(NA_character_, n_total)
    )
  }
  if (!"annotation_note" %in% names(out)) {
    data.table::set(
      out,
      j = "annotation_note",
      value = rep.int(NA_character_, n_total)
    )
  }

  cand_adducts <- out$candidate_adduct
  adduct_values <- as.character(unique(cand_adducts)[
    !is.na(unique(cand_adducts))
  ])
  adduct_state_map <- build_adduct_state_key_map(adduct_values) |>
    tidytable::rename(
      candidate_adduct = adduct,
      adduct_state_key = state_key
    )
  u_state_str <- tidytable::coalesce(
    adduct_state_map$adduct_state_key[
      fastmatch::fmatch(adduct_values, adduct_state_map$candidate_adduct)
    ],
    adduct_values
  )
  u_states <- unique(u_state_str)
  state_id_by_u_add <- fastmatch::fmatch(u_state_str, u_states)

  is_ms1_row <- if ("candidate_library" %in% names(out)) {
    u_libs <- as.character(unique(out$candidate_library)[
      !is.na(unique(out$candidate_library))
    ])
    ms1_libs <- u_libs[grepl("ms1", tolower(u_libs), fixed = TRUE)]
    !is.na(fastmatch::fmatch(out$candidate_library, ms1_libs))
  } else {
    rep.int(FALSE, n_total)
  }

  has_ms1_semantics <- all(
    c("candidate_annotation_level", "candidate_evidence_tier") %in% names(out)
  )
  if (has_ms1_semantics) {
    is_ms1_row <- is_ms1_row |
      (!is.na(out$candidate_annotation_level) |
        !is.na(out$candidate_evidence_tier))
  }

  strong_idx <- which(is_ms1_row & !is.na(cand_adducts) & nzchar(cand_adducts))
  if (has_ms1_semantics && length(strong_idx) > 0L) {
    is_primary_strong <- out$candidate_annotation_level[strong_idx] ==
      "primary" &
      out$candidate_evidence_tier[strong_idx] == "supported_strong"
    strong_idx <- strong_idx[!is.na(is_primary_strong) & is_primary_strong]
  }

  if (length(strong_idx) == 0L || !"mz" %in% names(out)) {
    out$candidate_adduct_match_mode <- tidytable::coalesce(
      out$candidate_adduct_match_mode,
      tidytable::if_else(is_ms1_row, "ms1_reference", "unconstrained")
    )
    return(out)
  }

  u_fids <- unique(out$feature_id)
  f_int <- fastmatch::fmatch(out$feature_id, u_fids)
  m_add <- fastmatch::fmatch(cand_adducts, adduct_values)
  chosen_strong_idx <- .choose_strong_ms1_rows(
    out = out,
    strong_idx = strong_idx,
    f_int = f_int,
    m_add = m_add,
    n_add_map = max(1L, length(adduct_values))
  )

  .apply_ms1_adduct_filter(
    out = out,
    chosen_strong_idx = chosen_strong_idx,
    f_int = f_int,
    m_add = m_add,
    cand_adducts = cand_adducts,
    state_id_by_u_add = state_id_by_u_add,
    is_ms1_row = is_ms1_row,
    n_add_map = max(1L, length(adduct_values)),
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  )
}

.choose_strong_ms1_rows <- function(
  out,
  strong_idx,
  f_int,
  m_add,
  n_add_map
) {
  sf_int <- f_int[strong_idx]
  sa_int <- m_add[strong_idx]
  fa_int <- as.double(sf_int - 1L) * n_add_map + tidytable::coalesce(sa_int, 0L)
  u_fa_pos <- which(!duplicated(fa_int))
  u_sf_int <- sf_int[u_fa_pos]
  if (!anyDuplicated(u_sf_int)) {
    return(strong_idx[u_fa_pos])
  }
  dup_f_int <- unique(u_sf_int[duplicated(u_sf_int)])
  is_dup_u <- !is.na(fastmatch::fmatch(u_sf_int, dup_f_int))
  single_idx <- strong_idx[u_fa_pos[!is_dup_u]]

  in_dup_rel <- which(!is.na(fastmatch::fmatch(sf_int, dup_f_int)))
  in_dup <- strong_idx[in_dup_rel]
  err_vals <- if ("candidate_structure_error_mz" %in% names(out)) {
    abs(.parse_numeric_vector(out$candidate_structure_error_mz[in_dup]))
  } else {
    rep(NA_real_, length(in_dup))
  }
  sf_dup <- sf_int[in_dup_rel]
  ord <- order(sf_dup, err_vals, na.last = TRUE, method = "radix")
  multi_idx <- in_dup[ord][!duplicated(sf_dup[ord])]
  c(single_idx, multi_idx)
}

.apply_ms1_adduct_filter <- function(
  out,
  chosen_strong_idx,
  f_int,
  m_add,
  cand_adducts,
  state_id_by_u_add,
  is_ms1_row,
  n_add_map,
  tolerance_ppm,
  tolerance_dalton
) {
  n_total <- nrow(out)
  strong_f_int <- f_int[chosen_strong_idx]
  strong_state_id_col <- state_id_by_u_add[m_add[chosen_strong_idx]]
  strong_M_col <- compute_candidate_M(
    mz = out$mz[chosen_strong_idx],
    adduct_string = as.character(cand_adducts[chosen_strong_idx])
  )

  is_spectral_row <- if ("candidate_library" %in% names(out)) {
    u_libs <- as.character(unique(out$candidate_library)[
      !is.na(unique(out$candidate_library))
    ])
    spectral_libs <- u_libs[grepl("spectral", tolower(u_libs), fixed = TRUE)]
    !is.na(fastmatch::fmatch(out$candidate_library, spectral_libs))
  } else {
    !is_ms1_row
  }

  m_feat <- fastmatch::fmatch(f_int, strong_f_int)
  has_strong <- !is.na(m_feat)
  exact_adduct_match <- has_strong &
    !is.na(state_id_by_u_add[m_add]) &
    (state_id_by_u_add[m_add] == strong_state_id_col[m_feat])

  idx_m <- which(
    !is_ms1_row & has_strong & !is.na(cand_adducts) & !exact_adduct_match
  )
  m_delta_rescued <- logical(n_total)
  unknown_adduct <- is.na(cand_adducts)
  if (length(idx_m) > 0L && "mz" %in% names(out)) {
    fa_m_key <- as.double(f_int[idx_m] - 1L) * n_add_map + m_add[idx_m]
    u_fa_m_idx <- which(!duplicated(fa_m_key))
    fa_m_grp <- fastmatch::fmatch(fa_m_key, fa_m_key[u_fa_m_idx])
    u_idx_m <- idx_m[u_fa_m_idx]
    u_cand_M <- compute_candidate_M(
      mz = out$mz[u_idx_m],
      adduct_string = cand_adducts[u_idx_m]
    )
    u_strong_M <- strong_M_col[m_feat[u_idx_m]]
    mass_diff <- abs(u_cand_M - u_strong_M)
    ppm_window <- tolerance_ppm * 1e-6 * pmax(abs(u_cand_M), abs(u_strong_M))
    u_rescued <- !is.na(u_cand_M) &
      !is.na(u_strong_M) &
      (mass_diff <= ppm_window | mass_diff <= tolerance_dalton)
    u_rescued[is.na(u_rescued)] <- FALSE
    m_delta_rescued[idx_m] <- u_rescued[fa_m_grp]
    unknown_adduct[idx_m] <- is.na(u_cand_M)[fa_m_grp]
  }

  keep_row <- is_ms1_row |
    !has_strong |
    unknown_adduct |
    exact_adduct_match |
    m_delta_rescued

  if (all(is.na(out$candidate_adduct_match_mode))) {
    mm <- rep.int("incompatible", n_total)
    mm[!has_strong & !is_ms1_row] <- "unconstrained"
    mm[is_ms1_row] <- "ms1_reference"
    mm[exact_adduct_match] <- "exact_adduct"
    mm[m_delta_rescued] <- "m_delta_rescued"
    data.table::set(out, j = "candidate_adduct_match_mode", value = mm)
  } else {
    missing_mode_idx <- which(is.na(out$candidate_adduct_match_mode))
    if (length(missing_mode_idx) > 0L) {
      mm <- rep.int("incompatible", length(missing_mode_idx))
      mm[!has_strong[missing_mode_idx] & !is_ms1_row[missing_mode_idx]] <-
        "unconstrained"
      mm[is_ms1_row[missing_mode_idx]] <- "ms1_reference"
      mm[exact_adduct_match[missing_mode_idx]] <- "exact_adduct"
      mm[m_delta_rescued[missing_mode_idx]] <- "m_delta_rescued"
      out$candidate_adduct_match_mode[missing_mode_idx] <- mm
    }
  }

  rescued_note_idx <- which(!is_ms1_row & m_delta_rescued)
  if (length(rescued_note_idx) > 0L) {
    na_notes <- is.na(out$annotation_note[rescued_note_idx])
    if (any(na_notes)) {
      out$annotation_note[rescued_note_idx[na_notes]] <-
        "Adduct differs from strong MS1 state; retained by neutral-mass delta consistency"
    }
  }

  dropped_n <- n_total - sum(keep_row)
  dropped_spectral_n <- if (dropped_n > 0L) {
    sum(!keep_row & is_spectral_row)
  } else {
    0L
  }
  if (dropped_n > 0L) {
    log_info(
      "Removed %d non-MS1 annotation row(s) incompatible with strong MS1 adduct assignments",
      dropped_n
    )
  }
  if (dropped_spectral_n > 0L) {
    log_info(
      "Removed %d spectral annotation row(s) due to adduct mismatch with strong MS1 assignments",
      dropped_spectral_n
    )
  }

  out_filtered <- if (dropped_n == 0L) out else out[which(keep_row), ]
  attr(out_filtered, "adduct_semantics_audit") <- list(
    n_input = n_total,
    n_removed = dropped_n,
    n_removed_spectral = dropped_spectral_n,
    n_output = nrow(out_filtered)
  )
  out_filtered
}
