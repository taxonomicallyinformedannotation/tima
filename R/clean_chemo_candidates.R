#' Resolve tied candidates via cross-feature neutral-mass anchors
#'
#' @include clean_chemo_preprocessing.R
#' @include coerce_utils.R
#' @include columns_utils.R
#' @include constants.R
#' @include logs_utils.R
#'
#' @description Splits candidates per (feature_id, candidate_adduct,
#'     rank_final) into untied rows (always kept) and tied rows. A tied
#'     group is collapsed to just the candidates whose InChIKey matches
#'     a rank-1 InChIKey of ANOTHER feature at the same neutral mass
#'     (within tolerance). Tied groups with NO cross-feature anchor are
#'     NOT dropped: they are kept as-is if `.n_per_group <= max_per_score`,
#'     otherwise sampled down to `max_per_score` (RT-error candidates
#'     prioritized when the column is available).
#'
#' @param df_tied Data frame with the tied candidate rows to evaluate.
#' @param anchor_tbl Data frame with cross-feature neutral-mass anchor rows.
#' @param tol Numeric mass tolerance in Daltons for matching anchors.
#' @param rt_tol Numeric retention-time tolerance in minutes for anchor
#'   matching when feature RT values are available.
#' @param has_rt_feature_col Logical, whether the input data frames include an
#'   RT column that can be used for anchor matching.
#'
#' @return Logical vector marking rows that have a valid cross-feature anchor.
#' @keywords internal

.match_tied_rows_to_anchors <- function(
  df_tied,
  anchor_tbl,
  tol,
  rt_tol,
  has_rt_feature_col
) {
  # Fast vectorized matching by mass-key + exact IK match, then filter by tol/RT.
  if (nrow(df_tied) == 0L || nrow(anchor_tbl) == 0L) {
    return(rep(FALSE, nrow(df_tied)))
  }

  ik_row_col <- if (
    "candidate_structure_inchikey_connectivity_layer" %in% names(df_tied)
  ) {
    "candidate_structure_inchikey_connectivity_layer"
  } else {
    "candidate_structure_inchikey"
  }
  ik_anchor_col <- if (
    "candidate_structure_inchikey_connectivity_layer" %in% names(anchor_tbl)
  ) {
    "candidate_structure_inchikey_connectivity_layer"
  } else {
    "candidate_structure_inchikey"
  }

  row_mass_col <- if (".candidate_anchor_mass" %in% names(df_tied)) {
    ".candidate_anchor_mass"
  } else {
    ".candidate_M"
  }
  anchor_mass_col <- if (".candidate_anchor_mass" %in% names(anchor_tbl)) {
    ".candidate_anchor_mass"
  } else {
    ".candidate_M"
  }

  # Build compact data.frames for merging
  row_df <- data.frame(
    row_id = seq_len(nrow(df_tied)),
    row_IK = as.character(df_tied[[ik_row_col]]),
    row_fid = as.character(df_tied$feature_id),
    row_rt = if (has_rt_feature_col) as.numeric(df_tied$rt) else NA_real_,
    row_mass = as.numeric(df_tied[[row_mass_col]]),
    stringsAsFactors = FALSE
  )
  anchor_df <- data.frame(
    anchor_IK = as.character(anchor_tbl[[ik_anchor_col]]),
    anchor_fid = as.character(anchor_tbl$feature_id),
    anchor_rt = if (has_rt_feature_col) as.numeric(anchor_tbl$rt) else NA_real_,
    anchor_mass = as.numeric(anchor_tbl[[anchor_mass_col]]),
    stringsAsFactors = FALSE
  )

  # Drop NA masses/IKs early
  row_df <- row_df[
    !is.na(row_df$row_mass) & !is.na(row_df$row_IK),
    ,
    drop = FALSE
  ]
  anchor_df <- anchor_df[
    !is.na(anchor_df$anchor_mass) & !is.na(anchor_df$anchor_IK),
    ,
    drop = FALSE
  ]

  if (nrow(row_df) == 0L || nrow(anchor_df) == 0L) {
    return(rep(FALSE, nrow(df_tied)))
  }

  # MEMORY OPT: Pre-filter anchor table by mass ranges and shared InChIKeys to
  # reduce merge cardinality and avoid copying uninvolved tied rows.
  min_row_mass <- min(row_df$row_mass, na.rm = TRUE)
  max_row_mass <- max(row_df$row_mass, na.rm = TRUE)
  anchor_df_filtered <- anchor_df[
    anchor_df$anchor_mass >= min_row_mass - tol &
      anchor_df$anchor_mass <= max_row_mass + tol,
    ,
    drop = FALSE
  ]

  if (nrow(anchor_df_filtered) == 0L) {
    return(rep(FALSE, nrow(df_tied)))
  }

  u_anchor_ik <- unique(anchor_df_filtered$anchor_IK)
  row_in_anchor <- !is.na(fastmatch::fmatch(row_df$row_IK, u_anchor_ik))
  if (!any(row_in_anchor)) {
    return(rep(FALSE, nrow(df_tied)))
  }
  row_df <- row_df[which(row_in_anchor), , drop = FALSE]

  u_row_ik <- unique(row_df$row_IK)
  anchor_df_filtered <- anchor_df_filtered[
    which(!is.na(fastmatch::fmatch(anchor_df_filtered$anchor_IK, u_row_ik))),
    ,
    drop = FALSE
  ]

  if (anyDuplicated(anchor_df_filtered$anchor_IK) == 0L) {
    m_ik <- fastmatch::fmatch(row_df$row_IK, anchor_df_filtered$anchor_IK)
    a_mass <- anchor_df_filtered$anchor_mass[m_ik]
    a_fid <- anchor_df_filtered$anchor_fid[m_ik]
    a_rt <- anchor_df_filtered$anchor_rt[m_ik]
    valid_m <- abs(row_df$row_mass - a_mass) <= tol & row_df$row_fid != a_fid
    if (has_rt_feature_col) {
      valid_m <- valid_m &
        (is.na(a_rt) |
          (!is.na(row_df$row_rt) & abs(a_rt - row_df$row_rt) <= rt_tol))
    }
    matched_row_ids <- unique(row_df$row_id[valid_m])
    out <- rep(FALSE, nrow(df_tied))
    out[matched_row_ids] <- TRUE
    return(out)
  }

  # Perform join on IK when multiple anchors share the same InChIKey
  merged <- merge(
    row_df,
    anchor_df_filtered,
    by.x = c("row_IK"),
    by.y = c("anchor_IK"),
    sort = FALSE
  )

  # Refine by actual mass delta and exclude same-feature anchors
  merged <- merged[
    abs(merged$row_mass - merged$anchor_mass) <= tol &
      merged$row_fid != merged$anchor_fid,
    ,
    drop = FALSE
  ]
  if (nrow(merged) == 0L) {
    return(rep(FALSE, nrow(df_tied)))
  }

  # RT filtering when requested: keep anchors where anchor_rt is NA or within rt_tol
  if (has_rt_feature_col) {
    merged <- merged[
      is.na(merged$anchor_rt) |
        (!is.na(merged$row_rt) &
          abs(merged$anchor_rt - merged$row_rt) <= rt_tol),
      ,
      drop = FALSE
    ]
    if (nrow(merged) == 0L) {
      return(rep(FALSE, nrow(df_tied)))
    }
  }

  matched_row_ids <- unique(merged$row_id)
  out <- rep(FALSE, nrow(df_tied))
  out[matched_row_ids] <- TRUE
  out
}

#' Sample tied candidates within each feature/adduct group
#'
#' @description Keeps the best-supported candidate rows within each
#'   feature/adduct group, optionally collapsing rank-1 anchors to preserve
#'   cross-feature consensus candidates before sampling.
#'
#' @param df Data frame with ranked candidates.
#' @param max_per_score Integer, maximum candidates to keep per group.
#' @param seed Integer, random seed used for reproducibility when sampling.
#' @param apply_anchor_collapsing Logical, whether to preserve candidates that
#'   match cross-feature neutral-mass anchors before sampling.
#'
#' @return List with the sampled data frame, the number of sampled groups, and
#'   per-group annotation notes.
#' @keywords internal
sample_candidates_per_group <- function(
  df,
  max_per_score,
  seed = 42L,
  apply_anchor_collapsing = TRUE
) {
  # New policy:
  # - Only tied rows (same feature_id, candidate_adduct, rank_final) are sampled.
  # - Untied rows are always kept.
  # - At most `max_per_score` rows are kept per (feature_id, candidate_adduct, rank_final).
  # - Cluster-anchor promoted rows are preserved before sampling.
  # - Sampling prefers MS2 evidence and RT-priority where available.

  if (nrow(df) == 0L) {
    return(list(
      df = df,
      n_sampled_features = 0L,
      annotation_notes = tidytable::tidytable()
    ))
  }

  # Ensure rank_final exists (rank_and_deduplicate should create it)
  df <- tidytable::as_tidytable(df)
  n_rows <- nrow(df)
  if (!"rank_final" %in% names(df)) {
    data.table::set(df, j = "rank_final", value = rep.int(NA_integer_, n_rows))
  }

  # Compute per-score-group sizes (feature_id, candidate_adduct, rank_final)
  # using integer group encoding + tabulate() instead of tidytable::mutate(.by)
  fids <- df$feature_id
  has_adduct_col <- "candidate_adduct" %in% names(df)
  adds <- if (has_adduct_col) {
    df$candidate_adduct
  } else {
    rep.int(NA_character_, n_rows)
  }
  rks <- df$rank_final

  u_fids <- unique(fids)
  u_adds <- unique(adds)
  u_rks <- unique(rks)
  fid_id <- match(fids, u_fids)
  add_id <- match(adds, u_adds)
  rk_id <- match(rks, u_rks)

  n_a <- max(1L, length(u_adds))
  n_r <- max(1L, length(u_rks))
  grp_code <- ((as.numeric(fid_id - 1L) * n_a + (add_id - 1L)) * n_r) + rk_id
  u_grp <- unique(grp_code)
  grp_idx <- fastmatch::fmatch(grp_code, u_grp)
  grp_counts <- tabulate(grp_idx, nbins = length(u_grp))
  n_per_score <- grp_counts[grp_idx]
  full_anchor_match <- rep.int(FALSE, n_rows)

  has_ik_col <- "candidate_structure_inchikey_connectivity_layer" %in% names(df)
  has_M_cols <- "mz" %in% names(df) && has_adduct_col
  has_rt_feature_col <- "rt" %in% names(df)

  idx_anchor_kept <- integer(0L)
  if (apply_anchor_collapsing && has_ik_col && has_M_cols) {
    cand_M <- compute_candidate_M(df$mz, adds)
    iks <- df$candidate_structure_inchikey_connectivity_layer

    # anchors must come from strong rank-1 singletons (best-supported)
    anc_idx <- which(
      !is.na(rks) &
        rks == 1L &
        n_per_score == 1L &
        !is.na(iks) &
        !is.na(cand_M)
    )

    if (length(anc_idx) > 0L) {
      anc_idx <- anc_idx[order(cand_M[anc_idx], method = "radix")]
      anchor_tbl <- if (has_rt_feature_col) {
        tidytable::tidytable(
          .candidate_M = cand_M[anc_idx],
          candidate_structure_inchikey_connectivity_layer = iks[anc_idx],
          feature_id = fids[anc_idx],
          rt = df$rt[anc_idx]
        )
      } else {
        tidytable::tidytable(
          .candidate_M = cand_M[anc_idx],
          candidate_structure_inchikey_connectivity_layer = iks[anc_idx],
          feature_id = fids[anc_idx]
        )
      }

      tol <- NEUTRAL_MASS_MATCH_TOLERANCE_DA
      rt_tol <- COELUTION_RT_TOLERANCE_MIN
      # Only match TIED rows to cross-feature anchors
      # Non-tied rows (rank-1 singletons) should not be affected by cross-feature anchors
      tied_idx <- which(n_per_score > 1L)
      if (length(tied_idx) > 0L) {
        df_tied_min <- if (has_rt_feature_col) {
          tidytable::tidytable(
            .candidate_M = cand_M[tied_idx],
            candidate_structure_inchikey_connectivity_layer = iks[tied_idx],
            feature_id = fids[tied_idx],
            rt = df$rt[tied_idx]
          )
        } else {
          tidytable::tidytable(
            .candidate_M = cand_M[tied_idx],
            candidate_structure_inchikey_connectivity_layer = iks[tied_idx],
            feature_id = fids[tied_idx]
          )
        }
        anchor_match <- .match_tied_rows_to_anchors(
          df_tied = df_tied_min,
          anchor_tbl = anchor_tbl,
          tol = tol,
          rt_tol = rt_tol,
          has_rt_feature_col = has_rt_feature_col
        )
        full_anchor_match[tied_idx] <- anchor_match
      }

      idx_anchor_kept <- which(full_anchor_match)
      if (length(idx_anchor_kept) > 0L) {
        ord_ak <- list(fids[idx_anchor_kept], rks[idx_anchor_kept])
        if ("score_weighted_chemo" %in% names(df)) {
          ord_ak[[length(ord_ak) + 1L]] <- -.as_numeric_dedup(
            df$score_weighted_chemo[idx_anchor_kept]
          )
        }
        if ("candidate_score_pseudo_initial" %in% names(df)) {
          ord_ak[[length(ord_ak) + 1L]] <- -.as_numeric_dedup(
            df$candidate_score_pseudo_initial[idx_anchor_kept]
          )
        }
        ak_idx <- do.call(
          order,
          c(ord_ak, list(na.last = TRUE, method = "radix"))
        )
        idx_anchor_kept <- idx_anchor_kept[ak_idx]
      }
    }
  }

  # For groups where any tied row matched a cross-feature anchor, collapse
  # the tied group to only the matched anchor rows.
  if (length(idx_anchor_kept) > 0L) {
    in_anchor_grp <- logical(length(u_grp))
    in_anchor_grp[unique(grp_idx[idx_anchor_kept])] <- TRUE
    rem_idx <- which(!(in_anchor_grp[grp_idx] & !full_anchor_match))
  } else {
    rem_idx <- seq_len(n_rows)
  }

  # Count how many distinct tied groups require sampling and partition directly
  # by integer row indices to avoid materializing intermediate table slices.
  n_ps_rem <- n_per_score[rem_idx]
  idx_sample <- rem_idx[n_ps_rem > max_per_score]
  n_sampled_features <- if (length(idx_sample) > 0L) {
    length(unique(fids[idx_sample]))
  } else {
    0L
  }

  has_rt_col <- "candidate_structure_error_rt" %in% names(df)

  idx_untied <- rem_idx[n_ps_rem == 1L]
  idx_keep_remaining <- rem_idx[n_ps_rem > 1L & n_ps_rem <= max_per_score]

  # Sample only within each tied score group (feature_id, candidate_adduct, rank_final)
  if (length(idx_sample) > 0L) {
    ord_list <- list(fids[idx_sample])
    if (has_adduct_col) {
      ord_list[[length(ord_list) + 1L]] <- adds[idx_sample]
    }
    ord_list[[length(ord_list) + 1L]] <- rks[idx_sample]

    if ("candidate_score_similarity" %in% names(df)) {
      ord_list[[length(ord_list) + 1L]] <- -.as_numeric_dedup(
        df$candidate_score_similarity[idx_sample]
      )
    }
    if ("candidate_score_sirius_csi" %in% names(df)) {
      ord_list[[length(ord_list) + 1L]] <- -.as_numeric_dedup(
        df$candidate_score_sirius_csi[idx_sample]
      )
    }
    if ("candidate_score_sirius_confidence" %in% names(df)) {
      ord_list[[length(ord_list) + 1L]] <- -.as_numeric_dedup(
        df$candidate_score_sirius_confidence[idx_sample]
      )
    }
    if (has_rt_col) {
      rt_sub <- .as_numeric_dedup(df$candidate_structure_error_rt[idx_sample])
      ord_list[[length(ord_list) + 1L]] <- -as.integer(!is.na(rt_sub))
      ord_list[[length(ord_list) + 1L]] <- abs(rt_sub)
    }
    if ("cluster_consensus_promoted_from_anchor" %in% names(df)) {
      cc_sub <- df$cluster_consensus_promoted_from_anchor[idx_sample]
      ord_list[[length(ord_list) + 1L]] <- -as.integer(
        !is.na(cc_sub) & cc_sub
      )
    }
    if ("score_weighted_chemo" %in% names(df)) {
      ord_list[[length(ord_list) + 1L]] <- -.as_numeric_dedup(
        df$score_weighted_chemo[idx_sample]
      )
    }
    if ("candidate_score_pseudo_initial" %in% names(df)) {
      ord_list[[length(ord_list) + 1L]] <- -.as_numeric_dedup(
        df$candidate_score_pseudo_initial[idx_sample]
      )
    }
    if ("candidate_structure_error_mz" %in% names(df)) {
      mz_sub <- .as_numeric_dedup(df$candidate_structure_error_mz[idx_sample])
      ord_list[[length(ord_list) + 1L]] <- -as.integer(!is.na(mz_sub))
      ord_list[[length(ord_list) + 1L]] <- abs(mz_sub)
    }

    # Perform a single global order on the sampled row indices
    ord <- do.call(order, c(ord_list, list(na.last = TRUE, method = "radix")))
    idx_ns_ord <- idx_sample[ord]

    # Since idx_ns_ord is sorted by (feature_id, candidate_adduct, rank_final),
    # each tied group is a contiguous run. Compute within-group sequence in O(N).
    n_ns <- length(idx_ns_ord)
    f_ns <- fid_id[idx_ns_ord]
    a_ns <- add_id[idx_ns_ord]
    r_ns <- rk_id[idx_ns_ord]
    is_new_grp <- if (n_ns > 1L) {
      c(
        TRUE,
        f_ns[-1L] != f_ns[-n_ns] |
          a_ns[-1L] != a_ns[-n_ns] |
          r_ns[-1L] != r_ns[-n_ns]
      )
    } else {
      TRUE
    }
    idx_seq <- seq_len(n_ns)
    seq_in_group <- idx_seq - cummax(ifelse(is_new_grp, idx_seq, 1L)) + 1L
    idx_sampled <- idx_ns_ord[which(seq_in_group <= max_per_score)]
  } else {
    idx_sampled <- integer(0L)
  }

  idx_uk <- c(idx_untied, idx_keep_remaining)
  n_uk <- length(idx_uk)
  n_ak <- length(idx_anchor_kept)
  n_sm <- length(idx_sampled)
  comb_idx <- c(idx_uk, idx_anchor_kept, idx_sampled)

  notes_uk <- if ("annotation_note" %in% names(df) && n_uk > 0L) {
    as.character(df$annotation_note[idx_uk])
  } else {
    rep.int(NA_character_, n_uk)
  }
  merge_existing_note <- function(idx_vec, new_notes) {
    if (!"annotation_note" %in% names(df) || length(idx_vec) == 0L) {
      return(new_notes)
    }
    prev <- as.character(df$annotation_note[idx_vec])
    has_prev <- !is.na(prev) & nzchar(trimws(prev))
    if (any(has_prev)) {
      new_notes[has_prev] <- paste(
        prev[has_prev],
        new_notes[has_prev],
        sep = " | "
      )
    }
    new_notes
  }
  notes_ak <- if (n_ak > 0L) {
    merge_existing_note(
      idx_anchor_kept,
      rep.int(
        paste0(
          "Kept candidate matching best-supported InChIKey from sibling ",
          "feature with same neutral mass (different adduct)"
        ),
        n_ak
      )
    )
  } else {
    character(0L)
  }
  notes_sm <- if (n_sm > 0L) {
    merge_existing_note(
      idx_sampled,
      paste0(
        "Sampled ",
        max_per_score,
        " of ",
        n_per_score[idx_sampled],
        " tied candidates"
      )
    )
  } else {
    character(0L)
  }
  comb_note <- c(notes_uk, notes_ak, notes_sm)

  uk_present <- !is.na(notes_uk)
  if (any(uk_present)) {
    uk_non_na <- which(uk_present)
    uk_present[uk_non_na] <- nzchar(trimws(notes_uk[uk_non_na]))
  }
  comb_note_present <- c(uk_present, rep.int(TRUE, n_ak + n_sm))

  # Deduplicate explicitly by core identity columns + InChIKey when available
  if (has_ik_col && length(comb_idx) > 0L) {
    iks_all <- df$candidate_structure_inchikey_connectivity_layer
    u_f <- sort(u_fids, na.last = TRUE)
    u_a <- u_adds
    u_r <- sort(u_rks, na.last = TRUE)
    u_k <- unique(iks_all)

    f_id_all <- match(fids, u_f)
    r_id_all <- match(rks, u_r)
    k_id_all <- match(iks_all, u_k)

    f_id_c <- f_id_all[comb_idx]
    a_id_c <- add_id[comb_idx]
    r_id_c <- r_id_all[comb_idx]
    k_id_c <- k_id_all[comb_idx]
    note_p <- -as.integer(comb_note_present)

    ord_t <- order(f_id_c, r_id_c, note_p, na.last = TRUE, method = "radix")

    na_u <- max(1L, length(u_a))
    nr_u <- max(1L, length(u_r))
    nk_u <- max(1L, length(u_k))
    key <- (((as.numeric(f_id_c[ord_t] - 1L) *
      na_u +
      (a_id_c[ord_t] - 1L)) *
      nr_u +
      (r_id_c[ord_t] - 1L)) *
      nk_u) +
      k_id_c[ord_t]
    keep_ord <- ord_t[!duplicated(key)]
    final_idx <- comb_idx[keep_ord]
    final_note <- comb_note[keep_ord]
  } else {
    final_idx <- comb_idx
    final_note <- comb_note
  }

  keep_cols_df <- setdiff(
    names(df),
    c(
      ".n_per_score",
      "n_per_score",
      ".anchor_match",
      ".candidate_M",
      ".note_present",
      "annotation_note"
    )
  )
  df_result <- tidytable::as_tidytable(
    lapply(as.list(df)[keep_cols_df], `[`, final_idx)
  )
  if ("cluster_consensus_promoted_from_anchor" %in% names(df_result)) {
    cc_col <- df_result$cluster_consensus_promoted_from_anchor
    if (anyNA(cc_col)) {
      cc_col[is.na(cc_col)] <- FALSE
      data.table::set(
        df_result,
        j = "cluster_consensus_promoted_from_anchor",
        value = cc_col
      )
    }
  } else {
    data.table::set(
      df_result,
      j = "cluster_consensus_promoted_from_anchor",
      value = rep.int(FALSE, length(final_idx))
    )
  }

  annotation_notes_lookup <- tidytable::tidytable()
  has_note_idx <- which(!is.na(final_note))
  if (length(has_note_idx) > 0L) {
    note_key_cols <- intersect(
      c(
        "feature_id",
        "candidate_adduct",
        "candidate_structure_inchikey_connectivity_layer"
      ),
      names(df_result)
    )
    notes_list <- lapply(as.list(df_result)[note_key_cols], `[`, has_note_idx)
    notes_list[["annotation_note"]] <- final_note[has_note_idx]
    notes_sub <- tidytable::distinct(tidytable::as_tidytable(notes_list))
    if (anyDuplicated(as.data.frame(as.list(notes_sub)[note_key_cols])) == 0L) {
      annotation_notes_lookup <- notes_sub
    } else {
      annotation_notes_lookup <- notes_sub |>
        tidytable::summarize(
          annotation_note = paste(unique(annotation_note), collapse = " | "),
          .by = tidyselect::all_of(note_key_cols)
        )
    }
  }

  list(
    df = df_result,
    n_sampled_features = n_sampled_features,
    annotation_notes = annotation_notes_lookup
  )
}

#' Remove Compound Names from Results
#'
#' @description Internal helper to optionally remove compound names from
#'     all result tiers.
#'
#' @param results_list Named list with full, filtered, mini data frames
#' @param compounds_names Logical, if FALSE remove names
#'
#' @return Modified results list
#' @keywords internal
remove_compound_names <- function(results_list, compounds_names) {
  if (!compounds_names) {
    drop_name_col <- function(tbl) {
      if (is.null(tbl) || !"candidate_structure_name" %in% names(tbl)) {
        return(tbl)
      }
      keep <- setdiff(names(tbl), "candidate_structure_name")
      if (inherits(tbl, "tidytable")) {
        tidytable::as_tidytable(as.list(tbl)[keep])
      } else {
        tbl[, keep, drop = FALSE]
      }
    }
    results_list$mini <- drop_name_col(results_list$mini)
    results_list$filtered <- drop_name_col(results_list$filtered)
    results_list$full <- drop_name_col(results_list$full)
  }
  results_list
}

#' Coerce score columns to numeric
#'
#' @description Internal helper that normalizes score-like columns loaded as
#'     character values (e.g., from TSV/CSV inputs) before numeric operations.
#'
#' @param annot_table_wei_chemo Data frame with annotation scores
#'
#' @return Data frame with existing score columns coerced to numeric
#' @keywords internal
coerce_score_columns <- function(annot_table_wei_chemo) {
  score_columns <- c(
    "score_biological",
    "score_chemical",
    "score_weighted_bio",
    "score_weighted_chemo",
    "candidate_score_pseudo_initial",
    "candidate_score_similarity",
    "candidate_score_similarity_forward",
    "candidate_score_similarity_reverse",
    "candidate_score_sirius_csi",
    "candidate_score_sirius_confidence"
  )

  cols_to_convert <- intersect(score_columns, names(annot_table_wei_chemo))
  if (length(cols_to_convert) == 0L) {
    return(annot_table_wei_chemo)
  }

  needs_convert <- cols_to_convert[
    !vapply(
      as.list(annot_table_wei_chemo)[cols_to_convert],
      is.numeric,
      logical(1L)
    )
  ]
  if (
    length(needs_convert) == 0L && inherits(annot_table_wei_chemo, "tidytable")
  ) {
    return(annot_table_wei_chemo)
  }

  as_list <- as.list(annot_table_wei_chemo)
  as_list[needs_convert] <- lapply(as_list[needs_convert], .as_numeric_dedup)
  tidytable::as_tidytable(as_list)
}

#' Select the clean_chemo working columns
#'
#' @description Keeps only the columns needed by the clean_chemo ranking,
#'   filtering, consensus, and mini-taxonomy paths. The selector is driven by
#'   the shared column model so we drop wide text / unused metadata early while
#'   preserving the final output schema.
#'
#' @param df Annotation table after score coercion.
#'
#' @return A narrower annotation table with only pipeline-relevant columns.
#' @keywords internal
select_clean_chemo_working_columns <- function(df) {
  model <- columns_model()
  nms <- names(df)

  projection_cols <- unique(c(
    c("feature_id", "rt", "mz", "feature_rt", "feature_mz"),
    model$features_columns,
    model$features_calculated_columns,
    model$components_columns,
    model$candidates_calculated_columns,
    model$candidates_sirius_for_columns,
    model$candidates_sirius_str_columns,
    model$candidates_spectra_columns,
    model$candidates_structures_columns,
    model$rank_columns,
    model$score_columns,
    "candidate_score_pseudo_initial"
  ))

  prefix_cols <- c(
    nms[startsWith(nms, "candidate_structure_id_")],
    nms[startsWith(nms, "cluster_consensus_")],
    nms[startsWith(nms, "feature_pred_")]
  )

  keep <- intersect(unique(c(projection_cols, prefix_cols)), nms)
  if (identical(keep, nms) && inherits(df, "tidytable")) {
    return(df)
  }
  tidytable::as_tidytable(as.list(df)[keep])
}

#' Prepare ranked candidate tables for downstream tiers
#'
#' @param annot_table_wei_chemo Data frame with normalized score columns
#' @param minimal_ms1_bio Numeric threshold for biological score
#' @param minimal_ms1_chemo Numeric threshold for chemical score
#' @param minimal_ms1_condition Character filter mode ("OR" or "AND")
#' @param best_percentile Numeric percentile threshold
#' @param max_per_score Integer max candidates per score group
#' @param components_table Optional data frame with feature_id and component_id
#' @param enforce_cluster_consensus Logical, apply cluster-consensus promotion
#'     before sampling and percentile filtering
#'
#' @return Named list with ranked/percentile tables and candidate counts
#' @keywords internal
prepare_ranked_candidates <- function(
  annot_table_wei_chemo,
  minimal_ms1_bio,
  minimal_ms1_chemo,
  minimal_ms1_condition,
  best_percentile,
  max_per_score,
  components_table = NULL,
  enforce_cluster_consensus = TRUE
) {
  df_base <- filter_ms1_annotations(
    annot_table_wei_chemo = annot_table_wei_chemo,
    minimal_ms1_bio = minimal_ms1_bio,
    minimal_ms1_chemo = minimal_ms1_chemo,
    minimal_ms1_condition = minimal_ms1_condition
  )

  df_ranked <- rank_and_deduplicate(df_base)
  rm(df_base)

  # Cluster-consensus promotion is enabled by default for the candidate
  # ranking pipeline. The main clean_chemo workflow can disable it if a caller
  # needs the legacy behavior, but the promotion path is kept so consensus-
  # supported candidates survive sampling/percentile filtering when no stronger
  # local candidate exists.
  if (
    enforce_cluster_consensus &&
      !is.null(components_table) &&
      nrow(components_table) > 0L
  ) {
    df_ranked <- enforce_cluster_entity_consensus(
      df_ranked,
      components_table
    )
    log_debug("Applied cluster-level entity consensus filtering")
  }

  if (enforce_cluster_consensus) {
    df_ranked <- resolve_cross_rt_duplicate_candidates(df_ranked)
  }

  # Cross-feature M-anchor collapsing can work independently of cluster consensus.
  # It only requires rank-1 singleton anchors in the ranked candidates.
  apply_anchor_collapsing <- enforce_cluster_consensus

  sampling_result <- sample_candidates_per_group(
    df = df_ranked,
    max_per_score = max_per_score,
    seed = 42L,
    apply_anchor_collapsing = apply_anchor_collapsing
  )
  rm(df_ranked)

  df_ranked <- sampling_result$df
  df_percentile <- apply_percentile_filter(
    df = df_ranked,
    best_percentile = best_percentile
  )

  list(
    df_ranked = df_ranked,
    df_percentile = df_percentile,
    results_candidates = count_candidates(df_ranked, df_percentile),
    n_sampled_features = sampling_result$n_sampled_features,
    annotation_notes_lookup = sampling_result$annotation_notes
  )
}
