#' @title Filter high evidence only
#' `r lifecycle::badge("experimental")`
#'
#' @description Filters annotation candidates using independent analytical MS2
#'   qualification, biological/final score corroboration, MS1-only gating,
#'   quality thresholds (matched peaks, query spectral entropy, SIRIUS/spectral
#'   similarity), and retention time error tolerance with systematic offset
#'   diagnostics.
#'
#' @include validations_utils.R
#' @include logs_utils.R
#' @include validations_params.R
#'
#' @param df Data frame containing annotation results with score columns.
#' @param score_bio_min Numeric minimum biological score threshold (default:
#'   `DEFAULT_HE_SCORE_BIO_MIN`, `0.8`). Used for corroborated hits and opted-in
#'   MS1-only hits; not required for strong analytical MS2 matches. Range: 0-1.
#' @param score_ini_min Numeric minimum initial (pseudo) MS2 score threshold for
#'   analytical qualification (default: `DEFAULT_HE_SCORE_INITIAL_MIN`, `0.7`).
#'   Range: 0-1.
#' @param score_final_min Numeric minimum final weighted score threshold for
#'   corroborated hits (default: `DEFAULT_HE_SCORE_FINAL_MIN`, `0.75`). Range: 0-1.
#' @param error_rt_max Numeric maximum retention time error in minutes (default:
#'   `DEFAULT_HE_MAX_RT_ERROR_MIN`, `0.5`). Must be > 0.
#' @param confidence_sirius_min Numeric minimum SIRIUS confidence score
#'   threshold (default: `DEFAULT_HE_SCORE_SIRIUS_MIN`, `0.4`). Range: 0-1, or
#'   `NULL` to disable.
#' @param similarity_spectral_min Numeric minimum spectral similarity threshold
#'   (default: `DEFAULT_HE_SCORE_SPECTRAL_MIN`, `0.4`). Range: 0-1, or `NULL`
#'   to disable.
#' @param similarity_directional_min Numeric minimum forward or reverse
#'   directional spectral similarity for analytical MS2 qualification when
#'   overall similarity meets `similarity_spectral_min` (default:
#'   `DEFAULT_HE_SCORE_DIRECTIONAL_MIN`, `0.8`). Range: 0-1, or `NULL` to
#'   disable.
#' @param matched_peaks_min Numeric minimum count of matched MS2 fragment peaks
#'   (default: `DEFAULT_HE_SCORE_MIN_PEAKS`, `2L`). Must be >= 0, or `NULL`.
#' @param spectral_entropy_min Numeric minimum normalized query spectral entropy
#'   (default: `DEFAULT_HE_SPECTRAL_ENTROPY_MIN`, `0.1`). Applied when
#'   `feature_spectrum_entropy` is non-NA on MS2 candidates. Must be >= 0, or
#'   `NULL` to disable.
#' @param allow_ms1_only Logical flag controlling whether MS1-only candidates
#'   without MS2 spectral or SIRIUS evidence may pass solely via biological/final
#'   score (default: `DEFAULT_HE_ALLOW_MS1_ONLY`, `FALSE`).
#' @param rt_offset_correction Logical flag controlling opt-in shifting of
#'   candidate RT errors by the median MS2 RT offset before applying
#'   `error_rt_max` (default: `DEFAULT_HE_RT_OFFSET_CORRECTION`, `FALSE`).
#' @param context Optional character string to tag logs with a stage label
#'   (e.g., `"filtered"` or `"full"`). Defaults to `NULL` (no tag).
#'
#' @return Data frame containing retained high-evidence candidates with column
#'   `candidate_high_evidence_tier` (`"ms2_analytical"`, `"ms2_corroborated"`,
#'   or `"ms1_only"`) and attribute `"high_evidence_attrition"` containing
#'   per-gate counts.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' high_evi <- filter_high_evidence_only(
#'   df = annotations,
#'   context = "filtered"
#' )
#' }
filter_high_evidence_only <- function(
  df,
  score_bio_min = DEFAULT_HE_SCORE_BIO_MIN,
  score_ini_min = DEFAULT_HE_SCORE_INITIAL_MIN,
  score_final_min = DEFAULT_HE_SCORE_FINAL_MIN,
  error_rt_max = DEFAULT_HE_MAX_RT_ERROR_MIN,
  confidence_sirius_min = DEFAULT_HE_SCORE_SIRIUS_MIN,
  similarity_spectral_min = DEFAULT_HE_SCORE_SPECTRAL_MIN,
  similarity_directional_min = DEFAULT_HE_SCORE_DIRECTIONAL_MIN,
  matched_peaks_min = DEFAULT_HE_SCORE_MIN_PEAKS,
  spectral_entropy_min = DEFAULT_HE_SPECTRAL_ENTROPY_MIN,
  allow_ms1_only = DEFAULT_HE_ALLOW_MS1_ONLY,
  rt_offset_correction = DEFAULT_HE_RT_OFFSET_CORRECTION,
  context = NULL
) {
  ctx <- log_operation(
    "filter_high_evidence",
    n_input = nrow(df),
    context = context %||% "default"
  )

  validate_dataframe(df, param_name = "df", allow_empty = TRUE)
  .validate_high_evidence_args(
    score_bio_min = score_bio_min,
    score_ini_min = score_ini_min,
    score_final_min = score_final_min,
    error_rt_max = error_rt_max,
    confidence_sirius_min = confidence_sirius_min,
    similarity_spectral_min = similarity_spectral_min,
    similarity_directional_min = similarity_directional_min,
    matched_peaks_min = matched_peaks_min,
    spectral_entropy_min = spectral_entropy_min,
    allow_ms1_only = allow_ms1_only,
    rt_offset_correction = rt_offset_correction
  )

  if (nrow(df) == 0L) {
    log_warn("Empty data frame provided to filter")
    out <- tidytable::as_tidytable(df)
    if (!"candidate_high_evidence_tier" %in% names(out)) {
      out$candidate_high_evidence_tier <- character(0L)
    }
    attr(out, "high_evidence_attrition") <- .empty_high_evidence_attrition()
    return(out)
  }

  n_before <- nrow(df)
  df_src <- tidytable::as_tidytable(df)
  rm(df)

  tag <- if (!is.null(context) && nzchar(context)) {
    paste0("[", context, "] ")
  } else {
    ""
  }

  inh <- .inherit_consensus_anchor_scores(df_src)
  df_src <- inh$df_src
  prom_idx <- inh$prom_idx
  rm(inh)

  eval_res <- .evaluate_high_evidence_gates(
    df_src = df_src,
    score_bio_min = score_bio_min,
    score_ini_min = score_ini_min,
    score_final_min = score_final_min,
    error_rt_max = error_rt_max,
    confidence_sirius_min = confidence_sirius_min,
    similarity_spectral_min = similarity_spectral_min,
    similarity_directional_min = similarity_directional_min,
    matched_peaks_min = matched_peaks_min,
    spectral_entropy_min = spectral_entropy_min,
    allow_ms1_only = allow_ms1_only,
    rt_offset_correction = rt_offset_correction,
    tag = tag
  )

  keep <- eval_res$keep
  tier_vec <- eval_res$tier
  keep_idx <- which(keep)

  if (length(prom_idx) > 0L) {
    rec <- .reconcile_consensus_parent_rows(
      df_src = df_src,
      keep_idx = keep_idx,
      keep = keep,
      prom_idx = prom_idx,
      tier_vec = tier_vec
    )
    keep_idx <- rec$keep_idx
    tier_vec <- rec$tier_vec
  }

  data.table::set(df_src, j = "candidate_high_evidence_tier", value = tier_vec)
  df_filtered <- df_src[keep_idx, ]
  rm(df_src)

  n_after <- nrow(df_filtered)
  n_removed <- n_before - n_after
  attrition <- .finalize_high_evidence_attrition(
    attrition = eval_res$attrition,
    n_retained = n_after,
    tier_kept = df_filtered$candidate_high_evidence_tier
  )
  attr(df_filtered, "high_evidence_attrition") <- attrition

  .log_high_evidence_summary(
    tag = tag,
    n_before = n_before,
    n_after = n_after,
    n_removed = n_removed,
    attrition = attrition
  )

  log_complete(ctx, n_filtered = n_after, n_removed = n_removed)

  df_filtered
}

#' @noRd
.resolve_high_evidence_thresholds <- function(thresholds = NULL) {
  cfg <- if (is.list(thresholds)) thresholds else list()
  opt_val <- function(key, default) {
    if (key %in% names(cfg)) cfg[[key]] else default
  }
  peaks_val <- opt_val("matched_peaks", DEFAULT_HE_SCORE_MIN_PEAKS)
  if (!is.null(peaks_val)) {
    peaks_val <- as.integer(peaks_val)
  }
  list(
    score_bio_min = cfg$biological %||% DEFAULT_HE_SCORE_BIO_MIN,
    score_ini_min = cfg$initial %||% DEFAULT_HE_SCORE_INITIAL_MIN,
    score_final_min = cfg$final %||% DEFAULT_HE_SCORE_FINAL_MIN,
    error_rt_max = cfg$rt_error_max %||% DEFAULT_HE_MAX_RT_ERROR_MIN,
    confidence_sirius_min = opt_val("sirius", DEFAULT_HE_SCORE_SIRIUS_MIN),
    similarity_spectral_min = opt_val(
      "spectral",
      DEFAULT_HE_SCORE_SPECTRAL_MIN
    ),
    similarity_directional_min = opt_val(
      "directional",
      DEFAULT_HE_SCORE_DIRECTIONAL_MIN
    ),
    matched_peaks_min = peaks_val,
    spectral_entropy_min = opt_val(
      "spectral_entropy",
      DEFAULT_HE_SPECTRAL_ENTROPY_MIN
    ),
    allow_ms1_only = isTRUE(cfg$allow_ms1_only %||% DEFAULT_HE_ALLOW_MS1_ONLY),
    rt_offset_correction = isTRUE(
      cfg$rt_offset_correction %||% DEFAULT_HE_RT_OFFSET_CORRECTION
    )
  )
}

#' @noRd
.empty_high_evidence_attrition <- function() {
  list(
    n_input = 0L,
    n_retained = 0L,
    n_removed = 0L,
    n_failed_ms1_only_blocked = 0L,
    n_failed_ms1_only_high_bio = 0L,
    n_failed_primary_score = 0L,
    n_failed_zero_similarity = 0L,
    n_failed_sirius_or_spectral = 0L,
    n_failed_matched_peaks = 0L,
    n_failed_spectral_entropy = 0L,
    n_failed_rt_error = 0L,
    n_failed_rt_only = 0L,
    median_ms2_rt_offset_min = NA_real_,
    rt_offset_correction_applied = FALSE,
    n_tier_ms2_corroborated = 0L,
    n_tier_ms2_analytical = 0L,
    n_tier_ms1_only = 0L
  )
}

#' @noRd
.finalize_high_evidence_attrition <- function(
  attrition,
  n_retained,
  tier_kept
) {
  attrition$n_retained <- as.integer(n_retained)
  attrition$n_removed <- as.integer(attrition$n_input - n_retained)
  attrition$n_tier_ms2_corroborated <- sum(
    tier_kept == "ms2_corroborated",
    na.rm = TRUE
  )
  attrition$n_tier_ms2_analytical <- sum(
    tier_kept == "ms2_analytical",
    na.rm = TRUE
  )
  attrition$n_tier_ms1_only <- sum(tier_kept == "ms1_only", na.rm = TRUE)
  attrition
}

#' @noRd
.log_high_evidence_summary <- function(
  tag,
  n_before,
  n_after,
  n_removed,
  attrition
) {
  percent_removed <- round(100 * n_removed / n_before, 1)
  percent_retained <- round(100 * n_after / n_before, 1)
  log_info(
    "%sRemoved %d low-evidence candidates (%s%% of %d total)",
    tag,
    n_removed,
    percent_removed,
    n_before
  )
  log_info(
    paste0(
      "%sHigh-evidence gate attrition (retained=%d [%s%%]: ",
      "ms2_analytical=%d, ms2_corroborated=%d, ms1_only=%d; ",
      "blocked: ms1_only=%d [high_bio=%d], zero_sim=%d, primary=%d, ",
      "sirius_or_spectral=%d, matched_peaks=%d, entropy=%d, ",
      "rt_error=%d [rt_only=%d])"
    ),
    tag,
    n_after,
    percent_retained,
    attrition$n_tier_ms2_analytical,
    attrition$n_tier_ms2_corroborated,
    attrition$n_tier_ms1_only,
    attrition$n_failed_ms1_only_blocked,
    attrition$n_failed_ms1_only_high_bio,
    attrition$n_failed_zero_similarity,
    attrition$n_failed_primary_score,
    attrition$n_failed_sirius_or_spectral,
    attrition$n_failed_matched_peaks,
    attrition$n_failed_spectral_entropy,
    attrition$n_failed_rt_error,
    attrition$n_failed_rt_only
  )
}

#' @noRd
.validate_high_evidence_args <- function(
  score_bio_min,
  score_ini_min,
  score_final_min,
  error_rt_max,
  confidence_sirius_min,
  similarity_spectral_min,
  similarity_directional_min,
  matched_peaks_min,
  spectral_entropy_min,
  allow_ms1_only,
  rt_offset_correction
) {
  validate_numeric_range(
    score_bio_min,
    param_name = "score_bio_min",
    min_value = 0,
    max_value = 1
  )
  validate_numeric_range(
    score_ini_min,
    param_name = "score_ini_min",
    min_value = 0,
    max_value = 1
  )
  validate_numeric_range(
    score_final_min,
    param_name = "score_final_min",
    min_value = 0,
    max_value = 1
  )
  if (
    !is.numeric(error_rt_max) ||
      length(error_rt_max) != 1L ||
      is.na(error_rt_max) ||
      error_rt_max <= 0
  ) {
    cli::cli_abort(
      "RT error threshold must be positive (minutes)",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (!is.null(confidence_sirius_min)) {
    validate_numeric_range(
      confidence_sirius_min,
      param_name = "confidence_sirius_min",
      min_value = 0,
      max_value = 1
    )
  }
  if (!is.null(similarity_spectral_min)) {
    validate_numeric_range(
      similarity_spectral_min,
      param_name = "similarity_spectral_min",
      min_value = 0,
      max_value = 1
    )
  }
  if (!is.null(similarity_directional_min)) {
    validate_numeric_range(
      similarity_directional_min,
      param_name = "similarity_directional_min",
      min_value = 0,
      max_value = 1
    )
  }
  if (
    !is.null(matched_peaks_min) &&
      (!is.numeric(matched_peaks_min) ||
        length(matched_peaks_min) != 1L ||
        is.na(matched_peaks_min) ||
        matched_peaks_min < 0)
  ) {
    cli::cli_abort(
      "matched peaks threshold must be a non-negative number",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (
    !is.null(spectral_entropy_min) &&
      (!is.numeric(spectral_entropy_min) ||
        length(spectral_entropy_min) != 1L ||
        is.na(spectral_entropy_min) ||
        spectral_entropy_min < 0)
  ) {
    cli::cli_abort(
      "spectral_entropy_min must be a non-negative number or NULL",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  validate_logical(allow_ms1_only, param_name = "allow_ms1_only")
  validate_logical(rt_offset_correction, param_name = "rt_offset_correction")
}

#' @noRd
.inherit_consensus_anchor_scores <- function(df_src) {
  has_consensus_cols <- all(
    c(
      "cluster_consensus_promoted_from_anchor",
      "cluster_consensus_group_id",
      "cluster_consensus_anchor_feature_id",
      "rank_final"
    ) %in%
      names(df_src)
  )
  if (!has_consensus_cols) {
    return(list(df_src = df_src, prom_idx = integer(0L)))
  }

  grp_col <- df_src$cluster_consensus_group_id
  prom_col <- df_src$cluster_consensus_promoted_from_anchor
  rk_col <- df_src$rank_final
  is_cross_rt_prom <- if ("annotation_note" %in% names(df_src)) {
    notes_v <- as.character(df_src$annotation_note)
    !is.na(notes_v) &
      startsWith(notes_v, "Promoted to rank 1: cross-RT duplicate")
  } else {
    rep.int(FALSE, nrow(df_src))
  }
  prom_idx <- which(
    !is.na(grp_col) &
      !is.na(prom_col) &
      prom_col &
      !is_cross_rt_prom &
      !is.na(rk_col) &
      rk_col == 1L
  )
  if (length(prom_idx) == 0L) {
    return(list(df_src = df_src, prom_idx = prom_idx))
  }

  inherit_cols <- intersect(
    c(
      "score_biological",
      "candidate_score_pseudo_initial",
      "score_weighted_chemo",
      "candidate_structure_error_rt",
      "candidate_score_sirius_confidence",
      "candidate_similarity",
      "candidate_score_similarity",
      "candidate_score_similarity_forward",
      "candidate_score_similarity_reverse",
      "candidate_count_similarity_peaks_matched",
      "feature_spectrum_entropy",
      "candidate_spectrum_entropy",
      "candidate_adduct_origin",
      "candidate_annotation_level",
      "candidate_evidence_tier",
      "adduct_support",
      "annotation_note"
    ),
    names(df_src)
  )
  anchor_idx <- which(
    !is.na(grp_col) &
      !is.na(rk_col) &
      rk_col == 1L &
      df_src$feature_id == df_src$cluster_consensus_anchor_feature_id
  )
  if (length(inherit_cols) > 0L && length(anchor_idx) > 0L) {
    anchor_u_idx <- anchor_idx[!duplicated(grp_col[anchor_idx])]
    m_anc <- fastmatch::fmatch(grp_col[prom_idx], grp_col[anchor_u_idx])
    has_anc <- which(!is.na(m_anc))
    if (
      length(has_anc) > 0L &&
        "candidate_structure_inchikey_connectivity_layer" %in% names(df_src)
    ) {
      ik_col <- df_src$candidate_structure_inchikey_connectivity_layer
      p_ik <- ik_col[prom_idx[has_anc]]
      a_ik <- ik_col[anchor_u_idx[m_anc[has_anc]]]
      same_ik <- !is.na(p_ik) & !is.na(a_ik) & p_ik == a_ik
      has_anc <- has_anc[same_ik]
    }
    if (length(has_anc) > 0L) {
      cols <- as.list(df_src)
      p_sub <- prom_idx[has_anc]
      a_sub <- anchor_u_idx[m_anc[has_anc]]
      cols[inherit_cols] <- lapply(
        cols[inherit_cols],
        function(cur_v) {
          anc_v <- cur_v[a_sub]
          use_anc <- !is.na(anc_v)
          if (any(use_anc)) {
            cur_v[p_sub[use_anc]] <- anc_v[use_anc]
          }
          cur_v
        }
      )
      df_src <- tidytable::as_tidytable(cols)
    }
    prom_idx <- prom_idx[has_anc]
  }
  list(df_src = df_src, prom_idx = prom_idx)
}

#' @noRd
.evaluate_sirius_or_spectral <- function(
  n,
  score_ini,
  csim1,
  fwd_v,
  rev_v,
  sir_v,
  is_ms1_only,
  confidence_sirius_min,
  similarity_spectral_min,
  similarity_directional_min
) {
  has_sirius_cfg <- !is.null(confidence_sirius_min) && !is.null(sir_v)
  has_spectral_cfg <- !is.null(similarity_spectral_min) &&
    (!is.null(score_ini) || !is.null(csim1))

  if (has_sirius_cfg && has_spectral_cfg) {
    dir_floor <- similarity_directional_min %||%
      min(1, 2 * similarity_spectral_min)
    spec_pass <- rep.int(FALSE, n)
    if (!is.null(score_ini)) {
      spec_pass <- spec_pass |
        (!is.na(score_ini) & score_ini >= similarity_spectral_min)
    }
    if (!is.null(csim1)) {
      spec_pass <- spec_pass |
        (!is.na(csim1) & csim1 >= similarity_spectral_min)
    }
    if (!is.null(fwd_v)) {
      spec_pass <- spec_pass | (!is.na(fwd_v) & fwd_v >= dir_floor)
    }
    if (!is.null(rev_v)) {
      spec_pass <- spec_pass | (!is.na(rev_v) & rev_v >= dir_floor)
    }
    return(
      (!is.na(sir_v) & sir_v >= confidence_sirius_min) |
        spec_pass |
        is_ms1_only
    )
  }
  if (has_sirius_cfg) {
    return(is.na(sir_v) | sir_v >= confidence_sirius_min)
  }
  if (has_spectral_cfg) {
    spec_pass <- rep.int(FALSE, n)
    spec_na <- rep.int(TRUE, n)
    if (!is.null(score_ini)) {
      spec_pass <- spec_pass |
        (!is.na(score_ini) & score_ini >= similarity_spectral_min)
      spec_na <- spec_na & is.na(score_ini)
    }
    if (!is.null(csim1)) {
      spec_pass <- spec_pass |
        (!is.na(csim1) & csim1 >= similarity_spectral_min)
      spec_na <- spec_na & is.na(csim1)
    }
    return(spec_pass | spec_na)
  }
  rep.int(TRUE, n)
}

#' @noRd
.evaluate_rt_gate <- function(
  rt_err,
  has_ms2,
  error_rt_max,
  rt_offset_correction,
  tag,
  qual_ms2 = has_ms2
) {
  n <- length(has_ms2)
  if (is.null(rt_err)) {
    return(list(
      pass_rt = rep.int(TRUE, n),
      median_offset = NA_real_,
      corrected = FALSE
    ))
  }

  qual_rt_idx <- which(qual_ms2 & !is.na(rt_err) & is.finite(rt_err))
  ms2_rt_idx <- if (length(qual_rt_idx) >= 5L) {
    qual_rt_idx
  } else {
    which(has_ms2 & !is.na(rt_err) & is.finite(rt_err))
  }
  med_offset <- if (length(ms2_rt_idx) >= 5L) {
    stats::median(rt_err[ms2_rt_idx])
  } else {
    NA_real_
  }

  corrected <- FALSE
  eff_rt <- rt_err
  if (isTRUE(rt_offset_correction) && is.finite(med_offset)) {
    eff_rt <- rt_err - med_offset
    corrected <- TRUE
    log_info(
      "%sApplied median MS2 RT offset correction (%+.3f min across n=%d MS2 candidates)",
      tag,
      med_offset,
      length(ms2_rt_idx)
    )
  } else if (is.finite(med_offset) && abs(med_offset) >= 0.05) {
    n_dropped_raw <- sum(abs(rt_err[ms2_rt_idx]) > error_rt_max)
    if (n_dropped_raw > 0L || abs(med_offset) > 0.25 * error_rt_max) {
      log_warn(
        paste0(
          "%sDetected systematic MS2 RT offset of %+.3f min (n=%d MS2 candidates, ",
          "%d exceed error_rt_max=%.2f min); enable rt_offset_correction or recalibrate RT library"
        ),
        tag,
        med_offset,
        length(ms2_rt_idx),
        n_dropped_raw,
        error_rt_max
      )
    }
  }

  list(
    pass_rt = is.na(eff_rt) | abs(eff_rt) <= error_rt_max,
    median_offset = med_offset,
    corrected = corrected
  )
}

#' @noRd
.evaluate_high_evidence_gates <- function(
  df_src,
  score_bio_min,
  score_ini_min,
  score_final_min,
  error_rt_max,
  confidence_sirius_min,
  similarity_spectral_min,
  similarity_directional_min,
  matched_peaks_min,
  spectral_entropy_min,
  allow_ms1_only,
  rt_offset_correction,
  tag
) {
  num_col <- function(col_name) {
    if (!col_name %in% names(df_src)) {
      return(NULL)
    }
    x <- df_src[[col_name]]
    if (is.numeric(x)) x else .parse_numeric_vector(x)
  }

  n <- nrow(df_src)
  score_bio <- num_col("score_biological")
  score_ini <- num_col("candidate_score_pseudo_initial")
  score_fin <- num_col("score_weighted_chemo")
  rt_err <- num_col("candidate_structure_error_rt")
  csim1 <- num_col("candidate_score_similarity")
  csim2 <- num_col("candidate_similarity")
  fwd_v <- num_col("candidate_score_similarity_forward")
  rev_v <- num_col("candidate_score_similarity_reverse")
  sir_v <- num_col("candidate_score_sirius_confidence")
  pks_v <- num_col("candidate_count_similarity_peaks_matched")
  ent_v <- num_col("feature_spectrum_entropy")

  valid_sim <- rep.int(TRUE, n)
  for (v in list(score_ini, csim1, csim2)) {
    if (!is.null(v)) {
      valid_sim <- valid_sim & (is.na(v) | v > 0)
    }
  }

  has_ms2 <- rep.int(FALSE, n)
  for (v in list(score_ini, csim1, csim2, fwd_v, rev_v)) {
    if (!is.null(v)) {
      has_ms2 <- has_ms2 | (!is.na(v) & v > 0)
    }
  }
  has_sirius <- if (!is.null(sir_v)) {
    !is.na(sir_v) & sir_v > 0
  } else {
    rep.int(FALSE, n)
  }
  has_ms2_or_sirius <- has_ms2 | has_sirius
  is_ms1_only <- !has_ms2_or_sirius

  bio_high <- if (!is.null(score_bio)) {
    !is.na(score_bio) & score_bio >= score_bio_min
  } else {
    rep.int(FALSE, n)
  }
  fin_high <- if (!is.null(score_fin)) {
    !is.na(score_fin) & score_fin >= score_final_min
  } else {
    rep.int(FALSE, n)
  }
  ini_high <- if (!is.null(score_ini)) {
    !is.na(score_ini) & score_ini >= score_ini_min
  } else {
    rep.int(FALSE, n)
  }

  dir_high <- .compute_directional_qualification(
    n = n,
    score_ini = score_ini,
    csim1 = csim1,
    fwd_v = fwd_v,
    rev_v = rev_v,
    similarity_spectral_min = similarity_spectral_min,
    similarity_directional_min = similarity_directional_min
  )

  pass_analytical_ms2 <- has_ms2 & (ini_high | dir_high)
  pass_corroborated <- has_ms2_or_sirius & (bio_high | fin_high)
  pass_ms1_only <- if (isTRUE(allow_ms1_only)) {
    is_ms1_only & (bio_high | fin_high)
  } else {
    rep.int(FALSE, n)
  }
  pass_primary <- pass_analytical_ms2 | pass_corroborated | pass_ms1_only

  pass_sir_or_spec <- .evaluate_sirius_or_spectral(
    n = n,
    score_ini = score_ini,
    csim1 = csim1,
    fwd_v = fwd_v,
    rev_v = rev_v,
    sir_v = sir_v,
    is_ms1_only = is_ms1_only,
    confidence_sirius_min = confidence_sirius_min,
    similarity_spectral_min = similarity_spectral_min,
    similarity_directional_min = similarity_directional_min
  )

  pass_peaks <- if (!is.null(pks_v)) {
    if (!is.null(matched_peaks_min)) {
      is.na(pks_v) | (pks_v > 0 & pks_v >= matched_peaks_min)
    } else {
      is.na(pks_v) | pks_v > 0
    }
  } else {
    rep.int(TRUE, n)
  }

  pass_entropy <- if (
    !is.null(ent_v) &&
      !is.null(spectral_entropy_min) &&
      spectral_entropy_min > 0
  ) {
    (!has_ms2) | is.na(ent_v) | ent_v >= spectral_entropy_min
  } else {
    rep.int(TRUE, n)
  }

  rt_res <- .evaluate_rt_gate(
    rt_err = rt_err,
    has_ms2 = has_ms2,
    error_rt_max = error_rt_max,
    rt_offset_correction = rt_offset_correction,
    tag = tag,
    qual_ms2 = has_ms2 & pass_sir_or_spec & pass_peaks
  )
  pass_rt <- rt_res$pass_rt

  keep <- valid_sim &
    pass_primary &
    pass_sir_or_spec &
    pass_peaks &
    pass_entropy &
    pass_rt

  tier <- rep.int(NA_character_, n)
  tier[is_ms1_only] <- "ms1_only"
  tier[has_ms2_or_sirius & pass_analytical_ms2 & !pass_corroborated] <-
    "ms2_analytical"
  tier[has_ms2_or_sirius & pass_corroborated] <- "ms2_corroborated"
  tier[has_ms2_or_sirius & is.na(tier)] <- "ms2_analytical"

  ms1_blocked <- is_ms1_only & valid_sim & !isTRUE(allow_ms1_only)
  non_rt_ok <- valid_sim &
    pass_primary &
    pass_sir_or_spec &
    pass_peaks &
    pass_entropy

  attrition <- list(
    n_input = as.integer(n),
    n_retained = 0L,
    n_removed = 0L,
    n_failed_ms1_only_blocked = as.integer(sum(ms1_blocked)),
    n_failed_ms1_only_high_bio = as.integer(sum(
      ms1_blocked & (bio_high | fin_high)
    )),
    n_failed_primary_score = as.integer(
      sum(!ms1_blocked & valid_sim & !pass_primary)
    ),
    n_failed_zero_similarity = as.integer(sum(!valid_sim)),
    n_failed_sirius_or_spectral = as.integer(
      sum(!ms1_blocked & valid_sim & pass_primary & !pass_sir_or_spec)
    ),
    n_failed_matched_peaks = as.integer(sum(!pass_peaks)),
    n_failed_spectral_entropy = as.integer(sum(!pass_entropy)),
    n_failed_rt_error = as.integer(sum(!pass_rt)),
    n_failed_rt_only = as.integer(sum(non_rt_ok & !pass_rt)),
    median_ms2_rt_offset_min = rt_res$median_offset,
    rt_offset_correction_applied = isTRUE(rt_res$corrected),
    n_tier_ms2_corroborated = 0L,
    n_tier_ms2_analytical = 0L,
    n_tier_ms1_only = 0L
  )

  list(keep = keep, tier = tier, attrition = attrition)
}

#' @noRd
.compute_directional_qualification <- function(
  n,
  score_ini,
  csim1,
  fwd_v,
  rev_v,
  similarity_spectral_min,
  similarity_directional_min
) {
  if (is.null(similarity_directional_min)) {
    return(rep.int(FALSE, n))
  }
  dir_raw <- rep.int(FALSE, n)
  if (!is.null(fwd_v)) {
    dir_raw <- dir_raw | (!is.na(fwd_v) & fwd_v >= similarity_directional_min)
  }
  if (!is.null(rev_v)) {
    dir_raw <- dir_raw | (!is.na(rev_v) & rev_v >= similarity_directional_min)
  }
  spec_floor <- rep.int(TRUE, n)
  if (!is.null(similarity_spectral_min)) {
    if (!is.null(score_ini) && !is.null(csim1)) {
      spec_floor <- (is.na(score_ini) | score_ini >= similarity_spectral_min) &
        (is.na(csim1) | csim1 >= similarity_spectral_min)
    } else if (!is.null(score_ini)) {
      spec_floor <- is.na(score_ini) | score_ini >= similarity_spectral_min
    } else if (!is.null(csim1)) {
      spec_floor <- is.na(csim1) | csim1 >= similarity_spectral_min
    }
  }
  dir_raw & spec_floor
}

#' @noRd
.reconcile_consensus_parent_rows <- function(
  df_src,
  keep_idx,
  keep,
  prom_idx,
  tier_vec
) {
  grp_col <- df_src$cluster_consensus_group_id
  rk_col <- df_src$rank_final
  anchor_all_idx <- which(
    !is.na(grp_col) &
      !is.na(rk_col) &
      rk_col == 1L &
      df_src$feature_id == df_src$cluster_consensus_anchor_feature_id
  )
  anchor_pass_idx <- anchor_all_idx[keep[anchor_all_idx]]
  passing_groups <- unique(grp_col[anchor_pass_idx])
  prom_pass <- !is.na(fastmatch::fmatch(grp_col[prom_idx], passing_groups))
  keep_child_row_ids <- prom_idx[prom_pass]
  drop_child_row_ids <- prom_idx[!prom_pass]

  if (length(drop_child_row_ids) > 0L) {
    keep_idx <- keep_idx[is.na(fastmatch::fmatch(
      keep_idx,
      drop_child_row_ids
    ))]
  }
  if (length(keep_child_row_ids) > 0L) {
    add_back_ids <- keep_child_row_ids[is.na(fastmatch::fmatch(
      keep_child_row_ids,
      keep_idx
    ))]
    if (length(add_back_ids) > 0L) {
      anc_match <- fastmatch::fmatch(
        grp_col[add_back_ids],
        grp_col[anchor_pass_idx]
      )
      valid_anc <- !is.na(anc_match)
      if (any(valid_anc)) {
        anc_tiers <- tier_vec[anchor_pass_idx[anc_match[valid_anc]]]
        tier_vec[add_back_ids[valid_anc]] <- ifelse(
          is.na(anc_tiers),
          "ms2_corroborated",
          anc_tiers
        )
      }
      keep_idx <- c(keep_idx, add_back_ids)
    }
  }
  list(keep_idx = keep_idx, tier_vec = tier_vec)
}
