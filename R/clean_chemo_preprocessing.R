#' Validate data frame with feature_id column
#' @keywords internal
#' @noRd
.validate_features_dataframe <- function(tbl) {
  if (!is.data.frame(tbl)) {
    tima_abort(
      problem = "features_table and components_table must be data frames",
      class = c("tima_validation_error", "tima_error")
    )
  }
  if (!"feature_id" %in% names(tbl)) {
    tima_abort(
      problem = "features_table/components_table must contain feature_id column",
      class = c("tima_validation_error", "tima_error")
    )
  }
}


#' Validate Inputs for clean_chemo
#'
#' @description Internal helper to validate all input parameters for
#'     clean_chemo.
#'     Checks data types, ranges, and logical consistency.
#'
#' @include coerce_utils.R
#' @include errors_utils.R
#' @include parse_adduct.R
#' @include rank_candidates.R
#' @param annot_table_wei_chemo Data frame with annotations
#' @param candidates_final Integer >= 1
#' @param best_percentile Numeric (0-1)
#' @param minimal_ms1_bio Numeric (0-1)
#' @param minimal_ms1_chemo Numeric (0-1)
#' @param minimal_ms1_condition Character: "OR" or "AND"
#' @param compounds_names Logical
#' @param high_evidence Logical
#' @param remove_ties Logical
#' @param summarize Logical
#' @param max_per_score Integer
#'
#' @return NULL (stops execution if validation fails)
#' @keywords internal
validate_clean_chemo_inputs <- function(
  annot_table_wei_chemo,
  candidates_final,
  best_percentile,
  minimal_ms1_bio,
  minimal_ms1_chemo,
  minimal_ms1_condition,
  compounds_names,
  high_evidence,
  remove_ties,
  summarize,
  max_per_score,
  score_chemical_cla_kingdom,
  score_chemical_cla_superclass,
  score_chemical_cla_class,
  score_chemical_cla_parent,
  score_chemical_npc_pathway,
  score_chemical_npc_superclass,
  score_chemical_npc_class
) {
  if (!is.data.frame(annot_table_wei_chemo)) {
    tima_abort(
      problem = "annot_table_wei_chemo must be a data frame",
      class = c("tima_validation_error", "tima_error")
    )
  }

  # Basic required columns in annotation table
  required_cols <- c(
    "feature_id",
    "candidate_structure_inchikey_connectivity_layer",
    "score_biological",
    "score_chemical",
    "score_weighted_chemo",
    "candidate_score_pseudo_initial"
  )
  missing_cols <- setdiff(required_cols, names(annot_table_wei_chemo))
  if (length(missing_cols) > 0) {
    tima_abort(
      problem = paste0(
        "annot_table_wei_chemo missing required columns: ",
        paste(missing_cols, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error")
    )
  }

  .validate_param_specs(list(
    list(
      name = "candidates_final",
      value = candidates_final,
      rule = "positive_int_loose"
    ),
    list(
      name = "best_percentile",
      value = best_percentile,
      rule = "numeric_range",
      min = 0,
      max = 1
    ),
    list(
      name = "minimal_ms1_bio",
      value = minimal_ms1_bio,
      rule = "numeric_range",
      min = 0,
      max = 1
    ),
    list(
      name = "minimal_ms1_chemo",
      value = minimal_ms1_chemo,
      rule = "numeric_range",
      min = 0,
      max = 1
    ),
    list(
      name = "minimal_ms1_condition",
      value = minimal_ms1_condition,
      rule = "choice",
      choices = c("OR", "AND"),
      message = "minimal_ms1_condition must be 'OR' or 'AND', got: "
    ),
    list(
      name = "max_per_score",
      value = max_per_score,
      rule = "positive_int_loose"
    )
  ))

  logical_params <- list(
    compounds_names = compounds_names,
    high_evidence = high_evidence,
    remove_ties = remove_ties,
    summarize = summarize
  )

  is_valid_logical <- vapply(X = logical_params, FUN = is.logical, logical(1L))
  if (!all(is_valid_logical)) {
    invalid_params <- names(logical_params)[!is_valid_logical]
    tima_abort(
      problem = paste0(
        "Parameter(s) must be logical (TRUE/FALSE): ",
        paste(invalid_params, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error")
    )
  }

  weights <- list(
    score_chemical_cla_kingdom,
    score_chemical_cla_superclass,
    score_chemical_cla_class,
    score_chemical_cla_parent,
    score_chemical_npc_pathway,
    score_chemical_npc_superclass,
    score_chemical_npc_class
  )
  if (
    !all(vapply(
      X = weights,
      FUN = function(x) is.null(x) || is.numeric(x),
      logical(1L)
    ))
  ) {
    tima_abort(
      problem = "taxonomy weight parameters must be numeric when provided",
      class = c("tima_validation_error", "tima_error")
    )
  }
  weights_num <- unlist(
    weights[!vapply(X = weights, FUN = is.null, logical(1L))],
    use.names = FALSE
  )
  if (length(weights_num) > 0L && any(weights_num < 0 | weights_num > 1)) {
    tima_abort(
      problem = "taxonomy weights must be within [0,1]",
      class = c("tima_validation_error", "tima_error")
    )
  }

  invisible(NULL)
}

#' Filter MS1 Annotations by Score Thresholds
#'
#' @description Internal helper to filter MS1-only annotations based on
#'     biological and chemical score thresholds with OR/AND logic.
#'     When a feature has at least one quality MS2/SIRIUS candidate
#'     (similarity >= `DEFAULT_HE_SCORE_SPECTRAL_MIN` with matched peaks >=
#'     `DEFAULT_HE_SCORE_MIN_PEAKS`, or SIRIUS confidence >=
#'     `DEFAULT_HE_SCORE_SIRIUS_MIN`), all MS1-only candidates for that feature
#'     are dropped: quality MS2/SIRIUS evidence supersedes MS1. Features with
#'     only sub-threshold MS2 noise still retain passing MS1-only candidates.
#'
#' @param annot_table_wei_chemo Data frame with annotations
#' @param minimal_ms1_bio Numeric minimum biological score
#' @param minimal_ms1_chemo Numeric minimum chemical score
#' @param minimal_ms1_condition Character "OR" or "AND"
#'
#' @return Filtered data frame
#' @keywords internal
filter_ms1_annotations <- function(
  annot_table_wei_chemo,
  minimal_ms1_bio,
  minimal_ms1_chemo,
  minimal_ms1_condition
) {
  annot_table_wei_chemo <- tidytable::as_tidytable(annot_table_wei_chemo)
  n <- nrow(annot_table_wei_chemo)
  if (n == 0L) {
    return(annot_table_wei_chemo)
  }

  sb <- as.numeric(annot_table_wei_chemo$score_biological)
  sc <- as.numeric(annot_table_wei_chemo$score_chemical)
  data.table::set(annot_table_wei_chemo, j = "score_biological", value = sb)
  data.table::set(annot_table_wei_chemo, j = "score_chemical", value = sc)

  has_ms2 <- .has_ms2_evidence(annot_table_wei_chemo)
  qual_spec <- if (
    "candidate_score_similarity" %in% names(annot_table_wei_chemo)
  ) {
    sim_num <- .as_numeric_dedup(
      annot_table_wei_chemo$candidate_score_similarity
    )
    qs <- !is.na(sim_num) & sim_num >= DEFAULT_HE_SCORE_SPECTRAL_MIN
    if (
      "candidate_count_similarity_peaks_matched" %in%
        names(annot_table_wei_chemo)
    ) {
      pks_num <- .as_numeric_dedup(
        annot_table_wei_chemo$candidate_count_similarity_peaks_matched
      )
      qs <- qs & (is.na(pks_num) | pks_num >= DEFAULT_HE_SCORE_MIN_PEAKS)
    }
    qs
  } else {
    has_ms2
  }
  qual_sir <- if (
    "candidate_score_sirius_confidence" %in% names(annot_table_wei_chemo)
  ) {
    sir_num <- .as_numeric_dedup(
      annot_table_wei_chemo$candidate_score_sirius_confidence
    )
    !is.na(sir_num) & sir_num >= DEFAULT_HE_SCORE_SIRIUS_MIN
  } else {
    rep.int(FALSE, n)
  }
  qual_spec[is.na(qual_spec)] <- FALSE
  qual_sir[is.na(qual_sir)] <- FALSE
  qual_ms2 <- has_ms2 & (qual_spec | qual_sir)

  bio_ok <- !is.na(sb) & (sb >= minimal_ms1_bio)
  chemo_ok <- !is.na(sc) & (sc >= minimal_ms1_chemo)
  ms1_ok <- if (minimal_ms1_condition == "OR") {
    bio_ok | chemo_ok
  } else {
    bio_ok & chemo_ok
  }

  if ("feature_id" %in% names(annot_table_wei_chemo) && any(qual_ms2)) {
    fids_with_qual_ms2 <- unique(annot_table_wei_chemo$feature_id[qual_ms2])
    feat_has_qual_ms2 <- !is.na(fastmatch::fmatch(
      annot_table_wei_chemo$feature_id,
      fids_with_qual_ms2
    ))
    ms1_ok <- ms1_ok & !feat_has_qual_ms2
  }

  keep <- has_ms2 | ms1_ok
  if (all(keep)) {
    return(annot_table_wei_chemo)
  }
  annot_table_wei_chemo[keep, , drop = FALSE]
}

rank_and_deduplicate <- function(df) {
  # === Ranking Pipeline ===
  # This function assigns rank_initial and rank_final based on different evidence.
  #
  # rank_initial: Based on spectral score only (candidate_score_pseudo_initial)
  #   - For MS1-only filtering (MS1-only candidates must meet minimum thresholds)
  #   - Used to separate MS1-only vs MS2 evidence
  #
  # rank_final: Based on combined score (score_final = bio+chem+spec)
  #   - PRIMARY ranking used for candidate selection
  #   - Combines all evidence into ONE clear score
  #   - Mathematically sound: highest combined score = best candidate

  if (nrow(df) == 0L) {
    df <- tidytable::as_tidytable(df)
    if (!("rank_initial" %in% names(df))) {
      df$rank_initial <- integer()
    }
    if (!("rank_final" %in% names(df))) {
      df$rank_final <- integer()
    }
    return(df)
  }

  # === Coerce all score columns to numeric ===
  score_cols <- c(
    "score_final",
    "candidate_score_pseudo_initial",
    "candidate_score_similarity",
    "candidate_score_similarity_forward",
    "candidate_score_similarity_reverse",
    "score_biological",
    "score_chemical"
  )

  df <- tidytable::as_tidytable(df)
  n_df <- nrow(df)
  df_names <- names(df)
  data.table::set(
    df,
    j = score_cols,
    value = lapply(
      score_cols,
      function(col) {
        if (col %in% df_names) {
          .as_numeric_dedup(df[[col]])
        } else {
          rep(NA_real_, n_df)
        }
      }
    )
  )

  if (!("candidate_adduct_match_mode" %in% df_names)) {
    data.table::set(
      df,
      j = "candidate_adduct_match_mode",
      value = rep(NA_character_, n_df)
    )
  }

  # Compute rank_final (min_rank on combined score) and deduplicate per
  # (feature_id, candidate_structure_inchikey_connectivity_layer), keeping each
  # structure's best-scoring row in original row order.
  df_result <- rank_candidates(df)

  # Compute rank_initial (dense_rank on spectral score) per feature_id
  fids <- df_result$feature_id
  u_fids <- unique(fids)
  fid_id <- fastmatch::fmatch(fids, u_fids)
  si <- .parse_numeric_vector(df_result$candidate_score_pseudo_initial)
  n_res <- nrow(df_result)

  valid <- !is.na(si)
  rk_init <- rep.int(NA_integer_, n_res)
  if (any(valid)) {
    v_idx <- which(valid)
    g <- fid_id[v_idx]
    v <- -si[v_idx]
    ord <- order(g, v, method = "radix")
    g_o <- g[ord]
    v_o <- v[ord]
    m <- length(ord)
    if (m == 1L) {
      rk_init[v_idx[ord]] <- 1L
    } else {
      new_g <- c(TRUE, g_o[-1L] != g_o[-m])
      new_v <- new_g | c(TRUE, v_o[-1L] != v_o[-m])
      cs <- cumsum(as.integer(new_v))
      g_start_cs <- cummax(ifelse(new_g, cs, 1L))
      rk_init[v_idx[ord]] <- cs - g_start_cs + 1L
    }
  }
  data.table::set(df_result, j = "rank_initial", value = rk_init)

  df_result
}

#' Apply Percentile Filter
#'
#' @description Internal helper to filter candidates by percentile threshold
#'     within each feature while preserving the top-ranked candidate and any
#'     cluster-consensus-promoted rows that remain the best coherent option.
#'
#' @param df Data frame with ranked annotations
#' @param best_percentile Numeric percentile threshold (0-1)
#'
#' @return Filtered data frame
#' @keywords internal
apply_percentile_filter <- function(df, best_percentile) {
  if (nrow(df) == 0L) {
    return(df)
  }
  df <- tidytable::as_tidytable(df)
  swc <- as.numeric(df$score_weighted_chemo)
  data.table::set(df, j = "score_weighted_chemo", value = swc)

  fids <- df$feature_id
  u_fids <- unique(fids)
  fid_id <- fastmatch::fmatch(fids, u_fids)

  valid <- !is.na(swc)
  score_max <- rep.int(-Inf, length(u_fids))
  if (any(valid)) {
    v_idx <- which(valid)
    g <- fid_id[v_idx]
    v <- -swc[v_idx]
    ord <- order(g, v, method = "radix")
    first_in_g <- ord[!duplicated(g[ord])]
    score_max[fid_id[v_idx[first_in_g]]] <- swc[v_idx[first_in_g]]
  }

  row_max <- score_max[fid_id]
  keep <- (!is.na(swc) & swc >= best_percentile * row_max)
  if ("rank_final" %in% names(df)) {
    rf <- df$rank_final
    keep <- keep | (!is.na(rf) & rf == 1L)
  }
  if ("cluster_consensus_promoted_from_anchor" %in% names(df)) {
    cc <- df$cluster_consensus_promoted_from_anchor
    keep <- keep | (!is.na(cc) & cc)
  }

  if (all(keep)) {
    return(tidytable::as_tidytable(as.list(df)))
  }

  df[keep, , drop = FALSE]
}

#' Count Evaluated and Best Candidates
#'
#' @description Internal helper to count candidates before and after
#'     percentile filtering.
#'
#' @param df_ranked Data frame with all ranked candidates
#' @param df_percentile Data frame with percentile-filtered candidates
#'
#' @return Data frame with feature_id, candidates_evaluated, candidates_best
#' @keywords internal
count_candidates <- function(df_ranked, df_percentile) {
  fids_eval <- df_ranked$feature_id
  u_fids <- unique(fids_eval)
  if (length(u_fids) == 0L) {
    return(tidytable::tidytable(
      feature_id = character(),
      candidates_evaluated = integer(),
      candidates_best = integer()
    ))
  }
  n_eval <- tabulate(
    fastmatch::fmatch(fids_eval, u_fids),
    nbins = length(u_fids)
  )
  fids_best <- df_percentile$feature_id
  idx_best <- fastmatch::fmatch(fids_best, u_fids, nomatch = 0L)
  n_best <- tabulate(idx_best[idx_best > 0L], nbins = length(u_fids))
  n_best[n_best == 0L] <- NA_integer_

  tidytable::tidytable(
    feature_id = u_fids,
    candidates_evaluated = n_eval,
    candidates_best = n_best
  )
}

#' Compute Weighted ClassyFire Taxonomy
#'
#' @description Internal helper to compute weighted scores for all ClassyFire
#'     levels and select the best one.
#'
#' @param df_pred_tax Data frame with predicted taxonomy scores
#' @param weights List of taxonomy weights
#'
#' @return Data frame with selected ClassyFire label and score
#' @keywords internal
compute_classyfire_taxonomy <- function(df_pred_tax, weights) {
  n <- nrow(df_pred_tax)
  if (n == 0L) {
    return(tidytable::tidytable(
      feature_id = character(0L),
      label_classyfire_predicted = character(0L),
      score_classyfire = numeric(0L)
    ))
  }

  # Normalize weight inputs: ensure numeric scalar defaults to 0 when NULL or non-numeric
  w_cla_kin <- as.numeric(weights$w_cla_kin %||% 0)
  w_cla_sup <- as.numeric(weights$w_cla_sup %||% 0)
  w_cla_cla <- as.numeric(weights$w_cla_cla %||% 0)
  w_cla_par <- as.numeric(weights$w_cla_par %||% 0)

  v_kin <- df_pred_tax$feature_pred_tax_cla_01kin_val
  v_sup <- df_pred_tax$feature_pred_tax_cla_02sup_val
  v_cla <- df_pred_tax$feature_pred_tax_cla_03cla_val
  v_par <- df_pred_tax$feature_pred_tax_cla_04dirpar_val

  s_kin <- .as_numeric_dedup(df_pred_tax$feature_pred_tax_cla_01kin_score)
  s_sup <- .as_numeric_dedup(df_pred_tax$feature_pred_tax_cla_02sup_score)
  s_cla <- .as_numeric_dedup(df_pred_tax$feature_pred_tax_cla_03cla_score)
  s_par <- .as_numeric_dedup(df_pred_tax$feature_pred_tax_cla_04dirpar_score)

  ws_kin <- s_kin * w_cla_kin
  ws_kin[is.na(v_kin) | v_kin == "notClassified"] <- NA_real_
  ws_sup <- s_sup * w_cla_sup
  ws_sup[is.na(v_sup) | v_sup == "notClassified"] <- NA_real_
  ws_cla <- s_cla * w_cla_cla
  ws_cla[is.na(v_cla) | v_cla == "notClassified"] <- NA_real_
  ws_par <- s_par * w_cla_par
  ws_par[is.na(v_par) | v_par == "notClassified"] <- NA_real_

  max_ws <- pmax(ws_kin, ws_sup, ws_cla, ws_par, na.rm = TRUE)

  label <- rep(NA_character_, n)
  score <- rep(NA_real_, n)

  m_kin <- !is.na(ws_kin) & ws_kin == max_ws
  label[m_kin] <- v_kin[m_kin]
  score[m_kin] <- s_kin[m_kin]

  m_sup <- !is.na(ws_sup) & ws_sup == max_ws
  label[m_sup] <- v_sup[m_sup]
  score[m_sup] <- s_sup[m_sup]

  m_cla <- !is.na(ws_cla) & ws_cla == max_ws
  label[m_cla] <- v_cla[m_cla]
  score[m_cla] <- s_cla[m_cla]

  m_par <- !is.na(ws_par) & ws_par == max_ws
  label[m_par] <- v_par[m_par]
  score[m_par] <- s_par[m_par]

  keep <- !is.na(label) & label != "notClassified"
  tidytable::tidytable(
    feature_id = df_pred_tax$feature_id[keep],
    label_classyfire_predicted = label[keep],
    score_classyfire = score[keep]
  ) |>
    tidytable::distinct()
}

#' Compute Weighted NPClassifier Taxonomy
#'
#' @description Internal helper to compute weighted scores for all NPClassifier
#'     levels and select the best one.
#'
#' @param df_pred_tax Data frame with predicted taxonomy scores
#' @param weights List of taxonomy weights
#'
#' @return Data frame with selected NPClassifier label and score
#' @keywords internal
compute_npclassifier_taxonomy <- function(df_pred_tax, weights) {
  n <- nrow(df_pred_tax)
  if (n == 0L) {
    return(tidytable::tidytable(
      feature_id = character(0L),
      label_npclassifier_predicted = character(0L),
      score_npclassifier = numeric(0L)
    ))
  }

  # Normalize weight inputs: ensure numeric scalar defaults to 0 when NULL or non-numeric
  w_npc_pat <- as.numeric(weights$w_npc_pat %||% 0)
  w_npc_sup <- as.numeric(weights$w_npc_sup %||% 0)
  w_npc_cla <- as.numeric(weights$w_npc_cla %||% 0)

  v_pat <- df_pred_tax$feature_pred_tax_npc_01pat_val
  v_sup <- df_pred_tax$feature_pred_tax_npc_02sup_val
  v_cla <- df_pred_tax$feature_pred_tax_npc_03cla_val

  s_pat <- .as_numeric_dedup(df_pred_tax$feature_pred_tax_npc_01pat_score)
  s_sup <- .as_numeric_dedup(df_pred_tax$feature_pred_tax_npc_02sup_score)
  s_cla <- .as_numeric_dedup(df_pred_tax$feature_pred_tax_npc_03cla_score)

  ws_pat <- s_pat * w_npc_pat
  ws_pat[is.na(v_pat) | v_pat == "notClassified"] <- NA_real_
  ws_sup <- s_sup * w_npc_sup
  ws_sup[is.na(v_sup) | v_sup == "notClassified"] <- NA_real_
  ws_cla <- s_cla * w_npc_cla
  ws_cla[is.na(v_cla) | v_cla == "notClassified"] <- NA_real_

  max_ws <- pmax(ws_pat, ws_sup, ws_cla, na.rm = TRUE)

  label <- rep(NA_character_, n)
  score <- rep(NA_real_, n)

  m_pat <- !is.na(ws_pat) & ws_pat == max_ws
  label[m_pat] <- v_pat[m_pat]
  score[m_pat] <- s_pat[m_pat]

  m_sup <- !is.na(ws_sup) & ws_sup == max_ws
  label[m_sup] <- v_sup[m_sup]
  score[m_sup] <- s_sup[m_sup]

  m_cla <- !is.na(ws_cla) & ws_cla == max_ws
  label[m_cla] <- v_cla[m_cla]
  score[m_cla] <- s_cla[m_cla]

  keep <- !is.na(label) & label != "notClassified"
  tidytable::tidytable(
    feature_id = df_pred_tax$feature_id[keep],
    label_npclassifier_predicted = label[keep],
    score_npclassifier = score[keep]
  ) |>
    tidytable::distinct()
}

#' Compute neutral mass (M) per candidate row
#'
#' @description Vectorised, silent wrapper around
#'     \code{\link{calculate_mass_of_m}} used to build a cross-adduct
#'     propagation key. Returns \code{NA_real_} for any row whose adduct or
#'     m/z cannot be parsed / converted, so callers can safely \code{round()}
#'     the result.
#'
#' @param mz Numeric vector of feature m/z values
#' @param adduct_string Character vector of adduct strings, same length as mz
#'
#' @return Numeric vector of neutral masses, NA where conversion failed
#' @keywords internal
compute_candidate_M <- function(mz, adduct_string) {
  n <- length(mz)
  if (n == 0L) {
    return(numeric(0))
  }
  mz_num <- .as_numeric_dedup(mz)
  out <- rep(NA_real_, n)

  usable_idx <- which(
    !is.na(mz_num) &
      is.finite(mz_num) &
      mz_num > 0 &
      !is.na(adduct_string) &
      nzchar(adduct_string)
  )
  if (length(usable_idx) == 0L) {
    return(out)
  }

  add_sub <- adduct_string[usable_idx]
  u_add <- unique(add_sub)
  add_id <- fastmatch::fmatch(add_sub, u_add)

  p_mat <- .with_quiet_adduct_parse(vapply(
    u_add,
    function(add) {
      p <- parse_adduct(add)
      if (is.null(p) || all(p == 0)) {
        c(NA_real_, NA_real_, NA_real_, NA_real_, NA_real_)
      } else {
        c(
          as.numeric(p[["n_charges"]]),
          as.numeric(p[["n_mer"]]),
          as.numeric(p[["n_iso"]]) * ISOTOPE_MASS_SHIFT_DALTONS,
          as.numeric(p[["los_add_clu"]]),
          as.numeric(p[["n_charges"]] * p[["charge"]]) * ELECTRON_MASS_DALTONS
        )
      }
    },
    numeric(5L)
  ))

  nc_u <- p_mat[1L, ]
  valid_add <- !is.na(nc_u[add_id])
  if (!any(valid_add)) {
    return(out)
  }

  v_idx <- usable_idx[valid_add]
  v_aid <- add_id[valid_add]
  m_vec <- (nc_u[v_aid] *
    mz_num[v_idx] -
    p_mat[3L, v_aid] -
    p_mat[4L, v_aid] +
    p_mat[5L, v_aid]) /
    p_mat[2L, v_aid]
  m_vec[!is.finite(m_vec) | m_vec == 0] <- NA_real_
  out[v_idx] <- m_vec
  out
}

#' Detect per-row MS2 evidence (spectral similarity or SIRIUS CSI/confidence)
#' @keywords internal
.has_ms2_evidence <- function(df, sim_vec = NULL) {
  n <- nrow(df)
  nms <- names(df)
  sim <- sim_vec %||%
    if ("candidate_score_similarity" %in% nms) {
      .parse_numeric_vector(df$candidate_score_similarity)
    } else {
      NULL
    }
  has_ms2 <- if (!is.null(sim)) {
    !is.na(sim) & sim > 0
  } else {
    rep.int(FALSE, n)
  }
  if ("candidate_score_sirius_csi" %in% nms) {
    has_ms2 <- has_ms2 | !is.na(df$candidate_score_sirius_csi)
  }
  if ("candidate_score_sirius_confidence" %in% nms) {
    conf <- .parse_numeric_vector(df$candidate_score_sirius_confidence)
    has_ms2 <- has_ms2 | (!is.na(conf) & conf > 0)
  }
  has_ms2
}

#' Reorder rows of a tidytable column-by-column to avoid full-table copies
#' @keywords internal
#' @noRd
.reorder_tidytable_in_place <- function(df, ord) {
  out <- tidytable::as_tidytable(as.list(df))
  for (col_nm in names(out)) {
    data.table::set(out, j = col_nm, value = out[[col_nm]][ord])
  }
  out
}

#' Check whether selected key columns have duplicate rows without CHARSXP paste
#' @keywords internal
#' @noRd
.has_duplicate_key_rows <- function(tbl, cols) {
  if (nrow(tbl) <= 1L || length(cols) == 0L) {
    return(FALSE)
  }
  anyDuplicated(tidytable::as_tidytable(as.list(tbl)[cols])) > 0L
}
