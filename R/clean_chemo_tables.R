#' @include clean_chemo_candidates.R
NULL

#' Build mini-tier taxonomy table
#'
#' @param df_percentile Percentile-filtered candidate table
#' @param score_chemical_cla_kingdom ClassyFire kingdom weight
#' @param score_chemical_cla_superclass ClassyFire superclass weight
#' @param score_chemical_cla_class ClassyFire class weight
#' @param score_chemical_cla_parent ClassyFire direct parent weight
#' @param score_chemical_npc_pathway NPClassifier pathway weight
#' @param score_chemical_npc_superclass NPClassifier superclass weight
#' @param score_chemical_npc_class NPClassifier class weight
#' @param df_reported Optional table of the structures reported in the mini
#'     tier, one row per feature. The structure labels of these features are
#'     those of the reported structure, not of a better scored candidate that
#'     is not reported.
#'
#' @return Mini-tier taxonomy table keyed by feature_id
#' @keywords internal
build_mini_taxonomy_table <- function(
  df_percentile,
  score_chemical_cla_kingdom,
  score_chemical_cla_superclass,
  score_chemical_cla_class,
  score_chemical_cla_parent,
  score_chemical_npc_pathway,
  score_chemical_npc_superclass,
  score_chemical_npc_class,
  df_reported = NULL
) {
  if (!"score_weighted_chemo" %in% names(df_percentile)) {
    df_percentile$score_weighted_chemo <- NA_real_
  }
  required_tax_cols <- c(
    "candidate_structure_tax_cla_04dirpar",
    "candidate_structure_tax_cla_03cla",
    "candidate_structure_tax_cla_02sup",
    "candidate_structure_tax_cla_01kin",
    "candidate_structure_tax_npc_03cla",
    "candidate_structure_tax_npc_02sup",
    "candidate_structure_tax_npc_01pat"
  )
  missing_tax_cols <- setdiff(required_tax_cols, names(df_percentile))
  n_pct <- nrow(df_percentile)
  required_pred_tax_cols <- c(
    "feature_pred_tax_cla_01kin_val",
    "feature_pred_tax_cla_01kin_score",
    "feature_pred_tax_cla_02sup_val",
    "feature_pred_tax_cla_02sup_score",
    "feature_pred_tax_cla_03cla_val",
    "feature_pred_tax_cla_03cla_score",
    "feature_pred_tax_cla_04dirpar_val",
    "feature_pred_tax_cla_04dirpar_score",
    "feature_pred_tax_npc_01pat_val",
    "feature_pred_tax_npc_01pat_score",
    "feature_pred_tax_npc_02sup_val",
    "feature_pred_tax_npc_02sup_score",
    "feature_pred_tax_npc_03cla_val",
    "feature_pred_tax_npc_03cla_score"
  )
  missing_pred_tax_cols <- setdiff(required_pred_tax_cols, names(df_percentile))
  if (length(missing_tax_cols) > 0L || length(missing_pred_tax_cols) > 0L) {
    pct_list <- as.list(df_percentile)
    missing_char_cols <- c(
      missing_tax_cols,
      grep("_val$", missing_pred_tax_cols, value = TRUE)
    )
    missing_num_cols <- grep("_score$", missing_pred_tax_cols, value = TRUE)
    if (length(missing_char_cols) > 0L) {
      pct_list[missing_char_cols] <- list(rep.int(NA_character_, n_pct))
    }
    if (length(missing_num_cols) > 0L) {
      pct_list[missing_num_cols] <- list(rep.int(NA_real_, n_pct))
    }
    df_percentile <- tidytable::as_tidytable(pct_list)
  }

  normalize_tax_label_dedup <- function(x) {
    x_chr <- if (is.character(x)) x else as.character(x)
    u <- unique(x_chr)
    u_trim <- trimws(u)
    u_trim[
      u_trim %in% c("", "notClassified", "empty", "N/A", "null")
    ] <- NA_character_
    idx <- .fast_match(x_chr, u)
    u_trim[idx]
  }

  coalesce_tax_labels <- function(df, cols) {
    Reduce(
      function(out, col) {
        rem <- which(is.na(out))
        if (length(rem) > 0L) {
          vals <- normalize_tax_label_dedup(df[[col]][rem])
          ok <- !is.na(vals)
          if (any(ok)) {
            out[rem[ok]] <- vals[ok]
          }
        }
        out
      },
      cols,
      init = rep(NA_character_, nrow(df))
    )
  }

  fids <- df_percentile$feature_id
  u_fids <- unique(fids)
  n_u <- length(u_fids)
  fid_id <- match(fids, u_fids)

  has_ik_row <- !is.na(
    df_percentile$candidate_structure_inchikey_connectivity_layer
  )
  fids_with_ik <- unique(fid_id[has_ik_row])
  has_ik_u <- logical(n_u)
  has_ik_u[fids_with_ik[!is.na(fids_with_ik)]] <- TRUE

  structure_labels <- function(df) {
    if (!"score_weighted_chemo" %in% names(df)) {
      df$score_weighted_chemo <- NA_real_
    }
    df_cols <- names(df)
    list(
      fid_id = match(df$feature_id, u_fids),
      cla = coalesce_tax_labels(
        df,
        intersect(
          c(
            "candidate_structure_tax_cla_04dirpar",
            "candidate_structure_tax_cla_03cla",
            "candidate_structure_tax_cla_02sup",
            "candidate_structure_tax_cla_01kin"
          ),
          df_cols
        )
      ),
      npc = coalesce_tax_labels(
        df,
        intersect(
          c(
            "candidate_structure_tax_npc_03cla",
            "candidate_structure_tax_npc_02sup",
            "candidate_structure_tax_npc_01pat"
          ),
          df_cols
        )
      ),
      score = .parse_numeric_vector(df$score_weighted_chemo)
    )
  }
  str_labels <- structure_labels(df_percentile)
  if (!is.null(df_reported) && nrow(df_reported) > 0L) {
    reported <- structure_labels(df_reported)
    others <- !str_labels$fid_id %in% reported$fid_id
    str_labels <- Map(function(x, y) c(x[others], y), str_labels, reported)
  }
  str_fid_id <- str_labels$fid_id
  label_cla_str <- str_labels$cla
  label_npc_str <- str_labels$npc
  sc_chemo <- str_labels$score

  # Best structure label per feature (highest score_weighted_chemo wins)
  label_cla_str_u <- rep(NA_character_, n_u)
  score_cla_str_u <- rep(NA_real_, n_u)
  idx_cla <- which(!is.na(label_cla_str))
  if (length(idx_cla) > 0L) {
    ord_cla <- idx_cla[
      order(-sc_chemo[idx_cla], na.last = TRUE, method = "radix")
    ]
    keep_cla <- ord_cla[!duplicated(str_fid_id[ord_cla])]
    u_idx_cla <- str_fid_id[keep_cla]
    label_cla_str_u[u_idx_cla] <- label_cla_str[keep_cla]
    score_cla_str_u[u_idx_cla] <- sc_chemo[keep_cla]
  }

  label_npc_str_u <- rep(NA_character_, n_u)
  score_npc_str_u <- rep(NA_real_, n_u)
  idx_npc <- which(!is.na(label_npc_str))
  if (length(idx_npc) > 0L) {
    ord_npc <- idx_npc[
      order(-sc_chemo[idx_npc], na.last = TRUE, method = "radix")
    ]
    keep_npc <- ord_npc[!duplicated(str_fid_id[ord_npc])]
    u_idx_npc <- str_fid_id[keep_npc]
    label_npc_str_u[u_idx_npc] <- label_npc_str[keep_npc]
    score_npc_str_u[u_idx_npc] <- sc_chemo[keep_npc]
  }
  rm(str_labels, label_cla_str, label_npc_str, sc_chemo)

  # Best predicted label per feature (highest prediction score wins)
  pred_cols <- grep(
    "^(feature_id|feature_pred)",
    names(df_percentile),
    value = TRUE
  )
  df_pred_sub <- tidytable::as_tidytable(as.list(df_percentile)[pred_cols])
  df_pred_tax <- tidytable::distinct(df_pred_sub)

  label_cla_pred_u <- rep(NA_character_, n_u)
  score_cla_pred_u <- rep(NA_real_, n_u)
  label_npc_pred_u <- rep(NA_character_, n_u)
  score_npc_pred_u <- rep(NA_real_, n_u)

  if (nrow(df_pred_tax) > 0L) {
    weights <- list(
      w_cla_kin = score_chemical_cla_kingdom,
      w_cla_sup = score_chemical_cla_superclass,
      w_cla_cla = score_chemical_cla_class,
      w_cla_par = score_chemical_cla_parent,
      w_npc_pat = score_chemical_npc_pathway,
      w_npc_sup = score_chemical_npc_superclass,
      w_npc_cla = score_chemical_npc_class
    )

    df_pred_cla <- compute_classyfire_taxonomy(df_pred_tax, weights)
    if (nrow(df_pred_cla) > 0L) {
      ord_pc <- order(
        -df_pred_cla$score_classyfire,
        na.last = TRUE,
        method = "radix"
      )
      f_pc <- df_pred_cla$feature_id[ord_pc]
      keep_pc <- ord_pc[!duplicated(f_pc)]
      m_pc <- match(df_pred_cla$feature_id[keep_pc], u_fids)
      label_cla_pred_u[m_pc] <- df_pred_cla$label_classyfire_predicted[keep_pc]
      score_cla_pred_u[m_pc] <- df_pred_cla$score_classyfire[keep_pc]
    }

    df_pred_npc <- compute_npclassifier_taxonomy(df_pred_tax, weights)
    if (nrow(df_pred_npc) > 0L) {
      ord_pn <- order(
        -df_pred_npc$score_npclassifier,
        na.last = TRUE,
        method = "radix"
      )
      f_pn <- df_pred_npc$feature_id[ord_pn]
      keep_pn <- ord_pn[!duplicated(f_pn)]
      m_pn <- match(df_pred_npc$feature_id[keep_pn], u_fids)
      label_npc_pred_u[
        m_pn
      ] <- df_pred_npc$label_npclassifier_predicted[keep_pn]
      score_npc_pred_u[m_pn] <- df_pred_npc$score_npclassifier[keep_pn]
    }
  }

  # Structure label wins when its score_weighted_chemo >= prediction score;
  # otherwise the predicted label wins.
  cla_str_wins <- !is.na(score_cla_str_u) &
    !is.na(score_cla_pred_u) &
    score_cla_str_u >= score_cla_pred_u
  take_cla_pred <- !cla_str_wins & !is.na(score_cla_pred_u)
  label_classyfire <- label_cla_str_u
  label_classyfire[take_cla_pred] <- label_cla_pred_u[take_cla_pred]
  score_classyfire <- rep(NA_real_, n_u)
  score_classyfire[take_cla_pred] <- score_cla_pred_u[take_cla_pred]

  npc_str_wins <- !is.na(score_npc_str_u) &
    !is.na(score_npc_pred_u) &
    score_npc_str_u >= score_npc_pred_u
  take_npc_pred <- !npc_str_wins & !is.na(score_npc_pred_u)
  label_npclassifier <- label_npc_str_u
  label_npclassifier[take_npc_pred] <- label_npc_pred_u[take_npc_pred]
  score_npclassifier <- rep(NA_real_, n_u)
  score_npclassifier[take_npc_pred] <- score_npc_pred_u[take_npc_pred]

  tidytable::tidytable(
    feature_id = u_fids,
    has_inchikey = has_ik_u,
    label_classyfire = label_classyfire,
    label_npclassifier = label_npclassifier,
    score_classyfire = score_classyfire,
    score_npclassifier = score_npclassifier
  )
}

#' Row of the best result of each feature
#'
#' @param results_filtered Filtered-tier summarized results
#'
#' @return Integer row indices, one per feature
#' @keywords internal
.best_result_rows <- function(results_filtered) {
  rank_num <- .parse_integer_vector(results_filtered$rank_final)
  score_final_num <- if ("score_final" %in% names(results_filtered)) {
    -.parse_numeric_vector(results_filtered$score_final)
  } else if ("score_weighted_chemo" %in% names(results_filtered)) {
    -.parse_numeric_vector(results_filtered$score_weighted_chemo)
  } else {
    rep_len(0, nrow(results_filtered))
  }
  initial_num <- if ("score_initial" %in% names(results_filtered)) {
    -.parse_numeric_vector(results_filtered$score_initial)
  } else if ("candidate_score_pseudo_initial" %in% names(results_filtered)) {
    -.parse_numeric_vector(results_filtered$candidate_score_pseudo_initial)
  } else {
    rep_len(0, nrow(results_filtered))
  }

  rt_err_num <- if (
    "candidate_structure_error_rt" %in% names(results_filtered)
  ) {
    abs(.parse_numeric_vector(results_filtered$candidate_structure_error_rt))
  } else {
    rep_len(0, nrow(results_filtered))
  }
  mz_err_num <- if (
    "candidate_structure_error_mz" %in% names(results_filtered)
  ) {
    abs(.parse_numeric_vector(results_filtered$candidate_structure_error_mz))
  } else {
    rep_len(0, nrow(results_filtered))
  }

  ord <- order(
    rank_num,
    score_final_num,
    initial_num,
    rt_err_num,
    mz_err_num,
    na.last = TRUE,
    method = "radix"
  )
  fids_ord <- results_filtered$feature_id[ord]
  ord[!duplicated(fids_ord)]
}

#' Build mini-tier result table
#'
#' @param features_table Feature metadata table
#' @param df_classes_mini Mini taxonomy table keyed by feature_id
#' @param results_filtered Filtered-tier summarized results
#' @param xrefs_table Optional cross-reference table
#'
#' @return Mini-tier output table
#' @keywords internal
build_mini_results_table <- function(
  features_table,
  df_classes_mini,
  results_filtered,
  xrefs_table = NULL
) {
  ft_cols <- intersect(c("feature_id", "rt", "mz"), names(features_table))
  ft_base <- tidytable::as_tidytable(as.list(features_table)[ft_cols])
  if (anyDuplicated(ft_base$feature_id) > 0L) {
    ft_base <- tidytable::distinct(ft_base)
  }
  fids <- ft_base$feature_id
  n <- length(fids)

  if (
    nrow(results_filtered) > 0L && "feature_id" %in% names(results_filtered)
  ) {
    keep_br <- .best_result_rows(results_filtered)
    br_fids <- results_filtered$feature_id[keep_br]
    m_br_u <- match(fids, br_fids)
    row_br <- keep_br[m_br_u]
  } else {
    row_br <- rep(NA_integer_, n)
  }

  m_cls <- if (
    nrow(df_classes_mini) > 0L && "feature_id" %in% names(df_classes_mini)
  ) {
    match(fids, df_classes_mini$feature_id)
  } else {
    rep(NA_integer_, n)
  }

  get_cls_col <- function(col, default) {
    if (col %in% names(df_classes_mini)) {
      df_classes_mini[[col]][m_cls]
    } else {
      rep(default, n)
    }
  }
  get_br_col <- function(col) {
    if (col %in% names(results_filtered)) {
      results_filtered[[col]][row_br]
    } else {
      rep(NA, n)
    }
  }

  label_classyfire <- get_cls_col("label_classyfire", NA_character_)
  label_npclassifier <- get_cls_col("label_npclassifier", NA_character_)
  score_classyfire <- get_cls_col("score_classyfire", NA_real_)
  score_npclassifier <- get_cls_col("score_npclassifier", NA_real_)

  inchikey_connectivity_layer <- get_br_col(
    "candidate_structure_inchikey_connectivity_layer"
  )
  na_ik <- is.na(inchikey_connectivity_layer)

  score_raw <- get_br_col("score_weighted_chemo")
  has_s_cla <- !is.na(score_classyfire)
  has_s_npc <- !is.na(score_npclassifier)
  pred_denom <- as.numeric(has_s_cla) + as.numeric(has_s_npc)
  s_cla0 <- score_classyfire
  s_cla0[!has_s_cla] <- 0
  s_npc0 <- score_npclassifier
  s_npc0[!has_s_npc] <- 0
  pred_avg <- (s_cla0 + s_npc0) / pred_denom
  pred_avg[pred_denom == 0] <- NA_real_

  score <- as.numeric(score_raw)
  score[na_ik] <- pred_avg[na_ik]

  na_score <- is.na(score)
  if (any(na_score)) {
    label_classyfire[na_score] <- NA_character_
    label_npclassifier[na_score] <- NA_character_
  }

  out_list <- as.list(ft_base)
  out_list[["label_classyfire"]] <- label_classyfire
  out_list[["label_npclassifier"]] <- label_npclassifier
  out_list[["label_compound"]] <- get_br_col("candidate_structure_name")
  out_list[["adduct"]] <- get_br_col("candidate_adduct")
  out_list[["smiles_no_stereo"]] <- get_br_col(
    "candidate_structure_smiles_no_stereo"
  )
  out_list[["inchikey_connectivity_layer"]] <- inchikey_connectivity_layer
  out_list[["library"]] <- get_br_col("candidate_library")
  out_list[["error_mz"]] <- get_br_col("candidate_structure_error_mz")
  out_list[["error_rt"]] <- get_br_col("candidate_structure_error_rt")
  out_list[["organism_closest"]] <- get_br_col(
    "candidate_structure_organism_occurrence_closest"
  )
  if ("candidate_structure_tag" %in% names(results_filtered)) {
    out_list[["tag"]] <- results_filtered[["candidate_structure_tag"]][row_br]
  }
  out_list[["score"]] <- score
  if ("candidates_evaluated" %in% names(results_filtered)) {
    ce <- results_filtered[["candidates_evaluated"]][row_br]
    ce[na_ik] <- NA_integer_
    out_list[["candidates_evaluated"]] <- ce
  }
  if ("candidates_best" %in% names(results_filtered)) {
    cb <- results_filtered[["candidates_best"]][row_br]
    cb[na_ik] <- NA_integer_
    out_list[["candidates_best"]] <- cb
  }
  if ("annotation_note" %in% names(results_filtered)) {
    out_list[["note"]] <- results_filtered[["annotation_note"]][row_br]
  }

  results_mini <- tidytable::as_tidytable(out_list)
  if (anyDuplicated(fids) > 0L) {
    results_mini <- tidytable::distinct(results_mini)
  }

  if (!is.null(xrefs_table) && nrow(xrefs_table) > 0L) {
    results_mini <- results_mini |>
      tidytable::rename(
        candidate_structure_inchikey_connectivity_layer = inchikey_connectivity_layer
      ) |>
      .add_xrefs_to_df(xrefs = xrefs_table) |>
      tidytable::rename(
        inchikey_connectivity_layer = candidate_structure_inchikey_connectivity_layer
      )

    mini_id_cols <- grep(
      pattern = "^candidate_structure_id_",
      x = names(results_mini),
      value = TRUE
    )

    if (length(mini_id_cols) > 0L) {
      results_mini <- results_mini |>
        tidytable::rename_with(
          ~ sub("^candidate_structure_", "", .x),
          .cols = tidyselect::all_of(mini_id_cols)
        )
    }
  }

  results_mini
}
