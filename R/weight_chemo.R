#' @title Weight annotations by chemical consistency
#'
#' @description Weights biologically weighted annotations according to their
#'     chemical consistency by comparing chemical taxonomy (ClassyFire,
#'     NPClassifier) across molecular network neighbors. Higher chemical
#'     consistency within network components results in higher chemical scores.
#'     Internal helper for weight_annotations().
#'
#' @include coerce_utils.R
#' @include validations_utils.R
#' @include weights_utils.R
#' @include logs_utils.R
#' @include columns_utils.R
#' @include validations_params.R
#'
#' @param annot_table_wei_bio_clean [data.frame] Data frame with cleaned
#'     biologically weighted annotations
#' @param weight_spectral [numeric] Weight for spectral similarity score (any
#'     positive number)
#' @param weight_biological [numeric] Weight for biological source score (any
#'     positive number)
#' @param weight_chemical [numeric] Weight for chemical consistency score (any
#'     positive number)
#' @param score_chemical_cla_kingdom [numeric] Score for ClassyFire kingdom
#'     match (0-1)
#' @param score_chemical_cla_superclass [numeric] Score for ClassyFire
#'     superclass match (0-1)
#' @param score_chemical_cla_class [numeric] Score for ClassyFire class match
#'     (0-1)
#' @param score_chemical_cla_parent [numeric] Score for ClassyFire parent match
#'     (0-1, highest)
#' @param score_chemical_npc_pathway [numeric] Score for NPC pathway match (0-1)
#' @param score_chemical_npc_superclass [numeric] Score for NPC superclass match
#'     (0-1)
#' @param score_chemical_npc_class [numeric] Score for NPC class match (0-1,
#'     highest)
#' @param weight_by_pred_score [logical] If `TRUE`, weights predicted chemical
#'     class frequencies by their CANOPUS/CSI prediction probabilities.
#'
#' @return Data frame with chemically weighted annotations including chemical
#'     consistency scores and final weighted scores
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Internal use only - called by weight_annotations()
#' weighted <- weight_chemo(
#'   annot_table_wei_bio_clean = bio_weighted,
#'   weight_spectral = 1,
#'   weight_biological = 1,
#'   weight_chemical = 1,
#'   score_chemical_cla_kingdom = 0.1,
#'   score_chemical_cla_superclass = 0.2,
#'   score_chemical_cla_class = 0.3,
#'   score_chemical_cla_parent = 0.4,
#'   score_chemical_npc_pathway = 0.1,
#'   score_chemical_npc_superclass = 0.2,
#'   score_chemical_npc_class = 0.3
#' )
#' }
weight_chemo <- function(
  annot_table_wei_bio_clean,
  weight_spectral,
  weight_biological,
  weight_chemical,
  score_chemical_cla_kingdom,
  score_chemical_cla_superclass,
  score_chemical_cla_class,
  score_chemical_cla_parent,
  score_chemical_npc_pathway,
  score_chemical_npc_superclass,
  score_chemical_npc_class,
  weight_by_pred_score = FALSE
) {
  ctx <- log_operation(
    "weight_chemo",
    n_input = nrow(annot_table_wei_bio_clean)
  )

  validate_dataframe(
    annot_table_wei_bio_clean,
    param_name = "annot_table_wei_bio_clean"
  )
  validate_weights(
    c(
      weight_spectral,
      weight_biological,
      weight_chemical
    )
  )
  level_scores <- list(
    score_chemical_cla_kingdom = score_chemical_cla_kingdom,
    score_chemical_cla_superclass = score_chemical_cla_superclass,
    score_chemical_cla_class = score_chemical_cla_class,
    score_chemical_cla_parent = score_chemical_cla_parent,
    score_chemical_npc_pathway = score_chemical_npc_pathway,
    score_chemical_npc_superclass = score_chemical_npc_superclass,
    score_chemical_npc_class = score_chemical_npc_class
  )
  .validate_score_ranges(level_scores)

  annot_table_wei_bio_clean <- select_weight_annotations_working_columns(
    annot_table_wei_bio_clean
  )

  n_annotations <- nrow(annot_table_wei_bio_clean)
  if (n_annotations == 0L) {
    log_warn(
      "Empty annotation table provided, skipping chemical weighting"
    )
    return(annot_table_wei_bio_clean)
  }

  weight_sum <- weight_spectral + weight_biological + weight_chemical
  if (abs(weight_sum - 1.0) > 0.01) {
    cli::cli_abort(
      "weights must sum to 1.0, got {.val {round(weight_sum, 4)}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  log_info(
    "Weighting %d annotations by chemical consistency",
    n_annotations
  )
  log_debug(
    "Weights - Spectral: %.2f, Biological: %.2f, Chemical: %.2f",
    weight_spectral,
    weight_biological,
    weight_chemical
  )

  chemo_levels <- .weight_chemo_levels(level_scores)

  annot_table_wei_chemo <- .weight_chemo_add_level_scores(
    annot_table_wei_bio_clean,
    chemo_levels = chemo_levels,
    n_annotations = n_annotations,
    weight_by_pred_score = weight_by_pred_score
  )
  rm(annot_table_wei_bio_clean, chemo_levels)

  weighted_chemo <- compute_weighted_components(
    annot_table_wei_chemo$score_chemical,
    annot_table_wei_chemo$score_biological,
    annot_table_wei_chemo$candidate_score_pseudo_initial,
    weights = c(weight_chemical, weight_biological, weight_spectral)
  )
  data.table::set(
    annot_table_wei_chemo,
    j = "score_weighted_chemo",
    value = weighted_chemo$score
  )

  log_complete(ctx, n_weighted = nrow(annot_table_wei_chemo))

  annot_table_wei_chemo
}

#' Build the chemical taxonomy level specifications
#'
#' @description Returns one spec per taxonomy level (candidate column, feature
#'     prediction value and score columns, level weight, output column), in
#'     the fixed order of the `score_chemical_1` to `score_chemical_7` outputs.
#'
#' @param level_scores [list] Named level weights (`score_chemical_cla_kingdom`,
#'     ..., `score_chemical_npc_class`).
#'
#' @return List of seven level specs.
#'
#' @noRd
.weight_chemo_levels <- function(level_scores) {
  list(
    list(
      cand = "candidate_structure_tax_cla_01kin",
      fval = "feature_pred_tax_cla_01kin_val",
      fscore = "feature_pred_tax_cla_01kin_score",
      weight = level_scores$score_chemical_cla_kingdom,
      out = "score_chemical_1"
    ),
    list(
      cand = "candidate_structure_tax_npc_01pat",
      fval = "feature_pred_tax_npc_01pat_val",
      fscore = "feature_pred_tax_npc_01pat_score",
      weight = level_scores$score_chemical_npc_pathway,
      out = "score_chemical_2"
    ),
    list(
      cand = "candidate_structure_tax_cla_02sup",
      fval = "feature_pred_tax_cla_02sup_val",
      fscore = "feature_pred_tax_cla_02sup_score",
      weight = level_scores$score_chemical_cla_superclass,
      out = "score_chemical_3"
    ),
    list(
      cand = "candidate_structure_tax_npc_02sup",
      fval = "feature_pred_tax_npc_02sup_val",
      fscore = "feature_pred_tax_npc_02sup_score",
      weight = level_scores$score_chemical_npc_superclass,
      out = "score_chemical_4"
    ),
    list(
      cand = "candidate_structure_tax_cla_03cla",
      fval = "feature_pred_tax_cla_03cla_val",
      fscore = "feature_pred_tax_cla_03cla_score",
      weight = level_scores$score_chemical_cla_class,
      out = "score_chemical_5"
    ),
    list(
      cand = "candidate_structure_tax_npc_03cla",
      fval = "feature_pred_tax_npc_03cla_val",
      fscore = "feature_pred_tax_npc_03cla_score",
      weight = level_scores$score_chemical_npc_class,
      out = "score_chemical_6"
    ),
    list(
      cand = "candidate_structure_tax_cla_04dirpar",
      fval = "feature_pred_tax_cla_04dirpar_val",
      fscore = "feature_pred_tax_cla_04dirpar_score",
      weight = level_scores$score_chemical_cla_parent,
      out = "score_chemical_7"
    )
  )
}

#' Find rows whose candidate class matches a predicted feature token
#'
#' @description Splits each unique `$`-delimited feature prediction into
#'     trimmed tokens and returns the row indices where the candidate value
#'     equals one of the tokens of that row's prediction. NA values and
#'     `"notClassified"` candidates never match. Uses a dense lookup table when
#'     `n_unique_candidates * n_unique_predictions <= 1e6`, sparse keys
#'     otherwise.
#'
#' @param cand_vals [character] Candidate taxonomy values, one per row.
#' @param fval [character] Feature prediction values, one per row.
#'
#' @return Integer vector of matching row indices (empty if none).
#'
#' @noRd
.weight_chemo_level_hits <- function(cand_vals, fval) {
  u_f <- unique(fval)
  u_f <- u_f[!is.na(u_f)]
  u_c <- unique(cand_vals)
  u_c <- u_c[!is.na(u_c) & u_c != "notClassified"]
  n_uf <- length(u_f)
  n_uc <- length(u_c)
  if (n_uf == 0L || n_uc == 0L) {
    return(integer(0L))
  }
  parts <- strsplit(u_f, "$", fixed = TRUE)
  lens <- lengths(parts)
  toks <- trimws(unlist(parts, use.names = FALSE))
  tok_c_id <- fastmatch::fmatch(toks, u_c)
  ok_tok <- which(!is.na(tok_c_id))
  if (length(ok_tok) == 0L) {
    return(integer(0L))
  }
  tok_f_id <- rep.int(seq_len(n_uf), lens)[ok_tok]
  tok_c_id <- tok_c_id[ok_tok]
  f_id <- fastmatch::fmatch(fval, u_f)
  c_id <- fastmatch::fmatch(cand_vals, u_c)
  valid_idx <- which(!is.na(f_id) & !is.na(c_id))
  if (length(valid_idx) == 0L) {
    return(integer(0L))
  }
  c_sub_id <- c_id[valid_idx]
  f_sub_id <- f_id[valid_idx]
  if (as.double(n_uc) * as.double(n_uf) <= 1e6) {
    match_lut <- logical(n_uc * n_uf)
    match_lut[(tok_c_id - 1L) * n_uf + tok_f_id] <- TRUE
    hit <- match_lut[(c_sub_id - 1L) * n_uf + f_sub_id]
  } else {
    tok_keys <- (as.double(tok_c_id) - 1) * n_uf + tok_f_id
    query_keys <- (as.double(c_sub_id) - 1) * n_uf + f_sub_id
    hit <- !is.na(fastmatch::fmatch(query_keys, tok_keys))
  }
  valid_idx[hit]
}

#' Compute the chemical score column of one taxonomy level
#'
#' @description Rows matching the level (see `.weight_chemo_level_hits()`) get
#'     the level weight, optionally scaled by the prediction score clamped to
#'     `[0, 1]` when `weight_by_pred_score` is `TRUE` and the score column
#'     exists; all other rows get `NA`.
#'
#' @param tbl [data.frame] Annotation table.
#' @param lvl [list] One level spec from `.weight_chemo_levels()`.
#' @param n_annotations [integer] Number of rows of `tbl`.
#' @param weight_by_pred_score [logical] Scale by prediction scores.
#' @param df_names [character] Column names of `tbl`.
#'
#' @return Numeric vector of length `n_annotations`.
#'
#' @noRd
.weight_chemo_level_column <- function(
  tbl,
  lvl,
  n_annotations,
  weight_by_pred_score,
  df_names
) {
  cand_vals <- tbl[[lvl$cand]]
  fval <- tbl[[lvl$fval]]
  col_out <- rep(NA_real_, n_annotations)
  if (is.null(cand_vals) || is.null(fval)) {
    return(col_out)
  }
  hit_idx <- .weight_chemo_level_hits(cand_vals, fval)
  if (length(hit_idx) == 0L) {
    return(col_out)
  }
  w_val <- as.numeric(lvl$weight)
  if (isTRUE(weight_by_pred_score) && lvl$fscore %in% df_names) {
    sc_raw <- tbl[[lvl$fscore]][hit_idx]
    sc_num <- .parse_numeric_vector(sc_raw)
    ok_sc <- !is.na(sc_num) & is.finite(sc_num)
    w_vec <- rep.int(w_val, length(hit_idx))
    if (any(ok_sc)) {
      w_vec[ok_sc] <- w_val * pmin(pmax(sc_num[ok_sc], 0), 1)
    }
    col_out[hit_idx] <- w_vec
  } else {
    col_out[hit_idx] <- w_val
  }
  col_out
}

#' Take the row-wise maximum over the level score columns
#'
#' @description NA entries are ignored; rows without any level score get 0.
#'
#' @param lvl_cols [list] Numeric level score columns.
#' @param n_annotations [integer] Number of rows.
#'
#' @return Numeric vector of length `n_annotations`.
#'
#' @noRd
.weight_chemo_max_score <- function(lvl_cols, n_annotations) {
  Reduce(
    function(acc, col_v) {
      ok <- which(!is.na(col_v) & col_v > acc)
      if (length(ok) > 0L) {
        acc[ok] <- col_v[ok]
      }
      acc
    },
    lvl_cols,
    init = numeric(n_annotations)
  )
}

#' Add the per-level and maximum chemical score columns
#'
#' @description Evaluates token matching only on unique valid (cand, fval)
#'     pairs per level and assigns the `score_chemical_1` to
#'     `score_chemical_7` columns and their row-wise maximum `score_chemical`
#'     by reference, avoiding 21-column distinct() and right_join() copies
#'     across millions of rows.
#'
#' @param tbl [data.table] Annotation table (modified by reference).
#' @param chemo_levels [list] Level specs from `.weight_chemo_levels()`.
#' @param n_annotations [integer] Number of rows of `tbl`.
#' @param weight_by_pred_score [logical] Scale by prediction scores.
#'
#' @return `tbl` with the score columns added.
#'
#' @noRd
.weight_chemo_add_level_scores <- function(
  tbl,
  chemo_levels,
  n_annotations,
  weight_by_pred_score
) {
  df_names <- names(tbl)
  lvl_cols <- lapply(chemo_levels, function(lvl) {
    .weight_chemo_level_column(
      tbl,
      lvl = lvl,
      n_annotations = n_annotations,
      weight_by_pred_score = weight_by_pred_score,
      df_names = df_names
    )
  })
  out_names <- vapply(chemo_levels, `[[`, character(1L), "out")
  data.table::set(tbl, j = out_names, value = lvl_cols)
  data.table::set(
    tbl,
    j = "score_chemical",
    value = .weight_chemo_max_score(lvl_cols, n_annotations)
  )
  tbl
}
