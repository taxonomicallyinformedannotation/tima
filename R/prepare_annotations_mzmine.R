#' @title Prepare annotations mzmine
#'
#' @description This function prepares mzmine spectral library matching results
#'     by standardizing column names, integrating structure metadata, and
#'     formatting for downstream TIMA annotation workflows.
#'
#' @include columns_utils.R
#' @include coerce_utils.R
#' @include get_params.R
#' @include select_annotations_columns.R
#' @include logs_utils.R
#' @include safe_fread.R
#' @include export_params.R
#' @include export_output.R
#' @include validations_params.R
#'
#' @param input [character] String or vector of paths to mzmine
#'     annotation files
#' @param output [character] Path for prepared mzmine
#'     annotations output
#' @param str_stereo [character] Path to structures
#'     stereochemistry file
#' @param str_met [character] Path to structures metadata file
#' @param str_tax_cla [character] Path to ClassyFire taxonomy
#'     file
#' @param str_tax_npc [character] Path to NPClassifier taxonomy
#'     file
#'
#' @return Character string path to prepared mzmine annotations
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' prepare_annotations_mzmine()
#' unlink("data", recursive = TRUE)
#' }
prepare_annotations_mzmine <- function(
  input = get_params(
    step = "prepare_annotations_mzmine"
  )$files$annotations$raw$spectral$mzmine,
  output = get_params(
    step = "prepare_annotations_mzmine"
  )$files$annotations$prepared$structural$mzmine,
  str_stereo = get_params(
    step = "prepare_annotations_mzmine"
  )$files$libraries$sop$merged$structures$stereo,
  str_met = get_params(
    step = "prepare_annotations_mzmine"
  )$files$libraries$sop$merged$structures$metadata,
  str_tax_cla = get_params(
    step = "prepare_annotations_mzmine"
  )$files$libraries$sop$merged$structures$taxonomies$cla,
  str_tax_npc = get_params(
    step = "prepare_annotations_mzmine"
  )$files$libraries$sop$merged$structures$taxonomies$npc
) {
  .assert_single_char(output, "output")

  validate_file_existence(
    file_list = list(
      str_stereo = str_stereo,
      str_met = str_met,
      str_tax_cla = str_tax_cla,
      str_tax_npc = str_tax_npc
    ),
    allow_null = FALSE
  )

  ctx <- log_operation("prepare_annotations_mzmine", n_files = length(input))

  if (length(input) > 0L && all(file.exists(unlist(input)))) {
    table <- Map(
      function(x, y) {
        safe_fread(
          file = x,
          file_type = paste0("mzmine results file ", y),
          na.strings = c("", "NA"),
          colClasses = "character"
        )
      },
      input,
      seq_along(input)
    ) |>
      tidytable::bind_rows() |>
      .prepare_mzmine_raw_table() |>
      select_annotations_columns(
        str_stereo = str_stereo,
        str_met = str_met,
        str_tax_cla = str_tax_cla,
        str_tax_npc = str_tax_npc
      )
  } else {
    log_warn(
      "No mzmine annotations found, returning an empty file instead"
    )
    table <- fake_annotations_columns()
  }

  log_complete(ctx, n_annotations = nrow(table))

  export_params(
    parameters = get_params(step = "prepare_annotations_mzmine"),
    step = "prepare_annotations_mzmine"
  )
  export_output(x = table, file = output[[1L]])
  output[[1L]]
}

#' Map raw MZmine columns onto TIMA annotation schema
#' @keywords internal
.prepare_mzmine_raw_table <- function(raw_df) {
  n_rows <- nrow(raw_df)
  na_chr <- rep.int(NA_character_, n_rows)

  pick_col <- function(candidates) {
    hit <- candidates[candidates %in% names(raw_df)]
    if (length(hit) == 0L) {
      return(na_chr)
    }
    as.character(raw_df[[hit[[1L]]]])
  }

  cand_lib <- trimws(pick_col(c("library", "spectral_db", "database")))
  cand_lib[is.na(cand_lib) | !nzchar(cand_lib)] <- "mzmine"

  mz_err <- .parse_numeric_vector(pick_col(c("mz_diff", "mz_error")))
  if (all(is.na(mz_err))) {
    ppm_err <- .parse_numeric_vector(pick_col(c("mz_diff_ppm", "mz_error_ppm")))
    prec_mz <- .parse_numeric_vector(pick_col(c("precursor_mz", "mz")))
    mz_err <- ppm_err * 1E-6 * prec_mz
  }

  rt_err <- .parse_numeric_vector(pick_col(c("rt_diff", "rt_error")))
  matched_peaks <- .parse_integer_vector(
    pick_col(c("matched_signals", "matched_peaks"))
  )

  raw_ik <- trimws(pick_col(c("inchi_key", "inchikey")))
  valid_ik <- !is.na(raw_ik) &
    grepl("^[A-Z]{14}-[A-Z]{10}-[A-Z]$", raw_ik, perl = TRUE)
  ik_conn <- na_chr
  ik_no_stereo <- na_chr
  ik_conn[valid_ik] <- substr(raw_ik[valid_ik], 1L, 14L)
  ik_no_stereo[valid_ik] <- paste0(
    ik_conn[valid_ik],
    "-",
    substr(raw_ik[valid_ik], 27L, 27L)
  )

  tidytable::tidytable(
    feature_id = pick_col(c("id", "feature_id")),
    candidate_structure_name = pick_col("compound_name"),
    candidate_structure_smiles_no_stereo = pick_col("smiles"),
    candidate_structure_inchikey_connectivity_layer = ik_conn,
    candidate_structure_inchikey_no_stereo = ik_no_stereo,
    candidate_structure_molecular_formula = pick_col(c(
      "mol_formula",
      "formula"
    )),
    candidate_adduct = pick_col("adduct"),
    candidate_score_similarity = pick_col("score"),
    candidate_library = cand_lib,
    candidate_structure_error_mz = mz_err,
    candidate_structure_error_rt = rt_err,
    candidate_count_similarity_peaks_matched = matched_peaks,
    candidate_structure_tax_npc_01pat = na_chr,
    candidate_structure_tax_npc_02sup = na_chr,
    candidate_structure_tax_npc_03cla = na_chr,
    candidate_structure_tax_cla_chemontid = na_chr,
    candidate_structure_tax_cla_01kin = na_chr,
    candidate_structure_tax_cla_02sup = na_chr,
    candidate_structure_tax_cla_03cla = na_chr,
    candidate_structure_tax_cla_04dirpar = na_chr
  )
}
