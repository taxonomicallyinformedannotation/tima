#' @title Prepare annotations mzmine
#'
#' @description This function prepares mzmine spectral library matching results
#'     by standardizing column names, integrating structure metadata, and
#'     formatting for downstream TIMA annotation workflows.
#'
#' @include columns_utils.R
#' @include coerce_utils.R
#' @include get_params.R
#' @include prepare_annotations_utils.R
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
  input = NULL,
  output = NULL,
  str_stereo = NULL,
  str_met = NULL,
  str_tax_cla = NULL,
  str_tax_npc = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_annotations_mzmine",
    paths = list(
      input = c("files", "annotations", "raw", "spectral", "mzmine"),
      output = c("files", "annotations", "prepared", "structural", "mzmine"),
      str_stereo = c(
        "files",
        "libraries",
        "sop",
        "merged",
        "structures",
        "stereo"
      ),
      str_met = c(
        "files",
        "libraries",
        "sop",
        "merged",
        "structures",
        "metadata"
      ),
      str_tax_cla = c(
        "files",
        "libraries",
        "sop",
        "merged",
        "structures",
        "taxonomies",
        "cla"
      ),
      str_tax_npc = c(
        "files",
        "libraries",
        "sop",
        "merged",
        "structures",
        "taxonomies",
        "npc"
      )
    )
  )
  .assert_single_char(output, "output")

  .validate_structure_files(
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  )

  ctx <- log_operation("prepare_annotations_mzmine", n_files = length(input))

  if (.has_existing_input_files(input)) {
    table <- .read_annotation_tables(input, "mzmine results file") |>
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

  .export_prepared_annotations(
    table = table,
    output = output,
    step = "prepare_annotations_mzmine",
    params = step_params
  )
}

#' Map raw MZmine columns onto TIMA annotation schema
#'
#' @description The compound annotation export of mzmine mixes annotation
#'     methods (column `method`), and only the score of
#'     `spectral_library_annotation` is a spectral similarity. Rows of other
#'     methods (compound database, lipids) are dropped.
#' @keywords internal
.prepare_mzmine_raw_table <- function(raw_df) {
  if ("method" %in% names(raw_df)) {
    is_spectral <- raw_df$method %in% "spectral_library_annotation"
    if (!all(is_spectral)) {
      log_warn(
        "Ignoring %d mzmine annotation(s) that are not spectral library matches",
        sum(!is_spectral)
      )
      raw_df <- raw_df[is_spectral, ]
    }
  }
  n_rows <- nrow(raw_df)
  na_chr <- rep.int(NA_character_, n_rows)

  cand_lib <- trimws(.pick_first_col(
    raw_df,
    c("library", "spectral_db", "database")
  ))
  cand_lib[is.na(cand_lib) | !nzchar(cand_lib)] <- "mzmine"

  mz_err <- .parse_numeric_vector(.pick_first_col(
    raw_df,
    c("mz_diff", "mz_error")
  ))
  if (anyNA(mz_err)) {
    ppm_err <- .parse_numeric_vector(.pick_first_col(
      raw_df,
      c("mz_diff_ppm", "mz_error_ppm")
    ))
    prec_mz <- .parse_numeric_vector(.pick_first_col(
      raw_df,
      c("precursor_mz", "mz")
    ))
    mz_err <- tidytable::coalesce(mz_err, ppm_err * 1E-6 * prec_mz)
  }

  rt_err <- .parse_numeric_vector(.pick_first_col(
    raw_df,
    c("rt_diff", "rt_error")
  ))
  matched_peaks <- .parse_integer_vector(
    .pick_first_col(raw_df, c("matched_signals", "matched_peaks"))
  )

  ik_parts <- .extract_inchikey_parts(.pick_first_col(
    raw_df,
    c("inchi_key", "inchikey")
  ))

  tidytable::tidytable(
    feature_id = .pick_first_col(raw_df, c("id", "feature_id")),
    candidate_structure_name = .pick_first_col(raw_df, "compound_name"),
    candidate_structure_smiles_no_stereo = .pick_first_col(raw_df, "smiles"),
    candidate_structure_inchikey_connectivity_layer = ik_parts$connectivity,
    candidate_structure_inchikey_no_stereo = ik_parts$no_stereo,
    candidate_structure_molecular_formula = .pick_first_col(
      raw_df,
      c(
        "mol_formula",
        "formula"
      )
    ),
    candidate_adduct = .pick_first_col(raw_df, "adduct"),
    candidate_score_similarity = .pick_first_col(raw_df, "score"),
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
