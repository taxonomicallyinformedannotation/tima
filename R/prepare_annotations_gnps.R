#' @title Prepare annotations GNPS
#'
#' @description This function prepares GNPS spectral library matching results
#'     by standardizing column names, integrating structure metadata, and
#'     formatting for downstream TIMA annotation workflows.
#'
#' @include coerce_utils.R
#' @include columns_utils.R
#' @include get_params.R
#' @include select_annotations_columns.R
#' @include logs_utils.R
#' @include safe_fread.R
#' @include export_params.R
#' @include export_output.R
#' @include validations_params.R
#'
#' @param input [character] String or vector of paths to GNPS
#'     annotation files
#' @param output [character] Path for prepared GNPS annotations
#'     output
#' @param str_stereo [character] Path to structures
#'     stereochemistry file
#' @param str_met [character] Path to structures metadata file
#' @param str_tax_cla [character] Path to ClassyFire taxonomy
#'     file
#' @param str_tax_npc [character] Path to NPClassifier taxonomy
#'     file
#'
#' @return Character string path to prepared GNPS annotations
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' prepare_annotations_gnps()
#' unlink("data", recursive = TRUE)
#' }
prepare_annotations_gnps <- function(
  input = get_params(
    step = "prepare_annotations_gnps"
  )$files$annotations$raw$spectral$gnps,
  output = get_params(
    step = "prepare_annotations_gnps"
  )$files$annotations$prepared$structural$gnps,
  str_stereo = get_params(
    step = "prepare_annotations_gnps"
  )$files$libraries$sop$merged$structures$stereo,
  str_met = get_params(
    step = "prepare_annotations_gnps"
  )$files$libraries$sop$merged$structures$metadata,
  str_tax_cla = get_params(
    step = "prepare_annotations_gnps"
  )$files$libraries$sop$merged$structures$taxonomies$cla,
  str_tax_npc = get_params(
    step = "prepare_annotations_gnps"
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

  ctx <- log_operation("prepare_annotations_gnps", n_files = length(input))

  if (length(input) > 0L && all(file.exists(unlist(input)))) {
    ## See https://github.com/CCMS-UCSD/GNPS_Workflows/issues/747
    table <- Map(
      function(x, y) {
        safe_fread(
          file = x,
          file_type = paste0("GNPS results file ", y),
          na.strings = c("", "NA"),
          colClasses = "character"
        )
      },
      input,
      seq_along(input)
    ) |>
      tidytable::bind_rows() |>
      .add_gnps_error_mz() |>
      tidytable::select(
        tidyselect::any_of(
          x = c(
            "feature_id" = "#Scan#",
            "candidate_adduct" = "Adduct",
            "candidate_structure_error_mz" = "candidate_structure_error_mz",
            "candidate_library" = "LibraryName",
            "candidate_structure_name" = "Compound_Name",
            "candidate_score_similarity" = "MQScore",
            "candidate_count_similarity_peaks_matched" = "SharedPeaks",
            ## All structural identifiers (InChIKey, formula, mass,
            ## xlogp) are strictly recomputed from SMILES via
            ## process_smiles() downstream.  Only the SMILES is kept
            ## as single source of truth for structure identity.
            "candidate_structure_smiles_no_stereo" = "Smiles",
            "candidate_structure_tax_npc_01pat" = "npclassifier_pathway",
            "candidate_structure_tax_npc_02sup" = "npclassifier_superclass",
            "candidate_structure_tax_npc_03cla" = "npclassifier_class",
            ## Only partially present. GNPS "subclass" has no TIMA column
            ## (level 4 is the ClassyFire direct parent).
            "candidate_structure_tax_cla_02sup" = "superclass",
            "candidate_structure_tax_cla_03cla" = "class"
          )
        )
      ) |>
      tidytable::mutate(
        ## Only partially present
        candidate_structure_tax_cla_chemontid = NA,
        candidate_structure_tax_cla_01kin = NA
      ) |>
      select_annotations_columns(
        str_stereo = str_stereo,
        str_met = str_met,
        str_tax_cla = str_tax_cla,
        str_tax_npc = str_tax_npc
      )
  } else {
    log_warn(
      "No GNPS annotations found, returning an empty file instead"
    )
    table <- fake_annotations_columns()
  }

  log_complete(ctx, n_annotations = nrow(table))

  export_params(
    parameters = get_params(step = "prepare_annotations_gnps"),
    step = "prepare_annotations_gnps"
  )
  export_output(x = table, file = output[[1L]])
  output[[1L]]
}

#' Compute the GNPS precursor m/z error in Da
#'
#' @description `MZErrorPPM * 1e-6 * Precursor_MZ`, in Da. GNPS `MassDiff` is
#'     not used: it is the unsigned query - library precursor difference and
#'     includes adduct differences. `NA` when either column is absent.
#'
#' @param df GNPS library-hit table read as character columns.
#'
#' @return `df` with `candidate_structure_error_mz`.
#' @keywords internal
.add_gnps_error_mz <- function(df) {
  if (!all(c("MZErrorPPM", "Precursor_MZ") %in% names(df))) {
    df$candidate_structure_error_mz <- rep.int(NA_real_, nrow(df))
    return(df)
  }
  df$candidate_structure_error_mz <-
    .parse_numeric_vector(df$MZErrorPPM) *
    1E-6 *
    .parse_numeric_vector(df$Precursor_MZ)
  df
}
