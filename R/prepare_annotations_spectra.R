#' @title Prepare annotations MS2
#'
#' @description This function prepares MS2 spectral library matching results
#'     by standardizing column names, integrating structure metadata, and
#'     formatting for downstream TIMA annotation workflows. Handles various
#'     spectral matching result formats.
#'
#' @include get_params.R
#' @include predicates_utils.R
#' @include prepare_annotations_utils.R
#' @include select_annotations_columns.R
#' @include logs_utils.R
#' @include safe_fread.R
#' @include export_params.R
#' @include export_output.R
#'
#' @param input [character] Path to spectral matching results
#'     file
#' @param output [character] Path for prepared spectral
#'     annotations output
#' @param str_stereo [character] Path to structures
#'     stereochemistry file
#' @param str_met [character] Path to structures metadata file
#' @param str_tax_cla [character] Path to ClassyFire taxonomy
#'     file
#' @param str_tax_npc [character] Path to NPClassifier taxonomy
#'     file
#'
#' @return Character string path to prepared spectral annotations
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' github <- "https://raw.githubusercontent.com/"
#' repo <- "taxonomicallyinformedannotation/tima-example-files/main/"
#' data_interim <- "data/interim/"
#' dir <- paste0(github, repo)
#' input <- get_params(
#'   step =
#'     "prepare_annotations_spectra"
#' )$files$annotations$raw$spectral$spectral |>
#'   gsub(pattern = ".tsv.gz", replacement = "_pos.tsv", fixed = TRUE)
#' get_file(url = paste0(dir, input), export = input)
#' dir <- paste0(dir, data_interim)
#' prepare_annotations_spectra(
#'   input = input,
#'   str_stereo = paste0(dir, "libraries/sop/merged/structures/stereo.tsv"),
#'   str_met = paste0(dir, "libraries/sop/merged/structures/metadata.tsv"),
#'   str_tax_cla = paste0(
#'     dir,
#'     "libraries/sop/merged/structures/taxonomies/classyfire.tsv"
#'   ),
#'   str_tax_npc = paste0(
#'     dir,
#'     "libraries/sop/merged/structures/taxonomies/npc.tsv"
#'   )
#' )
#' unlink("data", recursive = TRUE)
#' }
prepare_annotations_spectra <- function(
  input = NULL,
  output = NULL,
  str_stereo = NULL,
  str_met = NULL,
  str_tax_cla = NULL,
  str_tax_npc = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_annotations_spectra",
    paths = list(
      input = c("files", "annotations", "raw", "spectral", "spectral"),
      output = c("files", "annotations", "prepared", "structural", "spectral"),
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
  if (!is.character(input) || length(input) == 0L) {
    cli::cli_abort(
      "input must be a non-empty character vector",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  missing_files <- input[!file.exists(input)]
  if (length(missing_files) > 0L) {
    .abort_text(
      c(
        "input file(s) not found",
        "x" = paste(missing_files, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  .assert_single_char(output, "output")

  .validate_structure_files(
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc,
    missing_header = "structure file(s) not found"
  )

  log_info(
    "Preparing spectral matching annotations from %d file(s)",
    length(input)
  )

  annotation_cols <- c(
    "feature_id",
    "candidate_adduct",
    "candidate_query_adduct",
    "candidate_adduct_match_mode",
    "annotation_note",
    "candidate_library",
    "candidate_spectrum_id",
    "candidate_spectrum_entropy",
    "candidate_structure_error_mz",
    "candidate_structure_name",
    ## SMILES is the single source of truth for structure identity.
    ## All structural identifiers (InChIKey, formula, mass, xlogp)
    ## are strictly recomputed from SMILES via process_smiles()
    ## downstream.
    "candidate_structure_smiles_no_stereo",
    "candidate_score_similarity",
    "candidate_score_similarity_forward",
    "candidate_score_similarity_reverse",
    "candidate_count_similarity_peaks_matched"
  )

  chunks <- lapply(
    X = input,
    FUN = function(file) {
      prepare_spectral_annotation_chunk(
        file = file,
        annotation_cols = annotation_cols
      )
    }
  )
  non_empty_chunks <- chunks[vapply(chunks, nrow, integer(1)) > 0L]
  rm(chunks)

  if (length(non_empty_chunks) == 0L) {
    table <- prepare_spectral_annotation_chunk(
      file = input[[1L]],
      annotation_cols = annotation_cols
    )
  } else if (length(non_empty_chunks) == 1L) {
    table <- non_empty_chunks[[1L]]
  } else {
    table <- tidytable::bind_rows(non_empty_chunks) |>
      .fast_distinct_with_key_guard(c(
        "feature_id",
        "candidate_spectrum_id",
        "candidate_adduct",
        "candidate_structure_smiles_no_stereo"
      ))
  }
  rm(non_empty_chunks)

  table <- table |>
    select_annotations_columns(
      str_stereo = str_stereo,
      str_met = str_met,
      str_tax_cla = str_tax_cla,
      str_tax_npc = str_tax_npc
    ) |>
    tidytable::filter(!is.na(candidate_structure_inchikey_connectivity_layer))

  # The library spectrum of a rescued match is of another ion, so nothing says
  # yet that its structure can form the one observed
  rescued <- which(table$candidate_adduct_match_mode == "m_delta_rescued")
  impossible <- rescued[
    !.formulas_allow_adducts(
      table$candidate_structure_molecular_formula[rescued],
      table$candidate_adduct[rescued]
    )
  ]
  if (length(impossible) > 0L) {
    log_info(
      "Removed %d spectral match(es) whose structure lacks the lost atoms",
      length(impossible)
    )
    table <- table[-impossible, ]
  }

  .export_prepared_annotations(
    table = table,
    output = output,
    step = "prepare_annotations_spectra",
    params = step_params
  )
}

prepare_spectral_annotation_chunk <- function(file, annotation_cols) {
  selected_cols <- names(safe_fread(
    file = file,
    file_type = "spectral annotations",
    nrows = 0L,
    showProgress = FALSE
  ))
  selected_cols <- intersect(annotation_cols, selected_cols)

  df <- safe_fread(
    file = file,
    file_type = "spectral annotations",
    na.strings = c("", "NA"),
    colClasses = "character",
    select = selected_cols
  ) |>
    .ensure_expected_annotation_cols(annotation_cols)

  if (anyNA(df$feature_id)) {
    df <- df[which(!is.na(df$feature_id)), ]
  }
  .fast_distinct_with_key_guard(
    df,
    c(
      "feature_id",
      "candidate_spectrum_id",
      "candidate_adduct",
      "candidate_structure_smiles_no_stereo"
    )
  )
}

.ensure_expected_annotation_cols <- function(df, annotation_cols) {
  missing_cols <- setdiff(annotation_cols, names(df))
  if (length(missing_cols) == 0L) {
    if (!identical(names(df), annotation_cols)) {
      data.table::setcolorder(df, annotation_cols)
    }
    return(df)
  }

  na_col <- rep(NA_character_, nrow(df))
  data.table::set(
    df,
    j = missing_cols,
    value = rep(list(na_col), length(missing_cols))
  )
  data.table::setcolorder(df, annotation_cols)
  df
}
