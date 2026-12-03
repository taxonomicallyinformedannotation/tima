#' Validate Inputs for prepare_annotations_sirius
#'
#' @description Internal helper to validate inputs for
#'     prepare_annotations_sirius.
#'     Checks version, output paths, and structure file existence.
#'
#' @param sirius_version [character] SIRIUS version ("5", "6", or
#'     coercible to those).
#' @param output_ann [character] Output path for annotations.
#' @param output_can [character] Output path for CANOPUS.
#' @param output_for [character] Output path for formulas.
#' @param str_stereo [character] Path to stereo file.
#' @param str_met [character] Path to metadata file.
#' @param str_tax_cla [character] Path to ClassyFire taxonomy.
#' @param str_tax_npc [character] Path to NPClassifier taxonomy.
#' @param max_analog_abs_mz_error [numeric] Maximum allowed absolute m/z
#'     deviation (Da) for keeping SIRIUS spectral analog hits.
#'
#' @include coerce_utils.R
#'
#' @return NULL (invisible). Stops on validation failure.
#' @keywords internal
validate_sirius_inputs <- function(
  sirius_version,
  output_ann,
  output_can,
  output_for,
  str_stereo,
  str_met,
  str_tax_cla,
  str_tax_npc,
  max_analog_abs_mz_error
) {
  if (!sirius_version %in% c("5", "6", 5, 6)) {
    cli::cli_abort(
      "sirius_version must be '5' or '6', got {.val {sirius_version}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  output_paths <- list(
    output_ann = output_ann,
    output_can = output_can,
    output_for = output_for
  )

  validate_all_single_strings(output_paths, "Output path(s)")

  validate_file_existence(
    file_list = list(
      str_stereo = str_stereo,
      str_met = str_met,
      str_tax_cla = str_tax_cla,
      str_tax_npc = str_tax_npc
    ),
    allow_null = FALSE
  )

  validate_numeric_range(
    value = max_analog_abs_mz_error,
    min_value = 0,
    max_value = Inf,
    param_name = "max_analog_abs_mz_error",
    context = paste(
      "Maximum absolute precursor m/z deviation for keeping",
      "SIRIUS spectral analog candidates"
    )
  )

  invisible(NULL)
}

#' Get SIRIUS Version-Specific Filenames
#'
#' @description Internal helper returning a list of expected filenames (v5) or
#'     regex patterns (v6) for matching SIRIUS output files. The v6 patterns
#'     accept any suffix after the base name (e.g. \code{_all.tsv},
#'     \code{-15.tsv}, \code{_analog_top-15.tsv}).
#'
#' @param version [character] "5" or "6".
#'
#' @return Named list with keys: canopus, formulas, structures, denovo,
#'     spectral.
#'     Values are fixed filenames (v5) or regex patterns (v6).
#' @keywords internal
get_sirius_filenames <- function(version) {
  if (version == "5") {
    list(
      canopus = "canopus_compound_summary.tsv",
      formulas = "formula_identifications_all.tsv",
      structures = "compound_identifications_all.tsv",
      denovo = NULL,
      spectral = NULL
    )
  } else {
    list(
      canopus = "canopus_formula_summary[^/]*\\.tsv$",
      formulas = "(^|/)formula_identifications[^/]*\\.tsv$",
      structures = "(^|/)structure_identifications[^/]*\\.tsv$",
      denovo = "denovo_structure_identifications[^/]*\\.tsv$",
      spectral = "spectral_matches[^/]*\\.tsv$"
    )
  }
}

#' Load SIRIUS Result Tables
#'
#' @description Internal helper to load CANOPUS, formulas, structures, and
#'     denovo tables from a SIRIUS output directory/zip.
#'
#' @param input_directory [character] Path to SIRIUS output (directory
#'     or zip).
#' @param version [character] "5" or "6".
#'
#' @return Named list with canopus, formulas, structures, denovo, spectral data
#'     frames.
#' @keywords internal
load_sirius_tables <- function(input_directory, version) {
  fnames <- get_sirius_filenames(version)
  log_debug("Loading SIRIUS tables (version %s)", version)

  canopus <- read_from_sirius_zip(input_directory, file = fnames$canopus)
  if (
    version == "6" && nrow(canopus) > 0L && "formulaRank" %in% names(canopus)
  ) {
    fr_can <- .parse_integer_vector(canopus$formulaRank)
    canopus <- canopus[which(!is.na(fr_can) & fr_can == 1L), ]
  }

  formulas <- read_from_sirius_zip(input_directory, file = fnames$formulas)
  if (
    version == "6" && nrow(formulas) > 0L && "formulaRank" %in% names(formulas)
  ) {
    fr_for <- .parse_integer_vector(formulas$formulaRank)
    formulas <- formulas[which(!is.na(fr_for) & fr_for == 1L), ]
  }

  structures <- read_from_sirius_zip(input_directory, file = fnames$structures)

  files <- tryCatch(
    list(Name = .get_sirius_zip_names(input_directory)),
    error = function(e) {
      invisible(e)
      out <- list()
      out$Name <- list.files(input_directory, recursive = TRUE)
      out
    }
  )

  denovo <- tidytable::tidytable(mappingFeatureId = NA_character_)
  if (!is.null(fnames$denovo) && any(grepl(fnames$denovo, files$Name))) {
    denovo <- read_from_sirius_zip(input_directory, file = fnames$denovo)
  }

  spectral <- tidytable::tidytable(mappingFeatureId = NA_character_)
  if (!is.null(fnames$spectral)) {
    spectral_files <- files$Name[grepl(fnames$spectral, files$Name)]
    if (length(spectral_files) > 0L) {
      spectral <- lapply(
        spectral_files,
        function(x) {
          read_sirius_internal_file(input_directory, x) |>
            tidytable::mutate(.sirius_source_file = x)
        }
      ) |>
        tidytable::bind_rows()
    }
  }

  log_debug(
    "Loaded SIRIUS tables: CANOPUS=%d, formulas=%d, structures=%d, denovo=%d, spectral=%d rows",
    nrow(canopus),
    nrow(formulas),
    nrow(structures),
    nrow(denovo),
    nrow(spectral)
  )

  list(
    canopus = canopus,
    formulas = formulas,
    structures = structures,
    denovo = denovo,
    spectral = spectral
  )
}

#' Load SIRIUS Structure Summaries
#'
#' @description Internal helper to load per-feature structure candidate
#'     summaries.
#'
#' @param input_directory [character] Path to SIRIUS output.
#'
#' @return Data frame with structure summaries (bound rows), or empty tidytable.
#' @keywords internal
load_sirius_summaries <- function(input_directory) {
  zip_list <- tryCatch(
    list(Name = .get_sirius_zip_names(input_directory)),
    error = function(e) {
      invisible(e)
      out <- list()
      out$Name <- list.files(input_directory)
      out
    }
  )
  summary_files <- zip_list$Name[grepl(
    "structure_candidates.tsv",
    zip_list$Name,
    fixed = TRUE
  )]
  if (length(summary_files) == 0L) {
    log_debug("No structure candidate summaries found")
    return(tidytable::tidytable())
  }
  base_name <- basename(input_directory) |>
    gsub(pattern = ".zip", replacement = "", fixed = TRUE)
  summary_files <- summary_files |>
    gsub(pattern = base_name, replacement = "") |>
    gsub(pattern = "^/", replacement = "")
  log_debug("Loading %d structure summary files", length(summary_files))
  summaries <- lapply(
    summary_files,
    function(x) read_from_sirius_zip(input_directory, file = x)
  )
  names(summaries) <- summary_files |>
    pre_harmonize_names_sirius() |>
    harmonize_names_sirius()
  summaries <- summaries[vapply(summaries, nrow, integer(1L)) > 0L]
  if (length(summaries) == 0L) {
    return(tidytable::tidytable())
  }
  tidytable::bind_rows(summaries, .id = "feature_id")
}

#' Create Empty SIRIUS Annotations Template
#'
#' @description Internal helper returning an empty template with all expected
#'     SIRIUS-specific columns when no data is available.
#'
#' @return Data frame (tidytable) with SIRIUS-specific columns, 1 row of NAs.
#' @keywords internal
create_empty_sirius_annotations <- function() {
  fake_annotations_columns() |>
    tidytable::mutate(
      feature_pred_tax_cla_02sup_val = NA_character_,
      feature_pred_tax_cla_02sup_score = NA_real_,
      feature_pred_tax_cla_03cla_val = NA_character_,
      feature_pred_tax_cla_03cla_score = NA_real_,
      feature_pred_tax_cla_04dirpar_val = NA_character_,
      feature_pred_tax_cla_04dirpar_score = NA_real_,
      feature_pred_tax_npc_01pat_val = NA_character_,
      feature_pred_tax_npc_01pat_score = NA_real_,
      feature_pred_tax_npc_02sup_val = NA_character_,
      feature_pred_tax_npc_02sup_score = NA_real_,
      feature_pred_tax_npc_03cla_val = NA_character_,
      feature_pred_tax_npc_03cla_score = NA_real_,
      candidate_count_sirius_peaks_explained = NA_integer_,
      candidate_score_sirius_intensity = NA_real_,
      candidate_score_sirius_isotope = NA_real_,
      candidate_score_sirius_sirius = NA_real_,
      candidate_score_sirius_tree = NA_real_,
      candidate_score_sirius_zodiac = NA_real_,
      candidate_score_sirius_confidence = NA_real_,
      candidate_score_sirius_csi = NA_real_,
      candidate_score_sirius_msnovelist = NA_real_
    ) |>
    tidytable::select(
      -candidate_structure_error_rt,
      -candidate_score_similarity,
      -candidate_count_similarity_peaks_matched
    )
}
