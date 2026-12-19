#' @title Import spectra
#'
#' @description This function imports mass spectra from various file formats
#'     (.mgf, .msp, .rds), harmonizes metadata field names, filters by MS level
#' and polarity, optionally combines replicate spectra, and sanitizes peak data.
#'
#' @include read_mgf_opti.R
#' @include sanitize_spectra.R
#' @include logs_utils.R
#'
#' @param file Character string path to the spectrum file (.mgf, .msp, or .rds)
#' @param cutoff Numeric absolute minimal intensity threshold (default: NULL)
#' @param dalton Numeric Dalton tolerance for peak matching (default: 0.01)
#' @param min_fragments Integer minimum number of fragment peaks required to
#'     keep a spectrum after sanitization (default: 1)
#' @param polarity Character string for polarity filtering: "pos", "neg", or NA
#'     to keep all (default: NA)
#' @param ppm Numeric PPM tolerance for peak matching (default: 10)
#' @param sanitize Logical flag indicating whether to sanitize spectra (default:
#'     TRUE)
#' @param combine Logical flag indicating whether to combine replicate spectra
#'     (default: TRUE)
#' @param relative_intensity Numeric relative base-peak intensity cutoff in
#'     `[0, 1)` applied before peak normalization during sanitization (default:
#'     `DEFAULT_MS2_RELATIVE_INTENSITY`, `0.0001`).
#' @param adaptive_noise Logical flag enabling adaptive m/z-aware MS2
#'     noise-floor denoising and local minor-peak density cap during
#'     sanitization (default: `DEFAULT_MS2_ADAPTIVE_NOISE`, `TRUE`).
#' @param artifact_min_prevalence Numeric minimum precursor prevalence fraction
#'     to flag recurring MS2 electronic-artifact peaks (default:
#'     `DEFAULT_MS2_ARTIFACT_MIN_PREVALENCE`, `0.25`), or `NULL` to disable.
#' @param mask_recurring_artifacts Logical flag indicating whether flagged
#'     recurring artifact peaks should be removed during sanitization (default:
#'     `DEFAULT_MS2_MASK_RECURRING_ARTIFACTS`, `FALSE`).
#'
#' @return Spectra object containing the imported and processed spectra
#'
#' @family mass-spectrometry
#' @concept EDAM:operation_1812 Parsing
#' @concept EDAM:data_0943 Mass spectrum
#' @concept EDAM:format_3651 MGF
#'
#' @export
#'
#' @examples
#' \dontrun{
#' get_file(
#'   url = get_default_paths()$urls$examples$spectra_mini,
#'   export = get_default_paths()$data$source$spectra
#' )
#' import_spectra(file = get_default_paths()$data$source$spectra)
#' import_spectra(
#'   file = get_default_paths()$data$source$spectra,
#'   sanitize = FALSE
#' )
#' }
import_spectra <- function(
  file,
  cutoff = NULL,
  dalton = 0.01,
  min_fragments = 1L,
  polarity = NA,
  ppm = 10,
  sanitize = TRUE,
  combine = TRUE,
  relative_intensity = DEFAULT_MS2_RELATIVE_INTENSITY,
  adaptive_noise = DEFAULT_MS2_ADAPTIVE_NOISE,
  artifact_min_prevalence = DEFAULT_MS2_ARTIFACT_MIN_PREVALENCE,
  mask_recurring_artifacts = DEFAULT_MS2_MASK_RECURRING_ARTIFACTS
) {
  .import_spectra_validate_args(
    file = file,
    cutoff = cutoff,
    dalton = dalton,
    polarity = polarity,
    ppm = ppm
  )

  log_info("Importing spectra from: %s", file)
  log_debug(
    "Parameters: cutoff=%s, dalton=%.2f, ppm=%.2f, polarity=%s",
    ifelse(
      test = is.null(cutoff),
      yes = "dynamic",
      no = sprintf("%.2f", cutoff)
    ),
    dalton,
    ppm,
    ifelse(test = is.na(polarity), yes = "all", no = polarity)
  )

  file_ext <- .import_spectra_file_ext(file)
  spectra <- .import_spectra_read(file = file, file_ext = file_ext)

  n_initial <- length(spectra)
  log_info("Loaded %d spectra from file", n_initial)

  if (n_initial == 0L) {
    log_warn("No spectra found in file")
    return(spectra)
  }

  if (file_ext == "rds" && isFALSE(sanitize) && isFALSE(combine)) {
    log_debug("Using fast RDS import path for already-processed spectra")
    return(.prepare_rds_spectra_fast(spectra = spectra, polarity = polarity))
  }

  if (0L %in% spectra@backend@spectraData$precursorCharge) {
    n_unknown <- sum(spectra@backend@spectraData$precursorCharge == 0L)
    log_warn(
      "Found %d spectra with precursorCharge = 0 (unknown polarity - should be avoided in practice)",
      n_unknown
    )
  }

  spectra <- .harmonize_legacy_spectra_metadata(spectra, log_title_ids = TRUE)

  # Track how many MS1 (precursor-only) features were dropped during MS2
  # filtering. The count is attached as an attribute on the returned Spectra
  # so `annotate_spectra()` can emit a single warning when MS1 features are
  # silently skipped (mixed input). Zero when no MS-level filtering applies.
  ms2 <- .import_spectra_filter_ms_level(spectra)
  n_ms1_skipped <- ms2$n_ms1_skipped
  spectra <- .import_spectra_filter_massbank(ms2$spectra)

  spectra <- .filter_spectra_polarity(spectra, polarity)

  # Combine replicate spectra if requested
  if (combine && length(spectra) > 0L) {
    spectra <- .import_spectra_combine(spectra, dalton = dalton, ppm = ppm)
  }

  # Sanitize spectra if requested
  artifacts_df <- NULL
  if (sanitize) {
    n_before <- length(spectra)
    log_debug(
      "Sanitizing spectra (cutoff=%s, adaptive_noise=%s, relative_intensity=%.4f)",
      ifelse(is.null(cutoff), "adaptive", as.character(cutoff)),
      as.character(adaptive_noise),
      relative_intensity
    )
    san_args <- list(
      spectra = spectra,
      cutoff = cutoff,
      dalton = dalton,
      min_fragments = min_fragments,
      ppm = ppm
    )
    san_formals <- names(formals(sanitize_spectra))
    if (any(c("...", "relative_intensity") %in% san_formals)) {
      san_args$relative_intensity <- relative_intensity
      san_args$artifact_min_prevalence <- artifact_min_prevalence
      san_args$mask_recurring_artifacts <- mask_recurring_artifacts
    }
    if (any(c("...", "adaptive_noise") %in% san_formals)) {
      san_args$adaptive_noise <- adaptive_noise
    }
    spectra <- do.call(sanitize_spectra, san_args)
    artifacts_df <- attr(spectra, "tima_recurring_artifacts")
    n_after <- length(spectra)
    log_debug("Sanitization complete: %d -> %d spectra", n_before, n_after)
  }

  log_info(
    "Import complete: %d spectra ready for analysis",
    length(spectra)
  )

  # Propagate the MS1-skip count and artifact summary as attributes so
  # callers (annotate_spectra / create_edges_spectra) can inspect them.
  attr(spectra, "tima_ms1_skipped") <- n_ms1_skipped
  if (!is.null(artifacts_df)) {
    attr(spectra, "tima_recurring_artifacts") <- artifacts_df
  }

  spectra
}

#' Validate the arguments of import_spectra
#'
#' @description Checks tolerances, polarity, the file argument, the cutoff and
#'     that the file exists, in that order, and aborts with a
#'     `tima_validation_error` on the first failure.
#'
#' @noRd
.import_spectra_validate_args <- function(file, cutoff, dalton, polarity, ppm) {
  # Validate numeric parameters first (cheapest checks)
  if (!is.numeric(dalton) || dalton <= 0 || !is.numeric(ppm) || ppm <= 0) {
    cli::cli_abort(
      "dalton and ppm tolerances must be positive numbers (dalton: {.val {dalton}}, ppm: {.val {ppm}})",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (!is.na(polarity) && !polarity %in% c("pos", "neg")) {
    cli::cli_abort(
      "polarity must be 'pos', 'neg', or NA, got {.val {polarity}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  # Validate file path (I/O check - more expensive)
  if (!is.character(file) || length(file) != 1L) {
    cli::cli_abort(
      "{.arg file} must be a single character string",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (!is.null(cutoff) && (!is.numeric(cutoff) || cutoff < 0)) {
    cli::cli_abort(
      "cutoff intensity must be non-negative or NULL, got {.val {cutoff}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (!file.exists(file)) {
    cli::cli_abort(
      c(
        "spectra file not found",
        "x" = file
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  invisible(NULL)
}

#' Extract the spectra file extension
#'
#' @description Takes the text after the last dot and drops anything from the
#'     first underscore on (MassBank naming convention, e.g. `msp_NIST`).
#'
#' @noRd
.import_spectra_file_ext <- function(file) {
  file |>
    stri_replace_all_regex(
      pattern = ".*\\.",
      replacement = "",
      vectorize_all = FALSE
    ) |>
    stri_replace_all_regex(
      pattern = "_.*",
      replacement = "",
      vectorize_all = FALSE
    )
}

#' Spectra readers by file extension
#'
#' @description Named list of functions taking a file path and returning a
#'     Spectra object, one per supported extension.
#'
#' @noRd
.import_spectra_readers <- list(
  mgf = function(file) {
    log_debug("Reading MGF file...")
    read_mgf_opti(f = file) |>
      Spectra::Spectra()
  },
  msp = function(file) {
    log_debug("Reading MSP file...")
    MsBackendMsp::readMsp(f = file) |>
      Spectra::Spectra()
  },
  rds = function(file) {
    log_debug("Reading RDS file...")
    readRDS(file = file)
  }
)

#' Read a spectra file with the reader for its extension
#'
#' @description Aborts with a `tima_validation_error` for an unsupported
#'     extension and wraps any reader failure in a `tima_runtime_error`.
#'
#' @noRd
.import_spectra_read <- function(file, file_ext) {
  tryCatch(
    {
      reader <- .import_spectra_readers[[file_ext]]
      if (is.null(reader)) {
        cli::cli_abort(
          "unsupported file format {.val {file_ext}}; supported formats: mgf, msp, rds",
          class = c("tima_validation_error", "tima_error"),
          call = NULL
        )
      }
      reader(file)
    },
    error = function(e) {
      if (inherits(e, "tima_error")) {
        stop(e)
      }
      log_error("Failed to import spectra: %s", conditionMessage(e))
      cli::cli_abort(
        c(
          "failed to import spectra",
          "x" = file,
          "i" = conditionMessage(e)
        ),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )
}

#' Keep MS2 spectra when an msLevel column is filled
#'
#' @description Returns a list with the filtered `spectra` and
#'     `n_ms1_skipped`, the number of spectra removed (0 when nothing was
#'     filtered).
#'
#' @noRd
.import_spectra_filter_ms_level <- function(spectra) {
  n_ms1_skipped <- 0L
  if (
    "msLevel" %in%
      colnames(spectra@backend@spectraData) &&
      !all(is.na(spectra@backend@spectraData$msLevel))
  ) {
    n_before <- length(spectra)
    spectra <- Spectra::filterMsLevel(object = spectra, msLevel. = 2L)
    n_after <- length(spectra)
    n_removed <- n_before - n_after
    if (n_removed > 0L) {
      n_ms1_skipped <- n_removed
      log_info(
        "Filtered to MS2 spectra: %d -> %d (%d removed)",
        n_before,
        n_after,
        n_removed
      )
    }
  }
  list(spectra = spectra, n_ms1_skipped = n_ms1_skipped)
}

#' Keep MS2 spectra by the MassBank fields
#'
#' @description Drops spectra without a precursor m/z (when that column
#'     exists) and spectra whose `Spectrum_type` is not "MS2" (when that column
#'     exists).
#'
#' @noRd
.import_spectra_filter_massbank <- function(spectra) {
  if ("precursorMz" %in% colnames(spectra@backend@spectraData)) {
    n_before <- length(spectra)
    spectra <- spectra[!is.na(spectra@backend@spectraData$precursorMz)]
    n_after <- length(spectra)
    log_debug(
      "Filtered to MS2 spectra (MassBank): %d -> %d spectra",
      n_before,
      n_after
    )
  }
  if ("Spectrum_type" %in% colnames(spectra@backend@spectraData)) {
    n_before <- length(spectra)
    spectra <- spectra[
      spectra@backend@spectraData$Spectrum_type %in% "MS2"
    ]
    n_after <- length(spectra)
    log_debug(
      "Filtered to MS2 spectra (MassBank): %d -> %d spectra",
      n_before,
      n_after
    )
  }
  spectra
}

#' Combine replicate spectra by feature ID
#'
#' @description Groups by `FEATURE_ID`, else by `SLAW_ID`, then combines
#'     spectra and their peaks; returns the input unchanged when neither column
#'     exists.
#'
#' @noRd
.import_spectra_combine <- function(spectra, dalton, ppm) {
  spec_cols <- colnames(spectra@backend@spectraData)
  id_col <- intersect(c("FEATURE_ID", "SLAW_ID"), spec_cols)
  if (length(id_col) == 0L) {
    return(spectra)
  }
  id_col <- id_col[[1L]]
  n_before <- length(spectra)
  log_info("Combining replicate spectra by %s", id_col)
  spectra <- spectra |>
    Spectra::combineSpectra(
      f = spectra[[id_col]],
      tolerance = dalton,
      ppm = ppm
    ) |>
    Spectra::combinePeaks(tolerance = dalton, ppm = ppm)
  n_after <- length(spectra)
  log_info("Combined replicates: %d -> %d spectra", n_before, n_after)
  spectra
}

.prepare_rds_spectra_fast <- function(spectra, polarity) {
  if (!methods::is(spectra, "Spectra")) {
    cli::cli_abort(
      "RDS file did not contain a Spectra object",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  spectra <- .harmonize_legacy_spectra_metadata(spectra)

  .filter_spectra_polarity(spectra, polarity)
}

#' Keep spectra whose precursor charge matches the requested polarity
#'
#' @description Keeps spectra whose precursor charge has the sign of
#'     `polarity` (any magnitude), and spectra with charge 0 or `NA` (no
#'     `CHARGE=` line), which carry no polarity information. Logs a warning
#'     with the number of dropped spectra.
#'
#' @param spectra Spectra object.
#' @param polarity "pos", "neg", or `NA` (no filtering).
#'
#' @return Filtered Spectra object.
#' @keywords internal
.filter_spectra_polarity <- function(spectra, polarity) {
  if (is.na(polarity)) {
    return(spectra)
  }
  n_before <- length(spectra)
  z <- Spectra::precursorCharge(spectra)
  want <- if (polarity == "pos") 1L else -1L
  spectra <- spectra[is.na(z) | z == 0L | sign(z) == want]
  n_dropped <- n_before - length(spectra)
  if (n_dropped > 0L) {
    log_warn(
      "Dropped %d of %d spectra with a precursor charge sign opposite to %s polarity",
      n_dropped,
      n_before,
      polarity
    )
  }
  spectra
}

#' Harmonize legacy MGF/RDS metadata field names and extract TITLE feature IDs
#' @noRd
.harmonize_legacy_spectra_metadata <- function(
  spectra,
  log_title_ids = FALSE
) {
  spec_cols <- colnames(spectra@backend@spectraData)
  ms_level_cols <- intersect(c("MSLEVEL", "MS_LEVEL"), spec_cols)
  if (length(ms_level_cols) > 0L) {
    spectra$msLevel <- as.integer(spectra[[ms_level_cols[[length(
      ms_level_cols
    )]]]])
  }
  prec_mz_cols <- intersect(
    c("PRECURSOR_MZ", "PrecursorMZ", "PrecursorMz", "precursor_mz"),
    spec_cols
  )
  if (length(prec_mz_cols) > 0L) {
    spectra$precursorMz <- as.numeric(spectra[[prec_mz_cols[[length(
      prec_mz_cols
    )]]]])
  }
  if ("spectrum_id" %in% spec_cols) {
    spectra$spectrum_id <- as.character(spectra$spectrum_id)
  }

  # Parse feature ID from TITLE field (e.g. "id:42, rt:168.84, mz:293.1762, ...")
  # Only if no dedicated ID field is already present.
  if (
    "TITLE" %in% spec_cols && !any(c("FEATURE_ID", "SLAW_ID") %in% spec_cols)
  ) {
    parsed_ids <- stri_match_first_regex(
      spectra@backend@spectraData$TITLE,
      "(?<![_a-zA-Z])id:(\\d+)"
    )[, 2L]
    if (!all(is.na(parsed_ids))) {
      if (log_title_ids) {
        log_debug(
          "Extracted FEATURE_ID from TITLE field for %d spectra",
          sum(!is.na(parsed_ids))
        )
      }
      spectra$FEATURE_ID <- parsed_ids
    }
    # parsed_ids has done its job once folded into spectra$FEATURE_ID; drop it
    # before downstream MS-level / polarity filtering copies `spectra`.
    rm(parsed_ids)
  }

  spectra
}
