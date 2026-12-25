#' Validate Input Parameters for change_params_small
#'
#' @description Internal helper to validate parameters before processing.
#'
#' @param ms_pol MS polarity parameter
#'
#' @return NULL (stops on validation error)
#' @noRd
validate_params_small_inputs <- function(ms_pol) {
  if (!is.null(ms_pol) && !ms_pol %in% c("pos", "neg")) {
    .abort_text(
      c(
        "ms_pol must be either 'pos' or 'neg'",
        "x" = as.character(ms_pol)
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  invisible(NULL)
}

#' Copy File to Target Directory
#'
#' @description Internal helper to copy a file to destination with validation.
#'
#' @param file_path Character path to source file
#' @param target_dir Character path to target directory
#' @param file_description Character description for error messages
#'
#' @return Character path to the copied file
#' @noRd
copy_file_to_target <- function(file_path, target_dir, file_description) {
  if (!file.exists(file_path)) {
    .abort_text(
      c(
        paste0(file_description, " file does not exist"),
        "x" = file_path
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  # Used in place when already there, at any depth
  source_path <- normalizePath(file_path, winslash = "/")
  target_root <- paste0(
    normalizePath(target_dir, winslash = "/", mustWork = FALSE),
    "/"
  )
  if (startsWith(source_path, target_root)) {
    return(file.path(
      target_dir,
      substring(source_path, nchar(target_root) + 1L)
    ))
  }

  target_path <- file.path(target_dir, basename(file_path))
  log_debug(
    "Copying %s from %s to %s",
    file_description,
    file_path,
    target_path
  )

  copied <- if (dir.exists(file_path)) {
    # file.copy() would keep the files of an earlier directory of this name
    unlink(target_path, recursive = TRUE)
    file.copy(from = file_path, to = target_dir, recursive = TRUE)
  } else {
    file.copy(from = file_path, to = target_path, overwrite = TRUE)
  }
  if (!all(copied)) {
    .abort_text(
      c(
        paste0(file_description, " could not be copied"),
        "x" = file_path
      ),
      class = c("tima_runtime_error", "tima_error"),
      call = NULL
    )
  }

  target_path
}

#' Create YAML Null Handler
#'
#' @description Internal helper to handle NA to YAML null conversion.
#'
#' @return Function that converts NA to verbatim "null" for YAML
#' @noRd
create_yaml_null_handler <- function() {
  function(x) {
    if (!is.na(x)) {
      return(x)
    }
    res <- "null"
    class(res) <- "verbatim"
    res
  }
}

#' @title Change Parameters (Convenience Function)
#'
#' @description Updates TIMA workflow parameters for quick setup with a
#'     simplified
#' interface. This function modifies the prepare_params YAML configuration file
#' by copying provided input files to the appropriate directories and updating
#' parameter values.
#'
#' @include create_dir.R
#' @include get_default_paths.R
#' @include go_to_cache.R
#' @include load_yaml_files.R
#' @include logs_utils.R
#'
#' @param fil_pat Character. Job identifier/pattern for output files (optional)
#' @param fil_fea_raw Character. Path to features file (e.g., from
#'     mzmine/SIRIUS)
#' @param fil_met_raw Character. Path to metadata file (optional if single
#'     taxon)
#' @param fil_sir_raw Character. Path to SIRIUS annotations directory/zip
#' @param fil_spe_raw Character. Path to spectra file (MGF format with MS1/MS2)
#' @param fil_ann_mzm Character. Path to mzmine annotations file
#' @param fil_mzt_raw Character. Path to an mzTab-M file whose identifications
#'     are used as annotations. Features and spectra must be given too
#' @param ms_pol Character. MS polarity: "pos" or "neg"
#' @param org_tax Character. Scientific name for single-taxon experiments
#' @param hig_evi Logical. Filter for high evidence candidates only
#' @param summarize Logical. Keep only the best candidate of each feature
#' @param cache_dir Character. Cache directory path (for testing; uses
#'     go_to_cache() if NULL)
#'
#' @section Working directory:
#' The function works inside the cache (`cache_dir`, or the default cache
#' entered through [go_to_cache()]), so relative file paths resolve against
#' the cache. It restores the caller's working directory when it returns,
#' also on error. See [go_to_cache()] for the contract.
#'
#' @details
#' This function:
#' \itemize{
#'   \item Validates all input files exist before copying
#'   \item Copies files to standardized cache locations
#'   \item Updates the prepare_params YAML configuration
#'   \item Handles NA values properly for YAML null representation
#' }
#' [run_tima()] uses the new values directly. To run single steps, call
#' [prepare_params()] first, which writes the parameters that they read.
#'
#' The paths of SIRIUS, mzmine and mzTab-M annotations and the taxon belong to
#' one data set: those not given are cleared. Other parameters not given stay as
#' they are.
#'
#' @return Invisible NULL. Modifies prepare_params YAML as side effect.
#'
#' @family workflow
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Setup complete workflow parameters
#' copy_backbone()
#' change_params_small(
#'   fil_pat = "gentiana_experiment",
#'   fil_fea_raw = "data/raw/features.csv",
#'   fil_met_raw = "data/raw/metadata.tsv",
#'   fil_sir_raw = "data/raw/sirius_output.zip",
#'   fil_spe_raw = "data/raw/spectra.mgf",
#'   fil_ann_mzm = "data/raw/mzmine_annotations.csv",
#'   fil_mzt_raw = "data/raw/annotations.mztab",
#'   ms_pol = "pos",
#'   org_tax = "Gentiana lutea",
#'   hig_evi = TRUE,
#'   summarize = FALSE
#' )
#' }
change_params_small <- function(
  fil_pat = NULL,
  fil_fea_raw = NULL,
  fil_met_raw = NULL,
  fil_sir_raw = NULL,
  fil_spe_raw = NULL,
  fil_ann_mzm = NULL,
  fil_mzt_raw = NULL,
  ms_pol = NULL,
  org_tax = NULL,
  hig_evi = NULL,
  summarize = NULL,
  cache_dir = NULL
) {
  validate_params_small_inputs(ms_pol = ms_pol)

  log_info("Updating workflow parameters")

  # Work inside cache_dir (or the default cache) for the duration of this
  # function only
  old_wd <- .enter_cache_dir(cache_dir)
  on.exit(.leave_cache_dir(old_wd), add = TRUE)

  paths <- get_default_paths()
  paths_data_source <- paths$data$source$path
  paths_data_interim_annotations <- paths$data$interim$annotations$path

  create_dir(paths_data_source)
  create_dir(paths_data_interim_annotations)

  yaml_data <- load_yaml_files()
  yaml_small <- yaml_data$yamls_params$prepare_params

  if (!is.null(fil_pat)) {
    log_debug("Setting file pattern to: %s", fil_pat)
    yaml_small$files$pattern <- fil_pat
  }

  if (!is.null(fil_fea_raw)) {
    yaml_small$files$features$raw <- copy_file_to_target(
      file_path = fil_fea_raw,
      target_dir = paths_data_source,
      file_description = "Features"
    )
  }

  if (!is.null(fil_met_raw)) {
    yaml_small$files$metadata$raw <- copy_file_to_target(
      file_path = fil_met_raw,
      target_dir = paths_data_source,
      file_description = "Metadata"
    )
  }

  if (!is.null(fil_sir_raw)) {
    yaml_small$files$annotations$raw$sirius <- copy_file_to_target(
      file_path = fil_sir_raw,
      target_dir = paths_data_interim_annotations,
      file_description = "SIRIUS annotations"
    )
  } else {
    # Explicitly set to NA if not provided
    yaml_small$files$annotations$raw$sirius <- NA
  }

  if (!is.null(fil_spe_raw)) {
    yaml_small$files$spectral$raw <- copy_file_to_target(
      file_path = fil_spe_raw,
      target_dir = paths_data_source,
      file_description = "Spectra"
    )
  }

  if (
    is.null(yaml_small$files$annotations$raw$spectral) ||
      !is.list(yaml_small$files$annotations$raw$spectral)
  ) {
    yaml_small$files$annotations$raw$spectral <- list(mzmine = NA)
  }
  if (!is.null(fil_ann_mzm)) {
    yaml_small$files$annotations$raw$spectral$mzmine <- copy_file_to_target(
      file_path = fil_ann_mzm,
      target_dir = paths_data_interim_annotations,
      file_description = "mzmine annotations"
    )
  } else {
    yaml_small$files$annotations$raw$spectral$mzmine <- NA
  }

  if (is.null(yaml_small$files$mztab) || !is.list(yaml_small$files$mztab)) {
    yaml_small$files$mztab <- list(raw = NA)
  }
  if (!is.null(fil_mzt_raw)) {
    yaml_small$files$mztab$raw <- copy_file_to_target(
      file_path = fil_mzt_raw,
      target_dir = paths_data_source,
      file_description = "mzTab"
    )
  } else {
    yaml_small$files$mztab$raw <- NA
  }

  if (!is.null(ms_pol)) {
    log_debug("Setting MS polarity to: %s", ms_pol)
    yaml_small$ms$polarity <- ms_pol
  }

  if (!is.null(org_tax)) {
    log_debug("Setting organism taxonomy to: %s", org_tax)
    yaml_small$organisms$taxon <- org_tax
  } else {
    yaml_small$organisms$taxon <- NA
  }

  if (!is.null(hig_evi)) {
    log_debug("Setting high evidence filter: %s", hig_evi)
    yaml_small$options$high_evidence <- hig_evi
  }

  if (!is.null(summarize)) {
    log_debug("Setting summarize option: %s", summarize)
    yaml_small$options$summarize <- summarize
  }

  output_path <- paths$params$prepare_params
  log_info("Writing updated parameters to: %s", output_path)

  yaml::write_yaml(
    x = yaml_small,
    file = output_path,
    handlers = list(logical = create_yaml_null_handler())
  )

  log_success("Parameters successfully updated")

  invisible(NULL)
}
