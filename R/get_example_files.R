#' @title Get example files
#'
#' @description This function downloads example data files for testing and
#'     demonstration purposes. Supports downloading features, metadata, SIRIUS
#'     annotations, mass spectra, and spectral libraries with retention times.
#'
#' @include get_default_paths.R
#' @include get_file.R
#' @include go_to_cache.R
#' @include logs_utils.R
#'
#' @param example Character vector specifying which example files to download.
#' Valid options: "features", "metadata", "sirius", "spectra",
#'     "spectral_lib_with_rt"
#' @param in_cache Logical whether to store files in the cache directory
#'     (default: TRUE)
#'
#' @section Working directory:
#' With `in_cache = TRUE`, files are downloaded inside the cache and the
#' caller's working directory is restored when the function returns, also on
#' error. Call [go_to_cache()] afterwards to work with the downloaded files
#' through relative paths. See [go_to_cache()] for the contract.
#'
#' @return NULL (invisibly). Downloads files as a side effect.
#'
#' @family data-retrieval
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Download features and metadata examples
#' get_example_files(example = c("features", "metadata"))
#'
#' # Download all example files to cache
#' get_example_files(
#'   example = c("features", "metadata", "sirius", "spectra"),
#'   in_cache = TRUE
#' )
#' }
get_example_files <- function(
  example = c("features", "metadata", "sirius", "spectra"),
  in_cache = TRUE
) {
  valid_examples <- c(
    "features",
    # "hmdb_is",
    "metadata",
    "sirius",
    "spectra",
    "spectral_lib_with_rt"
  )

  if (!is.character(example) || length(example) == 0L) {
    cli::cli_abort(
      "{.arg example} must be a non-empty character vector",
      class = c("tima_validation_error", "tima_error")
    )
  }

  invalid_examples <- setdiff(example, valid_examples)
  if (length(invalid_examples) > 0L) {
    cli::cli_abort(
      c(
        "invalid {.arg example} value{?s}: {.val {invalid_examples}}",
        "i" = "Valid options: {.val {valid_examples}}"
      ),
      class = c("tima_validation_error", "tima_error")
    )
  }

  if (!is.logical(in_cache) || length(in_cache) != 1L) {
    cli::cli_abort(
      "{.arg in_cache} must be a single logical value",
      class = c("tima_validation_error", "tima_error")
    )
  }

  log_debug(
    "Downloading %d example file(s): %s",
    length(example),
    paste(example, collapse = ", ")
  )

  paths <- get_default_paths()

  if (in_cache) {
    old_wd <- getwd()
    on.exit(.leave_cache_dir(old_wd), add = TRUE)
  }
  download_example_files_impl(
    example = example,
    in_cache = in_cache,
    paths = paths,
    download_file = function(url, export) {
      get_file(url = url, export = export)
    },
    download_sirius = function() {
      get_example_sirius(
        url = paths$urls$examples$sirius,
        export = paths$data$interim$annotations$example_sirius
      )
    },
    enter_cache = function() {
      go_to_cache()
    }
  )

  log_info("Downloaded %d example file(s)", length(example))
  invisible(NULL)
}

#' Download selected example files using injected dependencies
#' @noRd
download_example_files_impl <- function(
  example,
  in_cache,
  paths,
  download_file,
  download_sirius,
  enter_cache
) {
  # Navigate to cache if requested
  if (in_cache) {
    enter_cache()
  }

  # Download each requested example file
  if ("features" %in% example) {
    log_debug("Downloading features example")
    download_file(
      url = paths$urls$examples$features,
      export = paths$data$source$features
    )
  }
  if ("metadata" %in% example) {
    log_debug("Downloading metadata example")
    download_file(
      url = paths$urls$examples$metadata,
      export = paths$data$source$metadata
    )
  }

  if ("sirius" %in% example) {
    log_debug("Downloading SIRIUS examples")
    download_sirius()
  }

  if ("spectra" %in% example) {
    log_debug("Downloading spectra example")
    download_file(
      url = paths$urls$examples$spectra,
      export = paths$data$source$spectra
    )
  }

  if ("spectral_lib_with_rt" %in% example) {
    log_debug("Downloading spectral library with retention times")
    download_file(
      url = paths$urls$examples$spectral_lib_mini$with_rt,
      export = paths$data$source$libraries$spectra$exp$with_rt
    )
  }

  invisible(NULL)
}

#' Download SIRIUS v5 and v6 example annotation files
#' @noRd
get_example_sirius <- function(
  url = get_default_paths()$urls$examples$sirius,
  export = get_default_paths()$data$interim$annotations$example_sirius
) {
  if (!is.list(url) || is.null(url$v5) || is.null(url$v6)) {
    cli::cli_abort(
      "{.arg url} must be a list with {.field v5} and {.field v6} elements",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (!is.list(export) || is.null(export$v5) || is.null(export$v6)) {
    cli::cli_abort(
      "{.arg export} must be a list with {.field v5} and {.field v6} elements",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  log_debug("Downloading SIRIUS example files (v5 and v6)")

  # Download SIRIUS v5 example
  get_file(url = url$v5, export = export$v5)

  # Download SIRIUS v6 example (with path adjustment)
  v6_export <- adjust_sirius_v6_export_path(export$v6)
  get_file(url = url$v6, export = v6_export)

  log_info("Downloaded SIRIUS examples")
  invisible(NULL)
}

#' @noRd
adjust_sirius_v6_export_path <- function(path) {
  gsub(pattern = "_6", replacement = "", x = path, fixed = TRUE)
}
