#' @title Export spectra to RDS file
#'
#' @description Exports a Spectra object to an RDS file format for efficient
#' storage and later retrieval. Only exports spectra with valid compound IDs.
#'
#' @include create_dir.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include validations_params.R
#'
#' @param file Path where spectra will be exported as RDS file
#' @param spectra Spectra object containing spectral data to export
#'
#' @return NULL (invisibly). Saves spectra to file as a side effect.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Export spectra to RDS file
#' library(Spectra)
#' export_spectra_rds(
#'   file = "data/processed/spectra.rds",
#'   spectra = my_spectra_object
#' )
#' }
export_spectra_rds <- function(file, spectra) {
  validate_character(file, param_name = "file", allow_empty = FALSE)

  if (!inherits(spectra, "Spectra")) {
    cli::cli_abort(
      "spectra must be a Spectra object",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  valid_spectra <- spectra[!is.na(spectra$compound_id)]

  n_dropped <- length(spectra) - length(valid_spectra)
  if (n_dropped > 0L) {
    log_warn("Dropping %d spectra without compound ID or name", n_dropped)
  }

  # Still write the (empty) object: callers such as `format = "file"` targets
  # expect the output file to exist
  if (length(valid_spectra) == 0L) {
    log_warn("No spectra with valid compound IDs to export")
  }

  log_debug("Exporting %d spectra to: %s", length(valid_spectra), file)

  ensure_directory_exists(dirname(file))

  saveRDS(valid_spectra, file = file)

  invisible(NULL)
}
