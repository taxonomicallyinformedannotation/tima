#' mzTab app save utilities
#'
#' @description Internal helpers used by `inst/app.R` to decide whether an
#' uploaded mzTab should be expanded into TIMA source files.
#' @include logs_utils.R
#' @include adduct_universe.R
#' @keywords internal
#' @name mztab_app_utils
NULL

#' Plan mzTab-derived save outputs for the app.
#'
#' @description Files derived from an earlier upload are written again: they are
#'   named after the mzTab, and another one can have the same name.
#'
#' @param mztab_path `character(1)` Path to the copied mzTab file in
#'   `data/source`.
#' @param data_source_path `character(1)` TIMA source directory.
#' @param features_path `character(1) | NULL` Existing feature file path, if any.
#' @param spectra_path `character(1) | NULL` Existing spectra file path, if any.
#' @param metadata_path `character(1) | NULL` Existing metadata file path, if any.
#'
#' @return A list with:
#'   - `resolved`: explicit files.
#'   - `write`: paths of the other files, to be generated from the mzTab.
#'   - `needs_read`: whether `read_mztab()` must run.
#' @keywords internal
plan_mztab_app_outputs <- function(
  mztab_path,
  data_source_path,
  features_path = NULL,
  spectra_path = NULL,
  metadata_path = NULL
) {
  resolved <- list(
    features = features_path,
    spectra = spectra_path,
    metadata = metadata_path
  )
  write <- list(features = NULL, spectra = NULL, metadata = NULL)
  if (is.null(mztab_path) || !nzchar(mztab_path)) {
    return(list(resolved = resolved, write = write, needs_read = FALSE))
  }

  stem <- tools::file_path_sans_ext(basename(mztab_path))
  outputs <- list(
    features = file.path(data_source_path, paste0(stem, "_features.tsv")),
    spectra = file.path(data_source_path, paste0(stem, "_spectra.mgf")),
    metadata = file.path(data_source_path, paste0(stem, "_metadata.tsv"))
  )
  missing <- vapply(resolved, is.null, logical(1L))
  write[missing] <- outputs[missing]

  list(resolved = resolved, write = write, needs_read = any(missing))
}
