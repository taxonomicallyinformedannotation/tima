#' @title Resolve file path
#'
#' @description Resolves file paths by checking multiple locations, handling
#'     the difference between installed packages (where inst/ is removed) and
#'     development environments (where inst/ exists). Tries paths in order
#'     until one is found.
#'
#' @include get_default_paths.R
#' @include parse_cli_params.R
#' @include parse_yaml_params.R
#' @include validations_utils.R
#' @include validations_params.R
#'
#' @param base_path Base path to resolve. Can include "inst/" which will be
#'     handled appropriately for installed vs development environments.
#'
#' @return Character string of the resolved absolute path that exists
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Resolve a path that may or may not include inst/
#' resolved <- get_path("inst/params/default.yaml")
#' # Returns correct path whether in dev or installed package
#' }
get_path <- function(base_path) {
  validate_character(base_path, param_name = "base_path", allow_empty = FALSE)

  # Try 1: Check if base path exists as-is
  if (file.exists(base_path)) {
    return(base_path)
  }

  # Try 2: Remove leading or path-segment "inst/" (for installed packages)
  # In installed packages, files from inst/ are moved to package root
  path_without_inst <- if (grepl("^inst(?:/|$)", base_path, perl = TRUE)) {
    sub("^inst/?", "", base_path, perl = TRUE)
  } else if (grepl("/inst(?=/|$)", base_path, perl = TRUE)) {
    sub("/inst(?=/|$)", "", base_path, perl = TRUE)
  } else {
    base_path
  }

  if (file.exists(path_without_inst)) {
    return(path_without_inst)
  }

  # Try 3: Replace leading or path-segment "inst" with package install dir
  pkg_dir <- system.file(package = "tima")
  path_with_pkg_dir <- if (grepl("^inst(?:/|$)", base_path, perl = TRUE)) {
    rel <- sub("^inst/?", "", base_path, perl = TRUE)
    if (nzchar(rel)) file.path(pkg_dir, rel) else pkg_dir
  } else if (grepl("/inst(?=/|$)", base_path, perl = TRUE)) {
    rel <- sub("^.*?/inst/?", "", base_path, perl = TRUE)
    if (nzchar(rel)) file.path(pkg_dir, rel) else pkg_dir
  } else {
    base_path
  }

  if (file.exists(path_with_pkg_dir)) {
    return(path_with_pkg_dir)
  }

  # If none of the paths exist, return the last attempt and let caller handle
  path_with_pkg_dir
}
