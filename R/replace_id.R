#' @title Replace ID in file paths
#'
#' @description Replaces the default ID prefix in file paths with user-specified
#'     values. Handles GNPS job IDs and custom filename patterns. Useful for
#'     processing multiple datasets with consistent naming conventions.
#'
#' @details The function extracts the ID portion (everything before the first
#'     underscore) and replaces it with either a GNPS job ID or custom pattern.
#'     A file name without underscore has no ID and is returned as is, like
#'     one that already starts with the new ID.
#'     Example files are automatically detected and normalized.
#'
#' @include get_default_paths.R
#' @include get_params.R
#' @include validations_utils.R
#' @include validations_params.R
#'
#' @param x [character] The file path with default
#'     ID
#' @param user_filename [character] String for custom filename pattern
#'     (used if user_gnps is NULL)
#' @param user_gnps [character] String for GNPS job ID (takes
#'     precedence)
#' @param example_gnps [character] String for example GNPS job ID to
#'     detect
#'
#' @return Character string with ID replaced
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Replace with custom filename
#' replace_id("123456_features.tsv", user_filename = "MyData")
#' # Returns: "MyData_features.tsv"
#'
#' # Replace with GNPS ID
#' replace_id("path/123456_features.tsv", user_gnps = "abc123")
#' # Returns: "path/abc123_features.tsv"
#' }
replace_id <- function(
  x,
  user_filename = NULL,
  user_gnps = NULL,
  example_gnps = get_default_paths()$gnps$example
) {
  missing_filename <- missing(user_filename)
  missing_gnps <- missing(user_gnps)
  if (missing_filename || missing_gnps) {
    prep_params <- get_params(step = "prepare_params")
    if (missing_filename) {
      user_filename <- .pluck_path(prep_params, c("files", "pattern"))
    }
    if (missing_gnps) {
      user_gnps <- .pluck_path(prep_params, c("gnps", "id")) %||%
        .pluck_path(
          get_params(step = "prepare_params_advanced"),
          c("gnps", "id")
        )
    }
  }
  validate_character(x, param_name = "x", allow_empty = FALSE)

  # Convert empty or NA values to NULL for consistent handling
  if (
    is.null(user_gnps) ||
      length(user_gnps) == 0L ||
      anyNA(user_gnps) ||
      identical(user_gnps, "")
  ) {
    user_gnps <- NULL
  }

  # Normalize example GNPS ID: if a custom filename pattern is provided,
  # do not let the untouched default example GNPS ID override it.
  if (!is.null(user_gnps) && user_gnps == example_gnps) {
    has_custom_filename <- !is.null(user_filename) &&
      length(user_filename) == 1L &&
      is.character(user_filename) &&
      !is.na(user_filename) &&
      nzchar(user_filename) &&
      !identical(user_filename, "example")
    user_gnps <- if (has_custom_filename) NULL else "example"
  }

  dir_path <- dirname(x)
  file_name <- basename(x)

  # GNPS ID takes precedence over filename pattern
  new_id <- user_gnps %||% user_filename

  if (
    !grepl("^[^_]+_", file_name) || startsWith(file_name, paste0(new_id, "_"))
  ) {
    return(x)
  }
  old_id <- sub("^([^_]+)_.*$", "\\1", file_name)

  new_file_name <- sub(
    pattern = paste0("^", old_id),
    replacement = new_id,
    x = file_name
  )

  if (dir_path == ".") {
    new_file_name
  } else {
    file.path(dir_path, new_file_name)
  }
}

#' Replace the ID of the GNPS table that `get_gnps_tables()` writes
#'
#' @description Any other GNPS results file is an input named by the user and
#'     keeps its path.
#'
#' @param x [character] Path of the GNPS results
#' @param ... Arguments of [replace_id()]
#'
#' @return Path of the GNPS results
#' @noRd
replace_gnps_table_id <- function(x, ...) {
  written_by_tima <- !is.null(x) &&
    dirname(x) == get_default_paths()$data$interim$annotations$path &&
    endsWith(x, "_gnps.tsv")
  if (!written_by_tima) {
    return(x)
  }
  replace_id(x, ...)
}
