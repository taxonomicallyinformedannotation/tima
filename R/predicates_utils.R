#' @title Utility predicates for validation
#'
#' @description Collection of reusable predicate functions for common
#'     validation patterns. These predicates follow SOLID principles and
#'     can be easily composed and tested.
#'
#' @name predicates_utils
#' @keywords internal
NULL

#' Check if value is a single character string
#'
#' @description Validates that a value is a character vector of length 1.
#'     Common validation pattern extracted to eliminate duplication.
#'
#' @param x Value to check
#'
#' @return Logical TRUE if x is a single non-NA character string, FALSE
#'     otherwise
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' is_single_string("hello") # TRUE
#' is_single_string(c("a", "b")) # FALSE
#' is_single_string(123) # FALSE
#' is_single_string(NA_character_) # FALSE
#' is_single_string(character(0)) # FALSE
#' }
is_single_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x)
}

#' Check if all elements in a list are single character strings
#'
#' @description Check for lists of parameters that should all be
#'     single character strings. More efficient than repeated individual checks.
#'
#' @param x_list [list] Named list of values to check
#'
#' @return Named logical vector indicating which elements are single strings
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' params <- list(
#'   file1 = "path.txt",
#'   file2 = c("a", "b"),
#'   file3 = "another.txt"
#' )
#' all_single_strings(params)
#' # file1: TRUE, file2: FALSE, file3: TRUE
#' }
all_single_strings <- function(x_list) {
  vapply(
    X = x_list,
    FUN = is_single_string,
    FUN.VALUE = logical(1L),
    USE.NAMES = TRUE
  )
}

#' Validate that all list elements are single character strings
#'
#' @description Validates and reports which parameters failed the single string
#'     check. Stops execution with informative error if any validation fails.
#'
#' @param x_list [list] Named list of values to validate
#' @param error_prefix [character] String to prefix error message
#'
#' @return NULL (invisible) if validation passes, stops with error otherwise
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' params <- list(str_stereo = "file.txt", str_met = "meta.txt")
#' validate_all_single_strings(params, "Structure files")
#' }
validate_all_single_strings <- function(
  x_list,
  error_prefix = "Parameter(s)"
) {
  if (!is.list(x_list) || is.null(names(x_list))) {
    cli::cli_abort(
      "x_list must be a named list",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  .abort_if_failed_predicates(
    x_list = x_list,
    checks = all_single_strings(x_list),
    error_msg = paste0(error_prefix, " must be single character strings")
  )
}

#' Abort when any named list element fails its predicate check
#' @noRd
.abort_if_failed_predicates <- function(x_list, checks, error_msg) {
  if (!all(checks)) {
    invalid_params <- names(x_list)[!checks]
    cli::cli_abort(
      c(
        error_msg,
        "x" = paste(invalid_params, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  invisible(NULL)
}

#' Check if value is single string or NULL
#'
#' @description Validates that a value is either NULL or a character vector
#'     of length 1. Useful for optional parameter validation.
#'
#' @param x Value to check
#'
#' @return Logical TRUE if x is NULL or single non-NA character string
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' is_null_or_single_string("hello") # TRUE
#' is_null_or_single_string(NULL) # TRUE
#' is_null_or_single_string(c("a", "b")) # FALSE
#' is_null_or_single_string(123) # FALSE
#' }
is_null_or_single_string <- function(x) {
  is.null(x) || (is.character(x) && length(x) == 1L && !is.na(x))
}

#' Check if all elements in list meet a condition
#'
#' @description Validates that all elements in a list satisfy a predicate
#'     function. Stops with informative cli error if any fail.
#'
#' @param x_list [list] Named list of values to check
#' @param predicate_fn [function] Function taking one element and returning
#'     logical
#' @param error_prefix [character] Prefix for error message
#' @param ... Additional arguments passed to predicate_fn
#'
#' @return NULL (invisible) if all elements pass, stops with error otherwise
#'
#' @keywords internal
validate_all_with_predicate <- function(
  x_list,
  predicate_fn,
  error_prefix = "Parameter(s)",
  ...
) {
  if (!is.list(x_list) || is.null(names(x_list))) {
    cli::cli_abort(
      "x_list must be a named list",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  checks <- vapply(
    X = x_list,
    FUN = predicate_fn,
    FUN.VALUE = logical(1L),
    ...
  )

  .abort_if_failed_predicates(
    x_list = x_list,
    checks = checks,
    error_msg = paste0(error_prefix, " must satisfy validation")
  )
}
