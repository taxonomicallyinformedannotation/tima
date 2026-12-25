#' Error Message Formatting
#'
#' @description Helper functions for creating user-friendly error messages
#'     following TIMA's error message philosophy: tell what went wrong,
#'     what was expected, where it happened, and suggest how to fix it.
#'
#' @name errors_utils
#' @keywords internal
NULL

#' Calculate Levenshtein distance for fuzzy matching
#'
#' @description Internal helper for finding typos and suggesting corrections
#'
#' @param value User-provided value to check
#' @param valid_values Vector of valid values to match against
#' @param max_distance Maximum edit distance to consider (default: 5L)
#'
#' @return Character string of closest match, or NULL if no close match
#' @noRd
.fuzzy_match <- function(value, valid_values, max_distance = 5L) {
  if (!is.character(value) || !is.character(valid_values)) {
    return(NULL)
  }

  distances <- utils::adist(value, valid_values)[1, ]
  closest_idx <- which.min(distances)

  # Be more lenient for short target strings
  # e.g., "positive" -> "pos" has distance 5, which is acceptable
  max_allowed <- max(
    max_distance,
    min(distances[closest_idx], nchar(valid_values[closest_idx]) + 1L)
  )

  if (distances[closest_idx] <= max_allowed) {
    return(valid_values[closest_idx])
  }

  NULL
}

#' Format error message
#'
#' @description Creates user-friendly error messages with context and
#'     suggestions.
#'     This is the core error formatting function used throughout TIMA.
#'
#' @param problem Main problem statement (required)
#' @param expected What was expected
#' @param received What was actually received
#' @param location Where the problem occurred (e.g., parameter name, file path)
#' @param suggestion Specific suggestion to fix (e.g., "Did you mean 'pos'?")
#' @param fix Actionable fix steps
#' @param context Additional context about why this matters
#'
#' @return Formatted error message string
#' @noRd
format_error <- function(
  problem,
  expected = NULL,
  received = NULL,
  location = NULL,
  suggestion = NULL,
  fix = NULL,
  context = NULL
) {
  parts <- c(
    paste0("x ", problem),
    if (!is.null(location)) paste0("Location: ", location),
    if (!is.null(expected)) paste0("Expected: ", expected),
    if (!is.null(received)) paste0("Received: ", received),
    if (!is.null(context)) paste0("Reason: ", context),
    if (!is.null(suggestion)) suggestion,
    if (!is.null(fix)) paste0("Fix: ", fix)
  )

  paste(parts[nzchar(parts)], collapse = "\n")
}

#' Abort or warn with text that is not a cli template
#'
#' @description cli evaluates what is between braces in a message as R code.
#'     Names of files and columns, and messages of other errors, can contain
#'     braces.
#'
#' @param message Character vector, printed as it is
#' @param ... Further arguments of cli::cli_abort() or cli::cli_warn()
#'
#' @noRd
.abort_text <- function(message, ...) {
  cli::cli_abort(.escape_braces(message), ...)
}

#' @noRd
.warn_text <- function(message, ...) {
  cli::cli_warn(.escape_braces(message), ...)
}

#' @noRd
.escape_braces <- function(text) {
  escaped <- gsub("}", "}}", gsub("{", "{{", text, fixed = TRUE), fixed = TRUE)
  stats::setNames(escaped, names(text))
}

#' Abort with a classed TIMA error
#'
#' @description Creates a formatted TIMA error message and throws it so
#'     that callers can assert on error classes in tests.
#'
#' @param problem Main problem statement
#' @param expected What was expected
#' @param received What was actually received
#' @param location Where the problem occurred
#' @param suggestion Optional suggestion to fix the issue
#' @param fix Optional actionable fix steps
#' @param context Optional context about why this matters
#' @param class Character vector of additional condition classes
#'
#' @return No return value. Always throws an error.
#' @noRd
tima_abort <- function(
  problem,
  expected = NULL,
  received = NULL,
  location = NULL,
  suggestion = NULL,
  fix = NULL,
  context = NULL,
  class = "tima_error"
) {
  .abort_text(
    message = format_error(
      problem = problem,
      expected = expected,
      received = received,
      location = location,
      suggestion = suggestion,
      fix = fix,
      context = context
    ),
    class = class,
    call = NULL
  )
}

#' Abort with a preformatted message
#'
#' @param message Preformatted error message string
#' @param class Character vector of additional condition classes
#'
#' @return No return value. Always throws an error.
#' @noRd
tima_abort_message <- function(message, class = "tima_error") {
  .abort_text(
    message = message,
    class = class,
    call = NULL
  )
}
