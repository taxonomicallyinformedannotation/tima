#' Retry Pattern with Exponential Backoff
#'
#' @description Executes an expression with automatic retry logic and
#'     exponential
#' backoff. Useful for API calls, network operations, and external tool calls
#'     that may fail transiently.
#'
#' @include errors_utils.R
#' @include logs_utils.R
#' @include assert_utils.R
#'
#' @param expr [expression] Expression to evaluate
#' @param max_attempts [integer] Maximum number of attempts (default: 3)
#' @param backoff [numeric] Base for exponential backoff in seconds
#'     (default: 2)
#' @param operation_name [character] Name of operation for logging
#' @param silent [logical] Whether to suppress retry warnings (default:
#'     FALSE)
#' @param max_backoff [numeric] Maximum wait time in seconds between retries
#'     (default: `Inf`)
#'
#' @return Result of expr if successful
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Retry API call
#' result <- with_retry(
#'   httr2::request("https://api.example.com") |> httr2::req_perform(),
#'   max_attempts = 5,
#'   operation_name = "API call"
#' )
#'
#' # Retry file download
#' with_retry(
#'   download.file(url, dest, mode = "wb"),
#'   max_attempts = 3,
#'   operation_name = "file download"
#' )
#' }
with_retry <- function(
  expr,
  max_attempts = 3L,
  backoff = 2,
  operation_name = "operation",
  silent = FALSE,
  max_backoff = Inf
) {
  assert_positive_integer(max_attempts, "max_attempts")
  assert_scalar_numeric(backoff, "backoff", min = 0)
  assert_scalar_numeric(max_backoff, "max_backoff", min = 0)

  # Capture the expression for repeated evaluation
  expr_captured <- substitute(expr)
  parent_env <- parent.frame()

  retry_attempt <- function(attempt) {
    result <- tryCatch(
      eval(expr_captured, envir = parent_env),
      error = function(e) e
    )

    if (!inherits(result, "error")) {
      if (attempt > 1 && !silent) {
        log_debug("Retry succeeded on attempt %d/%d", attempt, max_attempts)
      }
      return(result)
    }

    if (attempt < max_attempts) {
      wait_time <- min(backoff^(attempt - 1), max_backoff)

      if (!silent) {
        log_warn(
          "%s failed (attempt %d/%d), retrying in %ds: %s",
          operation_name,
          attempt,
          max_attempts,
          wait_time,
          conditionMessage(result)
        )
      }

      Sys.sleep(wait_time)
      return(retry_attempt(attempt + 1L))
    }

    tima_abort(
      problem = paste0(operation_name, " failed after retries"),
      expected = "Successful operation",
      received = conditionMessage(result),
      context = sprintf(
        "Tried %d times with exponential backoff",
        max_attempts
      ),
      fix = paste0(
        "Possible solutions:\n",
        "  1. Check network connection\n",
        "  2. Verify server/service is available\n",
        "  3. Check authentication credentials\n",
        "  4. Try again later if service is down\n",
        "  5. Increase max_attempts if transient failures are common"
      ),
      class = c("tima_runtime_error", "tima_error")
    )
  }

  retry_attempt(1L)
}
