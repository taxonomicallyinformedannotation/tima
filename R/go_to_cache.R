#' @title Navigate to cache directory
#'
#' @description Creates and navigates to a cache directory in the user's home
#'     directory. Useful for storing temporary files, intermediate results, and
#'     downloaded data in a consistent location across sessions.
#'
#' @details The function:
#' \itemize{
#'   \item Constructs full path in user's home directory
#'   \item Creates directory if it doesn't exist
#'   \item Changes working directory to cache location
#'   \item Logs all operations
#' }
#'
#' Cache directory persists across R sessions until explicitly deleted.
#'
#' @section Working-directory contract:
#' `go_to_cache()` is the one exported function whose purpose is to move the
#' R session into the cache, and the session stays there after it returns.
#' The pipeline entry points [run_tima()] and [run_app()] also move into the
#' cache on purpose, because the `targets` pipeline runs from it. Every other
#' exported function that needs the cache, such as [change_params_small()] and
#' [get_example_files()], works inside it and restores the caller's working
#' directory when it returns, also on error. Call `go_to_cache()` first when
#' later code uses paths relative to the cache.
#'
#' @include validations_utils.R
#' @include logs_utils.R
#' @include validations_params.R
#'
#' @param dir [character] Name of cache directory (default:
#'     ".tima").
#'     Created in user's home directory. Must be non-empty.
#'
#' @return Path to cache directory (invisibly). Changes working directory
#'     as side effect, and does not restore it.
#'
#' @family workflow
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Default cache (~/.tima)
#' go_to_cache()
#'
#' # Custom cache
#' go_to_cache(dir = ".my_cache")
#'
#' # Store path
#' cache_path <- go_to_cache()
#' }
go_to_cache <- function(dir = ".tima") {
  validate_character(dir, param_name = "dir", allow_empty = FALSE)

  cache <- path.expand(file.path("~", dir))
  log_debug("Cache directory: %s", cache)

  ensure_cache_exists(cache)

  change_to_cache(cache)

  invisible(cache)
}


#' Ensure cache directory exists
#' @keywords internal
ensure_cache_exists <- function(cache) {
  if (dir.exists(cache)) {
    log_debug("Cache exists")
    return(invisible(TRUE))
  }

  log_info("Creating cache: %s", cache)

  tryCatch(
    {
      if (
        !dir.create(path = cache, recursive = TRUE, showWarnings = FALSE) &&
          !dir.exists(cache)
      ) {
        stop(sprintf("Failed to create directory: %s", cache), call. = FALSE)
      }
      log_debug("Cache created")
    },
    error = function(e) {
      log_error("Failed to create cache: %s", conditionMessage(e))
      cli::cli_abort(
        c(
          "cannot create cache directory",
          "x" = cache,
          "i" = conditionMessage(e)
        ),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )
}

#' Change to cache directory
#' @keywords internal
change_to_cache <- function(cache) {
  tryCatch(
    {
      setwd(dir = cache)
      log_info("Working directory: %s", cache)
    },
    error = function(e) {
      log_error("Failed to change directory: %s", conditionMessage(e))
      cli::cli_abort(
        c(
          "cannot change to cache directory",
          "x" = cache,
          "i" = conditionMessage(e)
        ),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )
}

#' Enter a cache directory and return the previous working directory
#'
#' @description With `cache_dir = NULL`, enters the default cache through
#'     [go_to_cache()] (same validation, logs and errors); otherwise calls
#'     [setwd()] on `cache_dir`. The caller restores the returned directory
#'     with `on.exit(.leave_cache_dir(old_wd), add = TRUE)`. When entering
#'     fails, the session has not moved.
#' @noRd
.enter_cache_dir <- function(cache_dir = NULL) {
  old_wd <- getwd()
  if (is.null(cache_dir)) {
    go_to_cache()
  } else {
    setwd(cache_dir)
  }
  old_wd
}

#' Return to the working directory saved by `.enter_cache_dir()`
#'
#' @description Warns instead of failing when the saved directory no longer
#'     exists, so an exit handler never masks the caller's result or error.
#' @noRd
.leave_cache_dir <- function(old_wd) {
  if (is.null(old_wd)) {
    return(invisible(NULL))
  }
  tryCatch(
    setwd(old_wd),
    error = function(e) {
      log_warn(
        "Could not restore working directory %s: %s",
        old_wd,
        conditionMessage(e)
      )
    }
  )
  invisible(old_wd)
}
