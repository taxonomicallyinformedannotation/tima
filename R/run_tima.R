#' Archive Log File with Timestamp
#'
#' @description Internal helper to archive log files with timestamps.
#'
#' @param log_file [character] Path to log file
#' @param timestamp [POSIXct] POSIXct timestamp for filename
#'
#' @return Logical TRUE if successful, FALSE otherwise
#' @keywords internal
archive_log_file <- function(log_file, timestamp) {
  if (!file.exists(log_file)) {
    log_debug("No log file to archive: %s", log_file)
    return(FALSE)
  }

  output_dir <- "data/processed"
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }

  output_log <- file.path(
    output_dir,
    sprintf(
      "%s_%s",
      format(timestamp, format = "%Y%m%d_%H%M%S"),
      basename(log_file)
    )
  )

  log_debug("Archiving log to: %s", output_log)

  success <- tryCatch(
    {
      file.copy(from = log_file, to = output_log, overwrite = TRUE)
    },
    error = function(e) {
      log_warn("Failed to archive log: %s", conditionMessage(e))
      FALSE
    }
  )

  if (isTRUE(success)) {
    file.remove(log_file)
    log_info("Log archived: %s", output_log)
  }

  success
}

#' Ensure the Workspace Contains the Targets Backbone
#'
#' @description Internal helper that copies the bundled backbone (including
#'     `_targets.R`) into the current working directory when it is missing,
#'     e.g. in containers where the home directory is replaced at runtime.
#'
#' @return Logical TRUE if the backbone was copied, FALSE otherwise
#' @keywords internal
ensure_targets_backbone <- function() {
  if (file.exists("_targets.R")) {
    return(invisible(FALSE))
  }
  log_info("_targets.R not found in %s, copying backbone", getwd())
  copy_backbone(cache_dir = getwd())
  invisible(TRUE)
}

#' Execute TIMA Targets Pipeline
#'
#' @description Internal helper to run the targets workflow with error handling.
#'
#' @param target_pattern [character] Regex pattern to match target
#'     names
#'
#' @return Invisible NULL
#' @keywords internal
execute_targets_pipeline <- function(target_pattern = "^(ann_wei|exp_mzt)$") {
  log_info("Executing targets pipeline (pattern: %s)...", target_pattern)

  targets_script <- "_targets.R"
  if (!file.exists(targets_script)) {
    cli::cli_abort(
      c(
        "tima workflow pipeline failed",
        "x" = "_targets.R was not found in the current working directory",
        "i" = "run from a TIMA workspace root with the bundled targets scripts"
      ),
      class = c("tima_runtime_error", "tima_error"),
      call = NULL
    )
  }

  tryCatch(
    withCallingHandlers(
      {
        targets::tar_make(
          names = tidyselect::matches(match = target_pattern),
          script = targets_script
        )
        log_success("Targets pipeline completed successfully")
      },
      warning = function(w) {
        log_warn("Pipeline warning: %s", conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      log_error("Pipeline execution failed: %s", conditionMessage(e))
      cli::cli_abort(
        c(
          "tima workflow pipeline failed",
          "x" = "{conditionMessage(e)}",
          "i" = "check logs for details"
        ),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )

  invisible(NULL)
}

.abort_run_tima_validation <- function(message) {
  cli::cli_abort(message, class = "tima_validation_error")
}

.parse_run_tima_log_level <- function(log_level) {
  valid_levels <- c("trace", "debug", "info", "warn", "error", "fatal")
  level_map <- c(
    trace = 600L,
    debug = 500L,
    info = 400L,
    warn = 300L,
    error = 200L,
    fatal = 100L
  )
  valid_numeric <- unname(level_map)

  if (is.character(log_level)) {
    if (length(log_level) != 1L) {
      .abort_run_tima_validation("{.arg log_level} must be a single value")
    }

    log_level_lower <- tolower(log_level)
    if (!log_level_lower %in% valid_levels) {
      .abort_run_tima_validation(
        paste0(
          "{.arg log_level} must be one of: ",
          paste(valid_levels, collapse = ", "),
          " (got {.val ",
          log_level,
          "})"
        )
      )
    }

    return(list(
      input = log_level,
      threshold = unname(level_map[[log_level_lower]])
    ))
  }

  if (is.numeric(log_level)) {
    if (length(log_level) != 1L) {
      .abort_run_tima_validation("{.arg log_level} must be a single value")
    }

    if (!log_level %in% valid_numeric) {
      .abort_run_tima_validation(
        paste0(
          "{.arg log_level} must be one of: ",
          paste(valid_numeric, collapse = ", "),
          " (got {.val ",
          log_level,
          "})"
        )
      )
    }

    return(list(input = log_level, threshold = as.integer(log_level)))
  }

  .abort_run_tima_validation(
    "{.arg log_level} must be character (e.g., {.val info}) or numeric (e.g., {.val 400})"
  )
}

.validate_run_tima_inputs <- function(
  target_pattern,
  log_file,
  clean_old_logs,
  log_level
) {
  if (!is.character(target_pattern) || length(target_pattern) != 1L) {
    .abort_run_tima_validation(
      "{.arg target_pattern} must be a single character string"
    )
  }

  if (!is.character(log_file) || length(log_file) != 1L) {
    .abort_run_tima_validation(
      "{.arg log_file} must be a single character string"
    )
  }

  if (!is.logical(clean_old_logs) || length(clean_old_logs) != 1L) {
    .abort_run_tima_validation(
      "{.arg clean_old_logs} must be a single logical value"
    )
  }

  .parse_run_tima_log_level(log_level)
}

#' @title Run Complete TIMA Workflow
#'
#' @description Executes the full Taxonomically Informed Metabolite Annotation
#'     (TIMA)
#' workflow from start to finish. This includes data preparation, library
#'     loading,
#' annotation, weighting, and output generation. The function runs the targets
#'     pipeline and archives logs with timestamps for reproducibility.
#'
#' @details
#' The workflow performs the following steps:
#' \itemize{
#'   \item Initializes logging and timing
#'   \item Navigates to cache directory
#'   \item Executes the targets pipeline (annotation preparation + mzTab export)
#'   \item Archives timestamped logs to data/processed/
#' }
#'
#' @include go_to_cache.R
#' @include logs_utils.R
#'
#' @param target_pattern [character] Regex pattern for target selection.
#'     Default: "^(ann_wei|exp_mzt)$" (annotation preparation + mzTab export)
#' @param log_file [character] Path to log file. Default: "tima.log"
#' @param clean_old_logs [logical] Remove old log file before starting.
#'     Default: TRUE
#' @param log_level [character] or [numeric] Logging verbosity level.
#'     Can be one of: "trace", "debug", "info", "warn", "error", "fatal"
#' or numeric values: TRACE=600, DEBUG=500, INFO=400, WARN=300, ERROR=200,
#'     FATAL=100.
#'     Default: "info" (400). Use "debug" for detailed troubleshooting.
#'
#' @return Invisible NULL. Executes workflow as side effect and creates
#'     timestamped log files in data/processed/
#'
#' @family workflow
#' @concept EDAM:operation_3803 Natural product identification
#' @concept EDAM:topic_3172 Metabolomics
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Run full workflow with defaults (INFO level)
#' run_tima()
#'
#' # Run with debug logging for troubleshooting
#' run_tima(log_level = "debug")
#'
#' # Run with minimal logging (warnings and errors only)
#' run_tima(log_level = "warn")
#'
#' # Run with custom target pattern
#' run_tima(target_pattern = "^prepare_")
#'
#' # Preserve existing logs
#' run_tima(clean_old_logs = FALSE)
#'
#' # Combine multiple options
#' run_tima(
#'   target_pattern = "^ann_",
#'   log_level = "debug",
#'   clean_old_logs = FALSE
#' )
#' }
run_tima <- function(
  target_pattern = "^(ann_wei|exp_mzt)$",
  log_file = "tima.log",
  clean_old_logs = TRUE,
  log_level = "info"
) {
  parsed_log_level <- .validate_run_tima_inputs(
    target_pattern = target_pattern,
    log_file = log_file,
    clean_old_logs = clean_old_logs,
    log_level = log_level
  )
  log_threshold <- parsed_log_level$threshold

  start_time <- Sys.time()

  tryCatch(
    {
      go_to_cache()
    },
    error = function(e) {
      cli::cli_abort(
        c(
          "failed to navigate to cache directory",
          "x" = "{conditionMessage(e)}"
        ),
        class = c("tima_runtime_error", "tima_error")
      )
    }
  )

  # Clean up previous log file if requested (now inside cache directory)
  if (isTRUE(clean_old_logs) && file.exists(log_file)) {
    file.remove(log_file)
  }

  # Setup logger with specified threshold before first log call
  setup_logger(filename = log_file, threshold = log_threshold)

  # Start operation logging
  ctx <- log_operation(
    "run_tima",
    target_pattern = target_pattern,
    log_level = log_level
  )

  log_info(strrep("=", 60L))
  log_info("Starting Complete TIMA Annotation Workflow")
  log_info(strrep("=", 60L))
  log_info("Start time: %s", format(start_time, "%Y-%m-%d %H:%M:%S"))
  log_info("Authors: Adriano Rutz (AR)")
  log_info("Contributors: Pierre-Marie Allard (PMA)")
  log_info(strrep("=", 60L))
  log_debug("Working directory: %s", getwd())

  # Note: Individual functions also validate their inputs
  # This is just for early detection of major issues
  log_debug("Pre-flight checks should be run with: validate_inputs()")

  tryCatch(
    {
      ensure_targets_backbone()
    },
    error = function(e) {
      cli::cli_abort(
        c(
          "failed to navigate to cache directory",
          "x" = "{conditionMessage(e)}"
        ),
        class = c("tima_runtime_error", "tima_error")
      )
    }
  )

  execute_targets_pipeline(target_pattern = target_pattern)

  log_complete(ctx)

  log_info(strrep("=", 60L))
  log_success("Complete TIMA workflow finished successfully")
  log_info(strrep("=", 60L))

  archive_log_file(log_file = log_file, timestamp = Sys.time())

  invisible(NULL)
}

#' @title Run Complete TIMA Workflow (DEPRECATED)
#'
#' @description **DEPRECATED:** This function has been renamed to
#'     \code{\link{run_tima}}.
#' Please use \code{run_tima()} instead. \code{tima_full()} will be removed in a
#'     future version.
#'
#' @details
#' This function is deprecated as of TIMA version 2.12.0 (November 2025).
#' It calls \code{\link{run_tima}} with all arguments passed through and
#' issues a deprecation warning.
#'
#' \strong{Migration Guide:}
#' \itemize{
#'   \item Old: \code{tima_full(target_pattern = "^(ann_wei|exp_mzt)$")}
#'   \item New: \code{run_tima(target_pattern = "^(ann_wei|exp_mzt)$")}
#' }
#'
#' All parameters and behavior are identical between the two functions.
#'
#' @param target_pattern Character. Regex pattern for target selection.
#'     Default: "^(ann_wei|exp_mzt)$"
#' @param log_file Character. Path to log file. Default: "tima.log"
#' @param clean_old_logs Logical. Remove old log file before starting.
#'     Default: TRUE
#' @param log_level Character or numeric. Logging verbosity level.
#'     Default: "info"
#'
#' @return Invisible NULL (same as \code{\link{run_tima}})
#'
#' @family workflow
#' @concept EDAM:operation_3803 Natural product identification
#' @concept EDAM:topic_3172 Metabolomics
#'
#' @export
#'
#' @seealso \code{\link{run_tima}} for the current function
#'
#' @examples
#' \dontrun{
#' # DEPRECATED - Use run_tima() instead
#' # tima_full()
#'
#' # RECOMMENDED
#' run_tima()
#' }
tima_full <- function(
  target_pattern = "^(ann_wei|exp_mzt)$",
  log_file = "tima.log",
  clean_old_logs = TRUE,
  log_level = "info"
) {
  # Issue deprecation warning
  .Deprecated(
    new = "run_tima",
    package = "tima",
    msg = paste0(
      "tima_full() is deprecated and will be removed in a future version.\n",
      "Please use run_tima() instead.\n",
      "All parameters work exactly the same way.\n",
      "Update your code: tima_full(...) -> run_tima(...)"
    )
  )

  # Allow tests to inject a lightweight runner while preserving default behavior.
  runner <- getOption("tima.tima_full_runner", run_tima)

  # Call the new function with all arguments
  runner(
    target_pattern = target_pattern,
    log_file = log_file,
    clean_old_logs = clean_old_logs,
    log_level = log_level
  )
}
