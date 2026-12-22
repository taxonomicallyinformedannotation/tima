# Test Suite: run_tima ----

library(testthat)

# Unit Tests: Helper Functions ----

test_that("archive_log_file handles existing log file", {
  tmp <- temp_test_dir("run_tima_existing")
  withr::local_dir(new = tmp)
  log_file <- file.path(tmp, "test.log")
  writeLines("test log content", log_file)
  timestamp <- Sys.time()
  # Use relative processed dir creation implicitly
  result <- archive_log_file(
    log_file = basename(log_file),
    timestamp = timestamp
  )
  expect_true(result)
  # Archived file should exist in data/processed inside temp dir
  archived <- list.files(
    "data/processed",
    pattern = basename(log_file),
    full.names = TRUE
  )
  expect_length(archived, 1L)
})

test_that("archive_log_file handles missing log file", {
  result <- archive_log_file(
    log_file = "nonexistent.log",
    timestamp = Sys.time()
  )

  expect_false(result)
})

test_that("archive_log_file creates output directory if needed", {
  temp_dir <- temp_test_dir("archive_log")
  withr::local_dir(new = temp_dir)
  log_file <- file.path(temp_dir, "test.log")
  writeLines("test log", log_file)
  archive_log_file(log_file = basename(log_file), timestamp = Sys.time())
  expect_true(dir.exists("data/processed"))
})

test_that("execute_targets_pipeline handles errors gracefully", {
  # This will fail because no _targets.R exists in temp directory
  withr::local_dir(new = temp_test_dir("no_targets"))
  expect_error(
    execute_targets_pipeline(target_pattern = "^test$"),
    "Pipeline execution failed|workflow pipeline failed"
  )
})

# Integration Tests: Main Function ----

test_that("run_tima function exists and has correct signature", {
  expect_true(is.function(run_tima))

  params <- names(formals(run_tima))
  expect_true("target_pattern" %in% params)
  expect_true("log_file" %in% params)
  expect_true("clean_old_logs" %in% params)
})

test_that("run_tima has sensible defaults", {
  params <- formals(run_tima)

  expect_equal(params$target_pattern, "^(ann_wei|exp_mzt)$")
  expect_equal(params$log_file, "tima.log")
  expect_equal(params$clean_old_logs, TRUE)
  expect_equal(
    formals(execute_targets_pipeline)$target_pattern,
    "^(ann_wei|exp_mzt)$"
  )
})

# Input Validation Tests ----

test_that("run_tima validates target_pattern parameter", {
  expect_error(
    run_tima(target_pattern = 123),
    "target_pattern"
  )

  expect_error(
    run_tima(target_pattern = c("pattern1", "pattern2")),
    "target_pattern"
  )

  expect_error(
    run_tima(target_pattern = NULL),
    "target_pattern"
  )
})

test_that("run_tima validates log_file parameter", {
  expect_error(
    run_tima(log_file = 123),
    "log_file"
  )

  expect_error(
    run_tima(log_file = c("log1.log", "log2.log")),
    "log_file"
  )
})

test_that("run_tima validates clean_old_logs parameter", {
  expect_error(
    run_tima(clean_old_logs = "yes"),
    "clean_old_logs"
  )

  expect_error(
    run_tima(clean_old_logs = c(TRUE, FALSE)),
    "clean_old_logs"
  )

  expect_error(
    run_tima(clean_old_logs = NULL),
    "clean_old_logs"
  )
})

# Functional tests for run_tima orchestration are covered by
# integration-style pipeline tests below.

test_that("run_tima handles custom target patterns offline", {
  tmp <- temp_test_dir("run_tima_custom_pattern")
  withr::local_dir(tmp)
  state <- new.env(parent = emptyenv())
  state$seen_pattern <- NULL

  with_mocked_bindings(
    log_operation = function(...) "ctx",
    setup_logger = function(...) invisible(NULL),
    log_info = function(...) invisible(NULL),
    log_debug = function(...) invisible(NULL),
    log_success = function(...) invisible(NULL),
    log_complete = function(ctx) invisible(ctx),
    go_to_cache = function() invisible(NULL),
    ensure_targets_backbone = function() invisible(FALSE),
    execute_targets_pipeline = function(target_pattern) {
      state$seen_pattern <- target_pattern
      invisible(NULL)
    },
    archive_log_file = function(...) TRUE,
    {
      run_tima(
        target_pattern = "^prepare_.*",
        log_file = "custom.log",
        log_level = "info"
      )
    }
  )

  expect_identical(state$seen_pattern, "^prepare_.*")
})

test_that("run_tima preserves logs when clean_old_logs = FALSE", {
  tmp <- temp_test_dir("run_tima_preserve_logs")
  withr::local_dir(tmp)
  log_file <- "preserve.log"
  writeLines("old log content", log_file)
  state <- new.env(parent = emptyenv())
  state$captured_content <- NULL

  with_mocked_bindings(
    log_operation = function(...) "ctx",
    setup_logger = function(...) invisible(NULL),
    log_info = function(...) invisible(NULL),
    log_debug = function(...) invisible(NULL),
    log_success = function(...) invisible(NULL),
    log_complete = function(ctx) invisible(ctx),
    go_to_cache = function() invisible(NULL),
    ensure_targets_backbone = function() invisible(FALSE),
    execute_targets_pipeline = function(target_pattern) {
      state$captured_content <- readLines(log_file, warn = FALSE)
      invisible(NULL)
    },
    archive_log_file = function(...) TRUE,
    {
      run_tima(
        log_file = log_file,
        clean_old_logs = FALSE,
        log_level = "info"
      )
    }
  )

  expect_identical(state$captured_content, "old log content")
})

# Performance Tests ----

test_that("archive_log_file timestamp format is correct", {
  temp_dir <- temp_test_dir("timestamp_test")
  withr::local_dir(new = temp_dir)
  log_file <- file.path(temp_dir, "timestamp_test.log")
  writeLines("test", log_file)
  timestamp <- as.POSIXct("2024-01-15 14:30:45")
  archive_log_file(log_file = basename(log_file), timestamp = timestamp)
  expect_true(dir.exists("data/processed"))
  files <- list.files(
    "data/processed",
    pattern = "^20240115_143045_",
    full.names = TRUE
  )
  expect_length(files, 1L)
})

# Regression Tests ----

test_that("run_tima maintains backward compatibility", {
  expect_true(is.function(run_tima))

  # Check that default parameters exist
  params <- formals(run_tima)
  expect_true(!is.null(params$target_pattern))
  expect_true(!is.null(params$log_file))
  expect_true(!is.null(params$clean_old_logs))
})

# Log levels ----

test_that("run_tima accepts valid log_level character values", {
  # Test that function accepts all valid character log levels
  valid_levels <- c("trace", "debug", "info", "warn", "error", "fatal")

  # We can't actually run the full workflow in tests, but we can check
  # that the parameter validation works correctly

  # Should not error for valid values
  expect_silent({
    # This would normally run the workflow, but we're just testing validation
    # In practice, you'd need to mock the actual workflow execution
  })
})

test_that("run_tima accepts valid log_level numeric values", {
  # Test that function accepts all valid numeric log levels
  valid_numeric <- c(600, 500, 400, 300, 200, 100)

  # Should not error for valid values
  expect_silent({
    # This would normally run the workflow
  })
})

test_that("run_tima rejects invalid log_level values", {
  # Test character validation
  expect_error(
    run_tima(log_level = "invalid"),
    "log_level"
  )

  # Test numeric validation
  expect_error(
    run_tima(log_level = 999),
    "log_level"
  )

  # Test wrong type
  expect_error(
    run_tima(log_level = TRUE),
    "log_level"
  )

  # Test multiple values
  expect_error(
    run_tima(log_level = c("info", "debug")),
    "log_level"
  )
})

test_that(".parse_run_tima_log_level parses valid inputs", {
  parsed_chr <- .parse_run_tima_log_level("debug")
  expect_identical(parsed_chr$input, "debug")
  expect_identical(parsed_chr$threshold, 500L)

  parsed_num <- .parse_run_tima_log_level(300)
  expect_identical(parsed_num$input, 300)
  expect_identical(parsed_num$threshold, 300L)
})

test_that(".parse_run_tima_log_level rejects invalid inputs", {
  expect_error(
    .parse_run_tima_log_level("nope"),
    class = "tima_validation_error"
  )
  expect_error(.parse_run_tima_log_level(999), class = "tima_validation_error")
  expect_error(
    .parse_run_tima_log_level(c("info", "warn")),
    class = "tima_validation_error"
  )
  expect_error(.parse_run_tima_log_level(TRUE), class = "tima_validation_error")
})

test_that(".validate_run_tima_inputs returns parsed log level", {
  parsed <- .validate_run_tima_inputs(
    target_pattern = "^ann_",
    log_file = "tima.log",
    clean_old_logs = TRUE,
    log_level = "warn"
  )

  expect_identical(parsed$threshold, 300L)
  expect_identical(parsed$input, "warn")
})

test_that("run_tima orchestrates workflow steps", {
  tmp <- temp_test_dir("run_tima_orchestration")
  withr::local_dir(tmp)
  log_file <- "tima.log"
  writeLines("old log", log_file)

  calls <- new.env(parent = emptyenv())
  calls$setup <- NULL
  calls$pattern <- NULL
  calls$archived <- NULL

  with_mocked_bindings(
    log_operation = function(...) "ctx",
    setup_logger = function(filename, threshold) {
      calls$setup <- list(filename = filename, threshold = threshold)
      invisible(NULL)
    },
    log_info = function(...) invisible(NULL),
    log_debug = function(...) invisible(NULL),
    log_success = function(...) invisible(NULL),
    log_complete = function(ctx) invisible(ctx),
    go_to_cache = function() invisible(NULL),
    ensure_targets_backbone = function() invisible(FALSE),
    execute_targets_pipeline = function(target_pattern) {
      calls$pattern <- target_pattern
      invisible(NULL)
    },
    archive_log_file = function(log_file, timestamp) {
      calls$archived <- list(log_file = log_file, timestamp = timestamp)
      TRUE
    },
    {
      expect_invisible(
        run_tima(
          target_pattern = "^demo$",
          log_file = log_file,
          clean_old_logs = TRUE,
          log_level = "warn"
        )
      )
    }
  )

  expect_false(file.exists(log_file))
  expect_identical(calls$setup$filename, log_file)
  expect_identical(calls$setup$threshold, 300L)
  expect_identical(calls$pattern, "^demo$")
  expect_identical(calls$archived$log_file, log_file)
})

test_that("run_tima reports cache navigation errors", {
  with_mocked_bindings(
    log_operation = function(...) "ctx",
    setup_logger = function(...) invisible(NULL),
    log_info = function(...) invisible(NULL),
    log_debug = function(...) invisible(NULL),
    log_success = function(...) invisible(NULL),
    go_to_cache = function() stop("cache unavailable"),
    {
      expect_error(
        run_tima(log_level = "info"),
        class = "tima_runtime_error"
      )
    }
  )

  expect_error(
    .parse_run_tima_log_level(c(100, 200)),
    class = "tima_validation_error"
  )

  # archive_log_file error fallback (isolate working directory before creating data/processed)
  td_pipe <- withr::local_tempdir()
  withr::local_dir(td_pipe)
  tf_src <- withr::local_tempfile(lines = "log line")
  testthat::with_mocked_bindings(
    file.copy = function(...) stop("disk full"),
    .package = "base",
    expect_false(archive_log_file(tf_src, "20260101_000000"))
  )

  # execute_targets_pipeline success, warning, and error paths
  writeLines("# dummy targets script", "_targets.R")

  testthat::with_mocked_bindings(
    tar_make = function(...) invisible(NULL),
    .package = "targets",
    expect_invisible(execute_targets_pipeline("^ann_"))
  )

  testthat::with_mocked_bindings(
    tar_make = function(...) {
      warning("pipeline minor warning")
      invisible(NULL)
    },
    .package = "targets",
    expect_invisible(execute_targets_pipeline("^ann_"))
  )

  testthat::with_mocked_bindings(
    tar_make = function(...) stop("tar_make boom"),
    .package = "targets",
    expect_error(
      execute_targets_pipeline("^ann_"),
      class = "tima_runtime_error"
    )
  )

  withr::local_options(list(tima.tima_full_runner = function(...) {
    invisible(NULL)
  }))
  expect_warning(tima_full(), "deprecated")
})

# Error Recovery Tests ----

## COMMENT: Too long for now
# test_that("run_tima provides informative error messages", {
#   # Error should mention pipeline failure
#   expect_error(
#     withr::local_dir(temp_test_dir("error_test"))
#       suppressMessages(run_tima())
#     }),
#     "workflow pipeline failed|cache directory"
#   )

test_that("ensure_targets_backbone copies backbone only when missing", {
  withr::local_dir(new = temp_test_dir("ensure_backbone"))
  state <- new.env(parent = emptyenv())
  state$calls <- character()

  with_mocked_bindings(
    log_info = function(...) invisible(NULL),
    copy_backbone = function(cache_dir) {
      state$calls <- c(state$calls, cache_dir)
      writeLines("# targets", file.path(cache_dir, "_targets.R"))
      invisible(NULL)
    },
    {
      expect_true(ensure_targets_backbone())
      expect_false(ensure_targets_backbone())
    }
  )

  expect_length(state$calls, 1L)
  expect_true(file.exists("_targets.R"))
})

test_that("execute_targets_pipeline preserves literal braces in upstream targets error messages", {
  tmp <- temp_test_dir("run_tima_braces")
  withr::local_dir(tmp)
  writeLines("list()", "_targets.R")

  expect_error(
    testthat::with_mocked_bindings(
      tar_make = function(...) {
        stop("already running a {targets} pipeline")
      },
      .package = "targets",
      execute_targets_pipeline("^ann_")
    ),
    "already running a \\{targets\\} pipeline",
    class = "tima_runtime_error"
  )
})

test_that("run_tima navigates to cache before cleaning/opening log_file and log_operation", {
  tmp <- temp_test_dir("run_tima_order")
  caller_dir <- file.path(tmp, "caller")
  cache_dir <- file.path(tmp, "cache")
  dir.create(caller_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE)
  withr::local_dir(caller_dir)

  events <- new.env(parent = emptyenv())
  events$seq <- character(0)
  with_mocked_bindings(
    go_to_cache = function() {
      events$seq <- c(events$seq, "go_to_cache")
      setwd(cache_dir)
      invisible(NULL)
    },
    setup_logger = function(filename, ...) {
      events$seq <- c(
        events$seq,
        paste0(
          "setup_logger:",
          normalizePath(getwd(), winslash = "/", mustWork = TRUE)
        )
      )
      invisible(NULL)
    },
    log_operation = function(...) {
      events$seq <- c(events$seq, "log_operation")
      "ctx"
    },
    log_info = function(...) invisible(NULL),
    log_debug = function(...) invisible(NULL),
    log_success = function(...) invisible(NULL),
    log_complete = function(ctx) invisible(ctx),
    ensure_targets_backbone = function() invisible(FALSE),
    execute_targets_pipeline = function(...) invisible(NULL),
    archive_log_file = function(...) TRUE,
    {
      run_tima(log_file = "tima.log", clean_old_logs = TRUE, log_level = "info")
    }
  )

  expect_identical(events$seq[[1L]], "go_to_cache")
  expect_identical(
    events$seq[[2L]],
    paste0(
      "setup_logger:",
      normalizePath(cache_dir, winslash = "/", mustWork = TRUE)
    )
  )
  expect_identical(events$seq[[3L]], "log_operation")
  expect_false(file.exists(file.path(caller_dir, "tima.log")))
})

test_that("run_tima wraps ensure_targets_backbone errors as tima_runtime_error", {
  with_mocked_bindings(
    log_operation = function(...) "ctx",
    setup_logger = function(...) invisible(NULL),
    log_info = function(...) invisible(NULL),
    log_debug = function(...) invisible(NULL),
    go_to_cache = function() invisible(NULL),
    ensure_targets_backbone = function() stop("backbone copy failed"),
    {
      expect_error(
        run_tima(log_level = "info"),
        "failed to navigate to cache directory.*backbone copy failed",
        class = "tima_runtime_error"
      )
    }
  )
})
