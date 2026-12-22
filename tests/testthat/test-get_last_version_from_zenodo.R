# Test Suite: get_last_version_from_zenodo ----

library(testthat)

## Validation ----

test_that("test-get_last_version_from_zenodo validates doi parameter", {
  expect_error(
    get_last_version_from_zenodo(
      doi = c("10.5281/zenodo.123", "10.5281/zenodo.456"),
      pattern = "file.txt",
      path = "output.txt"
    ),
    "doi must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = 123,
      pattern = "file.txt",
      path = "output.txt"
    ),
    "doi must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = NULL,
      pattern = "file.txt",
      path = "output.txt"
    ),
    "doi must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = NA_character_,
      pattern = "file.txt",
      path = "output.txt"
    ),
    "doi must be a single non-empty character string",
    class = "tima_validation_error"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = NA_character_,
      path = "output.txt"
    ),
    "pattern must be a single non-empty character string",
    class = "tima_validation_error"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = "file.txt",
      path = NA_character_
    ),
    "path must be a single non-empty character string",
    class = "tima_validation_error"
  )
})

test_that("test-get_last_version_from_zenodo validates pattern parameter", {
  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = c("file1.txt", "file2.txt"),
      path = "output.txt"
    ),
    "pattern must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = 123,
      path = "output.txt"
    ),
    "pattern must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = NULL,
      path = "output.txt"
    ),
    "pattern must be a single non-empty character string"
  )
})

test_that("test-get_last_version_from_zenodo validates path parameter", {
  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = "file.txt",
      path = c("output1.txt", "output2.txt")
    ),
    "path must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = "file.txt",
      path = 123
    ),
    "path must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = "file.txt",
      path = NULL
    ),
    "path must be a single non-empty character string"
  )
})

test_that("test-get_last_version_from_zenodo requires all parameters", {
  expect_error(
    get_last_version_from_zenodo(
      pattern = "file.txt",
      path = "output.txt"
    ),
    "doi must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      path = "output.txt"
    ),
    "pattern must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = "file.txt"
    ),
    "path must be a single non-empty character string"
  )
})

## Behavior ----

test_that("test-get_last_version_from_zenodo handles invalid DOI gracefully", {
  skip_on_cran()
  skip_if_no_network("https://zenodo.org")
  withr::local_options(list(
    tima.zenodo.max_attempts = 1L,
    tima.zenodo.req_retry_max_tries = 1L,
    tima.zenodo.backoff_cap_s = 0
  ))

  output <- tempfile(fileext = ".txt")

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.999999999",
      pattern = "*.txt",
      path = output,
      timeout_s = 1
    ),
    "failed to retrieve Zenodo record|Zenodo record not found",
    class = "tima_error"
  )
})

# Integration Tests: Testing through main function ----

test_that("get_last_version_from_zenodo validates all inputs", {
  expect_error(
    get_last_version_from_zenodo(
      doi = "invalid",
      pattern = "test",
      path = "out"
    ),
    "invalid Zenodo DOI format",
    class = "tima_validation_error"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = 123,
      path = "out"
    ),
    "pattern must be"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = "test",
      path = c("a", "b")
    ),
    "path must be"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "",
      pattern = "test",
      path = "out"
    ),
    "must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = "",
      path = "out"
    ),
    "must be a single non-empty character string"
  )
})

test_that("get_last_version_from_zenodo validates DOI format", {
  withr::local_options(list(
    tima.zenodo.max_attempts = 1L,
    tima.zenodo.req_retry_max_tries = 1L,
    tima.zenodo.backoff_cap_s = 0
  ))

  expect_error(
    get_last_version_from_zenodo(
      doi = "invalid-doi",
      pattern = "data.csv",
      path = "output/data.csv"
    ),
    "invalid Zenodo DOI format",
    class = "tima_validation_error"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.1234/zenodo.123",
      pattern = "data.csv",
      path = "output/data.csv",
      timeout_s = 1
    ),
    "invalid Zenodo DOI format|failed to retrieve Zenodo record|Zenodo record not found",
    class = "tima_error"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "zenodo.123456",
      pattern = "data.csv",
      path = "output/data.csv"
    ),
    "invalid Zenodo DOI format",
    class = "tima_validation_error"
  )
})

test_that("get_last_version_from_zenodo rejects invalid types", {
  expect_error(
    get_last_version_from_zenodo(
      doi = 123,
      pattern = "data.csv",
      path = "output/data.csv"
    ),
    "doi must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = c("10.5281/zenodo.123", "10.5281/zenodo.456"),
      pattern = "data.csv",
      path = "output/data.csv"
    ),
    "doi must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.1234567",
      pattern = 123,
      path = "output/data.csv"
    ),
    "pattern must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.1234567",
      pattern = c("a", "b"),
      path = "output/data.csv"
    ),
    "pattern must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.1234567",
      pattern = "data.csv",
      path = 123
    ),
    "path must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.1234567",
      pattern = "data.csv",
      path = c("a", "b")
    ),
    "path must be a single non-empty character string"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.1234567",
      pattern = "data.csv",
      path = "output/data.csv",
      timeout_s = 0
    ),
    "timeout_s must be a single positive numeric value"
  )
})

test_that("get_last_version_from_zenodo handles network errors gracefully", {
  skip_if_no_network("https://zenodo.org")
  skip_on_cran()
  withr::local_options(list(
    tima.zenodo.max_attempts = 1L,
    tima.zenodo.req_retry_max_tries = 1L,
    tima.zenodo.backoff_cap_s = 0
  ))

  # Use invalid record that doesn't exist
  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.9999999999",
      pattern = "test",
      path = temp_test_path("test.txt"),
      timeout_s = 1
    ),
    "Zenodo record not found|Failed to retrieve"
  )
})

make_zenodo_response <- function(json_text) {
  httr2::response(
    headers = list(`Content-Type` = "application/json"),
    body = charToRaw(json_text)
  )
}

test_that("get_last_version_from_zenodo handles file size comparison", {
  path <- temp_test_path("lotus_test.csv.gz")
  payload <- "demo\n"
  payload_size <- nchar(payload, type = "bytes")
  response_obj <- make_zenodo_response(
    sprintf(
      '{"recid":"5794106","files":[{"key":"lotus.csv.gz","size":%d,"links":{"download":"https://example/lotus.csv.gz"}}]}',
      payload_size
    )
  )

  state <- new.env(parent = emptyenv())
  state$downloads <- 0L

  testthat::with_mocked_bindings(
    fetch_zenodo_record = function(record, doi, timeout_s) {
      response_obj
    },
    get_file = function(url, export) {
      state$downloads <- state$downloads + 1L
      writeBin(charToRaw(payload), con = export)
      invisible(export)
    },
    {
      result <- get_last_version_from_zenodo(
        doi = "10.5281/zenodo.5794106",
        pattern = "lotus.csv.gz",
        path = path
      )

      expect_identical(result, path)
      expect_true(file.exists(path))
      expect_identical(state$downloads, 1L)

      # Second call should skip download when local file size matches remote
      result2 <- get_last_version_from_zenodo(
        doi = "10.5281/zenodo.5794106",
        pattern = "lotus.csv.gz",
        path = path
      )

      expect_identical(result2, path)
      expect_identical(state$downloads, 1L)
    },
    .package = "tima"
  )
})

# Edge Cases ----

test_that("get_last_version_from_zenodo accepts various valid DOI formats", {
  state <- new.env(parent = emptyenv())
  state$records <- character(0)

  testthat::with_mocked_bindings(
    fetch_zenodo_record = function(record, doi, timeout_s) {
      state$records <- c(state$records, record)
      stop("Failed to retrieve mocked record")
    },
    {
      expect_error(
        get_last_version_from_zenodo(
          doi = "10.5281/zenodo.1234567",
          pattern = "test",
          path = temp_test_path("out")
        ),
        "Failed to retrieve"
      )

      expect_error(
        get_last_version_from_zenodo(
          doi = "10.5281/zenodo.123456789",
          pattern = "test",
          path = temp_test_path("out")
        ),
        "Failed to retrieve"
      )

      expect_identical(state$records, c("1234567", "123456789"))
    },
    .package = "tima"
  )
})

# Regression Tests ----

test_that("get_last_version_from_zenodo maintains backward compatibility", {
  # Ensure function signature hasn't changed
  params <- names(formals(get_last_version_from_zenodo))

  expect_equal(length(params), 4)
  expect_true("doi" %in% params)
  expect_true("pattern" %in% params)
  expect_true("path" %in% params)
  expect_true("timeout_s" %in% params)
  expect_equal(formals(get_last_version_from_zenodo)$timeout_s, 90)
})

test_that("get_last_version_from_zenodo returns path invisibly", {
  path <- temp_test_path("test_return.txt")
  response_obj <- make_zenodo_response(
    '{"recid":"5794106","files":[{"key":"lotus.csv.gz","size":10,"links":{"download":"https://example/lotus.csv.gz"}}]}'
  )

  testthat::with_mocked_bindings(
    fetch_zenodo_record = function(record, doi, timeout_s) {
      response_obj
    },
    is_download_needed = function(path, zenodo_size) {
      FALSE
    },
    {
      res <- withVisible(get_last_version_from_zenodo(
        doi = "10.5281/zenodo.5794106",
        pattern = "lotus",
        path = path
      ))

      expect_false(res$visible)
      expect_type(res$value, "character")
      expect_identical(res$value, path)
    },
    .package = "tima"
  )
})

# Error Message Quality Tests ----

test_that("error messages are informative", {
  # DOI format error includes expected format
  expect_error(
    get_last_version_from_zenodo(
      doi = "bad-doi",
      pattern = "test",
      path = "out"
    ),
    "expected format.*10\\.5281/zenodo",
    class = "tima_validation_error"
  )

  # Empty string errors are clear
  expect_error(
    get_last_version_from_zenodo(
      doi = "",
      pattern = "test",
      path = "out"
    ),
    "non-empty"
  )

  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = "",
      path = "out"
    ),
    "non-empty"
  )
})

# Parameter Validation Order ----

test_that("get_last_version_from_zenodo validates parameters in correct order", {
  # DOI should be validated first
  expect_error(
    get_last_version_from_zenodo(
      doi = 123,
      pattern = 456,
      path = 789
    ),
    "doi must be"
  )

  # Then pattern
  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = 456,
      path = 789
    ),
    "pattern must be"
  )

  # Then path
  expect_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.123",
      pattern = "test",
      path = 789
    ),
    "path must be"
  )
})

# Real tests ----

test_that("get_last_version_from_zenodo success", {
  skip_if_no_network("https://zenodo.org")
  tmp <- temp_test_dir("get_file_dir_create")
  withr::local_dir(new = tmp)
  expect_no_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.5794106",
      pattern = "frozen.csv.gz",
      path = file.path(tmp, "frozen.csv.gz")
    )
  )
  expect_no_error(
    get_last_version_from_zenodo(
      doi = "10.5281/zenodo.5794106",
      pattern = "frozen.csv.gz",
      path = file.path(tmp, "frozen.csv.gz")
    )
  )
})

tima_ns_fn <- function(name) {
  get(name, envir = asNamespace("tima"), inherits = FALSE)
}

test_that("validate_zenodo_inputs enforces timeout and accepts valid values", {
  validate_zenodo_inputs <- tima_ns_fn("validate_zenodo_inputs")

  expect_no_error(
    validate_zenodo_inputs(
      doi = "10.5281/zenodo.123456",
      pattern = "file.txt",
      path = "out/file.txt",
      timeout_s = 1
    )
  )

  expect_error(
    validate_zenodo_inputs(
      doi = "10.5281/zenodo.123456",
      pattern = "file.txt",
      path = "out/file.txt",
      timeout_s = 0
    ),
    "timeout_s must be a single positive numeric value",
    class = "tima_validation_error"
  )

  expect_error(
    validate_zenodo_inputs(
      doi = "10.5281/zenodo.123456",
      pattern = "file.txt",
      path = "out/file.txt",
      timeout_s = NA_real_
    ),
    "timeout_s must be a single positive numeric value",
    class = "tima_validation_error"
  )
})

test_that("extract_zenodo_record_id strips DOI prefix case-insensitively", {
  extract_zenodo_record_id <- tima_ns_fn("extract_zenodo_record_id")

  expect_identical(
    extract_zenodo_record_id("10.5281/zenodo.987654"),
    "987654"
  )

  expect_identical(
    extract_zenodo_record_id("10.5281/ZENODO.42"),
    "42"
  )
})

test_that("find_matching_file returns first match and errors on invalid pools", {
  find_matching_file <- tima_ns_fn("find_matching_file")

  expect_identical(
    find_matching_file(
      filenames = c("a.txt", "target.csv", "target.csv.gz"),
      pattern = "target",
      doi = "10.5281/zenodo.1"
    ),
    2L
  )

  expect_error(
    find_matching_file(
      filenames = character(0),
      pattern = "target",
      doi = "10.5281/zenodo.1"
    ),
    "no files found in Zenodo record",
    class = "tima_runtime_error"
  )

  expect_error(
    find_matching_file(
      filenames = c("a.txt", "b.txt"),
      pattern = "target",
      doi = "10.5281/zenodo.1"
    ),
    "no files matching pattern found in Zenodo record",
    class = "tima_validation_error"
  )
})

test_that("is_download_needed handles missing, mismatched, and matching file sizes", {
  is_download_needed <- tima_ns_fn("is_download_needed")

  missing_path <- tempfile(fileext = ".txt")
  expect_true(is_download_needed(path = missing_path, zenodo_size = 10))

  local_path <- tempfile(fileext = ".txt")
  writeLines("abcdef", con = local_path)

  expect_false(
    is_download_needed(path = local_path, zenodo_size = file.size(local_path))
  )
  expect_true(
    is_download_needed(
      path = local_path,
      zenodo_size = file.size(local_path) + 1
    )
  )
})

test_that("get_last_version_from_zenodo wraps JSON parse failures", {
  testthat::with_mocked_bindings(
    fetch_zenodo_record = function(record, doi, timeout_s) {
      list(not = "an httr2 response")
    },
    {
      expect_error(
        get_last_version_from_zenodo(
          doi = "10.5281/zenodo.123456",
          pattern = "target.txt",
          path = temp_test_path("zenodo-parse-fail.txt"),
          timeout_s = 1
        ),
        "failed to parse Zenodo API response",
        class = "tima_runtime_error"
      )
    },
    .package = "tima"
  )
})

test_that("get_last_version_from_zenodo errors when record has no files", {
  no_files_response <- make_zenodo_response('{"id":"123456"}')

  testthat::with_mocked_bindings(
    fetch_zenodo_record = function(record, doi, timeout_s) {
      no_files_response
    },
    {
      expect_error(
        get_last_version_from_zenodo(
          doi = "10.5281/zenodo.123456",
          pattern = "target.txt",
          path = temp_test_path("zenodo-no-files.txt"),
          timeout_s = 1
        ),
        "no files found in Zenodo record",
        class = "tima_runtime_error"
      )
    },
    .package = "tima"
  )
})

test_that("get_last_version_from_zenodo builds fallback URL and calls download helpers", {
  response_obj <- make_zenodo_response(
    paste0(
      '{"id":"7654321","metadata":{"title":"Demo"},"files":',
      '[{"key":"target.txt","size":7,"links":{}}]}'
    )
  )

  tmp_path <- temp_test_path("zenodo-fallback-download.txt")
  writeLines("old", con = tmp_path)

  captured <- new.env(parent = emptyenv())
  captured$url <- NULL
  captured$export <- NULL
  captured$created_dir <- FALSE

  testthat::with_mocked_bindings(
    fetch_zenodo_record = function(record, doi, timeout_s) {
      response_obj
    },
    is_download_needed = function(path, zenodo_size) {
      TRUE
    },
    create_dir = function(export) {
      captured$created_dir <- TRUE
      invisible(export)
    },
    get_file = function(url, export) {
      captured$url <- url
      captured$export <- export
      invisible(export)
    },
    {
      result <- get_last_version_from_zenodo(
        doi = "10.5281/zenodo.123456",
        pattern = "target.txt",
        path = tmp_path,
        timeout_s = 1
      )

      expect_identical(result, tmp_path)
      expect_true(captured$created_dir)
      expect_identical(captured$export, tmp_path)
      expect_identical(
        captured$url,
        "https://zenodo.org/api/records/7654321/files/target.txt/content"
      )
    },
    .package = "tima"
  )
})

test_that("get_last_version_from_zenodo skips download when local file is current", {
  response_obj <- make_zenodo_response(
    paste0(
      '{"recid":"888","files":',
      '[{"key":"target.txt","size":11,"links":{"download":"https://example/target.txt"}}]}'
    )
  )

  testthat::with_mocked_bindings(
    fetch_zenodo_record = function(record, doi, timeout_s) {
      response_obj
    },
    is_download_needed = function(path, zenodo_size) {
      FALSE
    },
    create_dir = function(export) {
      stop("create_dir should not be called when download is skipped")
    },
    get_file = function(url, export) {
      stop("get_file should not be called when download is skipped")
    },
    {
      expect_identical(
        get_last_version_from_zenodo(
          doi = "10.5281/zenodo.123456",
          pattern = "target.txt",
          path = temp_test_path("zenodo-skip.txt"),
          timeout_s = 1
        ),
        temp_test_path("zenodo-skip.txt")
      )
    },
    .package = "tima"
  )

  # Option clamping and retry on error in fetch_zenodo_record
  withr::local_options(
    tima.zenodo.max_attempts = 0L,
    tima.zenodo.req_retry_max_tries = 0L,
    tima.zenodo.backoff_cap_s = -1
  )
  expect_error(
    testthat::with_mocked_bindings(
      req_perform = function(req) stop("network failure"),
      .package = "httr2",
      fetch_zenodo_record("123456", "10.5281/zenodo.123456", timeout_s = 1)
    ),
    "network failure"
  )

  state <- new.env(parent = emptyenv())
  state$attempts_seen <- 0L
  withr::local_options(
    tima.zenodo.max_attempts = 2L,
    tima.zenodo.req_retry_max_tries = 1L,
    tima.zenodo.backoff_cap_s = 0
  )
  resp_retry <- testthat::with_mocked_bindings(
    req_perform = function(req) {
      state$attempts_seen <- state$attempts_seen + 1L
      if (state$attempts_seen == 1L) {
        stop("transient error")
      }
      make_zenodo_response('{"recid":"123"}')
    },
    .package = "httr2",
    fetch_zenodo_record("123456", "10.5281/zenodo.123456", timeout_s = 1)
  )
  expect_identical(state$attempts_seen, 2L)

  # HTTP 404 aborts immediately without retrying
  state$attempts_404 <- 0L
  withr::local_options(
    tima.zenodo.max_attempts = 3L,
    tima.zenodo.req_retry_max_tries = 1L,
    tima.zenodo.backoff_cap_s = 0
  )
  expect_error(
    testthat::with_mocked_bindings(
      req_perform = function(req) {
        state$attempts_404 <- state$attempts_404 + 1L
        stop(structure(
          list(message = "HTTP 404 Not Found"),
          class = c(
            "httr2_http_404",
            "httr2_http",
            "httr2_error",
            "error",
            "condition"
          )
        ))
      },
      .package = "httr2",
      fetch_zenodo_record("999999", "10.5281/zenodo.999999", timeout_s = 1)
    ),
    "Zenodo record not found",
    class = "tima_validation_error"
  )
  expect_identical(state$attempts_404, 1L)

  # Self link fallback when download link is absent and missing recid/id
  resp_self_link <- make_zenodo_response(
    paste0(
      '{"files":[{"key":"target.txt","size":11,',
      '"links":{"self":"https://example/self/target.txt"}}]}'
    )
  )
  out_self <- temp_test_path("zenodo-self.txt")
  testthat::with_mocked_bindings(
    fetch_zenodo_record = function(record, doi, timeout_s) resp_self_link,
    is_download_needed = function(path, zenodo_size) FALSE,
    {
      expect_identical(
        get_last_version_from_zenodo(
          doi = "10.5281/zenodo.999999",
          pattern = "target.txt",
          path = out_self,
          timeout_s = 1
        ),
        out_self
      )
    },
    .package = "tima"
  )
})
