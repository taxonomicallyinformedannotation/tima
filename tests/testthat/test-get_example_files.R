# Test Suite: get_example_files ----

library(testthat)

test_that("get_example_files validates inputs", {
  expect_error(
    get_example_files(example = numeric()),
    "example.*non-empty character vector"
  )

  expect_error(
    get_example_files(example = character()),
    "example.*non-empty character vector"
  )

  expect_error(
    get_example_files(example = "unknown_example"),
    "Valid options"
  )

  expect_error(
    get_example_files(in_cache = "yes"),
    "in_cache.*single logical value"
  )
})

test_that("get_example_files orchestrates wrapper dependencies", {
  calls <- new.env(parent = emptyenv())
  calls$get_file <- list()
  calls$get_example_sirius <- list()
  calls$go_to_cache <- 0L

  local_mocked_bindings(
    get_file = function(url, export) {
      calls$get_file[[length(calls$get_file) + 1L]] <- list(
        url = url,
        export = export
      )
      invisible(export)
    },
    get_example_sirius = function(url, export) {
      calls$get_example_sirius[[length(calls$get_example_sirius) + 1L]] <- list(
        url = url,
        export = export
      )
      invisible(export)
    },
    go_to_cache = function(...) {
      calls$go_to_cache <- calls$go_to_cache + 1L
      invisible("~/.tima")
    },
    log_debug = function(...) invisible(NULL),
    log_info = function(...) invisible(NULL)
  )

  out <- withVisible(get_example_files(
    example = c("features", "sirius"),
    in_cache = TRUE
  ))

  expect_false(out$visible)
  expect_null(out$value)
  expect_identical(calls$go_to_cache, 1L)
  expect_length(calls$get_file, 1L)
  expect_length(calls$get_example_sirius, 1L)
  paths <- get_default_paths()
  expect_identical(
    calls$get_file[[1L]],
    list(
      url = paths$urls$examples$features,
      export = paths$data$source$features
    )
  )
  expect_identical(
    calls$get_example_sirius[[1L]],
    list(
      url = paths$urls$examples$sirius,
      export = paths$data$interim$annotations$example_sirius
    )
  )
})

test_that("get_example_files dispatches requested downloads without cache", {
  calls <- new.env(parent = emptyenv())
  calls$get_file <- list()
  calls$get_example_sirius <- 0L
  calls$go_to_cache <- 0L

  paths <- list(
    urls = list(
      examples = list(
        features = "https://example.test/features.csv",
        metadata = "https://example.test/metadata.tsv",
        spectra = "https://example.test/spectra.mgf",
        spectral_lib_mini = list(
          with_rt = "https://example.test/library.tsv"
        )
      )
    ),
    data = list(
      source = list(
        features = "data/source/features.csv",
        metadata = "data/source/metadata.tsv",
        spectra = "data/source/spectra.mgf",
        libraries = list(
          spectra = list(
            exp = list(with_rt = "data/source/library.tsv")
          )
        )
      )
    )
  )

  expect_invisible(download_example_files_impl(
    example = c(
      "features",
      "metadata",
      "sirius",
      "spectra",
      "spectral_lib_with_rt"
    ),
    in_cache = FALSE,
    paths = paths,
    download_file = function(url, export) {
      calls$get_file[[length(calls$get_file) + 1L]] <- list(
        url = url,
        export = export
      )
      export
    },
    download_sirius = function() {
      calls$get_example_sirius <- calls$get_example_sirius + 1L
      invisible(NULL)
    },
    enter_cache = function() {
      calls$go_to_cache <- calls$go_to_cache + 1L
      invisible("~/.tima")
    }
  ))

  expect_equal(calls$go_to_cache, 0L)
  expect_equal(calls$get_example_sirius, 1L)
  expect_length(calls$get_file, 4L)
  expect_identical(
    vapply(calls$get_file, `[[`, character(1), "export"),
    c(
      "data/source/features.csv",
      "data/source/metadata.tsv",
      "data/source/spectra.mgf",
      "data/source/library.tsv"
    )
  )
})

test_that("get_example_files enters cache mode before downloading", {
  calls <- new.env(parent = emptyenv())
  calls$get_file <- 0L
  calls$go_to_cache <- 0L

  expect_invisible(download_example_files_impl(
    example = "features",
    in_cache = TRUE,
    paths = list(
      urls = list(
        examples = list(features = "https://example.test/features.csv")
      ),
      data = list(source = list(features = "data/source/features.csv"))
    ),
    download_file = function(url, export) {
      force(url)
      force(export)
      calls$get_file <- calls$get_file + 1L
      invisible("data/source/features.csv")
    },
    download_sirius = function() invisible(NULL),
    enter_cache = function() {
      calls$go_to_cache <- calls$go_to_cache + 1L
      invisible("~/.tima")
    }
  ))

  expect_equal(calls$go_to_cache, 1L)
  expect_equal(calls$get_file, 1L)
})

test_that("get_example_files default examples exclude spectral RT library", {
  calls <- new.env(parent = emptyenv())
  calls$get_file <- character()
  calls$get_example_sirius <- 0L
  calls$go_to_cache <- 0L

  paths <- list(
    urls = list(
      examples = list(
        features = "https://example.test/features.csv",
        metadata = "https://example.test/metadata.tsv",
        spectra = "https://example.test/spectra.mgf",
        spectral_lib_mini = list(with_rt = "https://example.test/library.tsv")
      )
    ),
    data = list(
      source = list(
        features = "data/source/features.csv",
        metadata = "data/source/metadata.tsv",
        spectra = "data/source/spectra.mgf",
        libraries = list(
          spectra = list(
            exp = list(with_rt = "data/source/library.tsv")
          )
        )
      )
    )
  )

  expect_invisible(download_example_files_impl(
    example = c("features", "metadata", "sirius", "spectra"),
    in_cache = TRUE,
    paths = paths,
    download_file = function(url, export) {
      force(url)
      calls$get_file <- c(calls$get_file, export)
      invisible(export)
    },
    download_sirius = function() {
      calls$get_example_sirius <- calls$get_example_sirius + 1L
      invisible(NULL)
    },
    enter_cache = function() {
      calls$go_to_cache <- calls$go_to_cache + 1L
      invisible("~/.tima")
    }
  ))

  expect_equal(calls$go_to_cache, 1L)
  expect_equal(calls$get_example_sirius, 1L)
  expect_identical(
    calls$get_file,
    c(
      "data/source/features.csv",
      "data/source/metadata.tsv",
      "data/source/spectra.mgf"
    )
  )
  expect_false(any(grepl("library\\.tsv$", calls$get_file)))
})

test_that("get_example_files handles a single example file", {
  calls <- new.env(parent = emptyenv())
  calls$get_file <- list()

  expect_invisible(download_example_files_impl(
    example = "features",
    in_cache = FALSE,
    paths = list(
      urls = list(
        examples = list(features = "https://example.test/features.csv")
      ),
      data = list(source = list(features = "data/source/features.csv"))
    ),
    download_file = function(url, export) {
      calls$get_file[[length(calls$get_file) + 1L]] <- c(
        url = url,
        export = export
      )
      invisible(export)
    },
    download_sirius = function() invisible(NULL),
    enter_cache = function() invisible("~/.tima")
  ))

  expect_length(calls$get_file, 1L)
  expect_identical(
    unname(calls$get_file[[1L]][["export"]]),
    "data/source/features.csv"
  )
})

## Working-directory contract ----

expect_same_dir <- function(actual, expected) {
  expect_identical(normalizePath(actual), normalizePath(expected))
}

local_example_cache_mocks <- function(
  tmp,
  fail = FALSE,
  .env = parent.frame()
) {
  local_mocked_bindings(
    get_file = function(url, export) {
      if (fail) {
        stop("download failed")
      }
      invisible(export)
    },
    get_example_sirius = function(url, export) invisible(export),
    go_to_cache = function(...) {
      setwd(tmp)
      invisible(tmp)
    },
    log_debug = function(...) invisible(NULL),
    log_info = function(...) invisible(NULL),
    .env = .env
  )
}

test_that("get_example_files restores the working directory with in_cache = TRUE", {
  start <- withr::local_tempdir()
  tmp <- withr::local_tempdir()
  withr::local_dir(start)
  seen <- new.env(parent = emptyenv())
  local_example_cache_mocks(tmp)
  local_mocked_bindings(
    get_file = function(url, export) {
      seen$wd <- getwd()
      invisible(export)
    }
  )
  get_example_files(example = "features", in_cache = TRUE)
  # Downloads happened inside the cache ...
  expect_identical(normalizePath(seen$wd), normalizePath(tmp))
  # ... and the caller is back where it started
  expect_same_dir(getwd(), start)
})

test_that("get_example_files leaves the working directory alone with in_cache = FALSE", {
  start <- withr::local_tempdir()
  tmp <- withr::local_tempdir()
  withr::local_dir(start)
  local_example_cache_mocks(tmp)
  get_example_files(example = "metadata", in_cache = FALSE)
  expect_same_dir(getwd(), start)
})

test_that("get_example_files restores the working directory when a download errors", {
  start <- withr::local_tempdir()
  tmp <- withr::local_tempdir()
  withr::local_dir(start)
  local_example_cache_mocks(tmp, fail = TRUE)
  expect_error(
    get_example_files(example = "features", in_cache = TRUE),
    "download failed"
  )
  expect_same_dir(getwd(), start)
})
