# Test Suite: get_compounds_xrefs ----

library(testthat)

.mock_xrefs_network <- function(qlever_csv, env = parent.frame()) {
  local_mocked_bindings(
    fromJSON = function(...) {
      list(chebi = list(wikidata.property = list(prefix = "P683")))
    },
    .package = "jsonlite",
    .env = env
  )
  local_mocked_bindings(
    req_perform = function(req, ...) structure(list(), class = "mock_resp"),
    resp_status = function(resp) 200L,
    resp_body_json = function(resp, ...) list(banana = "CHEBI"),
    resp_body_string = function(resp, ...) qlever_csv,
    .package = "httr2",
    .env = env
  )
}

.qlever_header <- "item,inchikey,db,id"
.qlever_row <- paste0(
  "http://www.wikidata.org/entity/Q1,",
  "BSYNRYMUTXBXSQ-UHFFFAOYSA-N,",
  "http://www.wikidata.org/prop/direct/P683,",
  "15365"
)

## Cache Behavior ----

test_that("get_compounds_xrefs returns cached file when it is fresh", {
  output_file <- temp_test_path("xrefs_fresh.tsv.gz")

  # Create a mock cached file with realistic structure

  mock_data <- tidytable::tidytable(
    inchikey = c(
      "BSYNRYMUTXBXSQ-UHFFFAOYSA-N",
      "BSYNRYMUTXBXSQ-UHFFFAOYSA-N",
      "RYYVLZVUVIJVGH-UHFFFAOYSA-N"
    ),
    prefix = c("ChEBI", "wikidata", "ChEBI"),
    id = c("15365", "Q2270", "18012")
  )
  export_output(x = mock_data, file = output_file)

  initial_mtime <- file.mtime(output_file)

  Sys.sleep(0.1)
  result <- get_compounds_xrefs(
    output = output_file,
    max_age_hours = 24
  )

  # Should return existing file without re-fetching
  expect_equal(result, output_file)
  expect_equal(file.mtime(output_file), initial_mtime)
})

test_that("get_compounds_xrefs detects stale cache", {
  output_file <- temp_test_path("xrefs_stale.tsv.gz")

  # Create a mock cached file
  mock_data <- tidytable::tidytable(
    inchikey = "BSYNRYMUTXBXSQ-UHFFFAOYSA-N",
    prefix = "ChEBI",
    id = "15365"
  )
  export_output(x = mock_data, file = output_file)

  # Set max_age_hours = 0 so the file is always considered stale.
  # Mock offline fetch failure so we verify fallback behavior offline.
  local_mocked_bindings(
    fromJSON = function(...) stop("offline"),
    .package = "jsonlite"
  )
  expect_no_error(
    get_compounds_xrefs(
      output = output_file,
      max_age_hours = 0
    )
  )
})

test_that("get_compounds_xrefs returns output path as character", {
  output_file <- temp_test_path("xrefs_type.tsv.gz")

  mock_data <- tidytable::tidytable(
    inchikey = "BSYNRYMUTXBXSQ-UHFFFAOYSA-N",
    prefix = "ChEBI",
    id = "15365"
  )
  export_output(x = mock_data, file = output_file)

  result <- get_compounds_xrefs(
    output = output_file,
    max_age_hours = 24
  )

  expect_type(result, "character")
  expect_length(result, 1L)
  expect_false(is.na(result))
  expect_false(result == "")
  expect_true(file.exists(result))
})

test_that("get_compounds_xrefs cached file content is readable", {
  output_file <- temp_test_path("xrefs_content.tsv.gz")

  mock_data <- tidytable::tidytable(
    inchikey = c(
      "BSYNRYMUTXBXSQ-UHFFFAOYSA-N",
      "RYYVLZVUVIJVGH-UHFFFAOYSA-N"
    ),
    prefix = c("wikidata", "ChEBI"),
    id = c("Q2270", "18012")
  )
  export_output(x = mock_data, file = output_file)

  result <- get_compounds_xrefs(
    output = output_file,
    max_age_hours = 24
  )

  df <- safe_fread(result)
  expect_s3_class(df, "data.frame")
  expect_true("inchikey" %in% names(df))
  expect_true("prefix" %in% names(df))
  expect_true("id" %in% names(df))
  expect_equal(nrow(df), 2L)
})

## Integration (Network) ----

test_that("get_compounds_xrefs fetches fresh data from QLever", {
  skip_on_cran()
  skip_if_no_network("https://qlever.cs.uni-freiburg.de")

  # Quick QLever reachability check
  qlever_ok <- tryCatch(
    {
      resp <- httr2::request(
        "https://qlever.cs.uni-freiburg.de/api/wikidata"
      ) |>
        httr2::req_method("POST") |>
        httr2::req_body_form(query = "SELECT * WHERE { ?s ?p ?o } LIMIT 1") |>
        httr2::req_headers(Accept = "text/csv") |>
        httr2::req_timeout(10) |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform()
      httr2::resp_status(resp) < 500L
    },
    error = function(...) FALSE
  )
  if (!isTRUE(qlever_ok)) {
    skip("QLever backend is unreachable; skipping live integration test")
  }

  output_file <- temp_test_path("xrefs_integration.tsv.gz")

  result <- get_compounds_xrefs(
    # Use a small subset of props to keep the query fast
    props = c("P683"),
    output = output_file
  )

  expect_true(file.exists(result))
  expect_equal(result, output_file)

  df <- safe_fread(result)
  expect_s3_class(df, "data.frame")
  expect_true(all(c("inchikey", "prefix", "id") %in% names(df)))

  if (nrow(df) == 0L) {
    skip(
      "Upstream xrefs service unavailable; graceful fallback returned empty table"
    )
  }

  expect_gt(nrow(df), 0L)

  # Should contain wikidata QID rows and external DB rows
  expect_true("wikidata" %in% df$prefix)
})

test_that("get_compounds_xrefs refreshes stale cache with real data", {
  skip_on_cran()
  skip_if_no_network("https://qlever.cs.uni-freiburg.de")

  # Quick QLever reachability check — skip entire test if backend is down
  qlever_ok <- tryCatch(
    {
      resp <- httr2::request(
        "https://qlever.cs.uni-freiburg.de/api/wikidata"
      ) |>
        httr2::req_method("POST") |>
        httr2::req_body_form(query = "SELECT * WHERE { ?s ?p ?o } LIMIT 1") |>
        httr2::req_headers(Accept = "text/csv") |>
        httr2::req_timeout(10) |>
        httr2::req_error(is_error = \(r) FALSE) |>
        httr2::req_perform()
      httr2::resp_status(resp) < 500L
    },
    error = function(...) FALSE
  )
  if (!isTRUE(qlever_ok)) {
    skip("QLever backend is unreachable; skipping live refresh test")
  }

  output_file <- temp_test_path("xrefs_refresh.tsv.gz")

  # Create a small old-looking file
  mock_data <- tidytable::tidytable(
    inchikey = "FAKE-INCHIKEY",
    prefix = "test",
    id = "0"
  )
  export_output(x = mock_data, file = output_file)
  initial_mtime <- file.mtime(output_file)

  Sys.sleep(0.1)

  # Force refresh by setting max_age_hours = 0
  result <- tryCatch(
    get_compounds_xrefs(
      props = c("P683"),
      output = output_file,
      max_age_hours = 0
    ),
    error = function(e) {
      skip(paste("QLever unavailable during refresh:", conditionMessage(e)))
    }
  )

  expect_true(file.exists(result))

  df <- safe_fread(result)

  # If the service returned stale/empty data, skip gracefully
  if (nrow(df) == 0L || (nrow(df) == 1L && "FAKE-INCHIKEY" %in% df$inchikey)) {
    skip(
      "Upstream xrefs service unavailable; graceful fallback returned stale/empty table"
    )
  }

  # Should no longer contain our fake data
  expect_false("FAKE-INCHIKEY" %in% df$inchikey)
  expect_gt(nrow(df), 1L)

  # File should have been overwritten
  expect_true(file.mtime(output_file) > initial_mtime)
})

## Error Handling ----

test_that("get_compounds_xrefs errors on invalid props", {
  .mock_xrefs_network(.qlever_header)
  output_file <- temp_test_path("xrefs_bad_props.tsv.gz")

  expect_error(
    get_compounds_xrefs(
      props = c("P_NONEXISTENT_99999"),
      output = output_file
    ),
    "supplied props were found",
    class = "tima_validation_error"
  )
})

## Truncated QLever response (offline, mocked) ----

test_that("get_compounds_xrefs keeps the cache when QLever's response is truncated", {
  output_file <- temp_test_path("xrefs_truncated.tsv.gz")
  cached <- tidytable::tidytable(inchikey = "CACHED", prefix = "x", id = "1")
  export_output(x = cached, file = output_file)
  before <- safe_fread(output_file)

  # Cut off mid-IRI, as observed on CI
  .mock_xrefs_network(
    paste(
      .qlever_header,
      .qlever_row,
      .qlever_row,
      "http://www.wikidata.org/enti",
      sep = "\n"
    )
  )

  expect_no_warning(
    get_compounds_xrefs(props = "P683", output = output_file, max_age_hours = 0)
  )
  expect_equal(safe_fread(output_file), before)
})

test_that("get_compounds_xrefs writes a complete QLever response", {
  output_file <- temp_test_path("xrefs_complete.tsv.gz")
  .mock_xrefs_network(paste(.qlever_header, .qlever_row, sep = "\n"))

  get_compounds_xrefs(props = "P683", output = output_file, max_age_hours = 0)

  out <- safe_fread(output_file)
  expect_setequal(out$prefix, c("CHEBI", "wikidata"))
  expect_true(all(out$inchikey == "BSYNRYMUTXBXSQ"))

  # Offline edge cases: Bioregistry load failure with no cached file, empty matched props, and .fetch_banana HTTP failure
  out_no_cache <- temp_test_path("xrefs_no_cache_fail.tsv.gz")
  testthat::with_mocked_bindings(
    fromJSON = function(...) stop("network error"),
    .package = "jsonlite",
    {
      res_fb <- get_compounds_xrefs(
        props = "P683",
        output = out_no_cache,
        max_age_hours = 0
      )
      expect_equal(res_fb, out_no_cache)
      expect_equal(nrow(safe_fread(out_no_cache)), 0L)
    }
  )

  testthat::with_mocked_bindings(
    fromJSON = function(...) {
      list(chebi = list(wikidata.property = list(prefix = "P683")))
    },
    .package = "jsonlite",
    {
      expect_error(
        get_compounds_xrefs(
          props = "P_NOT_FOUND",
          output = temp_test_path("xrefs_unmatched.tsv.gz"),
          max_age_hours = 0
        ),
        regexp = "none of the supplied props were found",
        class = "tima_validation_error"
      )
    }
  )

  # .fetch_banana fallback when Bioregistry API returns non-200 status
  out_banana_fb <- temp_test_path("xrefs_banana_fb.tsv.gz")
  testthat::with_mocked_bindings(
    fromJSON = function(...) {
      list(chebi = list(wikidata.property = list(prefix = "P683")))
    },
    .package = "jsonlite",
    {
      testthat::with_mocked_bindings(
        req_perform = function(req, ...) {
          structure(list(url = req$url), class = "mock_resp")
        },
        resp_status = function(resp) {
          if (grepl("bioregistry", resp$url, fixed = TRUE)) 500L else 200L
        },
        resp_body_string = function(resp, ...) {
          paste(.qlever_header, .qlever_row, sep = "\n")
        },
        .package = "httr2",
        {
          get_compounds_xrefs(
            props = "P683",
            output = out_banana_fb,
            max_age_hours = 0
          )
          out_b <- safe_fread(out_banana_fb)
          expect_true("chebi" %in% out_b$prefix)
        }
      )
    }
  )

  # .fetch_banana error handler and req_error callback
  out_banana_err <- temp_test_path("xrefs_banana_err.tsv.gz")
  testthat::with_mocked_bindings(
    fromJSON = function(...) {
      list(chebi = list(wikidata.property = list(prefix = "P683")))
    },
    .package = "jsonlite",
    {
      testthat::with_mocked_bindings(
        req_perform = function(req, ...) {
          resp <- structure(list(url = req$url), class = "mock_resp")
          if (
            is.list(req$policies) &&
              is.function(req$policies$error_is_error)
          ) {
            req$policies$error_is_error(resp)
          }
          if (grepl("bioregistry", req$url, fixed = TRUE)) {
            stop("simulated bioregistry timeout")
          }
          resp
        },
        resp_status = function(resp) 200L,
        resp_body_string = function(resp, ...) {
          paste(.qlever_header, .qlever_row, sep = "\n")
        },
        .package = "httr2",
        {
          expect_no_error(
            get_compounds_xrefs(
              props = "P683",
              output = out_banana_err,
              max_age_hours = 0
            )
          )
          out_e <- safe_fread(out_banana_err)
          expect_true("chebi" %in% out_e$prefix)
        }
      )
    }
  )
})

test_that("the empty file of a failed query is not fresh", {
  output_file <- temp_test_path("xrefs_failed.tsv.gz")
  .mock_xrefs_network(paste(.qlever_header, .qlever_row, sep = "\n"))
  local_mocked_bindings(
    fromJSON = function(...) stop("no network"),
    .package = "jsonlite"
  )
  get_compounds_xrefs(props = "P683", output = output_file)
  expect_identical(nrow(tidytable::fread(output_file)), 0L)
  .mock_xrefs_network(paste(.qlever_header, .qlever_row, sep = "\n"))
  get_compounds_xrefs(props = "P683", output = output_file)
  expect_gt(nrow(tidytable::fread(output_file)), 0L)
})
