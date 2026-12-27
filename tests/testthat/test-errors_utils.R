# Test Suite: errors_utils ----
# Tests format_error and .fuzzy_match.

library(testthat)

test_that("format_error returns a non-empty string containing the problem", {
  msg <- format_error(problem = "Invalid mode", fix = "Use 'pos' or 'neg'")
  expect_type(msg, "character")
  expect_true(nzchar(msg))
  expect_true(grepl("Invalid mode", msg))
})

test_that("format_error includes expected, received, location when provided", {
  msg <- format_error(
    problem = "Wrong type",
    expected = "character",
    received = "numeric",
    location = "my_param"
  )
  expect_true(grepl("character", msg))
  expect_true(grepl("numeric", msg))
  expect_true(grepl("my_param", msg))
})

test_that("format_error works with only the problem argument", {
  msg <- format_error(problem = "Oops")
  expect_true(grepl("Oops", msg))
})

test_that(".fuzzy_match returns closest match within distance", {
  fuzz <- getFromNamespace(".fuzzy_match", "tima")
  expect_equal(fuzz("positiv", c("pos", "neg", "positive")), "positive")
})

test_that(".fuzzy_match returns NULL when no match is close enough", {
  fuzz <- getFromNamespace(".fuzzy_match", "tima")
  result <- fuzz(
    value = "xyzzy",
    valid_values = c("pos", "neg"),
    max_distance = 2L
  )
  expect_null(result)
})

test_that(".fuzzy_match handles non-character inputs gracefully", {
  fuzz <- getFromNamespace(".fuzzy_match", "tima")
  expect_null(fuzz(123, c("pos", "neg")))
  expect_null(fuzz("pos", c(1L, 2L)))
})

test_that("messages print braces of file names and columns, and do not run them", {
  expect_error(
    prepare_features_tables(
      features = "missing_{batch1}.csv",
      output = "out.tsv",
      name_features = "id"
    ),
    "missing_{batch1}.csv",
    fixed = TRUE
  )
  expect_error(
    tima_abort(problem = "bad {stop('run')}"),
    "bad {stop('run')}",
    fixed = TRUE
  )
  expect_warning(.warn_text(c("x" = "{a}")), "{a}", fixed = TRUE)
})

test_that("cli messages built from runtime text go through the literal helpers", {
  is_text <- function(x) {
    if (is.call(x) && identical(x[[1L]], quote(c))) {
      return(all(vapply(as.list(x)[-1L], is_text, NA)))
    }
    is.character(x)
  }
  offending <- character()
  visit <- function(x, where) {
    if (!is.call(x) && !is.pairlist(x)) {
      return(character())
    }
    here <- if (
      is.call(x) &&
        deparse(x[[1L]])[[1L]] %in% c("cli::cli_abort", "cli::cli_warn") &&
        !is_text(x[[2L]]) &&
        !identical(x[[2L]], quote(.escape_braces(message)))
    ) {
      paste(where, deparse(x[[2L]])[[1L]])
    }
    parts <- lapply(as.list(x), function(part) {
      if (missing(part)) character() else visit(part, where)
    })
    c(here, unlist(parts))
  }
  ns <- asNamespace("tima")
  for (name in ls(ns, all.names = TRUE)) {
    fun <- get(name, envir = ns)
    if (is.function(fun)) {
      offending <- c(offending, visit(body(fun), name))
    }
  }
  expect_identical(offending, character())
})
