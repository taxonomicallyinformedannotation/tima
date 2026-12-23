# Test Suite: normalize_rt_to_minutes ----

library(testthat)

test_that("normalize_rt_to_minutes leaves minute-scale values unchanged (auto)", {
  x <- c(0.5, 1.2, 10, 30, NA, 45)
  y <- normalize_rt_to_minutes(x, unit = "auto", quiet = TRUE)
  expect_equal(y[!is.na(y)], x[!is.na(x)])
})

test_that("normalize_rt_to_minutes converts seconds > heuristic thresholds", {
  secs <- c(350, 420, 500) # clearly seconds ( > 120 and > 180 95th percentile )
  mins <- normalize_rt_to_minutes(secs, unit = "auto", quiet = TRUE)
  expect_equal(mins, secs / 60)
})

test_that("normalize_rt_to_minutes respects explicit 'seconds' unit", {
  secs <- c(180, 240, 300)
  mins <- normalize_rt_to_minutes(secs, unit = "seconds", quiet = TRUE)
  expect_equal(mins, secs / 60)
})

test_that("normalize_rt_to_minutes respects explicit 'minutes' unit", {
  mins_in <- c(1, 5, 45)
  mins_out <- normalize_rt_to_minutes(mins_in, unit = "minutes", quiet = TRUE)
  expect_equal(mins_out, mins_in)
})

test_that("normalize_rt_to_minutes returns NULL unchanged", {
  expect_null(normalize_rt_to_minutes(NULL, quiet = TRUE))
})

test_that("normalize_rt_to_minutes returns empty numeric unchanged", {
  out <- normalize_rt_to_minutes(numeric(0), quiet = TRUE)
  expect_equal(length(out), 0L)
})

test_that("normalize_rt_to_minutes returns all-NA unchanged", {
  out <- normalize_rt_to_minutes(c(NA_real_, NA_real_), quiet = TRUE)
  expect_true(all(is.na(out)))
})

test_that("normalize_rt_to_minutes coerces character to numeric", {
  out <- normalize_rt_to_minutes(
    c("120", "240"),
    unit = "seconds",
    quiet = TRUE
  )
  expect_equal(out, c(2, 4))
})

test_that("normalize_rt_to_minutes errors on non-numeric non-character", {
  expect_error(
    normalize_rt_to_minutes(list(1, 2), quiet = TRUE),
    "numeric",
    class = "tima_validation_error"
  )
})

test_that("normalize_rt_to_minutes keeps minute-scale runs that start after 2 min", {
  x <- c(2.5, 5.1, 12.3, 18.7, 58.9)
  out <- normalize_rt_to_minutes(x, unit = "auto", quiet = TRUE)
  expect_equal(out, x)
})

test_that("normalize_rt_to_minutes refuses to guess between 1 h in minutes and 4 min in seconds", {
  # Same numbers: a 200 s run in seconds or a 200 min run in minutes.
  run_200 <- c(seq(10, 160, by = 10), 165, 170, 175, 200)
  expect_error(
    normalize_rt_to_minutes(run_200, unit = "auto", quiet = TRUE),
    "rt_unit",
    class = "tima_validation_error"
  )
  expect_error(normalize_rt_to_minutes(c(121, 130, 150), unit = "auto"))
  expect_error(normalize_rt_to_minutes(rep(60.5, 20L), unit = "auto"))
  expect_error(normalize_rt_to_minutes(rep(240, 20L), unit = "auto"))
  expect_equal(
    normalize_rt_to_minutes(run_200, unit = "seconds", quiet = TRUE),
    run_200 / 60
  )
  expect_equal(
    normalize_rt_to_minutes(run_200, unit = "minutes", quiet = TRUE),
    run_200
  )
})

test_that("normalize_rt_to_minutes detects units outside the ambiguous range", {
  expect_equal(
    normalize_rt_to_minutes(rep(60, 20L), unit = "auto"),
    rep(60, 20L)
  )
  expect_equal(
    normalize_rt_to_minutes(rep(240.5, 20L), unit = "auto"),
    rep(240.5, 20L) / 60
  )
  expect_equal(
    normalize_rt_to_minutes(c(NA_real_, 300), unit = "auto", quiet = TRUE),
    c(NA_real_, 5)
  )
  inf_res <- normalize_rt_to_minutes(
    c(1.0, 5.0, Inf, -Inf),
    unit = "auto",
    quiet = TRUE
  )
  expect_equal(inf_res[1:2], c(1.0, 5.0))
  expect_true(is.infinite(inf_res[3]))
})

test_that("normalize_rt_to_minutes logs conversions unless quiet", {
  run_with_logs <- function(expr) {
    rec <- new.env(parent = emptyenv())
    rec$warns <- character(0)
    rec$infos <- character(0)
    testthat::with_mocked_bindings(
      log_warn = function(msg, ...) {
        rec$warns <- c(rec$warns, msg)
        invisible(NULL)
      },
      log_info = function(msg, ...) {
        rec$infos <- c(rec$infos, msg)
        invisible(NULL)
      },
      .package = "tima",
      expr
    )
    rec
  }

  expect_length(
    run_with_logs(normalize_rt_to_minutes(c(60, 120), unit = "seconds"))$infos,
    1L
  )
  expect_length(
    run_with_logs(
      normalize_rt_to_minutes(c(60, 120), unit = "seconds", quiet = TRUE)
    )$infos,
    0L
  )
  logs_na <- run_with_logs(
    normalize_rt_to_minutes(c("1.0", "bad", NA_character_), unit = "minutes")
  )
  expect_true(any(grepl("coercion introduced", logs_na$warns)))
})
