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

test_that("normalize_rt_to_minutes: all RT > 120 triggers seconds detection", {
  x <- c(121, 130, 150)
  out <- normalize_rt_to_minutes(x, unit = "auto", quiet = TRUE)
  expect_equal(out, x / 60)
})

test_that("normalize_rt_to_minutes: max > 180 triggers seconds detection", {
  # max = 200 > 180 → should be treated as seconds
  x <- c(50, 100, 200)
  out <- normalize_rt_to_minutes(x, unit = "auto", quiet = TRUE)
  expect_equal(out, x / 60)
  out_loud <- normalize_rt_to_minutes(x, unit = "seconds", quiet = FALSE)
  expect_equal(out_loud, x / 60)
})

test_that("normalize_rt_to_minutes handles short 200 s runs with explicit units and warns in auto ambiguous zone", {
  # Short UHPLC run in seconds where max = 200 s but q95 = 176.25 <= 180
  run_200s <- c(seq(10, 160, by = 10), 165, 170, 175, 200)
  expect_equal(
    normalize_rt_to_minutes(run_200s, unit = "seconds", quiet = TRUE),
    run_200s / 60
  )
  expect_equal(
    normalize_rt_to_minutes(run_200s, unit = "minutes", quiet = TRUE),
    run_200s
  )

  capture_warns <- function(expr) {
    rec <- new.env(parent = emptyenv())
    rec$warns <- character(0)
    res <- testthat::with_mocked_bindings(
      log_warn = function(msg, ...) {
        args <- list(...)
        formatted <- if (length(args) > 0L) {
          do.call(sprintf, c(list(msg), args))
        } else {
          msg
        }
        rec$warns <- c(rec$warns, formatted)
        invisible(NULL)
      },
      .package = "tima",
      expr
    )
    list(res = res, warns = rec$warns)
  }

  # q95 in (60, 180] -> ambiguous zone, treated as minutes, warns
  w_ambig_min <- capture_warns(
    normalize_rt_to_minutes(run_200s, unit = "auto", quiet = FALSE)
  )
  expect_equal(w_ambig_min$res, run_200s)
  expect_true(any(grepl("ambiguous range", w_ambig_min$warns, fixed = TRUE)))
  expect_true(any(grepl("rt_unit", w_ambig_min$warns, fixed = TRUE)))
  expect_true(any(grepl("minutes", w_ambig_min$warns, fixed = TRUE)))

  # q95 in (180, 240] -> ambiguous zone, treated as seconds, warns
  w_ambig_sec <- capture_warns(
    normalize_rt_to_minutes(
      c(20, 100, 180, 200, 220),
      unit = "auto",
      quiet = FALSE
    )
  )
  expect_equal(w_ambig_sec$res, c(20, 100, 180, 200, 220) / 60)
  expect_true(any(grepl("ambiguous range", w_ambig_sec$warns, fixed = TRUE)))
  expect_true(any(grepl("seconds", w_ambig_sec$warns, fixed = TRUE)))

  # No warning outside (60, 240], with explicit units, or when quiet = TRUE
  expect_length(
    capture_warns(
      normalize_rt_to_minutes(c(1, 5, 10, 20, 30), unit = "auto", quiet = FALSE)
    )$warns,
    0L
  )
  expect_length(
    capture_warns(
      normalize_rt_to_minutes(
        c(50, 150, 300, 400),
        unit = "auto",
        quiet = FALSE
      )
    )$warns,
    0L
  )
  expect_length(
    capture_warns(
      normalize_rt_to_minutes(run_200s, unit = "seconds", quiet = FALSE)
    )$warns,
    0L
  )
  expect_length(
    capture_warns(
      normalize_rt_to_minutes(run_200s, unit = "minutes", quiet = FALSE)
    )$warns,
    0L
  )
  expect_length(
    capture_warns(
      normalize_rt_to_minutes(run_200s, unit = "auto", quiet = TRUE)
    )$warns,
    0L
  )
})

test_that("normalize_rt_to_minutes enforces exact boundaries, singletons, and quiet logging", {
  expect_equal(
    normalize_rt_to_minutes(300, unit = "auto", quiet = TRUE),
    5
  )
  expect_equal(
    normalize_rt_to_minutes(c(NA_real_, 300), unit = "auto", quiet = TRUE),
    c(NA_real_, 5)
  )
  expect_equal(
    normalize_rt_to_minutes(c(120, 150), unit = "auto", quiet = TRUE),
    c(120, 150)
  )
  q95_over_180 <- c(10, rep(180.5, 20L))
  expect_equal(
    normalize_rt_to_minutes(q95_over_180, unit = "auto", quiet = TRUE),
    q95_over_180 / 60
  )

  run_with_logs <- function(expr) {
    rec <- new.env(parent = emptyenv())
    rec$warns <- character(0)
    rec$debugs <- character(0)
    rec$infos <- character(0)
    testthat::with_mocked_bindings(
      log_warn = function(msg, ...) {
        rec$warns <- c(rec$warns, msg)
        invisible(NULL)
      },
      log_debug = function(msg, ...) {
        rec$debugs <- c(rec$debugs, msg)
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
    run_with_logs(
      normalize_rt_to_minutes(rep(60, 20L), unit = "auto", quiet = FALSE)
    )$warns,
    0L
  )
  expect_length(
    run_with_logs(
      normalize_rt_to_minutes(rep(60.5, 20L), unit = "auto", quiet = FALSE)
    )$warns,
    1L
  )
  expect_length(
    run_with_logs(
      normalize_rt_to_minutes(rep(240, 20L), unit = "auto", quiet = FALSE)
    )$warns,
    1L
  )
  expect_length(
    run_with_logs(
      normalize_rt_to_minutes(rep(240.5, 20L), unit = "auto", quiet = FALSE)
    )$warns,
    0L
  )

  logs_loud <- run_with_logs(
    normalize_rt_to_minutes(c(60, 120), unit = "seconds", quiet = FALSE)
  )
  expect_gte(length(logs_loud$debugs), 1L)
  expect_gte(length(logs_loud$infos), 1L)

  logs_quiet <- run_with_logs(
    normalize_rt_to_minutes(c(60, 120), unit = "seconds", quiet = TRUE)
  )
  expect_length(logs_quiet$debugs, 0L)
  expect_length(logs_quiet$infos, 0L)

  logs_default_warn <- run_with_logs(
    normalize_rt_to_minutes(rep(100, 20L), unit = "auto")
  )
  expect_length(logs_default_warn$warns, 1L)

  logs_default_sec <- run_with_logs(
    normalize_rt_to_minutes(c(60, 120), unit = "seconds")
  )
  expect_gte(length(logs_default_sec$debugs), 1L)
  expect_gte(length(logs_default_sec$infos), 1L)

  # Inf/-Inf ignored during auto-detection; character coercion warns on new NAs
  inf_res <- normalize_rt_to_minutes(
    c(1.0, 5.0, Inf, -Inf),
    unit = "auto",
    quiet = TRUE
  )
  expect_equal(inf_res[1:2], c(1.0, 5.0))
  expect_true(is.infinite(inf_res[3]))

  logs_na <- run_with_logs(
    normalize_rt_to_minutes(c("1.0", "bad", NA_character_), unit = "minutes")
  )
  expect_true(any(grepl("coercion introduced", logs_na$warns)))
})
