test_that("harmonize_names_sirius requires input", {
  expect_error(
    harmonize_names_sirius(),
    "must be provided",
    class = "tima_validation_error"
  )
})

test_that("harmonize_names_sirius handles NULL", {
  expect_error(
    harmonize_names_sirius(NULL),
    "must be provided",
    class = "tima_validation_error"
  )
})

test_that("harmonize_names_sirius handles non-character input", {
  expect_identical(harmonize_names_sirius(123), "123")
  expect_identical(harmonize_names_sirius(TRUE), "TRUE")
})

test_that("SIRIUS names retain the field after the last underscore", {
  expect_identical(
    harmonize_names_sirius(c(
      "1_compound_name",
      "2_3_id",
      "score",
      "feature_id",
      "_value",
      "name_",
      "",
      "__",
      "2_molecularFormula",
      "1_UPPERCASE",
      "1_m1",
      "11_medianAbsoluteMassErrorFragmentPeaks(ppm)",
      "1_name@test.value-id"
    )),
    c(
      "name",
      "id",
      "score",
      "id",
      "value",
      "",
      "",
      "",
      "molecularFormula",
      "UPPERCASE",
      "m1",
      "medianAbsoluteMassErrorFragmentPeaks(ppm)",
      "name@test.value-id"
    )
  )
})

test_that("harmonize_names_sirius handles very long names", {
  long_name <- paste0("1_", paste(rep("name", 100), collapse = "_"))
  result <- harmonize_names_sirius(long_name)
  expect_equal(result, "name")
})

test_that("harmonize_names_sirius is reasonably fast", {
  timing <- system.time(replicate(
    n = 1000L,
    expr = harmonize_names_sirius("1_compound_name")
  ))

  expect_fast(timing["elapsed"], 0.05)
})

test_that("harmonize_names_sirius scales linearly", {
  skip_on_cran()

  small <- rep(paste0(1:10, "_name"), 1000L)
  large <- rep(small, 10L)

  # Time the same mix of names above the Windows clock resolution. A
  # single cold allocation can dominate the first large measurement.
  elapsed <- function(x) {
    timing <- system.time(
      for (i in seq_len(100L)) {
        harmonize_names_sirius(x)
      }
    )
    timing[["elapsed"]]
  }
  ratio <- stats::median(replicate(3L, {
    small_time <- elapsed(small)
    elapsed(large) / max(small_time, 0.01)
  }))
  expect_lt(ratio, 20)
})

test_that("harmonize_names_sirius deduplicated fast-path (>256 elements) preserves NA and duplicates", {
  base_vals <- c("1_alpha", "2_beta_gamma", "no_underscore", NA_character_, "")
  large_vec <- rep(base_vals, 60L)
  expected <- sub(".*_", "", large_vec, perl = TRUE)
  expect_identical(harmonize_names_sirius(large_vec), expected)
})
