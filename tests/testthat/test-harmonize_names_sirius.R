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

  small <- replicate(1E4, paste0(sample(1:10, 1), "_name"))
  large <- replicate(1E5, paste0(sample(1:10, 1), "_name"))

  # Repeat enough times to clear Windows ~15ms clock granularity
  time_small <- system.time(
    for (i in seq_len(20L)) {
      harmonize_names_sirius(small)
    }
  )
  time_large <- system.time(
    for (i in seq_len(20L)) {
      harmonize_names_sirius(large)
    }
  )

  # Should scale roughly linearly (within 20x for 10x data)
  ratio <- unname(time_large["elapsed"]) /
    max(unname(time_small["elapsed"]), 1e-2)
  expect_lt(ratio, 20)
})

test_that("harmonize_names_sirius deduplicated fast-path (>256 elements) preserves NA and duplicates", {
  base_vals <- c("1_alpha", "2_beta_gamma", "no_underscore", NA_character_, "")
  large_vec <- rep(base_vals, 60L)
  expected <- sub(".*_", "", large_vec, perl = TRUE)
  expect_identical(harmonize_names_sirius(large_vec), expected)
})
