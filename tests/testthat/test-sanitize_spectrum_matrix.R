# Test Suite: sanitize_spectrum_matrix / is_spectrum_sanitized ----
# Covers the two low-level matrix helpers that guard the C-level GNPS scorer.

library(testthat)

# ---- is_spectrum_sanitized ---------------------------------------------------

test_that("is_spectrum_sanitized returns TRUE for a clean sorted matrix", {
  sp <- cbind(mz = c(100, 150, 200), intensity = c(0.3, 0.5, 0.2))
  expect_true(is_spectrum_sanitized(sp))
})

test_that("is_spectrum_sanitized returns FALSE for NULL and rejects negative mz", {
  expect_false(is_spectrum_sanitized(NULL))
  expect_false(is_spectrum_sanitized(cbind(mz = -1, intensity = 1)))
  out <- sanitize_spectrum_matrix(cbind(mz = c(-5, 100), intensity = c(1, 2)))
  expect_equal(nrow(out), 1L)
  expect_equal(unname(out[1L, "mz"]), 100)
})

test_that("sanitize_spectrum_matrix rejects 0-row single-column matrices", {
  sp1_empty <- matrix(numeric(0L), nrow = 0L, ncol = 1L)
  out <- sanitize_spectrum_matrix(sp1_empty)
  expect_equal(dim(out), c(0L, 2L))
})

test_that("is_spectrum_sanitized returns FALSE for unsorted mz", {
  sp <- cbind(mz = c(200, 100, 150), intensity = c(1, 1, 1))
  expect_false(is_spectrum_sanitized(sp))
})

test_that("is_spectrum_sanitized returns FALSE when mz contains NaN", {
  sp <- cbind(mz = c(100, NaN, 200), intensity = c(1, 1, 1))
  expect_false(is_spectrum_sanitized(sp))
})

test_that("is_spectrum_sanitized returns FALSE when intensity contains NA", {
  sp <- cbind(mz = c(100, 150, 200), intensity = c(1, NA_real_, 1))
  expect_false(is_spectrum_sanitized(sp))
})

test_that("is_spectrum_sanitized returns FALSE for duplicate mz within tolerance", {
  # Two peaks at 100.000 and 100.005 — within dalton=0.01 → duplicate
  sp <- cbind(mz = c(100.000, 100.005, 200.0), intensity = c(0.5, 0.5, 0.1))
  expect_false(is_spectrum_sanitized(sp, tolerance = 0.01, ppm = 0))
})

test_that("is_spectrum_sanitized returns TRUE for single-row matrix", {
  sp <- cbind(mz = 100, intensity = 1)
  expect_true(is_spectrum_sanitized(sp))
})

test_that("is_spectrum_sanitized returns TRUE for 0-row numeric matrix", {
  sp0 <- matrix(numeric(0), nrow = 0L, ncol = 2L)
  expect_true(is_spectrum_sanitized(sp0))
})

test_that("is_spectrum_sanitized rejects non-finite, non-positive, and non-numeric peaks", {
  expect_false(is_spectrum_sanitized(cbind(mz = NA_real_, intensity = 100)))
  expect_false(is_spectrum_sanitized(cbind(mz = 100, intensity = NaN)))
  expect_false(is_spectrum_sanitized(cbind(mz = Inf, intensity = 100)))
  expect_false(is_spectrum_sanitized(cbind(mz = 100, intensity = 0)))
  expect_false(is_spectrum_sanitized(cbind(mz = 100, intensity = -5)))
  expect_false(
    is_spectrum_sanitized(cbind(mz = c(100, Inf), intensity = c(10, 20)))
  )
  expect_false(
    is_spectrum_sanitized(cbind(mz = c(100, 200), intensity = c(0, 10)))
  )
  expect_false(
    is_spectrum_sanitized(cbind(mz = "100", intensity = "10"))
  )
})

test_that("is_spectrum_sanitized returns FALSE for non-matrix", {
  expect_false(is_spectrum_sanitized(data.frame(mz = 1, intensity = 1)))
  expect_false(is_spectrum_sanitized(c(1, 2, 3)))
})

test_that("is_spectrum_sanitized returns FALSE for matrix with < 2 columns", {
  sp <- matrix(c(1, 2, 3), ncol = 1)
  expect_false(is_spectrum_sanitized(sp))
})

test_that("is_spectrum_sanitized never errors or returns NA on garbage input", {
  bad_inputs <- list(list(), TRUE, 42L, matrix(character(0), ncol = 2))
  invisible(vapply(
    X = bad_inputs,
    FUN = function(x) {
      result <- is_spectrum_sanitized(x)
      expect_type(result, "logical")
      expect_false(is.na(result))
      TRUE
    },
    FUN.VALUE = logical(1L)
  ))
})

# ---- sanitize_spectrum_matrix ------------------------------------------------

test_that("sanitize_spectrum_matrix sorts unsorted mz", {
  sp <- cbind(mz = c(300, 100, 200), intensity = c(1, 2, 3))
  out <- sanitize_spectrum_matrix(sp)
  expect_true(!is.unsorted(out[, "mz"]))
  expect_equal(out[, "mz"], c(100, 200, 300))
})

test_that("sanitize_spectrum_matrix removes NaN rows", {
  sp <- cbind(mz = c(100, NaN, 200), intensity = c(1, 1, 1))
  out <- sanitize_spectrum_matrix(sp)
  expect_equal(nrow(out), 2L)
  expect_false(any(is.nan(out)))
})

test_that("sanitize_spectrum_matrix removes zero/negative intensity rows", {
  sp <- cbind(mz = c(100, 150, 200), intensity = c(1, 0, -0.5))
  out <- sanitize_spectrum_matrix(sp)
  expect_equal(nrow(out), 1L)
  expect_equal(out[1, "mz"] |> unname(), 100)
})

test_that("sanitize_spectrum_matrix merges peaks within tolerance", {
  # Two peaks at 100.00 and 100.005 are within dalton=0.01 → must merge
  sp <- cbind(mz = c(100.000, 100.005, 200.0), intensity = c(2, 8, 1))
  out <- sanitize_spectrum_matrix(sp, tolerance = 0.01, ppm = 0)
  expect_equal(nrow(out), 2L)
  # Merged m/z should be intensity-weighted: (100*2 + 100.005*8)/10 = 100.004
  expect_equal(
    out[1, "mz"] |> unname(),
    (100.000 * 2 + 100.005 * 8) / 10,
    tolerance = 1e-9
  )
  # Merged intensity is the sum
  expect_equal(out[1, "intensity"] |> unname(), 10)
})

test_that("sanitize_spectrum_matrix returns 0-row matrix when all peaks invalid", {
  sp <- cbind(mz = c(NaN, NaN), intensity = c(0, 0))
  out <- sanitize_spectrum_matrix(sp)
  expect_equal(nrow(out), 0L)
  expect_equal(ncol(out), 2L)
})

test_that("sanitize_spectrum_matrix passes through already-clean matrix unchanged", {
  sp <- cbind(mz = c(100, 150, 200), intensity = c(0.3, 0.5, 0.2))
  out <- sanitize_spectrum_matrix(sp)
  expect_equal(out, sp)
})

test_that("sanitize_spectrum_matrix returns input for empty or non-matrix", {
  empty <- matrix(numeric(0), ncol = 2)
  expect_equal(sanitize_spectrum_matrix(empty), empty)

  not_matrix <- data.frame(mz = 1)
  expect_equal(sanitize_spectrum_matrix(not_matrix), not_matrix)

  char_mat <- cbind(mz = "100", intensity = "10")
  char_out <- sanitize_spectrum_matrix(char_mat)
  expect_true(is.numeric(char_out))
  expect_equal(dim(char_out), c(0L, 2L))

  bad_single <- cbind(mz = Inf, intensity = 0)
  expect_equal(nrow(sanitize_spectrum_matrix(bad_single)), 0L)
})

# ---- round-trip: sanitize then is_sanitized ----------------------------------

test_that("output of sanitize_spectrum_matrix always passes is_spectrum_sanitized", {
  set.seed(42)
  # Messy: unsorted, NaN, near-duplicate mz, zero intensity
  sp_messy <- cbind(
    mz = c(300, 100, NaN, 100.005, 200, 150),
    intensity = c(0.5, 0.3, 1, 0.2, 0, 0.1)
  )
  out <- sanitize_spectrum_matrix(sp_messy, tolerance = 0.01, ppm = 0)
  if (nrow(out) >= 2L) {
    expect_true(is_spectrum_sanitized(out, tolerance = 0.01, ppm = 0))
  }
})

test_that("is_spectrum_sanitized rejects exact tolerance boundary matching merge rule", {
  sp <- cbind(mz = c(100.0, 100.015625), intensity = c(10, 20))
  expect_false(is_spectrum_sanitized(sp, tolerance = 0.015625, ppm = 0))
  merged <- sanitize_spectrum_matrix(sp, tolerance = 0.015625, ppm = 0)
  expect_equal(nrow(merged), 1L)
  expect_equal(merged[1L, "intensity"] |> unname(), 30)
})

test_that("sanitize_spectrum_matrix and is_spectrum_sanitized apply ppm tolerance", {
  sp <- cbind(mz = c(500.0, 500.005), intensity = c(10, 30))
  # 20 ppm at m/z 500 = 0.01 Da > 0.005 Da diff -> not sanitized, merges to 1 peak
  expect_false(is_spectrum_sanitized(sp, tolerance = 0, ppm = 20))
  merged <- sanitize_spectrum_matrix(sp, tolerance = 0, ppm = 20)
  expect_equal(nrow(merged), 1L)
  expect_equal(merged[1L, "intensity"] |> unname(), 40)
})

test_that("integer-storage spectra fail is_spectrum_sanitized and become double after sanitization", {
  sp_int <- matrix(c(100L, 200L, 10L, 20L), ncol = 2L)
  expect_false(is_spectrum_sanitized(sp_int))
  out <- sanitize_spectrum_matrix(sp_int)
  expect_type(out, "double")
  expect_true(is_spectrum_sanitized(out))

  sp0_int <- matrix(integer(0L), nrow = 0L, ncol = 2L)
  expect_false(is_spectrum_sanitized(sp0_int))
  out0 <- sanitize_spectrum_matrix(sp0_int)
  expect_type(out0, "double")
  expect_true(is_spectrum_sanitized(out0))
})

test_that("sanitize_spectrum_matrix merges to the intensity-weighted m/z and keeps later peaks", {
  sp <- cbind(mz = c(100, 100.005, 200, 300), intensity = c(1, 3, 2, 5))
  out <- sanitize_spectrum_matrix(sp, tolerance = 0.01, ppm = 0)
  # (100 * 1 + 100.005 * 3) / 4 = 100.00375
  expect_equal(unname(out[, "mz"]), c(100.00375, 200, 300))
  expect_equal(unname(out[, "intensity"]), c(4, 2, 5))
})

test_that("sanitize_spectrum_matrix scales the ppm merge tolerance with m/z", {
  sp <- cbind(mz = c(500, 500.008, 1000, 1000.03), intensity = c(1, 1, 2, 2))
  out <- sanitize_spectrum_matrix(sp, tolerance = 0, ppm = 20)
  # 20 ppm is 0.01 at m/z 500 (0.008 apart: merged) and 0.02 at m/z 1000
  # (0.03 apart: kept).
  expect_equal(unname(out[, "mz"]), c(500.004, 1000, 1000.03))
  expect_equal(unname(out[, "intensity"]), c(2, 2, 2))
})
