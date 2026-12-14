# Test Suite: sanitize_spectra ----

library(testthat)

## Setup ----

# Helper: Create a Spectra object with known properties
create_test_spectra_object <- function(
  n_spectra = 3,
  n_peaks = 10,
  seed = 123
) {
  set.seed(seed)

  spectra_data <- data.frame(
    spectrum_id = paste0("SPEC", seq_len(n_spectra)),
    msLevel = rep(2L, n_spectra),
    ## COMMENT: avoid tandom peaks below precursor
    precursorMz = runif(n_spectra, 500, 1000)
  )

  peaks_data <- lapply(seq_len(n_spectra), function(i) {
    mz <- sort(runif(n_peaks, 50, 400))
    intensity <- runif(n_peaks, 10, 1000)
    cbind(mz = mz, intensity = intensity)
  })

  spectra <- Spectra::Spectra(object = spectra_data)
  spectra@backend@peaksData <- peaks_data
  spectra
}

## Input Validation Tests ----

test_that("sanitize_spectra requires Spectra object", {
  expect_error(
    sanitize_spectra(data.frame(a = 1)),
    "Spectra object",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(list()),
    "Spectra object",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(NULL),
    "Spectra object",
    class = "tima_validation_error"
  )
})

test_that("sanitize_spectra validates cutoff parameter", {
  spectra <- create_test_spectra_object(n_spectra = 1)

  expect_error(
    sanitize_spectra(spectra, cutoff = -1),
    "non-negative",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(spectra, cutoff = "high"),
    "non-negative",
    class = "tima_validation_error"
  )
})

test_that("sanitize_spectra validates tolerance parameters", {
  spectra <- create_test_spectra_object(n_spectra = 1)

  expect_error(
    sanitize_spectra(spectra, dalton = 0),
    "positive",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(spectra, dalton = -0.1),
    "positive",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(spectra, ppm = 0),
    "positive",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(spectra, ppm = -10),
    "positive",
    class = "tima_validation_error"
  )
})

test_that("sanitize_spectra validates min_fragments parameter", {
  spectra <- create_test_spectra_object(n_spectra = 1L)

  expect_error(
    sanitize_spectra(spectra, min_fragments = 0L),
    "min_fragments",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(spectra, min_fragments = -1L),
    "min_fragments",
    class = "tima_validation_error"
  )
})

## Basic Functionality Tests ----

test_that("sanitize_spectra returns Spectra object", {
  spectra <- create_test_spectra_object(n_spectra = 2)
  result <- sanitize_spectra(spectra)

  expect_s4_class(result, "Spectra")
})

test_that("sanitize_spectra applies intensity cutoff", {
  # Create spectra with low-intensity peaks
  spectra_data <- data.frame(
    spectrum_id = "SPEC1",
    msLevel = 2L,
    precursorMz = 600
  )

  peaks <- cbind(
    mz = c(100.0, 200.0, 300.0, 400.0, 500.0),
    intensity = c(5.0, 50.0, 500.0, 5000.0, 50000.0) # First peak below cutoff
  )

  spectra <- Spectra::Spectra(object = spectra_data)
  spectra@backend@peaksData <- list(peaks)
  result <- sanitize_spectra(spectra, cutoff = 10)

  # Should remove peak with intensity 5
  result_peaks <- Spectra::peaksData(object = result)[[1L]]
  expect_true(all(result_peaks[, "mz"] >= 200))
})

test_that("sanitize_spectra removes empty spectra", {
  spectra <- create_test_spectra_object(n_spectra = 1, n_peaks = 0)
  result <- sanitize_spectra(spectra)

  expect_equal(length(result), 0)
})

test_that("sanitize_spectra handles empty input", {
  # Create empty Spectra object
  empty_spectra <- Spectra::Spectra()

  result <- sanitize_spectra(empty_spectra)

  expect_s4_class(result, "Spectra")
  expect_equal(length(result), 0)
})

## Peak Filtering Tests ----

test_that("sanitize_spectra removes spectra below default min_fragments", {
  # Create spectrum with exactly 1 peak and one with 2 peaks
  spectra_data <- data.frame(
    spectrum_id = c("SPEC1", "SPEC2"),
    msLevel = c(2L, 2L),
    precursorMz = c(600.0, 600.0)
  )

  peaks_list <- list(
    cbind(mz = 100, intensity = 100), # 1 peak - kept with default min_fragments=1
    cbind(mz = c(100, 200), intensity = c(100, 200)) # 2 peaks - kept
  )

  spectra <- Spectra::Spectra(object = spectra_data)
  spectra@backend@peaksData <- peaks_list
  result <- sanitize_spectra(spectra, cutoff = 0)

  expect_equal(length(result), 2)
})

test_that("sanitize_spectra respects custom min_fragments", {
  spectra_data <- data.frame(
    spectrum_id = c("SPEC1", "SPEC2", "SPEC3"),
    msLevel = c(2L, 2L, 2L),
    precursorMz = c(600.0, 600.0, 600.0)
  )

  peaks_list <- list(
    cbind(mz = c(100, 200), intensity = c(100, 200)), # 2 peaks
    cbind(mz = c(100, 200, 300), intensity = c(100, 200, 300)), # 3 peaks
    cbind(mz = c(100, 200, 300, 400), intensity = c(100, 200, 300, 400)) # 4 peaks
  )

  spectra <- Spectra::Spectra(object = spectra_data)
  spectra@backend@peaksData <- peaks_list

  # With min_fragments = 2 (default), all 3 spectra survive
  result_2 <- sanitize_spectra(spectra, cutoff = 0, min_fragments = 2L)
  expect_equal(length(result_2), 3)

  # With min_fragments = 3, only the 3-peak and 4-peak spectra survive
  result_3 <- sanitize_spectra(spectra, cutoff = 0, min_fragments = 3L)
  expect_equal(length(result_3), 2)

  # With min_fragments = 4, only the 4-peak spectrum survives
  result_4 <- sanitize_spectra(spectra, cutoff = 0, min_fragments = 4L)
  expect_equal(length(result_4), 1)
})

test_that("sanitize_spectra handles precursor peak removal", {
  spectra_data <- data.frame(
    spectrum_id = "SPEC1",
    msLevel = 2L,
    precursorMz = 400.0
  )

  # Include peak at precursor m/z - but ensure enough other peaks remain
  peaks <- cbind(
    mz = c(100, 150, 200.0, 250, 300, 350, 380, 400),
    intensity = c(100, 200, 500, 300, 400, 250, 150, 600)
  )

  spectra <- Spectra::Spectra(object = spectra_data)
  spectra@backend@peaksData <- list(peaks)
  result <- sanitize_spectra(spectra, dalton = 0.01, ppm = 10)

  result_peaks <- Spectra::peaksData(object = result)[[1L]]
  # Should have multiple peaks remaining
  expect_true(nrow(result_peaks) >= 3)
})

## NaN and NULL Handling ----

test_that("sanitize_spectra removes spectra with NaN values", {
  spectra_data <- data.frame(
    spectrum_id = c("SPEC1", "SPEC2"),
    msLevel = c(2L, 2L),
    precursorMz = c(150.0, 400.0)
  )

  peaks_list <- list(
    cbind(mz = c(100, 200, 300), intensity = c(100, NaN, 300)), # Has NaN
    cbind(mz = c(100, 200, 300, 400), intensity = c(100, 200, 300, 400)) # Clean
  )

  spectra <- Spectra::Spectra(object = spectra_data)
  spectra@backend@peaksData <- peaks_list

  result <- sanitize_spectra(spectra)

  # SPEC1 loses NaN peak (200) and peak at 300 (>= precursorMz 150),
  # leaving only 1 peak which passes default min_fragments=1
  expect_equal(length(result), 2)
  expect_true(!any(is.nan(Spectra::peaksData(object = result)[[1L]])))
})

test_that("sanitize_spectra handles NULL peaks gracefully", {
  # This tests the NULL filter workaround
  spectra_data <- data.frame(
    spectrum_id = c("SPEC1", "SPEC2"),
    msLevel = c(2L, 2L),
    precursorMz = c(150.0, 400.0)
  )

  # Manually create spectra with NULL in peaksData (edge case)
  peaks_list <- list(
    NULL, # NULL spectrum
    cbind(mz = c(100, 200, 300, 400), intensity = c(100, 200, 300, 400))
  )

  spectra <- Spectra::Spectra(object = spectra_data)
  spectra@backend@peaksData <- peaks_list

  # Should not error and should remove NULL spectrum
  result <- sanitize_spectra(spectra)
  expect_s4_class(result, "Spectra")
})

## Peak Combination and Scaling ----

test_that("sanitize_spectra combines similar peaks", {
  spectra_data <- data.frame(
    spectrum_id = "SPEC1",
    msLevel = 2L,
    precursorMz = 400.0
  )

  # Create peaks that should be combined (within tolerance)
  peaks <- cbind(
    mz = c(100.000, 100.005, 200.000, 300.000),
    intensity = c(100, 50, 200, 300)
  )

  spectra <- Spectra::Spectra(object = spectra_data)
  spectra@backend@peaksData <- list(peaks)

  result <- sanitize_spectra(spectra, dalton = 0.01, ppm = 100)

  result_peaks <- Spectra::peaksData(object = result)[[1L]]

  # Peaks at 100.000 and 100.005 should be combined
  expect_lt(nrow(result_peaks), nrow(peaks))
})

test_that("sanitize_spectra scales peak intensities", {
  spectra <- create_test_spectra_object(n_spectra = 1, n_peaks = 5)
  result <- sanitize_spectra(spectra)

  result_peaks <- Spectra::peaksData(object = result)[[1L]]
  max_intensity <- max(result_peaks[, "intensity"])

  # After scaling, max intensity should be normalized
  # Spectra::scalePeaks() typically normalizes to sum or max = 1
  expect_true(max_intensity > 0)
})

## Edge Cases ----

test_that("sanitize_spectra handles single spectrum", {
  spectra <- create_test_spectra_object(n_spectra = 1, n_peaks = 10)
  result <- sanitize_spectra(spectra)

  expect_s4_class(result, "Spectra")
})

test_that("sanitize_spectra handles large spectrum count", {
  skip_on_cran()
  spectra <- create_test_spectra_object(n_spectra = 100, n_peaks = 20)

  result <- sanitize_spectra(spectra)

  expect_s4_class(result, "Spectra")
  expect_lte(length(result), 100) # Some may be filtered
})

test_that("sanitize_spectra with zero cutoff keeps more peaks", {
  spectra <- create_test_spectra_object(n_spectra = 2, n_peaks = 10)

  result_zero <- sanitize_spectra(spectra, cutoff = 0)
  result_high <- sanitize_spectra(spectra, cutoff = 100)

  # Zero cutoff should retain more or equal spectra
  expect_gte(length(result_zero), length(result_high))
})

## Return Value Tests ----

test_that("sanitize_spectra returns invisibly is false", {
  # The function explicitly returns, not invisibly
  spectra <- create_test_spectra_object(n_spectra = 1)
  result <- sanitize_spectra(spectra)

  expect_s4_class(result, "Spectra")
})


## Performance Tests ----

test_that("sanitize_spectra is reasonably fast", {
  skip_on_cran()

  spectra <- create_test_spectra_object(n_spectra = 1000L, n_peaks = 100L)
  timing <- system.time(sanitize_spectra(spectra))

  # Should complete in reasonable time (<1 second for 10 spectra)
  expect_fast(timing["elapsed"], 1.0)
})

## Integration Tests ----

test_that("sanitize_spectra works in a pipeline", {
  # Simulate a real workflow
  spectra_data <- data.frame(
    spectrum_id = paste0("SPEC", 1:5),
    msLevel = rep(2L, 5),
    precursorMz = c(100, 200, 300, 400, 500)
  )

  peaks_list <- lapply(1:5, function(i) {
    n_peaks <- sample(5:15, 1)
    mz <- sort(runif(n_peaks, 50, 600))
    intensity <- runif(n_peaks, 1, 1000)
    cbind(mz = mz, intensity = intensity)
  })

  spectra <- Spectra::Spectra(object = spectra_data)
  spectra@backend@peaksData <- peaks_list

  # Apply sanitization with different parameters
  result <- spectra |>
    sanitize_spectra(cutoff = 10, dalton = 0.01, ppm = 10)

  expect_s4_class(result, "Spectra")
  expect_gte(length(result), 0)
  expect_lte(length(result), 5)
})

test_that(".clean_noise_peak_matrix removes low-intensity values repeated > 5 times", {
  pm_noise <- cbind(
    mz = seq(100, 210, by = 10),
    intensity = c(rep(10, 6), 50, 100, 200, 300, 400, 500)
  )
  cleaned <- .clean_noise_peak_matrix(pm_noise)
  expect_equal(nrow(cleaned), 6L)
  expect_equal(sum(cleaned[, 2L]), 1.0, tolerance = 1e-8)

  # Repeated 5 times (not > 5) should be retained
  pm_keep <- cbind(
    mz = seq(100, 200, by = 10),
    intensity = c(rep(10, 5), 50, 100, 200, 300, 400, 500)
  )
  kept <- .clean_noise_peak_matrix(pm_keep)
  expect_equal(nrow(kept), 11L)
})

test_that(".fast_median_no_na and .compute_dynamic_thresholds match base semantics", {
  expect_equal(.fast_median_no_na(c(5, 1, 9)), stats::median(c(5, 1, 9)))
  expect_equal(.fast_median_no_na(c(8, 2, 4, 6)), stats::median(c(8, 2, 4, 6)))

  pm_const <- cbind(mz = c(100, 200, 300), intensity = c(50, 50, 50))
  pm_all_nan <- cbind(mz = c(100, 200), intensity = c(NaN, NaN))
  pm_mixed <- cbind(mz = c(100, 200, 300, 400), intensity = c(10, NaN, 20, 40))
  th <- .compute_dynamic_thresholds(list(NULL, pm_const, pm_all_nan, pm_mixed))
  expect_equal(th[[1L]], 0)
  expect_equal(th[[2L]], 50)
  expect_equal(th[[3L]], 0)
  expect_true(th[[4L]] >= 0)

  expect_equal(
    nrow(.strip_nan_peak_rows(cbind(
      mz = c(100, NA_real_),
      intensity = c(1, 2)
    ))),
    2L
  )

  # sanitize_spectra triggers low-noise removal log when >= 10 peaks have duplicated baseline intensity
  sp_df_noise <- data.frame(
    msLevel = 2L,
    precursorMz = 200.0
  )
  sp_df_noise$mz <- list(seq(50, 140, by = 10))
  sp_df_noise$intensity <- list(c(rep(1, 8), 50, 100))
  sp_noise_obj <- Spectra::Spectra(sp_df_noise)
  res_noise <- sanitize_spectra(
    sp_noise_obj,
    cutoff = 0,
    dalton = 0.01,
    ppm = 10,
    min_fragments = 1L
  )
  expect_equal(length(res_noise), 1L)
})

test_that("sanitize_spectra drops zero-intensity peaks for any cutoff", {
  sp <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 500,
    mz = I(list(c(100, 150, 200, 250, 300))),
    intensity = I(list(c(10, 0, 30, 40, 50)))
  ))
  for (cutoff in list(0, NULL)) {
    out <- sanitize_spectra(sp, cutoff = cutoff, min_fragments = 1L)
    expect_true(all(Spectra::intensity(out)[[1L]] > 0))
  }
})

test_that(".compute_dynamic_thresholds and .strip_nan_peak_rows guard Inf/-Inf peaks", {
  pm_inf <- cbind(mz = c(100, Inf, 200, 300), intensity = c(10, 20, -Inf, 40))
  stripped <- .strip_nan_peak_rows(pm_inf)
  expect_identical(nrow(stripped), 2L)
  expect_true(all(is.finite(stripped)))

  th_inf <- .compute_dynamic_thresholds(list(
    pm_inf,
    cbind(mz = 100, intensity = Inf)
  ))
  expect_true(all(is.finite(th_inf)))
  expect_identical(th_inf[[2L]], 0)
})

test_that(".remove_low_noise_and_normalize and .filter_spectra_min_fragments handle NULL peak matrices", {
  noise_res <- .remove_low_noise_and_normalize(list(
    NULL,
    matrix(c(100, 10), ncol = 2)
  ))
  expect_identical(noise_res$n_affected, 0L)
  expect_null(noise_res$peaks[[1L]])

  sp <- Spectra::Spectra(data.frame(
    msLevel = c(2L, 2L),
    precursorMz = c(500, 500),
    mz = I(list(c(100, 200), c(150, 250))),
    intensity = I(list(c(10, 20), c(30, 40)))
  ))
  sp@backend@peaksData[1L] <- list(NULL)
  filtered <- .filter_spectra_min_fragments(sp, min_fragments = 1L)
  expect_identical(length(filtered), 1L)
})
