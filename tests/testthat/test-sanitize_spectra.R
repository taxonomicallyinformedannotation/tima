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

  for (bad in list(0L, -1L, 1.5, Inf, 2^31, c(1L, 2L))) {
    expect_error(
      sanitize_spectra(spectra, min_fragments = bad),
      "min_fragments",
      class = "tima_validation_error"
    )
  }
})

test_that("the density cap counts both window boundaries in intensity order", {
  mz <- c(100, 50, 150, seq(245, 1, by = -2))
  ints <- c(1e5, 900, 900, rep(c(10, 50, 70), length.out = length(mz) - 3L))
  major <- ints >= 1000
  accepted <- rep(FALSE, length(mz))
  for (idx in order(-ints, mz)) {
    if (!major[idx] && sum(abs(mz[accepted] - mz[idx]) <= 50) < 10L) {
      accepted[idx] <- TRUE
    }
  }
  expect_identical(
    .apply_minor_window_density_cap(mz, ints, max(ints)),
    major | accepted
  )
})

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

test_that("fragments above a multiply charged precursor are kept", {
  spectra <- Spectra::Spectra(
    data.frame(
      msLevel = 2L,
      precursorMz = c(400, 400, 400, NA),
      precursorCharge = c(1L, 2L, -2L, 2L)
    )
  )
  spectra@backend@peaksData <- rep(
    list(cbind(mz = c(100, 200, 400, 650), intensity = c(100, 200, 600, 300))),
    4L
  )
  result <- sanitize_spectra(spectra, dalton = 0.01, ppm = 10)
  expect_identical(
    lapply(as.list(Spectra::mz(result)), as.numeric),
    list(
      c(100, 200),
      c(100, 200, 650),
      c(100, 200, 650),
      c(100, 200, 400, 650)
    )
  )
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

  # Quantized spectrum (10 equal-intensity peaks) must never be wiped
  pm_flat <- cbind(
    mz = seq(100, 190, by = 10),
    intensity = rep(100, 10)
  )
  cleaned_flat <- .clean_noise_peak_matrix(pm_flat)
  expect_equal(nrow(cleaned_flat), 10L)
  expect_equal(sum(cleaned_flat[, 2L]), 1.0, tolerance = 1e-8)

  # Repeated base peaks equal to max(intensity) must be protected
  pm_base <- cbind(
    mz = seq(100, 190, by = 10),
    intensity = c(10, 20, 30, 40, rep(100, 6))
  )
  cleaned_base <- .clean_noise_peak_matrix(pm_base)
  expect_equal(nrow(cleaned_base), 10L)
  expect_equal(sum(cleaned_base[, 2L]), 1.0, tolerance = 1e-8)
})

test_that(".fast_median_no_na matches base semantics and low-noise cleanup runs", {
  expect_equal(.fast_median_no_na(c(5, 1, 9)), stats::median(c(5, 1, 9)))
  expect_equal(.fast_median_no_na(c(8, 2, 4, 6)), stats::median(c(8, 2, 4, 6)))

  expect_equal(
    nrow(.strip_nan_peak_rows(cbind(
      mz = c(100, NA_real_),
      intensity = c(1, 2)
    ))),
    1L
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

test_that(".strip_nan_peak_rows guards Inf/-Inf peaks and adaptive denoiser handles edge inputs", {
  pm_inf <- cbind(mz = c(100, Inf, 200, 300), intensity = c(10, 20, -Inf, 40))
  stripped <- .strip_nan_peak_rows(pm_inf)
  expect_identical(nrow(stripped), 2L)
  expect_true(all(is.finite(stripped)))

  res_edge <- .apply_ms2_denoising(
    list(NULL, matrix(numeric(0L), ncol = 2L), cbind(mz = 100, intensity = 0)),
    adaptive_noise = TRUE,
    relative_intensity = DEFAULT_MS2_RELATIVE_INTENSITY
  )
  expect_identical(res_edge$n_peaks_removed, 0L)
  expect_null(.estimate_adaptive_noise_mask(
    seq(50, 100, length.out = 10),
    rep(10, 10),
    10
  ))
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

test_that("sanitize_spectra enforces relative_intensity cutoff across intensity scales and disables at 0", {
  sp <- Spectra::Spectra(data.frame(
    spectrum_id = c("QTOF", "Orbitrap"),
    msLevel = c(2L, 2L),
    precursorMz = c(500, 600),
    mz = I(list(c(100, 150, 200), c(110, 160, 210))),
    intensity = I(list(c(5, 300, 1000), c(5e5, 2e7, 1e8)))
  ))

  out_rel <- sanitize_spectra(sp, cutoff = 0, relative_intensity = 0.01)
  expect_identical(nrow(Spectra::peaksData(out_rel)[[1L]]), 2L)
  expect_identical(nrow(Spectra::peaksData(out_rel)[[2L]]), 2L)

  out_dis <- sanitize_spectra(sp, cutoff = 0, relative_intensity = 0)
  expect_identical(nrow(Spectra::peaksData(out_dis)[[1L]]), 3L)
  expect_identical(nrow(Spectra::peaksData(out_dis)[[2L]]), 3L)

  expect_error(
    sanitize_spectra(sp, relative_intensity = 1),
    "relative_intensity",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(sp, relative_intensity = -0.1),
    "relative_intensity",
    class = "tima_validation_error"
  )
})

test_that("sanitize_spectra detects and optionally masks recurring flat electronic artifacts", {
  n_spec <- 25L
  precursors <- seq(150, 870, length.out = n_spec)
  peaks <- lapply(seq_len(n_spec), function(i) {
    mz_real <- c(120 + i * 3.1, 180 + i * 2.7)
    int_real <- c(800, 1200)
    mz_all <- c(53.14, 154.63, mz_real)
    int_all <- c(100 + (i %% 3L), 150 - (i %% 4L), int_real)
    ord <- order(mz_all)
    cbind(mz = mz_all[ord], intensity = int_all[ord])
  })
  # Include a homologous ion only across first 5 close precursors (span < 20 Da)
  for (i in seq_len(5L)) {
    precursors[i] <- 500 + i * 0.5
  }
  sp <- Spectra::Spectra(data.frame(
    spectrum_id = paste0("SP", seq_len(n_spec)),
    msLevel = rep(2L, n_spec),
    precursorMz = precursors
  ))
  sp@backend@peaksData <- peaks

  expect_warning(
    sp_warn <- sanitize_spectra(
      sp,
      cutoff = 0,
      relative_intensity = 0,
      mask_recurring_artifacts = FALSE
    ),
    class = "tima_recurring_artifact_warning"
  )
  art_tbl <- attr(sp_warn, "tima_recurring_artifacts")
  expect_true(is.data.frame(art_tbl))
  expect_true(all(c(53.14, 154.63) %in% round(art_tbl$mz, 2)))
  expect_false(any(art_tbl$masked))
  expect_true(any(abs(Spectra::mz(sp_warn)[[10L]] - 53.14) < 0.01))

  expect_warning(
    sp_masked <- sanitize_spectra(
      sp,
      cutoff = 0,
      relative_intensity = 0,
      mask_recurring_artifacts = TRUE
    ),
    class = "tima_recurring_artifact_warning"
  )
  art_masked <- attr(sp_masked, "tima_recurring_artifacts")
  expect_true(all(art_masked$masked))
  expect_false(any(abs(Spectra::mz(sp_masked)[[10L]] - 53.14) < 0.01))
  expect_false(any(abs(Spectra::mz(sp_masked)[[10L]] - 154.63) < 0.01))

  # Variable-intensity recurring fragment should NOT be flagged as flat artifact
  peaks_var <- lapply(seq_len(n_spec), function(i) {
    cbind(
      mz = c(105.0, 120 + i * 3.1, 180 + i * 2.7),
      intensity = c(50 * (i^2), 800, 1200)
    )
  })
  sp_var <- sp
  sp_var@backend@peaksData <- peaks_var
  expect_no_warning(
    sp_var_clean <- sanitize_spectra(
      sp_var,
      cutoff = 0,
      relative_intensity = 0,
      mask_recurring_artifacts = TRUE
    )
  )
  expect_identical(nrow(attr(sp_var_clean, "tima_recurring_artifacts")), 0L)
})

test_that("adaptive m/z-aware MS2 denoiser removes grass while protecting real peaks", {
  set.seed(2026)

  # 1. Orbitrap flat FT noise (base 1e8, 400 grass peaks around 1e3)
  mz_sig <- c(104.107, 125.0, 184.073, 250.2, 478.3, 496.3, 520.3, 544.3, 600.4)
  int_sig <- c(4e5, 2e5, 1e8, 3e5, 1.5e5, 2.5e5, 8e5, 6e5, 1.8e5)
  mz_noise <- sort(runif(400L, 50, 800))
  int_noise <- 10^rnorm(400L, mean = 3.0, sd = 0.2)
  ord <- order(c(mz_sig, mz_noise))
  sp_orb_flat <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 850.0,
    mz = I(list(c(mz_sig, mz_noise)[ord])),
    intensity = I(list(c(int_sig, int_noise)[ord]))
  ))
  out_null <- sanitize_spectra(sp_orb_flat, cutoff = NULL)
  out_zero <- sanitize_spectra(sp_orb_flat, cutoff = 0.0)
  expect_identical(Spectra::mz(out_null)[[1L]], Spectra::mz(out_zero)[[1L]])
  expect_identical(length(Spectra::mz(out_null)[[1L]]), length(mz_sig))

  # 2. Orbitrap m/z^-0.75 decaying FT noise
  int_decay <- (10^rnorm(400L, mean = 3.6, sd = 0.18)) *
    (mz_noise / 100)^(-0.75)
  int_sig_decay <- c(2e6, 1.2e6, 1e8, 8e5, 3e5, 4e5, 9e5, 7e5, 2e5)
  ord_d <- order(c(mz_sig, mz_noise))
  sp_decay <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 850.0,
    mz = I(list(c(mz_sig, mz_noise)[ord_d])),
    intensity = I(list(c(int_sig_decay, int_decay)[ord_d]))
  ))
  out_decay <- sanitize_spectra(sp_decay, cutoff = 0.0)
  kept_decay <- Spectra::mz(out_decay)[[1L]]
  expect_true(all(mz_sig %in% kept_decay))
  expect_lte(length(kept_decay), length(mz_sig) + 5L)

  # 3. Orbitrap low-SNR (base 5e4, 400 grass peaks around 1e3): the grass above
  #    1% of the base peak could as well be fragments
  mz_lo <- c(100.05, 150.08, 220.12, 310.18)
  int_lo <- c(1.2e4, 5e4, 8e3, 6e3)
  ord_lo <- order(c(mz_lo, mz_noise))
  sp_lo <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 450.0,
    mz = I(list(c(mz_lo, mz_noise)[ord_lo])),
    intensity = I(list(c(int_lo, int_noise)[ord_lo]))
  ))
  out_lo <- sanitize_spectra(sp_lo, cutoff = 0.0)
  all_lo <- sanitize_spectra(sp_lo, cutoff = 0.0, adaptive_noise = FALSE)
  is_major <- Spectra::intensity(all_lo)[[1L]] >=
    0.01 * max(Spectra::intensity(all_lo)[[1L]])
  expect_false(all(is_major))
  expect_identical(
    Spectra::mz(out_lo)[[1L]],
    Spectra::mz(all_lo)[[1L]][is_major]
  )

  # 4. Weak Q-TOF grass (0.1%-1% of base peak)
  mz_q <- c(70.06, 95.08, 120.08, 165.05, 210.12, 280.15)
  int_q <- c(500, 1200, 5000, 2500, 800, 400)
  mz_qg <- sort(runif(300L, 50, 350))
  int_qg <- 10^rnorm(300L, mean = log10(15), sd = 0.15)
  ord_q <- order(c(mz_q, mz_qg))
  sp_q <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 400.0,
    mz = I(list(c(mz_q, mz_qg)[ord_q])),
    intensity = I(list(c(int_q, int_qg)[ord_q]))
  ))
  out_q <- sanitize_spectra(sp_q, cutoff = 0.0)
  expect_identical(length(Spectra::mz(out_q)[[1L]]), length(mz_q))

  # 5. Quantized TOF grass (constant baseline)
  mz_t <- seq(80, 290, by = 30)
  int_t <- c(50, 100, 500, 200, 80, 150, 300, 60)
  mz_tg <- seq(50.5, 348.5, length.out = 150L)
  int_tg <- rep(10, 150L)
  ord_t <- order(c(mz_t, mz_tg))
  sp_t <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 400.0,
    mz = I(list(c(mz_t, mz_tg)[ord_t])),
    intensity = I(list(c(int_t, int_tg)[ord_t]))
  ))
  out_t <- sanitize_spectra(sp_t, cutoff = 0.0)
  expect_identical(length(Spectra::mz(out_t)[[1L]]), length(mz_t))

  # 6. Clean 60-peak flavonoid retains all peaks (no false clipping)
  mz_flav <- seq(60, 414, by = 6)
  int_flav <- 10^seq(log10(2e2), log10(1e6), length.out = 60L)
  sp_flav <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 500.0,
    mz = I(list(mz_flav)),
    intensity = I(list(int_flav))
  ))
  out_flav <- sanitize_spectra(sp_flav, cutoff = 0.0)
  expect_identical(length(Spectra::mz(out_flav)[[1L]]), 60L)

  # Many weak fragments right above the detection limit are not grass either
  int_weak <- 10^qexp(ppoints(60L), rate = 2)
  sp_weak <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 500.0,
    mz = I(list(mz_flav)),
    intensity = I(list(int_weak))
  ))
  out_weak <- sanitize_spectra(sp_weak, cutoff = 0.0)
  expect_identical(
    length(Spectra::mz(out_weak)[[1L]]),
    sum(int_weak >= 0.01 * max(int_weak))
  )

  # 7. Bimodal grass + local +/-50 Da density cap protects >= 1% major peaks
  mz_cap <- c(100, 150, 200, seq(110, 190, length.out = 60L))
  int_cap <- c(1e5, 5e4, 2e4, seq(100, 900, length.out = 60L))
  cap_keep <- .apply_minor_window_density_cap(mz_cap, int_cap, max_int = 1e5)
  expect_true(all(cap_keep[1:3]))
  expect_lt(sum(cap_keep), length(mz_cap))

  # 8. Opt-out adaptive_noise = FALSE preserves grass when relative_intensity = 0
  #    (a few random grass peaks may fall inside the 0.05 Da FT-artifact window)
  out_off <- sanitize_spectra(
    sp_orb_flat,
    cutoff = 0.0,
    relative_intensity = 0,
    adaptive_noise = FALSE
  )
  expect_gt(length(Spectra::mz(out_off)[[1L]]), 350L)

  # 9. Default relative_intensity = 0.0001 drops peaks < 0.01% of base peak even with adaptive_noise = FALSE
  sp_floor <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 500.0,
    mz = I(list(c(100, 150, 200, 250))),
    intensity = I(list(c(0.5, 5, 50, 1e4)))
  ))
  out_floor <- sanitize_spectra(sp_floor, cutoff = 0.0, adaptive_noise = FALSE)
  expect_identical(Spectra::mz(out_floor)[[1L]], c(150, 200, 250))

  # 10. Invalid adaptive_noise errors loudly
  expect_error(
    sanitize_spectra(sp_floor, adaptive_noise = "yes"),
    "adaptive_noise",
    class = "tima_validation_error"
  )

  # 11. .strip_nan_peak_rows strips NA_real_, NaN, and Inf rows
  pm <- cbind(
    mz = c(100, NA_real_, 200, NaN, 300, Inf),
    intensity = c(10, 20, NA_real_, 30, -Inf, 40)
  )
  cleaned <- .strip_nan_peak_rows(pm)
  expect_identical(cleaned, cbind(mz = 100, intensity = 10))

  # 12. Non-finite or non-scalar cutoff / dalton / ppm rejected
  expect_error(
    sanitize_spectra(sp_floor, cutoff = NA_real_),
    "cutoff",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(sp_floor, cutoff = c(0, 1)),
    "cutoff",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(sp_floor, dalton = Inf),
    "tolerance",
    class = "tima_validation_error"
  )
  expect_error(
    sanitize_spectra(sp_floor, ppm = NA_real_),
    "tolerance",
    class = "tima_validation_error"
  )
})

test_that("sanitize_spectra validates artifact parameters and handles boundary rejections", {
  sp_min <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 300.0,
    mz = I(list(c(100.0, 150.0))),
    intensity = I(list(c(50.0, 100.0)))
  ))

  for (bad_prev in list(0, 1.5, NA_real_, "bad")) {
    expect_error(
      sanitize_spectra(sp_min, artifact_min_prevalence = bad_prev),
      "artifact_min_prevalence",
      class = "tima_validation_error"
    )
  }
  for (bad_sp in list(0L, NA_integer_, 1.5, Inf, 2^31, c(1L, 2L))) {
    expect_error(
      sanitize_spectra(sp_min, artifact_min_spectra = bad_sp),
      "artifact_min_spectra",
      class = "tima_validation_error"
    )
  }
  for (bad_mad in list(-0.1, NA_real_)) {
    expect_error(
      sanitize_spectra(sp_min, artifact_max_rel_mad = bad_mad),
      "artifact_max_rel_mad",
      class = "tima_validation_error"
    )
  }
  for (bad_span in list(-1, NA_real_)) {
    expect_error(
      sanitize_spectra(sp_min, artifact_min_precursor_span = bad_span),
      "artifact_min_precursor_span",
      class = "tima_validation_error"
    )
  }

  # Legal boundary values succeed.
  expect_no_error(sanitize_spectra(
    sp_min,
    artifact_min_prevalence = 1,
    artifact_min_spectra = 1L,
    artifact_max_rel_mad = 0,
    artifact_min_precursor_span = 0
  ))

  # Adaptive noise mask returns NULL for high flat baseline (>10% max) or uniform peaks.
  mz25 <- seq(60, 300, length.out = 25L)
  expect_null(.estimate_adaptive_noise_mask(mz25, rep(100, 25L), 100))
  expect_null(.estimate_adaptive_noise_mask(mz25, c(rep(50, 24L), 100), 100))
  # Spread baseline passing all guards where no peak exceeds cut_off -> NULL.
  y_all_base <- c(
    seq(-0.6, -0.05, length.out = 12L),
    0.0,
    rep(0.29, 10L),
    1.01,
    1.01
  )
  ints_all_base <- 10^y_all_base
  expect_null(.estimate_adaptive_noise_mask(
    mz25,
    ints_all_base,
    max(ints_all_base)
  ))

  # .detect_and_mask_recurring_artifacts early exits and cluster rejection filters.
  res_null <- .detect_and_mask_recurring_artifacts(
    sp_min,
    dalton = 0.01,
    ppm = 10,
    min_prevalence = NULL,
    min_spectra = 1L,
    max_rel_mad = 0.5,
    min_precursor_span = 0,
    mask = TRUE
  )
  expect_identical(nrow(res_null$artifacts), 0L)

  sp_one <- Spectra::Spectra(data.frame(
    msLevel = 2L,
    precursorMz = 300.0,
    mz = I(list(100.0)),
    intensity = I(list(50.0))
  ))
  expect_identical(
    nrow(
      .detect_and_mask_recurring_artifacts(
        sp_one,
        dalton = 0.01,
        ppm = 10,
        min_prevalence = 0.5,
        min_spectra = 1L,
        max_rel_mad = 0.5,
        min_precursor_span = 0,
        mask = FALSE
      )$artifacts
    ),
    0L
  )

  # Disjoint peaks -> no candidate groups.
  sp_disjoint <- Spectra::Spectra(data.frame(
    msLevel = c(2L, 2L, 2L),
    precursorMz = c(200, 300, 400),
    mz = I(list(100.0, 200.0, 300.0)),
    intensity = I(list(50.0, 50.0, 50.0))
  ))
  expect_identical(
    nrow(
      .detect_and_mask_recurring_artifacts(
        sp_disjoint,
        dalton = 0.01,
        ppm = 10,
        min_prevalence = 0.5,
        min_spectra = 2L,
        max_rel_mad = 0.5,
        min_precursor_span = 0,
        mask = FALSE
      )$artifacts
    ),
    0L
  )

  # Duplicate nearby peaks in one spectrum inflate grp_counts without prevalence.
  sp_dup_one <- Spectra::Spectra(data.frame(
    msLevel = c(2L, 2L, 2L, 2L),
    precursorMz = c(200, 300, 400, 500),
    mz = I(list(c(100.0, 100.001, 100.002), 200.0, 300.0, 400.0)),
    intensity = I(list(c(50, 50, 50), 50, 50, 50))
  ))
  expect_identical(
    nrow(
      .detect_and_mask_recurring_artifacts(
        sp_dup_one,
        dalton = 0.01,
        ppm = 0,
        min_prevalence = 0.5,
        min_spectra = 2L,
        max_rel_mad = 0.5,
        min_precursor_span = 0,
        mask = FALSE
      )$artifacts
    ),
    0L
  )

  # Chained peaks whose MAD exceeds mz_tol are rejected.
  sp_chain <- Spectra::Spectra(data.frame(
    msLevel = rep(2L, 5L),
    precursorMz = seq(200, 600, by = 100),
    mz = I(list(100.000, 100.009, 100.018, 100.027, 100.036)),
    intensity = I(list(50, 50, 50, 50, 50))
  ))
  expect_identical(
    nrow(
      .detect_and_mask_recurring_artifacts(
        sp_chain,
        dalton = 0.01,
        ppm = 0,
        min_prevalence = 0.8,
        min_spectra = 2L,
        max_rel_mad = 0.5,
        min_precursor_span = 0,
        mask = FALSE
      )$artifacts
    ),
    0L
  )

  # Zero median intensity cluster is rejected.
  sp_zero <- Spectra::Spectra(data.frame(
    msLevel = c(2L, 2L),
    precursorMz = c(200, 400),
    mz = I(list(100.0, 100.0)),
    intensity = I(list(0.0, 0.0))
  ))
  expect_identical(
    nrow(
      .detect_and_mask_recurring_artifacts(
        sp_zero,
        dalton = 0.01,
        ppm = 0,
        min_prevalence = 0.5,
        min_spectra = 2L,
        max_rel_mad = 0.5,
        min_precursor_span = 0,
        mask = FALSE
      )$artifacts
    ),
    0L
  )

  # Narrow precursor span below min_precursor_span is rejected.
  sp_narrow <- Spectra::Spectra(data.frame(
    msLevel = c(2L, 2L),
    precursorMz = c(300.0, 301.0),
    mz = I(list(100.0, 100.0)),
    intensity = I(list(50.0, 50.0))
  ))
  expect_identical(
    nrow(
      .detect_and_mask_recurring_artifacts(
        sp_narrow,
        dalton = 0.01,
        ppm = 0,
        min_prevalence = 0.5,
        min_spectra = 2L,
        max_rel_mad = 0.5,
        min_precursor_span = 10,
        mask = FALSE
      )$artifacts
    ),
    0L
  )

  # Exact boundary: prev == min_prevalence and prec_span == min_precursor_span is kept.
  sp_exact <- Spectra::Spectra(data.frame(
    msLevel = c(2L, 2L, 2L, 2L),
    precursorMz = c(300.0, 310.0, 400.0, 500.0),
    mz = I(list(100.0, 100.0, 200.0, 300.0)),
    intensity = I(list(50.0, 50.0, 50.0, 50.0))
  ))
  exact_res <- .detect_and_mask_recurring_artifacts(
    sp_exact,
    dalton = 0.01,
    ppm = 0,
    min_prevalence = 0.5,
    min_spectra = 2L,
    max_rel_mad = 0.5,
    min_precursor_span = 10,
    mask = FALSE
  )
  expect_identical(nrow(exact_res$artifacts), 1L)
  expect_equal(exact_res$artifacts$prevalence, 0.5)
  expect_equal(exact_res$artifacts$precursor_span, 10.0)
})
