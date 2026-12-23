# Test Suite: create_edges ----

library(testthat)

## Input Validation ----

test_that("create_edges validates input consistency", {
  frags <- list(create_test_spectrum(), create_test_spectrum())
  precs <- c(200, 300)

  # Mismatched lengths
  expect_error(
    create_edges(
      frags = frags,
      nspecs = 3L, # Wrong count
      precs = precs,
      method = "cosine",
      ms2_tolerance = 0.01,
      ppm_tolerance = 10,
      threshold = 0.5,
      matched_peaks = 1L
    ),
    "length mismatch"
  )

  expect_error(
    create_edges(
      frags = frags,
      nspecs = 2L,
      precs = c(200), # Too few precs
      method = "cosine",
      ms2_tolerance = 0.01,
      ppm_tolerance = 10,
      threshold = 0.5,
      matched_peaks = 1L
    ),
    "length mismatch"
  )
})

test_that("create_edges handles insufficient spectra", {
  # Single spectrum
  result <- create_edges(
    frags = list(create_test_spectrum()),
    nspecs = 1L,
    precs = c(200),
    method = "cosine",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 1L
  )

  expect_s3_class(result, "data.frame")
  expect_true(all(is.na(result[1, ])))
  expect_equal(nrow(result), 1L)

  # Zero spectra
  result <- create_edges(
    frags = list(),
    nspecs = 0L,
    precs = numeric(0),
    method = "cosine",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 1L
  )

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 1L)
})

## Similarity Methods ----

test_that("create_edges works with cosine similarity", {
  # Create similar spectra that should match
  base <- create_test_spectrum(n_peaks = 10)
  frags <- c(list(base), create_similar_spectra(base, n_similar = 2))
  precs <- c(200, 200.1, 200.2)

  result <- create_edges(
    frags = frags,
    nspecs = 3L,
    precs = precs,
    method = "cosine",
    ms2_tolerance = 0.5,
    ppm_tolerance = 50,
    threshold = 0.1, # Low threshold for test
    matched_peaks = 1L
  )

  expect_s3_class(result, "data.frame")
  expect_true("feature_id" %in% colnames(result))
  expect_true("target_id" %in% colnames(result))
  expect_true("score" %in% colnames(result))
  expect_true("matched_peaks" %in% colnames(result))

  # Should have at least some edges
  if (!all(is.na(result$feature_id))) {
    expect_true(all(result$score >= 0.1, na.rm = TRUE))
    expect_true(all(result$matched_peaks >= 1L, na.rm = TRUE))
  }
})

test_that("create_edges works with gnps similarity", {
  frags <- list(
    create_test_spectrum(),
    create_test_spectrum(),
    create_test_spectrum()
  )
  precs <- c(200, 250, 300)

  result <- create_edges(
    frags = frags,
    nspecs = 3L,
    precs = precs,
    method = "gnps",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.0,
    matched_peaks = 0L
  )

  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) >= 1L)
})

test_that("create_edges works with entropy similarity", {
  frags <- list(
    create_test_spectrum(),
    create_test_spectrum()
  )
  precs <- c(200, 250)

  result <- create_edges(
    frags = frags,
    nspecs = 2L,
    precs = precs,
    method = "entropy",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.0,
    matched_peaks = 0L
  )

  expect_s3_class(result, "data.frame")
  # Entropy doesn't return matched_peaks, so they might be 0 or NA
  expect_true("score" %in% colnames(result))
})

## Threshold Filtering ----

test_that("create_edges filters by similarity threshold", {
  # Create very different spectra (low similarity expected)
  frags <- list(
    matrix(
      c(100, 400, 1000, 500, 200, 500),
      ncol = 2,
      dimnames = list(NULL, c("mz", "int"))
    ),
    matrix(
      c(100, 400, 1000, 0, 500, 500),
      ncol = 2,
      dimnames = list(NULL, c("mz", "int"))
    )
  )
  precs <- c(200, 500)

  # High threshold should produce no edges
  result <- create_edges(
    frags = frags,
    nspecs = 2L,
    precs = precs,
    method = "cosine",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.99, # Very high threshold
    matched_peaks = 1L
  )

  expect_s3_class(result, "data.frame")
  # Either no rows or NA values
  if (nrow(result) == 1L) {
    expect_true(all(is.na(result[1, ])))
  }
})

test_that("create_edges filters by matched peaks", {
  frags <- list(
    create_test_spectrum(n_peaks = 20),
    create_test_spectrum(n_peaks = 20)
  )
  precs <- c(200, 250)

  # Require many matched peaks
  result <- create_edges(
    frags = frags,
    nspecs = 2L,
    precs = precs,
    method = "cosine",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.0,
    matched_peaks = 50L # More than available
  )

  expect_s3_class(result, "data.frame")
  # Should have no valid edges
  if (nrow(result) == 1L) {
    expect_true(all(is.na(result[1, ])))
  }
})

## Edge Cases ----

test_that("create_edges scores identical single-peak spectra as 1", {
  frags <- list(
    matrix(c(100, 1000), ncol = 2, dimnames = list(NULL, c("mz", "int"))),
    matrix(c(100, 1000), ncol = 2, dimnames = list(NULL, c("mz", "int")))
  )
  precs <- c(100, 100)

  result <- create_edges(
    frags = frags,
    nspecs = 2L,
    precs = precs,
    method = "cosine",
    ms2_tolerance = 0.5,
    ppm_tolerance = 50,
    threshold = 0.0,
    matched_peaks = 0L
  )

  expect_identical(nrow(result), 1L)
  expect_identical(c(result$feature_id, result$target_id), c(1L, 2L))
  expect_equal(result$score, 1)
  expect_equal(result$matched_peaks, 1)
})

test_that("create_edges scores a pair of empty spectra as 0 with no matched peaks", {
  frags <- list(
    matrix(numeric(0), ncol = 2, dimnames = list(NULL, c("mz", "int"))),
    matrix(numeric(0), ncol = 2, dimnames = list(NULL, c("mz", "int")))
  )
  precs <- c(100, 100)

  result <- create_edges(
    frags = frags,
    nspecs = 2L,
    precs = precs,
    method = "cosine",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.0,
    matched_peaks = 0L
  )
  # threshold = 0 and matched_peaks = 0 are inclusive floors.
  expect_identical(nrow(result), 1L)
  expect_equal(result$score, 0)
  expect_equal(result$matched_peaks, 0)
})

## Performance & Scalability ----

test_that("create_edges handles many spectra efficiently", {
  n_spectra <- 50
  frags <- replicate(n_spectra, create_test_spectrum(), simplify = FALSE)
  precs <- runif(n_spectra, 100, 500)

  start_time <- Sys.time()

  result <- create_edges(
    frags = frags,
    nspecs = n_spectra,
    precs = precs,
    method = "cosine",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 3L
  )

  elapsed <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))

  expect_s3_class(result, "data.frame")
  expect_lt(elapsed, 30) # Should complete in reasonable time
})

## Output Structure ----

test_that("create_edges returns correct column structure", {
  frags <- list(
    create_test_spectrum(),
    create_test_spectrum(),
    create_test_spectrum()
  )
  precs <- c(200, 250, 300)

  result <- create_edges(
    frags = frags,
    nspecs = 3L,
    precs = precs,
    method = "cosine",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.0,
    matched_peaks = 0L
  )

  expect_s3_class(result, "data.frame")
  expect_named(result, c("feature_id", "target_id", "score", "matched_peaks"))

  # Check column types
  if (!all(is.na(result$feature_id))) {
    expect_type(result$feature_id, "integer")
    expect_type(result$target_id, "integer")
    expect_type(result$score, "double")
    expect_type(result$matched_peaks, "integer")
  }
})

test_that("create_edges ensures feature_id < target_id", {
  frags <- list(
    create_test_spectrum(),
    create_test_spectrum(),
    create_test_spectrum()
  )
  precs <- c(200, 250, 300)

  result <- create_edges(
    frags = frags,
    nspecs = 3L,
    precs = precs,
    method = "cosine",
    ms2_tolerance = 0.5,
    ppm_tolerance = 50,
    threshold = 0.0,
    matched_peaks = 0L
  )

  # Filter out NA rows
  valid_rows <- !is.na(result$feature_id)
  if (any(valid_rows)) {
    valid_result <- result[valid_rows, ]
    expect_true(all(valid_result$feature_id < valid_result$target_id))
  }
})

## Integration with create_edges_spectra ----

test_that("create_edges integrates with extract_spectra output", {
  withr::local_dir(new = temp_test_dir("create_edges_integration"))
  paths <- get_default_paths()

  # Ensure clean state - remove any existing spectra file
  if (file.exists(paths$data$source$spectra)) {
    unlink(paths$data$source$spectra, force = TRUE)
  }

  # Stage local spectra fixture
  stage_spectra_mini_fixture(paths$data$source$spectra)

  # Verify fixture was staged
  expect_true(file.exists(paths$data$source$spectra))
  expect_gt(file.size(paths$data$source$spectra), 0)

  # Import spectra first, then extract
  spectra_obj <- import_spectra(paths$data$source$spectra)

  # Check we have spectra loaded
  expect_gt(length(spectra_obj), 0)

  # Extract spectra data
  spectra_data <- extract_spectra(object = spectra_obj)

  # Verify the extraction worked
  expect_s3_class(spectra_data, "data.frame")
  expect_true(nrow(spectra_data) > 0)
})

## Graceful degradation for MS1-only / empty input ----

test_that("create_edges_spectra degrades gracefully on MS1-only MGF", {
  withr::local_dir(new = temp_test_dir("create_edges_ms1"))
  paths <- get_default_paths()

  # Library with one MS2 feature (used internally for polarity filtering etc.)
  lib_mgf <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_test_mgf(
    format_mgf_block(
      pepmass = 200,
      peaks = c("100 50", "150 200", "200 300"),
      title = "Lib_1",
      mslevel = "2",
      extra_headers = "SMILES=CCO",
      trailing_blank = TRUE
    ),
    lib_mgf
  )

  # Query: a pure MS1-only MGF (MSLEVEL=1, no MS2)
  query_mgf <- file.path(paths$data$source$spectra)
  write_test_mgf(
    c(
      format_mgf_block(
        pepmass = "251.0",
        peaks = c("125.5 100", "251 500"),
        title = "peak1",
        mslevel = "1",
        trailing_blank = TRUE
      ),
      format_mgf_block(
        pepmass = "300.0",
        peaks = c("150 100", "300 500"),
        title = "peak2",
        mslevel = "1",
        trailing_blank = TRUE
      )
    ),
    query_mgf
  )

  out_path <- file.path(temp_test_dir("create_edges_ms1"), "out_edges.tsv")

  expect_warning(
    result <- create_edges_spectra(
      input = query_mgf,
      output = out_path,
      method = "cosine"
    ),
    "cannot be annotated by spectral matching|No MS2 spectra were found"
  )

  # No crash, empty output file written, zero rows
  expect_true(file.exists(out_path))
  df <- tidytable::fread(out_path)
  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 0L)
})

test_that("create_edges GNPS path filters by threshold and matched_peaks accurately", {
  sp1 <- cbind(mz = c(50, 100, 150, 200), intensity = c(0.1, 0.2, 0.3, 0.4))
  sp2 <- cbind(mz = c(50, 100, 150, 200), intensity = c(0.1, 0.2, 0.3, 0.4))
  sp3 <- cbind(mz = c(50, 300), intensity = c(0.5, 0.5))

  res_strict <- create_edges(
    frags = list(sp1, sp2, sp3),
    nspecs = 3L,
    precs = c(250, 250, 250),
    method = "gnps",
    ms2_tolerance = 0.02,
    ppm_tolerance = 10,
    threshold = 0.9,
    matched_peaks = 3L,
    assume_sanitized = TRUE
  )

  expect_equal(nrow(res_strict), 1L)
  expect_equal(res_strict$feature_id, 1L)
  expect_equal(res_strict$target_id, 2L)
  expect_equal(res_strict$matched_peaks, 4L)
})

test_that("create_edges validates threshold and matched_peaks boundaries", {
  sp <- create_test_spectrum()
  frags <- list(sp, sp)
  precs <- c(200, 200)

  for (bad_thresh in list(-0.01, 1.01, "0.5", c(0.1, 0.2), Inf, NA_real_)) {
    expect_error(
      create_edges(
        frags = frags,
        nspecs = 2L,
        precs = precs,
        method = "gnps",
        ms2_tolerance = 0.01,
        ppm_tolerance = 10,
        threshold = bad_thresh,
        matched_peaks = 1L
      ),
      class = "tima_validation_error"
    )
  }

  for (bad_mp in list(-1L, "2", c(1L, 2L), Inf, NA_integer_)) {
    expect_error(
      create_edges(
        frags = frags,
        nspecs = 2L,
        precs = precs,
        method = "gnps",
        ms2_tolerance = 0.01,
        ppm_tolerance = 10,
        threshold = 0.1,
        matched_peaks = bad_mp
      ),
      class = "tima_validation_error"
    )
  }
})

test_that("create_edges sanitizes unsorted spectra on-demand and handles NULL thresholds and non-finite GNPS scores", {
  # Unsorted m/z triggers on-demand sanitization when assume_sanitized = FALSE
  unsorted_sp <- cbind(mz = c(200, 100), intensity = c(50, 100))
  sorted_sp <- cbind(mz = c(100, 200), intensity = c(0.6666667, 0.3333333))

  res_san <- create_edges(
    frags = list(unsorted_sp, sorted_sp),
    nspecs = 2L,
    precs = c(250, 250),
    method = "gnps",
    ms2_tolerance = 0.02,
    ppm_tolerance = 10,
    threshold = NULL,
    matched_peaks = NULL,
    assume_sanitized = FALSE
  )
  expect_identical(nrow(res_san), 1L)
  expect_identical(res_san$feature_id, 1L)
  expect_identical(res_san$target_id, 2L)

  # Non-finite / NA scores in GNPS all-pairs wrapper
  local_mocked_bindings(
    gnps_chain_dp_all_pairs_wrapper = function(...) {
      list(
        feature_id = c(1L, 2L),
        target_id = c(3L, 3L),
        score = c(0.85, 0.85),
        matched_peaks = c(3L, 3L),
        bin_counts = c(1, rep(0, 7L), 2, 0)
      )
    }
  )
  res_na <- create_edges(
    frags = list(sorted_sp, sorted_sp, sorted_sp),
    nspecs = 3L,
    precs = c(250, 250, 250),
    method = "gnps",
    ms2_tolerance = 0.02,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 2L,
    assume_sanitized = TRUE
  )
  expect_identical(nrow(res_na), 2L)
})

test_that("create_edges keeps entropy edges under the default matched_peaks filter", {
  frags <- rep(list(create_test_spectrum(seed = 1L)), 3L)
  n_peaks <- nrow(frags[[1L]])
  result <- create_edges(
    frags = frags,
    nspecs = 3L,
    precs = c(200, 250, 300),
    method = "entropy",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.1,
    matched_peaks = 1L
  )
  expect_equal(nrow(result), 3L)
  expect_true(all(result$matched_peaks == n_peaks))
})

test_that("create_edges handles scalar entropy return and skips matched-peak C call below threshold", {
  sp_a <- cbind(mz = c(100, 150), intensity = c(10, 20))
  sp_b <- cbind(mz = c(100, 150), intensity = c(12, 25))
  out <- with_mocked_bindings(
    calculate_similarity = function(...) 0.85,
    create_edges(
      frags = list(sp_a, sp_b),
      nspecs = 2L,
      precs = c(200, 250),
      method = "entropy",
      ms2_tolerance = 0.01,
      ppm_tolerance = 10,
      threshold = 0.5,
      matched_peaks = NULL
    )
  )
  expect_identical(nrow(out), 1L)
  expect_identical(out$score[[1L]], 0.85)
  expect_identical(out$matched_peaks[[1L]], 2L)

  sp_c <- cbind(mz = c(300, 350), intensity = c(10, 20))
  out_below <- with_mocked_bindings(
    gnps_chain_dp_batch_wrapper = function(...) {
      stop("unexpected matched-peaks C call for below-threshold entropy pair")
    },
    create_edges(
      frags = list(sp_a, sp_c),
      nspecs = 2L,
      precs = c(200, 350),
      method = "entropy",
      ms2_tolerance = 0.01,
      ppm_tolerance = 10,
      threshold = 0.5,
      matched_peaks = 1L
    )
  )
  expect_true(all(is.na(out_below$feature_id)))
})

test_that("create_edges sanitizes 1-peak integer-storage spectra before C scoring", {
  sp_int <- matrix(c(150L, 100L), ncol = 2L)
  colnames(sp_int) <- c("mz", "intensity")
  out <- create_edges(
    frags = list(sp_int, sp_int),
    nspecs = 2L,
    precs = c(200, 200),
    method = "gnps",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 1L,
    assume_sanitized = FALSE
  )
  expect_identical(nrow(out), 1L)
  expect_equal(out$score[[1L]], 1.0, tolerance = 1e-12)
  expect_identical(out$matched_peaks[[1L]], 1L)
})

test_that("create_edges handles NULL threshold, integer and 0-row query spectra, and non-numeric entropy fallback", {
  sp_int <- matrix(c(100L, 150L, 50L, 100L), ncol = 2L)
  sp_dbl <- cbind(mz = c(100.0, 150.0), intensity = c(50.0, 100.0))
  out_int <- create_edges(
    frags = list(sp_int, sp_dbl),
    nspecs = 2L,
    precs = c(200, 200),
    method = "entropy",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = NULL,
    matched_peaks = 1L,
    assume_sanitized = TRUE
  )
  expect_identical(nrow(out_int), 1L)
  expect_identical(out_int$matched_peaks[[1L]], 2L)

  sp_empty <- matrix(numeric(0L), ncol = 2L)
  out_empty_q <- create_edges(
    frags = list(sp_empty, sp_dbl),
    nspecs = 2L,
    precs = c(200, 200),
    method = "entropy",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0,
    matched_peaks = 0L,
    assume_sanitized = TRUE
  )
  expect_identical(nrow(out_empty_q), 1L)
  expect_identical(out_empty_q$matched_peaks[[1L]], 0L)

  out_nonnum <- with_mocked_bindings(
    calculate_similarity = function(...) NULL,
    create_edges(
      frags = list(sp_dbl, sp_dbl),
      nspecs = 2L,
      precs = c(200, 200),
      method = "entropy",
      ms2_tolerance = 0.01,
      ppm_tolerance = 10,
      threshold = 0,
      matched_peaks = 0L,
      assume_sanitized = TRUE
    )
  )
  expect_identical(nrow(out_nonnum), 1L)
  expect_identical(out_nonnum$score[[1L]], 0)
})

test_that("create_edges enforces shifted gnps vs cosine dispatch, 1-peak entropy matches, and zero-bin histogram counts", {
  sp_s1 <- cbind(mz = c(100.0, 200.0), intensity = c(100.0, 100.0))
  sp_s2 <- cbind(mz = c(110.0, 210.0), intensity = c(100.0, 100.0))

  edge_gnps <- create_edges(
    frags = list(sp_s1, sp_s2),
    nspecs = 2L,
    precs = c(500.0, 510.0),
    method = "gnps",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 1L,
    assume_sanitized = TRUE
  )
  expect_identical(nrow(edge_gnps), 1L)
  expect_equal(edge_gnps$score[[1L]], 1.0, tolerance = 1e-12)

  edge_cos <- create_edges(
    frags = list(sp_s1, sp_s2),
    nspecs = 2L,
    precs = c(500.0, 510.0),
    method = "cosine",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 1L,
    assume_sanitized = TRUE
  )
  expect_true(all(is.na(edge_cos$feature_id)))

  sp_1pk <- cbind(mz = 100.0, intensity = 100.0)
  edge_1pk <- create_edges(
    frags = list(sp_1pk, sp_1pk),
    nspecs = 2L,
    precs = c(200.0, 200.0),
    method = "entropy",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 1L,
    assume_sanitized = TRUE
  )
  expect_identical(nrow(edge_1pk), 1L)
  expect_identical(edge_1pk$matched_peaks[[1L]], 1L)

  # symmetric = TRUE produces identical scores regardless of spectrum order
  x_asym <- cbind(
    mz = c(100.0107, 100.0258, 100.0420, 100.0563),
    intensity = c(9.34, 39.20, 13.36, 58.57)
  )
  y_asym <- cbind(
    mz = c(100.0184, 100.0299, 100.0492, 100.0621),
    intensity = c(24.77, 72.47, 15.45, 16.13)
  )
  e_xy_asym <- create_edges(
    frags = list(x_asym, y_asym),
    nspecs = 2L,
    precs = c(500.0, 500.0),
    method = "gnps",
    ms2_tolerance = 0.01,
    ppm_tolerance = 0,
    threshold = 0,
    matched_peaks = 0L,
    assume_sanitized = TRUE,
    symmetric = FALSE
  )
  e_yx_asym <- create_edges(
    frags = list(y_asym, x_asym),
    nspecs = 2L,
    precs = c(500.0, 500.0),
    method = "gnps",
    ms2_tolerance = 0.01,
    ppm_tolerance = 0,
    threshold = 0,
    matched_peaks = 0L,
    assume_sanitized = TRUE,
    symmetric = FALSE
  )
  expect_false(isTRUE(all.equal(e_xy_asym$score, e_yx_asym$score)))
  e_xy <- create_edges(
    frags = list(x_asym, y_asym),
    nspecs = 2L,
    precs = c(500.0, 500.0),
    method = "gnps",
    ms2_tolerance = 0.01,
    ppm_tolerance = 0,
    threshold = 0,
    matched_peaks = 0L,
    assume_sanitized = TRUE,
    symmetric = TRUE
  )
  e_yx <- create_edges(
    frags = list(y_asym, x_asym),
    nspecs = 2L,
    precs = c(500.0, 500.0),
    method = "gnps",
    ms2_tolerance = 0.01,
    ppm_tolerance = 0,
    threshold = 0,
    matched_peaks = 0L,
    assume_sanitized = TRUE,
    symmetric = TRUE
  )
  expect_equal(e_xy$score, e_yx$score, tolerance = 1e-12)

  rec <- new.env(parent = emptyenv())
  rec$counts <- NULL
  with_mocked_bindings(
    log_similarity_distribution_counts = function(counts, title) {
      rec$counts <- counts
      invisible(NULL)
    },
    create_edges(
      frags = list(
        cbind(mz = 100.0, intensity = 100.0),
        cbind(mz = 900.0, intensity = 100.0)
      ),
      nspecs = 2L,
      precs = c(200.0, 200.0),
      method = "entropy",
      ms2_tolerance = 0.01,
      ppm_tolerance = 10,
      threshold = 0.5,
      matched_peaks = 1L,
      assume_sanitized = TRUE
    )
  )
  expect_gte(rec$counts[[1L]], 1)
})

## Stage helpers ----

test_that(".create_edges_validate_threshold accepts NULL and [0, 1] only", {
  expect_null(.create_edges_validate_threshold(NULL))
  expect_null(.create_edges_validate_threshold(0))
  expect_null(.create_edges_validate_threshold(1))
  expect_error(
    .create_edges_validate_threshold(1.5),
    "threshold must be NULL",
    class = "tima_validation_error"
  )
  expect_error(
    .create_edges_validate_threshold(c(0.1, 0.2)),
    class = "tima_validation_error"
  )
  expect_error(
    .create_edges_validate_threshold("a"),
    class = "tima_validation_error"
  )
})

test_that(".create_edges_validate_matched_peaks rejects negatives", {
  expect_null(.create_edges_validate_matched_peaks(NULL))
  expect_null(.create_edges_validate_matched_peaks(0L))
  expect_error(
    .create_edges_validate_matched_peaks(-1L),
    "matched_peaks must be NULL",
    class = "tima_validation_error"
  )
  expect_error(
    .create_edges_validate_matched_peaks(Inf),
    class = "tima_validation_error"
  )
})

test_that(".create_edges_validate_lengths reports the three lengths", {
  expect_null(.create_edges_validate_lengths(list(1, 2), c(1, 2), 2L))
  expect_error(
    .create_edges_validate_lengths(list(1, 2), 1, 2L),
    "length mismatch",
    class = "tima_validation_error"
  )
})

test_that(".create_edges_sanitize_frags only touches unsanitized matrices", {
  clean <- cbind(mz = c(100, 200), intensity = c(1, 1))
  messy <- cbind(mz = c(200, 100), intensity = c(1, 1))
  out <- .create_edges_sanitize_frags(
    frags = list(clean, messy, NULL),
    ms2_tolerance = 0.01,
    ppm_tolerance = 10
  )
  expect_identical(out$sanitized, c(FALSE, TRUE, FALSE))
  expect_identical(out$frags[[1L]], clean)
  expect_null(out$frags[[3L]])
  expect_identical(unname(out$frags[[2L]][, 1L]), c(100, 200))

  empty <- .create_edges_sanitize_frags(list(), 0.01, 10)
  expect_identical(empty$sanitized, logical(0L))
  expect_identical(empty$frags, list())
})

test_that(".create_edges_bin_scores uses floor(10 * score) with 1 in bin 10", {
  expect_identical(
    .create_edges_bin_scores(c(0, 0.05, 0.1, 0.55, 0.99, 1, NA, Inf)),
    c(2L, 1L, 0L, 0L, 0L, 1L, 0L, 0L, 0L, 2L)
  )
  expect_identical(.create_edges_bin_scores(numeric(0L)), integer(10L))
})

test_that(".create_edges_filter_query applies threshold then matched peaks", {
  sp <- cbind(mz = 100, intensity = 100)
  frags <- list(sp, sp, sp)
  out <- .create_edges_filter_query(
    i = 1L,
    targets = 2:3,
    sc_vec = c(0.9, 0.2),
    frags = frags,
    na_precs = rep(NA_real_, 3L),
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 1L
  )
  expect_identical(out, list(f = 1L, t = 2L, s = 0.9, m = 1L))

  # Peaks filter removes everything
  none <- .create_edges_filter_query(
    i = 1L,
    targets = 2:3,
    sc_vec = c(0.9, 0.2),
    frags = frags,
    na_precs = rep(NA_real_, 3L),
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = NULL,
    matched_peaks = 2L
  )
  expect_identical(none, list(f = NULL, t = NULL, s = NULL, m = NULL))

  # Non-matrix query: zero matched peaks, kept when no peak filter
  out0 <- .create_edges_filter_query(
    i = 1L,
    targets = 2L,
    sc_vec = 0,
    frags = list(NULL, sp),
    na_precs = rep(NA_real_, 2L),
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = NULL,
    matched_peaks = NULL
  )
  expect_identical(out0, list(f = 1L, t = 2L, s = 0, m = 0L))
})

test_that(".create_edges_query_scores scores identical spectra as 1", {
  sp <- cbind(mz = c(100, 200), intensity = c(50, 100))
  sc <- .create_edges_query_scores(
    i = 1L,
    targets = 2L,
    frags = list(sp, sp),
    precs = c(300, 300),
    method = "entropy",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10
  )
  expect_equal(sc, 1, tolerance = 1e-12)
  expect_identical(
    .create_edges_query_scores(
      1L,
      integer(0L),
      list(sp),
      300,
      "entropy",
      0.01,
      10
    ),
    numeric(0L)
  )
})

test_that(".create_edges_score_pairs_r assembles edges and bin counts", {
  sp <- cbind(mz = 100, intensity = 100)
  far <- cbind(mz = 900, intensity = 100)
  out <- .create_edges_score_pairs_r(
    frags = list(sp, sp, far),
    precs = c(200, 200, 200),
    nspecs = 3L,
    method = "entropy",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 1L
  )
  expect_identical(out$bin_counts, c(2, 0, 0, 0, 0, 0, 0, 0, 0, 1))
  expect_identical(out$f, 1L)
  expect_identical(out$t, 2L)
  expect_equal(out$s, 1, tolerance = 1e-12)
  expect_identical(out$m, 1L)
})

test_that(".create_edges_score_pairs_c returns the C kernel edges", {
  sp <- cbind(mz = c(100, 200), intensity = c(50, 100))
  out <- .create_edges_score_pairs_c(
    frags = list(sp, sp),
    precs = c(300, 300),
    method = "cosine",
    ms2_tolerance = 0.01,
    ppm_tolerance = 10,
    threshold = 0.5,
    matched_peaks = 1L
  )
  expect_identical(out$bin_counts[[10L]], 1)
  expect_identical(sum(out$bin_counts), 1)
  expect_identical(as.integer(out$f), 1L)
  expect_identical(as.integer(out$t), 2L)
  expect_equal(out$s, 1, tolerance = 1e-12)
  expect_identical(as.integer(out$m), 2L)
})

test_that(".create_edges_log_bins names the ten bins", {
  rec <- new.env(parent = emptyenv())
  with_mocked_bindings(
    log_similarity_distribution_counts = function(counts, title) {
      rec$counts <- counts
      invisible(NULL)
    },
    .create_edges_log_bins(c(1, rep(0, 9)))
  )
  expect_identical(names(rec$counts)[c(1L, 10L)], c("[0,0.1)", "[0.9,1]"))
  expect_identical(unname(rec$counts), c(1, rep(0, 9)))
})
