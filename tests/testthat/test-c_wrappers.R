# Test Suite: c_wrappers ----

library(testthat)

# Use clean, sorted spectra matrices to satisfy C-wrapper preconditions.
sp_a <- cbind(mz = c(100.000, 150.000, 200.000), intensity = c(100, 50, 25))
sp_b <- cbind(mz = c(100.005, 149.995, 300.000), intensity = c(90, 45, 10))
pmz <- 500.0

test_that("gnps_wrapper returns numeric score, match count, forward and reverse", {
  res <- gnps_wrapper(sp_a, sp_b)
  expect_type(res, "double")
  expect_length(res, 4L)
  expect_true(is.finite(res[1L]))
  expect_true(is.finite(res[2L]))
  expect_gte(res[1L], 0)
  expect_lte(res[1L], 1)
  expect_gte(res[2L], 0)
  expect_gte(res[3L], 0)
  expect_lte(res[3L], 1)
  expect_gte(res[4L], 0)
  expect_lte(res[4L], 1)
})

test_that("gnps_wrapper gives maximal similarity for identical spectra", {
  res <- gnps_wrapper(sp_a, sp_a)
  expect_equal(res[1L], 1.0, tolerance = 1e-6)
  expect_gte(res[2L], 1)
})

test_that("join_gnps_wrapper returns paired index vectors", {
  res <- join_gnps_wrapper(
    x = sp_a[, 1L],
    y = sp_b[, 1L],
    xPrecursorMz = pmz,
    yPrecursorMz = pmz,
    tolerance = 0.01,
    ppm = 10
  )

  expect_type(res, "list")
  expect_length(res, 2L)
  expect_type(res[[1L]], "integer")
  expect_type(res[[2L]], "integer")
  expect_equal(length(res[[1L]]), length(res[[2L]]))
})

test_that("gnps_chain_dp_wrapper returns score only by default", {
  score <- gnps_chain_dp_wrapper(
    x = sp_a,
    y = sp_b,
    xPrecursorMz = pmz,
    yPrecursorMz = pmz,
    tolerance = 0.01,
    ppm = 10,
    matchedPeaksCount = FALSE
  )

  expect_type(score, "double")
  expect_length(score, 1L)
  expect_gte(score, 0)
  expect_lte(score, 1)
})

test_that("gnps_chain_dp_wrapper returns score, matches, forward and reverse when requested", {
  res <- gnps_chain_dp_wrapper(
    x = sp_a,
    y = sp_b,
    xPrecursorMz = pmz,
    yPrecursorMz = pmz,
    tolerance = 0.01,
    ppm = 10,
    matchedPeaksCount = TRUE
  )

  expect_type(res, "double")
  expect_length(res, 4L)
  expect_gte(res[1L], 0)
  expect_lte(res[1L], 1)
  expect_gte(res[2L], 0)
  # forward >= score (uses matched library only, so unmatched lib doesn't dilute)
  expect_gte(res[3L], res[1L] - 1e-12)
  expect_lte(res[3L], 1)
  # reverse >= score (uses matched query only, so unmatched query doesn't dilute)
  expect_gte(res[4L], res[1L] - 1e-12)
  expect_lte(res[4L], 1)
})

test_that("gnps_chain_dp_wrapper gives maximal similarity for identical spectra", {
  score <- gnps_chain_dp_wrapper(
    x = sp_a,
    y = sp_a,
    xPrecursorMz = pmz,
    yPrecursorMz = pmz,
    tolerance = 0.01,
    ppm = 10,
    matchedPeaksCount = FALSE
  )

  expect_equal(score, 1.0, tolerance = 1e-6)
})

test_that("join_gnps_wrapper returns no pairs for non-overlapping masses", {
  res <- join_gnps_wrapper(
    x = c(100, 200),
    y = c(1000, 2000),
    xPrecursorMz = 500,
    yPrecursorMz = 500,
    tolerance = 0.001,
    ppm = 1
  )

  # Outer-join semantics: unmatched peaks are retained with NA counterpart.
  expect_equal(length(res[[1L]]), 4L)
  expect_equal(length(res[[2L]]), 4L)
  expect_equal(sum(is.na(res[[1L]])), 2L)
  expect_equal(sum(is.na(res[[2L]])), 2L)
})

test_that("gnps_chain_dp_wrapper can match shifted peaks when precursor differs", {
  x <- cbind(mz = c(100, 200), intensity = c(100, 80))
  y <- cbind(mz = c(110, 210), intensity = c(95, 70))

  res <- gnps_chain_dp_wrapper(
    x = x,
    y = y,
    xPrecursorMz = 500,
    yPrecursorMz = 510,
    tolerance = 0.01,
    ppm = 5,
    matchedPeaksCount = TRUE
  )

  expect_gte(res[1L], 0)
  expect_gte(res[2L], 1)
})

test_that("gnps_wrapper handles pre-joined matrices with NA peaks", {
  x_joined <- cbind(mz = c(100, NA, 200), intensity = c(50, NA, 30))
  y_joined <- cbind(mz = c(100, 150, NA), intensity = c(45, 20, NA))

  res <- gnps_wrapper(x_joined, y_joined)
  expect_length(res, 4L)
  expect_true(is.finite(res[1L]))
})

test_that("gnps_chain_dp_wrapper validates matrix-like inputs", {
  expect_error(
    gnps_chain_dp_wrapper(
      x = c(1, 2, 3),
      y = sp_b,
      xPrecursorMz = pmz,
      yPrecursorMz = pmz,
      tolerance = 0.01,
      ppm = 10,
      matchedPeaksCount = TRUE
    )
  )
})

test_that("gnps_wrapper validates matrix-like inputs", {
  expect_error(gnps_wrapper(c(1, 2, 3), sp_b))
})

# ---- forward / reverse dot product tests ------------------------------------

test_that("identical spectra yield forward = reverse = 1", {
  res <- gnps_chain_dp_wrapper(
    x = sp_a,
    y = sp_a,
    xPrecursorMz = pmz,
    yPrecursorMz = pmz,
    tolerance = 0.01,
    ppm = 10,
    matchedPeaksCount = TRUE
  )
  expect_equal(res[3L], 1.0, tolerance = 1e-6)
  expect_equal(res[4L], 1.0, tolerance = 1e-6)
})

test_that("reverse > forward when query has more unmatched peaks than library", {
  # query has 4 peaks, library has 2 matching peaks + 1 non-matching
  # query has 2 unmatched, library has 1 unmatched
  # reverse ignores unmatched query (2 peaks) -> bigger boost
  # forward ignores unmatched library (1 peak) -> smaller boost
  q <- cbind(mz = c(100, 200, 300, 400), intensity = c(100, 50, 25, 10))
  l <- cbind(mz = c(100.005, 200.005, 900), intensity = c(90, 45, 30))
  res <- gnps_chain_dp_wrapper(
    x = q,
    y = l,
    xPrecursorMz = pmz,
    yPrecursorMz = pmz,
    tolerance = 0.01,
    ppm = 10,
    matchedPeaksCount = TRUE
  )
  # Both should be >= score
  expect_gte(res[3L], res[1L] - 1e-12)
  expect_gte(res[4L], res[1L] - 1e-12)
  # reverse > forward because query has more unmatched peaks
  expect_gt(res[4L], res[3L])
})

test_that("forward and reverse are 0 when no peaks match", {
  q <- cbind(mz = c(100, 200), intensity = c(50, 50))
  l <- cbind(mz = c(500, 600), intensity = c(50, 50))
  res <- gnps_chain_dp_wrapper(
    x = q,
    y = l,
    xPrecursorMz = pmz,
    yPrecursorMz = pmz,
    tolerance = 0.01,
    ppm = 10,
    matchedPeaksCount = TRUE
  )
  expect_equal(res[3L], 0.0)
  expect_equal(res[4L], 0.0)
})

# Cross-path properties on random spectra ----

.random_spectrum_pair <- function(n_shared = 5L, n_extra = 4L) {
  x <- cbind(sort(stats::runif(8L, 50, 400)), stats::runif(8L, 1, 100))
  shared <- x[sample(nrow(x), n_shared), , drop = FALSE]
  shared[, 1L] <- shared[, 1L] + stats::rnorm(n_shared, 0, 0.003)
  y <- rbind(
    shared,
    cbind(stats::runif(n_extra, 50, 400), stats::runif(n_extra, 1, 100))
  )
  list(x = x, y = y[order(y[, 1L]), , drop = FALSE])
}

test_that("join then aligned scoring agrees with the chain DP scorer", {
  set.seed(3L)
  for (i in seq_len(20L)) {
    sp <- .random_spectrum_pair()
    j <- join_gnps_wrapper(
      sp$x[, 1L],
      sp$y[, 1L],
      NA_real_,
      NA_real_,
      tolerance = 0.01,
      ppm = 0
    )
    aligned <- gnps_wrapper(
      sp$x[j$x, , drop = FALSE],
      sp$y[j$y, , drop = FALSE]
    )
    chain <- gnps_chain_dp_wrapper(
      sp$x,
      sp$y,
      NA_real_,
      NA_real_,
      tolerance = 0.01,
      ppm = 0,
      matchedPeaksCount = TRUE
    )
    expect_equal(aligned[[1L]], chain[[1L]], tolerance = 1e-12)
    expect_identical(aligned[[2L]], chain[[2L]])
  }
})

test_that("chain DP score is symmetric and swaps forward with reverse", {
  set.seed(7L)
  for (i in seq_len(20L)) {
    sp <- .random_spectrum_pair()
    xy <- gnps_chain_dp_wrapper(
      sp$x,
      sp$y,
      NA_real_,
      NA_real_,
      0.01,
      0,
      matchedPeaksCount = TRUE
    )
    yx <- gnps_chain_dp_wrapper(
      sp$y,
      sp$x,
      NA_real_,
      NA_real_,
      0.01,
      0,
      matchedPeaksCount = TRUE
    )
    expect_equal(xy[[1L]], yx[[1L]], tolerance = 1e-12)
    expect_identical(xy[[2L]], yx[[2L]])
    expect_equal(xy[[3L]], yx[[4L]], tolerance = 1e-12)
    expect_equal(xy[[4L]], yx[[3L]], tolerance = 1e-12)
  }
})

test_that("symmetric = TRUE symmetrizes the (tol, 2*tol] counterexample", {
  # Adjacent peaks separated by (tol, 2*tol] satisfy sanitization (gap > tol)
  # yet yield strictly asymmetric one-sided closest-match scores in C_gnps_chain_dp.
  x <- cbind(
    mz = c(100.0107, 100.0258, 100.0420, 100.0563),
    intensity = c(9.34, 39.20, 13.36, 58.57)
  )
  y <- cbind(
    mz = c(100.0184, 100.0299, 100.0492, 100.0621),
    intensity = c(24.77, 72.47, 15.45, 16.13)
  )

  fwd <- gnps_chain_dp_wrapper(
    x,
    y,
    500.0,
    500.0,
    tolerance = 0.01,
    ppm = 0,
    matchedPeaksCount = TRUE,
    symmetric = FALSE
  )
  rev <- gnps_chain_dp_wrapper(
    y,
    x,
    500.0,
    500.0,
    tolerance = 0.01,
    ppm = 0,
    matchedPeaksCount = TRUE,
    symmetric = FALSE
  )
  # One-sided closest-match is strictly asymmetric on this pair (2 vs 4 matches)
  expect_false(isTRUE(all.equal(fwd[[1L]], rev[[1L]])))
  expect_false(identical(fwd[[2L]], rev[[2L]]))

  sym_xy <- gnps_chain_dp_wrapper(
    x,
    y,
    500.0,
    500.0,
    tolerance = 0.01,
    ppm = 0,
    matchedPeaksCount = TRUE,
    symmetric = TRUE
  )
  sym_yx <- gnps_chain_dp_wrapper(
    y,
    x,
    500.0,
    500.0,
    tolerance = 0.01,
    ppm = 0,
    matchedPeaksCount = TRUE,
    symmetric = TRUE
  )
  expect_equal(sym_xy[[1L]], 0.5 * (fwd[[1L]] + rev[[1L]]), tolerance = 1e-12)
  expect_equal(sym_xy[[1L]], sym_yx[[1L]], tolerance = 1e-12)
  expect_equal(sym_xy[[2L]], sym_yx[[2L]], tolerance = 1e-12)
  expect_equal(sym_xy[[3L]], sym_yx[[4L]], tolerance = 1e-12)
  expect_equal(sym_xy[[4L]], sym_yx[[3L]], tolerance = 1e-12)

  # All-pairs wrapper matches pairwise symmetric score regardless of list order
  ap_xy <- gnps_chain_dp_all_pairs_wrapper(
    list(x, y),
    xPrecursorMz = c(500.0, 500.0),
    tolerance = 0.01,
    ppm = 0,
    threshold = 0,
    matched_peaks = 0L,
    symmetric = TRUE
  )
  ap_yx <- gnps_chain_dp_all_pairs_wrapper(
    list(y, x),
    xPrecursorMz = c(500.0, 500.0),
    tolerance = 0.01,
    ppm = 0,
    threshold = 0,
    matched_peaks = 0L,
    symmetric = TRUE
  )
  expect_equal(ap_xy$score, sym_xy[[1L]], tolerance = 1e-12)
  expect_equal(ap_xy$score, ap_yx$score, tolerance = 1e-12)
  expect_identical(ap_xy$matched_peaks, ap_yx$matched_peaks)
  expect_identical(sum(ap_xy$bin_counts), 1)
})

test_that("gnps_chain_dp_wrapper resolves direct/shifted conflict clusters and closer-peak ties", {
  # Conflict cluster + clean peaks (both direct-winning and shifted-winning clean peaks):
  # pdiff = 210 - 200 = +10
  # x[1]=50  (clean, direct match to y[1]=50)
  # x[2]=70  (clean, shifted match to y[2]=80)
  # x[3]=85  (clean, unmatched)
  # x[4]=100 (dirty: direct match y[3]=100, shifted match y[4]=110)
  # x[5]=110 (dirty: direct match y[4]=110, shifted match y[5]=120)
  x <- cbind(
    mz = c(50.0, 70.0, 85.0, 100.0, 110.0),
    intensity = c(10.0, 20.0, 5.0, 100.0, 80.0)
  )
  y <- cbind(
    mz = c(50.0, 80.0, 100.0, 110.0, 120.0),
    intensity = c(10.0, 20.0, 60.0, 100.0, 90.0)
  )
  res_conflict <- gnps_chain_dp_wrapper(
    x = x,
    y = y,
    xPrecursorMz = 200.0,
    yPrecursorMz = 210.0,
    tolerance = 0.05,
    ppm = 0,
    matchedPeaksCount = TRUE
  )
  expect_equal(res_conflict[[2L]], 4)
  expect_true(res_conflict[[1L]] > 0)

  # Closer-peak replacement in Step 1 (direct) and Step 2 (shifted):
  # Two y peaks within tolerance of x[1]=100 (direct) and x[1]+10=110 (shifted),
  # where the second y peak is closer than the first.
  x_close <- cbind(mz = c(100.0), intensity = c(100.0))
  y_close <- cbind(
    mz = c(99.96, 99.99, 109.96, 109.99),
    intensity = c(10.0, 50.0, 20.0, 80.0)
  )
  res_close <- gnps_chain_dp_wrapper(
    x = x_close,
    y = y_close,
    xPrecursorMz = 200.0,
    yPrecursorMz = 210.0,
    tolerance = 0.05,
    ppm = 0,
    matchedPeaksCount = TRUE
  )
  expect_equal(res_close[[2L]], 1)
  expect_true(res_close[[1L]] > 0)
})

test_that("join_gnps_wrapper and gnps_wrapper cover shifted matches, NAs, and tie comparators", {
  # join_gnps_wrapper with NAs, duplicate m/z ties, closer-peak replacement, and shifted matches
  jx <- c(NA_real_, 100.0, 100.0, 150.0)
  jy <- c(99.96, 99.99, 109.96, 109.99, 160.0, 250.0, NA_real_)
  jres <- join_gnps_wrapper(
    x = jx,
    y = jy,
    xPrecursorMz = 200.0,
    yPrecursorMz = 210.0,
    tolerance = 0.05,
    ppm = 0
  )
  expect_true(is.list(jres))
  expect_true(anyNA(jres$y))
  expect_true(anyNA(jres$x))

  # gnps_wrapper with duplicate m/z keys (exercises kp_cmp tie-breaker)
  ax <- cbind(mz = c(100.0, 100.0, 120.0), intensity = c(50.0, 50.0, 100.0))
  ay <- cbind(mz = c(100.0, 110.0, 120.0), intensity = c(40.0, 60.0, 100.0))
  ares <- gnps_wrapper(ax, ay)
  expect_true(ares[[1L]] > 0)

  # C_gnps_chain_dp_batch mismatched yPrecursorMz length
  expect_error(
    .Call(
      C_gnps_chain_dp_batch,
      ax,
      200.0,
      list(ay, ay),
      c(200.0),
      0.01,
      0.0
    ),
    "yPrecursorMz must have one entry per y_list element"
  )

  # Input dimension, type, and empty-batch validation
  one_col <- matrix(c(100.0, 200.0), ncol = 1L)
  expect_error(
    .Call(C_gnps_chain_dp, one_col, ay, 200.0, 200.0, 0.01, 0.0),
    "at least 2 columns"
  )
  expect_error(
    .Call(C_gnps, one_col, ax[1:2, , drop = FALSE]),
    "at least 2 columns"
  )

  arr3d <- array(c(100.0, 200.0, 10.0, 20.0), dim = c(2L, 2L, 1L))
  expect_error(
    .Call(C_gnps_chain_dp, arr3d, ay, 200.0, 200.0, 0.01, 0.0),
    "2D matrix"
  )

  expect_error(
    .Call(C_gnps_chain_dp_batch, ax, 200.0, list(ay), 200L, 0.01, 0.0),
    "numeric vector"
  )

  empty_batch <- .Call(
    C_gnps_chain_dp_batch,
    ax,
    200.0,
    list(),
    numeric(0),
    0.01,
    0.0
  )
  expect_equal(dim(empty_batch), c(0L, 4L))

  expect_error(
    .Call(
      C_gnps_chain_dp_batch,
      ax,
      200.0,
      list(ay, one_col),
      c(200.0, 200.0),
      0.01,
      0.0
    ),
    "y_list\\[\\[2\\]\\].*at least 2 columns"
  )
})

test_that("C wrappers handle empty, single-peak, all-NA, and extreme tolerance inputs", {
  # C_join_gnps: both empty, one empty, all-NA (vx == 0 / vy == 0)
  j_empty <- join_gnps_wrapper(numeric(0), numeric(0), 500, 500, 0.01, 10)
  expect_identical(j_empty$x, integer(0))
  expect_identical(j_empty$y, integer(0))

  j_x_empty <- join_gnps_wrapper(numeric(0), c(100, 200), 500, 500, 0.01, 10)
  expect_identical(j_x_empty$x, c(NA_integer_, NA_integer_))
  expect_identical(j_x_empty$y, c(1L, 2L))

  j_y_empty <- join_gnps_wrapper(c(100, 200), numeric(0), 500, 500, 0.01, 10)
  expect_identical(j_y_empty$x, c(1L, 2L))
  expect_identical(j_y_empty$y, c(NA_integer_, NA_integer_))

  j_all_na <- join_gnps_wrapper(
    c(NA_real_, NA_real_),
    c(NA_real_),
    500,
    500,
    0.01,
    10
  )
  expect_identical(j_all_na$x, c(1L, 2L))
  expect_identical(j_all_na$y, c(NA_integer_, NA_integer_))

  # Single-peak match and zero / extreme tolerance
  j_single <- join_gnps_wrapper(100.0, 100.0, 500, 500, 0, 0)
  expect_identical(j_single$x, 1L)
  expect_identical(j_single$y, 1L)

  j_extreme <- join_gnps_wrapper(100.0, 5000.0, 500, 500, 1e6, 1e6)
  expect_identical(j_extreme$x, 1L)
  expect_identical(j_extreme$y, 1L)

  # C_gnps: 0-row, 1-row, all-NA m/z (l == 0), zero intensities
  m0 <- matrix(numeric(0), ncol = 2L)
  expect_identical(gnps_wrapper(m0, m0), c(0, 0, 0, 0))

  m1 <- cbind(mz = 100.0, intensity = 50.0)
  expect_equal(gnps_wrapper(m1, m1), c(1, 1, 1, 1), tolerance = 1e-12)

  m_na <- cbind(mz = c(NA_real_, 100.0), intensity = c(50.0, 50.0))
  m_na2 <- cbind(mz = c(100.0, NA_real_), intensity = c(50.0, 50.0))
  expect_identical(gnps_wrapper(m_na, m_na2), c(0, 0, 0, 0))

  m_zero <- cbind(mz = c(100.0, 200.0), intensity = c(0, 0))
  expect_identical(gnps_wrapper(m_zero, m_zero), c(0, 0, 0, 0))

  # C_gnps_chain_dp: single-peak exact/shifted, extreme tolerance, negative tol error
  r_single <- gnps_chain_dp_wrapper(
    m1,
    cbind(mz = 120.0, intensity = 25.0),
    xPrecursorMz = 300.0,
    yPrecursorMz = 320.0,
    tolerance = 0,
    ppm = 0,
    matchedPeaksCount = TRUE
  )
  expect_equal(r_single, c(1, 1, 1, 1), tolerance = 1e-12)

  r_extreme <- gnps_chain_dp_wrapper(
    m1,
    cbind(mz = 5000.0, intensity = 25.0),
    xPrecursorMz = NA_real_,
    yPrecursorMz = 320.0,
    tolerance = 1e6,
    ppm = 1e6,
    matchedPeaksCount = TRUE
  )
  expect_equal(r_extreme, c(1, 1, 1, 1), tolerance = 1e-12)

  expect_error(
    gnps_chain_dp_wrapper(m1, m1, 300.0, 300.0, tolerance = -0.01, ppm = 0)
  )
  expect_error(
    join_gnps_wrapper(100.0, 100.0, 300.0, 300.0, tolerance = 0, ppm = -5)
  )
})

test_that("C wrappers handle integer coercions, Hungarian edges, and MGF peak edge cases", {
  # Integer matrix storage conversion in hungarian_max_weight_wrapper and C type guard
  w_int <- matrix(c(10L, 1L, 1L, 10L), nrow = 2L, ncol = 2L)
  h_res <- hungarian_max_weight_wrapper(w_int)
  expect_identical(h_res[[1L]], c(1L, 2L))

  # 3x3 Hungarian test verifying assignment, reduced cost matrix, and dummy costs
  w3 <- matrix(c(10, 9, 1, 9, 8, 5, 1, 5, 2), nrow = 3L, byrow = TRUE)
  h3 <- hungarian_max_weight_wrapper(w3)
  expect_identical(h3[[1L]], c(1L, 2L, 3L))
  expect_equal(
    h3[[2L]],
    matrix(c(0, 0, 5, 0, 0, 0, 5, 0, 0), nrow = 3L, byrow = TRUE)
  )
  expect_equal(h3[[3L]], c(6, 5, 2))

  # Row with all -Inf triggers Hungarian infeasible-row tie fallback (j1 == 0)
  h_inf <- hungarian_max_weight_wrapper(
    matrix(c(-Inf, -Inf, 1, 2), nrow = 2L, byrow = TRUE)
  )
  expect_identical(h_inf[[1L]], c(NA_integer_, 2L))

  expect_error(
    .Call(C_hungarian_max_weight, w_int),
    "double matrix"
  )
  expect_error(
    .Call(C_hungarian_max_weight, c(1, 2, 3)),
    "double matrix"
  )

  # 0-row and 0-col matrices in C_hungarian_max_weight
  h_0r <- .Call(
    C_hungarian_max_weight,
    matrix(numeric(0), nrow = 0L, ncol = 2L)
  )
  expect_identical(h_0r[[1L]], integer(0))
  expect_identical(dim(h_0r[[2L]]), c(0L, 2L))
  expect_identical(h_0r[[3L]], numeric(0))

  h_0c <- .Call(
    C_hungarian_max_weight,
    matrix(numeric(0), nrow = 2L, ncol = 0L)
  )
  expect_identical(h_0c[[1L]], c(NA_integer_, NA_integer_))
  expect_identical(dim(h_0c[[2L]]), c(2L, 0L))
  expect_identical(h_0c[[3L]], numeric(0))

  # Non-double matrix check in C_gnps_chain_dp
  expect_error(
    .Call(
      C_gnps_chain_dp,
      w_int,
      cbind(mz = c(100, 200), intensity = c(10, 20)),
      300.0,
      300.0,
      0.01,
      10.0
    ),
    "numeric \\(double\\) 2-column matrix"
  )

  # C_parse_mgf_peaks validation and edge cases
  expect_error(
    .Call(C_parse_mgf_peaks, 123, 1L, 1L),
    "character vector"
  )
  expect_error(
    .Call(C_parse_mgf_peaks, "100 10", 1.0, 1L),
    "integer vector"
  )
  expect_error(
    .Call(C_parse_mgf_peaks, c("100 10", "200 20"), 1L, 1L),
    "equal length"
  )
  expect_null(.Call(C_parse_mgf_peaks, character(0), integer(0), 0L))
  expect_null(.Call(C_parse_mgf_peaks, "100 10", 1L, 0L))
  expect_error(
    .Call(C_parse_mgf_peaks, "100 10", 2L, 1L),
    "out of valid block range"
  )
  expect_error(
    .Call(C_parse_mgf_peaks, "100 10", 0L, 1L),
    "out of valid block range"
  )

  # NA_STRING, trailing-separator line without intensity, NA literal, long token (>128), coercion warning
  long_line <- paste0("100.", paste(rep("0", 130L), collapse = ""), " 42")
  expect_warning(
    p_res <- .Call(
      C_parse_mgf_peaks,
      c(NA_character_, "100.0 ", "NA 50", long_line, "200.0 abc"),
      c(1L, 1L, 1L, 1L, 1L),
      1L
    ),
    "NAs introduced by coercion"
  )
  expect_identical(p_res[[1L]], 1L)
  expect_equal(p_res[[2L]][[1L]], c(100.0, 200.0, NA_real_))
  expect_equal(p_res[[3L]][[1L]], c(42.0, NA_real_, 50.0))

  # Unsorted peaks with NA m/z values and length >= 5 (exercises merge sort NA & odd-tail branches)
  p_sort <- .Call(
    C_parse_mgf_peaks,
    c("NA 1", "300 3", "NA 2", "100 4", "200 5"),
    rep.int(1L, 5L),
    1L
  )
  expect_equal(p_sort[[2L]][[1L]], c(100, 200, 300, NA_real_, NA_real_))
  expect_equal(p_sort[[3L]][[1L]], c(4, 5, 3, 1, 2))

  # Non-finite tol/ppm are rejected and Inf precursor disables shift safely
  m1 <- cbind(mz = 100.0, intensity = 50.0)
  expect_error(
    gnps_chain_dp_wrapper(m1, m1, 300.0, 300.0, tolerance = Inf, ppm = 0)
  )
  expect_error(
    join_gnps_wrapper(100.0, 100.0, 300.0, 300.0, tolerance = 0, ppm = Inf)
  )
  r_inf_pre <- gnps_chain_dp_wrapper(
    m1,
    m1,
    xPrecursorMz = Inf,
    yPrecursorMz = 300.0,
    tolerance = 0.01,
    ppm = 0,
    matchedPeaksCount = TRUE
  )
  expect_equal(r_inf_pre, c(1, 1, 1, 1), tolerance = 1e-12)

  # One-sided zero intensities must return 0 (never NaN)
  m_zero1 <- cbind(mz = 100.0, intensity = 0.0)
  expect_identical(
    gnps_chain_dp_wrapper(
      m_zero1,
      m1,
      xPrecursorMz = 300.0,
      yPrecursorMz = 300.0,
      tolerance = 0.01,
      ppm = 0,
      matchedPeaksCount = TRUE
    ),
    c(0, 0, 0, 0)
  )
  expect_identical(
    gnps_chain_dp_wrapper(
      m1,
      m_zero1,
      xPrecursorMz = 300.0,
      yPrecursorMz = 300.0,
      tolerance = 0.01,
      ppm = 0,
      matchedPeaksCount = TRUE
    ),
    c(0, 0, 0, 0)
  )

  # parse_mgf_peaks_wrapper direct call exercises integer coercions cleanly
  pw <- parse_mgf_peaks_wrapper(
    c("100.0 10", "200.0 20"),
    c(1, 2),
    2
  )
  expect_identical(pw[[1L]], c(1L, 2L))
  expect_equal(pw[[2L]], list(100.0, 200.0))
  expect_equal(pw[[3L]], list(10.0, 20.0))

  # Exact precursor diff boundary <= tol disables shifted match
  expect_identical(
    gnps_chain_dp_wrapper(
      cbind(mz = 100.0, intensity = 50.0),
      cbind(mz = 100.0234375, intensity = 50.0),
      xPrecursorMz = 500.0,
      yPrecursorMz = 500.015625,
      tolerance = 0.015625,
      ppm = 0,
      matchedPeaksCount = TRUE
    ),
    c(0, 0, 0, 0)
  )

  # PPM-driven matching in chain DP (tol = 0, ppm = 20 -> 0.01 Da at m/z 500)
  expect_equal(
    gnps_chain_dp_wrapper(
      cbind(mz = 500.0, intensity = 50.0),
      cbind(mz = 500.005, intensity = 50.0),
      xPrecursorMz = 600.0,
      yPrecursorMz = 600.0,
      tolerance = 0,
      ppm = 20,
      matchedPeaksCount = TRUE
    ),
    c(1, 1, 1, 1),
    tolerance = 1e-12
  )

  # join_gnps shifted match hitting 1st element (0-based index 0) of x
  j0 <- join_gnps_wrapper(
    x = c(100.0, 300.0),
    y = 120.0,
    xPrecursorMz = 300.0,
    yPrecursorMz = 320.0,
    tolerance = 0.01,
    ppm = 0
  )
  expect_identical(j0$x, c(1L, 2L, 1L, NA_integer_))
  expect_identical(j0$y, c(NA_integer_, NA_integer_, 1L, 1L))

  # gnps_wrapper rejects nrow(x) > nrow(y)
  expect_error(
    gnps_wrapper(
      cbind(mz = c(100.0, 200.0), intensity = c(10.0, 20.0)),
      cbind(mz = 100.0, intensity = 10.0)
    ),
    "number of rows"
  )
})

test_that("gnps_chain_dp_batch_wrapper matches single-pair results and validates params", {
  q <- cbind(mz = c(100.0, 150.0, 200.0), intensity = c(100.0, 60.0, 40.0))
  libs <- list(
    # Direct match
    cbind(mz = c(100.002, 150.001, 250.0), intensity = c(90.0, 55.0, 30.0)),
    # Shifted match (precursor diff = 20)
    cbind(mz = c(120.001, 170.002), intensity = c(80.0, 50.0)),
    # Conflict cluster triggering Hungarian (direct + shifted on same library peak)
    cbind(mz = c(100.0, 120.0, 150.0), intensity = c(50.0, 80.0, 40.0)),
    # Empty library spectrum
    matrix(numeric(0), ncol = 2L)
  )
  lib_pre <- c(300.0, 320.0, 320.0, 300.0)

  batch_res <- gnps_chain_dp_batch_wrapper(
    x = q,
    xPrecursorMz = 300.0,
    y_list = libs,
    yPrecursorMz = lib_pre,
    tolerance = 0.01,
    ppm = 10
  )
  expect_identical(dim(batch_res), c(4L, 4L))

  for (k in seq_along(libs)) {
    single_res <- gnps_chain_dp_wrapper(
      x = q,
      y = libs[[k]],
      xPrecursorMz = 300.0,
      yPrecursorMz = lib_pre[[k]],
      tolerance = 0.01,
      ppm = 10,
      matchedPeaksCount = TRUE
    )
    expect_equal(batch_res[k, ], single_res, tolerance = 1e-15)
  }

  # Empty query and zero-intensity query return all zeros across batch
  q_empty <- matrix(numeric(0), ncol = 2L)
  res_empty <- gnps_chain_dp_batch_wrapper(
    x = q_empty,
    xPrecursorMz = 300.0,
    y_list = libs,
    yPrecursorMz = lib_pre,
    tolerance = 0.01,
    ppm = 10
  )
  expect_identical(res_empty, matrix(0, nrow = 4L, ncol = 4L))

  q_zero <- cbind(mz = c(100.0, 200.0), intensity = c(0.0, 0.0))
  res_zero <- gnps_chain_dp_batch_wrapper(
    x = q_zero,
    xPrecursorMz = 300.0,
    y_list = libs,
    yPrecursorMz = lib_pre,
    tolerance = 0.01,
    ppm = 10
  )
  expect_identical(res_zero, matrix(0, nrow = 4L, ncol = 4L))

  # Rejects invalid tolerance/ppm even when y_list is empty
  expect_error(
    gnps_chain_dp_batch_wrapper(
      x = q,
      xPrecursorMz = 300.0,
      y_list = list(),
      yPrecursorMz = numeric(0),
      tolerance = -0.01,
      ppm = 10
    )
  )
  expect_error(
    gnps_chain_dp_batch_wrapper(
      x = q,
      xPrecursorMz = 300.0,
      y_list = list(),
      yPrecursorMz = numeric(0),
      tolerance = 0.01,
      ppm = NaN
    )
  )

  # Heap fallback branch (nx > 512) and n_lib == 1 fast path match single-pair
  q_big <- cbind(mz = 100.0 + seq_len(600L), intensity = seq_len(600L) * 1.0)
  lib_big <- cbind(
    mz = 100.0 + seq_len(300L) * 2.0 + 0.002,
    intensity = seq_len(300L) * 1.5
  )
  res_big <- gnps_chain_dp_batch_wrapper(
    x = q_big,
    xPrecursorMz = 800.0,
    y_list = list(lib_big, q_big),
    yPrecursorMz = c(800.0, 800.0),
    tolerance = 0.01,
    ppm = 10
  )
  expect_equal(
    res_big[1L, ],
    gnps_chain_dp_wrapper(
      q_big,
      lib_big,
      800.0,
      800.0,
      0.01,
      10,
      matchedPeaksCount = TRUE
    ),
    tolerance = 1e-15
  )
  expect_equal(res_big[2L, 1L], 1.0, tolerance = 1e-12)

  res_one <- gnps_chain_dp_batch_wrapper(
    x = q_big,
    xPrecursorMz = 800.0,
    y_list = list(lib_big),
    yPrecursorMz = 800.0,
    tolerance = 0.01,
    ppm = 10
  )
  expect_equal(res_one[1L, ], res_big[1L, ], tolerance = 1e-15)
})

test_that("gnps_chain_dp_wrapper handles shifted-only underflowed pairs without OOB reads", {
  sp_x <- cbind(mz = c(100.0, 200.0), intensity = c(1e-250, 1e200))
  sp_y <- cbind(mz = c(110.0, 200.0), intensity = c(1e-250, 1e200))
  res <- gnps_chain_dp_wrapper(
    x = sp_x,
    y = sp_y,
    xPrecursorMz = 300.0,
    yPrecursorMz = 310.0,
    tolerance = 0.01,
    ppm = 10,
    matchedPeaksCount = TRUE
  )
  expect_true(all(is.finite(res)))
  expect_equal(res[[1L]], 1.0, tolerance = 1e-12)
  expect_equal(res[[2L]], 1.0, tolerance = 1e-12)
})

test_that("sparse_bipartite_max_weight_wrapper handles edges, errors, and matches dense Hungarian + ties", {
  expect_identical(
    sparse_bipartite_max_weight_wrapper(
      0L,
      3L,
      integer(0),
      integer(0),
      numeric(0)
    ),
    integer(0)
  )
  expect_identical(
    sparse_bipartite_max_weight_wrapper(
      3L,
      0L,
      integer(0),
      integer(0),
      numeric(0)
    ),
    integer(0)
  )
  expect_identical(
    sparse_bipartite_max_weight_wrapper(
      2L,
      2L,
      integer(0),
      integer(0),
      numeric(0)
    ),
    integer(0)
  )
  # Non-positive / non-finite edge weights are ignored cleanly
  expect_identical(
    sparse_bipartite_max_weight_wrapper(
      2L,
      2L,
      c(1L, 2L),
      c(1L, 2L),
      c(-1, Inf)
    ),
    integer(0)
  )

  expect_error(
    .Call(C_sparse_bipartite_max_weight, -1L, 2L, 1L, 1L, 1.0, 1e-11),
    "non-negative"
  )
  expect_error(
    .Call(
      C_sparse_bipartite_max_weight,
      2L,
      2L,
      c(1L, 3L),
      c(1L, 1L),
      c(1.0, 1.0),
      1e-11
    ),
    "out of bounds"
  )
  expect_error(
    .Call(C_sparse_bipartite_max_weight, 2L, 2L, 1L, c(1L, 2L), 1.0, 1e-11),
    "equal length"
  )
  expect_error(
    .Call(C_sparse_bipartite_max_weight, c(1L, 2L), 2L, 1L, 1L, 1.0, 1e-11),
    "scalar integers"
  )
  expect_error(
    .Call(C_sparse_bipartite_max_weight, 2L, 2L, 1.0, 1L, 1.0, 1e-11),
    "integer vectors"
  )
  expect_error(
    .Call(C_sparse_bipartite_max_weight, 2L, 2L, 1L, 1L, 1.0, c(0, 1)),
    "scalar numeric"
  )
  expect_error(
    .Call(C_sparse_bipartite_max_weight, 2L, 2L, 1L, 1L, 1.0, -1),
    "finite and non-negative"
  )
  expect_error(
    .Call(
      C_sparse_bipartite_max_weight,
      .Machine$integer.max,
      .Machine$integer.max,
      1L,
      1L,
      1.0,
      1e-11
    ),
    "vertex count overflow"
  )

  dense_oracle <- function(k, m, r, c_idx, w) {
    mat <- matrix(-Inf, nrow = k, ncol = m)
    mat[cbind(r, c_idx)] <- w
    res <- hungarian_max_weight_wrapper(mat)
    mc <- res[[1L]]
    ok <- which(!is.na(mc))
    w_star <- sum(mat[cbind(ok, mc[ok])])
    opt <- matrix(FALSE, nrow = k, ncol = m)
    opt[cbind(ok, mc[ok])] <- TRUE
    rc <- res[[2L]]
    tol <- 1e-12 * max(1, abs(w_star))
    cands <- which(!opt & is.finite(mat) & (rc <= 1e-8), arr.ind = TRUE)
    if (nrow(cands) > 0L) {
      for (p in seq_len(nrow(cands))) {
        ii <- cands[p, 1L]
        jj <- cands[p, 2L]
        w_rem <- if (k == 1L || m == 1L) {
          0
        } else {
          sub_m <- mat[-ii, -jj, drop = FALSE]
          rm_c <- hungarian_max_weight_wrapper(sub_m)[[1L]]
          ok_r <- which(!is.na(rm_c))
          sum(sub_m[cbind(ok_r, rm_c[ok_r])])
        }
        if ((w_star - (mat[ii, jj] + w_rem)) <= tol) {
          opt[ii, jj] <- TRUE
        }
      }
    }
    which(opt[cbind(r, c_idx)])
  }

  withr::with_seed(2026L, {
    for (trial in seq_len(50L)) {
      k <- sample(1:10, 1L)
      m <- sample(1:10, 1L)
      max_e <- k * m
      e_n <- sample(seq_len(max_e), 1L)
      cells <- sample.int(max_e, e_n)
      rr <- ((cells - 1L) %% k) + 1L
      cc <- ((cells - 1L) %/% k) + 1L
      ww <- switch(
        trial %% 3L + 1L,
        sample(c(100.5, 100.8, 110.5, 110.9), e_n, replace = TRUE),
        round(runif(e_n, 0.5, 120.0), 2),
        # Near-ties exercise dual clamping and dummy-column augmentation
        sample(c(5, 5.0000000001, 4.9999999), e_n, replace = TRUE)
      )
      expect_identical(
        sort(sparse_bipartite_max_weight_wrapper(k, m, rr, cc, ww)),
        sort(dense_oracle(k, m, rr, cc, ww)),
        info = sprintf("trial=%d k=%d m=%d", trial, k, m)
      )
    }
  })
})

test_that("gnps_chain_dp_batch_wrapper y_idx matches full batch without list slicing", {
  q <- cbind(mz = c(100.0, 150.0, 200.0), intensity = c(100.0, 60.0, 40.0))
  libs <- list(
    cbind(mz = c(100.002, 150.001, 250.0), intensity = c(90.0, 55.0, 30.0)),
    cbind(mz = c(120.001, 170.002), intensity = c(80.0, 50.0)),
    cbind(mz = c(100.0, 120.0, 150.0), intensity = c(50.0, 80.0, 40.0)),
    matrix(numeric(0), ncol = 2L)
  )
  lib_pre <- c(300.0, 320.0, 320.0, 300.0)
  full <- gnps_chain_dp_batch_wrapper(
    x = q,
    xPrecursorMz = 300.0,
    y_list = libs,
    yPrecursorMz = lib_pre,
    tolerance = 0.01,
    ppm = 10
  )

  sub_idx <- c(3L, 1L, 4L)
  sub <- gnps_chain_dp_batch_wrapper(
    x = q,
    xPrecursorMz = 300.0,
    y_list = libs,
    yPrecursorMz = lib_pre,
    tolerance = 0.01,
    ppm = 10,
    y_idx = sub_idx
  )
  expect_equal(sub, full[sub_idx, , drop = FALSE], tolerance = 1e-15)

  empty_sub <- gnps_chain_dp_batch_wrapper(
    x = q,
    xPrecursorMz = 300.0,
    y_list = libs,
    yPrecursorMz = lib_pre,
    tolerance = 0.01,
    ppm = 10,
    y_idx = integer(0L)
  )
  expect_identical(dim(empty_sub), c(0L, 4L))

  expect_error(
    gnps_chain_dp_batch_wrapper(
      x = q,
      xPrecursorMz = 300.0,
      y_list = libs,
      yPrecursorMz = lib_pre,
      tolerance = 0.01,
      ppm = 10,
      y_idx = c(1L, 5L)
    ),
    "out of range"
  )
  expect_error(
    gnps_chain_dp_batch_wrapper(
      x = q,
      xPrecursorMz = 300.0,
      y_list = libs,
      yPrecursorMz = lib_pre,
      tolerance = 0.01,
      ppm = 10,
      y_idx = NA_integer_
    ),
    "out of range"
  )
})

test_that("gnps_chain_dp_all_pairs_wrapper matches pairwise C scoring across modes and edge cases", {
  sp_set <- list(
    cbind(mz = c(100.0, 150.0, 200.0), intensity = c(100.0, 60.0, 40.0)),
    cbind(mz = c(100.002, 150.001, 250.0), intensity = c(90.0, 55.0, 30.0)),
    cbind(mz = c(120.001, 170.002), intensity = c(80.0, 50.0)),
    matrix(numeric(0), ncol = 2L),
    cbind(mz = c(100.0, 120.0, 150.0), intensity = c(50.0, 80.0, 40.0))
  )
  precs <- c(300.0, 300.0, 320.0, 300.0, 320.0)

  # < 2 spectra
  res_zero <- gnps_chain_dp_all_pairs_wrapper(
    x_list = list(),
    xPrecursorMz = numeric(0L),
    tolerance = 0.01,
    ppm = 10
  )
  expect_identical(length(res_zero$feature_id), 0L)
  expect_identical(sum(res_zero$bin_counts), 0)

  res_one <- gnps_chain_dp_all_pairs_wrapper(
    x_list = sp_set[1L],
    xPrecursorMz = NULL,
    tolerance = 0.01,
    ppm = 10
  )
  expect_identical(length(res_one$feature_id), 0L)

  # Full upper triangle without filters in GNPS and cosine (NULL precursor) modes
  for (use_gnps in c(TRUE, FALSE)) {
    ap <- gnps_chain_dp_all_pairs_wrapper(
      x_list = sp_set,
      xPrecursorMz = if (use_gnps) precs else NULL,
      tolerance = 0.01,
      ppm = 10,
      threshold = NULL,
      matched_peaks = NULL
    )
    expect_identical(length(ap$feature_id), 10L)
    expect_true(all(ap$feature_id < ap$target_id))
    expect_identical(
      order(ap$feature_id, ap$target_id),
      seq_along(ap$feature_id)
    )
    expect_identical(sum(ap$bin_counts), 10)

    k <- 1L
    for (i in seq_len(4L)) {
      for (j in (i + 1L):5L) {
        ref <- gnps_chain_dp_wrapper(
          x = sp_set[[i]],
          y = sp_set[[j]],
          xPrecursorMz = if (use_gnps) precs[[i]] else NA_real_,
          yPrecursorMz = if (use_gnps) precs[[j]] else NA_real_,
          tolerance = 0.01,
          ppm = 10,
          matchedPeaksCount = TRUE
        )
        expect_identical(ap$feature_id[[k]], i)
        expect_identical(ap$target_id[[k]], j)
        expect_equal(ap$score[[k]], ref[[1L]], tolerance = 1e-14)
        expect_identical(ap$matched_peaks[[k]], as.integer(ref[[2L]]))
        k <- k + 1L
      }
    }
  }

  # Filtering by threshold & matched_peaks retains bin_counts over all pairs
  ap_filt <- gnps_chain_dp_all_pairs_wrapper(
    x_list = sp_set,
    xPrecursorMz = precs,
    tolerance = 0.01,
    ppm = 10,
    threshold = 0.5,
    matched_peaks = 2L
  )
  expect_identical(sum(ap_filt$bin_counts), 10)
  expect_true(all(ap_filt$score >= 0.5))
  expect_true(all(ap_filt$matched_peaks >= 2L))
})

test_that("C_gnps_chain_dp_batch_indexed and C_gnps_chain_dp_all_pairs validate arguments and m/z order", {
  sp1 <- cbind(mz = c(100.0, 200.0), intensity = c(50.0, 100.0))
  sp2 <- cbind(mz = c(100.0, 200.0), intensity = c(40.0, 90.0))
  sp_unsorted <- cbind(mz = c(200.0, 100.0), intensity = c(100.0, 50.0))

  # C_gnps_chain_dp_batch_indexed guards
  expect_error(
    .Call(
      C_gnps_chain_dp_batch_indexed,
      sp1,
      300.0,
      "not_a_list",
      300.0,
      1L,
      0.01,
      10.0
    ),
    "y_list must be a list of matrices"
  )
  expect_error(
    .Call(
      C_gnps_chain_dp_batch_indexed,
      sp1,
      300.0,
      list(sp2),
      300L,
      1L,
      0.01,
      10.0
    ),
    "yPrecursorMz must be a numeric vector"
  )
  expect_error(
    .Call(
      C_gnps_chain_dp_batch_indexed,
      sp1,
      300.0,
      list(sp2),
      300.0,
      1.0,
      0.01,
      10.0
    ),
    "y_idx must be an integer vector"
  )
  expect_error(
    .Call(
      C_gnps_chain_dp_batch_indexed,
      sp1,
      300.0,
      list(sp2),
      300.0,
      1L,
      -0.01,
      10.0
    ),
    "gnps_chain_dp_batch_core_api failed"
  )
  expect_error(
    .Call(
      C_gnps_chain_dp_batch_indexed,
      sp1,
      300.0,
      list(sp2),
      c(300.0, 310.0),
      1L,
      0.01,
      10.0
    ),
    "yPrecursorMz must have one entry per y_list element"
  )
  expect_error(
    .Call(
      C_gnps_chain_dp_batch_indexed,
      sp_unsorted,
      300.0,
      list(sp2),
      300.0,
      1L,
      0.01,
      10.0
    ),
    "x m/z values must be finite and sorted in ascending order"
  )
  expect_error(
    .Call(
      C_gnps_chain_dp_batch_indexed,
      sp1,
      300.0,
      list(sp_unsorted),
      300.0,
      1L,
      0.01,
      10.0
    ),
    "y_list\\[\\[1\\]\\] m/z values must be finite and sorted in ascending order"
  )

  # C_gnps_chain_dp_all_pairs guards
  expect_error(
    .Call(
      C_gnps_chain_dp_all_pairs,
      "not_a_list",
      NULL,
      0.01,
      10.0,
      NULL,
      NULL
    ),
    "x_list must be a list of matrices"
  )
  expect_error(
    .Call(
      C_gnps_chain_dp_all_pairs,
      list(sp1, sp2),
      NULL,
      -0.01,
      10.0,
      NULL,
      NULL
    ),
    "invalid tolerance or ppm"
  )
  expect_error(
    .Call(
      C_gnps_chain_dp_all_pairs,
      list(sp1, sp2),
      c(300.0),
      0.01,
      10.0,
      NULL,
      NULL
    ),
    "xPrecursorMz must be NULL or a numeric vector matching x_list"
  )
  expect_error(
    .Call(
      C_gnps_chain_dp_all_pairs,
      list(sp1, sp2),
      c(300L, 300L),
      0.01,
      10.0,
      NULL,
      NULL
    ),
    "xPrecursorMz must be NULL or a numeric vector matching x_list"
  )

  for (bad_thresh in list("0.5", c(0.1, 0.2), -0.1, 1.5, NA_real_)) {
    expect_error(
      .Call(
        C_gnps_chain_dp_all_pairs,
        list(sp1, sp2),
        NULL,
        0.01,
        10.0,
        bad_thresh,
        NULL
      ),
      "threshold must be NULL or a numeric value between 0 and 1"
    )
  }

  for (bad_mp in list("1", c(1L, 2L), -1L, Inf, NA_integer_)) {
    expect_error(
      .Call(
        C_gnps_chain_dp_all_pairs,
        list(sp1, sp2),
        NULL,
        0.01,
        10.0,
        NULL,
        bad_mp
      ),
      "matched_peaks must be NULL or a non-negative integer"
    )
  }
})

test_that("gnps_chain_dp batch_indexed and all_pairs handle exact boundaries and OpenMP merge", {
  sp_dup <- cbind(mz = c(100.0, 100.0), intensity = c(50.0, 50.0))
  res_dup <- gnps_chain_dp_batch_wrapper(
    x = sp_dup,
    xPrecursorMz = 300.0,
    y_list = list(sp_dup),
    yPrecursorMz = 300.0,
    tolerance = 0,
    ppm = 10,
    y_idx = 1L
  )
  expect_equal(res_dup[1L, 1L], 0.5, tolerance = 1e-12)
  expect_error(
    gnps_chain_dp_batch_wrapper(
      x = sp_dup,
      xPrecursorMz = 300.0,
      y_list = list(sp_dup),
      yPrecursorMz = 300.0,
      tolerance = Inf,
      ppm = 10,
      y_idx = 1L
    ),
    "gnps_chain_dp_batch_core_api failed"
  )

  # All-pairs n == 2, tolerance == 0, threshold == 0 / 1, matched_peaks boundary
  sp_two_valid <- cbind(mz = c(100.0, 200.0), intensity = c(50.0, 50.0))
  ap_two <- gnps_chain_dp_all_pairs_wrapper(
    x_list = list(sp_two_valid, sp_two_valid),
    xPrecursorMz = NULL,
    tolerance = 0,
    ppm = 10,
    threshold = 1,
    matched_peaks = 2L
  )
  expect_identical(ap_two$feature_id, 1L)
  expect_identical(ap_two$target_id, 2L)
  expect_equal(ap_two$score, 1.0, tolerance = 1e-12)
  expect_identical(ap_two$matched_peaks, 2L)

  expect_error(
    gnps_chain_dp_all_pairs_wrapper(
      x_list = list(sp_two_valid, sp_two_valid),
      xPrecursorMz = NULL,
      tolerance = Inf,
      ppm = 10
    ),
    "invalid tolerance or ppm"
  )

  ap_zero <- gnps_chain_dp_all_pairs_wrapper(
    x_list = list(sp_two_valid, cbind(mz = 900.0, intensity = 50.0)),
    xPrecursorMz = NULL,
    tolerance = 0.01,
    ppm = 10,
    threshold = 0,
    matched_peaks = NULL
  )
  expect_identical(ap_zero$feature_id, 1L)
  expect_identical(ap_zero$target_id, 2L)
  expect_identical(ap_zero$score, 0.0)
  expect_identical(ap_zero$matched_peaks, 0L)

  # Tight 1e-6 vs 1e-5 ppm window check (20 ppm gap must not match at 5 ppm)
  ap_ppm <- gnps_chain_dp_all_pairs_wrapper(
    x_list = list(
      cbind(mz = 500.0, intensity = 100.0),
      cbind(mz = 500.01, intensity = 100.0)
    ),
    xPrecursorMz = NULL,
    tolerance = 0,
    ppm = 5,
    threshold = 0.5
  )
  expect_identical(length(ap_ppm$feature_id), 0L)

  # n = 40 triggers OpenMP parallel merge path (n > 32) and qsort comparator
  sp_40 <- lapply(seq_len(40L), function(k) {
    cbind(mz = c(100.0, 200.0), intensity = c(100.0, 50.0 + k))
  })
  ap_omp <- gnps_chain_dp_all_pairs_wrapper(
    x_list = sp_40,
    xPrecursorMz = NULL,
    tolerance = 0.01,
    ppm = 10,
    threshold = 0.5
  )
  expect_identical(length(ap_omp$feature_id), 780L)
  expect_identical(
    order(ap_omp$feature_id, ap_omp$target_id),
    seq_along(ap_omp$feature_id)
  )
})

test_that("hungarian_max_weight_wrapper allows unmatched rows via dummy columns", {
  expect_identical(
    hungarian_max_weight_wrapper(matrix(-5, nrow = 1L, ncol = 1L))[[1L]],
    NA_integer_
  )
  expect_identical(
    hungarian_max_weight_wrapper(matrix(c(-5, -2), nrow = 1L, ncol = 2L))[[1L]],
    NA_integer_
  )
})

test_that("sparse_bipartite_max_weight_wrapper handles stale best_dummy_delta and matches brute force", {
  bf_opt <- function(n_l, n_r, rows, cols, w, tol = 1e-11) {
    state <- new.env(parent = emptyenv())
    state$best <- 0
    state$all_sets <- list()
    dfs <- function(i, used_r, cur_w, picked) {
      if (i > n_l) {
        if (cur_w > state$best + tol) {
          state$best <- cur_w
          state$all_sets <- list(picked)
        } else if (abs(cur_w - state$best) <= tol) {
          state$all_sets[[length(state$all_sets) + 1L]] <- picked
        }
        return(invisible(NULL))
      }
      dfs(i + 1L, used_r, cur_w, picked)
      for (e in which(rows == i & w > 0)) {
        j <- cols[[e]]
        if (!used_r[[j]]) {
          used_r[[j]] <- TRUE
          dfs(i + 1L, used_r, cur_w + w[[e]], c(picked, e))
          used_r[[j]] <- FALSE
        }
      }
    }
    dfs(1L, rep(FALSE, n_r), 0, integer(0L))
    sort(unique(unlist(state$all_sets)))
  }

  # Deterministic 8-edge stale best_dummy_delta regression (target_r == -1)
  r8 <- c(6L, 2L, 5L, 6L, 3L, 6L, 4L, 5L)
  c8 <- c(2L, 4L, 3L, 5L, 3L, 4L, 6L, 4L)
  w8 <- c(12, 12, 10, 12, 8, 10, 15, 8)
  expect_identical(
    sort(sparse_bipartite_max_weight_wrapper(6L, 6L, r8, c8, w8)),
    c(1L, 2L, 3L, 4L, 7L)
  )

  # Deterministic 14-edge stale best_dummy_delta regression (target_r == -1)
  r14 <- c(2L, 5L, 2L, 3L, 1L, 2L, 5L, 2L, 2L, 6L, 1L, 4L, 6L, 4L)
  c14 <- c(4L, 2L, 2L, 4L, 3L, 1L, 6L, 6L, 3L, 1L, 5L, 6L, 2L, 1L)
  w14 <- c(8, 12, 1, 15, 15, 20, 15, 2, 8, 20, 12, 12, 15, 10)
  expect_identical(
    sort(sparse_bipartite_max_weight_wrapper(6L, 6L, r14, c14, w14)),
    c(4L, 5L, 6L, 7L, 13L)
  )

  # 300-trial adversarial 6x6 tie-heavy sparse fuzz against brute force
  set.seed(20261220L)
  wpool <- c(1, 2, 3, 5, 8, 10, 12, 15, 20)
  for (trial in seq_len(300L)) {
    m <- sample(7:14, 1L)
    pairs <- sample(36L, m)
    rr <- ((pairs - 1L) %% 6L) + 1L
    cc <- ((pairs - 1L) %/% 6L) + 1L
    ww <- sample(wpool, m, replace = TRUE)
    expect_identical(
      sort(sparse_bipartite_max_weight_wrapper(6L, 6L, rr, cc, ww)),
      bf_opt(6L, 6L, rr, cc, ww),
      info = paste("trial =", trial)
    )
  }
})

test_that("GNPS C kernels clamp scores to [0, 1], preserve scaling, and reject bad inputs", {
  set.seed(42L)
  for (k in seq_len(200L)) {
    n <- sample(1:25, 1L)
    mz <- sort(cumsum(runif(n, 0.5, 50)))
    ints <- 10^runif(n, -2, 6)
    sp <- cbind(mz = mz, intensity = ints)
    res <- gnps_chain_dp_wrapper(
      sp,
      sp,
      xPrecursorMz = 500.0,
      yPrecursorMz = 500.0,
      tolerance = 0.01,
      ppm = 10,
      matchedPeaksCount = TRUE
    )
    expect_true(all(is.finite(res)), info = paste("k =", k))
    expect_lte(res[[1L]], 1.0)
    expect_lte(res[[3L]], 1.0)
    expect_lte(res[[4L]], 1.0)
  }

  # Intensity-scaling invariance
  sp1 <- cbind(mz = c(100, 150, 200), intensity = c(10, 50, 25))
  sp2 <- cbind(mz = c(100, 150.002, 220), intensity = c(8, 40, 12))
  r_base <- gnps_chain_dp_wrapper(sp1, sp2, 300, 300, 0.01, 10, TRUE)
  r_scaled <- gnps_chain_dp_wrapper(
    cbind(mz = sp1[, 1L], intensity = sp1[, 2L] * 1e6),
    cbind(mz = sp2[, 1L], intensity = sp2[, 2L] * 1e-4),
    300,
    300,
    0.01,
    10,
    TRUE
  )
  expect_equal(r_scaled, r_base, tolerance = 1e-12)

  # N=1 and N=2 NA / NaN / negative intensity safety across all C entry points
  bad_specs <- list(
    cbind(mz = 100.0, intensity = NA_real_),
    cbind(mz = 100.0, intensity = NaN),
    cbind(mz = 100.0, intensity = -5.0),
    cbind(mz = c(100.0, 150.0), intensity = c(10.0, NA_real_)),
    cbind(mz = c(100.0, 150.0), intensity = c(10.0, NaN)),
    cbind(mz = c(100.0, 150.0), intensity = c(10.0, -1.0)),
    cbind(mz = c(100.0, 150.0), intensity = c(10.0, Inf))
  )
  good_1 <- cbind(mz = 100.0, intensity = 10.0)
  good_2 <- cbind(mz = c(100.0, 150.0), intensity = c(10.0, 20.0))
  for (bs in bad_specs) {
    ref <- if (nrow(bs) == 1L) good_1 else good_2
    expect_identical(gnps_wrapper(bs, ref), c(0, 0, 0, 0))
    expect_identical(gnps_wrapper(ref, bs), c(0, 0, 0, 0))
    expect_identical(
      gnps_chain_dp_wrapper(bs, ref, 300, 300, 0.01, 10, TRUE),
      c(0, 0, 0, 0)
    )
    expect_identical(
      gnps_chain_dp_wrapper(ref, bs, 300, 300, 0.01, 10, TRUE),
      c(0, 0, 0, 0)
    )
    bmat <- gnps_chain_dp_batch_wrapper(
      bs,
      300,
      list(ref, ref),
      c(300, 300),
      0.01,
      10
    )
    expect_identical(unname(bmat), matrix(0, nrow = 2L, ncol = 4L))
    ap <- gnps_chain_dp_all_pairs_wrapper(
      list(bs, ref),
      c(300, 300),
      0.01,
      10,
      threshold = 0
    )
    expect_identical(ap$score, 0.0)
    expect_identical(ap$matched_peaks, 0L)
  }

  # Indexed batch rejects non-finite m/z values in query and library
  sp_na_mz <- cbind(mz = c(100.0, NA_real_), intensity = c(10.0, 20.0))
  expect_error(
    gnps_chain_dp_batch_wrapper(
      sp_na_mz,
      300,
      list(good_2),
      300,
      0.01,
      10,
      y_idx = 1L
    ),
    "finite and sorted"
  )
  expect_error(
    gnps_chain_dp_batch_wrapper(
      good_2,
      300,
      list(sp_na_mz),
      300,
      0.01,
      10,
      y_idx = 1L
    ),
    "finite and sorted"
  )
})

test_that("symmetric all-pairs agrees with pairwise matched_peaks and C validates m/z order", {
  x <- cbind(mz = c(100.0, 100.015, 200.0), intensity = c(50.0, 50.0, 100.0))
  y <- cbind(mz = c(100.008, 100.025, 200.0), intensity = c(50.0, 50.0, 100.0))
  sym_pw <- gnps_chain_dp_wrapper(
    x,
    y,
    500.0,
    500.0,
    tolerance = 0.01,
    ppm = 0,
    matchedPeaksCount = TRUE,
    symmetric = TRUE
  )
  sym_ap <- gnps_chain_dp_all_pairs_wrapper(
    list(x, y),
    xPrecursorMz = c(500.0, 500.0),
    tolerance = 0.01,
    ppm = 0,
    threshold = 0,
    matched_peaks = 0L,
    symmetric = TRUE
  )
  expect_equal(sym_ap$score, sym_pw[[1L]], tolerance = 1e-12)
  expect_equal(sym_ap$matched_peaks, sym_pw[[2L]])

  # C_gnps_chain_dp and C_gnps_chain_dp_batch reject unsorted m/z
  unsorted <- cbind(mz = c(200.0, 100.0), intensity = c(10.0, 20.0))
  expect_error(
    gnps_chain_dp_wrapper(unsorted, y, 500.0, 500.0, 0.01, 0),
    "finite and sorted"
  )
  expect_error(
    gnps_chain_dp_batch_wrapper(y, 500.0, list(unsorted), 500.0, 0.01, 0),
    "finite and sorted"
  )

  # Dynamic big_cost in C_hungarian_max_weight handles weights > 1e15
  big_w <- matrix(c(1e16, -Inf, 1e15, 2e16), nrow = 2L, byrow = TRUE)
  res_big <- hungarian_max_weight_wrapper(big_w)
  expect_identical(res_big[[1L]], c(1L, 2L))

  # big_cost overflow clamps cleanly to 1e300 without producing NaN/Inf
  huge_w <- matrix(c(1e306, 0, 0, 1e306), nrow = 2L, byrow = TRUE)
  expect_identical(hungarian_max_weight_wrapper(huge_w)[[1L]], c(1L, 2L))

  # Duplicate m/z where the second row has negative or NaN intensity returns 0
  x_dup_neg <- cbind(mz = c(100.0, 100.0), intensity = c(10.0, -1.0))
  x_dup_nan <- cbind(mz = c(100.0, 100.0), intensity = c(10.0, NaN))
  y_dup_ok <- cbind(mz = c(100.0, 100.0), intensity = c(10.0, 10.0))
  expect_identical(gnps_wrapper(x_dup_neg, y_dup_ok), c(0, 0, 0, 0))
  expect_identical(gnps_wrapper(x_dup_nan, y_dup_ok), c(0, 0, 0, 0))
})

test_that("R_unload_tima releases thread-local GNPS scratch buffers cleanly", {
  pkg_dir <- system.file(package = "tima")
  skip_if(
    !nzchar(pkg_dir) || !dir.exists(file.path(pkg_dir, "libs")),
    "Installed tima DLL unavailable in this test context"
  )
  script_file <- withr::local_tempfile(fileext = ".R")
  writeLines(
    c(
      sprintf(".libPaths(%s)", paste(deparse(.libPaths()), collapse = "")),
      "q <- cbind(mz = c(100.0, 120.0, 150.0), intensity = c(100.0, 60.0, 40.0))",
      "y <- cbind(mz = c(100.0, 120.0, 150.0), intensity = c(50.0, 80.0, 40.0))",
      "r <- tima:::gnps_chain_dp_wrapper(q, y, 300.0, 320.0, 0.01, 10, TRUE)",
      "stopifnot(all(is.finite(r)))",
      "p <- getLoadedDLLs()[[\"tima\"]][[\"path\"]]",
      "dyn.unload(p)",
      "stopifnot(!\"tima\" %in% names(getLoadedDLLs()))"
    ),
    script_file
  )
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script_file)),
    stdout = FALSE,
    stderr = FALSE
  )
  expect_identical(status, 0L)
})
