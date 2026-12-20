## These wrappers are needed for compatibility with the targets package
## to prevent unnecessary re-running of steps that call C code.
## See https://github.com/ropensci/targets/issues/721
## A future improvement could return a hash of the source C file

#' @title Wrapper for the C function "gnps"
#'
#' @description Calculates GNPS-style spectral similarity score between
#'     two matched peak matrices (closest-match join as in MsCoreUtils, with
#'     exact resolution of direct/shifted conflicts; O(n+m) time).
#'
#'     **Spectra must be sanitized** before calling this function:
#'     no two peaks in the same spectrum should have m/z values close enough
#'     to match each other (i.e., |mz_i - mz_j| > tolerance), sorted by m/z,
#'     no NaN/NA. This is guaranteed by [sanitize_spectra()] via
#'     [import_spectra()]. See [sanitize_spectrum_matrix()] for a
#'     lightweight fallback.
#'
#' @param x Numeric matrix with matched peaks from query spectrum.
#'     Must have columns for mz and intensity.
#' @param y Numeric matrix with matched peaks from target spectrum.
#'     Must have columns for mz and intensity.
#'
#' @return A numeric vector of length 4:
#'   \item{\[1\]}{Numeric similarity score (0-1)}
#'   \item{\[2\]}{Numeric count of matched peaks}
#'   \item{\[3\]}{Numeric forward score (0-1)}
#'   \item{\[4\]}{Numeric reverse score (0-1)}
#'
#' @examples
#' \dontrun{
#' # Matched peaks from two spectra
#' x_peaks <- cbind(mz = c(100, 200), intensity = c(50, 100))
#' y_peaks <- cbind(mz = c(100, 200), intensity = c(45, 95))
#' result <- gnps_wrapper(x = x_peaks, y = y_peaks)
#' print(result\[1\])  # score
#' print(result\[2\])  # matches
#' }
#' @keywords internal
gnps_wrapper <- function(x, y) {
  .Call(C_gnps, x = x, y = y)
}

#' @title Wrapper for the C function "join_gnps"
#'
#' @description Performs GNPS-style peak matching between query and target
#'     mass lists with tolerance-based matching and precursor filtering
#'
#' @param x Numeric vector of query m/z values
#' @param y Numeric vector of target m/z values
#' @param xPrecursorMz Numeric precursor m/z for query spectrum
#' @param yPrecursorMz Numeric precursor m/z for target spectrum
#' @param tolerance Numeric value specifying the absolute tolerance in Daltons
#' @param ppm Numeric value specifying the relative tolerance in ppm
#'
#' @return A list with two integer vectors:
#'   \item{indices_x}{Indices of matched peaks in x}
#'   \item{indices_y}{Indices of matched peaks in y}
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' query_mz <- c(100.05, 200.10, 300.15)
#' target_mz <- c(100.06, 200.11, 400.20)
#' matches <- join_gnps_wrapper(
#'   x = query_mz,
#'   y = target_mz,
#'   xPrecursorMz = 500.0,
#'   yPrecursorMz = 500.0,
#'   tolerance = 0.01,
#'   ppm = 10
#' )
#' }
join_gnps_wrapper <- function(
  x,
  y,
  xPrecursorMz, # nolint: object_name_linter. C interface name.
  yPrecursorMz, # nolint: object_name_linter. C interface name.
  tolerance,
  ppm
) {
  .Call(
    C_join_gnps,
    x = x,
    y = y,
    xPrecursorMz = xPrecursorMz,
    yPrecursorMz = yPrecursorMz,
    tolerance = tolerance,
    ppm = ppm
  )
}

#' @title Wrapper for the C function "gnps_chain_dp"
#'
#' @description Fused GNPS join + score in a single C call. Performs
#'     peak matching and scoring internally without R-level allocation.
#'     Uses the closest-match join of MsCoreUtils with exact resolution of
#'     direct/shifted conflicts (O(n+m) time).
#'
#'     **Spectra must be sanitized** before calling this function:
#'     no two peaks in the same spectrum should have m/z values close enough
#'     to match each other (i.e., |mz_i - mz_j| > tolerance), sorted by m/z,
#'     no NaN/NA. This is guaranteed by [sanitize_spectra()] via
#'     [import_spectra()]. See [sanitize_spectrum_matrix()] for a
#'     lightweight fallback.
#'
#' @param x Numeric matrix with query spectrum peaks (mz, intensity).
#' @param y Numeric matrix with target spectrum peaks (mz, intensity).
#' @param xPrecursorMz Numeric precursor m/z for query spectrum
#' @param yPrecursorMz Numeric precursor m/z for target spectrum
#' @param tolerance Numeric value specifying the absolute tolerance in Daltons
#' @param ppm Numeric value specifying the relative tolerance in ppm
#' @param matchedPeaksCount Logical flag; if `TRUE`, return both score and
#'   matched-peak count, otherwise return score only.
#' @param symmetric Logical flag; if `TRUE`, average forward and reverse calls
#'   (`0.5 * (score(x, y) + score(y, x))`) so the score is strictly symmetric
#'   even when peaks are between `tolerance` and `2 * tolerance` apart.
#'   Default `FALSE` preserves exact `MsCoreUtils::join_gnps()` parity.
#'
#' @return A numeric vector of length 1 by default (score), or length 4 when
#'   `matchedPeaksCount = TRUE`
#'   (`c(score, matched_peaks, score_forward, score_reverse)`).
#'   Forward uses all query peaks (normalized by all query + matched library).
#'   Reverse uses all library peaks (normalized by matched query + all library).
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' query <- cbind(mz = c(100.05, 200.10, 300.15), intensity = c(100, 50, 25))
#' target <- cbind(mz = c(100.06, 200.11, 400.20), intensity = c(90, 45, 30))
#' result <- gnps_chain_dp_wrapper(
#'   x = query,
#'   y = target,
#'   xPrecursorMz = 500.0,
#'   yPrecursorMz = 500.0,
#'   tolerance = 0.01,
#'   ppm = 10
#' )
#' print(result\[1\])  # score
#' print(result\[2\])  # matches
#' print(result\[3\])  # forward score
#' print(result\[4\])  # reverse score
#' }
gnps_chain_dp_wrapper <- function(
  x,
  y,
  xPrecursorMz, # nolint: object_name_linter. C interface name.
  yPrecursorMz, # nolint: object_name_linter. C interface name.
  tolerance,
  ppm,
  matchedPeaksCount = FALSE, # nolint: object_name_linter. C interface name.
  symmetric = FALSE
) {
  res <- .Call(
    C_gnps_chain_dp,
    x,
    y,
    xPrecursorMz,
    yPrecursorMz,
    tolerance,
    ppm
  )

  if (isTRUE(symmetric)) {
    res_rev <- .Call(
      C_gnps_chain_dp,
      y,
      x,
      yPrecursorMz,
      xPrecursorMz,
      tolerance,
      ppm
    )
    res <- c(
      0.5 * (res[1L] + res_rev[1L]),
      0.5 * (res[2L] + res_rev[2L]),
      0.5 * (res[3L] + res_rev[4L]),
      0.5 * (res[4L] + res_rev[3L])
    )
  }

  if (matchedPeaksCount) res else res[1L]
}

#' @title Wrapper for the C function "gnps_chain_dp_batch"
#' @keywords internal
gnps_chain_dp_batch_wrapper <- function(
  x,
  xPrecursorMz,
  y_list,
  yPrecursorMz,
  tolerance,
  ppm,
  y_idx = NULL
) {
  if (!is.null(y_idx)) {
    return(.Call(
      C_gnps_chain_dp_batch_indexed,
      x,
      xPrecursorMz,
      y_list,
      yPrecursorMz,
      as.integer(y_idx),
      tolerance,
      ppm
    ))
  }
  .Call(
    C_gnps_chain_dp_batch,
    x,
    xPrecursorMz,
    y_list,
    yPrecursorMz,
    tolerance,
    ppm
  )
}

#' @title Wrapper for the C function "gnps_chain_dp_all_pairs"
#'
#' @param symmetric Logical flag; if `TRUE`, evaluates both directions via the
#'   C all-pairs kernel (without pre-filtering before averaging), averages the
#'   directional scores (`0.5 * (score(i, j) + score(j, i))`), takes the
#'   minimum matched-peak count across directions, and then applies `threshold`
#'   and `matched_peaks`. Default `FALSE` preserves exact
#'   `MsCoreUtils::join_gnps()` parity and single-pass filtering.
#' @keywords internal
gnps_chain_dp_all_pairs_wrapper <- function(
  x_list,
  xPrecursorMz,
  tolerance,
  ppm,
  threshold = NULL,
  matched_peaks = NULL,
  symmetric = FALSE
) {
  if (!isTRUE(symmetric) || length(x_list) < 2L) {
    return(.Call(
      C_gnps_chain_dp_all_pairs,
      x_list,
      xPrecursorMz,
      tolerance,
      ppm,
      threshold,
      matched_peaks
    ))
  }

  n <- length(x_list)
  ap_fwd <- .Call(
    C_gnps_chain_dp_all_pairs,
    x_list,
    xPrecursorMz,
    tolerance,
    ppm,
    NULL,
    NULL
  )
  rev_pre <- if (!is.null(xPrecursorMz)) rev(xPrecursorMz) else NULL
  ap_rev <- .Call(
    C_gnps_chain_dp_all_pairs,
    rev(x_list),
    rev_pre,
    tolerance,
    ppm,
    NULL,
    NULL
  )

  rev_f <- n + 1L - ap_rev$target_id
  rev_t <- n + 1L - ap_rev$feature_id
  key_fwd <- (as.double(ap_fwd$feature_id) - 1) * n + ap_fwd$target_id
  key_rev <- (as.double(rev_f) - 1) * n + rev_t
  m <- fastmatch::fmatch(key_fwd, key_rev)
  s_sym <- 0.5 * (ap_fwd$score + ap_rev$score[m])
  mp_sym <- as.integer(pmin(ap_fwd$matched_peaks, ap_rev$matched_peaks[m]))

  bins <- pmin(9L, pmax(0L, as.integer(s_sym[is.finite(s_sym)] * 10)))
  bin_counts <- as.double(tabulate(bins + 1L, nbins = 10L))

  keep <- rep.int(TRUE, length(s_sym))
  if (!is.null(threshold)) {
    keep <- keep & !is.na(s_sym) & s_sym >= threshold
  }
  if (!is.null(matched_peaks)) {
    keep <- keep & !is.na(mp_sym) & mp_sym >= matched_peaks
  }

  list(
    feature_id = ap_fwd$feature_id[keep],
    target_id = ap_fwd$target_id[keep],
    score = s_sym[keep],
    matched_peaks = mp_sym[keep],
    bin_counts = bin_counts
  )
}

#' @title Wrapper for the Hungarian maximum-weight C solver
#'
#' @param weight_mat Numeric matrix of assignment weights.
#'
#' @return List containing matched column indices, reduced cost matrix, and
#'   dummy reduced costs.
#' @keywords internal
hungarian_max_weight_wrapper <- function(weight_mat) {
  if (!is.double(weight_mat)) {
    storage.mode(weight_mat) <- "double"
  }
  .Call(C_hungarian_max_weight, weight_mat)
}

#' @title Wrapper for the sparse bipartite maximum-weight C solver
#'
#' @param k Integer number of left vertices.
#' @param m Integer number of right vertices.
#' @param row_idx Integer vector of 1-based left vertex indices.
#' @param col_idx Integer vector of 1-based right vertex indices.
#' @param weights Numeric vector of positive edge weights.
#' @param tol Numeric non-negative tolerance for tight residual edges.
#'
#' @return Integer vector of 1-based edge indices belonging to at least one
#'   maximum-weight bipartite matching.
#' @keywords internal
sparse_bipartite_max_weight_wrapper <- function(
  k,
  m,
  row_idx,
  col_idx,
  weights,
  tol = 1e-11
) {
  .Call(
    C_sparse_bipartite_max_weight,
    as.integer(k),
    as.integer(m),
    as.integer(row_idx),
    as.integer(col_idx),
    as.double(weights),
    as.double(tol)
  )
}

#' @title Wrapper for the C function "parse_mgf_peaks"
#'
#' @param pk_lines Character vector of trimmed MGF peak lines.
#' @param pk_blocks Integer vector mapping each line to its 1-based MGF block.
#' @param n_blocks Integer scalar total number of MGF blocks.
#'
#' @return NULL if no valid peak lines exist, otherwise a list containing
#'   valid block indices, sorted m/z vectors, and intensity vectors.
#' @keywords internal
parse_mgf_peaks_wrapper <- function(pk_lines, pk_blocks, n_blocks) {
  .Call(
    C_parse_mgf_peaks,
    pk_lines,
    as.integer(pk_blocks),
    as.integer(n_blocks)
  )
}
