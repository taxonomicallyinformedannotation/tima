# msentropy ignores the dalton tolerance as soon as it gets a ppm one. On this
# scale, m/z values `dalton + ppm * mz * 1e-6` apart are `dalton` apart.
.rescale_mz_to_dalton_window <- function(mz, dalton, ppm) {
  rel <- ppm * 1e-6
  dalton / rel * log1p(rel * mz / dalton)
}

# Backend calls with the fixed arguments used by calculate_similarity();
# the tests replace them to reach the error branches.
.entropy_similarity_call <- function(
  query_spectrum,
  target_spectrum,
  dalton,
  ppm
) {
  max_mz <- MAX_MASS_DALTONS
  if (dalton > 0 && ppm > 0) {
    rescale <- function(mz) .rescale_mz_to_dalton_window(mz, dalton, ppm)
    query_spectrum[, 1L] <- rescale(query_spectrum[, 1L])
    target_spectrum[, 1L] <- rescale(target_spectrum[, 1L])
    max_mz <- rescale(max_mz)
    ppm <- -1
  }
  msentropy::calculate_entropy_similarity(
    peaks_a = query_spectrum,
    peaks_b = target_spectrum,
    min_mz = 0,
    max_mz = max_mz,
    noise_threshold = 0,
    ms2_tolerance_in_da = dalton,
    ms2_tolerance_in_ppm = ppm,
    max_peak_num = -1,
    clean_spectra = TRUE
  )
}

.gnps_chain_dp_call <- function(
  query_spectrum,
  target_spectrum,
  query_precursor,
  target_precursor,
  dalton,
  ppm
) {
  gnps_chain_dp_wrapper(
    x = query_spectrum,
    y = target_spectrum,
    xPrecursorMz = query_precursor,
    yPrecursorMz = target_precursor,
    tolerance = dalton,
    ppm = ppm,
    matchedPeaksCount = TRUE
  )
}

#' @title Calculate similarity between spectra
#'
#' @description Calculates similarity scores between query and
#'     target spectra using either entropy, cosine, or GNPS methods.
#'
#'     **Important:** For correct results with the GNPS and cosine methods,
#'     input spectra should be sanitized (unique, well-separated m/z values;
#'     no NaN; sorted by m/z). This is automatically done by
#'     [import_spectra()] with `sanitize = TRUE`.
#'
#' @include c_wrappers.R
#' @include sanitize_spectrum_matrix.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include assert_utils.R
#'
#' @param method [character] Similarity method: "entropy", "gnps", or "cosine"
#' @param query_spectrum [matrix] Numeric matrix with columns for mz and
#'     intensity
#' @param target_spectrum [matrix] Numeric matrix with columns for mz and
#'     intensity
#' @param query_precursor [numeric] Precursor m/z value for query
#' @param target_precursor [numeric] Precursor m/z value for target
#' @param dalton [numeric] Dalton tolerance for peak matching. Peaks match
#'     within the sum of the dalton and the ppm tolerance.
#' @param ppm [numeric] PPM tolerance for peak matching
#' @param return_matched_peaks [logical] Return matched peaks count?
#'     Default: FALSE
#' @param ... Additional arguments (currently unused)
#'
#' @return Scalar numeric similarity score (0-1) when
#'     `return_matched_peaks = FALSE`. When `return_matched_peaks = TRUE`,
#'     methods `"gnps"` and `"cosine"` return a numeric vector of length 4
#'     `c(score, matches, score_forward, score_reverse)` (`c(0.0, 0, 0.0, 0.0)`
#'     when an input spectrum has zero rows), while `"entropy"` returns
#'     `c(score, matches)` (`c(0.0, 0)` when an input spectrum has zero rows),
#'     with `matches` the number of one-to-one unshifted peak matches.
#'     Falls back to `0.0` (or zero-vector) if calculation fails.
#'
#' @family mass-spectrometry
#'
#' @export
#'
#' @examples
#' sp_1 <- cbind(
#'   mz = c(10, 36, 63, 91, 93),
#'   intensity = c(14, 15, 999, 650, 1)
#' )
#' precursor_1 <- 123.4567
#' precursor_2 <- precursor_1 + 14
#' sp_2 <- cbind(
#'   mz = c(10, 12, 50, 63, 105),
#'   intensity = c(35, 5, 16, 999, 450)
#' )
#' calculate_similarity(
#'   method = "entropy",
#'   query_spectrum = sp_1,
#'   target_spectrum = sp_2,
#'   query_precursor = precursor_1,
#'   target_precursor = precursor_2,
#'   dalton = 0.005,
#'   ppm = 10.0
#' )
#' calculate_similarity(
#'   method = "gnps",
#'   query_spectrum = sp_1,
#'   target_spectrum = sp_2,
#'   query_precursor = precursor_1,
#'   target_precursor = precursor_2,
#'   dalton = 0.005,
#'   ppm = 10.0,
#'   return_matched_peaks = TRUE
#' )
calculate_similarity <- function(
  method,
  query_spectrum,
  target_spectrum,
  query_precursor,
  target_precursor,
  dalton,
  ppm,
  return_matched_peaks = FALSE,
  ...
) {
  assert_choice(method, VALID_SIMILARITY_METHODS, "method")
  if (!is.matrix(query_spectrum) || !is.matrix(target_spectrum)) {
    cli::cli_abort(
      "Both {.arg query_spectrum} and {.arg target_spectrum} must be matrices",
      class = "tima_validation_error"
    )
  }
  if (ncol(query_spectrum) < 2L || ncol(target_spectrum) < 2L) {
    cli::cli_abort(
      "Spectra must have at least 2 columns (mz, intensity)",
      class = "tima_validation_error"
    )
  }
  assert_scalar_numeric(dalton, "dalton", min = 0)
  assert_scalar_numeric(ppm, "ppm", min = 0)
  assert_flag(return_matched_peaks, "return_matched_peaks")

  if (nrow(query_spectrum) == 0L || nrow(target_spectrum) == 0L) {
    if (!return_matched_peaks) {
      return(0.0)
    }
    return(if (method == "entropy") c(0.0, 0) else c(0.0, 0, 0.0, 0.0))
  }

  if (method == "entropy") {
    score <- tryCatch(
      .entropy_similarity_call(query_spectrum, target_spectrum, dalton, ppm),
      error = function(e) {
        log_warn("Entropy calculation failed: %s", e$message)
        0.0
      }
    )
    if (!return_matched_peaks) {
      return(score)
    }
    matched <- .entropy_matched_peaks(
      .normalize_spectrum_for_c(query_spectrum, dalton = dalton, ppm = ppm),
      .normalize_spectrum_for_c(target_spectrum, dalton = dalton, ppm = ppm),
      dalton,
      ppm
    )
    return(c(score, matched))
  }

  if (is.integer(query_spectrum)) {
    storage.mode(query_spectrum) <- "double"
  }
  if (is.integer(target_spectrum)) {
    storage.mode(target_spectrum) <- "double"
  }

  if (method == "gnps") {
    # Fused join + score in a single C call, O(n+m) chain-DP.
    result <- tryCatch(
      .gnps_chain_dp_call(
        query_spectrum = query_spectrum,
        target_spectrum = target_spectrum,
        query_precursor = query_precursor,
        target_precursor = target_precursor,
        dalton = dalton,
        ppm = ppm
      ),
      error = function(e) {
        log_warn("GNPS computation failed: %s", e$message)
        c(0.0, 0, 0.0, 0.0)
      }
    )
    return(if (return_matched_peaks) result else result[1L])
  }

  # Cosine: direct unshifted peak matching + cosine scoring (disable precursor shift)
  result <- tryCatch(
    .gnps_chain_dp_call(
      query_spectrum = query_spectrum,
      target_spectrum = target_spectrum,
      query_precursor = NA_real_,
      target_precursor = NA_real_,
      dalton = dalton,
      ppm = ppm
    ),
    error = function(e) {
      log_warn("Similarity calculation failed: %s", e$message)
      c(0.0, 0, 0.0, 0.0)
    }
  )
  if (return_matched_peaks) result else result[1L]
}

#' @noRd
.entropy_matched_peaks <- function(
  query_spectrum,
  target_spectrum,
  dalton,
  ppm
) {
  # msentropy reports no match count; count one-to-one unshifted matches
  tryCatch(
    .gnps_chain_dp_call(
      query_spectrum = query_spectrum,
      target_spectrum = target_spectrum,
      query_precursor = NA_real_,
      target_precursor = NA_real_,
      dalton = dalton,
      ppm = ppm
    )[[2L]],
    error = function(e) {
      log_warn("Matched-peak count failed: %s", e$message)
      0
    }
  )
}
