#' @title Check if a spectrum matrix is sanitized
#'
#' @description Fast check that a peak matrix has the properties required
#'     by the C-level GNPS scoring functions:
#'     \itemize{
#'       \item m/z values sorted in ascending order
#'       \item No duplicate m/z within matching tolerance
#'       \item All m/z and intensity values finite (no NaN, NA, or Inf)
#'       \item Strictly positive intensities
#'     }
#'
#' @param spectrum [matrix] Numeric matrix with at least 2 columns (mz,
#'     intensity)
#' @param tolerance [numeric] Absolute tolerance in Daltons (default:
#'     0.01)
#' @param ppm [numeric] Relative tolerance in ppm (default: 10)
#'
#' @return Logical scalar: TRUE if the spectrum is sanitized, FALSE otherwise.
#'
#' @keywords internal
is_spectrum_sanitized <- function(spectrum, tolerance = 0.01, ppm = 10) {
  # Bulletproof: never produce NA, never error - only TRUE or FALSE
  tryCatch(
    {
      if (is.null(spectrum)) {
        return(TRUE)
      }
      if (!is.matrix(spectrum) || !is.double(spectrum)) {
        return(FALSE)
      }
      if (ncol(spectrum) < 2L) {
        return(FALSE)
      }
      if (nrow(spectrum) == 0L) {
        return(TRUE)
      }

      mz <- spectrum[, 1L]
      int <- spectrum[, 2L]

      if (!all(is.finite(mz)) || !all(is.finite(int)) || !all(int > 0)) {
        return(FALSE)
      }
      if (nrow(spectrum) == 1L) {
        return(TRUE)
      }

      # Check sorted
      if (is.unsorted(mz, na.rm = FALSE)) {
        return(FALSE)
      }

      # Check for duplicates within tolerance
      diffs <- diff(mz)
      allowed <- tolerance + ppm * mz[-length(mz)] * 1e-6
      if (any(diffs <= allowed, na.rm = TRUE)) {
        return(FALSE)
      }

      TRUE
    },
    error = function(e) FALSE
  )
}

#' @title Sanitize a spectrum matrix for C-level scoring
#'
#' @description Lightweight sanitization of a peak matrix (mz, intensity)
#'     to meet the requirements of the GNPS C scoring functions. This is a
#'     fallback for spectra that were not pre-processed via
#'     [sanitize_spectra()] / [import_spectra()].
#'
#'     Operations performed:
#'     \enumerate{
#'       \item Remove rows with NaN or NA values
#'       \item Sort by m/z
#'       \item Merge peaks within tolerance (intensity-weighted mean m/z,
#'             summed intensity)
#'     }
#'
#' @param spectrum [matrix] Numeric matrix with at least 2 columns (mz,
#'     intensity)
#' @param tolerance [numeric] Absolute tolerance in Daltons (default:
#'     0.01)
#' @param ppm [numeric] Relative tolerance in ppm (default: 10)
#'
#' @return A sanitized numeric matrix with columns mz and intensity.
#'     May have fewer rows than input. Returns a 0-row matrix if all
#'     peaks are removed.
#'
#' @keywords internal
sanitize_spectrum_matrix <- function(spectrum, tolerance = 0.01, ppm = 10) {
  if (!is.matrix(spectrum)) {
    return(spectrum)
  }
  if (nrow(spectrum) == 0L) {
    if (is.double(spectrum)) {
      return(spectrum)
    }
    return(matrix(
      numeric(0L),
      ncol = 2L,
      dimnames = list(NULL, c("mz", "intensity"))
    ))
  }
  if (!is.numeric(spectrum) || ncol(spectrum) < 2L) {
    return(matrix(
      numeric(0L),
      ncol = 2L,
      dimnames = list(NULL, c("mz", "intensity"))
    ))
  }

  mz <- as.double(spectrum[, 1L])
  int <- as.double(spectrum[, 2L])

  # 1. Remove NaN/NA rows and non-positive intensities
  valid <- is.finite(mz) & is.finite(int) & (int > 0)
  if (!all(valid)) {
    mz <- mz[valid]
    int <- int[valid]
  }

  n <- length(mz)
  if (n == 0L) {
    return(matrix(
      numeric(0L),
      ncol = 2L,
      dimnames = list(NULL, c("mz", "intensity"))
    ))
  }

  # 2. Sort by m/z only if needed
  if (n > 1L && is.unsorted(mz, na.rm = FALSE)) {
    ord <- order(mz)
    mz <- mz[ord]
    int <- int[ord]
  }

  if (n == 1L) {
    return(cbind(mz = mz, intensity = int))
  }

  diffs <- diff(mz)
  allowed <- tolerance + ppm * mz[-n] * 1e-6
  if (!any(diffs <= allowed, na.rm = TRUE)) {
    return(cbind(mz = mz, intensity = int))
  }

  # 3. Merge peaks within tolerance (greedy: merge consecutive close peaks)
  merged_mz <- numeric(n)
  merged_int <- numeric(n)
  k <- 1L
  merged_mz[1L] <- mz[1L] * int[1L]
  merged_int[1L] <- int[1L]

  i <- 2L
  repeat {
    # Current group representative m/z
    rep_mz <- merged_mz[k] / merged_int[k]
    allowed <- tolerance + ppm * rep_mz * 1e-6
    if (mz[i] - rep_mz <= allowed) {
      # Merge into current group (intensity-weighted m/z, summed intensity)
      merged_mz[k] <- merged_mz[k] + mz[i] * int[i]
      merged_int[k] <- merged_int[k] + int[i]
    } else {
      # Finalize current group, start new one
      merged_mz[k] <- merged_mz[k] / merged_int[k]
      k <- k + 1L
      merged_mz[k] <- mz[i] * int[i]
      merged_int[k] <- int[i]
    }
    if (i == n) {
      break
    }
    i <- i + 1L
  }
  # Finalize last group
  merged_mz[k] <- merged_mz[k] / merged_int[k]

  cbind(mz = merged_mz[seq_len(k)], intensity = merged_int[seq_len(k)])
}
