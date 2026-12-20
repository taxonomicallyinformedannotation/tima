#' @noRd
#' @title Transform SIRIUS CSI score
#'
#' @description This function transforms SIRIUS CSI (Compound Structure
#'     Identification)
#'     scores using a sigmoid function. The transformation maps raw scores to a
#'     0-1 range for better interpretability.
#'
#' @details This is an experimental transformation not officially approved by
#' SIRIUS developers. The sigmoid function is: 1 / (1 + exp(-(score + K) /
#'     scale))
#'
#'     SIRIUS CSI:FingerID scores are expected to be log-likelihood-like values
#'     on (-Inf, 0], where values closer to 0 are better. A practical rule of
#'     thumb is:
#'     \itemize{
#'       \item score > -10: excellent/awesome
#'       \item score > -100: acceptable/okay
#'       \item score <= -100: weak/low confidence
#'     }
#'
#'     The defaults K = 100 and scale = 20 place the sigmoid midpoint at
#'     score = -100 and strongly reward scores near 0:
#'     \itemize{
#'       \item score = -10  -> ~0.989
#'       \item score = -100 -> 0.500
#'       \item score = -200 -> ~0.007
#'     }
#'     Previous defaults (K = 50, scale = 10) placed the midpoint at -50 and
#'     compressed the useful range to [-70, -30], mapping most realistic SIRIUS
#'     hits to near-zero scores.
#'
#' @include validations_utils.R
#' @include assert_utils.R
#'
#' @param csi_score [numeric] SIRIUS CSI score (expected mostly <= 0;
#'     can be negative, NA, NULL, or absent)
#' @param K [numeric] Shift parameter to adjust the sigmoid center
#'     (default: 100, midpoint at score = -100)
#' @param scale [numeric] Scale parameter controlling sigmoid steepness
#'     (default: 20)
#' @param zodiac_score [numeric] Optional SIRIUS Zodiac molecular formula
#'     network score in `[0, 1]`. When provided and finite, modulates the
#'     transformed CSI score by the formula confidence.
#'
#' @return Numeric transformed score in the range (0, 1), or NA if input is
#'     NA/NULL/absent
#'
#' @examples
#' \dontrun{
#' # Transform a single score
#' transform_score_sirius_csi(csi_score = -100)
#'
#' # Transform with custom parameters
#' transform_score_sirius_csi(csi_score = -100, K = 100, scale = 20)
#'
#' # Transformation
#' scores <- c(-300, -100, -10, -1, 0)
#' transform_score_sirius_csi(csi_score = scores)
#'
#' # Handle NA values
#' scores_with_na <- c(-100, NA, -10, -300)
#' transform_score_sirius_csi(csi_score = scores_with_na)
#'
#' # Handle missing/absent score
#' transform_score_sirius_csi()
#' }
transform_score_sirius_csi <- function(
  csi_score = NULL,
  K = 100,
  scale = 20,
  zodiac_score = NULL
) {
  if (is.null(csi_score)) {
    return(NA_real_)
  }

  if (!is.numeric(csi_score)) {
    cli::cli_abort(
      "csi_score must be numeric, NA, or NULL",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  assert_scalar_numeric(K, "K")
  assert_scalar_numeric(scale, "scale", min = .Machine$double.eps)

  # Apply sigmoid transformation: sigmoid((score + K) / scale)
  # This maps the shifted and scaled score to (0, 1)
  # NA values are preserved automatically
  score_dbl <- if (is.double(csi_score)) csi_score else as.double(csi_score)
  out <- 1 / (1 + exp(-(score_dbl + K) / scale))

  if (!is.null(zodiac_score)) {
    if (!is.numeric(zodiac_score)) {
      cli::cli_abort(
        "zodiac_score must be numeric, NA, or NULL",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
    z_dbl <- rep_len(as.double(zodiac_score), length(out))
    ok_z <- !is.na(z_dbl) & is.finite(z_dbl)
    if (any(ok_z)) {
      z_clamped <- pmin(pmax(z_dbl[ok_z], 0), 1)
      out[ok_z] <- out[ok_z] * z_clamped
    }
  }

  out
}
