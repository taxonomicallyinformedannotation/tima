#' Compute evidence-aware weighted sum (row-wise for data frames)
#'
#' @param ... [numeric] Columns/vectors of component values (passed as
#'     separate arguments).
#' @param weights [numeric] Vector of non-negative weights (one per
#'     component).
#' @param include_coverage [logical] Whether to compute the per-row weight
#'     coverage fraction in `[0, 1]`.
#' @return List with `score` (weighted average over all components, with
#'     missing/non-finite entries contributing `0`) and `coverage` (fraction of
#'     total weight backed by finite evidence in `[0, 1]`, or `NULL` when
#'     `include_coverage = FALSE`). Rows with all missing/non-finite entries
#'     return `0` score and `0` coverage. Rows where all weights are zero
#'     return `NA`.
#' @keywords internal
compute_weighted_components <- function(
  ...,
  weights,
  include_coverage = TRUE
) {
  values <- list(...)

  if (length(values) != length(weights)) {
    cli::cli_abort(
      c(
        "number of value vectors must equal number of weights",
        "x" = paste0("values=", length(values), "; weights=", length(weights))
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (
    !all(vapply(
      X = values,
      FUN = is.numeric,
      logical(1L)
    ))
  ) {
    cli::cli_abort(
      "all value vectors must be numeric",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (!is.numeric(weights) || !all(is.finite(weights)) || any(weights < 0)) {
    cli::cli_abort(
      "weights must be finite, numeric, and non-negative",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  lens <- lengths(values)
  n <- if (length(lens) > 0L) max(lens) else 0L
  weight_sum <- sum(weights)
  if (weight_sum <= 0 || n == 0L) {
    return(list(
      score = rep(NA_real_, n),
      coverage = if (include_coverage) rep(NA_real_, n) else NULL
    ))
  }

  # Accumulate normalized weighted sum and evidence coverage directly
  w_norm <- weights / weight_sum
  active_k <- which(w_norm != 0)
  acc <- Reduce(
    function(st, k) {
      w <- w_norm[[k]]
      v <- values[[k]]
      if (length(v) != n) {
        v <- rep_len(v, n)
      }
      bad_mask <- !is.finite(v)
      cov_next <- if (include_coverage) {
        st$coverage + (!bad_mask) * w
      } else {
        NULL
      }
      if (any(bad_mask)) {
        v <- as.double(v)
        v[bad_mask] <- 0
      }
      term <- if (w == 1) as.double(v) else v * w
      list(score = st$score + term, coverage = cov_next)
    },
    active_k,
    init = list(
      score = numeric(n),
      coverage = if (include_coverage) numeric(n) else NULL
    )
  )

  acc
}

#' Compute weighted scores from evidence components
#'
#' @description Convenience wrapper around [compute_weighted_components()] that
#'   returns only the weighted score vector.
#'
#' @param ... [numeric] Columns/vectors of component values (passed as
#'   separate arguments).
#' @param weights [numeric] Vector of non-negative weights (one per
#'   component).
#'
#' @return Numeric vector of weighted scores (`0` for rows with all
#'   missing/non-finite evidence, `NA` when all weights are zero).
#' @keywords internal
compute_weighted_sum <- function(..., weights) {
  compute_weighted_components(
    ...,
    weights = weights,
    include_coverage = FALSE
  )$score
}
