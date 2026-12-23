#' @title Normalize retention times to minutes
#' @description Converts a numeric retention time vector to minutes, either
#'     from an explicit `unit` or by detection (`unit = "auto"`). Detection
#'     reads the values as minutes when their 95th percentile is at most 60
#'     and as seconds when it is above 240. In between, a run of up to 4 min
#'     in seconds cannot be told from a run longer than 1 h in minutes, so
#'     detection aborts and `rt_unit` must be set explicitly.
#'
#' @include logs_utils.R
#' @param rt_vec [numeric] Vector (character allowed; will be coerced)
#'     of retention times.
#' @param unit [character] One of 'auto', 'seconds', or
#'     'minutes'.
#' @param quiet [logical] If FALSE, logs detection/conversion
#'     decisions.
#'
#' @return Numeric vector of RTs in minutes.
#' @keywords internal
normalize_rt_to_minutes <- function(
  rt_vec,
  unit = c("auto", "seconds", "minutes"),
  quiet = FALSE
) {
  unit <- match.arg(unit)
  if (is.null(rt_vec)) {
    return(rt_vec)
  }
  if (is.character(rt_vec)) {
    n_na_before <- sum(is.na(rt_vec))
    rt_vec <- suppressWarnings(as.numeric(rt_vec))
    n_na_new <- sum(is.na(rt_vec)) - n_na_before
    if (n_na_new > 0L && !quiet) {
      log_warn(
        "Retention time coercion introduced %d NA value(s)",
        n_na_new
      )
    }
  }

  if (!is.numeric(rt_vec)) {
    cli::cli_abort(
      "rt_vec must be coercible to numeric",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (length(rt_vec) == 0L) {
    return(rt_vec)
  }

  rts <- rt_vec
  rts_finite <- rts[is.finite(rts)]
  if (length(rts_finite) == 0L) {
    return(rts)
  }

  decided_unit <- unit
  if (unit == "auto") {
    q95 <- stats::quantile(x = rts_finite, probs = 0.95, na.rm = TRUE, type = 7)
    if (q95 > 60 && q95 <= 240) {
      cli::cli_abort(
        c(
          "cannot tell whether retention times are in seconds or minutes",
          "x" = paste0(
            "95th percentile = ",
            format(as.numeric(q95)),
            ": a run of up to 4 min in seconds or longer than 1 h in minutes"
          ),
          "i" = "set `rt_unit` to 'seconds' or 'minutes'"
        ),
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
    decided_unit <- if (q95 > 240) "seconds" else "minutes"
  }
  if (!quiet) {
    log_debug(
      "Feature RT normalization: detected unit '%s' (requested: '%s')",
      decided_unit,
      unit
    )
  }

  if (decided_unit == "seconds") {
    rts <- rts / 60
    if (!quiet) {
      log_info(
        "Converted feature retention times from seconds to minutes"
      )
    }
  }

  rts
}
