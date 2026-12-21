#' @title Normalize retention times to minutes
#' @description Converts a numeric retention time vector to minutes, either
#'     from an explicit `unit` or by detection (`unit = "auto"`). Detection
#'     treats values as seconds if every non-missing RT is > 120 or the 95th
#'     percentile is > 180, i.e. if read as minutes the run would start after
#'     2 h or mostly elute after 3 h. When `unit = "auto"` and the 95th
#'     percentile falls in the ambiguous range (60, 240], a warning is
#'     emitted advising users to verify or set `rt_unit` explicitly.
#'     Seconds-scale runs shorter than 3 min are otherwise read as minutes;
#'     pass an explicit `unit` for those.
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
    min_val <- min(rts_finite, na.rm = TRUE)
    if ((min_val > 120) || (q95 > 180)) {
      decided_unit <- "seconds"
    } else {
      decided_unit <- "minutes"
    }
    if (!quiet && q95 > 60 && q95 <= 240) {
      log_warn(
        paste0(
          "Feature RT auto-detection is in the ambiguous range ",
          "(95th percentile = %.2f; treated as '%s'). ",
          "Short runs in seconds (<= 4 min) or long runs in minutes ",
          "(> 60 min) can be misclassified; set `rt_unit` explicitly ",
          "('seconds' or 'minutes') in prepare_features_tables or ",
          "prepare_params_advanced."
        ),
        as.numeric(q95),
        decided_unit
      )
    }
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
