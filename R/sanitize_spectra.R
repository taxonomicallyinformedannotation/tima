#' @title Sanitize spectra
#'
#' @description Sanitizes MS spectra by removing noise, precursor peaks,
#'   electronic artifacts, and empty spectra. Applies optional absolute
#'   thresholding, adaptive m/z-aware noise-floor denoising, an ultra-low
#'   relative base-peak floor, optional corpus-level recurring artifact
#'   detection/masking, intensity scaling, and normalization. Peaks above the
#'   precursor m/z are removed too, unless the precursor is multiply charged.
#'
#' @include logs_utils.R
#' @param spectra [Spectra] Spectra object from the Spectra package.
#' @param cutoff [numeric] Absolute minimal intensity threshold (default:
#'   `NULL`). Peaks below this intensity are removed. When `NULL` or `0`,
#'   only strictly positive peaks are retained before adaptive denoising.
#' @param dalton [numeric] Dalton tolerance for peak matching (default: 0.01).
#' @param min_fragments [integer] Minimum number of fragment peaks a spectrum
#'   must have after cleaning to be retained (default: 1). Spectra with fewer
#'   peaks are discarded.
#' @param ppm [numeric] PPM tolerance for peak matching (default: 10).
#' @param relative_intensity [numeric] Relative base-peak intensity cutoff in
#'   `[0, 1)` applied before peak normalization (default:
#'   `DEFAULT_MS2_RELATIVE_INTENSITY`, `0.0001`). `0` disables relative
#'   filtering.
#' @param adaptive_noise [logical] Whether to apply post-precursor,
#'   post-FT-artifact adaptive m/z-aware noise-floor denoising and the local
#'   minor-peak density cap (default: `DEFAULT_MS2_ADAPTIVE_NOISE`, `TRUE`).
#'   Both only remove peaks below 1% of the base peak, the noise threshold of
#'   \code{msentropy::clean_spectrum()}: above it, the fragments of a clean
#'   spectrum cannot be told apart from a noise floor.
#' @param artifact_min_prevalence [numeric] Minimum precursor prevalence fraction
#'   in `(0, 1]` required to flag a tight flat-intensity m/z spike as a
#'   recurring artifact (default: `DEFAULT_MS2_ARTIFACT_MIN_PREVALENCE`, `0.25`),
#'   or `NULL` to disable artifact checking.
#' @param artifact_min_spectra [integer] Minimum number of non-empty spectra
#'   before checking for recurring corpus artifacts (default:
#'   `DEFAULT_MS2_ARTIFACT_MIN_SPECTRA`, `20L`).
#' @param artifact_max_rel_mad [numeric] Maximum relative MAD of raw intensity
#'   for flagging flat-intensity artifacts (default:
#'   `DEFAULT_MS2_ARTIFACT_MAX_REL_MAD`, `0.5`).
#' @param artifact_min_precursor_span [numeric] Minimum precursor m/z span (Da)
#'   across spectra sharing a candidate artifact (default:
#'   `DEFAULT_MS2_ARTIFACT_MIN_PRECURSOR_SPAN`, `20`).
#' @param mask_recurring_artifacts [logical] Whether flagged recurring
#'   electronic-artifact peaks are removed during sanitization (default:
#'   `DEFAULT_MS2_MASK_RECURRING_ARTIFACTS`, `FALSE`).
#'
#' @return A sanitized `Spectra` object with noise removed and attribute
#'   `"tima_recurring_artifacts"` summarizing any detected recurring peaks.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' data.frame(
#'   FEATURE_ID = c("FT001", "FT002", "FT003"),
#'   mz = c(list(123.4567, 234.5678, 345.6789))
#' ) |>
#'   Spectra::Spectra() |>
#'   sanitize_spectra()
#' }
sanitize_spectra <- function(
  spectra,
  cutoff = NULL,
  dalton = 0.01,
  min_fragments = 1L,
  ppm = 10,
  relative_intensity = DEFAULT_MS2_RELATIVE_INTENSITY,
  adaptive_noise = DEFAULT_MS2_ADAPTIVE_NOISE,
  artifact_min_prevalence = DEFAULT_MS2_ARTIFACT_MIN_PREVALENCE,
  artifact_min_spectra = DEFAULT_MS2_ARTIFACT_MIN_SPECTRA,
  artifact_max_rel_mad = DEFAULT_MS2_ARTIFACT_MAX_REL_MAD,
  artifact_min_precursor_span = DEFAULT_MS2_ARTIFACT_MIN_PRECURSOR_SPAN,
  mask_recurring_artifacts = DEFAULT_MS2_MASK_RECURRING_ARTIFACTS
) {
  validated <- .validate_sanitize_spectra_inputs(
    spectra = spectra,
    cutoff = cutoff,
    dalton = dalton,
    ppm = ppm,
    min_fragments = min_fragments,
    relative_intensity = relative_intensity,
    adaptive_noise = adaptive_noise,
    artifact_min_prevalence = artifact_min_prevalence,
    artifact_min_spectra = artifact_min_spectra,
    artifact_max_rel_mad = artifact_max_rel_mad,
    artifact_min_precursor_span = artifact_min_precursor_span,
    mask_recurring_artifacts = mask_recurring_artifacts
  )
  min_fragments <- validated$min_fragments
  artifact_min_spectra <- validated$artifact_min_spectra

  n_initial <- length(spectra)
  if (n_initial == 0L) {
    log_warn("No spectra to sanitize")
    attr(spectra, "tima_recurring_artifacts") <- .empty_recurring_artifacts_df()
    return(spectra)
  }

  log_info(
    "Sanitizing %d spectra (cutoff: %s, adaptive_noise: %s, relative_intensity: %.4f)",
    n_initial,
    ifelse(is.null(cutoff), "none", as.character(cutoff)),
    as.character(adaptive_noise),
    relative_intensity
  )

  n_before <- length(spectra)

  log_debug("Pre-filtering NaN/Inf values from peak matrices")
  spectra@backend@peaksData <- lapply(
    spectra@backend@peaksData,
    .strip_nan_peak_rows
  )

  min_pos <- max(cutoff %||% 0, .Machine$double.xmin)
  spectra <- spectra |>
    Spectra::dropNaSpectraVariables() |>
    Spectra::reduceSpectra(tolerance = dalton, ppm = ppm) |>
    Spectra::filterFourierTransformArtefacts() |>
    Spectra::addProcessing(
      .remove_precursor_peaks,
      tolerance = dalton,
      ppm = ppm,
      spectraVariables = c("precursorMz", "precursorCharge")
    ) |>
    Spectra::combinePeaks(tolerance = dalton, ppm = ppm) |>
    # Peaks must be strictly positive for the similarity kernels
    Spectra::filterIntensity(intensity = c(min_pos, Inf)) |>
    Spectra::applyProcessing()

  if (isTRUE(adaptive_noise) || relative_intensity > 0) {
    denoise_res <- .apply_ms2_denoising(
      spectra@backend@peaksData,
      adaptive_noise = adaptive_noise,
      relative_intensity = relative_intensity
    )
    spectra@backend@peaksData <- denoise_res$peaks
    if (denoise_res$n_peaks_removed > 0L) {
      log_debug(
        "MS2 denoising (adaptive=%s, rel=%.4f): removed %d peaks across %d spectra",
        as.character(adaptive_noise),
        relative_intensity,
        denoise_res$n_peaks_removed,
        denoise_res$n_spectra_affected
      )
    }
    rm(denoise_res)
  }

  art_res <- .detect_and_mask_recurring_artifacts(
    spectra = spectra,
    dalton = dalton,
    ppm = ppm,
    min_prevalence = artifact_min_prevalence,
    min_spectra = artifact_min_spectra,
    max_rel_mad = artifact_max_rel_mad,
    min_precursor_span = artifact_min_precursor_span,
    mask = mask_recurring_artifacts
  )
  spectra <- art_res$spectra
  artifacts_df <- art_res$artifacts
  rm(art_res)

  spectra <- spectra |>
    Spectra::scalePeaks() |>
    Spectra::applyProcessing()

  n_before_noise <- length(spectra)
  noise_cleanup <- .remove_low_noise_and_normalize(spectra@backend@peaksData)
  spectra@backend@peaksData <- noise_cleanup$peaks
  n_affected_noise <- noise_cleanup$n_affected
  rm(noise_cleanup)

  if (n_affected_noise > 0L) {
    pct_affected <- round(100 * n_affected_noise / n_before_noise, 1)
    log_debug(
      "Low noise removal: affected %d spectra (%s%%)",
      n_affected_noise,
      pct_affected
    )
  }

  spectra <- .filter_spectra_min_fragments(spectra, min_fragments)
  n_removed_peaks <- n_before - length(spectra)
  if (n_removed_peaks > 0L) {
    pct_removed <- round(100 * n_removed_peaks / n_before, 1)
    log_debug(
      "Removed %d spectra with < %d fragments (%s%%)",
      n_removed_peaks,
      min_fragments,
      pct_removed
    )
  }

  n_final <- length(spectra)
  n_total_removed <- n_initial - n_final
  pct_retained <- round(100 * n_final / n_initial, 1)

  log_info(
    "Sanitization complete: %d/%d spectra retained (%s%%, %d removed)",
    n_final,
    n_initial,
    pct_retained,
    n_total_removed
  )

  attr(spectra, "tima_recurring_artifacts") <- artifacts_df
  spectra
}

.validate_artifact_guard_inputs <- function(
  artifact_min_prevalence = DEFAULT_MS2_ARTIFACT_MIN_PREVALENCE,
  artifact_min_spectra = DEFAULT_MS2_ARTIFACT_MIN_SPECTRA,
  artifact_max_rel_mad = DEFAULT_MS2_ARTIFACT_MAX_REL_MAD,
  artifact_min_precursor_span = DEFAULT_MS2_ARTIFACT_MIN_PRECURSOR_SPAN,
  mask_recurring_artifacts = DEFAULT_MS2_MASK_RECURRING_ARTIFACTS
) {
  if (
    !is.null(artifact_min_prevalence) &&
      (!is.numeric(artifact_min_prevalence) ||
        length(artifact_min_prevalence) != 1L ||
        is.na(artifact_min_prevalence) ||
        artifact_min_prevalence <= 0 ||
        artifact_min_prevalence > 1)
  ) {
    cli::cli_abort(
      "artifact_min_prevalence must be in (0, 1] or NULL, got {.val {artifact_min_prevalence}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  artifact_min_spectra <- as.integer(artifact_min_spectra)
  if (is.na(artifact_min_spectra) || artifact_min_spectra < 1L) {
    cli::cli_abort(
      "artifact_min_spectra must be a positive integer, got {.val {artifact_min_spectra}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (
    !is.numeric(artifact_max_rel_mad) ||
      length(artifact_max_rel_mad) != 1L ||
      is.na(artifact_max_rel_mad) ||
      artifact_max_rel_mad < 0
  ) {
    cli::cli_abort(
      "artifact_max_rel_mad must be a non-negative number, got {.val {artifact_max_rel_mad}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (
    !is.numeric(artifact_min_precursor_span) ||
      length(artifact_min_precursor_span) != 1L ||
      is.na(artifact_min_precursor_span) ||
      artifact_min_precursor_span < 0
  ) {
    cli::cli_abort(
      "artifact_min_precursor_span must be non-negative, got {.val {artifact_min_precursor_span}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  validate_logical(
    mask_recurring_artifacts,
    param_name = "mask_recurring_artifacts"
  )
  list(artifact_min_spectra = artifact_min_spectra)
}

.validate_sanitize_spectra_inputs <- function(
  spectra,
  cutoff,
  dalton,
  ppm,
  min_fragments,
  relative_intensity = DEFAULT_MS2_RELATIVE_INTENSITY,
  adaptive_noise = DEFAULT_MS2_ADAPTIVE_NOISE,
  artifact_min_prevalence = DEFAULT_MS2_ARTIFACT_MIN_PREVALENCE,
  artifact_min_spectra = DEFAULT_MS2_ARTIFACT_MIN_SPECTRA,
  artifact_max_rel_mad = DEFAULT_MS2_ARTIFACT_MAX_REL_MAD,
  artifact_min_precursor_span = DEFAULT_MS2_ARTIFACT_MIN_PRECURSOR_SPAN,
  mask_recurring_artifacts = DEFAULT_MS2_MASK_RECURRING_ARTIFACTS
) {
  if (!inherits(spectra, "Spectra")) {
    cli::cli_abort(
      "input must be a Spectra object from the Spectra package",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (!is.null(cutoff) && !.is_valid_scalar_num(cutoff, min_val = 0)) {
    cli::cli_abort(
      "cutoff intensity must be non-negative or NULL, got {.val {cutoff}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (
    !.is_valid_scalar_num(dalton, min_val = 0, strict_min = TRUE) ||
      !.is_valid_scalar_num(ppm, min_val = 0, strict_min = TRUE)
  ) {
    cli::cli_abort(
      "tolerance values must be positive (dalton: {.val {dalton}}, ppm: {.val {ppm}})",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  min_fragments <- as.integer(min_fragments)
  if (is.na(min_fragments) || min_fragments < 1L) {
    cli::cli_abort(
      "min_fragments must be a positive integer, got {.val {min_fragments}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (
    !.is_valid_scalar_num(relative_intensity, min_val = 0) ||
      relative_intensity >= 1
  ) {
    cli::cli_abort(
      "relative_intensity must be a single numeric value in [0, 1), got {.val {relative_intensity}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  validate_logical(adaptive_noise, param_name = "adaptive_noise")
  art_val <- .validate_artifact_guard_inputs(
    artifact_min_prevalence = artifact_min_prevalence,
    artifact_min_spectra = artifact_min_spectra,
    artifact_max_rel_mad = artifact_max_rel_mad,
    artifact_min_precursor_span = artifact_min_precursor_span,
    mask_recurring_artifacts = mask_recurring_artifacts
  )
  list(
    min_fragments = min_fragments,
    artifact_min_spectra = art_val$artifact_min_spectra
  )
}

#' @noRd
.empty_recurring_artifacts_df <- function() {
  data.frame(
    mz = numeric(0L),
    n_spectra = integer(0L),
    prevalence = numeric(0L),
    median_intensity = numeric(0L),
    rel_mad = numeric(0L),
    precursor_span = numeric(0L),
    masked = logical(0L),
    stringsAsFactors = FALSE
  )
}

#' @noRd
.fit_log_mz_baseline <- function(x, y, idx) {
  xb <- x[idx]
  yb <- y[idx]
  nb <- length(idx)
  b1 <- 0
  if (nb >= 30L && diff(range(xb)) >= 0.25) {
    xm <- .fast_median_no_na(xb)
    lo <- which(xb <= xm)
    hi <- which(xb > xm)
    if (length(lo) >= 10L && length(hi) >= 10L) {
      x1 <- .fast_median_no_na(xb[lo])
      x2 <- .fast_median_no_na(xb[hi])
      if ((x2 - x1) > 1e-6) {
        y1 <- .fast_median_no_na(yb[lo])
        y2 <- .fast_median_no_na(yb[hi])
        b1 <- max(-1.5, min(0.25, (y2 - y1) / (x2 - x1)))
      }
    }
  }
  b0 <- .fast_median_no_na(yb - b1 * xb)
  list(b0 = b0, b1 = b1)
}

#' @noRd
.compute_upper_residual_scale <- function(rb, mr) {
  1.4826 * .fast_median_no_na(rb[rb >= mr] - mr)
}

#' @noRd
.estimate_adaptive_noise_mask <- function(mz, ints, max_int) {
  n <- length(ints)
  if (n < 20L) {
    return(NULL)
  }
  y <- log10(ints)
  x <- log10(pmax(mz, 1))
  n_seed <- min(n, max(15L, as.integer(floor(0.30 * n))))
  seed_cut <- sort.int(y, partial = n_seed)[n_seed]
  b <- which(y <= seed_cut)

  for (iter in seq_len(8L)) {
    fit <- .fit_log_mz_baseline(x, y, b)
    r <- y - (fit$b0 + fit$b1 * x)
    rb <- r[b]
    mr <- .fast_median_no_na(rb)
    s_use <- .compute_upper_residual_scale(rb, mr)
    if (length(b) == n && s_use > 0.45) {
      return(NULL)
    }
    gate <- if (s_use > 0) mr + 3.0 * s_use else mr + 0.15
    b_new <- which(r <= gate)
    if (length(b_new) < 15L || identical(b_new, b)) {
      break
    }
    b <- b_new
  }

  fit <- .fit_log_mz_baseline(x, y, b)
  r <- y - (fit$b0 + fit$b1 * x)
  rb <- r[b]
  mr <- .fast_median_no_na(rb)
  s_use <- .compute_upper_residual_scale(rb, mr)
  nb <- length(b)
  if (
    nb < 15L ||
      (nb / n) < 0.25 ||
      s_use > 0.45 ||
      10^(.fast_median_no_na(y[b]) - log10(max_int)) > 0.10
  ) {
    return(NULL)
  }

  cut_off <- if (s_use > 0) {
    k_ev <- max(2.5, min(4.0, sqrt(2 * log(nb))))
    q99 <- as.numeric(stats::quantile(
      rb,
      probs = 0.99,
      names = FALSE,
      type = 7L
    ))
    min(mr + k_ev * s_use, q99 + 0.12)
  } else {
    mr + log10(1.5)
  }

  sig_keep <- y > (fit$b0 + fit$b1 * x) + cut_off
  if (any(sig_keep)) sig_keep else NULL
}

#' @noRd
.apply_minor_window_density_cap <- function(
  mz,
  ints,
  max_int,
  window_da = 50,
  max_minor_per_window = 10L,
  protect_rel = MS2_MAJOR_PEAK_INTENSITY
) {
  is_major <- ints >= (protect_rel * max_int)
  minor_idx <- which(!is_major)
  n_minor <- length(minor_idx)
  span <- if (length(mz) >= 2L) max(100, diff(range(mz))) else 100
  cap_trigger <- max(
    20L,
    as.integer(ceiling(max_minor_per_window * span / 100))
  )
  if (n_minor <= cap_trigger) {
    return(rep.int(TRUE, length(ints)))
  }

  ord_minor <- minor_idx[order(-ints[minor_idx], mz[minor_idx])]
  accepted_mz <- numeric(0L)
  accepted_idx <- integer(0L)
  for (idx in ord_minor) {
    mz_i <- mz[idx]
    if (sum(abs(accepted_mz - mz_i) <= window_da) < max_minor_per_window) {
      accepted_mz <- c(accepted_mz, mz_i)
      accepted_idx <- c(accepted_idx, idx)
    }
  }
  keep <- is_major
  keep[accepted_idx] <- TRUE
  keep
}

#' @noRd
.apply_ms2_denoising <- function(
  peaks_list,
  adaptive_noise,
  relative_intensity
) {
  n_affected <- 0L
  n_removed <- 0L
  for (i in seq_along(peaks_list)) {
    m <- peaks_list[[i]]
    if (is.null(m)) {
      next
    }
    n_r <- nrow(m)
    if (n_r == 0L) {
      next
    }
    mz <- m[, 1L]
    ints <- m[, 2L]
    max_int <- max(ints)
    if (!is.finite(max_int) || max_int <= 0) {
      next
    }
    keep <- rep.int(TRUE, n_r)
    if (isTRUE(adaptive_noise)) {
      ada_mask <- .estimate_adaptive_noise_mask(mz, ints, max_int)
      if (!is.null(ada_mask)) {
        keep <- ada_mask | ints >= MS2_MAJOR_PEAK_INTENSITY * max_int
      }
    }
    if (relative_intensity > 0) {
      keep <- keep & (ints >= relative_intensity * max_int)
    }
    if (isTRUE(adaptive_noise) && any(keep)) {
      k_idx <- which(keep)
      cap_keep <- .apply_minor_window_density_cap(
        mz[k_idx],
        ints[k_idx],
        max_int
      )
      keep[k_idx[!cap_keep]] <- FALSE
    }
    if (!all(keep)) {
      n_affected <- n_affected + 1L
      n_removed <- n_removed + (n_r - sum(keep))
      peaks_list[[i]] <- m[keep, , drop = FALSE]
    }
  }
  list(
    peaks = peaks_list,
    n_spectra_affected = n_affected,
    n_peaks_removed = n_removed
  )
}

#' @noRd
.detect_and_mask_recurring_artifacts <- function(
  spectra,
  dalton,
  ppm,
  min_prevalence,
  min_spectra,
  max_rel_mad,
  min_precursor_span,
  mask
) {
  empty_df <- .empty_recurring_artifacts_df()
  if (is.null(min_prevalence)) {
    return(list(spectra = spectra, artifacts = empty_df))
  }

  peaks_list <- spectra@backend@peaksData
  n_peaks <- vapply(peaks_list, nrow, integer(1L))
  non_empty <- which(n_peaks > 0L)
  n_active <- length(non_empty)
  if (n_active < min_spectra) {
    return(list(spectra = spectra, artifacts = empty_df))
  }

  min_count <- max(2L, as.integer(ceiling(min_prevalence * n_active)))
  precursor_mz <- Spectra::precursorMz(spectra)

  mz_all <- unlist(
    lapply(non_empty, function(i) peaks_list[[i]][, 1L]),
    use.names = FALSE
  )
  int_all <- unlist(
    lapply(non_empty, function(i) peaks_list[[i]][, 2L]),
    use.names = FALSE
  )
  spec_all <- rep.int(non_empty, n_peaks[non_empty])

  if (length(mz_all) < min_count) {
    return(list(spectra = spectra, artifacts = empty_df))
  }

  ord <- order(mz_all, method = "radix")
  mz_s <- mz_all[ord]
  int_s <- int_all[ord]
  spec_s <- spec_all[ord]

  tol_steps <- pmax(dalton, mz_s[-1L] * ppm * 1e-6)
  grp_id <- cumsum(c(TRUE, diff(mz_s) > tol_steps))
  grp_counts <- tabulate(grp_id)
  cand_grps <- which(grp_counts >= min_count)
  if (length(cand_grps) == 0L) {
    return(list(spectra = spectra, artifacts = empty_df))
  }

  rows <- vector("list", length(cand_grps))
  out_i <- 0L
  in_cand <- which(!is.na(fastmatch::fmatch(grp_id, cand_grps)))
  idx_by_grp <- split(in_cand, grp_id[in_cand])

  for (idx_g in idx_by_grp) {
    sp_g <- spec_s[idx_g]
    u_sp <- unique(sp_g)
    n_sp <- length(u_sp)
    prev <- n_sp / n_active
    if (prev < min_prevalence) {
      next
    }
    mzs_g <- mz_s[idx_g]
    med_mz <- stats::median(mzs_g)
    mz_tol <- max(dalton, med_mz * ppm * 1e-6)
    if (stats::mad(mzs_g) > mz_tol) {
      next
    }
    ints_g <- int_s[idx_g]
    med_int <- stats::median(ints_g)
    if (!is.finite(med_int) || med_int <= 0) {
      next
    }
    rel_mad <- stats::mad(ints_g) / med_int
    if (!is.finite(rel_mad) || rel_mad > max_rel_mad) {
      next
    }
    p_mzs <- precursor_mz[u_sp]
    p_mzs <- p_mzs[is.finite(p_mzs)]
    prec_span <- if (length(p_mzs) >= 2L) diff(range(p_mzs)) else NA_real_
    if (!is.na(prec_span) && prec_span < min_precursor_span) {
      next
    }
    out_i <- out_i + 1L
    rows[[out_i]] <- data.frame(
      mz = med_mz,
      n_spectra = n_sp,
      prevalence = prev,
      median_intensity = med_int,
      rel_mad = rel_mad,
      precursor_span = prec_span,
      masked = isTRUE(mask),
      stringsAsFactors = FALSE
    )
  }

  if (out_i == 0L) {
    return(list(spectra = spectra, artifacts = empty_df))
  }

  artifacts <- do.call(rbind, rows[seq_len(out_i)])
  artifacts <- artifacts[
    order(-artifacts$prevalence, artifacts$mz),
    ,
    drop = FALSE
  ]
  rownames(artifacts) <- NULL

  top_show <- utils::head(artifacts, 5L)
  summary_txt <- paste(
    sprintf(
      "m/z %.4f (prevalence=%.1f%%, n=%d, relMAD=%.2f, span=%.1f Da)",
      top_show$mz,
      100 * top_show$prevalence,
      top_show$n_spectra,
      top_show$rel_mad,
      ifelse(is.na(top_show$precursor_span), 0, top_show$precursor_span)
    ),
    collapse = "; "
  )
  action_txt <- if (isTRUE(mask)) {
    "masked flagged peaks during sanitization"
  } else {
    "retained peaks (set mask_recurring_artifacts = TRUE to remove)"
  }

  warn_msg <- sprintf(
    "Detected %d recurring MS2 peak artifact(s) across %d spectra (%s): %s",
    nrow(artifacts),
    n_active,
    action_txt,
    summary_txt
  )
  log_warn("%s", warn_msg)
  cli::cli_warn(
    warn_msg,
    class = "tima_recurring_artifact_warning",
    call = NULL
  )

  if (isTRUE(mask)) {
    art_mz <- artifacts$mz
    art_tol <- pmax(dalton, art_mz * ppm * 1e-6)
    for (i in non_empty) {
      m <- peaks_list[[i]]
      mz_i <- m[, 1L]
      drop_mask <- logical(length(mz_i))
      for (k in seq_along(art_mz)) {
        drop_mask <- drop_mask | (abs(mz_i - art_mz[k]) <= art_tol[k])
      }
      if (any(drop_mask)) {
        peaks_list[[i]] <- m[!drop_mask, , drop = FALSE]
      }
    }
    spectra@backend@peaksData <- peaks_list
  }

  list(spectra = spectra, artifacts = artifacts)
}

.fast_median_no_na <- function(x) {
  n <- length(x)
  half <- (n + 1L) %/% 2L
  if (n %% 2L == 1L) {
    sort.int(x, partial = half)[half]
  } else {
    s <- sort.int(x, partial = c(half, half + 1L))
    0.5 * (s[half] + s[half + 1L])
  }
}

# Fragments of multiply charged ions can carry fewer charges, and so have a
# higher m/z than their precursor. Otherwise, nothing can be above it.
.remove_precursor_peaks <- function(
  x,
  precursorMz,
  precursorCharge,
  tolerance,
  ppm,
  ...
) {
  if (is.na(precursorMz)) {
    return(x)
  }
  margin <- tolerance + ppm * precursorMz * 1e-6
  keep <- x[, "mz"] < precursorMz - margin
  if (!is.na(precursorCharge) && abs(precursorCharge) > 1L) {
    keep <- keep | x[, "mz"] > precursorMz + margin
  }
  x[keep, , drop = FALSE]
}

.strip_nan_peak_rows <- function(peak_matrix) {
  if (is.null(peak_matrix) || nrow(peak_matrix) == 0L) {
    return(peak_matrix)
  }
  mz <- peak_matrix[, 1L]
  int <- peak_matrix[, 2L]
  bad <- !is.finite(mz) | !is.finite(int)
  if (any(bad)) {
    return(peak_matrix[!bad, , drop = FALSE])
  }
  peak_matrix
}

.clean_noise_peak_matrix <- function(peak_matrix) {
  if (is.null(peak_matrix) || nrow(peak_matrix) == 0L) {
    return(peak_matrix)
  }

  intensities <- peak_matrix[, 2L]
  max_int <- max(intensities)
  if (length(intensities) >= 10L && anyDuplicated(intensities) > 0L) {
    dup_mask <- duplicated(intensities)
    if (sum(dup_mask) >= 5L) {
      u_int <- sort.int(unique(intensities))
      if (length(u_int) > 1L) {
        smallest_10 <- u_int[seq_len(min(10L, length(u_int)))]
        smallest_10 <- smallest_10[smallest_10 < max_int]
        dup_vals <- unique(intensities[dup_mask])
        cand_vals <- smallest_10[smallest_10 %in% dup_vals]
        if (length(cand_vals) > 0L) {
          counts <- tabulate(
            match(intensities, cand_vals),
            nbins = length(cand_vals)
          )
          noise_vals <- cand_vals[counts > 5L]
          if (length(noise_vals) > 0L) {
            keep_idx <- !intensities %in% noise_vals
            peak_matrix <- peak_matrix[keep_idx, , drop = FALSE]
          }
        }
      }
    }
  }

  if (nrow(peak_matrix) > 0L) {
    total_intensity <- sum(peak_matrix[, 2L])
    if (total_intensity > 0) {
      peak_matrix[, 2L] <- peak_matrix[, 2L] / total_intensity
    }
  }

  peak_matrix
}

.remove_low_noise_and_normalize <- function(peaks_data) {
  cleaned_peaks <- lapply(peaks_data, .clean_noise_peak_matrix)
  n_affected <- sum(vapply(
    seq_along(peaks_data),
    function(i) {
      old_n <- if (is.null(peaks_data[[i]])) 0L else nrow(peaks_data[[i]])
      new_n <- if (is.null(cleaned_peaks[[i]])) 0L else nrow(cleaned_peaks[[i]])
      old_n != new_n
    },
    logical(1L)
  ))
  list(peaks = cleaned_peaks, n_affected = n_affected)
}

.filter_spectra_min_fragments <- function(spectra, min_fragments) {
  n_peaks <- vapply(
    spectra@backend@peaksData,
    function(x) if (is.null(x)) 0L else nrow(x),
    integer(1L),
    USE.NAMES = FALSE
  )
  spectra[n_peaks >= min_fragments]
}
