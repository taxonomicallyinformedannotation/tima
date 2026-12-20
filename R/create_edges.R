#' @title Create spectral similarity network edges
#'
#' @description Calculates pairwise spectral similarity between all spectra to
#'     create a network edge list.
#'
#' @include calculate_similarity.R
#' @include constants.R
#' @include logs_utils.R
#' @include predicates_utils.R
#' @include sanitize_spectrum_matrix.R
#' @include validations_utils.R
#' @include c_wrappers.R
#'
#' @param frags List of aligned fragment spectra matrices
#' @param nspecs Integer number of spectra
#' @param precs Numeric vector of precursor m/z values
#' @param method Similarity method ("entropy", "gnps", or "cosine")
#' @param ms2_tolerance MS2 tolerance in Daltons
#' @param ppm_tolerance PPM tolerance
#' @param threshold Minimum similarity score threshold (default: \code{0.1}).
#'     Pairs with similarity scores below this threshold are discarded to filter
#'     out random background noise and prevent memory overflow. Set to `NULL`
#'     to disable similarity thresholding and retain all pairwise comparisons.
#' @param matched_peaks Minimum number of matched peaks required. Set to `NULL`
#'     to disable matched-peak filtering.
#' @param assume_sanitized Boolean flag to assume if sanitize or not. FALSE
#' @param symmetric Logical flag; if `TRUE`, computes symmetric GNPS/cosine
#'     pairwise scores by averaging `score(i, j)` and `score(j, i)`. Default
#'     `FALSE` preserves exact `MsCoreUtils::join_gnps()` parity. Ignored for
#'     `"entropy"`, which is already symmetric.
#'
#' @return Data frame with columns: feature_id, target_id, score, matched_peaks.
#'     Returns empty data frame with NA values if no edges pass thresholds.
#'
#' @family workflow
#'
#' @export
#'
#' @examples
#' \dontrun{
#' edges <- create_edges(
#'   frags = fragment_list,
#'   nspecs = length(fragment_list),
#'   precs = precursor_mz,
#'   method = "gnps",
#'   ms2_tolerance = 0.02,
#'   ppm_tolerance = 10,
#'   threshold = 0.7,
#'   matched_peaks = 6L
#' )
#' }
create_edges <- function(
  frags,
  nspecs,
  precs,
  method,
  ms2_tolerance,
  ppm_tolerance,
  threshold = 0.1,
  matched_peaks = 1L,
  assume_sanitized = FALSE,
  symmetric = FALSE
) {
  empty_result <- tidytable::tidytable(
    feature_id = NA_integer_,
    target_id = NA_integer_,
    score = NA_real_,
    matched_peaks = NA_integer_
  )

  ctx <- log_operation(
    "create_edges",
    n_spectra = nspecs,
    method = method,
    threshold = threshold,
    min_peaks = matched_peaks
  )

  validate_choice(method, VALID_SIMILARITY_METHODS, param_name = "method")
  validate_logical(symmetric, param_name = "symmetric")
  .create_edges_validate_threshold(threshold = threshold)
  .create_edges_validate_matched_peaks(matched_peaks = matched_peaks)

  if (nspecs < 2L) {
    log_complete(ctx, n_edges = 0, note = "Less than 2 spectra")
    return(empty_result)
  }

  .create_edges_validate_lengths(frags = frags, precs = precs, nspecs = nspecs)

  sanitized_indices <- logical(nspecs)
  if (!isTRUE(assume_sanitized)) {
    san <- .create_edges_sanitize_frags(
      frags = frags,
      ms2_tolerance = ms2_tolerance,
      ppm_tolerance = ppm_tolerance
    )
    frags <- san$frags
    sanitized_indices <- san$sanitized
    rm(san)
  }

  n_comparisons <- as.double(nspecs) * (nspecs - 1L) / 2

  log_metadata(ctx, phase = "calculating", n_comparisons = n_comparisons)

  scored <- if (method %in% c("gnps", "cosine")) {
    .create_edges_score_pairs_c(
      frags = frags,
      precs = precs,
      method = method,
      ms2_tolerance = ms2_tolerance,
      ppm_tolerance = ppm_tolerance,
      threshold = threshold,
      matched_peaks = matched_peaks,
      symmetric = symmetric
    )
  } else {
    .create_edges_score_pairs_r(
      frags = frags,
      precs = precs,
      nspecs = nspecs,
      method = method,
      ms2_tolerance = ms2_tolerance,
      ppm_tolerance = ppm_tolerance,
      threshold = threshold,
      matched_peaks = matched_peaks
    )
  }

  if (any(sanitized_indices)) {
    log_warn(
      "Sanitized %d/%d spectra on-demand before edge scoring.",
      sum(sanitized_indices),
      nspecs
    )
  }

  .create_edges_log_bins(bin_counts = scored$bin_counts)

  if (length(scored$f) > 0L) {
    result <- tidytable::tidytable(
      feature_id = scored$f,
      target_id = scored$t,
      score = scored$s,
      matched_peaks = scored$m
    )
    rm(scored, sanitized_indices, nspecs)
    log_complete(
      ctx,
      n_edges = nrow(result),
      n_comparisons = n_comparisons,
      pass_rate = sprintf("%.1f%%", 100 * nrow(result) / n_comparisons)
    )
    result
  } else {
    log_complete(ctx, n_edges = 0, note = "No edges passed thresholds")
    empty_result
  }
}

#' Validate the similarity threshold of create_edges
#'
#' @param threshold Minimum similarity score or `NULL`.
#'
#' @return `NULL`, invisibly; aborts with a `tima_validation_error` unless
#'     `threshold` is `NULL` or a single finite number between 0 and 1.
#'
#' @noRd
.create_edges_validate_threshold <- function(threshold) {
  if (
    !is.null(threshold) &&
      (!is.numeric(threshold) ||
        length(threshold) != 1L ||
        !is.finite(threshold) ||
        threshold < 0 ||
        threshold > 1)
  ) {
    cli::cli_abort(
      "threshold must be NULL or a numeric value between 0 and 1",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  invisible(NULL)
}

#' Validate the minimum number of matched peaks of create_edges
#'
#' @param matched_peaks Minimum matched peaks or `NULL`.
#'
#' @return `NULL`, invisibly; aborts with a `tima_validation_error` unless
#'     `matched_peaks` is `NULL` or a single finite non-negative number.
#'
#' @noRd
.create_edges_validate_matched_peaks <- function(matched_peaks) {
  if (
    !is.null(matched_peaks) &&
      (!is.numeric(matched_peaks) ||
        length(matched_peaks) != 1L ||
        !is.finite(matched_peaks) ||
        matched_peaks < 0)
  ) {
    cli::cli_abort(
      "matched_peaks must be NULL or a non-negative integer",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  invisible(NULL)
}

#' Check that frags and precs both have nspecs elements
#'
#' @param frags List of spectra.
#' @param precs Precursor m/z vector.
#' @param nspecs Expected number of spectra.
#'
#' @return `NULL`, invisibly; aborts with a `tima_validation_error` otherwise.
#'
#' @noRd
.create_edges_validate_lengths <- function(frags, precs, nspecs) {
  if (length(frags) != nspecs || length(precs) != nspecs) {
    cli::cli_abort(
      c(
        "length mismatch among frags, precs, and nspecs",
        "x" = paste0(
          "frags=",
          length(frags),
          "; precs=",
          length(precs),
          "; nspecs=",
          nspecs
        )
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  invisible(NULL)
}

#' Sanitize the non-empty spectra that are not sanitized yet
#'
#' @param frags List of spectra.
#' @param ms2_tolerance MS2 tolerance in Daltons.
#' @param ppm_tolerance PPM tolerance.
#'
#' @return List with `frags` (spectra, sanitized where needed) and `sanitized`
#'     (logical vector flagging the spectra that were sanitized).
#'
#' @noRd
.create_edges_sanitize_frags <- function(frags, ms2_tolerance, ppm_tolerance) {
  sanitized <- logical(length(frags))
  needs_san <- vapply(
    frags,
    function(sp) {
      is.matrix(sp) &&
        nrow(sp) >= 1L &&
        !is_spectrum_sanitized(
          sp,
          tolerance = ms2_tolerance,
          ppm = ppm_tolerance
        )
    },
    logical(1L)
  )
  if (any(needs_san)) {
    frags[needs_san] <- lapply(
      frags[needs_san],
      sanitize_spectrum_matrix,
      tolerance = ms2_tolerance,
      ppm = ppm_tolerance
    )
    sanitized[needs_san] <- TRUE
  }
  list(frags = frags, sanitized = sanitized)
}

#' Score all spectrum pairs with the C all-pairs kernel (gnps, cosine)
#'
#' @param frags List of spectra.
#' @param precs Precursor m/z vector (used by "gnps" only).
#' @param method "gnps" or "cosine".
#' @param ms2_tolerance MS2 tolerance in Daltons.
#' @param ppm_tolerance PPM tolerance.
#' @param threshold Minimum similarity score or `NULL`.
#' @param matched_peaks Minimum matched peaks or `NULL`.
#' @param symmetric Logical flag to symmetrize directional scores.
#'
#' @return List with `bin_counts` (numeric, 10 bins) and the kept edges as
#'     vectors `f`, `t`, `s`, `m`.
#'
#' @noRd
.create_edges_score_pairs_c <- function(
  frags,
  precs,
  method,
  ms2_tolerance,
  ppm_tolerance,
  threshold,
  matched_peaks,
  symmetric = FALSE
) {
  ap <- gnps_chain_dp_all_pairs_wrapper(
    x_list = frags,
    xPrecursorMz = if (method == "gnps") as.numeric(precs) else NULL,
    tolerance = ms2_tolerance,
    ppm = ppm_tolerance,
    threshold = threshold,
    matched_peaks = matched_peaks,
    symmetric = symmetric
  )
  list(
    bin_counts = as.numeric(ap$bin_counts),
    f = ap$feature_id,
    t = ap$target_id,
    s = ap$score,
    m = ap$matched_peaks
  )
}

#' Score all spectrum pairs query by query in R (entropy and others)
#'
#' @param frags List of spectra.
#' @param precs Precursor m/z vector.
#' @param nspecs Number of spectra.
#' @param method Similarity method.
#' @param ms2_tolerance MS2 tolerance in Daltons.
#' @param ppm_tolerance PPM tolerance.
#' @param threshold Minimum similarity score or `NULL`.
#' @param matched_peaks Minimum matched peaks or `NULL`.
#'
#' @return List with `bin_counts` (numeric, 10 bins) and the kept edges as
#'     vectors `f`, `t`, `s`, `m`.
#'
#' @noRd
.create_edges_score_pairs_r <- function(
  frags,
  precs,
  nspecs,
  method,
  ms2_tolerance,
  ppm_tolerance,
  threshold,
  matched_peaks
) {
  na_precs <- rep.int(NA_real_, nspecs)
  query_results <- lapply(seq_len(nspecs - 1L), function(i) {
    targets <- (i + 1L):nspecs
    sc_vec <- .create_edges_query_scores(
      i = i,
      targets = targets,
      frags = frags,
      precs = precs,
      method = method,
      ms2_tolerance = ms2_tolerance,
      ppm_tolerance = ppm_tolerance
    )
    kept <- .create_edges_filter_query(
      i = i,
      targets = targets,
      sc_vec = sc_vec,
      frags = frags,
      na_precs = na_precs,
      ms2_tolerance = ms2_tolerance,
      ppm_tolerance = ppm_tolerance,
      threshold = threshold,
      matched_peaks = matched_peaks
    )
    c(list(bc = .create_edges_bin_scores(sc_vec)), kept)
  })

  list(
    bin_counts = as.numeric(
      rowSums(vapply(query_results, `[[`, integer(10L), "bc"))
    ),
    f = unlist(lapply(query_results, `[[`, "f"), use.names = FALSE),
    t = unlist(lapply(query_results, `[[`, "t"), use.names = FALSE),
    s = unlist(lapply(query_results, `[[`, "s"), use.names = FALSE),
    m = unlist(lapply(query_results, `[[`, "m"), use.names = FALSE)
  )
}

#' Similarity scores of one query spectrum against its target spectra
#'
#' @description Non-numeric or empty results of `calculate_similarity()` count
#'     as a score of 0.
#'
#' @param i Index of the query spectrum.
#' @param targets Indices of the target spectra.
#' @param frags List of spectra.
#' @param precs Precursor m/z vector.
#' @param method Similarity method.
#' @param ms2_tolerance MS2 tolerance in Daltons.
#' @param ppm_tolerance PPM tolerance.
#'
#' @return Numeric vector of scores, one per target.
#'
#' @noRd
.create_edges_query_scores <- function(
  i,
  targets,
  frags,
  precs,
  method,
  ms2_tolerance,
  ppm_tolerance
) {
  q_sp <- frags[[i]]
  q_pre <- precs[i]
  vapply(
    targets,
    function(j) {
      res <- calculate_similarity(
        method = method,
        query_spectrum = q_sp,
        target_spectrum = frags[[j]],
        query_precursor = q_pre,
        target_precursor = precs[j],
        dalton = ms2_tolerance,
        ppm = ppm_tolerance,
        return_matched_peaks = FALSE
      )
      if (is.numeric(res) && length(res) >= 1L) {
        as.numeric(res[[1L]])
      } else {
        0
      }
    },
    numeric(1L)
  )
}

#' Count finite similarity scores in ten 0.1-wide bins
#'
#' @description Bins are `floor(10 * score)`, clamped to 0..9, so a score of
#'     1 is folded into the last bin. Non-finite scores are dropped.
#'
#' @param sc_vec Numeric vector of scores.
#'
#' @return Integer vector of length 10.
#'
#' @noRd
.create_edges_bin_scores <- function(sc_vec) {
  bins <- pmin(9L, pmax(0L, as.integer(sc_vec[is.finite(sc_vec)] * 10)))
  tabulate(bins + 1L, nbins = 10L)
}

#' Keep the targets of one query that pass the score and peak filters
#'
#' @description Targets are first kept on `threshold`; matched peaks are then
#'     counted for those (0 when the query is not a usable matrix) and
#'     filtered on `matched_peaks`.
#'
#' @param i Index of the query spectrum.
#' @param targets Indices of the target spectra.
#' @param sc_vec Scores of the query against `targets`.
#' @param frags List of spectra.
#' @param na_precs `NA` precursor vector, one per spectrum.
#' @param ms2_tolerance MS2 tolerance in Daltons.
#' @param ppm_tolerance PPM tolerance.
#' @param threshold Minimum similarity score or `NULL`.
#' @param matched_peaks Minimum matched peaks or `NULL`.
#'
#' @return List with the kept edges `f`, `t`, `s`, `m` (all `NULL` if none).
#'
#' @noRd
.create_edges_filter_query <- function(
  i,
  targets,
  sc_vec,
  frags,
  na_precs,
  ms2_tolerance,
  ppm_tolerance,
  threshold,
  matched_peaks
) {
  none <- list(f = NULL, t = NULL, s = NULL, m = NULL)
  kept_idx <- if (!is.null(threshold)) {
    which(!is.na(sc_vec) & sc_vec >= threshold)
  } else {
    seq_along(targets)
  }
  if (length(kept_idx) == 0L) {
    return(none)
  }

  t_kept <- targets[kept_idx]
  q_sp <- frags[[i]]
  if (is.matrix(q_sp) && nrow(q_sp) > 0L && ncol(q_sp) >= 2L) {
    if (!is.double(q_sp)) {
      storage.mode(q_sp) <- "double"
    }
    mp_vec <- as.integer(
      gnps_chain_dp_batch_wrapper(
        x = q_sp,
        xPrecursorMz = NA_real_,
        y_list = frags,
        yPrecursorMz = na_precs,
        tolerance = ms2_tolerance,
        ppm = ppm_tolerance,
        y_idx = t_kept
      )[, 2L]
    )
  } else {
    mp_vec <- integer(length(t_kept))
  }
  if (!is.null(matched_peaks)) {
    mp_ok <- !is.na(mp_vec) & mp_vec >= matched_peaks
    kept_idx <- kept_idx[mp_ok]
    t_kept <- t_kept[mp_ok]
    mp_vec <- mp_vec[mp_ok]
  }
  if (length(kept_idx) == 0L) {
    return(none)
  }
  list(
    f = rep.int(i, length(t_kept)),
    t = t_kept,
    s = sc_vec[kept_idx],
    m = mp_vec
  )
}

#' Log the distribution of similarity scores over the ten 0.1 bins
#'
#' @param bin_counts Numeric vector of 10 bin counts.
#'
#' @return Called for its logging side effect.
#'
#' @noRd
.create_edges_log_bins <- function(bin_counts) {
  # Bins are floor(10 * score), with 1 folded into the last bin
  bin_labels <- c(paste0("[", 0:8 / 10, ",", 1:9 / 10, ")"), "[0.9,1]")
  names(bin_counts) <- bin_labels
  log_similarity_distribution_counts(
    counts = bin_counts,
    title = "Here is the distribution of edge similarity scores (0.1 bins):"
  )
}
