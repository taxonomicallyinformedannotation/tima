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
  assume_sanitized = FALSE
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

  if (nspecs < 2L) {
    log_complete(ctx, n_edges = 0, note = "Less than 2 spectra")
    return(empty_result)
  }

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

  sanitized_indices <- logical(nspecs)
  if (!isTRUE(assume_sanitized) && nspecs >= 2L) {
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
      sanitized_indices[needs_san] <- TRUE
    }
  }

  n_queries <- nspecs - 1L
  n_comparisons <- as.double(nspecs) * (nspecs - 1L) / 2

  log_metadata(ctx, phase = "calculating", n_comparisons = n_comparisons)

  use_c_all_pairs <- method %in% c("gnps", "cosine")
  if (use_c_all_pairs) {
    ap <- gnps_chain_dp_all_pairs_wrapper(
      x_list = frags,
      xPrecursorMz = if (method == "gnps") as.numeric(precs) else NULL,
      tolerance = ms2_tolerance,
      ppm = ppm_tolerance,
      threshold = threshold,
      matched_peaks = matched_peaks
    )
    bin_counts <- as.numeric(ap$bin_counts)
    f_vec <- ap$feature_id
    t_vec <- ap$target_id
    s_vec <- ap$score
    m_vec <- ap$matched_peaks
    rm(ap)
  } else {
    n_queries <- nspecs - 1L
    na_precs <- rep.int(NA_real_, nspecs)
    query_results <- lapply(seq_len(n_queries), function(i) {
      q_sp <- frags[[i]]
      q_pre <- precs[i]
      targets <- (i + 1L):nspecs

      sc_vec <- vapply(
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

      bins <- pmin(9L, pmax(0L, as.integer(sc_vec[is.finite(sc_vec)] * 10)))
      bc <- tabulate(bins + 1L, nbins = 10L)

      kept_idx <- if (!is.null(threshold)) {
        which(!is.na(sc_vec) & sc_vec >= threshold)
      } else {
        seq_along(targets)
      }

      if (length(kept_idx) > 0L) {
        t_kept <- targets[kept_idx]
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
        if (length(kept_idx) > 0L) {
          return(list(
            bc = bc,
            f = rep.int(i, length(t_kept)),
            t = t_kept,
            s = sc_vec[kept_idx],
            m = mp_vec
          ))
        }
      }
      list(bc = bc, f = NULL, t = NULL, s = NULL, m = NULL)
    })

    bin_counts <- as.numeric(
      rowSums(vapply(query_results, `[[`, integer(10L), "bc"))
    )
    f_vec <- unlist(lapply(query_results, `[[`, "f"), use.names = FALSE)
    t_vec <- unlist(lapply(query_results, `[[`, "t"), use.names = FALSE)
    s_vec <- unlist(lapply(query_results, `[[`, "s"), use.names = FALSE)
    m_vec <- unlist(lapply(query_results, `[[`, "m"), use.names = FALSE)
    rm(query_results, na_precs)
  }

  if (any(sanitized_indices)) {
    log_warn(
      "Sanitized %d/%d spectra on-demand before edge scoring.",
      sum(sanitized_indices),
      nspecs
    )
  }

  # Bins are floor(10 * score), with 1 folded into the last bin
  bin_labels <- c(paste0("[", 0:8 / 10, ",", 1:9 / 10, ")"), "[0.9,1]")
  names(bin_counts) <- bin_labels
  log_similarity_distribution_counts(
    counts = bin_counts,
    title = "Here is the distribution of edge similarity scores (0.1 bins):"
  )

  if (length(f_vec) > 0L) {
    result <- tidytable::tidytable(
      feature_id = f_vec,
      target_id = t_vec,
      score = s_vec,
      matched_peaks = m_vec
    )
    rm(
      f_vec,
      t_vec,
      s_vec,
      m_vec,
      bin_counts,
      bin_labels,
      sanitized_indices,
      nspecs
    )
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
