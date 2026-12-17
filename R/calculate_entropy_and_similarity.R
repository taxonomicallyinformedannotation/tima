#' Count matched peaks between query and sorted library spectra
#' @keywords internal
.count_matched_peaks <- function(query_mz, lib_mz_sorted, dalton, ppm) {
  if (length(query_mz) == 0 || length(lib_mz_sorted) == 0) {
    return(0L)
  }

  # Calculate tolerances for all query peaks at once
  tolerances <- pmax(dalton, ppm * query_mz * 1E-6)

  # Use findInterval for fast binary search on the pre-sorted vector
  lower_bounds <- query_mz - tolerances
  upper_bounds <- query_mz + tolerances
  low_idx <- findInterval(lower_bounds, lib_mz_sorted, left.open = TRUE)
  high_idx <- findInterval(upper_bounds, lib_mz_sorted, left.open = FALSE)

  sum(high_idx > low_idx)
}

#' @title Calculate entropy score
#'
#' @description This function calculates spectral entropy and similarity scores
#'     by comparing query spectra against library spectra. Uses entropy-based
#'     similarity measures to match MS2 fragmentation patterns.
#'
#' @include calculate_similarity.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include adduct_universe.R
#' @include c_wrappers.R
#' @include annotate_spectra.R
#' @include assert_utils.R
#'
#' @param lib_ids [character] Vector of library spectrum IDs
#' @param lib_precursors [numeric] Vector of library precursor m/z
#'     values
#' @param lib_spectra [list] List of library spectra (each a matrix of
#'     mz/intensity)
#' @param query_ids [character] Vector of query spectrum IDs
#' @param query_precursors [numeric] Vector of query precursor m/z
#'     values
#' @param query_spectra [list] List of query spectra (each a matrix of
#'     mz/intensity)
#' @param method [character] Similarity method to use
#' @param dalton [numeric] Absolute mass tolerance in Daltons
#' @param ppm [numeric] Relative mass tolerance in ppm
#' @param threshold [numeric] Minimum similarity threshold (0-1)
#' @param approx [logical] Whether to perform approximate matching
#'     without
#'     precursor mass filtering
#'
#' @return Data frame with spectrum IDs, entropy scores, and similarity scores
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Calculate entropy-based similarity
#' results <- calculate_entropy_and_similarity(
#'   lib_ids = library_ids,
#'   lib_precursors = library_mz,
#'   lib_spectra = library_spectra_list,
#'   query_ids = feature_ids,
#'   query_precursors = feature_mz,
#'   query_spectra = feature_spectra_list,
#'   method = "entropy",
#'   dalton = 0.01,
#'   ppm = 10,
#'   threshold = 0.7,
#'   approx = FALSE
#' )
#' }
calculate_entropy_and_similarity <- function(
  lib_ids,
  lib_precursors,
  lib_spectra,
  query_ids,
  query_precursors,
  query_spectra,
  method,
  dalton,
  ppm,
  threshold,
  approx,
  query_adducts = NULL,
  lib_adducts = NULL,
  compute_forward_reverse = TRUE,
  compute_entropy = TRUE,
  query_window_masses = NULL,
  lib_window_masses = NULL
) {
  ctx <- log_operation(
    "calculate_entropy_similarity",
    n_library = length(lib_ids),
    n_query = length(query_ids),
    method = method
  )

  .validate_similarity_inputs(
    lib_ids = lib_ids,
    lib_precursors = lib_precursors,
    lib_spectra = lib_spectra,
    query_ids = query_ids,
    query_precursors = query_precursors,
    query_spectra = query_spectra,
    method = method,
    dalton = dalton,
    ppm = ppm,
    threshold = threshold,
    approx = approx
  )

  log_info(
    "Calculating entropy and similarity for %d spectra",
    length(query_ids)
  )
  log_debug(
    "Method: %s, PPM: %.2f, Dalton: %.2f",
    method,
    ppm,
    dalton
  )

  n_queries <- length(query_ids)
  n_lib <- length(lib_spectra)

  space <- .resolve_similarity_window_masses(
    query_precursors = query_precursors,
    lib_precursors = lib_precursors,
    query_adducts = query_adducts,
    lib_adducts = lib_adducts,
    query_window_masses = query_window_masses,
    lib_window_masses = lib_window_masses
  )
  space_label <- space$space_label
  query_precursors_used <- space$query_precursors_used
  lib_precursors_used <- space$lib_precursors_used
  rm(space)

  lib_valid <- vapply(
    lib_spectra,
    function(sp) is.matrix(sp) && nrow(sp) > 0L && ncol(sp) >= 2L,
    logical(1L)
  )
  use_gnps_batch <- method %in% c("gnps", "cosine")
  use_precursor <- (method == "gnps")
  if (use_gnps_batch && any(lib_valid)) {
    lib_spectra[lib_valid] <- lapply(
      lib_spectra[lib_valid],
      function(sp) {
        if (!is.double(sp)) {
          storage.mode(sp) <- "double"
        }
        if (nrow(sp) > 1L && isTRUE(is.unsorted(sp[, 1L]))) {
          sp <- sp[order(sp[, 1L]), , drop = FALSE]
        }
        sp
      }
    )
  }

  valid_lib_idx <- which(lib_valid & is.finite(lib_precursors_used))
  lib_prec_ord <- valid_lib_idx[order(lib_precursors_used[valid_lib_idx])]
  lib_precursors_sorted_vals <- lib_precursors_used[lib_prec_ord]
  lib_precursors_sorted_idx <- lib_prec_ord

  lib_mz_sorted_list <- if (!use_gnps_batch) {
    new.env(hash = TRUE, parent = emptyenv())
  } else {
    NULL
  }

  windows <- .compute_precursor_windows(
    approx = approx,
    query_precursors_used = query_precursors_used,
    lib_precursors_sorted_vals = lib_precursors_sorted_vals,
    n_queries = n_queries,
    n_lib = n_lib,
    dalton = dalton,
    ppm = ppm,
    valid_lib_indices = which(lib_valid)
  )
  batch_lib_precursors <- if (use_gnps_batch && !use_precursor) {
    rep.int(NA_real_, n_lib)
  } else {
    as.numeric(lib_precursors)
  }

  results <- lapply(
    X = seq_along(query_spectra),
    FUN = function(spectrum_idx) {
      if (spectrum_idx %% 500L == 0L) {
        log_info("Processed %d / %d queries", spectrum_idx, n_queries)
      }

      if (!approx) {
        low_idx <- windows$low[spectrum_idx]
        high_idx <- windows$high[spectrum_idx]
        if (low_idx > high_idx) {
          return(NULL)
        }
        lib_indices_sub <- lib_precursors_sorted_idx[low_idx:high_idx]
      } else {
        lib_indices_sub <- windows$all_lib_indices
      }
      if (length(lib_indices_sub) == 0L) {
        return(NULL)
      }

      current_spectrum <- query_spectra[[spectrum_idx]]
      if (
        !is.matrix(current_spectrum) ||
          nrow(current_spectrum) == 0L ||
          ncol(current_spectrum) < 2L
      ) {
        return(NULL)
      }
      current_precursor <- query_precursors_used[spectrum_idx]
      current_ion_precursor <- query_precursors[spectrum_idx]
      current_id <- query_ids[spectrum_idx]

      if (use_gnps_batch) {
        if (!is.double(current_spectrum)) {
          storage.mode(current_spectrum) <- "double"
        }
        if (
          nrow(current_spectrum) > 1L &&
            isTRUE(is.unsorted(current_spectrum[, 1L]))
        ) {
          current_spectrum <- current_spectrum[
            order(current_spectrum[, 1L]),
            ,
            drop = FALSE
          ]
        }
        return(.score_query_gnps_batch(
          current_spectrum = current_spectrum,
          current_precursor = current_precursor,
          current_ion_precursor = current_ion_precursor,
          current_id = current_id,
          lib_indices_sub = lib_indices_sub,
          lib_precursors = batch_lib_precursors,
          lib_spectra = lib_spectra,
          dalton = dalton,
          ppm = ppm,
          threshold = threshold,
          use_precursor = use_precursor,
          compute_forward_reverse = compute_forward_reverse
        ))
      }

      .score_query_pairwise(
        current_spectrum = current_spectrum,
        current_precursor = current_precursor,
        current_ion_precursor = current_ion_precursor,
        current_id = current_id,
        lib_indices_sub = lib_indices_sub,
        lib_precursors = lib_precursors,
        lib_spectra = lib_spectra,
        lib_mz_sorted_list = lib_mz_sorted_list,
        method = method,
        dalton = dalton,
        ppm = ppm,
        threshold = threshold,
        compute_forward_reverse = compute_forward_reverse
      )
    }
  )

  log_info("Processed %d / %d queries", n_queries, n_queries)

  result <- .assemble_similarity_results(
    results = results,
    lib_ids = lib_ids,
    lib_spectra = lib_spectra,
    compute_entropy = compute_entropy,
    space_label = space_label
  )
  rm(results, lib_mz_sorted_list)

  log_complete(ctx, n_comparisons = nrow(result))

  result
}

#' @noRd
.validate_similarity_inputs <- function(
  lib_ids,
  lib_precursors,
  lib_spectra,
  query_ids,
  query_precursors,
  query_spectra,
  method,
  dalton,
  ppm,
  threshold,
  approx
) {
  assert_choice(method, VALID_SIMILARITY_METHODS, "method")
  if (
    length(lib_ids) != length(lib_spectra) ||
      length(lib_ids) != length(lib_precursors)
  ) {
    cli::cli_abort(
      "lib_ids, lib_precursors, and lib_spectra must have the same length",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (
    length(query_ids) != length(query_spectra) ||
      length(query_ids) != length(query_precursors)
  ) {
    cli::cli_abort(
      "query_ids, query_precursors, and query_spectra must have the same length",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  assert_scalar_numeric(dalton, "dalton", min = 0, max = Inf)
  assert_scalar_numeric(ppm, "ppm", min = 0, max = Inf)
  assert_scalar_numeric(threshold, "threshold", min = 0, max = 1)
  assert_flag(approx, "approx")
}

#' @noRd
.resolve_similarity_window_masses <- function(
  query_precursors,
  lib_precursors,
  query_adducts,
  lib_adducts,
  query_window_masses,
  lib_window_masses
) {
  if (!is.null(query_window_masses) && !is.null(lib_window_masses)) {
    return(list(
      space_label = "neutral_M",
      query_precursors_used = as.numeric(query_window_masses),
      lib_precursors_used = as.numeric(lib_window_masses)
    ))
  }
  if (!is.null(query_adducts) && !is.null(lib_adducts)) {
    return(list(
      space_label = "neutral_M",
      query_precursors_used = convert_precursor_to_neutral_if_possible(
        precursors = query_precursors,
        adducts = query_adducts
      ),
      lib_precursors_used = convert_precursor_to_neutral_if_possible(
        precursors = lib_precursors,
        adducts = lib_adducts
      )
    ))
  }
  list(
    space_label = "precursor_mz",
    query_precursors_used = query_precursors,
    lib_precursors_used = lib_precursors
  )
}

#' @noRd
.compute_precursor_windows <- function(
  approx,
  query_precursors_used,
  lib_precursors_sorted_vals,
  n_queries,
  n_lib,
  dalton,
  ppm,
  valid_lib_indices = seq_len(n_lib)
) {
  if (approx) {
    return(list(all_lib_indices = valid_lib_indices))
  }
  low_vals_all <- pmin(
    query_precursors_used - dalton,
    query_precursors_used * (1 - (1E-6 * ppm))
  )
  high_vals_all <- pmax(
    query_precursors_used + dalton,
    query_precursors_used * (1 + (1E-6 * ppm))
  )
  low_indices_all <- integer(n_queries)
  high_indices_all <- integer(n_queries)
  valid_q_prec <- !is.na(query_precursors_used) &
    is.finite(query_precursors_used)
  if (any(valid_q_prec) && length(lib_precursors_sorted_vals) > 0L) {
    vq_idx <- which(valid_q_prec)
    low_indices_all[vq_idx] <- findInterval(
      low_vals_all[vq_idx],
      lib_precursors_sorted_vals,
      left.open = TRUE
    ) +
      1L
    high_indices_all[vq_idx] <- findInterval(
      high_vals_all[vq_idx],
      lib_precursors_sorted_vals,
      left.open = FALSE
    )
  } else {
    low_indices_all[] <- 1L
    high_indices_all[] <- 0L
  }
  low_indices_all[!valid_q_prec] <- 1L
  high_indices_all[!valid_q_prec] <- 0L
  list(low = low_indices_all, high = high_indices_all)
}

#' @noRd
.format_similarity_hits <- function(
  current_id,
  current_precursor,
  lib_indices_sub,
  valid_indices,
  scores,
  scores_forward,
  scores_reverse,
  matched_counts
) {
  if (length(valid_indices) == 0L) {
    return(NULL)
  }
  n_v <- length(valid_indices)
  list(
    feature_id = rep(current_id, n_v),
    precursorMz = rep.int(current_precursor, n_v),
    lib_pos = lib_indices_sub[valid_indices],
    candidate_score_similarity = as.numeric(scores[valid_indices]),
    candidate_score_similarity_forward = as.numeric(
      scores_forward[valid_indices]
    ),
    candidate_score_similarity_reverse = as.numeric(
      scores_reverse[valid_indices]
    ),
    candidate_count_similarity_peaks_matched = as.integer(
      matched_counts[valid_indices]
    )
  )
}

#' @noRd
.score_query_gnps_batch <- function(
  current_spectrum,
  current_precursor,
  current_ion_precursor,
  current_id,
  lib_indices_sub,
  lib_precursors,
  lib_spectra,
  dalton,
  ppm,
  threshold,
  use_precursor = TRUE,
  compute_forward_reverse = TRUE
) {
  q_prec <- if (isTRUE(use_precursor)) {
    as.numeric(current_ion_precursor)
  } else {
    NA_real_
  }

  batch_result <- tryCatch(
    gnps_chain_dp_batch_wrapper(
      x = current_spectrum,
      xPrecursorMz = q_prec,
      y_list = lib_spectra,
      yPrecursorMz = lib_precursors,
      tolerance = dalton,
      ppm = ppm,
      y_idx = lib_indices_sub
    ),
    error = function(e) {
      log_warn(
        "GNPS batch similarity failed, falling back to pairwise: %s",
        conditionMessage(e)
      )
      NULL
    }
  )

  if (!is.null(batch_result) && is.matrix(batch_result)) {
    scores_col <- batch_result[, 1L]
    valid_indices <- which(!is.na(scores_col) & scores_col >= threshold)
    fwd_col <- if (isTRUE(compute_forward_reverse)) {
      batch_result[, 3L]
    } else {
      rep.int(NA_real_, length(scores_col))
    }
    rev_col <- if (isTRUE(compute_forward_reverse)) {
      batch_result[, 4L]
    } else {
      rep.int(NA_real_, length(scores_col))
    }
    return(.format_similarity_hits(
      current_id = current_id,
      current_precursor = current_precursor,
      lib_indices_sub = lib_indices_sub,
      valid_indices = valid_indices,
      scores = scores_col,
      scores_forward = fwd_col,
      scores_reverse = rev_col,
      matched_counts = batch_result[, 2L]
    ))
  }

  fallback_mat <- vapply(
    seq_along(lib_indices_sub),
    function(pos_idx) {
      lib_idx <- lib_indices_sub[[pos_idx]]
      lib_spectrum <- lib_spectra[[lib_idx]]
      if (
        !is.matrix(lib_spectrum) ||
          nrow(lib_spectrum) == 0L ||
          ncol(lib_spectrum) < 2L
      ) {
        return(c(NA_real_, 0, NA_real_, NA_real_))
      }
      res <- gnps_chain_dp_wrapper(
        current_spectrum,
        lib_spectrum,
        q_prec,
        lib_precursors[[lib_idx]],
        dalton,
        ppm,
        matchedPeaksCount = TRUE
      )
      fwd_val <- if (isTRUE(compute_forward_reverse)) {
        as.numeric(res[[3L]])
      } else {
        NA_real_
      }
      rev_val <- if (isTRUE(compute_forward_reverse)) {
        as.numeric(res[[4L]])
      } else {
        NA_real_
      }
      c(
        as.numeric(res[[1L]]),
        as.numeric(as.integer(res[[2L]])),
        fwd_val,
        rev_val
      )
    },
    numeric(4L)
  )
  scores <- fallback_mat[1L, ]
  valid_indices <- which(!is.na(scores) & scores >= threshold)
  .format_similarity_hits(
    current_id = current_id,
    current_precursor = current_precursor,
    lib_indices_sub = lib_indices_sub,
    valid_indices = valid_indices,
    scores = scores,
    scores_forward = fallback_mat[3L, ],
    scores_reverse = fallback_mat[4L, ],
    matched_counts = fallback_mat[2L, ]
  )
}

#' @noRd
.score_query_pairwise <- function(
  current_spectrum,
  current_precursor,
  current_ion_precursor,
  current_id,
  lib_indices_sub,
  lib_precursors,
  lib_spectra,
  lib_mz_sorted_list,
  method,
  dalton,
  ppm,
  threshold,
  compute_forward_reverse
) {
  q_mz <- current_spectrum[, 1L]
  pair_mat <- vapply(
    seq_along(lib_indices_sub),
    function(pos_idx) {
      lib_idx <- lib_indices_sub[[pos_idx]]
      lib_spectrum <- lib_spectra[[lib_idx]]
      if (
        !is.matrix(lib_spectrum) ||
          nrow(lib_spectrum) == 0L ||
          ncol(lib_spectrum) < 2L
      ) {
        return(c(NA_real_, 0, NA_real_, NA_real_))
      }

      target_ion_precursor <- lib_precursors[[lib_idx]]
      sc_val <- as.numeric(calculate_similarity(
        method = method,
        query_spectrum = current_spectrum,
        target_spectrum = lib_spectrum,
        query_precursor = current_ion_precursor,
        target_precursor = target_ion_precursor,
        dalton = dalton,
        ppm = ppm
      ))
      if (is.na(sc_val) || sc_val < threshold) {
        return(c(sc_val, 0, NA_real_, NA_real_))
      }

      lib_key <- as.character(lib_idx)
      lib_mz_sorted <- lib_mz_sorted_list[[lib_key]]
      if (is.null(lib_mz_sorted)) {
        mz_col <- lib_spectrum[, 1L]
        lib_mz_sorted <- if (is.unsorted(mz_col)) sort(mz_col) else mz_col
        lib_mz_sorted_list[[lib_key]] <- lib_mz_sorted
      }
      mc_val <- .count_matched_peaks(q_mz, lib_mz_sorted, dalton, ppm)

      if (compute_forward_reverse) {
        fwd_rev_q_prec <- if (method == "cosine") {
          NA_real_
        } else {
          current_ion_precursor
        }
        fwd_rev_t_prec <- if (method == "cosine") {
          NA_real_
        } else {
          target_ion_precursor
        }
        fwd_rev <- gnps_chain_dp_wrapper(
          current_spectrum,
          lib_spectrum,
          fwd_rev_q_prec,
          fwd_rev_t_prec,
          dalton,
          ppm,
          matchedPeaksCount = TRUE
        )
        return(c(
          sc_val,
          as.numeric(mc_val),
          as.numeric(fwd_rev[[3L]]),
          as.numeric(fwd_rev[[4L]])
        ))
      }
      c(sc_val, as.numeric(mc_val), NA_real_, NA_real_)
    },
    numeric(4L)
  )
  scores <- pair_mat[1L, ]
  valid_indices <- which(!is.na(scores) & scores >= threshold)
  .format_similarity_hits(
    current_id = current_id,
    current_precursor = current_precursor,
    lib_indices_sub = lib_indices_sub,
    valid_indices = valid_indices,
    scores = scores,
    scores_forward = pair_mat[3L, ],
    scores_reverse = pair_mat[4L, ],
    matched_counts = pair_mat[2L, ]
  )
}

#' @noRd
.assemble_similarity_results <- function(
  results,
  lib_ids,
  lib_spectra,
  compute_entropy,
  space_label
) {
  non_null <- results[!vapply(results, is.null, logical(1))]
  if (length(non_null) == 0L) {
    return(tidytable::tidytable(
      feature_id = NA_integer_,
      precursorMz = NA_real_,
      target_id = NA_integer_,
      candidate_spectrum_id = NA,
      candidate_spectrum_entropy = NA_real_,
      candidate_score_similarity = NA_real_,
      candidate_score_similarity_forward = NA_real_,
      candidate_score_similarity_reverse = NA_real_,
      candidate_count_similarity_peaks_matched = NA_integer_,
      .similarity_space = NA_character_
    ))
  }

  matched_lib_pos <- unlist(
    lapply(non_null, `[[`, "lib_pos"),
    use.names = FALSE
  )
  n_total <- length(matched_lib_pos)
  entropies_all <- rep.int(NA_real_, n_total)
  if (compute_entropy && n_total > 0L) {
    u_pos <- unique(matched_lib_pos)
    u_ent <- vapply(
      u_pos,
      function(idx) {
        sp <- lib_spectra[[idx]]
        if (is.matrix(sp) && nrow(sp) > 0L && ncol(sp) >= 2L) {
          msentropy::calculate_spectral_entropy(sp)
        } else {
          NA_real_
        }
      },
      numeric(1)
    )
    entropies_all <- u_ent[fastmatch::fmatch(matched_lib_pos, u_pos)]
  }

  tidytable::tidytable(
    feature_id = unlist(
      lapply(non_null, `[[`, "feature_id"),
      use.names = FALSE
    ),
    precursorMz = unlist(
      lapply(non_null, `[[`, "precursorMz"),
      use.names = FALSE
    ),
    target_id = lib_ids[matched_lib_pos],
    candidate_spectrum_entropy = entropies_all,
    candidate_score_similarity = unlist(
      lapply(non_null, `[[`, "candidate_score_similarity"),
      use.names = FALSE
    ),
    candidate_score_similarity_forward = unlist(
      lapply(non_null, `[[`, "candidate_score_similarity_forward"),
      use.names = FALSE
    ),
    candidate_score_similarity_reverse = unlist(
      lapply(non_null, `[[`, "candidate_score_similarity_reverse"),
      use.names = FALSE
    ),
    candidate_count_similarity_peaks_matched = unlist(
      lapply(non_null, `[[`, "candidate_count_similarity_peaks_matched"),
      use.names = FALSE
    ),
    .similarity_space = rep.int(space_label, n_total)
  )
}
