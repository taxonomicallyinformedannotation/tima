#' @include annotate_spectra_ms1_tracker.R
#' @include coerce_utils.R
#' @include logs_utils.R
NULL

#' Drop the libraries whose file name marks the other polarity
#'
#' @description A library without mark in its name is kept.
#' @noRd
filter_library_paths_by_polarity <- function(paths, polarity) {
  if (length(paths) <= 1L) {
    return(paths)
  }
  # "pos" or "neg" at the start or end of a word: not the one in "composite"
  is_marked <- function(mark) {
    grepl(
      paste0("(^|[^a-z])", mark, "|", mark, "([^a-z]|$)"),
      tolower(basename(paths))
    )
  }
  other <- if (identical(polarity, "pos")) "neg" else "pos"
  filtered <- paths[is_marked(polarity) | !is_marked(other)]
  if (length(filtered) < length(paths)) {
    log_debug(
      "Filtered libraries by polarity: %d -> %d",
      length(paths),
      length(filtered)
    )
  }
  filtered
}

#' @keywords internal
import_and_clean_library_collection <- function(
  paths,
  dalton,
  polarity,
  ppm,
  approx = TRUE,
  query_precursors = NULL,
  query_adducts = NULL
) {
  processed <- Filter(
    function(x) length(x) > 0L,
    lapply(paths, function(path) {
      sp <- if (tolower(tools::file_ext(path)) == "rds") {
        readRDS(path)
      } else {
        import_spectra(
          file = path,
          cutoff = 0,
          dalton = dalton,
          polarity = polarity,
          ppm = ppm,
          sanitize = TRUE,
          relative_intensity = 0,
          adaptive_noise = FALSE,
          artifact_min_prevalence = NULL,
          min_fragments = 1L,
          combine = FALSE
        )
      }

      if (!methods::is(sp, "Spectra")) {
        cli::cli_abort(
          "library source did not produce a Spectra object",
          class = c("tima_validation_error", "tima_error"),
          call = NULL
        )
      }

      if (!isTRUE(approx) && !is.null(query_precursors)) {
        sp <- tryCatch(
          reduce_library_by_precursor(
            lib_sp = sp,
            query_precursors = query_precursors,
            query_adducts = query_adducts,
            dalton = dalton,
            ppm = ppm
          ),
          error = function(e) {
            log_warn(
              "Per-library precursor reduction failed: %s",
              conditionMessage(e)
            )
            sp
          }
        )
      }

      remove_empty_peak_spectra(sp)
    })
  )

  if (length(processed) == 0L) {
    return(list())
  }

  if (length(processed) == 1L) {
    return(processed[[1L]])
  }

  Spectra::concatenateSpectra(processed)
}

remove_empty_peak_spectra <- function(sp) {
  # Optimize: use lengths() which is faster than vapply for is.null() checks
  has_peaks <- lengths(sp@backend@peaksData) > 0L
  sp[has_peaks]
}

extract_vector <- function(obj, field, len, fill = NA, subset_idx = NULL) {
  spectra_data <- obj@backend@spectraData
  out_len <- if (is.null(subset_idx)) len else length(subset_idx)
  if (!length(field)) {
    return(rep.int(fill, out_len))
  }

  # Try exact names first (in priority order), then case-insensitive aliases.
  sd_names <- names(spectra_data)
  idx_exact <- match(field, sd_names, nomatch = 0L)
  idx_exact <- idx_exact[idx_exact > 0L]
  if (!length(idx_exact)) {
    idx_ci <- match(tolower(field), tolower(sd_names), nomatch = 0L)
    idx_ci <- idx_ci[idx_ci > 0L]
    if (!length(idx_ci)) {
      return(rep.int(fill, out_len))
    }
    idx <- idx_ci[[1L]]
  } else {
    idx <- idx_exact[[1L]]
  }

  v <- spectra_data[[idx]]
  if (length(v) == len) {
    return(if (is.null(subset_idx)) v else v[subset_idx])
  }
  if (length(v) == 1L) {
    return(rep.int(v, out_len))
  }
  v_full <- if (length(v) < len) {
    c(v, rep.int(fill, len - length(v)))
  } else {
    v[seq_len(len)]
  }
  if (is.null(subset_idx)) v_full else v_full[subset_idx]
}

# harmonize_adduct_vector moved to R/annotate_masses.R to avoid duplicate definitions
#' @keywords internal
# harmonize_adduct_vector is provided by annotate_masses.R

#' @keywords internal
build_library_metadata <- function(
  lib_sp,
  lib_precursors,
  target_ids = seq_along(lib_sp),
  target_adduct_raw = NULL
) {
  target_ids <- as.integer(target_ids)
  lib_len <- length(lib_sp)
  adducts_sub <- if (is.null(target_adduct_raw)) {
    extract_vector(
      lib_sp,
      c("adduct", "precursor_type"),
      lib_len,
      NA_character_,
      subset_idx = target_ids
    )
  } else {
    as.character(target_adduct_raw[target_ids])
  }
  spectrum_id_sub <- extract_vector(
    lib_sp,
    c("spectrum_id", "spectrumid", "id"),
    lib_len,
    NA_character_,
    subset_idx = target_ids
  )
  smiles_sub <- extract_vector(
    lib_sp,
    c("smiles", "structure_smiles", "SMILES"),
    lib_len,
    NA_character_,
    subset_idx = target_ids
  )
  smiles_no_stereo_sub <- extract_vector(
    lib_sp,
    c(
      "smiles_no_stereo",
      "structure_smiles_no_stereo",
      "smiles_2D",
      "smiles2D",
      "structure_smiles_2D"
    ),
    lib_len,
    NA_character_,
    subset_idx = target_ids
  )
  library_sub <- extract_vector(
    lib_sp,
    c("library", "source_library", "database"),
    lib_len,
    NA_character_,
    subset_idx = target_ids
  )
  name_sub <- extract_vector(
    lib_sp,
    c("name", "structure_name", "compound_name", "compoundName", "NAME"),
    lib_len,
    NA_character_,
    subset_idx = target_ids
  )
  tag_sub <- extract_vector(
    lib_sp,
    c("tag", "structure_tag"),
    lib_len,
    NA_character_,
    subset_idx = target_ids
  )
  exact_mass_sub <- extract_vector(
    lib_sp,
    c("exact_mass", "exactmass"),
    lib_len,
    NA_real_,
    subset_idx = target_ids
  )
  out <- tidytable::tidytable(
    target_id = target_ids,
    target_adduct = adducts_sub,
    target_spectrum_id = spectrum_id_sub,
    target_smiles = smiles_sub,
    target_smiles_no_stereo = smiles_no_stereo_sub,
    target_library = library_sub,
    target_name = name_sub,
    target_tag = tag_sub,
    target_exact_mass = as.numeric(exact_mass_sub),
    target_precursorMz = lib_precursors[target_ids]
  ) |>
    harmonize_adducts(
      adducts_colname = "target_adduct",
      adducts_translations = adducts_translations
    )
  out$target_neutral_mass <- convert_precursor_to_neutral_if_possible(
    precursors = out$target_precursorMz,
    adducts = out$target_adduct
  )
  out
}

#' @keywords internal
build_query_metadata <- function(
  query_sp,
  query_precursors = get_precursors(query_sp),
  ms1_annotations = NULL
) {
  if (!inherits(query_sp, "Spectra")) {
    return(tidytable::tidytable(
      feature_id = as.character(seq_along(query_precursors)),
      query_adduct = rep(NA_character_, length(query_precursors)),
      query_precursorMz = as.numeric(query_precursors),
      query_neutral_mass = rep(NA_real_, length(query_precursors))
    ))
  }
  n <- length(query_sp)
  out <- tidytable::tidytable(
    feature_id = get_spectra_ids(query_sp),
    query_adduct_raw = extract_vector(
      query_sp,
      c("adduct", "precursor_type", "ADDUCT", "PRECURSOR_TYPE"),
      n,
      NA_character_
    ),
    query_precursorMz = as.numeric(query_precursors)
  ) |>
    harmonize_adducts(
      adducts_colname = "query_adduct_raw",
      adducts_translations = adducts_translations
    )

  ms1_adduct_map <- resolve_ms1_query_adduct_map(
    ms1_annotations,
    feature_ids = out$feature_id
  )
  if (nrow(ms1_adduct_map) > 0L) {
    idx_ms1 <- fastmatch::fmatch(out$feature_id, ms1_adduct_map$feature_id)
    ms1_add <- ms1_adduct_map$ms1_query_adduct[idx_ms1]
    out$ms1_query_adduct <- ms1_add
    out$query_adduct <- ifelse(is.na(ms1_add), out$query_adduct_raw, ms1_add)
  } else {
    out$query_adduct <- out$query_adduct_raw
  }

  out$query_neutral_mass <- convert_precursor_to_neutral_if_possible(
    precursors = out$query_precursorMz,
    adducts = out$query_adduct
  )
  out
}


#' @keywords internal
get_precursors <- function(sp) {
  if (!inherits(sp, "Spectra")) {
    return(rep(NA_real_, length(sp)))
  }
  sd <- sp@backend@spectraData
  nm <- names(sd)
  col <- if ("precursorMz" %in% nm) {
    sd[["precursorMz"]]
  } else if ("precursor_mz" %in% nm) {
    sd[["precursor_mz"]]
  } else {
    NULL
  }
  col %||% rep(NA_real_, length(sp))
}


#' @keywords internal
convert_precursor_to_neutral_if_possible <- function(precursors, adducts) {
  if (length(precursors) == 0L) {
    return(numeric(0L))
  }

  precursors_num <- as.numeric(precursors)
  out <- rep(NA_real_, length(precursors_num))

  if (is.null(adducts) || length(adducts) != length(precursors_num)) {
    return(out)
  }

  # Fast exit: nothing usable.
  usable <- is.finite(precursors_num) & !is.na(adducts) & nzchar(adducts)
  if (!any(usable)) {
    return(out)
  }

  # Group by unique adduct string, parse once per unique string, then apply
  # the neutral-mass formula as vectorised arithmetic over all precursors
  # sharing that adduct. This takes O(unique(adducts)) parser calls instead
  # of one per spectrum; real libraries repeat the same ~10-50 adduct strings
  # across 10^5+ spectra.
  usable_idx <- which(usable)
  add_sub <- adducts[usable_idx]
  u_add <- unique(add_sub)
  add_id <- fastmatch::fmatch(add_sub, u_add)

  p_mat <- .parse_adduct_batch_matrix(u_add, suppress_warn = TRUE)

  nc_u <- p_mat[1L, ]
  valid_a <- !is.na(nc_u[add_id])
  if (any(valid_a)) {
    v_idx <- usable_idx[valid_a]
    v_aid <- add_id[valid_a]
    m_vec <- (nc_u[v_aid] *
      precursors_num[v_idx] -
      p_mat[3L, v_aid] -
      p_mat[4L, v_aid] +
      p_mat[5L, v_aid]) /
      p_mat[2L, v_aid]
    ok_m <- is.finite(m_vec) & m_vec > 0
    out[v_idx[ok_m]] <- m_vec[ok_m]
  }

  out
}

#' @keywords internal
.match_precursor_windows <- function(
  library_precursors,
  query_precursors,
  dalton,
  ppm
) {
  valid_lib <- is.finite(library_precursors) & library_precursors > 0
  valid_query <- is.finite(query_precursors) & query_precursors > 0
  if (!any(valid_lib) || !any(valid_query)) {
    return(rep(FALSE, length(library_precursors)))
  }
  qry_vals <- sort(unique(as.numeric(query_precursors[valid_query])))
  lib_idx <- which(valid_lib)
  lib_vals <- as.numeric(library_precursors[lib_idx])
  minimal <- pmin(lib_vals - dalton, lib_vals * (1 - (1E-6 * ppm)))
  maximal <- pmax(lib_vals + dalton, lib_vals * (1 + (1E-6 * ppm)))
  low_pos <- findInterval(minimal, qry_vals, left.open = TRUE) + 1L
  high_pos <- findInterval(maximal, qry_vals, left.open = FALSE)
  keep <- rep(FALSE, length(library_precursors))
  keep[lib_idx[low_pos <= high_pos]] <- TRUE
  keep
}

#' @keywords internal
reduce_library_by_precursor <- function(
  lib_sp,
  query_precursors,
  query_adducts = NULL,
  dalton,
  ppm
) {
  # NOTE: Spectral (MS2) matching relies on matching the same adduct /
  # charge species because fragmentation patterns differ per adduct. We
  # therefore match raw precursor m/z directly here. Adduct-aware neutral
  # mass propagation is handled earlier at the MS1 candidate layer (see
  # sample_candidates_per_group in R/clean_chemo.R). Forcing M-space
  # matching here caused significant loss of true matches when either
  # side had partial adduct metadata (asymmetric conversion).
  lib_prec <- get_precursors(lib_sp)
  query_prec_match <- as.numeric(query_precursors)
  lib_prec_match <- as.numeric(lib_prec)

  keep_raw <- .match_precursor_windows(
    library_precursors = lib_prec_match,
    query_precursors = query_prec_match,
    dalton = dalton,
    ppm = ppm
  )

  if (all(keep_raw) || is.null(query_adducts)) {
    return(lib_sp[keep_raw])
  }

  query_neutral <- convert_precursor_to_neutral_if_possible(
    precursors = query_prec_match,
    adducts = query_adducts
  )
  if (!any(is.finite(query_neutral) & query_neutral > 0)) {
    return(lib_sp[keep_raw])
  }

  rem_idx <- which(!keep_raw)
  # Extract adducts only for remaining unmatched library spectra
  lib_adducts_rem <- extract_vector(
    lib_sp,
    c("adduct", "precursor_type"),
    length(lib_sp),
    NA_character_
  )[rem_idx]
  lib_adducts_rem <- harmonize_adduct_vector(
    lib_adducts_rem,
    colname = "target_adduct"
  )
  lib_neutral_rem <- convert_precursor_to_neutral_if_possible(
    precursors = lib_prec_match[rem_idx],
    adducts = lib_adducts_rem
  )
  keep_neutral_rem <- .match_precursor_windows(
    library_precursors = lib_neutral_rem,
    query_precursors = query_neutral,
    dalton = dalton,
    ppm = ppm
  )
  keep <- keep_raw
  keep[rem_idx[keep_neutral_rem]] <- TRUE

  lib_sp[keep]
}

#' Reuse Pass-1 all-pairs hits inside the neutral-mass window without rescoring
#' @noRd
.relabel_neutral_m_hits <- function(
  raw_out,
  query_ids,
  query_neutral,
  lib_neutral,
  dalton,
  ppm
) {
  if (nrow(raw_out) == 0L) {
    return(tidytable::tidytable())
  }
  q_idx_r <- fastmatch::fmatch(raw_out$feature_id, query_ids)
  l_idx_r <- as.integer(raw_out$target_id)
  q_m_r <- query_neutral[q_idx_r]
  l_m_r <- lib_neutral[l_idx_r]
  lo_m <- pmin(q_m_r - dalton, q_m_r * (1 - (1E-6 * ppm)))
  hi_m <- pmax(q_m_r + dalton, q_m_r * (1 + (1E-6 * ppm)))
  in_m <- is.finite(q_m_r) &
    is.finite(l_m_r) &
    q_m_r > 0 &
    l_m_r > 0 &
    l_m_r >= lo_m &
    l_m_r <= hi_m
  if (!any(in_m)) {
    return(tidytable::tidytable())
  }
  out <- tidytable::as_tidytable(lapply(as.list(raw_out), `[`, which(in_m)))
  data.table::set(out, j = ".similarity_space", value = "neutral_M")
  out
}

#' @keywords internal
compute_similarity_safe <- function(
  lib_sp,
  query_sp,
  query_meta = NULL,
  method,
  dalton,
  ppm,
  threshold,
  approx,
  query_precursors = NULL
) {
  if (!inherits(query_sp, "Spectra") || !inherits(lib_sp, "Spectra")) {
    return(tidytable::tidytable())
  }
  query_prec <- query_precursors %||% get_precursors(query_sp)
  lib_prec <- get_precursors(lib_sp)
  query_prec_match <- as.numeric(query_prec)
  lib_prec_match <- as.numeric(lib_prec)
  query_ids <- get_spectra_ids(query_sp)
  if (is.null(query_ids)) {
    cli::cli_abort(
      c(
        "query spectra carry no feature identifier",
        "i" = "Add a FEATURE_ID= line to each spectrum"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  eff_threshold <- max(as.numeric(threshold), .Machine$double.eps)

  run_similarity <- function(
    lib_ids,
    lib_precursors,
    lib_spectra,
    query_ids,
    query_precursors,
    query_spectra,
    space_label,
    approx,
    query_window_masses = NULL,
    lib_window_masses = NULL,
    exclude_precursor_windows = FALSE
  ) {
    out <- calculate_entropy_and_similarity(
      lib_ids = lib_ids,
      lib_precursors = lib_precursors,
      lib_spectra = lib_spectra,
      query_ids = query_ids,
      query_precursors = query_precursors,
      query_spectra = query_spectra,
      method = method,
      dalton = dalton,
      ppm = ppm,
      threshold = eff_threshold,
      approx = approx,
      query_window_masses = query_window_masses,
      lib_window_masses = lib_window_masses,
      exclude_precursor_windows = exclude_precursor_windows
    )
    if ("candidate_score_similarity" %in% names(out) && nrow(out) > 0L) {
      keep_pos <- !is.na(out$candidate_score_similarity) &
        as.numeric(out$candidate_score_similarity) > 0
      if ("candidate_count_similarity_peaks_matched" %in% names(out)) {
        keep_pos <- keep_pos &
          !is.na(out$candidate_count_similarity_peaks_matched) &
          as.integer(out$candidate_count_similarity_peaks_matched) > 0L
      }
      if (!all(keep_pos)) {
        out <- out[which(keep_pos), , drop = FALSE]
      }
    }
    if (nrow(out) == 0L) {
      return(tidytable::tidytable())
    }
    out <- tidytable::as_tidytable(out)
    data.table::set(out, j = ".similarity_space", value = space_label)
    out
  }

  raw_out <- run_similarity(
    lib_ids = seq_along(lib_sp),
    lib_precursors = lib_prec_match,
    lib_spectra = lib_sp@backend@peaksData,
    query_ids = query_ids,
    query_precursors = query_prec_match,
    query_spectra = query_sp@backend@peaksData,
    space_label = "precursor_mz",
    approx = approx
  )

  query_neutral <- if (
    !is.null(query_meta) &&
      "query_neutral_mass" %in% names(query_meta) &&
      length(query_meta$query_neutral_mass) == length(query_prec_match)
  ) {
    as.numeric(query_meta$query_neutral_mass)
  } else {
    query_adducts <- if (
      !is.null(query_meta) && "query_adduct" %in% names(query_meta)
    ) {
      query_meta$query_adduct
    } else {
      rep(NA_character_, length(query_prec_match))
    }
    convert_precursor_to_neutral_if_possible(
      precursors = query_prec_match,
      adducts = query_adducts
    )
  }
  lib_adducts_raw <- extract_vector(
    lib_sp,
    c("adduct", "precursor_type"),
    length(lib_sp),
    NA_character_
  )
  use_query_m <- is.finite(query_neutral) & query_neutral > 0

  neutral_out <- tidytable::tidytable()
  if (any(use_query_m)) {
    lib_adducts <- harmonize_adduct_vector(
      lib_adducts_raw,
      colname = "target_adduct"
    )
    lib_neutral <- convert_precursor_to_neutral_if_possible(
      precursors = lib_prec_match,
      adducts = lib_adducts
    )
    use_lib_m <- is.finite(lib_neutral) & lib_neutral > 0
    if (any(use_lib_m)) {
      if (isTRUE(approx)) {
        neutral_out <- .relabel_neutral_m_hits(
          raw_out = raw_out,
          query_ids = query_ids,
          query_neutral = query_neutral,
          lib_neutral = lib_neutral,
          dalton = dalton,
          ppm = ppm
        )
      } else {
        keep_neutral <- .match_precursor_windows(
          library_precursors = lib_neutral,
          query_precursors = query_neutral,
          dalton = dalton,
          ppm = ppm
        )

        neutral_lib_indices <- which(keep_neutral)
        neutral_query_indices <- which(use_query_m)

        if (
          length(neutral_lib_indices) > 0L &&
            length(neutral_query_indices) > 0L
        ) {
          neutral_out <- run_similarity(
            lib_ids = neutral_lib_indices,
            lib_precursors = lib_prec_match[neutral_lib_indices],
            lib_spectra = lib_sp@backend@peaksData[neutral_lib_indices],
            query_ids = query_ids[neutral_query_indices],
            query_precursors = query_prec_match[neutral_query_indices],
            query_spectra = query_sp@backend@peaksData[neutral_query_indices],
            space_label = "neutral_M",
            # An equal neutral mass is what this pass is about
            approx = FALSE,
            query_window_masses = query_neutral[neutral_query_indices],
            lib_window_masses = lib_neutral[neutral_lib_indices],
            exclude_precursor_windows = TRUE
          )
        }
      }
    }
  }

  combined <- tidytable::bind_rows(raw_out, neutral_out)
  attr(combined, "lib_precursors_raw") <- lib_prec_match
  attr(combined, "lib_adducts_raw") <- lib_adducts_raw
  combined
}

#' @keywords internal
finalize_results <- function(
  df_sim,
  meta,
  query_meta = NULL,
  dalton = 0.01,
  ppm = 10
) {
  n_sim <- nrow(df_sim)
  if (n_sim == 0L) {
    return(tidytable::tidytable())
  }

  score_sim <- as.numeric(df_sim$candidate_score_similarity)
  entropy_col <- as.numeric(df_sim$candidate_spectrum_entropy)
  score_fwd <- if ("candidate_score_similarity_forward" %in% names(df_sim)) {
    as.numeric(df_sim$candidate_score_similarity_forward)
  } else {
    NULL
  }
  score_rev <- if ("candidate_score_similarity_reverse" %in% names(df_sim)) {
    as.numeric(df_sim$candidate_score_similarity_reverse)
  } else {
    NULL
  }
  matched_peaks <- as.integer(df_sim$candidate_count_similarity_peaks_matched)
  fids <- df_sim$feature_id
  tids <- df_sim$target_id
  sim_space <- if (".similarity_space" %in% names(df_sim)) {
    df_sim$.similarity_space
  } else {
    rep.int("precursor_mz", n_sim)
  }
  prec_mz <- if ("precursorMz" %in% names(df_sim)) {
    as.numeric(df_sim$precursorMz)
  } else {
    rep.int(NA_real_, n_sim)
  }

  idx_meta <- fastmatch::fmatch(tids, meta$target_id)
  target_adduct <- meta$target_adduct[idx_meta]
  target_library <- meta$target_library[idx_meta]
  target_smiles_2d <- meta$target_smiles_no_stereo[idx_meta]
  na_sm2d <- is.na(target_smiles_2d)
  if (any(na_sm2d)) {
    target_smiles_2d[na_sm2d] <- meta$target_smiles[idx_meta[na_sm2d]]
  }

  if (!is.null(query_meta) && nrow(query_meta) > 0L) {
    idx_q <- fastmatch::fmatch(fids, query_meta$feature_id)
    query_adduct <- if ("query_adduct" %in% names(query_meta)) {
      query_meta$query_adduct[idx_q]
    } else {
      rep.int(NA_character_, n_sim)
    }
    query_neutral_mass <- if ("query_neutral_mass" %in% names(query_meta)) {
      as.numeric(query_meta$query_neutral_mass[idx_q])
    } else {
      rep.int(NA_real_, n_sim)
    }
  } else {
    query_adduct <- if ("query_adduct" %in% names(df_sim)) {
      df_sim$query_adduct
    } else {
      rep.int(NA_character_, n_sim)
    }
    query_neutral_mass <- if ("query_neutral_mass" %in% names(df_sim)) {
      as.numeric(df_sim$query_neutral_mass)
    } else {
      rep.int(NA_real_, n_sim)
    }
  }

  state_map <- build_adduct_state_key_map(unique(c(
    meta$target_adduct,
    if (!is.null(query_meta) && "query_adduct" %in% names(query_meta)) {
      query_meta$query_adduct
    } else {
      query_adduct
    }
  )))
  q_state_key <- state_map$state_key[fastmatch::fmatch(
    query_adduct,
    state_map$adduct
  )]
  t_state_key <- state_map$state_key[fastmatch::fmatch(
    target_adduct,
    state_map$adduct
  )]

  is_exact <- !is.na(target_adduct) &
    !is.na(query_adduct) &
    !is.na(q_state_key) &
    !is.na(t_state_key) &
    (q_state_key == t_state_key)
  is_rescued <- !is_exact &
    !is.na(sim_space) &
    (sim_space == "neutral_M")

  mode_rank <- rep.int(3L, n_sim)
  mode_rank[is_rescued] <- 2L
  mode_rank[is_exact] <- 1L

  # For precursor-m/z matches where the query adduct disagrees with the library
  # adduct (often an unverified baseline MS1 multimer), retain the library
  # target_adduct when present so spectral matches are not mislabeled.
  eff_cand_adduct <- query_adduct
  use_target_add <- !is_exact &
    !is_rescued &
    !is.na(target_adduct) &
    nzchar(target_adduct)
  if (any(use_target_add)) {
    eff_cand_adduct[use_target_add] <- target_adduct[use_target_add]
  }
  # Without library adduct, the one of the query is only valid if the structure
  # has the mass it implies
  if ("target_exact_mass" %in% names(meta)) {
    mz_error <- abs(
      prec_mz -
        calculate_mz_from_mass_batch(
          meta$target_exact_mass[idx_meta],
          eff_cand_adduct
        )
    )
    eff_cand_adduct[
      is.na(target_adduct) &
        (is.na(mz_error) | mz_error > pmax(dalton, ppm * prec_mz * 1e-6))
    ] <- NA_character_
  }

  # Deduplicate on (feature_id, query_adduct, candidate_library, smiles_no_stereo)
  # using integer-encoded keys so we avoid sorting 3.5M long SMILES strings and
  # formatting rescued notes on rows discarded by distinct(). For precursor-m/z
  # output rows where query_adduct disagrees with the library adduct (often an
  # unverified baseline MS1 multimer), report the library target_adduct instead.
  u_fids <- sort(unique(fids), na.last = TRUE)
  u_libs <- sort(unique(target_library), na.last = TRUE)
  u_sm <- sort(unique(target_smiles_2d), na.last = TRUE)
  u_qadd <- unique(query_adduct)

  fid_id <- fastmatch::fmatch(fids, u_fids)
  lib_id <- fastmatch::fmatch(target_library, u_libs)
  sm_id <- fastmatch::fmatch(target_smiles_2d, u_sm)
  qadd_id <- fastmatch::fmatch(query_adduct, u_qadd)

  neg_score <- -score_sim
  ord <- order(
    fid_id,
    qadd_id,
    lib_id,
    sm_id,
    neg_score,
    mode_rank,
    na.last = TRUE,
    method = "radix"
  )

  # Keep the best-ranked row for each contiguous
  # (feature_id, candidate_adduct, candidate_library, smiles_no_stereo) group
  if (n_sim == 1L) {
    keep_ord <- ord
  } else {
    f_o <- fid_id[ord]
    q_o <- qadd_id[ord]
    l_o <- lib_id[ord]
    s_o <- sm_id[ord]
    is_new <- c(
      TRUE,
      f_o[-1L] != f_o[-n_sim] |
        q_o[-1L] != q_o[-n_sim] |
        l_o[-1L] != l_o[-n_sim] |
        s_o[-1L] != s_o[-n_sim]
    )
    keep_ord <- ord[is_new]
  }

  idx_m_keep <- idx_meta[keep_ord]
  q_add_keep <- query_adduct[keep_ord]
  eff_add_keep <- eff_cand_adduct[keep_ord]
  t_add_keep <- target_adduct[keep_ord]
  exact_keep <- is_exact[keep_ord]
  rescued_keep <- is_rescued[keep_ord]
  n_keep <- length(keep_ord)

  match_mode_keep <- rep.int("precursor_mz", n_keep)
  match_mode_keep[rescued_keep] <- "m_delta_rescued"
  match_mode_keep[exact_keep] <- "exact_adduct"

  cand_query_add_keep <- t_add_keep
  if (any(rescued_keep)) {
    cand_query_add_keep[rescued_keep] <- q_add_keep[rescued_keep]
  }

  note_keep <- rep.int(NA_character_, n_keep)
  if (any(rescued_keep)) {
    note_keep[rescued_keep] <- paste0(
      "Spectral match rescued in neutral-mass space: observed adduct ",
      q_add_keep[rescued_keep],
      ", library adduct ",
      t_add_keep[rescued_keep]
    )
  }

  q_nm_keep <- query_neutral_mass[keep_ord]
  t_nm_keep <- as.numeric(meta$target_neutral_mass[idx_m_keep])
  t_pmz_keep <- as.numeric(meta$target_precursorMz[idx_m_keep])
  q_pmz_keep <- prec_mz[keep_ord]
  use_nm_err <- !is.na(q_nm_keep) & (exact_keep | rescued_keep)
  err_mz_keep <- q_pmz_keep - t_pmz_keep
  if (any(use_nm_err)) {
    # The library ion may be another adduct: compare both masses as query ions
    mz_as_query_ion <- function(neutral_masses) {
      calculate_mz_from_mass_batch(
        neutral_masses[use_nm_err],
        q_add_keep[use_nm_err]
      )
    }
    err_mz_keep[use_nm_err] <- mz_as_query_ion(q_nm_keep) -
      mz_as_query_ion(t_nm_keep)
  }

  cols <- list(
    feature_id = fids[keep_ord],
    candidate_adduct = eff_add_keep,
    candidate_query_adduct = cand_query_add_keep,
    candidate_adduct_match_mode = match_mode_keep,
    annotation_note = note_keep,
    candidate_library = target_library[keep_ord],
    candidate_spectrum_id = meta$target_spectrum_id[idx_m_keep],
    candidate_structure_error_mz = err_mz_keep,
    candidate_structure_name = meta$target_name[idx_m_keep],
    candidate_structure_smiles_no_stereo = target_smiles_2d[keep_ord],
    candidate_spectrum_entropy = entropy_col[keep_ord],
    candidate_score_similarity = score_sim[keep_ord]
  )
  if (!is.null(score_fwd)) {
    cols$candidate_score_similarity_forward <- score_fwd[keep_ord]
  }
  if (!is.null(score_rev)) {
    cols$candidate_score_similarity_reverse <- score_rev[keep_ord]
  }
  cols$candidate_count_similarity_peaks_matched <- matched_peaks[keep_ord]

  tidytable::as_tidytable(cols)
}

log_library_stats <- function(lib_sp) {
  # Use backend spectraData directly to avoid materializing peak data
  sd <- lib_sp@backend@spectraData
  sd_names <- names(sd)
  if (!"library" %in% sd_names) {
    return(invisible(NULL))
  }

  lib_vec <- sd[["library"]]
  if (length(lib_vec) == 0L) {
    return(invisible(NULL))
  }
  keep_idx <- if (anyNA(lib_vec)) which(!is.na(lib_vec)) else NULL
  if (!is.null(keep_idx)) {
    if (length(keep_idx) == 0L) {
      return(invisible(NULL))
    }
    lib_vec <- lib_vec[keep_idx]
  }

  id_cols <- intersect(
    c("smiles_no_stereo", "smiles", "inchikey", "compound_id"),
    sd_names
  )
  struct_id <- NULL
  if (length(id_cols) > 0L) {
    c1 <- sd[[id_cols[1L]]]
    struct_id <- if (is.null(keep_idx)) c1 else c1[keep_idx]
    if (length(id_cols) > 1L && anyNA(struct_id)) {
      struct_id <- Reduce(
        function(cur_id, col) {
          na_pos <- which(is.na(cur_id))
          if (length(na_pos) > 0L) {
            ck <- sd[[col]]
            cur_id[na_pos] <- if (is.null(keep_idx)) {
              ck[na_pos]
            } else {
              ck[keep_idx[na_pos]]
            }
          }
          cur_id
        },
        id_cols[-1L],
        init = struct_id
      )
    }
  }

  u_lib <- unique(lib_vec)
  n_lib <- length(u_lib)
  lib_id <- fastmatch::fmatch(lib_vec, u_lib)
  spectra_cnt <- tabulate(lib_id, nbins = n_lib)

  unique_struct_cnt <- integer(n_lib)
  if (!is.null(struct_id)) {
    valid_s <- !is.na(struct_id)
    if (any(valid_s)) {
      s_sub <- if (all(valid_s)) struct_id else struct_id[valid_s]
      l_sub <- if (all(valid_s)) lib_id else lib_id[valid_s]
      u_s <- unique(s_sub)
      n_s <- length(u_s)
      s_id <- fastmatch::fmatch(s_sub, u_s)
      pair_key <- as.double(l_sub - 1L) * n_s + s_id
      unique_struct_cnt <- tabulate(l_sub[!duplicated(pair_key)], nbins = n_lib)
    }
  }

  ord <- order(spectra_cnt, decreasing = TRUE)
  stats <- tidytable::tidytable(
    library = u_lib[ord],
    spectra = spectra_cnt[ord],
    unique_structures = unique_struct_cnt[ord]
  )
  stats <- add_percentage_column(
    stats,
    count_col = "spectra",
    out_col = "Pct_spectra"
  )
  log_info(
    "\n%s",
    paste(
      utils::capture.output(print.data.frame(x = stats, row.names = FALSE)),
      collapse = "\n"
    )
  )
  invisible(NULL)
}
