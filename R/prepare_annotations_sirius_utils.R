.fast_distinct_with_key_guard <- function(
  df,
  key_cols,
  max_radix_space = 4503599627370496
) {
  n <- nrow(df)
  if (n <= 1L) {
    return(df)
  }
  present_keys <- intersect(key_cols, names(df))
  n_keys <- length(present_keys)
  if (n_keys == 0L || (n_keys == ncol(df) && n_keys > 1L)) {
    return(tidytable::distinct(df))
  }
  k1 <- df[[present_keys[[1L]]]]
  u1 <- unique(k1)
  if (length(u1) == n) {
    return(df)
  }
  id1 <- if (anyNA(u1)) match(k1, u1) else fastmatch::fmatch(k1, u1)
  use_paste <- FALSE
  if (n_keys == 1L) {
    comp_key <- id1
  } else {
    rest_info <- lapply(present_keys[-1L], function(k_nm) {
      ki <- df[[k_nm]]
      ui <- unique(ki)
      idi <- if (anyNA(ui)) match(ki, ui) else fastmatch::fmatch(ki, ui)
      list(id = idi, base = as.double(length(ui) + 1L))
    })
    ids <- c(list(id1), lapply(rest_info, `[[`, "id"))
    bases_rest <- vapply(rest_info, `[[`, numeric(1L), "base")
    total_space <- as.double(length(u1) + 1L) * prod(bases_rest)
    if (total_space < max_radix_space) {
      comp_key <- Reduce(
        function(acc, idx_r) {
          acc * bases_rest[[idx_r]] + (ids[[idx_r + 1L]] - 1L)
        },
        seq_along(bases_rest),
        init = as.double(id1 - 1L)
      )
      if (total_space <= .Machine$integer.max) {
        comp_key <- as.integer(comp_key)
      }
    } else {
      use_paste <- TRUE
      comp_key <- do.call(paste, c(ids, list(sep = ":")))
    }
  }

  dup_fwd <- duplicated(comp_key)
  if (!any(dup_fwd)) {
    return(df)
  }
  if (n_keys == ncol(df) && !use_paste) {
    return(df[!dup_fwd, ])
  }
  if (sum(dup_fwd) * 4L >= n) {
    first_idx <- which(!dup_fwd)
    ck_id <- if (n_keys == 1L) {
      id1
    } else {
      fastmatch::fmatch(comp_key, comp_key[first_idx])
    }
    ref_idx <- first_idx[ck_id]
    non_keys <- setdiff(names(df), present_keys)
    bad_row <- Reduce(
      `|`,
      lapply(non_keys, function(col) {
        v <- df[[col]]
        v_ref <- v[ref_idx]
        (is.na(v) != is.na(v_ref)) | (!is.na(v) & v != v_ref)
      }),
      init = logical(n)
    )
    if (!any(bad_row)) {
      return(df[first_idx, ])
    }
    bad_key_ids <- unique(ck_id[bad_row])
    if (length(bad_key_ids) * 4L >= length(first_idx)) {
      return(tidytable::distinct(df))
    }
    bad_idx <- which(!is.na(fastmatch::fmatch(ck_id, bad_key_ids)))
    good_first <- first_idx[is.na(
      fastmatch::fmatch(seq_along(first_idx), bad_key_ids)
    )]
    keep_all <- sort.int(
      c(good_first, bad_idx[!duplicated(df[bad_idx, ])]),
      method = "radix"
    )
    return(df[keep_all, ])
  }
  dup_idx <- which(dup_fwd | duplicated(comp_key, fromLast = TRUE))
  sub_dups <- duplicated(df[dup_idx, ])
  if (!any(sub_dups)) {
    return(df)
  }
  df[-dup_idx[sub_dups], ]
}

.fast_match_rows <- function(x, y, by, max_radix_space = 4503599627370496) {
  nx <- nrow(x)
  ny <- nrow(y)
  if (nx == 0L || ny == 0L || length(by) == 0L) {
    return(rep(NA_integer_, nx))
  }
  if (length(by) == 1L) {
    k <- by[[1L]]
    yk <- if (is.character(y[[k]])) y[[k]] else as.character(y[[k]])
    keep_y <- !duplicated(yk)
    yk_u <- yk[keep_y]
    y_first <- which(keep_y)
    xk <- if (is.character(x[[k]])) x[[k]] else as.character(x[[k]])
    m <- if (anyNA(yk_u) || anyNA(xk)) {
      match(xk, yk_u)
    } else {
      fastmatch::fmatch(xk, yk_u)
    }
    return(y_first[m])
  }

  key_info <- lapply(by, function(k) {
    yk <- if (is.character(y[[k]])) y[[k]] else as.character(y[[k]])
    uk <- unique(yk)
    xk <- if (is.character(x[[k]])) x[[k]] else as.character(x[[k]])
    if (anyNA(uk) || anyNA(xk)) {
      yi <- match(yk, uk)
      xi <- match(xk, uk)
    } else {
      yi <- fastmatch::fmatch(yk, uk)
      xi <- fastmatch::fmatch(xk, uk)
    }
    list(yi = yi, xi = xi, base = length(uk) + 1L)
  })
  y_ids <- lapply(key_info, `[[`, "yi")
  x_ids <- lapply(key_info, `[[`, "xi")
  bases <- vapply(key_info, `[[`, integer(1L), "base")
  valid_x <- Reduce(
    `&`,
    lapply(x_ids, function(xi) !is.na(xi)),
    init = rep(TRUE, nx)
  )
  if (!any(valid_x)) {
    return(rep(NA_integer_, nx))
  }

  vx_idx <- which(valid_x)
  total_space <- prod(as.double(bases))
  if (total_space < max_radix_space) {
    y_key <- Reduce(
      function(acc, i) acc * as.double(bases[[i]]) + (y_ids[[i]] - 1L),
      2:length(by),
      init = as.double(y_ids[[1L]] - 1L)
    )
    x_key <- Reduce(
      function(acc, i) acc * as.double(bases[[i]]) + (x_ids[[i]][vx_idx] - 1L),
      2:length(by),
      init = as.double(x_ids[[1L]][vx_idx] - 1L)
    )
  } else {
    y_key <- do.call(paste, c(y_ids, list(sep = ":")))
    x_key <- do.call(paste, c(lapply(x_ids, `[`, vx_idx), list(sep = ":")))
  }

  keep_y <- !duplicated(y_key)
  m_vx <- fastmatch::fmatch(x_key, y_key[keep_y])
  out <- rep(NA_integer_, nx)
  out[vx_idx] <- which(keep_y)[m_vx]
  out
}

#' Split SIRIUS Results into Output Tables
#'
#' @description Internal helper to split combined SIRIUS table into CANOPUS,
#'     formula, and structure-specific tables based on column model.
#'
#' @include columns_utils.R
#' @include logs_utils.R
#' @include validations_utils.R
#' @include predicates_utils.R
#' @include harmonize_names_sirius.R
#' @include pre_harmonize_names_sirius.R
#' @include read_from_sirius_zip.R
#' @include prepare_annotations_sirius_io.R
#' @include prepare_annotations_sirius.R
#' @include validations_params.R
#'
#' @param table [data.frame] Data frame with combined SIRIUS results.
#'
#' @return Named list with keys: canopus, formula, structures.
#' @keywords internal
split_sirius_results <- function(table) {
  model <- columns_model()
  tbl_names <- names(table)
  fid_col <- model$features_columns[1]
  valid_fid <- if (fid_col %in% tbl_names) {
    !is.na(table[[fid_col]])
  } else {
    rep(TRUE, nrow(table))
  }

  can_cols <- intersect(
    c(model$features_columns, model$features_calculated_columns),
    tbl_names
  )
  can_filter_col <- model$features_calculated_columns[5]
  keep_can <- if (can_filter_col %in% tbl_names) {
    which(valid_fid & !is.na(table[[can_filter_col]]))
  } else {
    which(valid_fid)
  }
  canopus <- tidytable::distinct(
    tidytable::as_tidytable(as.list(table)[can_cols])[keep_can, ]
  )

  for_cols <- intersect(
    c(model$features_columns, model$candidates_sirius_for_columns),
    tbl_names
  )
  for_filter_col <- model$candidates_sirius_for_columns[2]
  keep_for <- if (for_filter_col %in% tbl_names) {
    which(valid_fid & !is.na(table[[for_filter_col]]))
  } else {
    which(valid_fid)
  }
  formula <- tidytable::distinct(
    tidytable::as_tidytable(as.list(table)[for_cols])[keep_for, ]
  )

  str_cols <- intersect(
    c(
      model$features_columns,
      model$candidates_structures_columns,
      model$candidates_spectra_columns,
      model$candidates_sirius_str_columns
    ),
    tbl_names
  )
  str_sub <- tidytable::as_tidytable(as.list(table)[str_cols])
  if (!all(valid_fid)) {
    str_sub <- str_sub[which(valid_fid), ]
  }
  structures <- .fast_distinct_with_key_guard(
    str_sub,
    c(
      "feature_id",
      "candidate_structure_smiles_no_stereo",
      "candidate_adduct",
      "candidate_library"
    )
  )

  log_debug(
    "Split results: CANOPUS=%d, formulas=%d, structures=%d rows",
    nrow(canopus),
    nrow(formula),
    nrow(structures)
  )
  list(canopus = canopus, formula = formula, structures = structures)
}

.sirius_prepare_spectral_subset <- function(
  spectral_prepared,
  max_analog_abs_mz_error
) {
  lib_col <- spectral_prepared$candidate_library
  dir_idx <- which(!is.na(lib_col) & lib_col != "SIRIUS spectral (analog)")
  ana_idx <- which(!is.na(lib_col) & lib_col == "SIRIUS spectral (analog)")
  if (is.finite(max_analog_abs_mz_error) && length(ana_idx) > 0L) {
    err_ana <- abs(
      as.numeric(spectral_prepared$candidate_structure_error_mz[ana_idx])
    )
    ana_idx <- ana_idx[!is.na(err_ana) & err_ana <= max_analog_abs_mz_error]
  }
  spectral_all <- tidytable::as_tidytable(
    as.list(spectral_prepared[c(dir_idx, ana_idx), ])
  )

  n_sp <- nrow(spectral_all)
  data.table::set(
    spectral_all,
    j = "candidate_count_similarity_peaks_matched",
    value = if (
      "candidate_count_similarity_peaks_matched" %in% names(spectral_all)
    ) {
      as.integer(spectral_all$candidate_count_similarity_peaks_matched)
    } else {
      rep.int(NA_integer_, n_sp)
    }
  )
  if (!"candidate_spectrum_id" %in% names(spectral_all)) {
    data.table::set(
      spectral_all,
      j = "candidate_spectrum_id",
      value = rep.int(NA_character_, n_sp)
    )
  }
  if (!"candidate_structure_name" %in% names(spectral_all)) {
    data.table::set(
      spectral_all,
      j = "candidate_structure_name",
      value = rep.int(NA_character_, n_sp)
    )
  }
  data.table::set(
    spectral_all,
    j = "candidate_score_similarity",
    value = as.numeric(spectral_all$candidate_score_similarity)
  )
  spectral_all
}

.sirius_apply_spectral_overlap <- function(
  structures_keyed,
  spectral_keyed,
  join_key
) {
  in_struct <- !is.na(
    .fast_match_rows(spectral_keyed, structures_keyed, by = join_key)
  )
  spectral_overlap_keyed <- .reduce_sirius_spectral_candidates(
    spectral_keyed[which(in_struct), ],
    join_key = join_key
  )
  spectral_non_overlap_keyed <- spectral_keyed[which(!in_struct), ]

  st_orig_cols <- names(structures_keyed)
  sp_orig_cols <- names(spectral_keyed)
  suffixed_bases <- intersect(
    setdiff(st_orig_cols, join_key),
    setdiff(sp_orig_cols, join_key)
  )
  st_only_cols <- setdiff(st_orig_cols, c(join_key, suffixed_bases))
  sp_only_cols <- setdiff(sp_orig_cols, c(join_key, suffixed_bases))

  if (nrow(spectral_overlap_keyed) > 0L) {
    m_ov <- .fast_match_rows(
      structures_keyed,
      spectral_overlap_keyed,
      by = join_key
    )
    has_ov <- which(!is.na(m_ov))
    ov_rows <- m_ov[has_ov]
    sp_cols <- setdiff(names(spectral_overlap_keyed), join_key)
    data.table::set(
      structures_keyed,
      j = sp_cols,
      value = lapply(sp_cols, function(col) {
        if (col %in% st_orig_cols) {
          cur <- structures_keyed[[col]]
          sp_v <- spectral_overlap_keyed[[col]][ov_rows]
          if (!identical(typeof(cur), typeof(sp_v))) {
            tidytable::coalesce(cur, spectral_overlap_keyed[[col]][m_ov])
          } else {
            na_cur <- is.na(cur[has_ov])
            if (any(na_cur)) {
              cur[has_ov[na_cur]] <- sp_v[na_cur]
            }
            cur
          }
        } else {
          spectral_overlap_keyed[[col]][m_ov]
        }
      })
    )
  } else if (length(sp_only_cols) > 0L) {
    na_sp_idx <- rep(NA_integer_, nrow(structures_keyed))
    data.table::set(
      structures_keyed,
      j = sp_only_cols,
      value = lapply(as.list(spectral_keyed)[sp_only_cols], `[`, na_sp_idx)
    )
  }

  target_order <- intersect(
    c(
      intersect(join_key, names(structures_keyed)),
      st_only_cols,
      sp_only_cols,
      suffixed_bases
    ),
    names(structures_keyed)
  )
  if (length(target_order) > 0L) {
    data.table::setcolorder(structures_keyed, target_order)
  }

  tidytable::bind_rows(structures_keyed, spectral_non_overlap_keyed)
}

#' Merge SIRIUS structure candidates with spectral match scores
#'
#' @description Joins spectral match results into structure candidate rows by
#'     `feature_id` + `candidate_structure_smiles_no_stereo`.
#'     A candidate that appears in both gets all SIRIUS structure scores AND
#'     the spectral similarity score in a single row.  Spectral hits whose
#'     SMILES does not appear in the structure table are kept as standalone
#'     candidate rows.
#'
#' @param structures_prepared [data.frame] Standardized structure candidates.
#' @param spectral_prepared [data.frame] Standardized spectral-match candidates.
#'
#' @return data.frame with merged and unmatched rows combined.
#' @keywords internal
merge_sirius_structures_with_spectral <- function(
  structures_prepared,
  spectral_prepared,
  max_analog_abs_mz_error = 0.01
) {
  if (nrow(spectral_prepared) == 0L) {
    return(structures_prepared)
  }
  if (nrow(structures_prepared) == 0L) {
    return(spectral_prepared)
  }

  smiles_col <- "candidate_structure_smiles_no_stereo"
  if (
    !smiles_col %in% names(spectral_prepared) ||
      all(is.na(spectral_prepared[[smiles_col]]))
  ) {
    return(
      tidytable::bind_rows(structures_prepared, spectral_prepared) |>
        tidytable::distinct()
    )
  }

  join_key <- c("feature_id", "candidate_structure_smiles_no_stereo")
  spectral_all <- .sirius_prepare_spectral_subset(
    spectral_prepared = spectral_prepared,
    max_analog_abs_mz_error = max_analog_abs_mz_error
  )

  st_valid <- !is.na(structures_prepared$feature_id) &
    !is.na(structures_prepared$candidate_structure_smiles_no_stereo)
  structures_keyed <- tidytable::as_tidytable(
    as.list(structures_prepared[which(st_valid), ])
  )
  structures_no_key <- structures_prepared[which(!st_valid), ]

  sp_valid <- !is.na(spectral_all$feature_id) &
    !is.na(spectral_all$candidate_structure_smiles_no_stereo)
  spectral_keyed <- spectral_all[which(sp_valid), ]
  spectral_no_key <- spectral_all[which(!sp_valid), ]

  merged_keyed <- .sirius_apply_spectral_overlap(
    structures_keyed = structures_keyed,
    spectral_keyed = spectral_keyed,
    join_key = join_key
  )
  if ("candidate_score_similarity" %in% names(merged_keyed)) {
    merged_keyed$candidate_score_similarity <- as.numeric(
      merged_keyed$candidate_score_similarity
    )
  }
  if ("candidate_count_similarity_peaks_matched" %in% names(merged_keyed)) {
    merged_keyed$candidate_count_similarity_peaks_matched <- as.integer(
      merged_keyed$candidate_count_similarity_peaks_matched
    )
  }

  .fast_distinct_with_key_guard(
    tidytable::bind_rows(merged_keyed, structures_no_key, spectral_no_key),
    c(
      "feature_id",
      "candidate_structure_smiles_no_stereo",
      "candidate_adduct",
      "candidate_library"
    )
  )
}

.has_overlap_non_na <- function(x, y, col) {
  if (!(col %in% names(x) && col %in% names(y))) {
    return(FALSE)
  }
  xv <- unique(as.character(x[[col]]))
  yv <- unique(as.character(y[[col]]))
  xv <- xv[!is.na(xv) & nzchar(xv)]
  yv <- yv[!is.na(yv) & nzchar(yv)]
  if (length(xv) == 0L || length(yv) == 0L) {
    return(FALSE)
  }
  ws_x <- grep("^[ \t\r\n]|[ \t\r\n]$", xv)
  if (length(ws_x) > 0L) {
    tx <- xv
    tx[ws_x] <- trimws(xv[ws_x])
    xv <- xv[nzchar(tx)]
  }
  ws_y <- grep("^[ \t\r\n]|[ \t\r\n]$", yv)
  if (length(ws_y) > 0L) {
    ty <- yv
    ty[ws_y] <- trimws(yv[ws_y])
    yv <- yv[nzchar(ty)]
  }
  if (length(xv) == 0L || length(yv) == 0L) {
    return(FALSE)
  }
  any(fastmatch::fmatch(xv, yv, nomatch = 0L) > 0L)
}

.pick_sirius_join_keys <- function(x, y, preferred_keys) {
  keys <- character(0)
  if ("feature_id" %in% names(x) && "feature_id" %in% names(y)) {
    keys <- "feature_id"
  }
  optional_keys <- setdiff(preferred_keys, "feature_id")
  optional_keys <- optional_keys[
    optional_keys %in% names(x) & optional_keys %in% names(y)
  ]
  unique(c(
    keys,
    Filter(function(k) .has_overlap_non_na(x, y, k), optional_keys)
  ))
}

.left_join_new_sirius_columns <- function(x, y, by) {
  if (nrow(x) == 0L || nrow(y) == 0L || length(by) == 0L) {
    return(x)
  }
  new_cols <- setdiff(names(y), names(x))
  if (length(new_cols) == 0L) {
    return(x)
  }
  m <- .fast_match_rows(x, y, by = by)
  out <- tidytable::as_tidytable(as.list(x))
  data.table::set(
    out,
    j = new_cols,
    value = lapply(as.list(y)[new_cols], `[`, m)
  )
  out
}

.reduce_sirius_spectral_candidates <- function(spectral_keyed, join_key) {
  n <- nrow(spectral_keyed)
  if (n <= 1L) {
    return(spectral_keyed)
  }
  sim <- as.numeric(spectral_keyed$candidate_score_similarity)
  sim[is.na(sim)] <- -Inf
  pk <- as.numeric(spectral_keyed$candidate_count_similarity_peaks_matched)
  pk[is.na(pk)] <- -Inf
  f_col <- spectral_keyed[[join_key[[1L]]]]
  s_col <- spectral_keyed[[join_key[[2L]]]]
  ord <- order(f_col, s_col, -sim, -pk, method = "radix")
  f_ord <- f_col[ord]
  s_ord <- s_col[ord]
  keep <- c(TRUE, f_ord[-1L] != f_ord[-n] | s_ord[-1L] != s_ord[-n])
  spectral_keyed[ord[keep], ]
}

.build_formula_error_fallback <- function(formulas_prepared) {
  if (
    nrow(formulas_prepared) == 0L ||
      !"feature_id" %in% names(formulas_prepared) ||
      !"candidate_structure_error_mz" %in% names(formulas_prepared)
  ) {
    return(tidytable::tidytable(
      feature_id = character(),
      candidate_structure_error_mz_fallback = numeric()
    ))
  }
  fid <- formulas_prepared$feature_id
  err <- as.numeric(formulas_prepared$candidate_structure_error_mz)
  ok <- which(!is.na(fid) & !is.na(err))
  if (length(ok) == 0L) {
    return(tidytable::tidytable(
      feature_id = character(),
      candidate_structure_error_mz_fallback = numeric()
    ))
  }
  fid_ok <- fid[ok]
  err_ok <- err[ok]
  ord <- order(fid_ok, abs(err_ok), method = "radix")
  keep <- ord[!duplicated(fid_ok[ord])]
  tidytable::tidytable(
    feature_id = fid_ok[keep],
    candidate_structure_error_mz_fallback = err_ok[keep]
  )
}

.apply_candidate_error_mz_fallback <- function(df, formula_error_fallback) {
  out <- tidytable::as_tidytable(as.list(df))
  err <- if ("candidate_structure_error_mz" %in% names(out)) {
    as.numeric(out$candidate_structure_error_mz)
  } else {
    rep(NA_real_, nrow(out))
  }
  na_idx <- which(is.na(err))
  if (length(na_idx) > 0L && nrow(formula_error_fallback) > 0L) {
    fb_f <- formula_error_fallback$feature_id
    q_f <- out$feature_id[na_idx]
    m <- if (anyNA(fb_f) || anyNA(q_f)) {
      match(q_f, fb_f)
    } else {
      fastmatch::fmatch(q_f, fb_f)
    }
    err[na_idx] <- formula_error_fallback$candidate_structure_error_mz_fallback[
      m
    ]
  }
  data.table::set(out, j = "candidate_structure_error_mz", value = err)
  out
}

join_sirius_annotation_tables <- function(
  structures_prepared,
  formulas_prepared,
  canopus_prepared,
  denovo_prepared
) {
  formula_keys <- .pick_sirius_join_keys(
    structures_prepared,
    formulas_prepared,
    c("feature_id", "candidate_adduct", "candidate_structure_molecular_formula")
  )
  canopus_keys <- .pick_sirius_join_keys(
    structures_prepared,
    canopus_prepared,
    c("feature_id", "candidate_adduct", "candidate_structure_molecular_formula")
  )
  denovo_keys <- .pick_sirius_join_keys(
    structures_prepared,
    denovo_prepared,
    c(
      "feature_id",
      "candidate_adduct",
      "candidate_structure_smiles_no_stereo",
      "candidate_structure_molecular_formula"
    )
  )

  structures_enriched <- structures_prepared |>
    .left_join_new_sirius_columns(formulas_prepared, by = formula_keys) |>
    .left_join_new_sirius_columns(canopus_prepared, by = canopus_keys) |>
    .left_join_new_sirius_columns(denovo_prepared, by = denovo_keys)

  denovo_match_keys <- c(
    "feature_id",
    "candidate_structure_smiles_no_stereo",
    "candidate_structure_molecular_formula",
    "candidate_adduct"
  )
  denovo_match_keys <- denovo_match_keys[
    denovo_match_keys %in%
      names(structures_prepared) &
      denovo_match_keys %in% names(denovo_prepared)
  ]

  denovo_only <- if (
    nrow(denovo_prepared) == 0L ||
      !"feature_id" %in% denovo_match_keys ||
      length(denovo_match_keys) < 2L
  ) {
    denovo_prepared
  } else {
    m_dn <- .fast_match_rows(
      denovo_prepared,
      structures_prepared,
      by = denovo_match_keys
    )
    denovo_prepared[which(is.na(m_dn)), ]
  }

  denovo_only_enriched <- denovo_only |>
    .left_join_new_sirius_columns(
      formulas_prepared,
      by = .pick_sirius_join_keys(
        denovo_only,
        formulas_prepared,
        c("feature_id", "candidate_structure_molecular_formula")
      )
    ) |>
    .left_join_new_sirius_columns(
      canopus_prepared,
      by = .pick_sirius_join_keys(
        denovo_only,
        canopus_prepared,
        c(
          "feature_id",
          "candidate_adduct",
          "candidate_structure_molecular_formula"
        )
      )
    )

  formula_error_fallback <- .build_formula_error_fallback(formulas_prepared)
  structures_with_fallback <- .apply_candidate_error_mz_fallback(
    structures_enriched,
    formula_error_fallback
  )
  denovo_only_enriched <- .apply_candidate_error_mz_fallback(
    denovo_only_enriched,
    formula_error_fallback
  )

  .fast_distinct_with_key_guard(
    tidytable::bind_rows(structures_with_fallback, denovo_only_enriched),
    c(
      "feature_id",
      "candidate_structure_smiles_no_stereo",
      "candidate_adduct",
      "candidate_structure_molecular_formula"
    )
  )
}
