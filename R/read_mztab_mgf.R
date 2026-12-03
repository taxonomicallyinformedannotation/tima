#' Write a proxy MGF from a features table.
#'
#' Generates one minimal MGF entry per feature, using the precursor m/z as the
#' sole fragment peak.  Each entry includes both `TITLE=` and `FEATURE_ID=` set
#' to the feature identifier so that [get_spectra_ids()] works correctly when
#' computing spectral network edges from mzTab-M-derived inputs.
#'
#' Features with a missing or non-finite m/z are silently skipped.
#'
#' @param features [data.frame] Feature table with at least two columns:
#'   `id_col` (feature identifier) and `mz_col` (precursor m/z).
#' @param file `character(1)` Output file path.
#' @param id_col `character(1)` Name of the feature identifier column.
#' @param mz_col `character(1)` Name of the precursor m/z column.
#' @return `file` (invisibly).
#' @keywords internal
.write_proxy_mgf <- function(features, file, id_col, mz_col) {
  create_dir(file)

  con <- file(file, open = "wt", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)

  valid_idx <- which(
    !is.na(features[[mz_col]]) &
      is.finite(features[[mz_col]]) &
      features[[mz_col]] > 0
  )
  if (length(valid_idx) == 0L) {
    return(invisible(file))
  }

  fids <- as.character(features[[id_col]][valid_idx])
  mz_vals <- as.numeric(features[[mz_col]][valid_idx])
  mz_str <- format(mz_vals, scientific = FALSE, trim = TRUE)

  n_lines <- 8L * length(valid_idx)
  lines <- character(n_lines)
  line_pos <- seq.int(1L, n_lines, by = 8L)
  lines[line_pos] <- "BEGIN IONS"
  lines[line_pos + 1L] <- paste0("TITLE=", fids)
  lines[line_pos + 2L] <- paste0("FEATURE_ID=", fids)
  lines[line_pos + 3L] <- paste0("PEPMASS=", mz_str)
  lines[line_pos + 4L] <- "CHARGE=1+"
  lines[line_pos + 5L] <- paste0(mz_str, " 1")
  lines[line_pos + 6L] <- "END IONS"
  lines[line_pos + 7L] <- ""

  writeLines(lines, con)

  invisible(file)
}

#' @noRd
.extract_mgf_format_num_vec <- function(x) {
  u <- unique(x)
  s <- as.character(u)
  sci <- grep("[eE]", s)
  if (length(sci) > 0L) {
    s[sci] <- vapply(
      u[sci],
      function(v) format(v, scientific = FALSE, trim = TRUE),
      character(1L)
    )
  }
  if (length(u) == length(x)) s else s[fastmatch::fmatch(x, u)]
}

#' @noRd
.extract_mgf_resolve_feature_ids <- function(
  features,
  id_col,
  mgf_id_all,
  title
) {
  n_entries <- length(mgf_id_all)
  map_keys <- character(0)
  map_vals <- character(0)
  if (
    id_col %in% names(features) && "opt_global_mgf_index" %in% names(features)
  ) {
    fids <- as.character(features[[id_col]])
    mgf_idx_raw <- as.character(features[["opt_global_mgf_index"]])
    valid_raw <- which(!is.na(mgf_idx_raw) & nzchar(mgf_idx_raw))
    if (length(valid_raw) > 0L) {
      splits <- strsplit(mgf_idx_raw[valid_raw], ",", fixed = TRUE)
      all_idxs <- trimws(unlist(splits, use.names = FALSE))
      all_fids <- rep.int(fids[valid_raw], lengths(splits))
      keep_idx <- nzchar(all_idxs)
      if (any(keep_idx)) {
        all_idxs <- all_idxs[keep_idx]
        all_fids <- all_fids[keep_idx]
        first_u <- !duplicated(all_idxs)
        map_keys <- all_idxs[first_u]
        map_vals <- all_fids[first_u]
      }
    }
  }

  feature_id_set <- if (id_col %in% names(features)) {
    as.character(features[[id_col]])
  } else {
    character(0)
  }

  feature_id_val <- rep.int(NA_character_, n_entries)
  valid_mgf_id <- !is.na(mgf_id_all) & nzchar(mgf_id_all)

  # Priority 1: opt_global_mgf_index reverse lookup
  if (length(map_keys) > 0L && any(valid_mgf_id)) {
    idx_p1 <- which(valid_mgf_id)
    m_idx <- fastmatch::fmatch(mgf_id_all[idx_p1], map_keys)
    hit_p1 <- !is.na(m_idx)
    if (any(hit_p1)) {
      feature_id_val[idx_p1[hit_p1]] <- map_vals[m_idx[hit_p1]]
    }
  }

  # Priority 2: parse "id:<N>" from TITLE
  need_p2 <- which(is.na(feature_id_val) & !is.na(title) & nzchar(title))
  if (length(need_p2) > 0L) {
    t_sub <- title[need_p2]
    rx <- regexpr("(?<![_a-zA-Z])id:(\\d+)", t_sub, perl = TRUE)
    hit_p2 <- rx > 0L
    if (any(hit_p2)) {
      feature_id_val[need_p2[hit_p2]] <- substr(
        t_sub[hit_p2],
        rx[hit_p2] + 3L,
        rx[hit_p2] + attr(rx, "match.length")[hit_p2] - 1L
      )
    }
  }

  # Priority 3: use mgf_id directly when it matches a known feature ID
  if (length(feature_id_set) > 0L) {
    need_p3 <- which(is.na(feature_id_val) & valid_mgf_id)
    if (length(need_p3) > 0L) {
      hit_p3 <- !is.na(fastmatch::fmatch(mgf_id_all[need_p3], feature_id_set))
      if (any(hit_p3)) {
        feature_id_val[need_p3[hit_p3]] <- mgf_id_all[need_p3[hit_p3]]
      }
    }
  }

  list(feature_id_val = feature_id_val, valid_mgf_id = valid_mgf_id)
}

#' @noRd
.extract_mgf_format_peaks <- function(spec_mz_raw, spec_int_raw) {
  valid_mz_raw <- !is.na(spec_mz_raw) &
    nzchar(spec_mz_raw) &
    spec_mz_raw != "null"
  valid_int_raw <- !is.na(spec_int_raw) &
    nzchar(spec_int_raw) &
    spec_int_raw != "null"
  both_raw <- which(valid_mz_raw & valid_int_raw)

  if (length(both_raw) == 0L) {
    return(list(peak_vals = character(0), peak_ids = integer(0)))
  }

  mz_sp <- strsplit(spec_mz_raw[both_raw], "|", fixed = TRUE)
  int_sp <- strsplit(spec_int_raw[both_raw], "|", fixed = TRUE)
  len_mz <- lengths(mz_sp)
  len_int <- lengths(int_sp)
  n_peaks_vec <- pmin.int(len_mz, len_int)
  mismatch_len <- which(len_mz != n_peaks_vec | len_int != n_peaks_vec)
  if (length(mismatch_len) > 0L) {
    mz_sp[mismatch_len] <- Map(
      function(v, np) v[seq_len(np)],
      mz_sp[mismatch_len],
      n_peaks_vec[mismatch_len]
    )
    int_sp[mismatch_len] <- Map(
      function(v, np) v[seq_len(np)],
      int_sp[mismatch_len],
      n_peaks_vec[mismatch_len]
    )
  }

  has_peaks <- n_peaks_vec > 0L
  if (!any(has_peaks)) {
    return(list(peak_vals = character(0), peak_ids = integer(0)))
  }

  idx_hp <- both_raw[has_peaks]
  np_hp <- n_peaks_vec[has_peaks]
  flat_mz_num <- .parse_numeric_vector(unlist(
    mz_sp[has_peaks],
    use.names = FALSE
  ))
  flat_int_num <- .parse_numeric_vector(unlist(
    int_sp[has_peaks],
    use.names = FALSE
  ))
  valid_p <- !is.na(flat_mz_num) &
    is.finite(flat_mz_num) &
    !is.na(flat_int_num) &
    is.finite(flat_int_num)
  if (!any(valid_p)) {
    return(list(peak_vals = character(0), peak_ids = integer(0)))
  }

  spec_grp <- rep.int(seq_along(idx_hp), np_hp)
  if (!all(valid_p)) {
    flat_mz_num <- flat_mz_num[valid_p]
    flat_int_num <- flat_int_num[valid_p]
    spec_grp <- spec_grp[valid_p]
  }
  peak_vals <- paste(
    .extract_mgf_format_num_vec(flat_mz_num),
    .extract_mgf_format_num_vec(flat_int_num)
  )
  list(peak_vals = peak_vals, peak_ids = idx_hp[spec_grp])
}

#' Extract embedded masster-style COM MGF spectra from mzTab-M file
#'
#' Masster encodes MS spectra inside COM lines using a custom tabular format:
#' - `COM\tMGH\t<col1>\t<col2>...` defines the column header row
#' - `COM\tMGF\t<val1>\t<val2>...` defines one spectrum per row
#'
#' @details The function emits a `FEATURE_ID=` field in each MGF entry so that
#'   [get_spectra_ids()] can later map spectra back to TIMA feature IDs.
#'   Feature IDs are resolved in this priority order:
#'   1. Reverse-lookup from `opt_global_mgf_index` column (masster >= 0.5)
#'   2. Parse the `id:<N>` key from the TITLE string
#'   3. Use `mgf_id` directly when it equals the feature ID
#'
#' @return Character vector of MGF lines, or NULL if no embedded spectra found.
#' @keywords internal
.extract_embedded_mgf <- function(input, features, id_col, lines = NULL) {
  if (is.null(lines)) {
    lines <- readLines(input, warn = FALSE, encoding = "UTF-8")
    if (length(lines) > 0L) {
      lines[[1L]] <- .strip_utf8_bom(lines[[1L]])
    }
    lines <- .normalize_mztab_prefix_sep(lines)
  }

  com_lines <- lines[startsWith(lines, "COM\t")]
  if (length(com_lines) == 0L) {
    return(NULL)
  }
  mgh_lines <- grep(
    "^COM\t[Mm][Gg][Hh]\t",
    com_lines,
    value = TRUE,
    perl = TRUE
  )
  if (length(mgh_lines) == 0L) {
    return(NULL)
  }

  mgh_cols <- strsplit(mgh_lines[[1L]], "\t", fixed = TRUE)[[1L]]
  if (length(mgh_cols) < 3L) {
    return(NULL)
  }
  col_names <- mgh_cols[seq(3L, length(mgh_cols))]

  mgf_data_lines <- grep(
    "^COM\t[Mm][Gg][Ff]\t",
    com_lines,
    value = TRUE,
    perl = TRUE
  )
  n_spec <- length(mgf_data_lines)
  if (n_spec == 0L) {
    return(NULL)
  }

  all_parts <- strsplit(mgf_data_lines, "\t", fixed = TRUE)
  part_lens <- lengths(all_parts)
  target_len <- length(col_names) + 2L
  uniform_len <- all(part_lens == target_len)
  mat_parts <- if (uniform_len) {
    matrix(
      unlist(all_parts, use.names = FALSE),
      nrow = target_len,
      ncol = n_spec
    )
  } else {
    NULL
  }

  extract_col_vec <- function(name) {
    idx <- match(name, col_names)
    if (is.na(idx)) {
      return(rep.int(NA_character_, n_spec))
    }
    pos <- idx + 2L
    if (uniform_len && pos <= target_len) {
      return(mat_parts[pos, ])
    }
    out <- rep.int(NA_character_, n_spec)
    ok <- which(part_lens >= pos)
    if (length(ok) > 0L) {
      out[ok] <- vapply(all_parts[ok], `[[`, character(1L), pos)
    }
    out
  }

  prec_mz_all <- .parse_numeric_vector(extract_col_vec("prec_mz"))
  valid_spec <- which(!is.na(prec_mz_all) & prec_mz_all > 0)
  n_entries <- length(valid_spec)
  if (n_entries == 0L) {
    return(NULL)
  }

  mgf_id_all <- extract_col_vec("mgf_id")[valid_spec]
  prec_mz <- prec_mz_all[valid_spec]
  prec_rt <- .parse_numeric_vector(extract_col_vec("prec_rt")[valid_spec])
  ms_level <- extract_col_vec("level")[valid_spec]
  title <- extract_col_vec("title")[valid_spec]
  spec_mz_raw <- extract_col_vec("spec_mz")[valid_spec]
  spec_int_raw <- extract_col_vec("spec_int")[valid_spec]

  resolved <- .extract_mgf_resolve_feature_ids(
    features = features,
    id_col = id_col,
    mgf_id_all = mgf_id_all,
    title = title
  )
  feature_id_val <- resolved$feature_id_val
  valid_mgf_id <- resolved$valid_mgf_id

  entry_title <- title
  valid_title <- !is.na(title) & nzchar(title) & title != "null"
  if (!all(valid_title)) {
    miss_t <- which(!valid_title)
    has_fid <- !is.na(feature_id_val[miss_t])
    if (any(has_fid)) {
      entry_title[miss_t[has_fid]] <- feature_id_val[miss_t[has_fid]]
    }
    still_miss <- miss_t[!has_fid]
    if (length(still_miss) > 0L) {
      has_mid <- valid_mgf_id[still_miss]
      if (any(has_mid)) {
        entry_title[still_miss[has_mid]] <- paste0(
          "mgf_id:",
          mgf_id_all[still_miss[has_mid]]
        )
      }
      no_mid <- still_miss[!has_mid]
      if (length(no_mid) > 0L) {
        entry_title[no_mid] <- paste0(
          "mz:",
          .extract_mgf_format_num_vec(prec_mz[no_mid])
        )
      }
    }
  }

  pepmass_lines <- paste0("PEPMASS=", .extract_mgf_format_num_vec(prec_mz))
  valid_rt <- !is.na(prec_rt) & is.finite(prec_rt)
  rt_lines <- rep.int(NA_character_, n_entries)
  if (any(valid_rt)) {
    rt_lines[valid_rt] <- paste0(
      "RTINSECONDS=",
      .extract_mgf_format_num_vec(prec_rt[valid_rt])
    )
  }
  valid_mslevel <- !is.na(ms_level) & nzchar(ms_level) & ms_level != "null"
  mslevel_lines <- rep.int(NA_character_, n_entries)
  if (any(valid_mslevel)) {
    mslevel_lines[valid_mslevel] <- paste0("MSLEVEL=", ms_level[valid_mslevel])
  }
  has_fid_all <- !is.na(feature_id_val)
  fid_lines <- rep.int(NA_character_, n_entries)
  if (any(has_fid_all)) {
    fid_lines[has_fid_all] <- paste0("FEATURE_ID=", feature_id_val[has_fid_all])
  }

  peaks <- .extract_mgf_format_peaks(spec_mz_raw, spec_int_raw)

  hdr_mat <- rbind(
    "BEGIN IONS",
    paste0("TITLE=", entry_title),
    fid_lines,
    pepmass_lines,
    rt_lines,
    mslevel_lines
  )
  hdr_keep <- !is.na(hdr_mat)
  all_vals <- c(
    hdr_mat[hdr_keep],
    peaks$peak_vals,
    rep.int(c("END IONS", ""), n_entries)
  )
  all_ids <- c(
    col(hdr_mat)[hdr_keep],
    peaks$peak_ids,
    rep(seq_len(n_entries), each = 2L)
  )
  all_vals[order(all_ids, method = "radix")]
}
