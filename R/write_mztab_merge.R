#' Read base mzTab while preserving unmanaged lines
#'
#' Collects passthrough content as every non-blank line that does not belong to
#' the managed TIMA sections (`MTD`, `SMH/SML`, `SFH/SMF`, `SEH/SME`). This
#' includes custom extension blocks and comment rows from anywhere in the file.
#' Passthrough lines are emitted before the TIMA-managed metadata section.
#'
#' @keywords internal
#' @include coerce_utils.R mztab_parser.R read_mztab.R write_mztab_format_utils.R
.mztab_read_base <- function(path) {
  if (.mztab_is_json_path(path)) {
    tabs <- read_mztab_tables(path)
    return(list(
      metadata = tabs$metadata,
      sml = tabs$sml,
      smf = tabs$smf,
      sme = tabs$sme,
      passthrough = character(0)
    ))
  }

  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (length(lines) > 0L) {
    lines[[1L]] <- .strip_utf8_bom(lines[[1L]])
  }

  lines_norm <- .normalize_mztab_prefix_sep(lines)
  managed <- grepl("^(MTD|SMH|SML|SFH|SMF|SEH|SME)(\\t|$)", lines_norm)

  # Preserve all non-managed non-blank lines in original order, regardless of
  # whether they occur before or after managed sections.
  passthrough_idx <- which(!managed & nzchar(lines))

  list(
    metadata = .parse_mztab_metadata(lines_norm),
    sml = .parse_mztab_section_table(lines_norm, "SMH", "SML"),
    smf = .parse_mztab_section_table(lines_norm, "SFH", "SMF"),
    sme = .parse_mztab_section_table(lines_norm, "SEH", "SME"),
    passthrough = lines[passthrough_idx]
  )
}

#' Merge TIMA-derived tables into a base mzTab
#' @keywords internal
.mztab_merge_tables <- function(base, sml_new, smf_new, sme_new) {
  smf_base <- as.data.frame(
    base$smf,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  sme_base <- as.data.frame(
    base$sme,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  sml_base <- as.data.frame(
    base$sml,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  smf_new <- as.data.frame(
    smf_new,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  sme_new <- as.data.frame(
    sme_new,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  sml_new <- as.data.frame(
    sml_new,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  # Harmonize legacy column names from base files.
  if ("SML_ID_REFS" %in% colnames(smf_base)) {
    smf_base <- smf_base[,
      setdiff(colnames(smf_base), "SML_ID_REFS"),
      drop = FALSE
    ]
  }
  if ("SME_ID_REFS" %in% colnames(sml_base)) {
    sml_base <- sml_base[,
      setdiff(colnames(sml_base), "SME_ID_REFS"),
      drop = FALSE
    ]
  }
  if (
    "best_id_evidence_value" %in%
      colnames(sml_base) &&
      !"best_id_confidence_value" %in% colnames(sml_base)
  ) {
    colnames(sml_base)[colnames(sml_base) == "best_id_evidence_value"] <-
      "best_id_confidence_value"
  }

  # Drop placeholder single-assay abundance column from new tables when base
  # already carries quantitative columns (otherwise MZT-T025/missing assay).
  if (any(grepl("^abundance_assay\\[", colnames(smf_base)))) {
    smf_new <- smf_new[,
      setdiff(colnames(smf_new), "abundance_assay[1]"),
      drop = FALSE
    ]
  }
  if (any(grepl("^abundance_", colnames(sml_base)))) {
    drop_abund <- intersect(
      c(
        "abundance_assay[1]",
        "abundance_study_variable[1]",
        "abundance_variation_study_variable[1]"
      ),
      setdiff(colnames(sml_new), colnames(sml_base))
    )
    if (length(drop_abund) > 0L) {
      sml_new <- sml_new[, setdiff(colnames(sml_new), drop_abund), drop = FALSE]
    }
  }

  # Ensure canonical 2.1 columns exist in base tables before merging.
  smf_base <- .mztab_ensure_cols(
    smf_base,
    c(
      "SMF_ID",
      "SME_ID_REFS",
      "SME_ID_REF_ambiguity_code",
      "adduct_ion",
      "isotopomer",
      "exp_mass_to_charge",
      "charge",
      "retention_time_in_seconds",
      "retention_time_in_seconds_start",
      "retention_time_in_seconds_end"
    )
  )
  sme_icm_cols <- grep(
    "^id_confidence_measure\\[\\d+\\]$",
    unique(c(colnames(sme_base), colnames(sme_new))),
    value = TRUE,
    perl = TRUE
  )
  if (length(sme_icm_cols) == 0L) {
    sme_icm_cols <- "id_confidence_measure[1]"
  } else {
    icm_idx <- as.integer(sub(
      "^id_confidence_measure\\[(\\d+)\\]$",
      "\\1",
      sme_icm_cols
    ))
    sme_icm_cols <- sme_icm_cols[order(icm_idx)]
  }
  sme_base <- .mztab_ensure_cols(
    sme_base,
    c(
      "SME_ID",
      "evidence_input_id",
      "database_identifier",
      "chemical_formula",
      "smiles",
      "inchi",
      "chemical_name",
      "uri",
      "derivatized_form",
      "adduct_ion",
      "exp_mass_to_charge",
      "charge",
      "theoretical_mass_to_charge",
      "spectra_ref",
      "identification_method",
      "ms_level",
      sme_icm_cols,
      "rank"
    )
  )
  sml_base <- .mztab_ensure_cols(
    sml_base,
    c(
      "SML_ID",
      "SMF_ID_REFS",
      "database_identifier",
      "chemical_formula",
      "smiles",
      "inchi",
      "chemical_name",
      "uri",
      "theoretical_neutral_mass",
      "adduct_ions",
      "reliability",
      "best_id_confidence_measure",
      "best_id_confidence_value"
    )
  )

  smf_all_cols <- .mztab_order_merged_cols(unique(c(
    colnames(smf_base),
    colnames(smf_new)
  )))
  sme_all_cols <- .mztab_order_merged_cols(
    unique(c(colnames(sme_base), colnames(sme_new))),
    canon_override = c(
      "SME_ID",
      "evidence_input_id",
      "database_identifier",
      "chemical_formula",
      "smiles",
      "inchi",
      "chemical_name",
      "uri",
      "derivatized_form",
      "adduct_ion",
      "exp_mass_to_charge",
      "charge",
      "theoretical_mass_to_charge",
      "spectra_ref",
      "identification_method",
      "ms_level",
      sme_icm_cols,
      "rank"
    )
  )
  sml_all_cols <- .mztab_order_merged_cols(unique(c(
    colnames(sml_base),
    colnames(sml_new)
  )))

  smf_base <- .mztab_ensure_cols(smf_base, smf_all_cols)
  smf_new <- .mztab_ensure_cols(smf_new, smf_all_cols)
  sme_base <- .mztab_ensure_cols(sme_base, sme_all_cols)
  sme_new <- .mztab_ensure_cols(sme_new, sme_all_cols)
  sml_base <- .mztab_ensure_cols(sml_base, sml_all_cols)
  sml_new <- .mztab_ensure_cols(sml_new, sml_all_cols)

  map_smf <- .mztab_merge_smf_rows(smf_base, smf_new)
  smf_all <- map_smf$smf
  smf_id_map <- map_smf$id_map

  map_sme <- .mztab_merge_sme_rows(sme_base, sme_new, smf_id_map)
  sme_all <- map_sme$sme
  sme_id_map <- map_sme$id_map

  map_sml <- .mztab_merge_sml_rows(sml_base, sml_new, smf_id_map, sme_id_map)
  sml_all <- map_sml$sml

  list(
    sml = sml_all,
    smf = smf_all,
    sme = sme_all
  )
}

#' Order merged section columns so abundance_* precedes opt_* and feature_id is last
#' @keywords internal
.mztab_order_merged_cols <- function(all_cols, canon_override = NULL) {
  sort_indexed <- function(cols, pfx) {
    if (length(cols) <= 1L) {
      return(cols)
    }
    nums <- suppressWarnings(as.integer(sub(
      paste0("^", pfx, "\\[(\\d+)\\]$"),
      "\\1",
      cols,
      perl = TRUE
    )))
    cols[order(nums, cols)]
  }
  a_assay <- sort_indexed(
    grep("^abundance_assay\\[\\d+\\]$", all_cols, value = TRUE, perl = TRUE),
    "abundance_assay"
  )
  a_sv <- sort_indexed(
    grep(
      "^abundance_study_variable\\[\\d+\\]$",
      all_cols,
      value = TRUE,
      perl = TRUE
    ),
    "abundance_study_variable"
  )
  a_var <- sort_indexed(
    grep(
      "^abundance_variation_study_variable\\[\\d+\\]$",
      all_cols,
      value = TRUE,
      perl = TRUE
    ),
    "abundance_variation_study_variable"
  )
  abund_cols <- c(a_assay, a_sv, a_var)
  opt_cols <- grep("^opt_", all_cols, value = TRUE, perl = TRUE)
  internal_cols <- intersect("feature_id", all_cols)
  core_pool <- setdiff(all_cols, c(abund_cols, opt_cols, internal_cols))
  core_cols <- if (!is.null(canon_override)) {
    c(intersect(canon_override, core_pool), setdiff(core_pool, canon_override))
  } else {
    core_pool
  }
  c(core_cols, abund_cols, opt_cols, internal_cols)
}

#' Ensure columns exist and are character
#' @keywords internal
.mztab_ensure_cols <- function(tbl, cols) {
  tbl <- as.data.frame(tbl, stringsAsFactors = FALSE, check.names = FALSE)
  if (nrow(tbl) == 0L && ncol(tbl) == 0L) {
    tbl <- data.frame(stringsAsFactors = FALSE, check.names = FALSE)
  }
  missing_cols <- setdiff(cols, colnames(tbl))
  if (length(missing_cols) > 0L) {
    new_cols <- rep(list(character(nrow(tbl))), length(missing_cols))
    names(new_cols) <- missing_cols
    tbl <- cbind(
      tbl,
      as.data.frame(new_cols, stringsAsFactors = FALSE, check.names = FALSE)
    )
  }
  ordered_cols <- .mztab_order_merged_cols(
    unique(c(cols, colnames(tbl))),
    canon_override = cols
  )
  tbl <- tbl[, ordered_cols, drop = FALSE]
  tbl[] <- lapply(tbl, .mztab_norm_scalar)
  rm(cols, ordered_cols)
  tidytable::as_tidytable(tbl)
}

#' Build stable key for SMF deduplication
#' @keywords internal
.mztab_smf_key <- function(tbl) {
  tbl_df <- as.data.frame(tbl, stringsAsFactors = FALSE, check.names = FALSE)

  opt_cols <- grep("^opt_", colnames(tbl_df), value = TRUE)

  opt_sig <- if (length(opt_cols) > 0L) {
    opt_values <- lapply(tbl_df[, opt_cols, drop = FALSE], function(x) {
      x <- as.character(x)
      x[is.na(x) | !nzchar(x)] <- "null"
      x
    })
    result <- do.call(paste, c(opt_values, sep = "|"))
    rm(opt_values)
    result
  } else {
    rep("null", nrow(tbl_df))
  }

  result <- paste(
    tbl_df$exp_mass_to_charge,
    tbl_df$retention_time_in_seconds,
    tbl_df$charge,
    opt_sig,
    sep = "||"
  )
  result
}

#' Build stable key for SME deduplication
#' @keywords internal
.mztab_sme_key <- function(tbl) {
  paste(
    tbl$database_identifier,
    tbl$evidence_input_id,
    tbl$adduct_ion,
    tbl$rank,
    tbl$exp_mass_to_charge,
    tbl$charge,
    tbl$theoretical_mass_to_charge,
    tbl$identification_method,
    tbl$ms_level,
    tbl$chemical_formula,
    tbl$inchi,
    sep = "||"
  )
}

#' Build stable key for SML deduplication
#' @keywords internal
.mztab_sml_key <- function(tbl) {
  primary <- tbl$database_identifier
  fallback <- paste(
    tbl$chemical_name,
    tbl$chemical_formula,
    tbl$adduct_ions,
    sep = "||"
  )
  ifelse(primary == "null" | !nzchar(primary), fallback, primary)
}

#' Shared SMF/SME row merge helper returning merged rows and remapped ID map
#' @noRd
.mztab_merge_rows <- function(
  base_df,
  new_df,
  id_col,
  key_fn
) {
  base_keys <- if (nrow(base_df) > 0L) key_fn(base_df) else character(0)
  id_map <- stats::setNames(character(0), character(0))
  next_id <- .mztab_next_numeric_id(base_df[[id_col]])

  new_keys <- key_fn(new_df)
  match_idx <- match(new_keys, base_keys)

  dup_idx <- which(!is.na(match_idx))
  new_row_indices <- which(is.na(match_idx))
  new_rows_count <- length(new_row_indices)

  if (length(dup_idx) > 0L) {
    old_ids <- new_df[[id_col]][dup_idx]
    mapped_ids <- base_df[[id_col]][match_idx[dup_idx]]
    id_map <- stats::setNames(as.list(mapped_ids), old_ids)
  }

  if (new_rows_count > 0L) {
    new_rows <- new_df[new_row_indices, , drop = FALSE]
    new_rows[[id_col]] <- as.character(next_id + seq_len(new_rows_count) - 1L)

    new_map <- stats::setNames(
      as.list(new_rows[[id_col]]),
      new_df[[id_col]][new_row_indices]
    )
    id_map <- c(as.list(id_map), new_map)
    base_df <- tidytable::bind_rows(base_df, new_rows)
  }

  list(rows = base_df, id_map = id_map)
}

#' Merge SMF rows and return id map from new IDs to final IDs
#' @keywords internal
.mztab_merge_smf_rows <- function(smf_base, smf_new) {
  base_df <- as.data.frame(
    smf_base,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  new_df <- as.data.frame(
    smf_new,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  base_keys <- if (nrow(base_df) > 0L) .mztab_smf_key(base_df) else character(0)
  new_keys <- .mztab_smf_key(new_df)
  match_idx <- match(new_keys, base_keys)

  # Match by feature_id == base SMF_ID when derived from base_mztab (with m/z check).
  if (nrow(base_df) > 0L && "feature_id" %in% colnames(new_df)) {
    unmatched <- which(is.na(match_idx))
    if (length(unmatched) > 0L) {
      fid_m <- fastmatch::fmatch(
        as.character(new_df$feature_id[unmatched]),
        as.character(base_df$SMF_ID)
      )
      mz_new <- .parse_numeric_vector(new_df$exp_mass_to_charge[unmatched])
      mz_base <- .parse_numeric_vector(base_df$exp_mass_to_charge)
      ok <- !is.na(fid_m) &
        (is.na(mz_new) |
          is.na(mz_base[fid_m]) |
          abs(mz_new - mz_base[fid_m]) < 0.05)
      if (any(ok)) {
        match_idx[unmatched[ok]] <- fid_m[ok]
      }
    }
  }

  id_map <- stats::setNames(character(0), character(0))
  next_id <- .mztab_next_numeric_id(base_df$SMF_ID)

  dup_idx <- which(!is.na(match_idx))
  new_row_indices <- which(is.na(match_idx))

  if (length(dup_idx) > 0L) {
    old_ids <- as.character(new_df$SMF_ID[dup_idx])
    mapped_ids <- as.character(base_df$SMF_ID[match_idx[dup_idx]])
    id_map <- stats::setNames(as.list(mapped_ids), old_ids)

    # Carry feature_id and non-null opt_* enrichment onto matched base rows.
    b_rows <- match_idx[dup_idx]
    if (
      "feature_id" %in% colnames(base_df) && "feature_id" %in% colnames(new_df)
    ) {
      base_df$feature_id[b_rows] <- new_df$feature_id[dup_idx]
    }
    opt_cols <- grep(
      "^opt_",
      intersect(colnames(base_df), colnames(new_df)),
      value = TRUE
    )
    for (oc in opt_cols) {
      cur_v <- as.character(base_df[[oc]][b_rows])
      new_v <- as.character(new_df[[oc]][dup_idx])
      fill <- (is.na(cur_v) | !nzchar(cur_v) | cur_v == "null") &
        !is.na(new_v) &
        nzchar(new_v) &
        new_v != "null"
      if (any(fill)) {
        base_df[[oc]][b_rows[fill]] <- new_v[fill]
      }
    }
  }

  if (length(new_row_indices) > 0L) {
    new_rows <- new_df[new_row_indices, , drop = FALSE]
    new_rows$SMF_ID <- as.character(next_id + seq_len(nrow(new_rows)) - 1L)
    new_map <- stats::setNames(
      as.list(new_rows$SMF_ID),
      new_df$SMF_ID[new_row_indices]
    )
    id_map <- c(as.list(id_map), new_map)
    base_df <- tidytable::bind_rows(
      tidytable::as_tidytable(base_df),
      tidytable::as_tidytable(new_rows)
    )
  } else {
    base_df <- tidytable::as_tidytable(base_df)
  }

  list(smf = base_df, id_map = id_map)
}

#' Merge SME rows and return id map from new IDs to final IDs
#' @keywords internal
.mztab_merge_sme_rows <- function(sme_base, sme_new, smf_id_map) {
  sme_new <- sme_new |>
    tidytable::mutate(
      evidence_input_id = .mztab_remap_ref_ids(evidence_input_id, smf_id_map)
    )
  res <- .mztab_merge_rows(
    base_df = sme_base,
    new_df = sme_new,
    id_col = "SME_ID",
    key_fn = .mztab_sme_key
  )
  list(sme = res$rows, id_map = res$id_map)
}

#' Merge SML rows and enrich empty base rows or union existing duplicates
#' @keywords internal
.mztab_merge_sml_rows <- function(sml_base, sml_new, smf_id_map, sme_id_map) {
  sml_df <- as.data.frame(
    sml_base,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  new_df <- as.data.frame(
    sml_new,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  new_df$SMF_ID_REFS <- .mztab_remap_ref_ids(new_df$SMF_ID_REFS, smf_id_map)

  # 1. Enrich unannotated base SML rows (database_identifier == "null") matching by SMF_ID_REFS.
  enriched_new <- rep(FALSE, nrow(new_df))
  if (nrow(sml_df) > 0L && nrow(new_df) > 0L) {
    base_unann <- is.na(sml_df$database_identifier) |
      !nzchar(sml_df$database_identifier) |
      sml_df$database_identifier == "null"
    if (any(base_unann)) {
      unann_idx <- which(base_unann)
      unann_smf <- as.character(sml_df$SMF_ID_REFS[unann_idx])
      m_unann <- fastmatch::fmatch(as.character(new_df$SMF_ID_REFS), unann_smf)
      hit_n <- which(!is.na(m_unann))
      if (length(hit_n) > 0L) {
        ann_cols <- intersect(
          c(
            "database_identifier",
            "chemical_formula",
            "smiles",
            "inchi",
            "chemical_name",
            "uri",
            "theoretical_neutral_mass",
            "adduct_ions",
            "reliability",
            "best_id_confidence_measure",
            "best_id_confidence_value"
          ),
          intersect(colnames(sml_df), colnames(new_df))
        )
        b_targets <- unann_idx[m_unann[hit_n]]
        keep_first <- !duplicated(b_targets)
        b_targets <- b_targets[keep_first]
        n_sources <- hit_n[keep_first]
        sml_df[b_targets, ann_cols] <- new_df[n_sources, ann_cols, drop = FALSE]
        enriched_new[hit_n[keep_first]] <- TRUE
      }
    }
  }

  # 2. Match remaining new rows against already-annotated base rows via compound key.
  rem_idx <- which(!enriched_new)
  if (length(rem_idx) > 0L) {
    rem_df <- new_df[rem_idx, , drop = FALSE]
    base_keys <- if (nrow(sml_df) > 0L) .mztab_sml_key(sml_df) else character(0)
    new_keys <- .mztab_sml_key(rem_df)
    match_idx <- match(new_keys, base_keys)

    add_idx <- which(is.na(match_idx))
    if (length(add_idx) > 0L) {
      next_id <- .mztab_next_numeric_id(sml_df$SML_ID)
      add_rows <- rem_df[add_idx, , drop = FALSE]
      add_rows$SML_ID <- as.character(next_id + seq_len(nrow(add_rows)) - 1L)
      sml_df <- as.data.frame(
        tidytable::bind_rows(
          tidytable::as_tidytable(sml_df),
          tidytable::as_tidytable(add_rows)
        ),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    }

    dup_idx <- which(!is.na(match_idx))
    if (length(dup_idx) > 0L) {
      base_idx <- match_idx[dup_idx]
      ref_cols <- intersect(c("SMF_ID_REFS", "adduct_ions"), colnames(sml_df))
      u_bidx <- unique(base_idx)
      b_f <- factor(base_idx, levels = u_bidx)
      sml_df[u_bidx, ref_cols] <- lapply(
        ref_cols,
        function(col) {
          grouped <- split(rem_df[[col]][dup_idx], b_f)
          unlist(
            Map(
              function(cur, vals) {
                Reduce(.mztab_union_ref_ids, vals, init = cur)
              },
              sml_df[[col]][u_bidx],
              unname(grouped)
            ),
            use.names = FALSE
          )
        }
      )
    }
  }

  list(sml = tidytable::as_tidytable(sml_df))
}

#' Refresh SMF SME_ID_REFS and ambiguity code from SME definitions
#' @keywords internal
.mztab_refresh_smf_sme_refs <- function(smf, sme) {
  if (nrow(smf) == 0L) {
    return(smf)
  }
  if (nrow(sme) == 0L) {
    smf$SME_ID_REFS <- rep("null", nrow(smf))
    smf$SME_ID_REF_ambiguity_code <- rep("null", nrow(smf))
    return(smf)
  }

  smf_df <- as.data.frame(smf, stringsAsFactors = FALSE, check.names = FALSE)
  sme_df <- as.data.frame(sme, stringsAsFactors = FALSE, check.names = FALSE)

  smf_df$SME_ID_REFS <- rep.int("null", nrow(smf_df))
  smf_df$SME_ID_REF_ambiguity_code <- rep.int("null", nrow(smf_df))

  smf_feature_ids <- if ("feature_id" %in% colnames(smf_df)) {
    v <- as.character(smf_df$feature_id)
    v[is.na(v) | !nzchar(v) | v == "null"] <- NA_character_
    v
  } else {
    rep.int(NA_character_, nrow(smf_df))
  }
  if (anyNA(smf_feature_ids) && "SMF_ID" %in% colnames(smf_df)) {
    na_s <- is.na(smf_feature_ids)
    smf_ids_raw <- as.character(smf_df$SMF_ID[na_s])
    valid_s <- !is.na(smf_ids_raw) & nzchar(smf_ids_raw) & smf_ids_raw != "null"
    if (any(valid_s)) {
      smf_feature_ids[which(na_s)[valid_s]] <- paste0(
        "__smf_",
        smf_ids_raw[valid_s]
      )
    }
  }

  sme_feature_ids <- if ("feature_id" %in% colnames(sme_df)) {
    v <- as.character(sme_df$feature_id)
    v[is.na(v) | !nzchar(v) | v == "null"] <- NA_character_
    v
  } else {
    rep.int(NA_character_, nrow(sme_df))
  }
  # Fallback to evidence_input_id == SMF_ID when feature_id is absent.
  if (
    anyNA(sme_feature_ids) &&
      "evidence_input_id" %in% colnames(sme_df) &&
      "SMF_ID" %in% colnames(smf_df)
  ) {
    ev_in <- as.character(sme_df$evidence_input_id)
    ev_in[is.na(ev_in) | !nzchar(ev_in) | ev_in == "null"] <- NA_character_
    smf_ids_chr <- as.character(smf_df$SMF_ID)
    fill_ev <- is.na(sme_feature_ids) & !is.na(ev_in) & (ev_in %in% smf_ids_chr)
    if (any(fill_ev)) {
      m_fid <- fastmatch::fmatch(ev_in[fill_ev], smf_ids_chr)
      fill_vals <- smf_feature_ids[m_fid]
      ok_f <- !is.na(fill_vals)
      sme_feature_ids[which(fill_ev)[ok_f]] <- fill_vals[ok_f]
    }
  }

  valid_sme_idx <- which(!is.na(sme_feature_ids))
  if (length(valid_sme_idx) == 0L) {
    return(tidytable::as_tidytable(smf_df))
  }

  valid_sme_fids <- sme_feature_ids[valid_sme_idx]
  valid_sme_ids <- unique(valid_sme_fids)
  n_u <- length(valid_sme_ids)

  matched_positions <- fastmatch::fmatch(smf_feature_ids, valid_sme_ids)
  has_lookup <- !is.na(matched_positions)
  if (!any(has_lookup)) {
    return(tidytable::as_tidytable(smf_df))
  }

  fid_id <- fastmatch::fmatch(valid_sme_fids, valid_sme_ids)
  counts <- tabulate(fid_id, nbins = n_u)

  sme_ids_clean <- as.character(sme_df$SME_ID[valid_sme_idx])
  sme_ids_clean[
    is.na(sme_ids_clean) | !nzchar(sme_ids_clean) | sme_ids_clean == "null"
  ] <- NA_character_

  lookup_refs <- rep.int("null", n_u)
  lookup_amb <- rep.int("null", n_u)

  single_fids <- which(counts == 1L)
  if (length(single_fids) > 0L) {
    single_pos <- fastmatch::fmatch(single_fids, fid_id)
    s_refs <- sme_ids_clean[single_pos]
    valid_s <- !is.na(s_refs)
    lookup_refs[single_fids[valid_s]] <- s_refs[valid_s]
  }

  if (any(counts > 1L)) {
    multi_mask <- counts[fid_id] > 1L
    m_pos <- which(multi_mask)
    m_fid <- fid_id[m_pos]
    ord_m <- order(m_fid, method = "radix")
    m_pos <- m_pos[ord_m]
    m_fid <- m_fid[ord_m]

    count_distinct_col <- function(vals) {
      clean <- as.character(vals)
      clean[is.na(clean) | !nzchar(clean) | clean == "null"] <- NA_character_
      m_vals <- clean[m_pos]
      ok <- which(!is.na(m_vals))
      if (length(ok) == 0L) {
        return(integer(n_u))
      }
      sub_v <- m_vals[ok]
      fid_v <- m_fid[ok]
      u_v <- unique(sub_v)
      v_key <- as.double(fid_v - 1L) *
        length(u_v) +
        fastmatch::fmatch(sub_v, u_v)
      tabulate(fid_v[!duplicated(v_key)], nbins = n_u)
    }

    n_db_all <- count_distinct_col(sme_df$database_identifier[valid_sme_idx])
    n_mt_all <- count_distinct_col(sme_df$identification_method[valid_sme_idx])

    m_refs <- sme_ids_clean[m_pos]
    ok_r <- which(!is.na(m_refs))
    if (length(ok_r) > 0L) {
      r_sub <- m_refs[ok_r]
      fid_r <- m_fid[ok_r]
      if (anyDuplicated(r_sub) > 0L) {
        u_r <- unique(r_sub)
        r_key <- as.double(fid_r - 1L) *
          length(u_r) +
          fastmatch::fmatch(r_sub, u_r)
        keep_r <- !duplicated(r_key)
        r_sub <- r_sub[keep_r]
        fid_r <- fid_r[keep_r]
      }
      n_r_all <- tabulate(fid_r, nbins = n_u)
      n_m_r <- length(r_sub)
      idx1_r <- which(
        if (n_m_r > 1L) c(TRUE, fid_r[-1L] != fid_r[-n_m_r]) else TRUE
      )
      u_fid_r <- fid_r[idx1_r]
      grp_len_r <- n_r_all[u_fid_r]
      lookup_refs <- .mztab_paste_grouped_runs(
        lookup_refs = lookup_refs,
        u_fid = u_fid_r,
        idx1 = idx1_r,
        grp_len = grp_len_r,
        vals = r_sub
      )

      gt1_fids <- u_fid_r[grp_len_r > 1L]
      if (length(gt1_fids) > 0L) {
        nd <- n_db_all[gt1_fids]
        nm <- n_mt_all[gt1_fids]
        amb_gt1 <- rep.int("1", length(gt1_fids))
        amb_gt1[nd <= 1L & nm > 1L] <- "2"
        amb_gt1[nd > 1L & nm > 1L] <- "3"
        lookup_amb[gt1_fids] <- amb_gt1
      }
    }
  }

  pos_hit <- matched_positions[has_lookup]
  smf_df$SME_ID_REFS[has_lookup] <- lookup_refs[pos_hit]
  smf_df$SME_ID_REF_ambiguity_code[has_lookup] <- lookup_amb[pos_hit]

  tidytable::as_tidytable(smf_df)
}

#' Split reference list encoded with pipe separator
#' @keywords internal
.mztab_split_ref_ids <- function(x) {
  if (is.na(x) || !nzchar(x) || x == "null") {
    return(character(0))
  }
  vals <- strsplit(x, "|", fixed = TRUE)[[1L]]
  vals <- vals[nzchar(vals) & vals != "null"]
  unique(vals)
}

#' Union two pipe-separated reference lists
#' @keywords internal
.mztab_union_ref_ids <- function(a, b) {
  ids <- unique(c(.mztab_split_ref_ids(a), .mztab_split_ref_ids(b)))
  if (length(ids) == 0L) {
    "null"
  } else {
    paste(ids, collapse = "|")
  }
}

#' Remap pipe-separated references according to id map
#' @keywords internal
.mztab_remap_ref_ids <- function(x, id_map) {
  if (length(x) == 0L) {
    return(character(0))
  }

  x <- as.character(x)
  valid_mask <- !is.na(x) & nzchar(x) & x != "null"
  if (!any(valid_mask)) {
    return(rep("null", length(x)))
  }

  map_keys <- names(id_map)
  if (!is.null(map_keys) && length(id_map) > 0L) {
    keep_m <- vapply(
      id_map,
      function(v) {
        !is.null(v) && length(v) == 1L && !is.na(v) && nzchar(as.character(v))
      },
      logical(1L)
    )
    map_keys <- map_keys[keep_m]
    map_vals <- as.character(unlist(id_map[keep_m], use.names = FALSE))
  } else {
    map_keys <- character(0)
    map_vals <- character(0)
  }
  has_map <- length(map_keys) > 0L

  out <- rep("null", length(x))
  valid_idx <- which(valid_mask)
  xv <- x[valid_idx]
  has_pipe <- grepl("|", xv, fixed = TRUE)

  if (!all(has_pipe)) {
    single_idx <- valid_idx[!has_pipe]
    single_vals <- xv[!has_pipe]
    if (has_map) {
      m <- fastmatch::fmatch(single_vals, map_keys)
      hit <- !is.na(m)
      if (any(hit)) {
        single_vals[hit] <- map_vals[m[hit]]
      }
    }
    out[single_idx] <- single_vals
  }

  if (any(has_pipe)) {
    pipe_idx <- valid_idx[has_pipe]
    pipe_vals <- xv[has_pipe]
    split_ids <- strsplit(pipe_vals, "|", fixed = TRUE)
    out[pipe_idx] <- vapply(
      split_ids,
      function(ids) {
        ids <- unique(ids[nzchar(ids) & ids != "null"])
        if (length(ids) == 0L) {
          return("null")
        }
        if (has_map) {
          m <- fastmatch::fmatch(ids, map_keys)
          hit <- !is.na(m)
          if (any(hit)) {
            ids[hit] <- map_vals[m[hit]]
          }
        }
        paste(ids, collapse = "|")
      },
      character(1L)
    )
  }

  out
}

#' Find next numeric ID from an ID column
#' @keywords internal
.mztab_next_numeric_id <- function(ids) {
  nums <- .parse_integer_vector(ids)
  nums <- nums[!is.na(nums)]
  if (length(nums) == 0L) 1L else max(nums) + 1L
}
