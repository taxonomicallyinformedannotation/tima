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

  tabs <- read_mztab_tables(path, include_raw_lines = TRUE)
  lines_norm <- attr(tabs, ".raw_lines", exact = TRUE)
  attr(tabs, ".raw_lines") <- NULL
  lines_raw <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (length(lines_raw) > 0L) {
    lines_raw[[1L]] <- .strip_utf8_bom(lines_raw[[1L]])
  }
  managed <- grepl("^(MTD|SMH|SML|SFH|SMF|SEH|SME)(\\t|$)", lines_norm)

  # Preserve all non-managed non-blank lines in original order, regardless of
  # whether they occur before or after managed sections.
  passthrough_idx <- which(!managed & nzchar(lines_raw))

  list(
    metadata = tabs$metadata,
    sml = tabs$sml,
    smf = tabs$smf,
    sme = tabs$sme,
    passthrough = lines_raw[passthrough_idx]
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

  # The base file may define other measures under the numbers TIMA uses
  sme_new <- .mztab_renumber_confidence(sme_new, base$metadata)
  if (!.mztab_shares_reliability(base$metadata)) {
    sml_new$reliability <- rep.int("null", nrow(sml_new))
  }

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

  # Each declared assay and study variable has its abundance columns
  abundance_cols <- .mztab_declared_abundance_cols(base$metadata$key)
  sml_base <- .mztab_ensure_cols(
    sml_base,
    union(colnames(sml_base), abundance_cols)
  )
  smf_base <- .mztab_ensure_cols(
    smf_base,
    union(
      colnames(smf_base),
      grep("^abundance_assay\\[", abundance_cols, value = TRUE)
    )
  )

  # Drop placeholder single-assay abundance column from new tables when base
  # already carries quantitative columns (otherwise MZT-T025/missing assay).
  if (any(grepl("^abundance_assay\\[", colnames(smf_base)))) {
    smf_new <- smf_new[,
      setdiff(colnames(smf_new), "abundance_assay[1]"),
      drop = FALSE
    ]
  }
  drop_abund <- setdiff(
    c(
      "abundance_assay[1]",
      "abundance_study_variable[1]",
      "abundance_variation_study_variable[1]"
    ),
    colnames(sml_base)
  )
  kinds <- sub("\\[.*", "", colnames(sml_base))
  drop_abund <- drop_abund[sub("\\[.*", "", drop_abund) %in% kinds]
  sml_new <- sml_new[, setdiff(colnames(sml_new), drop_abund), drop = FALSE]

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
    unique(c(base$metadata$key, colnames(sme_base), colnames(sme_new))),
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
  sme_canon_cols <- c(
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
  sme_base <- .mztab_ensure_cols(sme_base, sme_canon_cols)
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
    canon_override = sme_canon_cols
  )
  sml_all_cols <- .mztab_order_merged_cols(unique(c(
    colnames(sml_base),
    colnames(sml_new)
  )))

  smf_base <- .mztab_ensure_cols(smf_base, smf_all_cols)
  smf_new <- .mztab_ensure_cols(
    smf_new,
    union(
      grep("^opt_", smf_all_cols, value = TRUE, invert = TRUE),
      names(smf_new)
    )
  )
  sme_base <- .mztab_ensure_cols(sme_base, sme_all_cols)
  sme_new <- .mztab_ensure_cols(sme_new, sme_all_cols)
  sml_base <- .mztab_ensure_cols(sml_base, sml_all_cols)
  sml_new <- .mztab_ensure_cols(sml_new, sml_all_cols)

  map_smf <- .mztab_merge_smf_rows(smf_base, smf_new)
  smf_all <- map_smf$smf
  smf_id_map <- map_smf$id_map

  map_sme <- .mztab_merge_sme_rows(sme_base, sme_new, smf_id_map)
  sme_all <- map_sme$sme

  map_sml <- .mztab_merge_sml_rows(sml_base, sml_new, smf_id_map)
  sml_all <- map_sml$sml

  list(
    sml = sml_all,
    smf = smf_all,
    sme = sme_all
  )
}

#' Abundance columns of the assays and study variables in metadata keys
#' @noRd
.mztab_declared_abundance_cols <- function(keys) {
  declared <- function(element) {
    unique(regmatches(
      keys,
      regexpr(paste0("^", element, "\\[\\d+\\]"), keys, perl = TRUE)
    ))
  }
  assays <- declared("assay")
  variables <- declared("study_variable")
  c(
    sprintf("abundance_%s", assays),
    sprintf("abundance_%s", variables),
    sprintf("abundance_variation_%s", variables)
  )
}

#' Numbers of the TIMA confidence measures in a file
#'
#' @description A measure keeps the number under which `metadata` already
#'   defines it, else its own number when free, else takes the next free one.
#'
#' @param metadata Data frame with `key` and `value` columns, or `NULL`.
#'
#' @return Integer vector: the number of the measures 1 to 4 of TIMA.
#' @noRd
.mztab_confidence_numbers <- function(metadata) {
  defaults <- .mztab_schema_catalog("")$terms$metadata_defaults
  keys <- paste0("id_confidence_measure[", 1:4, "]")
  pattern <- "^id_confidence_measure\\[([0-9]+)\\]$"
  rows <- grep(pattern, metadata$key)
  used <- as.integer(sub(pattern, "\\1", metadata$key[rows]))
  defined <- used[match(
    unlist(defaults[keys]),
    as.character(metadata$value[rows])
  )]
  out <- ifelse(is.na(defined) & !1:4 %in% used, 1:4, defined)
  missing <- which(is.na(out))
  out[missing] <- max(4L, used) + seq_along(missing)
  as.integer(out)
}

#' @noRd
.mztab_renumber_confidence <- function(sme, metadata) {
  from <- match(paste0("id_confidence_measure[", 1:4, "]"), colnames(sme))
  to <- paste0(
    "id_confidence_measure[",
    .mztab_confidence_numbers(metadata),
    "]"
  )
  colnames(sme)[from[!is.na(from)]] <- to[!is.na(from)]
  sme
}

#' Whether a file grades reliability on the scale of TIMA
#' @noRd
.mztab_shares_reliability <- function(metadata) {
  key <- "small_molecule-identification_reliability"
  declared <- metadata$value[metadata$key == key]
  own <- .mztab_schema_catalog("")$terms$metadata_defaults[[key]]
  accession <- function(x) {
    .mztab_split_param_fields(gsub("^\\[|\\]$", "", x))[2L]
  }
  length(declared) == 0L ||
    identical(trimws(accession(declared[[1L]])), trimws(accession(own)))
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

  opt_cols <- setdiff(
    grep("^opt_", colnames(tbl_df), value = TRUE),
    "opt_global_feature_id"
  )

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
#'
#' Identifies the candidate and its evidence. Scores and ranks are left out:
#' they are the result of a run, which a later run replaces.
#' @keywords internal
.mztab_sme_key <- function(tbl) {
  key <- paste(
    tbl$database_identifier,
    tbl$evidence_input_id,
    tbl$adduct_ion,
    tbl$exp_mass_to_charge,
    tbl$charge,
    tbl$theoretical_mass_to_charge,
    tbl$identification_method,
    tbl$ms_level,
    tbl$chemical_formula,
    tbl$chemical_name,
    tbl$smiles,
    tbl$inchi,
    sep = "||"
  )
  paste(key, data.table::rowidv(key), sep = "||")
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
    for (col in setdiff(intersect(names(new_df), names(base_df)), id_col)) {
      value <- new_df[[col]][dup_idx]
      set <- !is.na(value) & value != "null"
      base_df[[col]][match_idx[dup_idx][set]] <- value[set]
    }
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
  agree <- function(col, idx, tolerance) {
    delta <- abs(
      .parse_numeric_vector(new_df[[col]]) -
        .parse_numeric_vector(base_df[[col]])[idx]
    )
    is.na(delta) | delta < tolerance
  }
  match_idx <- rep.int(NA_integer_, nrow(new_df))
  if (nrow(base_df) > 0L) {
    # An identifier alone proves nothing: other features can bear the same
    if ("feature_id" %in% colnames(new_df)) {
      match_idx <- match(
        as.character(new_df$feature_id),
        .mztab_smf_feature_ids(base_df)
      )
      same <- agree("exp_mass_to_charge", match_idx, 0.05) &
        agree("retention_time_in_seconds", match_idx, 6)
      match_idx[!same] <- NA_integer_
    }
    left <- is.na(match_idx)
    match_idx[left] <- match(
      .mztab_smf_key(new_df)[left],
      .mztab_smf_key(base_df)
    )
  }

  id_map <- stats::setNames(character(0), character(0))
  next_id <- .mztab_next_numeric_id(base_df$SMF_ID)

  dup_idx <- which(!is.na(match_idx))
  new_row_indices <- which(is.na(match_idx))

  if (length(dup_idx) > 0L) {
    old_ids <- as.character(new_df$SMF_ID[dup_idx])
    mapped_ids <- as.character(base_df$SMF_ID[match_idx[dup_idx]])
    id_map <- stats::setNames(as.list(mapped_ids), old_ids)

    # The TIMA columns of a matched feature are those of the new results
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
    base_df[b_rows, opt_cols] <- new_df[dup_idx, opt_cols]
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
.mztab_merge_sml_rows <- function(sml_base, sml_new, smf_id_map) {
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
    identity_cols <- c(
      "database_identifier",
      "chemical_formula",
      "smiles",
      "inchi",
      "chemical_name"
    )
    base_unann <- rowSums(
      as.data.frame(lapply(sml_df[identity_cols], .mztab_norm_scalar)) != "null"
    ) ==
      0L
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

  # 2. Match remaining new rows against already-annotated base rows via compound
  # key. Of several rows of one compound, that of the same features is meant.
  rem_idx <- which(!enriched_new)
  if (length(rem_idx) > 0L) {
    rem_df <- new_df[rem_idx, , drop = FALSE]
    base_keys <- if (nrow(sml_df) > 0L) .mztab_sml_key(sml_df) else character(0)
    new_keys <- .mztab_sml_key(rem_df)
    match_idx <- fastmatch::fmatch(new_keys, base_keys)
    repeated <- unique(base_keys[duplicated(base_keys)])
    rep_pos <- which(!is.na(fastmatch::fmatch(new_keys, repeated)))
    if (length(rep_pos) > 0L) {
      rows_by_key <- split(seq_along(base_keys), base_keys)
      for (i in rep_pos) {
        rows <- rows_by_key[[new_keys[[i]]]]
        refs <- .mztab_split_ref_ids(rem_df$SMF_ID_REFS[[i]])
        shares <- vapply(
          sml_df$SMF_ID_REFS[rows],
          function(x) any(.mztab_split_ref_ids(x) %in% refs),
          logical(1L)
        )
        match_idx[[i]] <- c(rows[shares], match_idx[[i]])[[1L]]
      }
    }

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
      sml_df <- .mztab_update_sml_confidence(
        sml_df,
        rem_df[dup_idx, ],
        base_idx
      )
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

#' Update the best confidence of base SML rows found again
#'
#' @description The new value replaces that of the same measure when the new
#'   rows cover all the features of the base row. Otherwise the best is kept.
#' @noRd
.mztab_update_sml_confidence <- function(sml_base, sml_dup, base_idx) {
  measure <- "best_id_confidence_measure"
  value <- "best_id_confidence_value"
  idx_by_base <- split(seq_along(base_idx), base_idx)
  for (key_i in names(idx_by_base)) {
    i <- as.integer(key_i)
    dup <- sml_dup[idx_by_base[[key_i]], , drop = FALSE]
    score <- .parse_numeric_vector(dup[[value]])
    comparable <- !is.na(score) & dup[[measure]] == sml_base[[measure]][[i]]
    if (!any(comparable)) {
      next
    }
    best <- which(comparable)[which.max(score[comparable])]
    refs <- unlist(lapply(dup$SMF_ID_REFS, .mztab_split_ref_ids))
    covered <- all(
      .mztab_split_ref_ids(sml_base$SMF_ID_REFS[[i]]) %in% refs
    )
    current <- .parse_numeric_vector(sml_base[[value]][[i]])
    if (covered || is.na(current) || score[[best]] > current) {
      cols <- c(value, if (dup$reliability[[best]] != "null") "reliability")
      sml_base[i, cols] <- dup[best, cols]
    }
  }
  sml_base
}

#' Link SMF rows to the SME rows that no feature references yet
#'
#' @description Evidence is linked by feature identifier, or by
#'   `evidence_input_id` without one. References already present are kept. The
#'   ambiguity code is that of the mzTab-M specification: 1 for several
#'   molecules, 2 for several evidence streams of one molecule, 3 for both.
#' @keywords internal
.mztab_refresh_smf_sme_refs <- function(smf, sme) {
  if (nrow(smf) == 0L) {
    return(smf)
  }
  extra <- setdiff("feature_id", names(smf))
  smf_df <- .mztab_ensure_cols(
    smf,
    c("SMF_ID", "SME_ID_REFS", "SME_ID_REF_ambiguity_code", "feature_id")
  )
  sme_df <- .mztab_ensure_cols(
    sme,
    c(
      "SME_ID",
      "evidence_input_id",
      "feature_id",
      "database_identifier",
      "chemical_formula",
      "smiles",
      "inchi",
      "chemical_name",
      "identification_method"
    )
  )
  position <- function(x, table) {
    out <- fastmatch::fmatch(x, table)
    out[x == "null"] <- NA_integer_
    out
  }

  refs <- strsplit(smf_df$SME_ID_REFS, "|", fixed = TRUE)
  kept <- data.table::data.table(
    smf = rep.int(seq_along(refs), lengths(refs)),
    SME_ID = as.character(unlist(refs))
  )
  kept <- kept[kept$SME_ID != "null", ]

  target <- position(sme_df$feature_id, smf_df$feature_id)
  by_input <- is.na(target) & sme_df$feature_id == "null"
  target[by_input] <- position(
    sme_df$evidence_input_id[by_input],
    smf_df$SMF_ID
  )
  new <- which(
    !is.na(target) &
      sme_df$SME_ID != "null" &
      !sme_df$SME_ID %in% kept$SME_ID
  )
  if (length(new) == 0L) {
    return(smf_df[, setdiff(names(smf_df), extra), with = FALSE])
  }

  links <- unique(rbind(
    kept,
    data.table::data.table(smf = target[new], SME_ID = sme_df$SME_ID[new])
  ))
  links <- links[links$smf %in% target[new], ]
  data.table::setorderv(links, "smf")

  sme_row <- fastmatch::fmatch(links$SME_ID, sme_df$SME_ID)
  # The first descriptor given tells two molecules apart. Without any, the
  # molecule is unknown and never the same as another one.
  molecule <- paste0("SME ", links$SME_ID)
  for (col in c("chemical_name", "chemical_formula", "smiles", "inchi")) {
    given <- sme_df[[col]][sme_row]
    known <- !is.na(given) & given != "null"
    molecule[known] <- given[known]
  }
  given <- sme_df$database_identifier[sme_row]
  known <- !is.na(given) & given != "null"
  molecule[known] <- given[known]
  method <- sme_df$identification_method[sme_row]
  method[is.na(method)] <- "null"

  group <- factor(links$smf, levels = unique(links$smf))
  row <- as.integer(levels(group))
  n_distinct <- function(x) {
    tabulate(
      group[!duplicated(data.table::data.table(group, x))],
      nlevels(group)
    )
  }
  many_molecules <- n_distinct(molecule) > 1L
  many_methods <- n_distinct(method) > 1L
  code <- rep.int("1", length(row))
  code[many_methods] <- "2"
  code[many_methods & many_molecules] <- "3"
  code[tabulate(group, nlevels(group)) == 1L] <- "null"

  l_smf <- links$smf
  n_l <- length(l_smf)
  idx1 <- which(c(TRUE, l_smf[-1L] != l_smf[-n_l]))
  grp_len <- tabulate(group, nlevels(group))
  smf_df$SME_ID_REFS[row] <- .collapse_pipe_by_group(
    as.character(links$SME_ID),
    idx1 = idx1,
    grp_len = grp_len
  )
  smf_df$SME_ID_REF_ambiguity_code[row] <- code
  smf_df[, setdiff(names(smf_df), extra), with = FALSE]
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
