# Internal helpers

#' Expand summarized (pipe-separated) results to one row per candidate
#' @include coerce_utils.R
#' @include write_mztab_format_utils.R
#' @keywords internal
.mztab_expand_summarized <- function(results) {
  # Heuristic: if any candidate/rank/score column contains "|" (excluding
  # multi-DOI/taxonomy/tag metadata columns whose pipes are free-text lists),
  # the table was written with summarize = TRUE. Expand to long form.
  cand_cols_all <- grep(
    "^candidate|^rank|^score",
    colnames(results),
    perl = TRUE,
    value = TRUE
  )
  multi_cols <- cand_cols_all[
    !grepl(
      "(_reference$|_occurrence_|_tax_|_tag$|_note$)",
      cand_cols_all,
      perl = TRUE
    )
  ]
  if (length(multi_cols) == 0L || nrow(results) == 0L) {
    return(results)
  }

  # Short-circuit check: skip numeric/integer/logical columns
  has_multivalue <- any(vapply(
    multi_cols,
    function(col) {
      v <- results[[col]]
      if (is.numeric(v) || is.logical(v)) {
        return(FALSE)
      }
      if (is.factor(v)) {
        return(any(grepl("|", levels(v), fixed = TRUE)))
      }
      v_chr <- if (is.character(v)) v else as.character(v)
      any(grepl("|", v_chr, fixed = TRUE), na.rm = TRUE)
    },
    logical(1L)
  ))
  if (!has_multivalue) {
    return(results)
  }

  # Work in plain data.frame for predictable behavior
  results <- as.data.frame(
    results,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  id_cols <- setdiff(colnames(results), multi_cols)
  n_rows <- nrow(results)

  split_res <- lapply(
    multi_cols,
    function(col) {
      v <- results[[col]]
      values <- if (is.character(v)) v else as.character(v)
      bad_v <- is.na(values) | !nzchar(values)
      if (any(bad_v)) {
        values[bad_v] <- NA_character_
      }
      has_pipe <- !bad_v & grepl("|", values, fixed = TRUE)
      if (!any(has_pipe)) {
        list(vals = values, lens = rep.int(1L, n_rows))
      } else {
        parts <- as.list(values)
        p_idx <- which(has_pipe)
        sp_p <- strsplit(values[p_idx], "|", fixed = TRUE)
        parts[p_idx] <- sp_p
        lens <- rep.int(1L, n_rows)
        lens[p_idx] <- lengths(sp_p)
        list(vals = parts, lens = lens)
      }
    }
  )
  split_values <- lapply(split_res, `[[`, "vals")
  lengths_list <- lapply(split_res, `[[`, "lens")

  # Compute number of output rows per input row (elementwise max across cols)
  n_vals_per_row <- do.call(pmax, c(lengths_list, list(1L)))

  row_idx <- rep.int(seq_len(n_rows), n_vals_per_row)
  first_in_row <- if (length(row_idx) > 1L) {
    c(TRUE, row_idx[-1L] != row_idx[-length(row_idx)])
  } else {
    rep.int(TRUE, length(row_idx))
  }

  # Expand id (non-multi) columns by simple indexing
  out_id <- lapply(results[id_cols], `[`, row_idx)

  # Expand multi-value columns directly (only adjusting rows with mismatched length)
  out_multi <- Map(
    function(parts, col_lens) {
      if (is.character(parts)) {
        expanded <- parts[row_idx]
        if (!all(first_in_row)) {
          expanded[!first_in_row] <- NA_character_
        }
        expanded
      } else {
        mismatch <- which(col_lens != n_vals_per_row)
        if (length(mismatch) > 0L) {
          parts[mismatch] <- Map(
            function(v, n_v) v[seq_len(n_v)],
            parts[mismatch],
            n_vals_per_row[mismatch]
          )
        }
        unlist(parts, use.names = FALSE)
      }
    },
    split_values,
    lengths_list
  )
  names(out_multi) <- multi_cols
  out <- c(out_id, out_multi)

  out_df <- as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE)
  original_colnames <- colnames(results)
  out_df[, original_colnames, drop = FALSE]
}

#' Build SMF (Small Molecule Feature) table – one row per feature_id
#' @keywords internal
.mztab_build_smf <- function(results) {
  results <- as.data.frame(
    results,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  feature_id_vals <- as.character(results$feature_id)
  valid_feature <- !is.na(feature_id_vals) &
    nzchar(feature_id_vals) &
    feature_id_vals != "null"
  feature_ids <- unique(feature_id_vals[valid_feature])

  if (length(feature_ids) == 0L) {
    return(data.frame(
      SMF_ID = character(0),
      SME_ID_REFS = character(0),
      SME_ID_REF_ambiguity_code = character(0),
      adduct_ion = character(0),
      isotopomer = character(0),
      exp_mass_to_charge = character(0),
      charge = character(0),
      retention_time_in_seconds = character(0),
      retention_time_in_seconds_start = character(0),
      retention_time_in_seconds_end = character(0),
      "abundance_assay[1]" = character(0),
      feature_id = character(0),
      stringsAsFactors = FALSE,
      check.names = FALSE
    ))
  }

  first_idx <- match(feature_ids, feature_id_vals)
  first_rows <- results[first_idx, , drop = FALSE]

  canonical_feat_cols <- c("feature_id", "feature_mz", "feature_rt")
  feature_level_passthrough <- intersect(
    c("component_id", "candidates_evaluated", "candidates_best"),
    colnames(results)
  )
  extra_feat_cols <- setdiff(
    c(
      grep("^feature_", colnames(results), value = TRUE),
      feature_level_passthrough
    ),
    canonical_feat_cols
  )

  exp_mz <- if ("feature_mz" %in% colnames(first_rows)) {
    .mztab_format_decimal(first_rows$feature_mz)
  } else {
    rep("null", length(feature_ids))
  }
  rt_sec <- if ("feature_rt" %in% colnames(first_rows)) {
    .mztab_format_decimal(.parse_numeric_vector(first_rows$feature_rt) * 60)
  } else {
    rep("null", length(feature_ids))
  }

  smf_canonical <- data.frame(
    SMF_ID = as.character(seq_along(feature_ids)),
    SME_ID_REFS = rep("null", length(feature_ids)),
    SME_ID_REF_ambiguity_code = rep("null", length(feature_ids)),
    adduct_ion = rep("null", length(feature_ids)),
    isotopomer = rep("null", length(feature_ids)),
    exp_mass_to_charge = exp_mz,
    charge = rep("null", length(feature_ids)),
    retention_time_in_seconds = rt_sec,
    retention_time_in_seconds_start = rep("null", length(feature_ids)),
    retention_time_in_seconds_end = rep("null", length(feature_ids)),
    "abundance_assay[1]" = rep("null", length(feature_ids)),
    feature_id = feature_ids,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  if (length(extra_feat_cols) > 0L) {
    base_names <- vapply(
      extra_feat_cols,
      .mztab_opt_colname,
      character(1L),
      USE.NAMES = FALSE
    )
    all_names <- c(colnames(smf_canonical), base_names)
    occ <- stats::ave(seq_along(all_names), all_names, FUN = seq_along)
    out_names <- ifelse(
      occ > 1L,
      paste0(all_names, "_", occ),
      all_names
    )[(ncol(smf_canonical) + 1L):length(all_names)]
    smf_canonical[out_names] <- lapply(
      first_rows[extra_feat_cols],
      function(col_v) {
        val <- as.character(col_v)
        val[
          is.na(val) |
            !nzchar(val) |
            val == "NA" |
            val == "null" |
            val == "NULL"
        ] <- "null"
        val
      }
    )
  }

  smf_canonical
}

#' Empty SME schema (column names + types) with zero rows
#' @keywords internal
.mztab_empty_sme <- function() {
  tidytable::tidytable(
    SME_ID = character(0),
    evidence_input_id = character(0),
    database_identifier = character(0),
    chemical_formula = character(0),
    smiles = character(0),
    inchi = character(0),
    chemical_name = character(0),
    uri = character(0),
    derivatized_form = character(0),
    adduct_ion = character(0),
    exp_mass_to_charge = character(0),
    charge = character(0),
    theoretical_mass_to_charge = character(0),
    spectra_ref = character(0),
    identification_method = character(0),
    ms_level = character(0),
    "id_confidence_measure[1]" = character(0),
    "id_confidence_measure[2]" = character(0),
    "id_confidence_measure[3]" = character(0),
    "id_confidence_measure[4]" = character(0),
    rank = character(0),
    feature_id = character(0)
  )
}

#' Normalize a column to mzTab scalars, or all "null" when it is absent
#'
#' @description A NULL or zero-length `x` (a missing column) yields `n`
#'   "null" strings; otherwise `x` goes through `.mztab_norm_scalar()`.
#' @noRd
.mztab_safe_scalar <- function(x, n) {
  if (is.null(x) || length(x) == 0L) {
    return(rep.int("null", n))
  }
  .mztab_norm_scalar(x)
}

#' Keep only the SME source rows that carry an annotation signal
#'
#' @description A row is annotated when any `candidate_*` column or a rank,
#'   score or note column holds a non-empty value. Returns NULL when no row is
#'   annotated.
#' @noRd
.mztab_sme_annotated_rows <- function(ann) {
  ann_signal_cols <- unique(c(
    grep("^candidate_", colnames(ann), value = TRUE),
    intersect(
      c(
        "rank_initial",
        "rank_final",
        "score_initial",
        "score_biological",
        "score_chemical",
        "score_final",
        "annotation_note"
      ),
      colnames(ann)
    )
  ))

  empty_tokens <- c(NA_character_, "", "NA", "null", "NULL")
  has_annotation <- Reduce(
    `|`,
    lapply(
      ann_signal_cols,
      function(col) {
        x_sub <- ann[[col]]
        if (is.numeric(x_sub) || is.logical(x_sub)) {
          !is.na(x_sub)
        } else {
          is.na(fastmatch::fmatch(as.character(x_sub), empty_tokens))
        }
      }
    ),
    init = logical(nrow(ann))
  )

  if (!any(has_annotation)) {
    return(NULL)
  }

  if (!all(has_annotation)) {
    ann <- ann[has_annotation, , drop = FALSE]
  }
  ann
}

#' Theoretical m/z per SME row from exact mass and adduct
#'
#' @description Rows with a positive exact mass and a non-null adduct get the
#'   m/z computed once per unique (mass, adduct) pair; all others stay "null".
#' @noRd
.mztab_sme_theoretical_mz <- function(exact_mass_raw, adduct_raw) {
  theo_mz <- rep.int("null", length(adduct_raw))
  valid_idx <- which(
    !is.na(exact_mass_raw) &
      exact_mass_raw > 0 &
      adduct_raw != "null" &
      nzchar(adduct_raw)
  )
  if (length(valid_idx) > 0L) {
    em_v <- exact_mass_raw[valid_idx]
    ad_v <- adduct_raw[valid_idx]
    u_em <- unique(em_v)
    u_ad <- unique(ad_v)
    em_id <- fastmatch::fmatch(em_v, u_em)
    ad_id <- fastmatch::fmatch(ad_v, u_ad)
    n_u_ad <- length(u_ad)
    pair_key <- as.double(em_id - 1L) * n_u_ad + ad_id
    first_p <- which(!duplicated(pair_key))
    u_keys <- pair_key[first_p]
    u_theo <- calculate_mz_from_mass_batch(
      neutral_masses = em_v[first_p],
      adducts = ad_v[first_p]
    )
    u_theo[!is.finite(u_theo)] <- NA_real_
    u_theo_chr <- .mztab_format_decimal(u_theo, digits = 6L)
    theo_mz[valid_idx] <- u_theo_chr[fastmatch::fmatch(pair_key, u_keys)]
  }
  theo_mz
}

#' MS level CV parameter per SME row from its candidate library
#' @noRd
.mztab_sme_ms_level <- function(lib_col) {
  # MS1-level evidence only comes from TIMA's mass-based annotation source
  # (candidate_library == "TIMA MS1"); external spectral libraries are MS2.
  # Match the canonical label case-insensitively rather than a loose "ms1"
  # substring, which would misclassify e.g. a library named "MS1QuantDB".
  u_lib <- unique(lib_col)
  u_ms_level <- ifelse(
    grepl("tima ms1", u_lib, ignore.case = TRUE),
    "[MS, MS:1000511, ms level, 1]",
    "[MS, MS:1000511, ms level, 2]"
  )
  u_ms_level[fastmatch::fmatch(lib_col, u_lib)]
}

#' Database identifier and URI per SME row
#'
#' @description Resolves InChIKeys through `xrefs_index` when one is given
#'   (filling "null" URIs from it); otherwise prefixes the InChIKeys with
#'   "IK:". Returns `list(database_identifier, uri)`.
#' @noRd
.mztab_sme_identifiers <- function(inchikey_col, uri_col, xrefs_index) {
  if (!is.null(xrefs_index) && length(xrefs_index) > 0L) {
    xref_resolved <- .mztab_resolve_xref_fields(
      inchikeys = inchikey_col,
      xrefs_index = xrefs_index,
      fallback = inchikey_col
    )
    uri_from_xrefs <- xref_resolved$uri
    database_identifier_col <- .mztab_prefix_db_id(
      xref_resolved$database_identifier,
      default_prefix = "IK"
    )
    uri_col <- ifelse(
      uri_col == "null" | is.na(uri_col),
      uri_from_xrefs,
      uri_col
    )
  } else {
    database_identifier_col <- .mztab_prefix_db_id(
      inchikey_col,
      default_prefix = "IK"
    )
  }
  list(database_identifier = database_identifier_col, uri = uri_col)
}

#' SMF_ID of each SME row's feature, "null" when the feature has no SMF row
#' @noRd
.mztab_sme_evidence_input_id <- function(feature_ids, smf_table) {
  smf_fids <- as.character(smf_table$feature_id)
  smf_ids <- as.character(smf_table$SMF_ID)
  m_smf <- fastmatch::fmatch(feature_ids, smf_fids)
  evidence_input_id <- smf_ids[m_smf]
  evidence_input_id[is.na(evidence_input_id)] <- "null"
  evidence_input_id
}

#' Append the unconsumed source columns to the SME table as opt_ columns
#'
#' @description Source columns not mapped to an SME column (and not
#'   feature-level) are appended under unique `opt_*` names. The InChIKey
#'   column counts as consumed only when no `xrefs_index` was used.
#' @noRd
.mztab_sme_append_extra_cols <- function(sme, ann, xrefs_index) {
  consumed_cols <- c(
    "feature_id",
    "candidate_structure_molecular_formula",
    "candidate_structure_smiles_no_stereo",
    "candidate_structure_inchi",
    "candidate_structure_name",
    "candidate_structure_uri",
    "candidate_adduct",
    "feature_mz",
    "candidate_structure_exact_mass",
    "candidate_spectrum_id",
    "candidate_library",
    "rank_final",
    "score_final",
    "score_biological",
    "score_chemical",
    "candidate_score_similarity",
    grep("^feature_", colnames(ann), value = TRUE),
    intersect(
      c("component_id", "candidates_evaluated", "candidates_best"),
      colnames(ann)
    )
  )
  if (is.null(xrefs_index) || length(xrefs_index) == 0L) {
    consumed_cols <- c(
      consumed_cols,
      "candidate_structure_inchikey_connectivity_layer"
    )
  }
  extra_cols <- setdiff(colnames(ann), consumed_cols)
  if (length(extra_cols) > 0L) {
    base_names <- vapply(
      extra_cols,
      .mztab_opt_colname,
      character(1L),
      USE.NAMES = FALSE
    )
    final_names <- make.unique(c(colnames(sme), base_names), sep = "_")[
      (length(colnames(sme)) + 1L):(length(colnames(sme)) + length(base_names))
    ]
    sme[final_names] <- lapply(
      ann[extra_cols],
      .mztab_safe_scalar,
      n = nrow(ann)
    )
  }
  sme
}

#' Build SME (Small Molecule Evidence) table – one row per evidence
#' @keywords internal
.mztab_build_sme <- function(
  results,
  smf_table,
  xrefs_index = NULL,
  ms_run_id_format = NULL
) {
  ann <- as.data.frame(results, stringsAsFactors = FALSE, check.names = FALSE)
  n_rows <- nrow(ann)
  if (n_rows == 0L) {
    return(.mztab_empty_sme())
  }

  ann <- .mztab_sme_annotated_rows(ann)
  if (is.null(ann)) {
    return(.mztab_empty_sme())
  }
  n_ann_rows <- nrow(ann)
  col <- function(name) .mztab_safe_scalar(ann[[name]], n = n_ann_rows)

  exact_mass_raw <- .parse_numeric_vector(col("candidate_structure_exact_mass"))
  adduct_raw <- col("candidate_adduct")
  theo_mz <- .mztab_sme_theoretical_mz(exact_mass_raw, adduct_raw)

  lib_col <- col("candidate_library")
  adduct_norm <- .mztab_normalize_adduct(adduct_raw)
  charge_from_adduct <- .mztab_charge_from_adduct(adduct_norm)
  ms_level_val <- .mztab_sme_ms_level(lib_col)

  feature_ids <- col("feature_id")
  raw_spectra_ref <- col("candidate_spectrum_id")
  spectra_ref_formatted <- .mztab_format_spectra_ref(
    raw_spectra_ref = raw_spectra_ref,
    feature_ids = feature_ids,
    ms_run_id_format = ms_run_id_format
  )

  ids <- .mztab_sme_identifiers(
    inchikey_col = col("candidate_structure_inchikey_connectivity_layer"),
    uri_col = col("candidate_structure_uri"),
    xrefs_index = xrefs_index
  )

  evidence_input_id <- .mztab_sme_evidence_input_id(feature_ids, smf_table)

  rank_parsed <- .parse_integer_vector(col("rank_final"))
  rank_parsed[is.na(rank_parsed) | rank_parsed < 1L] <- 1L
  rank_col <- as.character(rank_parsed)

  sme <- list(
    SME_ID = seq_len(n_ann_rows),
    evidence_input_id = evidence_input_id,
    database_identifier = ids$database_identifier,
    chemical_formula = .mztab_sanitize_formula(
      col("candidate_structure_molecular_formula")
    ),
    smiles = col("candidate_structure_smiles_no_stereo"),
    inchi = col("candidate_structure_inchi"),
    chemical_name = col("candidate_structure_name"),
    uri = ids$uri,
    derivatized_form = rep.int("null", n_ann_rows),
    adduct_ion = adduct_norm,
    exp_mass_to_charge = .mztab_format_decimal(col("feature_mz")),
    charge = charge_from_adduct,
    theoretical_mass_to_charge = theo_mz,
    spectra_ref = spectra_ref_formatted,
    identification_method = .mztab_library_to_identification_method(lib_col),
    ms_level = ms_level_val,
    "id_confidence_measure[1]" = .mztab_format_decimal(col("score_final")),
    "id_confidence_measure[2]" = .mztab_format_decimal(col("score_biological")),
    "id_confidence_measure[3]" = .mztab_format_decimal(col("score_chemical")),
    "id_confidence_measure[4]" = .mztab_format_decimal(
      col("candidate_score_similarity")
    ),
    rank = rank_col,
    feature_id = feature_ids
  )
  sme <- as.data.frame(sme, stringsAsFactors = FALSE, check.names = FALSE)

  if (all(sme[["id_confidence_measure[4]"]] == "null", na.rm = TRUE)) {
    sme[["id_confidence_measure[4]"]] <- NULL
  }

  sme <- .mztab_sme_append_extra_cols(sme, ann, xrefs_index)

  tidytable::as_tidytable(sme)
}

#' SML table of `n_sk` all-"null" rows referencing the given SMF_IDs
#'
#' @description Used both for the skeleton returned when there is no SME
#'   evidence (one row per SMF row) and, with zero rows, for the empty SML
#'   schema.
#' @noRd
.mztab_sml_skeleton <- function(n_sk, smf_id_refs) {
  tidytable::tidytable(
    SML_ID = as.character(seq_len(n_sk)),
    SMF_ID_REFS = smf_id_refs,
    database_identifier = rep.int("null", n_sk),
    chemical_formula = rep.int("null", n_sk),
    smiles = rep.int("null", n_sk),
    inchi = rep.int("null", n_sk),
    chemical_name = rep.int("null", n_sk),
    uri = rep.int("null", n_sk),
    theoretical_neutral_mass = rep.int("null", n_sk),
    adduct_ions = rep.int("null", n_sk),
    reliability = rep.int("null", n_sk),
    best_id_confidence_measure = rep.int("null", n_sk),
    best_id_confidence_value = rep.int("null", n_sk),
    "abundance_assay[1]" = rep.int("null", n_sk),
    "abundance_study_variable[1]" = rep.int("null", n_sk),
    "abundance_variation_study_variable[1]" = rep.int("null", n_sk)
  )
}

#' Normalized identifier, adduct, method and score vectors of the SME rows
#' @noRd
.mztab_sml_sme_columns <- function(sme_src) {
  list(
    db = .mztab_norm_scalar(sme_src$database_identifier),
    cf = .mztab_norm_scalar(sme_src$chemical_formula),
    sm = .mztab_norm_scalar(sme_src$smiles),
    inchi = .mztab_norm_scalar(sme_src$inchi),
    cn = .mztab_norm_scalar(sme_src$chemical_name),
    ur = .mztab_norm_scalar(sme_src$uri),
    ad = .mztab_normalize_adduct(sme_src$adduct_ion),
    method = .mztab_norm_scalar(sme_src$identification_method),
    score_raw = .parse_numeric_vector(sme_src[["id_confidence_measure[1]"]])
  )
}

#' Neutral exact mass per SME row, looked up in the annotation results
#'
#' @description Matches each SME row to a result row by feature and InChIKey,
#'   then by feature, name and formula; rows still unmatched take their
#'   feature's best-scored mass (`theoretical_neutral_mass[fid_idx]`). Without
#'   exact masses in the results, every row takes its feature's mass.
#' @noRd
.mztab_sml_sme_neutral_mass <- function(
  results_src,
  sme_fids_chr,
  cols,
  fid_idx,
  theoretical_neutral_mass
) {
  if (
    !("candidate_structure_exact_mass" %in%
      colnames(results_src) &&
      "feature_id" %in% colnames(results_src))
  ) {
    return(theoretical_neutral_mass[fid_idx])
  }
  sme_em_vec <- rep.int("null", length(sme_fids_chr))
  res_em_fmt <- .mztab_format_decimal(
    results_src$candidate_structure_exact_mass
  )
  res_ik <- if (
    "candidate_structure_inchikey_connectivity_layer" %in%
      colnames(results_src)
  ) {
    .mztab_norm_scalar(
      results_src$candidate_structure_inchikey_connectivity_layer
    )
  } else {
    rep.int("null", nrow(results_src))
  }
  key_res <- paste(
    as.character(results_src$feature_id),
    sub("^IK:", "", res_ik),
    sep = "\r"
  )
  key_sme <- paste(sme_fids_chr, sub("^IK:", "", cols$db), sep = "\r")
  m_em <- fastmatch::fmatch(key_sme, key_res)
  hit_em <- which(!is.na(m_em) & res_em_fmt[m_em] != "null")
  if (length(hit_em) > 0L) {
    sme_em_vec[hit_em] <- res_em_fmt[m_em[hit_em]]
  }
  miss_em <- which(sme_em_vec == "null")
  if (
    length(miss_em) > 0L &&
      all(
        c(
          "candidate_structure_name",
          "candidate_structure_molecular_formula"
        ) %in%
          colnames(results_src)
      )
  ) {
    key_res2 <- paste(
      as.character(results_src$feature_id),
      .mztab_norm_scalar(results_src$candidate_structure_name),
      .mztab_norm_scalar(results_src$candidate_structure_molecular_formula),
      sep = "\r"
    )
    key_sme2 <- paste(
      sme_fids_chr[miss_em],
      cols$cn[miss_em],
      cols$cf[miss_em],
      sep = "\r"
    )
    m_em2 <- fastmatch::fmatch(key_sme2, key_res2)
    ok2 <- which(!is.na(m_em2) & res_em_fmt[m_em2] != "null")
    if (length(ok2) > 0L) {
      sme_em_vec[miss_em[ok2]] <- res_em_fmt[m_em2[ok2]]
    }
  }
  miss_em <- which(sme_em_vec == "null")
  if (
    length(miss_em) > 0L &&
      any(theoretical_neutral_mass[fid_idx[miss_em]] != "null")
  ) {
    sme_em_vec[miss_em] <- theoretical_neutral_mass[fid_idx[miss_em]]
  }
  sme_em_vec
}

#' SML table when every feature has exactly one SME row
#' @noRd
.mztab_sml_single_rows <- function(
  fid_idx,
  n_fids,
  smf_id_refs,
  sme_em_vec,
  cols,
  best_icm_param
) {
  ord <- match(seq_len(n_fids), fid_idx)
  sr <- .mztab_sml_score_and_reliability(
    score_raw = cols$score_raw[ord],
    methods = cols$method[ord],
    identifiers = cols$db[ord]
  )
  icm_col <- ifelse(sr$score_val == "null", "null", best_icm_param)
  data.frame(
    SML_ID = as.character(seq_len(n_fids)),
    SMF_ID_REFS = smf_id_refs,
    database_identifier = cols$db[ord],
    chemical_formula = cols$cf[ord],
    smiles = cols$sm[ord],
    inchi = cols$inchi[ord],
    chemical_name = cols$cn[ord],
    uri = cols$ur[ord],
    theoretical_neutral_mass = sme_em_vec[ord],
    adduct_ions = cols$ad[ord],
    reliability = sr$reliability,
    best_id_confidence_measure = icm_col,
    best_id_confidence_value = sr$score_val,
    "abundance_assay[1]" = rep.int("null", n_fids),
    "abundance_study_variable[1]" = rep.int("null", n_fids),
    "abundance_variation_study_variable[1]" = rep.int("null", n_fids),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

#' Build SML (Small Molecule Summary) table.
#'
#' SML rows are emitted per feature and retain multi-candidate ambiguity using
#' pipe-aligned values across identifier columns.
#' @keywords internal
.mztab_build_sml <- function(
  results,
  smf_table,
  sme_table,
  xrefs_index = NULL
) {
  if (nrow(sme_table) == 0L) {
    return(.mztab_sml_skeleton(
      n_sk = nrow(smf_table),
      smf_id_refs = as.character(smf_table$SMF_ID)
    ))
  }

  results_src <- as.data.frame(
    results,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  sme_src <- as.data.frame(
    sme_table,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  sme_fids_chr <- as.character(sme_src$feature_id)
  valid_sme_mask <- !is.na(sme_fids_chr) &
    nzchar(sme_fids_chr) &
    sme_fids_chr != "null"
  feature_ids <- unique(sme_fids_chr[valid_sme_mask])
  n_fids <- length(feature_ids)

  if (n_fids == 0L) {
    return(.mztab_sml_skeleton(n_sk = 0L, smf_id_refs = character(0)))
  }

  theoretical_neutral_mass <- .mztab_compute_theoretical_neutral_mass(
    results_src = results_src,
    feature_ids = feature_ids
  )

  smf_match <- fastmatch::fmatch(
    feature_ids,
    as.character(smf_table$feature_id)
  )
  smf_id_refs <- as.character(smf_table$SMF_ID)[smf_match]
  smf_id_refs[is.na(smf_id_refs) | !nzchar(smf_id_refs)] <- "null"

  if (!all(valid_sme_mask)) {
    sme_src <- sme_src[valid_sme_mask, , drop = FALSE]
    sme_fids_chr <- sme_fids_chr[valid_sme_mask]
  }
  fid_idx <- fastmatch::fmatch(sme_fids_chr, feature_ids)
  counts <- tabulate(fid_idx, nbins = n_fids)

  cols <- .mztab_sml_sme_columns(sme_src)

  # Build per-SME neutral mass vector aligned with sme_src rows for pipe collapsing.
  sme_em_vec <- .mztab_sml_sme_neutral_mass(
    results_src = results_src,
    sme_fids_chr = sme_fids_chr,
    cols = cols,
    fid_idx = fid_idx,
    theoretical_neutral_mass = theoretical_neutral_mass
  )

  best_icm_param <- "[, , TIMA combined annotation score, ]"

  if (all(counts == 1L)) {
    return(.mztab_sml_single_rows(
      fid_idx = fid_idx,
      n_fids = n_fids,
      smf_id_refs = smf_id_refs,
      sme_em_vec = sme_em_vec,
      cols = cols,
      best_icm_param = best_icm_param
    ))
  }

  .mztab_sml_collapse_multi(
    sme_src = sme_src,
    fid_idx = fid_idx,
    counts = counts,
    n_fids = n_fids,
    smf_id_refs = smf_id_refs,
    sme_em_vec = sme_em_vec,
    db_vec = cols$db,
    cf_vec = cols$cf,
    sm_vec = cols$sm,
    in_vec = cols$inchi,
    cn_vec = cols$cn,
    ur_vec = cols$ur,
    ad_vec = cols$ad,
    method_vec = cols$method,
    score_raw = cols$score_raw,
    best_icm_param = best_icm_param
  )
}

#' @noRd
.mztab_compute_theoretical_neutral_mass <- function(results_src, feature_ids) {
  n_fids <- length(feature_ids)
  theoretical_neutral_mass <- rep.int("null", n_fids)
  if (
    nrow(results_src) == 0L ||
      !"feature_id" %in% colnames(results_src) ||
      !"candidate_structure_exact_mass" %in% colnames(results_src)
  ) {
    return(theoretical_neutral_mass)
  }
  res_fid_idx <- fastmatch::fmatch(
    as.character(results_src$feature_id),
    feature_ids
  )
  valid_res <- which(!is.na(res_fid_idx))
  if (length(valid_res) == 0L) {
    return(theoretical_neutral_mass)
  }
  if ("score_final" %in% colnames(results_src)) {
    rs <- .parse_numeric_vector(results_src$score_final[valid_res])
    rs[is.na(rs)] <- -Inf
    ord_res <- order(res_fid_idx[valid_res], -rs, method = "radix")
    valid_res_sorted <- valid_res[ord_res]
    first_res <- valid_res_sorted[!duplicated(res_fid_idx[valid_res_sorted])]
  } else {
    first_res <- valid_res[!duplicated(res_fid_idx[valid_res])]
  }
  em <- .parse_numeric_vector(
    results_src$candidate_structure_exact_mass[first_res]
  )
  fin <- is.finite(em)
  if (any(fin)) {
    theoretical_neutral_mass[res_fid_idx[first_res[
      fin
    ]]] <- .mztab_format_decimal(
      em[fin],
      digits = 6L
    )
  }
  theoretical_neutral_mass
}

#' @noRd
.mztab_sml_score_and_reliability <- function(score_raw, methods, identifiers) {
  best_score <- score_raw
  best_score[!is.finite(best_score)] <- NA_real_
  score_val <- .mztab_format_decimal(best_score, digits = 6L)
  list(
    score_val = score_val,
    reliability = as.character(
      .mztab_method_to_reliability(methods, identifiers)
    )
  )
}

#' @noRd
.mztab_sml_collapse_multi <- function(
  sme_src,
  fid_idx,
  counts,
  n_fids,
  smf_id_refs,
  sme_em_vec,
  db_vec,
  cf_vec,
  sm_vec,
  in_vec,
  cn_vec,
  ur_vec,
  ad_vec,
  method_vec,
  score_raw,
  best_icm_param
) {
  rank_num <- .parse_numeric_vector(sme_src$rank)
  rank_num[is.na(rank_num)] <- Inf
  score_num <- score_raw
  score_num[!is.finite(score_num)] <- -Inf
  sme_num <- .parse_integer_vector(sme_src$SME_ID)
  sme_num[is.na(sme_num)] <- .Machine$integer.max

  ord <- order(fid_idx, rank_num, -score_num, sme_num, method = "radix")
  fid_ord <- fid_idx[ord]

  multi_row_mask <- counts[fid_ord] > 1L
  if (any(multi_row_mask)) {
    m_ord <- ord[multi_row_mask]
    tuple_dt <- data.table::data.table(
      fid = fid_idx[m_ord],
      db = db_vec[m_ord],
      cf = cf_vec[m_ord],
      sm = sm_vec[m_ord],
      inc = in_vec[m_ord],
      cn = cn_vec[m_ord],
      ur = ur_vec[m_ord],
      ad = ad_vec[m_ord]
    )
    keep_ord <- rep.int(TRUE, length(ord))
    keep_ord[multi_row_mask] <- !duplicated(tuple_dt)
    ord <- ord[keep_ord]
    fid_ord <- fid_ord[keep_ord]
  }

  dedup_counts <- tabulate(fid_ord, nbins = n_fids)
  best_idx <- ord[!duplicated(fid_ord)]
  sr <- .mztab_sml_score_and_reliability(
    score_raw = score_raw[best_idx],
    methods = method_vec[best_idx],
    identifiers = db_vec[best_idx]
  )

  out_db <- db_vec[best_idx]
  out_cf <- cf_vec[best_idx]
  out_sm <- sm_vec[best_idx]
  out_in <- in_vec[best_idx]
  out_cn <- cn_vec[best_idx]
  out_ur <- ur_vec[best_idx]
  out_em <- sme_em_vec[best_idx]
  out_ad <- ad_vec[best_idx]

  if (any(dedup_counts > 1L)) {
    multi_mask <- dedup_counts[fid_ord] > 1L
    m_ord <- ord[multi_mask]
    m_fid <- fid_ord[multi_mask]
    n_m <- length(m_ord)
    idx1 <- which(c(TRUE, m_fid[-1L] != m_fid[-n_m]))
    u_m_fid <- m_fid[idx1]
    grp_len <- dedup_counts[u_m_fid]
    u_lens <- sort(unique(grp_len))
    len_buckets <- lapply(u_lens, function(L) {
      f_pos <- which(grp_len == L)
      list(
        L = L,
        f_pos = f_pos,
        row_offsets = lapply(0L:(L - 1L), function(off) idx1[f_pos] + off)
      )
    })

    collapse_vec <- function(v) {
      out_v <- character(length(u_m_fid))
      u_v <- unique(v)
      if (length(u_v) == 1L) {
        val1 <- u_v[[1L]]
        return(paste0(strrep(paste0(val1, "|"), grp_len - 1L), val1))
      }
      Reduce(
        function(cur_v, b) {
          cols_b <- lapply(b$row_offsets, function(idx) v[idx])
          cur_v[b$f_pos] <- do.call(paste, c(cols_b, list(sep = "|")))
          cur_v
        },
        len_buckets,
        init = out_v
      )
    }

    out_db[u_m_fid] <- collapse_vec(db_vec[m_ord])
    out_cf[u_m_fid] <- collapse_vec(cf_vec[m_ord])
    out_sm[u_m_fid] <- collapse_vec(sm_vec[m_ord])
    out_in[u_m_fid] <- collapse_vec(in_vec[m_ord])
    out_cn[u_m_fid] <- collapse_vec(cn_vec[m_ord])
    out_ur[u_m_fid] <- collapse_vec(ur_vec[m_ord])
    out_em[u_m_fid] <- collapse_vec(sme_em_vec[m_ord])

    # Adduct ions: deduplicate unique non-null adducts per feature.
    ad_m <- ad_vec[m_ord]
    ad_collapsed <- vapply(
      seq_along(u_m_fid),
      function(k) {
        pos <- idx1[k]:(idx1[k] + grp_len[k] - 1L)
        vals <- unique(ad_m[pos])
        vals <- vals[vals != "null" & !is.na(vals) & nzchar(vals)]
        if (length(vals) == 0L) "null" else paste(vals, collapse = "|")
      },
      character(1L)
    )
    out_ad[u_m_fid] <- ad_collapsed
  }

  icm_col <- ifelse(sr$score_val == "null", "null", best_icm_param)
  data.frame(
    SML_ID = as.character(seq_len(n_fids)),
    SMF_ID_REFS = smf_id_refs,
    database_identifier = out_db,
    chemical_formula = out_cf,
    smiles = out_sm,
    inchi = out_in,
    chemical_name = out_cn,
    uri = out_ur,
    theoretical_neutral_mass = out_em,
    adduct_ions = out_ad,
    reliability = sr$reliability,
    best_id_confidence_measure = icm_col,
    best_id_confidence_value = sr$score_val,
    "abundance_assay[1]" = rep.int("null", n_fids),
    "abundance_study_variable[1]" = rep.int("null", n_fids),
    "abundance_variation_study_variable[1]" = rep.int("null", n_fids),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

#' Format SME spectra_ref values against the declared ms_run id_format
#' @keywords internal
.mztab_format_spectra_ref <- function(
  raw_spectra_ref,
  feature_ids,
  ms_run_id_format = NULL
) {
  id_fmt <- as.character(ms_run_id_format %||% "")[1L]
  if (grepl("MS:1000824", id_fmt, fixed = TRUE)) {
    return(rep.int("ms_run[1]", length(feature_ids)))
  }

  key_prefix <- if (grepl("MS:1000774", id_fmt, fixed = TRUE)) {
    "index="
  } else if (grepl("MS:1000777", id_fmt, fixed = TRUE)) {
    "spectrum="
  } else if (grepl("MS:1001508", id_fmt, fixed = TRUE)) {
    "scanId="
  } else {
    "scan="
  }
  strict_int <- grepl(
    "MS:1000774|MS:1000777|MS:1001508|MS:1000776|MS:1000771|MS:1000772|MS:1002898",
    id_fmt,
    perl = TRUE
  )

  vals <- ifelse(
    raw_spectra_ref != "null" &
      !is.na(raw_spectra_ref) &
      nzchar(raw_spectra_ref),
    raw_spectra_ref,
    feature_ids
  )
  out <- paste0("ms_run[1]:", vals)

  has_run <- grepl("^ms_run\\[\\d+\\]", vals, perl = TRUE)
  has_eq <- !has_run & grepl("=", vals, fixed = TRUE)
  is_int <- !has_run & !has_eq & grepl("^[0-9]+$", vals, perl = TRUE)
  other <- !has_run & !has_eq & !is_int

  if (any(has_run)) {
    out[has_run] <- vals[has_run]
  }
  if (any(is_int)) {
    out[is_int] <- paste0("ms_run[1]:", key_prefix, vals[is_int])
  }
  if (strict_int && any(other)) {
    digits_only <- gsub("[^0-9]", "", vals[other], perl = TRUE)
    digits_only[!nzchar(digits_only)] <- "1"
    out[other] <- paste0("ms_run[1]:", key_prefix, digits_only)
  }
  out
}
