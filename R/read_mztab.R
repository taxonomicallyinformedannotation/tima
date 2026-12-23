#' @title Read mzTab-M and export TIMA-compatible files
#'
#' @description Parses mzTab-M plain-text files (v2.0.0–M / v2.1.0–M) and exports
#'   TIMA-ready feature, optional spectra (MGF), and optional metadata tables.
#'
#' @details Two spectrum export modes are supported:
#' \describe{
#'   \item{Embedded spectra (masster COM MGF)}{When the mzTab-M file contains
#'     masster-style `COM\tMGH` / `COM\tMGF` lines, real MS2 spectra are
#'     extracted.  Each entry carries a `FEATURE_ID=` field so that
#'     [get_spectra_ids()] can map edges back to feature IDs.}
#'   \item{Proxy MGF}{When no embedded spectra are found, a proxy MGF is
#'     generated with one dummy entry per feature (using the precursor m/z as
#'     the sole peak).  Each entry carries both `TITLE=` and `FEATURE_ID=` set
#'     to the feature identifier.}
#' }
#'
#' @include coerce_utils.R
#' @include export_output.R
#' @include mztab_parser.R
#' @include mztab_validate.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include adduct_universe.R
#' @include create_dir.R
#' @include assert_utils.R
#' @include validations_params.R
#' @include read_mztab_mgf.R
#'
#' @param input `character(1)` Path to an mzTab-M file (`.mztab` or `.json`
#'   for rmzTabM / progenesis / MetaboScape JSON layouts).
#' @param output_features `character(1)` Output path for the feature table
#'   (`.tsv` or `.csv`).
#' @param output_spectra `character(1) | NULL` Output path for the MGF spectra
#'   file.  `NULL` (default) skips spectral export.
#' @param output_metadata `character(1) | NULL` Output path for the metadata
#'   table.  `NULL` (default) skips metadata export.
#' @param name_features `character(1)` Name for the feature identifier column
#'   in the output feature table.
#' @param name_rt `character(1)` Name for the retention time column (minutes).
#' @param name_mz `character(1)` Name for the precursor m/z column.
#' @param name_adduct `character(1)` Name for the adduct column.
#' @param strict `logical(1)` If `TRUE`, enforce stricter SME required-column
#'   checks during validation.
#'
#' @return Named list with paths: `$features` (always set), `$spectra` and
#'   `$metadata` (NULL when the corresponding output argument is NULL or the
#'   export step is skipped).
#'
#' @family preparation
#' @concept EDAM:operation_1812 Parsing
#' @concept EDAM:format_3681 mzTab
#' @export
#'
#' @examples
#' \dontrun{
#' # Read mzTab-M file and export TIMA-compatible tables
#' result <- read_mztab(
#'   input = "annotations.mztab",
#'   output_features = "features.tsv",
#'   output_spectra = "spectra.mgf",
#'   output_metadata = "metadata.tsv"
#' )
#' }
read_mztab <- function(
  input,
  output_features,
  output_spectra = NULL,
  output_metadata = NULL,
  name_features = "feature_id",
  name_rt = "rt",
  name_mz = "mz",
  name_adduct = "adduct",
  strict = FALSE
) {
  validate_character(input, param_name = "input")
  validate_file_exists(input, file_type = "mzTab-M file", param_name = "input")
  validate_character(output_features, param_name = "output_features")
  if (!is.null(output_spectra)) {
    validate_character(output_spectra, param_name = "output_spectra")
  }
  if (!is.null(output_metadata)) {
    validate_character(output_metadata, param_name = "output_metadata")
  }
  validate_character(name_features, param_name = "name_features")
  validate_character(name_rt, param_name = "name_rt")
  validate_character(name_mz, param_name = "name_mz")
  validate_character(name_adduct, param_name = "name_adduct")
  assert_flag(strict, "strict")

  ctx <- log_operation("read_mztab", input = basename(input))

  tabs <- read_mztab_tables(input, include_raw_lines = !is.null(output_spectra))
  raw_lines <- attr(tabs, ".raw_lines", exact = TRUE)
  attr(tabs, ".raw_lines") <- NULL
  validate_mztab_tables(tabs, strict = strict)

  features <- .mztab_to_features(
    tabs = tabs,
    name_features = name_features,
    name_rt = name_rt,
    name_mz = name_mz,
    name_adduct = name_adduct
  )

  export_output(features, output_features)
  nrows_features <- nrow(features)

  spectra_path <- NULL
  spectra_source <- "none"
  if (!is.null(output_spectra)) {
    # Try to extract embedded masster-style COM MGF spectra first
    embedded <- .extract_embedded_mgf(
      input,
      features,
      name_features,
      lines = raw_lines
    )
    rm(raw_lines)
    if (!is.null(embedded)) {
      rm(features)
      create_dir(output_spectra)
      mgf_con <- file(output_spectra, open = "wb")
      tryCatch(
        .mztab_write_lines(embedded, mgf_con),
        finally = close(mgf_con)
      )
      spectra_path <- output_spectra
      spectra_source <- "embedded"
    } else {
      spectra_path <- .write_proxy_mgf(
        features,
        output_spectra,
        name_features,
        name_mz
      )
      rm(features)
      spectra_source <- "proxy"
    }
  }

  metadata_path <- NULL
  if (!is.null(output_metadata)) {
    metadata <- .mztab_metadata_table(tabs$metadata)
    export_output(metadata, output_metadata)
    rm(metadata)
    metadata_path <- output_metadata
  }

  log_complete(
    ctx,
    n_features = nrows_features,
    spectra = spectra_source,
    has_metadata = !is.null(metadata_path)
  )

  list(
    features = output_features,
    spectra = spectra_path,
    metadata = metadata_path
  )
}

#' Build assay-to-sample-name mapping from metadata
#' @keywords internal
.mztab_assay_sample_map <- function(metadata_df) {
  if (nrow(metadata_df) == 0L) {
    return(stats::setNames(character(0), character(0)))
  }

  kv <- stats::setNames(metadata_df$value, metadata_df$key)

  # sample[N] -> sample name
  sample_keys <- grep("^sample\\[([0-9]+)\\]$", names(kv), value = TRUE)
  sample_names <- stats::setNames(
    kv[sample_keys],
    sample_keys
  )

  # assay[N] -> assay name
  assay_key_pat <- "^assay\\[([0-9]+)\\]$"
  assay_keys <- grep(assay_key_pat, names(kv), value = TRUE)
  assay_names <- stats::setNames(kv[assay_keys], assay_keys)

  # Map assay[N]-sample_ref to sample[M]
  assay_ref_keys <- grep(
    "^assay\\[([0-9]+)\\]-sample_ref$",
    names(kv),
    value = TRUE
  )
  assay_sample <- stats::setNames(kv[assay_ref_keys], assay_ref_keys)

  if (length(assay_keys) == 0L) {
    return(stats::setNames(character(0), character(0)))
  }

  abundance_cols <- sub("^assay", "abundance_assay", assay_keys)
  sample_refs <- unname(assay_sample[paste0(assay_keys, "-sample_ref")])
  sample_labels <- unname(sample_names[sample_refs])
  assay_labels <- unname(assay_names[assay_keys])

  out_vals <- ifelse(
    !is.na(sample_labels) & nzchar(sample_labels),
    sample_labels,
    assay_labels
  )
  keep <- !is.na(out_vals) & nzchar(out_vals)
  stats::setNames(out_vals[keep], abundance_cols[keep])
}

#' @keywords internal
.mztab_parse_abundance <- function(x) {
  if (length(x) == 0L) {
    return(numeric(0))
  }
  if (is.numeric(x) || is.logical(x)) {
    return(as.double(x))
  }
  withCallingHandlers(
    as.double(x),
    warning = function(w) {
      if (
        grepl("NAs introduced by coercion", conditionMessage(w), fixed = TRUE)
      ) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

#' Build the SMF lookup used to back-fill SML values
#' @description Returns `list(ids, lookup)`; `lookup` is `NULL` when the SMF
#'   table is empty or lacks `SMF_ID`.
#' @noRd
.mztab_features_smf_lookup <- function(smf) {
  if (nrow(smf) == 0L || !"SMF_ID" %in% names(smf)) {
    return(list(ids = character(0), lookup = NULL))
  }
  opt_chr <- function(col) {
    if (col %in% names(smf)) as.character(smf[[col]]) else NULL
  }
  list(
    ids = as.character(smf$SMF_ID),
    lookup = list(
      mz = as.character(smf$exp_mass_to_charge),
      rt_s = opt_chr("retention_time_in_seconds"),
      rt_m = opt_chr("retention_time_in_minutes"),
      adduct = opt_chr("adduct_ion")
    )
  )
}

#' Resolve the first usable SMF reference of each source row
#' @description Splits pipe-separated `SMF_ID_REFS` and keeps the first
#'   non-empty, non-"null" entry; `NA` otherwise.
#' @noRd
.mztab_features_smf_refs <- function(src, n) {
  out_ref <- rep(NA_character_, n)
  if (!"SMF_ID_REFS" %in% names(src)) {
    return(out_ref)
  }
  raw_refs <- as.character(src$SMF_ID_REFS)
  valid_r <- which(!is.na(raw_refs) & nzchar(raw_refs) & raw_refs != "null")
  if (length(valid_r) == 0L) {
    return(out_ref)
  }
  rv <- raw_refs[valid_r]
  has_pipe <- grepl("|", rv, fixed = TRUE)
  if (!all(has_pipe)) {
    out_ref[valid_r[!has_pipe]] <- rv[!has_pipe]
  }
  if (any(has_pipe)) {
    pipe_splits <- strsplit(rv[has_pipe], "|", fixed = TRUE)
    out_ref[valid_r[has_pipe]] <- vapply(
      pipe_splits,
      function(refs) {
        refs <- refs[nzchar(refs) & refs != "null"]
        if (length(refs) == 0L) NA_character_ else refs[[1L]]
      },
      character(1L)
    )
  }
  out_ref
}

#' Return the first candidate column present in the source table
#' @noRd
.mztab_features_first_col <- function(src, candidates) {
  candidates[candidates %in% names(src)][1L]
}

#' Pick a source column as character, back-filled from the matched SMF row
#' @description Placeholder strings become `NA`; missing values (and zero m/z
#'   for `smf_field = "mz"`) are replaced by the SMF value when available.
#' @noRd
.mztab_features_pick <- function(
  src,
  n,
  primary,
  smf_lookup,
  smf_match_idx,
  smf_field = NULL
) {
  vals <- if (!is.na(primary) && primary %in% names(src)) {
    as.character(src[[primary]])
  } else {
    rep(NA_character_, n)
  }
  vals[vals %in% c("", "null", "NA", "N/A")] <- NA_character_
  if (
    !is.null(smf_lookup) &&
      !is.null(smf_field) &&
      !is.null(smf_lookup[[smf_field]])
  ) {
    smf_vals <- smf_lookup[[smf_field]][smf_match_idx]
    idx <- if (smf_field == "mz") {
      # Also replace zero m/z placeholders from SML with SMF values
      vals_num <- .parse_numeric_vector(vals)
      is.na(vals) | (!is.na(vals_num) & vals_num == 0)
    } else {
      is.na(vals)
    }
    vals[idx] <- smf_vals[idx]
  }
  vals
}

#' Combine seconds and minutes retention times into minutes
#' @description Seconds are converted to minutes; minutes fill the gaps.
#' @noRd
.mztab_features_rt_minutes <- function(rt_secs_vals, rt_mins_vals) {
  rt_vals <- .parse_numeric_vector(rt_secs_vals) / 60
  rt_vals_min <- .parse_numeric_vector(rt_mins_vals)
  idx_missing_rt <- is.na(rt_vals)
  rt_vals[idx_missing_rt] <- rt_vals_min[idx_missing_rt]
  rt_vals
}

#' Add numeric abundance columns, renamed to sample names when known
#' @noRd
.mztab_features_add_abundance <- function(out, src, abundance_cols, metadata) {
  if (length(abundance_cols) == 0L) {
    return(out)
  }
  src_abundance <- src[, ..abundance_cols]
  out[abundance_cols] <- lapply(src_abundance, .mztab_parse_abundance)

  # Rename abundance_assay[N] columns to sample names when available
  assay_map <- .mztab_assay_sample_map(metadata)
  rename_mask <- names(out) %in% names(assay_map)
  names(out)[rename_mask] <- assay_map[names(out)[rename_mask]]
  out
}

#' Append pass-through SML annotation and opt_* columns
#' @description Keeps optional mzTab columns not already mapped to TIMA names.
#' @noRd
.mztab_features_add_passthrough <- function(out, src, id_col, abundance_cols) {
  # Columns already mapped to TIMA names or managed above.
  core_mapped <- c(
    id_col,
    "SMF_ID_REFS",
    "SML_ID_REFS",
    "SME_ID_REFS",
    "exp_mass_to_charge",
    "theoretical_mass_to_charge",
    "theoretical_neutral_mass",
    "retention_time_in_seconds",
    "retention_time_in_minutes",
    "adduct_ion",
    "adduct_ions",
    abundance_cols
  )
  # Annotation columns from SML worth retaining alongside feature data.
  sml_annotation_cols <- c(
    "database_identifier",
    "chemical_formula",
    "smiles",
    "inchi",
    "chemical_name",
    "uri",
    "adduct_ions",
    "reliability",
    "best_id_confidence_measure",
    "best_id_confidence_value",
    "best_id_evidence_value"
  )
  # opt_* columns: any optional column the upstream tool added.
  opt_cols <- grep("^opt_", names(src), value = TRUE)

  pass_cols <- setdiff(
    union(
      intersect(sml_annotation_cols, names(src)),
      opt_cols
    ),
    c(core_mapped, names(out))
  )
  if (length(pass_cols) > 0L) {
    pass_data <- as.data.frame(src)[, pass_cols, drop = FALSE]
    out[pass_cols] <- pass_data
  }
  out
}

#' Feature identifiers of SML rows as they were before export
#' @description `write_mztab()` keeps the identifier of each feature in the
#'   SMF column `opt_global_feature_id`. Returns, for each SML identifier,
#'   that of its first SMF row, or the SML identifier itself without one.
#' @noRd
.mztab_original_feature_ids <- function(tabs, sml_ids) {
  ids <- as.character(sml_ids)
  if (
    !all(c("SMF_ID", "opt_global_feature_id") %in% names(tabs$smf)) ||
      !all(c("SML_ID", "SMF_ID_REFS") %in% names(tabs$sml))
  ) {
    return(ids)
  }
  smf_ref <- .mztab_features_smf_refs(tabs$sml, nrow(tabs$sml))
  original <- as.character(tabs$smf$opt_global_feature_id)[
    match(smf_ref, as.character(tabs$smf$SMF_ID))
  ]
  original <- original[match(ids, as.character(tabs$sml$SML_ID))]
  ifelse(is.na(original) | original == "null", ids, original)
}

#' @keywords internal
.mztab_to_features <- function(
  tabs,
  name_features,
  name_rt,
  name_mz,
  name_adduct
) {
  src <- if (nrow(tabs$sml) > 0L) tabs$sml else tabs$smf
  n <- nrow(src)

  smf_info <- .mztab_features_smf_lookup(tabs$smf)
  smf_lookup <- smf_info$lookup
  smf_ref <- .mztab_features_smf_refs(src, n)
  smf_match_idx <- if (!is.null(smf_lookup)) {
    fastmatch::fmatch(smf_ref, smf_info$ids)
  } else {
    NULL
  }

  pick <- function(candidates, smf_field) {
    .mztab_features_pick(
      src = src,
      n = n,
      primary = .mztab_features_first_col(src, candidates),
      smf_lookup = smf_lookup,
      smf_match_idx = smf_match_idx,
      smf_field = smf_field
    )
  }

  id_col <- if ("SML_ID" %in% names(src)) "SML_ID" else "SMF_ID"

  # The neutral mass of an annotation is not the m/z of its feature
  mz_vals <- pick(c("exp_mass_to_charge", "theoretical_mass_to_charge"), "mz")
  rt_secs_vals <- pick("retention_time_in_seconds", "rt_s")
  rt_mins_vals <- pick("retention_time_in_minutes", "rt_m")
  adduct_vals <- pick(c("adduct_ions", "adduct"), "adduct")

  out <- data.frame(row.names = seq_len(n))
  out[[name_features]] <- if (id_col == "SML_ID") {
    .mztab_original_feature_ids(tabs, src$SML_ID)
  } else if ("opt_global_feature_id" %in% names(src)) {
    as.character(src$opt_global_feature_id)
  } else {
    as.character(src[[id_col]])
  }
  mz_num <- .parse_numeric_vector(mz_vals)
  no_mz <- is.na(mz_num)
  if (any(no_mz) && "theoretical_neutral_mass" %in% names(src)) {
    # A summary row without feature gets the m/z of its annotated ion
    mz_num[no_mz] <- suppressWarnings(as.numeric(.mztab_sme_theoretical_mz(
      .parse_numeric_vector(src$theoretical_neutral_mass[no_mz]),
      .mztab_norm_scalar(adduct_vals[no_mz])
    )))
  }
  out[[name_mz]] <- mz_num
  out[[name_rt]] <- .mztab_features_rt_minutes(rt_secs_vals, rt_mins_vals)
  out[[name_adduct]] <- adduct_vals

  abundance_cols <- grep("^abundance_assay\\[", names(src), value = TRUE)
  out <- .mztab_features_add_abundance(out, src, abundance_cols, tabs$metadata)

  # Pass-through: preserve optional mzTab columns
  out <- .mztab_features_add_passthrough(out, src, id_col, abundance_cols)

  if (id_col == "SML_ID" && "opt_global_feature_id" %in% names(tabs$smf)) {
    # Features exported without annotation have an SMF row only
    annotated <- unlist(strsplit(
      as.character(src$SMF_ID_REFS),
      "|",
      fixed = TRUE
    ))
    unannotated <- tabs$smf[
      !as.character(tabs$smf$SMF_ID) %in% annotated,
      ,
      drop = FALSE
    ]
    if (nrow(unannotated) > 0L) {
      out <- tidytable::bind_rows(
        out,
        .mztab_to_features(
          tabs = list(
            sml = tabs$sml[0L, , drop = FALSE],
            smf = unannotated,
            metadata = tabs$metadata
          ),
          name_features = name_features,
          name_rt = name_rt,
          name_mz = name_mz,
          name_adduct = name_adduct
        )
      )
    }
  }
  out
}

#' Parse the human-readable name from an mzTab CV term string.
#'
#' CV terms in mzTab-M have the format: `[cv_label, accession, name, value]`.
#' This helper returns the third (name) element, trimmed of whitespace.
#'
#' @param x Character vector of CV term strings.
#' @return Character vector of extracted names (NA where parsing fails).
#' @keywords internal
.parse_mztab_cv_name <- function(x) {
  if (length(x) == 0L) {
    return(character(0))
  }
  x_chr <- if (is.character(x)) x else as.character(x)
  u <- unique(x_chr)
  u_out <- vapply(
    u,
    function(term) {
      if (is.na(term) || !nzchar(term)) {
        return(NA_character_)
      }
      term <- trimws(term)

      # Plain text fallback (some producers do not use mzTab Param syntax).
      if (!grepl("^\\[.*\\]$", term)) {
        return(term)
      }

      inner <- sub("^\\[", "", term)
      inner <- sub("\\]$", "", inner)
      parts <- .mztab_split_param_fields(inner)
      if (length(parts) < 3L) {
        return(NA_character_)
      }

      name <- trimws(parts[[3L]])
      if (!nzchar(name)) NA_character_ else name
    },
    FUN.VALUE = character(1L),
    USE.NAMES = FALSE
  )
  if (length(u) == length(x_chr)) u_out else u_out[fastmatch::fmatch(x_chr, u)]
}

#' Build a sample-ID to species-name map from mzTab MTD rows.
#'
#' Scans for `sample[N]-species[M]` keys and returns a named character vector
#' mapping `sample[N]` to the first parsed species name for that sample.
#'
#' @param metadata_df Tidytable with `key` and `value` columns from MTD section.
#' @return Named character vector: names = sample IDs, values = species names.
#' @keywords internal
.mztab_sample_species_map <- function(metadata_df) {
  species_rows <- metadata_df[
    grepl(
      "^sample\\[[0-9]+\\]-(species|organism)(\\[[0-9]+\\])?$",
      metadata_df$key
    ),
  ]
  if (nrow(species_rows) == 0L) {
    return(stats::setNames(character(0), character(0)))
  }
  species_rows$sample_id <- sub(
    "-(species|organism)(\\[[0-9]+\\])?$",
    "",
    species_rows$key
  )
  species_rows$species_name <- .parse_mztab_cv_name(species_rows$value)

  valid <- !is.na(species_rows$species_name) & nzchar(species_rows$species_name)
  species_rows <- species_rows[valid, ]
  if (nrow(species_rows) == 0L) {
    return(stats::setNames(character(0), character(0)))
  }

  first_for_sample <- !duplicated(species_rows$sample_id)
  stats::setNames(
    species_rows$species_name[first_for_sample],
    species_rows$sample_id[first_for_sample]
  )
}

#' @keywords internal
.mztab_metadata_table <- function(metadata_df) {
  if (
    nrow(metadata_df) == 0L || !all(c("key", "value") %in% names(metadata_df))
  ) {
    return(tidytable::tidytable())
  }

  # sample[N] rows (no sub-key) give the sample name
  samples <- metadata_df |>
    tidytable::filter(grepl("^sample\\[[0-9]+\\]$", key)) |>
    tidytable::mutate(sample_id = key) |>
    tidytable::select(sample_id, sample_name = value)

  assays <- metadata_df |>
    tidytable::filter(grepl("^assay\\[[0-9]+\\]$", key)) |>
    tidytable::mutate(assay_id = key) |>
    tidytable::select(assay_id, assay_name = value)

  assay_ref <- metadata_df |>
    tidytable::filter(grepl("^assay\\[[0-9]+\\]-sample_ref$", key)) |>
    tidytable::mutate(assay_id = sub("-sample_ref$", "", key)) |>
    tidytable::select(assay_id, sample_id = value)

  species_map <- .mztab_sample_species_map(metadata_df)

  # Build TIMA-compatible metadata: filename = sample name, ATTRIBUTE_species
  if (nrow(samples) > 0L) {
    samples_with_species <- samples
    samples_with_species$ATTRIBUTE_species <- unname(
      species_map[samples_with_species$sample_id]
    )
    # Replace empty strings / NAs consistently
    samples_with_species$ATTRIBUTE_species[
      is.na(samples_with_species$ATTRIBUTE_species) |
        !nzchar(samples_with_species$ATTRIBUTE_species)
    ] <- NA_character_

    tima_meta <- samples_with_species |>
      tidytable::select(filename = sample_name, ATTRIBUTE_species)

    return(tima_meta)
  }

  # Fallback: try via assay linkage
  out <- assays |>
    tidytable::left_join(assay_ref, by = "assay_id") |>
    tidytable::left_join(samples, by = "sample_id")

  if (nrow(out) > 0L) {
    out$ATTRIBUTE_species <- unname(species_map[out$sample_id])
    out$ATTRIBUTE_species[
      is.na(out$ATTRIBUTE_species) | !nzchar(out$ATTRIBUTE_species)
    ] <- NA_character_
    out <- out |>
      tidytable::mutate(filename = as.character(assay_name)) |>
      tidytable::select(filename, ATTRIBUTE_species)
    return(out)
  }

  # Last-resort fallback: export raw key/value pairs under the TIMA-compatible
  # schema so no metadata is lost and downstream consumers (which expect
  # `filename`/`ATTRIBUTE_species`) keep working. This shape is not assay- or
  # sample-oriented, so warn that the linkage is absent.
  log_warn(
    "mzTab metadata has no sample or assay linkage; exporting raw key/value pairs"
  )
  metadata_df <- as.data.frame(metadata_df, stringsAsFactors = FALSE)
  tidytable::tidytable(
    filename = as.character(metadata_df$key),
    ATTRIBUTE_species = as.character(metadata_df$value)
  )
}
