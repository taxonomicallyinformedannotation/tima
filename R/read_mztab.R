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
      ensure_directory_exists(dirname(output_spectra))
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
  # Assays of one sample are told apart by their own name, else by their key
  for (label in list(assay_labels, abundance_cols)) {
    repeated <- out_vals %in% out_vals[duplicated(out_vals)]
    out_vals[repeated] <- label[repeated]
  }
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

#' Annotation columns from SML worth retaining alongside feature data
#' @noRd
.MZTAB_SML_ANNOTATION_COLS <- c(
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
  # opt_* columns: any optional column the upstream tool added.
  opt_cols <- grep("^opt_", names(src), value = TRUE)

  pass_cols <- setdiff(
    union(
      intersect(.MZTAB_SML_ANNOTATION_COLS, names(src)),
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

#' Feature identifiers of SMF rows
#' @description `write_mztab()` keeps the identifier of each feature in
#'   `opt_global_feature_id`. Rows without it are identified by `SMF_ID`, as
#'   are all rows when mixing both would give two features the same one.
#' @noRd
.mztab_smf_feature_ids <- function(smf, column = "opt_global_feature_id") {
  smf_ids <- as.character(smf$SMF_ID)
  if (!column %in% names(smf)) {
    return(smf_ids)
  }
  ids <- .mztab_norm_scalar(smf[[column]])
  ids <- ifelse(ids == "null", smf_ids, ids)
  if (anyDuplicated(ids) > 0L) smf_ids else ids
}

#' One source row per feature
#' @description A feature is an SMF row. An SML row summarizes one or several
#'   of them and gives each its annotation. SML rows without SMF row stand for
#'   themselves.
#' @return `list(sml, smf)`: row numbers in both tables, `NA` when absent.
#' @noRd
.mztab_feature_rows <- function(tabs) {
  n_smf <- if ("SMF_ID" %in% names(tabs$smf)) nrow(tabs$smf) else 0L
  refs <- if ("SMF_ID_REFS" %in% names(tabs$sml)) {
    lapply(as.character(tabs$sml$SMF_ID_REFS), .mztab_split_ref_ids)
  } else {
    rep(list(character(0)), nrow(tabs$sml))
  }
  smf <- lapply(refs, function(x) {
    found <- match(x, as.character(tabs$smf$SMF_ID))
    found <- found[!is.na(found)]
    if (length(found) == 0L) NA_integer_ else found
  })
  sml <- rep.int(seq_along(smf), lengths(smf))
  smf <- as.integer(unlist(smf))
  keep <- is.na(smf) | !duplicated(smf)
  linked <- "SMF_ID_REFS" %in% names(tabs$sml) || nrow(tabs$sml) == 0L
  alone <- if (linked) setdiff(seq_len(n_smf), smf) else integer(0)
  list(
    sml = c(sml[keep], rep.int(NA_integer_, length(alone))),
    smf = c(smf[keep], alone)
  )
}

#' @keywords internal
.mztab_to_features <- function(
  tabs,
  name_features,
  name_rt,
  name_mz,
  name_adduct
) {
  rows <- .mztab_feature_rows(tabs)
  n <- length(rows$smf)
  has_smf <- !is.na(rows$smf)
  sml <- as.data.frame(tabs$sml)
  smf <- as.data.frame(tabs$smf)

  # The feature tells its own values. Those of the summary row serve when it
  # has none and when they are not shared by several features.
  shared <- !is.na(rows$sml) & rows$sml %in% rows$sml[duplicated(rows$sml)]
  value <- function(smf_cols, sml_cols) {
    first <- function(table, idx, cols) {
      col <- cols[cols %in% names(table)][1L]
      if (is.na(col)) {
        return(rep.int(NA_character_, n))
      }
      out <- as.character(table[[col]])[idx]
      out[out %in% c("", "null", "NA", "N/A")] <- NA_character_
      out
    }
    summary <- first(sml, rows$sml, sml_cols)
    summary[shared] <- NA_character_
    tidytable::coalesce(first(smf, rows$smf, smf_cols), summary)
  }

  mz <- .parse_numeric_vector(value(
    "exp_mass_to_charge",
    c("exp_mass_to_charge", "theoretical_mass_to_charge")
  ))
  mz[!is.na(mz) & mz == 0] <- NA_real_
  adduct <- value("adduct_ion", c("adduct_ions", "adduct_ion", "adduct"))
  # Several adducts are those of several candidates
  adduct[grepl("|", adduct, fixed = TRUE)] <- NA_character_
  no_mz <- is.na(mz) & !has_smf
  if (any(no_mz) && "theoretical_neutral_mass" %in% names(sml)) {
    # A summary row without feature gets the m/z of its annotated ion
    mz[no_mz] <- suppressWarnings(as.numeric(.mztab_sme_theoretical_mz(
      .parse_numeric_vector(sml$theoretical_neutral_mass[rows$sml[no_mz]]),
      .mztab_norm_scalar(adduct[no_mz])
    )))
  }

  ids <- .mztab_smf_feature_ids(smf)[rows$smf]
  ids[!has_smf] <- as.character(sml$SML_ID)[rows$sml[!has_smf]]
  clash <- !has_smf & ids %in% ids[has_smf]
  ids[clash] <- paste0("SML_", ids[clash])

  out <- data.frame(row.names = seq_len(n))
  out[[name_features]] <- ids
  out[[name_mz]] <- mz
  rt_cols <- c("retention_time_in_seconds", "retention_time_in_minutes")
  out[[name_rt]] <- .mztab_features_rt_minutes(
    value(rt_cols[[1L]], rt_cols[[1L]]),
    value(rt_cols[[2L]], rt_cols[[2L]])
  )
  out[[name_adduct]] <- adduct

  abundance_cols <- grep(
    "^abundance_assay\\[",
    union(names(sml), names(smf)),
    value = TRUE
  )
  abundances <- lapply(
    stats::setNames(nm = abundance_cols),
    function(col) value(col, col)
  )
  out <- .mztab_features_add_abundance(
    out,
    tidytable::as_tidytable(abundances),
    abundance_cols,
    tabs$metadata
  )

  # Optional columns of both tables, those of the summary first
  extra <- sml[rows$sml, , drop = FALSE]
  smf_opt <- setdiff(grep("^opt_", names(smf), value = TRUE), names(sml))
  extra[smf_opt] <- smf[rows$smf, smf_opt, drop = FALSE]
  rownames(extra) <- NULL
  .mztab_features_add_passthrough(out, extra, "SML_ID", abundance_cols)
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

    # Assays named otherwise than their sample need a row of their own
    columns <- .mztab_assay_sample_map(metadata_df)
    named_assays <- assay_ref |>
      tidytable::mutate(
        sample_name = unname(columns[sub(
          "^assay",
          "abundance_assay",
          assay_id
        )])
      ) |>
      tidytable::filter(
        !is.na(sample_name) & !sample_name %in% samples$sample_name
      ) |>
      tidytable::left_join(
        tidytable::select(samples_with_species, sample_id, ATTRIBUTE_species),
        by = "sample_id"
      )
    tima_meta <- tidytable::bind_rows(samples_with_species, named_assays) |>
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
