#' Build mzTab-M metadata table
#'
#' Returns a complete, ontology-aligned metadata table. Key design decisions:
#'
#' * All `id_confidence_measure[n]` entries use the `TIMA` user-CV namespace
#'   (`TIMA:001`–`TIMA:004`).  No PSI-MS accession exists for composite
#'   metabolomics scores.
#' * `ms_level` values in the SME section use `MS:1000579` / `MS:1000580`.
#' * `ms_run[1]-scan_polarity` is populated with `MS:1000130` (positive) or
#'   `MS:1000129` (negative) when `polarity` is known.
#' * When `xrefs_index` contains data, additional `database[n]` blocks are
#'   emitted (n >= 2) for every unique xref prefix found in the annotation set.
#' * The TIMA repository URL is registered as `software[1]-setting[1]` for
#'   machine-readable software provenance.
#' * `colunit-small_molecule_feature` declares seconds (UO:0000010).
#' * `colunit-small_molecule` declares daltons (UO:0000221) for the neutral
#'   mass column.
#' * `colunit-small_molecule_evidence` documents each `id_confidence_measure`
#'   column with its TIMA CV Param.
#'
#' @keywords internal
#' @include mztab_parser.R write_mztab_comments.R
.mztab_build_metadata_table <- function(
  mztab_id,
  title,
  description,
  software_version,
  ms_run_location,
  ms_run_format = "null",
  ms_run_id_format = "null",
  polarity = NULL,
  instrument = NULL,
  sample_name = NULL,
  publication = NULL,
  contact = NULL,
  xrefs_index = NULL,
  sme_table,
  existing_metadata = NULL
) {
  has_bio <- "id_confidence_measure[2]" %in% colnames(sme_table)
  has_chemo <- "id_confidence_measure[3]" %in% colnames(sme_table)
  has_spectral <- "id_confidence_measure[4]" %in% colnames(sme_table)

  meta <- .mztab_meta_init(existing_metadata)
  software_version <- if (
    is.null(software_version) || !nzchar(as.character(software_version))
  ) {
    "unknown"
  } else {
    as.character(software_version)
  }
  catalog <- .mztab_schema_catalog(software_version)

  meta <- .mztab_meta_add_header_and_cv(
    meta = meta,
    mztab_id = mztab_id,
    title = title,
    description = description,
    publication = publication,
    catalog = catalog
  )
  meta <- .mztab_meta_add_run_and_design(
    meta = meta,
    ms_run_location = ms_run_location,
    ms_run_format = ms_run_format,
    ms_run_id_format = ms_run_id_format,
    polarity = polarity,
    instrument = instrument,
    contact = contact,
    sample_name = sample_name,
    catalog = catalog
  )
  meta <- .mztab_meta_add_databases(
    meta = meta,
    xrefs_index = xrefs_index,
    catalog = catalog
  )
  meta <- .mztab_meta_add_confidence_and_units(
    meta = meta,
    has_bio = has_bio,
    has_chemo = has_chemo,
    has_spectral = has_spectral,
    catalog = catalog
  )

  keys <- unlist(meta$order, use.names = FALSE)
  tidytable::tidytable(
    key = keys,
    value = as.character(vapply(keys, function(k) meta$env[[k]], character(1)))
  )
}

#' @noRd
.mztab_meta_init <- function(existing_metadata = NULL) {
  if (is.null(existing_metadata)) {
    return(list())
  }
  existing_df <- tidytable::as_tidytable(existing_metadata)
  if (!all(c("key", "value") %in% colnames(existing_df))) {
    return(list())
  }
  e <- new.env(parent = emptyenv())
  s <- new.env(parent = emptyenv())
  ord <- as.character(existing_df$key)
  if (length(ord) > 0L) {
    list2env(
      stats::setNames(as.list(as.character(existing_df$value)), ord),
      envir = e
    )
    list2env(
      stats::setNames(rep(list(TRUE), length(ord)), ord),
      envir = s
    )
  }
  list(env = e, seen = s, order = as.list(ord))
}

#' @noRd
.mztab_meta_add <- function(meta, key, value) {
  if (is.null(value)) {
    return(meta)
  }
  if (is.null(meta$env)) {
    meta$env <- new.env(parent = emptyenv())
    meta$seen <- new.env(parent = emptyenv())
    meta$order <- list()
  }
  if (!exists(key, envir = meta$seen, inherits = FALSE)) {
    meta$seen[[key]] <- TRUE
    meta$env[[key]] <- value
    meta$order <- c(meta$order, key)
  }
  meta
}

#' @noRd
.mztab_meta_add_header_and_cv <- function(
  meta,
  mztab_id,
  title,
  description,
  publication,
  catalog
) {
  defaults <- catalog$terms$metadata_defaults
  meta <- .mztab_meta_add(meta, "mzTab-version", defaults[["mzTab-version"]])
  meta <- .mztab_meta_add(meta, "mzTab-mode", defaults[["mzTab-mode"]])
  meta <- .mztab_meta_add(meta, "mzTab-type", defaults[["mzTab-type"]])
  meta <- .mztab_meta_add(meta, "mzTab-ID", .mztab_escape(mztab_id))
  meta <- .mztab_meta_add(meta, "title", .mztab_escape(title))
  meta <- .mztab_meta_add(meta, "description", .mztab_escape(description))
  meta <- .mztab_meta_add(meta, "uri[1]", defaults[["uri[1]"]])

  cv_registry <- catalog$terms$cv_registry
  meta <- Reduce(
    function(acc, i) {
      entry <- cv_registry[[i]]
      acc <- .mztab_meta_add(acc, paste0("cv[", i, "]-label"), entry$label)
      acc <- .mztab_meta_add(
        acc,
        paste0("cv[", i, "]-full_name"),
        entry$full_name
      )
      acc <- .mztab_meta_add(acc, paste0("cv[", i, "]-version"), entry$version)
      .mztab_meta_add(acc, paste0("cv[", i, "]-uri"), entry$uri)
    },
    seq_along(cv_registry),
    init = meta
  )

  if (!is.null(publication) && nzchar(publication) && publication != "null") {
    meta <- .mztab_meta_add(meta, "publication[1]", .mztab_escape(publication))
  }
  meta <- .mztab_meta_add(meta, "software[1]", defaults[["software[1]"]])
  .mztab_meta_add(
    meta,
    "software[1]-setting[1]",
    defaults[["software[1]-setting[1]"]]
  )
}

#' @noRd
.mztab_meta_add_run_and_design <- function(
  meta,
  ms_run_location,
  ms_run_format,
  ms_run_id_format,
  polarity,
  instrument,
  contact,
  sample_name,
  catalog
) {
  defaults <- catalog$terms$metadata_defaults
  params <- catalog$terms$params

  if (!is.null(instrument) && nzchar(instrument) && instrument != "null") {
    meta <- .mztab_meta_add(meta, "instrument[1]-name", instrument)
  }
  if (is.list(contact) && length(contact) > 0L) {
    if (!is.null(contact$name) && nzchar(contact$name)) {
      meta <- .mztab_meta_add(
        meta,
        "contact[1]-name",
        .mztab_escape(contact$name)
      )
    }
    if (!is.null(contact$email) && nzchar(contact$email)) {
      meta <- .mztab_meta_add(
        meta,
        "contact[1]-email",
        .mztab_escape(contact$email)
      )
    }
    if (!is.null(contact$affiliation) && nzchar(contact$affiliation)) {
      meta <- .mztab_meta_add(
        meta,
        "contact[1]-affiliation",
        .mztab_escape(contact$affiliation)
      )
    }
  }

  meta <- .mztab_meta_add(meta, "ms_run[1]-location", ms_run_location)
  if (
    !is.null(ms_run_format) && ms_run_format != "null" && nzchar(ms_run_format)
  ) {
    meta <- .mztab_meta_add(meta, "ms_run[1]-format", ms_run_format)
  }
  if (
    !is.null(ms_run_id_format) &&
      ms_run_id_format != "null" &&
      nzchar(ms_run_id_format)
  ) {
    meta <- .mztab_meta_add(meta, "ms_run[1]-id_format", ms_run_id_format)
  }
  if (!is.null(polarity) && nzchar(polarity) && polarity != "null") {
    polarity_param <- switch(
      tolower(polarity),
      positive = params$polarity$positive,
      negative = params$polarity$negative,
      NULL
    )
    if (!is.null(polarity_param)) {
      meta <- .mztab_meta_add(meta, "ms_run[1]-scan_polarity", polarity_param)
    }
  }

  meta <- .mztab_meta_add(
    meta,
    "quantification_method",
    params$quantification$label_free
  )
  meta <- .mztab_meta_add(
    meta,
    "small_molecule-quantification_unit",
    params$quantification$peak_area
  )
  meta <- .mztab_meta_add(
    meta,
    "small_molecule_feature-quantification_unit",
    params$quantification$peak_area
  )
  meta <- .mztab_meta_add(meta, "sample[1]", params$sample)
  meta <- .mztab_meta_add(
    meta,
    "sample[1]-description",
    if (!is.null(sample_name) && nzchar(sample_name) && sample_name != "null") {
      .mztab_escape(sample_name)
    } else {
      defaults[["sample[1]-description"]]
    }
  )
  meta <- .mztab_meta_add(meta, "assay[1]", "sample[1]")
  meta <- .mztab_meta_add(meta, "assay[1]-ms_run_ref", "ms_run[1]")
  meta <- .mztab_meta_add(
    meta,
    "assay[1]-quantification_reagent",
    params$assay_quantification_reagent
  )
  meta <- .mztab_meta_add(
    meta,
    "study_variable_group[1]",
    params$study_variable_group
  )
  meta <- .mztab_meta_add(
    meta,
    "study_variable_group[1]-description",
    defaults[["study_variable_group[1]-description"]]
  )
  meta <- .mztab_meta_add(
    meta,
    "study_variable_group[1]-type",
    defaults[["study_variable_group[1]-type"]]
  )
  meta <- .mztab_meta_add(
    meta,
    "study_variable_group[1]-datatype",
    defaults[["study_variable_group[1]-datatype"]]
  )
  meta <- .mztab_meta_add(
    meta,
    "study_variable[1]-group_ref",
    "study_variable_group[1]"
  )
  meta <- .mztab_meta_add(meta, "study_variable[1]-assay_refs", "assay[1]")
  .mztab_meta_add(
    meta,
    "study_variable[1]-description",
    defaults[["study_variable[1]-description"]]
  )
}

#' @noRd
.mztab_meta_add_databases <- function(meta, xrefs_index, catalog) {
  defaults <- catalog$terms$metadata_defaults
  meta <- .mztab_meta_add(
    meta,
    "database[1]",
    catalog$terms$params$default_database
  )
  meta <- .mztab_meta_add(
    meta,
    "database[1]-prefix",
    defaults[["database[1]-prefix"]]
  )
  meta <- .mztab_meta_add(
    meta,
    "database[1]-version",
    defaults[["database[1]-version"]]
  )
  meta <- .mztab_meta_add(
    meta,
    "database[1]-uri",
    defaults[["database[1]-uri"]]
  )

  db_prefix_info <- .mztab_xref_database_blocks(xrefs_index)
  if (length(db_prefix_info) == 0L) {
    return(meta)
  }

  existing_db_keys <- grep(
    "^database\\[(\\d+)\\]$",
    unlist(meta$order, use.names = FALSE),
    value = TRUE,
    perl = TRUE
  )
  existing_db_nums <- as.integer(
    sub("^database\\[(\\d+)\\]$", "\\1", existing_db_keys, perl = TRUE)
  )
  existing_db_nums <- existing_db_nums[!is.na(existing_db_nums)]
  next_db_n <- if (length(existing_db_nums) > 0L) {
    max(existing_db_nums) + 1L
  } else {
    2L
  }
  Reduce(
    function(acc, i) {
      db_n <- next_db_n + i - 1L
      info <- db_prefix_info[[i]]
      acc <- .mztab_meta_add(
        acc,
        paste0("database[", db_n, "]"),
        paste0("[, , ", info$name, ", ]")
      )
      acc <- .mztab_meta_add(
        acc,
        paste0("database[", db_n, "]-prefix"),
        info$prefix
      )
      acc <- .mztab_meta_add(
        acc,
        paste0("database[", db_n, "]-version"),
        "Unknown"
      )
      .mztab_meta_add(acc, paste0("database[", db_n, "]-uri"), info$uri)
    },
    seq_along(db_prefix_info),
    init = meta
  )
}

#' @noRd
.mztab_meta_add_confidence_and_units <- function(
  meta,
  has_bio,
  has_chemo,
  has_spectral,
  catalog
) {
  defaults <- catalog$terms$metadata_defaults
  meta <- .mztab_meta_add(
    meta,
    "id_confidence_measure[1]",
    defaults[["id_confidence_measure[1]"]]
  )
  if (has_bio) {
    meta <- .mztab_meta_add(
      meta,
      "id_confidence_measure[2]",
      defaults[["id_confidence_measure[2]"]]
    )
  }
  if (has_chemo) {
    meta <- .mztab_meta_add(
      meta,
      "id_confidence_measure[3]",
      defaults[["id_confidence_measure[3]"]]
    )
  }
  if (has_spectral) {
    meta <- .mztab_meta_add(
      meta,
      "id_confidence_measure[4]",
      defaults[["id_confidence_measure[4]"]]
    )
  }
  meta <- .mztab_meta_add(
    meta,
    "small_molecule-identification_reliability",
    defaults[["small_molecule-identification_reliability"]]
  )
  meta <- .mztab_meta_add(
    meta,
    "colunit-small_molecule_feature",
    defaults[["colunit-small_molecule_feature"]]
  )
  meta <- .mztab_meta_add(
    meta,
    "colunit-small_molecule",
    defaults[["colunit-small_molecule"]]
  )
  .mztab_meta_add(
    meta,
    "colunit-small_molecule_evidence",
    defaults[["colunit-small_molecule_evidence"]]
  )
}

#' Write mzTab-M metadata section
#' @keywords internal
.mztab_write_metadata <- function(con, meta) {
  if (nrow(meta) > 0L) {
    meta$value <- as.character(meta$value)
    meta$value[is.na(meta$value) | meta$value == "NA"] <- "null"
    meta$value <- .mztab_escape(meta$value)
  }

  lines <- paste("MTD", meta$key, meta$value, sep = "\t")
  if (length(lines) > 0L) {
    writeLines(lines, con)
  }
  writeLines("", con)
}

#' Write a single mzTab-M section (header + data rows)
#' @keywords internal
.mztab_write_section <- function(con, header_prefix, row_prefix, tbl) {
  n_rows <- nrow(tbl)
  if (n_rows == 0L) {
    return(invisible(NULL))
  }

  # Drop internal bookkeeping columns (feature_id) before writing
  write_cols <- setdiff(colnames(tbl), c("feature_id"))

  # ── Header line ──
  header_vals <- c(header_prefix, write_cols)
  writeLines(paste(header_vals, collapse = "\t"), con)

  # ── Data rows ──
  if (length(write_cols) == 0L) {
    writeLines(rep.int(row_prefix, n_rows), con)
    writeLines("", con)
    return(invisible(NULL))
  }

  row_data <- lapply(write_cols, function(col) {
    v <- tbl[[col]]
    if (is.numeric(v)) {
      na_v <- is.na(v)
      v_chr <- as.character(v)
      if (any(na_v)) {
        v_chr[na_v] <- "null"
      }
      return(v_chr)
    }
    v_chr <- if (is.character(v)) v else as.character(v)
    bad <- is.na(v_chr) | !nzchar(v_chr)
    if (any(bad)) {
      v_chr[bad] <- "null"
    }
    # mzTab spec: tab/CR/LF would corrupt the tab-delimited row structure.
    .mztab_escape(v_chr)
  })

  # Vectorized paste prepends row_prefix in a single pass
  rows <- do.call(paste, c(list(row_prefix), row_data, list(sep = "\t")))
  writeLines(rows, con)
  writeLines("", con)
  invisible(NULL)
}

# ── Micro-helpers ─────────────────────────────────────────────────────────────

#' Convert a source column name into an mzTab optional column name.
#' @keywords internal
.mztab_opt_colname <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x, perl = TRUE)
  x <- gsub("^_+|_+$", "", x, perl = TRUE)
  if (!nzchar(x)) {
    return("opt_global_extra")
  }
  paste0("opt_global_", x)
}
