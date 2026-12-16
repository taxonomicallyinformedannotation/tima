#' Build mzTab-M metadata table
#'
#' Returns a complete, ontology-aligned metadata table conforming to
#' mzTab-M 2.1.0-M. Key design decisions:
#'
#' * All `id_confidence_measure[n]` entries use mzTab-M user parameters
#'   (`[, , TIMA ... score, ]`) rather than an unpublished `TIMA` CV, because no
#'   PSI-MS accession or OBO/OWL ontology exists for composite TIMA scores.
#' * `ms_level` values in the SME section use `[MS, MS:1000511, ms level, 1]`
#'   or `2`.
#' * `ms_run[1]-scan_polarity[1]` is populated with `MS:1000130` (positive) or
#'   `MS:1000129` (negative) when `polarity` is known.
#' * When `xrefs_index` contains data, additional `database[n]` blocks are
#'   emitted (n >= 2) for every unique xref prefix found in the annotation set.
#' * The TIMA repository URL is registered as `software[n]-setting[1]` for
#'   machine-readable software provenance.
#' * `colunit-small_molecule_feature` declares seconds (`UO:0000010`).
#' * `colunit-small_molecule` declares daltons (`UO:0000221`) for the neutral
#'   mass column.
#'
#' @keywords internal
#' @include mztab_parser.R write_mztab_comments.R write_mztab_format_utils.R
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
  existing_metadata = NULL,
  has_sml = TRUE,
  has_smf = TRUE
) {
  has_sme <- !is.null(sme_table) && nrow(sme_table) > 0L
  has_bio <- has_sme && ("id_confidence_measure[2]" %in% colnames(sme_table))
  has_chemo <- has_sme && ("id_confidence_measure[3]" %in% colnames(sme_table))
  has_spectral <- has_sme &&
    ("id_confidence_measure[4]" %in% colnames(sme_table))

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
    catalog = catalog,
    has_sml = has_sml,
    has_smf = has_smf,
    has_sme = has_sme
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
    catalog = catalog,
    has_sme = has_sme
  )
  meta <- .mztab_meta_add_confidence_and_units(
    meta = meta,
    has_sml = has_sml,
    has_smf = has_smf,
    has_sme = has_sme,
    has_bio = has_bio,
    has_chemo = has_chemo,
    has_spectral = has_spectral,
    catalog = catalog
  )

  # Ensure mzTab-version and mzTab-profile always lead MTD.
  ord <- unlist(meta$order, use.names = FALSE)
  lead <- intersect(c("mzTab-version", "mzTab-profile"), ord)
  ord <- c(lead, setdiff(ord, lead))
  tidytable::tidytable(
    key = ord,
    value = as.character(vapply(ord, function(k) meta$env[[k]], character(1)))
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
.mztab_meta_set <- function(meta, key, value) {
  if (is.null(value)) {
    return(meta)
  }
  if (is.null(meta$env)) {
    return(.mztab_meta_add(meta, key, value))
  }
  if (!exists(key, envir = meta$seen, inherits = FALSE)) {
    meta$seen[[key]] <- TRUE
    meta$order <- c(meta$order, key)
  }
  meta$env[[key]] <- value
  meta
}

#' @noRd
.mztab_meta_remove <- function(meta, keys) {
  if (is.null(meta$env) || length(keys) == 0L) {
    return(meta)
  }
  ord <- unlist(meta$order, use.names = FALSE)
  drop_k <- intersect(keys, ord)
  if (length(drop_k) > 0L) {
    rm(list = drop_k, envir = meta$env)
    rm(list = drop_k, envir = meta$seen)
    meta$order <- as.list(setdiff(ord, drop_k))
  }
  meta
}

#' @noRd
.mztab_meta_next_index <- function(meta, pattern) {
  if (is.null(meta$order) || length(meta$order) == 0L) {
    return(1L)
  }
  ord <- unlist(meta$order, use.names = FALSE)
  hits <- grep(pattern, ord, value = TRUE, perl = TRUE)
  if (length(hits) == 0L) {
    return(1L)
  }
  nums <- suppressWarnings(as.integer(sub(pattern, "\\1", hits, perl = TRUE)))
  nums <- nums[!is.na(nums)]
  if (length(nums) == 0L) 1L else max(nums) + 1L
}

#' @noRd
.mztab_meta_add_header_and_cv <- function(
  meta,
  mztab_id,
  title,
  description,
  publication,
  catalog,
  has_sml = TRUE,
  has_smf = TRUE,
  has_sme = TRUE
) {
  defaults <- catalog$terms$metadata_defaults
  profile <- if (has_sml && has_smf && has_sme) {
    "M+S+F+E"
  } else if (has_sml && has_smf) {
    "M+S+F"
  } else if (!has_sml && has_smf && has_sme) {
    "M+F+E"
  } else if (!has_sml && has_smf) {
    "M+F"
  } else if (has_sml) {
    "M+S"
  } else {
    "M"
  }
  meta <- .mztab_meta_remove(meta, c("mzTab-mode", "mzTab-type"))
  meta <- .mztab_meta_set(meta, "mzTab-version", defaults[["mzTab-version"]])
  meta <- .mztab_meta_set(meta, "mzTab-profile", profile)
  meta <- .mztab_meta_add(meta, "mzTab-ID", .mztab_escape(mztab_id))
  meta <- .mztab_meta_add(meta, "title", .mztab_escape(title))
  meta <- .mztab_meta_add(meta, "description", .mztab_escape(description))
  meta <- .mztab_meta_add(meta, "uri[1]", defaults[["uri[1]"]])

  ord <- if (is.null(meta$order)) {
    character(0)
  } else {
    unlist(meta$order, use.names = FALSE)
  }
  cv_label_keys <- grep("^cv\\[\\d+\\]-label$", ord, value = TRUE, perl = TRUE)
  existing_cv_labels <- if (length(cv_label_keys) > 0L) {
    vapply(
      cv_label_keys,
      function(k) as.character(meta$env[[k]]),
      character(1L)
    )
  } else {
    character(0)
  }

  needs_uo <- isTRUE(has_sml) || isTRUE(has_smf)
  has_svg <- any(grepl("^study_variable_group\\[", ord, perl = TRUE))
  needs_stato <- !has_svg || ("STATO" %in% existing_cv_labels)
  cv_registry <- Filter(
    function(entry) {
      lbl <- entry$label
      if (identical(lbl, "EDAM") || identical(lbl, "TIMA")) {
        return(FALSE)
      }
      if (identical(lbl, "UO") && !needs_uo) {
        return(FALSE)
      }
      if (identical(lbl, "STATO") && !needs_stato) {
        return(FALSE)
      }
      TRUE
    },
    catalog$terms$cv_registry
  )
  next_cv <- .mztab_meta_next_index(meta, "^cv\\[(\\d+)\\]-label$")
  for (entry in cv_registry) {
    if (entry$label %in% existing_cv_labels) {
      next
    }
    meta <- .mztab_meta_add(
      meta,
      paste0("cv[", next_cv, "]-label"),
      entry$label
    )
    meta <- .mztab_meta_add(
      meta,
      paste0("cv[", next_cv, "]-full_name"),
      entry$full_name
    )
    meta <- .mztab_meta_add(
      meta,
      paste0("cv[", next_cv, "]-version"),
      entry$version
    )
    meta <- .mztab_meta_add(meta, paste0("cv[", next_cv, "]-uri"), entry$uri)
    next_cv <- next_cv + 1L
  }

  if (!is.null(publication) && nzchar(publication) && publication != "null") {
    meta <- .mztab_meta_add(meta, "publication[1]", .mztab_escape(publication))
  }

  ord2 <- unlist(meta$order, use.names = FALSE)
  sw_keys <- grep("^software\\[(\\d+)\\]$", ord2, value = TRUE, perl = TRUE)
  existing_sw <- if (length(sw_keys) > 0L) {
    vapply(sw_keys, function(k) as.character(meta$env[[k]]), character(1L))
  } else {
    character(0)
  }
  if (!any(grepl("TIMA", existing_sw, fixed = TRUE))) {
    next_sw <- .mztab_meta_next_index(meta, "^software\\[(\\d+)\\]$")
    meta <- .mztab_meta_add(
      meta,
      paste0("software[", next_sw, "]"),
      defaults[["software[1]"]]
    )
    meta <- .mztab_meta_add(
      meta,
      paste0("software[", next_sw, "]-setting[1]"),
      defaults[["software[1]-setting[1]"]]
    )
  }
  meta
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
    next_inst <- .mztab_meta_next_index(meta, "^instrument\\[(\\d+)\\]-name$")
    meta <- .mztab_meta_add(
      meta,
      paste0("instrument[", next_inst, "]-name"),
      instrument
    )
  }
  if (is.list(contact) && length(contact) > 0L) {
    next_ct <- .mztab_meta_next_index(
      meta,
      "^contact\\[(\\d+)\\]-(name|email|affiliation)$"
    )
    if (!is.null(contact$name) && nzchar(contact$name)) {
      meta <- .mztab_meta_add(
        meta,
        paste0("contact[", next_ct, "]-name"),
        .mztab_escape(contact$name)
      )
    }
    if (!is.null(contact$email) && nzchar(contact$email)) {
      meta <- .mztab_meta_add(
        meta,
        paste0("contact[", next_ct, "]-email"),
        .mztab_escape(contact$email)
      )
    }
    if (!is.null(contact$affiliation) && nzchar(contact$affiliation)) {
      meta <- .mztab_meta_add(
        meta,
        paste0("contact[", next_ct, "]-affiliation"),
        .mztab_escape(contact$affiliation)
      )
    }
  }

  ord <- unlist(meta$order, use.names = FALSE)
  has_ms_run <- any(grepl("^ms_run\\[\\d+\\]-location$", ord, perl = TRUE))
  if (!has_ms_run) {
    meta <- .mztab_meta_add(meta, "ms_run[1]-location", ms_run_location)
    if (
      !is.null(ms_run_format) &&
        ms_run_format != "null" &&
        nzchar(ms_run_format)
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
        meta <- .mztab_meta_add(
          meta,
          "ms_run[1]-scan_polarity[1]",
          polarity_param
        )
      }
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

  has_sample <- any(grepl("^sample\\[\\d+\\]$", ord, perl = TRUE))
  if (!has_sample) {
    meta <- .mztab_meta_add(meta, "sample[1]", params$sample)
    meta <- .mztab_meta_add(
      meta,
      "sample[1]-description",
      if (
        !is.null(sample_name) && nzchar(sample_name) && sample_name != "null"
      ) {
        .mztab_escape(sample_name)
      } else {
        defaults[["sample[1]-description"]]
      }
    )
  }

  has_assay <- any(grepl("^assay\\[\\d+\\]", ord, perl = TRUE))
  if (!has_assay) {
    meta <- .mztab_meta_add(meta, "assay[1]", params$assay)
    meta <- .mztab_meta_add(meta, "assay[1]-sample_ref", "sample[1]")
    meta <- .mztab_meta_add(meta, "assay[1]-ms_run_ref", "ms_run[1]")
  }

  has_sv <- any(grepl("^study_variable\\[\\d+\\]", ord, perl = TRUE))
  if (!has_sv) {
    meta <- .mztab_meta_add(meta, "study_variable[1]", params$study_variable)
    meta <- .mztab_meta_add(meta, "study_variable[1]-assay_refs", "assay[1]")
    meta <- .mztab_meta_add(
      meta,
      "study_variable[1]-description",
      defaults[["study_variable[1]-description"]]
    )
  }

  has_svg <- any(grepl("^study_variable_group\\[\\d+\\]", ord, perl = TRUE))
  if (!has_svg) {
    ord_now <- unlist(meta$order, use.names = FALSE)
    sv_nums <- unique(grep(
      "^study_variable\\[\\d+\\]$",
      ord_now,
      value = TRUE,
      perl = TRUE
    ))
    if (length(sv_nums) == 0L) {
      sv_assay_keys <- grep(
        "^study_variable\\[(\\d+)\\]-",
        ord_now,
        value = TRUE,
        perl = TRUE
      )
      sv_nums <- unique(sub(
        "^(study_variable\\[\\d+\\])-.*$",
        "\\1",
        sv_assay_keys,
        perl = TRUE
      ))
    }
    sv_refs <- if (length(sv_nums) > 0L) {
      paste(sv_nums, collapse = "|")
    } else {
      "study_variable[1]"
    }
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
      "study_variable_group[1]-study_variable_refs",
      sv_refs
    )
  }

  meta
}

#' @noRd
.mztab_meta_add_databases <- function(
  meta,
  xrefs_index,
  catalog,
  has_sme = TRUE
) {
  if (!isTRUE(has_sme)) {
    return(meta)
  }
  defaults <- catalog$terms$metadata_defaults
  ord <- unlist(meta$order, use.names = FALSE)
  prefix_keys <- grep(
    "^database\\[\\d+\\]-prefix$",
    ord,
    value = TRUE,
    perl = TRUE
  )
  existing_prefixes <- if (length(prefix_keys) > 0L) {
    vapply(prefix_keys, function(k) as.character(meta$env[[k]]), character(1L))
  } else {
    character(0)
  }
  next_db_n <- .mztab_meta_next_index(meta, "^database\\[(\\d+)\\]$")

  if (!("IK" %in% existing_prefixes)) {
    meta <- .mztab_meta_add(
      meta,
      paste0("database[", next_db_n, "]"),
      catalog$terms$params$default_database
    )
    meta <- .mztab_meta_add(
      meta,
      paste0("database[", next_db_n, "]-prefix"),
      defaults[["database[1]-prefix"]]
    )
    meta <- .mztab_meta_add(
      meta,
      paste0("database[", next_db_n, "]-version"),
      defaults[["database[1]-version"]]
    )
    meta <- .mztab_meta_add(
      meta,
      paste0("database[", next_db_n, "]-uri"),
      defaults[["database[1]-uri"]]
    )
    existing_prefixes <- c(existing_prefixes, defaults[["database[1]-prefix"]])
    next_db_n <- next_db_n + 1L
  }

  db_prefix_info <- .mztab_xref_database_blocks(xrefs_index)
  if (length(db_prefix_info) == 0L) {
    return(meta)
  }

  for (info in db_prefix_info) {
    if (info$prefix %in% existing_prefixes) {
      next
    }
    meta <- .mztab_meta_add(
      meta,
      paste0("database[", next_db_n, "]"),
      paste0("[, , ", info$name, ", ]")
    )
    meta <- .mztab_meta_add(
      meta,
      paste0("database[", next_db_n, "]-prefix"),
      info$prefix
    )
    meta <- .mztab_meta_add(
      meta,
      paste0("database[", next_db_n, "]-version"),
      "Unknown"
    )
    meta <- .mztab_meta_add(
      meta,
      paste0("database[", next_db_n, "]-uri"),
      info$uri
    )
    existing_prefixes <- c(existing_prefixes, info$prefix)
    next_db_n <- next_db_n + 1L
  }
  meta
}

#' @noRd
.mztab_meta_add_confidence_and_units <- function(
  meta,
  has_sml = TRUE,
  has_smf = TRUE,
  has_sme = TRUE,
  has_bio = FALSE,
  has_chemo = FALSE,
  has_spectral = FALSE,
  catalog
) {
  defaults <- catalog$terms$metadata_defaults
  if (isTRUE(has_sme)) {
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
  }
  meta <- .mztab_meta_add(
    meta,
    "small_molecule-identification_reliability",
    defaults[["small_molecule-identification_reliability"]]
  )
  if (isTRUE(has_smf)) {
    meta <- .mztab_meta_add(
      meta,
      "colunit-small_molecule_feature",
      defaults[["colunit-small_molecule_feature"]]
    )
  }
  if (isTRUE(has_sml)) {
    meta <- .mztab_meta_add(
      meta,
      "colunit-small_molecule",
      defaults[["colunit-small_molecule"]]
    )
  }
  meta
}

#' Write mzTab-M metadata section
#' @keywords internal
.mztab_write_metadata <- function(con, meta) {
  if (nrow(meta) > 0L) {
    meta$value <- .mztab_escape(as.character(meta$value))
    bad <- is.na(meta$value) | meta$value == "NA" | !nzchar(meta$value)
    if (any(bad)) {
      meta$value[bad] <- "null"
    }
  }

  lines <- paste("MTD", meta$key, meta$value, sep = "\t")
  if (length(lines) > 0L) {
    .mztab_write_lines(lines, con)
  }
  .mztab_write_lines("", con)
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
  .mztab_write_lines(paste(header_vals, collapse = "\t"), con)

  # ── Data rows ──
  if (length(write_cols) == 0L) {
    .mztab_write_lines(rep.int(row_prefix, n_rows), con)
    .mztab_write_lines("", con)
    return(invisible(NULL))
  }

  chunk_size <- 50000L
  for (start_i in seq.int(1L, n_rows, by = chunk_size)) {
    end_i <- min(start_i + chunk_size - 1L, n_rows)
    idx <- start_i:end_i
    row_data <- lapply(write_cols, function(col) {
      v <- tbl[[col]][idx]
      if (is.numeric(v)) {
        return(.mztab_format_decimal(v))
      }
      # mzTab spec: tab/CR/LF would corrupt the tab-delimited row structure.
      v_chr <- .mztab_escape(if (is.character(v)) v else as.character(v))
      bad <- is.na(v_chr) | !nzchar(v_chr)
      if (any(bad)) {
        v_chr[bad] <- "null"
      }
      v_chr
    })
    rows <- do.call(paste, c(list(row_prefix), row_data, list(sep = "\t")))
    .mztab_write_lines(rows, con)
  }
  .mztab_write_lines("", con)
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
