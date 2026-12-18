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

#' Add every key/value pair of a metadata spec in order
#'
#' @description Generic loop behind the declarative metadata blocks: each
#'   entry of the named list `spec` goes through `.mztab_meta_add()` in list
#'   order, so `NULL` values are skipped and already present keys are kept.
#' @noRd
.mztab_meta_add_spec <- function(meta, spec) {
  keys <- names(spec)
  for (i in seq_along(spec)) {
    meta <- .mztab_meta_add(meta, keys[[i]], spec[[i]])
  }
  meta
}

#' Test whether an optional metadata argument carries a real value
#'
#' @description TRUE when `x` is not `NULL`, not empty and not the literal
#'   `"null"` placeholder.
#' @noRd
.mztab_meta_is_set <- function(x) {
  !is.null(x) && nzchar(x) && x != "null"
}

#' Pick a metadata value only when an optional argument is set
#'
#' @description Returns `value` (lazily evaluated, defaults to `x`) when
#'   `.mztab_meta_is_set(x)`, otherwise `otherwise`; a `NULL` result makes
#'   `.mztab_meta_add_spec()` skip the key.
#' @noRd
.mztab_meta_if_set <- function(x, value = x, otherwise = NULL) {
  if (.mztab_meta_is_set(x)) value else otherwise
}

#' Choose the mzTab-M profile from the sections present
#'
#' @description Lookup table keyed by `has_sml has_smf has_sme`; the evidence
#'   section (`E`) is only advertised together with features (`F`).
#' @noRd
.mztab_meta_profile <- function(has_sml, has_smf, has_sme) {
  profiles <- c(
    "TRUE TRUE TRUE" = "M+S+F+E",
    "TRUE TRUE FALSE" = "M+S+F",
    "FALSE TRUE TRUE" = "M+F+E",
    "FALSE TRUE FALSE" = "M+F",
    "TRUE FALSE TRUE" = "M+S",
    "TRUE FALSE FALSE" = "M+S",
    "FALSE FALSE TRUE" = "M",
    "FALSE FALSE FALSE" = "M"
  )
  profiles[[paste(has_sml, has_smf, has_sme)]]
}

#' Collect the values of the metadata keys matching a pattern
#'
#' @description Returns a character vector named by key, in metadata order,
#'   or `character(0)` when no key matches.
#' @noRd
.mztab_meta_values_matching <- function(meta, pattern) {
  ord <- unlist(meta$order, use.names = FALSE)
  keys <- grep(pattern, ord, value = TRUE, perl = TRUE)
  if (length(keys) == 0L) {
    return(character(0))
  }
  vapply(keys, function(k) as.character(meta$env[[k]]), character(1L))
}

#' Build the spec of one indexed metadata block
#'
#' @description Names each entry of `fields` as `prefix[n]<suffix>`, where
#'   the suffix is the entry name (e.g. `"-label"`, or `""` for the bare key).
#' @noRd
.mztab_meta_indexed_spec <- function(prefix, n, fields) {
  stats::setNames(fields, paste0(prefix, "[", n, "]", names(fields)))
}

#' Decide whether a CV registry entry is wanted
#'
#' @description `rules` is a named logical rule table (label -> keep); labels
#'   without a rule are always kept.
#' @noRd
.mztab_meta_cv_wanted <- function(label, rules) {
  if (label %in% names(rules)) rules[[label]] else TRUE
}

#' Register the controlled vocabularies used by the file
#'
#' @description Filters the catalog CV registry through a rule table (EDAM
#'   and TIMA never; UO only with SML/SMF; STATO unless a study variable group
#'   exists without it) and appends a `cv[n]` block for each label not yet
#'   declared.
#' @noRd
.mztab_meta_add_cv <- function(meta, cv_registry, has_sml, has_smf) {
  ord <- unlist(meta$order, use.names = FALSE)
  existing_cv_labels <- .mztab_meta_values_matching(
    meta,
    "^cv\\[\\d+\\]-label$"
  )
  has_svg <- any(grepl("^study_variable_group\\[", ord, perl = TRUE))
  rules <- c(
    EDAM = FALSE,
    TIMA = FALSE,
    UO = isTRUE(has_sml) || isTRUE(has_smf),
    STATO = !has_svg || ("STATO" %in% existing_cv_labels)
  )
  cv_registry <- Filter(
    function(entry) .mztab_meta_cv_wanted(entry$label, rules),
    cv_registry
  )
  next_cv <- .mztab_meta_next_index(meta, "^cv\\[(\\d+)\\]-label$")
  for (entry in cv_registry) {
    if (entry$label %in% existing_cv_labels) {
      next
    }
    fields <- list(
      "-label" = entry$label,
      "-full_name" = entry$full_name,
      "-version" = entry$version,
      "-uri" = entry$uri
    )
    meta <- .mztab_meta_add_spec(
      meta,
      .mztab_meta_indexed_spec("cv", next_cv, fields)
    )
    next_cv <- next_cv + 1L
  }
  meta
}

#' Register TIMA as software unless already declared
#'
#' @description Adds `software[n]` and `software[n]-setting[1]` from the
#'   catalog defaults when no existing `software[n]` value mentions TIMA.
#' @noRd
.mztab_meta_add_software <- function(meta, defaults) {
  existing_sw <- .mztab_meta_values_matching(meta, "^software\\[(\\d+)\\]$")
  if (any(grepl("TIMA", existing_sw, fixed = TRUE))) {
    return(meta)
  }
  next_sw <- .mztab_meta_next_index(meta, "^software\\[(\\d+)\\]$")
  fields <- stats::setNames(
    list(defaults[["software[1]"]], defaults[["software[1]-setting[1]"]]),
    c("", "-setting[1]")
  )
  .mztab_meta_add_spec(
    meta,
    .mztab_meta_indexed_spec("software", next_sw, fields)
  )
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
  profile <- .mztab_meta_profile(has_sml, has_smf, has_sme)
  meta <- .mztab_meta_remove(meta, c("mzTab-mode", "mzTab-type"))
  meta <- .mztab_meta_set(meta, "mzTab-version", defaults[["mzTab-version"]])
  meta <- .mztab_meta_set(meta, "mzTab-profile", profile)
  meta <- .mztab_meta_add_spec(
    meta,
    list(
      "mzTab-ID" = .mztab_escape(mztab_id),
      "title" = .mztab_escape(title),
      "description" = .mztab_escape(description),
      "uri[1]" = defaults[["uri[1]"]]
    )
  )
  meta <- .mztab_meta_add_cv(meta, catalog$terms$cv_registry, has_sml, has_smf)
  meta <- .mztab_meta_add_spec(
    meta,
    list(
      "publication[1]" = .mztab_meta_if_set(
        publication,
        .mztab_escape(publication)
      )
    )
  )
  .mztab_meta_add_software(meta, defaults)
}

#' Build the spec of the next contact block
#'
#' @description Keeps the `name`, `email` and `affiliation` fields of
#'   `contact` that are non-empty (escaped) under the next free
#'   `contact[n]` index.
#' @noRd
.mztab_meta_contact_spec <- function(meta, contact) {
  next_ct <- .mztab_meta_next_index(
    meta,
    "^contact\\[(\\d+)\\]-(name|email|affiliation)$"
  )
  values <- list(
    name = contact$name,
    email = contact$email,
    affiliation = contact$affiliation
  )
  spec <- list()
  for (field in names(values)) {
    v <- values[[field]]
    if (!is.null(v) && nzchar(v)) {
      spec[[paste0("contact[", next_ct, "]-", field)]] <- .mztab_escape(v)
    }
  }
  spec
}

#' Reference the declared study variables from the default group
#'
#' @description Joins the bare `study_variable[n]` keys (or, failing that,
#'   the `study_variable[n]` prefixes of their attribute keys) with `|`;
#'   falls back to `"study_variable[1]"`.
#' @noRd
.mztab_meta_sv_refs <- function(meta) {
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
  if (length(sv_nums) > 0L) {
    paste(sv_nums, collapse = "|")
  } else {
    "study_variable[1]"
  }
}

#' Declare the run-level metadata blocks
#'
#' @description Returns the ordered instrument, contact, MS run and
#'   quantification blocks applied by `.mztab_meta_add_run_and_design()`.
#'   Each block has an optional `when` condition, an optional `unless` key
#'   pattern (skip the block when the incoming metadata already has such a
#'   key) and a `spec(meta)` function returning the named key/value list to
#'   add.
#' @noRd
.mztab_meta_run_blocks <- function(
  ms_run_location,
  ms_run_format,
  ms_run_id_format,
  polarity,
  instrument,
  contact,
  catalog
) {
  params <- catalog$terms$params
  list(
    list(
      when = .mztab_meta_is_set(instrument),
      spec = function(meta) {
        n <- .mztab_meta_next_index(meta, "^instrument\\[(\\d+)\\]-name$")
        stats::setNames(list(instrument), paste0("instrument[", n, "]-name"))
      }
    ),
    list(
      when = is.list(contact) && length(contact) > 0L,
      spec = function(meta) .mztab_meta_contact_spec(meta, contact)
    ),
    list(
      unless = "^ms_run\\[\\d+\\]-location$",
      spec = function(meta) {
        list(
          "ms_run[1]-location" = ms_run_location,
          "ms_run[1]-format" = .mztab_meta_if_set(ms_run_format),
          "ms_run[1]-id_format" = .mztab_meta_if_set(ms_run_id_format),
          "ms_run[1]-scan_polarity[1]" = .mztab_meta_if_set(
            polarity,
            switch(
              tolower(polarity),
              positive = params$polarity$positive,
              negative = params$polarity$negative,
              NULL
            )
          )
        )
      }
    ),
    list(
      spec = function(meta) {
        list(
          "quantification_method" = params$quantification$label_free,
          "small_molecule-quantification_unit" = params$quantification$peak_area,
          "small_molecule_feature-quantification_unit" = params$quantification$peak_area
        )
      }
    )
  )
}

#' Declare the default study design metadata blocks
#'
#' @description Sample, assay, study variable and study variable group blocks
#'   (same block shape as `.mztab_meta_run_blocks()`), each skipped
#'   when the incoming metadata already declares that element.
#' @noRd
.mztab_meta_study_design_blocks <- function(sample_name, catalog) {
  defaults <- catalog$terms$metadata_defaults
  params <- catalog$terms$params
  list(
    list(
      unless = "^sample\\[\\d+\\]$",
      spec = function(meta) {
        list(
          "sample[1]" = params$sample,
          "sample[1]-description" = .mztab_meta_if_set(
            sample_name,
            .mztab_escape(sample_name),
            defaults[["sample[1]-description"]]
          )
        )
      }
    ),
    list(
      unless = "^assay\\[\\d+\\]",
      spec = function(meta) {
        list(
          "assay[1]" = params$assay,
          "assay[1]-sample_ref" = "sample[1]",
          "assay[1]-ms_run_ref" = "ms_run[1]"
        )
      }
    ),
    list(
      unless = "^study_variable\\[\\d+\\]",
      spec = function(meta) {
        list(
          "study_variable[1]" = params$study_variable,
          "study_variable[1]-assay_refs" = "assay[1]",
          "study_variable[1]-description" = defaults[[
            "study_variable[1]-description"
          ]]
        )
      }
    ),
    list(
      unless = "^study_variable_group\\[\\d+\\]",
      spec = function(meta) {
        sv_refs <- .mztab_meta_sv_refs(meta)
        list(
          "study_variable_group[1]" = params$study_variable_group,
          "study_variable_group[1]-description" = defaults[[
            "study_variable_group[1]-description"
          ]],
          "study_variable_group[1]-type" = defaults[[
            "study_variable_group[1]-type"
          ]],
          "study_variable_group[1]-datatype" = defaults[[
            "study_variable_group[1]-datatype"
          ]],
          "study_variable_group[1]-study_variable_refs" = sv_refs
        )
      }
    )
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
  blocks <- c(
    .mztab_meta_run_blocks(
      ms_run_location = ms_run_location,
      ms_run_format = ms_run_format,
      ms_run_id_format = ms_run_id_format,
      polarity = polarity,
      instrument = instrument,
      contact = contact,
      catalog = catalog
    ),
    .mztab_meta_study_design_blocks(sample_name, catalog)
  )
  # Presence guards look at the incoming keys only (instrument and contact
  # keys never match them, so this equals checking after those two blocks).
  ord <- unlist(meta$order, use.names = FALSE)
  for (block in blocks) {
    absent <- is.null(block$unless) ||
      !any(grepl(block$unless, ord, perl = TRUE))
    if ((is.null(block$when) || block$when) && absent) {
      meta <- .mztab_meta_add_spec(meta, block$spec(meta))
    }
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
