#' @title Write TIMA results as mzTab-M
#'
#' @description Exports TIMA weighted-annotation results to mzTab-M 2.1.0
#' plain-text format.  The output contains:
#'
#' * **MTD** – metadata (software, database, instrument, evidence measures,
#'   ms_run, sample, assay, study_variable).
#' * **SMF** – one row per chromatographic feature (feature_id, m/z, RT).
#' * **SME** – one row per identification evidence (candidate annotation).
#' * **SML** – one row per annotated feature with its candidates, linking the
#'   associated SMF and SME rows. Features of the same compound are not merged.
#'
#' @details
#' The profile follows from the sections written: `M+S+F+E` for annotated
#' features.  TIMA does not quantify, so the abundances it adds are `null`, and
#' so are the fields without TIMA equivalent. The specification does not allow
#' `null` for `charge`, but it is written for features, as their candidates can
#' have different adducts, and for evidence rows of unknown adduct (a match to a
#' library spectrum without adduct).
#'
#' TIMA columns are mapped to canonical mzTab fields where a direct
#' equivalent exists; only truly unmapped columns fall back to
#' `opt_global_*` to keep downstream consumers happy:
#'
#' * **SME section** – candidate-level columns with no canonical field
#'   (e.g. SIRIUS subscores, similarity forward/reverse, m/z error)
#'   become `opt_global_*`.  Feature-level columns are **not** repeated
#'   here; they belong to the SMF section.
#' * **SMF section** – all `feature_*` columns beyond `feature_mz` and
#'   `feature_rt` (spectrum entropy, spectrum peaks, predicted taxonomy
#'   class/NPC scores …) are exported as `opt_global_*` in the SMF row,
#'   making them available without polluting SME.
#'
#' ## mzTab-M reliability mapping
#'
#' Reliability uses the compound identification confidence levels of
#' `MS:1002896` and follows the kind of evidence behind the best candidate,
#' not its score. No reference standard is measured, so levels 0 and 1 are
#' never assigned:
#'
#' * **2** - match to a spectral library
#' * **3** - most likely structure: exact mass search or in-silico prediction
#'   (SIRIUS, or a library whose name marks it as in silico, such as ISDB)
#' * **4** - no structure
#'
#' ## id_confidence_measure columns
#'
#' Four TIMA-specific evidence measures are exported as
#' `id_confidence_measure[1..4]` in the MTD section and as additional
#' columns in the SME section.  All use mzTab-M user parameters (`[, , name, ]`)
#' because no PSI-MS accession or external OBO/OWL CV exists for these
#' composite scores:
#'
#' * `[1]` – `score_weighted_chemo` (`TIMA combined annotation score`)
#' * `[2]` – `score_biological` (`TIMA biological (taxonomic context) score`)
#' * `[3]` – `score_chemical` (`TIMA chemical (structural consistency) score`)
#' * `[4]` – `candidate_score_similarity` (`TIMA spectral similarity score`;
#'   omitted when no spectral evidence is present)
#'
#' When `base_mztab` already defines other measures under these numbers, those
#' of TIMA take the next free ones. When it grades reliability on another scale,
#' the reliability of the rows added by TIMA is `null`.
#'
#' ## Ontology alignment
#'
#' * `ms_level` uses PSI-MS accession `MS:1000511` (`ms level` 1 or 2).
#' * `scan_polarity[1]` uses `MS:1000130` (positive) and `MS:1000129`
#'   (negative) when `polarity` is supplied.
#' * `retention_time_in_seconds` is declared in
#'   `colunit-small_molecule_feature` with UO accession `UO:0000010`.
#' * `theoretical_neutral_mass` is declared with `UO:0000221` (dalton).
#' * `spectra_ref` gives the run only (`ms_run[1]`): the results do not say
#'   which spectrum of the run was matched. The identifier of the matched
#'   library spectrum is in `opt_global_candidate_spectrum_id`.
#' * `instrument[1]` is populated from the `instrument` parameter using a
#'   PSI-MS CV Param when provided.
#' * `quantification_method` is set to
#'   `[MS, MS:1001834, LC-MS label-free quantitation analysis, ]` for
#'   untargeted metabolomics (per PSI-MS ontology).
#' * `sample[1]` defaults to `"TIMA_sample_1"`; description can be overridden
#'   via the `sample_name` parameter.
#' * `publication[1]` is written when `publication` is supplied, with the
#'   qualifier of the mzTab-M specification (`doi:`, `pubmed:` or `uri:`).
#' * The software entry includes the TIMA repository URL as a
#'   `software[1]-setting` for machine-readable provenance.
#'
#' @include calculate_mass_of_m.R
#' @include export_params.R
#' @include get_params.R
#' @include mztab_parser.R
#' @include safe_fread.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include create_dir.R
#' @include validations_params.R
#'
#' @param input `character` Path to the full or filtered TIMA results file
#'   produced by `weight_annotations()`. The mini file cannot be exported.
#' @param output `character` File name of the mzTab-M file (`.mztab` extension
#'   recommended).  The file is written next to `input`: a directory in
#'   `output` is ignored.
#' @param ms_run_location `character` URI/path to the originating raw data
#'   file (used in `MTD ms_run[1]-location`).  Defaults to `"null"`.
#' @param ms_run_format `character` CV Param string for the raw file format,
#'   e.g. `"[MS, MS:1000584, mzML file, ]"`.  Defaults to `"null"` when not
#'   known.
#' @param ms_run_id_format `character` CV Param string for the spectrum
#'   native-ID format, e.g.
#'   `"[MS, MS:1000776, scan number only nativeID format, ]"`.  Defaults to
#'   `"null"`.
#' @param polarity `character | NULL` Scan polarity of the MS run.  One of
#'   `"positive"`, `"negative"`, or `NULL`/`"null"` (unknown / data-dependent).
#'   Used to populate `ms_run[1]-scan_polarity` with the correct PSI-MS CV term
#'   (`MS:1000130` positive, `MS:1000129` negative).
#' @param instrument `character | NULL` CV Param string for the mass spectrometer
#'   model, e.g. `"[MS, MS:1001742, LTQ Orbitrap Velos, ]"`.  When `NULL`
#'   the `instrument[1]` block is omitted.
#' @param sample_name `character | NULL` Free-text sample name written to
#'   `sample[1]-description`.  When `NULL`, a generic metabolomics description
#'   is used.
#' @param publication `character | NULL` Bibliographic reference for the study
#'   (DOI, PubMed identifier, or the URL of either).  When provided, emitted as
#'   `MTD publication[1]`.
#' @param title `character` Free-text study title written to `MTD title`.
#' @param description `character` Free-text experiment description written to
#'   `MTD description`.
#' @param software_version `character` Version string for the software entry.
#'   Defaults to the installed TIMA package version.
#' @param contact `list | NULL` Optional contact information list with fields
#'   `name`, `email`, and optionally `affiliation`.  When supplied, the
#'   corresponding `MTD contact[1]-*` lines are emitted.
#' @param xrefs_file `character | NULL` Optional path to a cross-references TSV
#'   produced by [get_compounds_xrefs()].  When provided, the `uri` fields in
#'   SME/SML are enriched with external database URLs (Wikidata preferred), and
#'   additional `MTD database[n]` blocks are registered for each unique xref
#'   prefix found in the data.
#' @param edges_file `character | NULL` Optional path to an edge table (for
#'   example from `data/interim`). When provided, all edge rows are embedded in
#'   the mzTab text export as `COM` extension lines (`TIMA edges`) so graph
#'   information lives in the same artifact.
#' @param base_mztab `character | NULL` Optional existing mzTab-M file to
#'   complement. Existing SML/SMF/SME rows are preserved and new TIMA rows are
#'   appended without duplication. Non-managed lines/sections are passed through
#'   unchanged. Annotations that only a previous TIMA run gave stay in the file:
#'   start again from the original file to replace them.
#'
#' @return Character path to the written mzTab-M file (invisibly).
#'
#' @family annotation
#' @concept EDAM:operation_0335 Formatting
#' @concept EDAM:format_3681 mzTab
#' @export
#'
#' @examples
#' \dontrun{
#' write_mztab(
#'   input  = "annotations.tsv",
#'   output = "annotations.mztab"
#' )
#' }
write_mztab <- function(
  input = NULL,
  output = NULL,
  ms_run_location = "null",
  ms_run_format = "null",
  ms_run_id_format = "null",
  polarity = NULL,
  instrument = NULL,
  sample_name = NULL,
  publication = NULL,
  title = "TIMA annotation results",
  description = paste0(
    "Annotation results produced by Taxonomically Informed ",
    "Metabolomics Annotation (TIMA)."
  ),
  software_version = as.character(utils::packageVersion("tima")),
  contact = NULL,
  xrefs_file = NULL,
  edges_file = NULL,
  base_mztab = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "write_mztab",
    paths = list(
      input = c("files", "annotations", "processed"),
      output = c("files", "output", "mztab")
    )
  )
  p <- .write_mztab_coerce_params(list(
    input = input,
    output = output,
    ms_run_location = ms_run_location,
    ms_run_format = ms_run_format,
    ms_run_id_format = ms_run_id_format,
    polarity = polarity,
    instrument = instrument,
    sample_name = sample_name,
    publication = publication,
    title = title,
    description = description,
    software_version = software_version,
    xrefs_file = xrefs_file,
    edges_file = edges_file,
    base_mztab = base_mztab
  ))
  .write_mztab_validate_params(p)

  # Keep exports beside the annotation input while preserving the requested
  # filename; this avoids writing mzTab to a different pipeline directory.
  output <- file.path(dirname(p$input), basename(p$output))

  p["polarity"] <- list(.write_mztab_normalize_polarity(p$polarity))
  p["base_mztab"] <- list(
    .write_mztab_resolve_base(p$base_mztab, step_params)
  )
  export_params(parameters = p, step = "write_mztab")

  # Resolve xrefs index (connectivity-layer InChIKey only → list of prefix+id rows)
  xrefs_index <- .mztab_build_xrefs_index(p$xrefs_file)

  ctx <- log_operation(
    "write_mztab",
    input = basename(p$input),
    output = basename(output)
  )

  results <- .write_mztab_read_results(p$input)

  base <- if (is.null(p$base_mztab)) NULL else .mztab_read_base(p$base_mztab)
  passthrough_lines <- if (is.null(base)) character(0) else base$passthrough

  tables <- .write_mztab_build_tables(
    results = results,
    xrefs_index = xrefs_index,
    base = base
  )

  metadata_table <- .write_mztab_metadata(
    p = p,
    output = output,
    contact = contact,
    xrefs_index = xrefs_index,
    tables = tables,
    base = base
  )

  n_sml <- nrow(tables$sml)
  n_smf <- nrow(tables$smf)
  n_sme <- nrow(tables$sme)

  .write_mztab_export(
    output = output,
    results = results,
    metadata_table = metadata_table,
    tables = tables,
    passthrough_lines = passthrough_lines,
    edges_file = p$edges_file
  )

  log_complete(
    ctx,
    n_sml = n_sml,
    n_smf = n_smf,
    n_sme = n_sme
  )

  invisible(output)
}

#' Coerce a scalar character parameter to length one
#'
#' @description Some parameter files may accidentally provide character
#'   vectors for fields that are semantically scalar. Coerce
#'   deterministically to a length-1 value, warning when values are dropped.
#'   Non-character values are returned unchanged.
#'
#' @param x Parameter value.
#' @param param_name `character` Parameter name used in the warning.
#' @param allow_null `logical` Return `NULL` for zero-length input when `TRUE`.
#'
#' @return The (first) value, `NULL`, or `x` unchanged.
#' @noRd
.write_mztab_scalar_chr <- function(x, param_name, allow_null = TRUE) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is.character(x)) {
    return(x)
  }
  if (length(x) == 0L) {
    return(if (allow_null) NULL else x)
  }
  if (length(x) > 1L) {
    log_warn(
      "Parameter '%s' received %d values; using the first one",
      param_name,
      length(x)
    )
  }
  x[[1L]]
}

#' Coerce all scalar character parameters of write_mztab
#'
#' @description Applies `.write_mztab_scalar_chr()` to every entry of `params`
#'   in order. `input`, `output`, `title`, `description` and
#'   `software_version` are not nullable; the others are.
#'
#' @param params Named `list` of parameter values (entries may be `NULL`).
#'
#' @return Named `list` with the same names, `NULL` entries kept.
#' @noRd
.write_mztab_coerce_params <- function(params) {
  not_null <- c("input", "output", "title", "description", "software_version")
  for (nm in names(params)) {
    params[nm] <- list(.write_mztab_scalar_chr(
      params[[nm]],
      nm,
      allow_null = !nm %in% not_null
    ))
  }
  params
}

#' Validate the coerced write_mztab parameters
#'
#' @description Checks `input` (character, existing file), `output`
#'   (character) and the optional `instrument`, `sample_name`, `publication`
#'   and `edges_file` (existing file) parameters. Errors on failure.
#'
#' @param p Named `list` from `.write_mztab_coerce_params()`.
#'
#' @return `NULL`, invisibly.
#' @noRd
.write_mztab_validate_params <- function(p) {
  validate_character(p$input, param_name = "input")
  validate_file_exists(
    p$input,
    file_type = "TIMA results file",
    param_name = "input"
  )
  validate_character(p$output, param_name = "output")

  for (nm in c("instrument", "sample_name", "publication")) {
    if (!is.null(p[[nm]])) {
      validate_character(p[[nm]], param_name = nm)
    }
  }
  if (!is.null(p$edges_file)) {
    validate_character(p$edges_file, param_name = "edges_file")
    validate_file_exists(
      p$edges_file,
      file_type = "edge table",
      param_name = "edges_file"
    )
  }
  invisible(NULL)
}

#' Normalise a polarity value
#'
#' @description Maps `polarity` to `NULL`, `"positive"` or `"negative"`.
#'   `NULL`, `NA`, `""` and `"null"` mean unknown; `"pos"`/`"neg"` are
#'   expanded; other values warn and become `NULL`.
#'
#' @param polarity `character | NULL` Raw polarity.
#'
#' @return `NULL`, `"positive"` or `"negative"`.
#' @noRd
.write_mztab_normalize_polarity <- function(polarity) {
  if (
    is.null(polarity) ||
      is.na(polarity) ||
      !nzchar(polarity) ||
      polarity == "null"
  ) {
    return(NULL)
  }
  polarity <- tolower(trimws(polarity))
  if (!polarity %in% c("positive", "negative", "pos", "neg")) {
    log_warn(
      "Unrecognized polarity '%s'; treating as unknown",
      polarity
    )
    return(NULL)
  }
  switch(polarity, pos = "positive", neg = "negative", polarity)
}

#' Resolve and validate the base mzTab-M file
#'
#' @description When `base_mztab` is `NULL`, falls back to
#'   `files$mztab$raw` from `step_params`, or from [get_params()] when it is
#'   not there (`NULL` on error). A non-`NULL` result must be an existing file.
#'
#' @param base_mztab `character | NULL` User-supplied base file.
#' @param step_params `list` Resolved step parameters.
#'
#' @return `character | NULL` Path to the base mzTab-M file.
#' @noRd
.write_mztab_resolve_base <- function(base_mztab, step_params) {
  if (is.null(base_mztab)) {
    base_mztab <- if ("mztab" %in% names(step_params$files)) {
      step_params$files$mztab$raw
    } else {
      tryCatch(
        get_params(step = "write_mztab")$files$mztab$raw,
        error = function(e) {
          rm(e)
          NULL
        }
      )
    }
  }
  if (!is.null(base_mztab)) {
    validate_character(base_mztab, param_name = "base_mztab")
    validate_file_exists(
      base_mztab,
      file_type = "mzTab-M file",
      param_name = "base_mztab"
    )
  }
  base_mztab
}

#' Read the TIMA results table for mzTab-M export
#'
#' @description Reads `input` as all-character columns, replaces an empty
#'   table with a minimal skeleton (with a warning), and expands summarized
#'   (pipe-separated) rows to one row per candidate.
#'
#' @param input `character` Path to the TIMA results file.
#'
#' @return Data frame with one row per feature x candidate pair.
#' @noRd
.write_mztab_read_results <- function(input) {
  results <- safe_fread(
    file = input,
    file_type = "mztab export input",
    na.strings = c("", "NA", "null", "NULL"),
    colClasses = "character"
  )

  if (nrow(results) == 0L) {
    log_warn("TIMA results table is empty; writing a minimal skeleton mzTab-M")
    results <- tidytable::tidytable(
      feature_id = character(0),
      feature_mz = character(0),
      feature_rt = character(0)
    )
  }

  if ("mz" %in% names(results) && !"feature_mz" %in% names(results)) {
    stop(
      "The mini results cannot be exported to mzTab-M. ",
      "Use the full or the filtered results: ",
      input,
      call. = FALSE
    )
  }

  # Each row in `results` is one feature × candidate pair.
  # Detect "summarized" form (pipe-separated multi-values) by checking
  # whether score_weighted_chemo contains "|" characters – if so, we expand to one
  # row per candidate so mzTab-M has one SME per evidence item.
  .mztab_expand_summarized(results)
}

#' Build the SML, SMF and SME tables
#'
#' @description Builds the three mzTab-M tables from `results`, merges them
#'   with the base file tables when `base` is given, and refreshes the SMF to
#'   SME evidence links.
#'
#' @param results Expanded TIMA results.
#' @param xrefs_index Cross-reference index (or `NULL`).
#' @param base `list | NULL` Parsed base mzTab-M from `.mztab_read_base()`.
#'
#' @return `list(sml, smf, sme)`.
#' @noRd
.write_mztab_build_tables <- function(results, xrefs_index, base) {
  smf_table <- .mztab_build_smf(results)
  sme_table <- .mztab_build_sme(
    results,
    smf_table,
    xrefs_index
  )
  sml_table <- .mztab_build_sml(results, smf_table, sme_table)

  if (!is.null(base)) {
    merged <- .mztab_merge_tables(
      base = base,
      sml_new = sml_table,
      smf_new = smf_table,
      sme_new = sme_table
    )
    sml_table <- merged$sml
    smf_table <- merged$smf
    sme_table <- merged$sme
  }

  # Keep SMF -> SME evidence links explicit in the exported table.
  smf_table <- .mztab_refresh_smf_sme_refs(smf = smf_table, sme = sme_table)
  # SMF_ID is a running number: the feature identifier is kept beside it
  if ("opt_global_feature_id" %in% names(smf_table)) {
    from_base <- .mztab_norm_scalar(smf_table$feature_id) == "null"
    smf_table$feature_id[from_base] <-
      smf_table$opt_global_feature_id[from_base]
  }
  feature_ids <- .mztab_smf_feature_ids(smf_table, column = "feature_id")
  known <- .mztab_norm_scalar(smf_table$feature_id)
  if (any(known != "null" & known != feature_ids)) {
    log_warn(
      paste(
        "The base mzTab-M file and the results use the same identifiers for",
        "different features. All features of the output are identified by SMF_ID,",
        "except in its edge lines"
      )
    )
  }
  smf_table$opt_global_feature_id <- feature_ids
  list(sml = sml_table, smf = smf_table, sme = sme_table)
}

#' Build the MTD metadata table
#'
#' @description Thin wrapper around `.mztab_build_metadata_table()` that
#'   takes the coerced parameters, the built tables and the base file.
#'
#' @param p Named `list` of coerced parameters (with normalised polarity).
#' @param output `character` Destination path (gives the mzTab ID).
#' @param contact `list | NULL` Contact information.
#' @param xrefs_index Cross-reference index (or `NULL`).
#' @param tables `list(sml, smf, sme)` from `.write_mztab_build_tables()`.
#' @param base `list | NULL` Parsed base mzTab-M.
#'
#' @return Metadata table.
#' @noRd
.write_mztab_metadata <- function(
  p,
  output,
  contact,
  xrefs_index,
  tables,
  base
) {
  .mztab_build_metadata_table(
    mztab_id = tools::file_path_sans_ext(basename(output)),
    title = p$title,
    description = p$description,
    software_version = p$software_version,
    ms_run_location = p$ms_run_location,
    ms_run_format = p$ms_run_format,
    ms_run_id_format = p$ms_run_id_format,
    polarity = p$polarity,
    instrument = p$instrument,
    sample_name = p$sample_name,
    publication = p$publication,
    contact = contact,
    xrefs_index = xrefs_index,
    sme_table = tables$sme,
    existing_metadata = if (is.null(base)) {
      NULL
    } else {
      base$metadata
    },
    has_sml = nrow(tables$sml) > 0L,
    has_smf = nrow(tables$smf) > 0L
  )
}

#' Export the mzTab-M tables as JSON or text
#'
#' @description Writes JSON when `output` has a JSON extension, otherwise
#'   the tab-separated mzTab-M text via `.write_mztab_write_text()`.
#'
#' @inheritParams .write_mztab_write_text
#'
#' @return `NULL`, invisibly.
#' @noRd
.write_mztab_export <- function(
  output,
  results,
  metadata_table,
  tables,
  passthrough_lines,
  edges_file
) {
  if (.mztab_is_json_path(output)) {
    .mztab_write_json(
      file = output,
      metadata = metadata_table,
      sml_table = tables$sml,
      smf_table = tables$smf,
      sme_table = tables$sme,
      edges_file = edges_file
    )
  } else {
    .write_mztab_write_text(
      output = output,
      results = results,
      metadata_table = metadata_table,
      tables = tables,
      passthrough_lines = passthrough_lines,
      edges_file = edges_file
    )
  }
  invisible(NULL)
}

#' Write the mzTab-M text file
#'
#' @description Writes MTD, SML, SMF and SME sections, then passthrough
#'   lines from the base file, export and ambiguity `COM` lines (unless
#'   already passed through) and the edge `COM` lines.
#'
#' @param output `character` Destination path.
#' @param results Expanded TIMA results (for the `COM` lines).
#' @param metadata_table Metadata from `.mztab_build_metadata_table()`.
#' @param tables `list(sml, smf, sme)` from `.write_mztab_build_tables()`.
#' @param passthrough_lines `character` Unmanaged base lines.
#' @param edges_file `character | NULL` Optional edge table.
#'
#' @return `NULL`, invisibly.
#' @noRd
#'
#' @keywords internal
.mztab_mark_utf8 <- function(x) {
  x <- if (is.character(x)) x else as.character(x)
  if (length(x) == 0L) {
    return(x)
  }
  u_orig <- unique(x)
  u <- u_orig
  is_lat1 <- !is.na(u) & Encoding(u) == "latin1"
  if (any(is_lat1)) {
    u[is_lat1] <- enc2utf8(u[is_lat1])
  }
  is_unk <- !is.na(u) &
    Encoding(u) == "unknown" &
    grepl("[^\x01-\x7f]", u, useBytes = TRUE)
  if (any(is_unk)) {
    Encoding(u[is_unk]) <- "UTF-8"
  }
  if (any(is_lat1) || any(is_unk)) {
    return(u[fastmatch::fmatch(x, u_orig)])
  }
  x
}

#' Prepare an mzTab table for `mztabm::write_mztab_file()`
#' @noRd
.mztab_prepare_df_for_write <- function(tbl) {
  if (is.null(tbl) || !is.data.frame(tbl) || nrow(tbl) == 0L) {
    return(NULL)
  }
  write_cols <- setdiff(colnames(tbl), c("feature_id"))
  if (length(write_cols) == 0L) {
    return(NULL)
  }
  out <- lapply(write_cols, function(col) {
    v <- tbl[[col]]
    if (is.integer(v)) {
      return(v)
    }
    if (is.numeric(v)) {
      return(round(as.double(v), 6L))
    }
    v_chr <- .mztab_mark_utf8(v)
    bad <- is.na(v_chr) | !nzchar(v_chr)
    if (any(bad)) {
      v_chr[bad] <- "null"
    }
    v_chr
  })
  names(out) <- write_cols
  as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE)
}

.write_mztab_write_text <- function(
  output,
  results,
  metadata_table,
  tables,
  passthrough_lines,
  edges_file
) {
  ensure_directory_exists(dirname(output))
  export_comments <- .mztab_build_export_comments(results)
  ambiguity_comments <- .mztab_build_ambiguity_comments(results)
  rm(results)

  meta_df <- if (is.data.frame(metadata_table) && nrow(metadata_table) > 0L) {
    vals <- .mztab_mark_utf8(metadata_table$value)
    bad <- is.na(vals) | vals == "NA" | !nzchar(vals)
    if (any(bad)) {
      vals[bad] <- "null"
    }
    data.frame(
      key = .mztab_mark_utf8(metadata_table$key),
      value = vals,
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      key = character(0),
      value = character(0),
      stringsAsFactors = FALSE
    )
  }

  sml_df <- .mztab_prepare_df_for_write(tables$sml)
  smf_df <- .mztab_prepare_df_for_write(tables$smf)
  sme_df <- .mztab_prepare_df_for_write(tables$sme)
  rm(metadata_table, tables)

  com_blocks <- character(0)
  extra_passthrough <- character(0)
  if (length(passthrough_lines) > 0L) {
    is_com <- startsWith(passthrough_lines, "COM\t") |
      passthrough_lines == "COM"
    if (all(is_com)) {
      com_blocks <- c(com_blocks, sub("^COM\t?", "", passthrough_lines))
    } else {
      extra_passthrough <- passthrough_lines
    }
  }
  if (
    !is.null(export_comments) &&
      length(export_comments) > 0L &&
      !all(export_comments %in% passthrough_lines)
  ) {
    com_blocks <- c(com_blocks, sub("^COM\t?", "", export_comments))
  }
  if (
    length(ambiguity_comments) > 0L &&
      !any(grepl("^COM\tTIMA ambiguity\t", passthrough_lines))
  ) {
    com_blocks <- c(com_blocks, sub("^COM\t?", "", ambiguity_comments))
  }

  mztabm::write_mztab_file(
    path = output,
    metadata = meta_df,
    sml = sml_df,
    smf = smf_df,
    sme = sme_df,
    trailing_comments = if (length(extra_passthrough) == 0L) {
      com_blocks
    } else {
      character(0)
    }
  )

  if (length(extra_passthrough) > 0L || !is.null(edges_file)) {
    con <- file(output, open = "ab")
    on.exit(close(con), add = TRUE)
    if (length(extra_passthrough) > 0L) {
      .mztab_write_lines(extra_passthrough, con)
      .mztab_write_lines("", con)
      if (length(com_blocks) > 0L) {
        .mztab_write_lines(paste0("COM\t", com_blocks), con)
        .mztab_write_lines("", con)
      }
    }
    .mztab_write_edges_comments(
      con = con,
      edges_file = edges_file,
      passthrough_lines = passthrough_lines
    )
  }
  invisible(NULL)
}
