#' mzTab-M validation helpers
#'
#' @description Internal validators for parsed mzTab-M tables.
#'
#' @include mztab_schema_utils.R
#' @include logs_utils.R
#' @include errors_utils.R
#' @include validations_params.R
#' @keywords internal
#' @name mztab_validate
NULL

#' @keywords internal
.mztab_table_or_empty <- function(x) {
  if (is.null(x)) {
    return(tidytable::tidytable())
  }
  if (is.data.frame(x)) {
    return(x)
  }
  if (is.list(x) && length(x) > 0L) {
    return(tidytable::as_tidytable(x))
  }
  tidytable::tidytable()
}

#' @keywords internal
.validate_required_cols <- function(df, required, section) {
  df <- .mztab_table_or_empty(df)
  if (nrow(df) == 0L) {
    return(invisible(TRUE))
  }

  required_norm <- .mztab_normalize_column_name(required)
  names_norm <- .mztab_normalize_column_name(names(df))

  missing_idx <- which(!(required_norm %in% names_norm))
  missing <- required[missing_idx]

  if (length(missing) > 0L) {
    tima_abort(
      problem = paste0("Missing required columns in ", section, " section"),
      expected = paste(required, collapse = ", "),
      received = paste(names(df), collapse = ", "),
      fix = paste0("Add missing columns: ", paste(missing, collapse = ", ")),
      class = c("tima_validation_error", "tima_error")
    )
  }

  invisible(TRUE)
}

#' @keywords internal
.mztab_get_metadata_value <- function(metadata_df, key) {
  metadata_df <- .mztab_table_or_empty(metadata_df)
  if (nrow(metadata_df) == 0L) {
    return(NA_character_)
  }
  idx <- which(metadata_df$key == key)
  if (length(idx) == 0L) {
    return(NA_character_)
  }
  as.character(metadata_df$value[[idx[[1L]]]])
}

#' @keywords internal
.mztab_parse_version <- function(version_string) {
  vv <- as.character(version_string)[[1L]]
  if (is.na(vv) || !nzchar(vv)) {
    return(NULL)
  }
  # Accept semantic mzTab-M versions such as 2.0.0-M, 2.1.0-M.
  mm <- regexec("^([0-9]+)\\.([0-9]+)\\.([0-9]+)-M$", vv, perl = TRUE)
  hit <- regmatches(vv, mm)[[1L]]
  if (length(hit) != 4L) {
    return(NULL)
  }
  c(
    major = as.integer(hit[[2L]]),
    minor = as.integer(hit[[3L]]),
    patch = as.integer(hit[[4L]])
  )
}

#' @keywords internal
.mztab_validate_metadata_semantics <- function(metadata_df, strict) {
  metadata_df <- .mztab_table_or_empty(metadata_df)
  version <- .mztab_get_metadata_value(metadata_df, "mzTab-version")
  parsed <- .mztab_parse_version(version)
  if (is.null(parsed) || anyNA(parsed)) {
    tima_abort(
      problem = paste0("Invalid mzTab-version format: ", version),
      fix = "Use semantic mzTab-M version format, e.g. 2.1.0-M",
      class = c("tima_validation_error", "tima_error")
    )
  }
  if (parsed[["major"]] < 2L) {
    tima_abort(
      problem = paste0("Unsupported mzTab-version: ", version),
      fix = "Use mzTab-M 2.x",
      class = c("tima_validation_error", "tima_error")
    )
  }

  catalog <- .mztab_schema_catalog()
  recommended_meta <- catalog$metadata$recommended
  missing_meta <- recommended_meta[!(recommended_meta %in% metadata_df$key)]
  if (length(missing_meta) > 0L) {
    msg <- paste(
      "Missing recommended metadata fields:",
      paste(missing_meta, collapse = ", ")
    )
    log_warn("%s", msg)
  }
}

#' @keywords internal
.mztab_validate_cv_registry <- function(metadata_df, strict) {
  metadata_df <- .mztab_table_or_empty(metadata_df)
  if (!"key" %in% names(metadata_df)) {
    return(invisible(TRUE))
  }

  cv_labels <- grep("^cv\\[[0-9]+\\]-label$", metadata_df$key, value = TRUE)
  if (length(cv_labels) == 0L) {
    return(invisible(TRUE))
  }

  idx <- sub("-label$", "", cv_labels)
  needed <- as.vector(rbind(
    paste0(idx, "-full_name"),
    paste0(idx, "-uri")
  ))
  missing <- unique(needed[!(needed %in% metadata_df$key)])
  if (length(missing) == 0L) {
    return(invisible(TRUE))
  }

  msg <- paste(
    "Incomplete CV registry entries:",
    paste(missing, collapse = ", ")
  )
  if (isTRUE(strict)) {
    tima_abort(
      problem = msg,
      fix = "For each cv[n]-label, provide cv[n]-full_name and cv[n]-uri",
      class = c("tima_validation_error", "tima_error")
    )
  }
  log_warn("%s", msg)
  invisible(TRUE)
}

#' @keywords internal
.mztab_missing_ref_ids <- function(ref_values, known_ids) {
  if (length(ref_values) == 0L) {
    return(character(0))
  }
  u_refs <- unique(as.character(ref_values))
  u_refs <- u_refs[
    !is.na(u_refs) & nzchar(u_refs) & u_refs != "null" & u_refs != "NA"
  ]
  if (length(u_refs) == 0L) {
    return(character(0))
  }
  has_delim <- grepl("[|,]", u_refs, perl = TRUE)
  split_refs <- if (any(has_delim)) {
    c(
      u_refs[!has_delim],
      unlist(
        strsplit(u_refs[has_delim], "[|,]", perl = TRUE),
        use.names = FALSE
      )
    )
  } else {
    u_refs
  }
  split_refs <- unique(trimws(split_refs))
  split_refs <- split_refs[
    nzchar(split_refs) &
      split_refs != "null" &
      split_refs != "NA" &
      !is.na(split_refs)
  ]
  if (length(split_refs) == 0L) {
    return(character(0))
  }
  if (length(known_ids) == 0L) {
    return(split_refs)
  }

  u_known <- unique(as.character(known_ids))
  u_known <- trimws(u_known[!is.na(u_known)])
  u_known <- u_known[nzchar(u_known) & u_known != "null"]
  split_refs[is.na(fastmatch::fmatch(split_refs, u_known))]
}

#' Build an mzTab reference-integrity issue
#'
#' @description Bundles the problem message and the fix hint of one failed
#'   reference check so it can be reported by
#'   `.mztab_report_reference_issue()`.
#'
#' @noRd
.mztab_reference_issue <- function(msg, fix) {
  list(msg = msg, fix = fix)
}

#' Report an mzTab reference-integrity issue
#'
#' @description Aborts with a `tima_validation_error` in strict mode,
#'   otherwise logs the message as a warning. `NULL` issues are ignored.
#'
#' @noRd
.mztab_report_reference_issue <- function(issue, strict) {
  if (is.null(issue)) {
    return(invisible(FALSE))
  }
  if (isTRUE(strict)) {
    tima_abort(
      problem = issue$msg,
      fix = issue$fix,
      class = c("tima_validation_error", "tima_error")
    )
  }
  log_warn("%s", issue$msg)
  invisible(TRUE)
}

#' Check one mzTab cross-section ID reference
#'
#' @description Returns an issue when `from[[ref_col]]` lists IDs absent from
#'   `to[[id_col]]`, `NULL` otherwise (or when a section or column is missing).
#'
#' @noRd
.mztab_check_id_refs <- function(
  from,
  to,
  from_name,
  to_name,
  ref_col,
  id_col
) {
  if (nrow(from) == 0L || nrow(to) == 0L || !ref_col %in% names(from)) {
    return(NULL)
  }
  known_ids <- if (id_col %in% names(to)) to[[id_col]] else NULL
  bad <- .mztab_missing_ref_ids(from[[ref_col]], known_ids)
  if (length(bad) == 0L) {
    return(NULL)
  }
  .mztab_reference_issue(
    msg = paste(
      paste0(from_name, " references unknown ", id_col, "(s):"),
      paste(bad, collapse = ", ")
    ),
    fix = paste0(
      "Ensure ",
      from_name,
      " ",
      ref_col,
      " only contains ",
      id_col,
      " values present in ",
      to_name
    )
  )
}

#' Count pipe-separated parts per mzTab value
#'
#' @description Returns, for each of the `n` values, the number of
#'   `|`-separated parts (1 for `NA` and values without a pipe).
#'
#' @noRd
.mztab_count_pipe_parts <- function(v, n) {
  v_chr <- if (is.character(v)) v else as.character(v)
  out <- rep.int(1L, n)
  has_p <- which(!is.na(v_chr) & grepl("|", v_chr, fixed = TRUE))
  if (length(has_p) > 0L) {
    v_sub <- v_chr[has_p]
    u_sub <- unique(v_sub)
    u_lens <- lengths(strsplit(u_sub, "|", fixed = TRUE))
    u_lens[u_lens < 1L] <- 1L
    out[has_p] <- u_lens[fastmatch::fmatch(v_sub, u_sub)]
  }
  out
}

#' Check SML multi-candidate pipe alignment
#'
#' @description Returns an issue when the pipe-separated identifier fields of
#'   SML rows do not have the same number of parts, `NULL` otherwise.
#'
#' @noRd
.mztab_check_sml_alignment <- function(sml) {
  base_aligned_cols <- c(
    "database_identifier",
    "chemical_formula",
    "smiles",
    "inchi",
    "chemical_name",
    "uri"
  )
  aligned_cols <- c(
    base_aligned_cols,
    intersect("theoretical_neutral_mass", names(sml))
  )
  if (nrow(sml) == 0L || !all(base_aligned_cols %in% names(sml))) {
    return(NULL)
  }
  n_sml_rows <- nrow(sml)
  p1 <- .mztab_count_pipe_parts(sml[[aligned_cols[[1L]]]], n_sml_rows)
  has_mismatch <- any(vapply(
    aligned_cols[-1L],
    function(col) any(.mztab_count_pipe_parts(sml[[col]], n_sml_rows) != p1),
    logical(1L)
  ))
  if (!has_mismatch) {
    return(NULL)
  }
  .mztab_reference_issue(
    msg = paste0(
      "Invalid SML multi-candidate ambiguity alignment: ",
      "pipe-separated identifier fields must be cardinality-aligned"
    ),
    fix = paste0(
      "Align pipe-separated counts across ",
      paste(aligned_cols, collapse = ", ")
    )
  )
}

#' Count distinct SME references per SMF row
#'
#' @description Splits each `SME_ID_REFS` value on `|` or `,` and counts the
#'   distinct non-empty, non-`"null"` references (0 for missing values).
#'
#' @noRd
.mztab_count_sme_refs <- function(refs) {
  n_refs <- integer(length(refs))
  valid_r <- which(!is.na(refs) & nzchar(refs) & refs != "null")
  if (length(valid_r) == 0L) {
    return(n_refs)
  }
  r_sub <- refs[valid_r]
  u_r <- unique(r_sub)
  u_n <- integer(length(u_r))
  has_d <- grepl("[|,]", u_r, perl = TRUE)
  if (!all(has_d)) {
    tr_nd <- trimws(u_r[!has_d])
    u_n[!has_d] <- as.integer(nzchar(tr_nd) & tr_nd != "null")
  }
  if (any(has_d)) {
    sp_d <- strsplit(u_r[has_d], "[|,]", perl = TRUE)
    u_n[has_d] <- vapply(
      sp_d,
      function(rr) {
        rr <- trimws(rr)
        rr <- rr[nzchar(rr) & rr != "null"]
        length(unique(rr))
      },
      integer(1L)
    )
  }
  n_refs[valid_r] <- u_n[fastmatch::fmatch(r_sub, u_r)]
  n_refs
}

#' Check SMF SME_ID_REF ambiguity codes
#'
#' @description Returns an issue when multi-reference SMF rows lack a 1/2/3
#'   ambiguity code or single/no-reference rows carry one, `NULL` otherwise.
#'
#' @noRd
.mztab_check_sme_ambiguity <- function(smf) {
  if (
    nrow(smf) == 0L ||
      !"SME_ID_REFS" %in% names(smf) ||
      !"SME_ID_REF_ambiguity_code" %in% names(smf)
  ) {
    return(NULL)
  }
  n_refs <- .mztab_count_sme_refs(as.character(smf$SME_ID_REFS))
  amb <- as.character(smf$SME_ID_REF_ambiguity_code)
  bad_multi <- any(n_refs > 1L & !(amb %in% c("1", "2", "3")))
  bad_single <- any(
    n_refs <= 1L & !(is.na(amb) | amb == "null" | amb == "NA" | !nzchar(amb))
  )
  if (!bad_multi && !bad_single) {
    return(NULL)
  }
  .mztab_reference_issue(
    msg = paste0(
      "Invalid SME_ID_REF_ambiguity_code semantics in SMF: ",
      "multi-ref rows must use 1/2/3; single/no-ref rows must be null"
    ),
    fix = "Set SME_ID_REF_ambiguity_code according to SME_ID_REFS cardinality"
  )
}

#' @keywords internal
.mztab_validate_reference_integrity <- function(mztab_tables, strict) {
  sml <- .mztab_table_or_empty(mztab_tables$sml)
  smf <- .mztab_table_or_empty(mztab_tables$smf)
  sme <- .mztab_table_or_empty(mztab_tables$sme)

  ## Each check runs and is reported before the next one, so strict mode
  ## aborts on the first issue in the original order.
  checks <- list(
    function() {
      .mztab_check_id_refs(sml, smf, "SML", "SMF", "SMF_ID_REFS", "SMF_ID")
    },
    function() {
      .mztab_check_id_refs(sml, sme, "SML", "SME", "SME_ID_REFS", "SME_ID")
    },
    function() {
      .mztab_check_id_refs(smf, sme, "SMF", "SME", "SME_ID_REFS", "SME_ID")
    },
    function() .mztab_check_sml_alignment(sml),
    function() .mztab_check_sme_ambiguity(smf)
  )
  for (check in checks) {
    .mztab_report_reference_issue(check(), strict)
  }

  invisible(TRUE)
}

#' @keywords internal
validate_mztab_tables <- function(mztab_tables, strict = FALSE) {
  validate_list_or_vector(
    mztab_tables,
    param_name = "mztab_tables",
    min_length = 1
  )

  required <- get_mztab_required_columns()
  metadata <- .mztab_table_or_empty(mztab_tables$metadata)
  sml <- .mztab_table_or_empty(mztab_tables$sml)
  smf <- .mztab_table_or_empty(mztab_tables$smf)
  sme <- .mztab_table_or_empty(mztab_tables$sme)

  if (nrow(metadata) == 0L) {
    tima_abort(
      problem = "Missing metadata section (MTD)",
      fix = "Ensure the mzTab file contains MTD lines",
      class = c("tima_validation_error", "tima_error")
    )
  }

  has_version <- any(metadata$key == "mzTab-version", na.rm = TRUE)
  if (!has_version) {
    tima_abort(
      problem = "Missing required mzTab metadata field: mzTab-version",
      class = c("tima_validation_error", "tima_error")
    )
  }

  has_sml <- nrow(sml) > 0L
  has_smf <- nrow(smf) > 0L

  if (!has_sml && !has_smf) {
    tima_abort(
      problem = "mzTab-M file must contain SML and/or SMF rows",
      fix = "Provide at least one of the small molecule summary or feature sections",
      class = c("tima_validation_error", "tima_error")
    )
  }

  .mztab_validate_metadata_semantics(
    metadata_df = metadata,
    strict = strict
  )
  .mztab_validate_cv_registry(
    metadata_df = metadata,
    strict = strict
  )

  .validate_required_cols(sml, required$SML, "SML")
  .validate_required_cols(smf, required$SMF, "SMF")

  if (strict) {
    .validate_required_cols(sme, required$SME, "SME")
  } else if (nrow(sme) > 0L) {
    required_sme_norm <- .mztab_normalize_column_name(required$SME)
    names_sme_norm <- .mztab_normalize_column_name(names(sme))
    missing_sme <- required$SME[!(required_sme_norm %in% names_sme_norm)]
    if (length(missing_sme) > 0L) {
      log_warn(
        "SME section is present but missing some required columns: %s",
        paste(missing_sme, collapse = ", ")
      )
    }
  }

  .mztab_validate_reference_integrity(
    mztab_tables = list(sml = sml, smf = smf, sme = sme),
    strict = strict
  )

  findings <- attr(mztab_tables, ".mztab_findings", exact = TRUE)
  if (is.data.frame(findings) && nrow(findings) > 0L) {
    syntax_struct_errs <- findings[
      findings$severity == "error" &
        findings$layer %in% c("syntax", "structure"),
      ,
      drop = FALSE
    ]
    if (nrow(syntax_struct_errs) > 0L) {
      msg <- sprintf(
        "mztabm reported %d syntax/structure error(s); first: %s (%s): %s",
        nrow(syntax_struct_errs),
        syntax_struct_errs$code[[1L]],
        syntax_struct_errs$location[[1L]],
        syntax_struct_errs$summary[[1L]]
      )
      if (isTRUE(strict)) {
        log_warn("%s", msg)
      }
    }
  }

  invisible(TRUE)
}
