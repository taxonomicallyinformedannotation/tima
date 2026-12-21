#' Data Sanitizing and Validation
#'
#' @description Pre-flight checks for input data to catch issues early
#'     before expensive operations like library downloads. Validates file
#'     formats, counts records, checks metadata consistency, and verifies
#'     SIRIUS output completeness.
#'
#' @name sanitize_data
#' @keywords internal
NULL

#' Sanitize and Validate MGF File
#'
#' @description Validates MGF (Mascot Generic Format) file structure and
#'     reports the number of spectra found.
#'
#' @include logs_utils.R
#' @include safe_fread.R
#' @param file [character] Path to MGF file
#' @param file_type [character] Description for error messages
#'
#' @return List with validation results:
#'   - valid: Logical, TRUE if file is valid
#'   - n_spectra: Integer, number of spectra found
#'   - issues: Character vector of issues found (if any)
#'
#' @keywords internal
sanitize_mgf <- function(file, file_type = "MGF file") {
  issues <- character(0)
  n_spectra <- 0L

  if (!file.exists(file)) {
    return(list(
      valid = FALSE,
      n_spectra = 0L,
      issues = paste0(file_type, " not found: ", file)
    ))
  }

  mgf_error <- tryCatch(
    {
      lines <- readLines(file, warn = FALSE)
      n_lines <- length(lines)

      begin_ions <- which(startsWith(lines, "BEGIN IONS"))
      end_ions <- which(startsWith(lines, "END IONS"))
      if (length(begin_ions) == 0L && n_lines > 0L) {
        begin_ions <- grep("^BEGIN IONS", lines, ignore.case = TRUE)
        end_ions <- grep("^END IONS", lines, ignore.case = TRUE)
      }
      total_spectra <- length(begin_ions)

      if (total_spectra == 0L) {
        issues <- c(issues, "No spectra found (no BEGIN IONS markers)")
      }
      if (length(begin_ions) != length(end_ions)) {
        issues <- c(
          issues,
          sprintf(
            "Mismatched BEGIN IONS (%d) and END IONS (%d)",
            length(begin_ions),
            length(end_ions)
          )
        )
      }

      # Vectorised MS2 detection - no per-spectrum loop needed.
      # Build a logical vector "which line belongs to which spectrum" is not
      # necessary: instead, mark lines that carry MSLEVEL=2 or look like peaks
      # (start with a digit), then for each spectrum check presence via
      # findInterval on pre-computed global line matches.
      if (total_spectra > 0L) {
        end_ions_capped <- if (length(end_ions) >= total_spectra) {
          end_ions[seq_len(total_spectra)]
        } else {
          c(end_ions, rep(n_lines, total_spectra - length(end_ions)))
        }

        # For each spectrum i, its line range is [begin_ions[i], end_ions[i]].
        # A line L belongs to spectrum i iff begin_ions[i] <= L <= end_ions[i],
        # i.e., findInterval(L, begin_ions) == i and L <= end_ions[i].
        .lines_in_spectrum <- function(target_lines, starts, ends) {
          # spectrum index (0 = before first)
          idx <- findInterval(target_lines, starts)
          pos <- which(idx >= 1L)
          if (length(pos) == 0L) {
            return(integer(0L))
          }
          idx[pos[target_lines[pos] <= ends[idx[pos]]]]
        }

        has_mslevel_line <- which(
          startsWith(lines, "MSLEVEL=") | startsWith(lines, "mslevel=")
        )
        mslevel2_lines <- has_mslevel_line[
          toupper(lines[has_mslevel_line]) == "MSLEVEL=2"
        ]

        ms2_by_level <- unique(.lines_in_spectrum(
          mslevel2_lines,
          begin_ions,
          end_ions_capped
        ))
        # Spectra with no MSLEVEL tag at all (treat as MS2 if they have peaks)
        spectra_with_mslevel <- unique(findInterval(
          has_mslevel_line,
          begin_ions
        ))
        spectra_without_mslevel <- setdiff(
          seq_len(total_spectra),
          spectra_with_mslevel
        )
        ms2_by_peaks <- if (length(spectra_without_mslevel) > 0L) {
          c1 <- substr(lines, 1L, 1L)
          peak_lines <- which(c1 >= "0" & c1 <= "9")
          spectra_with_peaks <- unique(.lines_in_spectrum(
            peak_lines,
            begin_ions,
            end_ions_capped
          ))
          intersect(spectra_without_mslevel, spectra_with_peaks)
        } else {
          integer(0L)
        }

        ms2_indices <- sort(unique(c(ms2_by_level, ms2_by_peaks)))
        n_ms2 <- length(ms2_indices)
        n_spectra <- n_ms2

        if (n_ms2 == 0L && total_spectra > 0L) {
          issues <- c(
            issues,
            sprintf(
              paste(
                "No MS2 spectra found",
                "(%d total spectra, but all are MS1 or empty)"
              ),
              total_spectra
            )
          )
        }

        # Check first MS2 spectrum for required fields
        if (n_ms2 > 0L) {
          first_idx <- ms2_indices[[1L]]
          first_start <- begin_ions[[first_idx]]
          first_end <- end_ions_capped[[first_idx]]
          first_spec <- lines[first_start:first_end]

          if (!any(grepl("^PEPMASS=", first_spec, ignore.case = TRUE))) {
            issues <- c(issues, "First MS2 spectrum missing PEPMASS field")
          }
          # NOTE: Spectra with no peak data are silently skipped during import,
          # not treated as validation errors. This allows for MPF files with
          # placeholder entries that will be removed by sanitize_spectra().
          if (!any(grepl("^[0-9]", first_spec))) {
            log_debug(
              "First MS2 spectrum (#%d) has no fragment peaks - will be removed during import",
              first_idx
            )
          }
        }
      }

      NULL
    },
    error = function(e) {
      conditionMessage(e)
    }
  )
  if (!is.null(mgf_error)) {
    issues <- c(issues, paste0("Failed to parse MGF: ", mgf_error))
  }

  list(
    valid = length(issues) == 0L,
    n_spectra = n_spectra,
    issues = issues
  )
}

#' Sanitize and Validate CSV/TSV File
#'
#' @description Validates CSV/TSV file structure and reports record count.
#'
#' @param file [character] Path to CSV/TSV file
#' @param file_type [character] Description for error messages
#' @param required_cols [character] Vector of required column names
#'     (optional)
#' @param feature_col [character] Name of feature ID column (default:
#'     "feature_id")
#'
#' @return List with validation results:
#'   - valid: Logical, TRUE if file is valid
#'   - n_rows: Integer, number of rows (excluding header)
#'   - n_cols: Integer, number of columns
#'   - columns: Character vector of column names
#'   - issues: Character vector of issues found (if any)
#'
#' @keywords internal
sanitize_csv <- function(
  file,
  file_type = "CSV file",
  required_cols = NULL,
  feature_col = "feature_id"
) {
  issues <- character(0)
  n_rows <- 0L
  n_cols <- 0L
  columns <- character(0)

  if (!file.exists(file)) {
    return(list(
      valid = FALSE,
      n_rows = 0L,
      n_cols = 0L,
      columns = character(0),
      issues = paste0(file_type, " not found: ", file)
    ))
  }

  # Try to read and validate
  read_result <- tryCatch(
    {
      hdr <- safe_fread(
        file = file,
        file_type = file_type,
        nrows = 0L
      )
      cols <- names(hdr)
      nr <- if (length(cols) > 0L) {
        col1 <- safe_fread(
          file = file,
          file_type = file_type,
          na.strings = c("", "NA"),
          colClasses = "character",
          select = 1L
        )
        nrow(col1)
      } else {
        0L
      }
      list(
        n_rows = nr,
        n_cols = length(cols),
        columns = cols,
        error = NULL
      )
    },
    error = function(e) {
      list(
        n_rows = 0L,
        n_cols = 0L,
        columns = character(0),
        error = conditionMessage(e)
      )
    }
  )
  if (!is.null(read_result$error)) {
    issues <- c(issues, paste0("Failed to read file: ", read_result$error))
  }

  n_rows <- read_result$n_rows
  n_cols <- read_result$n_cols
  columns <- read_result$columns

  # Check for empty file
  if (n_cols == 0L && length(issues) == 0L) {
    issues <- c(issues, paste0(file_type, " has no columns)"))
  } else if (n_rows == 0L && length(issues) == 0L) {
    issues <- c(issues, paste0(file_type, " is empty (0 rows)"))
  }

  # Check for required columns
  if (!is.null(required_cols) && n_cols > 0L) {
    # Replace generic "feature_id" with actual feature_col if present
    required_cols_actual <- gsub("^feature_id$", feature_col, required_cols)
    missing_cols <- setdiff(required_cols_actual, columns)
    if (length(missing_cols) > 0L) {
      issues <- c(
        issues,
        sprintf(
          "Missing required columns: %s",
          paste(missing_cols, collapse = ", ")
        )
      )
    }
  }

  list(
    valid = length(issues) == 0L,
    n_rows = n_rows,
    n_cols = n_cols,
    columns = columns,
    issues = issues
  )
}

#' Sanitize and Validate Metadata Consistency
#'
#' @description Checks that filenames in feature table match those in metadata,
#'     and validates that metadata contains organism information.
#'
#' @param metadata_file [character] Path to metadata file
#' @param features_file [character] Path to features file (optional)
#' @param filename_col [character] Name of column containing filenames
#'     in both files
#' @param organism_col [character] Name of organism column in metadata
#'     (default: "organism")
#'
#' @return List with validation results:
#'   - valid: Logical, TRUE if metadata is consistent
#'   - n_samples: Integer, number of samples in metadata
#'   - n_with_organism: Integer, number of samples with organism info
#'   - filenames_match: Logical, TRUE if features/metadata filenames match
#'   - n_matched: Integer, number of matched filenames (if features provided)
#' - n_unmatched: Integer, number of unmatched filenames (if features provided)
#'   - unmatched_files: Character vector of unmatched filenames
#'   - issues: Character vector of issues found (if any)
#'
#' @keywords internal
sanitize_metadata <- function(
  metadata_file,
  features_file = NULL,
  filename_col = "filename",
  organism_col = "organism"
) {
  if (!file.exists(metadata_file)) {
    return(.sanitize_metadata_result(
      issues = paste0("Metadata file not found: ", metadata_file)
    ))
  }

  # Read metadata
  metadata_result <- .sanitize_metadata_read(metadata_file)
  metadata <- metadata_result$data
  issues <- metadata_result$issues

  n_samples <- nrow(metadata)

  # If we couldn't read the file, return early
  if (n_samples == 0L && length(issues) > 0L) {
    return(.sanitize_metadata_result(issues = issues))
  }

  meta_cols <- names(metadata)

  # Check for filename column (try common variants)
  possible_filename_cols <- c(
    filename_col,
    "file",
    "sample",
    "sample_id",
    "sampleID"
  )
  filename_col_actual <- .sanitize_metadata_first_col(
    candidates = possible_filename_cols,
    cols = meta_cols
  )

  if (is.null(filename_col_actual)) {
    issues <- c(
      issues,
      sprintf(
        "Filename column not found (tried: %s)",
        paste(possible_filename_cols, collapse = ", ")
      )
    )
  }

  # Check organism information
  organism_result <- .sanitize_metadata_organism(
    metadata = metadata,
    organism_col = organism_col,
    n_samples = n_samples
  )
  issues <- c(issues, organism_result$issues)

  # If features file provided, check filename consistency
  features_result <- list(
    filenames_match = NA,
    n_matched = 0L,
    n_unmatched = 0L,
    unmatched_files = character(0),
    issues = character(0)
  )
  if (
    !is.null(features_file) &&
      file.exists(features_file) &&
      !is.null(filename_col_actual)
  ) {
    features_result <- .sanitize_metadata_features(
      metadata = metadata,
      features_file = features_file,
      filename_col_actual = filename_col_actual
    )
  }
  issues <- c(issues, features_result$issues)

  .sanitize_metadata_result(
    issues = issues,
    n_samples = n_samples,
    n_with_organism = organism_result$n_with_organism,
    filenames_match = features_result$filenames_match,
    n_matched = features_result$n_matched,
    n_unmatched = features_result$n_unmatched,
    unmatched_files = features_result$unmatched_files
  )
}

#' Assemble the sanitize_metadata result list
#'
#' @description Builds the result list; `valid` is TRUE when no issues were
#'     found. Defaults describe an early failure.
#'
#' @noRd
.sanitize_metadata_result <- function(
  issues,
  n_samples = 0L,
  n_with_organism = 0L,
  filenames_match = FALSE,
  n_matched = 0L,
  n_unmatched = 0L,
  unmatched_files = character(0)
) {
  list(
    valid = length(issues) == 0L,
    n_samples = n_samples,
    n_with_organism = n_with_organism,
    filenames_match = filenames_match,
    n_matched = n_matched,
    n_unmatched = n_unmatched,
    unmatched_files = unmatched_files,
    issues = issues
  )
}

#' Read the metadata file for sanitize_metadata
#'
#' @description Reads all columns as character. On error, returns an empty
#'     table and the read failure as an issue.
#'
#' @noRd
.sanitize_metadata_read <- function(metadata_file) {
  metadata_result <- tryCatch(
    {
      list(
        data = safe_fread(
          file = metadata_file,
          file_type = "metadata",
          na.strings = c("", "NA"),
          colClasses = "character"
        ),
        error = NULL
      )
    },
    error = function(e) {
      list(data = tidytable::tidytable(), error = conditionMessage(e))
    }
  )
  issues <- character(0)
  if (!is.null(metadata_result$error)) {
    issues <- paste0("Failed to read metadata: ", metadata_result$error)
  }
  list(data = metadata_result$data, issues = issues)
}

#' Pick the first candidate column present in a table
#'
#' @description Returns the first element of `candidates` found in `cols`,
#'     or NULL when none is present.
#'
#' @noRd
.sanitize_metadata_first_col <- function(candidates, cols) {
  matches <- candidates[candidates %in% cols]
  if (length(matches) > 0L) {
    matches[[1L]]
  } else {
    NULL
  }
}

#' Check organism information in metadata
#'
#' @description Looks up the organism column (provided name first, then
#'     common variants), counts samples with a non-empty organism and logs or
#'     flags missing information.
#'
#' @noRd
.sanitize_metadata_organism <- function(metadata, organism_col, n_samples) {
  issues <- character(0)
  n_with_organism <- 0L

  # Check for organism column (try common variants, starting with the provided
  # one)
  possible_organism_cols <- unique(c(
    organism_col,
    "ATTRIBUTE_species",
    "organism",
    "organism_name",
    "species",
    "taxon",
    "taxonomy"
  ))
  organism_col_actual <- .sanitize_metadata_first_col(
    candidates = possible_organism_cols,
    cols = names(metadata)
  )

  if (is.null(organism_col_actual)) {
    # Organism column not required, just note it
    log_debug(
      "Note: No organism column found in metadata (tried: %s)",
      paste(possible_organism_cols, collapse = ", ")
    )
  } else {
    # Count samples with organism info
    organisms <- metadata[[organism_col_actual]]
    n_with_organism <- sum(
      !is.na(organisms) & nchar(trimws(as.character(organisms))) > 0
    )

    if (n_with_organism == 0L) {
      issues <- sprintf(
        "No organism information in column '%s' (all values empty or NA)",
        organism_col_actual
      )
    } else if (n_with_organism < n_samples) {
      log_debug(
        "Only %d/%d samples have organism information in column '%s'",
        n_with_organism,
        n_samples,
        organism_col_actual
      )
    }
  }

  list(n_with_organism = n_with_organism, issues = issues)
}

#' Check metadata filenames against the features table columns
#'
#' @description Reads the features header, matches metadata filenames
#'     (without extension) to its columns and reports the outcome. A read or
#'     matching failure becomes an issue.
#'
#' @noRd
.sanitize_metadata_features <- function(
  metadata,
  features_file,
  filename_col_actual
) {
  filenames_match <- NA
  n_matched <- 0L
  n_unmatched <- 0L
  unmatched_files <- character(0)
  issues <- character(0)

  features_error <- tryCatch(
    {
      features <- safe_fread(
        file = features_file,
        file_type = "features table",
        nrows = 0L
      )

      feature_cols <- names(features)

      metadata_filenames <- unique(metadata[[filename_col_actual]])
      metadata_filenames <- metadata_filenames[!is.na(metadata_filenames)]
      metadata_filenames <- as.character(metadata_filenames)

      # Remove file extensions from metadata filenames for matching
      metadata_basenames <- gsub("\\.[^.]*$", "", metadata_filenames)

      basename_found <- .sanitize_metadata_match_basenames(
        metadata_basenames = metadata_basenames,
        feature_cols = feature_cols
      )

      matched_files <- metadata_basenames[basename_found]
      missing_files <- metadata_basenames[!basename_found]

      n_matched <- length(matched_files)
      n_unmatched <- length(missing_files)
      unmatched_files <- missing_files

      report <- .sanitize_metadata_report_matches(
        missing_files = missing_files,
        n_basenames = length(metadata_basenames),
        n_matched = n_matched
      )
      issues <- report$issues
      filenames_match <- report$filenames_match

      NULL
    },
    error = function(e) {
      conditionMessage(e)
    }
  )
  if (!is.null(features_error)) {
    issues <- c(
      issues,
      paste0("Failed to read features file: ", features_error)
    )
  }

  list(
    filenames_match = filenames_match,
    n_matched = n_matched,
    n_unmatched = n_unmatched,
    unmatched_files = unmatched_files,
    issues = issues
  )
}

#' Find which metadata basenames appear in the feature columns
#'
#' @description Fast path: exact match against feature columns stripped of
#'     common prefixes and suffixes. Remaining basenames are then searched as
#'     fixed substrings of the raw column names.
#'
#' @noRd
.sanitize_metadata_match_basenames <- function(
  metadata_basenames,
  feature_cols
) {
  # Check if metadata filenames (without extension) are PART OF feature
  # column names; fast-path common stripped sample column patterns first
  stripped_cols <- sub(
    "(\\.mzML|\\.mzXML|\\.raw)?([ :_-]*(Peak area|Peak height|area|height))?$",
    "",
    sub("^(quant_|datafile:)", "", feature_cols, ignore.case = TRUE),
    ignore.case = TRUE
  )
  basename_found <- !is.na(
    fastmatch::fmatch(metadata_basenames, stripped_cols)
  )
  if (!all(basename_found)) {
    rem_idx <- which(!basename_found)
    basename_found[rem_idx] <- vapply(
      X = metadata_basenames[rem_idx],
      FUN = function(basename) {
        any(grepl(basename, feature_cols, fixed = TRUE))
      },
      FUN.VALUE = logical(1L)
    )
  }
  basename_found
}

#' Report the outcome of the filename matching
#'
#' @description No match is an issue; partial matches are logged as
#'     warnings; a full match is logged at debug level.
#'
#' @noRd
.sanitize_metadata_report_matches <- function(
  missing_files,
  n_basenames,
  n_matched
) {
  issues <- character(0)
  filenames_match <- NA
  if (n_matched == 0L && n_basenames > 0L) {
    # ERROR: None matched
    issues <- sprintf(
      paste(
        "No metadata filenames (without extension)",
        "found in features columns",
        "(checked %d filenames)"
      ),
      n_basenames
    )
    filenames_match <- FALSE
  } else if (length(missing_files) > 0L) {
    # WARNING: Some matched, some didn't
    log_warn(
      "Metadata filenames not found in features columns: %d/%d missing",
      length(missing_files),
      n_basenames
    )
    if (length(missing_files) <= 5L) {
      log_warn("  Missing: %s", paste(missing_files, collapse = ", "))
    } else {
      log_warn(
        "  Missing: %s, ... and %d more",
        paste(utils::head(missing_files, 5), collapse = ", "),
        length(missing_files) - 5L
      )
    }
    filenames_match <- TRUE # Still valid, just a warning
  } else if (n_basenames > 0L) {
    filenames_match <- TRUE
    log_debug(
      paste(
        "All %d metadata filenames",
        "(without extension) found in features columns"
      ),
      n_matched
    )
  }
  list(filenames_match = filenames_match, issues = issues)
}

#' Sanitize and Validate SIRIUS Output
#'
#' @description Checks that SIRIUS output directory or ZIP file contains all
#'     necessary files for TIMA processing. Handles both extracted directories
#'     and ZIP archives. Supports SIRIUS v5 and v6 formats.
#'
#' @param sirius_dir [character] Path to SIRIUS output directory or
#'     ZIP file
#'
#' @return List with validation results:
#'   - valid: Logical, TRUE if all required files present
#'   - has_formula: Logical, formula identifications file found
#'   - has_canopus: Logical, canopus summary file found
#'   - has_structure: Logical, structure identifications file found
#' - n_features: Integer, number of UNIQUE ANNOTATIONS (rows in structure file)
#'   - is_zip: Logical, TRUE if input was a ZIP file
#'   - sirius_version: Character, detected version ("5", "6", or "unknown")
#'   - issues: Character vector of issues found (if any)
#'
#' @keywords internal
sanitize_sirius <- function(sirius_dir) {
  issues <- character(0)
  has_formula <- FALSE
  has_canopus <- FALSE
  has_structure <- FALSE
  n_features <- 0L
  is_zip <- FALSE

  # Check if input exists (file or directory)
  if (!file.exists(sirius_dir)) {
    return(list(
      valid = FALSE,
      has_formula = FALSE,
      has_canopus = FALSE,
      has_structure = FALSE,
      n_features = 0L,
      is_zip = FALSE,
      issues = paste0("SIRIUS path not found: ", sirius_dir)
    ))
  }

  sirius_filenames <- c(
    formula_v5 = "formula_identifications.tsv",
    canopus_v5 = "canopus_summary.tsv",
    structure_v5 = "compound_identifications.tsv",
    formula_v6 = "formula_identifications_all.tsv",
    canopus_v6 = "canopus_formula_summary_all.tsv",
    structure_v6 = "structure_identifications_all.tsv"
  )

  # Handle ZIP files
  zip_files <- NULL
  if (file.exists(sirius_dir) && !dir.exists(sirius_dir)) {
    # It's a file, check if it's a ZIP
    if (!grepl("\\.zip$", sirius_dir, ignore.case = TRUE)) {
      return(list(
        valid = FALSE,
        has_formula = FALSE,
        has_canopus = FALSE,
        has_structure = FALSE,
        n_features = 0L,
        is_zip = FALSE,
        issues = paste0(
          "Path exists but is not a directory or ZIP file: ",
          sirius_dir
        )
      ))
    }

    is_zip <- TRUE
    log_debug("SIRIUS input is a ZIP file, will check contents...")

    unzip_error <- tryCatch(
      {
        zip_files <- utils::unzip(sirius_dir, list = TRUE)$Name
        NULL
      },
      error = function(e) {
        conditionMessage(e)
      }
    )
    if (!is.null(unzip_error)) {
      issues <- c(issues, paste0("Failed to extract ZIP: ", unzip_error))
      return(list(
        valid = FALSE,
        has_formula = FALSE,
        has_canopus = FALSE,
        has_structure = FALSE,
        n_features = 0L,
        is_zip = is_zip,
        issues = c(issues, "Could not access SIRIUS directory")
      ))
    }
    present_mask <- sirius_filenames %in% basename(zip_files)
  } else {
    present_mask <- file.exists(file.path(sirius_dir, sirius_filenames))
  }
  names(present_mask) <- names(sirius_filenames)

  # Check for required summary files (try both SIRIUS v5 and v6 names)
  has_formula <- present_mask[["formula_v5"]] || present_mask[["formula_v6"]]
  has_canopus <- present_mask[["canopus_v5"]] || present_mask[["canopus_v6"]]
  has_structure <- present_mask[["structure_v5"]] ||
    present_mask[["structure_v6"]]

  # Detect SIRIUS version
  sirius_version <- if (
    present_mask[["formula_v6"]] || present_mask[["canopus_v6"]]
  ) {
    "6"
  } else if (present_mask[["formula_v5"]] || present_mask[["canopus_v5"]]) {
    "5"
  } else {
    "unknown"
  }

  if (!has_formula) {
    issues <- c(
      issues,
      "Missing formula identifications file (tried v5 and v6 names)"
    )
  }
  if (!has_canopus) {
    issues <- c(issues, "Missing CANOPUS summary file (tried v5 and v6 names)")
  }
  if (!has_structure) {
    issues <- c(
      issues,
      "Missing structure identifications file (tried v5 and v6 names)"
    )
  }

  # Count UNIQUE ANNOTATIONS from structure identifications file
  if (has_structure) {
    target_bname <- if (present_mask[["structure_v6"]]) {
      sirius_filenames[["structure_v6"]]
    } else {
      sirius_filenames[["structure_v5"]]
    }
    structure_error <- tryCatch(
      {
        structure_file <- if (is_zip) {
          target_in_zip <- zip_files[match(target_bname, basename(zip_files))]
          temp_dir <- tempfile(pattern = "sirius_check_")
          dir.create(temp_dir, recursive = TRUE)
          on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)
          utils::unzip(
            sirius_dir,
            files = target_in_zip,
            exdir = temp_dir
          )
        } else {
          file.path(sirius_dir, target_bname)
        }

        if (length(structure_file) == 1L && file.exists(structure_file)) {
          # Read first column of structure identifications to count rows
          structure_data <- safe_fread(
            file = structure_file,
            file_type = "SIRIUS structure identifications",
            na.strings = c("", "NA"),
            colClasses = "character",
            select = 1L
          )
          n_features <- nrow(structure_data)
          log_debug(
            "Counted %d unique annotations from %s",
            n_features,
            target_bname
          )
        }
        NULL
      },
      error = function(e) {
        conditionMessage(e)
      }
    )
    if (!is.null(structure_error)) {
      issues <- c(
        issues,
        paste0("Failed to read SIRIUS structure file: ", structure_error)
      )
    }
  }

  list(
    valid = length(issues) == 0L,
    has_formula = has_formula,
    has_canopus = has_canopus,
    has_structure = has_structure,
    n_features = n_features,
    is_zip = is_zip,
    sirius_version = sirius_version,
    issues = issues
  )
}
