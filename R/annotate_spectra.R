#' @title Annotate spectra
#'
#' @description Annotates MS/MS query spectra against one or more spectral
#'     libraries, computing similarity scores and returning best candidate
#'     annotations above a similarity threshold.
#'
#' @details This is an orchestration wrapper that performs:
#'   1. Input validation & normalization (query + libraries, numeric params).
#'   2. Query spectra import & light preprocessing (intensity cutoff).
#'   3. Library spectra import, cleaning of empty peak lists, optional polarity
#'      filtering, optional precursor-based library size reduction (when
#'      `approx = FALSE`). Libraries are processed one at a time so peak memory
#'      stays bounded by a single library instead of the full library set.
#'   4. Similarity computation via `calculate_entropy_and_similarity()`.
#'   5. Candidate metadata extraction (formula, name, etc.).
#'   6. Result shaping: derive error (mz), select canonical output columns,
#'      threshold filtering, keep best per feature, library, structure
#'      (without stereochemistry) and adduct.
#'   7. Export of parameters & results to the configured output path.
#'
#' If no annotations are produced (empty inputs or below threshold), a
#' standardized empty template (see `fake_annotations_columns()`) is exported
#' to ensure downstream code receives expected columns.
#'
#' @section Error handling:
#'   The function performs strict validation and logs informative messages.
#'   File existence is checked early. A failure of the similarity computation
#'   stops the step.
#'
#' @section Performance:
#'   Library precursor reduction (when `approx = FALSE`) limits similarity
#'   computation to precursor-tolerant spectra, reducing complexity for large
#'   libraries.
#'
#' @include adducts_utils.R
#' @include calculate_entropy_and_similarity.R
#' @include calculate_mass_of_m.R
#' @include coerce_utils.R
#' @include columns_utils.R
#' @include export_output.R
#' @include export_params.R
#' @include logs_utils.R
#' @include predicates_utils.R
#' @include safe_fread.R
#' @include select_annotations_columns.R
#' @include validations_utils.R
#' @include adduct_universe.R
#' @include harmonize_adducts.R
#' @include get_params.R
#' @include parse_adduct.R
#' @include annotate_masses.R
#' @include annotate_masses_consistency.R
#' @include assert_utils.R
#' @include import_spectra.R
#' @include get_spectra_ids.R
#' @include sanitize_data.R
#' @include annotate_spectra_matching.R
#' @include annotate_spectra_ms1_tracker.R
#'
#' @param input [character] Path to the query spectral file (.mgf).
#' @param libraries [character] Vector or list of library spectral file paths.
#'     If there are several, those whose file name marks the other polarity
#'     (`neg` or `pos`) are left out
#'   (.mgf / Spectra-supported). Must contain at least one path. If not given,
#'   those of the parameters and your own one, when
#'   [prepare_libraries_spectra()] prepared it.
#' @param polarity [character] MS polarity; one of `VALID_MS_MODES` ("pos",
#'     "neg").
#' @param output [character] Output file path (the function writes a tabular
#'     file here).
#' @param method [character] Similarity method; one of
#'     `VALID_SIMILARITY_METHODS`.
#' @param threshold [numeric] Minimal similarity score to retain candidates
#'     (0-1).
#' @param ppm [numeric] Relative mass tolerance (ppm) for MS/MS matching.
#' @param dalton [numeric] Absolute mass tolerance (Daltons) for MS/MS matching.
#' @param cutoff [numeric] Intensity cutoff under which MS2 fragments are
#'     removed.
#'     Non-negative numeric, or NULL for no absolute threshold.
#' @param min_fragments [integer] Minimum number of fragment peaks a spectrum
#'     must have after cleaning to be retained (default: 2).
#' @param relative_intensity [numeric] Relative base-peak intensity cutoff in
#'     `[0, 1)` applied before peak normalization during sanitization.
#' @param adaptive_noise [logical] Whether to apply adaptive m/z-aware MS2
#'     noise-floor denoising and local minor-peak density cap during
#'     sanitization.
#' @param artifact_min_prevalence [numeric] Minimum precursor prevalence fraction
#'     before warning on recurring MS2 artifact peaks, or `NULL` to disable.
#' @param mask_recurring_artifacts [logical] Remove flagged recurring MS2
#'     artifact peaks during sanitization when `TRUE`.
#' @param qutoff `r lifecycle::badge("deprecated")` Use `cutoff` instead.
#' @param approx [logical] If TRUE perform matching ignoring precursor masses
#'     (broader, slower); if FALSE restrict library to precursor-tolerant
#'     spectra first.
#' @param ms1_annotations Optional path or data frame containing
#'   `annotate_masses()` output. When provided, query adducts are taken from
#'   the MS1 primary assignment (preferably `primary` + `supported_strong`) by
#'   `feature_id`, and MGF adduct metadata is used only as fallback.
#'
#' @return Character scalar: the output file path (invisible). Side effect:
#'     writes the annotations table to `output`. In it,
#'     `candidate_structure_error_mz` is the precursor `m/z` of the query minus
#'     the one of the library spectrum, which can itself be a measured value. If
#'     the library spectrum has no adduct, `candidate_adduct` is the one of the
#'     feature if it agrees with the exact mass given by the library (`EXACTMASS`
#'     in raw files), and missing otherwise.
#'
#' @family annotation
#' @concept EDAM:operation_3801 Spectral library search
#' @concept EDAM:operation_3214 Spectral analysis
#' @concept EDAM:data_0943 Mass spectrum
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' get_file(
#'   url = get_default_paths()$urls$examples$spectra_mini,
#'   export = get_params(step = "annotate_spectra")$files$spectral$raw
#' )
#' get_file(
#'   url = get_default_paths()$urls$examples$spectral_lib_mini$with_rt,
#'   export = get_default_paths()$data$source$libraries$spectra$exp$with_rt
#' )
#' annotate_spectra(
#'   libraries = get_default_paths()$data$source$libraries$spectra$exp$with_rt
#' )
#' unlink("data", recursive = TRUE)
#' }
annotate_spectra <- function(
  input = NULL,
  libraries = NULL,
  polarity = NULL,
  output = NULL,
  method = NULL,
  threshold = NULL,
  ppm = NULL,
  dalton = NULL,
  cutoff = NULL,
  min_fragments = NULL,
  relative_intensity = NULL,
  adaptive_noise = NULL,
  artifact_min_prevalence = NULL,
  mask_recurring_artifacts = NULL,
  approx = NULL,
  ms1_annotations = NULL,
  qutoff = deprecated()
) {
  if (lifecycle::is_present(qutoff)) {
    lifecycle::deprecate_warn(
      "2.13.0",
      "tima::annotate_spectra(qutoff)",
      "tima::annotate_spectra(cutoff)"
    )
    cutoff <- qutoff
  }

  missing_libs <- missing(libraries)
  missing_rel <- missing(relative_intensity)
  missing_adapt <- missing(adaptive_noise)
  missing_amp <- missing(artifact_min_prevalence)
  missing_mask <- missing(mask_recurring_artifacts)

  params <- .resolve_step_defaults(
    step = "annotate_spectra",
    paths = list(
      input = c("files", "spectral", "raw"),
      libraries = c("files", "libraries", "spectral"),
      polarity = c("ms", "polarity"),
      output = c("files", "annotations", "raw", "spectral", "spectral"),
      method = c("similarities", "methods", "annotations"),
      threshold = c("similarities", "thresholds", "annotations"),
      ppm = c("ms", "tolerances", "mass", "ppm", "ms2"),
      dalton = c("ms", "tolerances", "mass", "dalton", "ms2"),
      cutoff = c("ms", "thresholds", "ms2", "intensity"),
      min_fragments = c("ms", "thresholds", "ms2", "min_fragments"),
      relative_intensity = c("ms", "thresholds", "ms2", "relative_intensity"),
      adaptive_noise = c("ms", "thresholds", "ms2", "adaptive_noise"),
      artifact_min_prevalence = c(
        "ms",
        "thresholds",
        "ms2",
        "artifact_min_prevalence"
      ),
      mask_recurring_artifacts = c(
        "ms",
        "thresholds",
        "ms2",
        "mask_recurring_artifacts"
      ),
      approx = c("annotations", "ms2approx")
    )
  )
  if (missing_libs) {
    libraries <- .add_own_spectral_library(libraries)
  }
  if (missing_rel) {
    relative_intensity <- relative_intensity %||% DEFAULT_MS2_RELATIVE_INTENSITY
  }
  if (missing_adapt) {
    adaptive_noise <- adaptive_noise %||% DEFAULT_MS2_ADAPTIVE_NOISE
  }
  if (missing_amp) {
    artifact_min_prevalence <- artifact_min_prevalence %||%
      DEFAULT_MS2_ARTIFACT_MIN_PREVALENCE
  }
  if (missing_mask) {
    mask_recurring_artifacts <- mask_recurring_artifacts %||%
      DEFAULT_MS2_MASK_RECURRING_ARTIFACTS
  }

  cfg <- .validate_annotate_spectra_inputs(
    input = input,
    libraries = libraries,
    polarity = polarity,
    output = output,
    method = method,
    threshold = threshold,
    ppm = ppm,
    dalton = dalton,
    cutoff = cutoff,
    approx = approx
  )
  output_path <- cfg$output_path
  input_vec <- cfg$input_vec
  libs_vec <- cfg$libs_vec

  recoverable_issues <- .preflight_check_mgf_inputs(input_vec)
  if (length(recoverable_issues) > 0L) {
    .annotate_spectra_warn_no_ms2(recoverable_issues, input_vec)
    return(annotate_spectra_handle_empty_result(output_path, params))
  }

  missing_lib <- libs_vec[!file.exists(libs_vec)]
  if (length(missing_lib) > 0L) {
    .abort_text(
      c(
        "library file(s) not found",
        "x" = paste(missing_lib, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  log_info("Starting spectral annotation in %s mode", polarity)
  log_debug(
    "Method: %s, Threshold: %.2f, PPM: %.2f, Dalton: %.2f",
    method,
    threshold,
    ppm,
    dalton
  )

  import_args <- list(
    input_vec,
    cutoff = cutoff,
    dalton = dalton,
    min_fragments = min_fragments,
    polarity = polarity,
    ppm = ppm
  )
  import_formals <- names(formals(import_spectra))
  if (any(c("...", "relative_intensity") %in% import_formals)) {
    import_args$relative_intensity <- relative_intensity
    import_args$artifact_min_prevalence <- artifact_min_prevalence
    import_args$mask_recurring_artifacts <- mask_recurring_artifacts
  }
  if (any(c("...", "adaptive_noise") %in% import_formals)) {
    import_args$adaptive_noise <- adaptive_noise
  }
  query_sp <- do.call(import_spectra, import_args)
  if (length(query_sp) == 0L) {
    return(annotate_spectra_handle_empty_result(
      output_path,
      params,
      "No query spectra loaded"
    ))
  }

  n_ms1_skipped <- attr(query_sp, "tima_ms1_skipped")
  if (isTRUE(is.numeric(n_ms1_skipped) && n_ms1_skipped > 0L)) {
    .warn_text(
      paste0(
        "Skipped ",
        n_ms1_skipped,
        " MS1 (non-MS2) spectrum(s) during import; ",
        "MS1-only features cannot be annotated by spectral matching."
      ),
      class = "tima_ms1_skipped_warning",
      call = NULL
    )
  }

  query_precursors <- get_precursors(query_sp)
  query_meta <- build_query_metadata(
    query_sp = query_sp,
    query_precursors = query_precursors,
    ms1_annotations = ms1_annotations
  )

  libs_vec <- filter_library_paths_by_polarity(libs_vec, polarity)
  if (length(libs_vec) == 0L) {
    return(annotate_spectra_handle_empty_result(
      output_path,
      params,
      "No libraries remain after polarity filtering"
    ))
  }

  match_res <- .run_library_spectral_matching(
    libs_vec = libs_vec,
    query_sp = query_sp,
    query_meta = query_meta,
    query_precursors = query_precursors,
    ms1_annotations = ms1_annotations,
    polarity = polarity,
    method = method,
    threshold = threshold,
    ppm = ppm,
    dalton = dalton,
    approx = approx
  )
  if (match_res$n_lib_count == 0L) {
    msg <- if (isFALSE(approx)) {
      "No spectra remain after precursor-based reduction"
    } else {
      "No spectra left in library after cleaning"
    }
    return(annotate_spectra_handle_empty_result(output_path, params, msg))
  }

  .finalize_and_export_spectral_annotations(
    df_final = match_res$df_final,
    n_query_count = length(query_sp),
    n_lib_count = match_res$n_lib_count,
    threshold = threshold,
    output_path = output_path,
    params = params
  )
}

#' @noRd
.validate_annotate_spectra_inputs <- function(
  input,
  libraries,
  polarity,
  output,
  method,
  threshold,
  ppm,
  dalton,
  cutoff,
  approx
) {
  output_path <- resolve_annotation_output(output)
  assert_choice(polarity, VALID_MS_MODES, "polarity")
  assert_choice(method, VALID_SIMILARITY_METHODS, "method")
  assert_flag(approx, "approx")
  assert_scalar_numeric(threshold, "threshold", min = 0, max = 1)
  assert_scalar_numeric(ppm, "ppm", min = 0)
  assert_scalar_numeric(dalton, "dalton", min = 0)
  if (!is.null(cutoff) && (!is.numeric(cutoff) || cutoff < 0)) {
    cli::cli_abort(
      "{.arg cutoff} must be non-negative or NULL, got {.val {cutoff}}",
      class = "tima_validation_error"
    )
  }

  input_vec <- normalize_input_files(input, "Input")
  libs_vec <- normalize_input_files(libraries, "Library")
  if (length(libs_vec) == 0L) {
    cli::cli_abort(
      "at least one library must be provided",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  list(output_path = output_path, input_vec = input_vec, libs_vec = libs_vec)
}

#' @noRd
.preflight_check_mgf_inputs <- function(input_vec) {
  log_debug("Running pre-flight checks on input MGF files...")
  unlist(
    lapply(input_vec, function(mgf) {
      pf <- sanitize_mgf(file = mgf, file_type = "MGF spectra")
      fatal <- .preflight_mgf_fatal_issues(pf)
      if (length(fatal) > 0L) {
        tima_abort(
          problem = "Input data validation failed",
          received = paste(fatal, collapse = "; "),
          fix = paste(
            "1. Review the error messages above",
            "2. Fix the identified issues in your input files",
            "3. Re-run the validation",
            sep = "\n"
          ),
          class = c("tima_validation_error", "tima_error")
        )
      }
      if (length(pf$issues) > 0L) pf$issues else character(0L)
    }),
    use.names = FALSE
  ) %||%
    character(0L)
}

#' @noRd
.run_library_spectral_matching <- function(
  libs_vec,
  query_sp,
  query_meta,
  query_precursors,
  ms1_annotations,
  polarity,
  method,
  threshold,
  ppm,
  dalton,
  approx
) {
  ms1_zero_tracker <- if (
    !is.null(ms1_annotations) && is.numeric(threshold) && threshold <= 0
  ) {
    init_ms1_zero_tracker(
      ms1_annotations = ms1_annotations,
      query_meta = query_meta,
      dalton = dalton,
      ppm = ppm
    )
  } else {
    NULL
  }

  lib_results <- lapply(libs_vec, function(lib_path) {
    spectral_library <- import_and_clean_library_collection(
      c(lib_path),
      dalton = dalton,
      polarity = polarity,
      ppm = ppm,
      approx = approx,
      query_precursors = query_precursors,
      query_adducts = query_meta$query_adduct
    )

    n_sp <- length(spectral_library)
    if (n_sp == 0L) {
      return(list(n_lib = 0L, chunk = NULL))
    }

    log_library_stats(spectral_library)
    if (!is.null(ms1_zero_tracker)) {
      update_ms1_zero_tracker(ms1_zero_tracker, spectral_library)
    }

    sim_chunk <- compute_similarity_safe(
      lib_sp = spectral_library,
      query_sp = query_sp,
      query_meta = query_meta,
      method = method,
      dalton = dalton,
      ppm = ppm,
      threshold = threshold,
      approx = approx,
      query_precursors = query_precursors
    )

    df_chunk <- NULL
    if (nrow(sim_chunk) > 0L) {
      lib_precursors_all <- attr(sim_chunk, "lib_precursors_raw")
      lib_adducts_all <- attr(sim_chunk, "lib_adducts_raw")
      all_target_ids <- unique(sim_chunk$target_id)
      meta <- build_library_metadata(
        spectral_library,
        lib_precursors_all,
        target_ids = all_target_ids,
        target_adduct_raw = lib_adducts_all[all_target_ids]
      )
      df_chunk <- finalize_results(
        df_sim = tidytable::as_tidytable(x = sim_chunk),
        meta = meta,
        query_meta = query_meta,
        dalton = dalton,
        ppm = ppm
      )
    }

    list(n_lib = n_sp, chunk = df_chunk)
  })

  n_lib_count <- sum(vapply(lib_results, `[[`, integer(1L), "n_lib"))
  df_chunks <- Filter(
    function(x) !is.null(x) && nrow(x) > 0L,
    lapply(lib_results, `[[`, "chunk")
  )
  rm(lib_results)

  df_final <- if (length(df_chunks) > 0L) {
    tidytable::bind_rows(df_chunks)
  } else {
    tidytable::tidytable()
  }
  rm(df_chunks)

  if (!is.null(ms1_zero_tracker)) {
    zero_df <- finalize_ms1_zero_tracker(
      tracker = ms1_zero_tracker,
      df_final = df_final
    )
    if (nrow(zero_df) > 0L) {
      df_final <- if (nrow(df_final) > 0L) {
        tidytable::bind_rows(df_final, zero_df)
      } else {
        zero_df
      }
    }
  }

  list(n_lib_count = n_lib_count, df_final = df_final)
}

#' @noRd
.finalize_and_export_spectral_annotations <- function(
  df_final,
  n_query_count,
  n_lib_count,
  threshold,
  output_path,
  params
) {
  log_info(
    "Annotating %d query spectra against %d library references",
    n_query_count,
    n_lib_count
  )

  if (nrow(df_final) == 0L) {
    return(annotate_spectra_handle_empty_result(
      output_path,
      params,
      sprintf(
        "All candidates fell below threshold (%s) or were duplicates",
        threshold
      )
    ))
  }

  if (
    nrow(df_final) > 0L && "candidate_score_similarity" %in% names(df_final)
  ) {
    log_similarity_distribution(
      scores = df_final$candidate_score_similarity,
      title = "Here is the distribution of annotation similarity scores (0.1 bins):"
    )
  }

  log_info(
    "%d Candidates annotated on %d features (threshold >= %s).",
    tidytable::n_distinct(df_final$candidate_structure_smiles_no_stereo),
    tidytable::n_distinct(df_final$feature_id),
    threshold
  )

  persist_annotation_parameters(params)
  export_output(x = df_final, file = output_path)
  invisible(output_path)
}

#' @keywords internal
resolve_annotation_output <- function(output) {
  if (!is.character(output)) {
    cli::cli_abort(
      "output path must be a character string",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (length(output) == 0L) {
    cli::cli_abort(
      "output must contain at least one file path",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  output[[1L]]
}

#' @keywords internal
normalize_input_files <- function(x, label) {
  if (is.list(x)) {
    x <- unlist(x, use.names = FALSE)
  }
  if (!is.character(x)) {
    .abort_text(
      paste0(label, " elements must be character strings"),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  x
}


#' @keywords internal
persist_annotation_parameters <- function(params) {
  export_params(parameters = params, step = "annotate_spectra")
  invisible(NULL)
}

#' @keywords internal
annotate_spectra_handle_empty_result <- function(path, params, message = NULL) {
  if (!is.null(message)) {
    log_warn(message)
  }
  persist_annotation_parameters(params)
  log_warn("Returning empty annotation template")
  empty <- fake_annotations_columns()
  export_output(x = empty, file = path)
  invisible(path)
}

#' Classify pre-flight MGF issues as recoverable or fatal.
#'
#' "No spectra" / "No MS2 spectra found" are recoverable: spectral
#' annotation has nothing to match, so the caller emits a single
#' user-facing warning and returns an empty template. Any other issue
#' (mismatched BEGIN/END IONS, missing PEPMASS, parse failures) is fatal.
#'
#' @param result List returned by [sanitize_mgf()].
#' @return Character vector of *fatal* issues only (may be empty).
#' @noRd
.preflight_mgf_fatal_issues <- function(result) {
  if (isTRUE(result$valid)) {
    return(character(0L))
  }
  is_recoverable <- function(issue) {
    grepl("No spectra found", issue, ignore.case = TRUE) ||
      grepl(
        "No MS2 spectra found",
        issue,
        ignore.case = TRUE
      )
  }
  issues <- result$issues
  if (!is.character(issues)) {
    return(character(0L))
  }
  fatal <- issues[!vapply(issues, is_recoverable, logical(1L))]
  fatal
}

#' Emit a single actionable warning for "no usable MS2 spectra" inputs.
#'
#' Collapses the per-file recoverable issues (empty MGF, MS1-only MGF, or a
#' mix) into one user-facing warning so the pipeline does not abort. The
#' message states: (a) no MS2 spectra were found, (b) MS1-only data cannot be
#' annotated by spectral matching, (c) what the user can do.
#'
#' @param issues Character vector of recoverable pre-flight issue messages.
#' @param files Character vector of input MGF file paths.
#' @return Invisible NULL; emits one `cli::cli_warn()`.
#' @keywords internal
.annotate_spectra_warn_no_ms2 <- function(issues, files) {
  n_files <- length(files)
  has_empty <- any(grepl("No spectra found", issues, ignore.case = TRUE))
  has_ms1 <- any(grepl("No MS2 spectra found", issues, ignore.case = TRUE))

  if (has_empty && has_ms1) {
    detail <- paste0(
      "One or more input files are empty (no spectra) and one or more ",
      "contain only MS1 (precursor) spectra with no MS2 fragment peaks."
    )
  } else if (has_empty) {
    detail <- paste0(
      "One or more input files contain no spectra at all (",
      n_files,
      " file(s) checked)."
    )
  } else {
    detail <- paste0(
      "Input file(s) contain only MS1 (precursor) spectra with no MS2 ",
      "fragment peaks (",
      n_files,
      " file(s) checked)."
    )
  }

  .warn_text(
    c(
      "No MS2 spectra were found in the input file(s); ",
      "MS1-only data cannot be annotated by spectral matching.",
      "x" = detail,
      "i" = paste0(
        "Spectral annotation requires MS2 (fragment) peak lists. ",
        "Provide an MGF containing MS2 spectra, or supply MS1-level ",
        "annotations separately (e.g. via SIRIUS/CANOPUS or ",
        "annotate_masses)."
      )
    ),
    class = "tima_spectra_no_ms2_warning",
    call = NULL
  )
  invisible(NULL)
}

#' Spectral libraries of the parameters, next to the own one if prepared
#' @noRd
.add_own_spectral_library <- function(libraries) {
  own <- file.path(
    get_default_paths()$data$interim$libraries$spectra$exp$path,
    paste0(
      .get_configured_params("prepare_libraries_spectra")$names$libraries,
      c("_neg.rds", "_pos.rds")
    )
  )
  unique(c(unlist(libraries, use.names = FALSE), own[file.exists(own)]))
}
