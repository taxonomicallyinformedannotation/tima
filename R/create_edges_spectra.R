#' @title Create edges spectra
#'
#' @description This function creates molecular network edges based on MS2
#'     fragmentation spectra similarity. Compares all spectra against each
#'     other using spectral similarity metrics to identify related features.
#'     It annotates the resulting edges with community labels derived from
#'     the similarity network and retains only intra-community edges, so the
#'     edge file itself carries the community structure.
#'
#' @include create_edges.R
#' @include get_params.R
#' @include get_spectra_ids.R
#' @include import_spectra.R
#' @include logs_utils.R
#' @include export_output.R
#' @include export_params.R
#' @include annotate_spectra.R
#'
#' @param input [character] Path to the query MGF file containing spectra
#' @param output [character] Path for output edges file
#' @param name_source [character] Name of source feature column
#' @param name_target [character] Name of target feature column
#' @param method [character] Similarity method to use
#' @param threshold [numeric] Minimal similarity score of an edge.
#' @param matched_peaks [integer] Minimal number of matched peaks of an edge.
#' @param ppm [numeric] Relative mass tolerance in ppm
#' @param dalton [numeric] Absolute mass tolerance in Daltons
#' @param cutoff [numeric] Intensity cutoff below which MS2 fragments are
#'     removed. Non-negative numeric.
#' @param min_fragments [integer] Minimum number of fragment peaks a spectrum
#'     must have after cleaning to be retained
#' @param relative_intensity [numeric] Relative base-peak intensity cutoff in
#'     `[0, 1)` applied before peak normalization during sanitization
#' @param adaptive_noise [logical] Whether to apply adaptive m/z-aware MS2
#'     noise-floor denoising and local minor-peak density cap during
#'     sanitization
#' @param artifact_min_prevalence [numeric] Minimum precursor prevalence fraction
#'     before warning on recurring MS2 artifact peaks, or `NULL` to disable
#' @param mask_recurring_artifacts [logical] Remove flagged recurring MS2
#'     artifact peaks during sanitization when `TRUE`
#' @param resolution [numeric] Resolution of the weighted modularity
#'    optimized by Leiden community detection; 1 is standard modularity,
#'    higher values give more, smaller communities. Default: 1.
#' @param n_iterations [integer] Number of iterations for the Leiden algorithm.
#'    Ignored for Louvain. Default: 2.
#' @param seed [integer] Random seed for the community detection. `NULL`
#'    uses the session RNG state, so results vary between runs. Default: 42.
#' @param symmetric [logical] If `TRUE`, computes symmetric GNPS/cosine
#'    pairwise scores by averaging both directions. Default `FALSE` preserves
#'    exact `MsCoreUtils::join_gnps()` parity: when a peak has several partners
#'    within tolerance, the score depends on which spectrum comes first, so
#'    another order of the spectra can give other edges and components.
#'
#' @return Character string path to the created spectral edges file.
#'
#' @family workflow
#' @concept EDAM:operation_3927 Network analysis
#' @concept EDAM:operation_3214 Spectral analysis
#' @concept EDAM:data_0943 Mass spectrum
#' @concept EDAM:data_2600 Pathway or network
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' get_file(
#'   url = get_default_paths()$urls$examples$spectra_mini,
#'   export = get_params(step = "create_edges_spectra")$files$spectral$raw
#' )
#' create_edges_spectra()
#' unlink("data", recursive = TRUE)
#' }
create_edges_spectra <- function(
  input = NULL,
  output = NULL,
  name_source = NULL,
  name_target = NULL,
  method = NULL,
  threshold = NULL,
  matched_peaks = NULL,
  ppm = NULL,
  dalton = NULL,
  cutoff = NULL,
  min_fragments = NULL,
  relative_intensity = NULL,
  adaptive_noise = NULL,
  artifact_min_prevalence = NULL,
  mask_recurring_artifacts = NULL,
  resolution = 1,
  n_iterations = 2L,
  seed = 42L,
  symmetric = FALSE
) {
  missing_rel <- missing(relative_intensity)
  missing_adapt <- missing(adaptive_noise)
  missing_amp <- missing(artifact_min_prevalence)
  missing_mask <- missing(mask_recurring_artifacts)

  step_params <- .resolve_step_defaults(
    step = "create_edges_spectra",
    paths = list(
      input = c("files", "spectral", "raw"),
      output = c("files", "networks", "spectral", "edges", "raw", "spectral"),
      name_source = c("names", "source"),
      name_target = c("names", "target"),
      method = c("similarities", "methods", "edges"),
      threshold = c("similarities", "thresholds", "edges"),
      matched_peaks = c("similarities", "thresholds", "matched_peaks"),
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
      )
    )
  )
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
  ctx <- log_operation(
    "create_edges_spectra",
    method = method,
    n_input_files = length(input)
  )

  cols <- .validate_create_edges_spectra_inputs(
    input = input,
    output = output,
    name_source = name_source,
    name_target = name_target,
    method = method,
    ppm = ppm,
    dalton = dalton,
    cutoff = cutoff,
    resolution = resolution,
    n_iterations = n_iterations,
    seed = seed,
    symmetric = symmetric
  )
  source_col <- cols$source_col
  target_col <- cols$target_col

  export_params(parameters = step_params, step = "create_edges_spectra")

  log_info("Creating spectral similarity network edges")
  log_debug("Parameters - Method: %s", method)
  log_debug("Tolerances - PPM: %.2f, Dalton: %.2f", ppm, dalton)

  import_args <- list(
    input,
    cutoff = cutoff,
    dalton = dalton,
    min_fragments = min_fragments,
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
  spectra <- do.call(import_spectra, import_args)

  if (length(spectra) <= 1L) {
    return(.handle_sparse_spectra_edges(
      spectra = spectra,
      output = output,
      source_col = source_col,
      target_col = target_col
    ))
  }

  idz <- get_spectra_ids(spectra)
  if (is.null(idz)) {
    cli::cli_abort(
      c(
        "query spectra carry no feature identifier",
        "i" = "Add a FEATURE_ID= line to each spectrum"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  log_info("======================================")
  log_info("Take yourself a break, you deserve it.")
  log_info("======================================")

  nspecz <- length(spectra)
  fragz <- spectra@backend@peaksData
  precz <- get_precursors(spectra)

  edges <- create_edges(
    frags = fragz,
    nspecs = nspecz,
    precs = precz,
    method = method,
    ms2_tolerance = dalton,
    ppm_tolerance = ppm,
    threshold = threshold,
    matched_peaks = matched_peaks,
    assume_sanitized = TRUE,
    symmetric = symmetric
  )

  entropy <- vapply(
    X = fragz,
    FUN = msentropy::calculate_spectral_entropy,
    FUN.VALUE = numeric(1),
    USE.NAMES = FALSE
  )
  npeaks <- vapply(X = fragz, FUN = nrow, FUN.VALUE = numeric(1))
  rm(nspecz, fragz)

  rm(spectra)

  edges <- .normalize_edge_table_ids(
    edge_table = edges,
    idz = idz,
    source_col = source_col,
    target_col = target_col
  )

  entropy_df <- tidytable::tidytable(
    source = idz,
    feature_spectrum_entropy = as.character(entropy),
    feature_spectrum_peaks = as.character(npeaks)
  )
  names(entropy_df)[1L] <- source_col
  entropy_df <- entropy_df[!duplicated(entropy_df[[source_col]]), ]
  rm(entropy, npeaks, idz)

  community_result <- .build_components_from_edges(
    edges = edges,
    name_source = source_col,
    name_target = target_col,
    resolution = resolution,
    n_iterations = n_iterations,
    seed = seed,
    label_column = "community_id",
    cut_to_communities = FALSE,
    populate_edges = FALSE
  )

  edges <- .attach_edge_entropy_and_peaks(
    edges = edges,
    entropy_df = entropy_df,
    source_col = source_col,
    target_col = target_col
  )

  edges <- .prune_and_retain_isolated_edges(
    edges = edges,
    community_result = community_result,
    source_col = source_col,
    target_col = target_col,
    entropy_df = entropy_df
  )
  rm(entropy_df)

  log_info(
    "Found %d communities using %s",
    length(unique(community_result$component_membership)),
    community_result$method_used
  )

  export_output(x = edges, file = output)
  n_edges <- nrow(edges)
  n_features <- length(unique(c(
    unique(edges[[source_col]]),
    unique(edges[[target_col]])
  )))
  rm(edges)
  log_info("Edges written to: %s", output)

  log_complete(ctx, n_edges = n_edges, n_features = n_features)
  invisible(output)
}

#' @noRd
.is_valid_scalar_num <- function(x, min_val = -Inf, strict_min = FALSE) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x)) {
    return(FALSE)
  }
  if (strict_min) x > min_val else x >= min_val
}

#' @noRd
.resolve_edge_col_name <- function(name, default_name) {
  if (
    is.null(name) ||
      length(name) != 1L ||
      !is.character(name) ||
      !nzchar(name)
  ) {
    return(default_name)
  }
  as.character(name)
}

#' @noRd
.validate_create_edges_input_files <- function(input) {
  if (is.list(input)) {
    input_vec <- unlist(input)
    if (!is.character(input_vec)) {
      cli::cli_abort(
        "all input elements must be character strings",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
    missing_files <- input_vec[!file.exists(input_vec)]
    if (length(missing_files) > 0L) {
      cli::cli_abort(
        c(
          "input file(s) not found",
          "x" = paste(missing_files, collapse = ", ")
        ),
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
    return(invisible(NULL))
  }
  if (!is.character(input) || length(input) != 1L) {
    cli::cli_abort(
      "input must be a single character string or a list of character strings",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (!file.exists(input)) {
    cli::cli_abort(
      c("input file not found", "x" = input),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  invisible(NULL)
}

#' @noRd
.validate_create_edges_spectra_inputs <- function(
  input,
  output,
  name_source,
  name_target,
  method,
  ppm,
  dalton,
  cutoff,
  resolution,
  n_iterations,
  seed,
  symmetric = FALSE
) {
  if (!method %in% VALID_SIMILARITY_METHODS) {
    cli::cli_abort(
      "{.arg method} must be one of {.or {.val {VALID_SIMILARITY_METHODS}}}, not {.val {method}}",
      class = "tima_validation_error"
    )
  }
  if (!.is_valid_scalar_num(cutoff, min_val = 0, strict_min = FALSE)) {
    cli::cli_abort(
      "{.arg cutoff} must be a non-negative number, got {.val {cutoff}}",
      class = "tima_validation_error"
    )
  }
  if (!.is_valid_scalar_num(resolution, min_val = 0, strict_min = TRUE)) {
    cli::cli_abort(
      "{.arg resolution} must be a positive number, got {.val {resolution}}",
      class = "tima_validation_error"
    )
  }
  if (!.is_valid_scalar_num(n_iterations, min_val = 1, strict_min = FALSE)) {
    cli::cli_abort(
      "{.arg n_iterations} must be a positive integer, got {.val {n_iterations}}",
      class = "tima_validation_error"
    )
  }
  if (!is.null(seed) && !.is_valid_scalar_num(seed)) {
    cli::cli_abort(
      "{.arg seed} must be NULL or a single numeric value, got {.val {seed}}",
      class = "tima_validation_error"
    )
  }
  if (!.is_valid_scalar_num(ppm, min_val = 0, strict_min = TRUE)) {
    cli::cli_abort(
      "{.arg ppm} must be a positive number, got {.val {ppm}}",
      class = "tima_validation_error"
    )
  }
  if (!.is_valid_scalar_num(dalton, min_val = 0, strict_min = TRUE)) {
    cli::cli_abort(
      "{.arg dalton} must be a positive number, got {.val {dalton}}",
      class = "tima_validation_error"
    )
  }
  .assert_single_char(output, "output")
  validate_logical(symmetric, param_name = "symmetric")
  .validate_create_edges_input_files(input)

  list(
    source_col = .resolve_edge_col_name(name_source, "source"),
    target_col = .resolve_edge_col_name(name_target, "target")
  )
}

#' @noRd
.handle_sparse_spectra_edges <- function(
  spectra,
  output,
  source_col,
  target_col
) {
  if (length(spectra) == 0L) {
    n_ms1_skipped <- attr(spectra, "tima_ms1_skipped")
    if (isTRUE(n_ms1_skipped > 0L)) {
      cli::cli_warn(
        paste0(
          "Skipped ",
          n_ms1_skipped,
          " MS1 (non-MS2) spectrum(s) during import; ",
          "MS1-only features cannot be annotated by spectral matching."
        ),
        class = "tima_ms1_skipped_warning",
        call = NULL
      )
    } else {
      cli::cli_warn(
        c(
          "No MS2 spectra were found in the input file(s); ",
          "MS1-only data cannot be annotated by spectral matching.",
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
    }
    log_warn("No usable MS2 spectra found - writing empty edge file")
    edges <- empty_spectral_edges(source_col, target_col)
    export_output(x = edges, file = output)
    return(output)
  }

  log_warn(
    "Only %d spectrum found - need at least 2 for network edges",
    length(spectra)
  )
  edges <- empty_spectral_edges(source_col, target_col)
  export_output(x = edges, file = output)
  output
}

#' @noRd
.normalize_edge_table_ids <- function(
  edge_table,
  idz,
  source_col,
  target_col
) {
  if ("feature_id" %in% names(edge_table)) {
    names(edge_table)[names(edge_table) == "feature_id"] <- source_col
  }
  if ("target_id" %in% names(edge_table)) {
    names(edge_table)[names(edge_table) == "target_id"] <- target_col
  }
  edge_table[[source_col]] <- idz[edge_table[[source_col]]]
  edge_table[[target_col]] <- idz[edge_table[[target_col]]]
  edge_table[!is.na(edge_table[[source_col]]), , drop = FALSE]
}

#' @noRd
.attach_edge_entropy_and_peaks <- function(
  edges,
  entropy_df,
  source_col,
  target_col
) {
  idx_ent <- fastmatch::fmatch(edges[[source_col]], entropy_df[[source_col]])
  edges$feature_spectrum_entropy <- entropy_df$feature_spectrum_entropy[idx_ent]
  edges$feature_spectrum_peaks <- entropy_df$feature_spectrum_peaks[idx_ent]

  missing_ent <- fastmatch::fmatch(
    entropy_df[[source_col]],
    edges[[source_col]],
    nomatch = 0L
  ) ==
    0L
  if (any(missing_ent)) {
    extra_ent <- entropy_df[missing_ent, ]
    extra_ent[[target_col]] <- extra_ent[[source_col]]
    edges <- tidytable::bind_rows(edges, extra_ent)
  }

  if (
    !"candidate_score_similarity" %in% names(edges) && "score" %in% names(edges)
  ) {
    edges$candidate_score_similarity <- as.numeric(edges$score)
  }
  if (
    !"candidate_count_similarity_peaks_matched" %in% names(edges) &&
      "matched_peaks" %in% names(edges)
  ) {
    edges$candidate_count_similarity_peaks_matched <- as.integer(
      edges$matched_peaks
    )
  }
  legacy_columns <- intersect(c("score", "matched_peaks"), names(edges))
  if (length(legacy_columns) > 0L) {
    edges <- edges[, setdiff(names(edges), legacy_columns), with = FALSE]
  }
  edges
}

#' @noRd
.prune_and_retain_isolated_edges <- function(
  edges,
  community_result,
  source_col,
  target_col,
  entropy_df = NULL
) {
  pre_cut_features <- unique(c(
    unique(edges[[source_col]]),
    unique(edges[[target_col]])
  ))

  if (nrow(edges) > 0L && length(community_result$component_membership) > 0L) {
    empty_template <- edges[0L, , drop = FALSE]
    edges <- .prune_intra_community_edges(
      edges = edges,
      component_membership = community_result$component_membership,
      name_source = source_col,
      name_target = target_col
    )

    if (nrow(edges) == 0L) {
      log_warn(
        "No intra-community edges remained after community cut; keeping only isolated features"
      )
      edges <- empty_template
    }

    # The attributes of a feature are read from the rows it is the source of
    isolated_features <- setdiff(pre_cut_features, edges[[source_col]])

    if (length(isolated_features) > 0L) {
      ent_vals <- rep.int(NA_character_, length(isolated_features))
      pk_vals <- rep.int(NA_character_, length(isolated_features))
      if (!is.null(entropy_df) && nrow(entropy_df) > 0L) {
        iso_idx <- fastmatch::fmatch(
          isolated_features,
          entropy_df[[source_col]]
        )
        ent_vals <- entropy_df$feature_spectrum_entropy[iso_idx]
        pk_vals <- entropy_df$feature_spectrum_peaks[iso_idx]
      }
      isolated_edges <- tidytable::tidytable(
        source = isolated_features,
        target = isolated_features,
        feature_spectrum_entropy = ent_vals,
        feature_spectrum_peaks = pk_vals,
        candidate_score_similarity = NA_real_,
        candidate_count_similarity_peaks_matched = NA_integer_
      )
      names(isolated_edges)[1:2] <- c(source_col, target_col)
      edges <- tidytable::bind_rows(edges, isolated_edges)
    }
  }
  edges
}

#' Build an empty spectral-edges template with the correct schema.
#'
#' Used by `create_edges_spectra()` when no usable MS2 spectra remain
#' (MS1-only / empty / malformed-filtered inputs) so that downstream targets
#' receive a valid (zero-row) edges file instead of a crashing pipeline.
#'
#' @param source_col [character] Name to use for the source column.
#' @param target_col [character] Name to use for the target column.
#' @return A zero-row `tidytable`/`data.table` with the spectral edges schema.
#' @keywords internal
empty_spectral_edges <- function(source_col, target_col) {
  edges <- tidytable::tidytable(
    source = character(0L),
    target = character(0L),
    feature_spectrum_entropy = numeric(0L),
    feature_spectrum_peaks = integer(0L),
    candidate_score_similarity = numeric(0L),
    candidate_count_similarity_peaks_matched = integer(0L)
  )
  names(edges)[1:2] <- c(source_col, target_col)
  edges
}
