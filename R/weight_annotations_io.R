#' Validate Inputs for weight_annotations
#'
#' @description Internal helper to validate all input parameters for
#'     weight_annotations.
#' Checks file existence, data types, ranges, and logical consistency of
#'     weights.
#'     Stops execution with informative messages if any condition is violated.
#'
#' @include add_xrefs_to_annotations.R
#' @include columns_utils.R
#' @include constants.R
#' @include safe_fread.R
#' @include validations_utils.R
#' @include weight_annotations_params.R
#'
#' @param library Character, path to library file (required).
#' @param components Character, path to components file (required).
#' @param edges Character, path to edges file (required).
#' @param taxa Character, path to taxa file (required).
#' @param annotations Character vector, paths to annotation files (required).
#' @param str_stereo Character, path to stereo structures file (optional).
#' @param org_tax_ott Character, path to organism taxonomy file (optional).
#' @param canopus Character, path to canopus file (optional).
#' @param formula Character, path to formula file (optional).
#' @param minimal_ms1_condition Character, "OR" or "AND".
#' @param weight_spectral Numeric (0-Inf), weight for spectral score.
#' @param weight_chemical Numeric (0-Inf), weight for chemical score.
#' @param weight_biological Numeric (0-Inf), weight for biological score.
#' @param minimal_consistency Numeric (0-1), min consistency threshold.
#' @param minimal_ms1_bio Numeric (0-1), min biological score for MS1.
#' @param minimal_ms1_chemo Numeric (0-1), min chemical score for MS1.
#' @param ms1_only Logical, filter for MS1-only annotations.
#' @param compounds_names Logical, include compound names.
#' @param high_evidence Logical, also restrict the full results table to
#'     high-evidence candidates (the filtered and mini tables always are).
#' @param remove_ties Logical, remove tied candidates.
#' @param summarize Logical, summarize to one row per feature.
#' @param force Logical, force execution (override warnings).
#' @param candidates_neighbors Integer >= 1, neighbors to keep.
#' @param candidates_final Integer >= 1, final candidates to keep.
#'
#' @return NULL (invisible). Stops execution if validation fails.
#' @keywords internal
validate_weight_annotations_inputs <- function(
  library,
  components,
  edges,
  taxa,
  annotations,
  str_stereo = NULL,
  org_tax_ott = NULL,
  canopus = NULL,
  formula = NULL,
  minimal_ms1_condition,
  weight_spectral,
  weight_chemical,
  weight_biological,
  minimal_consistency,
  minimal_ms1_bio,
  minimal_ms1_chemo,
  ms1_only,
  compounds_names,
  high_evidence,
  remove_ties,
  summarize,
  force,
  candidates_neighbors,
  candidates_final
) {
  required_files <- list(
    library = library,
    components = components,
    edges = edges,
    taxa = taxa
  )
  missing_required <- Filter(function(x) !file.exists(x), required_files)
  if (length(missing_required) > 0L) {
    .abort_text(
      c(
        "Required file(s) not found",
        "x" = paste(
          names(missing_required),
          missing_required,
          sep = " at ",
          collapse = "; "
        )
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  missing_annotations <- annotations[!file.exists(annotations)]
  if (length(missing_annotations) > 0L) {
    .abort_text(
      c(
        "Annotation file(s) not found",
        "x" = paste(missing_annotations, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  optional_files <- list(
    str_stereo = str_stereo,
    org_tax_ott = org_tax_ott,
    canopus = canopus,
    formula = formula
  )
  missing_opt <- names(optional_files)[vapply(
    optional_files,
    function(path) !is.null(path) && !file.exists(path),
    logical(1L)
  )]
  lapply(missing_opt, function(name) {
    log_warn(
      "Optional file '%s' not found at: %s",
      name,
      optional_files[[name]]
    )
  })

  .validate_weight_core_values(
    minimal_ms1_condition = minimal_ms1_condition,
    weight_spectral = weight_spectral,
    weight_chemical = weight_chemical,
    weight_biological = weight_biological,
    minimal_consistency = minimal_consistency,
    minimal_ms1_bio = minimal_ms1_bio,
    minimal_ms1_chemo = minimal_ms1_chemo,
    ms1_only = ms1_only,
    compounds_names = compounds_names,
    high_evidence = high_evidence,
    remove_ties = remove_ties,
    summarize = summarize,
    force = force,
    candidates_neighbors = candidates_neighbors,
    candidates_final = candidates_final
  )

  invisible(NULL)
}

#' Load and Prepare Annotation Tables
#'
#' @description Internal helper to load, combine, and filter annotation tables.
#'     Reads multiple annotation files, binds rows, and optionally filters to
#' retain only MS1-based annotations (those without MS2 similarity or SIRIUS CSI
#'     scores).
#'
#' @param annotations [character] Vector of file paths to annotation
#'     files.
#' @param ms1_only [logical] If TRUE, keep only annotations where both
#'     `candidate_score_similarity` and `candidate_score_sirius_csi` are NA,
#'     including the MS1 annotations that [filter_annotations()] marked as
#'     superseded by a spectral match.
#'
#' @return Data frame with combined (and optionally filtered) annotations.
#' @keywords internal
load_annotation_tables <- function(annotations, ms1_only) {
  log_debug("Loading %d annotation file(s)", length(annotations))
  annotation_table <- tryCatch(
    if (length(annotations) == 1L) {
      .safe_fread_selected_columns(
        file = annotations[[1L]],
        file_type = "annotation file 1",
        selector = select_weight_annotations_working_columns
      )
    } else {
      tbl_list <- Map(
        function(x, y) {
          .safe_fread_selected_columns(
            file = x,
            file_type = paste0("annotation file ", y),
            selector = select_weight_annotations_working_columns
          )
        },
        annotations,
        seq_along(annotations)
      )
      tidytable::as_tidytable(data.table::rbindlist(
        tbl_list,
        use.names = TRUE,
        fill = TRUE
      ))
    },
    error = function(e) {
      .abort_text(
        c("Failed to load annotation files", "x" = conditionMessage(e)),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )

  annotation_table <- .drop_empty_feature_ids(annotation_table)

  # MS1 annotations superseded by a spectral match only count without the latter
  if ("candidate_superseded" %in% names(annotation_table)) {
    if (!ms1_only) {
      annotation_table <- annotation_table[
        !annotation_table$candidate_superseded %in% c("TRUE", TRUE),
      ]
    }
    annotation_table$candidate_superseded <- NULL
  }

  if (ms1_only) {
    n_before <- nrow(annotation_table)
    nms_ann <- names(annotation_table)
    keep_mask <- rep(TRUE, n_before)
    if ("candidate_score_similarity" %in% nms_ann) {
      sim_num <- .parse_numeric_vector(
        annotation_table$candidate_score_similarity
      )
      keep_mask <- keep_mask & (is.na(sim_num) | sim_num <= 0)
    }
    if ("candidate_score_sirius_csi" %in% nms_ann) {
      keep_mask <- keep_mask &
        is.na(annotation_table$candidate_score_sirius_csi)
    }
    if ("candidate_score_sirius_confidence" %in% nms_ann) {
      conf_num <- .parse_numeric_vector(
        annotation_table$candidate_score_sirius_confidence
      )
      keep_mask <- keep_mask & (is.na(conf_num) | conf_num == 0)
    }
    if (!all(keep_mask)) {
      annotation_table <- annotation_table[which(keep_mask), ]
    }

    log_debug(
      "MS1-only filter: %d -> %d rows",
      n_before,
      nrow(annotation_table)
    )
  }

  if (nrow(annotation_table) == 0L) {
    log_warn("No annotations remaining after loading/filtering")
  }

  annotation_table
}

.join_one_supp_table <- function(joined_tbl, tbl) {
  if (nrow(tbl) == 0L) {
    return(joined_tbl)
  }
  by_cols <- intersect(names(joined_tbl), names(tbl))
  if (
    length(by_cols) == 1L &&
      anyDuplicated(tbl[[by_cols]]) == 0L &&
      !anyNA(tbl[[by_cols]])
  ) {
    key_col <- by_cols[[1L]]
    m_idx <- fastmatch::fmatch(joined_tbl[[key_col]], tbl[[key_col]])
    new_cols <- setdiff(names(tbl), key_col)
    if (length(new_cols) > 0L) {
      data.table::set(
        joined_tbl,
        j = new_cols,
        value = lapply(as.list(tbl)[new_cols], `[`, m_idx)
      )
    }
  } else if (
    length(by_cols) == 2L &&
      anyDuplicated(tbl[[by_cols[[1L]]]]) == 0L &&
      !anyNA(tbl[[by_cols[[1L]]]])
  ) {
    k1 <- by_cols[[1L]]
    k2 <- by_cols[[2L]]
    m_idx <- fastmatch::fmatch(joined_tbl[[k1]], tbl[[k1]])
    v1 <- joined_tbl[[k2]]
    v2 <- tbl[[k2]][m_idx]
    ok_k2 <- !is.na(m_idx) &
      ((is.na(v1) & is.na(v2)) | (!is.na(v1) & !is.na(v2) & v1 == v2))
    m_idx[!ok_k2] <- NA_integer_
    new_cols <- setdiff(names(tbl), by_cols)
    if (length(new_cols) > 0L) {
      data.table::set(
        joined_tbl,
        j = new_cols,
        value = lapply(as.list(tbl)[new_cols], `[`, m_idx)
      )
    }
  } else if (length(by_cols) > 0L) {
    joined_tbl <- tidytable::left_join(x = joined_tbl, y = tbl, by = by_cols)
  }
  joined_tbl
}

#' Load Structure-Organism Pairs
#'
#' @description Internal helper to load the main library table and sequentially
#' left-join optional supplemental tables (stereo structures, organism
#'     taxonomy).
#'     Returns a combined data frame suitable for biological scoring.
#'
#' @param library [character] Path to main library file (required).
#' @param str_stereo [character] Path to stereo structures file
#'     (optional; NULL allowed).
#' @param org_tax_ott [character] Path to organism taxonomy file
#'     (optional; NULL allowed).
#' @param needed_structures [character] Optional character vector of candidate
#'     structure connectivity layers (`structure_inchikey_connectivity_layer`)
#'     to filter structure-organism pairs during loading.
#'
#' @return Data frame with structure-organism pairs, including any joined
#'     metadata.
#' @keywords internal
load_structure_organism_pairs <- function(
  library,
  str_stereo,
  org_tax_ott,
  needed_structures = NULL
) {
  log_debug("Loading library from: %s", library)
  library_table <- tryCatch(
    .safe_fread_selected_columns(
      file = library,
      file_type = "structure library",
      selector = select_structure_organism_pair_loading_columns
    ),
    error = function(e) {
      .abort_text(
        c("Failed to load library file", "x" = conditionMessage(e)),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )

  if (!is.null(needed_structures)) {
    needed_structures <- unique(needed_structures[!is.na(needed_structures)])
  }

  supp_tables <- Map(
    function(path, name) {
      if (is.null(path) || !file.exists(path)) {
        return(tidytable::tidytable())
      }
      .safe_fread_selected_columns(
        file = path,
        file_type = name,
        selector = select_structure_organism_pair_loading_columns
      )
    },
    list(str_stereo, org_tax_ott),
    c("stereochemistry", "organism taxonomy")
  )

  if (
    length(needed_structures) > 0L &&
      nrow(supp_tables[[1L]]) > 0L &&
      "structure_inchikey_connectivity_layer" %in% names(supp_tables[[1L]])
  ) {
    keep_st <- which(
      !is.na(fastmatch::fmatch(
        supp_tables[[1L]]$structure_inchikey_connectivity_layer,
        needed_structures
      ))
    )
    supp_tables[[1L]] <- supp_tables[[1L]][keep_st, ]
  }

  sop_taxonomy_counts <- if (nrow(library_table) > 0L) {
    if (
      "organism_taxonomy_09species" %in%
        names(library_table) &&
        "organism_taxonomy_08genus" %in% names(library_table)
    ) {
      .count_sop_pairs_by_rank(sop_table = library_table)
    } else if (
      "organism_name" %in%
        names(library_table) &&
        nrow(supp_tables[[2L]]) > 0L &&
        "organism_name" %in% names(supp_tables[[2L]])
    ) {
      .count_sop_pairs_by_rank(
        sop_org_names = library_table$organism_name,
        ott_table = supp_tables[[2L]]
      )
    } else {
      NULL
    }
  } else {
    NULL
  }

  joined <- tidytable::as_tidytable(library_table)
  joined <- .join_one_supp_table(joined, supp_tables[[1L]])
  supp_tables[[1L]] <- tidytable::tidytable()
  if (
    length(needed_structures) > 0L &&
      "structure_inchikey_connectivity_layer" %in% names(joined)
  ) {
    keep_j <- which(
      !is.na(fastmatch::fmatch(
        joined$structure_inchikey_connectivity_layer,
        needed_structures
      ))
    )
    joined <- joined[keep_j, ]
  }
  joined <- .join_one_supp_table(joined, supp_tables[[2L]])
  out <- select_structure_organism_pair_columns(joined)
  if (!is.null(sop_taxonomy_counts)) {
    attr(out, "sop_taxonomy_counts") <- sop_taxonomy_counts
  }
  out
}

#' Load Edges Table with Neighbor Filtering
#'
#' @description Internal helper to load the edges file and retain only the top N
#'     neighbors (by similarity score) for each feature. This reduces complexity
#'     for downstream annotation propagation and scoring.
#'
#' @param edges [character] Path to edges file.
#' @param candidates_neighbors [integer] Number of top neighbors to
#'     keep per feature.
#'
#' @return Data frame with filtered edges (top `candidates_neighbors` per
#'     `feature_source`).
#' @keywords internal
load_edges_table <- function(edges, candidates_neighbors) {
  log_debug("Loading edges from: %s", edges)
  edges_table <- tryCatch(
    .safe_fread_selected_columns(
      file = edges,
      file_type = "spectral edges table",
      selector = .select_edges_working_columns
    ),
    error = function(e) {
      .abort_text(
        c("Failed to load edges file", "x" = conditionMessage(e)),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )

  n_before <- nrow(edges_table)
  if (n_before > 0L) {
    is_cov <- .is_intensity_covariance_edge(edges_table)
    if (any(is_cov)) {
      log_info(
        "Excluded %d intensity-covariance edge(s) when loading edges table",
        sum(is_cov)
      )
      edges_table <- edges_table[which(!is_cov), , drop = FALSE]
      n_before <- nrow(edges_table)
    }
  }
  if (n_before > 0L && "feature_source" %in% names(edges_table)) {
    # Columns are read as character; rank on the numeric value, not the text
    sim_num <- if ("candidate_score_similarity" %in% names(edges_table)) {
      .parse_numeric_vector(edges_table$candidate_score_similarity)
    } else {
      rep(NA_real_, n_before)
    }
    # An edge is written once but makes each feature a neighbor of the other:
    # list it from both ends, with the spectrum attributes of the listing
    # feature, then keep the top neighbors of every feature
    looped <- edges_table$feature_source == edges_table$feature_target
    mirrored <- edges_table[which(is.na(looped) | !looped), , drop = FALSE]
    mirrored$feature_source <- mirrored$feature_target
    mirrored$feature_target <- edges_table$feature_source[
      which(is.na(looped) | !looped)
    ]
    own_row <- match(mirrored$feature_source, edges_table$feature_source)
    for (col in intersect(
      c("feature_spectrum_entropy", "feature_spectrum_peaks"),
      names(edges_table)
    )) {
      mirrored[[col]] <- edges_table[[col]][own_row]
    }
    sim_num <- c(sim_num, sim_num[which(is.na(looped) | !looped)])
    edges_table <- tidytable::bind_rows(edges_table, mirrored)
    ord <- order(
      edges_table$feature_source,
      -sim_num,
      na.last = TRUE,
      method = "radix"
    )
    ord <- ord[
      !duplicated(paste(
        edges_table$feature_source[ord],
        edges_table$feature_target[ord],
        sep = "\r"
      ))
    ]
    n_ord <- length(ord)
    fs_ord <- edges_table$feature_source[ord]
    is_start <- c(TRUE, fs_ord[-1L] != fs_ord[-n_ord])
    rank_in_source <- seq_len(n_ord) -
      cummax(ifelse(is_start, seq_len(n_ord), 1L)) +
      1L
    edges_table <- edges_table[
      ord[rank_in_source <= as.integer(candidates_neighbors)],
      ,
      drop = FALSE
    ]
  }

  log_debug(
    "Edges filtered to top %d neighbors/feature: %d -> %d rows",
    candidates_neighbors,
    n_before,
    nrow(edges_table)
  )
  edges_table
}

.safe_fread_selected_columns <- function(file, file_type, selector) {
  header <- safe_fread(
    file = file,
    file_type = paste0(file_type, " header"),
    na.strings = c("", "NA"),
    colClasses = "character",
    nrows = 0L
  )
  selected <- names(selector(header))
  if (length(selected) == 0L) {
    return(safe_fread(
      file = file,
      file_type = file_type,
      na.strings = c("", "NA"),
      colClasses = "character"
    ))
  }

  safe_fread(
    file = file,
    file_type = file_type,
    na.strings = c("", "NA"),
    colClasses = "character",
    select = selected
  )
}

.select_edges_working_columns <- function(df) {
  tidytable::select(
    df,
    tidyselect::any_of(c(
      "feature_source",
      "feature_target",
      "edge_type",
      "label",
      "candidate_score_similarity",
      "feature_spectrum_entropy",
      "feature_spectrum_peaks"
    ))
  )
}

#' Log Annotation Statistics
#'
#' @description Internal helper to log annotation counts by library.
#'
#' @param annotation_table [data.frame] Data frame with annotations
#'
#' @return NULL (logs statistics as side effect)
#' @keywords internal
log_annotation_stats <- function(annotation_table) {
  ik_col <- annotation_table$candidate_structure_inchikey_connectivity_layer
  keep <- which(!is.na(ik_col))
  if (length(keep) == 0L) {
    annotation_stats <- tidytable::tidytable(
      candidate_library = character(0L),
      n = integer(0L),
      Pct = character(0L)
    )
  } else {
    fid_col <- annotation_table$feature_id[keep]
    lib_col <- annotation_table$candidate_library[keep]
    ik_sub <- ik_col[keep]

    u_fids <- unique(fid_col)
    u_libs <- sort(unique(lib_col), na.last = TRUE)
    u_iks <- unique(ik_sub)

    fid_id <- fastmatch::fmatch(fid_col, u_fids)
    lib_id <- fastmatch::fmatch(lib_col, u_libs)
    ik_id <- fastmatch::fmatch(ik_sub, u_iks)

    n_libs <- max(1L, length(u_libs))
    n_iks <- max(1L, length(u_iks))
    combo_key <- .make_composite_key(
      fid_id,
      lib_id,
      ik_id,
      dims = c(length(u_fids), n_libs, n_iks)
    )
    first_occ <- !duplicated(combo_key)
    lib_counts <- tabulate(lib_id[first_occ], nbins = length(u_libs))
    ord_l <- order(lib_counts, decreasing = TRUE)
    annotation_stats <- tidytable::tidytable(
      candidate_library = u_libs[ord_l],
      n = lib_counts[ord_l]
    )
    annotation_stats <- add_percentage_column(
      annotation_stats,
      count_col = "n",
      out_col = "Pct"
    )
  }

  log_info(
    "\n%s",
    paste(
      utils::capture.output(print.data.frame(
        x = annotation_stats,
        row.names = FALSE
      )),
      collapse = "\n"
    )
  )

  invisible(NULL)
}

#' Export Results to Files
#'
#' @description Internal helper to export all result tiers and parameters.
#'
#' @param results_list [list] List with full, filtered, mini data frames
#' @param output [character] Base output filename
#' @param pattern [character] Pattern for directory naming
#' @param params `tima_weight_params` object used by [weight_annotations()]
#'
#' @return Named character vector with output file paths
#' @keywords internal
export_results <- function(results_list, output, pattern, params) {
  time <- format(Sys.time(), "%Y%m%d_%H%M%S")
  dir_time <- file.path(
    get_default_paths()$data$processed$path,
    paste0(time, "_", pattern)
  )

  output_name <- basename(output)
  tier_path <- function(tier) {
    file.path(
      dir_time,
      sub(
        "((\\.[[:alnum:]]+)(\\.gz)?)?$",
        paste0("_", tier, "\\1"),
        output_name
      )
    )
  }
  final_output <- file.path(dir_time, output_name)
  final_output_filtered <- tier_path("filtered")
  final_output_mini <- tier_path("mini")

  export_params(
    parameters = .get_configured_params("prepare_params"),
    directory = dir_time,
    step = "prepare_params"
  )
  export_params(
    parameters = .get_configured_params("prepare_params_advanced"),
    directory = dir_time,
    step = "prepare_params_advanced"
  )
  export_params(
    parameters = unclass(params),
    directory = dir_time,
    step = "weight_annotations"
  )

  export_output(
    x = .drop_empty_feature_ids(results_list$mini),
    file = final_output_mini
  )
  export_output(
    x = .drop_empty_feature_ids(results_list$filtered),
    file = final_output_filtered
  )
  export_output(
    x = .drop_empty_feature_ids(results_list$full),
    file = final_output
  )

  c(
    "filtered" = final_output_filtered,
    "full" = final_output
  )
}
