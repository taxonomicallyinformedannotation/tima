#' @title Filter annotations
#'
#' @description This function filters initial annotations by setting aside
#'     MS1-only annotations that also have quality spectral matches (gated on
#'     similarity and matched peaks), and joins retention time library data when
#'     available. The annotations set aside are marked in the column
#'     `candidate_superseded` and only used by [weight_annotations()] when
#'     restricted to MS1 annotations.
#'     A finite `tolerance_rt` removes the annotations deviating more from the
#'     library; otherwise \code{candidate_structure_error_rt} is only evaluated
#'     downstream during high-evidence filtering, tie-breaking, and cross-RT
#'     disambiguation.
#'
#' @include get_params.R
#' @include safe_fread.R
#' @include logs_utils.R
#' @include annotate_masses_consistency.R
#' @include export_params.R
#' @include export_output.R
#' @include clean_chemo_preprocessing.R
#' @include columns_utils.R
#' @include filter_annotations_adducts.R
#'
#' @param annotations Character vector or list of paths to prepared annotation
#'     files
#' @param features Character string path to prepared features file.
#' Must contain a \code{feature_id} column. The \code{rt} column is optional;
#'     if absent, RT filtering is skipped even when an RT library is provided.
#' @param rts Character string path to prepared retention time library
#'     (optional)
#' @param output Character string path for filtered annotations output
#' @param tolerance_rt Numeric RT tolerance in minutes. Candidates deviating
#'     more from the RT library are removed; those absent from it are kept.
#'     `Inf` (default of the parameters) removes none: every deviation is
#'     reported in `candidate_structure_error_rt` and judged by the
#'     high-evidence filter of [weight_annotations()]
#'
#' @return Character string path to the filtered annotations file
#'
#' @family annotation
#' @concept EDAM:operation_3695 Filtering
#' @concept EDAM:operation_3803 Natural product identification
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' github <- "https://raw.githubusercontent.com/"
#' repo <- "taxonomicallyinformedannotation/tima-example-files/main/"
#' dir <- paste0(github, repo)
#' ann <- get_params(step =
#'     "filter_annotations")$files$annotations$prepared$structural[[2L]] |>
#'   gsub(pattern = ".gz", replacement = "", fixed = TRUE)
#' features <- get_params(step = "filter_annotations")$files$features$prepared
#'     |>
#'   gsub(pattern = ".gz", replacement = "", fixed = TRUE)
#' rts <- get_params(step =
#'     "filter_annotations")$files$libraries$temporal$prepared |>
#'   gsub(pattern = ".gz", replacement = "", fixed = TRUE)
#' get_file(url = paste0(dir, annotations), export = annotations)
#' get_file(url = paste0(dir, features), export = features)
#' get_file(url = paste0(dir, rts), export = rts)
#' filter_annotations(
#'   annotations = ann,
#'   features = features,
#'   rts = rts
#' )
#' unlink("data", recursive = TRUE)
#' }
filter_annotations <- function(
  annotations = NULL,
  features = NULL,
  rts = NULL,
  output = NULL,
  tolerance_rt = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "filter_annotations",
    paths = list(
      annotations = c("files", "annotations", "prepared", "structural"),
      features = c("files", "features", "prepared"),
      rts = c("files", "libraries", "temporal", "prepared"),
      output = c("files", "annotations", "filtered"),
      tolerance_rt = c("ms", "tolerances", "rt", "library")
    )
  )
  ctx <- log_operation(
    "filter_annotations",
    n_annotation_files = length(unlist(annotations)),
    tolerance_rt = tolerance_rt
  )

  validate_filter_annotations_inputs(
    annotations = annotations,
    features = features,
    rts = rts,
    output = output,
    tolerance_rt = tolerance_rt
  )

  if (length(rts) == 0) {
    rts <- NULL
  }

  log_info("Filtering annotations")
  if (
    is.numeric(tolerance_rt) &&
      length(tolerance_rt) == 1L &&
      !is.na(tolerance_rt)
  ) {
    log_debug("RT tolerance: %.2f minutes", tolerance_rt)
  }

  feat_data <- .filter_annotations_load_features(features)
  features_table <- feat_data$features_table
  has_rt <- feat_data$has_rt

  log_debug("Loading %d annotation file(s)", length(annotations))
  annotation_table <- Map(
    function(x, y) {
      safe_fread(
        file = x,
        file_type = paste0("annotation file ", y),
        na.strings = c("", "NA"),
        colClasses = "character"
      ) |>
        .drop_empty_feature_ids() |>
        .drop_annotations_without_structure()
    },
    annotations,
    seq_along(annotations)
  ) |>
    .unify_adduct_spelling() |>
    filter_ms1_redundancy()
  log_info(
    "Total annotations after MS1 deduplication: %d",
    nrow(annotation_table)
  )

  superseded <- attr(annotation_table, "superseded")
  features_annotated_table_1 <- .filter_annotations_attach_features(
    annotation_table = annotation_table,
    features_table = features_table
  )
  if (!is.null(superseded)) {
    superseded <- .filter_annotations_attach_features(
      annotation_table = superseded,
      features_table = features_table
    )
    superseded$candidate_superseded <- TRUE
    features_annotated_table_1 <- tidytable::bind_rows(
      features_annotated_table_1,
      superseded
    )
  }
  rm(annotation_table, superseded)

  features_annotated_table_2 <- .filter_annotations_apply_rt(
    features_annotated_table_1 = features_annotated_table_1,
    rts = rts,
    has_rt = has_rt,
    tolerance_rt = tolerance_rt
  )
  rm(features_annotated_table_1)

  # Keep features whose only annotations were dropped.
  u_ann_f <- unique(features_annotated_table_2$feature_id)
  missing_idx <- which(is.na(
    fastmatch::fmatch(features_table$feature_id, u_ann_f)
  ))
  if (length(missing_idx) > 0L) {
    final_table <- tidytable::bind_rows(
      features_annotated_table_2,
      features_table[missing_idx, ]
    )
  } else {
    final_table <- features_annotated_table_2
  }
  rm(features_table, features_annotated_table_2)

  final_table <- .drop_empty_feature_ids(final_table)

  export_params(
    parameters = step_params,
    step = "filter_annotations"
  )
  export_output(x = final_table, file = output[[1L]])

  log_complete(ctx, n_filtered = nrow(final_table))

  output[[1L]]
}

#' Drop library and in-silico annotations without a usable structure
#'
#' @description A name alone or a SMILES that cannot be read would take a rank
#'     and hide the other candidates of its feature, but cannot be reported.
#'     Rows of the exact mass annotation without structure only hold the adduct
#'     of the feature and stay.
#' @noRd
.drop_annotations_without_structure <- function(annotation_table) {
  columns <- c(
    "candidate_structure_inchikey_connectivity_layer",
    "candidate_library"
  )
  if (!all(columns %in% names(annotation_table))) {
    return(annotation_table)
  }
  unusable <- is.na(annotation_table[[columns[[1L]]]]) &
    !annotation_table[[columns[[2L]]]] %in% c(NA, "TIMA MS1")
  if (any(unusable)) {
    log_info(
      "Dropped %d annotation(s) without a usable structure",
      sum(unusable)
    )
    annotation_table <- annotation_table[!unusable, ]
  }
  annotation_table
}

#' Give each ion one spelling across annotation sources
#'
#' @description `[M+H]1+` (mzTab-M) is `[M+H]+` and `[M+NH4]+` is `[M+H4N]+`.
#'     Candidates are grouped by adduct, so two spellings would be two adducts.
#'     The spelling of the exact mass annotation is preferred.
#' @noRd
.unify_adduct_spelling <- function(annotation_tables) {
  spellings <- unique(unlist(
    lapply(annotation_tables, `[[`, "candidate_adduct"),
    use.names = FALSE
  ))
  spellings <- spellings[!is.na(spellings)]
  if (length(spellings) == 0L) {
    return(annotation_tables)
  }
  known <- unique(c(
    annotation_tables[["ms1"]]$candidate_adduct,
    harmonize_adduct_vector(spellings)
  ))
  ions <- build_adduct_state_key_map(c(known, spellings))
  ion_of <- function(x) ions$state_key[match(x, ions$adduct)]
  unified <- known[match(ion_of(spellings), ion_of(known))]
  # Ions whose notation cannot be read keep it
  read <- startsWith(ion_of(spellings), "z:")
  unified[!read] <- spellings[!read]
  lapply(annotation_tables, function(annotation_table) {
    adduct <- annotation_table[["candidate_adduct"]]
    if (!is.null(adduct)) {
      annotation_table$candidate_adduct <- unified[match(adduct, spellings)]
    }
    annotation_table
  })
}

.filter_annotations_load_features <- function(features) {
  feat_hdr <- names(safe_fread(
    file = features,
    file_type = "features table",
    required_cols = "feature_id",
    nrows = 0L
  ))
  has_rt <- "rt" %in% feat_hdr
  distinct_cols <- intersect(
    c("feature_id", if (has_rt) "rt", "mz"),
    feat_hdr
  )
  features_table <- safe_fread(
    file = features,
    file_type = "features table",
    required_cols = "feature_id",
    select = distinct_cols,
    colClasses = "character",
    na.strings = c("", "NA")
  ) |>
    .drop_empty_feature_ids()
  if (anyDuplicated(features_table$feature_id) > 0L) {
    features_table <- features_table[!duplicated(features_table$feature_id), ]
  }
  log_info(
    "Processing %d unique features for annotation filtering",
    nrow(features_table)
  )
  list(features_table = features_table, has_rt = has_rt)
}

.filter_annotations_attach_features <- function(
  annotation_table,
  features_table
) {
  extra_feat_cols <- setdiff(names(features_table), "feature_id")
  if (
    length(extra_feat_cols) > 0L &&
      !any(extra_feat_cols %in% names(annotation_table))
  ) {
    f_idx <- fastmatch::fmatch(
      annotation_table$feature_id,
      features_table$feature_id
    )
    data.table::set(
      annotation_table,
      j = extra_feat_cols,
      value = lapply(as.list(features_table)[extra_feat_cols], `[`, f_idx)
    )
    annotated <- annotation_table
  } else {
    annotated <- annotation_table |>
      tidytable::left_join(y = features_table, by = "feature_id")
  }

  n_before <- nrow(annotated)
  annotated <- enforce_ms1_adduct_semantics(annotated)
  audit <- attr(annotated, "adduct_semantics_audit")
  n_after <- nrow(annotated)
  n_removed_spectral <- if (
    is.list(audit) && !is.null(audit$n_removed_spectral)
  ) {
    as.integer(audit$n_removed_spectral)
  } else {
    0L
  }
  log_info(
    paste0(
      "Adduct-semantics filter: before=%d, removed_total=%d, ",
      "removed_spectral_mismatch=%d, after=%d"
    ),
    n_before,
    max(0L, n_before - n_after),
    n_removed_spectral,
    n_after
  )
  annotated
}

.filter_annotations_apply_rt <- function(
  features_annotated_table_1,
  rts,
  has_rt,
  tolerance_rt
) {
  if (!is.null(rts) && !has_rt) {
    log_warn(
      paste(
        "RT library provided but features table has no 'rt' column.",
        "Skipping RT filtering."
      )
    )
    rts <- NULL
  }

  n_before_rt <- nrow(features_annotated_table_1)
  if (!is.null(rts)) {
    rt_table <- Map(
      function(x, y) {
        safe_fread(
          file = x,
          file_type = paste0("retention time library ", y),
          na.strings = c("", "NA"),
          colClasses = "character"
        )
      },
      rts,
      seq_along(rts)
    ) |>
      tidytable::bind_rows()

    if ("rt" %in% names(rt_table)) {
      rt_table <- rt_table |> tidytable::rename(rt_target = rt)
    } else if (!"rt_target" %in% names(rt_table)) {
      cli::cli_abort(
        "retention time library must contain column 'rt' or 'rt_target'",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }

    log_debug("Loaded %d retention time standards", nrow(rt_table))
    out <- apply_rt_filter(features_annotated_table_1, rt_table)
  } else {
    log_debug("No RT library provided, skipping RT filtering")
    out <- features_annotated_table_1
    data.table::set(
      out,
      j = "candidate_structure_error_rt",
      value = rep.int(NA_real_, nrow(out))
    )
  }

  n_dedup_rt <- n_before_rt - nrow(out)
  if (n_dedup_rt > 0L) {
    log_info("Removed %d identical annotations", n_dedup_rt)
  }
  if (!is.null(rts)) {
    error_rt <- abs(out$candidate_structure_error_rt)
    beyond <- !is.na(error_rt) & error_rt > tolerance_rt
    if (any(beyond)) {
      log_info(
        "Removed %d annotations beyond the RT tolerance of %s minutes",
        sum(beyond),
        format(tolerance_rt)
      )
      out <- out[!beyond, ]
    }
  }
  out
}

#' Validate Inputs for filter_annotations
#'
#' @description Internal helper to validate all input parameters.
#'
#' @param annotations Character vector or list of annotation file paths
#' @param features Character path to features file
#' @param rts Character vector of RT library paths (optional)
#' @param output Character path for output
#' @param tolerance_rt Numeric RT tolerance
#'
#' @return NULL (stops execution if validation fails)
#' @keywords internal
validate_filter_annotations_inputs <- function(
  annotations,
  features,
  rts,
  output,
  tolerance_rt
) {
  if (
    length(rts) > 0 &&
      (!is.numeric(tolerance_rt) ||
        length(tolerance_rt) != 1L ||
        is.na(tolerance_rt) ||
        tolerance_rt <= 0)
  ) {
    .abort_text(
      c(
        "tolerance_rt must be a positive number when RT library is provided",
        "x" = as.character(tolerance_rt)
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  .assert_single_char(output, "output")
  .assert_single_char(features, "features")

  if (!file.exists(features)) {
    .abort_text(
      c("features file not found", "x" = features),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (is.list(annotations)) {
    if (length(annotations) == 0L) {
      cli::cli_abort(
        "annotations must be a non-empty list or character vector",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
    ann_vec <- unlist(annotations)
    if (!is.character(ann_vec)) {
      cli::cli_abort(
        "all annotation elements must be character strings",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
  } else {
    if (!is.character(annotations) || length(annotations) == 0L) {
      cli::cli_abort(
        "annotations must be a non-empty character vector or list",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
    ann_vec <- annotations
  }

  missing_annotations <- ann_vec[!file.exists(ann_vec)]
  if (length(missing_annotations) > 0L) {
    .abort_text(
      c(
        "annotation file(s) not found",
        "x" = paste(missing_annotations, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (length(rts) > 0) {
    rts_exist <- file.exists(unlist(rts))
    if (!all(rts_exist)) {
      .abort_text(
        c(
          "retention time file(s) not found",
          "x" = paste(rts[!rts_exist], collapse = ", ")
        ),
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
  }

  invisible(NULL)
}
