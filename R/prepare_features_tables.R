#' @title Prepare features table
#'
#' @description Prepares LC-MS feature tables by standardizing column names,
#' filtering to top-intensity samples per feature, and formatting for
#' downstream analysis. Supports multiple formats (mzmine, SLAW, SIRIUS).
#'
#' @include assert_utils.R
#' @include coerce_utils.R
#' @include get_params.R
#' @include rts_utils.R
#' @include logs_utils.R
#' @include validations_utils.R
#' @include safe_fread.R
#' @include export_params.R
#' @include export_output.R
#' @include validations_params.R
#'
#' @param features [character] Path to raw features file (CSV/TSV).
#' @param output [character] Path where prepared features should be saved.
#' @param candidates [integer] Number of top-intensity samples to retain per
#' feature (default: from params; recommended <=5 to balance data size and
#'     coverage).
#' @param name_adduct [character] Name of the adduct column in input.
#' @param name_features [character] Name of the feature ID column in input.
#' @param name_rt [character] Name of the retention time column in input.
#' @param name_mz [character] Name of the m/z column in input.
#' @param rt_unit [character] Unit of the retention time column in input
#'     ("auto", "minutes", or "seconds"; default from params, falling back
#'     to "auto"). "auto" aborts when the values fit both units.
#'
#' @return character(1) Path to the prepared feature table (invisibly).
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' get_file(
#'   url = get_default_paths()$urls$examples$features,
#'   export = get_params(step = "prepare_features_tables")$files$features$raw
#' )
#' prepare_features_tables()
#' unlink("data", recursive = TRUE)
#' }
prepare_features_tables <- function(
  features = NULL,
  output = NULL,
  candidates = NULL,
  name_adduct = NULL,
  name_features = NULL,
  name_rt = NULL,
  name_mz = NULL,
  rt_unit = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_features_tables",
    paths = list(
      features = c("files", "features", "raw"),
      output = c("files", "features", "prepared"),
      candidates = c("annotations", "candidates", "samples"),
      name_adduct = c("names", "adduct"),
      name_features = c("names", "features"),
      name_rt = c("names", "rt", "features"),
      name_mz = c("names", "precursor"),
      rt_unit = c("options", "rt_unit")
    )
  )
  rt_unit <- rt_unit %||% "auto"
  ctx <- log_operation(
    "prepare_features_tables",
    input = features,
    candidates = candidates
  )

  .validate_prepare_features_inputs(
    features = features,
    output = output,
    candidates = candidates,
    name_adduct = name_adduct,
    name_features = name_features,
    name_rt = name_rt,
    name_mz = name_mz,
    rt_unit = rt_unit
  )

  log_debug("Retaining top %d intensity samples per feature", candidates)

  features_raw <- .load_features_file(features)
  log_debug("Loaded %d features", nrow(features_raw))

  # Resolve configured column names against common aliases (e.g. mzTab fields).
  resolved_names <- .resolve_feature_column_names(
    tbl = features_raw,
    name_features = name_features,
    name_rt = name_rt,
    name_mz = name_mz,
    name_adduct = name_adduct
  )
  name_features <- resolved_names$name_features
  if (resolved_names$name_rt != name_rt) {
    # The mzTab aliases carry their unit
    rt_unit <- switch(
      resolved_names$name_rt,
      retention_time_in_seconds = "seconds",
      retention_time_in_minutes = "minutes",
      rt_unit
    )
  }
  name_rt <- resolved_names$name_rt
  name_mz <- resolved_names$name_mz
  name_adduct <- resolved_names$name_adduct

  features_selected <- .select_intensity_columns(
    features_raw,
    name_features = name_features,
    name_rt = name_rt,
    name_mz = name_mz,
    name_adduct = name_adduct
  )

  features_selected <- .normalize_rt_column(
    features_selected,
    name_rt = name_rt,
    rt_unit = rt_unit
  )

  # Standardize column names (remove format-specific prefixes/suffixes)
  features_std <- .standardize_column_names(features_selected)

  features_prepared <- .filter_top_intensity_samples(
    features_std,
    candidates = candidates,
    name_features = name_features,
    name_rt = name_rt,
    name_mz = name_mz,
    name_adduct = name_adduct
  )

  if (nrow(features_prepared) == 0L && nrow(features_raw) > 0L) {
    cli::cli_abort(
      c(
        "no feature has an intensity above zero",
        "x" = "file: {.path {features}}",
        "i" = "features without intensity in any sample cannot be annotated"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  log_info("Prepared %d feature-sample pairs", nrow(features_prepared))

  log_complete(
    ctx,
    n_features = tidytable::n_distinct(features_prepared$feature_id)
  )

  export_params(
    parameters = step_params %||% get_params(step = "prepare_features_tables"),
    step = "prepare_features_tables"
  )
  export_output(x = features_prepared, file = output)

  invisible(output)
}

#' Validate inputs for prepare_features_tables
#' @keywords internal
.validate_prepare_features_inputs <- function(
  features,
  output,
  candidates,
  name_adduct,
  name_features,
  name_rt,
  name_mz,
  rt_unit = "auto"
) {
  validate_character(features, param_name = "features", allow_empty = FALSE)
  validate_file_exists(
    path = features,
    file_type = "features file",
    param_name = "features"
  )
  validate_character(output, param_name = "output", allow_empty = FALSE)

  # Validate candidates (allow NULL or integer in range)
  if (!is.null(candidates)) {
    if (
      !is.numeric(candidates) || length(candidates) != 1L || is.na(candidates)
    ) {
      cli::cli_abort(
        "candidates must be a single numeric value or NULL",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
    if (candidates < 1L || candidates > 100L) {
      cli::cli_abort(
        "candidates must be between 1 and 100, got {.val {candidates}}",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
  }

  # Validate column name parameters (all must be single character strings)
  col_params <- list(
    name_adduct = name_adduct,
    name_features = name_features,
    name_rt = name_rt,
    name_mz = name_mz
  )
  Map(.validate_column_name_param, col_params, names(col_params))

  assert_choice(rt_unit, c("auto", "minutes", "seconds"), "rt_unit")

  invisible(NULL)
}

#' Validate column name parameter
#' @noRd
.validate_column_name_param <- function(val, param_name) {
  if (!is.character(val) || length(val) != 1L || is.na(val) || !nzchar(val)) {
    msg <- sprintf(
      "`%s` must be a single non-empty character string",
      param_name
    )
    cli::cli_abort(
      msg,
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
}

#' Load features file with error handling
#' @keywords internal
.load_features_file <- function(features) {
  tbl <- safe_fread(
    file = features,
    file_type = "features table",
    na.strings = c("", "NA"),
    colClasses = "character"
  )

  if (nrow(tbl) == 0L) {
    cli::cli_abort(
      c(
        "features file is empty",
        "x" = features
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  tbl
}

#' Select intensity columns and metadata (auto-detect format)
#' @keywords internal
.select_intensity_columns <- function(
  tbl,
  name_features,
  name_rt,
  name_mz,
  name_adduct
) {
  core_cols <- c(name_features, name_rt, name_mz, name_adduct)

  all_cols <- colnames(tbl)
  is_core <- all_cols %in% core_cols
  is_intensity <- !is_core &
    (grepl(" Peak area", all_cols, fixed = TRUE) |
      grepl(":area", all_cols, fixed = TRUE) |
      grepl("quant_", all_cols, fixed = TRUE) |
      grepl(" Peak height", all_cols, fixed = TRUE)) &
    !grepl("quant_peaktable", all_cols, fixed = TRUE)

  if (any(is_intensity)) {
    # Order matches original tidyselect: core_cols first, then Peak area, :area, quant_, Peak height
    core_present <- intersect(core_cols, all_cols)
    int_present <- unique(c(
      all_cols[is_intensity & grepl(" Peak area", all_cols, fixed = TRUE)],
      all_cols[is_intensity & grepl(":area", all_cols, fixed = TRUE)],
      all_cols[is_intensity & grepl("quant_", all_cols, fixed = TRUE)],
      all_cols[is_intensity & grepl(" Peak height", all_cols, fixed = TRUE)]
    ))
    keep_cols <- c(core_present, int_present)
    selected <- tidytable::as_tidytable(as.list(tbl)[keep_cols])
  } else {
    core_present <- intersect(core_cols, all_cols)
    # Annotations that read_mztab() keeps next to the abundances
    is_annotation <- startsWith(all_cols, "opt_") |
      all_cols %in% .MZTAB_SML_ANNOTATION_COLS
    candidate_cols <- setdiff(all_cols[!is_annotation], core_cols)

    is_numeric_like <- function(x) {
      vals <- if (is.character(x)) x else as.character(x)
      vals <- vals[!is.na(vals) & nzchar(vals)]
      if (length(vals) == 0L) {
        return(FALSE)
      }
      ratio_numeric <- mean(!is.na(.parse_numeric_vector(vals)))
      ratio_numeric >= 0.8
    }

    numeric_like_cols <- candidate_cols[vapply(
      X = as.list(tbl)[candidate_cols],
      FUN = is_numeric_like,
      FUN.VALUE = logical(1L)
    )]

    if (length(numeric_like_cols) > 0L) {
      log_info(
        "No standard intensity patterns found; using %d numeric-like column(s) as intensities",
        length(numeric_like_cols)
      )
      keep_cols <- c(core_present, numeric_like_cols)
      selected <- tidytable::as_tidytable(as.list(tbl)[keep_cols])
    } else {
      selected <- tidytable::as_tidytable(as.list(tbl)[core_present])
    }
  }

  # When both Peak area and Peak height are present for the same samples,
  # prefer Peak area and drop Peak height duplicates
  sel_cols <- colnames(selected)
  area_cols <- sel_cols[endsWith(sel_cols, " Peak area")]
  height_cols <- sel_cols[endsWith(sel_cols, " Peak height")]

  if (length(area_cols) > 0L && length(height_cols) > 0L) {
    # Derive sample stems by stripping suffixes
    area_stems <- substr(area_cols, 1L, nchar(area_cols) - 10L)
    height_stems <- substr(height_cols, 1L, nchar(height_cols) - 12L)
    redundant_heights <- height_cols[height_stems %in% area_stems]

    if (length(redundant_heights) > 0L) {
      log_info(
        "Both Peak area and Peak height detected for %d sample(s); using Peak area",
        length(redundant_heights)
      )
      keep_after <- setdiff(sel_cols, redundant_heights)
      selected <- tidytable::as_tidytable(as.list(selected)[keep_after])
    }
  }

  selected
}

#' Normalize RT column to minutes (auto-detect or use explicit unit)
#' @keywords internal
.normalize_rt_column <- function(tbl, name_rt, rt_unit = "auto") {
  if (name_rt %in% colnames(tbl)) {
    tbl[[name_rt]] <- normalize_rt_to_minutes(
      tbl[[name_rt]],
      unit = rt_unit,
      quiet = FALSE
    )
  }
  tbl
}

#' Standardize column names by removing format-specific prefixes/suffixes
#' @keywords internal
.standardize_column_names <- function(tbl) {
  # Pattern replacements: format markers -> clean names
  replacements <- c(
    " Peak area" = "",
    ":area" = "",
    "datafile:" = "",
    "quant_" = "",
    " Peak height" = ""
  )

  # Sequential replacements
  col_names_clean <- Reduce(
    function(names_vec, pattern) {
      stri_replace_all_fixed(
        str = names_vec,
        pattern = pattern,
        replacement = replacements[[pattern]],
        vectorize_all = FALSE
      )
    },
    names(replacements),
    init = colnames(tbl)
  )

  # Safety guard: if stripping suffixes produced duplicate names (e.g. both

  # Peak area and Peak height survived), keep the first occurrence (area is
  # selected before height by .select_intensity_columns)
  dup_idx <- duplicated(col_names_clean)
  if (any(dup_idx)) {
    dup_names <- unique(col_names_clean[dup_idx])
    log_warn(
      "Duplicate column names after standardization (%s); keeping first occurrence (Peak area preferred)",
      paste(dup_names, collapse = ", ")
    )
    tbl <- tbl[, !dup_idx, with = FALSE]
    col_names_clean <- col_names_clean[!dup_idx]
  }

  colnames(tbl) <- col_names_clean
  tbl
}

#' Filter to top N intensity samples per feature
#' @keywords internal
.filter_top_intensity_samples <- function(
  tbl,
  candidates,
  name_features,
  name_rt,
  name_mz,
  name_adduct
) {
  candidates <- if (is.null(candidates)) 1L else as.integer(candidates)
  candidates <- max(candidates, 1L)

  core_cols <- c(name_features, name_rt, name_mz, name_adduct)
  intensity_cols <- setdiff(colnames(tbl), core_cols)
  tbl_names <- names(tbl)
  extra_cols <- c(
    if (name_rt %in% tbl_names) "rt",
    if (name_mz %in% tbl_names) "mz",
    if (name_adduct %in% tbl_names) "adduct"
  )
  if (length(intensity_cols) == 0L) {
    return(.filter_top_intensity_empty(extra_cols))
  }

  feature_ids <- as.character(tbl[[name_features]])
  feature_order <- .parse_numeric_vector(feature_ids)
  features <- list(
    ids = feature_ids,
    order = feature_order,
    order_is_numeric = !all(is.na(feature_order))
  )
  meta_names <- c(rt = name_rt, mz = name_mz, adduct = name_adduct)
  max_keep <- min(candidates, length(intensity_cols))

  if (nrow(tbl) > 0L && anyDuplicated(feature_ids) == 0L) {
    return(.filter_top_intensity_wide(
      tbl,
      intensity_cols = intensity_cols,
      features = features,
      extra_cols = extra_cols,
      meta_names = meta_names,
      max_keep = max_keep
    ))
  }

  .filter_top_intensity_long(
    tbl,
    intensity_cols = intensity_cols,
    features = features,
    extra_cols = extra_cols,
    meta_names = meta_names,
    name_features = name_features,
    max_keep = max_keep
  )
}

#' Build the empty feature-sample table returned when nothing is kept
#' @description Zero-row `feature_id`/`sample` table plus one empty list
#'   column per present metadata column (`extra_cols`).
#' @noRd
.filter_top_intensity_empty <- function(extra_cols) {
  empty_tbl <- data.frame(
    feature_id = character(0),
    sample = character(0),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  for (col in extra_cols) {
    empty_tbl[[col]] <- vector("list", 0L)
  }
  empty_tbl
}

#' Attach the rt/mz/adduct metadata columns to the output table
#' @description For each name in `extra_cols`, copies `src[[meta_names[[x]]]]`
#'   (subset by `idx` when given) into `out[[x]]`.
#' @noRd
.filter_top_intensity_add_meta <- function(
  out,
  src,
  extra_cols,
  meta_names,
  idx = NULL
) {
  for (col in extra_cols) {
    vals <- src[[meta_names[[col]]]]
    out[[col]] <- if (is.null(idx)) vals else vals[idx]
  }
  out
}

#' Order the output columns and reset the row names
#' @noRd
.filter_top_intensity_finalize <- function(out) {
  keep_cols <- intersect(
    c(
      "feature_id",
      "rt",
      "mz",
      "adduct",
      "sample",
      "intensity",
      "intensity_all"
    ),
    names(out)
  )
  out <- out[, keep_cols, drop = FALSE]
  row.names(out) <- NULL
  out
}

#' Parse the intensity columns into a numeric feature x sample matrix
#' @noRd
.filter_top_intensity_matrix <- function(tbl, intensity_cols) {
  n_feat <- nrow(tbl)
  matrix(
    vapply(
      intensity_cols,
      function(col_nm) {
        col <- tbl[[col_nm]]
        if (is.double(col)) col else .parse_numeric_vector(col)
      },
      numeric(n_feat)
    ),
    nrow = n_feat,
    ncol = length(intensity_cols)
  )
}

#' Rank the positive intensities of each matrix row and keep the top N
#' @description Returns `list(r, c, v)` (row, column, value) of the kept cells
#'   in final output order (feature order, then rank), or `NULL` when the
#'   matrix holds no positive finite value.
#' @noRd
.filter_top_intensity_rank_matrix <- function(num_mat, max_keep, features) {
  n_feat <- nrow(num_mat)
  valid_pos <- which(!is.na(num_mat) & is.finite(num_mat) & num_mat > 0)
  if (length(valid_pos) == 0L) {
    return(NULL)
  }
  r_id <- (valid_pos - 1L) %% n_feat + 1L
  c_id <- (valid_pos - 1L) %/% n_feat + 1L
  v_val <- num_mat[valid_pos]
  ord_v <- order(r_id, -v_val, c_id, method = "radix")
  r_id <- r_id[ord_v]
  c_id <- c_id[ord_v]
  v_val <- v_val[ord_v]
  n_v <- length(r_id)
  new_g <- c(TRUE, r_id[-1L] != r_id[-n_v])
  rk <- seq_len(n_v) - cummax(ifelse(new_g, seq_len(n_v), 1L)) + 1L
  keep_rk <- which(rk <= max_keep)
  kept_r <- r_id[keep_rk]
  kept_rk <- rk[keep_rk]

  if (features$order_is_numeric) {
    ord_final <- order(
      features$order[kept_r],
      features$ids[kept_r],
      kept_rk
    )
  } else {
    ord_final <- order(features$ids[kept_r], kept_rk)
  }

  list(
    r = kept_r[ord_final],
    c = c_id[keep_rk][ord_final],
    v = v_val[keep_rk][ord_final]
  )
}

#' Split the matrix rows `u_r` into per-feature intensity vectors
#' @description Each vector holds all intensities of one feature, with the
#'   samples sorted by name so the vectors align across features.
#' @noRd
.filter_top_intensity_row_lists <- function(num_mat, u_r, intensity_cols) {
  n_u_r <- length(u_r)
  samp_ord <- order(intensity_cols)
  mat_t_sorted <- t(num_mat[u_r, samp_ord, drop = FALSE])
  dim(mat_t_sorted) <- NULL
  grp_fac <- structure(
    rep(seq_len(n_u_r), each = length(intensity_cols)),
    levels = character(n_u_r),
    class = "factor"
  )
  intensity_u_list <- split.default(mat_t_sorted, grp_fac)
  names(intensity_u_list) <- NULL
  intensity_u_list
}

#' Top-N filtering on the wide table (unique, non-empty feature ids)
#' @noRd
.filter_top_intensity_wide <- function(
  tbl,
  intensity_cols,
  features,
  extra_cols,
  meta_names,
  max_keep
) {
  num_mat <- .filter_top_intensity_matrix(tbl, intensity_cols)
  kept <- .filter_top_intensity_rank_matrix(num_mat, max_keep, features)
  if (is.null(kept)) {
    return(.filter_top_intensity_empty(extra_cols))
  }

  u_r <- unique(kept$r)
  intensity_u_list <- .filter_top_intensity_row_lists(
    num_mat,
    u_r,
    intensity_cols
  )
  rm(num_mat)

  out <- data.frame(
    feature_id = features$ids[kept$r],
    sample = intensity_cols[kept$c],
    intensity = kept$v,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  out <- .filter_top_intensity_add_meta(
    out,
    src = tbl,
    extra_cols = extra_cols,
    meta_names = meta_names,
    idx = kept$r
  )
  out$intensity_all <- intensity_u_list[fastmatch::fmatch(kept$r, u_r)]

  .filter_top_intensity_finalize(out)
}

#' Top-N filtering through a long pivot (duplicated or no feature ids)
#' @noRd
.filter_top_intensity_long <- function(
  tbl,
  intensity_cols,
  features,
  extra_cols,
  meta_names,
  name_features,
  max_keep
) {
  tbl_df <- as.data.frame(tbl)
  long_tbl <- tidytable::as_tidytable(tbl_df) |>
    tidytable::pivot_longer(
      cols = tidyselect::all_of(intensity_cols),
      names_to = "sample",
      values_to = "value"
    ) |>
    tidytable::mutate(
      feature_id = as.character(.data[[name_features]]),
      value_num = .parse_numeric_vector(value)
    )

  # Collect all unfiltered intensities per feature before top-N filtering
  # CRITICAL: Sort by sample to ensure consistent ordering across all features
  # This way feature_1's [intensity_s1, intensity_s2, ...] aligns with
  # feature_2's [intensity_s1, intensity_s2, ...] for proper correlation
  all_intensities <- long_tbl |>
    tidytable::arrange(feature_id, sample) |>
    tidytable::summarise(
      intensity_all = list(value_num),
      .by = feature_id
    )

  # For top-N filtering, only use non-NA, non-zero values (presence-based ranking)
  long_tbl_filtered <- long_tbl |>
    tidytable::filter(!is.na(value_num) & value_num > 0) |>
    tidytable::mutate(
      rank = rank(-value_num, ties.method = "first"),
      .by = feature_id
    ) |>
    tidytable::filter(rank <= max_keep) |>
    tidytable::arrange(feature_id, rank)

  if (nrow(long_tbl_filtered) == 0L) {
    return(.filter_top_intensity_empty(extra_cols))
  }

  out <- data.frame(
    feature_id = long_tbl_filtered$feature_id,
    sample = long_tbl_filtered$sample,
    intensity = long_tbl_filtered$value_num,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  out <- .filter_top_intensity_add_meta(
    out,
    src = long_tbl_filtered,
    extra_cols = extra_cols,
    meta_names = meta_names
  )

  out <- out |>
    tidytable::left_join(all_intensities, by = "feature_id") |>
    as.data.frame()

  if (features$order_is_numeric) {
    order_idx <- order(
      features$order[match(out$feature_id, features$ids)],
      as.character(out$feature_id)
    )
  } else {
    order_idx <- order(as.character(out$feature_id))
  }

  .filter_top_intensity_finalize(out[order_idx, , drop = FALSE])
}

#' Resolve feature-table column names from configured values or aliases
#' @keywords internal
.resolve_feature_column_names <- function(
  tbl,
  name_features,
  name_rt,
  name_mz,
  name_adduct
) {
  cols <- colnames(tbl)

  resolve_one <- function(
    requested,
    aliases,
    required = TRUE,
    label = requested
  ) {
    if (requested %in% cols) {
      return(requested)
    }

    candidates <- unique(c(aliases, requested))
    matched <- candidates[candidates %in% cols]
    if (length(matched) > 0L) {
      chosen <- matched[[1L]]
      log_warn(
        "Column '%s' not found; using '%s' for %s",
        requested,
        chosen,
        label
      )
      return(chosen)
    }

    if (required) {
      cli::cli_abort(
        c(
          sprintf("Required column '%s' is missing", requested),
          i = sprintf("Tried aliases: %s", paste(candidates, collapse = ", ")),
          i = sprintf("Available columns: %s", paste(cols, collapse = ", "))
        ),
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }

    requested
  }

  list(
    name_features = resolve_one(
      requested = name_features,
      aliases = c("feature_id", "row ID", "SML_ID", "SMF_ID", "id"),
      required = TRUE,
      label = "feature IDs"
    ),
    name_rt = resolve_one(
      requested = name_rt,
      aliases = c(
        "rt",
        "row retention time",
        "retention_time_in_minutes",
        "retention_time_in_seconds"
      ),
      required = FALSE,
      label = "retention time"
    ),
    name_mz = resolve_one(
      requested = name_mz,
      aliases = c("mz", "row m/z", "exp_mass_to_charge", "precursor_mz"),
      required = TRUE,
      label = "precursor m/z"
    ),
    name_adduct = resolve_one(
      requested = name_adduct,
      aliases = c("adduct", "best ion", "adduct_ion", "adduct_ions"),
      required = FALSE,
      label = "adduct"
    )
  )
}
