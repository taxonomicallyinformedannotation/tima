#' @title Prepare features edges
#'
#' @description This function prepares molecular network edges by combining
#'     MS1-based and spectral similarity edges, adding entropy information,
#'     and standardizing column names. Edges represent relationships between
#'     features in the molecular network.
#'
#' @include get_params.R
#' @include logs_utils.R
#' @include errors_utils.R
#' @include safe_fread.R
#' @include export_params.R
#' @include export_output.R
#' @include validations_params.R
#'
#' @param input [list] Named list containing paths to edge files. Must have
#'     "ms1" and
#'     "spectral" elements pointing to respective edge files.
#' @param output [character] Path where prepared edges should
#'     be saved
#' @param name_source [character] Name of the source feature
#'     column in input files
#' @param name_target [character] Name of the target feature
#'     column in input files
#'
#' @return Character string path to the prepared edges file
#'
#' @family preparation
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
#' input_1 <- get_params(
#'   step =
#'     "prepare_features_edges"
#' )$files$networks$spectral$edges$raw$ms1
#' input_2 <- get_params(
#'   step =
#'     "prepare_features_edges"
#' )$files$networks$spectral$edges$raw$spectral
#' get_file(url = paste0(dir, input_1), export = input_1)
#' get_file(url = paste0(dir, input_2), export = input_2)
#' prepare_features_edges(
#'   input = list("ms1" = input_1, "spectral" = input_2)
#' )
#' unlink("data", recursive = TRUE)
#' }
prepare_features_edges <- function(
  input = NULL,
  output = NULL,
  name_source = NULL,
  name_target = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_features_edges",
    paths = list(
      input = c("files", "networks", "spectral", "edges", "raw"),
      output = c("files", "networks", "spectral", "edges", "prepared"),
      name_source = c("names", "source"),
      name_target = c("names", "target")
    )
  )
  .prepare_features_edges_check_input(input)

  .assert_single_char(output, "output")

  ctx <- log_operation("prepare_features_edges", n_edge_types = length(input))

  validate_character(
    name_source,
    param_name = "name_source",
    allow_empty = FALSE
  )
  validate_character(
    name_target,
    param_name = "name_target",
    allow_empty = FALSE
  )

  .prepare_features_edges_check_files(input)

  edges_tables <- .prepare_features_edges_load(input)
  edges_ms1 <- .prepare_features_edges_tag_ms1(
    edges_tables[["ms1"]],
    name_source = name_source,
    name_target = name_target
  ) |>
    .prepare_features_edges_unique_ms1(
      name_source = name_source,
      name_target = name_target
    )
  edges_ms2 <- .prepare_features_edges_standardize_spectral(
    edges_tables[["spectral"]]
  ) |>
    .prepare_features_edges_tag_ms2(
      name_source = name_source,
      name_target = name_target
    )
  rm(edges_tables)

  entropy_columns <- c(
    name_source,
    "feature_spectrum_entropy",
    "feature_spectrum_peaks"
  )
  entropy_columns <- entropy_columns[entropy_columns %in% names(edges_ms2)]
  features_entropy <- .prepare_features_edges_entropy(
    edges_ms2,
    entropy_columns,
    name_source
  )

  edges_ms2 <- .prepare_features_edges_align(
    edges_ms2,
    edges_ms1,
    features_entropy,
    name_source,
    name_target
  )

  step2 <- .prepare_features_edges_merge_entropy(
    edges_ms1,
    features_entropy,
    entropy_columns,
    name_source
  )
  edges_table_treated <- .prepare_features_edges_merge_spectral(
    step2,
    edges_ms2
  )
  rm(step2)

  edges_table_treated <- .prepare_features_edges_finalize(
    edges_table_treated,
    name_source,
    name_target
  )

  # Retain p_value from MS1 intensity covariance edges (intensity covariance edges only)
  # p_value column is automatically preserved in full_join and kept through processing

  log_complete(ctx, n_edges = nrow(edges_table_treated))

  rm(edges_ms1, edges_ms2, features_entropy)

  export_params(
    parameters = step_params,
    step = "prepare_features_edges"
  )
  export_output(x = edges_table_treated, file = output)

  output
}

#' @title Check that the edges input names the ms1 and spectral files
#' @param input [list] Named list of edge file paths.
#' @return `NULL` invisibly; aborts with a `tima_validation_error` otherwise.
#' @noRd
.prepare_features_edges_check_input <- function(input) {
  input_names <- names(input)
  if (
    is.null(input_names) ||
      !"ms1" %in% input_names ||
      !"spectral" %in% input_names
  ) {
    cli::cli_abort(
      "input must contain 'ms1' and 'spectral' elements",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  invisible(NULL)
}

#' @title Check that every edge file exists
#' @param input [list] Named list of edge file paths.
#' @return `NULL` invisibly; aborts with a `tima_validation_error` listing
#'     the missing files otherwise.
#' @noRd
.prepare_features_edges_check_files <- function(input) {
  all_files <- unlist(input)
  missing_files <- all_files[!file.exists(all_files)]
  if (length(missing_files) > 0L) {
    tima_abort(
      problem = "Edge file(s) not found",
      expected = "All edge files to exist",
      received = paste0(length(missing_files), " missing file(s)"),
      fix = paste0(
        "Check these files:\n",
        paste0("  - ", missing_files, collapse = "\n")
      ),
      class = c("tima_validation_error", "tima_error")
    )
  }
  invisible(NULL)
}

#' @title Read the edge tables as character columns
#' @description Logs the paths and row counts, and wraps read errors in a
#'     `tima_runtime_error`.
#' @param input [list] Named list of edge file paths (with "ms1" and
#'     "spectral").
#' @return Named list of edge tables, one per element of `input`.
#' @noRd
.prepare_features_edges_load <- function(input) {
  log_debug("MS1 edges: %s", input[["ms1"]])
  log_debug("Spectral edges: %s", input[["spectral"]])

  edges_tables <- tryCatch(
    {
      stats::setNames(
        Map(
          function(x, y) {
            safe_fread(
              file = x,
              file_type = paste0(y, " edges"),
              na.strings = c("", "NA"),
              colClasses = "character"
            )
          },
          input,
          names(input)
        ),
        names(input)
      )
    },
    error = function(e) {
      cli::cli_abort(
        c(
          "failed to read edge files",
          "x" = conditionMessage(e)
        ),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )

  log_debug("MS1 edges: %d rows", nrow(edges_tables[["ms1"]]))
  log_debug("Spectral edges: %d rows", nrow(edges_tables[["spectral"]]))
  edges_tables
}

#' @title Derive candidate similarity columns from legacy spectral columns
#' @description Adds `candidate_score_similarity` from `score` and
#'     `candidate_count_similarity_peaks_matched` from `matched_peaks` when
#'     the new column is absent and the legacy one is present.
#' @param edge_table [data.frame] Spectral edges.
#' @return The edge table, possibly with the two columns added.
#' @noRd
.prepare_features_edges_standardize_spectral <- function(edge_table) {
  if (
    !"candidate_score_similarity" %in% names(edge_table) &&
      "score" %in% names(edge_table)
  ) {
    edge_table <- edge_table |>
      tidytable::mutate(candidate_score_similarity = as.numeric(score))
  }

  if (
    !"candidate_count_similarity_peaks_matched" %in% names(edge_table) &&
      "matched_peaks" %in% names(edge_table)
  ) {
    edge_table <- edge_table |>
      tidytable::mutate(
        candidate_count_similarity_peaks_matched = as.integer(matched_peaks)
      )
  }

  edge_table
}

#' @title Drop the legacy score and matched_peaks columns
#' @param edge_table [data.frame] Edges.
#' @return The edge table without `score` and `matched_peaks`.
#' @noRd
.prepare_features_edges_drop_legacy <- function(edge_table) {
  legacy_columns <- intersect(c("score", "matched_peaks"), names(edge_table))
  if (length(legacy_columns) > 0L) {
    edge_table <- edge_table |>
      tidytable::select(-tidyselect::any_of(legacy_columns))
  }
  edge_table
}

#' @title Tag MS1 edges as self, intensity_covariance, or ms1_structural
#' @noRd
.prepare_features_edges_tag_ms1 <- function(
  edge_table,
  name_source,
  name_target
) {
  n_e <- nrow(edge_table)
  if (n_e == 0L) {
    edge_table$.edge_type_ms1 <- character(0L)
    return(edge_table)
  }
  src_v <- if (name_source %in% names(edge_table)) {
    as.character(edge_table[[name_source]])
  } else {
    rep.int(NA_character_, n_e)
  }
  tgt_v <- if (name_target %in% names(edge_table)) {
    as.character(edge_table[[name_target]])
  } else {
    rep.int(NA_character_, n_e)
  }
  lbl_v <- if ("label" %in% names(edge_table)) {
    tolower(trimws(as.character(edge_table$label)))
  } else {
    rep.int(NA_character_, n_e)
  }
  src_col_v <- if ("source" %in% names(edge_table)) {
    tolower(trimws(as.character(edge_table$source)))
  } else {
    rep.int(NA_character_, n_e)
  }
  is_self <- is.na(tgt_v) | (!is.na(src_v) & src_v == tgt_v)
  is_cov <- (!is.na(lbl_v) &
    lbl_v %in% c("covariance", "intensity_covariance")) |
    (!is.na(src_col_v) & src_col_v == "intensity_covariance")
  tag <- rep.int("ms1_structural", n_e)
  tag[is_cov] <- "intensity_covariance"
  tag[is_self] <- "self"
  edge_table$.edge_type_ms1 <- tag
  edge_table
}

#' @title Tag MS2 edges as self or spectral
#' @noRd
.prepare_features_edges_tag_ms2 <- function(
  edge_table,
  name_source,
  name_target
) {
  n_e <- nrow(edge_table)
  if (n_e == 0L) {
    edge_table$.edge_type_ms2 <- character(0L)
    return(edge_table)
  }
  src_v <- if (name_source %in% names(edge_table)) {
    as.character(edge_table[[name_source]])
  } else {
    rep.int(NA_character_, n_e)
  }
  tgt_v <- if (name_target %in% names(edge_table)) {
    as.character(edge_table[[name_target]])
  } else {
    rep.int(NA_character_, n_e)
  }
  is_self <- is.na(tgt_v) | (!is.na(src_v) & src_v == tgt_v)
  tag <- rep.int("spectral", n_e)
  tag[is_self] <- "self"
  edge_table$.edge_type_ms2 <- tag
  edge_table
}

#' @title Compute final edge_type and priority-sort before deduplication
#' @noRd
.prepare_features_edges_assign_edge_type <- function(edges_table_treated) {
  n_e_out <- nrow(edges_table_treated)
  if (n_e_out == 0L) {
    data.table::set(edges_table_treated, j = "edge_type", value = character(0L))
    return(
      edges_table_treated |>
        tidytable::select(
          -tidyselect::any_of(c(".edge_type_ms1", ".edge_type_ms2"))
        )
    )
  }
  e1 <- if (".edge_type_ms1" %in% names(edges_table_treated)) {
    as.character(edges_table_treated$.edge_type_ms1)
  } else {
    rep.int(NA_character_, n_e_out)
  }
  e2 <- if (".edge_type_ms2" %in% names(edges_table_treated)) {
    as.character(edges_table_treated$.edge_type_ms2)
  } else {
    rep.int(NA_character_, n_e_out)
  }
  is_self_row <- !is.na(edges_table_treated$feature_source) &
    edges_table_treated$feature_source == edges_table_treated$feature_target
  has_t1 <- !is.na(e1) & e1 %in% c("ms1_structural", "intensity_covariance")
  has_t2 <- !is.na(e2) & e2 == "spectral"

  edge_type_col <- rep.int("self", n_e_out)
  only_t1 <- !is_self_row & has_t1 & !has_t2
  only_t2 <- !is_self_row & !has_t1 & has_t2
  both_t <- !is_self_row & has_t1 & has_t2
  edge_type_col[only_t1] <- e1[only_t1]
  edge_type_col[only_t2] <- "spectral"
  edge_type_col[both_t] <- paste0(e1[both_t], ";spectral")

  prio <- rep.int(5L, n_e_out)
  prio[edge_type_col == "intensity_covariance"] <- 4L
  prio[edge_type_col == "ms1_structural"] <- 3L
  prio[edge_type_col %in% c("spectral", "intensity_covariance;spectral")] <- 2L
  prio[edge_type_col == "ms1_structural;spectral"] <- 1L

  data.table::set(edges_table_treated, j = "edge_type", value = edge_type_col)
  if (is.unsorted(prio)) {
    edges_table_treated <- edges_table_treated[
      order(prio, method = "radix"),
      ,
      drop = FALSE
    ]
  }
  edges_table_treated |>
    tidytable::select(
      -tidyselect::any_of(c(".edge_type_ms1", ".edge_type_ms2"))
    )
}

#' @title Extract the distinct per-feature entropy table
#' @param edges_ms2 [data.frame] Spectral edges.
#' @param entropy_columns [character] Entropy columns present in `edges_ms2`
#'     (may include `name_source`).
#' @param name_source [character] Source feature column.
#' @return A tidytable of distinct entropy rows, or an empty tidytable when
#'     no entropy column is present.
#' @noRd
.prepare_features_edges_entropy <- function(
  edges_ms2,
  entropy_columns,
  name_source
) {
  if (length(entropy_columns) > 0L) {
    .fast_distinct_with_key_guard(
      tidytable::as_tidytable(as.list(edges_ms2)[entropy_columns]),
      name_source
    )
  } else {
    tidytable::tidytable()
  }
}

#' @title Keep one MS1 edge per pair of features, whichever comes first
#' @description Losses are written from the heavier to the lighter feature, and
#'     covariance edges in any direction. The labelled edge of a pair is kept
#'     rather than its covariance edge.
#' @param edge_table [data.frame] Tagged MS1 edges.
#' @param name_source [character] Source feature column.
#' @param name_target [character] Target feature column.
#' @return The edge table without the other edges of each pair.
#' @noRd
.prepare_features_edges_unique_ms1 <- function(
  edge_table,
  name_source,
  name_target
) {
  is_pair <- edge_table$.edge_type_ms1 != "self"
  if (!any(is_pair)) {
    return(edge_table)
  }
  sources <- as.character(edge_table[[name_source]])
  targets <- as.character(edge_table[[name_target]])
  pairs <- which(is_pair)
  pairs <- pairs[order(
    edge_table$.edge_type_ms1[pairs] == "intensity_covariance"
  )]
  repeated <- pairs[duplicated(data.frame(
    pmin(sources[pairs], targets[pairs]),
    pmax(sources[pairs], targets[pairs])
  ))]
  edge_table[!seq_len(nrow(edge_table)) %in% repeated, , drop = FALSE]
}

#' @title Write the spectral edges in the direction of the MS1 edges
#' @description Edges are undirected: a pair found by both is one edge, whichever
#'     feature each table lists first.
#' @param edges_ms2 [data.frame] Spectral edges.
#' @param edges_ms1 [data.frame] MS1 edges.
#' @param features_entropy [data.frame] Entropy table.
#' @param name_source [character] Source feature column.
#' @param name_target [character] Target feature column.
#' @return The spectral edges, with source, target and the entropy columns of
#'     the source exchanged where the MS1 edges only have the opposite direction.
#' @noRd
.prepare_features_edges_align <- function(
  edges_ms2,
  edges_ms1,
  features_entropy,
  name_source,
  name_target
) {
  pair_cols <- c(name_source, name_target)
  opposite <- tidytable::as_tidytable(stats::setNames(
    as.list(edges_ms2)[rev(pair_cols)],
    pair_cols
  ))
  swap <- which(
    is.na(.fast_match_rows(edges_ms2, edges_ms1, pair_cols)) &
      !is.na(.fast_match_rows(opposite, edges_ms1, pair_cols))
  )
  if (length(swap) == 0L) {
    return(edges_ms2)
  }
  edges_ms2 <- as.list(edges_ms2)
  for (col in pair_cols) {
    edges_ms2[[col]][swap] <- opposite[[col]][swap]
  }
  own_row <- match(
    edges_ms2[[name_source]][swap],
    features_entropy[[name_source]]
  )
  for (col in setdiff(names(features_entropy), name_source)) {
    edges_ms2[[col]][swap] <- features_entropy[[col]][own_row]
  }
  tidytable::as_tidytable(edges_ms2)
}

#' @title Attach the entropy columns to the MS1 edges
#' @description Uses a keyed lookup when the source key is unique and the
#'     entropy columns are new, appending unmatched entropy rows; otherwise
#'     falls back to a full join.
#' @param edges_ms1 [data.frame] MS1 edges.
#' @param features_entropy [data.frame] Entropy table.
#' @param entropy_columns [character] Entropy columns present in the
#'     spectral edges.
#' @param name_source [character] Source feature column.
#' @return The MS1 edges with entropy information.
#' @noRd
.prepare_features_edges_merge_entropy <- function(
  edges_ms1,
  features_entropy,
  entropy_columns,
  name_source
) {
  extra_ent_cols <- setdiff(entropy_columns, name_source)
  if (length(entropy_columns) == 0L || nrow(features_entropy) == 0L) {
    return(data.table::copy(edges_ms1))
  }
  if (
    !(name_source %in%
      names(edges_ms1) &&
      name_source %in% names(features_entropy) &&
      !any(extra_ent_cols %in% names(edges_ms1)) &&
      !anyDuplicated(features_entropy[[name_source]]))
  ) {
    return(
      edges_ms1 |>
        tidytable::full_join(y = features_entropy)
    )
  }
  step2 <- data.table::copy(edges_ms1)
  src_ms1 <- step2[[name_source]]
  src_ent <- features_entropy[[name_source]]
  m_ent <- fastmatch::fmatch(src_ms1, src_ent)
  if (length(extra_ent_cols) > 0L) {
    data.table::set(
      step2,
      j = extra_ent_cols,
      value = lapply(as.list(features_entropy)[extra_ent_cols], `[`, m_ent)
    )
  }
  unmatched_ent <- is.na(fastmatch::fmatch(src_ent, src_ms1))
  if (any(unmatched_ent)) {
    step2 <- tidytable::bind_rows(
      step2,
      features_entropy[which(unmatched_ent), ]
    )
  }
  step2
}

#' @title Merge the spectral edges into the entropy-enriched MS1 edges
#' @description Matches rows on the shared columns; a one-to-one match fills
#'     the spectral-only columns in place and appends unmatched spectral
#'     rows, no match binds rows, and anything else falls back to a full join.
#' @param step2 [data.table] MS1 edges with entropy (may be modified by
#'     reference).
#' @param edges_ms2 [data.frame] Spectral edges.
#' @return The combined edges table.
#' @noRd
.prepare_features_edges_merge_spectral <- function(step2, edges_ms2) {
  common_cols <- intersect(names(step2), names(edges_ms2))
  if (
    nrow(step2) == 0L ||
      nrow(edges_ms2) == 0L ||
      length(common_cols) == 0L
  ) {
    return(tidytable::bind_rows(step2, edges_ms2))
  }
  m12 <- .fast_match_rows(step2, edges_ms2, common_cols)
  has_match <- !is.na(m12)
  if (!any(has_match)) {
    return(tidytable::bind_rows(step2, edges_ms2))
  }
  m21 <- .fast_match_rows(edges_ms2, step2, common_cols)
  idx1_matched <- which(has_match)
  idx2_matched <- which(!is.na(m21))
  if (
    length(idx1_matched) != length(idx2_matched) ||
      anyDuplicated(m12[idx1_matched]) ||
      anyDuplicated(m21[idx2_matched])
  ) {
    return(
      step2 |>
        tidytable::full_join(y = edges_ms2)
    )
  }
  ms2_extra_cols <- setdiff(names(edges_ms2), common_cols)
  y_matched_rows <- m12[idx1_matched]
  if (length(ms2_extra_cols) > 0L) {
    n_step2 <- nrow(step2)
    data.table::set(
      step2,
      j = ms2_extra_cols,
      value = lapply(
        as.list(edges_ms2)[ms2_extra_cols],
        function(col_v) {
          col_val <- rep(NA_character_, n_step2)
          col_val[idx1_matched] <- as.character(col_v[y_matched_rows])
          col_val
        }
      )
    )
  }
  unmatched_ms2 <- which(is.na(m21))
  if (length(unmatched_ms2) > 0L) {
    return(tidytable::bind_rows(step2, edges_ms2[unmatched_ms2, ]))
  }
  step2
}

#' @title Standardize the edge column names and deduplicate
#' @description Renames the source and target columns to `feature_source` and
#'     `feature_target`, fills a missing target with its source, removes
#'     duplicate pairs and drops the legacy similarity columns.
#' @param edges_table_treated [data.table] Combined edges.
#' @param name_source [character] Source feature column.
#' @param name_target [character] Target feature column.
#' @return The final edges table.
#' @noRd
.prepare_features_edges_finalize <- function(
  edges_table_treated,
  name_source,
  name_target
) {
  if (name_source != "feature_source" || name_target != "feature_target") {
    edges_table_treated <- edges_table_treated |>
      tidytable::rename(
        feature_source = !!as.name(name_source),
        feature_target = !!as.name(name_target)
      )
  }
  ft_vec <- edges_table_treated$feature_target
  na_ft <- is.na(ft_vec)
  if (any(na_ft)) {
    ft_vec[na_ft] <- edges_table_treated$feature_source[na_ft]
    data.table::set(edges_table_treated, j = "feature_target", value = ft_vec)
  }
  if (
    any(c(".edge_type_ms1", ".edge_type_ms2") %in% names(edges_table_treated))
  ) {
    edges_table_treated <- .prepare_features_edges_assign_edge_type(
      edges_table_treated
    )
  }
  edges_table_treated |>
    .fast_distinct_with_key_guard(c("feature_source", "feature_target")) |>
    .prepare_features_edges_drop_legacy()
}
