#' @title Clean bio
#'
#' @description This function cleans and filters biologically weighted
#'     annotation results by calculating chemical consistency scores across
#'     network neighbors. Only features with at least 2 neighbors are evaluated.
#'     Internal helper for weight_annotations().
#'
#' @include coerce_utils.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include string_utils.R
#' @include validations_params.R
#'
#' @param annot_table_wei_bio Data frame containing biologically weighted
#'     annotations
#' @param edges_table Data frame listing, for each `feature_source`, its
#'     neighbors as `feature_target`, as returned by `load_edges_table()`
#' @param minimal_consistency Numeric minimum consistency score (0-1) required
#'     to retain a classification at each taxonomic level
#'
#' @return Data frame containing filtered biologically weighted annotations
#'     with consistency scores
#'
#' @seealso weight_bio
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Internal use only - called by weight_annotations()
#' cleaned <- clean_bio(
#'   annot_table_wei_bio = bio_weighted_annotations,
#'   edges_table = network_edges,
#'   minimal_consistency = 0.5
#' )
#' }
clean_bio <- function(
  annot_table_wei_bio,
  edges_table,
  minimal_consistency
) {
  ctx <- log_operation(
    "clean_bio",
    n_annotations = nrow(annot_table_wei_bio),
    minimal_consistency = minimal_consistency
  )

  validate_dataframe(
    annot_table_wei_bio,
    param_name = "annot_table_wei_bio",
    allow_empty = TRUE
  )

  validate_dataframe(
    edges_table,
    param_name = "edges_table",
    allow_empty = TRUE
  )

  validate_numeric_range(
    minimal_consistency,
    min_value = 0,
    max_value = 1,
    param_name = "minimal_consistency"
  )

  if (nrow(annot_table_wei_bio) == 0L) {
    log_warn("Empty annotation table provided")
    return(annot_table_wei_bio)
  }

  if (nrow(edges_table) == 0L) {
    log_warn("Empty edges table provided, cannot calculate consistency")
    return(.add_default_prediction_columns(annot_table_wei_bio))
  }

  annotations_distinct <- .extract_distinct_taxonomy_pairs(annot_table_wei_bio)

  edges_filtered <- .filter_edges_for_consistency(edges_table)

  log_debug(
    "Found %d valid edges for consistency calculation",
    nrow(edges_filtered)
  )

  # Early exit if no valid edges - add required columns with defaults
  if (nrow(edges_filtered) == 0L) {
    log_warn(
      "No features with >=2 neighbors found, skipping consistency calculation"
    )
    log_debug(
      "Adding default feature_pred_tax columns (all features marked as 'empty')"
    )
    return(.add_default_prediction_columns(annot_table_wei_bio))
  }

  # Pass edges and annotations separately to avoid materializing a huge
  # (edges × all_annotations) join that causes OOM on memory-limited runners.
  consistency_results <- .calculate_consistency_all_levels(
    edges_filtered = edges_filtered,
    annotations_for_join = annotations_distinct,
    minimal_consistency = minimal_consistency
  )

  rm(edges_filtered)

  has_pred_col <- "feature_pred_tax_cla_02sup_val" %in%
    colnames(annotations_distinct) &&
    !all(is.na(annotations_distinct$feature_pred_tax_cla_02sup_val))

  pred_tax_cols <- grep(
    "feature_pred_tax",
    names(annotations_distinct),
    value = TRUE
  )
  non_pred_cols <- setdiff(names(annotations_distinct), pred_tax_cols)

  has_u_fik <- isTRUE(attr(annotations_distinct, ".unique_feature_ik"))
  if (has_pred_col) {
    has_pred_row <- !is.na(annotations_distinct$feature_pred_tax_cla_02sup_val)
    df1 <- annotations_distinct[has_pred_row, ]
    pred_fids <- unique(df1$feature_id)
    keep_no_pred <- is.na(fastmatch::fmatch(
      annotations_distinct$feature_id,
      pred_fids
    ))
    df2 <- tidytable::as_tidytable(
      as.list(annotations_distinct)[non_pred_cols]
    )[keep_no_pred, ]
  } else {
    df1 <- NULL
    df2 <- tidytable::as_tidytable(as.list(annotations_distinct)[non_pred_cols])
  }
  rm(annotations_distinct)

  # Memory-efficient approach: merge all consistency results at once
  # instead of sequential purrr::reduce operations
  annot_table_wei_bio_preclean <- .merge_consistency_tables(
    base_df = df2,
    consistency_list = consistency_results,
    copy_input = FALSE
  )

  rm(df2, consistency_results)

  annot_table_wei_bio_preclean <- .add_default_prediction_columns(
    annot_table_wei_bio_preclean,
    copy_input = FALSE
  )

  if (is.null(df1) || nrow(df1) == 0L) {
    if (has_u_fik) {
      attr(annot_table_wei_bio_preclean, ".unique_feature_ik") <- TRUE
    }
    return(annot_table_wei_bio_preclean)
  }

  # Replace features that should be cleaned with their precomputed versions
  annot_table_wei_bio_clean <- tidytable::bind_rows(
    annot_table_wei_bio_preclean,
    df1
  )

  rm(
    annot_table_wei_bio_preclean,
    df1
  )

  log_complete(ctx, n_cleaned = nrow(annot_table_wei_bio_clean))

  annot_table_wei_bio_clean
}


#' Merge consistency tables efficiently for large datasets
#'
#' @description
#' Combines all consistency result tables into base dataframe using batch
#' operations to minimize memory overhead from sequential joins.
#'
#' @param base_df Data frame to which consistency data will be added
#' @param consistency_list List of consistency result data frames
#' @param copy_input Logical whether to copy `base_df` before mutating
#'
#' @return Merged dataframe with all consistency columns
#'
#' @keywords internal
.merge_consistency_tables <- function(
  base_df,
  consistency_list,
  copy_input = TRUE
) {
  if (length(consistency_list) == 0L) {
    return(base_df)
  }

  result <- if (copy_input) {
    data.table::copy(tidytable::as_tidytable(base_df))
  } else {
    tidytable::as_tidytable(base_df)
  }
  fids <- result$feature_id
  n_fids <- length(fids)
  merged_cols <- unlist(
    lapply(
      consistency_list,
      function(right_df) {
        val_cols <- setdiff(names(right_df), "feature_source")
        if (nrow(right_df) == 0L) {
          lapply(
            as.list(right_df)[val_cols],
            function(col_v) rep.int(col_v[NA_integer_], n_fids)
          )
        } else {
          m <- fastmatch::fmatch(fids, right_df$feature_source)
          lapply(as.list(right_df)[val_cols], `[`, m)
        }
      }
    ),
    recursive = FALSE
  )
  if (length(merged_cols) > 0L) {
    keep_last <- !duplicated(names(merged_cols), fromLast = TRUE)
    merged_cols <- merged_cols[keep_last]
    data.table::set(
      result,
      j = names(merged_cols),
      value = unname(merged_cols)
    )
  }

  if ("feature_id" %in% names(result) && names(result)[[1L]] != "feature_id") {
    data.table::setcolorder(
      result,
      c("feature_id", setdiff(names(result), "feature_id"))
    )
  }
  result
}

#' Add or fill default prediction columns in data frame
#'
#' @description
#' Ensures all taxonomy prediction columns exist with appropriate defaults.
#' Adds missing columns and fills NA values using clean vectorized approach.
#'
#' @param df Data frame to process
#' @param copy_input Logical whether to copy `df` before mutating
#'
#' @return Data frame with all prediction columns properly initialized
#'
#' @keywords internal
.add_default_prediction_columns <- function(df, copy_input = TRUE) {
  defaults <- list(
    feature_pred_tax_cla_01kin_val = NA_character_,
    consistency_structure_cla_kin = 1,
    feature_pred_tax_cla_01kin_score = NA_real_,
    feature_pred_tax_npc_01pat_val = NA_character_,
    consistency_structure_npc_pat = 1,
    feature_pred_tax_npc_01pat_score = NA_real_,
    feature_pred_tax_cla_02sup_val = NA_character_,
    consistency_structure_cla_sup = 1,
    feature_pred_tax_cla_02sup_score = NA_real_,
    feature_pred_tax_npc_02sup_val = NA_character_,
    consistency_structure_npc_sup = 1,
    feature_pred_tax_npc_02sup_score = NA_real_,
    feature_pred_tax_cla_03cla_val = NA_character_,
    consistency_structure_cla_cla = 1,
    feature_pred_tax_cla_03cla_score = NA_real_,
    feature_pred_tax_npc_03cla_val = NA_character_,
    consistency_structure_npc_cla = 1,
    feature_pred_tax_npc_03cla_score = NA_real_,
    feature_pred_tax_cla_04dirpar_val = NA_character_,
    consistency_structure_cla_par = 1,
    feature_pred_tax_cla_04dirpar_score = NA_real_
  )

  out <- if (copy_input) {
    data.table::copy(tidytable::as_tidytable(df))
  } else {
    tidytable::as_tidytable(df)
  }
  missing_cols <- setdiff(names(defaults), names(out))
  existing_cols <- intersect(names(defaults), names(out))

  if (length(missing_cols) > 0L) {
    n_rows <- nrow(out)
    data.table::set(
      out,
      j = missing_cols,
      value = lapply(defaults[missing_cols], rep.int, n_rows)
    )
  }

  non_na_existing <- existing_cols[
    !vapply(defaults[existing_cols], is.na, logical(1L))
  ]
  if (length(non_na_existing) > 0L) {
    has_na <- vapply(
      as.list(out)[non_na_existing],
      anyNA,
      logical(1L)
    )
    cols_to_fill <- non_na_existing[has_na]
    if (length(cols_to_fill) > 0L) {
      data.table::set(
        out,
        j = cols_to_fill,
        value = lapply(
          cols_to_fill,
          function(col) {
            col_v <- out[[col]]
            col_v[is.na(col_v)] <- defaults[[col]]
            col_v
          }
        )
      )
    }
  }

  out
}


#' Extract distinct structure-taxonomy pairs from annotations
#'
#' @description
#' Extracts unique structure-taxonomy combinations from annotation table,
#' removing duplicates while preserving all relevant columns.
#'
#' @param annot_table Data frame containing annotations
#'
#' @return Data frame with distinct structure-taxonomy pairs
#'
#' @keywords internal
.extract_distinct_taxonomy_pairs <- function(annot_table) {
  annot_table <- tidytable::as_tidytable(annot_table)
  n <- nrow(annot_table)
  if (n <= 1L) {
    return(annot_table)
  }
  tax_cols <- intersect(
    c(
      "feature_id",
      "candidate_structure_inchikey_connectivity_layer",
      "candidate_structure_inchikey_no_stereo",
      "candidate_structure_tax_cla_01kin",
      "candidate_structure_tax_npc_01pat",
      "candidate_structure_tax_cla_02sup",
      "candidate_structure_tax_npc_02sup",
      "candidate_structure_tax_cla_03cla",
      "candidate_structure_tax_npc_03cla",
      "candidate_structure_tax_cla_04dirpar",
      "score_weighted_bio"
    ),
    names(annot_table)
  )
  if (
    all(
      c(
        "feature_id",
        "candidate_structure_inchikey_connectivity_layer"
      ) %in%
        tax_cols
    )
  ) {
    f <- annot_table$feature_id
    k <- annot_table$candidate_structure_inchikey_connectivity_layer
    uf <- unique(f)
    uk <- unique(k)
    fid <- .fast_match(f, uf)
    kid <- .fast_match(k, uk)
    has_ns <- "candidate_structure_inchikey_no_stereo" %in% tax_cols
    if (has_ns) {
      ns <- annot_table$candidate_structure_inchikey_no_stereo
      u_ns <- unique(ns)
      ns_id <- .fast_match(ns, u_ns)
      pk <- .make_composite_key(
        fid,
        kid,
        ns_id,
        dims = c(length(uf), max(1L, length(uk)), max(1L, length(u_ns)))
      )
    } else {
      pk <- .make_composite_key(
        fid,
        kid,
        dims = c(length(uf), max(1L, length(uk)))
      )
    }
    if (anyDuplicated(pk) == 0L) {
      attr(annot_table, ".unique_feature_ik") <- TRUE
      return(annot_table)
    }
    is_dup_pk <- duplicated(pk) | duplicated(pk, fromLast = TRUE)
    dup_idx <- which(is_dup_pk)
    sub_dt <- tidytable::as_tidytable(
      lapply(as.list(annot_table)[tax_cols], `[`, dup_idx)
    )
    sub_dups <- duplicated(sub_dt)
    if (!any(sub_dups)) {
      return(annot_table)
    }
    return(annot_table[-dup_idx[sub_dups], ])
  }
  annot_table |>
    tidytable::distinct(
      tidyselect::all_of(tax_cols),
      .keep_all = TRUE
    )
}

#' Filter edges for consistency calculation
#'
#' @description
#' Filters edges to keep only features with at least 2 neighbors and
#' removes self-loops. Optionally filters by spectral entropy and labels.
#'
#' @param edges_table Data frame containing network edges
#' @param min_neighbors Integer minimum number of neighbors required (default:
#'     2)
#' @param min_entropy Numeric minimum spectral entropy (default: 0)
#'
#' @return Filtered edges data frame
#'
#' @keywords internal
.filter_edges_for_consistency <- function(
  edges_table,
  min_neighbors = 2L,
  min_entropy = 0
) {
  src <- edges_table$feature_source
  tgt <- edges_table$feature_target
  not_self <- !is.na(src) & !is.na(tgt) & src != tgt
  not_cov <- !.is_intensity_covariance_edge(edges_table)

  ent_raw <- edges_table$feature_spectrum_entropy
  if (is.numeric(ent_raw)) {
    ent_ok <- !is.na(ent_raw) & ent_raw > min_entropy
  } else {
    u_ent <- unique(ent_raw)
    u_num <- .parse_numeric_vector(u_ent)
    u_ok <- !is.na(u_num) & u_num > min_entropy
    ent_ok <- u_ok[fastmatch::fmatch(ent_raw, u_ent)]
  }

  if ("label" %in% colnames(edges_table)) {
    keep <- not_self & not_cov & (ent_ok | !is.na(edges_table$label))
  } else {
    keep <- not_self & not_cov & ent_ok
  }

  has_sim_col <- "candidate_score_similarity" %in% colnames(edges_table)
  if (has_sim_col) {
    # A finite similarity <= 0 is evidence of dissimilarity, not a neighbor.
    # Edges without a similarity (e.g. labelled MS1 edges) stay unweighted.
    sim_all <- .parse_numeric_vector(edges_table$candidate_score_similarity)
    keep <- keep & !(is.finite(sim_all) & sim_all <= 0)
  }

  if (!any(keep)) {
    return(tidytable::select(
      edges_table[0L, ],
      tidyselect::any_of(c(
        "feature_source",
        "feature_target",
        "candidate_score_similarity"
      ))
    ))
  }

  src_k <- src[keep]
  tgt_k <- tgt[keep]
  sim_k <- if (has_sim_col) {
    s_num <- .parse_numeric_vector(edges_table$candidate_score_similarity[keep])
    bad_s <- !is.finite(s_num)
    if (any(bad_s)) {
      s_num[bad_s] <- 1
    }
    s_num
  } else {
    NULL
  }

  if (has_sim_col && length(sim_k) > 1L && any(sim_k != sim_k[1L])) {
    ord_sim <- order(-sim_k, method = "radix")
    src_k <- src_k[ord_sim]
    tgt_k <- tgt_k[ord_sim]
    sim_k <- sim_k[ord_sim]
  }

  u_nodes <- unique(c(unique(src_k), unique(tgt_k)))
  n_nodes <- length(u_nodes)
  s_id <- fastmatch::fmatch(src_k, u_nodes)
  t_id <- fastmatch::fmatch(tgt_k, u_nodes)

  pair_key <- (as.numeric(s_id) - 1) * n_nodes + t_id
  not_dup <- !duplicated(pair_key)

  s_dedup <- s_id[not_dup]
  counts <- tabulate(s_dedup, nbins = n_nodes)
  keep_deg <- counts[s_dedup] >= min_neighbors

  idx_final <- which(not_dup)[keep_deg]
  if (has_sim_col) {
    return(tidytable::tidytable(
      feature_source = src_k[idx_final],
      feature_target = tgt_k[idx_final],
      candidate_score_similarity = sim_k[idx_final]
    ))
  }
  tidytable::tidytable(
    feature_source = src_k[idx_final],
    feature_target = tgt_k[idx_final]
  )
}

#' Calculate consistency scores for all taxonomic levels
#'
#' @description
#' Wrapper function that calculates consistency scores across all taxonomic
#' levels (ClassyFire and NPC hierarchies). Pre-computes the denominator
#' (total distinct target features per source) once, then processes all
#' levels in a single pass over the edges for maximum efficiency.
#'
#' @param edges_filtered Data frame with unique (feature_source, feature_target)
#'     pairs already filtered for min-neighbor requirement
#' @param annotations_for_join Data frame with (feature_id, taxonomy_cols…,
#'     score_weighted_bio)
#' @param minimal_consistency Numeric minimum consistency threshold (0-1)
#'
#' @return List of data frames with consistency scores for each level
#'
#' @keywords internal
.calculate_consistency_all_levels <- function(
  edges_filtered,
  annotations_for_join,
  minimal_consistency
) {
  levels <- list(
    list(
      col = "candidate_structure_tax_cla_01kin",
      consistency = "consistency_structure_cla_kin",
      score = "feature_pred_tax_cla_01kin_score",
      val = "feature_pred_tax_cla_01kin_val"
    ),
    list(
      col = "candidate_structure_tax_npc_01pat",
      consistency = "consistency_structure_npc_pat",
      score = "feature_pred_tax_npc_01pat_score",
      val = "feature_pred_tax_npc_01pat_val"
    ),
    list(
      col = "candidate_structure_tax_cla_02sup",
      consistency = "consistency_structure_cla_sup",
      score = "feature_pred_tax_cla_02sup_score",
      val = "feature_pred_tax_cla_02sup_val"
    ),
    list(
      col = "candidate_structure_tax_npc_02sup",
      consistency = "consistency_structure_npc_sup",
      score = "feature_pred_tax_npc_02sup_score",
      val = "feature_pred_tax_npc_02sup_val"
    ),
    list(
      col = "candidate_structure_tax_cla_03cla",
      consistency = "consistency_structure_cla_cla",
      score = "feature_pred_tax_cla_03cla_score",
      val = "feature_pred_tax_cla_03cla_val"
    ),
    list(
      col = "candidate_structure_tax_npc_03cla",
      consistency = "consistency_structure_npc_cla",
      score = "feature_pred_tax_npc_03cla_score",
      val = "feature_pred_tax_npc_03cla_val"
    ),
    list(
      col = "candidate_structure_tax_cla_04dirpar",
      consistency = "consistency_structure_cla_par",
      score = "feature_pred_tax_cla_04dirpar_score",
      val = "feature_pred_tax_cla_04dirpar_val"
    )
  )

  ann_fids_raw <- annotations_for_join$feature_id
  u_fids <- sort(unique(c(
    unique(ann_fids_raw),
    unique(edges_filtered$feature_source),
    unique(edges_filtered$feature_target)
  )))
  n_fids <- length(u_fids)

  ann_fid <- fastmatch::fmatch(ann_fids_raw, u_fids)
  edge_src <- fastmatch::fmatch(edges_filtered$feature_source, u_fids)
  edge_tgt <- fastmatch::fmatch(edges_filtered$feature_target, u_fids)

  # Only count target features of the annotation table. It also holds the
  # features without candidate: neighbors that support no class.
  is_annotated_fid <- tabulate(ann_fid, nbins = n_fids) > 0L
  keep_edge <- !is.na(edge_src) & !is.na(edge_tgt) & is_annotated_fid[edge_tgt]
  edge_src_ann <- edge_src[keep_edge]
  edge_tgt_ann <- edge_tgt[keep_edge]

  has_sim_w <- "candidate_score_similarity" %in%
    colnames(edges_filtered) &&
    length(edge_src_ann) > 0L
  edge_w_ann <- if (has_sim_w) {
    w_num <- .parse_numeric_vector(
      edges_filtered$candidate_score_similarity[keep_edge]
    )
    bad_w <- !is.finite(w_num) | w_num <= 0
    if (any(bad_w)) {
      w_num[bad_w] <- 1
    }
    if (all(w_num == w_num[1L])) {
      has_sim_w <- FALSE
      NULL
    } else {
      w_num
    }
  } else {
    NULL
  }

  # Since edges_filtered has distinct (feature_source, feature_target) pairs,
  # n_targets per source is tabulate(edge_src_ann) (or weighted sum when
  # varying candidate_score_similarity weights are present)
  n_targets_by_fid <- if (has_sim_w) {
    w_sum <- numeric(n_fids)
    rs <- rowsum(edge_w_ann, edge_src_ann, reorder = FALSE)
    w_sum[as.integer(rownames(rs))] <- as.double(rs[, 1L])
    w_sum
  } else {
    tabulate(edge_src_ann, nbins = n_fids)
  }

  if (length(edge_src_ann) > 0L) {
    ord_e <- order(edge_tgt_ann, edge_src_ann, method = "radix")
    e_tgt_s <- edge_tgt_ann[ord_e]
    e_src_s <- edge_src_ann[ord_e]
    e_w_s <- if (has_sim_w) edge_w_ann[ord_e] else NULL
    tgt_deg <- tabulate(e_tgt_s, nbins = n_fids)
    tgt_ends <- cumsum(tgt_deg)
    tgt_starts <- tgt_ends - tgt_deg + 1L
  }

  # Pre-sort annotations by decreasing score_weighted_bio so first occurrence
  # per (fid, tax_id) has max(score_weighted_bio, na.rm = TRUE) in O(N)
  scores_raw <- annotations_for_join$score_weighted_bio
  ord_score <- order(scores_raw, decreasing = TRUE, na.last = TRUE)
  ann_fid_sorted <- ann_fid[ord_score]
  scores_sorted <- scores_raw[ord_score]

  lapply(levels, function(lvl) {
    empty_result <- tidytable::tidytable(
      feature_source = u_fids[0L],
      !!as.name(lvl$val) := character(0L),
      !!as.name(lvl$consistency) := numeric(0L),
      !!as.name(lvl$score) := numeric(0L)
    )

    if (length(edge_src_ann) == 0L) {
      return(empty_result)
    }

    col_vals <- annotations_for_join[[lvl$col]][ord_score]
    # A structure in several classes ("A $ B") votes for each of them
    u_vals <- unique(col_vals[!is.na(col_vals)])
    classes <- .split_classes(u_vals)
    if (nrow(classes) == 0L) {
      return(empty_result)
    }
    val_id <- fastmatch::fmatch(col_vals, u_vals)
    n_classes <- tabulate(classes$id, nbins = length(u_vals))[val_id]
    n_classes[is.na(n_classes)] <- 0L
    row_v <- rep.int(seq_along(col_vals), n_classes)

    first_class <- match(seq_along(u_vals), classes$id)[val_id]
    voting <- n_classes > 0L
    vals_v <- classes$class[
      sequence(n_classes[voting], from = first_class[voting])
    ]
    fid_v <- ann_fid_sorted[row_v]
    sc_v <- scores_sorted[row_v]

    u_tax <- sort(unique(vals_v))
    n_tax <- length(u_tax)
    tax_v <- fastmatch::fmatch(vals_v, u_tax)

    pair_key <- as.double(fid_v - 1L) * n_tax + tax_v
    first_pair <- !duplicated(pair_key)

    u_fid_pair <- fid_v[first_pair]
    u_tax_pair <- tax_v[first_pair]
    u_sc_pair <- sc_v[first_pair]
    u_pair_keys <- pair_key[first_pair]

    deg_p <- tgt_deg[u_fid_pair]
    has_e <- deg_p > 0L
    if (!any(has_e)) {
      return(empty_result)
    }
    deg_k <- deg_p[has_e]
    starts_k <- tgt_starts[u_fid_pair[has_e]]
    tax_k <- u_tax_pair[has_e]

    acc <- .clean_bio_accumulate_edges(
      deg_k = deg_k,
      starts_k = starts_k,
      tax_k = tax_k,
      e_src_s = e_src_s,
      e_w_s = e_w_s,
      has_sim_w = has_sim_w,
      n_tax = n_tax
    )
    u_j_key <- acc$u_j_key
    c_cnt <- acc$c_cnt
    c_src <- as.integer(floor((u_j_key - 1) / n_tax)) + 1L
    c_tax <- as.integer((u_j_key - 1) %% n_tax) + 1L
    c_pair_key <- u_j_key

    cons_vec <- c_cnt / n_targets_by_fid[c_src]
    src_sc <- u_sc_pair[fastmatch::fmatch(c_pair_key, u_pair_keys)]
    score_vec <- cons_vec * src_sc
    score_vec[is.infinite(score_vec) & score_vec < 0] <- NA_real_

    # Without score of its own, the neighbors alone decide on the class
    ord_res <- order(-score_vec, -cons_vec, na.last = TRUE)
    keep_top <- ord_res[!duplicated(c_src[ord_res])]

    top_src <- c_src[keep_top]
    top_tax <- u_tax[c_tax[keep_top]]
    top_cons <- cons_vec[keep_top]
    top_sc <- score_vec[keep_top]

    top_val <- rep.int("notConsistent", length(top_sc))
    top_val[is.na(top_sc)] <- NA_character_
    consistent <- !is.na(top_sc) & top_sc >= minimal_consistency
    top_val[consistent] <- top_tax[consistent]

    out <- tidytable::tidytable(
      feature_source = u_fids[top_src],
      v_col = top_val,
      c_col = top_cons,
      s_col = top_sc
    )
    data.table::setnames(
      out,
      c("v_col", "c_col", "s_col"),
      c(lvl$val, lvl$consistency, lvl$score)
    )
    out
  })
}

#' @noRd
.clean_bio_accumulate_edges <- function(
  deg_k,
  starts_k,
  tax_k,
  e_src_s,
  e_w_s,
  has_sim_w,
  n_tax,
  chunk_cap = 2000000
) {
  total_exp <- sum(as.double(deg_k))
  if (total_exp <= chunk_cap) {
    seq_idx <- sequence(deg_k, from = starts_k)
    j_src <- e_src_s[seq_idx]
    j_tax <- rep.int(tax_k, deg_k)
    j_key <- as.double(j_src - 1L) * n_tax + j_tax
    u_j_key <- sort(unique(j_key), method = "radix")
    j_id <- fastmatch::fmatch(j_key, u_j_key)
    c_cnt <- if (has_sim_w) {
      as.double(rowsum(e_w_s[seq_idx], j_id, reorder = TRUE)[, 1L])
    } else {
      as.double(tabulate(j_id, nbins = length(u_j_key)))
    }
    return(list(u_j_key = u_j_key, c_cnt = c_cnt))
  }

  cum_d <- cumsum(as.double(deg_k))
  n_k <- length(deg_k)
  chunk_keys <- list()
  chunk_vals <- list()
  pos <- 1L
  while (pos <= n_k) {
    base_d <- if (pos == 1L) 0 else cum_d[pos - 1L]
    # Always advance by at least one key even if it alone exceeds chunk_cap
    end_pos <- max(pos, findInterval(base_d + chunk_cap, cum_d))
    sub <- pos:end_pos
    c_deg <- deg_k[sub]
    seq_idx <- sequence(c_deg, from = starts_k[sub])
    j_src <- e_src_s[seq_idx]
    j_tax <- rep.int(tax_k[sub], c_deg)
    j_key <- as.double(j_src - 1L) * n_tax + j_tax
    u_ck <- sort(unique(j_key), method = "radix")
    c_id <- fastmatch::fmatch(j_key, u_ck)
    c_val <- if (has_sim_w) {
      as.double(rowsum(e_w_s[seq_idx], c_id, reorder = TRUE)[, 1L])
    } else {
      as.double(tabulate(c_id, nbins = length(u_ck)))
    }
    chunk_keys[[length(chunk_keys) + 1L]] <- u_ck
    chunk_vals[[length(chunk_vals) + 1L]] <- c_val
    pos <- end_pos + 1L
  }

  all_keys <- unlist(chunk_keys, use.names = FALSE)
  all_vals <- unlist(chunk_vals, use.names = FALSE)
  u_j_key <- sort(unique(all_keys), method = "radix")
  m_id <- fastmatch::fmatch(all_keys, u_j_key)
  c_cnt <- as.double(rowsum(all_vals, m_id, reorder = TRUE)[, 1L])
  list(u_j_key = u_j_key, c_cnt = c_cnt)
}
