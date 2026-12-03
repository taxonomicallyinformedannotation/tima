.dedup_ordered_tuple_indices <- function(
  annotation_table,
  dedup_cols,
  ord1,
  bases_override = NULL
) {
  n_dc <- length(dedup_cols)
  dc_info <- lapply(dedup_cols, function(col_nm) {
    dc_v <- annotation_table[[col_nm]]
    u_dc <- unique(dc_v)
    id_i <- if (anyNA(u_dc)) {
      match(dc_v, u_dc)
    } else {
      fastmatch::fmatch(dc_v, u_dc)
    }
    list(id = id_i[ord1], base = as.double(max(1L, length(u_dc))))
  })
  ids_dc <- lapply(dc_info, `[[`, "id")
  bases_dc <- if (is.null(bases_override)) {
    vapply(dc_info, `[[`, numeric(1L), "base")
  } else {
    as.double(bases_override)
  }
  total_combos <- prod(bases_dc)
  if (total_combos < .Machine$integer.max) {
    k1 <- Reduce(
      function(acc, i) (acc - 1L) * as.integer(bases_dc[[i]]) + ids_dc[[i]],
      seq_len(n_dc)[-1L],
      init = ids_dc[[1L]]
    )
    keep1_idx <- ord1[!duplicated(k1)]
  } else if (total_combos < 4503599627370496) {
    k1 <- Reduce(
      function(acc, i) (acc - 1) * bases_dc[[i]] + ids_dc[[i]],
      seq_len(n_dc)[-1L],
      init = as.double(ids_dc[[1L]])
    )
    keep1_idx <- ord1[fastmatch::fmatch(k1, k1) == seq_along(k1)]
  } else {
    dedup_sub <- tidytable::as_tidytable(
      as.list(annotation_table)[dedup_cols]
    )[ord1, ]
    keep1_idx <- ord1[!duplicated(dedup_sub)]
  }
  keep1_idx
}

.rearrange_extract_sirius_sub <- function(annotation_table, t1_cols, model) {
  ann_names <- names(annotation_table)
  t2_cols <- intersect(
    c(
      "feature_id",
      "candidate_structure_inchikey_connectivity_layer",
      model$candidates_sirius_str_columns
    ),
    ann_names
  )
  sirius_new_cols <- setdiff(t2_cols, t1_cols)
  csi_idx <- if ("candidate_score_sirius_csi" %in% ann_names) {
    which(!is.na(annotation_table$candidate_score_sirius_csi))
  } else {
    integer(0L)
  }
  sirius_protos <- lapply(
    as.list(annotation_table)[sirius_new_cols],
    `[`,
    NA_integer_
  )
  sirius_sub <- NULL
  if (
    length(csi_idx) > 0L &&
      length(sirius_new_cols) > 0L &&
      all(
        c("feature_id", "candidate_structure_inchikey_connectivity_layer") %in%
          t1_cols
      )
  ) {
    sirius_keep_cols <- unique(c(
      "feature_id",
      "candidate_structure_inchikey_connectivity_layer",
      sirius_new_cols
    ))
    sirius_sub <- lapply(
      as.list(annotation_table)[sirius_keep_cols],
      `[`,
      csi_idx
    )
  }
  list(
    csi_idx = csi_idx,
    sirius_new_cols = sirius_new_cols,
    sirius_protos = sirius_protos,
    sirius_sub = sirius_sub
  )
}

.rearrange_transfer_zero_sim <- function(
  annotation_table,
  dedup_cols,
  sim_num,
  keep1_idx
) {
  zero_in_idx <- which(!is.na(sim_num) & sim_num <= 0)
  kept_na_rel <- which(is.na(sim_num[keep1_idx]))
  if (length(zero_in_idx) == 0L || length(kept_na_rel) == 0L) {
    return(list(sim_num = sim_num, zero_transfer_rows = integer(0L)))
  }
  c1 <- dedup_cols[[1L]]
  c2 <- dedup_cols[[length(dedup_cols)]]
  z1 <- annotation_table[[c1]][zero_in_idx]
  z2 <- annotation_table[[c2]][zero_in_idx]
  k_idx_na <- keep1_idx[kept_na_rel]
  k1 <- annotation_table[[c1]][k_idx_na]
  k2 <- annotation_table[[c2]][k_idx_na]
  u_f <- unique(z1)
  m_f <- fastmatch::fmatch(k1, u_f)
  cand_rel <- which(!is.na(m_f))
  if (length(cand_rel) == 0L) {
    return(list(sim_num = sim_num, zero_transfer_rows = integer(0L)))
  }
  u_i <- unique(z2)
  m_i <- fastmatch::fmatch(k2[cand_rel], u_i)
  both_rel <- cand_rel[!is.na(m_i)]
  if (length(both_rel) == 0L) {
    return(list(sim_num = sim_num, zero_transfer_rows = integer(0L)))
  }
  zf <- fastmatch::fmatch(z1, u_f)
  zi <- fastmatch::fmatch(z2, u_i)
  n_ui <- length(u_i)
  zk <- as.double(zf - 1L) * n_ui + zi
  kk <- as.double(m_f[both_rel] - 1L) * n_ui + m_i[!is.na(m_i)]
  hit_z <- !is.na(fastmatch::fmatch(kk, zk))
  zero_transfer_rows <- integer(0L)
  if (any(hit_z)) {
    zero_transfer_rows <- kept_na_rel[both_rel[hit_z]]
    sim_num[keep1_idx[zero_transfer_rows]] <- 0
  }
  list(sim_num = sim_num, zero_transfer_rows = zero_transfer_rows)
}

.rearrange_dedup_annotations <- function(
  annotation_table,
  t1_cols,
  sim_num,
  consume_input
) {
  n_in <- nrow(annotation_table)
  dedup_cols <- intersect(
    c(
      "feature_id",
      "candidate_structure_inchikey_no_stereo",
      "candidate_structure_inchikey_connectivity_layer"
    ),
    t1_cols
  )
  if (
    length(dedup_cols) == 3L &&
      identical(
        annotation_table$candidate_structure_inchikey_no_stereo,
        annotation_table$candidate_structure_inchikey_connectivity_layer
      )
  ) {
    dedup_cols <- c(
      "feature_id",
      "candidate_structure_inchikey_connectivity_layer"
    )
  }

  if (n_in <= 1L || length(dedup_cols) == 0L) {
    if (isTRUE(consume_input) && data.table::is.data.table(annotation_table)) {
      drop_cols <- setdiff(names(annotation_table), t1_cols)
      if (length(drop_cols) > 0L) {
        data.table::set(annotation_table, j = drop_cols, value = NULL)
      }
      annotation_table_merged <- tidytable::as_tidytable(
        as.list(annotation_table)[t1_cols]
      )
    } else {
      annotation_table_merged <- data.table::copy(
        tidytable::as_tidytable(as.list(annotation_table)[t1_cols])
      )
    }
    if ("candidate_score_similarity" %in% names(annotation_table_merged)) {
      data.table::set(
        annotation_table_merged,
        j = "candidate_score_similarity",
        value = sim_num
      )
    }
    return(annotation_table_merged)
  }

  has_zero_sim <- any(!is.na(sim_num) & sim_num <= 0)
  ord1 <- if (has_zero_sim) {
    sim_tier <- rep.int(2L, n_in)
    sim_tier[!is.na(sim_num) & sim_num > 0] <- 1L
    sim_tier[!is.na(sim_num) & sim_num <= 0] <- 3L
    order(sim_tier, -sim_num, na.last = TRUE, method = "radix")
  } else {
    order(-sim_num, na.last = TRUE, method = "radix")
  }
  keep1_idx <- .dedup_ordered_tuple_indices(
    annotation_table = annotation_table,
    dedup_cols = dedup_cols,
    ord1 = ord1
  )

  zero_transfer_rows <- integer(0L)
  if (has_zero_sim && !identical(keep1_idx, seq_len(n_in))) {
    zt <- .rearrange_transfer_zero_sim(
      annotation_table = annotation_table,
      dedup_cols = dedup_cols,
      sim_num = sim_num,
      keep1_idx = keep1_idx
    )
    sim_num <- zt$sim_num
    zero_transfer_rows <- zt$zero_transfer_rows
  }

  if (isTRUE(consume_input) && data.table::is.data.table(annotation_table)) {
    drop_cols <- setdiff(names(annotation_table), t1_cols)
    if (length(drop_cols) > 0L) {
      data.table::set(annotation_table, j = drop_cols, value = NULL)
    }
    if (identical(keep1_idx, seq_len(n_in))) {
      annotation_table_merged <- tidytable::as_tidytable(
        as.list(annotation_table)[t1_cols]
      )
      if ("candidate_score_similarity" %in% names(annotation_table_merged)) {
        data.table::set(
          annotation_table_merged,
          j = "candidate_score_similarity",
          value = sim_num
        )
      }
    } else {
      merged_list <- stats::setNames(
        lapply(t1_cols, function(col) {
          if (col == "candidate_score_similarity") {
            data.table::set(annotation_table, j = col, value = NULL)
            sim_num[keep1_idx]
          } else {
            col_v <- annotation_table[[col]]
            data.table::set(annotation_table, j = col, value = NULL)
            col_v[keep1_idx]
          }
        }),
        t1_cols
      )
      annotation_table_merged <- tidytable::as_tidytable(merged_list)
    }
  } else {
    annotation_table_merged <- tidytable::as_tidytable(
      as.list(annotation_table)[t1_cols]
    )[keep1_idx, ]
    if ("candidate_score_similarity" %in% names(annotation_table_merged)) {
      data.table::set(
        annotation_table_merged,
        j = "candidate_score_similarity",
        value = sim_num[keep1_idx]
      )
    }
  }

  if (length(zero_transfer_rows) > 0L) {
    z_cols <- intersect(
      c(
        "candidate_score_similarity_forward",
        "candidate_score_similarity_reverse",
        "candidate_count_similarity_peaks_matched"
      ),
      names(annotation_table_merged)
    )
    lapply(z_cols, function(z_col) {
      zv <- annotation_table_merged[[z_col]]
      na_z <- zero_transfer_rows[is.na(zv[zero_transfer_rows])]
      if (length(na_z) > 0L) {
        zv[na_z] <- as.vector(0, mode = typeof(zv))
        data.table::set(annotation_table_merged, j = z_col, value = zv)
      }
    })
  }
  annotation_table_merged
}

.rearrange_merge_sirius_scores <- function(
  annotation_table_merged,
  sirius_info
) {
  csi_idx <- sirius_info$csi_idx
  sirius_new_cols <- sirius_info$sirius_new_cols
  sirius_protos <- sirius_info$sirius_protos
  sirius_sub <- sirius_info$sirius_sub

  if (length(csi_idx) == 0L) {
    if (length(sirius_new_cols) > 0L) {
      n_rows <- nrow(annotation_table_merged)
      data.table::set(
        annotation_table_merged,
        j = sirius_new_cols,
        value = lapply(sirius_new_cols, function(col) {
          if (col == "candidate_score_sirius_csi") {
            rep.int(NA_real_, n_rows)
          } else {
            rep.int(sirius_protos[[col]], n_rows)
          }
        })
      )
    }
    return(annotation_table_merged)
  }
  if (is.null(sirius_sub)) {
    return(annotation_table_merged)
  }

  csi_num <- .as_numeric_dedup(sirius_sub[["candidate_score_sirius_csi"]])
  rel_ord2 <- order(-csi_num, na.last = TRUE, method = "radix")
  f2 <- sirius_sub[["feature_id"]][rel_ord2]
  ik2 <- sirius_sub[["candidate_structure_inchikey_connectivity_layer"]][
    rel_ord2
  ]
  u_f2 <- unique(f2)
  u_ik2 <- unique(ik2)
  f2_id <- if (anyNA(u_f2)) match(f2, u_f2) else fastmatch::fmatch(f2, u_f2)
  ik2_id <- if (anyNA(u_ik2)) {
    match(ik2, u_ik2)
  } else {
    fastmatch::fmatch(ik2, u_ik2)
  }
  n_ik2 <- max(1L, length(u_ik2))
  k2 <- as.double(f2_id - 1L) * n_ik2 + ik2_id
  keep2_mask <- !duplicated(k2)
  keep2_rel <- rel_ord2[keep2_mask]
  k2_u <- k2[keep2_mask]

  m_f <- fastmatch::fmatch(annotation_table_merged$feature_id, u_f2)
  m_ik <- fastmatch::fmatch(
    annotation_table_merged$candidate_structure_inchikey_connectivity_layer,
    u_ik2
  )
  both_ok <- !is.na(m_f) & !is.na(m_ik)
  m_pos <- rep.int(NA_integer_, nrow(annotation_table_merged))
  if (any(both_ok)) {
    k_m <- as.double(m_f[both_ok] - 1L) * n_ik2 + m_ik[both_ok]
    m_pos[both_ok] <- fastmatch::fmatch(k_m, k2_u)
  }
  csi_u <- csi_num[keep2_rel]
  data.table::set(
    annotation_table_merged,
    j = sirius_new_cols,
    value = lapply(sirius_new_cols, function(col) {
      if (col == "candidate_score_sirius_csi") {
        csi_u[m_pos]
      } else {
        sirius_sub[[col]][keep2_rel][m_pos]
      }
    })
  )
  annotation_table_merged
}

.rearrange_merge_formula_scores <- function(
  annotation_table_merged,
  formula_table
) {
  formula_new_cols <- setdiff(
    names(formula_table),
    names(annotation_table_merged)
  )
  formula_join_by <- intersect(
    c("feature_id", "candidate_structure_molecular_formula"),
    intersect(names(formula_table), names(annotation_table_merged))
  )
  if (
    length(formula_new_cols) == 0L ||
      length(formula_join_by) == 0L ||
      nrow(formula_table) == 0L
  ) {
    return(annotation_table_merged)
  }

  did_fast_formula <- FALSE
  if (length(formula_join_by) == 1L) {
    k_col <- formula_join_by[[1L]]
    fk <- formula_table[[k_col]]
    if (anyDuplicated(fk) == 0L) {
      m_for <- fastmatch::fmatch(annotation_table_merged[[k_col]], fk)
      data.table::set(
        annotation_table_merged,
        j = formula_new_cols,
        value = lapply(as.list(formula_table)[formula_new_cols], `[`, m_for)
      )
      did_fast_formula <- TRUE
    }
  } else if (length(formula_join_by) == 2L) {
    c1 <- formula_join_by[[1L]]
    c2 <- formula_join_by[[2L]]
    f_c1 <- formula_table[[c1]]
    f_c2 <- formula_table[[c2]]
    u1 <- unique(f_c1)
    u2 <- unique(f_c2)
    kf <- as.double(fastmatch::fmatch(f_c1, u1) - 1L) *
      max(1L, length(u2)) +
      fastmatch::fmatch(f_c2, u2)
    if (anyDuplicated(kf) == 0L) {
      m1 <- fastmatch::fmatch(annotation_table_merged[[c1]], u1)
      m2 <- fastmatch::fmatch(annotation_table_merged[[c2]], u2)
      both_f <- !is.na(m1) & !is.na(m2)
      m_for <- rep.int(NA_integer_, nrow(annotation_table_merged))
      if (any(both_f)) {
        km <- as.double(m1[both_f] - 1L) * max(1L, length(u2)) + m2[both_f]
        m_for[both_f] <- fastmatch::fmatch(km, kf)
      }
      data.table::set(
        annotation_table_merged,
        j = formula_new_cols,
        value = lapply(as.list(formula_table)[formula_new_cols], `[`, m_for)
      )
      did_fast_formula <- TRUE
    }
  }
  if (!did_fast_formula) {
    annotation_table_merged <- tidytable::left_join(
      annotation_table_merged,
      formula_table |>
        tidytable::select(
          tidyselect::any_of(c(formula_join_by, formula_new_cols))
        ),
      by = formula_join_by
    )
  }
  annotation_table_merged
}

.rearrange_merge_canopus_and_edges <- function(
  annotation_table_merged,
  canopus_table,
  edges_table
) {
  canopus_new_cols <- setdiff(
    names(canopus_table),
    names(annotation_table_merged)
  )
  if (length(canopus_new_cols) > 0L && nrow(canopus_table) > 0L) {
    if (!anyDuplicated(canopus_table$feature_id)) {
      m_can <- fastmatch::fmatch(
        annotation_table_merged$feature_id,
        canopus_table$feature_id
      )
      data.table::set(
        annotation_table_merged,
        j = canopus_new_cols,
        value = lapply(as.list(canopus_table)[canopus_new_cols], `[`, m_can)
      )
    } else {
      annotation_table_merged <- tidytable::left_join(
        annotation_table_merged,
        canopus_table |>
          tidytable::select(
            tidyselect::any_of(c("feature_id", canopus_new_cols))
          ),
        by = "feature_id"
      )
    }
  }

  edge_new_cols <- setdiff(
    c("feature_spectrum_entropy", "feature_spectrum_peaks"),
    names(annotation_table_merged)
  )
  if (length(edge_new_cols) > 0L && nrow(edges_table) > 0L) {
    first_src <- !duplicated(edges_table$feature_source)
    m_edge <- fastmatch::fmatch(
      annotation_table_merged$feature_id,
      edges_table$feature_source[first_src]
    )
    first_idx <- which(first_src)
    edge_cols_present <- intersect(edge_new_cols, names(edges_table))
    if (length(edge_cols_present) > 0L) {
      data.table::set(
        annotation_table_merged,
        j = edge_cols_present,
        value = lapply(
          as.list(edges_table)[edge_cols_present],
          function(col_v) col_v[first_idx][m_edge]
        )
      )
    }
  }
  annotation_table_merged
}

#' Rearrange Annotation Tables
#'
#' @description Internal helper to reorganize and merge annotation tables.
#'
#' @include columns_utils.R
#' @include logs_utils.R
#' @include get_default_paths.R
#' @include get_params.R
#' @include export_params.R
#' @include export_output.R
#' @include assert_utils.R
#'
#' @param annotation_table [data.frame] Data frame with annotations
#' @param formula_table [data.frame] Data frame with formula data
#' @param canopus_table [data.frame] Data frame with canopus data
#' @param edges_table [data.frame] Data frame with edges
#'
#' @return Data frame with rearranged annotations
#' @keywords internal
rearrange_annotations <- function(
  annotation_table,
  formula_table,
  canopus_table,
  edges_table,
  consume_input = FALSE
) {
  model <- columns_model()
  ann_names <- names(annotation_table)
  t1_cols <- intersect(
    c(
      model$features_columns,
      model$candidates_calculated_columns,
      model$candidates_spectra_columns,
      model$candidates_structures_columns
    ),
    ann_names
  )

  # Pre-extract SIRIUS structure-level rows BEFORE consuming/subsetting
  # annotation_table so we do not need to retain the full input table in memory.
  sirius_info <- .rearrange_extract_sirius_sub(annotation_table, t1_cols, model)
  sim_num <- if ("candidate_score_similarity" %in% ann_names) {
    .as_numeric_dedup(annotation_table$candidate_score_similarity)
  } else {
    rep(NA_real_, nrow(annotation_table))
  }

  annotation_table_merged <- .rearrange_dedup_annotations(
    annotation_table = annotation_table,
    t1_cols = t1_cols,
    sim_num = sim_num,
    consume_input = consume_input
  )
  rm(annotation_table, sim_num)

  annotation_table_merged <- .rearrange_merge_sirius_scores(
    annotation_table_merged = annotation_table_merged,
    sirius_info = sirius_info
  )
  rm(sirius_info)

  annotation_table_merged <- .rearrange_merge_formula_scores(
    annotation_table_merged = annotation_table_merged,
    formula_table = formula_table
  )
  .rearrange_merge_canopus_and_edges(
    annotation_table_merged = annotation_table_merged,
    canopus_table = canopus_table,
    edges_table = edges_table
  )
}
