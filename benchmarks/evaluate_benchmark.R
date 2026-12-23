# Reproducible evaluation and SVG plotting for TIMA benchmark outputs.

#' Extract unique 14-character 2D InChIKey connectivity layers from RDS spectra
#'
#' @param rds_paths Named or unnamed character vector of .rds Spectra paths.
#' @return List with `union` (character vector of unique 2D InChIKeys) and
#'   `per_library` (data.frame with `library`, `n_spectra`, `n_unique_ik2d`).
extract_library_ik_set <- function(rds_paths) {
  per_lib <- vector("list", length(rds_paths))
  ik_by_lib <- vector("list", length(rds_paths))
  all_iks <- character(0L)
  lib_names <- names(rds_paths)
  if (is.null(lib_names)) {
    lib_names <- basename(rds_paths)
  }
  names(ik_by_lib) <- lib_names

  for (i in seq_along(rds_paths)) {
    path <- rds_paths[[i]]
    lib_label <- lib_names[[i]]
    if (!file.exists(path)) {
      stop(sprintf("Missing library RDS file: %s", path), call. = FALSE)
    }
    sp <- readRDS(path)
    vars <- Spectra::spectraVariables(sp)
    iks <- if ("inchikey_connectivity_layer" %in% vars) {
      as.character(sp$inchikey_connectivity_layer)
    } else if ("inchikey" %in% vars) {
      sub("-.*", "", as.character(sp$inchikey))
    } else {
      character(0L)
    }
    iks <- trimws(iks)
    iks <- iks[!is.na(iks) & nzchar(iks) & nchar(iks) >= 14L]
    iks <- substr(iks, 1L, 14L)
    u_iks <- unique(iks)
    ik_by_lib[[i]] <- u_iks
    all_iks <- c(all_iks, u_iks)
    per_lib[[i]] <- data.frame(
      library = lib_label,
      n_spectra = length(sp),
      n_unique_ik2d = length(u_iks),
      stringsAsFactors = FALSE
    )
  }

  list(
    union = unique(all_iks),
    by_library = ik_by_lib,
    per_library = data.table::rbindlist(per_lib, use.names = TRUE)
  )
}

#' Compute best (minimum) rank of the true 2D InChIKey per query feature
#'
#' Candidates tied with the true structure are counted ahead of it, so a
#' top-k hit never depends on how a tie would be broken.
#'
#' @param cand_df Data frame with `feature_id`,
#'   `candidate_structure_inchikey_connectivity_layer`, and `rank_col`.
#' @param meta_df Data frame with `feature_id` and `inchikey_connectivity_layer`.
#' @param rank_col Name of the integer/numeric rank column to evaluate.
#' @return Numeric vector aligned to `meta_df$feature_id` giving best rank
#'   (`Inf` if the true 2D structure was not recovered or had `NA` rank).
compute_best_correct_ranks <- function(
  cand_df,
  meta_df,
  rank_col = "rank_final"
) {
  n_q <- nrow(meta_df)
  if (n_q == 0L) {
    return(numeric(0L))
  }
  out <- rep(Inf, n_q)
  if (nrow(cand_df) == 0L || !(rank_col %in% names(cand_df))) {
    return(out)
  }

  q_fid <- as.character(meta_df$feature_id)
  q_ik <- as.character(meta_df$inchikey_connectivity_layer)

  c_fid <- as.character(cand_df$feature_id)
  c_ik <- as.character(cand_df$candidate_structure_inchikey_connectivity_layer)
  c_rk <- suppressWarnings(as.numeric(cand_df[[rank_col]]))

  m_q <- match(c_fid, q_fid)
  ranked <- !is.na(m_q) & !is.na(c_rk) & is.finite(c_rk) & c_rk >= 1
  hit <- ranked & !is.na(c_ik) & nzchar(c_ik) & c_ik == q_ik[m_q]

  if (!any(hit)) {
    return(out)
  }

  tie_key <- paste(m_q, c_rk)
  tie_size <- table(tie_key[ranked & !duplicated(paste(tie_key, c_ik))])

  hit_q <- m_q[hit]
  hit_rk <- c_rk[hit] + as.numeric(tie_size[tie_key[hit]]) - 1
  ord <- order(hit_q, hit_rk, method = "radix")
  hit_q_o <- hit_q[ord]
  hit_rk_o <- hit_rk[ord]
  first_hit <- !duplicated(hit_q_o)
  out[hit_q_o[first_hit]] <- hit_rk_o[first_hit]
  out
}

#' Compute top-k hit counts and percentages from best-rank vector
#'
#' @param best_ranks Numeric vector of best correct ranks (`Inf` for misses).
#' @param ks Integer vector of k cutoffs.
#' @param subset_mask Optional logical vector selecting query subset.
#' @return Data frame with columns `k`, `n_queries`, `n_hits`, `hit_rate_pct`.
compute_topk_hit_rates <- function(
  best_ranks,
  ks = c(1L, 3L, 5L, 10L, 25L, 100L),
  subset_mask = NULL
) {
  ranks_sub <- if (is.null(subset_mask)) {
    best_ranks
  } else {
    best_ranks[subset_mask]
  }
  n_q <- length(ranks_sub)
  hits <- vapply(
    ks,
    function(k) {
      if (n_q == 0L) 0L else sum(ranks_sub <= k)
    },
    integer(1L)
  )
  pcts <- if (n_q == 0L) rep(0, length(ks)) else (100 * hits) / n_q
  data.frame(
    k = as.integer(ks),
    n_queries = rep.int(as.integer(n_q), length(ks)),
    n_hits = hits,
    hit_rate_pct = pcts,
    stringsAsFactors = FALSE
  )
}

#' Compute dense/min score ranks per feature before cross-RT disambiguation
#'
#' @param cand_df Data frame with `feature_id`,
#'   `candidate_structure_inchikey_connectivity_layer`, and
#'   `score_weighted_chemo`.
#' @return Data frame with deduplicated `(feature_id,
#'   candidate_structure_inchikey_connectivity_layer)` and `rank_pre_cross_rt`.
.compute_pre_cross_rt_ranks <- function(cand_df) {
  if (nrow(cand_df) == 0L) {
    return(data.frame(
      feature_id = character(0L),
      candidate_structure_inchikey_connectivity_layer = character(0L),
      rank_pre_cross_rt = integer(0L),
      stringsAsFactors = FALSE
    ))
  }
  dt <- data.table::data.table(
    feature_id = as.character(cand_df$feature_id),
    ik2d = as.character(
      cand_df$candidate_structure_inchikey_connectivity_layer
    ),
    score = suppressWarnings(as.numeric(cand_df$score_weighted_chemo))
  )
  dt <- dt[!is.na(ik2d) & nzchar(ik2d)]
  if (nrow(dt) == 0L) {
    return(data.frame(
      feature_id = character(0L),
      candidate_structure_inchikey_connectivity_layer = character(0L),
      rank_pre_cross_rt = integer(0L),
      stringsAsFactors = FALSE
    ))
  }
  dt[is.na(score) | !is.finite(score), score := -Inf]
  dt <- dt[, .(score = max(score)), by = .(feature_id, ik2d)]
  dt[,
    rank_pre_cross_rt := data.table::frank(-score, ties.method = "min"),
    by = feature_id
  ]
  dt[score == -Inf, rank_pre_cross_rt := NA_integer_]
  data.frame(
    feature_id = dt$feature_id,
    candidate_structure_inchikey_connectivity_layer = dt$ik2d,
    rank_pre_cross_rt = as.integer(dt$rank_pre_cross_rt),
    stringsAsFactors = FALSE
  )
}

#' Audit cross-RT duplicate disambiguation impact on benchmark queries
#'
#' @param cand_df Weighted benchmark output data frame.
#' @param meta_df Benchmark query metadata data frame.
#' @param subset_mask Optional logical vector marking in-library queries.
#' @return Data frame summarizing pre- vs post-cross-RT top-1 and top-5 hits
#'   and per-feature rank-1 flips.
audit_cross_rt_impact <- function(cand_df, meta_df, subset_mask = NULL) {
  pre_df <- .compute_pre_cross_rt_ranks(cand_df)
  pre_ranks <- compute_best_correct_ranks(
    pre_df,
    meta_df,
    rank_col = "rank_pre_cross_rt"
  )
  post_ranks <- compute_best_correct_ranks(
    cand_df,
    meta_df,
    rank_col = "rank_final"
  )

  flagged_fids <- character(0L)
  if ("annotation_note" %in% names(cand_df)) {
    notes <- as.character(cand_df$annotation_note)
    is_flag <- !is.na(notes) &
      grepl("cross-RT duplicate InChIKey", notes, fixed = TRUE)
    flagged_fids <- unique(as.character(cand_df$feature_id[is_flag]))
  }

  subsets <- list(all = rep(TRUE, nrow(meta_df)))
  if (!is.null(subset_mask)) {
    subsets$in_library <- as.logical(subset_mask)
  }

  rows <- lapply(names(subsets), function(sub_name) {
    mask <- subsets[[sub_name]]
    n_q <- sum(mask)
    pre_s <- pre_ranks[mask]
    post_s <- post_ranks[mask]
    q_fids <- as.character(meta_df$feature_id[mask])

    pre_top1 <- sum(pre_s <= 1)
    post_top1 <- sum(post_s <= 1)
    pre_top5 <- sum(pre_s <= 5)
    post_top5 <- sum(post_s <= 5)
    lost_top1 <- sum(pre_s <= 1 & post_s > 1)
    gained_top1 <- sum(pre_s > 1 & post_s <= 1)

    data.frame(
      subset = sub_name,
      n_queries = as.integer(n_q),
      n_features_cross_rt_flagged = as.integer(sum(q_fids %in% flagged_fids)),
      pre_top1_hits = as.integer(pre_top1),
      post_top1_hits = as.integer(post_top1),
      pre_top1_pct = if (n_q == 0L) 0 else 100 * pre_top1 / n_q,
      post_top1_pct = if (n_q == 0L) 0 else 100 * post_top1 / n_q,
      delta_top1_pct = if (n_q == 0L) 0 else 100 * (post_top1 - pre_top1) / n_q,
      top1_gained = as.integer(gained_top1),
      top1_lost = as.integer(lost_top1),
      pre_top5_hits = as.integer(pre_top5),
      post_top5_hits = as.integer(post_top5),
      pre_top5_pct = if (n_q == 0L) 0 else 100 * pre_top5 / n_q,
      post_top5_pct = if (n_q == 0L) 0 else 100 * post_top5 / n_q,
      stringsAsFactors = FALSE
    )
  })
  data.table::rbindlist(rows, use.names = TRUE)
}

#' Summarize score and rank distributions for correct vs incorrect candidates
#'
#' @param ms2_bio_df Data frame from `benchmark_lotus_ms2_bio_<pol>.tsv.gz`.
#' @param meta_df Benchmark query metadata data frame.
#' @return Data frame with summary statistics by `method` and `annotation`.
summarize_score_rank_distributions <- function(ms2_bio_df, meta_df) {
  q_fid <- as.character(meta_df$feature_id)
  q_ik <- as.character(meta_df$inchikey_connectivity_layer)
  c_fid <- as.character(ms2_bio_df$feature_id)
  c_ik <- as.character(
    ms2_bio_df$candidate_structure_inchikey_connectivity_layer
  )
  m_q <- match(c_fid, q_fid)
  is_correct <- !is.na(m_q) &
    !is.na(c_ik) &
    nzchar(c_ik) &
    c_ik == q_ik[m_q]
  ann_label <- ifelse(is_correct, "Correct", "Incorrect")

  specs <- list(
    list(method = "Original", metric = "Score", col = "score_initial"),
    list(
      method = "Taxo informed",
      metric = "Score",
      col = "score_weighted_chemo"
    ),
    list(method = "Original", metric = "Rank", col = "rank_initial"),
    list(method = "Taxo informed", metric = "Rank", col = "rank_final")
  )

  rows <- lapply(specs, function(s) {
    vals <- suppressWarnings(as.numeric(ms2_bio_df[[s$col]]))
    ok <- !is.na(vals) & is.finite(vals)
    sub_rows <- lapply(c("Correct", "Incorrect"), function(lbl) {
      v <- vals[ok & ann_label == lbl]
      if (length(v) == 0L) {
        return(data.frame(
          method = s$method,
          metric = s$metric,
          annotation = lbl,
          n = 0L,
          mean = NA_real_,
          median = NA_real_,
          q25 = NA_real_,
          q75 = NA_real_,
          stringsAsFactors = FALSE
        ))
      }
      qs <- stats::quantile(v, probs = c(0.25, 0.5, 0.75), names = FALSE)
      data.frame(
        method = s$method,
        metric = s$metric,
        annotation = lbl,
        n = length(v),
        mean = mean(v),
        median = qs[[2L]],
        q25 = qs[[1L]],
        q75 = qs[[3L]],
        stringsAsFactors = FALSE
      )
    })
    data.table::rbindlist(sub_rows, use.names = TRUE)
  })
  data.table::rbindlist(rows, use.names = TRUE)
}

#' Extract benchmark target timings from targets store metadata
#'
#' @param store_path Path to `_targets` store directory.
#' @return Data frame with `name`, `seconds`, `bytes`, `error`.
extract_benchmark_timings <- function(store_path) {
  if (!dir.exists(store_path)) {
    return(data.frame(
      name = character(0L),
      seconds = numeric(0L),
      bytes = numeric(0L),
      error = character(0L),
      stringsAsFactors = FALSE
    ))
  }
  meta <- targets::tar_meta(store = store_path)
  keep <- grepl("^benchmark_", meta$name)
  out <- as.data.frame(meta[keep, c("name", "seconds", "bytes", "error")])
  out[order(out$name), , drop = FALSE]
}

.plot_benchmark_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      text = ggplot2::element_text(
        color = "#4d4d4d",
        face = "bold"
      ),
      axis.text = ggplot2::element_text(
        color = "#4d4d4d",
        face = "bold",
        size = 9
      ),
      axis.title = ggplot2::element_text(
        color = "#4d4d4d",
        face = "bold",
        size = 11
      ),
      strip.text = ggplot2::element_text(
        color = "#4d4d4d",
        face = "bold",
        size = 9
      ),
      legend.title = ggplot2::element_text(
        color = "#4d4d4d",
        face = "bold",
        size = 10
      ),
      legend.text = ggplot2::element_text(
        color = "#4d4d4d",
        face = "bold",
        size = 9
      ),
      panel.grid.minor = ggplot2::element_blank()
    )
}

#' Build top-k hit-rate curve ggplot object
#'
#' @param curve_df Data frame with `k`, `hit_rate_pct`, `method`.
#' @param max_k Maximum rank on x-axis (`100L` or `25L`).
#' @param in_lib_ceiling_pct Optional numeric in-library ceiling percentage.
#' @return ggplot object.
build_hit_rate_curve_plot <- function(
  curve_df,
  max_k = 100L,
  in_lib_ceiling_pct = NULL
) {
  method_levels <- c(
    "MS2 only",
    "MS2 taxo informed",
    "MS2 taxo informed + MS1 completion"
  )
  method_colors <- c(
    "MS2 only" = "#a6cee3",
    "MS2 taxo informed" = "#1f78b4",
    "MS2 taxo informed + MS1 completion" = "#b2df8a"
  )

  df_sub <- curve_df[curve_df$k <= max_k, , drop = FALSE]
  df_sub$method <- factor(df_sub$method, levels = method_levels)

  y_upper <- if (max_k >= 100L) {
    100
  } else {
    top_val <- max(df_sub$hit_rate_pct, na.rm = TRUE)
    max(50, min(100, ceiling((top_val + 4) / 10) * 10))
  }
  x_breaks <- if (max_k >= 100L) {
    c(0L, 25L, 50L, 75L, 100L)
  } else {
    c(0L, 5L, 10L, 15L, 20L, 25L)
  }

  p <- ggplot2::ggplot(
    df_sub,
    ggplot2::aes(x = .data$k, y = .data$hit_rate_pct, color = .data$method)
  ) +
    ggplot2::geom_line(linewidth = 1.1)

  if (
    !is.null(in_lib_ceiling_pct) &&
      is.finite(in_lib_ceiling_pct) &&
      in_lib_ceiling_pct <= y_upper
  ) {
    p <- p +
      ggplot2::geom_hline(
        yintercept = in_lib_ceiling_pct,
        linetype = "dashed",
        color = "#4d4d4d",
        linewidth = 0.45
      ) +
      ggplot2::annotate(
        "text",
        x = max_k * 0.99,
        y = min(y_upper - 1.5, in_lib_ceiling_pct + 2.2),
        label = sprintf("In-library ceiling (%.1f%%)", in_lib_ceiling_pct),
        hjust = 1,
        vjust = 0,
        size = 3.0,
        fontface = "bold",
        color = "#4d4d4d"
      )
  }

  p +
    ggplot2::scale_color_manual(
      name = "Method",
      values = method_colors
    ) +
    ggplot2::scale_x_continuous(
      breaks = x_breaks,
      limits = c(0, max_k)
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, y_upper),
      expand = ggplot2::expansion(mult = c(0.02, 0.02))
    ) +
    ggplot2::labs(
      x = "Rank",
      y = "Correct candidates [%]"
    ) +
    .plot_benchmark_theme() +
    ggplot2::theme(legend.position = "bottom")
}

#' Build two-panel score and rank comparison density plot
#'
#' @param ms2_bio_df Data frame from `benchmark_lotus_ms2_bio_<pol>.tsv.gz`.
#' @param meta_df Benchmark query metadata data frame.
#' @return patchwork object combining Panel A (Score) and Panel B (Rank).
build_comparison_density_plot <- function(ms2_bio_df, meta_df) {
  q_fid <- as.character(meta_df$feature_id)
  q_ik <- as.character(meta_df$inchikey_connectivity_layer)
  c_fid <- as.character(ms2_bio_df$feature_id)
  c_ik <- as.character(
    ms2_bio_df$candidate_structure_inchikey_connectivity_layer
  )
  m_q <- match(c_fid, q_fid)
  is_correct <- !is.na(m_q) &
    !is.na(c_ik) &
    nzchar(c_ik) &
    c_ik == q_ik[m_q]
  ann_label <- factor(
    ifelse(is_correct, "Correct", "Incorrect"),
    levels = c("Correct", "Incorrect")
  )

  score_orig <- suppressWarnings(as.numeric(ms2_bio_df$score_initial))
  score_taxo <- suppressWarnings(as.numeric(ms2_bio_df$score_weighted_chemo))
  rank_orig <- suppressWarnings(as.numeric(ms2_bio_df$rank_initial))
  rank_taxo <- suppressWarnings(as.numeric(ms2_bio_df$rank_final))

  df_score <- rbind(
    data.frame(
      panel = "Original",
      value = score_orig,
      Annotation = ann_label,
      stringsAsFactors = FALSE
    ),
    data.frame(
      panel = "Taxo informed",
      value = score_taxo,
      Annotation = ann_label,
      stringsAsFactors = FALSE
    )
  )
  df_score <- df_score[
    !is.na(df_score$value) &
      is.finite(df_score$value) &
      df_score$value >= 0 &
      df_score$value <= 1,
    ,
    drop = FALSE
  ]
  df_score$panel <- factor(
    df_score$panel,
    levels = c("Original", "Taxo informed")
  )

  df_rank <- rbind(
    data.frame(
      panel = "Original",
      value = rank_orig,
      Annotation = ann_label,
      stringsAsFactors = FALSE
    ),
    data.frame(
      panel = "Taxo informed",
      value = rank_taxo,
      Annotation = ann_label,
      stringsAsFactors = FALSE
    )
  )
  df_rank <- df_rank[
    !is.na(df_rank$value) &
      is.finite(df_rank$value) &
      df_rank$value >= 0 &
      df_rank$value <= 50,
    ,
    drop = FALSE
  ]
  df_rank$panel <- factor(
    df_rank$panel,
    levels = c("Original", "Taxo informed")
  )

  fill_colors <- c("Correct" = "#a6cee3", "Incorrect" = "#e31a1c")

  p_score <- ggplot2::ggplot(
    df_score,
    ggplot2::aes(x = .data$value, fill = .data$Annotation)
  ) +
    ggplot2::geom_density(
      alpha = 0.7,
      color = "#4d4d4d",
      linewidth = 0.35,
      n = 192L
    ) +
    ggplot2::facet_wrap(~panel, ncol = 2L) +
    ggplot2::scale_fill_manual(values = fill_colors) +
    ggplot2::scale_x_continuous(
      limits = c(0, 1),
      breaks = c(0, 0.25, 0.5, 0.75, 1)
    ) +
    ggplot2::labs(x = "Score", y = "Density") +
    .plot_benchmark_theme() +
    ggplot2::theme(
      legend.position = "bottom",
      plot.tag = ggplot2::element_text(
        color = "#4d4d4d",
        face = "bold",
        size = 14
      )
    )

  p_rank <- ggplot2::ggplot(
    df_rank,
    ggplot2::aes(x = .data$value, fill = .data$Annotation)
  ) +
    ggplot2::geom_density(
      alpha = 0.7,
      color = "#4d4d4d",
      linewidth = 0.35,
      bw = 1,
      n = 192L
    ) +
    ggplot2::facet_wrap(~panel, ncol = 2L) +
    ggplot2::scale_fill_manual(values = fill_colors) +
    ggplot2::scale_x_continuous(
      limits = c(0, 50),
      breaks = c(0L, 10L, 20L, 30L, 40L, 50L)
    ) +
    ggplot2::labs(x = "Rank", y = "Density") +
    .plot_benchmark_theme() +
    ggplot2::theme(
      legend.position = "bottom",
      plot.tag = ggplot2::element_text(
        color = "#4d4d4d",
        face = "bold",
        size = 14
      )
    )

  patchwork::wrap_plots(p_score, p_rank, ncol = 1L) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(
      tag_levels = "A",
      theme = ggplot2::theme(legend.position = "bottom")
    )
}

.save_svg_plot <- function(plot_obj, path, width = 10.875, height = 6.125) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  svglite::svglite(filename = path, width = width, height = height)
  on.exit(grDevices::dev.off(), add = TRUE)
  print(plot_obj)
  invisible(path)
}

#' Run full benchmark evaluation and regenerate SVG figures
#'
#' @param cache_dir TIMA cache root containing `data/interim/...` and `_targets`.
#' @param fig_dir Output directory for the 6 benchmark SVGs.
#' @return Invisible list of generated output paths and summary tables.
run_benchmark_evaluation <- function(
  cache_dir = path.expand("~/.tima"),
  fig_dir = file.path("vignettes", "articles")
) {
  bench_dir <- file.path(cache_dir, "data", "interim", "benchmark")
  dir.create(bench_dir, recursive = TRUE, showWarnings = FALSE)

  lib_specs <- list(
    pos = c(
      isdb_norman = file.path(
        cache_dir,
        "data/interim/libraries/spectra/is/isdbnormansusdat_14854025_pos.rds"
      ),
      isdb_wikidata = file.path(
        cache_dir,
        "data/interim/libraries/spectra/is/wikidata_5607185_pos.rds"
      ),
      enveda180 = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/enveda180_pos.rds"
      ),
      internal = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/internal_pos.rds"
      ),
      massbank = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/massbank_202510_pos.rds"
      ),
      merlin = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/merlin_16984129_pos.rds"
      ),
      multims2 = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/multims2_17417089_pos.rds"
      )
    ),
    neg = c(
      isdb_norman = file.path(
        cache_dir,
        "data/interim/libraries/spectra/is/isdbnormansusdat_14854025_neg.rds"
      ),
      isdb_wikidata = file.path(
        cache_dir,
        "data/interim/libraries/spectra/is/wikidata_5607185_neg.rds"
      ),
      enveda180 = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/enveda180_neg.rds"
      ),
      internal = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/internal_neg.rds"
      ),
      massbank = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/massbank_202510_neg.rds"
      ),
      merlin = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/merlin_16984129_neg.rds"
      ),
      multims2 = file.path(
        cache_dir,
        "data/interim/libraries/spectra/exp/multims2_17417089_neg.rds"
      )
    )
  )

  cov_rows <- list()
  summaries <- list()
  cross_rt_audits <- list()
  distributions <- list()
  svg_paths <- character(0L)

  req_cols <- c(
    "feature_id",
    "candidate_structure_inchikey_connectivity_layer",
    "rank_initial",
    "rank_final",
    "score_initial",
    "score_weighted_chemo",
    "annotation_note"
  )

  for (pol in c("pos", "neg")) {
    meta_path <- file.path(bench_dir, sprintf("benchmark_meta_%s.tsv", pol))
    meta_df <- data.table::fread(
      meta_path,
      sep = "\t",
      na.strings = c("", "NA"),
      data.table = FALSE
    )
    meta_df$feature_id <- as.character(meta_df$feature_id)
    meta_df$inchikey_connectivity_layer <- substr(
      trimws(as.character(meta_df$inchikey_connectivity_layer)),
      1L,
      14L
    )

    lib_info <- extract_library_ik_set(lib_specs[[pol]])
    in_lib_mask <- meta_df$inchikey_connectivity_layer %in% lib_info$union

    u_all <- length(unique(meta_df$inchikey_connectivity_layer))
    u_in_lib <- length(unique(meta_df$inchikey_connectivity_layer[in_lib_mask]))
    per_lib <- lib_info$per_library
    per_lib$polarity <- pol
    per_lib$query_spectra_overlap <- vapply(
      names(lib_specs[[pol]]),
      function(nm) {
        sum(meta_df$inchikey_connectivity_layer %in% lib_info$by_library[[nm]])
      },
      integer(1L)
    )
    cov_rows[[length(cov_rows) + 1L]] <- per_lib
    cov_rows[[length(cov_rows) + 1L]] <- data.frame(
      library = "ALL_NON_GNPS_UNION",
      n_spectra = sum(per_lib$n_spectra),
      n_unique_ik2d = length(lib_info$union),
      polarity = pol,
      query_spectra_overlap = sum(in_lib_mask),
      stringsAsFactors = FALSE
    )
    cov_rows[[length(cov_rows) + 1L]] <- data.frame(
      library = "QUERY_TOTAL",
      n_spectra = nrow(meta_df),
      n_unique_ik2d = u_all,
      polarity = pol,
      query_spectra_overlap = nrow(meta_df),
      stringsAsFactors = FALSE
    )
    cov_rows[[length(cov_rows) + 1L]] <- data.frame(
      library = "QUERY_IN_LIBRARY_2D",
      n_spectra = sum(in_lib_mask),
      n_unique_ik2d = u_in_lib,
      polarity = pol,
      query_spectra_overlap = sum(in_lib_mask),
      stringsAsFactors = FALSE
    )

    read_regime <- function(regime) {
      f_path <- file.path(
        bench_dir,
        sprintf("benchmark_lotus_%s_%s.tsv.gz", regime, pol)
      )
      hdr <- names(data.table::fread(
        f_path,
        sep = "\t",
        nrows = 0L,
        data.table = FALSE
      ))
      sel <- intersect(req_cols, hdr)
      data.table::fread(
        f_path,
        sep = "\t",
        select = sel,
        na.strings = c("", "NA"),
        data.table = FALSE
      )
    }

    ms2_bio <- read_regime("ms2_bio")
    ms1_ms2_bio <- read_regime("ms1_ms2_bio")
    ms2_bio_chemo <- read_regime("ms2_bio_chemo")
    ms1_ms2_bio_chemo <- read_regime("ms1_ms2_bio_chemo")

    regime_ranks <- list(
      "MS2 only" = compute_best_correct_ranks(ms2_bio, meta_df, "rank_initial"),
      "MS2 taxo informed" = compute_best_correct_ranks(
        ms2_bio,
        meta_df,
        "rank_final"
      ),
      "MS2 taxo informed + MS1 completion" = compute_best_correct_ranks(
        ms1_ms2_bio,
        meta_df,
        "rank_final"
      ),
      "MS2 taxo + chemo" = compute_best_correct_ranks(
        ms2_bio_chemo,
        meta_df,
        "rank_final"
      ),
      "MS1 + MS2 taxo + chemo" = compute_best_correct_ranks(
        ms1_ms2_bio_chemo,
        meta_df,
        "rank_final"
      )
    )

    ks_summary <- c(1L, 3L, 5L, 10L, 25L, 100L)
    sum_rows <- list()
    for (r_name in names(regime_ranks)) {
      r_vec <- regime_ranks[[r_name]]
      for (sub_name in c("all", "in_library")) {
        mask <- if (sub_name == "all") {
          rep(TRUE, nrow(meta_df))
        } else {
          in_lib_mask
        }
        u_sub <- if (sub_name == "all") u_all else u_in_lib
        tk <- compute_topk_hit_rates(r_vec, ks = ks_summary, subset_mask = mask)
        wide_row <- data.frame(
          polarity = pol,
          regime = r_name,
          subset = sub_name,
          n_spectra = tk$n_queries[[1L]],
          n_unique_ik2d = as.integer(u_sub),
          stringsAsFactors = FALSE
        )
        for (idx in seq_len(nrow(tk))) {
          k_val <- tk$k[[idx]]
          wide_row[[sprintf("top_%d_hits", k_val)]] <- tk$n_hits[[idx]]
          wide_row[[sprintf("top_%d_pct", k_val)]] <- tk$hit_rate_pct[[idx]]
        }
        sum_rows[[length(sum_rows) + 1L]] <- wide_row
      }
    }
    summary_df <- data.table::rbindlist(sum_rows, use.names = TRUE)
    summaries[[pol]] <- summary_df
    data.table::fwrite(
      summary_df,
      file.path(bench_dir, sprintf("benchmark_summary_%s.tsv", pol)),
      sep = "\t"
    )

    # Cross-RT disambiguation audit across weighted regimes
    audit_list <- list(
      ms2_bio = audit_cross_rt_impact(ms2_bio, meta_df, in_lib_mask),
      ms1_ms2_bio = audit_cross_rt_impact(ms1_ms2_bio, meta_df, in_lib_mask),
      ms2_bio_chemo = audit_cross_rt_impact(
        ms2_bio_chemo,
        meta_df,
        in_lib_mask
      ),
      ms1_ms2_bio_chemo = audit_cross_rt_impact(
        ms1_ms2_bio_chemo,
        meta_df,
        in_lib_mask
      )
    )
    audit_df <- data.table::rbindlist(
      Map(
        function(df, nm) {
          df$polarity <- pol
          df$regime <- nm
          df
        },
        audit_list,
        names(audit_list)
      ),
      use.names = TRUE
    )
    cross_rt_audits[[pol]] <- audit_df
    data.table::fwrite(
      audit_df,
      file.path(bench_dir, sprintf("benchmark_cross_rt_audit_%s.tsv", pol)),
      sep = "\t"
    )

    dist_df <- summarize_score_rank_distributions(ms2_bio, meta_df)
    dist_df$polarity <- pol
    distributions[[pol]] <- dist_df
    data.table::fwrite(
      dist_df,
      file.path(bench_dir, sprintf("benchmark_distributions_%s.tsv", pol)),
      sep = "\t"
    )

    # Build curve data (ranks 1..100, all queries) for the 3 primary curves
    curve_methods <- c(
      "MS2 only",
      "MS2 taxo informed",
      "MS2 taxo informed + MS1 completion"
    )
    ks_curve <- seq_len(100L)
    curve_df <- data.table::rbindlist(
      lapply(curve_methods, function(m_name) {
        tk <- compute_topk_hit_rates(regime_ranks[[m_name]], ks = ks_curve)
        tk$method <- m_name
        tk
      }),
      use.names = TRUE
    )
    in_lib_ceiling_pct <- 100 * sum(in_lib_mask) / nrow(meta_df)

    p_full <- build_hit_rate_curve_plot(
      curve_df = curve_df,
      max_k = 100L,
      in_lib_ceiling_pct = in_lib_ceiling_pct
    )
    p_zoom <- build_hit_rate_curve_plot(
      curve_df = curve_df,
      max_k = 25L,
      in_lib_ceiling_pct = NULL
    )
    p_comp <- build_comparison_density_plot(ms2_bio, meta_df)

    full_svg <- file.path(fig_dir, sprintf("benchmark_full_%s.svg", pol))
    zoom_svg <- file.path(fig_dir, sprintf("benchmark_zoomed_%s.svg", pol))
    comp_svg <- file.path(fig_dir, sprintf("benchmark_comparison_%s.svg", pol))

    .save_svg_plot(p_full, full_svg)
    .save_svg_plot(p_zoom, zoom_svg)
    .save_svg_plot(p_comp, comp_svg)
    svg_paths <- c(svg_paths, full_svg, zoom_svg, comp_svg)
  }

  cov_df <- data.table::rbindlist(cov_rows, use.names = TRUE, fill = TRUE)
  data.table::fwrite(
    cov_df,
    file.path(bench_dir, "benchmark_library_coverage.tsv"),
    sep = "\t"
  )

  timings_df <- extract_benchmark_timings(file.path(cache_dir, "_targets"))
  data.table::fwrite(
    timings_df,
    file.path(bench_dir, "benchmark_timings.tsv"),
    sep = "\t"
  )

  invisible(list(
    coverage = cov_df,
    summaries = summaries,
    cross_rt_audits = cross_rt_audits,
    distributions = distributions,
    timings = timings_df,
    svgs = svg_paths
  ))
}

if (sys.nframe() == 0L) {
  run_benchmark_evaluation()
}
