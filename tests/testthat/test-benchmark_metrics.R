# Test Suite: benchmark_metrics ----

library(testthat)

.benchmark_script_path <- function() {
  testthat::test_path("..", "..", "benchmarks", "evaluate_benchmark.R")
}

test_that("compute_best_correct_ranks handles hits, ties, NAs, and misses", {
  script_path <- .benchmark_script_path()
  skip_if_not(file.exists(script_path))

  env <- new.env(parent = globalenv())
  sys.source(script_path, envir = env)

  meta_df <- data.frame(
    feature_id = c("f1", "f2", "f3", "f4"),
    inchikey_connectivity_layer = c(
      "AAAAAAAAAAAAAA",
      "BBBBBBBBBBBBBB",
      "CCCCCCCCCCCCCC",
      "DDDDDDDDDDDDDD"
    ),
    stringsAsFactors = FALSE
  )
  cand_df <- data.frame(
    feature_id = c("f1", "f1", "f2", "f2", "f3"),
    candidate_structure_inchikey_connectivity_layer = c(
      "XXXXXXXXXXXXXX",
      "AAAAAAAAAAAAAA",
      "BBBBBBBBBBBBBB",
      "BBBBBBBBBBBBBB",
      "CCCCCCCCCCCCCC"
    ),
    rank_final = c(1L, 3L, 5L, 2L, NA_integer_),
    stringsAsFactors = FALSE
  )

  ranks <- env$compute_best_correct_ranks(cand_df, meta_df, "rank_final")
  expect_identical(ranks, c(3, 2, Inf, Inf))
})

test_that("compute_best_correct_ranks places a tied hit last among its ties", {
  script_path <- .benchmark_script_path()
  skip_if_not(file.exists(script_path))

  env <- new.env(parent = globalenv())
  sys.source(script_path, envir = env)

  meta_df <- data.frame(
    feature_id = c("f1", "f2"),
    inchikey_connectivity_layer = c("AAAAAAAAAAAAAA", "BBBBBBBBBBBBBB"),
    stringsAsFactors = FALSE
  )
  cand_df <- data.frame(
    feature_id = c("f1", "f1", "f1", "f1", "f2", "f2", "f2"),
    candidate_structure_inchikey_connectivity_layer = c(
      "AAAAAAAAAAAAAA",
      "XXXXXXXXXXXXXX",
      "YYYYYYYYYYYYYY",
      "YYYYYYYYYYYYYY",
      "XXXXXXXXXXXXXX",
      "BBBBBBBBBBBBBB",
      "YYYYYYYYYYYYYY"
    ),
    rank_final = c(1L, 1L, 1L, 1L, 1L, 2L, 2L),
    stringsAsFactors = FALSE
  )

  ranks <- env$compute_best_correct_ranks(cand_df, meta_df, "rank_final")
  expect_identical(ranks, c(3, 3))
})

test_that("compute_topk_hit_rates is monotonic and supports subset masks", {
  script_path <- .benchmark_script_path()
  skip_if_not(file.exists(script_path))

  env <- new.env(parent = globalenv())
  sys.source(script_path, envir = env)

  best_ranks <- c(1, 3, 12, Inf)
  all_res <- env$compute_topk_hit_rates(
    best_ranks,
    ks = c(1L, 3L, 5L, 10L, 25L, 100L)
  )
  expect_identical(all_res$n_queries, rep(4L, 6L))
  expect_identical(all_res$n_hits, c(1L, 2L, 2L, 2L, 3L, 3L))
  expect_equal(all_res$hit_rate_pct, c(25, 50, 50, 50, 75, 75))
  expect_true(all(diff(all_res$hit_rate_pct) >= 0))

  sub_res <- env$compute_topk_hit_rates(
    best_ranks,
    ks = c(1L, 5L, 25L),
    subset_mask = c(TRUE, TRUE, TRUE, FALSE)
  )
  expect_identical(sub_res$n_queries, rep(3L, 3L))
  expect_identical(sub_res$n_hits, c(1L, 2L, 3L))
  expect_equal(sub_res$hit_rate_pct, c(100 / 3, 200 / 3, 100))
})

test_that("audit_cross_rt_impact quantifies pre vs post rank-1 flips", {
  script_path <- .benchmark_script_path()
  skip_if_not(file.exists(script_path))

  env <- new.env(parent = globalenv())
  sys.source(script_path, envir = env)

  meta_df <- data.frame(
    feature_id = c("1", "2"),
    inchikey_connectivity_layer = c("IKAAAAAAAAAAAA", "IKAAAAAAAAAAAA"),
    stringsAsFactors = FALSE
  )
  # Pre-cross-RT: feature 1 has IK_A at score 0.90 (rank 1) and IK_B at 0.89.
  # Post-cross-RT: feature 1 is displaced to IK_B (rank_final = 1) and flagged.
  cand_df <- data.frame(
    feature_id = c("1", "1", "2", "2"),
    candidate_structure_inchikey_connectivity_layer = c(
      "IKAAAAAAAAAAAA",
      "IKBBBBBBBBBBBB",
      "IKAAAAAAAAAAAA",
      "IKBBBBBBBBBBBB"
    ),
    score_weighted_chemo = c(0.90, 0.89, 0.88, 0.20),
    rank_final = c(2L, 1L, 1L, 2L),
    annotation_note = c(
      NA_character_,
      "Promoted to rank 1: cross-RT duplicate InChIKey IKAAAAAAAAAAAA assigned to feature 2",
      NA_character_,
      NA_character_
    ),
    stringsAsFactors = FALSE
  )

  audit <- env$audit_cross_rt_impact(
    cand_df,
    meta_df,
    subset_mask = c(TRUE, TRUE)
  )
  all_row <- audit[audit$subset == "all", ]
  expect_identical(all_row$n_features_cross_rt_flagged, 1L)
  expect_identical(all_row$pre_top1_hits, 2L)
  expect_identical(all_row$post_top1_hits, 1L)
  expect_equal(all_row$pre_top1_pct, 100)
  expect_equal(all_row$post_top1_pct, 50)
  expect_identical(all_row$top1_gained, 0L)
  expect_identical(all_row$top1_lost, 1L)
  expect_equal(all_row$delta_top1_pct, -50)
})

test_that("summarize_score_rank_distributions splits scores and ranks by correctness", {
  script_path <- .benchmark_script_path()
  skip_if_not(file.exists(script_path))

  env <- new.env(parent = globalenv())
  sys.source(script_path, envir = env)

  meta_df <- data.frame(
    feature_id = c("f1", "f2"),
    inchikey_connectivity_layer = c("A", "B"),
    stringsAsFactors = FALSE
  )
  cand_df <- data.frame(
    feature_id = c("f1", "f1", "f2", "f2"),
    candidate_structure_inchikey_connectivity_layer = c("A", "X", "B", "Y"),
    score_initial = c(0.8, 0.6, 0.4, 0.2),
    score_weighted_chemo = c(0.9, 0.5, 0.7, NA),
    rank_initial = c(2, 1, 1, 2),
    rank_final = c(1, 2, 1, 2),
    stringsAsFactors = FALSE
  )

  res <- as.data.frame(env$summarize_score_rank_distributions(cand_df, meta_df))

  expect_identical(
    res$method,
    rep(c("Original", "Taxo informed"), each = 2L, times = 2L)
  )
  expect_identical(res$metric, rep(c("Score", "Rank"), each = 4L))
  expect_identical(res$annotation, rep(c("Correct", "Incorrect"), 4L))
  # The missing taxo-informed score of (f2, Y) is dropped.
  expect_identical(res$n, c(2L, 2L, 2L, 1L, 2L, 2L, 2L, 2L))
  expect_equal(res$mean, c(0.6, 0.4, 0.8, 0.5, 1.5, 1.5, 1, 2))
  expect_equal(res$median, c(0.6, 0.4, 0.8, 0.5, 1.5, 1.5, 1, 2))
  # Quartiles of two values a < b are a + (b - a) / 4 and a + 3 * (b - a) / 4.
  expect_equal(res$q25, c(0.5, 0.3, 0.75, 0.5, 1.25, 1.25, 1, 2))
  expect_equal(res$q75, c(0.7, 0.5, 0.85, 0.5, 1.75, 1.75, 1, 2))
})

test_that(".compute_pre_cross_rt_ranks ranks the best score per structure with shared ties", {
  script_path <- .benchmark_script_path()
  skip_if_not(file.exists(script_path))

  env <- new.env(parent = globalenv())
  sys.source(script_path, envir = env)

  cand_df <- data.frame(
    feature_id = c("f1", "f1", "f1", "f1", "f2"),
    candidate_structure_inchikey_connectivity_layer = c(
      "A",
      "A",
      "B",
      "C",
      "D"
    ),
    score_weighted_chemo = c(0.2, 0.9, 0.9, 0.5, NA),
    stringsAsFactors = FALSE
  )

  res <- env$.compute_pre_cross_rt_ranks(cand_df)
  res <- res[
    order(res$feature_id, res$candidate_structure_inchikey_connectivity_layer),
  ]

  expect_identical(
    res$candidate_structure_inchikey_connectivity_layer,
    c("A", "B", "C", "D")
  )
  # A keeps its best score (0.9) and ties with B at rank 1; an unscored
  # candidate has no rank.
  expect_identical(res$rank_pre_cross_rt, c(1L, 1L, 3L, NA_integer_))
})

test_that("audit_cross_rt_impact counts top-5 hits before and after cross-RT resolution", {
  script_path <- .benchmark_script_path()
  skip_if_not(file.exists(script_path))

  env <- new.env(parent = globalenv())
  sys.source(script_path, envir = env)

  meta_df <- data.frame(
    feature_id = c("1", "2"),
    inchikey_connectivity_layer = c("T1", "T2"),
    stringsAsFactors = FALSE
  )
  # Feature 1: the true structure scores fifth of six, then ends at rank 6.
  # Feature 2: the true structure scores fifth of five and stays at rank 5.
  cand_df <- data.frame(
    feature_id = c(rep("1", 6L), rep("2", 5L)),
    candidate_structure_inchikey_connectivity_layer = c(
      "T1",
      paste0("D", 1:5),
      paste0("E", 1:4),
      "T2"
    ),
    score_weighted_chemo = c(
      0.5,
      0.9,
      0.8,
      0.7,
      0.6,
      0.4,
      0.9,
      0.8,
      0.7,
      0.6,
      0.5
    ),
    rank_final = c(6L, 1:5, 1:4, 5L),
    stringsAsFactors = FALSE
  )

  audit <- as.data.frame(env$audit_cross_rt_impact(cand_df, meta_df))

  expect_identical(audit$pre_top5_hits, 2L)
  expect_identical(audit$post_top5_hits, 1L)
  expect_equal(audit$pre_top5_pct, 100)
  expect_equal(audit$post_top5_pct, 50)
  expect_identical(audit$pre_top1_hits, 0L)
  expect_identical(audit$post_top1_hits, 0L)
})
