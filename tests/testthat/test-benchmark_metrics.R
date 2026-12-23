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
  expect_identical(all_row$top1_gained, 0L)
  expect_identical(all_row$top1_lost, 1L)
  expect_equal(all_row$delta_top1_pct, -50)
})
