library(testthat)

# ── build_feature_pairs_within_rt ─────────────────────────────────────────────

test_that("build_feature_pairs_within_rt returns empty for no RT overlaps", {
  df_rt_tol <- tidytable::tidytable(
    feature_id = "F1",
    rt = 1.0,
    mz = 100.0,
    adduct = "[M+H]+",
    sample = "S1",
    rt_min = 0.9,
    rt_max = 1.1
  )
  df_fea_min <- tidytable::tidytable(
    feature_id = "F2",
    rt = 5.0, # completely outside RT window
    mz = 200.0,
    adduct = "[M+H]+",
    sample = "S1"
  )

  result <- build_feature_pairs_within_rt(
    df_rt_tol,
    df_fea_min,
    tolerance_ppm = 10
  )
  expect_equal(nrow(result), 0L)
})

test_that("build_feature_pairs_within_rt finds pairs within RT window", {
  df_rt_tol <- tidytable::tidytable(
    feature_id = "F1",
    rt = 1.0,
    mz = 100.0,
    adduct = "[M+H]+",
    sample = "S1",
    rt_min = 0.8,
    rt_max = 1.2
  )
  # F2 is within RT window and has higher mz
  df_fea_min <- tidytable::tidytable(
    feature_id = "F2",
    rt = 1.05,
    mz = 122.0,
    adduct = "[M+Na]+",
    sample = "S1"
  )

  result <- build_feature_pairs_within_rt(
    df_rt_tol,
    df_fea_min,
    tolerance_ppm = 10
  )
  expect_equal(nrow(result), 1L)
  expect_true("delta" %in% names(result))
  expect_true("delta_min" %in% names(result))
  expect_true("delta_max" %in% names(result))
  expect_equal(as.character(result$feature_id_dest[[1]]), "F2")
})

test_that("build_feature_pairs_within_rt excludes same-feature pairs", {
  df <- tidytable::tidytable(
    feature_id = "F1",
    rt = 1.0,
    mz = 100.0,
    adduct = "[M+H]+",
    sample = "S1",
    rt_min = 0.8,
    rt_max = 1.2
  )
  # df_fea_min also contains F1 — should be excluded
  df_fea_min <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    rt = c(1.0, 1.1),
    mz = c(100.0, 150.0),
    adduct = c("[M+H]+", "[M+H]+"),
    sample = c("S1", "S1")
  )

  result <- build_feature_pairs_within_rt(df, df_fea_min, tolerance_ppm = 10)
  # F1 should not appear as feature_id_dest
  if (nrow(result) > 0) {
    expect_false(any(result$feature_id == result$feature_id_dest))
  } else {
    expect_equal(nrow(result), 0L)
  }
})

test_that("build_feature_pairs_within_rt computes correct delta values", {
  df_rt_tol <- tidytable::tidytable(
    feature_id = "F1",
    rt = 1.0,
    mz = 100.0,
    adduct = "[M+H]+",
    sample = "S1",
    rt_min = 0.9,
    rt_max = 1.1
  )
  df_fea_min <- tidytable::tidytable(
    feature_id = "F2",
    rt = 1.0,
    mz = 122.0,
    adduct = "[M+Na]+",
    sample = "S1"
  )
  result <- build_feature_pairs_within_rt(
    df_rt_tol,
    df_fea_min,
    tolerance_ppm = 10
  )
  expect_equal(result$delta[[1]], 22.0, tolerance = 1e-6)
})

# ── join_couples_with_neutral_losses ──────────────────────────────────────────

test_that("join_couples_with_neutral_losses matches neutral loss in delta window", {
  # couples_diff: feature pair with a delta window
  h2o_mass <- 18.010565
  df_couples_diff <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+H]+",
    feature_id_dest = "F2",
    adduct_dest = "[M+H]+",
    delta_min = h2o_mass - 0.01,
    delta_max = h2o_mass + 0.01
  )
  neutral_losses <- tidytable::tidytable(
    loss = "H2O",
    mass = h2o_mass
  )

  result <- join_couples_with_neutral_losses(df_couples_diff, neutral_losses)
  expect_equal(nrow(result), 1L)
  expect_equal(as.character(result$loss[[1]]), "H2O")
})

test_that("join_couples_with_neutral_losses returns empty when no match", {
  df_couples_diff <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+H]+",
    feature_id_dest = "F2",
    adduct_dest = "[M+H]+",
    delta_min = 0.0,
    delta_max = 1.0
  )
  neutral_losses <- tidytable::tidytable(
    loss = "H2O",
    mass = 18.01
  )

  result <- join_couples_with_neutral_losses(df_couples_diff, neutral_losses)
  expect_equal(nrow(result), 0L)
})

test_that("build_feature_pairs_within_rt isolates pairs across multiple samples", {
  df_rt_tol <- tidytable::tidytable(
    feature_id = c("F1", "F3"),
    rt = c(1.0, 1.0),
    mz = c(100.0, 100.0),
    sample = c("S1", "S2"),
    rt_min = c(0.9, 0.9),
    rt_max = c(1.1, 1.1)
  )
  df_fea_min <- tidytable::tidytable(
    feature_id = c("F2", "F4"),
    rt = c(1.0, 1.0),
    mz = c(122.0, 138.0),
    sample = c("S1", "S2")
  )
  out <- build_feature_pairs_within_rt(
    df_rt_tol,
    df_fea_min,
    tolerance_ppm = 10
  )
  expect_equal(out$feature_id, c("F1", "F3"))
  expect_equal(out$feature_id_dest, c("F2", "F4"))
  expect_equal(out$delta, c(22.0, 38.0))
})
