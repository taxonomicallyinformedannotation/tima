# Test Suite: weight_chemo ----

library(testthat)

## Test Helpers ----

# Default parameters for weight_chemo to reduce duplication
default_weight_chemo_params <- function() {
  c(
    list(
      weight_spectral = 0.33,
      weight_biological = 0.33,
      weight_chemical = 0.34
    ),
    default_chemo_scores(
      score_chemical_cla_kingdom = 0.1,
      score_chemical_cla_superclass = 0.2,
      score_chemical_cla_class = 0.3,
      score_chemical_cla_parent = 0.4,
      score_chemical_npc_pathway = 0.5,
      score_chemical_npc_superclass = 0.6,
      score_chemical_npc_class = 0.7
    )
  )
}

call_weight_chemo <- function(annot, ...) {
  args <- c(
    list(annot_table_wei_bio_clean = annot),
    default_weight_chemo_params()
  )
  overrides <- list(...)
  if (length(overrides) > 0L) {
    args[names(overrides)] <- overrides
  }
  do.call(weight_chemo, args)
}

## Input Validation ----

test_that("weight_chemo validates data frame input", {
  empty_table <- tidytable::tidytable(
    feature_id = character(0),
    candidate_structure_inchikey_connectivity_layer = character(0)
  )

  params <- default_weight_chemo_params()
  expect_error(
    do.call(
      weight_chemo,
      c(
        list(annot_table_wei_bio_clean = "not_a_dataframe"),
        params
      )
    ),
    "data frame"
  )
})

test_that("weight_chemo handles empty data frame", {
  empty_annot <- tidytable::tidytable(
    feature_id = character(0),
    candidate_structure_inchikey_connectivity_layer = character(0)
  )

  params <- default_weight_chemo_params()
  result <- do.call(
    weight_chemo,
    c(
      list(annot_table_wei_bio_clean = empty_annot),
      params
    )
  )

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0L)
})

test_that("weight_chemo validates weight ranges and normalizes non-unit sums", {
  annot_table <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    score_biological = 0.6,
    candidate_score_pseudo_initial = 0.3
  )

  params <- default_weight_chemo_params()

  # Negative weight
  params_neg <- params
  params_neg$weight_spectral <- -0.1
  expect_error(
    do.call(
      weight_chemo,
      c(
        list(annot_table_wei_bio_clean = annot_table),
        params_neg
      )
    ),
    "non-negative"
  )

  # Non-finite weight
  params_inf <- params
  params_inf$weight_spectral <- Inf
  expect_error(
    do.call(
      weight_chemo,
      c(
        list(annot_table_wei_bio_clean = annot_table),
        params_inf
      )
    ),
    "finite",
    class = "tima_validation_error"
  )

  # All-zero weights rejected
  params_zero <- params
  params_zero$weight_spectral <- 0
  params_zero$weight_biological <- 0
  params_zero$weight_chemical <- 0
  expect_error(
    do.call(
      weight_chemo,
      c(
        list(annot_table_wei_bio_clean = annot_table),
        params_zero
      )
    ),
    "zero",
    class = "tima_validation_error"
  )

  # Equal unnormalized weights (e.g. 1, 1, 1) match normalized (1/3, 1/3, 1/3)
  res_raw <- call_weight_chemo(
    annot_table,
    weight_spectral = 1,
    weight_biological = 1,
    weight_chemical = 1
  )
  res_norm <- call_weight_chemo(
    annot_table,
    weight_spectral = 1 / 3,
    weight_biological = 1 / 3,
    weight_chemical = 1 / 3
  )
  expect_equal(res_raw$score_weighted_chemo, res_norm$score_weighted_chemo)
})

test_that("weight_chemo validates score ranges", {
  # Create minimal non-empty annotation table
  annot_table <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    score_biological = 0.5,
    candidate_score_pseudo_initial = 0
  )

  # Negative score
  expect_error(
    call_weight_chemo(annot_table, score_chemical_cla_kingdom = -0.1),
    "between 0 and 1"
  )

  # Score > 1
  expect_error(
    call_weight_chemo(annot_table, score_chemical_cla_superclass = 1.5),
    "between 0 and 1"
  )
})

## Functional scoring ----

test_that("weight_chemo preserves per-level chemical scores", {
  annot_table <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_tax_cla_01kin = "Organic compounds",
    candidate_structure_tax_cla_02sup = "Flavonoids",
    candidate_structure_tax_cla_03cla = "Flavonols",
    candidate_structure_tax_cla_04dirpar = "Flavones",
    candidate_structure_tax_npc_01pat = "Terpenoids",
    candidate_structure_tax_npc_02sup = "Monoterpenoids",
    candidate_structure_tax_npc_03cla = "Iridoids",
    feature_pred_tax_cla_01kin_val = "Organic compounds",
    feature_pred_tax_cla_01kin_score = 0.9,
    feature_pred_tax_cla_02sup_val = "Flavonoids",
    feature_pred_tax_cla_02sup_score = 0.9,
    feature_pred_tax_cla_03cla_val = "Flavonols",
    feature_pred_tax_cla_03cla_score = 0.9,
    feature_pred_tax_cla_04dirpar_val = "Flavones",
    feature_pred_tax_cla_04dirpar_score = 0.9,
    feature_pred_tax_npc_01pat_val = NA_character_,
    feature_pred_tax_npc_01pat_score = NA_real_,
    feature_pred_tax_npc_02sup_val = NA_character_,
    feature_pred_tax_npc_02sup_score = NA_real_,
    feature_pred_tax_npc_03cla_val = NA_character_,
    feature_pred_tax_npc_03cla_score = NA_real_,
    candidate_score_pseudo_initial = 0,
    score_biological = 0
  )

  res <- call_weight_chemo(
    annot_table,
    weight_spectral = 0,
    weight_biological = 0,
    weight_chemical = 1
  )

  expect_true("score_chemical_1" %in% names(res))
  expect_true("score_chemical_3" %in% names(res))
  expect_true("score_chemical_5" %in% names(res))
  expect_equal(res$score_chemical, 0.4)
})

test_that("weight_chemo penalizes missing evidence", {
  annot_table <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c(
      "ABCDEFGHIJKLMN",
      "OPQRSTUVWXYZAB"
    ),
    candidate_structure_tax_cla_01kin = c(
      "Organic compounds",
      "Organic compounds"
    ),
    candidate_structure_tax_cla_02sup = c("Flavonoids", "Flavonoids"),
    candidate_structure_tax_cla_03cla = c("Flavonols", "Flavonols"),
    candidate_structure_tax_cla_04dirpar = c("Flavones", "Flavones"),
    candidate_structure_tax_npc_01pat = c("Terpenoids", "Terpenoids"),
    candidate_structure_tax_npc_02sup = c("Monoterpenoids", "Monoterpenoids"),
    candidate_structure_tax_npc_03cla = c("Iridoids", "Iridoids"),
    feature_pred_tax_cla_01kin_val = c("Organic compounds", NA_character_),
    feature_pred_tax_cla_01kin_score = c(0.9, NA_real_),
    feature_pred_tax_cla_02sup_val = c("Flavonoids", NA_character_),
    feature_pred_tax_cla_02sup_score = c(0.9, NA_real_),
    feature_pred_tax_cla_03cla_val = c("Flavonols", NA_character_),
    feature_pred_tax_cla_03cla_score = c(0.9, NA_real_),
    feature_pred_tax_cla_04dirpar_val = c("Flavones", NA_character_),
    feature_pred_tax_cla_04dirpar_score = c(0.9, NA_real_),
    feature_pred_tax_npc_01pat_val = c(NA_character_, NA_character_),
    feature_pred_tax_npc_01pat_score = c(NA_real_, NA_real_),
    feature_pred_tax_npc_02sup_val = c(NA_character_, NA_character_),
    feature_pred_tax_npc_02sup_score = c(NA_real_, NA_real_),
    feature_pred_tax_npc_03cla_val = c(NA_character_, NA_character_),
    feature_pred_tax_npc_03cla_score = c(NA_real_, NA_real_),
    candidate_score_pseudo_initial = c(0.9, NA_real_),
    score_biological = c(0.9, NA_real_)
  )

  res <- call_weight_chemo(annot_table)

  scored <- res[order(res$score_weighted_chemo, decreasing = TRUE), ]
  expect_equal(scored$feature_id[1L], "F1")
  expect_lt(scored$score_weighted_chemo[2L], scored$score_weighted_chemo[1L])
})

test_that("weight_chemo assigns chemical scores from taxonomy matches", {
  # One row where candidate class matches predicted class; others NA
  annot_table <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    # candidate taxonomy
    candidate_structure_tax_cla_01kin = NA_character_,
    candidate_structure_tax_cla_02sup = NA_character_,
    candidate_structure_tax_cla_03cla = "Flavonols",
    candidate_structure_tax_cla_04dirpar = NA_character_,
    candidate_structure_tax_npc_01pat = NA_character_,
    candidate_structure_tax_npc_02sup = NA_character_,
    candidate_structure_tax_npc_03cla = NA_character_,
    # feature predicted taxonomy values
    feature_pred_tax_cla_01kin_val = NA_character_,
    feature_pred_tax_cla_01kin_score = NA_character_,
    feature_pred_tax_cla_02sup_val = NA_character_,
    feature_pred_tax_cla_02sup_score = NA_character_,
    feature_pred_tax_cla_03cla_val = "Flavonols",
    feature_pred_tax_cla_03cla_score = "0.9",
    feature_pred_tax_cla_04dirpar_val = NA_character_,
    feature_pred_tax_cla_04dirpar_score = NA_character_,
    feature_pred_tax_npc_01pat_val = NA_character_,
    feature_pred_tax_npc_01pat_score = NA_character_,
    feature_pred_tax_npc_02sup_val = NA_character_,
    feature_pred_tax_npc_02sup_score = NA_character_,
    feature_pred_tax_npc_03cla_val = NA_character_,
    feature_pred_tax_npc_03cla_score = NA_character_,
    # other required fields
    candidate_score_pseudo_initial = 0,
    score_biological = 0
  )

  res <- call_weight_chemo(
    annot_table,
    weight_spectral = 0,
    weight_biological = 0,
    weight_chemical = 1,
    score_chemical_cla_class = 0.7,
    score_chemical_cla_parent = 0.9,
    score_chemical_npc_pathway = 0.15,
    score_chemical_npc_superclass = 0.25,
    score_chemical_npc_class = 0.35
  )

  expect_s3_class(res, "data.frame")
  # chemical score should come from class level match (0.7)
  expect_true("score_chemical" %in% names(res))
  expect_equal(res$score_chemical, 0.7)
  # weighted chemo equals chemical when other weights are zero
  expect_equal(res$score_weighted_chemo, 0.7)
})

# Combined Scoring ----

test_that("weight_chemo combines ClassyFire and NPClassifier scores", {
  # Create test data with both ClassyFire and NPClassifier predictions
  annot <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F2"),
    candidate_structure_inchikey_connectivity_layer = c(
      "KEY1",
      "KEY2",
      "KEY1",
      "KEY3"
    ),
    score_biological = c(0.5, 0.3, 0.6, 0.4),
    score_weighted_bio = c(0.5, 0.3, 0.6, 0.4),
    # ClassyFire predictions
    feature_pred_tax_cla_01kin_val = c(
      "Organic compounds",
      "Organic compounds",
      "Organic compounds",
      "Organic compounds"
    ),
    feature_pred_tax_cla_02sup_val = c(
      "Alkaloids",
      "Alkaloids",
      "Flavonoids",
      "Flavonoids"
    ),
    feature_pred_tax_cla_03cla_val = c(
      "Indole alkaloids",
      "Indole alkaloids",
      "Flavones",
      "Flavones"
    ),
    feature_pred_tax_cla_04dirpar_val = c(
      "Beta-carbolines",
      "Beta-carbolines",
      "Hydroxyflavones",
      "Hydroxyflavones"
    ),
    # NPClassifier predictions
    feature_pred_tax_npc_01pat_val = c(
      "Terpenoids",
      "Terpenoids",
      "Shikimates",
      "Shikimates"
    ),
    feature_pred_tax_npc_02sup_val = c(
      "Monoterpenoids",
      "Monoterpenoids",
      "Phenylpropanoids",
      "Phenylpropanoids"
    ),
    feature_pred_tax_npc_03cla_val = c(
      "Iridoids",
      "Iridoids",
      "Flavonoids",
      "Flavonoids"
    ),
    # Candidate taxonomy (for scoring)
    candidate_structure_tax_cla_01kin = c(
      "Organic compounds",
      "Inorganic",
      "Organic compounds",
      "Organic compounds"
    ),
    candidate_structure_tax_cla_02sup = c(
      "Alkaloids",
      "Other",
      "Flavonoids",
      "Terpenoids"
    ),
    candidate_structure_tax_cla_03cla = c(
      "Indole alkaloids",
      "Other",
      "Flavones",
      "Other"
    ),
    candidate_structure_tax_cla_04dirpar = c(
      "Beta-carbolines",
      "Other",
      "Hydroxyflavones",
      "Other"
    ),
    candidate_structure_tax_npc_01pat = c(
      "Terpenoids",
      "Other",
      "Shikimates",
      "Polyketides"
    ),
    candidate_structure_tax_npc_02sup = c(
      "Monoterpenoids",
      "Other",
      "Phenylpropanoids",
      "Other"
    ),
    candidate_structure_tax_npc_03cla = c(
      "Iridoids",
      "Other",
      "Flavonoids",
      "Other"
    ),
    feature_pred_tax_cla_01kin_score = NA_real_,
    feature_pred_tax_cla_02sup_score = NA_real_,
    feature_pred_tax_cla_03cla_score = NA_real_,
    feature_pred_tax_cla_04dirpar_score = NA_real_,
    feature_pred_tax_npc_01pat_score = NA_real_,
    feature_pred_tax_npc_02sup_score = NA_real_,
    feature_pred_tax_npc_03cla_score = NA_real_,
    candidate_score_pseudo_initial = NA_real_
  )

  edges <- tidytable::tidytable(
    feature_source = character(0),
    feature_target = character(0)
  )

  res <- call_weight_chemo(
    annot,
    weight_spectral = 0,
    weight_biological = 0,
    weight_chemical = 1,
    score_chemical_npc_pathway = 0.1,
    score_chemical_npc_superclass = 0.2,
    score_chemical_npc_class = 0.3
  )

  # Check that chemical scores were calculated
  expect_true("score_chemical" %in% names(res))
  expect_true(!anyNA(res$score_chemical))

  # First candidate matches perfectly on both ClassyFire and NPClassifier
  # ClassyFire: 0.1 AND 0.2 AND 0.3 AND 0.4
  # NPClassifier: 0.1 AND 0.2 AND 0.3
  # Combined: 0.4
  expect_equal(res$score_chemical[1], 0.4)

  # Second candidate matches nothing (all "Other" or "Inorganic")
  expect_equal(res$score_chemical[2], 0)

  # Third candidate matches perfectly on ClassyFire and NPClassifier
  expect_equal(res$score_chemical[3], 0.4)

  # Fourth candidate: partial matches
  # ClassyFire: 0.1 (kingdom match only)
  # NPClassifier: 0 (no matches)
  # Combined: 0.1
  expect_equal(res$score_chemical[4], 0.1)
})

test_that("weight_chemo matches $-delimited multi-token predictions without substring false positives", {
  annot <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1"),
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2", "IK3"),
    score_biological = c(0.5, 0.5, 0.5),
    candidate_score_pseudo_initial = c(0.5, 0.5, 0.5),
    feature_pred_tax_cla_01kin_val = rep("Organic compounds", 3),
    feature_pred_tax_cla_02sup_val = rep(
      "Phenylpropanoids and polyketides$Alkaloids and derivatives",
      3
    ),
    feature_pred_tax_cla_03cla_val = rep("Flavonoids$Isoflavonoids", 3),
    feature_pred_tax_cla_04dirpar_val = rep("Flavones", 3),
    feature_pred_tax_npc_01pat_val = rep("Shikimates and Phenylpropanoids", 3),
    feature_pred_tax_npc_02sup_val = rep("Flavonoids", 3),
    feature_pred_tax_npc_03cla_val = rep("Flavones$Flavonols", 3),
    candidate_structure_tax_cla_01kin = rep("Organic compounds", 3),
    candidate_structure_tax_cla_02sup = c(
      "Alkaloids and derivatives",
      "Alkaloids",
      "Phenylpropanoids and polyketides"
    ),
    candidate_structure_tax_cla_03cla = c(
      "Isoflavonoids",
      "Flavon",
      "Flavonoids"
    ),
    candidate_structure_tax_cla_04dirpar = c("Other", "Other", "Flavones"),
    candidate_structure_tax_npc_01pat = rep("Other", 3),
    candidate_structure_tax_npc_02sup = rep("Other", 3),
    candidate_structure_tax_npc_03cla = c("Flavonols", "Flavone", "Other"),
    feature_pred_tax_cla_01kin_score = NA_real_,
    feature_pred_tax_cla_02sup_score = NA_real_,
    feature_pred_tax_cla_03cla_score = NA_real_,
    feature_pred_tax_cla_04dirpar_score = NA_real_,
    feature_pred_tax_npc_01pat_score = NA_real_,
    feature_pred_tax_npc_02sup_score = NA_real_,
    feature_pred_tax_npc_03cla_score = NA_real_
  )

  res <- call_weight_chemo(
    annot,
    weight_spectral = 0,
    weight_biological = 0,
    weight_chemical = 1,
    score_chemical_npc_pathway = 0.15,
    score_chemical_npc_superclass = 0.25,
    score_chemical_npc_class = 0.35
  )

  # IK1 matches second $-token in cla_02sup (0.2), cla_03cla (0.3), and first $-token in npc_03cla (0.35) -> max is 0.35
  expect_equal(
    res$score_chemical[
      res$candidate_structure_inchikey_connectivity_layer == "IK1"
    ],
    0.35
  )
  # IK2 has substring tokens ("Alkaloids", "Flavon", "Flavone") that must NOT match full $-tokens; only kingdom (0.1) matches
  expect_equal(
    res$score_chemical[
      res$candidate_structure_inchikey_connectivity_layer == "IK2"
    ],
    0.1
  )
  # IK3 matches all 4 ClassyFire levels -> 0.4
  expect_equal(
    res$score_chemical[
      res$candidate_structure_inchikey_connectivity_layer == "IK3"
    ],
    0.4
  )

  # Validation: negative weight summing to 1.0, invalid score_chemical_*, and weight_by_pred_score = TRUE
  expect_error(
    call_weight_chemo(
      annot,
      weight_spectral = -0.2,
      weight_biological = 0.6,
      weight_chemical = 0.6,
      score_chemical_npc_pathway = 0.1,
      score_chemical_npc_superclass = 0.2,
      score_chemical_npc_class = 0.3
    ),
    "weights must be non-negative",
    class = "tima_validation_error"
  )
  expect_error(
    call_weight_chemo(
      annot,
      weight_spectral = 0.2,
      weight_biological = 0.4,
      weight_chemical = 0.4,
      score_chemical_cla_kingdom = 1.5,
      score_chemical_npc_pathway = 0.1,
      score_chemical_npc_superclass = 0.2,
      score_chemical_npc_class = 0.3
    ),
    "score_chemical_cla_kingdom out of valid range",
    class = "tima_validation_error"
  )
  annot$feature_pred_tax_cla_04dirpar_score <- c(0.5, 0.5, 0.5)
  res_pred <- call_weight_chemo(
    annot,
    weight_spectral = 0,
    weight_biological = 0,
    weight_chemical = 1,
    score_chemical_cla_parent = 0.8,
    score_chemical_npc_pathway = 0.1,
    score_chemical_npc_superclass = 0.2,
    score_chemical_npc_class = 0.3,
    weight_by_pred_score = TRUE
  )
  expect_equal(
    res_pred$score_chemical[
      res_pred$candidate_structure_inchikey_connectivity_layer == "IK3"
    ],
    0.4
  )
})

test_that("weight_chemo sparse key path matches dense LUT when n_uc * n_uf > 1e6", {
  n_rows <- 1001L
  f_vals <- paste0("C_", seq_len(n_rows))
  c_vals <- paste0("C_", seq_len(n_rows))
  c_vals[n_rows] <- "C_MISMATCH"
  annot_big <- tidytable::tidytable(
    feature_id = paste0("F", seq_len(n_rows)),
    candidate_structure_inchikey_connectivity_layer = paste0(
      "IK",
      seq_len(n_rows)
    ),
    score_biological = rep(0.5, n_rows),
    candidate_score_pseudo_initial = rep(0.5, n_rows),
    feature_pred_tax_cla_01kin_val = f_vals,
    feature_pred_tax_cla_02sup_val = rep(NA_character_, n_rows),
    feature_pred_tax_cla_03cla_val = rep(NA_character_, n_rows),
    feature_pred_tax_cla_04dirpar_val = rep(NA_character_, n_rows),
    feature_pred_tax_npc_01pat_val = rep(NA_character_, n_rows),
    feature_pred_tax_npc_02sup_val = rep(NA_character_, n_rows),
    feature_pred_tax_npc_03cla_val = rep(NA_character_, n_rows),
    candidate_structure_tax_cla_01kin = c_vals,
    candidate_structure_tax_cla_02sup = rep(NA_character_, n_rows),
    candidate_structure_tax_cla_03cla = rep(NA_character_, n_rows),
    candidate_structure_tax_cla_04dirpar = rep(NA_character_, n_rows),
    candidate_structure_tax_npc_01pat = rep(NA_character_, n_rows),
    candidate_structure_tax_npc_02sup = rep(NA_character_, n_rows),
    candidate_structure_tax_npc_03cla = rep(NA_character_, n_rows),
    feature_pred_tax_cla_01kin_score = rep(NA_real_, n_rows),
    feature_pred_tax_cla_02sup_score = rep(NA_real_, n_rows),
    feature_pred_tax_cla_03cla_score = rep(NA_real_, n_rows),
    feature_pred_tax_cla_04dirpar_score = rep(NA_real_, n_rows),
    feature_pred_tax_npc_01pat_score = rep(NA_real_, n_rows),
    feature_pred_tax_npc_02sup_score = rep(NA_real_, n_rows),
    feature_pred_tax_npc_03cla_score = rep(NA_real_, n_rows)
  )
  res_big <- call_weight_chemo(
    annot_big,
    weight_spectral = 0,
    weight_biological = 0,
    weight_chemical = 1
  )
  expect_equal(res_big$score_chemical[1L], 0.1)
  expect_equal(res_big$score_chemical[n_rows], 0)
})

## Stage helpers ----

test_that(".weight_chemo_levels maps level weights to ordered outputs", {
  scores <- list(
    score_chemical_cla_kingdom = 0.1,
    score_chemical_cla_superclass = 0.2,
    score_chemical_cla_class = 0.3,
    score_chemical_cla_parent = 0.4,
    score_chemical_npc_pathway = 0.5,
    score_chemical_npc_superclass = 0.6,
    score_chemical_npc_class = 0.7
  )
  lvls <- .weight_chemo_levels(scores)
  expect_length(lvls, 7L)
  expect_identical(
    vapply(lvls, `[[`, character(1L), "out"),
    paste0("score_chemical_", 1:7)
  )
  expect_identical(
    vapply(lvls, `[[`, numeric(1L), "weight"),
    c(0.1, 0.5, 0.2, 0.6, 0.3, 0.7, 0.4)
  )
  expect_identical(lvls[[7L]]$cand, "candidate_structure_tax_cla_04dirpar")
  expect_identical(lvls[[2L]]$fscore, "feature_pred_tax_npc_01pat_score")
})

test_that(".weight_chemo_level_hits matches whole $-delimited tokens", {
  cand <- c("A", "B", NA, "notClassified", "C", "A")
  fval <- c("A $ X", "X$Y", "A", "notClassified", "C", "AB")
  expect_identical(.weight_chemo_level_hits(cand, fval), c(1L, 5L))
  # A structure can be in several classes too
  expect_identical(
    .weight_chemo_level_hits(
      c("A $ B", "A $ B", "A $ B", "A $ notClassified"),
      c("B", "B $ A", "C", "notClassified")
    ),
    1:2
  )
  expect_identical(
    .weight_chemo_level_hits(character(0L), character(0L)),
    integer(0L)
  )
  expect_identical(
    .weight_chemo_level_hits(c(NA, "notClassified"), c("A", "B")),
    integer(0L)
  )
  expect_identical(.weight_chemo_level_hits("A", "B"), integer(0L))
  expect_identical(
    .weight_chemo_level_hits(c("Flavonoids", NA), c(NA, "Flavonoids")),
    integer(0L)
  )
})

test_that(".weight_chemo_level_column assigns and scales level weights", {
  tbl <- data.table::data.table(
    cand = c("A", "A", "A", "B"),
    fval = c("A", "A", "A", "A"),
    fscore = c(0.4, NA, -1, 0.9)
  )
  lvl <- list(cand = "cand", fval = "fval", fscore = "fscore", weight = 0.5)
  expect_identical(
    .weight_chemo_level_column(tbl, lvl, 4L, FALSE, names(tbl)),
    c(0.5, 0.5, 0.5, NA)
  )
  expect_equal(
    .weight_chemo_level_column(tbl, lvl, 4L, TRUE, names(tbl)),
    c(0.2, 0.5, 0, NA)
  )
  lvl_missing <- list(cand = "nope", fval = "fval", fscore = "x", weight = 1)
  expect_identical(
    .weight_chemo_level_column(tbl, lvl_missing, 4L, TRUE, names(tbl)),
    rep(NA_real_, 4L)
  )
})

test_that(".weight_chemo_max_score takes the row-wise max ignoring NA", {
  expect_identical(
    .weight_chemo_max_score(
      list(c(NA, 0.2, 0.1, NA), c(0.3, NA, 0.05, NA)),
      4L
    ),
    c(0.3, 0.2, 0.1, 0)
  )
  expect_identical(.weight_chemo_max_score(list(), 2L), c(0, 0))
})

test_that(".weight_chemo_add_level_scores adds level and max columns", {
  tbl <- data.table::data.table(
    candidate_structure_tax_cla_01kin = c("K", "K", NA),
    feature_pred_tax_cla_01kin_val = c("K", "Z", "K"),
    candidate_structure_tax_npc_01pat = c("P", NA, NA),
    feature_pred_tax_npc_01pat_val = c("P$Q", NA, NA)
  )
  lvls <- .weight_chemo_levels(list(
    score_chemical_cla_kingdom = 0.1,
    score_chemical_cla_superclass = 0.2,
    score_chemical_cla_class = 0.3,
    score_chemical_cla_parent = 0.4,
    score_chemical_npc_pathway = 0.5,
    score_chemical_npc_superclass = 0.6,
    score_chemical_npc_class = 0.7
  ))
  res <- .weight_chemo_add_level_scores(tbl, lvls, 3L, FALSE)
  expect_identical(res$score_chemical_1, c(0.1, NA, NA))
  expect_identical(res$score_chemical_2, c(0.5, NA, NA))
  expect_identical(res$score_chemical_7, rep(NA_real_, 3L))
  expect_identical(res$score_chemical, c(0.5, 0, 0))
})

test_that("weight_chemo applies each weight to its own evidence component", {
  annot_table <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_tax_cla_03cla = "Flavonols",
    feature_pred_tax_cla_03cla_val = "Flavonols",
    feature_pred_tax_cla_03cla_score = "0.9",
    candidate_score_pseudo_initial = 0.8,
    score_biological = 0.4
  )

  res <- call_weight_chemo(
    annot_table,
    weight_spectral = 0.5,
    weight_biological = 0.3,
    weight_chemical = 0.2,
    score_chemical_cla_class = 0.6
  )

  expect_equal(res$score_chemical, 0.6)
  # 0.2 * 0.6 (chemical) + 0.3 * 0.4 (biological) + 0.5 * 0.8 (spectral)
  expect_equal(res$score_weighted_chemo, 0.64)
})
