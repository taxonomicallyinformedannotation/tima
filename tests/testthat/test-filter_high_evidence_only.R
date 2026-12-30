# Test Suite: filter_high_evidence_only ----

library(testthat)

test_that("filter_high_evidence_only handles empty input", {
  empty <- tidytable::tidytable()
  result <- filter_high_evidence_only(empty)
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0L)
})

# Basic score-based filtering across primary thresholds
test_that("filter_high_evidence_only keeps rows meeting any primary threshold", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    score_biological = c(0.9, 0.1, 0.1),
    candidate_score_pseudo_initial = c(0.1, 0.96, 0.1),
    score_weighted_chemo = c(0.1, 0.1, 0.8)
  )
  res <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75,
    confidence_sirius_min = NULL,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL
  )
  expect_setequal(res$feature_id, c("F1", "F2", "F3"))
})

test_that("filter_high_evidence_only validates threshold ranges", {
  df <- tidytable::tidytable(
    feature_id = "F1",
    score_biological = 0.9,
    candidate_score_pseudo_initial = 0.9,
    score_weighted_chemo = 0.9
  )
  expect_error(
    filter_high_evidence_only(df, score_bio_min = -0.1),
    "between 0 and 1"
  )
  expect_error(
    filter_high_evidence_only(df, score_ini_min = 1.1),
    "between 0 and 1"
  )
  expect_error(
    filter_high_evidence_only(df, score_final_min = 2),
    "between 0 and 1"
  )
  expect_error(
    filter_high_evidence_only(df, error_rt_max = 0),
    "positive",
    class = "tima_validation_error"
  )
})

# RT error filter (error in minutes). NA allowed
test_that("filter_high_evidence_only applies RT error filter (minutes)", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    score_biological = c(0.9, 0.1, 0.1),
    candidate_score_pseudo_initial = c(0.1, 0.96, 0.1),
    score_weighted_chemo = c(0.1, 0.1, 0.8),
    candidate_structure_error_rt = c(0.05, 0.2, NA_real_)
  )
  result <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75,
    error_rt_max = 0.1,
    confidence_sirius_min = NULL,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL
  )
  # F2 should be removed due to RT error 0.2; F1 passes bio; F3 passes chemo with NA RT
  expect_setequal(result$feature_id, c("F1", "F3"))
})

# Optional SIRIUS confidence and spectral similarity filters (OR logic)
test_that("filter_high_evidence_only applies confidence and similarity with OR logic", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F4", "F5"),
    score_biological = c(0.2, 0.2, 0.2, 0.2, 0.2),
    score_weighted_chemo = c(0.9, 0.9, 0.9, 0.9, 0.9),
    candidate_score_sirius_confidence = c(0.95, 0.7, 0.99, NA_real_, 0.94),
    candidate_score_pseudo_initial = c(0.8, 0.95, 0.6, NA_real_, NA_real_),
    candidate_score_similarity_forward = c(0.8, 0.95, 0.6, NA_real_, NA_real_),
    candidate_score_similarity_reverse = c(0.8, 0.95, 0.6, NA_real_, NA_real_)
  )
  # With confidence >= 0.9 and similarity >= 0.75 (OR logic):
  # F1: conf=0.95 ✓ OR sim=0.8 ✓ → PASS
  # F2: conf=0.7 ✗ OR sim=0.95 ✓ → PASS (spectral passes, uses OR)
  # F3: conf=0.99 ✓ OR sim=0.6 ✗ → PASS (SIRIUS passes, uses OR)
  # F4: MS1-only (conf=NA, sim=NA) → BLOCKED by default, PASS with allow_ms1_only=TRUE
  # F5: conf=0.94 ✓, sim=NA ✓ → PASS (SIRIUS passes, spectral NA allowed)
  res <- filter_high_evidence_only(
    df,
    confidence_sirius_min = 0.9,
    similarity_spectral_min = 0.75
  )
  expect_equal(nrow(res), 4L)
  expect_setequal(res$feature_id, c("F1", "F2", "F3", "F5"))

  res_ms1 <- filter_high_evidence_only(
    df,
    confidence_sirius_min = 0.9,
    similarity_spectral_min = 0.75,
    allow_ms1_only = TRUE
  )
  expect_equal(nrow(res_ms1), 5L)
  expect_setequal(res_ms1$feature_id, c("F1", "F2", "F3", "F4", "F5"))
})

test_that("filter_high_evidence_only allows NA SIRIUS confidence on MS2 and handles MS1-only", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3_ms2", "F4_ms1"),
    score_biological = c(0.2, 0.2, 0.2, 0.9),
    score_weighted_chemo = c(0.9, 0.9, 0.9, 0.9),
    candidate_score_pseudo_initial = c(0.95, 0.5, 0.95, NA_real_),
    candidate_score_sirius_confidence = c(0.95, 0.5, NA_real_, NA_real_)
  )

  res <- filter_high_evidence_only(
    df,
    confidence_sirius_min = 0.8,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL
  )

  # F1: confidence ✓ → PASS
  # F2: confidence ✗ → FAIL
  # F3_ms2: MS2 + NA SIRIUS ✓ → PASS
  # F4_ms1: MS1-only blocked by default → FAIL
  expect_setequal(res$feature_id, c("F1", "F3_ms2"))

  res_ms1 <- filter_high_evidence_only(
    df,
    confidence_sirius_min = 0.8,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL,
    allow_ms1_only = TRUE
  )
  expect_setequal(res_ms1$feature_id, c("F1", "F3_ms2", "F4_ms1"))
})

test_that("filter_high_evidence_only allows NA spectral similarity on SIRIUS hits and blocks MS1-only by default", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3_sir", "F4_ms1"),
    score_biological = c(0.2, 0.2, 0.2, 0.9),
    score_weighted_chemo = c(0.9, 0.9, 0.9, 0.9),
    candidate_score_pseudo_initial = c(0.85, 0.4, NA_real_, NA_real_),
    candidate_score_sirius_confidence = c(0.5, 0.5, 0.85, NA_real_)
  )

  res <- filter_high_evidence_only(
    df,
    similarity_spectral_min = 0.7,
    confidence_sirius_min = NULL,
    matched_peaks_min = NULL
  )

  # F1: similarity ✓ → PASS
  # F2: similarity ✗ → FAIL
  # F3_sir: SIRIUS + NA spectral ✓ → PASS
  # F4_ms1: MS1-only blocked by default → FAIL
  expect_setequal(res$feature_id, c("F1", "F3_sir"))

  res_ms1 <- filter_high_evidence_only(
    df,
    similarity_spectral_min = 0.7,
    confidence_sirius_min = NULL,
    matched_peaks_min = NULL,
    allow_ms1_only = TRUE
  )
  expect_setequal(res_ms1$feature_id, c("F1", "F3_sir", "F4_ms1"))
})

test_that("filter_high_evidence_only filters out spectral similarity = 0", {
  # Spectral similarity = 0 is always filtered (invalid MS2 data)
  df <- tidytable::tidytable(
    feature_id = c("Spec0", "SpecNA", "SpecValid"),
    score_biological = c(0.9, 0.9, 0.9),
    score_weighted_chemo = c(0.5, 0.5, 0.5),
    candidate_score_pseudo_initial = c(0, NA_real_, 0.85)
  )

  result <- filter_high_evidence_only(
    df,
    similarity_spectral_min = 0.5
  )

  # Spec0: similarity=0 ✗ (always filtered) → FAIL
  # SpecNA: MS1-only blocked unless opted in → FAIL
  # SpecValid: similarity=0.85 ✓ → PASS
  expect_setequal(result$feature_id, c("SpecValid"))
  expect_false("Spec0" %in% result$feature_id)

  result_ms1 <- filter_high_evidence_only(
    df,
    similarity_spectral_min = 0.5,
    allow_ms1_only = TRUE
  )
  expect_setequal(result_ms1$feature_id, c("SpecNA", "SpecValid"))
  expect_false("Spec0" %in% result_ms1$feature_id)
})

test_that("filter_high_evidence_only SIRIUS OR spectral both fail", {
  # When both SIRIUS and spectral are below threshold, candidate fails
  df <- tidytable::tidytable(
    feature_id = c("BothLow"),
    score_biological = c(0.2),
    score_weighted_chemo = c(0.9),
    candidate_score_sirius_confidence = c(0.5),
    candidate_score_pseudo_initial = c(0.5),
    candidate_score_similarity_forward = c(0.5),
    candidate_score_similarity_reverse = c(0.5)
  )

  result <- filter_high_evidence_only(
    df,
    confidence_sirius_min = 0.8,
    similarity_spectral_min = 0.8
  )

  # BothLow: sirius=0.5 ✗ AND spectral=0.5 ✗ → FAIL
  expect_equal(nrow(result), 0L)
})

## MS1-only hits handling ----

test_that("filter_high_evidence_only blocks MS1-only by default and allows opt-in", {
  df <- tidytable::tidytable(
    feature_id = c("MS1_bio", "MS1_final", "MS1_none", "MS2"),
    score_biological = c(0.9, 0.1, 0.1, 0.1),
    candidate_score_pseudo_initial = c(NA_real_, NA_real_, NA_real_, 0.98),
    score_weighted_chemo = c(0.1, 0.8, 0.1, 0.1)
  )

  res_default <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75
  )
  expect_identical(res_default$feature_id, "MS2")
  expect_identical(res_default$candidate_high_evidence_tier, "ms2_analytical")
  att <- attr(res_default, "high_evidence_attrition")
  expect_identical(att$n_failed_ms1_only_blocked, 3L)
  expect_identical(att$n_failed_ms1_only_high_bio, 2L)

  res_optin <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75,
    allow_ms1_only = TRUE
  )
  expect_setequal(res_optin$feature_id, c("MS1_bio", "MS1_final", "MS2"))
  expect_false("MS1_none" %in% res_optin$feature_id)
  expect_identical(
    res_optin$candidate_high_evidence_tier[res_optin$feature_id == "MS1_bio"],
    "ms1_only"
  )
})

test_that("filter_high_evidence_only removes candidates with initial score = 0 (invalid)", {
  # Score = 0 is considered invalid/missing data and is always filtered out
  df <- tidytable::tidytable(
    feature_id = c("Score0_invalid", "Score0_lowbio", "ScoreNA_MS1"),
    score_biological = c(0.9, 0.5, 0.9),
    candidate_score_pseudo_initial = c(0, 0, NA_real_),
    score_weighted_chemo = c(0.1, 0.1, 0.1)
  )

  res_default <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75,
    confidence_sirius_min = NULL,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL
  )
  expect_equal(nrow(res_default), 0L)

  res_ms1 <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75,
    confidence_sirius_min = NULL,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL,
    allow_ms1_only = TRUE
  )
  expect_identical(res_ms1$feature_id, "ScoreNA_MS1")
  expect_false("Score0_invalid" %in% res_ms1$feature_id)
  expect_false("Score0_lowbio" %in% res_ms1$feature_id)
})

test_that("filter_high_evidence_only: MS1-only hits fail when no score passes", {
  # MS1-only candidate with score=NA, and no other score passes threshold
  df <- tidytable::tidytable(
    feature_id = c("MS1_only"),
    score_biological = c(0.5),
    candidate_score_pseudo_initial = c(NA_real_),
    score_weighted_chemo = c(0.5)
  )

  result <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75
  )

  # MS1_only: bio=0.5 ✗, ini=NA (MS1-only), final=0.5 ✗ → FAIL
  expect_equal(nrow(result), 0L)
})

test_that("filter_high_evidence_only keeps weighted final score without coverage", {
  df <- tidytable::tidytable(
    feature_id = c("FinalCovered", "FinalSparse", "BioPass"),
    score_biological = c(0.1, 0.1, 0.9),
    candidate_score_pseudo_initial = c(0.1, 0.1, 0.1),
    score_weighted_chemo = c(0.8, 0.8, 0.8)
  )

  result <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75,
    confidence_sirius_min = NULL,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL
  )

  expect_setequal(
    result$feature_id,
    c("FinalCovered", "FinalSparse", "BioPass")
  )
})

test_that("filter_high_evidence_only makes promoted children follow parent decision", {
  df <- tidytable::tidytable(
    feature_id = c("A", "B", "C", "D"),
    rank_final = c(1L, 1L, 1L, 1L),
    score_biological = c(0.95, 0.10, 0.10, 0.95),
    candidate_score_pseudo_initial = c(0.10, 0.10, 0.10, 0.10),
    score_weighted_chemo = c(0.10, 0.10, 0.95, 0.10),
    cluster_consensus_group_id = c("G1", "G1", "G2", "G2"),
    cluster_consensus_anchor_feature_id = c("A", "A", "C", "C"),
    cluster_consensus_promoted_from_anchor = c(FALSE, TRUE, FALSE, TRUE)
  )

  out <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75,
    confidence_sirius_min = NULL,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL
  )

  # G1: anchor A passes, promoted child B must be retained.
  # G2: anchor C passes as well, promoted child D retained.
  expect_true(all(c("A", "B", "C", "D") %in% out$feature_id))

  # Now make second anchor fail; child must fail too.
  df$score_weighted_chemo[df$feature_id == "C"] <- 0.10
  out2 <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75,
    confidence_sirius_min = NULL,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL
  )
  expect_true(all(c("A", "B") %in% out2$feature_id))
  expect_false(any(c("C", "D") %in% out2$feature_id))
})

test_that("filter_high_evidence_only reports the own evidence of promoted children", {
  df <- tidytable::tidytable(
    feature_id = c("A", "B"),
    rank_final = c(1L, 1L),
    score_biological = c(0.95, 0.10),
    candidate_score_pseudo_initial = c(0.97, 0.10),
    score_weighted_chemo = c(0.96, 0.10),
    candidate_structure_error_rt = c(0.01, 0.30),
    candidate_score_sirius_confidence = c(0.92, 0.10),
    candidate_score_similarity_forward = c(0.92, 0.10),
    candidate_score_similarity_reverse = c(0.92, 0.10),
    candidate_count_similarity_peaks_matched = c(5L, 1L),
    candidate_adduct_origin = c("supported", "baseline"),
    candidate_annotation_level = c("primary", "secondary"),
    candidate_evidence_tier = c("supported_strong", "baseline"),
    adduct_support = c(3L, 0L),
    cluster_consensus_group_id = c("G1", "G1"),
    cluster_consensus_anchor_feature_id = c("A", "A"),
    cluster_consensus_promoted_from_anchor = c(FALSE, TRUE)
  )

  out <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.95,
    score_final_min = 0.75,
    confidence_sirius_min = 0.9,
    similarity_spectral_min = 0.9,
    matched_peaks_min = 3
  )

  # B follows A into the table with the scores of its own spectrum
  expect_setequal(out$feature_id, c("A", "B"))
  child <- out[out$feature_id == "B", ]
  expect_identical(
    as.list(child)[setdiff(names(df), "feature_id")],
    as.list(df[2L, ])[setdiff(names(df), "feature_id")]
  )
})

test_that("filter_high_evidence_only removes candidates with 0 matched peaks", {
  # Candidates with 0 matched peaks are invalid (no peaks matched)
  df <- tidytable::tidytable(
    feature_id = c("Peaks0", "PeaksNA_nodata", "Peaks5"),
    score_biological = c(0.9, 0.9, 0.9),
    candidate_score_pseudo_initial = c(0.5, 0.5, 0.5),
    score_weighted_chemo = c(0.5, 0.5, 0.5),
    candidate_count_similarity_peaks_matched = c(0, NA_integer_, 5)
  )

  result <- filter_high_evidence_only(
    df,
    matched_peaks_min = 1 # Require at least 1 peak
  )

  # Peaks0: peaks=0 ✗ (filtered) → FAIL
  # PeaksNA_nodata: peaks=NA ✓ → PASS
  # Peaks5: peaks=5 ✓ → PASS
  expect_setequal(result$feature_id, c("PeaksNA_nodata", "Peaks5"))
  expect_false("Peaks0" %in% result$feature_id)
})

test_that("filter_high_evidence_only allows NA matched peaks when threshold set", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    score_biological = c(0.2, 0.2, 0.2),
    candidate_score_pseudo_initial = c(0.2, 0.2, 0.2),
    score_weighted_chemo = c(0.9, 0.9, 0.9),
    candidate_count_similarity_peaks_matched = c(12, 5, NA_integer_)
  )

  res <- filter_high_evidence_only(
    df,
    matched_peaks_min = 10,
    confidence_sirius_min = NULL,
    similarity_spectral_min = NULL
  )

  # F1: matched_peaks=12 ✓ → PASS
  # F2: matched_peaks=5 ✗ → FAIL (below threshold)
  # F3: NA ✓ → PASS (NA allowed)
  expect_setequal(res$feature_id, c("F1", "F3"))
})

test_that("filter_high_evidence_only filters matched peaks correctly", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F4"),
    score_biological = c(0.2, 0.2, 0.2, 0.2),
    score_weighted_chemo = c(0.9, 0.9, 0.9, 0.9),
    candidate_score_pseudo_initial = c(0.9, 0.9, 0.9, 0.9),
    candidate_count_similarity_peaks_matched = c(15, 8, 6, NA_integer_)
  )

  res <- filter_high_evidence_only(
    df,
    matched_peaks_min = 10
  )

  # F1: 15 ✓ → PASS
  # F2: 8 ✗ → FAIL
  # F3: 6 ✗ → FAIL
  # F4: NA ✓ → PASS
  expect_setequal(res$feature_id, c("F1", "F4"))
  expect_equal(nrow(res), 2L)
})

test_that("filter_high_evidence_only allows zero matched peaks threshold", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    score_biological = c(0.2, 0.2, 0.2),
    score_weighted_chemo = c(0.9, 0.9, 0.9),
    candidate_score_pseudo_initial = c(0.9, 0.9, 0.9),
    candidate_count_similarity_peaks_matched = c(3, 0, NA_integer_)
  )

  res <- filter_high_evidence_only(
    df,
    matched_peaks_min = 0
  )

  # F1: peaks=3 ✓ → PASS
  # F2: peaks=0 ✗ (zero peaks filtered) → FAIL
  # F3: NA ✓ → PASS (NA allowed)
  expect_setequal(res$feature_id, c("F1", "F3"))
  expect_equal(nrow(res), 2L)
})

test_that("filter_high_evidence_only validates matched peaks threshold", {
  df <- tidytable::tidytable(
    feature_id = "F1",
    score_biological = 0.9,
    candidate_score_pseudo_initial = 0.9,
    score_weighted_chemo = 0.9
  )

  # Negative threshold should error
  expect_error(
    filter_high_evidence_only(df, matched_peaks_min = -1),
    "non-negative",
    class = "tima_validation_error"
  )

  # Non-numeric should error
  expect_error(
    filter_high_evidence_only(df, matched_peaks_min = "five"),
    "non-negative",
    class = "tima_validation_error"
  )
})

test_that("filter_high_evidence_only with all optional filters combined (OR logic)", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F4", "F5", "F6"),
    score_biological = c(0.2, 0.2, 0.2, 0.2, 0.2, 0.2),
    score_weighted_chemo = c(0.9, 0.9, 0.9, 0.9, 0.9, 0.9),
    candidate_score_sirius_confidence = as.numeric(c(
      0.95,
      0.5,
      0.99,
      0.99,
      NA,
      0.5
    )),
    candidate_score_pseudo_initial = as.numeric(c(
      0.8,
      0.95,
      0.6,
      0.85,
      NA,
      0.6
    )),
    candidate_score_similarity_forward = as.numeric(c(
      0.8,
      0.95,
      0.6,
      0.85,
      NA,
      0.6
    )),
    candidate_score_similarity_reverse = as.numeric(c(
      0.8,
      0.95,
      0.6,
      0.85,
      NA,
      0.6
    )),
    candidate_count_similarity_peaks_matched = as.integer(c(
      12,
      15,
      15,
      8,
      12,
      12
    ))
  )

  res <- filter_high_evidence_only(
    df,
    confidence_sirius_min = 0.9,
    similarity_spectral_min = 0.75,
    matched_peaks_min = 10
  )

  # F1: conf=0.95 ✓ OR sim=0.8 ✓, peaks=12 ✓ → PASS
  # F2: conf=0.5 ✗ OR sim=0.95 ✓, peaks=15 ✓ → PASS (spectral passes)
  # F3: conf=0.99 ✓ OR sim=0.6 ✗, peaks=15 ✓ → PASS (SIRIUS passes)
  # F4: conf=0.99 OR sim=0.85, peaks=8 -> FAIL (peaks below threshold)
  # F5: conf=NA, sim=NA -> FAIL under default allow_ms1_only = FALSE
  # F6: conf=0.5 OR sim=0.6 -> FAIL (both below threshold)
  expect_setequal(res$feature_id, c("F1", "F2", "F3"))
  expect_equal(nrow(res), 3L)

  res_ms1 <- filter_high_evidence_only(
    df,
    confidence_sirius_min = 0.9,
    similarity_spectral_min = 0.75,
    matched_peaks_min = 10,
    allow_ms1_only = TRUE
  )
  expect_setequal(res_ms1$feature_id, c("F1", "F2", "F3", "F5"))
  expect_equal(nrow(res_ms1), 4L)
  expect_identical(
    res_ms1$candidate_high_evidence_tier[res_ms1$feature_id == "F5"],
    "ms1_only"
  )
})

test_that("filter_high_evidence_only retains promoted MS1 candidates only when anchor passes", {
  df <- tidytable::tidytable(
    feature_id = c(
      "ANCHOR_PASS",
      "ANCHOR_FAIL",
      "MS1_GOOD_ANCHOR",
      "MS1_BAD_ANCHOR"
    ),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_A",
      "IK_B"
    ),
    score_biological = c(0.95, 0.2, 0.2, 0.2),
    candidate_score_pseudo_initial = c(0.95, 0.2, NA_real_, NA_real_),
    score_weighted_chemo = c(0.95, 0.2, 0.2, 0.2),
    rank_final = c(1L, 1L, 1L, 1L),
    cluster_consensus_group_id = c("G1", "G2", "G1", "G2"),
    cluster_consensus_promoted_from_anchor = c(FALSE, FALSE, TRUE, TRUE),
    cluster_consensus_anchor_feature_id = c(
      "ANCHOR_PASS",
      "ANCHOR_FAIL",
      "ANCHOR_PASS",
      "ANCHOR_FAIL"
    ),
    cluster_consensus_anchor_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_A",
      "IK_B"
    )
  )

  res <- filter_high_evidence_only(
    df,
    score_bio_min = 0.85,
    score_ini_min = 0.90,
    score_final_min = 0.75,
    confidence_sirius_min = NULL,
    similarity_spectral_min = NULL,
    matched_peaks_min = NULL
  )

  expect_setequal(res$feature_id, c("ANCHOR_PASS", "MS1_GOOD_ANCHOR"))

  # Character score columns + matched_peaks_min = NULL + promoted child add-back
  df_addback <- tidytable::tidytable(
    feature_id = c("ANCHOR_PASS", "CHILD_PROM"),
    candidate_structure_inchikey_connectivity_layer = c("IK_A", "IK_A"),
    score_biological = c("0.95", "0.95"),
    candidate_score_pseudo_initial = c("0.95", "0.95"),
    score_weighted_chemo = c("0.95", "0.95"),
    candidate_similarity = c(0.8, 0.8),
    candidate_count_similarity_peaks_matched = c(5L, 0L),
    rank_final = c(1L, 1L),
    cluster_consensus_group_id = c("G1", "G1"),
    cluster_consensus_promoted_from_anchor = c(FALSE, TRUE),
    cluster_consensus_anchor_feature_id = c("ANCHOR_PASS", "ANCHOR_PASS")
  )
  # Anchor has NA matched peaks so child keeps its own 0 matched peaks (fails filter)
  # and is added back because its anchor passed!
  df_addback$candidate_count_similarity_peaks_matched <- c(NA_integer_, 0L)
  res_ab <- filter_high_evidence_only(
    df_addback,
    matched_peaks_min = NULL,
    context = "test"
  )
  expect_setequal(res_ab$feature_id, c("ANCHOR_PASS", "CHILD_PROM"))
})

test_that("a promoted row follows the anchor of its own peak", {
  df <- tidytable::tidytable(
    feature_id = c("EARLY", "EARLY_NA", "LATE", "LATE_NA"),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_A",
      "IK_B",
      "IK_B"
    ),
    score_biological = c(0.2, 0.2, 0.95, 0.95),
    candidate_score_pseudo_initial = c(0.2, NA, 0.95, NA),
    score_weighted_chemo = c(0.2, 0.2, 0.95, 0.2),
    rank_final = 1L,
    # Two isomers in one component
    cluster_consensus_group_id = "C1::232.1463",
    cluster_consensus_promoted_from_anchor = c(FALSE, TRUE, FALSE, TRUE),
    cluster_consensus_anchor_feature_id = c("EARLY", "EARLY", "LATE", "LATE")
  )
  keep <- function(df) {
    filter_high_evidence_only(
      df,
      score_bio_min = 0.85,
      score_ini_min = 0.90,
      score_final_min = 0.75,
      confidence_sirius_min = NULL,
      similarity_spectral_min = NULL,
      matched_peaks_min = NULL
    )$feature_id
  }
  expect_setequal(keep(df), c("LATE", "LATE_NA"))
  # Also when both peaks report the same structure
  df$candidate_structure_inchikey_connectivity_layer <- "IK_A"
  expect_setequal(keep(df), c("LATE", "LATE_NA"))
})

test_that("filter_high_evidence_only qualifies analytical MS2 hits in taxonomy dead-zone", {
  df <- tidytable::tidytable(
    feature_id = c("ANA_INI", "ANA_DIR", "FAIL_PEAKS", "FAIL_ENTROPY"),
    score_biological = c(0.4, 0.4, 0.4, 0.4),
    score_chemical = c(1.0, 1.0, 1.0, 1.0),
    score_weighted_chemo = c(0.68, 0.56, 0.68, 0.68),
    candidate_score_pseudo_initial = c(0.72, 0.50, 0.72, 0.72),
    candidate_score_similarity = c(0.72, 0.50, 0.72, 0.72),
    candidate_score_similarity_forward = c(0.72, 0.85, 0.72, 0.72),
    candidate_score_similarity_reverse = c(0.70, 0.50, 0.70, 0.70),
    candidate_count_similarity_peaks_matched = c(2L, 4L, 1L, 3L),
    feature_spectrum_entropy = c(0.35, 0.35, 0.35, 0.02)
  )

  res <- filter_high_evidence_only(df)
  expect_setequal(res$feature_id, c("ANA_INI", "ANA_DIR"))
  expect_true(all(res$candidate_high_evidence_tier == "ms2_analytical"))
})

test_that("filter_high_evidence_only handles RT tolerance and opt-in median RT offset correction", {
  df_modest <- tidytable::tidytable(
    feature_id = "RT_MODEST",
    score_biological = 1.0,
    score_weighted_chemo = 0.95,
    candidate_score_pseudo_initial = 0.94,
    candidate_score_similarity = 0.94,
    candidate_count_similarity_peaks_matched = 5L,
    feature_spectrum_entropy = 0.6,
    candidate_structure_error_rt = -0.157
  )
  res_modest <- filter_high_evidence_only(df_modest)
  expect_identical(res_modest$feature_id, "RT_MODEST")

  df_offset <- tidytable::tidytable(
    feature_id = paste0("RT_", seq_len(6L)),
    score_biological = rep(1.0, 6L),
    score_weighted_chemo = rep(0.95, 6L),
    candidate_score_pseudo_initial = rep(0.92, 6L),
    candidate_score_similarity = rep(0.92, 6L),
    candidate_count_similarity_peaks_matched = rep(6L, 6L),
    feature_spectrum_entropy = rep(0.5, 6L),
    candidate_structure_error_rt = c(-0.60, -0.58, -0.62, -0.59, -0.61, -0.60)
  )

  res_uncorrected <- filter_high_evidence_only(df_offset)
  expect_equal(nrow(res_uncorrected), 0L)
  att_uncorr <- attr(res_uncorrected, "high_evidence_attrition")
  expect_equal(att_uncorr$median_ms2_rt_offset_min, -0.60, tolerance = 0.01)
  expect_identical(att_uncorr$n_failed_rt_only, 6L)
  expect_false(att_uncorr$rt_offset_correction_applied)

  res_corrected <- filter_high_evidence_only(
    df_offset,
    rt_offset_correction = TRUE
  )
  expect_equal(nrow(res_corrected), 6L)
  att_corr <- attr(res_corrected, "high_evidence_attrition")
  expect_true(att_corr$rt_offset_correction_applied)
  expect_identical(att_corr$n_failed_rt_only, 0L)
})

test_that("filter_high_evidence_only reports accurate per-gate attrition without double-counting zero similarity", {
  df <- tidytable::tidytable(
    feature_id = c(
      "R_CORR",
      "R_ANA",
      "R_MS1_HIBIO",
      "R_ZERO_SIM",
      "R_LOW_PEAKS",
      "R_LOW_ENT",
      "R_RT_ONLY"
    ),
    score_biological = c(0.9, 0.4, 0.95, 0.95, 0.4, 0.4, 0.4),
    score_weighted_chemo = c(0.90, 0.68, 0.85, 0.85, 0.70, 0.70, 0.70),
    candidate_score_pseudo_initial = c(
      0.85,
      0.75,
      NA_real_,
      0.0,
      0.80,
      0.80,
      0.80
    ),
    candidate_score_similarity = c(
      0.85,
      0.75,
      NA_real_,
      0.0,
      0.80,
      0.80,
      0.80
    ),
    candidate_count_similarity_peaks_matched = c(
      4L,
      3L,
      NA_integer_,
      3L,
      1L,
      3L,
      3L
    ),
    feature_spectrum_entropy = c(0.5, 0.4, NA_real_, 0.4, 0.4, 0.02, 0.4),
    candidate_structure_error_rt = c(0.05, 0.05, 0.05, 0.05, 0.05, 0.05, 0.85)
  )

  res <- filter_high_evidence_only(df)
  expect_setequal(res$feature_id, c("R_CORR", "R_ANA"))

  att <- attr(res, "high_evidence_attrition")
  expect_identical(att$n_input, 7L)
  expect_identical(att$n_retained, 2L)
  expect_identical(att$n_removed, 5L)
  expect_identical(att$n_tier_ms2_corroborated, 1L)
  expect_identical(att$n_tier_ms2_analytical, 1L)
  expect_identical(att$n_tier_ms1_only, 0L)
  expect_identical(att$n_failed_ms1_only_blocked, 1L)
  expect_identical(att$n_failed_ms1_only_high_bio, 1L)
  expect_identical(att$n_failed_zero_similarity, 1L)
  expect_identical(att$n_failed_matched_peaks, 1L)
  expect_identical(att$n_failed_spectral_entropy, 1L)
  expect_identical(att$n_failed_rt_only, 1L)
})

test_that(".resolve_high_evidence_thresholds preserves explicit NULL and clean_chemo propagates high_evidence_thresholds", {
  resolved <- .resolve_high_evidence_thresholds(list(
    spectral_entropy = NULL,
    matched_peaks = NULL,
    initial = 0.65
  ))
  expect_null(resolved$spectral_entropy_min)
  expect_null(resolved$matched_peaks_min)
  threshold <- .resolve_high_evidence_thresholds(list(matched_peaks = 2.5))
  expect_identical(threshold$matched_peaks_min, 2.5)
  expect_equal(resolved$score_ini_min, 0.65)
  expect_equal(resolved$score_bio_min, DEFAULT_HE_SCORE_BIO_MIN)

  fixture <- make_clean_chemo_fixture(
    n_features = 2L,
    n_candidates = 1L,
    with_ms2 = FALSE,
    with_taxonomy = FALSE
  )
  ann <- fixture$annot_table_wei_chemo |>
    tidytable::mutate(
      score_biological = c(0.4, 0.4),
      score_chemical = c(1.0, 1.0),
      score_weighted_chemo = c(0.68, 0.68),
      candidate_score_pseudo_initial = c(0.72, 0.72),
      candidate_score_similarity = c(0.72, 0.72),
      candidate_count_similarity_peaks_matched = c(3L, 3L),
      feature_spectrum_entropy = c(0.02, 0.50),
      candidate_structure_error_rt = c(0.05, 0.05)
    )

  res_strict <- clean_chemo(
    annot_table_wei_chemo = ann,
    components_table = fixture$components_table,
    features_table = fixture$features_table,
    structure_organism_pairs_table = fixture$structure_organism_pairs_table,
    candidates_final = 5L,
    best_percentile = 0.0,
    minimal_ms1_bio = 0.1,
    minimal_ms1_chemo = 0.1,
    minimal_ms1_condition = "OR",
    compounds_names = FALSE,
    high_evidence = TRUE,
    high_evidence_thresholds = list(spectral_entropy = 0.1),
    remove_ties = FALSE,
    summarize = FALSE
  )
  expect_identical(res_strict$filtered$feature_id, ann$feature_id[2L])
  expect_identical(res_strict$full$feature_id, ann$feature_id[2L])

  res_relaxed <- clean_chemo(
    annot_table_wei_chemo = ann,
    components_table = fixture$components_table,
    features_table = fixture$features_table,
    structure_organism_pairs_table = fixture$structure_organism_pairs_table,
    candidates_final = 5L,
    best_percentile = 0.0,
    minimal_ms1_bio = 0.1,
    minimal_ms1_chemo = 0.1,
    minimal_ms1_condition = "OR",
    compounds_names = FALSE,
    high_evidence = TRUE,
    high_evidence_thresholds = list(spectral_entropy = NULL),
    remove_ties = FALSE,
    summarize = FALSE
  )
  expect_setequal(res_relaxed$filtered$feature_id, ann$feature_id)
  expect_setequal(res_relaxed$full$feature_id, ann$feature_id)
})

test_that(".evaluate_rt_gate anchors median RT offset on quality MS2 matches", {
  # 6 quality MS2 matches centered around -0.02 min, plus 15 low-sim noise rows
  # skewed at -0.50 min. Offset must reflect the quality matches, not noise.
  rt_err <- c(rep(-0.02, 6L), rep(-0.50, 15L))
  has_ms2 <- rep(TRUE, length(rt_err))
  qual_ms2 <- c(rep(TRUE, 6L), rep(FALSE, 15L))
  res <- .evaluate_rt_gate(
    rt_err = rt_err,
    has_ms2 = has_ms2,
    error_rt_max = 0.5,
    rt_offset_correction = FALSE,
    tag = "",
    qual_ms2 = qual_ms2
  )
  expect_equal(res$median_offset, -0.02, tolerance = 1e-9)
})

test_that("filter_high_evidence_only validates spectral_entropy_min and handles missing score columns", {
  df_min <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_score_similarity = c(0.85, 0.2),
    candidate_count_similarity_peaks_matched = c(4L, 4L),
    candidate_score_similarity_forward = c(0.95, 0.95)
  )
  for (bad in list(-0.01, NA_real_, "x", c(0, 1))) {
    expect_error(
      filter_high_evidence_only(df_min, spectral_entropy_min = bad),
      "spectral_entropy_min",
      class = "tima_validation_error"
    )
  }
  out_zero <- filter_high_evidence_only(
    df_min,
    spectral_entropy_min = 0,
    similarity_directional_min = NULL
  )
  # Without any primary score column or directional threshold, no row passes.
  expect_identical(out_zero$feature_id, character(0))

  # Directional qualification when similarity_directional_min is NULL
  expect_identical(
    .compute_directional_qualification(
      n = 2L,
      score_ini = c(0.9, 0.9),
      csim1 = c(0.9, 0.9),
      fwd_v = c(0.95, 0.95),
      rev_v = c(0.95, 0.95),
      similarity_spectral_min = 0.7,
      similarity_directional_min = NULL
    ),
    c(FALSE, FALSE)
  )

  # Directional qualification when only score_ini or only csim1 is supplied
  res_ini <- .compute_directional_qualification(
    n = 3L,
    score_ini = c(0.7, 0.5, NA_real_),
    csim1 = NULL,
    fwd_v = c(0.95, 0.95, 0.95),
    rev_v = NULL,
    similarity_spectral_min = 0.7,
    similarity_directional_min = 0.9
  )
  expect_identical(res_ini, c(TRUE, FALSE, TRUE))

  res_csim <- .compute_directional_qualification(
    n = 3L,
    score_ini = NULL,
    csim1 = c(0.7, 0.69, NA_real_),
    fwd_v = NULL,
    rev_v = c(0.9, 0.9, 0.9),
    similarity_spectral_min = 0.7,
    similarity_directional_min = 0.9
  )
  expect_identical(res_csim, c(TRUE, FALSE, TRUE))
})

test_that(".evaluate_sirius_or_spectral defaults the directional floor to twice the spectral minimum, capped at 1", {
  evaluate <- function(fwd, spectral_min) {
    n <- length(fwd)
    .evaluate_sirius_or_spectral(
      n = n,
      score_ini = rep(0.1, n),
      csim1 = NULL,
      fwd_v = fwd,
      rev_v = NULL,
      sir_v = rep(0.1, n),
      is_ms1_only = rep(FALSE, n),
      confidence_sirius_min = 0.9,
      similarity_spectral_min = spectral_min,
      similarity_directional_min = NULL
    )
  }

  # Floor 2 * 0.3 = 0.6
  expect_identical(evaluate(c(0.59, 0.61, NA), 0.3), c(FALSE, TRUE, FALSE))
  # Floor min(1, 2 * 0.7) = 1
  expect_identical(evaluate(c(0.99, 1), 0.7), c(FALSE, TRUE))
})

test_that("the directional threshold holds without a SIRIUS threshold", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_score_similarity = 0.3,
    candidate_score_similarity_forward = c(0.95, 0.5),
    candidate_score_sirius_confidence = NA_real_,
    candidate_count_similarity_peaks_matched = 6L,
    score_biological = 1,
    candidate_score_pseudo_initial = 0.3,
    score_weighted_chemo = 0.9
  )
  for (sirius_min in list(0.4, NULL)) {
    kept <- filter_high_evidence_only(df, confidence_sirius_min = sirius_min)
    expect_identical(kept$feature_id, "F1")
  }
})

test_that("a CSI score is not taken for a spectral similarity", {
  df <- tidytable::tidytable(
    feature_id = c("de_novo", "hit", "library"),
    # `library`: the CSI score of its structure lowers the initial score
    candidate_score_similarity = c(NA, NA, 0.5),
    candidate_score_similarity_forward = c(NA, NA, 0.9),
    candidate_score_sirius_confidence = c(NA, 0.75, NA),
    candidate_score_pseudo_initial = c(0.77, 0.75, 0.3),
    score_biological = 0.1,
    score_weighted_chemo = 0.3
  )
  kept <- filter_high_evidence_only(df)
  expect_identical(kept$feature_id, c("hit", "library"))

  kept <- filter_high_evidence_only(df, confidence_sirius_min = NULL)
  expect_identical(kept$feature_id, df$feature_id)
})

test_that(".evaluate_sirius_or_spectral passes scores equal to the thresholds", {
  evaluate <- function(score, sirius) {
    .evaluate_sirius_or_spectral(
      n = 1L,
      score_ini = score,
      csim1 = NULL,
      fwd_v = NULL,
      rev_v = NULL,
      sir_v = sirius,
      is_ms1_only = FALSE,
      confidence_sirius_min = 0.8,
      similarity_spectral_min = 0.5,
      similarity_directional_min = 0.9
    )
  }

  expect_true(evaluate(0.5, 0.1))
  expect_false(evaluate(0.49, 0.1))
  expect_true(evaluate(0.1, 0.8))
  expect_false(evaluate(0.1, 0.79))
})
