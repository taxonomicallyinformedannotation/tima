# Test Suite: clean_chemo sampling and ranking ----

library(testthat)

test_that("sample_candidates_per_group prioritizes non-NA RT errors", {
  df <- tidytable::tidytable(
    feature_id = rep("F1", 4),
    candidate_adduct = rep("[M+H]+", 4),
    rank_final = rep(1L, 4),
    candidate_structure_error_rt = c(NA, 0.1, NA, 0.2),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK1",
      "IK2",
      "IK3",
      "IK4"
    )
  )

  out <- sample_candidates_per_group(df = df, max_per_score = 2L, seed = 1L)

  expect_equal(nrow(out$df), 2L)
  expect_equal(out$n_sampled_features, 1L)
  expect_true(!anyNA(out$df$candidate_structure_error_rt))
  expect_equal(nrow(out$annotation_notes), 2L)
})

test_that("sample_candidates_per_group handles missing RT column", {
  df <- tidytable::tidytable(
    feature_id = rep("F1", 3),
    candidate_adduct = rep("[M+H]+", 3),
    rank_final = rep(1L, 3),
    candidate_structure_inchikey_connectivity_layer = paste0("IK", 1:3)
  )

  out <- sample_candidates_per_group(df = df, max_per_score = 1L, seed = 42L)

  expect_equal(nrow(out$df), 1L)
  expect_equal(out$n_sampled_features, 1L)
  expect_true("annotation_notes" %in% names(out))
})

test_that("sample_candidates_per_group returns empty result for empty input", {
  df <- tidytable::tidytable(
    feature_id = character(0),
    candidate_adduct = character(0),
    rank_final = integer(0)
  )

  out <- sample_candidates_per_group(df = df, max_per_score = 1L)
  expect_equal(nrow(out$df), 0L)
  expect_equal(out$n_sampled_features, 0L)
})

test_that("sample_candidates_per_group keeps cross-feature M-anchor InChIKey", {
  # Two DIFFERENT features represent the same molecular entity under
  # different adducts (same neutral mass M). F1 has an unambiguous winner
  # IK_BEST; F2's tied [M+Na]+ group must inherit IK_BEST via M-anchor.
  mz_F1 <- 200
  M_target <- suppressWarnings(calculate_mass_of_m(mz_F1, "[M+H]+"))
  mz_F2 <- suppressWarnings(calculate_mz_from_mass(M_target, "[M+Na]+"))

  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F2"),
    mz = c(mz_F1, mz_F2, mz_F2),
    candidate_adduct = c("[M+H]+", "[M+Na]+", "[M+Na]+"),
    rank_final = c(1L, 1L, 1L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_BEST",
      "IK_BEST",
      "IK_OTHER"
    ),
    score_weighted_chemo = c(0.95, 0.7, 0.7),
    candidate_score_pseudo_initial = c(0.9, 0.7, 0.7)
  )

  out <- sample_candidates_per_group(df = df, max_per_score = 1L, seed = 42L)

  kept_f2 <- out$df |>
    tidytable::filter(feature_id == "F2")

  expect_equal(nrow(kept_f2), 1L)
  expect_equal(
    kept_f2$candidate_structure_inchikey_connectivity_layer[[1L]],
    "IK_BEST"
  )
  expect_true(any(grepl(
    "sibling feature",
    out$annotation_notes$annotation_note
  )))
})

test_that("sample_candidates_per_group isolates anchors per neutral mass", {
  # Two independent M-groups: (F1, F2) share M_A; (F3, F4) share M_B.
  # Each M-group's winner propagates only within its own M-group.
  mz_F1 <- 200
  M_A <- suppressWarnings(calculate_mass_of_m(mz_F1, "[M+H]+"))
  mz_F2 <- suppressWarnings(calculate_mz_from_mass(M_A, "[M+Na]+"))
  mz_F3 <- 350
  M_B <- suppressWarnings(calculate_mass_of_m(mz_F3, "[M+H]+"))
  mz_F4 <- suppressWarnings(calculate_mz_from_mass(M_B, "[M+Na]+"))

  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F2", "F3", "F4", "F4"),
    mz = c(mz_F1, mz_F2, mz_F2, mz_F3, mz_F4, mz_F4),
    candidate_adduct = c(
      "[M+H]+",
      "[M+Na]+",
      "[M+Na]+",
      "[M+H]+",
      "[M+Na]+",
      "[M+Na]+"
    ),
    rank_final = rep(1L, 6L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_A",
      "IK_X",
      "IK_B",
      "IK_B",
      "IK_Y"
    ),
    score_weighted_chemo = c(0.95, 0.7, 0.7, 0.95, 0.7, 0.7),
    candidate_score_pseudo_initial = rep(0.8, 6L)
  )

  out <- sample_candidates_per_group(df = df, max_per_score = 1L, seed = 42L)

  kept_tied <- out$df |>
    tidytable::filter(candidate_adduct == "[M+Na]+") |>
    tidytable::arrange(feature_id)

  expect_equal(nrow(kept_tied), 2L)
  expect_equal(
    kept_tied$candidate_structure_inchikey_connectivity_layer,
    c("IK_A", "IK_B")
  )
})

test_that("sample_candidates_per_group falls back to sampling without cross-feature anchor", {
  # Single feature, tied candidates, no sibling feature sharing the M ->
  # no anchor can fire; must fall back to random / RT-priority sampling
  # and emit the "Sampled" note. Rows are NOT dropped.
  df <- tidytable::tidytable(
    feature_id = rep("F1", 4L),
    mz = rep(200, 4L),
    candidate_adduct = rep("[M+H]+", 4L),
    rank_final = rep(1L, 4L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_C",
      "IK_D"
    ),
    score_weighted_chemo = rep(0.9, 4L),
    candidate_score_pseudo_initial = rep(0.8, 4L)
  )

  out <- sample_candidates_per_group(df = df, max_per_score = 2L, seed = 42L)

  expect_equal(nrow(out$df), 2L)
  expect_true(any(grepl("^Sampled ", out$annotation_notes$annotation_note)))
  expect_false(any(grepl(
    "sibling feature",
    out$annotation_notes$annotation_note
  )))
})

test_that("sample_candidates_per_group resolves tied group using another feature's unambiguous adduct (F151/F154 scenario)", {
  # Real-world F151/F154: F1 has an UNAMBIGUOUS rank-1 winner (IK_A) for
  # adduct [M+H4N]+. F2 has 3 tied rank-1 candidates (IK_A, IK_B, IK_C)
  # for adduct [2M+Na]+. Both features map to the same neutral mass M
  # (within tolerance). The anchor from F1 must collapse F2's tie to IK_A,
  # leaving F1 untouched (it's untied).
  mz_F1 <- 360.1495517
  mz_F2 <- 707.2199918

  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F2", "F2"),
    mz = c(mz_F1, mz_F2, mz_F2, mz_F2),
    candidate_adduct = c(
      "[M+H4N]+",
      "[2M+Na]+",
      "[2M+Na]+",
      "[2M+Na]+"
    ),
    rank_final = rep(1L, 4L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_A",
      "IK_B",
      "IK_C"
    ),
    score_weighted_chemo = c(0.98, 0.84, 0.84, 0.84),
    candidate_score_pseudo_initial = c(0.9, 0.8, 0.8, 0.8)
  )

  # max_per_score = 5 so F2 would not be sampled on size alone; the anchor
  # must still collapse its tie to IK_A.
  out <- sample_candidates_per_group(df = df, max_per_score = 5L, seed = 42L)

  kept <- out$df |>
    tidytable::arrange(feature_id) |>
    tidytable::select(
      feature_id,
      candidate_structure_inchikey_connectivity_layer
    )
  expect_equal(nrow(kept), 2L)
  expect_equal(
    kept$candidate_structure_inchikey_connectivity_layer,
    c("IK_A", "IK_A")
  )
  expect_true(any(grepl(
    "sibling feature",
    out$annotation_notes$annotation_note
  )))
})

test_that("sample_candidates_per_group handles malformed adduct strings", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1"),
    mz = c(145.03, 145.03, 145.03),
    candidate_adduct = c("[M+H]+", "not_a_valid_adduct", "not_a_valid_adduct"),
    rank_final = c(1L, 1L, 1L),
    candidate_structure_inchikey_connectivity_layer = c("IK_A", "IK_B", "IK_C"),
    score_weighted_chemo = c(0.95, 0.8, 0.8),
    candidate_score_pseudo_initial = c(0.9, 0.7, 0.7)
  )

  out <- suppressMessages(suppressWarnings(
    sample_candidates_per_group(df = df, max_per_score = 1L, seed = 42L)
  ))

  tied <- out$df |>
    tidytable::filter(candidate_adduct == "not_a_valid_adduct")

  expect_equal(nrow(tied), 1L)
  expect_false(
    ".candidate_M" %in% names(out$df)
  )
})

#' Two features with four candidates each and distinct, high-evidence scores.
#' Per feature, candidates 1..4 score 0.80, 0.95, 0.85 and 0.90.
#' @keywords internal
make_ranked_clean_chemo_fixture <- function() {
  fixture <- make_clean_chemo_fixture(n_features = 2, n_candidates = 4)
  scores <- rep(c(0.80, 0.95, 0.85, 0.90), 2)
  fixture$annot_table_wei_chemo <- fixture$annot_table_wei_chemo |>
    tidytable::mutate(
      score_weighted_chemo = scores,
      candidate_score_pseudo_initial = scores,
      score_biological = 0.9,
      score_chemical = 0.9,
      candidate_score_similarity = NA_real_
    )
  fixture
}

run_clean_chemo_fixture <- function(
  fixture,
  annot = fixture$annot_table_wei_chemo,
  candidates_final = 2,
  high_evidence = FALSE,
  ...
) {
  clean_chemo(
    annot_table_wei_chemo = annot,
    components_table = fixture$components_table,
    features_table = fixture$features_table,
    structure_organism_pairs_table = fixture$structure_organism_pairs_table,
    candidates_final = candidates_final,
    best_percentile = 0,
    minimal_ms1_bio = 0,
    minimal_ms1_chemo = 0,
    minimal_ms1_condition = "OR",
    compounds_names = TRUE,
    high_evidence = high_evidence,
    remove_ties = FALSE,
    summarize = FALSE,
    ...
  )
}

ik_by_feature <- function(df) {
  split(df$candidate_structure_inchikey_connectivity_layer, df$feature_id)
}

test_that("clean_chemo returns an empty annotation table unchanged", {
  fixture <- make_ranked_clean_chemo_fixture()
  empty <- fixture$annot_table_wei_chemo[0L, ]

  result <- run_clean_chemo_fixture(fixture, annot = empty)

  expect_identical(result, empty)
})

test_that("clean_chemo rejects a non-data-frame structure-organism table", {
  fixture <- make_ranked_clean_chemo_fixture()
  fixture$structure_organism_pairs_table <- "not a table"

  expect_error(
    run_clean_chemo_fixture(fixture),
    "structure_organism_pairs_table must be a data frame",
    class = "tima_validation_error"
  )
})

test_that("clean_chemo keeps the best-ranked candidates from shuffled input", {
  fixture <- make_ranked_clean_chemo_fixture()
  shuffled <- fixture$annot_table_wei_chemo[c(8, 3, 1, 6, 2, 7, 4, 5), ]

  result <- run_clean_chemo_fixture(fixture, annot = shuffled)

  # Best two per feature: candidates 2 (0.95) and 4 (0.90)
  expect_equal(
    ik_by_feature(result$filtered),
    list(
      F001 = c("AAAAA000000002", "AAAAA000000004"),
      F002 = c("AAAAA000000006", "AAAAA000000008")
    )
  )
  expect_equal(result$filtered$rank_final, c(1L, 2L, 1L, 2L))
  # The full tier keeps every candidate, best first
  expect_equal(
    ik_by_feature(result$full)$F001,
    c("AAAAA000000002", "AAAAA000000004", "AAAAA000000003", "AAAAA000000001")
  )
})

test_that("filtered tier selects by rank_final even if upstream is unsorted", {
  fixture <- make_ranked_clean_chemo_fixture()
  real_prepare <- prepare_ranked_candidates
  local_mocked_bindings(
    prepare_ranked_candidates = function(...) {
      out <- real_prepare(...)
      # Worst candidates first: taking the first rows would pick ranks 4, 3
      out$df_percentile <- out$df_percentile |>
        tidytable::arrange(feature_id, tidytable::desc(rank_final))
      out
    }
  )

  result <- run_clean_chemo_fixture(fixture)

  expect_equal(
    ik_by_feature(result$filtered),
    list(
      F001 = c("AAAAA000000002", "AAAAA000000004"),
      F002 = c("AAAAA000000006", "AAAAA000000008")
    )
  )
})

test_that("filtered tier caps tied candidates at candidates_final", {
  fixture <- make_ranked_clean_chemo_fixture()
  annot <- fixture$annot_table_wei_chemo |>
    tidytable::mutate(
      score_weighted_chemo = tidytable::if_else(
        feature_id == "F001",
        0.9,
        score_weighted_chemo
      ),
      candidate_score_pseudo_initial = score_weighted_chemo
    )

  result <- run_clean_chemo_fixture(fixture, annot = annot)

  f001 <- result$filtered[result$filtered$feature_id == "F001", ]
  # Four candidates share rank 1, but only two are kept
  expect_equal(f001$rank_final, c(1L, 1L))
  expect_equal(sum(result$full$feature_id == "F001"), 4L)
})

test_that("clean_chemo samples tied candidates down to max_per_score", {
  fixture <- make_clean_chemo_fixture(n_features = 1, n_candidates = 6)
  fixture$annot_table_wei_chemo <- fixture$annot_table_wei_chemo |>
    tidytable::mutate(
      candidate_adduct = "[M+H]+",
      score_weighted_chemo = 0.9,
      candidate_score_pseudo_initial = 0.9,
      score_biological = 0.9,
      score_chemical = 0.9,
      candidate_score_similarity = NA_real_
    )

  result <- run_clean_chemo_fixture(
    fixture,
    candidates_final = 10,
    max_per_score = 2L,
    enforce_cluster_consensus = FALSE
  )

  # Six tied candidates on the same adduct: only two survive, flagged
  expect_equal(nrow(result$full), 2L)
  expect_equal(result$full$rank_final, c(1L, 1L))
  expect_equal(
    result$full$annotation_note,
    rep("Sampled 2 of 6 tied candidates", 2L)
  )
  expect_equal(
    result$filtered$annotation_note,
    rep("Sampled 2 of 6 tied candidates", 2L)
  )
})

test_that("high_evidence drops low-evidence candidates from the full tier", {
  fixture <- make_ranked_clean_chemo_fixture()
  weak <- "AAAAA000000001"
  annot <- fixture$annot_table_wei_chemo |>
    tidytable::mutate(
      is_weak = candidate_structure_inchikey_connectivity_layer == weak,
      score_biological = tidytable::if_else(is_weak, 0.1, score_biological),
      candidate_score_pseudo_initial = tidytable::if_else(
        is_weak,
        0.1,
        candidate_score_pseudo_initial
      ),
      score_weighted_chemo = tidytable::if_else(
        is_weak,
        0.1,
        score_weighted_chemo
      )
    ) |>
    tidytable::select(-is_weak)

  lenient <- run_clean_chemo_fixture(
    fixture,
    annot = annot,
    candidates_final = 4
  )
  strict <- run_clean_chemo_fixture(
    fixture,
    annot = annot,
    candidates_final = 4,
    high_evidence = TRUE
  )

  full_iks <- function(x) x$full$candidate_structure_inchikey_connectivity_layer
  filt_iks <- function(x) {
    x$filtered$candidate_structure_inchikey_connectivity_layer
  }
  expect_true(weak %in% full_iks(lenient))
  expect_false(weak %in% full_iks(strict))
  expect_length(full_iks(strict), 7L)
  # The filtered tier is always high-evidence, whatever the flag
  expect_false(weak %in% filt_iks(lenient))
  expect_identical(filt_iks(lenient), filt_iks(strict))
})

test_that("clean_chemo adds xref ids to the filtered and full tiers", {
  fixture <- make_ranked_clean_chemo_fixture()
  xrefs <- tidytable::tidytable(
    inchikey = c("AAAAA000000002", "AAAAA000000003", "ZZZZZZZZZZZZZZ"),
    prefix = "pubchem",
    id = c("111", "333", "999")
  )

  result <- run_clean_chemo_fixture(fixture, xrefs_table = xrefs)

  ids <- function(df) {
    stats::setNames(
      df$candidate_structure_id_pubchem,
      df$candidate_structure_inchikey_connectivity_layer
    )
  }
  # Candidate 3 (0.85) is outside the top two, so only the full tier has it
  expect_equal(ids(result$filtered)[["AAAAA000000002"]], "111")
  expect_false("AAAAA000000003" %in% names(ids(result$filtered)))
  expect_equal(ids(result$full)[["AAAAA000000003"]], "333")
  expect_true(is.na(ids(result$full)[["AAAAA000000004"]]))
  expect_false("999" %in% result$full$candidate_structure_id_pubchem)
})

# Annotation notes helpers ----

test_that(".restore_annotation_notes fills missing notes from the lookup", {
  results <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2", "IK1"),
    rank_final = c(1L, 2L, 1L),
    annotation_note = c(NA, "kept note", NA)
  )
  lookup <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2"),
    rank_final = c(1L, 2L),
    annotation_note = c("from lookup", "ignored lookup note")
  )

  out <- .restore_annotation_notes(results, lookup)

  # Existing notes win; unmatched rows stay NA; no helper column leaks
  expect_equal(out$annotation_note, c("from lookup", "kept note", NA))
  expect_equal(names(out), names(results))
})

test_that(".restore_annotation_notes adds the note column when absent", {
  results <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    rank_final = c(1L, 1L)
  )
  lookup <- tidytable::tidytable(
    feature_id = "F2",
    candidate_adduct = "[M+H]+",
    rank_final = 1L,
    annotation_note = "Sampled 2 of 5 tied candidates"
  )

  out <- .restore_annotation_notes(results, lookup)

  # Joined on the shared keys only (candidate_adduct is not in results)
  expect_equal(out$annotation_note, c(NA, "Sampled 2 of 5 tied candidates"))
  expect_false("annotation_note_lookup" %in% names(out))
})

test_that(".restore_annotation_notes leaves results alone without join keys", {
  results <- tidytable::tidytable(other = 1:2)
  lookup <- tidytable::tidytable(feature_id = "F1", annotation_note = "x")

  expect_identical(.restore_annotation_notes(results, lookup), results)
  expect_identical(
    .restore_annotation_notes(results, tidytable::tidytable()),
    results
  )
})

test_that("retain_promoted_rank1_in_filtered keeps only rank 1 when promoted", {
  df_filtered <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1", "F2", "F2"),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK1",
      "IK2",
      "IK3",
      "IK1",
      "IK4"
    ),
    rank_final = c(1L, 2L, 1L, 1L, 2L)
  )
  lookup <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F2"),
    annotation_note = c(
      "Promoted to rank 1: anchor IK1 from feature F9",
      NA,
      "Sampled 2 of 4 tied candidates"
    )
  )

  out <- retain_promoted_rank1_in_filtered(df_filtered, lookup)

  # F1 was promoted: its rank-2 row goes. F2 was not: untouched.
  expect_equal(
    paste(out$feature_id, out$candidate_structure_inchikey_connectivity_layer),
    c("F1 IK1", "F1 IK3", "F2 IK1", "F2 IK4")
  )
})

test_that("retain_promoted_rank1_in_filtered ignores notes that only mention promotion", {
  df_filtered <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    rank_final = c(1L, 2L)
  )
  # The gate matches notes that start with the promotion marker
  lookup <- tidytable::tidytable(
    feature_id = "F1",
    annotation_note = "Not promoted to rank 1: tie"
  )

  expect_identical(
    retain_promoted_rank1_in_filtered(df_filtered, lookup),
    df_filtered
  )
  expect_identical(
    retain_promoted_rank1_in_filtered(df_filtered, NULL),
    df_filtered
  )
})

test_that("retain_promoted_rank1_in_filtered keeps surviving alternatives when promoted rank 1 failed", {
  df_filtered <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c("IK_TRUE", "IK_OTHER"),
    rank_final = c(151L, 1L)
  )
  lookup <- tidytable::tidytable(
    feature_id = "F1",
    annotation_note = "Promoted to rank 1: cross-RT duplicate InChIKey IK_TRUE assigned to feature F9"
  )
  out <- retain_promoted_rank1_in_filtered(df_filtered, lookup)
  expect_identical(out$feature_id, c("F1", "F2"))
  expect_identical(
    out$candidate_structure_inchikey_connectivity_layer,
    c("IK_TRUE", "IK_OTHER")
  )
})

test_that("coerce_score_columns and remove_compound_names preserve tidytable semantics", {
  df_chr <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    score_biological = c("0.5", "0.5", NA_character_),
    score_weighted_chemo = c(0.8, 0.4, 0.9)
  )
  coerced <- coerce_score_columns(df_chr)
  expect_equal(coerced$score_biological, c(0.5, 0.5, NA_real_))
  expect_equal(coerced$score_weighted_chemo, c(0.8, 0.4, 0.9))
  expect_identical(coerce_score_columns(coerced), coerced)

  res_list <- list(
    mini = tidytable::tidytable(
      feature_id = "F1",
      candidate_structure_name = "Quercetin"
    ),
    filtered = tidytable::tidytable(
      feature_id = "F1",
      candidate_structure_name = "Quercetin",
      score_final = 0.9
    ),
    full = data.frame(
      feature_id = "F1",
      candidate_structure_name = "Quercetin",
      stringsAsFactors = FALSE
    )
  )
  stripped <- remove_compound_names(res_list, compounds_names = FALSE)
  expect_false("candidate_structure_name" %in% names(stripped$mini))
  expect_false("candidate_structure_name" %in% names(stripped$filtered))
  expect_false("candidate_structure_name" %in% names(stripped$full))

  # filter_ms1_annotations does not treat 0.00 similarity as positive MS2 support
  df_ms1_zero <- tidytable::tidytable(
    feature_id = c("F_ZERO_LOW_BIO", "F_POS_LOW_BIO", "F_NA_HIGH_BIO"),
    score_biological = c(0.1, 0.1, 0.8),
    score_chemical = c(0.1, 0.1, 0.1),
    candidate_score_similarity = c(0.0, 0.5, NA_real_),
    candidate_count_similarity_peaks_matched = c(0L, 3L, NA_integer_)
  )
  filtered_ms1 <- filter_ms1_annotations(
    annot_table_wei_chemo = df_ms1_zero,
    minimal_ms1_bio = 0.5,
    minimal_ms1_chemo = 0.5,
    minimal_ms1_condition = "OR"
  )
  expect_identical(
    filtered_ms1$feature_id,
    c("F_POS_LOW_BIO", "F_NA_HIGH_BIO")
  )
})

test_that(".slice_top_n_by_feature does not depend on input row order", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1"),
    candidate_structure_inchikey_connectivity_layer = c("C", "A", "B"),
    rank_final = c(1L, 1L, 1L)
  )
  pick <- function(d) {
    .slice_top_n_by_feature(
      d,
      n_keep = 2L
    )$candidate_structure_inchikey_connectivity_layer
  }
  expect_identical(pick(df), c("A", "B"))
  expect_identical(pick(df[c(2L, 3L, 1L), ]), c("A", "B"))
  expect_identical(pick(df[c(3L, 1L, 2L), ]), c("A", "B"))
})

test_that("sample_candidates_per_group restores absent RNG seed and breaks ties by full inchikey", {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_seed <- if (had_seed) {
    get(".Random.seed", envir = globalenv(), inherits = FALSE)
  } else {
    NULL
  }
  on.exit(
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    },
    add = TRUE
  )

  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    rm(".Random.seed", envir = globalenv())
  }
  df <- tidytable::tidytable(
    feature_id = rep("F1", 4L),
    candidate_adduct = rep("[M+H]+", 4L),
    rank_final = rep(1L, 4L),
    candidate_structure_inchikey = c("IK_D", "IK_B", "IK_A", "IK_C")
  )
  out1 <- sample_candidates_per_group(df = df, max_per_score = 2L, seed = 42L)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  out2 <- sample_candidates_per_group(df = df, max_per_score = 2L, seed = 42L)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  expect_identical(
    out1$df$candidate_structure_inchikey,
    c("IK_A", "IK_B")
  )
  expect_identical(
    out2$df$candidate_structure_inchikey,
    out1$df$candidate_structure_inchikey
  )
})
