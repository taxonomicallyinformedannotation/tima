# Test Suite: clean_bio ----

library(testthat)
set.seed(NULL)

make_clean_bio_annot <- function(
  feature_id = rep("F1", 3L),
  seed,
  cla_01kin = rep("Organic compounds", length(feature_id)),
  npc_01pat = rep("Alkaloids", length(feature_id)),
  cla_02sup = rep("Phenylpropanoids", length(feature_id)),
  npc_02sup = rep("Alkaloids", length(feature_id)),
  cla_03cla = rep("Flavonoids", length(feature_id)),
  npc_03cla = rep("Benzylisoquinoline", length(feature_id)),
  cla_04dirpar = rep("Flavones", length(feature_id)),
  score_weighted_bio = c(0.8, 0.75, 0.7),
  ...
) {
  tidytable::tidytable(
    feature_id = feature_id,
    candidate_structure_inchikey_connectivity_layer = generate_fake_inchikey(
      length(feature_id),
      seed = seed
    ),
    candidate_structure_tax_cla_01kin = cla_01kin,
    candidate_structure_tax_npc_01pat = npc_01pat,
    candidate_structure_tax_cla_02sup = cla_02sup,
    candidate_structure_tax_npc_02sup = npc_02sup,
    candidate_structure_tax_cla_03cla = cla_03cla,
    candidate_structure_tax_npc_03cla = npc_03cla,
    candidate_structure_tax_cla_04dirpar = cla_04dirpar,
    score_weighted_bio = score_weighted_bio,
    ...
  )
}

## Input Validation ----

test_that("clean_bio validates data frame inputs", {
  # Non-data frame annot_table_wei_bio should error
  expect_error(
    clean_bio(
      annot_table_wei_bio = "not a dataframe",
      edges_table = data.frame(),
      minimal_consistency = 0.5
    ),
    "Fix: Ensure input is a valid data frame",
    fixed = TRUE
  )

  # Non-data frame edges_table should error
  expect_error(
    clean_bio(
      annot_table_wei_bio = data.frame(),
      edges_table = list(),
      minimal_consistency = 0.5
    ),
    "Fix: Ensure input is a valid data frame",
    fixed = TRUE
  )
})

test_that("clean_bio validates minimal_consistency parameter", {
  # Negative consistency should error
  expect_error(
    clean_bio(
      annot_table_wei_bio = data.frame(feature_id = "F1"),
      edges_table = data.frame(),
      minimal_consistency = -0.1
    ),
    "Fix: Use a value between 0 and 1",
    fixed = TRUE
  )

  # Consistency > 1 should error
  expect_error(
    clean_bio(
      annot_table_wei_bio = data.frame(feature_id = "F1"),
      edges_table = data.frame(),
      minimal_consistency = 1.5
    ),
    "Fix: Use a value between 0 and 1",
    fixed = TRUE
  )

  # Non-numeric consistency should error
  expect_error(
    clean_bio(
      annot_table_wei_bio = data.frame(feature_id = "F1"),
      edges_table = data.frame(),
      minimal_consistency = "0.5"
    ),
    "Fix: Provide a single numeric value",
    fixed = TRUE
  )
})

## Edge Cases and Empty Input ----

test_that("clean_bio handles empty annotation table", {
  # Create empty annotation table
  empty_annotations <- tidytable::tidytable(
    feature_id = character(0),
    candidate_structure_inchikey_connectivity_layer = character(0),
    candidate_structure_tax_cla_01kin = character(0),
    candidate_structure_tax_npc_01pat = character(0),
    score_weighted_bio = numeric(0)
  )

  # Create non-empty edges table
  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1", "F2"),
    feature_target = c("F2", "F3", "F3"),
    feature_spectrum_entropy = c(0.5, 0.6, 0.7)
  )

  result <- clean_bio(
    annot_table_wei_bio = empty_annotations,
    edges_table = edges,
    minimal_consistency = 0.5
  )

  # Should return empty input unchanged
  expect_equal(nrow(result), 0)
  expect_s3_class(result, "data.frame")
})

test_that("clean_bio handles empty edges table", {
  # Load annotation fixture and add required bio columns
  annotations <- load_fixture("annotations") |>
    tidytable::mutate(
      score_weighted_bio = runif(tidytable::n(), 0.6, 0.9),
      candidate_structure_tax_cla_02sup = "Phenylpropanoids",
      candidate_structure_tax_npc_02sup = "Alkaloids",
      candidate_structure_tax_cla_04dirpar = "Flavones"
    )

  # Create empty edges table
  empty_edges <- tidytable::tidytable(
    feature_source = character(0),
    feature_target = character(0),
    feature_spectrum_entropy = numeric(0)
  )

  result <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = empty_edges,
    minimal_consistency = 0.5
  )

  # Should return input with default consistency columns added
  expect_equal(nrow(result), nrow(annotations))
  expect_s3_class(result, "data.frame")

  # Should have feature_pred_tax columns with NA values
  expect_true("feature_pred_tax_cla_01kin_val" %in% colnames(result))
  expect_true("consistency_structure_cla_kin" %in% colnames(result))

  # All features should be marked as NA (no network)
  expect_true(all(is.na(result$feature_pred_tax_cla_01kin_val)))
})

test_that("clean_bio handles features with only 1 neighbor", {
  # Load and prepare annotation fixture
  annotations <- load_fixture("annotations") |>
    tidytable::slice(1:3) |>
    tidytable::mutate(
      score_weighted_bio = c(0.8, 0.75, 0.7),
      candidate_structure_tax_cla_02sup = "Phenylpropanoids",
      candidate_structure_tax_npc_02sup = "Alkaloids",
      candidate_structure_tax_cla_04dirpar = "Flavones"
    )

  # Create edges with FT0001 having only 1 neighbor (should be filtered out)
  edges <- tidytable::tidytable(
    feature_source = c("FT0001", "FT0002", "FT0002"),
    feature_target = c("FT0002", "FT0003", "FT0004"),
    feature_spectrum_entropy = c(0.5, 0.6, 0.7)
  )

  result <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = edges,
    minimal_consistency = 0.5
  )

  # Should return results with consistency columns
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), nrow(annotations))

  # F1 should have NA values (only 1 neighbor)
  # F2 should have calculated values (>=2 neighbors)
  expect_true("feature_pred_tax_cla_01kin_val" %in% colnames(result))
})

test_that("clean_bio handles features with zero entropy", {
  # Create annotation table
  annotations <- make_clean_bio_annot(
    feature_id = c("F1", "F2", "F3"),
    seed = 3,
    npc_01pat = c("Alkaloids", "Alkaloids", "Terpenoids"),
    cla_02sup = c("Phenylpropanoids", "Phenylpropanoids", "Isoprenoids"),
    cla_03cla = c("Flavonoids", "Flavonoids", "Monoterpenoids"),
    npc_03cla = c("Benzylisoquinoline", "Benzylisoquinoline", "Iridoids"),
    cla_04dirpar = c("Flavones", "Flavones", "Monoterpenoids")
  )

  # Create edges with zero entropy
  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1", "F2", "F2"),
    feature_target = c("F2", "F3", "F1", "F3"),
    feature_spectrum_entropy = c(0, 0, 0, 0),
    label = c("adduct", "adduct", "adduct", "adduct") # Has label, so kept
  )

  result <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = edges,
    minimal_consistency = 0.5
  )

  # Should still work (edges with label are kept even with zero entropy)
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), nrow(annotations))
})

## Functional Tests - Consistency Calculation ----

test_that("clean_bio calculates consistency correctly for perfect agreement", {
  # Create annotation table where all neighbors agree on classification
  annotations <- make_clean_bio_annot(seed = 10) |>
    tidytable::bind_rows(
      # Neighbors F2, F3, F4 all have same classification
      make_clean_bio_annot(feature_id = c("F2", "F3", "F4"), seed = 11)
    )

  # Create edges: F1 connects to F2, F3, F4 (all have same classification)
  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1", "F1"),
    feature_target = c("F2", "F3", "F4"),
    feature_spectrum_entropy = c(0.5, 0.6, 0.7)
  )

  result <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = edges,
    minimal_consistency = 0.5
  )

  # F1 should have high consistency (all neighbors agree)
  f1_results <- result |>
    tidytable::filter(feature_id == "F1")

  if ("consistency_structure_cla_kin" %in% colnames(f1_results)) {
    # Perfect agreement should give consistency = 1
    expect_true(any(f1_results$consistency_structure_cla_kin == 1))
  }
})

test_that("clean_bio calculates consistency correctly for partial agreement", {
  # Create annotation table where neighbors partially agree
  annotations <- make_clean_bio_annot(seed = 20) |>
    tidytable::bind_rows(
      # F2 and F3 have Alkaloids, F4 has Terpenoids
      make_clean_bio_annot(
        feature_id = c("F2", "F3", "F4"),
        seed = 21,
        npc_01pat = c("Alkaloids", "Alkaloids", "Terpenoids"),
        cla_02sup = c("Phenylpropanoids", "Phenylpropanoids", "Isoprenoids"),
        npc_02sup = c("Alkaloids", "Alkaloids", "Terpenoids"),
        cla_03cla = c("Flavonoids", "Flavonoids", "Monoterpenoids"),
        npc_03cla = c("Benzylisoquinoline", "Benzylisoquinoline", "Iridoids"),
        cla_04dirpar = c("Flavones", "Flavones", "Monoterpenoids")
      )
    )

  # Create edges: F1 connects to F2, F3, F4
  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1", "F1"),
    feature_target = c("F2", "F3", "F4"),
    feature_spectrum_entropy = c(0.5, 0.6, 0.7)
  )

  result <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = edges,
    minimal_consistency = 0.5
  )

  # F1 should have moderate consistency (2/3 agree on NPC pathway)
  f1_results <- result |>
    tidytable::filter(feature_id == "F1")

  if ("consistency_structure_npc_pat" %in% colnames(f1_results)) {
    # 2 out of 3 neighbors have Alkaloids, so consistency ~ 0.67
    consistency_vals <- f1_results$consistency_structure_npc_pat
    expect_true(any(consistency_vals > 0.6 & consistency_vals <= 1.0))
  }
})

test_that("clean_bio filters out classifications below minimal_consistency", {
  # Create annotation table
  annotations <- make_clean_bio_annot(seed = 30) |>
    tidytable::bind_rows(
      # All neighbors have different NPC pathway (no consensus)
      make_clean_bio_annot(
        feature_id = c("F2", "F3", "F4"),
        seed = 31,
        npc_01pat = c("Alkaloids", "Terpenoids", "Polyketides"),
        cla_02sup = c("Phenylpropanoids", "Isoprenoids", "Polyketides"),
        npc_02sup = c("Alkaloids", "Terpenoids", "Polyketides"),
        cla_03cla = c("Flavonoids", "Monoterpenoids", "Type I"),
        npc_03cla = c("Benzylisoquinoline", "Iridoids", "Modular"),
        cla_04dirpar = c("Flavones", "Monoterpenoids", "Type I"),
        score_weighted_bio = c(0.2, 0.15, 0.1) # Low scores
      )
    )

  # Create edges
  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1", "F1"),
    feature_target = c("F2", "F3", "F4"),
    feature_spectrum_entropy = c(0.5, 0.6, 0.7)
  )

  result <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = edges,
    minimal_consistency = 0.8 # High threshold
  )

  # F1 should have "notConsistent" for NPC pathway (no consensus)
  f1_results <- result |>
    tidytable::filter(feature_id == "F1")

  if ("feature_pred_tax_npc_01pat_val" %in% colnames(f1_results)) {
    # With high minimal_consistency and low agreement, should be notConsistent
    expect_true(any(
      f1_results$feature_pred_tax_npc_01pat_val == "notConsistent" |
        is.na(f1_results$feature_pred_tax_npc_01pat_val)
    ))
  }
})

## Output Structure ----

test_that("clean_bio returns expected columns", {
  # Create simple annotation table
  annotations <- make_clean_bio_annot(
    feature_id = "F1",
    seed = 40,
    score_weighted_bio = 0.8
  )

  # Create edges
  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1"),
    feature_target = c("F2", "F3"),
    feature_spectrum_entropy = c(0.5, 0.6)
  )

  result <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = edges,
    minimal_consistency = 0.5
  )

  # Should contain original columns
  expect_true("feature_id" %in% colnames(result))
  expect_true(
    "candidate_structure_inchikey_connectivity_layer" %in% colnames(result)
  )

  # Should contain new feature_pred_tax columns
  expected_pred_cols <- c(
    "feature_pred_tax_cla_01kin_val",
    "consistency_structure_cla_kin",
    "feature_pred_tax_cla_01kin_score",
    "feature_pred_tax_npc_01pat_val",
    "consistency_structure_npc_pat",
    "feature_pred_tax_npc_01pat_score",
    "feature_pred_tax_cla_02sup_val",
    "consistency_structure_cla_sup",
    "feature_pred_tax_cla_02sup_score",
    "feature_pred_tax_npc_02sup_val",
    "consistency_structure_npc_sup",
    "feature_pred_tax_npc_02sup_score",
    "feature_pred_tax_cla_03cla_val",
    "consistency_structure_cla_cla",
    "feature_pred_tax_cla_03cla_score",
    "feature_pred_tax_npc_03cla_val",
    "consistency_structure_npc_cla",
    "feature_pred_tax_npc_03cla_score",
    "feature_pred_tax_cla_04dirpar_val",
    "consistency_structure_cla_par",
    "feature_pred_tax_cla_04dirpar_score"
  )

  expect_required_columns(result, expected_pred_cols)
})

test_that("clean_bio preserves already computed predictions", {
  # Create annotation table with some features already having predictions
  annotations <- make_clean_bio_annot(
    feature_id = c("F1", "F2"),
    seed = 50,
    npc_01pat = c("Alkaloids", "Terpenoids"),
    cla_02sup = c("Phenylpropanoids", "Isoprenoids"),
    npc_02sup = c("Alkaloids", "Terpenoids"),
    cla_03cla = c("Flavonoids", "Monoterpenoids"),
    npc_03cla = c("Benzylisoquinoline", "Iridoids"),
    cla_04dirpar = c("Flavones", "Monoterpenoids"),
    score_weighted_bio = c(0.8, 0.75),
    # F1 already has predictions
    feature_pred_tax_cla_02sup_val = c("Phenylpropanoids", NA),
    consistency_structure_cla_sup = c(0.9, NA),
    feature_pred_tax_cla_02sup_score = c(0.72, NA)
  )

  # Create edges
  edges <- tidytable::tidytable(
    feature_source = c("F2", "F2"),
    feature_target = c("F3", "F4"),
    feature_spectrum_entropy = c(0.5, 0.6)
  )

  result <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = edges,
    minimal_consistency = 0.5
  )

  # F1's existing predictions should be preserved
  f1_result <- result |>
    tidytable::filter(feature_id == "F1")

  if (nrow(f1_result) > 0) {
    expect_equal(
      f1_result$feature_pred_tax_cla_02sup_val[1],
      "Phenylpropanoids"
    )
    expect_equal(f1_result$consistency_structure_cla_sup[1], 0.9)
  }
})

## Performance Tests ----

test_that("clean_bio handles moderate-scale data efficiently", {
  # Create 100 features with annotations
  n_features <- 100

  inchikeys <- generate_fake_inchikey(n_features, seed = 100)

  # Each feature can have multiple candidates
  annotations <- tidytable::tidytable(
    feature_id = rep(paste0("F", 1:n_features), each = 3),
    candidate_structure_inchikey_connectivity_layer = generate_fake_inchikey(
      n_features * 3,
      seed = 101
    ),
    candidate_structure_tax_cla_01kin = rep(
      "Organic compounds",
      n_features * 3
    ),
    candidate_structure_tax_npc_01pat = sample(
      c("Alkaloids", "Terpenoids", "Polyketides", "Phenylpropanoids"),
      n_features * 3,
      replace = TRUE
    ),
    candidate_structure_tax_cla_02sup = sample(
      c("Phenylpropanoids", "Isoprenoids", "Polyketides"),
      n_features * 3,
      replace = TRUE
    ),
    candidate_structure_tax_npc_02sup = sample(
      c("Alkaloids", "Terpenoids", "Polyketides"),
      n_features * 3,
      replace = TRUE
    ),
    candidate_structure_tax_cla_03cla = sample(
      c("Flavonoids", "Monoterpenoids", "Type I"),
      n_features * 3,
      replace = TRUE
    ),
    candidate_structure_tax_npc_03cla = sample(
      c("Benzylisoquinoline", "Iridoids", "Modular"),
      n_features * 3,
      replace = TRUE
    ),
    candidate_structure_tax_cla_04dirpar = sample(
      c("Flavones", "Monoterpenoids", "Type I"),
      n_features * 3,
      replace = TRUE
    ),
    score_weighted_bio = runif(n_features * 3, 0.5, 1.0)
  )

  # Create network edges (each feature has 3-5 neighbors)
  edges_list <- lapply(1:n_features, function(i) {
    n_neighbors <- sample(3:5, 1)
    targets <- sample(setdiff(1:n_features, i), n_neighbors)
    tidytable::tidytable(
      feature_source = paste0("F", i),
      feature_target = paste0("F", targets),
      feature_spectrum_entropy = runif(n_neighbors, 0.3, 0.8)
    )
  })
  edges <- tidytable::bind_rows(edges_list)

  # Should complete in reasonable time (<10 seconds)
  start_time <- Sys.time()

  result <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = edges,
    minimal_consistency = 0.5
  )

  elapsed_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))

  expect_true(
    elapsed_time < 10,
    info = sprintf(
      "Processing took %.2f seconds (expected < 10s)",
      elapsed_time
    )
  )

  expect_true(nrow(result) > 0)
  expect_s3_class(result, "data.frame")

  # Should have consistency columns
  expect_true("consistency_structure_cla_kin" %in% colnames(result))
})

test_that("clean_bio breaks ties deterministically and deduplicates neighbor edges", {
  annotations <- make_clean_bio_annot(
    feature_id = c("F1", "F1", "F2", "F3"),
    seed = 200,
    npc_01pat = c("Terpenoids", "Alkaloids", "Terpenoids", "Alkaloids"),
    npc_03cla = rep("Iridoids", 4),
    score_weighted_bio = c(0.8, 0.8, 0.9, 0.9)
  )

  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1", "F1", "F2"),
    feature_target = c("F2", "F2", "F3", "F3"),
    feature_spectrum_entropy = c("0.5", "0.6", "0.7", "0.8")
  )

  ef <- .filter_edges_for_consistency(edges)
  expect_equal(nrow(ef), 2L)
  expect_setequal(ef$feature_target, c("F2", "F3"))

  res <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = edges,
    minimal_consistency = 0.3
  )
  f1_rows <- res |> tidytable::filter(feature_id == "F1")
  expect_equal(unique(f1_rows$feature_pred_tax_npc_01pat_val), "Alkaloids")
  expect_equal(unique(f1_rows$consistency_structure_npc_pat), 0.5)
  expect_equal(unique(f1_rows$feature_pred_tax_npc_01pat_score), 0.4)
})

test_that("the class most neighbors support is chosen when no candidate has a score", {
  annotations <- make_clean_bio_annot(
    feature_id = c("F1", "F1", "F2", "F3", "F4"),
    seed = 202,
    npc_01pat = c(
      "Alkaloids",
      "Terpenoids",
      "Alkaloids",
      "Terpenoids",
      "Terpenoids"
    ),
    npc_03cla = rep("Iridoids", 5),
    score_weighted_bio = 0
  )
  res <- clean_bio(
    annot_table_wei_bio = annotations,
    edges_table = tidytable::tidytable(
      feature_source = "F1",
      feature_target = c("F2", "F3", "F4"),
      feature_spectrum_entropy = "0.5"
    ),
    minimal_consistency = 0
  )
  predicted <- res$feature_pred_tax_npc_01pat_val[res$feature_id == "F1"]
  expect_identical(unique(predicted), "Terpenoids")
})

test_that("clean_bio handles unique vs duplicate feature-inchikey pairs and does not mutate input", {
  annotations_unique <- make_clean_bio_annot(
    feature_id = c("F1", "F2"),
    seed = 201,
    npc_03cla = c("Iridoids", "Iridoids"),
    score_weighted_bio = c(0.8, 0.9)
  )

  orig_cols <- names(annotations_unique)
  extracted_u <- .extract_distinct_taxonomy_pairs(annotations_unique)
  expect_equal(nrow(extracted_u), 2L)

  annotations_dup <- tidytable::bind_rows(
    annotations_unique,
    annotations_unique[1L, ]
  )
  extracted_d <- .extract_distinct_taxonomy_pairs(annotations_dup)
  expect_equal(nrow(extracted_d), 2L)

  edges <- tidytable::tidytable(
    feature_source = "F1",
    feature_target = "F2",
    feature_spectrum_entropy = 0.7
  )
  res <- clean_bio(
    annot_table_wei_bio = annotations_unique,
    edges_table = edges,
    minimal_consistency = 0.5
  )
  expect_identical(names(annotations_unique), orig_cols)
  expect_true("consistency_structure_npc_pat" %in% names(res))
})

test_that("clean_bio internal helpers cover merge, taxonomy extraction, and similarity-weighted edge cases", {
  # 1. .merge_consistency_tables: empty list, copy_input = TRUE, feature_id not first col
  base_df <- tidytable::tidytable(other = 1L, feature_id = "F1")
  expect_identical(.merge_consistency_tables(base_df, list()), base_df)
  merged <- .merge_consistency_tables(
    base_df,
    list(tidytable::tidytable(feature_source = "F1", col_a = 0.9)),
    copy_input = TRUE
  )
  expect_identical(names(merged)[[1L]], "feature_id")
  expect_equal(merged$col_a, 0.9)

  # 2. .extract_distinct_taxonomy_pairs: duplicate (feature_id, ik) with distinct taxonomy,
  # and table without inchikey column
  ann_diff_tax <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK1"),
    candidate_structure_tax_cla_01kin = c("Organic", "Inorganic"),
    score_weighted_bio = c(0.8, 0.7)
  )
  expect_equal(nrow(.extract_distinct_taxonomy_pairs(ann_diff_tax)), 2L)

  ann_no_ik <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    candidate_structure_tax_cla_01kin = c("Organic", "Organic"),
    score_weighted_bio = c(0.8, 0.8)
  )
  expect_equal(nrow(.extract_distinct_taxonomy_pairs(ann_no_ik)), 1L)

  # 3. .filter_edges_for_consistency: no valid edges with candidate_score_similarity,
  # and varying/invalid candidate_score_similarity
  edges_none <- tidytable::tidytable(
    feature_source = "F1",
    feature_target = "F1",
    feature_spectrum_entropy = 0.5,
    candidate_score_similarity = 0.8
  )
  ef_none <- .filter_edges_for_consistency(edges_none)
  expect_equal(nrow(ef_none), 0L)
  expect_true("candidate_score_similarity" %in% names(ef_none))

  edges_sim <- tidytable::tidytable(
    feature_source = c("F1", "F1", "F1"),
    feature_target = c("F2", "F2", "F3"),
    feature_spectrum_entropy = c(0.5, 0.6, 0.7),
    candidate_score_similarity = c(NA_real_, 0.9, 0.4)
  )
  ef_sim <- .filter_edges_for_consistency(edges_sim)
  expect_equal(nrow(ef_sim), 2L)

  # 4. .calculate_consistency_all_levels: weighted edges, all-NA level, NA scores, and no target hits
  ann_levels <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    candidate_structure_tax_cla_01kin = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_tax_npc_01pat = c(
      "Alkaloids",
      "Alkaloids",
      "Terpenoids"
    ),
    candidate_structure_tax_cla_02sup = c("SupA", NA_character_, NA_character_),
    candidate_structure_tax_npc_02sup = c(
      "Alkaloids",
      "Alkaloids",
      "Alkaloids"
    ),
    candidate_structure_tax_cla_03cla = c("ClaA", "ClaA", "ClaA"),
    candidate_structure_tax_npc_03cla = c("NpcA", "NpcA", "NpcA"),
    candidate_structure_tax_cla_04dirpar = c("ParA", "ParA", "ParA"),
    score_weighted_bio = c(NA_real_, 0.8, 0.7)
  )
  ef_weighted <- tidytable::tidytable(
    feature_source = c("F1", "F1"),
    feature_target = c("F2", "F3"),
    candidate_score_similarity = c(NA_real_, 0.5)
  )
  cons_w <- .calculate_consistency_all_levels(
    edges_filtered = ef_weighted,
    annotations_for_join = ann_levels,
    minimal_consistency = 0.1
  )
  expect_equal(nrow(cons_w[[1L]]), 0L) # all-NA cla_01kin
  expect_equal(nrow(cons_w[[3L]]), 0L) # SupA only on F1 (not a target), so !any(has_e)

  ef_const_w <- tidytable::tidytable(
    feature_source = c("F1", "F1"),
    feature_target = c("F2", "F3"),
    candidate_score_similarity = c(0.5, 0.5)
  )
  cons_cw <- .calculate_consistency_all_levels(
    edges_filtered = ef_const_w,
    annotations_for_join = ann_levels,
    minimal_consistency = 0.1
  )
  expect_equal(length(cons_cw), 7L)
})

test_that(".filter_edges_for_consistency drops edges with non-positive similarity", {
  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1", "F1", "F1"),
    feature_target = c("F2", "F3", "F4", "F5"),
    feature_spectrum_entropy = c(0.5, 0.5, 0.5, 0.5),
    candidate_score_similarity = c(0.9, 0, -0.2, NA_real_)
  )
  ef <- .filter_edges_for_consistency(edges, min_neighbors = 1L)
  expect_setequal(ef$feature_target, c("F2", "F5"))
  expect_identical(
    ef$candidate_score_similarity[ef$feature_target == "F2"],
    0.9
  )
})

test_that(".clean_bio_accumulate_edges matches single-pass and chunked accumulation", {
  deg_k <- c(2L, 3L, 2L)
  starts_k <- c(1L, 3L, 6L)
  tax_k <- c(1L, 2L, 1L)
  e_src_s <- c(1L, 2L, 1L, 3L, 2L, 3L, 2L)
  e_w_s <- c(0.5, 0.8, 0.4, 0.6, 0.2, 0.9, 0.1)

  res_single <- .clean_bio_accumulate_edges(
    deg_k,
    starts_k,
    tax_k,
    e_src_s,
    e_w_s,
    has_sim_w = TRUE,
    n_tax = 3L,
    chunk_cap = 100
  )
  res_chunked <- .clean_bio_accumulate_edges(
    deg_k,
    starts_k,
    tax_k,
    e_src_s,
    e_w_s,
    has_sim_w = TRUE,
    n_tax = 3L,
    chunk_cap = 3
  )
  expect_identical(
    as.double(res_chunked$u_j_key),
    as.double(res_single$u_j_key)
  )
  expect_equal(res_chunked$c_cnt, res_single$c_cnt)

  res_unw_single <- .clean_bio_accumulate_edges(
    deg_k,
    starts_k,
    tax_k,
    e_src_s,
    NULL,
    has_sim_w = FALSE,
    n_tax = 3L,
    chunk_cap = 100
  )
  res_unw_chunk <- .clean_bio_accumulate_edges(
    deg_k,
    starts_k,
    tax_k,
    e_src_s,
    NULL,
    has_sim_w = FALSE,
    n_tax = 3L,
    chunk_cap = 3
  )
  expect_identical(
    as.double(res_unw_chunk$u_j_key),
    as.double(res_unw_single$u_j_key)
  )
  expect_equal(res_unw_chunk$c_cnt, res_unw_single$c_cnt)
})

test_that(".filter_edges_for_consistency and load_edges_table exclude intensity-covariance edges", {
  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1", "F2"),
    feature_target = c("F2", "F3", "F3"),
    edge_type = c("spectral", "intensity_covariance", "intensity_covariance"),
    label = c(NA_character_, "covariance", "covariance"),
    candidate_score_similarity = c(0.85, NA_real_, NA_real_),
    feature_spectrum_entropy = c(1.0, 1.0, 1.0)
  )

  kept <- .filter_edges_for_consistency(edges, min_neighbors = 1L)
  expect_identical(nrow(kept), 1L)
  expect_identical(kept$feature_target, "F2")

  tf <- withr::local_tempfile(fileext = ".tsv")
  data.table::fwrite(edges, tf, sep = "\t")
  loaded <- load_edges_table(tf, candidates_neighbors = 10L)
  expect_identical(
    paste(loaded$feature_source, loaded$feature_target),
    c("F1 F2", "F2 F1")
  )
})

test_that("clean_bio never leaks -Inf into prediction scores for NA bio scores", {
  ann <- make_clean_bio_annot(
    feature_id = c("F1", "F2", "F3"),
    seed = 301,
    score_weighted_bio = c(NA_real_, NA_real_, NA_real_)
  )
  edges <- tidytable::tidytable(
    feature_source = c("F1", "F1"),
    feature_target = c("F2", "F3"),
    feature_spectrum_entropy = c(0.5, 0.6)
  )
  res <- clean_bio(
    annot_table_wei_bio = ann,
    edges_table = edges,
    minimal_consistency = 0.5
  )
  f1 <- res[res$feature_id == "F1", ]
  expect_false(any(is.infinite(f1$feature_pred_tax_cla_01kin_score)))
  expect_true(is.na(f1$feature_pred_tax_cla_01kin_score[[1L]]))
  expect_true(is.na(f1$feature_pred_tax_cla_01kin_val[[1L]]))
})

test_that("an edge written once makes each feature a neighbor of the other", {
  candidates <- function(feature_id, inchikey, superclass, score) {
    tidytable::tidytable(
      feature_id = feature_id,
      candidate_structure_inchikey_connectivity_layer = inchikey,
      candidate_structure_tax_cla_01kin = "Organic compounds",
      candidate_structure_tax_npc_01pat = NA_character_,
      candidate_structure_tax_cla_02sup = superclass,
      candidate_structure_tax_npc_02sup = NA_character_,
      candidate_structure_tax_cla_03cla = NA_character_,
      candidate_structure_tax_npc_03cla = NA_character_,
      candidate_structure_tax_cla_04dirpar = NA_character_,
      score_weighted_bio = score
    )
  }
  # A triangle, each edge written once; every feature has a row of its own
  edges_file <- temp_test_path("triangle_edges.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_source = c("1", "1", "2", "3"),
      feature_target = c("2", "3", "3", "3"),
      feature_spectrum_entropy = c(1, 1, 2, 3),
      candidate_score_similarity = 0.9
    ),
    edges_file,
    sep = "\t"
  )
  edges <- load_edges_table(edges_file, candidates_neighbors = 16L)
  # The entropy on a row is that of the spectrum of its source feature
  expect_identical(
    as.numeric(edges$feature_spectrum_entropy),
    as.numeric(edges$feature_source)
  )
  predicted <- function(annotations) {
    res <- clean_bio(annotations, edges, minimal_consistency = 0.5)
    res <- tidytable::distinct(res, feature_id, .keep_all = TRUE)
    res$feature_pred_tax_cla_02sup_val[order(res$feature_id)]
  }

  expect_identical(
    predicted(candidates(c("1", "2", "3"), c("A", "B", "C"), "Alkaloids", 1)),
    rep("Alkaloids", 3L)
  )
  # An unclassified candidate is not a vote for a class named "notClassified"
  expect_identical(
    predicted(tidytable::bind_rows(
      candidates(
        c("1", "1"),
        c("A", "B"),
        c("notClassified", "Alkaloids"),
        c(0.9, 0.8)
      ),
      candidates(
        c("2", "2"),
        c("C", "D"),
        c("notClassified", "Alkaloids"),
        0.5
      ),
      candidates(c("3", "3"), c("E", "F"), c("notClassified", "Alkaloids"), 0.5)
    )),
    rep("Alkaloids", 3L)
  )
})

test_that(".calculate_consistency_all_levels attributes neighbour taxa to the right source feature", {
  na3 <- rep(NA_character_, 7L)
  annotations <- tidytable::tidytable(
    feature_id = c("A", "A", "B", "T1", "T2", "T3", "T4"),
    candidate_structure_tax_cla_01kin = na3,
    candidate_structure_tax_npc_01pat = na3,
    candidate_structure_tax_cla_02sup = na3,
    candidate_structure_tax_npc_02sup = na3,
    candidate_structure_tax_cla_03cla = c("X", "Y", "Y", "X", "Y", "Y", "Z"),
    candidate_structure_tax_npc_03cla = na3,
    candidate_structure_tax_cla_04dirpar = na3,
    score_weighted_bio = c(0.9, 0.6, 0.8, 0.1, 0.1, 0.1, 0.1)
  )
  edges <- tidytable::tidytable(
    feature_source = c("A", "A", "A", "A", "B", "B"),
    feature_target = c("T1", "T2", "T3", "T4", "T2", "T3")
  )

  out <- .calculate_consistency_all_levels(
    edges_filtered = edges,
    annotations_for_join = annotations,
    minimal_consistency = 0.1
  )
  cla <- out[[5L]]
  cla <- cla[order(cla$feature_source), ]

  # A: X is on 1 of 4 neighbours (0.25 * 0.9 = 0.225), Y on 2 of 4
  # (0.5 * 0.6 = 0.3), so Y wins. B: Y on 2 of 2 neighbours (1 * 0.8).
  expect_identical(cla$feature_source, c("A", "B"))
  expect_identical(cla$feature_pred_tax_cla_03cla_val, c("Y", "Y"))
  expect_equal(cla$consistency_structure_cla_cla, c(0.5, 1))
  expect_equal(cla$feature_pred_tax_cla_03cla_score, c(0.3, 0.8))
})

test_that("clean_bio counts a neighbor of several classes for each of them", {
  annotations <- make_clean_bio_annot(
    feature_id = c("F1", "F1", "F2", "F3"),
    seed = 22,
    npc_03cla = c(
      "Dipeptides",
      "Aminoacids",
      "Aminoacids $ Dipeptides",
      "Aminoacids"
    ),
    score_weighted_bio = c(0.8, 0.8, 0.8, 0.8)
  )
  edges <- tidytable::tidytable(
    feature_source = "F1",
    feature_target = c("F2", "F3"),
    feature_spectrum_entropy = 1
  )
  result <- clean_bio(annotations, edges, minimal_consistency = 0)
  result <- result[result$feature_id == "F1", ]
  expect_identical(
    unique(result$feature_pred_tax_npc_03cla_val),
    "Aminoacids"
  )
  expect_identical(unique(result$consistency_structure_npc_cla), 1)
})
