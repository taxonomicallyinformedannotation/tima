# Test Suite: annotate_masses ----

library(testthat)

# Helper to create minimal valid fixtures for parameter validation tests
setup_minimal_fixtures <- function() {
  temp_dir <- file.path(
    tempdir(),
    paste0("test_", format(Sys.time(), "%Y%m%d_%H%M%S_%OS3"))
  )
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)

  list(
    features = copy_fixture_to(
      "features_small.csv",
      file.path(temp_dir, "features.csv")
    ),
    library = copy_fixture_to(
      "library_minimal.csv",
      file.path(temp_dir, "library.csv")
    ),
    str_stereo = copy_fixture_to(
      "structures_stereo.csv",
      file.path(temp_dir, "str_stereo.csv")
    ),
    str_met = copy_fixture_to(
      "structures_metadata_minimal.csv",
      file.path(temp_dir, "str_met.csv")
    ),
    str_tax_cla = copy_fixture_to(
      "structures_taxonomy_cla_minimal.csv",
      file.path(temp_dir, "str_tax_cla.csv")
    ),
    str_tax_npc = copy_fixture_to(
      "structures_taxonomy_npc_minimal.csv",
      file.path(temp_dir, "str_tax_npc.csv")
    ),
    cleanup = function() {
      unlink(temp_dir, recursive = TRUE)
      unlink("data", recursive = TRUE)
    }
  )
}

run_annotate_with_fixtures <- function(fixtures, ...) {
  annotate_masses(
    features = fixtures$features,
    library = fixtures$library,
    str_stereo = fixtures$str_stereo,
    str_met = fixtures$str_met,
    str_tax_cla = fixtures$str_tax_cla,
    str_tax_npc = fixtures$str_tax_npc,
    ...
  )
}

test_that("derive_primary_secondary_annotations keeps the best supported structure per feature", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2"),
    adduct = c("[M+H]+", "[M+Na]+", "[M+H]+"),
    source = c("pair", "baseline", "pair"),
    adduct_support = c(3L, 0L, 2L),
    error_mz = c(0.001, 0.02, 0.002),
    structure_exact_mass = c(100, 101, 102)
  )

  out <- derive_primary_secondary_annotations(
    annotations = annotations,
    baseline_adducts = "[M+H]+"
  )

  expect_equal(out$annotation_level, c("primary", "secondary", "primary"))
  expect_equal(out$adduct[1], "[M+H]+")
  expect_equal(out$adduct[2], "[M+Na]+")
  expect_equal(out$adduct[3], "[M+H]+")
})

## Input Validation ----

test_that("annotate_masses validates ms_mode correctly", {
  fixtures <- setup_minimal_fixtures()
  on.exit(fixtures$cleanup(), add = TRUE)

  expect_error(
    run_annotate_with_fixtures(fixtures, ms_mode = "invalid_mode"),
    "Fix: Choose one of: pos, neg",
    class = "tima_validation_error",
    fixed = TRUE
  )

  expect_error(
    run_annotate_with_fixtures(fixtures, ms_mode = ""),
    "Did you mean 'pos'?",
    class = "tima_validation_error",
    fixed = TRUE
  )
})

test_that("annotate_masses validates tolerance_ppm correctly", {
  fixtures <- setup_minimal_fixtures()
  on.exit(fixtures$cleanup(), add = TRUE)

  expect_error(
    run_annotate_with_fixtures(fixtures, tolerance_ppm = 0, ms_mode = "pos"),
    "Fix: Use a positive value appropriate for your instrument",
    class = "tima_validation_error",
    fixed = TRUE
  )

  expect_error(
    run_annotate_with_fixtures(fixtures, tolerance_ppm = -5, ms_mode = "pos"),
    "Fix: Use a positive value appropriate for your instrument",
    class = "tima_validation_error",
    fixed = TRUE
  )

  expect_warning(
    run_annotate_with_fixtures(fixtures, tolerance_ppm = 25, ms_mode = "pos"),
    "Received: 25 ppm",
    fixed = TRUE
  )

  expect_error(
    run_annotate_with_fixtures(fixtures, tolerance_ppm = "10", ms_mode = "pos"),
    "Fix: Provide a numeric tolerance value in parts per million (ppm)",
    class = "tima_validation_error",
    fixed = TRUE
  )
})

test_that("annotate_masses validates tolerance_rt correctly", {
  fixtures <- setup_minimal_fixtures()
  on.exit(fixtures$cleanup(), add = TRUE)

  expect_error(
    run_annotate_with_fixtures(
      fixtures,
      tolerance_rt = -0.01,
      tolerance_ppm = 10,
      ms_mode = "pos"
    ),
    "Use a value between 0 and Inf",
    class = "tima_validation_error"
  )

  expect_warning(
    run_annotate_with_fixtures(
      fixtures,
      tolerance_rt = 1.0,
      tolerance_ppm = 10,
      ms_mode = "pos"
    ),
    "Large values may group unrelated features together",
    fixed = TRUE
  )
})

test_that("annotate_masses validates adducts_list structure", {
  fixtures <- setup_minimal_fixtures()
  on.exit(fixtures$cleanup(), add = TRUE)

  expect_error(
    run_annotate_with_fixtures(
      fixtures,
      adducts_list = list(neg = c("[M-H]-")),
      ms_mode = "pos",
      tolerance_ppm = 10,
      tolerance_rt = 0.02
    ),
    "Fix: Add adduct definitions for 'pos' mode to your configuration",
    class = "tima_validation_error",
    fixed = TRUE
  )

  expect_error(
    run_annotate_with_fixtures(
      fixtures,
      adducts_list = list(pos = NULL),
      ms_mode = "pos",
      tolerance_ppm = 10,
      tolerance_rt = 0.02
    ),
    "Fix: Add adduct definitions for 'pos' mode to your configuration",
    class = "tima_validation_error",
    fixed = TRUE
  )

  expect_error(
    run_annotate_with_fixtures(
      fixtures,
      adducts_list = c("[M+H]+"),
      ms_mode = "pos",
      tolerance_ppm = 10,
      tolerance_rt = 0.02
    ),
    "Fix: Ensure the adduct configuration is a list with 'pos' and 'neg' entries",
    class = "tima_validation_error",
    fixed = TRUE
  )
})

test_that("annotate_masses accepts flat clusters_list and solvents_list", {
  fixtures <- setup_minimal_fixtures()
  on.exit(fixtures$cleanup(), add = TRUE)
  expect_no_error(
    run_annotate_with_fixtures(
      fixtures,
      adducts_list = list(pos = c("[M+H]+")),
      clusters_list = c("[M]"),
      solvents_list = c("H2O"),
      ms_mode = "pos",
      tolerance_ppm = 10,
      tolerance_rt = 0.02
    )
  )
})

test_that("annotate_masses validates file existence", {
  # Missing features file should error during validation
  expect_error(
    annotate_masses(
      features = "/nonexistent/features.tsv",
      library = tempfile(),
      str_stereo = tempfile(),
      str_met = tempfile(),
      str_tax_cla = tempfile(),
      str_tax_npc = tempfile(),
      adducts_list = list(pos = c("[M+H]+")),
      clusters_list = list(pos = c("[M]")),
      ms_mode = "pos",
      tolerance_ppm = 10,
      tolerance_rt = 0.02
    ),
    "Input data validation failed",
    class = "tima_validation_error"
  )
})

## Edge Cases and Empty Input Tests ----

test_that("write_empty_annotate_masses_outputs writes deterministic empty files", {
  out_dir <- withr::local_tempdir()
  ann_file <- file.path(out_dir, "annotations.tsv")
  edge_file <- file.path(out_dir, "edges.tsv")

  result <- write_empty_annotate_masses_outputs(
    output_annotations = ann_file,
    output_edges = edge_file
  )

  coverage_file <- derive_annotate_masses_coverage_path(ann_file)

  expect_identical(unname(result), c(ann_file, edge_file))
  expect_true(file.exists(ann_file))
  expect_true(file.exists(edge_file))
  expect_true(file.exists(coverage_file))

  ann <- tidytable::fread(ann_file, colClasses = "character")
  edges <- tidytable::fread(edge_file, colClasses = "character")
  coverage <- tidytable::fread(coverage_file, colClasses = "character")

  expect_equal(nrow(ann), 0L)
  expect_equal(nrow(edges), 0L)
  expect_true(all(c("CLUSTERID1", "CLUSTERID2", "label") %in% names(edges)))
  expect_true(all(
    c("coverage_scope", "coverage_class", "coverage_tier") %in%
      names(coverage)
  ))
})

test_that("annotate_masses handles empty features table", {
  local_quiet_logging()

  # Stage fixtures into temp workspace
  env <- prepare_annotation_fixture_env(
    feature_fixture = "features_empty.csv",
    library_fixture = "library_minimal.csv"
  )

  withr::local_dir(new = as.character(env$dirs$root))

  # Empty features should be caught by validation
  expect_error(
    annotate_masses(
      features = env$features,
      library = env$library,
      str_stereo = env$str_stereo,
      str_met = env$str_met,
      str_tax_cla = env$str_tax_cla,
      str_tax_npc = env$str_tax_npc,
      adducts_list = list(pos = c("[M+H]+")),
      clusters_list = list(pos = c("[M]")),
      neutral_losses_list = c("H2O"),
      ms_mode = "pos",
      tolerance_ppm = 10,
      tolerance_rt = 0.02,
      output_annotations = env$output_annotations,
      output_edges = env$output_edges
    ),
    "Input data validation failed",
    class = "tima_validation_error"
  )
})

test_that("annotate_masses handles features without RT column", {
  local_quiet_logging()

  # Stage fixtures into temp workspace
  env <- prepare_annotation_fixture_env(
    feature_fixture = "features_no_rt.csv",
    library_fixture = "library_minimal.csv"
  )

  withr::local_dir(new = env$dirs$root)

  # Should not error, should use feature_id as RT fallback
  expect_no_error({
    result <- annotate_masses(
      features = env$features,
      library = env$library,
      str_stereo = env$str_stereo,
      str_met = env$str_met,
      str_tax_cla = env$str_tax_cla,
      str_tax_npc = env$str_tax_npc,
      adducts_list = list(pos = c("[M+H]+")),
      clusters_list = list(pos = c("[M]")),
      neutral_losses_list = c("H2O"),
      ms_mode = "pos",
      tolerance_ppm = 10,
      tolerance_rt = 0.02,
      output_annotations = env$output_annotations,
      output_edges = env$output_edges
    )
  })

  expect_type(result, "character")
  expect_true(file.exists(result["annotations"]))
})

## Functional Tests with Real Data ----

test_that("annotate_masses produces expected output structure", {
  local_quiet_logging()

  # Stage fixtures into temp workspace
  env <- prepare_annotation_fixture_env(
    feature_fixture = "features_realistic.csv",
    library_fixture = "library_realistic.csv"
  )

  withr::local_dir(new = env$dirs$root)

  # Run annotation
  result <- annotate_masses(
    features = env$features,
    library = env$library,
    str_stereo = env$str_stereo,
    str_met = env$str_met,
    str_tax_cla = env$str_tax_cla,
    str_tax_npc = env$str_tax_npc,
    adducts_list = list(
      pos = c("[M+H]+", "[M+Na]+", "[M+K]+"),
      neg = c("[M-H]-")
    ),
    clusters_list = list(
      pos = c("[M]", "[2M]"),
      neg = c("[M]")
    ),
    neutral_losses_list = c("H2O", "CO2"),
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_rt = 0.02,
    output_annotations = env$output_annotations,
    output_edges = env$output_edges
  )

  # Verify result structure
  expect_type(result, "character")
  expect_named(result, c("annotations", "edges"))
  expect_true(file.exists(result["annotations"]))
  expect_true(file.exists(result["edges"]))

  # Load and verify annotations
  annotations <- tidytable::fread(
    result["annotations"],
    colClasses = "character"
  )
  expect_s3_class(annotations, "data.frame")

  # Check required annotation columns
  required_cols <- c(
    "feature_id",
    "candidate_structure_error_mz",
    "candidate_structure_name",
    "candidate_structure_inchikey_connectivity_layer",
    "candidate_structure_smiles_no_stereo",
    "candidate_adduct"
  )
  expect_required_columns(annotations, required_cols)

  # Load and verify edges
  edges <- tidytable::fread(result["edges"], colClasses = "character")
  expect_s3_class(edges, "data.frame")

  coverage_file <- sub(
    "\\.tsv(\\.gz)?$",
    "_coverage.tsv\\1",
    result["annotations"]
  )
  expect_true(file.exists(coverage_file))
  coverage <- tidytable::fread(coverage_file, colClasses = "character")
  expect_required_columns(
    coverage,
    c(
      "coverage_scope",
      "coverage_class",
      "coverage_tier",
      "N_features",
      "N_annotations",
      "Pct_features",
      "Pct_annotations"
    )
  )
})

test_that("coverage report distinguishes feature-level tiers and scopes", {
  annotations <- tidytable::tidytable(
    feature_id = c("F_STR", "F_PAIR", "F_MULTI", "F_BASE", "F_MOD"),
    adduct = c("[M+H]+", "[M+Na]+", "[M+2H]2+", "[M+H]+", "[M+H2O+H]+"),
    source = c("pair", "pair", "multi", "baseline", "loss"),
    candidate_structure_error_mz = c(0.01, NA, NA, NA, NA),
    adduct_support = c(3L, 2L, 2L, 0L, 1L)
  )

  report <- build_annotate_masses_coverage_report(
    annotations = annotations,
    baseline_adduct = "[M+H]+"
  )

  expect_true(all(
    c("coverage_scope", "coverage_class", "coverage_tier") %in% names(report)
  ))
  expect_true(any(
    report$coverage_scope == "best" &
      report$coverage_class == "structure_matched"
  ))
  expect_true(any(
    report$coverage_scope == "best" &
      report$coverage_class == "evidence_multicharge_supported"
  ))
  expect_true(any(
    report$coverage_scope == "best" &
      report$coverage_class == "baseline_fallback"
  ))
  expect_true(any(
    report$coverage_scope == "any" &
      report$coverage_class == "modifier_pairwise_supported"
  ))
  expect_true(any(
    report$coverage_scope == "best" & report$coverage_class == "all"
  ))
})

test_that("annotate_masses respects tolerance_ppm correctly", {
  local_quiet_logging()

  # Stage fixtures into temp workspace
  env <- prepare_annotation_fixture_env(
    feature_fixture = "features_small.csv",
    library_fixture = "library_tolerance.csv"
  )

  withr::local_dir(new = env$dirs$root)

  # Run with tight tolerance (5 ppm) - should only match first structure
  result_tight <- annotate_masses(
    features = env$features,
    library = env$library,
    str_stereo = env$str_stereo,
    str_met = env$str_met,
    str_tax_cla = env$str_tax_cla,
    str_tax_npc = env$str_tax_npc,
    adducts_list = list(pos = c("[M+H]+")),
    clusters_list = list(pos = c("[M]")),
    neutral_losses_list = character(0),
    ms_mode = "pos",
    tolerance_ppm = 5.0,
    tolerance_dalton = 0.001,
    tolerance_rt = 0.02,
    output_annotations = env$output_annotations,
    output_edges = env$output_edges
  )

  annotations_tight <- tidytable::fread(
    result_tight["annotations"],
    colClasses = "character"
  )

  # New behaviour: adduct hypotheses are kept even when no library structure
  # matches. So we filter on actual library hits (= rows with a structure).
  library_hits <- annotations_tight |>
    tidytable::filter(
      !is.na(candidate_structure_inchikey_connectivity_layer) &
        nzchar(candidate_structure_inchikey_connectivity_layer)
    )

  # Verify only one structural match within 5 ppm (and 0.001 Da) tolerance
  # 199.092500 is 0.000224 Da away (within 5 ppm of implied M)
  # 199.095000 is 0.002276 Da away (outside both tolerances)
  expect_equal(nrow(library_hits), 1L)

  # A match within EITHER tolerance is accepted: a 0.0025 Da floor admits the
  # second structure although it is outside 5 ppm
  result_floor <- annotate_masses(
    features = env$features,
    library = env$library,
    str_stereo = env$str_stereo,
    str_met = env$str_met,
    str_tax_cla = env$str_tax_cla,
    str_tax_npc = env$str_tax_npc,
    adducts_list = list(pos = c("[M+H]+")),
    clusters_list = list(pos = c("[M]")),
    neutral_losses_list = character(0),
    ms_mode = "pos",
    tolerance_ppm = 5.0,
    tolerance_dalton = 0.0025,
    tolerance_rt = 0.02,
    output_annotations = env$output_annotations,
    output_edges = env$output_edges
  )
  library_hits_floor <- tidytable::fread(
    result_floor["annotations"],
    colClasses = "character"
  ) |>
    tidytable::filter(
      !is.na(candidate_structure_inchikey_connectivity_layer) &
        nzchar(candidate_structure_inchikey_connectivity_layer)
    )
  expect_equal(nrow(library_hits_floor), 2L)
})

## Isotopologues ----

test_that("annotate_masses correctly handles isotopes [M1+H]+ and [M2+H]+", {
  local_quiet_logging()

  # Test isotope annotation using fixtures
  # Glucose (exact mass = 180.0634 Da)
  # Isotope formula: M = ((z * (m/z - iso_shift) - modifications) / n_mer)
  # Reverse: m/z = ((M * n_mer + modifications) / z) + iso_shift
  # Isotope mass shift = 1.0033548 Da (13C - 12C difference)
  # M+0: [M+H]+ at 181.0712 m/z (monoisotopic peak)
  # M+1: [M1+H]+ at 182.0746 m/z (~1.0034 Da HIGHER - one 13C)
  # M+2: [M2+H]+ at 183.0779 m/z (~2.0067 Da HIGHER - two 13C or one 18O)

  env <- prepare_annotation_fixture_env(
    feature_fixture = "features_isotope.csv",
    library_fixture = "library_isotope.csv"
  )

  withr::local_dir(new = env$dirs$root)

  # Run annotation with M+0, M+1, and M+2 adducts
  result <- annotate_masses(
    features = env$features,
    library = env$library,
    str_stereo = env$str_stereo,
    str_met = env$str_met,
    str_tax_cla = env$str_tax_cla,
    str_tax_npc = env$str_tax_npc,
    adducts_list = list(pos = c("[M+H]+", "[M1+H]+", "[M2+H]+")),
    clusters_list = list(pos = c("[M]")),
    neutral_losses_list = character(0),
    ms_mode = "pos",
    tolerance_ppm = 5.0,
    tolerance_rt = 0.02,
    output_annotations = env$output_annotations,
    output_edges = env$output_edges
  )

  annotations <- tidytable::fread(
    result["annotations"],
    colClasses = "character"
  )

  # Check each isotope is annotated with correct adduct
  m0_annotation <- annotations |>
    tidytable::filter(feature_id == "FT_M0")
  expect_true("[M+H]+" %in% m0_annotation$candidate_adduct)

  m1_annotation <- annotations |>
    tidytable::filter(feature_id == "FT_M1")
  expect_true("[M1+H]+" %in% m1_annotation$candidate_adduct)

  m2_annotation <- annotations |>
    tidytable::filter(feature_id == "FT_M2")
  expect_true("[M2+H]+" %in% m2_annotation$candidate_adduct)

  # All should point to the same structure (glucose)
  if ("candidate_structure_inchikey" %in% colnames(annotations)) {
    unique_structures <- unique(annotations$candidate_structure_inchikey)
    expect_equal(length(unique_structures), 1L)
    expect_equal(unique_structures[[1L]], "WQZGKKKJIJFFOK-GASJEMHNSA-N")
  }
})

test_that(".log_top_pair_deltas handles empty, single-value, and standard delta pairs", {
  expect_null(.log_top_pair_deltas(data.table::data.table(delta = numeric(0))))
  expect_null(.log_top_pair_deltas(data.table::data.table(delta = NA_real_)))
  expect_null(.log_top_pair_deltas(data.table::data.table(delta = 0)))
  expect_null(.log_top_pair_deltas(data.table::data.table(
    delta = rep(18.0106, 5L)
  )))
  expect_null(.log_top_pair_deltas(data.table::data.table(
    delta = seq(1, 25, by = 1)
  )))
})

test_that("annotate_masses internal helpers cover primary/secondary, weak hypotheses, modifiers, and conflict resolution", {
  M_true <- 200.0
  mz_h <- as.numeric(calculate_mz_from_mass(M_true, "[M+H]+"))
  mz_na <- as.numeric(calculate_mz_from_mass(M_true, "[M+Na]+"))

  # 1. derive_primary_secondary_annotations edge cases
  expect_identical(
    nrow(derive_primary_secondary_annotations(
      tidytable::tidytable(),
      "[M+H]+"
    )),
    0L
  )
  psa_1 <- derive_primary_secondary_annotations(
    tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+",
      structure_exact_mass = M_true
    ),
    baseline_adducts = "[M+H]+"
  )
  expect_identical(psa_1$annotation_level, "primary")

  # 2. append_component_weak_hypotheses edge cases
  expect_identical(
    nrow(append_component_weak_hypotheses(
      tidytable::tidytable(),
      tidytable::tidytable(),
      character(),
      character(),
      "[M+H]+",
      NULL,
      10,
      0.01
    )),
    0L
  )
  nh_w <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M+H]+", "[M+H]+"),
    source = c("pair", "baseline"),
    is_preassigned = c(FALSE, FALSE),
    adduct_support = c(1L, 0L),
    candidate_adduct_origin = c("supported", "baseline"),
    mz = c(mz_h, mz_h - 18.01056),
    rt = c(1.0, 1.0),
    mass = c(M_true, M_true - 18.01056)
  )
  # Missing component_membership / feature_m_map / baseline_adducts / valid neutral_mass
  expect_identical(
    nrow(append_component_weak_hypotheses(
      nh_w,
      tidytable::tidytable(),
      "H2O",
      "H2O",
      "[M+H]+",
      NULL,
      10,
      0.01
    )),
    2L
  )
  attr(nh_w, "component_membership") <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    component_id = c("C1", "C1")
  )
  expect_identical(
    nrow(append_component_weak_hypotheses(
      nh_w,
      tidytable::tidytable(),
      "H2O",
      "H2O",
      "[M+H]+",
      NULL,
      10,
      0.01
    )),
    2L
  )
  attr(nh_w, "feature_m_map") <- tidytable::tidytable(
    feature_id = "F1",
    component_id = "C1",
    neutral_mass = NA_real_
  )
  expect_identical(
    nrow(append_component_weak_hypotheses(
      nh_w,
      tidytable::tidytable(),
      "H2O",
      "H2O",
      character(0),
      NULL,
      10,
      0.01
    )),
    2L
  )
  expect_identical(
    nrow(append_component_weak_hypotheses(
      nh_w,
      tidytable::tidytable(),
      "H2O",
      "H2O",
      "[M+H]+",
      NULL,
      10,
      0.01
    )),
    2L
  )
  # Valid feature_m_map -> recovers F2 as [M-H2O+H]+ weak_component_loss
  attr(nh_w, "feature_m_map") <- tidytable::tidytable(
    feature_id = "F1",
    component_id = "C1",
    neutral_mass = M_true
  )
  nh_w_out <- append_component_weak_hypotheses(
    node_hypotheses = nh_w,
    features_table = tidytable::tidytable(
      feature_id = c("F1", "F2"),
      mz = c(mz_h, mz_h - 18.01056),
      rt = c(1.0, 1.0)
    ),
    neutral_losses_list = "H2O",
    clusters = "H2O",
    baseline_adducts = "[M+H]+",
    adduct_lookup = NULL,
    tolerance_ppm = 15,
    tolerance_dalton = 0.01
  )
  expect_true(any(nh_w_out$candidate_adduct_origin == "supported_weak"))

  # 3. filter_modifier_edges_by_assigned_adducts with state-labeled edges (unique and duplicate assigned features)
  cl_lab <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+H]+",
    cluster = "H2O",
    feature_id_dest = "F2",
    adduct_dest = "[M+H2O+H]+"
  )
  lo_lab <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M-H2O+H]+",
    loss = "H2O",
    feature_id_dest = "F2",
    adduct_dest = "[M+H]+"
  )
  fm_uniq <- filter_modifier_edges_by_assigned_adducts(
    cluster_edges = cl_lab,
    loss_edges = lo_lab,
    assigned_nodes = tidytable::tidytable(
      feature_id = c("F1", "F2"),
      adduct = c("[M+H]+", "[M+H2O+H]+")
    )
  )
  expect_identical(nrow(fm_uniq$cluster_edges), 1L)
  expect_identical(nrow(fm_uniq$loss_edges), 0L)

  fm_dup <- filter_modifier_edges_by_assigned_adducts(
    cluster_edges = cl_lab,
    loss_edges = lo_lab,
    assigned_nodes = tidytable::tidytable(
      feature_id = c("F1", "F1", "F2"),
      adduct = c("[M+H]+", "[M+Na]+", "[M+H2O+H]+")
    )
  )
  expect_identical(nrow(fm_dup$cluster_edges), 1L)

  # 4. adduct_has_explicit_loss, adduct_has_explicit_cluster, align_carrier_multiplicity_adducts,
  # normalize_modifier_formula_term, build_single_adduct_pairwise_deltas, build_modifier_mass_table
  expect_false(adduct_has_explicit_loss(NA_character_, "H2O"))
  expect_false(adduct_has_explicit_loss("NOT_BRACKET", "H2O"))
  expect_false(adduct_has_explicit_loss("[M]+", "H2O"))
  expect_false(adduct_has_explicit_loss("[MX]+", "H2O"))
  expect_true(adduct_has_explicit_loss("[M-H4O2+H]+", "H2O"))
  expect_false(adduct_has_explicit_loss("[M-CO2+H]+", "H2O"))

  expect_false(adduct_has_explicit_cluster(NA_character_, "H2O"))
  expect_false(adduct_has_explicit_cluster("NOT_BRACKET", "H2O"))
  expect_false(adduct_has_explicit_cluster("[M]+", "H2O"))
  expect_false(adduct_has_explicit_cluster("[MX]+", "H2O"))
  expect_true(adduct_has_explicit_cluster("[M+H4O2+H]+", "H2O"))
  expect_false(adduct_has_explicit_cluster("[M+CO2+H]+", "H2O"))

  expect_identical(
    align_carrier_multiplicity_adducts(character(0), character(0)),
    character(0)
  )
  expect_identical(normalize_modifier_formula_term(""), NA_character_)
  expect_identical(normalize_modifier_formula_term("   "), NA_character_)
  expect_identical(normalize_modifier_formula_term("Zz99"), "Zz99")
  expect_identical(normalize_modifier_terms(NULL), character(0))
  expect_identical(
    normalize_modifier_terms(list("H2O", c("CO2", "H2O"))),
    c("H2O", "CO2")
  )
  expect_identical(
    nrow(build_single_adduct_pairwise_deltas(tidytable::tidytable())),
    0L
  )
  expect_identical(
    nrow(build_modifier_mass_table(character(0), "loss")),
    0L
  )

  # 5. resolve_competing_cluster_loss_edges_by_hypotheses:
  # - fast path when cluster_edges and loss_edges have adduct/adduct_dest
  res_comp_fast <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = cl_lab,
    loss_edges = lo_lab,
    node_hypotheses = tidytable::tidytable(
      feature_id = c("F1", "F2"),
      adduct = c("[M+H]+", "[M+H2O+H]+"),
      source = c("pair", "pair"),
      candidate_adduct_origin = c("supported", "supported"),
      adduct_support = c(2L, 2L)
    ),
    ms_mode = "pos"
  )
  expect_identical(nrow(res_comp_fast$cluster_edges), 1L)
  expect_identical(nrow(res_comp_fast$loss_edges), 0L)

  # - neighbor tie-breaker when hypothesis scores are tied (both cluster > loss and loss > cluster)
  res_comp_nb_c <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = tidytable::tidytable(
      feature_id = c("F1", "F1"),
      cluster = c("H2O", "H2O"),
      feature_id_dest = c("F2", "F3")
    ),
    loss_edges = tidytable::tidytable(
      feature_id = "F1",
      loss = "H2O",
      feature_id_dest = "F2"
    ),
    node_hypotheses = tidytable::tidytable(
      feature_id = "F99",
      adduct = "[M+H]+",
      source = "baseline",
      candidate_adduct_origin = "baseline",
      adduct_support = 0L
    ),
    ms_mode = "pos"
  )
  expect_identical(res_comp_nb_c$n_loss_dropped, 1L)

  res_comp_nb_l <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = tidytable::tidytable(
      feature_id = "F1",
      cluster = "H2O",
      feature_id_dest = "F2"
    ),
    loss_edges = tidytable::tidytable(
      feature_id = c("F1", "F1"),
      loss = c("H2O", "H2O"),
      feature_id_dest = c("F2", "F3")
    ),
    node_hypotheses = tidytable::tidytable(
      feature_id = "F99",
      adduct = "[M+H]+",
      source = "baseline",
      candidate_adduct_origin = "baseline",
      adduct_support = 0L
    ),
    ms_mode = "pos"
  )
  expect_identical(res_comp_nb_l$n_cluster_dropped, 1L)

  # - non-labeled edges where cluster_score > loss_score and loss_score > cluster_score
  res_comp_c_win <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = tidytable::tidytable(
      feature_id = "F1",
      cluster = "H2O",
      feature_id_dest = "F2"
    ),
    loss_edges = tidytable::tidytable(
      feature_id = "F1",
      loss = "H2O",
      feature_id_dest = "F2"
    ),
    node_hypotheses = tidytable::tidytable(
      feature_id = c("F1", "F2"),
      adduct = c("[M+H]+", "[M+H2O+H]+"),
      source = c("pair", "pair"),
      candidate_adduct_origin = c("supported", "supported"),
      adduct_support = c(2L, 2L)
    ),
    ms_mode = "pos"
  )
  expect_identical(res_comp_c_win$n_loss_dropped, 1L)

  res_comp_l_win <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = tidytable::tidytable(
      feature_id = "F1",
      cluster = "H2O",
      feature_id_dest = "F2"
    ),
    loss_edges = tidytable::tidytable(
      feature_id = "F1",
      loss = "H2O",
      feature_id_dest = "F2"
    ),
    node_hypotheses = tidytable::tidytable(
      feature_id = c("F1", "F2"),
      adduct = c("[M-H2O+H]+", "[M+H]+"),
      source = c("pair", "pair"),
      candidate_adduct_origin = c("supported", "supported"),
      adduct_support = c(2L, 2L)
    ),
    ms_mode = "pos"
  )
  expect_identical(res_comp_l_win$n_cluster_dropped, 1L)

  # 6. enforce_non_conflicting_annotation_states edge cases:
  expect_identical(
    nrow(enforce_non_conflicting_annotation_states(
      annotations = tidytable::tidytable(feature_id = "F1"),
      adduct_edges = tidytable::tidytable(
        feature_id = "F1",
        adduct = "[M+H]+",
        feature_id_dest = "F2",
        adduct_dest = "[M+Na]+"
      )
    )),
    1L
  )
  ann_nc <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F_UNC"),
    adduct = c("[M+H]+", "[M+K]+", "[M+H]+")
  )
  out_nc <- enforce_non_conflicting_annotation_states(
    annotations = ann_nc,
    adduct_edges = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+",
      feature_id_dest = "F2",
      adduct_dest = "[M+Na]+"
    ),
    baseline_adduct = "[M+H]+",
    coverage_mode = "best_supported_conflict_free"
  )
  expect_identical(nrow(out_nc), 2L)

  # 7. Remaining helper edge cases across R/annotate_masses_hypothesis.R & R/annotate_masses.R:
  mz_k <- as.numeric(calculate_mz_from_mass(M_true, "[M+K]+"))
  M_alt <- as.numeric(calculate_mass_of_m(mz_h, "[M+Na]+"))
  mz_f4 <- as.numeric(calculate_mz_from_mass(M_alt, "[M+H]+"))
  eg_res <- enforce_global_m_consistency(
    consistent_edges = tidytable::tidytable(
      feature_id = c("F1", "F1", "F1"),
      adduct = c("[M+H]+", "[M+H]+", "[M+Na]+"),
      feature_id_dest = c("F2", "F3", "F4"),
      adduct_dest = c("[M+Na]+", "[M+K]+", "[M+H]+")
    ),
    features_table = tidytable::tidytable(
      feature_id = c("F1", "F2", "F3", "F4"),
      mz = c(mz_h, mz_na, mz_k, mz_f4)
    ),
    tolerance_ppm = 0,
    tolerance_dalton = 0.005
  )
  expect_identical(nrow(eg_res), 2L)

  expect_identical(nrow(dedupe_node_hypotheses(tidytable::tidytable())), 0L)
  expect_identical(
    nrow(generate_multi_hypotheses_from_node_masses(
      node_hypotheses = tidytable::tidytable(
        feature_id = "F1",
        adduct = "[2M+H]+",
        source = "multi",
        mz = mz_h,
        rt = 1.0,
        mass = M_true
      ),
      multi_adducts = tidytable::tidytable(adduct = "[2M+H]+"),
      tolerance_ppm = 10,
      tolerance_dalton = 0.01
    )),
    0L
  )
  expect_identical(
    nrow(match_candidates_to_library(
      tidytable::tidytable(),
      tidytable::tidytable(),
      10,
      0.01
    )),
    0L
  )

  # propagate_annotations_across_m_cliques when structure_exact_mass is NA or target_mass incompatible
  nh_incompat <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    mz = c(mz_h, 500.0),
    rt = c(1.0, 1.0),
    adduct = c("[M+H]+", "[M+H]+"),
    mass = c(M_true, 500.0)
  )
  attr(nh_incompat, "component_membership") <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    component_id = c("C1", "C1")
  )
  attr(nh_incompat, "feature_m_map") <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    component_id = c("C1", "C1"),
    neutral_mass = c(M_true, M_true)
  )
  ann_na_sem <- tidytable::tidytable(
    feature_id = "F1",
    rt = 1.0,
    mz = mz_h,
    adduct = "[M+H]+",
    mass = M_true,
    structure_exact_mass = NA_real_
  )
  expect_identical(
    nrow(propagate_annotations_across_m_cliques(ann_na_sem, nh_incompat)),
    1L
  )
  ann_valid_sem <- ann_na_sem
  ann_valid_sem$structure_exact_mass <- M_true
  expect_identical(
    nrow(propagate_annotations_across_m_cliques(
      ann_valid_sem,
      nh_incompat,
      tolerance_ppm = 5,
      tolerance_dalton = NULL
    )),
    1L
  )

  # append_component_weak_hypotheses when u_mz is NA or no template hits
  expect_identical(
    nrow(append_component_weak_hypotheses(
      node_hypotheses = nh_w,
      features_table = tidytable::tidytable(
        feature_id = c("F1", "F2"),
        mz = c(mz_h, NA_real_),
        rt = c(1.0, 1.0)
      ),
      neutral_losses_list = "H2O",
      clusters = "H2O",
      baseline_adducts = "[M+H]+",
      adduct_lookup = NULL,
      tolerance_ppm = 10,
      tolerance_dalton = 0.01
    )),
    2L
  )
  expect_identical(
    nrow(append_component_weak_hypotheses(
      node_hypotheses = nh_w,
      features_table = tidytable::tidytable(
        feature_id = c("F1", "F2"),
        mz = c(mz_h, 999.0),
        rt = c(1.0, 1.0)
      ),
      neutral_losses_list = "H2O",
      clusters = "H2O",
      baseline_adducts = "[M+H]+",
      adduct_lookup = NULL,
      tolerance_ppm = 10,
      tolerance_dalton = 0.01
    )),
    2L
  )

  expect_identical(harmonize_adduct_vector(character(0)), character(0))
  expect_identical(.simplify_adduct_after_modifier("[M-H2+H]+"), "[M-H]+")
  expect_identical(nrow(build_adduct_lookup_from_strings(character(0))), 0L)
  expect_identical(nrow(build_adduct_lookup_from_strings("NOT_AN_ADDUCT")), 0L)
  expect_identical(
    select_single_charge_monomer_adducts(character(0), "pos"),
    character(0)
  )
  expect_identical(
    nrow(build_single_legacy_adduct_mass_table(character(0))),
    0L
  )
  expect_identical(
    nrow(build_single_legacy_adduct_mass_table("NOT_AN_ADDUCT")),
    0L
  )
  expect_identical(nrow(build_modifier_mass_table("INVALID_$$$", "loss")), 0L)
  testthat::with_mocked_bindings(
    calculate_formula_mass = function(...) stop("err"),
    expect_identical(nrow(build_modifier_mass_table("H2O", "loss")), 0L)
  )
  expect_identical(
    score_modifier_relation_from_hypotheses(
      src_hypotheses = tidytable::tidytable(
        adduct = "[M+Na]+",
        .row_weight = 10L
      ),
      dest_hypotheses = tidytable::tidytable(
        adduct = "[M+H2O+H]+",
        .row_weight = 10L
      ),
      modifier = "H2O",
      relation = "cluster"
    ),
    0L
  )
  expect_false(adduct_has_explicit_cluster("[M-H2O+H]+", "H2O"))
  expect_identical(normalize_modifier_formula_terms(character(0)), character(0))
  expect_identical(
    apply_modifier_to_adducts(character(0), "H2O", "+"),
    character(0)
  )
  testthat::with_mocked_bindings(
    parse_atomic_formula = function(...) stop("err"),
    expect_identical(normalize_modifier_formula_term("H2O"), "H2O")
  )

  # build_annotate_masses_candidate_hypotheses with bad_mass and non-finite tolerance_ppm
  adduct_lkp_min <- build_adduct_lookup_from_strings(c("[M+H]+", "[M+Na]+"))
  cand_bad <- suppressWarnings(build_annotate_masses_candidate_hypotheses(
    adduct_edges = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+",
      feature_id_dest = "F2",
      adduct_dest = "[M+Na]+"
    ),
    cluster_edges = tidytable::tidytable(),
    loss_edges = tidytable::tidytable(),
    evidence_hypotheses = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[0M+H]+",
      source = "evidence",
      is_preassigned = FALSE,
      adduct_support = 1L,
      candidate_adduct_origin = "supported"
    ),
    preassigned = tidytable::tidytable(
      feature_id = character(),
      adduct = character()
    ),
    baseline_adducts = "[M+H]+",
    features_table = tidytable::tidytable(
      feature_id = c("F1", "F2"),
      mz = c(mz_h, mz_na),
      rt = c(1.0, 1.0)
    ),
    multi_adducts = tidytable::tidytable(adduct = character()),
    adduct_lookup = adduct_lkp_min,
    tolerance_ppm = NA_real_,
    tolerance_dalton = 0.01
  ))
  expect_true(nrow(cand_bad) >= 2L)

  # discover_annotate_masses_edge_sets with intensity_all column + end-to-end annotate_masses with empty features, str_nam, already_assigned, and competing cluster/loss refinement
  td <- withr::local_tempdir()
  f_empty <- file.path(td, "f_empty.tsv")
  f_comp <- file.path(td, "f_comp.tsv")
  lib_smi <- file.path(td, "lib.smi")
  str_ste <- file.path(td, "str_ste.tsv")
  str_met <- file.path(td, "str_met.tsv")
  str_nam <- file.path(td, "str_nam.tsv")
  str_cla <- file.path(td, "str_cla.tsv")
  str_npc <- file.path(td, "str_npc.tsv")
  out_ann_e <- file.path(td, "out_ann_e.tsv")
  out_edg_e <- file.path(td, "out_edg_e.tsv")
  out_ann_c <- file.path(td, "out_ann_c.tsv")
  out_edg_c <- file.path(td, "out_edg_c.tsv")

  writeLines("feature_id\trt\tmz\tsample", f_empty)
  writeLines("CCO\tETHANOL", lib_smi)
  M_eth <- 46.04186
  mz_eth_h <- as.numeric(calculate_mz_from_mass(M_eth, "[M+H]+"))
  mz_eth_h2o <- as.numeric(calculate_mz_from_mass(M_eth, "[M+H2O+H]+"))
  mz_eth_na <- as.numeric(calculate_mz_from_mass(M_eth, "[M+Na]+"))

  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = c("F1", "F2", "F3"),
      rt = c(1.0, 1.0, 1.0),
      mz = c(mz_eth_h, mz_eth_h2o, mz_eth_na),
      sample = c("S1", "S1", "S1"),
      adduct = c("[M+H]+", NA_character_, NA_character_),
      intensity_all = c("100|200|300", "200|400|600", "150|300|450")
    ),
    f_comp,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles = "CCO",
      structure_inchikey = "LFQSCWFLJHTTHZ-UHFFFAOYSA-N",
      structure_smiles_no_stereo = "CCO",
      structure_inchikey_connectivity_layer = "LFQSCWFLJHTTHZ"
    ),
    str_ste,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles_no_stereo = "CCO",
      structure_exact_mass = M_eth,
      structure_molecular_formula = "C2H6O",
      structure_xlogp = -0.3
    ),
    str_met,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles_no_stereo = "CCO",
      structure_name = "Ethanol"
    ),
    str_nam,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_connectivity_layer = "LFQSCWFLJHTTHZ",
      structure_tax_cla_chemontid = "0000001",
      structure_tax_cla_01kin = "Organic compounds",
      structure_tax_cla_02sup = "Organic oxygen compounds",
      structure_tax_cla_03cla = "Organooxygen compounds",
      structure_tax_cla_04dirpar = "Alcohols and polyols"
    ),
    str_cla,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles_no_stereo = "CCO",
      structure_tax_npc_01pat = "Fatty acids",
      structure_tax_npc_02sup = "Small alcohols",
      structure_tax_npc_03cla = "Primary alcohols"
    ),
    str_npc,
    sep = "\t"
  )

  # Empty features file -> write_empty_annotate_masses_outputs
  testthat::with_mocked_bindings(
    sanitize_all_inputs = function(...) invisible(NULL),
    annotate_masses(
      features = f_empty,
      library = lib_smi,
      str_stereo = str_ste,
      str_met = str_met,
      str_nam = str_nam,
      str_tax_cla = str_cla,
      str_tax_npc = str_npc,
      adducts_list = list(pos = c("H1", "Na1"), neg = "H1"),
      clusters_list = list(pos = "H2O", neg = "H2O"),
      neutral_losses_list = "H2O",
      ms_mode = "pos",
      tolerance_ppm = 10,
      tolerance_rt = 0.05,
      output_annotations = out_ann_e,
      output_edges = out_edg_e
    )
  )
  expect_true(file.exists(out_ann_e))

  # Competing cluster/loss ("H2O" in both clusters_list and neutral_losses_list) + str_nam + preassigned adduct
  annotate_masses(
    features = f_comp,
    library = lib_smi,
    str_stereo = str_ste,
    str_met = str_met,
    str_nam = str_nam,
    str_tax_cla = str_cla,
    str_tax_npc = str_npc,
    adducts_list = list(pos = c("H1", "Na1"), neg = "H1"),
    clusters_list = list(pos = "H2O", neg = "H2O"),
    neutral_losses_list = "H2O",
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_rt = 0.05,
    output_annotations = out_ann_c,
    output_edges = out_edg_c
  )
  expect_true(file.exists(out_ann_c))

  # Edge cases in annotate_masses_features: all-NA preassigned adducts, NA structure_exact_mass in library, and log_adduct_breakdown without error_mz
  expect_equal(
    nrow(
      propagate_preassigned_over_adduct_edges(
        tidytable::tidytable(
          feature_id = "F1",
          adduct = "[M+H]+",
          feature_id_dest = "F2",
          adduct_dest = "[M+Na]+"
        ),
        tidytable::tidytable(feature_id = "F1", adduct = NA_character_)
      )
    ),
    0L
  )

  str_met_na <- file.path(td, "str_met_na.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles_no_stereo = c("CCO", "CCC"),
      structure_exact_mass = c(M_eth, NA_real_),
      structure_molecular_formula = c("C2H6O", "C3H8"),
      structure_xlogp = c(-0.3, 1.5)
    ),
    str_met_na,
    sep = "\t"
  )
  lib_smi_2 <- file.path(td, "lib2.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles = "CCO",
      structure_inchikey = "LFQSCWFLJHTTHZ-UHFFFAOYSA-N"
    ),
    lib_smi_2,
    sep = "\t"
  )
  loaded_na <- load_structural_library(
    library = lib_smi_2,
    str_stereo = str_ste,
    str_met = str_met_na,
    str_nam = str_nam,
    str_tax_cla = str_cla,
    str_tax_npc = str_npc,
    tolerance_ppm = 10
  )
  expect_equal(nrow(loaded_na$structures), 1L)

  expect_null(log_adduct_breakdown(tidytable::tidytable()))
  expect_null(
    log_adduct_breakdown(
      tidytable::tidytable(feature_id = "F1", adduct = "[M+H]+")
    )
  )

  # annotate_masses_enforcement edge cases
  expect_equal(
    nrow(enrich_with_structure_metadata(
      tidytable::tidytable(),
      tidytable::tidytable()
    )),
    0L
  )
  enr_no_em <- enrich_with_structure_metadata(
    combined = tidytable::tidytable(
      feature_id = "F1",
      structure_name = "Ethanol",
      error_mz = 0.001
    ),
    structure_table = tidytable::tidytable(
      structure_name = "Ethanol",
      structure_xlogp = -0.3
    )
  )
  expect_equal(nrow(enr_no_em), 1L)

  expect_identical(loss_term_atom_requirements("2"), integer())
  expect_identical(loss_term_atom_requirements("invalid$$$"), integer())
  expect_identical(adduct_loss_atom_requirements(""), integer())
  expect_identical(adduct_loss_atom_requirements("[M]+"), integer())
  expect_identical(
    adduct_loss_atom_requirements("H2O"),
    c(H = 2L, O = 1L)
  )
  testthat::with_mocked_bindings(
    parse_atomic_formula = function(...) stop("parse boom"),
    {
      expect_identical(loss_term_atom_requirements("H2O"), integer())
      expect_true(is.na(formula_satisfies_loss_requirements(
        "C6H12O6",
        c(H = 2L)
      )))
    }
  )
  testthat::with_mocked_bindings(
    normalize_adduct_string = function(...) stop("norm error"),
    expect_identical(
      adduct_loss_atom_requirements("[M-H2O+H]+"),
      c(H = 2L, O = 1L)
    )
  )
  expect_true(formula_satisfies_loss_requirements("C6H12O6", integer()))
  expect_true(is.na(formula_satisfies_loss_requirements("$$$", c(H = 2L))))

  expect_equal(
    nrow(enforce_loss_formula_compatibility(tidytable::tidytable())),
    0L
  )
  expect_equal(
    nrow(enforce_loss_formula_compatibility(tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M-H2O+H]+",
      source = "loss",
      candidate_structure_molecular_formula = "CH4",
      candidate_structure_error_mz = NA_real_
    ))),
    1L
  )

  # Redundant loss edge dropped when adduct_edges already encode the loss on both endpoints
  edg_red <- build_output_edges(
    features_table = tidytable::tidytable(feature_id = c("F1", "F2")),
    adduct_edges = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M-H2O+H]+",
      feature_id_dest = "F2",
      adduct_dest = "[M-H2O+Na]+"
    ),
    loss_edges = tidytable::tidytable(
      feature_id = "F1",
      loss = "H2O",
      feature_id_dest = "F2"
    ),
    cluster_edges = tidytable::tidytable(),
    covariance_edges = NULL,
    name_source = "feature_source",
    name_target = "feature_target"
  )
  expect_false(any(grepl("loss", edg_red$label)))

  # Without loss_term column (uses adduct requirements)
  ann_no_lt <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M-H2O+H]+", "[M+H]+"),
    source = c("loss", "loss"),
    candidate_structure_molecular_formula = c("CH4", "CH4"),
    candidate_structure_error_mz = c(0.001, 0.001)
  )
  res_no_lt <- enforce_loss_formula_compatibility(ann_no_lt)
  expect_true(is.na(res_no_lt$candidate_structure_error_mz[[1L]]))

  # Without source column and with active_mask all FALSE
  ann_no_src <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M-H2O+H]+", "[M+H]+"),
    loss_term = c(NA_character_, ""),
    candidate_structure_molecular_formula = c("CH4", "CH4"),
    candidate_structure_error_mz = c(NA_real_, 0.001)
  )
  expect_equal(nrow(enforce_loss_formula_compatibility(ann_no_src)), 2L)

  expect_equal(
    nrow(enforce_annotation_edge_adduct_agreement(
      tidytable::tidytable(),
      tidytable::tidytable()
    )),
    0L
  )
  expect_equal(
    nrow(enforce_annotation_edge_adduct_agreement(
      tidytable::tidytable(feature_id = "F1"),
      tidytable::tidytable()
    )),
    1L
  )
  expect_equal(
    nrow(enforce_annotation_edge_adduct_agreement(
      tidytable::tidytable(feature_id = "F1", adduct = "[M+H]+"),
      tidytable::tidytable(),
      baseline_adduct = NULL
    )),
    1L
  )
})

test_that(".log_top_pair_deltas falls back to 12 digits for ultra-narrow delta clusters", {
  rec <- new.env(parent = emptyenv())
  rec$logs <- character()
  local_mocked_bindings(
    log_info = function(fmt, ...) {
      msg <- if (...length() > 0L) sprintf(fmt, ...) else fmt
      rec$logs <- c(rec$logs, msg)
      invisible(NULL)
    }
  )
  pairs <- tidytable::tidytable(delta = c(100, 100 + 1e-8, 100 + 2e-8))
  expect_null(suppressWarnings(.log_top_pair_deltas(pairs)))
  expect_true(any(grepl("(100,100]", rec$logs, fixed = TRUE)))
})

## Stage helpers ----

# Two co-eluting ions of M = 200: F1 is [M+H]+ and F2 is [M+Na]+ (F2 - F1 is
# Na - H = 21.98194 Da).
stage_adducts <- list(pos = c("[M+H]+", "[M+Na]+"), neg = "[M-H]-")
stage_clusters <- list(pos = "[M]", neg = "[M]")
stage_solvents <- list(pos = character(), neg = character())

stage_load_inputs <- function(dir, rows, ms_mode = "pos") {
  features <- file.path(dir, "features.csv")
  writeLines(c("feature_id,mz,rt,sample", rows), features)
  .annotate_masses_load_inputs(
    features = features,
    ms_mode = ms_mode,
    tolerance_ppm = 10,
    tolerance_dalton = 0.0025,
    tolerance_rt = 0.02,
    adducts_list = stage_adducts,
    clusters_list = stage_clusters,
    solvents_list = stage_solvents,
    library = resolve_fixture_path("library_minimal.csv"),
    str_stereo = resolve_fixture_path("structures_stereo.csv"),
    str_met = resolve_fixture_path("structures_metadata_minimal.csv"),
    str_nam = NULL,
    str_tax_cla = resolve_fixture_path("structures_taxonomy_cla_minimal.csv"),
    str_tax_npc = resolve_fixture_path("structures_taxonomy_npc_minimal.csv")
  )
}

stage_rows <- c("F1,201.007276,5.0,S1", "F2,222.989218,5.0,S1")

stage_build_network <- function(inputs) {
  .annotate_masses_build_network(
    inputs = inputs,
    adducts_list = stage_adducts,
    clusters_list = stage_clusters,
    solvents_list = stage_solvents,
    neutral_losses_list = "H2O",
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_dalton = 0.0025,
    tolerance_rt = 0.02,
    correlation_p_threshold = 0.05
  )
}

test_that(".annotate_masses_param_paths maps every defaulted argument", {
  paths <- .annotate_masses_param_paths()

  expect_length(paths, 19L)
  expect_false("str_nam" %in% names(paths))
  expect_identical(
    names(paths),
    c(
      "features",
      "output_annotations",
      "output_edges",
      "name_source",
      "name_target",
      "library",
      "str_stereo",
      "str_met",
      "str_tax_cla",
      "str_tax_npc",
      "adducts_list",
      "clusters_list",
      "solvents_list",
      "neutral_losses_list",
      "ms_mode",
      "tolerance_ppm",
      "tolerance_dalton",
      "tolerance_rt",
      "correlation_p_threshold"
    )
  )
  expect_identical(paths$ms_mode, c("ms", "polarity"))
  expect_identical(
    paths$tolerance_dalton,
    c("ms", "tolerances", "mass", "dalton", "ms1")
  )
})

test_that(".annotate_masses_lookup_adducts keeps unique non-NA adducts in order", {
  out <- .annotate_masses_lookup_adducts(
    baseline_adducts = c("[M+H]+", "[M+Na]+"),
    multi_adducts = tidytable::tidytable(adduct = "[2M+H]+"),
    already_assigned = tidytable::tidytable(
      feature_id = c("F1", "F2"),
      adduct = c(NA, "[M+Na]+")
    ),
    adduct_edges_combined = tidytable::tidytable(
      adduct = "[M+K]+",
      adduct_dest = "[M+H]+"
    ),
    evidence_signal = list(
      hypotheses = tidytable::tidytable(adduct = "[M+H4N]+"),
      edges = tidytable::tidytable(adduct = NA_character_, adduct_dest = NA)
    )
  )
  expect_identical(
    as.vector(out),
    c("[M+H]+", "[M+Na]+", "[2M+H]+", "[M+K]+", "[M+H4N]+")
  )

  empty <- .annotate_masses_lookup_adducts(
    baseline_adducts = character(),
    multi_adducts = tidytable::tidytable(adduct = character()),
    already_assigned = tidytable::tidytable(adduct = character()),
    adduct_edges_combined = tidytable::tidytable(
      adduct = character(),
      adduct_dest = character()
    ),
    evidence_signal = list(hypotheses = NULL, edges = NULL)
  )
  expect_length(empty, 0L)
})

test_that(".annotate_masses_load_inputs loads features, library and baseline", {
  local_quiet_logging()
  dir <- withr::local_tempdir()

  inputs <- stage_load_inputs(dir, stage_rows)

  expect_named(
    inputs,
    c("features_table", "already_assigned", "lib", "baseline_adduct")
  )
  expect_identical(inputs$baseline_adduct, "[M+H]+")
  expect_identical(inputs$features_table$feature_id, c("F1", "F2"))
  expect_equal(inputs$features_table$rt_min, c(4.98, 4.98))
  expect_equal(nrow(inputs$already_assigned), 0L)
  expect_equal(inputs$lib$em_windows$exact_mass, 200)

  neg <- stage_load_inputs(dir, stage_rows, ms_mode = "neg")
  expect_identical(neg$baseline_adduct, "[M-H]-")
})

test_that(".annotate_masses_load_inputs validates first, NULL when empty", {
  local_quiet_logging()
  dir <- withr::local_tempdir()

  expect_error(
    stage_load_inputs(dir, stage_rows, ms_mode = "zwitterion"),
    class = "tima_validation_error"
  )
  expect_error(
    stage_load_inputs(dir, character()),
    class = "tima_validation_error"
  )

  # Past validation, a header-only table yields NULL (no outputs to build)
  local_mocked_bindings(.validate_annotate_masses_inputs = function(...) NULL)
  expect_null(stage_load_inputs(dir, character()))
})

test_that(".annotate_masses_build_ions pairs features and aligns adducts", {
  local_quiet_logging()
  inputs <- stage_load_inputs(withr::local_tempdir(), stage_rows)

  build <- function(already_assigned) {
    .annotate_masses_build_ions(
      features_table = inputs$features_table,
      already_assigned = already_assigned,
      adducts_list = stage_adducts,
      clusters_list = stage_clusters,
      solvents_list = stage_solvents,
      neutral_losses_list = "H2O",
      ms_mode = "pos",
      tolerance_ppm = 10,
      tolerance_dalton = 0.0025
    )
  }

  ions <- build(inputs$already_assigned)
  expect_named(ions, c("pairs", "ion_tables", "already_assigned"))
  expect_equal(nrow(ions$pairs), 1L)
  expect_identical(ions$pairs$feature_id, "F1")
  expect_identical(ions$pairs$feature_id_dest, "F2")
  expect_equal(ions$pairs$delta, 21.981942, tolerance = 1e-6)
  expect_identical(ions$ion_tables$adducts, c("[M+H]+", "[M+Na]+"))
  expect_equal(nrow(ions$already_assigned), 0L)

  assigned <- build(tidytable::tidytable(feature_id = "F1", adduct = "[M+H]+"))
  expect_identical(assigned$already_assigned$adduct, "[M+H]+")
})

test_that(".annotate_masses_build_network finds the Na/H adduct edge", {
  local_quiet_logging()
  network <- stage_build_network(
    stage_load_inputs(withr::local_tempdir(), stage_rows)
  )

  edge <- network$adduct_edges_combined
  expect_equal(nrow(edge), 1L)
  expect_identical(edge$feature_id, "F1")
  expect_identical(edge$adduct, "[M+H]+")
  expect_identical(edge$feature_id_dest, "F2")
  expect_identical(edge$adduct_dest, "[M+Na]+")
  expect_equal(nrow(network$covariance_edges), 0L)
  expect_equal(nrow(network$cluster_edges), 0L)
  expect_true(all(c("[M+H]+", "[M+Na]+") %in% network$adduct_lookup$adduct))

  far <- stage_build_network(
    stage_load_inputs(
      withr::local_tempdir(),
      c("F1,201.007276,5.0,S1", "F2,222.989218,9.0,S1")
    )
  )
  expect_equal(nrow(far$adduct_edges_combined), 0L)
})

test_that(".annotate_masses_annotate assigns M = 200 to both ions", {
  local_quiet_logging()
  inputs <- stage_load_inputs(withr::local_tempdir(), stage_rows)
  network <- stage_build_network(inputs)

  result <- .annotate_masses_annotate(
    network = network,
    inputs = inputs,
    neutral_losses_list = "H2O",
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_dalton = 0.0025
  )

  expect_named(
    result,
    c(
      "annotations",
      "adduct_edges_combined",
      "cluster_edges",
      "loss_edges",
      "covariance_edges"
    )
  )
  ann <- result$annotations[order(result$annotations$feature_id), ]
  expect_identical(ann$feature_id, c("F1", "F2"))
  expect_identical(ann$adduct, c("[M+H]+", "[M+Na]+"))
  expect_equal(ann$mass, c(200, 200), tolerance = 1e-5)
  expect_equal(nrow(result$adduct_edges_combined), 1L)
})

test_that(".annotate_masses_finish exports outputs and returns their paths", {
  local_quiet_logging()
  dir <- withr::local_tempdir()
  withr::local_dir(dir)
  inputs <- stage_load_inputs(dir, stage_rows)
  result <- .annotate_masses_annotate(
    network = stage_build_network(inputs),
    inputs = inputs,
    neutral_losses_list = "H2O",
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_dalton = 0.0025
  )
  out_ann <- file.path(dir, "annotations.tsv")
  out_edges <- file.path(dir, "edges.tsv")

  # Minimal taxonomy fixtures lack some optional columns: fread warns
  paths <- suppressWarnings(.annotate_masses_finish(
    result = result,
    inputs = inputs,
    ctx = log_operation("annotate_masses"),
    name_source = "CLUSTERID1",
    name_target = "CLUSTERID2",
    output_annotations = out_ann,
    output_edges = out_edges,
    str_stereo = resolve_fixture_path("structures_stereo.csv"),
    str_met = resolve_fixture_path("structures_metadata_minimal.csv"),
    str_tax_cla = resolve_fixture_path("structures_taxonomy_cla_minimal.csv"),
    str_tax_npc = resolve_fixture_path("structures_taxonomy_npc_minimal.csv"),
    step_params = list(step = "annotate_masses")
  ))

  expect_identical(paths, c(annotations = out_ann, edges = out_edges))
  ann <- tidytable::fread(out_ann, colClasses = "character")
  expect_identical(sort(ann$feature_id), c("F1", "F2"))
  edges <- tidytable::fread(out_edges, colClasses = "character")
  expect_equal(nrow(edges), 1L)
})
