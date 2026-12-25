# Test Suite: annotate_masses hypothesis scoring ----

library(testthat)

test_that("build_adduct_state_key_map canonicalizes summed loss/cluster text order", {
  mapped <- build_adduct_state_key_map(c(
    "[M-C3H6O3+H2O+H4N]+",
    "[M+H4N+H2O-C3H6O3]+"
  ))

  expect_equal(length(unique(mapped$state_key)), 1L)
})

test_that("discover_evidence_adduct_signal recovers multicharged ion species", {
  M <- 400
  features <- tidytable::tidytable(
    feature_id = c("F_SINGLE", "F_DOUBLE"),
    sample = c("S1", "S1"),
    rt = c(5, 5),
    mz = c(M + 1.007276, (M + (2 * 1.007276)) / 2)
  )

  out <- discover_evidence_adduct_signal(
    features_table = features,
    adducts = c("[M+H]+", "[M+2H]2+"),
    clusters = character(),
    neutral_losses = character(),
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_dalton = 0.01,
    tolerance_rt = 0.02,
    exact_masses = M
  )

  expect_true(any(
    out$hypotheses$feature_id == "F_DOUBLE" &
      out$hypotheses$adduct == "[M+2H]2+"
  ))
  expect_true(any(
    out$edges$feature_id == "F_DOUBLE" |
      out$edges$feature_id_dest == "F_DOUBLE"
  ))
})

test_that("pairwise-support filter removes modifier-bearing evidence-only adducts", {
  features <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    mz = c(100, 122),
    rt = c(1, 1),
    sample = c("S", "S")
  )
  universe <- build_adduct_universe(
    adducts_list = list(pos = c("[M+H]+", "[M+C2H3N+Na]+"), neg = c("[M-H]-")),
    clusters_list = list(pos = c("C2H3N"), neg = c("CH2O2")),
    neutral_losses_list = character(),
    polarity = "pos"
  )
  evidence_signal <- list(
    hypotheses = tidytable::tidytable(
      feature_id = c("F1", "F2", "F2"),
      adduct = c("[M+H]+", "[M+C2H3N+Na]+", "[M+2H]2+"),
      source = c("evidence", "evidence", "evidence"),
      is_preassigned = c(FALSE, FALSE, FALSE),
      adduct_support = c(2L, 2L, 2L)
    ),
    edges = tidytable::tidytable(
      feature_id = c("F1", "F1"),
      adduct = c("[M+H]+", "[M+H]+"),
      feature_id_dest = c("F2", "F2"),
      adduct_dest = c("[M+C2H3N+Na]+", "[M+2H]2+")
    )
  )

  out <- filter_modifier_evidence_by_pairwise_support(
    evidence_signal = evidence_signal,
    universe = universe,
    adduct_edges = tidytable::tidytable(
      feature_id = character(),
      adduct = character(),
      adduct_dest = character(),
      feature_id_dest = character()
    ),
    cluster_edges = tidytable::tidytable(
      feature_id = character(),
      cluster = character(),
      mass = numeric(),
      feature_id_dest = character()
    ),
    loss_edges = tidytable::tidytable(
      feature_id = character(),
      loss = character(),
      mass = numeric(),
      feature_id_dest = character()
    ),
    baseline_adduct = "[M+H]+",
    features_table = features
  )

  expect_false("[M+C2H3N+Na]+" %in% out$hypotheses$adduct)
  expect_true("[M+2H]2+" %in% out$hypotheses$adduct)
  expect_false(any(out$edges$adduct_dest == "[M+C2H3N+Na]+"))
  expect_true(any(out$edges$adduct_dest == "[M+2H]2+"))
})

test_that("conflict-resolution filter removes edge-conflicting annotation states", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F2"),
    adduct = c("[M+H]+", "[M+Na]+", "[M+Na]+", "[M+K]+"),
    source = c("pair", "pair", "pair", "pair")
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2"),
    adduct = c("[M+H]+", "[M+Na]+", "[M+Na]+"),
    adduct_dest = c("[M+Na]+", "[M+K]+", "[M+H]+"),
    feature_id_dest = c("F2", "F2", "F3")
  )

  out <- enforce_non_conflicting_annotation_states(
    annotations = annotations,
    adduct_edges = adduct_edges
  )

  expect_true(any(out$feature_id == "F1" & out$adduct == "[M+H]+"))
  expect_false(any(out$feature_id == "F1" & out$adduct == "[M+Na]+"))
  expect_true(any(out$feature_id == "F2" & out$adduct == "[M+Na]+"))
  expect_false(any(out$feature_id == "F2" & out$adduct == "[M+K]+"))
})

test_that("conflict-resolution filter ranks the adducts when there is no adduct edge", {
  # F1 carries an upstream adduct, F2 only its baseline ions
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1", "F2", "F2"),
    adduct = c("[M+H]+", "[2M+H]+", "[M+K]+", "[2M+H]+", "[M+H]+"),
    source = c("baseline", "baseline", "preassigned", "baseline", "baseline"),
    is_preassigned = c(FALSE, FALSE, TRUE, FALSE, FALSE),
    adduct_support = rep(0L, 5L),
    candidate_structure_error_mz = rep(NA_real_, 5L)
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    adduct_dest = character(),
    feature_id_dest = character()
  )

  out <- enforce_non_conflicting_annotation_states(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+",
    coverage_mode = "best_supported_conflict_free"
  )

  expect_identical(out$feature_id, c("F1", "F2"))
  expect_identical(out$adduct, c("[M+K]+", "[M+H]+"))
})

test_that("best-supported conflict-free mode keeps strongest unconstrained support", {
  annotations <- tidytable::tidytable(
    feature_id = c("ISO", "ISO", "ISO", "F1", "F2"),
    adduct = c("[M+H]+", "[M+2H]2+", "[M+Na]+", "[M+H]+", "[M+Na]+"),
    source = c("baseline", "multi", "pair", "pair", "pair"),
    adduct_support = c(0L, 1L, 3L, 1L, 1L),
    candidate_structure_error_mz = c(
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_
    )
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+H]+",
    adduct_dest = "[M+Na]+",
    feature_id_dest = "F2"
  )

  out <- enforce_non_conflicting_annotation_states(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+",
    coverage_mode = "best_supported_conflict_free"
  )

  iso <- out |> tidytable::filter(feature_id == "ISO")
  expect_equal(nrow(iso), 1L)
  expect_identical(iso$adduct[[1L]], "[M+Na]+")
})

test_that("best-supported conflict-free mode preserves support hierarchy among structure-matched unconstrained rows", {
  # F_UNC1 has structure matches on primary baseline ([M-H]-) and fallback
  # baseline adducts ([M-H+CH2O2]-, [2M-H]-): only [M-H]- should be kept.
  # F_UNC2 has an unmatched [M-H]- row (NA error) and a structure-matched
  # fallback [M-H+CH2O2]- row: the structure-matched fallback should win.
  annotations <- tidytable::tidytable(
    feature_id = c(
      "F_UNC1",
      "F_UNC1",
      "F_UNC1",
      "F_UNC2",
      "F_UNC2",
      "F1",
      "F2"
    ),
    adduct = c(
      "[M-H]-",
      "[M-H+CH2O2]-",
      "[2M-H]-",
      "[M-H]-",
      "[M-H+CH2O2]-",
      "[M-H]-",
      "[M+Cl]-"
    ),
    source = c(
      "baseline",
      "baseline",
      "baseline",
      "baseline",
      "baseline",
      "pair",
      "pair"
    ),
    adduct_support = c(0L, 0L, 0L, 0L, 0L, 1L, 1L),
    candidate_structure_error_mz = c(
      0.0005,
      0.0002,
      0.0001,
      NA_real_,
      0.0004,
      0.0001,
      0.0001
    )
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M-H]-",
    adduct_dest = "[M+Cl]-",
    feature_id_dest = "F2"
  )

  out <- enforce_non_conflicting_annotation_states(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M-H]-",
    coverage_mode = "best_supported_conflict_free"
  )

  unc1 <- out |> tidytable::filter(feature_id == "F_UNC1")
  expect_identical(nrow(unc1), 1L)
  expect_identical(unc1$adduct[[1L]], "[M-H]-")

  unc2 <- out |> tidytable::filter(feature_id == "F_UNC2")
  expect_identical(nrow(unc2), 1L)
  expect_identical(unc2$adduct[[1L]], "[M-H+CH2O2]-")
})

test_that("annotate_masses recovers doubly charged species through evidence discovery", {
  local_quiet_logging()

  M <- 180.0634
  env <- prepare_annotation_fixture_env(
    feature_fixture = "features_small.csv",
    library_fixture = "library_isotope.csv"
  )

  withr::local_dir(new = env$dirs$root)

  features_multicharge <- tidytable::tidytable(
    feature_id = c("FT_SINGLE", "FT_DOUBLE"),
    mz = c(M + 1.007276, (M + (2 * 1.007276)) / 2),
    rt = c(2.5, 2.5),
    sample = c("Sample001", "Sample001"),
    adduct = c(NA_character_, NA_character_)
  )
  utils::write.table(
    x = features_multicharge,
    file = env$features,
    sep = ",",
    row.names = FALSE,
    col.names = TRUE,
    quote = FALSE
  )

  result <- annotate_masses(
    features = env$features,
    library = env$library,
    str_stereo = env$str_stereo,
    str_met = env$str_met,
    str_tax_cla = env$str_tax_cla,
    str_tax_npc = env$str_tax_npc,
    adducts_list = list(
      pos = c("[M+H]+", "[M+2H]2+"),
      neg = c("[M-H]-")
    ),
    clusters_list = list(pos = c("H2O"), neg = c("CH2O2")),
    neutral_losses_list = character(),
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_rt = 0.02,
    output_annotations = env$output_annotations,
    output_edges = env$output_edges
  )

  annotations <- tidytable::fread(
    result[["annotations"]],
    colClasses = "character"
  )
  edges <- tidytable::fread(result[["edges"]], colClasses = "character")

  ft_double <- annotations |>
    tidytable::filter(feature_id == "FT_DOUBLE")
  expect_true("[M+2H]2+" %in% ft_double$candidate_adduct)
  expect_true(any(
    (edges$CLUSTERID1 == "FT_DOUBLE" | edges$CLUSTERID2 == "FT_DOUBLE") &
      grepl("\\[M\\+2H\\]2\\+|\\[M\\+H\\]\\+", edges$label)
  ))
})

test_that("hypothesis scoring can prefer H2O loss over H2O cluster on the same pair", {
  cluster_edges <- tidytable::tidytable(
    feature_id = c("F1", "F1", "X1"),
    cluster = c("H2O", "CH3OH", "H2O"),
    mass = c(18.0106, 32.0262, 18.0106),
    feature_id_dest = c("F2", "F3", "X2")
  )
  loss_edges <- tidytable::tidytable(
    feature_id = c("F1", "Y1", "Z1"),
    loss = c("H2O", "CO2", "H2O"),
    mass = c(18.0106, 43.9898, 18.0106),
    feature_id_dest = c("F2", "Y2", "F2")
  )

  node_hypotheses <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "X1", "X2"),
    adduct = c("[M-H2O+H]+", "[M+H]+", "[M+CH3OH+H]+", "[M+H]+", "[M+H]+"),
    source = c("loss", "pair", "cluster", "baseline", "baseline"),
    candidate_adduct_origin = c(
      "supported",
      "supported",
      "supported",
      "baseline",
      "baseline"
    ),
    adduct_support = c(3L, 2L, 1L, 0L, 0L)
  )

  out <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    node_hypotheses = node_hypotheses,
    ms_mode = "pos"
  )

  expect_false(any(
    out$cluster_edges$feature_id == "F1" &
      out$cluster_edges$feature_id_dest == "F2" &
      out$cluster_edges$cluster == "H2O"
  ))
  expect_true(any(
    out$cluster_edges$feature_id == "F1" &
      out$cluster_edges$feature_id_dest == "F3" &
      out$cluster_edges$cluster == "CH3OH"
  ))
  expect_true(any(
    out$cluster_edges$feature_id == "X1" &
      out$cluster_edges$feature_id_dest == "X2" &
      out$cluster_edges$cluster == "H2O"
  ))
  expect_true(any(
    out$loss_edges$feature_id == "F1" &
      out$loss_edges$feature_id_dest == "F2" &
      out$loss_edges$loss == "H2O"
  ))
  expect_equal(out$n_cluster_dropped, 1L)
  expect_equal(out$n_loss_dropped, 0L)
})

test_that("hypothesis scoring can prefer NH3 cluster over H3N loss aliases on the same pair", {
  cluster_edges <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    cluster = c("NH3", "NH3"),
    mass = c(17.0265, 17.0265),
    feature_id_dest = c("F2", "Z2")
  )
  loss_edges <- tidytable::tidytable(
    feature_id = "F1",
    loss = "H3N (ammonia)",
    mass = 17.0265,
    feature_id_dest = "F2"
  )
  node_hypotheses <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M+H]+", "[M+H3N+H]+"),
    source = c("pair", "cluster"),
    candidate_adduct_origin = c("supported", "supported"),
    adduct_support = c(2L, 2L)
  )

  out <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    node_hypotheses = node_hypotheses,
    ms_mode = "pos"
  )

  expect_equal(nrow(out$cluster_edges), 2L)
  expect_equal(nrow(out$loss_edges), 0L)
  expect_equal(out$n_cluster_dropped, 0L)
  expect_equal(out$n_loss_dropped, 1L)
})

test_that("hypothesis scoring tolerates ambiguous pairs without destination hypotheses", {
  cluster_edges <- tidytable::tidytable(
    feature_id = "F1",
    cluster = "H2O",
    mass = 18.0106,
    feature_id_dest = "F9"
  )
  loss_edges <- tidytable::tidytable(
    feature_id = "F1",
    loss = "H2O",
    mass = 18.0106,
    feature_id_dest = "F9"
  )
  node_hypotheses <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+H]+",
    source = "pair",
    candidate_adduct_origin = "supported",
    adduct_support = 1L
  )

  out <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    node_hypotheses = node_hypotheses,
    ms_mode = "pos"
  )

  expect_type(out$n_cluster_dropped, "integer")
  expect_type(out$n_loss_dropped, "integer")
  expect_equal(
    nrow(out$cluster_edges) + out$n_cluster_dropped,
    nrow(cluster_edges)
  )
  expect_equal(nrow(out$loss_edges) + out$n_loss_dropped, nrow(loss_edges))
})

test_that("ambiguous modifier edges are kept when annotation context is inconclusive", {
  cluster_edges <- tidytable::tidytable(
    feature_id = "F1",
    cluster = "H2O",
    mass = 18.0106,
    feature_id_dest = "F2"
  )
  loss_edges <- tidytable::tidytable(
    feature_id = "F1",
    loss = "H2O",
    mass = 18.0106,
    feature_id_dest = "F2"
  )
  node_hypotheses <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M+Na]+", "[M+K]+"),
    source = c("baseline", "baseline"),
    candidate_adduct_origin = c("baseline", "baseline"),
    adduct_support = c(0L, 0L)
  )

  out <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    node_hypotheses = node_hypotheses,
    ms_mode = "pos"
  )

  expect_equal(nrow(out$cluster_edges), 1L)
  expect_equal(nrow(out$loss_edges), 1L)
  expect_equal(out$n_cluster_dropped, 0L)
  expect_equal(out$n_loss_dropped, 0L)
})

test_that("annotate_masses_hypothesis helpers cover edge cases, covariance components, and propagation", {
  # 2. solve_consistent_adduct_assignments edge cases:
  # - edges with features missing from features_table -> nrow(edges) == 0
  res_no_f <- solve_consistent_adduct_assignments(
    adduct_edges = tidytable::tidytable(
      feature_id = "F_MISS1",
      adduct = "[M+H]+",
      feature_id_dest = "F_MISS2",
      adduct_dest = "[M+Na]+"
    ),
    features_table = tidytable::tidytable(feature_id = "F1", mz = 100.0),
    tolerance_ppm = 5,
    tolerance_dalton = 0.0025
  )
  expect_identical(nrow(res_no_f$consistent_edges), 0L)

  # - edges with invalid neutral mass (mz too small for [M+Na]+) and inconsistent edges
  res_incons <- solve_consistent_adduct_assignments(
    adduct_edges = tidytable::tidytable(
      feature_id = c("F_TINY", "F1"),
      adduct = c("[M+Na]+", "[M+H]+"),
      feature_id_dest = c("F1", "F2"),
      adduct_dest = c("[M+Na]+", "[M+Na]+")
    ),
    features_table = tidytable::tidytable(
      feature_id = c("F_TINY", "F1", "F2"),
      mz = c(5.0, 101.0073, 250.0)
    ),
    tolerance_ppm = 5,
    tolerance_dalton = NULL
  )
  expect_identical(nrow(res_incons$consistent_edges), 0L)

  # - component where a feature has multiple candidate M values (one consistent, one outlier)
  M_true <- 200.0
  mz_h <- as.numeric(calculate_mz_from_mass(M_true, "[M+H]+"))
  mz_na <- as.numeric(calculate_mz_from_mass(M_true, "[M+Na]+"))
  mz_k <- as.numeric(calculate_mz_from_mass(M_true, "[M+K]+"))
  res_cov <- solve_consistent_adduct_assignments(
    adduct_edges = tidytable::tidytable(
      feature_id = c("F1", "F1", "F1"),
      adduct = c("[M+H]+", "[M+H]+", "[M+K]+"),
      feature_id_dest = c("F2", "F3", "F3"),
      adduct_dest = c("[M+Na]+", "[M+K]+", "[M+Na]+")
    ),
    features_table = tidytable::tidytable(
      feature_id = c("F1", "F2", "F3", "F4", "F5"),
      mz = c(mz_h, mz_na, mz_k, 301.0, 323.0)
    ),
    tolerance_ppm = 10,
    tolerance_dalton = 0.01
  )
  expect_true(nrow(res_cov$consistent_edges) >= 2L)

  # 3. collect_node_adduct_hypotheses with preassigned, evidence_hypotheses = NULL,
  # covariance_edges, and both labeled (with adduct/adduct_dest) and unlabeled cluster/loss edges
  ft_3 <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F4", "F5"),
    mz = c(mz_h, mz_na, mz_h + 18.01056, 301.0, 323.0),
    rt = c(1.0, 1.0, 1.0, 1.0, 1.0)
  )
  hyps_labeled <- collect_node_adduct_hypotheses(
    adduct_edges = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+",
      feature_id_dest = "F2",
      adduct_dest = "[M+Na]+"
    ),
    cluster_edges = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+",
      cluster = "H2O",
      feature_id_dest = "F3",
      adduct_dest = "[M+H2O+H]+"
    ),
    loss_edges = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M-H2O+H]+",
      loss = "H2O",
      feature_id_dest = "F3",
      adduct_dest = "[M+H]+"
    ),
    evidence_hypotheses = NULL,
    preassigned = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+"
    ),
    baseline_adducts = character(0),
    features_table = ft_3,
    covariance_edges = tidytable::tidytable(
      feature_id = c("F1", "F4"),
      feature_id_dest = c("F4", "F5")
    )
  )
  expect_true(nrow(hyps_labeled) >= 3L)

  # Unlabeled cluster_edges and loss_edges + evidence_hypotheses missing optional columns
  hyps_unlabeled <- collect_node_adduct_hypotheses(
    adduct_edges = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+",
      feature_id_dest = "F2",
      adduct_dest = "[M+Na]+"
    ),
    cluster_edges = tidytable::tidytable(
      feature_id = "F1",
      cluster = "H2O",
      feature_id_dest = "F3"
    ),
    loss_edges = tidytable::tidytable(
      feature_id = "F1",
      loss = "H2O (water)",
      feature_id_dest = "F3"
    ),
    evidence_hypotheses = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+"
    ),
    preassigned = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+"
    ),
    baseline_adducts = "[M+H]+",
    features_table = ft_3
  )
  expect_true(nrow(hyps_unlabeled) >= 3L)

  # 4. .simplify_adduct_after_modifier, .apply_modifier_column_fast, propagate_modifier
  expect_identical(.simplify_adduct_after_modifier(character(0)), character(0))
  expect_identical(
    .simplify_adduct_after_modifier(NA_character_),
    NA_character_
  )
  expect_identical(
    .simplify_adduct_after_modifier(c(
      "NOT_BRACKET",
      "[M]+",
      "[M+H?]+",
      "[M+Zz99+H]+",
      "[M+C2H4O2-C2H4O2+H]+",
      "[M+2C2H4O2+H]+"
    )),
    c(
      "NOT_BRACKET",
      "[M]+",
      "[M+H?]+",
      "[M+Zz99+H]+",
      "[M+H]+",
      "[M+C4H8O4+H]+"
    )
  )
  expect_identical(
    .apply_modifier_column_fast(character(0), character(0), "+"),
    character(0)
  )

  base_h <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M-H2O+H]+", "[M+H2O+H]+"),
    source = c("pair", "pair"),
    is_preassigned = c(FALSE, FALSE),
    adduct_support = c(1L, 1L)
  )
  expect_true(
    nrow(propagate_modifier(
      base_hyps = base_h,
      edges = tidytable::tidytable(
        feature_id = "F1",
        feature_id_dest = "F2",
        loss = "H2O (water)"
      ),
      mod_col = "loss",
      mod_sign = "+",
      direction = "src_to_dest",
      strip_label = TRUE,
      source_label = NULL
    )) >=
      1L
  )
  expect_true(
    nrow(propagate_modifier(
      base_hyps = base_h,
      edges = tidytable::tidytable(
        feature_id = "F1",
        feature_id_dest = "F2",
        cluster = "H2O"
      ),
      mod_col = "cluster",
      mod_sign = "-",
      direction = "dest_to_src",
      strip_label = TRUE,
      source_label = NULL
    )) >=
      1L
  )
  expect_error(
    propagate_modifier(
      base_hyps = base_h,
      edges = tidytable::tidytable(
        feature_id = "F1",
        feature_id_dest = "F2",
        cluster = "H2O"
      ),
      mod_col = "cluster",
      mod_sign = "+",
      direction = "invalid"
    )
  )

  # 5. dedupe_node_hypotheses with missing is_preassigned and supported_weak duplicates
  ded_out <- dedupe_node_hypotheses(tidytable::tidytable(
    feature_id = c("F1", "F1"),
    adduct = c("[M+H]+", "[M+H]+"),
    source = c("baseline", "weak_component"),
    adduct_support = c(0L, 0L),
    candidate_adduct_origin = c("baseline", "supported_weak")
  ))
  expect_identical(nrow(ded_out), 1L)
  expect_identical(ded_out$candidate_adduct_origin, "supported_weak")

  # 6. discover_evidence_adduct_signal, filter_modifier_evidence_by_pairwise_support, evidence_adduct_requires_pairwise_support
  expect_identical(
    nrow(
      discover_evidence_adduct_signal(
        features_table = ft_3[0L, ],
        adducts = "[M+H]+",
        clusters = character(),
        neutral_losses = character(),
        ms_mode = "pos",
        tolerance_ppm = 10,
        tolerance_rt = 0.05,
        exact_masses = 200.0
      )$hypotheses
    ),
    0L
  )
  expect_identical(
    nrow(
      discover_evidence_adduct_signal(
        features_table = ft_3,
        adducts = "[M+H]+",
        candidate_adducts = "",
        clusters = character(),
        neutral_losses = character(),
        ms_mode = "pos",
        tolerance_ppm = 10,
        tolerance_rt = 0.05,
        exact_masses = 200.0
      )$hypotheses
    ),
    0L
  )
  expect_identical(
    nrow(
      discover_evidence_adduct_signal(
        features_table = ft_3,
        universe = tidytable::tidytable(),
        adducts = "[M+H]+",
        clusters = character(),
        neutral_losses = character(),
        ms_mode = "pos",
        tolerance_ppm = 10,
        tolerance_rt = 0.05,
        exact_masses = 200.0
      )$hypotheses
    ),
    0L
  )

  # filter_modifier_evidence_by_pairwise_support with 0 evidence edges
  f_pw <- filter_modifier_evidence_by_pairwise_support(
    evidence_signal = list(
      hypotheses = tidytable::tidytable(
        feature_id = "F1",
        adduct = "[M-H2O+H]+",
        source = "evidence",
        is_preassigned = FALSE,
        adduct_support = 2L
      ),
      edges = tidytable::tidytable(
        feature_id = character(),
        adduct = character(),
        feature_id_dest = character(),
        adduct_dest = character()
      )
    ),
    universe = tidytable::tidytable(),
    adduct_edges = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M-H2O+H]+",
      feature_id_dest = "F2",
      adduct_dest = "[M+Na]+"
    ),
    cluster_edges = tidytable::tidytable(),
    loss_edges = tidytable::tidytable(),
    baseline_adduct = "[M+H]+",
    features_table = tidytable::tidytable(
      feature_id = c("F1", "F2"),
      mz = c(mz_h - 18.01056, mz_na),
      rt = c(1.0, 1.0)
    )
  )
  expect_identical(nrow(f_pw$hypotheses), 1L)

  expect_false(evidence_adduct_requires_pairwise_support(NA_character_))
  expect_false(evidence_adduct_requires_pairwise_support("[M]+"))
  testthat::with_mocked_bindings(
    parse_modification_components = function(...) NULL,
    expect_false(evidence_adduct_requires_pairwise_support("[M-H2O+H]+"))
  )
  testthat::with_mocked_bindings(
    normalize_adduct_string = function(...) stop("err"),
    expect_true(evidence_adduct_requires_pairwise_support("[M-H2O+H]+"))
  )

  # 7. generate_multi_hypotheses_from_node_masses, match_candidates_to_library,
  # prune_candidates_by_network_consensus, and propagate_annotations_across_m_cliques
  expect_identical(
    nrow(generate_multi_hypotheses_from_node_masses(
      node_hypotheses = tidytable::tidytable(
        feature_id = "F1",
        adduct = "[M+H]+",
        source = "pair",
        mz = mz_h,
        rt = 1.0,
        mass = M_true
      ),
      multi_adducts = tidytable::tidytable(adduct = "[2M+H]+"),
      tolerance_ppm = 10,
      tolerance_dalton = NULL
    )),
    0L
  )

  m_cand <- match_candidates_to_library(
    candidates = tidytable::tidytable(
      feature_id = "F1",
      rt = 1.0,
      mz = mz_h,
      adduct = "[M+H]+",
      mass = M_true,
      source = "pair",
      adduct_support = 1L
    ),
    library_em = tidytable::tidytable(
      value_min = M_true - 0.01,
      value_max = M_true + 0.01,
      exact_mass = M_true
    ),
    tolerance_ppm = NULL,
    tolerance_dalton = NULL
  )
  expect_identical(nrow(m_cand), 1L)

  pruned_cand <- prune_candidates_by_network_consensus(
    matched = tidytable::tidytable(
      feature_id = c("F1", "F1"),
      adduct = c("[M+H]+", "[M+K]+"),
      source = c("pair", "multi"),
      mass = c(M_true, M_true)
    ),
    adduct_edges = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+",
      feature_id_dest = "F2",
      adduct_dest = "[M+Na]+"
    ),
    baseline_adduct = NULL
  )
  expect_identical(nrow(pruned_cand), 1L)

  # propagate_annotations_across_m_cliques edge cases
  expect_identical(
    nrow(propagate_annotations_across_m_cliques(
      annotations = tidytable::tidytable(),
      node_hypotheses = tidytable::tidytable()
    )),
    0L
  )
  nh_prop <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    mz = c(mz_h, mz_na),
    rt = c(1.0, 1.0),
    adduct = c("[M+H]+", "[M+Na]+"),
    mass = c(M_true, M_true)
  )
  attr(nh_prop, "component_membership") <- tidytable::tidytable(
    feature_id = "F1",
    component_id = "C1"
  )
  attr(nh_prop, "feature_m_map") <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    component_id = c("C1", "C1"),
    neutral_mass = c(M_true, M_true)
  )
  ann_prop <- tidytable::tidytable(
    feature_id = "F1",
    rt = 1.0,
    mz = mz_h,
    adduct = "[M+H]+",
    mass = M_true,
    structure_exact_mass = M_true,
    error_mz = 0.0,
    source = "propagated_clique_supported",
    is_preassigned = FALSE,
    candidate_adduct_origin = "supported",
    adduct_support = 0L
  )
  # Single-feature component returns unchanged
  expect_identical(
    nrow(propagate_annotations_across_m_cliques(ann_prop, nh_prop)),
    1L
  )

  # Multi-feature component with propagation + existing propagated_clique_supported + coverage_audit
  attr(nh_prop, "component_membership") <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    component_id = c("C1", "C1")
  )
  nh_prop_both <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    mz = c(mz_h, mz_h),
    rt = c(1.0, 1.0),
    adduct = c("[M+H]+", "[M+H]+"),
    mass = c(M_true, M_true)
  )
  attr(nh_prop_both, "component_membership") <- attr(
    nh_prop,
    "component_membership"
  )
  attr(nh_prop_both, "feature_m_map") <- attr(nh_prop, "feature_m_map")
  attr(ann_prop, "coverage_audit") <- list(n_input = 1L)
  prop_out <- propagate_annotations_across_m_cliques(
    annotations = ann_prop,
    node_hypotheses = nh_prop_both,
    tolerance_ppm = 10,
    tolerance_dalton = NULL
  )
  expect_identical(nrow(prop_out), 2L)
  # Calling again when F2 already has propagated_clique_supported row returns unchanged
  expect_identical(
    nrow(propagate_annotations_across_m_cliques(prop_out, nh_prop_both)),
    2L
  )
})

test_that("a pair that fits the 13C spacing is not matched to an adduct difference", {
  proton_gap <- ATOMIC_MONOISOTOPIC_MASS[["H"]]
  adduct_diffs <- tidytable::tidytable(
    Distance = proton_gap,
    Group1 = "[M]+",
    Group2 = "[M+H]+"
  )
  # Two m/z 600 ions 13C apart, and two m/z 300 ions one hydrogen apart,
  # each with a 10 ppm window
  pairs <- tidytable::tidytable(
    feature_id = c("MONO", "RADICAL"),
    feature_id_dest = c("ISO", "PROTONATED"),
    delta_min = c(ISOTOPE_MASS_SHIFT_DALTONS - 0.006, proton_gap - 0.003),
    delta_max = c(ISOTOPE_MASS_SHIFT_DALTONS + 0.006, proton_gap + 0.003)
  )
  matched <- match_pairs_to_adduct_diffs(pairs, adduct_diffs)
  expect_identical(matched$feature_id, "RADICAL")
})

test_that("filter_modifier_evidence_by_pairwise_support uses the given tolerances", {
  adducts <- c("[M+H]+", "[M+C2H3N+H]+")
  features <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    rt = 1,
    mz = c(
      calculate_mz_from_mass(300, adducts[[1L]]),
      calculate_mz_from_mass(300, adducts[[2L]]) + 0.004
    ),
    adduct = NA_character_,
    sample = "s"
  )
  edges <- tidytable::tidytable(
    feature_id = "F1",
    adduct = adducts[[1L]],
    feature_id_dest = "F2",
    adduct_dest = adducts[[2L]]
  )
  kept <- function(tolerance_dalton) {
    out <- filter_modifier_evidence_by_pairwise_support(
      evidence_signal = list(
        hypotheses = tidytable::tidytable(
          feature_id = c("F1", "F2"),
          adduct = adducts,
          source = "evidence",
          is_preassigned = FALSE,
          adduct_support = 1L
        ),
        edges = edges
      ),
      universe = NULL,
      adduct_edges = edges,
      cluster_edges = tidytable::tidytable(
        feature_id = character(),
        cluster = character(),
        mass = numeric(),
        feature_id_dest = character()
      ),
      loss_edges = tidytable::tidytable(
        feature_id = character(),
        loss = character(),
        mass = numeric(),
        feature_id_dest = character()
      ),
      baseline_adduct = adducts[[1L]],
      features_table = features,
      tolerance_ppm = 10,
      tolerance_dalton = tolerance_dalton
    )
    adducts[[2L]] %in% out$hypotheses$adduct
  }
  expect_true(kept(0.01))
  expect_false(kept(0.0025))
})

test_that("the hypothesis refinement keeps intensity covariance as evidence", {
  passed <- new.env()
  build <- build_annotate_masses_candidate_hypotheses
  local_mocked_bindings(
    build_annotate_masses_candidate_hypotheses = function(...) {
      key <- paste0("call_", length(passed) + 1L)
      passed[[key]] <- list(...)$covariance_edges
      build(...)
    }
  )
  covariance <- tidytable::tidytable(
    feature_id = "F1",
    feature_id_dest = "F2"
  )
  .refine_annotate_masses_hypotheses(
    adduct_edges_combined = tidytable::tidytable(
      feature_id = "F1",
      adduct = "[M+H]+",
      feature_id_dest = "F2",
      adduct_dest = "[M+Na]+"
    ),
    cluster_edges = tidytable::tidytable(
      feature_id = c("F1", "F1"),
      cluster = "H2O",
      mass = 18.0105647,
      feature_id_dest = c("F3", "F9")
    ),
    loss_edges = tidytable::tidytable(
      feature_id = "F1",
      loss = "H2O",
      mass = 18.0105647,
      feature_id_dest = "F3"
    ),
    evidence_hypotheses = NULL,
    already_assigned = tidytable::tidytable(
      feature_id = character(),
      adduct = character()
    ),
    baseline_adducts = "[M+H]+",
    features_table = tidytable::tidytable(
      feature_id = c("F1", "F2", "F3"),
      rt = 1,
      mz = c(301.1410, 323.1229, 283.1304),
      adduct = NA_character_,
      sample = "s"
    ),
    multi_adducts = tidytable::tidytable(
      adduct = character(),
      n_mer = integer(),
      z = integer()
    ),
    adduct_lookup = NULL,
    neutral_losses_list = "H2O",
    clusters = "H2O",
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_dalton = 0.0025,
    covariance_edges = covariance
  )
  expect_identical(
    unname(mget(ls(passed), passed)),
    list(covariance, covariance)
  )
})
