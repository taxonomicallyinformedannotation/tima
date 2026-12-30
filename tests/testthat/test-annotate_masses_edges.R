# Test Suite: annotate_masses edge consistency ----

library(testthat)

test_that("join_couples_with_neutral_losses preserves neutral-loss mass values", {
  df_couples_diff <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+H]+",
    feature_id_dest = "F2",
    adduct_dest = "[M+Na]+",
    delta_min = 17.9,
    delta_max = 18.1
  )
  neutral_losses <- tidytable::tidytable(
    loss = c("H2O loss", "NH3 loss"),
    mass = c(18.010565, 17.026549)
  )

  out <- join_couples_with_neutral_losses(df_couples_diff, neutral_losses)

  expect_equal(nrow(out), 1L)
  expect_equal(out$loss[[1L]], "H2O loss")
  expect_equal(out$mass[[1L]], 18.010565, tolerance = 1e-8)
})

test_that("annotate_masses keeps neutral-loss edges even when adduct-pair edge exists", {
  local_quiet_logging()

  env <- prepare_annotation_fixture_env(
    feature_fixture = "features_overlap_adduct_nh3.csv",
    library_fixture = "library_overlap_adduct_nh3.csv"
  )

  withr::local_dir(new = env$dirs$root)

  result <- annotate_masses(
    features = env$features,
    library = env$library,
    str_stereo = env$str_stereo,
    str_met = env$str_met,
    str_tax_cla = env$str_tax_cla,
    str_tax_npc = env$str_tax_npc,
    adducts_list = list(pos = c("[M+H]+", "[M+NH4]+"), neg = c("[M-H]-")),
    clusters_list = list(pos = c("[M]"), neg = c("[M]")),
    neutral_losses_list = c("NH3"),
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_rt = 0.02,
    output_annotations = env$output_annotations,
    output_edges = env$output_edges
  )

  edges <- tidytable::fread(result[["edges"]], colClasses = "character")

  expect_true(any(edges$label == "[M+H]+ _ [M+H4N]+"))
  expect_true(any(edges$label == "NH3 loss"))
})

test_that("annotate_masses keeps direct modifier edges when adduct-pair edges are absent", {
  local_quiet_logging()

  temp_dir <- tempfile("annotate_masses_modifier_only_")
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(temp_dir, recursive = TRUE, force = TRUE), add = TRUE)
  on.exit(unlink("data", recursive = TRUE, force = TRUE), add = TRUE)

  mz_base <- calculate_mz_from_mass(200, "[M+H]+")
  mz_loss <- mz_base + calculate_formula_mass("H2O")
  mz_cluster <- mz_base + calculate_formula_mass("Na")

  features <- tidytable::tidytable(
    feature_id = c("F_BASE", "F_LOSS", "F_CLUSTER"),
    mz = c(mz_base, mz_loss, mz_cluster),
    rt = c(5, 5, 5),
    sample = c("S1", "S1", "S1")
  )

  features_file <- file.path(temp_dir, "features.tsv")
  tidytable::fwrite(features, features_file, sep = "\t")

  library_file <- copy_fixture_to(
    "library_minimal.csv",
    file.path(temp_dir, "library.tsv")
  )
  str_stereo <- copy_fixture_to(
    "structures_stereo.csv",
    file.path(temp_dir, "structures_stereo.tsv")
  )
  str_met <- copy_fixture_to(
    "structures_metadata_minimal.csv",
    file.path(temp_dir, "structures_metadata.tsv")
  )
  str_tax_cla <- copy_fixture_to(
    "structures_taxonomy_cla_minimal.csv",
    file.path(temp_dir, "structures_taxonomy_cla.tsv")
  )
  str_tax_npc <- copy_fixture_to(
    "structures_taxonomy_npc_minimal.csv",
    file.path(temp_dir, "structures_taxonomy_npc.tsv")
  )

  result <- suppressWarnings(annotate_masses(
    features = features_file,
    library = library_file,
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc,
    adducts_list = list(pos = c("[M+H]+"), neg = c("[M-H]-")),
    clusters_list = list(pos = c("Na"), neg = character()),
    solvents_list = list(pos = character(), neg = character()),
    neutral_losses_list = c("H2O"),
    ms_mode = "pos",
    tolerance_ppm = 10,
    tolerance_rt = 0.02,
    output_annotations = file.path(temp_dir, "annotations.tsv"),
    output_edges = file.path(temp_dir, "edges.tsv")
  ))

  edges <- tidytable::fread(result[["edges"]], colClasses = "character")

  expect_true(any(edges$label == "H2O loss"))
  expect_true(any(edges$label == "+Na cluster"))
  expect_false(any(grepl(" _ ", edges$label, fixed = TRUE)))
})

test_that("canonicalize_adduct_notation keeps carrier terms last", {
  out <- canonicalize_adduct_notation("[M+H+H2O]+")
  expect_equal(out, "[M+H2O+H]+")
})

test_that("propagate_modifier dest_to_src transfers precursor loss hypotheses to product", {
  base_hyps <- tidytable::tidytable(
    feature_id = "PREC",
    adduct = "[M+H]+",
    source = "pair",
    is_preassigned = FALSE,
    candidate_adduct_origin = "supported"
  )
  loss_edges <- tidytable::tidytable(
    feature_id = "PROD",
    feature_id_dest = "PREC",
    loss = "H2O"
  )

  out <- propagate_modifier(
    base_hyps = base_hyps,
    edges = loss_edges,
    mod_col = "loss",
    mod_sign = "-",
    direction = "dest_to_src",
    strip_label = TRUE,
    source_label = "loss"
  )

  expect_equal(out$feature_id[[1L]], "PROD")
  expect_equal(out$adduct[[1L]], "[M-H2O+H]+")
  expect_equal(out$source[[1L]], "loss")
})

test_that("propagate_modifier src_to_dest can recover precursor from product-side loss hypothesis", {
  base_hyps <- tidytable::tidytable(
    feature_id = "PROD",
    adduct = "[M-H2O+H]+",
    source = "pair",
    is_preassigned = FALSE,
    candidate_adduct_origin = "supported"
  )
  loss_edges <- tidytable::tidytable(
    feature_id = "PROD",
    feature_id_dest = "PREC",
    loss = "H2O"
  )

  out <- propagate_modifier(
    base_hyps = base_hyps,
    edges = loss_edges,
    mod_col = "loss",
    mod_sign = "+",
    direction = "src_to_dest",
    strip_label = TRUE,
    source_label = "loss"
  )

  expect_equal(out$feature_id[[1L]], "PREC")
  expect_equal(out$adduct[[1L]], "[M+H]+")
  expect_equal(out$source[[1L]], "loss")
})

test_that("propagate_preassigned_over_adduct_edges propagates in both directions", {
  adduct_edges <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M+H]+", "[M+Na]+"),
    adduct_dest = c("[M+Na]+", "[M+K]+"),
    feature_id_dest = c("F2", "F3")
  )
  preassigned <- tidytable::tidytable(
    feature_id = c("F1", "F3"),
    adduct = c("[M+H]+", "[M+K]+")
  )

  out <- propagate_preassigned_over_adduct_edges(adduct_edges, preassigned)

  expect_true(any(out$feature_id == "F2" & out$adduct == "[M+Na]+"))
  expect_equal(
    nrow(out |> tidytable::filter(feature_id == "F2", adduct == "[M+Na]+")),
    1L
  )
})

test_that("extract_preassigned_adducts accepts upstream candidate_adduct values", {
  features_table <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_adduct = c("[M+H]+", NA_character_)
  )

  out <- extract_preassigned_adducts(features_table)

  expect_true(any(out$feature_id == "F1" & out$adduct == "[M+H]+"))
})

test_that("extract_preassigned_adducts expands multi-valued adduct cells", {
  features_table <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_adduct = c("[M+H]+|[M+Na]+", "[M+K]+/[M+H]+"),
    adduct = c(NA_character_, NA_character_)
  )

  out <- extract_preassigned_adducts(features_table)

  f1 <- out |> tidytable::filter(feature_id == "F1")
  f2 <- out |> tidytable::filter(feature_id == "F2")
  expect_true("[M+H]+" %in% f1$adduct)
  expect_true("[M+Na]+" %in% f1$adduct)
  expect_true("[M+K]+" %in% f2$adduct)
  expect_true("[M+H]+" %in% f2$adduct)
})

test_that("dedupe_node_hypotheses keeps preassigned provenance even if pair source wins", {
  hyps <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    adduct = c("[M+H]+", "[M+H]+"),
    source = c("pair", "preassigned"),
    is_preassigned = c(FALSE, TRUE),
    adduct_support = c(2L, 0L)
  )

  out <- dedupe_node_hypotheses(hyps)

  expect_equal(nrow(out), 1L)
  expect_true(isTRUE(out$is_preassigned[[1L]]))
  expect_equal(out$source[[1L]], "pair")
})

test_that("prune_candidates_by_network_consensus keeps rows flagged as preassigned", {
  matched <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    rt = c(1, 1),
    mz = c(100, 100),
    adduct = c("[M+H]+", "[M+Na]+"),
    mass = c(99, 99),
    source = c("pair", "pair"),
    is_preassigned = c(TRUE, FALSE),
    adduct_support = c(0L, 0L),
    structure_exact_mass = c(99, 99),
    error_mz = c(0, 0)
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+Na]+",
    adduct_dest = "[M+K]+",
    feature_id_dest = "F2"
  )

  out <- prune_candidates_by_network_consensus(
    matched = matched,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+"
  )

  expect_true(any(out$adduct == "[M+H]+"))
  expect_true(any(out$adduct == "[M+Na]+"))
})

test_that("prune_candidates_by_network_consensus matches support by adduct state key", {
  matched <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    rt = c(1, 1),
    mz = c(100, 100),
    adduct = c("[M+H2O+H]+", "[M+K]+"),
    mass = c(99, 99),
    source = c("pair", "pair"),
    is_preassigned = c(FALSE, FALSE),
    adduct_support = c(0L, 0L),
    structure_exact_mass = c(99, 99),
    error_mz = c(0, 0)
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+H2O+H]+",
    adduct_dest = "[M+Na]+",
    feature_id_dest = "F2"
  )

  out <- prune_candidates_by_network_consensus(
    matched = matched,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+"
  )

  expect_true(any(out$adduct == "[M+H2O+H]+"))
  expect_false(any(out$adduct == "[M+K]+"))
})

test_that("enforce_annotation_edge_adduct_agreement keeps enforced-origin rows", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M+H]+", "[2M+Fe]2+"),
    candidate_adduct_origin = c("enforced", "supported"),
    source = c("baseline", "multi")
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    adduct_dest = character(),
    feature_id_dest = character()
  )

  out <- enforce_annotation_edge_adduct_agreement(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+"
  )

  expect_true(any(out$feature_id == "F1" & out$adduct == "[M+H]+"))
  expect_false(any(out$feature_id == "F2" & out$adduct == "[2M+Fe]2+"))
})

test_that("enforce_annotation_edge_adduct_agreement keeps preassigned-origin rows", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M+H]+", "[2M+Fe]2+"),
    candidate_adduct_origin = c("preassigned", "supported"),
    source = c("preassigned", "multi")
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    adduct_dest = character(),
    feature_id_dest = character()
  )

  out <- enforce_annotation_edge_adduct_agreement(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+"
  )

  expect_true(any(out$feature_id == "F1" & out$adduct == "[M+H]+"))
  expect_false(any(out$feature_id == "F2" & out$adduct == "[2M+Fe]2+"))
})

test_that("enforce_annotation_edge_adduct_agreement keeps edge-supported and safe adducts", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F4"),
    adduct = c("[M+H]+", "[M+Na]+", "[2M+Fe]2+", "[M+K]+"),
    source = c("pair", "baseline", "multi", "preassigned")
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+H]+",
    adduct_dest = "[M+Na]+",
    feature_id_dest = "F5"
  )

  out <- enforce_annotation_edge_adduct_agreement(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+"
  )

  expect_true(any(out$feature_id == "F1" & out$adduct == "[M+H]+"))
  expect_true(any(out$feature_id == "F2" & out$adduct == "[M+Na]+"))
  expect_true(any(out$feature_id == "F4" & out$adduct == "[M+K]+"))
  expect_false(any(out$feature_id == "F3" & out$adduct == "[2M+Fe]2+"))
})

test_that("enforce_annotation_edge_adduct_agreement matches equivalent adduct orderings", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M+H2O+H]+", "[2M+Fe]2+"),
    source = c("pair", "multi")
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M+H2O+H]+",
    adduct_dest = "[M+Na]+",
    feature_id_dest = "F9"
  )

  out <- enforce_annotation_edge_adduct_agreement(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+"
  )

  expect_true(any(out$feature_id == "F1" & out$adduct == "[M+H2O+H]+"))
  expect_false(any(out$feature_id == "F2" & out$adduct == "[2M+Fe]2+"))
})

test_that("enforce_annotation_edge_adduct_agreement keeps neutral-loss-derived adducts", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M-C6H10O5+H]+", "[2M+Fe]2+"),
    source = c("loss", "multi")
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    adduct_dest = character(),
    feature_id_dest = character()
  )

  out <- enforce_annotation_edge_adduct_agreement(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+"
  )

  expect_true(any(out$feature_id == "F1" & out$adduct == "[M-C6H10O5+H]+"))
  expect_false(any(out$feature_id == "F2" & out$adduct == "[2M+Fe]2+"))
})

test_that("retain_supported_single_m_edges assigns connected components consistently", {
  adduct_edges <- tidytable::tidytable(
    feature_id = c("F1", "F3"),
    adduct = c("[M+H]+", "[M+H]+"),
    adduct_dest = c("[M+Na]+", "[M+H]+"),
    feature_id_dest = c("F2", "F4")
  )
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F4", "F5"),
    adduct = c("[M+H]+", "[M+Na]+", "[M+H]+", "[M+H]+", "[M+H]+")
  )

  out <- retain_supported_single_m_edges(
    adduct_edges = adduct_edges,
    cluster_edges = tidytable::tidytable(),
    loss_edges = tidytable::tidytable(),
    annotations = annotations,
    tolerance_ppm = 10,
    tolerance_dalton = 0.01
  )

  comp_f1_f2 <- out$annotations$component_id[
    out$annotations$feature_id %in% c("F1", "F2")
  ]
  comp_f3_f4 <- out$annotations$component_id[
    out$annotations$feature_id %in% c("F3", "F4")
  ]

  expect_true(length(unique(comp_f1_f2)) == 1L)
  expect_true(length(unique(comp_f3_f4)) == 1L)
  expect_false(comp_f1_f2[[1L]] == comp_f3_f4[[1L]])
  expect_true(any(
    out$annotations$feature_id == "F5" &
      out$annotations$component_id == "M_singleton_F5"
  ))
})

test_that("enforce_annotation_edge_adduct_agreement keeps candidates when feature has no edge support", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    adduct = c("[M+Na]+", "[M+K]+"),
    source = c("pair", "pair")
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    adduct_dest = character(),
    feature_id_dest = character()
  )

  out <- enforce_annotation_edge_adduct_agreement(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+"
  )

  expect_equal(nrow(out), 2L)
  expect_true("[M+Na]+" %in% out$adduct)
  expect_true("[M+K]+" %in% out$adduct)
})

test_that("enforce_loss_formula_compatibility demotes incompatible loss-based structural matches", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M-C6H10O5+H]+", "[M-H2O+H]+"),
    candidate_structure_molecular_formula = c("C5H12O6", "C10H20O5"),
    candidate_structure_error_mz = c("0.001", "0.002"),
    candidate_structure_name = c("hexose", "hydrated"),
    candidate_library = c("TIMA MS1", "TIMA MS1"),
    source = c("loss", "loss"),
    loss_term = c("C6H10O5", "H2O")
  )

  out <- enforce_loss_formula_compatibility(annotations)

  row_f1 <- out |> tidytable::filter(feature_id == "F1")
  row_f2 <- out |> tidytable::filter(feature_id == "F2")
  expect_true(is.na(row_f1$candidate_structure_error_mz[[1L]]))
  expect_true(is.na(row_f1$candidate_structure_name[[1L]]))
  expect_true(is.na(row_f1$candidate_library[[1L]]))
  expect_false(is.na(row_f2$candidate_structure_error_mz[[1L]]))
})

test_that("enforce_loss_formula_compatibility keeps rows when formula is unavailable", {
  annotations <- tidytable::tidytable(
    feature_id = "F1",
    adduct = "[M-H2O+H]+",
    candidate_structure_molecular_formula = NA_character_,
    candidate_structure_error_mz = "0.001",
    candidate_structure_name = "unknown_formula",
    candidate_library = "TIMA MS1",
    source = "loss",
    loss_term = "H2O"
  )

  out <- enforce_loss_formula_compatibility(annotations)

  expect_false(is.na(out$candidate_structure_error_mz[[1L]]))
  expect_false(is.na(out$candidate_structure_name[[1L]]))
  expect_false(is.na(out$candidate_library[[1L]]))
})

test_that("loss_term_atom_requirements extracts multiplicities correctly", {
  req <- loss_term_atom_requirements("2H2O")
  expect_equal(unname(req["H"]), 4L)
  expect_equal(unname(req["O"]), 2L)
})

test_that("adduct_loss_atom_requirements remains a backwards-compatible alias", {
  req <- adduct_loss_atom_requirements("[M-C6H10O5+H]+")
  expect_equal(unname(req["C"]), 6L)
  expect_equal(unname(req["H"]), 10L)
  expect_equal(unname(req["O"]), 5L)
})

test_that("apply_adduct_consistency_filter keeps sparse single-hypothesis edges in conditional mode", {
  df_add <- tidytable::tidytable(
    feature_id = c("F1"),
    adduct = c("[M+H]+"),
    adduct_dest = c("[M+Na]+"),
    feature_id_dest = c("F2")
  )

  out <- apply_adduct_consistency_filter(
    df_add = df_add
  )

  expect_equal(nrow(out), 1L)
})

test_that("apply_adduct_consistency_filter prunes ambiguous unsupported edges", {
  df_add <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1", "F2", "F3", "F2"),
    adduct = c("A", "X", "A", "A", "A", "A"),
    adduct_dest = c("B", "Y", "B", "B", "B", "B"),
    feature_id_dest = c("F2", "F2", "F3", "F4", "F4", "F4")
  )

  out <- apply_adduct_consistency_filter(
    df_add = df_add
  )

  expect_true(any(out$feature_id == "F1" & out$adduct == "A"))
  expect_false(any(out$feature_id == "F1" & out$adduct == "X"))
})

test_that("enforce_graph_adduct_consistency removes impossible combinations", {
  df_add <- tidytable::tidytable(
    feature_id = c("1879", "1884", "1911", "1879"),
    adduct = c("[M]+", "[M+H]+", "[M+H2O+Na]+", "[M-H2+H2O+Fe]+"),
    adduct_dest = c(
      "[M+NaCl+Na]+",
      "[M+H2O+Na]+",
      "[M+H2O+K]+",
      "[M+NaCl+K]+"
    ),
    feature_id_dest = c("1889", "1911", "1889", "1884")
  )

  out <- enforce_graph_adduct_consistency(df_add)

  expect_lte(nrow(out), 2L)

  node_states <- tidytable::bind_rows(
    out |>
      tidytable::transmute(feature_id, adduct),
    out |>
      tidytable::transmute(feature_id = feature_id_dest, adduct = adduct_dest)
  ) |>
    tidytable::distinct() |>
    tidytable::count(feature_id, name = "n_states")

  expect_true(all(node_states$n_states <= 1L))
})

test_that("enforce_graph_adduct_consistency keeps exotic edge when it is consistent", {
  df_add <- tidytable::tidytable(
    feature_id = c("A"),
    adduct = c("[M-H2+H2O+Fe]+"),
    adduct_dest = c("[M+NaCl+K]+"),
    feature_id_dest = c("B")
  )

  out <- enforce_graph_adduct_consistency(df_add)

  expect_equal(nrow(out), 1L)
  expect_equal(out$adduct[[1L]], "[M-H2+H2O+Fe]+")
  expect_equal(out$adduct_dest[[1L]], "[M+NaCl+K]+")
})

test_that("enforce_graph_adduct_consistency removes impossible combinations in larger graphs", {
  # 5-node cycle where each node also gets a conflicting alternative state.
  df_add <- tidytable::tidytable(
    feature_id = c(
      "A",
      "B",
      "C",
      "D",
      "E", # coherent cycle
      "A",
      "B",
      "C",
      "D",
      "E" # conflicting alternatives
    ),
    adduct = c(
      "[M]+",
      "[M+H]+",
      "[M+Na]+",
      "[M+K]+",
      "[M+H4N]+",
      "[M+Cu]+",
      "[M+H2O+H]+",
      "[M+NaCl+Na]+",
      "[M-H2+H2O+Fe]+",
      "[M+H2O+K]+"
    ),
    adduct_dest = c(
      "[M+H]+",
      "[M+Na]+",
      "[M+K]+",
      "[M+H4N]+",
      "[M]+",
      "[M+Na]+",
      "[M+K]+",
      "[M+H4N]+",
      "[M]+",
      "[M+H]+"
    ),
    feature_id_dest = c(
      "B",
      "C",
      "D",
      "E",
      "A",
      "C",
      "D",
      "E",
      "A",
      "B"
    )
  )

  out <- enforce_graph_adduct_consistency(df_add)

  node_states <- tidytable::bind_rows(
    out |>
      tidytable::transmute(feature_id, adduct),
    out |>
      tidytable::transmute(feature_id = feature_id_dest, adduct = adduct_dest)
  ) |>
    tidytable::distinct() |>
    tidytable::count(feature_id, name = "n_states")

  # Strong invariant: no feature can keep more than one adduct state.
  expect_true(all(node_states$n_states <= 1L))
})

test_that("enforce_graph_adduct_consistency exposes audit metadata", {
  df_add <- tidytable::tidytable(
    feature_id = c("X", "X"),
    adduct = c("[M]+", "[M+Cu]+"),
    adduct_dest = c("[M+H]+", "[M+H]+"),
    feature_id_dest = c("Y", "Y")
  )

  out <- enforce_graph_adduct_consistency(df_add)
  audit <- attr(out, "consistency_audit")

  expect_true(is.list(audit))
  expect_true(all(c("n_input", "n_kept", "n_dropped") %in% names(audit)))
  expect_equal(audit$n_input, 2L)
  expect_equal(audit$n_kept + audit$n_dropped, audit$n_input)
})

test_that("enforce_graph_adduct_consistency does not split equivalent H2O text forms", {
  df_add <- tidytable::tidytable(
    feature_id = c("A", "B"),
    adduct = c("[M+H2O+H]+", "[M+H2O+H]+"),
    adduct_dest = c("[M+H2O+H]+", "[M+H2O+Na]+"),
    feature_id_dest = c("B", "C")
  )

  out <- enforce_graph_adduct_consistency(df_add)

  expect_equal(nrow(out), 2L)
})

test_that("filter_modifier_edges_by_assigned_adducts drops unsupported cluster/loss edges", {
  assigned <- tidytable::tidytable(
    feature_id = c("A", "B", "C", "D"),
    adduct = c("[M+H]+", "[M+H2O+H]+", "[M-H2O+H]+", "[M+Na]+")
  )
  cluster_edges <- tidytable::tidytable(
    feature_id = c("A", "A"),
    cluster = c("H2O", "H2O"),
    mass = c(18.0106, 18.0106),
    feature_id_dest = c("B", "D")
  )
  loss_edges <- tidytable::tidytable(
    feature_id = c("C", "D"),
    loss = c("H2O", "H2O"),
    mass = c(18.0106, 18.0106),
    feature_id_dest = c("A", "B")
  )

  out <- filter_modifier_edges_by_assigned_adducts(
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    assigned_nodes = assigned
  )

  expect_true(any(
    out$cluster_edges$feature_id == "A" &
      out$cluster_edges$feature_id_dest == "B"
  ))
  expect_false(any(
    out$cluster_edges$feature_id == "A" &
      out$cluster_edges$feature_id_dest == "D"
  ))
  expect_true(any(
    out$loss_edges$feature_id == "C" &
      out$loss_edges$feature_id_dest == "A"
  ))
  expect_false(any(
    out$loss_edges$feature_id == "D" &
      out$loss_edges$feature_id_dest == "B"
  ))
})

test_that("filter_modifier_edges_by_assigned_adducts keeps edges when endpoint assignments are missing", {
  assigned <- tidytable::tidytable(
    feature_id = "A",
    adduct = "[M+H]+"
  )
  cluster_edges <- tidytable::tidytable(
    feature_id = "A",
    cluster = "H2O",
    mass = 18.0106,
    feature_id_dest = "X"
  )
  loss_edges <- tidytable::tidytable(
    feature_id = "X",
    loss = "H2O",
    mass = 18.0106,
    feature_id_dest = "A"
  )

  out <- filter_modifier_edges_by_assigned_adducts(
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    assigned_nodes = assigned
  )

  expect_equal(nrow(out$cluster_edges), 1L)
  expect_equal(nrow(out$loss_edges), 1L)
})

test_that("modifier edges need singly charged ions", {
  # [M+H2]2+ loses H2O at an m/z difference of 9.005, not 18.011
  edges <- tidytable::tidytable(
    feature_id = c("doubly", "either", "singly"),
    mass = 18.0106,
    feature_id_dest = "X"
  )
  out <- filter_modifier_edges_by_assigned_adducts(
    cluster_edges = tidytable::mutate(edges, cluster = "H2O"),
    loss_edges = tidytable::mutate(edges, loss = "H2O"),
    assigned_nodes = tidytable::tidytable(
      feature_id = c("doubly", "either", "either", "singly"),
      adduct = c("[M+H2]2+", "[M+H2]2+", "[M+H]+", "[M+H]+")
    )
  )
  expect_identical(out$cluster_edges$feature_id, c("either", "singly"))
  expect_identical(out$loss_edges$feature_id, c("either", "singly"))

  propagated <- .collect_modifier_node_hypotheses(
    base_hyps = tidytable::tidytable(
      feature_id = c("doubly", "either", "either"),
      adduct = c("[M+H2]2+", "[M+H2]2+", "[M+H]+"),
      source = "pair",
      is_preassigned = FALSE,
      adduct_support = 1L,
      candidate_adduct_origin = "supported"
    ),
    edges = tidytable::tidytable(
      feature_id = "fragment",
      loss = "H2O",
      mass = 18.0106,
      feature_id_dest = c("doubly", "either")
    ),
    mod_col = "loss",
    source_label = "loss"
  )
  expect_identical(propagated$adduct, "[M-H2O+H]+")
})

test_that("discover_annotate_masses_edge_sets evaluates baseline_adduct in pos and neg modes and resolves neg-mode modifier ambiguities", {
  M_test <- 200.1
  for (mode in c("pos", "neg")) {
    ad_base <- if (mode == "pos") "[M+H]+" else "[M-H]-"
    ad_mod <- if (mode == "pos") "[M+H2O+H]+" else "[M+H2O-H]-"
    ion_tables <- build_annotate_masses_ion_tables(
      adducts_list = list(pos = c("H1", "Na1"), neg = c("H1")),
      clusters_list = list(pos = "H2O", neg = "H2O"),
      solvents_list = list(pos = character(0), neg = character(0)),
      neutral_losses_list = character(0),
      ms_mode = mode
    )
    mz1 <- as.numeric(calculate_mz_from_mass(M_test, ad_base))
    mz2 <- as.numeric(calculate_mz_from_mass(M_test, ad_mod))
    ft <- tidytable::tidytable(
      feature_id = c("F1", "F2"),
      rt = c(1.0, 1.0),
      rt_min = c(0.95, 0.95),
      rt_max = c(1.05, 1.05),
      mz = c(mz1, mz2),
      sample = c("S1", "S1")
    )
    pairs <- build_feature_pairs_within_rt(
      df_rt_tol = ft,
      df_fea_min = ft,
      tolerance_ppm = 10,
      tolerance_dalton = 0.01
    )
    res <- discover_annotate_masses_edge_sets(
      pairs = pairs,
      features_table = ft,
      transition_tables = list(
        adduct_diffs = ion_tables$adduct_diffs,
        cluster_transitions = ion_tables$cluster_transitions,
        loss_transitions = ion_tables$loss_transitions
      ),
      adducts = ion_tables$adducts,
      evidence_seed_adducts = unique(c(
        ion_tables$evidence_seed_adducts,
        ad_mod
      )),
      clusters = ion_tables$clusters,
      neutral_losses_list = character(0),
      ms_mode = mode,
      tolerance_ppm = 10,
      tolerance_rt = 0.05,
      tolerance_dalton = 0.01,
      exact_masses = M_test
    )
    expect_equal(nrow(res$cluster_edges), 1L)
    expect_equal(nrow(res$evidence_signal$hypotheses), 2L)
  }

  c_edg <- tidytable::tidytable(
    feature_id = "F1",
    cluster = "H2O",
    mass = 18.01056,
    feature_id_dest = "F2"
  )
  l_edg <- tidytable::tidytable(
    feature_id = "F1",
    loss = "H2O",
    mass = 18.01056,
    feature_id_dest = "F2"
  )
  hyps <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M-H]-", "[M+H2O-H]-"),
    source = c("pair", "pair"),
    candidate_adduct_origin = c("supported", "supported"),
    adduct_support = c(2L, 2L)
  )
  res_neg <- .resolve_modifier_edges_by_pair_hypotheses(
    cluster_edges = c_edg,
    loss_edges = l_edg,
    node_hypotheses = hyps,
    ms_mode = "neg"
  )
  expect_identical(res_neg$n_loss_dropped, 1L)
  expect_identical(res_neg$n_cluster_dropped, 0L)
})

primary_tiers <- function(
  ions,
  mode,
  mgf_adducts = NULL,
  read_as = ions,
  masses = NULL
) {
  env <- prepare_annotation_fixture_env(
    feature_fixture = "features_small.csv",
    library_fixture = "library_realistic.csv",
    dir_root = withr::local_tempdir()
  )
  withr::local_dir(env$dirs$root)
  if (!is.null(masses)) {
    library <- utils::read.csv(env$library)
    library$structure_exact_mass[seq_along(masses)] <- masses
    utils::write.csv(library, env$library, row.names = FALSE)
  }
  features <- data.frame(
    feature_id = names(ions),
    mz = vapply(ions, calculate_mz_from_mass, 0, neutral_mass = 300.15),
    rt = 1
  )
  features$adduct <- mgf_adducts
  utils::write.csv(features, env$features, row.names = FALSE)
  out <- annotate_masses(
    features = env$features,
    library = env$library,
    str_stereo = env$str_stereo,
    str_met = env$str_met,
    str_tax_cla = env$str_tax_cla,
    str_tax_npc = env$str_tax_npc,
    ms_mode = mode,
    output_annotations = env$output_annotations,
    output_edges = env$output_edges
  )
  res <- tidytable::fread(out[["annotations"]])
  res <- res[res$candidate_annotation_level == "primary", ]
  res <- unique(res[, c(
    "feature_id",
    "candidate_adduct",
    "candidate_evidence_tier"
  )])
  expect_identical(sort(res$candidate_adduct), sort(unname(read_as)))
  unname(res$candidate_evidence_tier[match(names(ions), res$feature_id)])
}

test_that("ions that differ by a neutral molecule are strong evidence only with another pair", {
  local_quiet_logging()
  ammonium <- c(a = "[M+H]+", b = "[M+H4N]+")
  expect_identical(primary_tiers(ammonium, "pos"), rep("supported_weak", 2L))
  expect_identical(
    primary_tiers(c(a = "[M-H]-", b = "[M+Cl]-"), "neg"),
    rep("supported_weak", 2L)
  )
  # Sodium is not lost as a neutral molecule
  expect_identical(
    primary_tiers(c(ammonium, c = "[M+Na]+"), "pos"),
    rep("supported_strong", 3L)
  )
  expect_identical(
    primary_tiers(ammonium, "pos", mgf_adducts = unname(ammonium)),
    rep("supported_strong", 2L)
  )
})

test_that("ions that fit half or twice the mass equally well are weak evidence", {
  local_quiet_logging()
  # Of 300.15 Da or, with the same m/z, of 150.075 Da
  masses <- c(300.15, 150.075)
  ions <- c(a = "[M+H2]2+", b = "[M+H]+", c = "[M+Na]+")
  half <- c(a = "[M+H]+", b = "[2M+H]+", c = "[2M+Na]+")
  expect_identical(
    primary_tiers(ions, "pos", read_as = half, masses = masses),
    rep("supported_weak", 3L)
  )
  # The fragment is as uncertain as the ion it comes from
  expect_identical(
    primary_tiers(
      c(ions[1:2], d = "[M-H2O+H]+"),
      "pos",
      read_as = c(half[1:2], d = "[2M-H2O+H]+"),
      masses = masses
    ),
    rep("supported_weak", 3L)
  )
  expect_identical(
    primary_tiers(ions, "pos", unname(ions), masses = masses),
    rep("supported_strong", 3L)
  )
  # Twice the mass would need two doubly charged ions and none with one charge
  expect_identical(
    primary_tiers(ions[2:3], "pos", masses = masses),
    rep("supported_strong", 2L)
  )
})

test_that("edges of another mass than the one kept are no support", {
  local_quiet_logging()
  # Formate and trifluoroacetate differ by the mass of sodium formate, so b and
  # c also fit [M-H]- and [M-H+CHNaO2]- of a compound heavier by formic acid
  ions <- c(a = "[M-H]-", b = "[M-H+CH2O2]-", c = "[M-H+C2HF3O2]-")
  expect_identical(
    primary_tiers(ions, "neg", masses = c(300.15, 346.15548)),
    c("supported_weak", "supported_weak", "supported_strong")
  )
})

test_that("ions whose partners belong to another mass are weak evidence", {
  # b had only c as support, which belongs to a
  annotations <- tidytable::tidytable(
    feature_id = c("a", "b", "c"),
    adduct = c("[M+H]+", "[M+H]+", "[M+Na]+"),
    evidence_tier = "supported_strong",
    is_preassigned = FALSE
  )
  edges <- tidytable::tidytable(
    feature_id = "a",
    adduct = "[M+H]+",
    feature_id_dest = "c",
    adduct_dest = "[M+Na]+"
  )
  out <- demote_uncertain_mass_evidence(
    annotations = annotations,
    adduct_edges = edges,
    modifier_edges = edges[0L, ],
    candidate_edges = edges,
    features_table = data.frame(
      feature_id = c("a", "b", "c"),
      mz = c(301.1573, 310, 323.1392)
    ),
    adduct_lookup = NULL,
    tolerance_ppm = 10,
    tolerance_dalton = 0.0025
  )
  expect_identical(
    out$evidence_tier,
    c("supported_strong", "supported_weak", "supported_strong")
  )
})

test_that("13C peaks are no evidence and ions with two carriers are annotated", {
  local_quiet_logging()
  adducts <- function(mzs, mode, sample = "S1") {
    env <- prepare_annotation_fixture_env(
      feature_fixture = "features_small.csv",
      library_fixture = "library_realistic.csv",
      dir_root = withr::local_tempdir()
    )
    withr::local_dir(env$dirs$root)
    library <- utils::read.csv(env$library)
    library$structure_exact_mass[[1L]] <- 610.15338
    utils::write.csv(library, env$library, row.names = FALSE)
    features <- data.frame(
      feature_id = seq_along(mzs),
      mz = mzs,
      rt = 1,
      sample = sample
    )
    utils::write.csv(features, env$features, row.names = FALSE)
    out <- annotate_masses(
      features = env$features,
      library = env$library,
      str_stereo = env$str_stereo,
      str_met = env$str_met,
      str_tax_cla = env$str_tax_cla,
      str_tax_npc = env$str_tax_npc,
      ms_mode = mode,
      output_annotations = env$output_annotations,
      output_edges = env$output_edges
    )
    res <- tidytable::fread(out[["annotations"]])
    res <- res[res$candidate_annotation_level == "primary", ]
    edges <- tidytable::fread(out[["edges"]])
    linked <- edges$CLUSTERID1 != edges$CLUSTERID2
    list(
      adducts = res$candidate_adduct[match(seq_along(mzs), res$feature_id)],
      tiers = res$candidate_evidence_tier[match(
        seq_along(mzs),
        res$feature_id
      )],
      linked = sort(unique(c(
        edges$CLUSTERID1[linked],
        edges$CLUSTERID2[linked]
      )))
    )
  }
  mz <- function(adduct) calculate_mz_from_mass(610.15338, adduct)
  isotope <- ISOTOPE_MASS_SHIFT_DALTONS

  alone <- adducts(mz("[M-H]-") + c(0, isotope), "neg")
  expect_identical(alone$adducts, rep("[M-H]-", 2L))
  expect_identical(alone$tiers, rep("baseline", 2L))
  for (partner in c("[M+Cl]-", "[M-H+CH2O2]-")) {
    ions <- adducts(
      c(mz("[M-H]-"), mz(partner), mz("[M-H]-") + isotope),
      "neg"
    )
    expect_identical(ions$adducts, c("[M-H]-", partner, "[M-H]-"))
    expect_identical(
      ions$tiers,
      c("supported_weak", "supported_weak", "baseline")
    )
    expect_identical(ions$linked, 1:2)
  }
  # Also when errors below 2 ppm leave only the isotopologue and the partner
  # within the tolerance of one mass
  scattered <- adducts(
    c(mz("[M-H]-") + 0.0009, mz("[M+Cl]-"), mz("[M-H]-") + isotope - 0.001),
    "neg"
  )
  expect_identical(scattered$adducts, c("[M-H]-", "[M+Cl]-", "[M-H]-"))
  expect_identical(scattered$tiers[[3L]], "baseline")
  # Also when the monoisotopic ion of the 13C peak is in another sample
  sodium <- adducts(
    c(mz("[M+H]+"), mz("[M+Na]+"), mz("[M+Na]+") + isotope),
    "pos",
    sample = c("S1", "S2", "S1")
  )
  expect_identical(sodium$adducts[[1L]], "[M+H]+")
  expect_length(sodium$linked, 0L)
  # The same three ions with the spacing of hydrogen
  radical <- c("[M-H]-", "[M+Cl]-", "[M]-")
  expect_identical(
    adducts(vapply(radical, mz, 0, USE.NAMES = FALSE), "neg")$adducts,
    radical
  )

  for (dication in c("[M+Na2]2+", "[M+K2]2+", "[M+Cu2]2+", "[M+H8N2]2+")) {
    expected <- c("[M+H]+", "[M+Na]+", dication)
    expect_identical(
      adducts(vapply(expected, mz, 0, USE.NAMES = FALSE), "pos")$adducts,
      expected
    )
  }
  expect_true(evidence_adduct_requires_pairwise_support("[M+C2H3N+H]+"))
  expect_true(evidence_adduct_requires_pairwise_support("[M+NaCl+H]+"))
})

test_that("empty mass annotations retain their schema through evidence filtering", {
  empty <- tidytable::tidytable(
    feature_id = character(),
    adduct = character(),
    evidence_tier = character()
  )
  edges <- tidytable::tidytable()
  kept <- enforce_non_conflicting_annotation_states(empty, edges)
  out <- demote_uncertain_mass_evidence(
    annotations = kept,
    adduct_edges = edges,
    modifier_edges = edges,
    candidate_edges = edges,
    features_table = data.frame(feature_id = character(), mz = numeric()),
    adduct_lookup = NULL,
    tolerance_ppm = 10,
    tolerance_dalton = 0.0025
  )
  expect_identical(out, empty)
})
