# Test Suite: annotate_masses_enforcement ----

library(testthat)

.test_structure_table <- function() {
  tidytable::tidytable(
    structure_name = c("Compound A", "Compound B"),
    structure_inchikey_connectivity_layer = c("AAAA", "BBBB"),
    structure_inchikey_no_stereo = c("AAAAAA", "BBBBBB"),
    structure_smiles_no_stereo = c("CCO", "CCN"),
    structure_molecular_formula = c("C2H6O", "C2H7N"),
    structure_exact_mass = c(46.041864812, 45.057849223),
    structure_xlogp = c(-0.3, -0.2),
    structure_tax_npc_01pat = c("PathA", "PathB"),
    structure_tax_cla_chemontid = c("CHEMONTID:1", "CHEMONTID:2")
  )
}

test_that("enrich_with_structure_metadata handles empty and non-empty inputs", {
  empty <- enrich_with_structure_metadata(
    combined = tidytable::tidytable(),
    structure_table = .test_structure_table()
  )
  expect_s3_class(empty, "data.frame")
  expect_equal(nrow(empty), 0L)
  expect_true(all(
    c(
      "feature_id",
      "candidate_structure_error_mz",
      "candidate_structure_name",
      "candidate_structure_inchikey_connectivity_layer",
      "candidate_structure_smiles_no_stereo",
      "candidate_library",
      "candidate_adduct"
    ) %in%
      names(empty)
  ))

  combined <- tidytable::tidytable(
    feature_id = "F1",
    error_mz = 0.01,
    structure_name = "Compound A",
    structure_inchikey_connectivity_layer = "AAAA",
    structure_inchikey_no_stereo = "AAAAAA",
    structure_smiles_no_stereo = "CCO",
    structure_molecular_formula = "C2H6O",
    structure_exact_mass = 46.041864812,
    structure_xlogp = "-0.3",
    candidate_library = "lib1",
    candidate_adduct = "[M+H]+",
    structure_tax_npc_01pat = "PathA",
    structure_tax_cla_chemontid = "CHEMONTID:1"
  )

  enriched <- enrich_with_structure_metadata(
    combined = combined,
    structure_table = .test_structure_table()
  )

  expect_equal(nrow(enriched), 1L)
  expect_identical(enriched$candidate_structure_name[[1L]], "Compound A")
  expect_identical(enriched$candidate_library[[1L]], "TIMA MS1")
  expect_null(enriched$candidate_structure_exact_mass)
})

test_that("loss atom requirement helpers parse formulas and adducts", {
  expect_identical(loss_term_atom_requirements(NULL), integer())
  expect_identical(loss_term_atom_requirements(NA_character_), integer())
  expect_identical(loss_term_atom_requirements(""), integer())
  expect_identical(loss_term_atom_requirements("H2O"), c(H = 2L, O = 1L))
  expect_identical(
    loss_term_atom_requirements("2C6H10O5 (hexose)"),
    c(C = 12L, H = 20L, O = 10L)
  )

  expect_identical(adduct_loss_atom_requirements(NULL), integer())
  expect_identical(adduct_loss_atom_requirements("[M+H]+"), integer())
  expect_identical(adduct_loss_atom_requirements("[M-H2O]+"), c(H = 2L, O = 1L))

  expect_true(formula_satisfies_loss_requirements("C2H6O", c(H = 2L, O = 1L)))
  expect_false(formula_satisfies_loss_requirements("C2H4", c(H = 2L, O = 1L)))
  expect_true(is.na(formula_satisfies_loss_requirements(
    NA_character_,
    c(H = 1L)
  )))
  # Whatever the other elements are
  expect_false(formula_satisfies_loss_requirements(
    "C15H22N6O5Se",
    c(C = 6L, H = 8L, O = 6L)
  ))
})

test_that("enforce_loss_formula_compatibility demotes incompatible structural matches", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M-H2O]+", "[M+H]+"),
    candidate_structure_molecular_formula = c("C2H6", "C2H6O"),
    candidate_structure_error_mz = c(0.01, 0.02),
    source = c("loss", "pair"),
    loss_term = c("H2O", NA_character_),
    candidate_library = c("lib1", "lib1"),
    candidate_structure_name = c("Compound A", "Compound B")
  )

  out <- enforce_loss_formula_compatibility(annotations)
  expect_identical(out$candidate_structure_name[[1L]], NA_character_)
  expect_identical(out$candidate_structure_name[[2L]], "Compound B")

  untouched <- enforce_loss_formula_compatibility(
    tidytable::tidytable(feature_id = "F1", adduct = "[M+H]+")
  )
  expect_equal(nrow(untouched), 1L)
})

test_that("the molecules of a dimer share the atoms that it loses", {
  annotations <- tidytable::tidytable(
    adduct = c("[2M-2H2O+H]+", "[2M-3H2O+H]+", "[M-2H2O+H]+"),
    candidate_structure_molecular_formula = "C7H9N5O",
    candidate_structure_error_mz = 0,
    candidate_structure_name = "one oxygen"
  )
  expect_identical(
    enforce_loss_formula_compatibility(annotations)$candidate_structure_name,
    c("one oxygen", NA, NA)
  )
})

test_that("a structure must hold the atoms of a loss whatever the adduct's source", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2"),
    adduct = c("[M-H3N+H]+", "[M-H3N+H]+", "[M-H2O+H]+"),
    source = c("preassigned", "preassigned", "evidence"),
    candidate_structure_molecular_formula = c(
      "C15H10O7",
      "C11H12N2O2",
      "C10H16"
    ),
    candidate_structure_error_mz = c(0.001, 0.001, 0.001),
    candidate_structure_name = c("quercetin", "tryptophan", "limonene")
  )

  out <- enforce_loss_formula_compatibility(annotations)
  expect_false("quercetin" %in% out$candidate_structure_name)
  expect_true("tryptophan" %in% out$candidate_structure_name)
  expect_true(is.na(out$candidate_structure_name[out$feature_id == "F2"]))
})

test_that("enforce_annotation_edge_adduct_agreement keeps supported and baseline annotations", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F3"),
    adduct = c("[M+H]+", "[M+Na]+", "[M+H]+", "[M+H]+"),
    source = c("pair", "pair", "baseline", "preassigned"),
    candidate_adduct_origin = c("", "", "baseline", "preassigned"),
    is_preassigned = c(FALSE, FALSE, FALSE, TRUE)
  )
  adduct_edges <- tidytable::tidytable(
    feature_id = c("F1"),
    adduct = c("[M+H]+"),
    feature_id_dest = c("F1"),
    adduct_dest = c("[M+Na]+")
  )

  out <- enforce_annotation_edge_adduct_agreement(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = "[M+H]+"
  )

  expect_true(any(out$feature_id == "F1" & out$adduct == "[M+H]+"))
  expect_true(any(out$feature_id == "F1" & out$adduct == "[M+Na]+"))
  expect_true(any(out$feature_id == "F2" & out$adduct == "[M+H]+"))
  expect_true(any(out$feature_id == "F3" & out$adduct == "[M+H]+"))
})

test_that("build_output_edges combines edge sets and preserves isolated features", {
  adduct_edges <- tidytable::tidytable(
    feature_id = "A",
    adduct = "[M+H]+",
    feature_id_dest = "B",
    adduct_dest = "[M+Na]+"
  )
  loss_edges <- tidytable::tidytable(
    feature_id = "B",
    loss = "H2O",
    feature_id_dest = "C"
  )
  cluster_edges <- tidytable::tidytable(
    feature_id = "C",
    cluster = "1",
    feature_id_dest = "D"
  )
  features_table <- tidytable::tidytable(
    feature_id = c("A", "B", "C", "D", "E")
  )

  edges <- build_output_edges(
    adduct_edges = adduct_edges,
    loss_edges = loss_edges,
    cluster_edges = cluster_edges,
    features_table = features_table,
    name_source = "CLUSTERID1",
    name_target = "CLUSTERID2"
  )

  expect_true(all(c("CLUSTERID1", "CLUSTERID2", "label") %in% names(edges)))
  expect_true(any(edges$CLUSTERID1 == "A" & edges$CLUSTERID2 == "B"))
  expect_true(any(edges$CLUSTERID1 == "C" & edges$CLUSTERID2 == "B"))
  expect_true(any(edges$CLUSTERID1 == "C" & edges$CLUSTERID2 == "D"))
  expect_true(any(edges$CLUSTERID1 == "E" & edges$CLUSTERID2 == "E"))
})

test_that("enforce_loss_formula_compatibility large-table path (>10k rows) collapses demoted isomers accurately", {
  n_rows <- 10050L
  ann <- tidytable::tidytable(
    feature_id = c("F_loss", "F_loss", sprintf("F%05d", seq_len(n_rows - 2L))),
    adduct = c("[M-H2O+H]+", "[M-H2O+H]+", rep("[M+H]+", n_rows - 2L)),
    source = c("loss", "loss", rep("baseline", n_rows - 2L)),
    loss_term = c("H2O", "H2O", rep(NA_character_, n_rows - 2L)),
    candidate_structure_error_mz = rep(0.001, n_rows),
    candidate_structure_molecular_formula = c(
      "C10H12N2",
      "C12H14N2",
      rep("C15H20O4", n_rows - 2L)
    ),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_BAD_1",
      "IK_BAD_2",
      sprintf("IK_%05d", seq_len(n_rows - 2L))
    )
  )

  res <- enforce_loss_formula_compatibility(ann)
  # The two F_loss isomer rows both lack Oxygen for H2O loss, so both are demoted
  # to NA structure fields and collapsed into a single unmatched row.
  expect_identical(nrow(res), n_rows - 1L)
  f_loss_rows <- res[res$feature_id == "F_loss", ]
  expect_identical(nrow(f_loss_rows), 1L)
  expect_true(is.na(f_loss_rows$candidate_structure_error_mz))
  expect_true(is.na(f_loss_rows$candidate_structure_molecular_formula))
})

test_that("permanent cations match as their own ion and neutral structures do not", {
  formulas <- c(
    "C5H14NO+",
    "C5H14NO+",
    "C5H14NO+",
    "Ca+2",
    "C6H12O6",
    "C6H12O6"
  )
  annotations <- tidytable::tidytable(
    feature_id = paste0("F", seq_along(formulas)),
    adduct = c("[M]+", "[M+H]+", "[M-H2O]+", "[M]+", "[M]+", "[M+H]+"),
    source = c("baseline", "baseline", "loss", "baseline", "baseline", "pair"),
    candidate_structure_molecular_formula = formulas,
    candidate_structure_error_mz = 0.001,
    candidate_library = "lib"
  )
  out <- enforce_structure_charge_compatibility(annotations)
  expect_identical(
    is.na(out$candidate_library),
    c(FALSE, TRUE, FALSE, TRUE, TRUE, FALSE)
  )
  expect_identical(
    vapply(
      c(
        "[M]2+",
        "[M+Na]+",
        "[M+NH4]+",
        "[M+H2O]+",
        "[2M]+",
        "[M]-",
        "[M+2H]2+"
      ),
      adduct_charge_from_structure,
      integer(1L),
      USE.NAMES = FALSE
    ),
    c(2L, 0L, 0L, 1L, 0L, -1L, 0L)
  )
})

test_that("cations and neutral structures of the same ion mass are both kept", {
  local_quiet_logging()
  local_test_project(copy = TRUE)
  env <- prepare_annotation_fixture_env("features", "structure_organism_pairs")
  formulas <- c(
    cyanidin = "C15H11O6+",
    luteolin = "C15H10O6",
    cyanidin_glucoside = "C21H21O11+",
    luteolin_glucoside = "C21H20O11",
    berberine = "C20H18NO4+",
    neutral = "C21H18N2O"
  )
  masses <- c(
    287.0555630,
    286.0477380,
    449.1083865,
    448.1005614,
    336.1235829,
    314.1419132
  )
  keys <- paste0(strrep(LETTERS[1:6], 14L), "-UHFFFAOYSA")
  smiles <- strrep("C", seq_along(formulas))
  tables <- list(
    library = data.frame(
      structure_inchikey = paste0(keys, "-N"),
      organism_name = "Vitis vinifera"
    ),
    str_stereo = data.frame(
      structure_inchikey = paste0(keys, "-N"),
      structure_inchikey_connectivity_layer = substr(keys, 1L, 14L),
      structure_inchikey_no_stereo = paste0(keys, "-N"),
      structure_smiles = smiles,
      structure_smiles_no_stereo = smiles,
      structure_name = names(formulas)
    ),
    str_met = data.frame(
      structure_inchikey_no_stereo = paste0(keys, "-N"),
      structure_molecular_formula = unname(formulas),
      structure_exact_mass = masses
    ),
    features = data.frame(
      feature_id = c("F1", "F2", "F3"),
      rt = c(1, 1, 5),
      # The glucosides with their fragments; the sodium ion of the last
      # structure, where berberine would have to carry a proton besides its own
      # charge
      mz = c(449.1078, 287.0550, 337.1311)
    )
  )
  for (name in names(tables)) {
    tidytable::fwrite(tables[[name]], env[[name]], sep = "\t")
  }

  annotate_masses(
    features = env$features,
    output_annotations = env$output_annotations,
    output_edges = env$output_edges,
    library = env$library,
    str_stereo = env$str_stereo,
    str_met = env$str_met,
    str_tax_cla = env$str_tax_cla,
    str_tax_npc = env$str_tax_npc,
    ms_mode = "pos"
  )

  out <- tidytable::fread(env$output_annotations)
  out <- out[!is.na(out$candidate_structure_error_mz), ]
  expect_setequal(
    paste(out$feature_id, out$candidate_structure_name, out$candidate_adduct),
    c(
      "F1 cyanidin_glucoside [M]+",
      "F1 luteolin_glucoside [M+H]+",
      "F2 cyanidin [M]+",
      "F2 luteolin [M+H]+",
      "F2 cyanidin_glucoside [M-C6H10O5]+",
      "F2 luteolin_glucoside [M-C6H10O5+H]+",
      "F3 neutral [M+Na]+"
    )
  )
  expect_identical(
    unique(out$candidate_adduct[out$feature_id == "F1"][
      out$candidate_annotation_level[out$feature_id == "F1"] == "primary"
    ]),
    "[M+H]+"
  )
})

test_that("the atoms of an ammonium carrier are not asked from the structure", {
  # [M+NH4]+ and [M-H2O+H]+ of sweroside differ by H2O and NH3
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F3", "F4"),
    adduct = c("[M+H4N]+", "[M-H2O+H]+", "[M-H]-", "[M-H]-", "[M+H]+"),
    loss_term = c("H5ON", "H5ON", "H2O", "H2O", "H3N"),
    candidate_structure_molecular_formula = c(
      "C16H22O9",
      "C16H22O9",
      "C10H16",
      "C10H16O",
      "C16H22O9"
    ),
    candidate_structure_error_mz = 0.001,
    candidate_structure_name = c("a", "b", "c", "d", "e")
  )
  out <- enforce_loss_formula_compatibility(annotations)
  expect_setequal(
    stats::na.omit(out$candidate_structure_name),
    c("a", "b", "d")
  )
})
