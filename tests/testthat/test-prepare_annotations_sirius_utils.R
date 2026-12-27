# Test Suite: prepare_annotations_sirius utilities ----

library(testthat)

test_that("merge_sirius_structures_with_spectral merges matching candidates", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_structure_name = NA_character_,
    candidate_spectrum_id = NA_character_,
    candidate_score_sirius_csi = "-25"
  )

  spectral_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS spectral",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_structure_name = "ReferenceHit",
    candidate_spectrum_id = "splash10-ref",
    candidate_score_similarity = "0.86",
    candidate_count_similarity_peaks_matched = "14"
  )

  out <- merge_sirius_structures_with_spectral(
    structures_prepared,
    spectral_prepared
  )

  expect_equal(nrow(out), 1L)
  expect_equal(out$candidate_library[[1L]], "SIRIUS")
  expect_equal(as.numeric(out$candidate_score_similarity[[1L]]), 0.86)
  expect_equal(out$candidate_structure_name[[1L]], "ReferenceHit")
  expect_equal(out$candidate_spectrum_id[[1L]], "splash10-ref")
  expect_equal(
    as.integer(out$candidate_count_similarity_peaks_matched[[1L]]),
    14L
  )
  expect_equal(out$candidate_score_sirius_csi[[1L]], "-25")
})

test_that("merge_sirius_structures_with_spectral keeps all unmatched direct rows", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "AAAAAAAAAAAAAA",
    candidate_structure_smiles_no_stereo = "CCO"
  )

  spectral_prepared <- tidytable::tidytable(
    feature_id = c("F2", "F2"),
    candidate_library = c("SIRIUS spectral", "SIRIUS spectral"),
    candidate_adduct = c("[M+H]+", "[M+H]+"),
    candidate_structure_inchikey_connectivity_layer = c(
      "BBBBBBBBBBBBBB",
      "BBBBBBBBBBBBBB"
    ),
    candidate_structure_smiles_no_stereo = c("CCCC", "CCCC"),
    candidate_spectrum_id = c("splash10-a", "splash10-b"),
    candidate_score_similarity = c("0.40", "0.42"),
    candidate_count_similarity_peaks_matched = c("9", "11")
  )

  out <- merge_sirius_structures_with_spectral(
    structures_prepared,
    spectral_prepared
  )

  spectral_out <- out[out$candidate_library == "SIRIUS spectral", ]
  expect_equal(nrow(spectral_out), 2L)
  expect_true(all(
    c("splash10-a", "splash10-b") %in% spectral_out$candidate_spectrum_id
  ))
})

test_that("merge_sirius_structures_with_spectral filters high-error analog rows by default", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "AAAAAAAAAAAAAA",
    candidate_structure_smiles_no_stereo = "CCO"
  )

  spectral_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS spectral (analog)",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "BBBBBBBBBBBBBB",
    candidate_structure_smiles_no_stereo = "CCCC",
    candidate_score_similarity = "0.42",
    candidate_structure_error_mz = "17.03"
  )

  out <- merge_sirius_structures_with_spectral(
    structures_prepared,
    spectral_prepared
  )

  expect_equal(nrow(out), 1L)
  expect_true(any(out$candidate_library == "SIRIUS"))
  expect_false(any(out$candidate_library == "SIRIUS spectral (analog)"))
})

test_that("merge_sirius_structures_with_spectral merges analog hits like direct spectral", {
  # Analog hits are now treated identically to direct spectral matches:
  # if feature_id + InChIKey match, they merge into the structure row.
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "SAMEKEY0000000",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_score_sirius_csi = "-30"
  )

  spectral_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS spectral (analog)",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "SAMEKEY0000000",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_score_similarity = "0.55",
    candidate_structure_error_mz = "14.02"
  )

  out <- merge_sirius_structures_with_spectral(
    structures_prepared,
    spectral_prepared,
    max_analog_abs_mz_error = 20
  )

  # Should merge into one row because keys overlap
  expect_equal(nrow(out), 1L)
  expect_equal(out$candidate_library[[1L]], "SIRIUS")
  expect_equal(as.numeric(out$candidate_score_similarity[[1L]]), 0.55)
  expect_equal(out$candidate_score_sirius_csi[[1L]], "-30")
})

test_that("merge_sirius_structures_with_spectral filters analog by threshold", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "AAAAAAAAAAAAAA",
    candidate_structure_smiles_no_stereo = "CCO"
  )

  spectral_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS spectral (analog)",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "BBBBBBBBBBBBBB",
    candidate_structure_smiles_no_stereo = "CCCC",
    candidate_score_similarity = "0.42",
    candidate_structure_error_mz = "17.03"
  )

  out <- merge_sirius_structures_with_spectral(
    structures_prepared,
    spectral_prepared,
    max_analog_abs_mz_error = 0.02
  )

  # Analog has error 17.03 > threshold 0.02, so it is filtered out
  expect_equal(nrow(out), 1L)
  expect_true(any(out$candidate_library == "SIRIUS"))
  expect_false(any(out$candidate_library == "SIRIUS spectral (analog)"))
})

test_that("merge_sirius_structures_with_spectral keeps analog standalone when no key match", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "STRUCTKEY000001",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_score_sirius_csi = "-30"
  )

  spectral_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS spectral (analog)",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "DIFFERENTKEY000",
    candidate_structure_smiles_no_stereo = "CCCC",
    candidate_score_similarity = "0.55",
    candidate_structure_error_mz = "14.02"
  )

  out <- merge_sirius_structures_with_spectral(
    structures_prepared,
    spectral_prepared,
    max_analog_abs_mz_error = 20
  )

  # Different InChIKeys => no overlap => both stay as separate candidates
  expect_equal(nrow(out), 2L)
  expect_true(any(out$candidate_library == "SIRIUS"))
  expect_true(any(out$candidate_library == "SIRIUS spectral (analog)"))
})

test_that("merge_sirius_structures_with_spectral can keep high-error analogs when disabled", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "AAAAAAAAAAAAAA",
    candidate_structure_smiles_no_stereo = "CCO"
  )

  spectral_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS spectral (analog)",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "BBBBBBBBBBBBBB",
    candidate_structure_smiles_no_stereo = "CCCC",
    candidate_score_similarity = "0.42",
    candidate_structure_error_mz = "17.03"
  )

  out <- merge_sirius_structures_with_spectral(
    structures_prepared,
    spectral_prepared,
    max_analog_abs_mz_error = Inf
  )

  expect_equal(nrow(out), 2L)
  expect_true(any(out$candidate_library == "SIRIUS spectral (analog)"))
})

test_that("merge_sirius_structures_with_spectral collapses duplicate keyed spectral hits", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_library = "SIRIUS",
    candidate_adduct = "[M+H]+",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_smiles_no_stereo = "CCO"
  )

  spectral_prepared <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    candidate_library = c("SIRIUS spectral", "SIRIUS spectral"),
    candidate_adduct = c("[M+H]+", "[M+H]+"),
    candidate_structure_inchikey_connectivity_layer = c(
      "ABCDEFGHIJKLMN",
      "ABCDEFGHIJKLMN"
    ),
    candidate_structure_smiles_no_stereo = c("CCO", "CCO"),
    candidate_score_similarity = c("0.81", "0.92"),
    candidate_count_similarity_peaks_matched = c("10", "8")
  )

  out <- merge_sirius_structures_with_spectral(
    structures_prepared,
    spectral_prepared
  )

  expect_equal(nrow(out), 1L)
  expect_equal(as.numeric(out$candidate_score_similarity[[1L]]), 0.92)
})

test_that("join_sirius_annotation_tables keeps formula mz error on structure rows", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M+H]+",
    candidate_structure_molecular_formula = "C10H12N2",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_score_sirius_csi = "-25"
  )

  formulas_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M+H]+",
    candidate_structure_molecular_formula = "C10H12N2",
    candidate_structure_exact_mass = 160.1000,
    candidate_structure_error_mz = 0.0012,
    candidate_score_sirius_sirius = 15
  )

  canopus_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M+H]+",
    candidate_structure_molecular_formula = "C10H12N2",
    feature_pred_tax_npc_01pat_val = "Alkaloids"
  )

  denovo_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M+H]+",
    candidate_structure_molecular_formula = "C10H12N2",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_score_sirius_csi = "-20"
  )

  out <- join_sirius_annotation_tables(
    structures_prepared = structures_prepared,
    formulas_prepared = formulas_prepared,
    canopus_prepared = canopus_prepared,
    denovo_prepared = denovo_prepared
  )

  expect_equal(nrow(out), 1L)
  expect_equal(as.numeric(out$candidate_structure_error_mz[[1L]]), 0.0012)
  expect_equal(out$feature_pred_tax_npc_01pat_val[[1L]], "Alkaloids")
})

test_that("join_sirius_annotation_tables does not fan out on duplicate formula keys", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M+H]+",
    candidate_structure_molecular_formula = "C10H12N2",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_score_sirius_csi = "-25"
  )

  formulas_prepared <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    candidate_adduct = c("[M+H]+", "[M+H]+"),
    candidate_structure_molecular_formula = c("C10H12N2", "C10H12N2"),
    candidate_structure_error_mz = c(0.0012, 0.0045),
    candidate_score_sirius_sirius = c(15, 12)
  )

  canopus_prepared <- tidytable::tidytable(feature_id = "F1")
  denovo_prepared <- tidytable::tidytable(feature_id = character())

  out <- join_sirius_annotation_tables(
    structures_prepared = structures_prepared,
    formulas_prepared = formulas_prepared,
    canopus_prepared = canopus_prepared,
    denovo_prepared = denovo_prepared
  )

  expect_equal(nrow(out), 1L)
  expect_equal(out$feature_id[[1L]], "F1")
})

test_that("join_sirius_annotation_tables retains de novo-only candidates", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M+H]+",
    candidate_structure_molecular_formula = "C10H12N2",
    candidate_structure_inchikey_connectivity_layer = "STRUCTKEY000001",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_library = "SIRIUS"
  )

  formulas_prepared <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_adduct = c("[M+H]+", "[M+H]+"),
    candidate_structure_molecular_formula = c("C10H12N2", "C11H14N2"),
    candidate_structure_error_mz = c(0.0012, 0.0025)
  )

  canopus_prepared <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_adduct = c("[M+H]+", "[M+H]+"),
    candidate_structure_molecular_formula = c("C10H12N2", "C11H14N2"),
    feature_pred_tax_npc_01pat_val = c("Alkaloids", "Peptides")
  )

  denovo_prepared <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_adduct = c("[M+H]+", "[M+H]+"),
    candidate_structure_molecular_formula = c("C10H12N2", "C11H14N2"),
    candidate_structure_inchikey_connectivity_layer = c(
      "STRUCTKEY000001",
      "DENOVOKEY000002"
    ),
    candidate_structure_smiles_no_stereo = c("CCO", "CCN"),
    candidate_library = c("SIRIUS", "SIRIUS")
  )

  out <- join_sirius_annotation_tables(
    structures_prepared = structures_prepared,
    formulas_prepared = formulas_prepared,
    canopus_prepared = canopus_prepared,
    denovo_prepared = denovo_prepared
  )

  expect_equal(nrow(out), 2L)
  expect_true(any(out$feature_id == "F2"))
  denovo_row <- out[out$feature_id == "F2", ]
  expect_equal(
    denovo_row$candidate_structure_inchikey_connectivity_layer[[1L]],
    "DENOVOKEY000002"
  )
  expect_equal(
    as.numeric(denovo_row$candidate_structure_error_mz[[1L]]),
    0.0025
  )
  expect_equal(denovo_row$feature_pred_tax_npc_01pat_val[[1L]], "Peptides")
})

test_that("join_sirius_annotation_tables backfills de novo error_mz by feature_id", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M+H]+",
    candidate_structure_molecular_formula = "C10H12N2",
    candidate_structure_inchikey_connectivity_layer = "STRUCTKEY000001",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_library = "SIRIUS"
  )

  formulas_prepared <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_adduct = c("[M+H]+", "[M+H]+"),
    candidate_structure_molecular_formula = c("C10H12N2", "C11H14N2"),
    candidate_structure_error_mz = c(0.0012, 0.0042)
  )

  canopus_prepared <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    feature_pred_tax_npc_01pat_val = c("Alkaloids", "Peptides")
  )

  # F2 is de novo-only and intentionally missing adduct/formula keys
  denovo_prepared <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c(
      "STRUCTKEY000001",
      "DENOVOKEY000002"
    ),
    candidate_structure_smiles_no_stereo = c("CCO", "CCN"),
    candidate_library = c("SIRIUS", "SIRIUS")
  )

  out <- join_sirius_annotation_tables(
    structures_prepared = structures_prepared,
    formulas_prepared = formulas_prepared,
    canopus_prepared = canopus_prepared,
    denovo_prepared = denovo_prepared
  )

  expect_equal(nrow(out), 2L)
  denovo_row <- out[out$feature_id == "F2", ]
  expect_equal(
    as.numeric(denovo_row$candidate_structure_error_mz[[1L]]),
    0.0042
  )
})

test_that("join_sirius_annotation_tables ignores non-overlapping optional join keys", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M+H]+",
    candidate_structure_molecular_formula = "C10H12N2",
    candidate_structure_inchikey_connectivity_layer = "STRUCTKEY000001",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_library = "SIRIUS"
  )

  formulas_prepared <- tidytable::tidytable(
    feature_id = "F2",
    candidate_adduct = "[M+H]+",
    candidate_structure_molecular_formula = "C11H14N2",
    candidate_structure_error_mz = 0.0061
  )

  canopus_prepared <- tidytable::tidytable(feature_id = character())

  # De novo-only row has optional key columns present but non-overlapping/NA.
  # Previous logic used all shared columns and over-constrained joins.
  denovo_prepared <- tidytable::tidytable(
    feature_id = "F2",
    candidate_adduct = NA_character_,
    candidate_structure_molecular_formula = NA_character_,
    candidate_structure_inchikey_connectivity_layer = "DENOVOKEY000002",
    candidate_structure_smiles_no_stereo = "CCN",
    candidate_library = "SIRIUS"
  )

  out <- join_sirius_annotation_tables(
    structures_prepared = structures_prepared,
    formulas_prepared = formulas_prepared,
    canopus_prepared = canopus_prepared,
    denovo_prepared = denovo_prepared
  )

  denovo_row <- out[out$feature_id == "F2", ]
  expect_equal(nrow(denovo_row), 1L)
  expect_equal(
    as.numeric(denovo_row$candidate_structure_error_mz[[1L]]),
    0.0061
  )
})

test_that("join_sirius_annotation_tables fills de novo error_mz despite adduct formatting mismatch", {
  structures_prepared <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M-H]-",
    candidate_structure_molecular_formula = "C7H14N2O3",
    candidate_structure_inchikey_connectivity_layer = "STRUCTKEY000001",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_library = "SIRIUS"
  )

  formulas_prepared <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_adduct = c("[M-H]-", "[M-H]-"),
    candidate_structure_molecular_formula = c("C7H14N2O3", "C7H14N2O3"),
    candidate_structure_error_mz = c(0.0012, 0.5860)
  )

  canopus_prepared <- tidytable::tidytable(feature_id = character())

  denovo_prepared <- tidytable::tidytable(
    feature_id = "F2",
    candidate_adduct = "[M - H]-",
    candidate_structure_molecular_formula = "C7H14N2O3",
    candidate_structure_inchikey_connectivity_layer = "DENOVOKEY000002",
    candidate_structure_smiles_no_stereo = "CCN",
    candidate_library = "SIRIUS"
  )

  out <- join_sirius_annotation_tables(
    structures_prepared = structures_prepared,
    formulas_prepared = formulas_prepared,
    canopus_prepared = canopus_prepared,
    denovo_prepared = denovo_prepared
  )

  denovo_row <- out[out$feature_id == "F2", ]
  expect_equal(nrow(denovo_row), 1L)
  expect_equal(
    as.numeric(denovo_row$candidate_structure_error_mz[[1L]]),
    0.5860
  )
})

test_that("load_sirius_tables filters CANOPUS formulaRank and loads denovo/spectral when present", {
  tmp <- temp_test_dir("sirius_tables_v6_full")
  zip_path <- file.path(tmp, "sirius.zip")

  write_test_tsv(
    data.frame(
      mappingFeatureId = c("F1", "F2"),
      formulaRank = c(1L, 2L)
    ),
    file.path(tmp, "canopus_formula_summary_all.tsv")
  )
  write_test_tsv(
    data.frame(
      mappingFeatureId = c("F1", "F2"),
      formulaRank = c(1L, 3L)
    ),
    file.path(tmp, "formula_identifications_all.tsv")
  )
  write_test_tsv(
    data.frame(mappingFeatureId = c("F1", "F2")),
    file.path(tmp, "structure_identifications_all.tsv")
  )
  write_test_tsv(
    data.frame(mappingFeatureId = c("F1", "F2")),
    file.path(tmp, "denovo_structure_identifications_all.tsv")
  )
  write_test_tsv(
    data.frame(
      mappingFeatureId = "F1",
      similarity = "0.8",
      sharedPeaks = "10"
    ),
    file.path(tmp, "spectral_matches_all.tsv")
  )
  write_test_tsv(
    data.frame(
      mappingFeatureId = "F2",
      similarity = "0.7",
      sharedPeaks = "8"
    ),
    file.path(tmp, "spectral_matches_analog_all.tsv")
  )

  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  setwd(tmp)
  utils::zip(
    zipfile = basename(zip_path),
    files = c(
      "canopus_formula_summary_all.tsv",
      "formula_identifications_all.tsv",
      "structure_identifications_all.tsv",
      "denovo_structure_identifications_all.tsv",
      "spectral_matches_all.tsv",
      "spectral_matches_analog_all.tsv"
    ),
    flags = "-j"
  )

  out <- load_sirius_tables(input_directory = zip_path, version = "6")

  expect_equal(nrow(out$canopus), 1L)
  expect_equal(nrow(out$formulas), 2L)
  expect_equal(nrow(out$structures), 2L)
  expect_equal(nrow(out$denovo), 2L)
  expect_equal(nrow(out$spectral), 2L)
})

test_that("load_sirius_tables v6 leaves spectral template when no spectral files", {
  tmp <- temp_test_dir("sirius_tables_v6_no_spectral")
  zip_path <- file.path(tmp, "sirius.zip")

  write_test_tsv(
    data.frame(mappingFeatureId = "F1", formulaRank = 1L),
    file.path(tmp, "canopus_formula_summary_all.tsv")
  )
  write_test_tsv(
    data.frame(mappingFeatureId = "F1", formulaRank = 1L),
    file.path(tmp, "formula_identifications_all.tsv")
  )
  write_test_tsv(
    data.frame(mappingFeatureId = "F1"),
    file.path(tmp, "structure_identifications_all.tsv")
  )

  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  setwd(tmp)
  utils::zip(
    zipfile = basename(zip_path),
    files = c(
      "canopus_formula_summary_all.tsv",
      "formula_identifications_all.tsv",
      "structure_identifications_all.tsv"
    ),
    flags = "-j"
  )

  out <- load_sirius_tables(input_directory = zip_path, version = "6")

  expect_equal(nrow(out$spectral), 1L)
  expect_true(all(is.na(out$spectral$mappingFeatureId)))
})

test_that("load_sirius_summaries returns empty when no summary files", {
  tmp <- temp_test_dir("sirius_summaries_none")
  zip_path <- file.path(tmp, "sirius.zip")
  writeLines("x", file.path(tmp, "other.tsv"))

  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  setwd(tmp)
  utils::zip(zipfile = basename(zip_path), files = "other.tsv", flags = "-j")

  out <- load_sirius_summaries(zip_path)
  expect_equal(nrow(out), 0L)
})

test_that("load_sirius_summaries loads and binds discovered summary files", {
  tmp <- temp_test_dir("sirius_summaries_full")
  dir.create(file.path(tmp, "feat1"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(tmp, "feat2"), recursive = TRUE, showWarnings = FALSE)
  zip_path <- file.path(tmp, "sirius.zip")

  write_test_tsv(
    data.frame(score = 0.9),
    file.path(tmp, "feat1", "structure_candidates.tsv")
  )
  write_test_tsv(
    data.frame(score = 0.8),
    file.path(tmp, "feat2", "structure_candidates.tsv")
  )

  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  setwd(tmp)
  utils::zip(
    zipfile = basename(zip_path),
    files = c(
      file.path("feat1", "structure_candidates.tsv"),
      file.path("feat2", "structure_candidates.tsv")
    )
  )

  out <- load_sirius_summaries(zip_path)
  expect_true("feature_id" %in% names(out))
  expect_equal(nrow(out), 2L)
})

test_that("load_sirius_summaries names candidates after the folder that holds them", {
  # The archive is not named like the folder inside, as after a renaming
  tmp <- withr::local_tempdir()
  feature_dirs <- file.path(
    tmp,
    "workspace_7",
    c("1_mini_FEATURE_1", "11_mini_FEATURE_11")
  )
  for (i in 1:2) {
    dir.create(feature_dirs[[i]], recursive = TRUE)
    write_test_tsv(
      data.frame(name = c("first", "second")[[i]]),
      file.path(feature_dirs[[i]], "structure_candidates.tsv")
    )
  }
  zip_path <- file.path(tmp, "results (1).zip")
  withr::with_dir(
    tmp,
    utils::zip(zip_path, files = "workspace_7", flags = "-rq")
  )

  for (input in c(zip_path, tmp, file.path(tmp, "workspace_7"))) {
    out <- load_sirius_summaries(input)
    expect_identical(out$feature_id[order(out$name)], c("1", "11"))
  }
})

test_that("load_sirius_summaries returns empty when all discovered summaries are empty", {
  tmp <- temp_test_dir("sirius_summaries_empty")
  dir.create(file.path(tmp, "feat1"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(tmp, "feat2"), recursive = TRUE, showWarnings = FALSE)
  zip_path <- file.path(tmp, "sirius.zip")

  writeLines("score", file.path(tmp, "feat1", "structure_candidates.tsv"))
  writeLines("score", file.path(tmp, "feat2", "structure_candidates.tsv"))

  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  setwd(tmp)
  utils::zip(
    zipfile = basename(zip_path),
    files = c(
      file.path("feat1", "structure_candidates.tsv"),
      file.path("feat2", "structure_candidates.tsv")
    )
  )

  out <- load_sirius_summaries(zip_path)
  expect_true(tidytable::is_tidytable(out))
  expect_equal(nrow(out), 0L)
})

test_that("load_sirius_tables v6 keeps CANOPUS formulaRank 1 and every formula", {
  tmp <- temp_test_dir("sirius_formula_rank_char")
  dir.create(tmp, recursive = TRUE, showWarnings = FALSE)

  can_path <- file.path(tmp, "canopus_formula_summary_all.tsv")
  for_path <- file.path(tmp, "formula_identifications_all.tsv")
  str_path <- file.path(tmp, "structure_identifications_all.tsv")
  zip_path <- file.path(tmp, "sirius_mock.zip")

  can_df <- data.frame(
    mappingFeatureId = c("F1", "F1"),
    formulaRank = c("1", "2"),
    adduct = c("[M+H]+", "[M+H]+"),
    molecularFormula = c("C10H12N2", "C9H10N2"),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  for_df <- data.frame(
    mappingFeatureId = c("F1", "F1"),
    formulaRank = c("1", "2"),
    adduct = c("[M+H]+", "[M+H]+"),
    ionMass = c("160.1", "150.1"),
    `massErrorPrecursor.ppm.` = c("1.2", "2.4"),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  str_df <- data.frame(
    mappingFeatureId = "F1",
    adduct = "[M+H]+",
    InChIkey2D = "AAAAAAAAAAAAAA",
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  write_test_tsv(can_df, can_path)
  write_test_tsv(for_df, for_path)
  write_test_tsv(str_df, str_path)

  old_wd <- getwd()
  setwd(tmp)
  on.exit(setwd(old_wd), add = TRUE)
  utils::zip(
    zipfile = zip_path,
    files = c(
      basename(can_path),
      basename(for_path),
      basename(str_path)
    )
  )

  out <- load_sirius_tables(zip_path, version = "6")

  expect_equal(nrow(out$canopus), 1L)
  expect_equal(out$canopus$formulaRank, "1")
  expect_equal(out$formulas$formulaRank, c("1", "2"))
})

test_that("read_sirius_internal_file reads from archive stream when available", {
  local_mocked_bindings(
    unz = function(description, filename, ...) {
      force(description)
      force(filename)
      textConnection("colA\tcolB\n1\tx\n")
    },
    .package = "base"
  )

  out <- read_sirius_internal_file("dummy.zip", "internal.tsv")
  expect_true(tidytable::is_tidytable(out))
  expect_equal(nrow(out), 1L)
  expect_equal(out$colA[[1L]], "1")
})

test_that("read_sirius_internal_file falls back to directory path when archive read fails", {
  local_mocked_bindings(
    unz = function(description, filename, ...) {
      force(description)
      force(filename)
      stop("archive unavailable", call. = FALSE)
    },
    .package = "base"
  )

  tmp <- temp_test_dir("read_sirius_internal_file_fallback")
  f <- file.path(tmp, "internal.tsv")
  writeLines(c("a\tb", "2\ty"), f)

  out <- read_sirius_internal_file(tmp, "internal.tsv")
  expect_true(tidytable::is_tidytable(out))
  expect_equal(nrow(out), 1L)
  expect_equal(out$a[[1L]], "2")
})

test_that("read_sirius_internal_file returns empty tidytable for missing fallback file", {
  local_mocked_bindings(
    unz = function(description, filename, ...) {
      force(description)
      force(filename)
      stop("archive unavailable", call. = FALSE)
    },
    .package = "base"
  )

  tmp <- temp_test_dir("read_sirius_internal_file_missing")
  out <- read_sirius_internal_file(tmp, "does_not_exist.tsv")
  expect_true(tidytable::is_tidytable(out))
  expect_equal(nrow(out), 0L)
})

test_that(".fast_distinct_with_key_guard preserves unique keys and deduplicates full-row duplicates", {
  df_unique <- tidytable::tidytable(
    feature_id = c("f1", "f2", "f3"),
    candidate_formula = c("C6H12O6", "C7H6O2", "C8H10N4O2"),
    score = c(0.9, 0.8, 0.7)
  )
  expect_equal(
    .fast_distinct_with_key_guard(
      df_unique,
      c("feature_id", "candidate_formula")
    ),
    df_unique
  )

  # Duplicate key with one exact row duplicate and one differing non-key row
  df_dup <- tidytable::tidytable(
    feature_id = c("f1", "f1", "f1", "f2"),
    candidate_formula = c("C6H12O6", "C6H12O6", "C6H12O6", "C7H6O2"),
    score = c(0.9, 0.9, 0.5, 0.8)
  )
  expect_equal(
    .fast_distinct_with_key_guard(df_dup, c("feature_id", "candidate_formula")),
    tidytable::distinct(df_dup)
  )

  # Missing key columns fall back cleanly to distinct()
  expect_equal(
    .fast_distinct_with_key_guard(df_dup, c("nonexistent_col")),
    tidytable::distinct(df_dup)
  )

  # High-duplicate-ratio table and narrow full-key table match distinct()
  df_many_dups <- tidytable::tidytable(
    k1 = rep(c("a", "b"), each = 10L),
    k2 = rep(c("x", "y"), times = 10L),
    val = rep(c(1, 2), times = 10L)
  )
  expect_equal(
    .fast_distinct_with_key_guard(df_many_dups, "k1"),
    tidytable::distinct(df_many_dups)
  )
  expect_equal(
    .fast_distinct_with_key_guard(df_many_dups[, c("k1", "k2")], c("k1", "k2")),
    tidytable::distinct(df_many_dups[, c("k1", "k2")])
  )

  # High-duplicate-ratio table where key functionally determines non-key cols
  df_fd <- tidytable::tidytable(
    feature_id = rep(c("f1", "f2", "f3"), each = 20L),
    rt = rep(c("1.5", "2.5", "3.5"), each = 20L),
    mz = rep(c("100.1", "200.2", "300.3"), each = 20L)
  )
  expect_equal(
    .fast_distinct_with_key_guard(df_fd, "feature_id"),
    tidytable::distinct(df_fd)
  )

  # High-duplicate-ratio table where only one of many keys has differing values
  df_partial <- tidytable::tidytable(
    feature_id = rep(paste0("f", 1:10), each = 10L),
    rt = rep(as.character(1:10), each = 10L)
  )
  df_partial$rt[15L] <- "99.9"
  expect_equal(
    .fast_distinct_with_key_guard(df_partial, "feature_id"),
    tidytable::distinct(df_partial)
  )
})

test_that(".fast_match_rows matches single and multi-column composite keys accurately", {
  x_df <- tidytable::tidytable(
    k1 = c("a", "b", "a", NA_character_, "c"),
    k2 = c("1", "2", "2", "1", "3")
  )
  y_df <- tidytable::tidytable(
    k1 = c("b", "a", NA_character_),
    k2 = c("2", "1", "1")
  )

  expect_identical(
    .fast_match_rows(x_df, y_df, "k1"),
    c(2L, 1L, 2L, 3L, NA_integer_)
  )
  expect_identical(
    .fast_match_rows(x_df, y_df, c("k1", "k2")),
    c(2L, 1L, NA_integer_, 3L, NA_integer_)
  )
  expect_identical(
    .fast_match_rows(x_df[0, ], y_df, c("k1", "k2")),
    integer(0)
  )
  expect_identical(
    .fast_match_rows(x_df, y_df[0, ], c("k1", "k2")),
    rep(NA_integer_, nrow(x_df))
  )

  # Numeric/integer key columns in single and multi-column matching
  x_num <- tidytable::tidytable(k1 = c(10L, 20L, 30L), k2 = c(1.5, 2.5, 3.5))
  y_num <- tidytable::tidytable(k1 = c(20L, 10L), k2 = c(2.5, 1.5))
  expect_identical(.fast_match_rows(x_num, y_num, "k1"), c(2L, 1L, NA_integer_))
  expect_identical(
    .fast_match_rows(x_num, y_num, c("k1", "k2")),
    c(2L, 1L, NA_integer_)
  )
})

test_that("SIRIUS utility helpers cover low-duplicate key guard, whitespace overlap, and error fallbacks", {
  # 1. .fast_distinct_with_key_guard: low duplicate ratio (<25%) with identical vs differing non-key values, and NA key in high-dup
  df_low_dup_diff <- tidytable::tidytable(
    k = c("k1", "k1", paste0("u", 1:8)),
    val = c(1L, 2L, 1:8)
  )
  expect_identical(
    .fast_distinct_with_key_guard(df_low_dup_diff, "k"),
    df_low_dup_diff
  )
  df_low_dup_same <- tidytable::tidytable(
    k = c("k1", "k1", paste0("u", 1:8)),
    val = c(1L, 1L, 1:8)
  )
  expect_identical(
    nrow(.fast_distinct_with_key_guard(df_low_dup_same, "k")),
    9L
  )

  df_na_high <- tidytable::tidytable(
    k = c(rep(NA_character_, 5L), rep("a", 5L)),
    v = rep(1L, 10L)
  )
  expect_identical(
    nrow(.fast_distinct_with_key_guard(df_na_high, "k")),
    2L
  )

  # 2. split_sirius_results without filter columns and with NA feature_id
  raw_split <- tidytable::tidytable(
    feature_id = c("F1", NA_character_),
    feature_mz = c("100.0", "200.0"),
    candidate_structure_smiles_no_stereo = c("C", "CC")
  )
  sp_out <- split_sirius_results(raw_split)
  expect_identical(nrow(sp_out$canopus), 1L)
  expect_identical(nrow(sp_out$formula), 1L)
  expect_identical(nrow(sp_out$structures), 1L)

  # 3. merge_sirius_structures_with_spectral: empty inputs, all-NA spectral SMILES, and mismatched typeof coalesce
  expect_identical(
    nrow(
      merge_sirius_structures_with_spectral(
        tidytable::tidytable(),
        tidytable::tidytable()
      )
    ),
    0L
  )
  fn_v5 <- get_sirius_filenames(version = "5")
  expect_identical(fn_v5$canopus, "canopus_compound_summary.tsv")
  fn_v6 <- get_sirius_filenames(version = "6")
  expect_true(grepl("structure_identifications", fn_v6$structures))
  st_prep <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_smiles_no_stereo = "C",
    candidate_adduct = "[M+H]+",
    candidate_library = "SIRIUS",
    shared_col = 1L
  )
  sp_na_smi <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_smiles_no_stereo = NA_character_,
    candidate_adduct = "[M+H]+",
    candidate_library = "GNPS"
  )
  expect_identical(
    nrow(merge_sirius_structures_with_spectral(
      tidytable::tidytable(),
      sp_na_smi
    )),
    1L
  )
  res_na_smi <- merge_sirius_structures_with_spectral(st_prep, sp_na_smi)
  expect_identical(nrow(res_na_smi), 2L)

  sp_type_diff <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_smiles_no_stereo = "C",
    candidate_adduct = "[M+H]+",
    candidate_library = "GNPS",
    candidate_score_similarity = "0.9",
    shared_col = 2.5
  )
  res_type_diff <- merge_sirius_structures_with_spectral(st_prep, sp_type_diff)
  expect_identical(nrow(res_type_diff), 1L)

  # 4. .has_overlap_non_na: missing col, whitespace trimming, and whitespace-only strings
  expect_false(
    .has_overlap_non_na(
      tidytable::tidytable(a = "1"),
      tidytable::tidytable(b = "1"),
      "a"
    )
  )
  expect_false(
    .has_overlap_non_na(
      tidytable::tidytable(a = "   "),
      tidytable::tidytable(a = "\t "),
      "a"
    )
  )
  expect_true(
    .has_overlap_non_na(
      tidytable::tidytable(a = c("  ", " val ")),
      tidytable::tidytable(a = c("\t", " val ")),
      "a"
    )
  )

  # 5. .apply_candidate_error_mz_fallback fills from the same formula only
  df_fb <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1"),
    candidate_structure_molecular_formula = c("A", "B", "A"),
    candidate_structure_error_mz = c(NA_real_, NA_real_, 0.001)
  )
  fb_tbl <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_molecular_formula = "A",
    candidate_structure_error_mz = 0.002
  )
  expect_equal(
    .apply_candidate_error_mz_fallback(
      df_fb,
      fb_tbl
    )$candidate_structure_error_mz,
    c(0.002, NA, 0.001)
  )
  expect_identical(
    .apply_candidate_error_mz_fallback(df_fb, tidytable::tidytable()),
    df_fb
  )

  # 6. max_radix_space overflow paste fallback in .fast_distinct_with_key_guard and .fast_match_rows,
  # single-col all-key distinct, and get_sirius_filenames default branch
  fn_v4 <- get_sirius_filenames(version = "4")
  expect_identical(fn_v4$canopus, "canopus_formula_summary[^/]*\\.tsv$")

  df_1col_dup <- tidytable::tidytable(k = c("x", "x", "y"))
  expect_identical(
    .fast_distinct_with_key_guard(df_1col_dup, "k")$k,
    c("x", "y")
  )

  df_paste <- tidytable::tidytable(
    k1 = c("a", "a", "b"),
    k2 = c("1", "1", "2"),
    val = c(10L, 10L, 20L)
  )
  res_paste_dist <- .fast_distinct_with_key_guard(
    df_paste,
    c("k1", "k2"),
    max_radix_space = 1
  )
  expect_identical(res_paste_dist$val, c(10L, 20L))

  res_paste_match <- .fast_match_rows(
    tidytable::tidytable(k1 = c("b", "a", "z"), k2 = c("2", "1", "9")),
    df_paste,
    by = c("k1", "k2"),
    max_radix_space = 1
  )
  expect_identical(res_paste_match, c(3L, 1L, NA_integer_))

  tf_empty <- withr::local_tempfile(fileext = ".tsv")
  file.create(tf_empty)
  expect_error(.read_sirius_tabular(tf_empty), "first five rows are empty")
  expect_error(
    .read_sirius_tabular(textConnection("")),
    "first five rows are empty"
  )

  # Directory fallback when .get_sirius_zip_names errors in load_sirius_tables and load_sirius_summaries
  dir_fb <- withr::local_tempdir()
  testthat::with_mocked_bindings(
    .get_sirius_zip_names = function(...) stop("not a zip"),
    read_from_sirius_zip = function(...) tidytable::tidytable(),
    {
      tbls_fb <- load_sirius_tables(dir_fb, version = "6")
      expect_true(is.list(tbls_fb))
      sums_fb <- load_sirius_summaries(dir_fb)
      expect_equal(nrow(sums_fb), 0L)
    }
  )
})

test_that("split_sirius_results handles tables missing feature_id column", {
  tbl <- tidytable::tidytable(
    feature_mz = 200.0,
    candidate_structure_molecular_formula = "C6H12O6",
    candidate_structure_inchikey_connectivity_layer = "WQZGKKKJIJFFOK",
    candidate_score_sirius_csi = -5.0
  )
  out <- split_sirius_results(tbl)
  expect_true(is.list(out))
  expect_identical(nrow(out$canopus), 1L)
  expect_identical(nrow(out$formula), 1L)
  expect_identical(nrow(out$structures), 1L)
})

test_that("select_sirius_columns_spectral reads the feature of older v6 exports", {
  out <- select_sirius_columns_spectral(
    tidytable::tidytable(
      providedFeatureId = "7",
      referenceSmiles = "CCO",
      similarity = "0.9"
    ),
    sirius_version = "6"
  )
  expect_identical(out$feature_id, "7")
})

test_that("analog hits are filtered without structure candidates", {
  spectral <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_library = c("SIRIUS spectral", "SIRIUS spectral (analog)"),
    candidate_structure_smiles_no_stereo = c("CCO", "CCCO"),
    candidate_structure_error_mz = c(0.001, 14.0157),
    candidate_score_similarity = c(0.9, 0.9)
  )
  expect_identical(
    merge_sirius_structures_with_spectral(
      tidytable::tidytable(),
      spectral,
      max_analog_abs_mz_error = 0.01
    )$feature_id,
    "F1"
  )
  spectral$candidate_structure_smiles_no_stereo <- NA_character_
  expect_identical(
    merge_sirius_structures_with_spectral(
      tidytable::tidytable(
        feature_id = "F3",
        candidate_structure_smiles_no_stereo = "C"
      ),
      spectral,
      max_analog_abs_mz_error = 0.01
    )$feature_id,
    c("F3", "F1")
  )
})
