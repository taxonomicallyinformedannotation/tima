# Test Suite: prepare_annotations_sirius ----

library(testthat)

## Validation ----

test_that("test-prepare_annotations_sirius validates sirius_version", {
  s <- stage_structure_fixtures("prep_sirius_structures")
  tmp <- tempdir()
  out_ann <- file.path(tmp, "ann.tsv")
  out_can <- file.path(tmp, "can.tsv")
  out_for <- file.path(tmp, "for.tsv")
  expect_error(
    prepare_annotations_sirius(
      input_directory = temp_test_path("missing.zip"),
      output_ann = out_ann,
      output_can = out_can,
      output_for = out_for,
      sirius_version = "7",
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc
    ),
    "sirius_version must be '5' or '6'",
    class = "tima_validation_error"
  )
})

test_that("test-prepare_annotations_sirius validates output parameters and structure files", {
  s <- stage_structure_fixtures("prep_sirius_structures")
  expect_error(
    prepare_annotations_sirius(
      input_directory = temp_test_path("missing.zip"),
      output_ann = c("a", "b"),
      output_can = "can.tsv",
      output_for = "for.tsv",
      sirius_version = "5",
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc
    ),
    "Output path\\(s\\) must be single character strings.*output_ann",
    class = "tima_validation_error"
  )
  expect_error(
    prepare_annotations_sirius(
      input_directory = temp_test_path("missing.zip"),
      output_ann = "ann.tsv",
      output_can = "can.tsv",
      output_for = "for.tsv",
      sirius_version = "5",
      str_stereo = temp_test_path("missing.tsv"),
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc
    ),
    "Required file(s) not found:",
    fixed = TRUE
  )
})

## Behavior ----

test_that("test-prepare_annotations_sirius handles missing input by producing empty outputs", {
  s <- stage_structure_fixtures("prep_sirius_structures")
  tmp <- tempdir()
  out_ann <- file.path(tmp, "ann.tsv")
  out_can <- file.path(tmp, "can.tsv")
  out_for <- file.path(tmp, "for.tsv")
  res <- prepare_annotations_sirius(
    input_directory = temp_test_path("not_there.zip"),
    output_ann = out_ann,
    output_can = out_can,
    output_for = out_for,
    sirius_version = "5",
    str_stereo = s$stereo,
    str_met = s$met,
    str_tax_cla = s$cla,
    str_tax_npc = s$npc
  )
  expect_true(file.exists(out_can))
  expect_true(file.exists(out_for))
  expect_true(file.exists(out_ann))
  expect_true(is.character(res[1]))
})

test_that("test-prepare_annotations_sirius handles version 6", {
  s <- stage_structure_fixtures("prep_sirius_structures")
  tmp <- tempdir()
  out_ann <- file.path(tmp, "ann_v6.tsv")
  out_can <- file.path(tmp, "can_v6.tsv")
  out_for <- file.path(tmp, "for_v6.tsv")
  res <- prepare_annotations_sirius(
    input_directory = temp_test_path("not_there.zip"),
    output_ann = out_ann,
    output_can = out_can,
    output_for = out_for,
    sirius_version = "6",
    str_stereo = s$stereo,
    str_met = s$met,
    str_tax_cla = s$cla,
    str_tax_npc = s$npc
  )
  expect_true(file.exists(out_can))
  expect_true(file.exists(out_for))
  expect_true(file.exists(out_ann))
})

test_that("test-prepare_annotations_sirius validates numeric version", {
  s <- stage_structure_fixtures("prep_sirius_structures")
  tmp <- tempdir()
  out_ann <- file.path(tmp, "ann_numeric.tsv")
  out_can <- file.path(tmp, "can_numeric.tsv")
  out_for <- file.path(tmp, "for_numeric.tsv")

  # Numeric versions should be converted and accepted
  expect_no_error(
    prepare_annotations_sirius(
      input_directory = temp_test_path("not_there.zip"),
      output_ann = out_ann,
      output_can = out_can,
      output_for = out_for,
      sirius_version = 5,
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc
    )
  )
})

test_that("test-prepare_annotations_sirius uses populated input branch when directory exists", {
  s <- stage_structure_fixtures("prep_sirius_structures")
  input_dir <- temp_test_dir("sirius_present")
  out_ann <- file.path(input_dir, "ann.tsv")
  out_can <- file.path(input_dir, "can.tsv")
  out_for <- file.path(input_dir, "for.tsv")
  exported <- new.env(parent = emptyenv())

  res <- with_mocked_bindings(
    .prepare_sirius_annotations_table = function(...) {
      f1 <- tidytable::tidytable(feature_id = "F1")
      list(canopus = f1, formula = f1, structures = f1)
    },
    .export_sirius_outputs = function(
      splits,
      output_can,
      output_for,
      output_ann,
      step_params = NULL
    ) {
      exported[["can"]] <- output_can
      exported[["for"]] <- output_for
      exported[["ann"]] <- output_ann
      invisible(NULL)
    },
    log_operation = function(...) "ctx",
    log_debug = function(...) invisible(NULL),
    log_complete = function(...) invisible(NULL),
    prepare_annotations_sirius(
      input_directory = input_dir,
      output_ann = out_ann,
      output_can = out_can,
      output_for = out_for,
      sirius_version = "5",
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc
    )
  )

  expect_identical(unname(res), c(out_can, out_for, out_ann))
  expect_identical(exported$can, out_can)
  expect_identical(exported[["for"]], out_for)
  expect_identical(exported$ann, out_ann)
})

test_that("normalize and component helpers for SIRIUS annotations behave as expected", {
  for (bad_dir in list(NULL, NA, NA_character_, "", character(0L))) {
    expect_identical(
      .normalize_sirius_input_directory(bad_dir),
      "Th1sd1rw0nt3x1st"
    )
  }
  expect_identical(.normalize_sirius_input_directory("path"), "path")
  expect_identical(
    .normalize_sirius_input_directory(c("path1", "path2")),
    "path1"
  )

  tables <- list(
    canopus = tidytable::tidytable(feature_id = "F1", raw = "can"),
    formulas = tidytable::tidytable(feature_id = "F1", raw = "for"),
    structures = tidytable::tidytable(id = "raw_id", mappingFeatureId = "F1"),
    denovo = tidytable::tidytable(mappingFeatureId = "F1"),
    spectral = tidytable::tidytable(feature_id = "F1")
  )
  summaries <- tidytable::tidytable(feature_id = "SUM1")

  out <- with_mocked_bindings(
    select_sirius_columns_canopus = function(x, sirius_version) {
      tidytable::mutate(x, version = sirius_version)
    },
    select_sirius_columns_formulas = function(x, sirius_version) {
      tidytable::mutate(x, version = sirius_version)
    },
    select_sirius_columns_structures = function(x, sirius_version) {
      tidytable::select(
        x,
        tidytable::any_of(c("feature_id", "mappingFeatureId"))
      ) |>
        tidytable::mutate(version = sirius_version)
    },
    select_sirius_columns_spectral = function(x, sirius_version) {
      tidytable::mutate(x, version = sirius_version)
    },
    harmonize_names_sirius = function(x) paste0("harm_", x),
    .prepare_sirius_table_components(tables, summaries, sirius_version = "5")
  )

  expect_true(all(
    c("canopus", "formulas", "structures", "denovo", "spectral") %in% names(out)
  ))
  expect_true(any(out$structures$feature_id == "SUM1"))
  expect_true(any(out$structures$feature_id == "harm_raw_id"))
  expect_identical(out$denovo$feature_id, "F1")
})

test_that("prepare_sirius_annotations_table orchestrates joins and metadata selection", {
  result <- with_mocked_bindings(
    load_sirius_tables = function(input_directory, version) {
      list(dummy = version)
    },
    load_sirius_summaries = function(input_directory) {
      tidytable::tidytable(feature_id = "F1")
    },
    .prepare_sirius_table_components = function(
      tables,
      summaries,
      sirius_version
    ) {
      list(
        canopus = tidytable::tidytable(feature_id = "F1"),
        formulas = tidytable::tidytable(feature_id = "F1"),
        structures = tidytable::tidytable(feature_id = "F1"),
        denovo = tidytable::tidytable(feature_id = "F1"),
        spectral = tidytable::tidytable(feature_id = "F1")
      )
    },
    join_sirius_annotation_tables = function(
      structures_prepared,
      formulas_prepared,
      canopus_prepared,
      denovo_prepared
    ) {
      tidytable::tidytable(feature_id = "F1")
    },
    merge_sirius_structures_with_spectral = function(
      structures_enriched,
      spectral,
      max_analog_abs_mz_error
    ) {
      tidytable::tidytable(feature_id = "F1", merged = TRUE)
    },
    select_annotations_columns = function(
      table,
      str_stereo,
      str_met,
      str_tax_cla,
      str_tax_npc
    ) {
      table
    },
    log_debug = function(...) invisible(NULL),
    .prepare_sirius_annotations_table(
      input_directory = "dummy.zip",
      sirius_version = "6",
      max_analog_abs_mz_error = 0.01,
      str_stereo = "stereo.tsv",
      str_met = "metadata.tsv",
      str_tax_cla = "cla.tsv",
      str_tax_npc = "npc.tsv"
    )
  )

  expect_true(all(
    c(
      "candidate_structure_tax_cla_chemontid",
      "candidate_structure_tax_cla_01kin"
    ) %in%
      names(result$structures)
  ))
})

## Internal Helper Tests ----

test_that("validate_sirius_inputs validates version correctly", {
  s <- stage_structure_fixtures("prep_sirius_structures")
  tmp <- tempdir()

  expect_error(
    validate_sirius_inputs(
      sirius_version = "4",
      output_ann = file.path(tmp, "ann.tsv"),
      output_can = file.path(tmp, "can.tsv"),
      output_for = file.path(tmp, "for.tsv"),
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc,
      max_analog_abs_mz_error = 0.01
    ),
    "sirius_version must be '5' or '6'",
    class = "tima_validation_error"
  )

  # Test invalid type
  expect_error(
    validate_sirius_inputs(
      sirius_version = "invalid",
      output_ann = file.path(tmp, "ann.tsv"),
      output_can = file.path(tmp, "can.tsv"),
      output_for = file.path(tmp, "for.tsv"),
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc,
      max_analog_abs_mz_error = 0.01
    ),
    "sirius_version must be '5' or '6'",
    class = "tima_validation_error"
  )
})

test_that("validate_sirius_inputs validates output paths", {
  s <- stage_structure_fixtures("prep_sirius_structures")

  expect_error(
    validate_sirius_inputs(
      sirius_version = "5",
      output_ann = c("path1", "path2"),
      output_can = "can.tsv",
      output_for = "for.tsv",
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc,
      max_analog_abs_mz_error = 0.01
    ),
    "Output path\\(s\\) must be single character strings.*output_ann",
    class = "tima_validation_error"
  )

  expect_error(
    validate_sirius_inputs(
      sirius_version = "5",
      output_ann = "ann.tsv",
      output_can = 123,
      output_for = "for.tsv",
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc,
      max_analog_abs_mz_error = 0.01
    ),
    "Output path\\(s\\) must be single character strings.*output_can",
    class = "tima_validation_error"
  )

  expect_error(
    validate_sirius_inputs(
      sirius_version = "5",
      output_ann = "ann.tsv",
      output_can = "can.tsv",
      output_for = NULL,
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc,
      max_analog_abs_mz_error = 0.01
    ),
    "Output path\\(s\\) must be single character strings.*output_for",
    class = "tima_validation_error"
  )
})

test_that("validate_sirius_inputs checks structure file existence", {
  s <- stage_structure_fixtures("prep_sirius_structures")
  tmp <- tempdir()

  expect_error(
    validate_sirius_inputs(
      sirius_version = "5",
      output_ann = file.path(tmp, "ann.tsv"),
      output_can = file.path(tmp, "can.tsv"),
      output_for = file.path(tmp, "for.tsv"),
      str_stereo = "nonexistent_stereo.tsv",
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc,
      max_analog_abs_mz_error = 0.01
    ),
    "file.*not found"
  )

  expect_error(
    validate_sirius_inputs(
      sirius_version = "5",
      output_ann = file.path(tmp, "ann.tsv"),
      output_can = file.path(tmp, "can.tsv"),
      output_for = file.path(tmp, "for.tsv"),
      str_stereo = s$stereo,
      str_met = "nonexistent_metadata.tsv",
      str_tax_cla = s$cla,
      str_tax_npc = s$npc,
      max_analog_abs_mz_error = 0.01
    ),
    "file.*not found"
  )
})

test_that("validate_sirius_inputs validates max_analog_abs_mz_error", {
  s <- stage_structure_fixtures("prep_sirius_structures")
  tmp <- tempdir()

  expect_error(
    validate_sirius_inputs(
      sirius_version = "5",
      output_ann = file.path(tmp, "ann.tsv"),
      output_can = file.path(tmp, "can.tsv"),
      output_for = file.path(tmp, "for.tsv"),
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc,
      max_analog_abs_mz_error = -0.01
    ),
    "max_analog_abs_mz_error out of valid range",
    fixed = TRUE
  )
})

test_that("get_sirius_filenames returns correct names for version 6", {
  result <- get_sirius_filenames("6")

  expect_true(is.list(result))
  # v6 patterns are regex, not exact filenames
  expect_true(grepl("canopus_formula_summary", result$canopus))
  expect_true(grepl("formula_identifications", result$formulas))
  expect_true(grepl("structure_identifications", result$structures))
  expect_true(grepl("denovo_structure_identifications", result$denovo))
  expect_true(grepl("spectral_matches", result$spectral))
})

test_that("get_sirius_filenames v6 patterns match expected filenames", {
  result <- get_sirius_filenames("6")

  # Standard _all filenames
  expect_true(grepl(result$canopus, "canopus_formula_summary_all.tsv"))
  expect_true(grepl(result$formulas, "proj/formula_identifications_all.tsv"))
  expect_true(grepl(
    result$structures,
    "proj/structure_identifications_all.tsv"
  ))
  expect_true(grepl(result$denovo, "denovo_structure_identifications_all.tsv"))
  expect_true(grepl(result$spectral, "spectral_matches_all.tsv"))

  # Variant suffixes (e.g. top-N filters from SIRIUS)
  expect_true(grepl(result$canopus, "canopus_formula_summary-15.tsv"))
  expect_true(grepl(result$formulas, "proj/formula_identifications-15.tsv"))
  expect_true(grepl(result$structures, "proj/structure_identifications-15.tsv"))
  expect_true(grepl(result$denovo, "denovo_structure_identifications-15.tsv"))
  expect_true(grepl(result$spectral, "spectral_matches_analog_top-15.tsv"))

  # structures must NOT match denovo_structure_identifications
  expect_false(grepl(
    result$structures,
    "denovo_structure_identifications_all.tsv"
  ))
})

test_that("get_sirius_filenames returns correct patterns for version 6", {
  result <- get_sirius_filenames("6")

  expect_true(is.list(result))

  # Patterns should match the standard _all.tsv filenames
  expect_true(grepl(
    result$canopus,
    "canopus_formula_summary_all.tsv",
    perl = TRUE
  ))
  expect_true(grepl(
    result$formulas,
    "formula_identifications_all.tsv",
    perl = TRUE
  ))
  expect_true(grepl(
    result$structures,
    "/structure_identifications_all.tsv",
    perl = TRUE
  ))
  expect_true(grepl(
    result$denovo,
    "denovo_structure_identifications_all.tsv",
    perl = TRUE
  ))
  expect_true(grepl(result$spectral, "spectral_matches_all.tsv", perl = TRUE))

  # Patterns should also match variant suffixes (e.g. -15, _analog_top-15)
  expect_true(grepl(
    result$canopus,
    "canopus_formula_summary-15.tsv",
    perl = TRUE
  ))
  expect_true(grepl(
    result$formulas,
    "formula_identifications-15.tsv",
    perl = TRUE
  ))
  expect_true(grepl(
    result$spectral,
    "spectral_matches_analog_top-15.tsv",
    perl = TRUE
  ))

  # structures pattern must NOT match denovo_structure_identifications
  expect_false(grepl(
    result$structures,
    "denovo_structure_identifications_all.tsv",
    perl = TRUE
  ))
})

test_that("create_empty_sirius_annotations returns proper template", {
  result <- create_empty_sirius_annotations()

  expect_true(tidytable::is_tidytable(result))
  expect_equal(nrow(result), 1L)
  expect_true(all(is.na(unlist(result))))

  # Check for SIRIUS-specific columns
  expected_cols <- c(
    "feature_pred_tax_cla_02sup_val",
    "feature_pred_tax_cla_03cla_val",
    "feature_pred_tax_npc_01pat_val",
    "candidate_score_sirius_sirius",
    "candidate_score_sirius_zodiac"
  )

  expect_true(all(expected_cols %in% names(result)))
})

test_that("split_sirius_results splits table correctly", {
  # Create mock combined table
  mock_table <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    feature_pred_tax_cla_01kin_val = c("Kingdom1", NA, "Kingdom3"),
    feature_pred_tax_cla_02sup_val = c(
      "Superclass1",
      "Superclass2",
      "Superclass2"
    ),
    candidate_adduct = c("[M+H]+", "[M+Na]+", "[M+H]+"),
    candidate_score_sirius_sirius = c(0.9, 0.8, 0.7),
    candidate_structure_inchikey = c("KEY1", "KEY2", "KEY3"),
    candidate_count_sirius_peaks_explained = c(1, 2, 3)
  )

  result <- split_sirius_results(mock_table)

  expect_true(is.list(result))
  expect_true("canopus" %in% names(result))
  expect_true("formula" %in% names(result))
  expect_true("structures" %in% names(result))

  expect_true(tidytable::is_tidytable(result$canopus))
  expect_true(tidytable::is_tidytable(result$formula))
  expect_true(tidytable::is_tidytable(result$structures))
})

test_that("read_sirius_internal_file falls back gracefully when zip entry fails", {
  tmp_dir <- withr::local_tempdir()
  fake_zip <- file.path(tmp_dir, "corrupt.zip")
  writeLines("not a valid zip archive", fake_zip)

  res <- suppressWarnings(
    read_sirius_internal_file(fake_zip, "missing_entry.tsv")
  )
  expect_true(tidytable::is_tidytable(res))
  expect_identical(nrow(res), 0L)
})

test_that(".prepare_sirius_table_components maps mappingFeatureId for SIRIUS v6", {
  tables <- list(
    canopus = tidytable::tidytable(feature_id = "F1"),
    formulas = tidytable::tidytable(feature_id = "F1"),
    structures = tidytable::tidytable(mappingFeatureId = "M6_1"),
    denovo = tidytable::tidytable(mappingFeatureId = "F1"),
    spectral = tidytable::tidytable(feature_id = "F1")
  )
  summaries <- tidytable::tidytable(feature_id = "SUM6")
  out <- with_mocked_bindings(
    select_sirius_columns_canopus = function(x, sirius_version) x,
    select_sirius_columns_formulas = function(x, sirius_version) x,
    select_sirius_columns_structures = function(x, sirius_version) {
      tidytable::select(x, tidytable::any_of("feature_id"))
    },
    select_sirius_columns_spectral = function(x, sirius_version) x,
    .prepare_sirius_table_components(tables, summaries, sirius_version = "6")
  )
  expect_true(all(c("SUM6", "M6_1") %in% out$structures$feature_id))
})

test_that("SIRIUS directories keep formulas and classes without structure", {
  s <- stage_structure_fixtures("sirius_dir")
  dir <- temp_test_dir("sirius_dir_input")
  write <- function(x, name) {
    data.table::fwrite(x, file.path(dir, name), sep = "\t")
  }
  write(
    data.frame(
      formulaRank = 1,
      molecularFormula = c("C6H12O6", "C15H10O5"),
      adduct = "[M + H]+",
      "NPC#pathway" = "Polyketides",
      "NPC#pathway Probability" = 0.9,
      "ClassyFire#superclass" = "x",
      "ClassyFire#superclass probability" = 0.9,
      mappingFeatureId = 1:2,
      check.names = FALSE
    ),
    "canopus_formula_summary.tsv"
  )
  write(
    data.frame(
      formulaRank = 1,
      molecularFormula = c("C6H12O6", "C15H10O5"),
      adduct = "[M + H]+",
      SiriusScore = 10,
      numExplainedPeaks = 5,
      "massErrorPrecursor(ppm)" = c(2, -3),
      ionMass = c(181.07, 271.06),
      mappingFeatureId = 1:2,
      check.names = FALSE
    ),
    "formula_identifications.tsv"
  )
  write(
    data.frame(
      structurePerIdRank = 1:2,
      ConfidenceScoreApproximate = c("0.7", "N/A"),
      "CSI:FingerIDScore" = c("-20", "-90"),
      molecularFormula = c("C6H12O6", "C9H8O4"),
      adduct = "[M + H]+",
      name = "n",
      smiles = c("OCC1OC(O)C(O)C(O)C1O", "CC(=O)Oc1ccccc1C(=O)O"),
      mappingFeatureId = 1,
      check.names = FALSE
    ),
    "structure_identifications.tsv"
  )
  splits <- .prepare_sirius_annotations_table(
    input_directory = dir,
    sirius_version = "6",
    max_analog_abs_mz_error = 0.02,
    str_stereo = s$stereo,
    str_met = s$met,
    str_tax_cla = s$cla,
    str_tax_npc = s$npc
  )
  expect_setequal(splits$canopus$feature_id, c("1", "2"))
  expect_setequal(splits$formula$feature_id, c("1", "2"))
  expect_identical(unique(splits$structures$feature_id), "1")
  # The second candidate has no error of its own formula to report
  expect_identical(
    is.na(splits$structures$candidate_structure_error_mz),
    c(FALSE, TRUE)
  )
})

test_that("formula scores of SIRIUS reach permanently charged structures", {
  formulas <- tidytable::tidytable(
    feature_id = c("1", "2"),
    candidate_structure_molecular_formula = c("C20H17NO4", "C6H12O6"),
    candidate_score_sirius_zodiac = c("0.9", "0.8")
  )
  structures <- tidytable::tidytable(
    feature_id = c("1", "2", "3"),
    candidate_structure_molecular_formula = c(
      "C20H18NO4+",
      "C6H12O6",
      "C5H14NO+"
    )
  )
  out <- .add_formulas_of_charged_structures(
    formulas = formulas,
    structures = structures,
    sirius_formulas = c("C20H17NO4", "C6H12O6", "C5H13NO")
  )
  merged <- .rearrange_merge_formula_scores(structures, out)
  expect_identical(
    merged$candidate_score_sirius_zodiac,
    c("0.9", "0.8", NA_character_)
  )
  expect_identical(
    .add_formulas_of_charged_structures(
      formulas = formulas[0L, ],
      structures = structures,
      sirius_formulas = c("C20H17NO4", "C6H12O6", "C5H13NO")
    ),
    formulas[0L, ]
  )
})
