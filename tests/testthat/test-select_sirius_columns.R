# Test Suite: select_sirius_columns ----

library(testthat)

## Validation ----

test_that("test-select_sirius_columns_canopus validates df parameter", {
  expect_error(
    select_sirius_columns_canopus(df = "not_a_df", sirius_version = "5"),
    "Fix: Ensure input is a valid data frame",
    fixed = TRUE
  )
})

test_that("test-select_sirius_columns_canopus validates sirius_version", {
  df <- tidytable::tidytable(id = "test")

  expect_error(
    select_sirius_columns_canopus(df = df, sirius_version = "7"),
    "sirius_version must be '5' or '6'",
    class = "tima_validation_error"
  )

  expect_error(
    select_sirius_columns_canopus(df = df, sirius_version = "invalid"),
    "sirius_version must be '5' or '6'",
    class = "tima_validation_error"
  )
})

test_that("test-select_sirius_columns_canopus handles empty dataframe", {
  df <- tidytable::tidytable(id = character())

  result <- select_sirius_columns_canopus(df = df, sirius_version = "5")
  expect_equal(nrow(result), 0)
})

## Behavior ----

test_that("test-select_sirius_columns_canopus processes SIRIUS v5 data", {
  df <- tidytable::tidytable(
    id = c("feature_1"),
    adduct = c("[M+H]+"),
    molecularFormula = c("C6H12O6"),
    `NPC.pathway` = c("Pathway1"),
    `NPC.pathway.Probability` = c("0.9"),
    `NPC.superclass` = c("Super1"),
    `NPC.superclass.Probability` = c("0.8"),
    `NPC.class` = c("Class1"),
    `NPC.class.Probability` = c("0.7"),
    `ClassyFire.superclass` = c("CFSuper"),
    `ClassyFire.superclass.probability` = c("0.85"),
    `ClassyFire.class` = c("CFClass"),
    `ClassyFire.class.Probability` = c("0.75"),
    `ClassyFire.most.specific.class` = c("CFMost"),
    `ClassyFire.most.specific.class.Probability` = c("0.65")
  )

  result <- select_sirius_columns_canopus(df = df, sirius_version = "5")

  expect_true("feature_id" %in% names(result))
  expect_true("candidate_adduct" %in% names(result))
  expect_true("feature_pred_tax_npc_01pat_val" %in% names(result))
  expect_equal(nrow(result), 1)
})

test_that("test-select_sirius_columns_canopus processes SIRIUS v6 data", {
  df <- tidytable::tidytable(
    mappingFeatureId = c("F1"),
    adduct = c("[M+H]+"),
    molecularFormula = c("C6H12O6"),
    `NPC.pathway` = c("Pathway1"),
    `NPC.pathway.Probability` = c("0.9")
  )

  result <- select_sirius_columns_canopus(df = df, sirius_version = "6")

  expect_true("feature_id" %in% names(result))
  expect_equal(result$feature_id[1], "F1")
})

test_that("test-select_sirius_columns_canopus handles missing columns", {
  df <- tidytable::tidytable(
    id = c("feature_1"),
    adduct = c("[M+H]+")
  )

  result <- select_sirius_columns_canopus(df = df, sirius_version = "5")

  expect_true("feature_id" %in% names(result))
  expect_true("candidate_adduct" %in% names(result))
})

test_that("test-select_sirius_columns_canopus removes duplicates", {
  df <- tidytable::tidytable(
    id = c("feature_1", "feature_1"),
    adduct = c("[M+H]+", "[M+H]+"),
    molecularFormula = c("C6H12O6", "C6H12O6")
  )

  result <- select_sirius_columns_canopus(df = df, sirius_version = "5")

  expect_equal(nrow(result), 1)
})

## select_sirius_columns_formulas ----

test_that("test-select_sirius_columns_formulas processes SIRIUS v5 formulas", {
  df <- tidytable::tidytable(
    id = c("feature_1"),
    ionMass = c("180.0634"),
    `massErrorPrecursor.ppm.` = c("2.5"),
    adduct = c("[M+H]+")
  )

  result <- select_sirius_columns_formulas(df = df, sirius_version = "5")

  expect_true("feature_id" %in% names(result))
  ## exact_mass is now recomputed from SMILES downstream; only error_mz is kept
  expect_true("candidate_structure_error_mz" %in% names(result))
})

test_that("test-select_sirius_columns_formulas processes SIRIUS v6 formulas", {
  df <- tidytable::tidytable(
    mappingFeatureId = c("F1"),
    ionMass = c("180.0634"),
    `massErrorPrecursor.ppm.` = c("2.5"),
    adduct = c("[M+H]+")
  )

  result <- select_sirius_columns_formulas(df = df, sirius_version = "6")

  expect_true("feature_id" %in% names(result))
  expect_equal(result$feature_id[1], "F1")
})

test_that("test-select_sirius_columns_formulas supports massErrorPrecursor(ppm) alias", {
  df <- tidytable::tidytable(
    mappingFeatureId = c("F1"),
    ionMass = c("180.0634"),
    `massErrorPrecursor(ppm)` = c("2.5"),
    adduct = c("[M+H]+")
  )

  result <- select_sirius_columns_formulas(df = df, sirius_version = "6")

  ## exact_mass is now recomputed from SMILES downstream; only error_mz is kept
  expect_true("candidate_structure_error_mz" %in% names(result))
  expect_true(!is.na(result$candidate_structure_error_mz[[1L]]))
})

## select_sirius_columns_structures ----

test_that("test-select_sirius_columns_structures processes SIRIUS v5 structures", {
  df <- tidytable::tidytable(
    feature_id = c("F1"),
    adduct = c("[M+H]+"),
    InChIkey2D = c("AAAAAAAAAAAA"),
    smiles = c("C")
  )

  result <- select_sirius_columns_structures(df = df, sirius_version = "5")

  expect_true("feature_id" %in% names(result))
  expect_equal(nrow(result), 1L)
})

test_that("test-select_sirius_columns_structures processes SIRIUS v6 structures", {
  df <- tidytable::tidytable(
    feature_id = c("F1"),
    adduct = c("[M+H]+"),
    InChIkey2D = c("AAAAAAAAAAAA"),
    smiles = c("C")
  )

  result <- select_sirius_columns_structures(df = df, sirius_version = "6")

  expect_true("feature_id" %in% names(result))
  expect_equal(nrow(result), 1L)
})

test_that("test-select_sirius_columns_structures accepts both string and numeric versions", {
  df <- tidytable::tidytable(
    feature_id = c("F1"),
    adduct = c("[M+H]+")
  )

  # Should accept "5"
  expect_no_error(select_sirius_columns_structures(
    df = df,
    sirius_version = "5"
  ))

  # Should accept 5
  expect_no_error(select_sirius_columns_structures(df = df, sirius_version = 5))

  # Should accept "6"
  expect_no_error(select_sirius_columns_structures(
    df = df,
    sirius_version = "6"
  ))

  # Should accept 6
  expect_no_error(select_sirius_columns_structures(df = df, sirius_version = 6))
})

test_that("test-select_sirius_columns_canopus supports hash-style alias columns", {
  df <- tidytable::tidytable(
    mappingFeatureId = c("F_alias"),
    adduct = c("[M+H]+"),
    molecularFormula = c("C10H14N2"),
    `NPC#pathway` = c("Alkaloids"),
    `NPC#pathway Probability` = c("0.91"),
    `NPC#superclass` = c("Pathway superclass"),
    `NPC#superclass Probability` = c("0.82"),
    `NPC#class` = c("Pathway class"),
    `NPC#class Probability` = c("0.77"),
    `ClassyFire#superclass` = c("Organic compounds"),
    `ClassyFire#superclass probability` = c("0.95"),
    `ClassyFire#class` = c("Alkaloids and derivatives"),
    `ClassyFire#class Probability` = c("0.87"),
    `ClassyFire#most specific class` = c("Indole alkaloids"),
    `ClassyFire#most specific class Probability` = c("0.81")
  )

  result <- select_sirius_columns_canopus(df = df, sirius_version = "6")

  expect_equal(result$feature_id[[1L]], "F_alias")
  expect_equal(result$feature_pred_tax_npc_01pat_val[[1L]], "Alkaloids")
  expect_equal(
    result$feature_pred_tax_cla_04dirpar_val[[1L]],
    "Indole alkaloids"
  )
})

test_that("test-select_sirius_columns_spectral maps direct spectral hits", {
  df <- tidytable::tidytable(
    mappingFeatureId = "F_spec",
    analogHit = "false",
    similarity = "0.81",
    sharedPeaks = "20",
    referenceSplash = "splash10-aaaa",
    referenceAdduct = "[M+H]+",
    referenceSmiles = "CCO",
    referenceName = "SpecMatch",
    InChIkey2D = "ABCDEFGHIJKLMN",
    ionMass = "201.0500",
    referencePrecursorMz = "201.0488"
  )

  result <- select_sirius_columns_spectral(df = df, sirius_version = "6")

  expect_equal(result$feature_id[[1L]], "F_spec")
  expect_equal(result$candidate_library[[1L]], "SIRIUS spectral")
  expect_equal(result$candidate_spectrum_id[[1L]], "splash10-aaaa")
  expect_equal(result$candidate_structure_name[[1L]], "SpecMatch")
  expect_equal(as.numeric(result$candidate_score_similarity[[1L]]), 0.81)
  expect_equal(
    as.integer(result$candidate_count_similarity_peaks_matched[[1L]]),
    20L
  )
  expect_equal(
    round(as.numeric(result$candidate_structure_error_mz[[1L]]), 4),
    round(201.0500 - 201.0488, 4)
  )
})

test_that("test-select_sirius_columns_spectral does not fallback for spectrum id and name", {
  df <- tidytable::tidytable(
    mappingFeatureId = "F_spec3",
    analogHit = "false",
    similarity = "0.66",
    sharedPeaks = "8",
    splash = "splash10-bbbb",
    name = "FallbackName",
    referenceAdduct = "[M+H]+",
    referenceSmiles = "CCN",
    InChIkey2D = "YYYYYYYYYYYYYY",
    ionMass = "155.1000",
    referencePrecursorMz = "155.0990"
  )

  result <- select_sirius_columns_spectral(df = df, sirius_version = "6")

  expect_true(is.na(result$candidate_spectrum_id[[1L]]))
  expect_true(is.na(result$candidate_structure_name[[1L]]))
})

test_that("test-select_sirius_columns_spectral approximates error_mz from precursor mz columns", {
  df <- tidytable::tidytable(
    mappingFeatureId = "F_spec2",
    analogHit = "false",
    similarity = "0.75",
    sharedPeaks = "10",
    referenceAdduct = "[M+H]+",
    referenceSmiles = "CCCO",
    InChIkey2D = "XXXXXXXXXXX",
    ionMass = "201.0500",
    referencePrecursorMz = "201.0488"
  )

  result <- select_sirius_columns_spectral(df = df, sirius_version = "6")

  err <- as.numeric(result$candidate_structure_error_mz[[1L]])
  expect_true(!is.na(err))
  expect_equal(round(err, 4), round(201.0500 - 201.0488, 4))
})

test_that("test-select_sirius_columns_spectral maps analog hits", {
  df <- tidytable::tidytable(
    mappingFeatureId = "F_analog",
    analogHit = "true",
    similarity = "0.37",
    sharedPeaks = "7",
    referenceAdduct = "[M+H3N+H]+",
    referenceSmiles = "CCCC",
    referenceName = "AnalogMatch",
    InChIkey2D = "ZZZZZZZZZZZZZZ",
    ionMass = "300.1500",
    referencePrecursorMz = "283.1184"
  )

  result <- select_sirius_columns_spectral(df = df, sirius_version = "6")

  expect_equal(result$feature_id[[1L]], "F_analog")
  expect_equal(result$candidate_library[[1L]], "SIRIUS spectral (analog)")
  expect_equal(as.numeric(result$candidate_score_similarity[[1L]]), 0.37)
  # For analog hits the mass deviation is the delta-mass between query and reference
  expect_equal(
    round(as.numeric(result$candidate_structure_error_mz[[1L]]), 4),
    round(300.1500 - 283.1184, 4)
  )

  # Edge cases: .fast_strip_whitespace (empty and >256 elements), select_sirius_columns_formulas with molecularFormula & ZodiacScore & no massErrorPrecursor, and select_sirius_columns_spectral with empty df, whitespace analogHit, and NA feature_id
  expect_identical(.fast_strip_whitespace(character(0)), character(0))
  big_adducts <- rep(c("[M + H]+", "[M + Na]+"), each = 150L)
  expect_identical(
    unique(.fast_strip_whitespace(big_adducts)),
    c("[M+H]+", "[M+Na]+")
  )

  df_form_full <- tidytable::tidytable(
    mappingFeatureId = "F1",
    ionMass = "180.0634",
    adduct = "[M + H]+",
    molecularFormula = "C6H12O6",
    ZodiacScore = "0.99",
    SiriusScore = "12.3"
  )
  res_form_full <- select_sirius_columns_formulas(df_form_full, "6")
  expect_equal(res_form_full$candidate_structure_molecular_formula, "C6H12O6")
  expect_equal(res_form_full$candidate_score_sirius_zodiac, "0.99")
  expect_true(is.na(res_form_full$candidate_structure_error_mz))

  expect_equal(
    nrow(select_sirius_columns_spectral(tidytable::tidytable(), "6")),
    0L
  )
  df_spec_edge <- tidytable::tidytable(
    mappingFeatureId = c("F1", NA_character_),
    analogHit = c(" true ", "false"),
    ionMass = c("100.0", "200.0"),
    referencePrecursorMz = c("100.0", "200.0")
  )
  res_spec_edge <- select_sirius_columns_spectral(df_spec_edge, "6")
  expect_equal(nrow(res_spec_edge), 1L)
  expect_equal(res_spec_edge$candidate_library, "SIRIUS spectral (analog)")
})

test_that("test-select_sirius_columns_spectral maps SIRIUS v5 id column", {
  df_v5 <- tidytable::tidytable(
    id = "sirius_v5_F9",
    analogHit = "false",
    similarity = "0.88",
    sharedPeaks = "12",
    referenceAdduct = "[M+H]+",
    referenceSmiles = "CCO",
    ionMass = "47.049",
    referencePrecursorMz = "47.049"
  )
  res_v5 <- select_sirius_columns_spectral(df_v5, sirius_version = "5")
  expect_identical(res_v5$feature_id[[1L]], "F9")
  expect_identical(res_v5$candidate_library[[1L]], "SIRIUS spectral")
})

test_that("the m/z error of ions with an in-source loss is the one of the ion", {
  # Two readings of the same ion in the example of SIRIUS 6, then the adducts
  # whose error SIRIUS gives relative to the ion
  formulas <- tidytable::tidytable(
    mappingFeatureId = c("39", "39", "46", "46", "1", "2", "3", "4"),
    adduct = c(
      "[M - H2O + H]+",
      "[M + H]+",
      "[M - H4O2 + H]+",
      "[M + H]+",
      "[M - H]-",
      "[M + C2H3N + H]+",
      "[M - H2O - H]-",
      NA
    ),
    `massErrorPrecursor(ppm)` = c(
      -87413.493,
      2.353,
      -128195.114,
      -3.103,
      5,
      5,
      5,
      5
    ),
    ionMass = c(206.033, 206.033, 280.994, 280.994, 200, 200, 200, 200)
  )
  errors <- select_sirius_columns_formulas(
    formulas,
    sirius_version = "6"
  )$candidate_structure_error_mz
  expect_lt(abs(errors[[1L]] - errors[[2L]]), 1e-4)
  expect_lt(abs(errors[[3L]] - errors[[4L]]), 1e-4)
  expect_equal(errors[5:8], rep(0.001, 4L))
})

test_that(".mass_of_adduct_losses divides neutral loss mass by charge", {
  m_h2o <- unname(calculate_formula_mass("H2O"))
  expect_equal(
    .mass_of_adduct_losses(c("[M-H2O+H]+", "[M-H2O+2H]2+")),
    c(m_h2o, m_h2o / 2),
    tolerance = 1e-9
  )
})

test_that("a zero charge marker cannot turn a zero loss into NaN", {
  expect_equal(.mass_of_adduct_losses("[M]0+"), 0)
})
