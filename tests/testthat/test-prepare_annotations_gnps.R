# Test Suite: prepare_annotations_gnps ----

library(testthat)

## Validation ----

test_that("test-prepare_annotations_gnps validates output path", {
  # Stage fixtures BEFORE changing directory
  s <- stage_structure_fixtures("prep_gnps_structures")
  withr::local_dir(new = as.character(s$root))

  expect_error(
    prepare_annotations_gnps(
      input = character(0),
      output = c("a.tsv", "b.tsv"),
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc
    ),
    "output must be a single character string",
    class = "tima_validation_error"
  )
})

test_that("test-prepare_annotations_gnps validates structure file paths", {
  out <- temp_test_path("gnps.tsv")

  expect_error(
    prepare_annotations_gnps(
      input = character(0),
      output = out,
      str_stereo = temp_test_path("missing.tsv"),
      str_met = temp_test_path("missing.tsv"),
      str_tax_cla = temp_test_path("missing.tsv"),
      str_tax_npc = temp_test_path("missing.tsv")
    ),
    "Required file(s) not found",
    fixed = TRUE
  )
})

# Behavior ----

test_that("test-prepare_annotations_gnps handles missing input files by creating empty output", {
  # Stage fixtures BEFORE changing directory
  s <- stage_structure_fixtures("prep_gnps_structures")
  withr::local_dir(new = as.character(s$root))

  out <- temp_test_path("gnps.tsv")
  res <- prepare_annotations_gnps(
    input = temp_test_path("does_not_exist.tsv"),
    output = out,
    str_stereo = s$stereo,
    str_met = s$met,
    str_tax_cla = s$cla,
    str_tax_npc = s$npc
  )
  expect_equal(res, out)
  expect_true(file.exists(out))
  df <- tidytable::fread(out)
  expect_true(is.data.frame(df))
})

test_that("test-prepare_annotations_gnps processes minimal valid GNPS file", {
  # Stage fixtures BEFORE changing directory
  s <- stage_structure_fixtures("prep_gnps_structures")
  withr::local_dir(new = as.character(s$root))
  out <- temp_test_path("gnps.tsv")
  gnps <- tidytable::tidytable(
    `#Scan#` = c("F1"),
    Adduct = c("[M+H]+"),
    MassDiff = c("1.007"),
    LibraryName = c("GNPS"),
    Compound_Name = c("Cmpd"),
    MQScore = c("0.9"),
    SharedPeaks = c("10"),
    INCHI = c("InChI=1S/C"),
    `InChIKey` = c("AAAAAAAAAAAAAA-BBBBBBBBBB-C"),
    `InChIKey-Planar` = c("AAAAAAAAAAAAAA-BBBBBBBBBB"),
    npclassifier_pathway = c("Path"),
    npclassifier_superclass = c("Sup"),
    npclassifier_class = c("Flavones|Flavonols"),
    ExactMass = c("100.0"),
    superclass = c("Super"),
    class = c("Class"),
    subclass = c("Subclass"),
    Precursor_MZ = c("100.0"),
    MZErrorPPM = c("10")
  )
  gnps_path <- temp_test_path("gnps_in.tsv")
  tidytable::fwrite(x = gnps, file = gnps_path, sep = "\t")
  res <- prepare_annotations_gnps(
    input = gnps_path,
    output = out,
    str_stereo = s$stereo,
    str_met = s$met,
    str_tax_cla = s$cla,
    str_tax_npc = s$npc
  )
  expect_equal(res, out)
  expect_true(file.exists(out))
  df <- tidytable::fread(out)
  expect_true("feature_id" %in% names(df))
  expect_equal(df$candidate_structure_error_mz, 0.001)
  expect_identical(df$candidate_structure_tax_npc_03cla, "Flavones $ Flavonols")
})

test_that(".add_gnps_error_mz converts MZErrorPPM to Da and ignores MassDiff", {
  df <- data.frame(
    MZErrorPPM = c("2", "-4"),
    Precursor_MZ = c("500", "250"),
    MassDiff = c("1.007", "0.001")
  )
  expect_equal(
    .add_gnps_error_mz(df)$candidate_structure_error_mz,
    c(0.001, -0.001)
  )
  # Measured minus library m/z, whatever the sign of the ppm error
  signed <- cbind(df, SpecMZ = c("499.999", "250.001"), LibMZ = c("500", "250"))
  expect_equal(
    .add_gnps_error_mz(signed)$candidate_structure_error_mz,
    c(-0.001, 0.001)
  )
  no_ppm <- .add_gnps_error_mz(data.frame(Precursor_MZ = "500"))
  expect_true(is.na(no_ppm$candidate_structure_error_mz))
})

test_that("prepare_annotations_gnps handles NA, empty string, and list(NA_character_) inputs", {
  s <- stage_structure_fixtures("prep_gnps_na")
  withr::local_dir(new = as.character(s$root))

  for (bad_in in list(NA, NA_character_, "", list(NA_character_))) {
    out <- temp_test_path("gnps_na.tsv")
    expect_no_error(
      res <- prepare_annotations_gnps(
        input = bad_in,
        output = out,
        str_stereo = s$stereo,
        str_met = s$met,
        str_tax_cla = s$cla,
        str_tax_npc = s$npc
      )
    )
    expect_identical(res, out)
    expect_true(file.exists(out))
    tbl <- tidytable::fread(out)
    expect_identical(nrow(tbl), 1L)
    expect_true(all(is.na(tbl$feature_id)))
  }
})

test_that("GNPS adducts without brackets get the usual notation", {
  bracketed <- c(
    "M+H" = "[M+H]+",
    "M-H2O+H" = "[M-H2O+H]+",
    "2M+Na" = "[2M+Na]+",
    "M+2H" = "[M+2H]2+",
    "M-H" = "[M-H]-",
    "M+FA" = "[M+FA]-",
    "M+FA-H" = "[M+FA-H]-",
    "[M+K]+" = "[M+K]+",
    "M" = NA,
    "M+H2O" = NA,
    "M+Ca-H" = NA
  )
  expect_identical(
    .bracket_gnps_adducts(
      tidytable::tidytable(candidate_adduct = names(bracketed))
    )$candidate_adduct,
    unname(bracketed)
  )
  no_adduct <- tidytable::tidytable(feature_id = "F1")
  expect_identical(.bracket_gnps_adducts(no_adduct), no_adduct)
})
