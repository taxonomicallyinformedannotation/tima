# Test Suite: prepare_annotations_mzmine ----

library(testthat)

## Validation ----

test_that("test-prepare_annotations_mzmine validates output path", {
  s <- stage_structure_fixtures("prep_mzmine_structures")
  withr::local_dir(new = as.character(s$root))

  expect_error(
    prepare_annotations_mzmine(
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

test_that("test-prepare_annotations_mzmine validates structure file paths", {
  out <- temp_test_path("mzmine.tsv")

  expect_error(
    prepare_annotations_mzmine(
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

## Behavior ----

test_that("test-prepare_annotations_mzmine handles missing input files by creating empty output", {
  s <- stage_structure_fixtures("prep_mzmine_structures")
  withr::local_dir(new = as.character(s$root))

  out <- temp_test_path("mzmine_empty.tsv")
  res <- prepare_annotations_mzmine(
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

test_that("test-prepare_annotations_mzmine processes minimal valid mzmine file", {
  s <- stage_structure_fixtures("prep_mzmine_structures")
  withr::local_dir(new = as.character(s$root))
  out <- temp_test_path("mzmine_valid.tsv")

  mzmine_data <- tidytable::tidytable(
    `id` = c("F1"),
    `compound_name` = c("Quercetin"),
    `inchi_key` = c("AAAAAAAAAAAAA-BBBBBBBBBB-C"),
    `smiles` = c("CCCC"),
    `mol_formula` = c("C10H12O2"),
    `adduct` = c("[M+H]+"),
    `score` = c("0.85"),
    `precursor_mz` = c("303.05")
  )
  mzmine_path <- temp_test_path("mzmine_in.tsv")
  tidytable::fwrite(x = mzmine_data, file = mzmine_path, sep = "\t")

  res <- prepare_annotations_mzmine(
    input = mzmine_path,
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
  expect_true("candidate_library" %in% names(df))
  expect_equal(df$candidate_library[1], "mzmine")
})

test_that("test-prepare_annotations_mzmine handles empty input vector", {
  s <- stage_structure_fixtures("prep_mzmine_structures")
  withr::local_dir(new = as.character(s$root))
  out <- temp_test_path("mzmine_empty_vec.tsv")

  res <- prepare_annotations_mzmine(
    input = character(0),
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

test_that("test-prepare_annotations_mzmine handles multiple input files", {
  s <- stage_structure_fixtures("prep_mzmine_structures")
  withr::local_dir(new = as.character(s$root))
  out <- temp_test_path("mzmine_multi.tsv")

  mzmine_data1 <- tidytable::tidytable(
    `id` = c("F1"),
    `compound_name` = c("Cmpd1"),
    `inchi_key` = c("AAAAAAAAAAAAA-BBBBBBBBBB-C"),
    `smiles` = c("CCCC"),
    `mol_formula` = c("C10H12O2"),
    `adduct` = c("[M+H]+"),
    `score` = c("0.9"),
    `precursor_mz` = c("300.0")
  )
  mzmine_data2 <- tidytable::tidytable(
    `id` = c("F2"),
    `compound_name` = c("Cmpd2"),
    `inchi_key` = c("AAAAAAAAAAAAA-BBBBBBBBBB-A"),
    `smiles` = c("CCCCOC"),
    `mol_formula` = c("C10H12O2"),
    `adduct` = c("[M-H]-"),
    `score` = c("0.75"),
    `precursor_mz` = c("350.0")
  )
  path1 <- temp_test_path("mzmine_multi_1.tsv")
  path2 <- temp_test_path("mzmine_multi_2.tsv")
  tidytable::fwrite(x = mzmine_data1, file = path1, sep = "\t")
  tidytable::fwrite(x = mzmine_data2, file = path2, sep = "\t")

  res <- prepare_annotations_mzmine(
    input = c(path1, path2),
    output = out,
    str_stereo = s$stereo,
    str_met = s$met,
    str_tax_cla = s$cla,
    str_tax_npc = s$npc
  )
  expect_equal(res, out)
  expect_true(file.exists(out))
  df <- tidytable::fread(out)
  expect_true(nrow(df) >= 2)
})

test_that("prepare_annotations_mzmine preserves optional MZmine fields and fallback identifiers", {
  s <- stage_structure_fixtures("prep_mzmine_structures")
  withr::local_dir(new = as.character(s$root))

  out_direct <- temp_test_path("mzmine_opt_direct.tsv")
  mz_direct <- tidytable::tidytable(
    id = "F10",
    compound_name = "TestCmpd",
    inchi_key = "LFQSCWFLJHTTHZ-UHFFFAOYSA-N",
    smiles = NA_character_,
    mol_formula = "C2H6O",
    adduct = "[M+H]+",
    score = "0.91",
    library = "MassBank",
    mz_diff = "0.0012",
    rt_diff = "-0.04",
    matched_signals = "7"
  )
  in_direct <- temp_test_path("mzmine_opt_direct_in.tsv")
  tidytable::fwrite(x = mz_direct, file = in_direct, sep = "\t")

  prepare_annotations_mzmine(
    input = in_direct,
    output = out_direct,
    str_stereo = s$stereo,
    str_met = s$met,
    str_tax_cla = s$cla,
    str_tax_npc = s$npc
  )
  df_direct <- tidytable::fread(out_direct, colClasses = "character")
  expect_identical(df_direct$candidate_library[[1L]], "MassBank")
  expect_equal(as.numeric(df_direct$candidate_structure_error_mz[[1L]]), 0.0012)
  expect_equal(as.numeric(df_direct$candidate_structure_error_rt[[1L]]), -0.04)
  expect_identical(
    as.integer(df_direct$candidate_count_similarity_peaks_matched[[1L]]),
    7L
  )
  expect_identical(
    df_direct$candidate_structure_molecular_formula[[1L]],
    "C2H6O"
  )
  expect_identical(
    df_direct$candidate_structure_inchikey_connectivity_layer[[1L]],
    "LFQSCWFLJHTTHZ"
  )

  out_ppm <- temp_test_path("mzmine_opt_ppm.tsv")
  mz_ppm <- tidytable::tidytable(
    id = "F11",
    compound_name = "TestCmpd2",
    inchi_key = "not-an-inchikey",
    smiles = NA_character_,
    mol_formula = "CH4O",
    adduct = "[M+H]+",
    score = "bad_score",
    library = "",
    mz_diff_ppm = "10",
    precursor_mz = "200.0",
    rt_diff = "invalid_rt",
    matched_signals = "not_int"
  )
  in_ppm <- temp_test_path("mzmine_opt_ppm_in.tsv")
  tidytable::fwrite(x = mz_ppm, file = in_ppm, sep = "\t")

  expect_no_warning(
    prepare_annotations_mzmine(
      input = in_ppm,
      output = out_ppm,
      str_stereo = s$stereo,
      str_met = s$met,
      str_tax_cla = s$cla,
      str_tax_npc = s$npc
    )
  )
  df_ppm <- tidytable::fread(
    out_ppm,
    colClasses = "character",
    na.strings = c("", "NA")
  )
  expect_identical(df_ppm$candidate_library[[1L]], "mzmine")
  expect_equal(as.numeric(df_ppm$candidate_structure_error_mz[[1L]]), 0.002)
  expect_true(is.na(df_ppm$candidate_structure_error_rt[[1L]]))
  expect_true(is.na(df_ppm$candidate_count_similarity_peaks_matched[[1L]]))
  expect_true(is.na(df_ppm$candidate_structure_inchikey_connectivity_layer[[
    1L
  ]]))
})

test_that("prepare_annotations_mzmine handles NA, empty string, and list(NA_character_) inputs", {
  s <- stage_structure_fixtures("prep_mzmine_na")
  withr::local_dir(new = as.character(s$root))

  for (bad_in in list(NA, NA_character_, "", list(NA_character_))) {
    out <- temp_test_path("mzmine_na.tsv")
    expect_no_error(
      res <- prepare_annotations_mzmine(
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

test_that("the ppm error serves the mzmine rows without absolute error", {
  out <- .prepare_mzmine_raw_table(tidytable::tidytable(
    id = c("1", "2"),
    smiles = "C",
    adduct = "[M+H]+",
    score = "0.9",
    mz_diff = c(NA, "0.002"),
    mz_diff_ppm = "5",
    precursor_mz = "200"
  ))
  expect_equal(out$candidate_structure_error_mz, c(0.001, 0.002))
})

test_that("only spectral library matches of mzmine are kept", {
  # `method` as written by the compound annotation export of mzmine
  raw <- tidytable::tidytable(
    id = c("1", "2", "3"),
    smiles = "C",
    score = c("0.98", "0.75", "0.9"),
    method = c(
      "simple_compound_db_annotation",
      "spectral_library_annotation",
      "lipid_annotations"
    )
  )
  out <- .prepare_mzmine_raw_table(raw)
  expect_identical(out$feature_id, "2")
  expect_identical(out$candidate_score_similarity, "0.75")
  expect_identical(nrow(.prepare_mzmine_raw_table(raw[1L, ])), 0L)
})
