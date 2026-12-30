# Test Suite: write_mztab merge and expansion ----

library(testthat)

test_that("write_mztab complements an existing mzTab without erasing unmanaged lines", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 1L)

  base <- file.path(tmpdir, "base.mztab")
  writeLines(
    c(
      "COM\tkept comment line",
      "MSH\tlegacy section we do not manage",
      "MSM\tlegacy row"
    ),
    base
  )

  out <- file.path(tmpdir, "merged.mztab")
  write_mztab(input = results, output = out, base_mztab = base)

  lines <- readLines(out, warn = FALSE)
  expect_true(any(grepl("^COM\\tkept comment line$", lines)))
  expect_true(any(grepl("^MSH\\tlegacy section we do not manage$", lines)))
  expect_true(any(grepl("^MSM\\tlegacy row$", lines)))
  expect_true(any(grepl("^SMH\\t", lines)))
  expect_true(any(grepl("^SFH\\t", lines)))
  expect_true(any(grepl("^SEH\\t", lines)))
})

test_that("write_mztab merge mode is idempotent and does not duplicate existing rows", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 1L)
  base <- file.path(tmpdir, "seed.mztab")
  merged1 <- file.path(tmpdir, "merged1.mztab")
  merged2 <- file.path(tmpdir, "merged2.mztab")

  write_mztab(input = results, output = base)
  write_mztab(input = results, output = merged1, base_mztab = base)
  write_mztab(input = results, output = merged2, base_mztab = merged1)

  lines1 <- readLines(merged1, warn = FALSE)
  lines2 <- readLines(merged2, warn = FALSE)

  expect_identical(lines1, lines2)
  expect_length(grep("^SMF\\t", lines2), 2L)
  expect_length(grep("^SME\\t", lines2), 2L)
  expect_length(grep("^SML\\t", lines2), 2L)
})

test_that("write_mztab merge unions all SMF/SME refs for repeated compounds", {
  # Regression test: merging several features that map to the SAME compound
  # must fold *every* new feature's reference into the base SML row — not just
  # the last one. A previous mapply()-over-duplicated-indices implementation
  # kept only the last write and silently dropped intermediate references.
  tmpdir <- withr::local_tempdir()
  make_one_compound_rows <- function(features) {
    ik <- "ABCDEFGHIJKLMN01"
    do.call(
      rbind,
      lapply(features, function(f) {
        data.frame(
          feature_id = as.character(f),
          feature_mz = as.character(200.0 + f),
          feature_rt = as.character(1.5),
          candidate_structure_name = "CompoundX",
          candidate_structure_inchikey_connectivity_layer = ik,
          candidate_structure_inchikey = ik,
          candidate_structure_smiles_no_stereo = "CC1C(=O)O1",
          candidate_structure_molecular_formula = "C3H4O2",
          candidate_structure_exact_mass = "72.0211",
          candidate_adduct = "[M+H]+",
          candidate_library = "spectral",
          score_weighted_chemo = "0.9",
          score_biological = "0.6",
          score_chemical = "0.5",
          rank_final = "1",
          stringsAsFactors = FALSE
        )
      })
    ) -> df
    path <- file.path(
      tmpdir,
      sprintf("ann_%s.tsv", paste(features, collapse = "_"))
    )
    write.table(df, path, sep = "\t", row.names = FALSE, quote = FALSE)
    path
  }

  base <- file.path(tmpdir, "base.mztab")
  merged <- file.path(tmpdir, "merged.mztab")

  write_mztab(input = make_one_compound_rows(1L), output = base)
  write_mztab(
    input = make_one_compound_rows(c(1L, 2L, 3L)),
    output = merged,
    base_mztab = base
  )

  sml_line <- grep("^SML\t", readLines(merged, warn = FALSE), value = TRUE)
  expect_length(sml_line, 1L)

  # All three features (1, 2, 3) must be referenced in the SML row — none dropped.
  fields <- strsplit(sml_line, "\t")[[1L]]
  headers <- strsplit(
    grep("^SMH", readLines(merged, warn = FALSE), value = TRUE)[[1L]],
    "\t",
    fixed = TRUE
  )[[1L]]
  smf_idx <- match("SMF_ID_REFS", headers)
  expect_equal(fields[[smf_idx]], "1|2|3")
})

test_that("write_mztab writes JSON mzTab output that round-trips through the parser", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 2L)
  out <- file.path(tmpdir, "out.json")

  write_mztab(input = results, output = out)

  expect_true(file.exists(out))

  raw_json <- jsonlite::fromJSON(out, simplifyVector = FALSE)
  expect_true("metadata" %in% names(raw_json))
  expect_true("smallMoleculeSummary" %in% names(raw_json))
  expect_true("smallMoleculeFeature" %in% names(raw_json))
  expect_true("smallMoleculeEvidence" %in% names(raw_json))

  tabs <- read_mztab_tables(out)
  expect_true(nrow(tabs$metadata) > 0L)
  expect_equal(nrow(tabs$smf), 2L)
  expect_equal(nrow(tabs$sme), 4L)
  expect_equal(nrow(tabs$sml), 2L)
})

test_that("write_mztab JSON merge mode is idempotent and avoids duplicate rows", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 1L)
  base <- file.path(tmpdir, "seed.json")
  merged1 <- file.path(tmpdir, "merged1.json")
  merged2 <- file.path(tmpdir, "merged2.json")

  write_mztab(input = results, output = base)
  write_mztab(input = results, output = merged1, base_mztab = base)
  write_mztab(input = results, output = merged2, base_mztab = merged1)

  tabs1 <- read_mztab_tables(merged1)
  tabs2 <- read_mztab_tables(merged2)

  smf_core <- c(
    "SMF_ID",
    "exp_mass_to_charge",
    "charge",
    "retention_time_in_seconds"
  )
  expect_equal(
    as.data.frame(tabs1$smf)[, smf_core, drop = FALSE],
    as.data.frame(tabs2$smf)[, smf_core, drop = FALSE]
  )

  sme_core <- c(
    "SME_ID",
    "database_identifier",
    "exp_mass_to_charge",
    "charge",
    "theoretical_mass_to_charge",
    "identification_method",
    "ms_level",
    "rank"
  )
  expect_equal(
    as.data.frame(tabs1$sme)[, sme_core, drop = FALSE],
    as.data.frame(tabs2$sme)[, sme_core, drop = FALSE]
  )

  expect_equal(
    as.character(tabs1$sml$database_identifier),
    as.character(tabs2$sml$database_identifier)
  )
  expect_equal(nrow(tabs2$smf), 2L)
  expect_equal(nrow(tabs2$sme), 2L)
  expect_equal(nrow(tabs2$sml), 2L)
})

test_that("write_mztab JSON round-trip with TIMA annotation fixture preserves SME semantics", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 2L)
  out1 <- file.path(tmpdir, "roundtrip_1.json")
  out2 <- file.path(tmpdir, "roundtrip_2.json")

  write_mztab(input = results, output = out1)
  tabs1 <- read_mztab_tables(out1)
  expect_no_error(validate_mztab_tables(tabs1, strict = TRUE))

  # Rewriting with the same TIMA annotations and a JSON base must be stable.
  write_mztab(input = results, output = out2, base_mztab = out1)
  tabs2 <- read_mztab_tables(out2)
  expect_no_error(validate_mztab_tables(tabs2, strict = TRUE))

  smf_core <- c(
    "SMF_ID",
    "exp_mass_to_charge",
    "charge",
    "retention_time_in_seconds"
  )
  expect_equal(
    as.data.frame(tabs1$smf)[, smf_core, drop = FALSE],
    as.data.frame(tabs2$smf)[, smf_core, drop = FALSE]
  )

  sme_core <- c(
    "SME_ID",
    "database_identifier",
    "exp_mass_to_charge",
    "charge",
    "theoretical_mass_to_charge",
    "identification_method",
    "ms_level",
    "rank"
  )
  expect_equal(
    as.data.frame(tabs1$sme)[, sme_core, drop = FALSE],
    as.data.frame(tabs2$sme)[, sme_core, drop = FALSE]
  )

  expect_equal(
    as.character(tabs1$sml$database_identifier),
    as.character(tabs2$sml$database_identifier)
  )

  expect_equal(nrow(tabs2$smf), 2L)
  expect_equal(nrow(tabs2$sme), 4L)
  expect_equal(nrow(tabs2$sml), 2L)
  expect_true(all(nzchar(as.character(tabs2$sme$identification_method))))
  expect_true(all(nzchar(as.character(tabs2$sme$ms_level))))
})

test_that("write_mztab merge mode preserves COM lines from after managed sections", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  base <- file.path(tmpdir, "base_com.mztab")
  out <- file.path(tmpdir, "merged_com.mztab")

  writeLines(
    c(
      "COM\tpre-section comment",
      "MTD\tmzTab-version\t2.0.0-M",
      "SMH\tSML_ID\tSMF_ID_REFS\tSME_ID_REFS\tdatabase_identifier",
      "SML\t1\tnull\tnull\tBASEKEY",
      "COM\tpost-SML comment from masster",
      "SFH\tSMF_ID\tSML_ID_REFS\texp_mass_to_charge\tcharge\tretention_time_in_seconds",
      "SMF\t1\t1\t100\t1\t60"
    ),
    base
  )

  write_mztab(input = results, output = out, base_mztab = base)
  lines <- readLines(out, warn = FALSE)

  expect_true(any(grepl("pre-section comment", lines, fixed = TRUE)))
  expect_true(any(grepl("post-SML comment from masster", lines, fixed = TRUE)))
})

test_that("write_mztab merge mode preserves optional columns from base tables", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  base <- file.path(tmpdir, "base_opt.mztab")
  out <- file.path(tmpdir, "merged_opt.mztab")

  writeLines(
    c(
      "MTD\tmzTab-version\t2.0.0-M",
      "SMH\tSML_ID\tSMF_ID_REFS\tSME_ID_REFS\tdatabase_identifier\topt_global_note",
      "SML\t1\tnull\tnull\tBASEKEY\tlegacy-note",
      "SFH\tSMF_ID\tSML_ID_REFS\texp_mass_to_charge\tcharge\tretention_time_in_seconds",
      "SMF\t1\t1\t100\t1\t60",
      "SEH\tSME_ID\tevidence_input_id\tdatabase_identifier\texp_mass_to_charge\tcharge\ttheoretical_mass_to_charge\tspectra_ref\tidentification_method\tms_level\trank",
      "SME\t1\t1\tBASEKEY\t100\t1\t100\tnull\tnull\t[MS, MS:1000580, MS2 spectrum, ]\t1"
    ),
    base
  )

  write_mztab(input = results, output = out, base_mztab = base)
  lines <- readLines(out, warn = FALSE)

  smh <- lines[grep("^SMH\\t", lines)[[1L]]]
  expect_true(grepl("opt_global_note", smh, fixed = TRUE))
  expect_true(any(grepl("legacy-note", lines, fixed = TRUE)))
})

test_that("write_mztab expands summarized pipe-separated candidates into separate SME rows", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "summarized.tsv")
  out <- file.path(tmpdir, "summarized.mztab")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "250.123",
    feature_rt = "2.0",
    candidate_structure_name = "CmpdA|CmpdB",
    candidate_structure_inchikey_connectivity_layer = "AAAAAAAAAAAAAA|BBBBBBBBBBBBBB",
    candidate_structure_molecular_formula = "C10H12O2|C11H14O2",
    candidate_structure_exact_mass = "164.0837|178.0994",
    candidate_adduct = "[M+H]+|[M+Na]+",
    candidate_library = "spectral|TIMA MS1",
    score_weighted_chemo = "0.92|0.41",
    score_biological = "0.8|0.2",
    score_chemical = "0.7|0.3",
    rank_final = "1|2",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  expect_length(grep("^SMF\\t", lines), 1L)
  expect_length(grep("^SME\\t", lines), 2L)
})

test_that("write_mztab expands summarized rows even when score_weighted_chemo is absent", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "summarized_no_score_weighted_chemo.tsv")
  out <- file.path(tmpdir, "summarized_no_score_weighted_chemo.mztab")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "333.3",
    feature_rt = "1.0",
    candidate_structure_name = "Cmpd1|Cmpd2",
    candidate_structure_inchikey_connectivity_layer = "AAAAAA|BBBBBB",
    rank_final = "1|2",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)
  expect_length(grep("^SME\\t", lines), 2L)
})

test_that("write_mztab merge mode preserves unmanaged non-COM lines after managed sections", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  base <- file.path(tmpdir, "base_unmanaged_tail.mztab")
  out <- file.path(tmpdir, "merged_unmanaged_tail.mztab")

  writeLines(
    c(
      "MTD\tmzTab-version\t2.0.0-M",
      "SMH\tSML_ID\tSMF_ID_REFS\tSME_ID_REFS\tdatabase_identifier",
      "SML\t1\t1\t1\tBASEKEY",
      "CUSTOM\tpost-managed extension row"
    ),
    base
  )

  write_mztab(input = results, output = out, base_mztab = base)
  lines <- readLines(out, warn = FALSE)

  expect_true(any(grepl("^CUSTOM\\tpost-managed extension row$", lines)))
})

test_that("write_mztab merge mode avoids false SMF dedup when only opt columns differ", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "feature_tag.tsv")
  base <- file.path(tmpdir, "base_smf_key.mztab")
  out <- file.path(tmpdir, "merged_smf_key.mztab")

  # New TIMA row has the same mz/rt/charge signature but a distinct opt field.
  df <- data.frame(
    feature_id = "F_NEW",
    feature_mz = "100.0",
    feature_rt = "1.0",
    feature_tag = "B",
    candidate_structure_name = "CmpdB",
    candidate_structure_inchikey_connectivity_layer = "BBBBBBBBBBBBBB",
    candidate_structure_molecular_formula = "C5H10O",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    score_weighted_chemo = "0.8",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  writeLines(
    c(
      "MTD\tmzTab-version\t2.0.0-M",
      "SMH\tSML_ID\tSMF_ID_REFS\tSME_ID_REFS\tdatabase_identifier",
      "SML\t1\t1\t1\tBASEKEY",
      "SFH\tSMF_ID\tSML_ID_REFS\texp_mass_to_charge\tcharge\tretention_time_in_seconds\topt_global_feature_tag",
      "SMF\t1\t1\t100.0\tnull\t60\tA",
      "SEH\tSME_ID\tevidence_input_id\tdatabase_identifier\tchemical_formula\tsmiles\tinchi\tchemical_name\turi\tderivatized_form\tadduct_ion\texp_mass_to_charge\tcharge\ttheoretical_mass_to_charge\tspectra_ref\tidentification_method\tms_level\trank",
      "SME\t1\t1\tBASEKEY\tC5H10O\tnull\tnull\tBaseCmpd\tnull\tnull\t[M+H]+\t100.0\tnull\t100.0\tnull\t[, , spectral library matching, ]\t[MS, MS:1000580, MS2 spectrum, ]\t1"
    ),
    base
  )

  write_mztab(input = in_path, output = out, base_mztab = base)
  lines <- readLines(out, warn = FALSE)

  expect_length(grep("^SMF\\t", lines), 2L)
})

test_that(".mztab_expand_summarized and .mztab_refresh_smf_sml_refs handle mixed multi-value columns", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    feature_mz = c(100.1, 200.2),
    candidate_structure_name = c("A|B", "C"),
    candidate_adduct = c("[M+H]+", "[M+Na]+"),
    rank_final = factor(c("1|2", "1")),
    score_weighted_chemo = c("0.9|0.8", "0.7")
  )
  exp_df <- .mztab_expand_summarized(df)
  expect_equal(nrow(exp_df), 3L)
  expect_identical(exp_df$candidate_structure_name, c("A", "B", "C"))
  expect_identical(
    exp_df$candidate_adduct,
    c("[M+H]+", NA_character_, "[M+Na]+")
  )

  smf <- tidytable::tidytable(
    SMF_ID = c("1", "2", "3"),
    feature_id = c("F1", "F2", "F3"),
    SME_ID_REFS = rep("null", 3L),
    SME_ID_REF_ambiguity_code = rep("null", 3L)
  )
  sme <- tidytable::tidytable(
    SME_ID = c("10", "11", "12"),
    feature_id = c("F1", "F1", "F3"),
    database_identifier = c("IK:A", "IK:B", "IK:C"),
    identification_method = c("m1", "m1", "m1")
  )
  smf_out <- .mztab_refresh_smf_sme_refs(smf, sme)
  expect_identical(smf_out$SME_ID_REFS, c("10|11", "null", "12"))
  expect_identical(smf_out$SME_ID_REF_ambiguity_code, c("1", "null", "null"))

  # Edge cases in write_mztab, write_mztab_metadata, and mztab_schema_utils
  td_edge <- withr::local_tempdir()
  empty_res_path <- file.path(td_edge, "empty_res.tsv")
  writeLines("feature_id\tfeature_mz\tfeature_rt", empty_res_path)
  out_empty_mztab <- file.path(td_edge, "empty_out.mztab")
  expect_no_error(
    write_mztab(
      input = empty_res_path,
      output = out_empty_mztab,
      polarity = "unrecognized_polarity",
      publication = character(0),
      software_version = ""
    )
  )
  expect_true(file.exists(out_empty_mztab))

  # Metadata builder with non-key/value existing_metadata, empty software_version,
  # NULL catalog default, and xrefs_index when no existing database[n] is present
  cat_no_database <- .mztab_schema_catalog("")
  cat_no_database$terms$params$default_database <- NULL
  meta_edge <- testthat::with_mocked_bindings(
    .mztab_schema_catalog = function(...) cat_no_database,
    .mztab_build_metadata_table(
      mztab_id = "id1",
      title = "t1",
      description = "d1",
      software_version = "",
      ms_run_location = "null",
      ms_run_format = "null",
      ms_run_id_format = "null",
      polarity = NULL,
      publication = NULL,
      instrument = NULL,
      sample_name = NULL,
      contact = NULL,
      xrefs_index = list(
        ABCDEFGHIJKLMN = data.frame(
          prefix = "chebi",
          id = "123",
          stringsAsFactors = FALSE
        )
      ),
      sme_table = tidytable::tidytable(SME_ID = "1"),
      existing_metadata = tidytable::tidytable(other = "x")
    )
  )
  expect_true(any(meta_edge$key == "database[2]-prefix"))

  # mztab_schema_utils helper branches
  expect_identical(.mztab_normalize_column_name(character(0)), character(0))
  expect_null(.mztab_render_templates(NULL, list()))
  expect_identical(
    .mztab_render_templates("v={{missing_key}}", list()),
    "v={{missing_key}}"
  )
  expect_identical(.mztab_render_templates(42L, list()), 42L)
  expect_identical(
    vapply(.mztab_default_cv_registry(), function(e) e$label, character(1)),
    c("MS", "UO", "STATO")
  )
  testthat::with_mocked_bindings(
    .get_mztab_terms_path = function() "",
    expect_true(is.list(.mztab_read_term_catalog("")))
  )
  tf_bad_yml <- withr::local_tempfile(fileext = ".yml")
  writeLines("scalar_string_only", tf_bad_yml)
  testthat::with_mocked_bindings(
    .get_mztab_terms_path = function() tf_bad_yml,
    expect_true(is.list(.mztab_read_term_catalog("")))
  )
  testthat::with_mocked_bindings(
    read_yaml = function(...) stop("yaml parse error"),
    .package = "yaml",
    expect_true(is.list(.mztab_read_term_catalog("")))
  )
  tf_no_tima_cv <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(
    list(
      cv_registry = list(
        list(label = "MS", full_name = "Mass Spec", version = "1", uri = "u")
      )
    ),
    tf_no_tima_cv
  )
  cat_no_tima <- testthat::with_mocked_bindings(
    .get_mztab_terms_path = function() tf_no_tima_cv,
    .mztab_read_term_catalog("")
  )
  expect_identical(
    vapply(cat_no_tima$cv_registry, function(e) e$label, character(1)),
    "MS"
  )

  tf_empty_cv <- withr::local_tempfile(fileext = ".yml")
  yaml::write_yaml(list(metadata = list(title = "T")), tf_empty_cv)
  cat_empty_cv <- testthat::with_mocked_bindings(
    .get_mztab_terms_path = function() tf_empty_cv,
    .mztab_read_term_catalog("1.0")
  )
  expect_true(length(cat_empty_cv$cv_registry) >= 1L)

  # write_mztab_merge edge cases
  expect_equal(
    nrow(.mztab_refresh_smf_sme_refs(
      tidytable::tidytable(),
      tidytable::tidytable(SME_ID = "1")
    )),
    0L
  )
  smf_no_match <- tidytable::tidytable(
    SMF_ID = "1",
    feature_id = "F_OTHER",
    SME_ID_REFS = "null",
    SME_ID_REF_ambiguity_code = "null"
  )
  sme_other <- tidytable::tidytable(
    SME_ID = c("10", "11", "10"),
    feature_id = c("F2", "F1", "F2"),
    database_identifier = c("DB1", "DB2", "DB1"),
    identification_method = c("M1", "M2", "M1")
  )
  expect_equal(
    .mztab_refresh_smf_sme_refs(smf_no_match, sme_other)$SME_ID_REFS,
    "null"
  )
  smf_unsorted_sme <- tidytable::tidytable(
    SMF_ID = c("1", "2"),
    feature_id = c("F1", "F2"),
    SME_ID_REFS = c("null", "null"),
    SME_ID_REF_ambiguity_code = c("null", "null")
  )
  sme_unsorted <- tidytable::tidytable(
    SME_ID = c("10", "20", "10", "21"),
    feature_id = c("F2", "F1", "F2", "F1"),
    database_identifier = c("DB1", "DB2", "DB1", "DB3"),
    identification_method = c("M1", "M2", "M1", "M2")
  )
  ref_unsorted <- .mztab_refresh_smf_sme_refs(smf_unsorted_sme, sme_unsorted)
  expect_identical(ref_unsorted$SME_ID_REFS, c("20|21", "10"))
  expect_identical(.mztab_remap_ref_ids(character(0), NULL), character(0))
  expect_identical(
    .mztab_remap_ref_ids(c("1|2", "null|null"), NULL),
    c("1|2", "null")
  )
  expect_identical(
    .mztab_method_to_reliability(character(0), character(0)),
    integer(0)
  )

  # write_mztab_comments.R and write_mztab_tables.R edge cases
  amb_min <- .mztab_build_ambiguity_comments(data.frame(feature_id = "F1"))
  expect_length(amb_min, 2L)

  tf_edges_many <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("source\ttarget", "F1\tF2", "F2\tF3"), tf_edges_many)
  com_edges <- .mztab_build_edges_comments(tf_edges_many, chunk_size = 0L)
  expect_true(length(com_edges) >= 3L)

  expect_equal(.mztab_metadata_to_json(tidytable::tidytable()), list())
  json_only_fid <- .mztab_table_to_json_rows(
    data.frame(feature_id = c("F1", "F2")),
    drop_feature_id = TRUE
  )
  expect_length(json_only_fid, 2L)

  tf_edges_empty <- withr::local_tempfile(fileext = ".tsv")
  writeLines("source\ttarget", tf_edges_empty)
  expect_equal(.mztab_edges_json_rows(tf_edges_empty), list())

  expect_identical(
    .mztab_library_to_identification_method(character(0)),
    character(0)
  )
  expect_identical(.mztab_charge_from_adduct(character(0)), character(0))
  chg_named <- .mztab_charge_from_adduct(c(x = "neutral_form"))
  expect_identical(chg_named, c(x = "null"))

  tf_xref <- withr::local_tempfile(fileext = ".tsv")
  writeLines("inchikey\tprefix\tid", tf_xref)
  expect_null(.mztab_build_xrefs_index(tf_xref))
  testthat::with_mocked_bindings(
    safe_fread = function(...) stop("xref read error"),
    expect_null(.mztab_build_xrefs_index(tf_xref))
  )
  writeLines(c("colA\tcolB", "1\t2"), tf_xref)
  expect_null(.mztab_build_xrefs_index(tf_xref))

  expect_equal(
    .mztab_resolve_xref_fields(character(0), list()),
    list(uri = character(0), database_identifier = character(0))
  )
  expect_equal(
    .mztab_resolve_xref_fields("LFQSCWFLJHTTHZ", NULL, fallback = NULL),
    list(uri = "null", database_identifier = "null")
  )
  expect_equal(
    .mztab_resolve_xref_fields(
      c("null", ""),
      list(LFQSCWFLJHTTHZ = data.frame(prefix = "chebi", id = "1")),
      fallback = "fb"
    ),
    list(uri = c("null", "null"), database_identifier = c("null", "null"))
  )
  expect_equal(
    .mztab_resolve_xref_fields(
      "LFQSCWFLJHTTHZ",
      list(
        LFQSCWFLJHTTHZ = data.frame(
          prefix = character(0),
          id = character(0)
        )
      )
    ),
    list(uri = "null", database_identifier = "LFQSCWFLJHTTHZ")
  )
  expect_identical(
    .mztab_pick_best_database_identifier(
      data.frame(prefix = "unknown_pfx", id = "1", stringsAsFactors = FALSE),
      fallback = ""
    ),
    "null"
  )

  # .mztab_expand_summarized with numeric, factor, single-row factor with pipe level, and mismatched lengths
  df_sum_f <- data.frame(
    feature_id = "F1",
    score_num = 1.5,
    candidate_f_plain = factor("a"),
    candidate_f_pipe = factor("a", levels = c("a", "b|c")),
    candidate_empty = "",
    stringsAsFactors = FALSE
  )
  exp_1 <- .mztab_expand_summarized(df_sum_f)
  expect_equal(nrow(exp_1), 1L)

  df_sum_mis <- data.frame(
    feature_id = "F1",
    candidate_a = "1|2|3",
    candidate_b = "x|y",
    stringsAsFactors = FALSE
  )
  exp_mis <- .mztab_expand_summarized(df_sum_mis)
  expect_equal(nrow(exp_mis), 3L)

  # .mztab_build_smf edge cases
  expect_equal(nrow(.mztab_build_smf(data.frame(feature_id = "null"))), 0L)
  smf_dup_opt <- .mztab_build_smf(data.frame(
    feature_id = "F1",
    `feature_extra!` = "v1",
    `feature_extra?` = "v2",
    check.names = FALSE,
    stringsAsFactors = FALSE
  ))
  expect_equal(smf_dup_opt$exp_mass_to_charge, "null")
  expect_equal(smf_dup_opt$retention_time_in_seconds, "null")
  expect_true("opt_global_feature_extra_2" %in% colnames(smf_dup_opt))

  # .mztab_build_sme edge cases
  sme_partial <- .mztab_build_sme(
    data.frame(
      feature_id = c("F1", "F2"),
      score_weighted_chemo = c(0.8, NA_real_),
      extra_col = c("", "val"),
      stringsAsFactors = FALSE
    ),
    smf_dup_opt
  )
  expect_equal(nrow(sme_partial), 1L)

  # .mztab_build_sml edge cases
  expect_equal(
    nrow(.mztab_build_sml(
      data.frame(feature_id = "F1"),
      smf_dup_opt,
      tidytable::tidytable(feature_id = "null", SME_ID = "1")
    )),
    0L
  )
  sml_dup_sme <- .mztab_build_sml(
    data.frame(
      feature_id = "F1",
      candidate_structure_exact_mass = "100.1",
      stringsAsFactors = FALSE
    ),
    smf_dup_opt,
    tidytable::tidytable(
      SME_ID = c("1", "1", "2", "3"),
      feature_id = c("F1", "F1", "F1", "null"),
      database_identifier = c("D1", "D2", "D3", "D4"),
      chemical_formula = c("C1", "C2", "C3", "C4"),
      smiles = c("S1", "S2", "S3", "S4"),
      inchi = c("", "I2", "I3", "I4"),
      chemical_name = c("N1", "N2", "N3", "N4"),
      uri = c("U1", "U2", "U3", "U4"),
      adduct_ion = c("[M+H]+", "[M+H]+", "[M+Na]+", "[M+H]+"),
      identification_method = rep("[, , GNPS, ]", 4L),
      rank = c("1", "1", "2", "1"),
      `id_confidence_measure[1]` = c("0.9", "0.8", "0.7", "0.5")
    )
  )
  expect_false("SME_ID_REFS" %in% names(sml_dup_sme))
  expect_equal(sml_dup_sme$database_identifier, "D1|D2|D3")

  # Remaining micro-helpers and schema/merge/comment edge cases
  expect_identical(.mztab_opt_colname("!!!"), "opt_global_extra")

  testthat::with_mocked_bindings(
    .get_mztab_schema_path = function() "",
    {
      req_fb <- get_mztab_required_columns()
      expect_true(length(req_fb$SML) > 0L)
    }
  )
  tf_bad_schema <- withr::local_tempfile(fileext = ".yml")
  writeLines("ok: 1", tf_bad_schema)
  testthat::with_mocked_bindings(
    .get_mztab_schema_path = function() tf_bad_schema,
    .mztab_read_yaml = function(...) stop("yaml schema error"),
    expect_null(.load_mztab_schema())
  )
  expect_identical(
    .extract_schema_required(
      list(components = list(schemas = list(S = list()))),
      "S"
    ),
    character(0)
  )

  expect_identical(.mztab_union_ref_ids("null", ""), "null")
  expect_identical(.mztab_remap_ref_ids("null", list()), "null")

  expect_identical(.mztab_build_export_comments(data.frame()), character(0))
  expect_identical(
    .mztab_build_ambiguity_comments(data.frame(feature_id = "null")),
    character(0)
  )
  expect_match(
    .mztab_build_edges_comments(tf_edges_empty),
    "edges_file present but empty"
  )
  tf_edges_quote <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("source\tlabel", "F1\ta\"b"), tf_edges_quote)
  expect_true(length(.mztab_build_edges_comments(tf_edges_quote)) >= 2L)

  expect_identical(
    .mztab_pick_best_uri(data.frame(prefix = "unknown_pfx", id = "1")),
    "null"
  )
  expect_identical(
    .mztab_pick_best_database_identifier(NULL, fallback = ""),
    "null"
  )
  expect_identical(
    .mztab_pick_best_database_identifier(NULL, fallback = "CHEMBL1"),
    "CHEMBL1"
  )
})

test_that(".mztab_refresh_smf_sme_refs handles multi-SME features with all-null identifiers", {
  smf <- tidytable::tidytable(SMF_ID = "1", feature_id = "F1")
  sme <- tidytable::tidytable(
    SME_ID = c("10", "11"),
    feature_id = c("F1", "F1"),
    database_identifier = c("null", NA_character_),
    identification_method = c("", "null")
  )
  out <- .mztab_refresh_smf_sme_refs(smf, sme)
  expect_identical(out$SME_ID_REFS, "10|11")
  expect_identical(out$SME_ID_REF_ambiguity_code, "1")
})

test_that("write_mztab enriches unannotated base_mztab in place preserving abundances", {
  tmpdir <- withr::local_tempdir()
  base <- file.path(tmpdir, "base_masster.mztab")
  in_path <- file.path(tmpdir, "tima_ann.tsv")
  out <- file.path(tmpdir, "merged_enriched.mztab")

  writeLines(
    c(
      "MTD\tmzTab-version\t2.1.0-M",
      "MTD\tmzTab-profile\tM+S+F",
      "MTD\tmzTab-ID\tbase_test",
      "MTD\ttitle\tBase",
      "MTD\tdescription\tBase desc",
      "MTD\tcv[1]-label\tMS",
      "MTD\tcv[1]-full_name\tPSI-MS controlled vocabulary",
      "MTD\tcv[1]-version\t4.1.199",
      "MTD\tcv[1]-uri\thttps://raw.githubusercontent.com/HUPO-PSI/psi-ms-CV/master/psi-ms.obo",
      "MTD\tsoftware[1]\t[, , MASSter, 0.16.11]",
      "MTD\tquantification_method\t[MS, MS:1001834, LC-MS label-free quantitation analysis, ]",
      "MTD\tsmall_molecule-quantification_unit\t[MS, MS:1001844, MS1 feature area, ]",
      "MTD\tsmall_molecule_feature-quantification_unit\t[MS, MS:1001844, MS1 feature area, ]",
      "MTD\tsample[1]\tS1",
      "MTD\tms_run[1]-location\tfile:///S1.mzML",
      "MTD\tassay[1]\tAssay_1",
      "MTD\tassay[1]-sample_ref\tsample[1]",
      "MTD\tassay[1]-ms_run_ref\tms_run[1]",
      "MTD\tstudy_variable_group[1]\t[, , Group, ]",
      "MTD\tstudy_variable_group[1]-study_variable_refs\tstudy_variable[1]",
      "MTD\tstudy_variable[1]\tControl",
      "MTD\tstudy_variable[1]-assay_refs\tassay[1]",
      "MTD\tstudy_variable[1]-description\tControl",
      "",
      "SMH\tSML_ID\tSMF_ID_REFS\tdatabase_identifier\tchemical_formula\tsmiles\tinchi\tchemical_name\turi\ttheoretical_neutral_mass\tadduct_ions\treliability\tbest_id_confidence_measure\tbest_id_confidence_value\tabundance_assay[1]\tabundance_study_variable[1]\tabundance_variation_study_variable[1]",
      "SML\t1\t1\tnull\tnull\tnull\tnull\tnull\tnull\tnull\tnull\tnull\tnull\tnull\t12345.6\t12345.6\t0",
      "",
      "SFH\tSMF_ID\tSME_ID_REFS\tSME_ID_REF_ambiguity_code\tadduct_ion\tisotopomer\texp_mass_to_charge\tcharge\tretention_time_in_seconds\tretention_time_in_seconds_start\tretention_time_in_seconds_end\tabundance_assay[1]",
      "SMF\t1\tnull\tnull\tnull\tnull\t180.0634\tnull\t600\tnull\tnull\t12345.6"
    ),
    base
  )

  ann <- data.frame(
    feature_id = "1",
    feature_mz = "180.0634",
    feature_rt = "10",
    candidate_structure_name = "Glucose",
    candidate_structure_inchikey_connectivity_layer = "WQZGKKKJIJFFOK",
    candidate_structure_molecular_formula = "C6H12O6",
    candidate_structure_smiles_no_stereo = "OCC1OC(O)C(O)C(O)C1O",
    candidate_structure_exact_mass = "180.063388",
    candidate_adduct = "[M-H]-",
    candidate_library = "TIMA MS1",
    score_weighted_chemo = "0.75",
    score_biological = "0.8",
    score_chemical = "0.5",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(ann, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out, base_mztab = base)
  lines <- readLines(out, warn = FALSE)

  expect_match(lines[[1L]], "^MTD\tmzTab-version\t2\\.1\\.0-M$")
  expect_true(any(grepl("^MTD\tmzTab-profile\tM\\+S\\+F\\+E$", lines)))
  expect_true(any(grepl("^MTD\tsoftware\\[2\\]\t\\[, , TIMA,", lines)))
  expect_length(grep("^SML\t", lines), 1L)
  expect_length(grep("^SMF\t", lines), 1L)
  expect_length(grep("^SME\t", lines), 1L)
  expect_true(grepl("12345\\.6", grep("^SML\t", lines, value = TRUE)))
  expect_true(grepl("IK:WQZGKKKJIJFFOK", grep("^SML\t", lines, value = TRUE)))
  expect_true(grepl("^SMF\t1\t1\t", grep("^SMF\t", lines, value = TRUE)))
})

test_that("mztab merge helpers handle legacy SML columns, placeholder abundances, missing ICM, col ordering, SMF enrichment, SME fallback, and pipe remap", {
  merge_tables <- get(".mztab_merge_tables", envir = asNamespace("tima"))
  order_cols <- get(".mztab_order_merged_cols", envir = asNamespace("tima"))
  merge_smf <- get(".mztab_merge_smf_rows", envir = asNamespace("tima"))
  refresh_refs <- get(
    ".mztab_refresh_smf_sme_refs",
    envir = asNamespace("tima")
  )
  remap_refs <- get(".mztab_remap_ref_ids", envir = asNamespace("tima"))

  base <- list(
    sml = data.frame(
      SML_ID = "1",
      SMF_ID_REFS = "1",
      database_identifier = "IK:AAA",
      chemical_formula = "CH4",
      smiles = "C",
      inchi = "null",
      chemical_name = "Methane",
      uri = "null",
      theoretical_neutral_mass = "16.0313",
      adduct_ions = "[M+H]1+",
      reliability = "3",
      best_id_confidence_measure = "[MS, MS:1001153, search engine score, ]",
      best_id_evidence_value = "0.5",
      `abundance_assay[2]` = "100",
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    smf = data.frame(
      SMF_ID = "1",
      SME_ID_REFS = "1",
      SME_ID_REF_ambiguity_code = "null",
      adduct_ion = "[M+H]1+",
      isotopomer = "null",
      exp_mass_to_charge = "17.0386",
      charge = "1",
      retention_time_in_seconds = "60",
      retention_time_in_seconds_start = "null",
      retention_time_in_seconds_end = "null",
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    sme = data.frame(
      SME_ID = "1",
      evidence_input_id = "1",
      database_identifier = "IK:AAA",
      chemical_formula = "CH4",
      smiles = "C",
      inchi = "null",
      chemical_name = "Methane",
      uri = "null",
      derivatized_form = "null",
      adduct_ion = "[M+H]1+",
      exp_mass_to_charge = "17.0386",
      charge = "1",
      theoretical_mass_to_charge = "17.0386",
      spectra_ref = "ms_run[1]:scan=1",
      identification_method = "[, , TIMA, ]",
      rank = "1",
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  )
  sml_new <- data.frame(
    SML_ID = "1",
    SMF_ID_REFS = "1",
    database_identifier = "IK:BBB",
    chemical_formula = "C2H6",
    smiles = "CC",
    inchi = "null",
    chemical_name = "Ethane",
    uri = "null",
    theoretical_neutral_mass = "30.047",
    adduct_ions = "[M+H]1+",
    reliability = "3",
    best_id_confidence_measure = "[MS, MS:1001153, search engine score, ]",
    best_id_confidence_value = "0.8",
    `abundance_assay[1]` = "null",
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  smf_new <- base$smf
  smf_new$exp_mass_to_charge <- "31.054"
  smf_new$retention_time_in_seconds <- "120"
  sme_new <- base$sme
  sme_new$database_identifier <- "IK:BBB"

  merged <- merge_tables(base, sml_new, smf_new, sme_new)
  expect_true("best_id_confidence_value" %in% colnames(merged$sml))
  expect_false("abundance_assay[1]" %in% colnames(merged$sml))
  expect_true("id_confidence_measure[1]" %in% colnames(merged$sme))

  ordered <- order_cols(c(
    "SML_ID",
    "abundance_assay[10]",
    "abundance_assay[2]",
    "abundance_study_variable[10]",
    "abundance_study_variable[2]",
    "opt_global_x"
  ))
  expect_identical(
    ordered,
    c(
      "SML_ID",
      "abundance_assay[2]",
      "abundance_assay[10]",
      "abundance_study_variable[2]",
      "abundance_study_variable[10]",
      "opt_global_x"
    )
  )

  smf_b <- data.frame(
    SMF_ID = "F1",
    exp_mass_to_charge = "100.0",
    retention_time_in_seconds = "10",
    adduct_ion = "[M+H]1+",
    opt_global_note = "null",
    stringsAsFactors = FALSE
  )
  smf_n <- data.frame(
    SMF_ID = "9",
    feature_id = "F1",
    exp_mass_to_charge = "100.01",
    retention_time_in_seconds = "12",
    adduct_ion = "[M+H]1+",
    opt_global_note = "filled",
    stringsAsFactors = FALSE
  )
  smf_m <- merge_smf(smf_b, smf_n)
  expect_identical(nrow(smf_m$smf), 1L)
  expect_identical(smf_m$smf$opt_global_note, "filled")

  ref_no_match <- refresh_refs(
    smf = data.frame(SMF_ID = "1", stringsAsFactors = FALSE),
    sme = data.frame(
      SME_ID = "10",
      evidence_input_id = "999",
      stringsAsFactors = FALSE
    )
  )
  expect_identical(ref_no_match$SME_ID_REFS, "null")

  ref_dup_sme <- refresh_refs(
    smf = data.frame(SMF_ID = "1", stringsAsFactors = FALSE),
    sme = data.frame(
      SME_ID = c("10", "10"),
      evidence_input_id = c("1", "1"),
      database_identifier = c("IK:A", "IK:A"),
      identification_method = c("M1", "M1"),
      stringsAsFactors = FALSE
    )
  )
  expect_identical(ref_dup_sme$SME_ID_REFS, "10")

  expect_identical(
    remap_refs(c("1|2", "2|99"), list("1" = "10", "2" = "20")),
    c("10|20", "20|99")
  )
})

.merge_base <- function(sml, smf, sme = NULL, metadata = NULL) {
  as_table <- function(x) {
    tidytable::as_tidytable(x %||% data.frame())
  }
  list(
    metadata = as_table(metadata),
    sml = as_table(sml),
    smf = as_table(smf),
    sme = as_table(sme)
  )
}

.merge_results <- function(...) {
  results <- data.frame(
    feature_id = "1",
    feature_mz = "449.1078",
    feature_rt = "5",
    candidate_structure_name = "isomer",
    candidate_structure_inchikey_connectivity_layer = "AAAAAAAAAAAAAA",
    candidate_library = "MassBank",
    score_weighted_chemo = "0.8",
    rank_final = "1"
  )
  values <- list(...)
  results <- results[rep(1L, max(1L, lengths(values))), ]
  results[names(values)] <- values
  results
}

test_that("annotations join the feature they were computed for", {
  base <- .merge_base(
    sml = data.frame(
      SML_ID = c("1", "2"),
      SMF_ID_REFS = c("2", "1"),
      `abundance_assay[1]` = c("100", "900"),
      check.names = FALSE
    ),
    smf = data.frame(
      SMF_ID = c("1", "2"),
      exp_mass_to_charge = "449.1078",
      retention_time_in_seconds = c("600", "300"),
      `abundance_assay[1]` = c("900", "100"),
      check.names = FALSE
    )
  )
  features <- .mztab_to_features(base, "feature_id", "rt", "mz", "adduct")
  results <- .merge_results(
    feature_id = features$feature_id,
    feature_rt = as.character(features$rt),
    candidate_structure_name = paste("isomer at", features$rt),
    candidate_structure_inchikey_connectivity_layer = c(
      "AAAAAAAAAAAAAA",
      "BBBBBBBBBBBBBB"
    )
  )
  merged <- .write_mztab_build_tables(results, NULL, base)
  expect_identical(nrow(merged$smf), 2L)
  expect_identical(
    merged$sml$chemical_name[match("900", merged$sml[["abundance_assay[1]"]])],
    "isomer at 10"
  )
  linked <- merged$smf$SME_ID_REFS[merged$smf$retention_time_in_seconds == 600]
  expect_identical(
    merged$sme$chemical_name[merged$sme$SME_ID == linked],
    "isomer at 10"
  )

  # The same identifier at another retention time is another feature
  other <- .write_mztab_build_tables(
    .merge_results(feature_rt = "20"),
    NULL,
    base
  )
  expect_identical(nrow(other$smf), 3L)
})

test_that("merging keeps the evidence, measures and annotations of the base", {
  hr_ms <- "[MS, MS:1002955, hr-ms compound identification confidence level, ]"
  base <- .merge_base(
    sml = data.frame(
      SML_ID = "1",
      SMF_ID_REFS = "1",
      database_identifier = "null",
      chemical_name = "authentic standard",
      reliability = "1"
    ),
    smf = data.frame(
      SMF_ID = "1",
      SME_ID_REFS = "1",
      exp_mass_to_charge = "449.1078",
      retention_time_in_seconds = "300"
    ),
    sme = data.frame(
      SME_ID = "1",
      evidence_input_id = "scan 10",
      chemical_name = "authentic standard",
      identification_method = "[, , in-house standard, ]",
      `id_confidence_measure[1]` = "99",
      check.names = FALSE
    ),
    metadata = data.frame(
      key = c(
        "id_confidence_measure[1]",
        "small_molecule-identification_reliability"
      ),
      value = c("[, , percent match, ]", hr_ms)
    )
  )
  merged <- .write_mztab_build_tables(.merge_results(), NULL, base)
  expect_identical(merged$smf$SME_ID_REFS, "1|2")
  expect_identical(merged$smf$SME_ID_REF_ambiguity_code, "3")
  expect_identical(merged$sme[["id_confidence_measure[1]"]], c("99", "null"))
  expect_identical(merged$sme[["id_confidence_measure[5]"]], c("null", "0.8"))
  expect_identical(
    merged$sml$chemical_name,
    c("authentic standard", "isomer")
  )
  expect_identical(merged$sml$reliability, c("1", "null"))

  metadata <- .mztab_build_metadata_table(
    mztab_id = "id",
    title = "t",
    description = "d",
    software_version = "1",
    ms_run_location = "null",
    sme_table = merged$sme,
    existing_metadata = base$metadata
  )
  expect_identical(
    metadata$value[match(
      paste0("id_confidence_measure[", c(1, 5), "]"),
      metadata$key
    )],
    c("[, , percent match, ]", "[, , TIMA combined annotation score, ]")
  )
})

test_that("merging a new run replaces the scores of the previous one", {
  first <- .write_mztab_build_tables(
    .merge_results(
      score_weighted_chemo = c("0.3", "0.2"),
      rank_final = c("1", "2")
    ),
    NULL,
    NULL
  )
  merged <- .write_mztab_build_tables(
    .merge_results(
      score_weighted_chemo = c("0.1", "0.05"),
      rank_final = c("2", "3")
    ),
    NULL,
    .merge_base(first$sml, first$smf, first$sme)
  )
  expect_identical(
    merged$sme[["id_confidence_measure[1]"]],
    c("0.1", "0.05")
  )
  expect_identical(merged$sme$rank, c("2", "3"))
  expect_identical(merged$sml$best_id_confidence_value, "0.1")

  # A score of another feature does not replace a better one
  partial <- .write_mztab_build_tables(
    .merge_results(
      feature_id = "2",
      feature_mz = "471.0897",
      score_weighted_chemo = "0.05"
    ),
    NULL,
    .merge_base(first$sml, first$smf, first$sme)
  )
  expect_identical(partial$sml$SMF_ID_REFS, "1|2")
  expect_identical(partial$sml$best_id_confidence_value, "0.3")
})

test_that("merging keeps the identifiers of features without new annotation", {
  first <- .write_mztab_build_tables(
    .merge_results(
      feature_id = c("2", "3", "7"),
      feature_mz = c("195.0652", "301.1434", "449.1078"),
      feature_pred_tax_npc_01pat_val = c("Alkaloids", "Alkaloids", "Alkaloids")
    ),
    NULL,
    NULL
  )
  # The files do not have this internal column
  first$smf$feature_id <- NULL
  first$sme$feature_id <- NULL
  first$smf$opt_other_tool <- "value"
  base <- .merge_base(first$sml, first$smf, first$sme)
  merge <- function(id, mz) {
    .write_mztab_build_tables(
      .merge_results(
        feature_id = id,
        feature_mz = mz,
        feature_pred_tax_npc_01pat_val = "Terpenoids"
      ),
      NULL,
      base
    )
  }
  smf <- merge("11", "611.1607")$smf
  expect_identical(smf$opt_global_feature_id, c("2", "3", "7", "11"))

  # The predicted class is that of the new run, for the features it has
  smf <- merge("3", "301.1434")$smf
  expect_identical(smf$opt_global_feature_id, c("2", "3", "7"))
  expect_identical(
    smf$opt_global_feature_pred_tax_npc_01pat_val,
    c("Alkaloids", "Terpenoids", "Alkaloids")
  )
  expect_identical(smf$opt_other_tool, rep("value", 3L))

  # The same identifier for another feature: evidence of each stays apart
  rec <- new.env()
  local_mocked_bindings(log_warn = function(msg, ...) {
    rec$warned <- msg
  })
  both <- merge("2", "611.1607")
  expect_match(rec$warned, "identified by SMF_ID")
  expect_identical(both$smf$opt_global_feature_id, c("1", "2", "3", "4"))
  expect_identical(both$smf$SME_ID_REFS, c("1", "2", "3", "4"))
})

test_that("a compound on several rows is updated on the row of its features", {
  sml <- data.frame(
    SML_ID = c("1", "2", "3"),
    SMF_ID_REFS = c("1", "2", "3"),
    database_identifier = "IK:A",
    chemical_name = "caffeine",
    chemical_formula = "C8H10N4O2",
    smiles = "null",
    inchi = "null",
    adduct_ions = "[M+H]1+",
    reliability = "2",
    best_id_confidence_measure = "score",
    best_id_confidence_value = c("0.9", "0.8", "0.7")
  )
  new <- sml
  new$best_id_confidence_value <- c("0.3", "0.6", "0.5")
  ids <- list(`1` = "1", `2` = "2", `3` = "3")
  merged <- .mztab_merge_sml_rows(sml, new[3:1, ], ids)$sml
  expect_identical(merged$SMF_ID_REFS, c("1", "2", "3"))
  expect_identical(merged$best_id_confidence_value, c("0.3", "0.6", "0.5"))
})

test_that("tables added to a base have the columns it declares", {
  base <- .merge_base(
    sml = data.frame(),
    smf = data.frame(),
    sme = data.frame()
  )
  base$metadata <- data.frame(
    key = c(
      "assay[1]",
      "assay[2]",
      "assay[2]-ms_run_ref",
      "study_variable[1]",
      "id_confidence_measure[1]"
    ),
    value = c("a", "b", "ms_run[1]", "all", "[, , percent match, ]")
  )
  merged <- .write_mztab_build_tables(.merge_results(), NULL, base)
  expect_identical(
    grep("^abundance", names(merged$sml), value = TRUE),
    c(
      "abundance_assay[1]",
      "abundance_assay[2]",
      "abundance_study_variable[1]",
      "abundance_variation_study_variable[1]"
    )
  )
  expect_identical(unique(merged$sml[["abundance_assay[2]"]]), "null")
  expect_identical(
    grep("^abundance", names(merged$smf), value = TRUE),
    c("abundance_assay[1]", "abundance_assay[2]")
  )
  expect_identical(merged$sme[["id_confidence_measure[1]"]], "null")
})

test_that("merging SML rows never ranks scores from different measures", {
  base <- data.frame(
    SMF_ID_REFS = "1",
    best_id_confidence_measure = "cosine",
    best_id_confidence_value = "0.6",
    reliability = "2"
  )
  other <- base
  other$best_id_confidence_measure <- "entropy"
  other$best_id_confidence_value <- "0.9"
  other$reliability <- "1"
  expect_identical(.mztab_update_sml_confidence(base, other, 1L), base)
})
