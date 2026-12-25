library(testthat)

# ── sanitize_mgf ──────────────────────────────────────────────────────────────

test_that("sanitize_mgf returns invalid for missing file", {
  result <- sanitize_mgf(tempfile("nonexistent_"))
  expect_false(result$valid)
  expect_match(result$issues, "not found")
})

test_that("sanitize_mgf validates a minimal well-formed MGF", {
  mgf <- local_test_mgf(format_mgf_block(
    pepmass = "200.123",
    peaks = c("100.0 0.5", "150.0 1.0"),
    charge = NULL
  ))

  result <- sanitize_mgf(mgf)
  expect_true(result$valid)
  expect_equal(result$n_spectra, 1L)
  expect_length(result$issues, 0L)
})

test_that("sanitize_mgf detects empty MGF (no BEGIN IONS)", {
  mgf <- local_test_mgf(c("# comment only"))

  result <- sanitize_mgf(mgf)
  expect_false(result$valid)
  expect_true(any(grepl("No spectra", result$issues)))
})

test_that("sanitize_mgf detects mismatched BEGIN/END IONS", {
  mgf <- local_test_mgf(c(
    "BEGIN IONS",
    "PEPMASS=200.123",
    "100.0 0.5"
    # Missing END IONS
  ))

  result <- sanitize_mgf(mgf)
  expect_false(result$valid)
  expect_true(any(grepl(
    "Mismatched|mismatch|END IONS|No spectra",
    result$issues,
    ignore.case = TRUE
  )))
})

test_that("sanitize_mgf counts multiple MS2 spectra", {
  mgf <- local_test_mgf(c(
    format_mgf_block(pepmass = "100.0", peaks = "50.0 1.0", charge = NULL),
    format_mgf_block(pepmass = "200.0", peaks = "100.0 1.0", charge = NULL)
  ))

  result <- sanitize_mgf(mgf)
  expect_true(result$valid)
  expect_equal(result$n_spectra, 2L)
})

test_that("sanitize_mgf detects missing PEPMASS in first MS2 spectrum", {
  mgf <- local_test_mgf(format_mgf_block(
    title = "NoMass",
    peaks = "100.0 0.5",
    charge = NULL
  ))

  result <- sanitize_mgf(mgf)
  expect_true(any(grepl("PEPMASS", result$issues)))
})

# ── sanitize_csv ──────────────────────────────────────────────────────────────

test_that("sanitize_csv returns invalid for missing file", {
  result <- sanitize_csv(tempfile("nonexistent_"))
  expect_false(result$valid)
  expect_match(result$issues, "not found")
})

test_that("sanitize_csv validates a simple CSV file", {
  csv <- withr::local_tempfile(pattern = "tima-csv-", fileext = ".csv")
  write.csv(
    data.frame(feature_id = 1:3, mz = c(100, 200, 300)),
    csv,
    row.names = FALSE
  )

  result <- sanitize_csv(csv, required_cols = c("feature_id", "mz"))
  expect_true(result$valid)
  expect_equal(result$n_rows, 3L)
  expect_true("feature_id" %in% result$columns)
})

test_that("sanitize_csv detects missing required columns", {
  csv <- withr::local_tempfile(pattern = "tima-csv-nocol-", fileext = ".csv")
  write.csv(data.frame(x = 1:3), csv, row.names = FALSE)

  result <- sanitize_csv(csv, required_cols = c("feature_id", "mz"))
  expect_false(result$valid)
  expect_true(any(grepl("Missing required columns", result$issues)))
})

test_that("sanitize_csv detects empty CSV", {
  csv <- withr::local_tempfile(pattern = "tima-csv-empty-", fileext = ".csv")
  write.csv(data.frame(feature_id = character(0)), csv, row.names = FALSE)

  result <- sanitize_csv(csv)
  expect_false(result$valid)
  expect_true(any(grepl("empty", result$issues, ignore.case = TRUE)))
})

test_that("sanitize_csv remaps feature_id requirement to custom feature column", {
  csv <- withr::local_tempfile(
    pattern = "tima-csv-feature-col-",
    fileext = ".csv"
  )
  write.csv(
    data.frame(my_feature = c("f1", "f2"), mz = c("100", "200")),
    csv,
    row.names = FALSE
  )

  result <- sanitize_csv(
    file = csv,
    required_cols = c("feature_id", "mz"),
    feature_col = "my_feature"
  )

  expect_true(result$valid)
  expect_equal(result$n_rows, 2L)
  expect_true("my_feature" %in% result$columns)
})

test_that("sanitize_csv reports read errors from safe_fread", {
  csv <- withr::local_tempfile(
    pattern = "tima-csv-read-error-",
    fileext = ".csv"
  )
  writeLines("x\n1", csv)

  testthat::with_mocked_bindings(
    safe_fread = function(...) {
      stop("synthetic read failure")
    },
    {
      result <- sanitize_csv(csv, file_type = "mock csv")
      expect_false(result$valid)
      expect_true(any(grepl("Failed to read file", result$issues)))
    },
    .package = "tima"
  )
})

# ── sanitize_metadata ──────────────────────────────────────────────────────────

test_that("sanitize_metadata returns invalid for missing file", {
  result <- sanitize_metadata(tempfile("nonexistent_"))
  expect_false(result$valid)
  expect_match(result$issues, "not found")
})

test_that("sanitize_metadata validates a minimal metadata file", {
  meta <- withr::local_tempfile(pattern = "tima-meta-", fileext = ".tsv")
  write.table(
    data.frame(
      filename = c("sample1.mzML", "sample2.mzML"),
      organism = c("Homo sapiens", "Mus musculus")
    ),
    meta,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  result <- sanitize_metadata(meta)
  expect_true(result$valid)
  expect_equal(result$n_samples, 2L)
  expect_equal(result$n_with_organism, 2L)
})

test_that("sanitize_metadata flags missing filename column", {
  meta <- withr::local_tempfile(
    pattern = "tima-meta-nofilename-",
    fileext = ".tsv"
  )
  write.table(
    data.frame(organism = c("OrgA", "OrgB")),
    meta,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  result <- sanitize_metadata(meta)
  expect_false(result$valid)
  expect_true(any(grepl("Filename column not found", result$issues)))
})

test_that("sanitize_metadata flags organism column with only empty values", {
  meta <- withr::local_tempfile(
    pattern = "tima-meta-empty-org-",
    fileext = ".tsv"
  )
  write.table(
    data.frame(
      filename = c("s1.mzML", "s2.mzML"),
      organism = c("", NA)
    ),
    meta,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  result <- sanitize_metadata(meta)
  expect_false(result$valid)
  expect_equal(result$n_with_organism, 0L)
  expect_true(any(grepl("No organism information", result$issues)))
})

test_that("sanitize_metadata reports partial filename matches against features", {
  meta <- withr::local_tempfile(
    pattern = "tima-meta-partial-",
    fileext = ".tsv"
  )
  features <- withr::local_tempfile(
    pattern = "tima-features-partial-",
    fileext = ".tsv"
  )

  write.table(
    data.frame(
      filename = c("sample1.mzML", "sample2.mzML", "sample3.mzML"),
      organism = c("Org1", "Org2", "Org3")
    ),
    meta,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  write.table(
    data.frame(
      feature_id = c("f1", "f2"),
      sample1 = c("10", "20"),
      sample2_peak = c("30", "40")
    ),
    features,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  result <- sanitize_metadata(meta, features_file = features)
  expect_true(result$filenames_match)
  expect_equal(result$n_matched, 2L)
  expect_equal(result$n_unmatched, 1L)
  expect_identical(result$unmatched_files, "sample3")
})

test_that("sanitize_metadata fails when no metadata filenames match features", {
  meta <- withr::local_tempfile(
    pattern = "tima-meta-nomatch-",
    fileext = ".tsv"
  )
  features <- withr::local_tempfile(
    pattern = "tima-features-nomatch-",
    fileext = ".tsv"
  )

  write.table(
    data.frame(
      filename = c("zzzz111.mzML", "yyyy222.mzML"),
      organism = c("OrgA", "OrgB")
    ),
    meta,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  write.table(
    data.frame(feature_id = c("f1", "f2"), other_col = c("x", "y")),
    features,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  result <- sanitize_metadata(meta, features_file = features)
  expect_false(result$valid)
  expect_false(result$filenames_match)
  expect_true(any(grepl("No metadata filenames", result$issues)))
})

# ── sanitize_sirius ────────────────────────────────────────────────────────────

test_that("sanitize_sirius returns invalid for missing path", {
  result <- sanitize_sirius(tempfile("nonexistent_"))
  expect_false(result$valid)
  expect_match(result$issues, "not found")
})

test_that("sanitize_sirius returns invalid for non-directory non-ZIP file", {
  f <- withr::local_tempfile(pattern = "tima-sirius-", fileext = ".txt")
  writeLines("hello", f)

  result <- sanitize_sirius(f)
  expect_false(result$valid)
  expect_true(any(grepl(
    "not a directory|ZIP",
    result$issues,
    ignore.case = TRUE
  )))
})

test_that("sanitize_sirius detects missing required files in directory", {
  d <- withr::local_tempdir(pattern = "tima-sirius-dir-")

  result <- sanitize_sirius(d)
  expect_false(result$valid)
  expect_true(any(grepl(
    "formula|canopus|structure",
    result$issues,
    ignore.case = TRUE
  )))
})

test_that("sanitize_sirius validates a complete SIRIUS v5 directory", {
  d <- withr::local_tempdir(pattern = "tima-sirius-v5-")

  # Write minimal v5 files
  writeLines(
    "id\tformula\n1\tC6H12O6",
    file.path(d, "formula_identifications_all.tsv")
  )
  writeLines(
    "id\tclass\n1\tFlavonoids",
    file.path(d, "canopus_compound_summary.tsv")
  )
  writeLines(
    "id\tInChIKey\n1\tABCDE",
    file.path(d, "compound_identifications_all.tsv")
  )

  result <- sanitize_sirius(d)
  expect_true(result$valid)
  expect_true(result$has_formula)
  expect_true(result$has_canopus)
  expect_true(result$has_structure)
  expect_equal(result$sirius_version, "5")
  expect_false(result$is_zip)
})

test_that("sanitize_sirius detects SIRIUS v6 naming convention", {
  d <- withr::local_tempdir(pattern = "tima-sirius-v6-")

  writeLines(
    "id\tformula\n1\tC6H12O6",
    file.path(d, "formula_identifications_all.tsv")
  )
  writeLines(
    "id\tclass\n1\tFlavonoids",
    file.path(d, "canopus_formula_summary_all.tsv")
  )
  writeLines(
    "id\tInChIKey\n1\tABCDE",
    file.path(d, "structure_identifications_all.tsv")
  )

  result <- sanitize_sirius(d)
  expect_true(result$valid)
  expect_equal(result$sirius_version, "6")
})

test_that("sanitize_sirius expects the files the importer reads", {
  write_files <- function(d, files) {
    dir.create(d, recursive = TRUE)
    for (f in files) {
      writeLines("id\n1", file.path(d, f))
    }
  }
  root <- withr::local_tempdir()

  # A complete v5 workspace also holds files named as in v6
  v5 <- file.path(root, "v5", "workspace")
  write_files(
    v5,
    c(
      "formula_identifications_all.tsv",
      "canopus_compound_summary.tsv",
      "compound_identifications_all.tsv",
      "canopus_formula_summary_all.tsv"
    )
  )
  # Files are searched below the given directory, as by the importer
  for (d in c(v5, dirname(v5))) {
    result <- sanitize_sirius(d)
    expect_true(result$valid)
    expect_identical(result$sirius_version, "5")
  }

  v6 <- file.path(root, "v6")
  write_files(
    v6,
    c(
      "formula_identifications_top-15.tsv",
      "canopus_formula_summary_top-15.tsv",
      "structure_identifications_top-15.tsv"
    )
  )
  result <- sanitize_sirius(v6)
  expect_true(result$valid)
  expect_identical(result$sirius_version, "6")

  # Summaries that the importer does not read
  other <- file.path(root, "other")
  write_files(
    other,
    c(
      "formula_identifications.tsv",
      "canopus_summary.tsv",
      "compound_identifications.tsv"
    )
  )
  expect_false(sanitize_sirius(other)$valid)
})

test_that("sanitize_sirius reports ZIP extraction failures", {
  fake_zip <- withr::local_tempfile(
    pattern = "tima-bad-zip-",
    fileext = ".zip"
  )
  writeLines("not a real zip", fake_zip)

  result <- suppressWarnings(sanitize_sirius(fake_zip))
  expect_false(result$valid)
  expect_true(result$is_zip)
  expect_true(any(grepl(
    "Failed to extract ZIP|Missing formula|Missing CANOPUS|Missing structure",
    result$issues
  )))
})

test_that("sanitize_sirius counts structure annotations when present", {
  d <- withr::local_tempdir(pattern = "tima-sirius-v6-count-")

  writeLines(
    "id\tformula\n1\tC6H12O6",
    file.path(d, "formula_identifications_all.tsv")
  )
  writeLines(
    "id\tclass\n1\tFlavonoids",
    file.path(d, "canopus_formula_summary_all.tsv")
  )
  writeLines(
    c("id\tInChIKey", "1\tAAAAA", "2\tBBBBB"),
    file.path(d, "structure_identifications_all.tsv")
  )

  result <- sanitize_sirius(d)
  expect_true(result$valid)
  expect_equal(result$n_features, 2L)
})

test_that("sanitize_sirius invalidates result when structure count read fails", {
  d <- withr::local_tempdir(pattern = "tima-sirius-v6-readfail-")

  structure_file <- file.path(d, "structure_identifications_all.tsv")
  writeLines("id\tInChIKey\n1\tAAAAA", structure_file)
  writeLines(
    "id\tformula\n1\tC6H12O6",
    file.path(d, "formula_identifications_all.tsv")
  )
  writeLines(
    "id\tclass\n1\tFlavonoids",
    file.path(d, "canopus_formula_summary_all.tsv")
  )

  testthat::with_mocked_bindings(
    read_from_sirius_zip = function(...) {
      stop("forced structure read failure")
    },
    {
      result <- sanitize_sirius(d)
      expect_false(result$valid)
      expect_true(result$has_structure)
      expect_equal(result$n_features, 0L)
      expect_true(any(grepl(
        "Failed to read SIRIUS structure file",
        result$issues
      )))
    },
    .package = "tima"
  )

  # Additional edge cases across sanitize_mgf, sanitize_csv, sanitize_metadata, and sanitize_sirius
  tf_mgf_ms1only <- local_test_mgf(format_mgf_block(
    pepmass = "100.0",
    peaks = character(0),
    charge = NULL,
    mslevel = "1"
  ))
  expect_false(sanitize_mgf(tf_mgf_ms1only)$valid)

  tf_mgf_nopeaks <- local_test_mgf(format_mgf_block(
    pepmass = "100.0",
    peaks = character(0),
    charge = NULL,
    mslevel = "2"
  ))
  res_np <- sanitize_mgf(tf_mgf_nopeaks)
  expect_true(res_np$valid)

  testthat::with_mocked_bindings(
    readLines = function(...) stop("mgf read boom"),
    .package = "base",
    {
      res_err_mgf <- sanitize_mgf(tf_mgf_nopeaks)
      expect_false(res_err_mgf$valid)
    }
  )

  tf_csv_0col <- withr::local_tempfile(fileext = ".tsv")
  writeLines("", tf_csv_0col)
  testthat::with_mocked_bindings(
    safe_fread = function(...) tidytable::tidytable(),
    {
      res_0col <- sanitize_csv(tf_csv_0col)
      expect_false(res_0col$valid)
      expect_match(res_0col$issues[[1L]], "no columns")
    }
  )

  tf_meta <- withr::local_tempfile(fileext = ".tsv")
  writeLines(
    c(
      "filename\torganism",
      "s1.mzML\tHomo sapiens",
      "s2.mzML\t",
      "s3.mzML\tHomo sapiens",
      "s4.mzML\tHomo sapiens",
      "s5.mzML\tHomo sapiens",
      "s6.mzML\tHomo sapiens",
      "s7.mzML\tHomo sapiens"
    ),
    tf_meta
  )
  tf_feat <- withr::local_tempfile(fileext = ".tsv")
  writeLines("feature_id\ts1.mzML Peak area", tf_feat)
  res_meta_6miss <- sanitize_metadata(tf_meta, features_file = tf_feat)
  expect_true(res_meta_6miss$valid)
  expect_equal(res_meta_6miss$n_unmatched, 6L)

  testthat::with_mocked_bindings(
    safe_fread = function(file, ...) {
      if (identical(file, tf_meta)) {
        stop("meta read error")
      }
      tidytable::tidytable()
    },
    {
      res_meta_err <- sanitize_metadata(tf_meta)
      expect_false(res_meta_err$valid)
    }
  )

  testthat::with_mocked_bindings(
    safe_fread = function(file, ...) {
      if (identical(file, tf_feat)) {
        stop("feat read error")
      }
      tidytable::tidytable(filename = "s1.mzML", organism = "Homo sapiens")
    },
    {
      res_feat_err <- sanitize_metadata(tf_meta, features_file = tf_feat)
      expect_false(res_feat_err$valid)
    }
  )

  # ZIP SIRIUS v5 and unknown version edge cases
  td_zip <- withr::local_tempdir()
  f_v5 <- file.path(td_zip, "formula_identifications_all.tsv")
  s_v5 <- file.path(td_zip, "compound_identifications_all.tsv")
  writeLines("id\n1", f_v5)
  writeLines("id\n1", s_v5)
  zip_v5 <- file.path(td_zip, "sirius_v5.zip")
  utils::zip(zip_v5, files = c(f_v5, s_v5), flags = "-q")
  testthat::with_mocked_bindings(
    read_from_sirius_zip = function(...) stop("zip struct error"),
    {
      res_zv5 <- sanitize_sirius(zip_v5)
      expect_false(res_zv5$valid)
      expect_equal(res_zv5$sirius_version, "5")
    }
  )

  dummy_txt <- file.path(td_zip, "readme.txt")
  writeLines("hi", dummy_txt)
  zip_unk <- file.path(td_zip, "sirius_unk.zip")
  utils::zip(zip_unk, files = dummy_txt, flags = "-q")
  res_zunk <- sanitize_sirius(zip_unk)
  expect_false(res_zunk$valid)
  expect_equal(res_zunk$sirius_version, "unknown")

  # Metadata without organism column + metadata with all filenames matched
  tf_meta_noorg <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("filename", "s1.mzML"), tf_meta_noorg)
  res_all_match <- sanitize_metadata(tf_meta_noorg, features_file = tf_feat)
  expect_true(res_all_match$valid)
  expect_true(res_all_match$filenames_match)

  # ZIP SIRIUS v6 with valid structure_identifications_all.tsv
  td_z6 <- withr::local_tempdir()
  f_v6 <- file.path(td_z6, "formula_identifications_all.tsv")
  c_v6 <- file.path(td_z6, "canopus_formula_summary_all.tsv")
  s_v6 <- file.path(td_z6, "structure_identifications_all.tsv")
  writeLines("id\n1", f_v6)
  writeLines("id\n1", c_v6)
  writeLines("id\n1\n2", s_v6)
  zip_v6 <- file.path(td_z6, "sirius_v6.zip")
  utils::zip(zip_v6, files = c(f_v6, c_v6, s_v6), flags = "-q")
  res_zv6 <- sanitize_sirius(zip_v6)
  expect_true(res_zv6$valid)
  expect_equal(res_zv6$sirius_version, "6")
  expect_equal(res_zv6$n_features, 2L)
})

## Stage helpers ----

test_that(".sanitize_metadata_result assembles defaults and validity", {
  res <- .sanitize_metadata_result(issues = "boom")
  expect_false(res$valid)
  expect_identical(res$n_samples, 0L)
  expect_false(res$filenames_match)
  expect_identical(res$unmatched_files, character(0))
  expect_identical(res$issues, "boom")

  ok <- .sanitize_metadata_result(
    issues = character(0),
    n_samples = 3L,
    filenames_match = NA
  )
  expect_true(ok$valid)
  expect_identical(ok$n_samples, 3L)
  expect_identical(ok$filenames_match, NA)
})

test_that(".sanitize_metadata_read reads characters and reports failures", {
  meta <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("filename\torganism", "001.mzML\tGentiana"), meta)
  res <- .sanitize_metadata_read(meta)
  expect_identical(res$issues, character(0))
  expect_identical(nrow(res$data), 1L)
  expect_identical(res$data$filename, "001.mzML")

  local_mocked_bindings(safe_fread = function(...) stop("bad read"))
  res_err <- .sanitize_metadata_read(meta)
  expect_identical(nrow(res_err$data), 0L)
  expect_identical(res_err$issues, "Failed to read metadata: bad read")
})

test_that(".sanitize_metadata_first_col returns the first present column", {
  expect_identical(
    .sanitize_metadata_first_col(c("a", "b", "c"), c("c", "b")),
    "b"
  )
  expect_null(.sanitize_metadata_first_col(c("a", "b"), c("x", "y")))
  expect_null(.sanitize_metadata_first_col(c("a", "b"), character(0)))
})

test_that(".sanitize_metadata_organism counts and flags organisms", {
  meta <- tidytable::tidytable(
    filename = c("a", "b", "c"),
    species = c("Gentiana", NA, " ")
  )
  res <- .sanitize_metadata_organism(meta, "organism", n_samples = 3L)
  expect_identical(res$n_with_organism, 1L)
  expect_identical(res$issues, character(0))

  empty <- tidytable::tidytable(filename = "a", organism = NA_character_)
  res_empty <- .sanitize_metadata_organism(empty, "organism", n_samples = 1L)
  expect_identical(res_empty$n_with_organism, 0L)
  expect_identical(
    res_empty$issues,
    "No organism information in column 'organism' (all values empty or NA)"
  )

  none <- tidytable::tidytable(filename = "a")
  res_none <- .sanitize_metadata_organism(none, "organism", n_samples = 1L)
  expect_identical(res_none$n_with_organism, 0L)
  expect_identical(res_none$issues, character(0))
})

test_that(".sanitize_metadata_match_basenames uses stripped and substring matches", {
  cols <- c(
    "row ID",
    "datafile:s1.mzML Peak area",
    "quant_s2",
    "prefix_s3_suffix"
  )
  expect_identical(
    unname(.sanitize_metadata_match_basenames(c("s1", "s2", "s3", "s4"), cols)),
    c(TRUE, TRUE, TRUE, FALSE)
  )
  expect_identical(
    .sanitize_metadata_match_basenames(character(0), cols),
    logical(0)
  )
})

test_that(".sanitize_metadata_report_matches classifies outcomes", {
  none <- .sanitize_metadata_report_matches(c("a", "b"), 2L, 0L)
  expect_false(none$filenames_match)
  expect_identical(
    none$issues,
    paste(
      "No metadata filenames (without extension)",
      "found in features columns (checked 2 filenames)"
    )
  )

  some <- .sanitize_metadata_report_matches(letters[1:7], 8L, 1L)
  expect_true(some$filenames_match)
  expect_identical(some$issues, character(0))

  all <- .sanitize_metadata_report_matches(character(0), 2L, 2L)
  expect_true(all$filenames_match)

  empty <- .sanitize_metadata_report_matches(character(0), 0L, 0L)
  expect_identical(empty$filenames_match, NA)
  expect_identical(empty$issues, character(0))
})

test_that(".sanitize_metadata_features matches files and reports read errors", {
  meta <- tidytable::tidytable(filename = c("s1.mzML", "s2.mzML", NA))
  feat <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("row ID,s1.mzML Peak area", "1,10"), feat)
  res <- .sanitize_metadata_features(meta, feat, "filename")
  expect_true(res$filenames_match)
  expect_identical(res$n_matched, 1L)
  expect_identical(res$n_unmatched, 1L)
  expect_identical(res$unmatched_files, "s2")
  expect_identical(res$issues, character(0))

  local_mocked_bindings(safe_fread = function(...) stop("no header"))
  res_err <- .sanitize_metadata_features(meta, feat, "filename")
  expect_identical(res_err$filenames_match, NA)
  expect_identical(res_err$n_matched, 0L)
  expect_identical(res_err$issues, "Failed to read features file: no header")
})

test_that("sanitize_mgf ignores peak-like lines appearing before first BEGIN IONS", {
  mgf <- local_test_mgf(c(
    "100.0 0.5",
    "200.0 1.0",
    "BEGIN IONS",
    "PEPMASS=300.0",
    "150.0 0.8",
    "END IONS"
  ))
  res <- sanitize_mgf(mgf)
  expect_true(res$valid)
  expect_identical(res$n_spectra, 1L)
})
