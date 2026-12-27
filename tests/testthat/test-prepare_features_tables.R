# Test Suite: prepare_features_tables ----

library(testthat)

## Input Validation ----

test_that("prepare_features_tables validates features parameter", {
  # Non-character features
  expect_error(
    prepare_features_tables(features = 123),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )

  # Multiple values
  expect_error(
    prepare_features_tables(features = c("file1.csv", "file2.csv")),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )

  # Missing file
  expect_error(
    prepare_features_tables(features = "nonexistent_file.csv"),
    "not found|does not exist"
  )
})

test_that("prepare_features_tables validates output parameter", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_output"))
  paths <- get_default_paths()

  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  test_features <- file.path("data", "source", "test_features.csv")
  tidytable::tidytable(
    "row ID" = 1,
    "row m/z" = 123.456,
    "row retention time" = 1.5,
    "sample.mzML Peak area" = 1000
  ) |>
    tidytable::fwrite(file = test_features)

  expect_error(
    prepare_features_tables(features = test_features, output = 123),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )

  expect_error(
    prepare_features_tables(
      features = test_features,
      output = c("out1.tsv", "out2.tsv")
    ),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )
})

test_that("prepare_features_tables validates candidates parameter", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_cand"))
  paths <- get_default_paths()

  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  test_features <- file.path("data", "source", "test_features.csv")
  tidytable::tidytable(
    "row ID" = 1,
    "row m/z" = 123.456,
    "sample.mzML Peak area" = 1000
  ) |>
    tidytable::fwrite(file = test_features)

  expect_error(
    prepare_features_tables(features = test_features, candidates = 0),
    "between 1 and 100",
    class = "tima_validation_error"
  )

  expect_error(
    prepare_features_tables(features = test_features, candidates = 101),
    "between 1 and 100",
    class = "tima_validation_error"
  )

  expect_error(
    prepare_features_tables(features = test_features, candidates = -1),
    "between 1 and 100",
    class = "tima_validation_error"
  )
})

## Format Detection and Standardization ----

test_that("prepare_features_tables handles mzmine format (Peak area)", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_mzmine"))
  paths <- get_default_paths()

  mzmine_features <- tidytable::tidytable(
    "row ID" = 1:3,
    "row m/z" = c(123.456, 234.567, 345.678),
    "row retention time" = c(1.5, 2.0, 2.5),
    "sample1.mzML Peak area" = c(1000, 2000, 3000),
    "sample2.mzML Peak area" = c(1500, 2500, 3500)
  )

  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  test_file <- file.path("data", "source", "mzmine_features.csv")
  tidytable::fwrite(x = mzmine_features, file = test_file)

  output_file <- file.path("data", "interim", "features", "prepared.tsv.gz")

  result <- prepare_features_tables(
    features = test_file,
    output = output_file,
    candidates = 5
  )

  expect_equal(result, output_file)
  expect_true(file.exists(output_file))

  prepared <- safe_fread(output_file)
  expect_true("feature_id" %in% colnames(prepared))
  expect_true("mz" %in% colnames(prepared))
})

test_that("prepare_features_tables handles missing RT column", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_no_rt"))
  paths <- get_default_paths()

  no_rt_features <- tidytable::tidytable(
    "row ID" = 1:2,
    "row m/z" = c(123.456, 234.567),
    "sample.mzML Peak area" = c(1000, 2000)
  )

  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  test_file <- file.path("data", "source", "no_rt.csv")
  tidytable::fwrite(x = no_rt_features, file = test_file)

  output_file <- file.path("data", "interim", "features", "prepared.tsv.gz")

  expect_no_error(
    prepare_features_tables(
      features = test_file,
      output = output_file
    )
  )
})

test_that("prepare_features_tables resolves mzTab-style core column names", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_mztab"))
  paths <- get_default_paths()

  mztab_features <- tidytable::tidytable(
    feature_id = c("101", "102"),
    mz = c(123.456, 234.567),
    rt = c(1.5, 2.0),
    adduct = c("[M+H]+", "[M+Na]+"),
    sampleA = c(1000, 2000),
    sampleB = c(1500, 1000)
  )

  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  test_file <- file.path("data", "source", "mztab_features.tsv")
  tidytable::fwrite(x = mztab_features, file = test_file)

  output_file <- file.path("data", "interim", "features", "prepared.tsv.gz")

  expect_no_error(
    prepare_features_tables(
      features = test_file,
      output = output_file,
      candidates = 1
    )
  )

  prepared <- safe_fread(output_file)
  expect_true(all(
    c("feature_id", "mz", "rt", "adduct", "sample") %in% colnames(prepared)
  ))
  expect_equal(nrow(prepared), 2)
})

## Sample Selection ----

test_that("prepare_features_tables retains top intensity samples", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_samples"))
  paths <- get_default_paths()

  n_samples <- 10
  sample_cols <- as.list(seq_len(n_samples) * 100)
  names(sample_cols) <- paste0("sample", seq_len(n_samples), ".mzML Peak area")
  features_data <- tidytable::tidytable(
    "row ID" = 1,
    "row m/z" = 123.456,
    "row retention time" = 1.5
  ) |>
    tidytable::mutate(!!!sample_cols)

  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  test_file <- file.path("data", "source", "many_samples.csv")
  tidytable::fwrite(x = features_data, file = test_file)

  output_file <- file.path("data", "interim", "features", "prepared.tsv.gz")

  prepare_features_tables(
    features = test_file,
    output = output_file,
    candidates = 3
  )

  prepared <- safe_fread(output_file)
  sample_cols <- grep("^sample", colnames(prepared), value = TRUE)
  expect_lte(length(sample_cols), n_samples)
})

test_that("prepare_features_tables skips rows without usable intensities", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_invalid_vals"))
  paths <- get_default_paths()

  features_data <- tidytable::tidytable(
    "row ID" = 1:3,
    "row m/z" = c(123.456, 234.567, 345.678),
    "row retention time" = c(1.5, 2.0, 2.5),
    "sample1.mzML Peak area" = c(0, NA, 1),
    "sample2.mzML Peak area" = c(NA, 0, 0)
  )

  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  test_file <- file.path("data", "source", "invalid_values.csv")
  tidytable::fwrite(x = features_data, file = test_file)

  output_file <- file.path("data", "interim", "features", "prepared.tsv.gz")
  expect_no_error(
    prepare_features_tables(
      features = test_file,
      output = output_file,
      candidates = 3
    )
  )

  prepared <- safe_fread(output_file)
  expect_equal(prepared$feature_id, 3L)
})

## Edge Cases ----

test_that("prepare_features_tables handles both Peak area and Peak height", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_area_height"))
  paths <- get_default_paths()

  both_features <- tidytable::tidytable(
    "row ID" = 1:2,
    "row m/z" = c(123.456, 234.567),
    "row retention time" = c(1.5, 2.0),
    "sample1.mzML Peak area" = c(1000, 2000),
    "sample1.mzML Peak height" = c(500, 900),
    "sample2.mzML Peak area" = c(1500, 2500),
    "sample2.mzML Peak height" = c(700, 1100)
  )

  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  test_file <- file.path("data", "source", "area_height.csv")
  tidytable::fwrite(x = both_features, file = test_file)

  output_file <- file.path("data", "interim", "features", "prepared.tsv.gz")

  result <- prepare_features_tables(
    features = test_file,
    output = output_file,
    candidates = 5
  )

  expect_true(file.exists(result))
  prepared <- safe_fread(output_file)
  expect_true("feature_id" %in% colnames(prepared))
  # Should not have duplicate sample columns
  expect_equal(length(unique(colnames(prepared))), length(colnames(prepared)))
})

test_that("prepare_features_tables handles empty file", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_empty"))
  paths <- get_default_paths()

  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  test_file <- file.path("data", "source", "empty.csv")
  tidytable::fwrite(
    tidytable::tidytable(
      "row ID" = integer(0),
      "row m/z" = numeric(0)
    ),
    test_file
  )

  expect_error(
    prepare_features_tables(features = test_file),
    "empty",
    class = "tima_validation_error"
  )
})

test_that(".filter_top_intensity_samples preserves tie-breaking and handles >16 candidates", {
  tbl <- data.frame(
    feature_id = c("feat_b", "feat_a"),
    rt = c(1.2, 0.8),
    mz = c(200.1, 150.1),
    s_z = c(100, 50),
    s_a = c(100, 200),
    s_m = c(0, 200),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  res_small <- .filter_top_intensity_samples(
    tbl = tbl,
    candidates = 2L,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )

  expect_equal(res_small$feature_id, c("feat_a", "feat_a", "feat_b", "feat_b"))
  # Ties broken by first column order (s_a before s_m for feat_a; s_z before s_a for feat_b)
  expect_equal(res_small$sample, c("s_a", "s_m", "s_z", "s_a"))
  expect_equal(res_small$intensity, c(200, 200, 100, 100))
  # intensity_all sorted alphabetically by sample name: s_a, s_m, s_z
  expect_equal(res_small$intensity_all[[1]], c(200, 200, 50))
  expect_equal(res_small$intensity_all[[3]], c(100, 0, 100))

  # Test > 16 candidates branch (radix sort path)
  n_samp <- 20L
  samp_cols <- sprintf("samp_%02d", seq_len(n_samp))
  wide_df <- data.frame(
    feature_id = c("10", "2"),
    rt = c(1.0, 2.0),
    mz = c(100.0, 200.0),
    stringsAsFactors = FALSE
  )
  for (i in seq_len(n_samp)) {
    wide_df[[samp_cols[i]]] <- c(i * 10, (n_samp - i + 1L) * 5)
  }

  res_large <- .filter_top_intensity_samples(
    tbl = wide_df,
    candidates = 18L,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )
  expect_equal(nrow(res_large), 36L)
  # Numeric feature ordering puts "2" before "10"
  expect_equal(unique(res_large$feature_id), c("2", "10"))
  expect_equal(res_large$sample[1], "samp_01")
  expect_equal(res_large$sample[19], "samp_20")
})

test_that("internal validation helpers enforce exact parameter contracts and boundaries", {
  # .validate_column_name_param rejects non-char, length != 1, NA, and empty string
  for (bad_val in list(123, c("a", "b"), NA_character_, "")) {
    expect_error(
      .validate_column_name_param(bad_val, "name_mz"),
      regexp = "`name_mz` must be a single non-empty character string",
      class = "tima_validation_error"
    )
  }
  expect_no_error(.validate_column_name_param("row m/z", "name_mz"))

  # .validate_prepare_features_inputs candidates validation
  tmp_f <- withr::local_tempfile(fileext = ".csv")
  writeLines("id,mz\n1,100.0", tmp_f)

  for (bad_cand in list("five", c(1, 2), NA_real_)) {
    expect_error(
      .validate_prepare_features_inputs(
        features = tmp_f,
        output = "out.tsv",
        candidates = bad_cand,
        name_adduct = "adduct",
        name_features = "id",
        name_rt = "rt",
        name_mz = "mz"
      ),
      regexp = "candidates must be a single numeric value or NULL",
      class = "tima_validation_error"
    )
  }

  # Boundary 1 and 100 succeed; NULL succeeds
  for (ok_cand in list(NULL, 1L, 100L)) {
    expect_no_error(
      .validate_prepare_features_inputs(
        features = tmp_f,
        output = "out.tsv",
        candidates = ok_cand,
        name_adduct = "adduct",
        name_features = "id",
        name_rt = "rt",
        name_mz = "mz"
      )
    )
  }
})

test_that(".select_intensity_columns, .standardize_column_names, and .resolve_feature_column_names handle edge cases", {
  # 1. Numeric-like column detection boundary (4/5 = 0.8 >= 0.8 kept, 3/5 = 0.6 < 0.8 dropped, all-NA dropped)
  tbl_numlike <- tidytable::tidytable(
    id = as.character(1:5),
    mz = rep("100.0", 5),
    col_80 = c("10", "20", "30", "40", "bad"),
    col_60 = c("10", "20", "30", "bad1", "bad2"),
    col_na = c(NA_character_, "", NA_character_, "", NA_character_)
  )
  sel_num <- .select_intensity_columns(tbl_numlike, "id", "rt", "mz", "adduct")
  expect_identical(colnames(sel_num), c("id", "mz", "col_80"))

  # 2. No standard and no numeric-like columns -> keeps only core_present
  tbl_nonum <- tidytable::tidytable(
    id = c("1", "2"),
    mz = c("100", "200"),
    notes = c("alpha", "beta")
  )
  sel_nonum <- .select_intensity_columns(tbl_nonum, "id", "rt", "mz", "adduct")
  expect_identical(colnames(sel_nonum), c("id", "mz"))

  # 3. .standardize_column_names deduplicates colliding clean names keeping first
  tbl_dup <- tidytable::tidytable(
    id = 1:2,
    `datafile:S1:area` = c(100, 200),
    `quant_S1` = c(10, 20),
    `quant_S2` = c(30, 40)
  )
  std_dup <- .standardize_column_names(tbl_dup)
  expect_identical(colnames(std_dup), c("id", "S1", "S2"))
  expect_identical(std_dup$S1, c(100, 200))

  # 4. .resolve_feature_column_names aborts when required column and aliases are missing
  tbl_missing_req <- tidytable::tidytable(foo = 1:2, bar = 3:4)
  expect_error(
    .resolve_feature_column_names(
      tbl_missing_req,
      name_features = "row ID",
      name_rt = "row retention time",
      name_mz = "row m/z",
      name_adduct = "adduct"
    ),
    regexp = "Required column 'row ID' is missing",
    class = "tima_validation_error"
  )
})

test_that(".filter_top_intensity_samples handles zero intensity columns, >16 all-zero fast path, and duplicate feature_id fallback path", {
  # 1. Zero intensity columns (only core columns present)
  tbl_core_only <- tidytable::tidytable(
    feature_id = c("1", "2"),
    rt = c(1.0, 2.0),
    mz = c(100.0, 200.0),
    adduct = c("[M+H]+", "[M+Na]+")
  )
  res_no_int <- .filter_top_intensity_samples(
    tbl_core_only,
    candidates = 2L,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )
  expect_identical(nrow(res_no_int), 0L)
  expect_identical(
    names(res_no_int),
    c("feature_id", "sample", "rt", "mz", "adduct")
  )

  # 2. >16 candidates with all-zero/NA intensities in fast matrix path
  n_samp <- 18L
  zero_wide <- data.frame(
    feature_id = c("1", "2"),
    rt = c(1.0, 2.0),
    mz = c(100.0, 200.0),
    adduct = c("[M+H]+", "[M+Na]+"),
    stringsAsFactors = FALSE
  )
  for (i in seq_len(n_samp)) {
    zero_wide[[sprintf("s_%02d", i)]] <- c(0, NA_real_)
  }
  res_zero_18 <- .filter_top_intensity_samples(
    zero_wide,
    candidates = 18L,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )
  expect_identical(nrow(res_zero_18), 0L)
  expect_identical(
    names(res_zero_18),
    c("feature_id", "sample", "rt", "mz", "adduct")
  )

  # 3. Fallback long-table path when feature_ids contain duplicates (numeric & non-numeric)
  tbl_dup_num <- data.frame(
    feature_id = c("10", "2", "2"),
    rt = c(1.0, 2.0, 2.1),
    mz = c(100.0, 200.0, 200.1),
    adduct = c("[M+H]+", "[M+Na]+", "[M+K]+"),
    s1 = c(50, 100, 10),
    s2 = c(80, 20, 300),
    stringsAsFactors = FALSE
  )
  res_dup_num <- .filter_top_intensity_samples(
    tbl_dup_num,
    candidates = 1L,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )
  expect_identical(res_dup_num$feature_id, c("2", "10"))
  expect_identical(res_dup_num$sample, c("s2", "s2"))
  expect_identical(res_dup_num$intensity, c(300, 80))

  tbl_dup_chr <- data.frame(
    feature_id = c("feat_b", "feat_a", "feat_a"),
    rt = c(1.0, 2.0, 2.1),
    mz = c(100.0, 200.0, 200.1),
    adduct = c("[M+H]+", "[M+Na]+", "[M+K]+"),
    s1 = c(50, 100, 10),
    s2 = c(80, 20, 300),
    stringsAsFactors = FALSE
  )
  res_dup_chr <- .filter_top_intensity_samples(
    tbl_dup_chr,
    candidates = 1L,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )
  expect_identical(res_dup_chr$feature_id, c("feat_a", "feat_b"))
  expect_identical(res_dup_chr$intensity, c(300, 80))

  # 4. Fallback long-table path with all-zero intensities
  tbl_dup_zero <- data.frame(
    feature_id = c("1", "1"),
    rt = c(1.0, 1.0),
    mz = c(100.0, 100.0),
    adduct = c("[M+H]+", "[M+H]+"),
    s1 = c(0, NA_real_),
    stringsAsFactors = FALSE
  )
  res_dup_zero <- .filter_top_intensity_samples(
    tbl_dup_zero,
    candidates = 1L,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )
  expect_identical(nrow(res_dup_zero), 0L)
  expect_identical(
    names(res_dup_zero),
    c("feature_id", "sample", "rt", "mz", "adduct")
  )

  # 5. Multi-candidate matrix subsetting when some features have 0 positive samples
  tbl_partial <- data.frame(
    feature_id = c("f1", "f2"),
    rt = c(1.0, 2.0),
    mz = c(100.0, 200.0),
    s1 = c(0, 10),
    s2 = c(0, 20),
    stringsAsFactors = FALSE
  )
  res_partial <- .filter_top_intensity_samples(
    tbl_partial,
    candidates = 2L,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )
  expect_identical(res_partial$feature_id, c("f2", "f2"))
})

test_that("prepare_features_tables resolves default candidates and rt_unit at runtime from YAML", {
  expect_null(formals(prepare_features_tables)$candidates)
  expect_null(formals(prepare_features_tables)$rt_unit)

  yaml_params <- get_params(step = "prepare_features_tables")
  expected_candidates <- yaml_params$annotations$candidates$samples
  expect_false(is.null(expected_candidates))
  expect_identical(yaml_params$options$rt_unit, "auto")

  seen <- new.env(parent = emptyenv())
  seen$n_calls <- 0L
  seen$candidates <- NULL
  seen$rt_unit <- NULL

  local_mocked_bindings(
    get_params = function(step) {
      seen$n_calls <- seen$n_calls + 1L
      yaml_params
    },
    .validate_prepare_features_inputs = function(..., candidates, rt_unit) {
      seen$candidates <- candidates
      seen$rt_unit <- rt_unit
      cli::cli_abort("stop_after_resolve", class = "capture_stop")
    },
    .package = "tima"
  )

  expect_error(
    prepare_features_tables(
      features = "dummy.csv",
      output = "out.tsv"
    ),
    class = "capture_stop"
  )
  expect_identical(seen$n_calls, 1L)
  expect_identical(seen$candidates, expected_candidates)
  expect_identical(seen$rt_unit, "auto")
})

test_that("prepare_features_tables respects explicit rt_unit on short 200 s runs and validates rt_unit", {
  withr::local_dir(new = temp_test_dir("prep_feat_tables_rt_unit"))

  rts_200s <- c(seq(10, 160, by = 10), 165, 170, 175, 200)
  n_feat <- length(rts_200s)
  feat_tbl <- tidytable::tidytable(
    "row ID" = seq_len(n_feat),
    "row m/z" = seq(100, by = 10, length.out = n_feat),
    "row retention time" = rts_200s,
    "sample1.mzML Peak area" = rep(1000, n_feat)
  )
  dir.create("data/source", recursive = TRUE, showWarnings = FALSE)
  in_file <- file.path("data", "source", "short_200s.csv")
  tidytable::fwrite(feat_tbl, in_file)

  out_sec <- file.path("data", "interim", "features", "out_sec.tsv")
  prepare_features_tables(
    features = in_file,
    output = out_sec,
    candidates = 1,
    rt_unit = "seconds"
  )
  res_sec <- safe_fread(out_sec)
  expect_equal(as.numeric(res_sec$rt), rts_200s / 60, tolerance = 1e-6)

  out_min <- file.path("data", "interim", "features", "out_min.tsv")
  prepare_features_tables(
    features = in_file,
    output = out_min,
    candidates = 1,
    rt_unit = "minutes"
  )
  res_min <- safe_fread(out_min)
  expect_equal(as.numeric(res_min$rt), rts_200s, tolerance = 1e-6)

  expect_error(
    prepare_features_tables(
      features = in_file,
      output = out_sec,
      rt_unit = "hours"
    ),
    "Must be one of: auto, minutes, seconds",
    class = "tima_validation_error"
  )
})

test_that(".select_intensity_columns coerces factor columns and .filter_top_intensity_samples handles NULL candidates", {
  tbl_fac <- tidytable::tidytable(
    id = c("1", "2"),
    mz = c("100.0", "200.0"),
    fac_int = factor(c("10", "20"))
  )
  sel_fac <- .select_intensity_columns(tbl_fac, "id", "rt", "mz", "adduct")
  expect_true("fac_int" %in% colnames(sel_fac))

  tbl_top <- data.frame(
    feature_id = c("1", "2"),
    rt = c(1.0, 2.0),
    mz = c(100.0, 200.0),
    s1 = c(50, 100),
    s2 = c(80, 20),
    stringsAsFactors = FALSE
  )
  res_null <- .filter_top_intensity_samples(
    tbl_top,
    candidates = NULL,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )
  expect_identical(res_null$sample, c("s2", "s1"))
})

## Stage helpers ----

test_that(".filter_top_intensity_empty adds one empty list column per extra", {
  res <- .filter_top_intensity_empty(c("rt", "adduct"))
  expect_identical(names(res), c("feature_id", "sample", "rt", "adduct"))
  expect_identical(nrow(res), 0L)
  expect_identical(res$rt, list())

  res_none <- .filter_top_intensity_empty(character(0))
  expect_identical(names(res_none), c("feature_id", "sample"))
  expect_identical(nrow(res_none), 0L)
})

test_that(".filter_top_intensity_add_meta copies and subsets metadata", {
  out <- data.frame(feature_id = c("a", "b"))
  src <- data.frame(RT = c(1, 2, 3), MZ = c(10, 20, 30))
  meta <- c(rt = "RT", mz = "MZ", adduct = "ADD")
  res <- .filter_top_intensity_add_meta(
    out,
    src = src,
    extra_cols = c("rt", "mz"),
    meta_names = meta,
    idx = c(3L, 1L)
  )
  expect_identical(res$rt, c(3, 1))
  expect_identical(res$mz, c(30, 10))

  res_all <- .filter_top_intensity_add_meta(
    data.frame(feature_id = c("a", "b", "c")),
    src = src,
    extra_cols = "rt",
    meta_names = meta
  )
  expect_identical(res_all$rt, c(1, 2, 3))
  expect_identical(
    .filter_top_intensity_add_meta(out, src, character(0), meta),
    out
  )
})

test_that(".filter_top_intensity_finalize orders columns and resets rows", {
  out <- data.frame(
    sample = c("s1", "s2"),
    junk = 1:2,
    feature_id = c("b", "a"),
    rt = c(2, 1),
    row.names = c("x", "y")
  )
  res <- .filter_top_intensity_finalize(out)
  expect_identical(names(res), c("feature_id", "rt", "sample"))
  expect_identical(row.names(res), c("1", "2"))
  expect_identical(res$feature_id, c("b", "a"))
})

test_that(".filter_top_intensity_matrix parses character intensities", {
  tbl <- data.frame(s1 = c("1", "x"), s2 = c(2.5, 0))
  res <- .filter_top_intensity_matrix(tbl, c("s1", "s2"))
  expect_identical(dim(res), c(2L, 2L))
  expect_identical(res[, 2L], c(2.5, 0))
  expect_identical(res[1L, 1L], 1)
  expect_true(is.na(res[2L, 1L]))
})

test_that(".filter_top_intensity_rank_matrix keeps top N per row in order", {
  num_mat <- matrix(c(5, 0, 7, 3, NA, 9), nrow = 2L)
  # row 1: s1 = 5, s2 = 7, s3 = NA -> ranks s2, s1
  # row 2: s1 = 0, s2 = 3, s3 = 9 -> ranks s3, s2
  features <- list(
    ids = c("10", "2"),
    order = c(10, 2),
    order_is_numeric = TRUE
  )
  res <- .filter_top_intensity_rank_matrix(num_mat, 1L, features)
  # numeric order puts feature "2" (row 2) first
  expect_identical(res$r, c(2L, 1L))
  expect_identical(res$c, c(3L, 2L))
  expect_identical(res$v, c(9, 7))

  features$order_is_numeric <- FALSE
  res_chr <- .filter_top_intensity_rank_matrix(num_mat, 2L, features)
  # character order: "10" < "2"
  expect_identical(res_chr$r, c(1L, 1L, 2L, 2L))
  expect_identical(res_chr$c, c(2L, 1L, 3L, 2L))

  expect_null(
    .filter_top_intensity_rank_matrix(matrix(c(0, NA), 1L), 1L, features)
  )
})

test_that(".filter_top_intensity_row_lists sorts samples by name", {
  num_mat <- matrix(c(1, 2, 3, 4), nrow = 2L)
  res <- .filter_top_intensity_row_lists(num_mat, c(2L, 1L), c("sb", "sa"))
  expect_identical(res, list(c(4, 2), c(3, 1)))
  expect_identical(
    .filter_top_intensity_row_lists(num_mat, integer(0), c("sb", "sa")),
    list()
  )
})

test_that(".filter_top_intensity_wide and _long agree on a simple table", {
  tbl <- data.frame(
    feature_id = c("2", "1"),
    rt = c(0.2, 0.1),
    s1 = c(5, 0),
    s2 = c(1, 4),
    stringsAsFactors = FALSE
  )
  features <- list(ids = c("2", "1"), order = c(2, 1), order_is_numeric = TRUE)
  meta <- c(rt = "rt", mz = "mz", adduct = "adduct")
  res_w <- .filter_top_intensity_wide(
    tbl,
    intensity_cols = c("s1", "s2"),
    features = features,
    extra_cols = "rt",
    meta_names = meta,
    max_keep = 1L
  )
  expect_identical(res_w$feature_id, c("1", "2"))
  expect_identical(res_w$sample, c("s2", "s1"))
  expect_identical(res_w$intensity, c(4, 5))
  expect_identical(res_w$rt, c(0.1, 0.2))
  expect_identical(res_w$intensity_all, list(c(0, 4), c(5, 1)))

  res_l <- .filter_top_intensity_long(
    tbl,
    intensity_cols = c("s1", "s2"),
    features = features,
    extra_cols = "rt",
    meta_names = meta,
    name_features = "feature_id",
    max_keep = 1L
  )
  expect_identical(res_l$feature_id, c("1", "2"))
  expect_identical(res_l$sample, c("s2", "s1"))
  expect_identical(res_l$intensity, c(4, 5))

  tbl_zero <- tbl
  tbl_zero$s1 <- 0
  tbl_zero$s2 <- 0
  res_empty <- .filter_top_intensity_wide(
    tbl_zero,
    intensity_cols = c("s1", "s2"),
    features = features,
    extra_cols = "rt",
    meta_names = meta,
    max_keep = 1L
  )
  expect_identical(names(res_empty), c("feature_id", "sample", "rt"))
  expect_identical(nrow(res_empty), 0L)
})

test_that("retention times under a mzTab alias are read in its unit", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(export_params = function(...) NULL)
  prepared_rt <- function(alias, rts) {
    input <- file.path(dir, "features.csv")
    writeLines(
      c(
        paste("feature_id", alias, "mz,a Peak area", sep = ","),
        paste(1:2, rts, "100,10", sep = ",")
      ),
      input
    )
    output <- file.path(dir, "out.tsv")
    prepare_features_tables(
      features = input,
      output = output,
      candidates = 1L,
      name_adduct = "adduct",
      name_features = "feature_id",
      name_rt = "rt",
      name_mz = "mz"
    )
    tidytable::fread(output)$rt
  }
  # The detected unit would be minutes below 60 and unknown at 90
  expect_equal(prepared_rt("retention_time_in_seconds", c(12, 30)), c(0.2, 0.5))
  expect_equal(prepared_rt("retention_time_in_minutes", c(12, 90)), c(12, 90))
})

test_that("a table without any intensity is refused", {
  withr::local_dir(withr::local_tempdir())
  features <- data.frame(feature_id = 1:2, rt = 1:2, mz = c(100.5, 200.5))
  prepare <- function(tbl) {
    write.table(tbl, "f.tsv", sep = "\t", row.names = FALSE, quote = FALSE)
    prepare_features_tables(
      features = "f.tsv",
      output = "prepared.tsv",
      candidates = 1L,
      name_features = "feature_id",
      name_rt = "rt",
      name_mz = "mz",
      name_adduct = "adduct",
      rt_unit = "minutes"
    )
  }
  features[["abundance_assay[1]"]] <- c(1, NA)
  expect_no_error(prepare(features))
  features[["abundance_assay[1]"]] <- NA
  expect_error(prepare(features), "no feature has an intensity")
  expect_error(prepare(features[1:3]), class = "tima_validation_error")
})

test_that("the number of features is logged, not that of the pairs", {
  dir <- withr::local_tempdir()
  input <- file.path(dir, "features.csv")
  writeLines(
    c(
      "feature_id,rt,mz,adduct,a Peak area,b Peak area",
      "1,1,100,,10,20",
      "2,2,200,,30,40"
    ),
    input
  )
  logged <- new.env()
  local_mocked_bindings(
    log_complete = function(ctx, ...) list2env(list(...), logged),
    export_params = function(...) NULL
  )
  prepare_features_tables(
    features = input,
    output = file.path(dir, "out.tsv"),
    candidates = 2L,
    name_adduct = "adduct",
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz"
  )
  expect_identical(logged$n_features, 2L)
})

test_that("markers of the formats are not removed within sample names", {
  expect_identical(
    .sample_names_of_columns(c(
      "abs_quant_01.mzML Peak area",
      "quant_02.mzML Peak height",
      "datafile:quant_03.mzML:area",
      "quant_abs_quant_04.mzML",
      "05.mzML"
    )),
    c(
      "abs_quant_01.mzML",
      "quant_02.mzML",
      "quant_03.mzML",
      "abs_quant_04.mzML",
      "05.mzML"
    )
  )
})
