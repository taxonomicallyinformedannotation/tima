# Unit tests for validate_utils.R

library(testthat)

# Helper: temporary files
with_temp_files <- function(n = 2L, expr) {
  paths <- vapply(
    seq_len(n),
    function(i) tempfile(pattern = paste0("tima-", i, "-")),
    character(1)
  )
  file.create(paths)
  on.exit(unlink(paths), add = TRUE)
  force(expr(paths))
}

# validate_file_existence ----
test_that("validate_file_existence errors on non-list and empty list", {
  expect_error(validate_file_existence("not a list"), "must be a named list")
  expect_error(validate_file_existence(list()), "cannot be empty")
})

test_that("validate_file_existence detects missing and accepts existing files", {
  with_temp_files(2L, function(paths) {
    files <- list(a = paths[1], b = paths[2])
    expect_invisible(validate_file_existence(files))

    files_missing <- list(a = paths[1], b = tempfile())
    expect_error(validate_file_existence(files_missing), "not found")
  })
})

test_that("validate_file_existence respects allow_null for optional files", {
  with_temp_files(1L, function(paths) {
    files <- list(required = paths[1], optional = NULL)
    expect_error(
      validate_file_existence(files, allow_null = FALSE),
      "Required file\\(s\\) not found|NULL"
    )
    expect_invisible(validate_file_existence(files, allow_null = TRUE))
  })
})

# validate_ms_mode ----
test_that("validate_ms_mode accepts valid modes and rejects invalid", {
  expect_invisible(validate_ms_mode("pos"))
  expect_invisible(validate_ms_mode("neg"))
  expect_error(validate_ms_mode("both"), "Invalid ms_mode")
  expect_error(
    validate_ms_mode(NULL),
    "Fix: Specify ms_mode = 'pos' or ms_mode = 'neg' in your parameters"
  )
})

# validate_tolerances ----
test_that("validate_tolerances validates ranges and warns when exceeding", {
  expect_invisible(validate_tolerances(tolerance_ppm = 10, tolerance_rt = 0.05))
  expect_error(validate_tolerances(tolerance_ppm = 0), "must be positive")
  expect_warning(
    validate_tolerances(tolerance_ppm = MAX_TOLERANCE_PPM + 1),
    "exceeds recommended maximum"
  )
  expect_warning(
    validate_tolerances(tolerance_rt = MAX_TOLERANCE_RT_ADDUCTS + 1),
    "exceeds recommended maximum"
  )
})

# validate_dataframe ----
test_that("validate_dataframe checks type, emptiness, rows, and columns", {
  df <- data.frame(feature_id = 1:3, mz = c(100.1, 200.2, 300.3))
  expect_invisible(validate_dataframe(
    df,
    param_name = "features",
    required_cols = c("feature_id", "mz")
  ))
  expect_error(
    validate_dataframe(list(), param_name = "features"),
    "Fix: Ensure input is a valid data frame",
    fixed = TRUE
  )
  expect_error(
    validate_dataframe(df[FALSE, ], allow_empty = FALSE),
    "Fix: Provide a data frame with more rows or adjust min_rows parameter"
  )
  expect_error(
    validate_dataframe(df[1, ], min_rows = 2L, allow_empty = FALSE),
    "Fix: Provide a data frame with more rows or adjust min_rows parameter",
    fixed = TRUE
  )
  expect_error(
    validate_dataframe(df, required_cols = c("feature_id", "rt")),
    "Fix: Ensure your data contains all required columns with correct names",
    fixed = TRUE
  )
})

# validate_numeric_range ----
test_that("validate_numeric_range checks bounds and type", {
  expect_invisible(validate_numeric_range(0.5, 0, 1, param_name = "threshold"))
  expect_error(
    validate_numeric_range(NULL, 0, 1),
    "Fix: Provide a single numeric value",
    fixed = TRUE
  )
  expect_error(
    validate_numeric_range(NULL, 0, 1),
    "Fix: Provide a single numeric value"
  )
  expect_error(validate_numeric_range("a", 0, 1), "single numeric")
  expect_error(validate_numeric_range(NA_real_, 0, 1), "cannot be NA")
  expect_error(
    validate_numeric_range(-1, 0, 1),
    "Fix: Use a value between 0 and 1"
  )
})

# validate_weights ----
test_that("validate_weights validates numeric, non-negative, non-zero-sum", {
  expect_invisible(validate_weights(c(a = 1, b = 2)))
  expect_error(validate_weights(c(NA_real_, 1)), "cannot contain NA")
  expect_error(validate_weights(c(-1, 2)), "must be non-negative")
  expect_error(validate_weights(c(0, 0)), "cannot all be zero")
})

# validate_choice ----
test_that("validate_choice enforces allowed set", {
  expect_invisible(validate_choice(
    "OR",
    c("OR", "AND"),
    param_name = "condition"
  ))
  expect_error(
    validate_choice("X", c("OR", "AND"), param_name = "condition"),
    "Fix: Choose one of: OR, AND",
    fixed = TRUE
  )
})

# validate_adduct_list ----
test_that("validate_adduct_list supports structured adduct schema", {
  structured <- list(
    M = c(1L, 2L),
    charge_carriers = list(pos = c("H", "Na"), neg = c("H")),
    charges = list(pos = c(1L), neg = c(-1L))
  )

  expect_invisible(validate_adduct_list(structured, ms_mode = "pos"))
})

test_that("validate_adduct_list errors on structured schema missing mode entries", {
  structured_missing_carriers <- list(
    M = c(1L),
    charge_carriers = list(neg = c("H")),
    charges = list(pos = c(1L), neg = c(-1L))
  )
  expect_error(
    validate_adduct_list(structured_missing_carriers, ms_mode = "pos"),
    "charge_carriers",
    class = "tima_validation_error"
  )

  structured_missing_charges <- list(
    M = c(1L),
    charge_carriers = list(pos = c("H"), neg = c("H")),
    charges = list(neg = c(-1L))
  )
  expect_error(
    validate_adduct_list(structured_missing_charges, ms_mode = "pos"),
    "\\$charges",
    class = "tima_validation_error"
  )
})

test_that("validate_adduct_list warns when structured schema mode entries are empty", {
  structured_empty <- list(
    M = c(1L),
    charge_carriers = list(pos = character(), neg = c("H")),
    charges = list(pos = integer(), neg = c(-1L))
  )

  expect_warning(
    validate_adduct_list(structured_empty, ms_mode = "pos"),
    "empty charge_carriers/charges"
  )
})

# validate_character ----
test_that("validate_character checks null, empty, and allowed values", {
  expect_invisible(validate_character(
    "value",
    allowed_values = c("value", "other"),
    param_name = "p"
  ))
  expect_error(validate_character(NULL, param_name = "p"), "cannot be NULL")
  expect_error(validate_character("", param_name = "p"), "cannot be an empty")
  expect_error(
    validate_character("bad", allowed_values = c("value"), param_name = "p"),
    "Fix: Choose one of: value"
  )
})

# validate_logical ----
test_that("validate_logical checks type, length, and NA", {
  expect_invisible(validate_logical(TRUE, param_name = "flag"))
  expect_error(validate_logical(NULL, param_name = "flag"), "cannot be NULL")
  expect_error(
    validate_logical(c(TRUE, FALSE), param_name = "flag"),
    "single logical"
  )
  expect_error(validate_logical(NA, param_name = "flag"), "cannot be NA")
})

# validate_list_or_vector ----
test_that("validate_list_or_vector enforces type and length bounds", {
  expect_invisible(validate_list_or_vector(
    list(1, 2),
    min_length = 1,
    max_length = 3
  ))
  expect_invisible(validate_list_or_vector(
    c(1, 2, 3),
    min_length = 1,
    max_length = 3
  ))
  expect_error(
    validate_list_or_vector(NULL, allow_null = FALSE),
    "cannot be NULL"
  )
  expect_error(validate_list_or_vector(1, min_length = 2), "at least")
  expect_error(
    validate_list_or_vector(c(1, 2, 3, 4), max_length = 3),
    "cannot have more than"
  )
})

# assert_flag ----
test_that("assert_flag enforces single TRUE/FALSE", {
  expect_invisible(assert_flag(TRUE))
  expect_error(assert_flag(c(TRUE, FALSE)), "single TRUE or FALSE")
  expect_error(assert_flag(NA), "single TRUE or FALSE")
})

# assert_positive_integer ----
test_that("assert_positive_integer enforces integer and bounds", {
  expect_invisible(assert_positive_integer(1))
  expect_invisible(assert_positive_integer(0, allow_zero = TRUE))
  expect_error(assert_positive_integer(1.5), "must be an integer")
  expect_error(assert_positive_integer(-1), "> 0")
})

# assert_scalar_numeric ----
test_that("assert_scalar_numeric enforces type and range", {
  expect_invisible(assert_scalar_numeric(1, "param", min = 0, max = 2))
  expect_error(assert_scalar_numeric(c(1, 2), "param"), "single numeric")
  expect_error(assert_scalar_numeric(NA_real_, "param"), "cannot be NA")
  expect_error(assert_scalar_numeric(-1, "param", min = 0), "must be between")

  expect_error(
    validate_file_exists(NULL, param_name = "p", required = TRUE),
    "path is NULL"
  )
  expect_invisible(validate_file_exists(NULL, required = FALSE))
  expect_error(
    validate_file_exists(123, param_name = "p"),
    "Invalid file path type"
  )
  expect_error(
    validate_dataframe_structure(
      data.frame(alpha = 1),
      required_cols = "zzzz_unmatched_xyz"
    ),
    "Missing required column"
  )
  expect_error(validate_choice(123, c("a", "b")), "Invalid type")
  expect_error(
    validate_file_exists("/nonexistent_dir_tima_xyz/missing.tsv"),
    "Directory does not exist"
  )
  expect_warning(
    validate_dataframe_structure(
      data.frame(a = 1, extra = 2),
      required_cols = "a",
      optional_cols = "a"
    ),
    "Unexpected columns"
  )
  expect_error(validate_numeric_range(c(1, 2)), "numeric vector of length")
  expect_warning(
    validate_numeric_range(
      1,
      min_value = 0,
      max_value = 10,
      recommended_min = 5
    ),
    "below recommended minimum"
  )
  td_sim <- withr::local_tempdir()
  writeLines("x", file.path(td_sim, "features.tsv"))
  expect_error(
    validate_file_exists(file.path(td_sim, "feature.tsv")),
    "Similar files in directory"
  )
  expect_equal(.validate_single_file_path(123, "my_file")$type, "invalid")
  expect_error(
    validate_choice("zzzz_unmatched_xyz", c("pos", "neg")),
    "Invalid value"
  )
  expect_error(validate_tolerance_ppm("not_numeric"), "Invalid tolerance_ppm")
  expect_error(
    .assert_single_char(NA_character_, "path"),
    class = "tima_validation_error"
  )
})

# .validate_param_specs ----
test_that(".validate_param_specs validates all supported rules", {
  expect_invisible(.validate_param_specs(list(
    list(name = "s", value = "ok", rule = "non_empty_string"),
    list(name = "t", value = 5, rule = "positive_numeric"),
    list(name = "k", value = 2, rule = "positive_int_loose"),
    list(name = "r", value = 0.5, rule = "numeric_range", min = 0, max = 1),
    list(name = "f", value = TRUE, rule = "flag"),
    list(name = "n", value = 3L, rule = "positive_integer"),
    list(name = "c1", value = "OR", rule = "choice", choices = c("OR", "AND")),
    list(
      name = "c2",
      value = "AND",
      rule = "choice",
      choices = c("OR", "AND"),
      message = "c2 must be 'OR' or 'AND', got: "
    )
  )))

  expect_error(
    .validate_param_specs(list(list(
      name = "s",
      value = "",
      rule = "non_empty_string"
    ))),
    "s must be a single non-empty character string",
    class = "tima_validation_error"
  )
  expect_error(
    .validate_param_specs(list(list(
      name = "t",
      value = 0,
      rule = "positive_numeric"
    ))),
    "t must be a single positive numeric value",
    class = "tima_validation_error"
  )
  expect_error(
    .validate_param_specs(list(list(
      name = "k",
      value = 0,
      rule = "positive_int_loose"
    ))),
    "k must be a positive integer, got: 0",
    class = "tima_validation_error"
  )
  expect_error(
    .validate_param_specs(list(list(
      name = "c1",
      value = "BAD",
      rule = "choice",
      choices = c("OR", "AND")
    ))),
    "Invalid c1",
    class = "tima_validation_error"
  )
  expect_error(
    .validate_param_specs(list(list(
      name = "c2",
      value = "BAD",
      rule = "choice",
      choices = c("OR", "AND"),
      message = "c2 must be 'OR' or 'AND', got: "
    ))),
    "c2 must be 'OR' or 'AND', got: BAD",
    class = "tima_validation_error"
  )
})
