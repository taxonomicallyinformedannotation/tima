library(testthat)

test_that(".validate_structure_files validates existing files and handles missing files with or without header", {
  tmp_dir <- withr::local_tempdir()
  f1 <- file.path(tmp_dir, "stereo.tsv")
  f2 <- file.path(tmp_dir, "met.tsv")
  f3 <- file.path(tmp_dir, "tax_cla.tsv")
  f4 <- file.path(tmp_dir, "tax_npc.tsv")
  file.create(f1, f2, f3, f4)

  expect_true(
    .validate_structure_files(
      f1,
      f2,
      f3,
      f4,
      missing_header = "Should not fail"
    )
  )
  expect_true(
    .validate_structure_files(f1, f2, f3, f4, missing_header = NULL)
  )

  missing_f4 <- file.path(tmp_dir, "missing_npc.tsv")
  expect_error(
    .validate_structure_files(
      f1,
      f2,
      f3,
      missing_f4,
      missing_header = "Missing structural files detected:"
    ),
    "Missing structural files detected:",
    class = "tima_validation_error"
  )
  expect_error(
    .validate_structure_files(
      f1,
      f2,
      f3,
      missing_f4,
      missing_header = NULL
    ),
    class = "tima_validation_error"
  )
})

test_that(".has_existing_input_files handles NULL, empty, non-character, NA, empty string, and missing paths", {
  tmp_dir <- withr::local_tempdir()
  existing1 <- file.path(tmp_dir, "a.tsv")
  existing2 <- file.path(tmp_dir, "b.tsv")
  missing <- file.path(tmp_dir, "missing.tsv")
  file.create(existing1, existing2)

  expect_false(.has_existing_input_files(NULL))
  expect_false(.has_existing_input_files(character(0)))
  expect_false(.has_existing_input_files(list()))
  expect_false(.has_existing_input_files(list(123L)))
  expect_false(.has_existing_input_files(123L))
  expect_false(.has_existing_input_files(NA_character_))
  expect_false(.has_existing_input_files(""))
  expect_false(.has_existing_input_files(c(existing1, "")))
  expect_false(.has_existing_input_files(c(existing1, NA_character_)))
  expect_false(.has_existing_input_files(missing))
  local_mocked_bindings(
    log_warn = function(msg, ...) warning(sprintf(msg, ...), call. = FALSE)
  )
  expect_warning(
    expect_false(.has_existing_input_files(c(existing1, missing))),
    missing,
    fixed = TRUE
  )

  expect_true(.has_existing_input_files(list(existing1)))
  expect_true(.has_existing_input_files(existing1))
  expect_true(.has_existing_input_files(c(existing1, existing2)))
})

test_that(".extract_inchikey_parts parses connectivity and no_stereo layers accurately", {
  res <- .extract_inchikey_parts(c(
    "  BSYNRYMUTXBXSQ-UHFFFAOYSA-N  ",
    "AAAAAAAAAAAAAA-BBBBBBBBBB-C",
    "ONLYFIRSTBLOCK",
    "SHORT",
    NA_character_
  ))

  expect_identical(
    res$connectivity,
    c(
      "BSYNRYMUTXBXSQ",
      "AAAAAAAAAAAAAA",
      "ONLYFIRSTBLOCK",
      NA_character_,
      NA_character_
    )
  )
  expect_identical(
    res$no_stereo,
    c(
      "BSYNRYMUTXBXSQ-N",
      "AAAAAAAAAAAAAA-C",
      NA_character_,
      NA_character_,
      NA_character_
    )
  )

  empty_res <- .extract_inchikey_parts(character(0))
  expect_identical(empty_res$connectivity, character(0))
  expect_identical(empty_res$no_stereo, character(0))
})

test_that(".pick_first_col chooses first matching candidate column or returns default", {
  df <- data.frame(
    second = c("b1", "b2"),
    first = c(10L, 20L),
    stringsAsFactors = FALSE
  )
  expect_identical(
    .pick_first_col(df, c("missing", "first", "second")),
    c("10", "20")
  )
  expect_identical(
    .pick_first_col(df, c("nope1", "nope2"), default = "NONE"),
    c("NONE", "NONE")
  )
})
