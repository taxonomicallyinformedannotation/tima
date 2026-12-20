# Test Suite: fake_hmdb ----

library(testthat)

test_that("fake_hmdb creates zip file with SDF content", {
  skip_on_os("windows") # zip command may not be available

  temp_file <- withr::local_tempfile(fileext = ".sdf.zip")

  result <- fake_hmdb(export = temp_file)

  expect_equal(result, temp_file)
  expect_true(file.exists(temp_file))

  # Verify it's a valid zip file
  zip_list <- utils::unzip(zipfile = temp_file, list = TRUE)
  expect_s3_class(zip_list, "data.frame")
  expect_true(nrow(zip_list) > 0)

  # Extract and verify SDF content
  temp_dir <- tempdir()
  utils::unzip(zipfile = temp_file, exdir = temp_dir)

  sdf_files <- list.files(temp_dir, pattern = "\\.sdf$", full.names = TRUE)
  expect_true(length(sdf_files) > 0)

  sdf_content <- readLines(sdf_files[1])
  expect_true(any(grepl("DATABASE_ID", sdf_content)))
  expect_true(any(grepl("SMILES", sdf_content)))
  expect_true(any(grepl("INCHI_KEY", sdf_content)))
})

test_that("fake_hmdb validates input parameters", {
  # Missing export parameter
  expect_error(
    fake_hmdb(),
    "export path must be a single character string",
    class = "tima_validation_error"
  )

  # NULL export
  expect_error(
    fake_hmdb(export = NULL),
    "export path must be a single character string",
    class = "tima_validation_error"
  )

  # Non-character export
  expect_error(
    fake_hmdb(export = 123),
    "export path must be a single character string",
    class = "tima_validation_error"
  )

  # Multiple paths
  expect_error(
    fake_hmdb(export = c("path1", "path2")),
    "export path must be a single character string",
    class = "tima_validation_error"
  )
})

test_that("fake_hmdb handles zip creation failures gracefully", {
  skip_on_os("windows")

  temp_file <- withr::local_tempfile(fileext = ".sdf.zip")

  expect_no_error(fake_hmdb(export = temp_file))
  expect_true(file.exists(temp_file))
})

test_that("fake_hmdb calls fallback zip when system zip command fails", {
  withr::local_dir(tempdir())
  temp_file <- withr::local_tempfile(fileext = ".sdf.zip")
  state <- new.env(parent = emptyenv())
  state$fallback_called <- FALSE

  with_mocked_bindings(
    system2 = function(command, args = character(), ...) 1L,
    .package = "base",
    with_mocked_bindings(
      zip = function(zipfile, files, ...) {
        state$fallback_called <- TRUE
        expect_true(all(file.exists(files)))
        file.create(zipfile)
        invisible(0L)
      },
      .package = "utils",
      {
        expect_equal(fake_hmdb(export = temp_file), temp_file)
      }
    )
  )

  expect_true(state$fallback_called)
  expect_true(file.exists(temp_file))
})

test_that("fake_hmdb errors when temporary archive cannot be moved", {
  withr::local_dir(tempdir())
  temp_file <- withr::local_tempfile(fileext = ".sdf.zip")

  expect_error(
    with_mocked_bindings(
      .fake_zip_cmd = function(export, fake_export) 0L,
      .fake_archive_exists = function(export) TRUE,
      move_file_safely = function(from, to) FALSE,
      log_warn = function(...) invisible(NULL),
      fake_hmdb(export = temp_file)
    ),
    class = "tima_runtime_error"
  )
})

test_that("fake_hmdb writes plain .sdf paths directly without invoking zip", {
  tmp_dir <- withr::local_tempdir()
  sdf_path <- file.path(tmp_dir, "lvl1", "lvl2", "compounds.sdf")

  res <- with_mocked_bindings(
    .fake_zip_cmd = function(...) stop("zip should not be called"),
    .fake_zip_fallback = function(...) {
      stop("fallback zip should not be called")
    },
    log_warn = function(...) invisible(NULL),
    fake_hmdb(export = sdf_path)
  )

  expect_identical(res, sdf_path)
  expect_true(file.exists(sdf_path))
  sdf_txt <- paste(readLines(sdf_path), collapse = "\n")
  expect_true(grepl("> <DATABASE_ID>", sdf_txt, fixed = TRUE))
  expect_true(grepl("HMDB0000001", sdf_txt, fixed = TRUE))
  expect_true(grepl("> <SMILES>", sdf_txt, fixed = TRUE))
  expect_true(grepl("> <INCHI_KEY>", sdf_txt, fixed = TRUE))
  expect_true(grepl("BRMWTNUJHUMWMS-LURJTMIESA-N", sdf_txt, fixed = TRUE))
  expect_true(grepl("> <FORMULA>", sdf_txt, fixed = TRUE))
  expect_true(grepl("C7H11N3O2", sdf_txt, fixed = TRUE))
  expect_true(grepl("> <GENERIC_NAME>", sdf_txt, fixed = TRUE))
  expect_true(grepl("1-Methylhistidine", sdf_txt, fixed = TRUE))
  expect_true(grepl("$$$$", sdf_txt, fixed = TRUE))

  parsed <- parse_hmdb_like_input(sdf_path)
  expect_identical(nrow(parsed), 1L)
  expect_identical(parsed$id[[1L]], "HMDB0000001")
  expect_false(grepl("\\s", parsed$smiles[[1L]]))
  expect_identical(parsed$inchikey[[1L]], "BRMWTNUJHUMWMS-LURJTMIESA-N")
  expect_identical(parsed$formula[[1L]], "C7H11N3O2")
  expect_identical(parsed$name[[1L]], "1-Methylhistidine")
})

test_that("fake_hmdb detects uppercase .ZIP case-insensitively and creates target dirs", {
  tmp_dir <- withr::local_tempdir()
  zip_path <- file.path(tmp_dir, "lvl_a", "lvl_b", "hmdb.sdf.ZIP")
  state <- new.env(parent = emptyenv())
  state$zip_called <- FALSE

  res <- with_mocked_bindings(
    .fake_zip_cmd = function(export, fake_export) {
      state$zip_called <- TRUE
      expect_true(file.exists(fake_export))
      file.create(basename(export))
      0L
    },
    log_warn = function(...) invisible(NULL),
    fake_hmdb(export = zip_path)
  )

  expect_true(state$zip_called)
  expect_identical(res, zip_path)
  expect_true(file.exists(zip_path))
})
