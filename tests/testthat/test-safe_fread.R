# Test Suite: safe_fread ----
# Tests the error-wrapping fread wrapper.

library(testthat)

write_tsv <- function(df, .local_envir = parent.frame()) {
  tf <- withr::local_tempfile(fileext = ".tsv", .local_envir = .local_envir)
  tidytable::fwrite(x = df, file = tf, sep = "\t")
  tf
}

test_that("safe_fread reads a valid TSV file", {
  df <- data.frame(a = 1:3, b = c("x", "y", "z"))
  tf <- write_tsv(df)

  result <- safe_fread(file = tf)
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 3L)
  expect_equal(names(result), c("a", "b"))
})

test_that("safe_fread errors with actionable message on missing file", {
  expect_error(
    safe_fread(
      file = tempfile(fileext = ".tsv"),
      file_type = "features table"
    ),
    "Features Table"
  )
})

test_that("safe_fread validates required_cols after reading", {
  df <- data.frame(feature_id = 1:3, mz = c(100, 200, 300))
  tf <- write_tsv(df)

  # Should pass when all required columns present
  expect_no_error(safe_fread(tf, required_cols = c("feature_id", "mz")))

  # Should error when required column missing
  expect_error(
    safe_fread(tf, required_cols = c("feature_id", "rt")),
    "rt"
  )
})

test_that("safe_fread passes extra arguments to fread", {
  # Write a semicolon-delimited file
  tf <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a;b", "1;x", "2;y"), tf)

  result <- safe_fread(file = tf, sep = ";")
  expect_equal(nrow(result), 2L)
  expect_equal(names(result), c("a", "b"))
})

test_that("safe_fread maps malformed-row errors to formatting guidance", {
  tf <- write_tsv(data.frame(a = 1L))

  expect_error(
    safe_fread(
      file = tf,
      file_type = "test table",
      .reader = function(file, ...) {
        stop("line 2 expected 2 fields but found 3")
      }
    ),
    "Malformed test table"
  )
})

test_that("safe_fread handles empty files by warning and returning empty table", {
  tf <- write_tsv(data.frame(a = 1L))

  expect_error(
    safe_fread(
      file = tf,
      file_type = "test table",
      .reader = function(file, ...) {
        stop("empty input")
      }
    ),
    "is empty"
  )
})

test_that("safe_fread maps permission/open failures when unreadable file is encountered", {
  tf <- write_tsv(data.frame(a = 1L))

  expect_error(
    safe_fread(
      file = tf,
      file_type = "test table",
      .reader = function(file, ...) {
        stop("could not open file")
      }
    ),
    "Cannot open test table"
  )
})

test_that("safe_fread uses generic fallback guidance for non-specific fread errors", {
  d <- withr::local_tempdir(pattern = "sfread-dir-")

  expect_error(
    safe_fread(file = d, file_type = "test table"),
    "Failed to read"
  )
})

test_that("safe_fread reads .gz files and nrows=0 headers without R.utils", {
  tf <- withr::local_tempfile(fileext = ".tsv.gz")
  con <- gzfile(tf, open = "wt")
  writeLines(c("col1\tcol2", "1\ta", "2\tb"), con)
  close(con)

  hdr <- safe_fread(file = tf, nrows = 0L, showProgress = FALSE)
  expect_equal(names(hdr), c("col1", "col2"))
  expect_equal(nrow(hdr), 0L)

  full <- safe_fread(file = tf, showProgress = FALSE)
  expect_equal(nrow(full), 2L)
  expect_equal(names(full), c("col1", "col2"))
  expect_equal(as.character(full$col2), c("a", "b"))

  tf_empty <- withr::local_tempfile(fileext = ".tsv.gz")
  con_e <- gzfile(tf_empty, open = "wt")
  close(con_e)
  expect_equal(nrow(safe_fread(file = tf_empty, nrows = 0L)), 0L)
})

test_that("text of files matches its parts", {
  skip_if_not(l10n_info()[["UTF-8"]])
  class_name <- "Apocarotenoids (\u03b2-)"
  for (file in c("classes.tsv", "classes.tsv.gz")) {
    path <- temp_test_path(file)
    con <- if (endsWith(file, "gz")) gzfile(path, "wb") else file(path, "wb")
    writeLines(
      c("class\tother", paste0(class_name, "\t1"), "Flavones\t2"),
      con,
      useBytes = TRUE
    )
    close(con)
    classes <- safe_fread(path)$class
    expect_identical(
      fastmatch::fmatch(sub("^ +", "", paste0(" ", class_name)), classes),
      1L
    )
  }
})

test_that("quotes in names survive files", {
  df <- tidytable::tidytable(
    name = c('kaempferol 3-O-(6"-O-feruloyl)-glucoside', "caffeine", '"', '""'),
    n = 1:4
  )
  for (file in c("names.tsv", "names.tsv.gz")) {
    path <- temp_test_path(file)
    export_output(df, path)
    export_output(safe_fread(path), path)
    expect_identical(safe_fread(path)$name, df$name)
  }
})
