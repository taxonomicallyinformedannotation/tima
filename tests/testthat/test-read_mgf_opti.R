# Test Suite: read_mgf_opti ----
# Covers parsing, multi-spectrum handling, charge formatting,
# missing PEPMASS intensity, and unsorted peak ordering.

library(testthat)

minimal_block <- function(
  title = "Spec1",
  pepmass = "100 123",
  charge = "2+",
  peaks = c("100 10", "101 20")
) {
  format_mgf_block(
    pepmass = pepmass,
    peaks = peaks,
    title = title,
    charge = charge
  )
}

# ---- input validation --------------------------------------------------------

test_that("read_mgf_opti errors on missing file", {
  expect_error(read_mgf_opti(f = tempfile(fileext = ".mgf")), "not found")
})

test_that("read_mgf_opti errors on multiple files", {
  expect_error(read_mgf_opti(f = c("a.mgf", "b.mgf")))
})

test_that("read_mgf_opti errors on empty path", {
  expect_error(read_mgf_opti(f = character(0)))
})

# ---- single spectrum ---------------------------------------------------------

test_that("read_mgf_opti reads a minimal single-spectrum MGF", {
  tf <- local_test_mgf(minimal_block())

  res <- read_mgf_opti(f = tf, msLevel = 2L)
  expect_s4_class(res, "DataFrame")
  expect_equal(nrow(res), 1L)
  expect_equal(as.numeric(unlist(res$mz[[1L]])), c(100, 101))
  expect_equal(as.numeric(unlist(res$intensity[[1L]])), c(10, 20))
  expect_equal(as.integer(res$msLevel[[1L]]), 2L)
})

# ---- charge formatting -------------------------------------------------------

test_that("read_mgf_opti strips trailing + from charge", {
  tf <- local_test_mgf(minimal_block(charge = "2+"))

  res <- read_mgf_opti(f = tf)
  expect_equal(as.character(res$precursorCharge[[1L]]), "2")
})

test_that("read_mgf_opti prefixes negative charge with minus", {
  tf <- local_test_mgf(minimal_block(charge = "1-"))

  res <- read_mgf_opti(f = tf)
  expect_equal(as.character(res$precursorCharge[[1L]]), "-1")
})

test_that("read_mgf_opti handles leading-minus charge convention", {
  tf <- local_test_mgf(minimal_block(charge = "-1"))

  res <- read_mgf_opti(f = tf)
  expect_equal(as.character(res$precursorCharge[[1L]]), "-1")
})

# ---- PEPMASS without intensity -----------------------------------------------

test_that("read_mgf_opti handles PEPMASS without intensity column", {
  tf <- local_test_mgf(minimal_block(pepmass = "123.456"))

  res <- read_mgf_opti(f = tf)
  expect_s4_class(res, "DataFrame")
  expect_equal(nrow(res), 1L)
})

# ---- unsorted peaks ----------------------------------------------------------

test_that("read_mgf_opti sorts peaks by m/z", {
  tf <- local_test_mgf(minimal_block(peaks = c("200 5", "50 10", "100 20")))

  res <- read_mgf_opti(f = tf)
  mz_vals <- as.numeric(unlist(res$mz[[1L]]))
  expect_equal(mz_vals, sort(mz_vals))
})

# ---- multi-spectrum ----------------------------------------------------------

test_that("read_mgf_opti reads multiple spectra in order", {
  tf <- local_test_mgf(c(
    minimal_block(
      title = "Spec1",
      pepmass = "100 10",
      peaks = c("50 1", "60 2")
    ),
    minimal_block(
      title = "Spec2",
      pepmass = "200 20",
      peaks = c("90 3", "110 4")
    )
  ))

  res <- read_mgf_opti(f = tf)
  expect_equal(nrow(res), 2L)
})

# ---- msLevel is propagated ---------------------------------------------------

test_that("read_mgf_opti assigns the msLevel argument to all rows", {
  tf <- local_test_mgf(c(
    minimal_block(title = "A"),
    minimal_block(title = "B")
  ))

  res <- read_mgf_opti(f = tf, msLevel = 2L)
  expect_true(all(res$msLevel == 2L))
})

# ---- dataOrigin is set -------------------------------------------------------

test_that("read_mgf_opti sets dataOrigin to the file path", {
  tf <- local_test_mgf(minimal_block())

  res <- read_mgf_opti(f = tf)
  expect_equal(as.character(res$dataOrigin[[1L]]), tf)
})

# ---- empty spectra (no peaks) ------------------------------------------------

test_that("read_mgf_opti silently skips spectra with no fragment peaks", {
  # Mix of spectra: one with peaks, one empty, one with peaks
  tf <- local_test_mgf(c(
    minimal_block(
      title = "Spectrum_1_with_peaks",
      peaks = c("100 10", "101 20")
    ),
    # Empty spectrum: only headers, no peak lines
    format_mgf_block(
      title = "id:6, rt:89.22, mz:85.0293, energy:nan, sample_id:61, scan_id:1306",
      pepmass = "85.0293",
      charge = NULL,
      mslevel = "2",
      extra_headers = c("FEATURE_ID=7", "RTINSECONDS=89.22"),
      peaks = character(0)
    ),
    minimal_block(
      title = "Spectrum_3_with_peaks",
      peaks = c("150 30", "151 40")
    )
  ))

  res <- read_mgf_opti(f = tf)
  # Should have 2 spectra (empty one skipped), not 3
  expect_equal(nrow(res), 2L)

  # Verify the two remaining spectra have correct data
  expect_equal(as.numeric(unlist(res$mz[[1L]])), c(100, 101))
  expect_equal(as.numeric(unlist(res$mz[[2L]])), c(150, 151))
})

test_that("read_mgf_opti returns an empty DataFrame when all spectra are empty", {
  tf <- local_test_mgf(c(
    format_mgf_block(
      title = "Empty1",
      pepmass = "101.0",
      charge = NULL,
      mslevel = "2",
      peaks = character(0)
    ),
    format_mgf_block(
      title = "Empty2",
      pepmass = "202.0",
      charge = NULL,
      mslevel = "2",
      peaks = character(0)
    )
  ))

  res <- read_mgf_opti(f = tf)
  expect_s4_class(res, "DataFrame")
  expect_equal(nrow(res), 0L)
  expect_true(all(
    c("mz", "intensity", "msLevel", "dataOrigin") %in% colnames(res)
  ))
})

test_that("read_mgf_opti handles tabs, extra peak columns, comments, and duplicate keys", {
  tf <- local_test_mgf(list(
    c(
      "  BEGIN IONS  ",
      "# comment line inside block",
      "TITLE=FirstTitle",
      "TITLE=DuplicateTitleShouldBeIgnored",
      "PEPMASS=150.123\t987.6",
      "CHARGE=1-",
      "",
      "120.5\t40.0",
      "80.2   15.5   extra_annotation",
      "END IONS"
    )
  ))

  res <- read_mgf_opti(f = tf)
  expect_equal(nrow(res), 1L)
  expect_equal(as.character(res$TITLE[[1L]]), "FirstTitle")
  expect_equal(as.numeric(res$precursorMz[[1L]]), 150.123)
  expect_equal(as.numeric(res$precursorIntensity[[1L]]), 987.6)
  expect_equal(as.integer(res$precursorCharge[[1L]]), -1L)
  expect_equal(as.numeric(unlist(res$mz[[1L]])), c(80.2, 120.5))
  expect_equal(as.numeric(unlist(res$intensity[[1L]])), c(15.5, 40.0))
})

test_that("read_mgf_metadata parses fields without peaks and keeps first duplicate key", {
  tf <- local_test_mgf(list(
    c(
      "BEGIN IONS",
      "  title = SpecA  ",
      "TITLE = SpecA_dup",
      "PEPMASS=100.0",
      "EMPTY_KEY=",
      "END IONS"
    ),
    c(
      "BEGIN IONS",
      "TITLE=SpecB",
      "RTINSECONDS=42.5",
      "100.0 50.0",
      "END IONS"
    )
  ))

  meta <- read_mgf_metadata(tf)
  expect_equal(nrow(meta), 2L)
  expect_equal(meta$TITLE, c("SpecA", "SpecB"))
  expect_equal(meta$PEPMASS, c("100.0", NA_character_))
  expect_equal(meta$EMPTY_KEY, c("", NA_character_))
  expect_equal(meta$RTINSECONDS, c(NA_character_, "42.5"))

  # Edge cases for read_mgf_opti and read_mgf_metadata
  expect_error(read_mgf_opti(tf, msLevel = 0L), "positive integer")
  expect_error(
    read_mgf_metadata(tempfile(fileext = ".mgf")),
    "MGF file not found"
  )

  tf_comment_only <- local_test_mgf(list(c(
    "BEGIN IONS",
    "# comment",
    "END IONS"
  )))
  expect_equal(nrow(read_mgf_opti(tf_comment_only)), 0L)
  expect_equal(nrow(read_mgf_metadata(tf_comment_only)), 0L)

  tf_bad_peaks <- local_test_mgf(list(c("BEGIN IONS", "100.0", "END IONS")))
  expect_equal(nrow(read_mgf_opti(tf_bad_peaks)), 0L)

  tf_no_desc <- local_test_mgf(list(
    c("BEGIN IONS", "bad_peak_line", "100.0 50.0", "END IONS")
  ))
  res_no_desc <- read_mgf_opti(tf_no_desc)
  expect_equal(nrow(res_no_desc), 1L)
  expect_true(is.na(res_no_desc$precursorMz[[1L]]))

  tf_pm_extra <- local_test_mgf(list(
    c("BEGIN IONS", "PEPMASS=150.0 200.0 2", "100.0 50.0", "END IONS")
  ))
  res_pm_extra <- read_mgf_opti(tf_pm_extra)
  expect_equal(res_pm_extra$precursorMz[[1L]], 150.0)
  expect_equal(res_pm_extra$precursorIntensity[[1L]], 200.0)
})

test_that("read_mgf_opti aborts on a block without END IONS", {
  tf <- withr::local_tempfile(fileext = ".mgf")
  writeLines(
    c(
      "BEGIN IONS",
      "FEATURE_ID=1",
      "PEPMASS=100",
      "50 10",
      "BEGIN IONS",
      "FEATURE_ID=2",
      "PEPMASS=200",
      "60 20",
      "END IONS"
    ),
    tf
  )
  expect_error(
    read_mgf_opti(tf),
    "unbalanced BEGIN IONS",
    class = "tima_validation_error"
  )
})

test_that("parse_mgf_peaks_wrapper handles edge tokens, long numbers, stable sort, and range validation", {
  na_res <- expect_no_warning(
    parse_mgf_peaks_wrapper(
      pk_lines = c("NA 100"),
      pk_blocks = 1L,
      n_blocks = 1L
    )
  )
  expect_identical(na_res[[2L]][[1L]], NA_real_)
  expect_identical(na_res[[3L]][[1L]], 100)

  expect_warning(
    na1_res <- parse_mgf_peaks_wrapper(
      pk_lines = c("NA1 100"),
      pk_blocks = 1L,
      n_blocks = 1L
    ),
    "NAs introduced by coercion"
  )
  expect_identical(na1_res[[2L]][[1L]], NA_real_)

  long_tok <- paste0("100.", strrep("0", 123L), "5")
  expect_identical(nchar(long_tok), 128L)
  long_res <- expect_no_warning(
    parse_mgf_peaks_wrapper(
      pk_lines = paste(long_tok, "50"),
      pk_blocks = 1L,
      n_blocks = 1L
    )
  )
  expect_equal(long_res[[2L]][[1L]], 100, tolerance = 1e-12)
  expect_identical(long_res[[3L]][[1L]], 50)

  expect_warning(
    trail_res <- parse_mgf_peaks_wrapper(
      pk_lines = c("100abc 50"),
      pk_blocks = 1L,
      n_blocks = 1L
    ),
    "NAs introduced by coercion"
  )
  expect_identical(trail_res[[2L]][[1L]], NA_real_)

  stable_res <- parse_mgf_peaks_wrapper(
    pk_lines = c("200 10", "100 1", "100 2"),
    pk_blocks = c(1L, 1L, 1L),
    n_blocks = 1L
  )
  expect_identical(stable_res[[2L]][[1L]], c(100, 100, 200))
  expect_identical(stable_res[[3L]][[1L]], c(1, 2, 10))

  na_sort_res <- expect_no_warning(
    parse_mgf_peaks_wrapper(
      pk_lines = c("NA 99", "200 10", "100 5"),
      pk_blocks = c(1L, 1L, 1L),
      n_blocks = 1L
    )
  )
  expect_identical(na_sort_res[[2L]][[1L]], c(100, 200, NA_real_))
  expect_identical(na_sort_res[[3L]][[1L]], c(5, 10, 99))

  expect_null(
    parse_mgf_peaks_wrapper(
      pk_lines = character(0),
      pk_blocks = integer(0),
      n_blocks = 1L
    )
  )
  expect_null(
    parse_mgf_peaks_wrapper(
      pk_lines = "100 50",
      pk_blocks = 1L,
      n_blocks = 0L
    )
  )

  single_tok <- parse_mgf_peaks_wrapper(
    pk_lines = c("100", "200 50"),
    pk_blocks = c(1L, 1L),
    n_blocks = 1L
  )
  expect_identical(single_tok[[2L]][[1L]], 200)
  expect_identical(single_tok[[3L]][[1L]], 50)

  expect_error(
    parse_mgf_peaks_wrapper(pk_lines = "100 50", pk_blocks = 0L, n_blocks = 1L),
    "out of valid block range"
  )
  expect_error(
    parse_mgf_peaks_wrapper(pk_lines = "100 50", pk_blocks = 2L, n_blocks = 1L),
    "out of valid block range"
  )
})
