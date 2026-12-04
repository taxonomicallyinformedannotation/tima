# Test Suite: extract_spectra ----

library(testthat)

test_that("extract_spectra validates input is Spectra object", {
  expect_error(
    extract_spectra(object = data.frame()),
    "input must be a Spectra object",
    class = "tima_validation_error"
  )

  expect_error(
    extract_spectra(object = list()),
    "input must be a Spectra object",
    class = "tima_validation_error"
  )

  expect_error(
    extract_spectra(object = NULL),
    "input must be a Spectra object",
    class = "tima_validation_error"
  )
})

test_that("extract_spectra handles empty Spectra object", {
  spectra <- Spectra::Spectra()

  result <- extract_spectra(object = spectra)

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0)
  expect_true("mz" %in% names(result))
  expect_true("intensity" %in% names(result))
})

test_that("extract_spectra extracts basic spectra metadata", {
  df <- data.frame(
    msLevel = 2L,
    precursorMz = c(100.0, 200.0),
    rtime = c(10.5, 20.3)
  )
  spectra <- Spectra::Spectra(object = df)

  result <- extract_spectra(object = spectra)

  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 2)
  expect_true("msLevel" %in% names(result) || "ms_level" %in% names(result))
})

test_that("extract_spectra extracts peak data (mz and intensity)", {
  # Create spectra with peak data
  df <- data.frame(
    msLevel = 2L,
    precursorMz = 100.0
  )

  # Add peak data
  peak_data <- list(
    matrix(c(50.0, 75.0, 100.0, 10, 20, 30), ncol = 2)
  )

  spectra <- Spectra::Spectra(object = df)
  spectra@backend@peaksData <- peak_data

  result <- extract_spectra(object = spectra)

  expect_true("mz" %in% names(result))
  expect_true("intensity" %in% names(result))
  expect_type(result$mz, "list")
  expect_type(result$intensity, "list")

  # Check extracted peak data
  expect_equal(result$mz[[1L]], c(50.0, 75.0, 100.0))
  expect_equal(result$intensity[[1L]], c(10, 20, 30))
})

test_that("extract_spectra handles spectra with no peaks", {
  df <- data.frame(
    msLevel = 1L,
    precursorMz = 100.0
  )

  spectra <- Spectra::Spectra(object = df)
  # Empty peak data
  spectra@backend@peaksData <- list(matrix(numeric(0), ncol = 2))

  result <- extract_spectra(object = spectra)

  expect_equal(length(result$mz[[1L]]), 0)
  expect_equal(length(result$intensity[[1L]]), 0)
})

test_that("extract_spectra harmonizes column names", {
  df <- data.frame(
    msLevel = 2L,
    PrecursorMZ = 100.0, # Non-standard name
    precursorIntensity = 1000.0
  )

  spectra <- Spectra::Spectra(object = df)
  result <- extract_spectra(object = spectra)

  # Check harmonized names appear
  expect_true(
    "precursorMz" %in% names(result) || "PrecursorMZ" %in% names(result)
  )
})

test_that("extract_spectra converts column types correctly", {
  df <- data.frame(
    msLevel = 2L,
    precursorMz = 100.0,
    spectrum_id = "CCMSLIB00000001",
    predicted = "TRUE" # Should be logical
  )

  spectra <- Spectra::Spectra(object = df)
  result <- extract_spectra(object = spectra)

  # Library identifiers such as GNPS CCMSLIB accessions are not integers
  expect_identical(result$spectrum_id, "CCMSLIB00000001")

  # predicted should be converted to logical
  if ("predicted" %in% names(result)) {
    expect_type(result$predicted, "logical")
  }
})

test_that("extract_spectra handles multiple spectra", {
  df <- data.frame(
    msLevel = c(1L, 2L, 2L),
    precursorMz = c(100.0, 200.0, 300.0),
    rtime = c(10, 20, 30)
  )

  spectra <- Spectra::Spectra(object = df)

  # Add peak data for all spectra
  peak_data <- list(
    matrix(c(50, 10), ncol = 2),
    matrix(c(100, 20), ncol = 2),
    matrix(c(150, 30), ncol = 2)
  )
  spectra@backend@peaksData <- peak_data

  result <- extract_spectra(object = spectra)

  expect_equal(nrow(result), 3)
  expect_equal(length(result$mz), 3)
  expect_equal(length(result$intensity), 3)
})

test_that("extract_spectra handles malformed peak data gracefully", {
  df <- data.frame(
    msLevel = 2L,
    precursorMz = 100.0
  )

  spectra <- Spectra::Spectra(object = df)

  # Malformed peak data (not a matrix)
  spectra@backend@peaksData <- list(numeric(0))

  result <- extract_spectra(object = spectra)

  expect_equal(length(result$mz[[1L]]), 0)
  expect_equal(length(result$intensity[[1L]]), 0)
})

test_that("extract_spectra preserves all original columns", {
  df <- data.frame(
    msLevel = 2L,
    precursorMz = 100.0,
    rtime = 10.5,
    compound_id = "COMP001",
    polarity = 1L
  )

  spectra <- Spectra::Spectra(object = df)
  result <- extract_spectra(object = spectra)

  # All original columns should be present (possibly renamed)
  expect_true(ncol(result) >= ncol(df))
})

test_that("extract_spectra drops pre-existing target columns when harmonizing source columns", {
  df <- data.frame(
    ms_level = 1L,
    msLevel = 2L,
    precursor_intensity = 10.0,
    precursorIntensity = 999.0,
    precursorMz = 100.0,
    PrecursorMZ = "250.5",
    stringsAsFactors = FALSE
  )

  spectra <- Spectra::Spectra(object = df)
  result <- extract_spectra(object = spectra)

  expect_equal(result$ms_level, 2L)
  expect_equal(result$precursor_intensity, 999.0)
  expect_equal(result$precursorMz, 250.5)
  expect_false(any(
    c("msLevel", "precursorIntensity", "PrecursorMZ") %in% names(result)
  ))
})

test_that("extract_spectra coerces non-character spectrum_id to character", {
  df <- S4Vectors::DataFrame(
    msLevel = 2L,
    precursorMz = 200.0,
    spectrum_id = 42L
  )
  df$mz <- IRanges::NumericList(c(100, 200))
  df$intensity <- IRanges::NumericList(c(10, 20))

  sp <- Spectra::Spectra(object = df)
  res <- extract_spectra(object = sp)
  expect_type(res$spectrum_id, "character")
  expect_identical(res$spectrum_id, "42")
})
