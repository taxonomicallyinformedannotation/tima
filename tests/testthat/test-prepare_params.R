# Test Suite: prepare_params & get_params ----

library(testthat)

stage_installed_params <- function() {
  params_root <- system.file("params", package = "tima")
  skip_if(!nzchar(params_root), "Installed params directory not available")

  src_files <- list.files(params_root, recursive = TRUE, full.names = TRUE)
  rel_files <- list.files(params_root, recursive = TRUE, full.names = FALSE)
  dst_files <- file.path("params", rel_files)

  for (dst in unique(dirname(dst_files))) {
    dir.create(dst, recursive = TRUE, showWarnings = FALSE)
  }
  ok <- file.copy(from = src_files, to = dst_files, overwrite = TRUE)
  stopifnot(all(ok))
}

test_that("prepare_params returns YAML export paths in a temp project", {
  withr::local_dir(new = temp_test_dir("prepare_params_integration"))
  stage_installed_params()

  paths <- prepare_params()
  expect_type(paths, "character")
  expect_true(length(paths) > 0L)
  expect_true(all(file.exists(paths)))
})

test_that("prepare_params validates list inputs", {
  withr::local_dir(new = temp_test_dir("prepare_params_validate"))
  stage_installed_params()

  expect_error(
    prepare_params(params_small = "bad"),
    "In index: 1\\.|invalid for atomic vectors"
  )
  expect_error(
    prepare_params(params_advanced = "bad"),
    "In index: 1\\.|invalid for atomic vectors"
  )
})

test_that("get_params rejects missing or invalid step values", {
  expect_error(
    get_params(NULL),
    "must be provided",
    class = "tima_validation_error"
  )
  expect_error(
    get_params(""),
    "must be provided",
    class = "tima_validation_error"
  )
  expect_error(
    get_params(NA_character_),
    "must be provided",
    class = "tima_validation_error"
  )
  expect_error(
    get_params(c("a", "b")),
    "single character",
    class = "tima_validation_error"
  )
})

test_that("prepare_params accepts explicit fixture lists", {
  withr::local_dir(new = temp_test_dir("prepare_params_manual"))
  stage_installed_params()

  ps <- get_params(step = "prepare_params")
  pa <- get_params(step = "prepare_params_advanced")
  expect_silent(prepare_params(
    params_small = ps,
    params_advanced = pa
  ))

  ps_empty_tax <- ps
  ps_empty_tax$organisms$taxon <- ""
  expect_silent(prepare_params(
    params_small = ps_empty_tax,
    params_advanced = pa
  ))

  ps_tax <- ps
  ps_tax$organisms$taxon <- "Homo sapiens"
  expect_silent(prepare_params(
    params_small = ps_tax,
    params_advanced = pa,
    step = "annotate_masses"
  ))
})

test_that("prepare_params copies the correlation p-value into annotate_masses", {
  withr::local_dir(new = temp_test_dir("prepare_params_correlation"))
  stage_installed_params()

  adv <- get_params(step = "prepare_params_advanced")
  adv$ms$tolerances$correlation$p_value <- 0.01
  paths <- prepare_params(params_advanced = adv)
  am <- yaml::read_yaml(paths[grepl("annotate_masses", paths)][[1L]])
  expect_identical(am$ms$tolerances$correlation$p_value, 0.01)
  expect_null(am$ms$tolerances$intensity)
})

test_that("prepare_params copies the edge thresholds into create_edges_spectra", {
  withr::local_dir(new = temp_test_dir("prepare_params_edge_thresholds"))
  stage_installed_params()

  adv <- get_params(step = "prepare_params_advanced")
  adv$similarities$thresholds$edges <- 0.7
  adv$similarities$thresholds$matched_peaks <- 6L
  paths <- prepare_params(params_advanced = adv)
  ce <- yaml::read_yaml(paths[grepl("create_edges_spectra", paths)][[1L]])
  expect_identical(ce$similarities$thresholds$edges, 0.7)
  expect_identical(ce$similarities$thresholds$matched_peaks, 6L)
})

test_that("prepare_params propagates spectral_fusion and use_zodiac to weight_annotations", {
  withr::local_dir(new = temp_test_dir("prepare_params_fusion_zodiac"))
  stage_installed_params()

  adv <- get_params(step = "prepare_params_advanced")
  adv$options$spectral_fusion <- "corroborated"
  adv$options$use_zodiac <- TRUE
  paths <- prepare_params(params_advanced = adv)
  wa <- yaml::read_yaml(paths[grepl("weight_annotations", paths)][[1L]])
  expect_identical(wa$options$spectral_fusion, "corroborated")
  expect_true(isTRUE(wa$options$use_zodiac))
})
