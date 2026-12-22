# Test Suite: get_path ----

library(testthat)

test_that("get_path validates input", {
  expect_error(
    get_path(""),
    class = "tima_error"
  )
})

test_that("get_path returns existing base path as-is", {
  p <- temp_test_path("get_path_as_is.tsv")
  writeLines("ok", p)

  expect_identical(get_path(p), p)
})

test_that("get_path resolves by removing inst prefix without corrupting substrings", {
  root <- temp_test_dir("get_path_without_inst")
  base_path <- file.path(root, "inst", "params", "default.yaml")
  resolved <- file.path(root, "params", "default.yaml")
  dir.create(dirname(resolved), recursive = TRUE, showWarnings = FALSE)
  writeLines("a: 1", resolved)

  expect_identical(get_path(base_path), resolved)

  install_dir <- file.path(root, "install_cache")
  nested_base <- file.path(install_dir, "inst", "params", "nested.yaml")
  nested_resolved <- file.path(install_dir, "params", "nested.yaml")
  dir.create(dirname(nested_resolved), recursive = TRUE, showWarnings = FALSE)
  writeLines("b: 2", nested_resolved)

  expect_identical(get_path(nested_base), nested_resolved)
})

test_that("get_path resolves against installed package directory", {
  pkg_dir <- system.file(package = "tima")
  skip_if(
    pkg_dir == "",
    "Installed package path unavailable in this test context"
  )

  withr::local_dir(temp_test_dir("get_path_pkg_dir"))
  expected <- file.path(pkg_dir, "paths.yaml")
  skip_if_not(
    file.exists(expected),
    "paths.yaml not available in installed package path"
  )

  expect_identical(get_path("inst/paths.yaml"), expected)
})

test_that("get_path Try 3 resolves bare inst and nested inst prefixes against installed package", {
  pkg_dir <- system.file(package = "tima")
  skip_if(
    pkg_dir == "",
    "Installed package path unavailable in this test context"
  )

  withr::local_dir(temp_test_dir("get_path_pkg_try3"))
  expect_identical(get_path("inst"), pkg_dir)
  expect_identical(get_path("prefix/inst"), pkg_dir)
  expected_yaml <- file.path(pkg_dir, "paths.yaml")
  expect_identical(get_path("prefix/inst/paths.yaml"), expected_yaml)
  expect_identical(get_path("inst/paths.yaml"), expected_yaml)
})
