# Test Suite: replace_id ----

library(testthat)

test_that("replace_id handles different input combinations", {
  # Empty GNPS ID falls back to user_filename
  result1 <- replace_id(
    x = "example/123456_features.tsv",
    user_gnps = "",
    user_filename = "Foo"
  )
  expect_identical(result1, "example/Foo_features.tsv")

  # Custom GNPS ID takes precedence over user_filename
  result2 <- replace_id(
    x = "example/123456_features.tsv",
    user_gnps = "custom_gnps",
    user_filename = "Foo"
  )
  expect_identical(result2, "example/custom_gnps_features.tsv")

  # Default example GNPS ID does not override custom user_filename
  result3 <- replace_id(
    x = "example/123456_features.tsv",
    user_gnps = get_default_paths()$gnps$example,
    user_filename = "Foo"
  )
  expect_identical(result3, "example/Foo_features.tsv")

  # Default example GNPS ID resolves to "example" when filename is also example or NULL
  expect_identical(
    replace_id(
      x = "example/123456_features.tsv",
      user_gnps = get_default_paths()$gnps$example,
      user_filename = "example"
    ),
    "example/example_features.tsv"
  )
  expect_identical(
    replace_id(
      x = "example/123456_features.tsv",
      user_gnps = get_default_paths()$gnps$example,
      user_filename = NULL
    ),
    "example/example_features.tsv"
  )
})

test_that("replace_id handles length-0, non-scalar inputs, and default get_params resolution", {
  expect_identical(
    replace_id(
      x = "example/123456_features.tsv",
      user_gnps = character(0),
      user_filename = "Foo"
    ),
    "example/Foo_features.tsv"
  )
  expect_identical(
    replace_id(
      x = "123456_features.tsv",
      user_gnps = NULL,
      user_filename = "Foo"
    ),
    "Foo_features.tsv"
  )
  expect_identical(
    replace_id(
      x = "example/123456_features.tsv",
      user_gnps = get_default_paths()$gnps$example,
      user_filename = c("A", "B")
    ),
    "example/example_features.tsv"
  )
  expect_identical(
    replace_id(
      x = "example/123456_features.tsv",
      user_gnps = get_default_paths()$gnps$example,
      user_filename = character(0)
    ),
    "example/example_features.tsv"
  )

  with_mocked_bindings(
    get_params = function(step, ...) {
      list(
        gnps = list(id = "mock_gnps"),
        files = list(pattern = "mock_pat")
      )
    },
    expect_identical(
      replace_id(x = "example/123456_features.tsv"),
      "example/mock_gnps_features.tsv"
    )
  )

  with_mocked_bindings(
    get_params = function(step, ...) {
      list(
        gnps = list(id = NULL),
        files = list(pattern = "mock_pat")
      )
    },
    expect_identical(
      replace_id(x = "example/123456_features.tsv"),
      "example/mock_pat_features.tsv"
    )
  )
})

test_that("replace_id only replaces an ID that is there and still to be replaced", {
  saved <- replace_id(
    x = "a/example_results.tsv",
    user_gnps = NULL,
    user_filename = "my_project"
  )
  expect_identical(saved, "a/my_project_results.tsv")
  # Paths saved by the app are read again by `prepare_params()`
  expect_identical(
    replace_id(x = saved, user_gnps = NULL, user_filename = "my_project"),
    saved
  )
  expect_identical(
    replace_id(x = "a/results.tsv", user_gnps = NULL, user_filename = "Foo"),
    "a/results.tsv"
  )
})
