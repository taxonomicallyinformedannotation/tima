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
