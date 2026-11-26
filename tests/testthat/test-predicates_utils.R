test_that("is_single_string validates correctly", {
  # Valid cases
  expect_true(is_single_string("hello"))
  expect_true(is_single_string("path/to/file.txt"))
  expect_true(is_single_string(""))

  # Invalid cases - wrong type
  expect_false(is_single_string(123))
  expect_false(is_single_string(TRUE))
  expect_false(is_single_string(NULL))
  expect_false(is_single_string(list("a")))

  # Invalid cases - wrong length
  expect_false(is_single_string(c("a", "b")))
  expect_false(is_single_string(character(0)))

  # Invalid cases - NA
  expect_false(is_single_string(NA_character_))
  expect_false(is_single_string(NA))
})

test_that("all_single_strings works on lists", {
  # All valid
  valid_list <- list(
    file1 = "path1.txt",
    file2 = "path2.txt",
    file3 = "path3.txt"
  )
  result <- all_single_strings(valid_list)
  expect_true(all(result))
  expect_named(result, c("file1", "file2", "file3"))

  # Mixed valid/invalid
  mixed_list <- list(
    valid = "path.txt",
    invalid_vec = c("a", "b"),
    invalid_num = 123,
    invalid_na = NA_character_
  )
  result <- all_single_strings(mixed_list)
  expect_true(result["valid"])
  expect_false(result["invalid_vec"])
  expect_false(result["invalid_num"])
  expect_false(result["invalid_na"])

  # Empty list
  result <- all_single_strings(list())
  expect_length(result, 0)
})

test_that("validate_all_single_strings stops on invalid input", {
  # Should not error on valid input
  valid <- list(file1 = "path1.txt", file2 = "path2.txt")
  expect_silent(validate_all_single_strings(valid))
  expect_invisible(validate_all_single_strings(valid))

  # Should error on invalid input with informative message
  invalid <- list(file1 = c("a", "b"), file2 = 123)
  expect_error(
    validate_all_single_strings(invalid),
    "must be single character strings",
    class = "tima_validation_error"
  )
  expect_error(
    validate_all_single_strings(invalid),
    "file1, file2",
    class = "tima_validation_error"
  )

  # Should error with custom prefix
  expect_error(
    validate_all_single_strings(invalid, "Custom prefix"),
    "Custom prefix",
    class = "tima_validation_error"
  )

  # Should error on non-list input
  expect_error(
    validate_all_single_strings("not a list"),
    "must be a named list",
    class = "tima_validation_error"
  )

  # Should error on unnamed list
  expect_error(
    validate_all_single_strings(list("a", "b")),
    "must be a named list",
    class = "tima_validation_error"
  )
})

test_that("is_single_string edge cases", {
  # Factor is not character
  expect_false(is_single_string(factor("text")))

  # List with single element is not character vector
  expect_false(is_single_string(list("text")))

  # Whitespace is still valid
  expect_true(is_single_string("   "))
  expect_true(is_single_string("\n"))
  expect_true(is_single_string("\t"))
})

test_that("validate_all_single_strings edge cases", {
  # Single element list - valid
  single <- list(only = "path.txt")
  expect_silent(validate_all_single_strings(single))

  # List with empty string - valid
  empty_str <- list(file = "")
  expect_silent(validate_all_single_strings(empty_str))

  # List with NULL - invalid
  null_val <- list(file = NULL)
  expect_error(
    validate_all_single_strings(null_val),
    "must be single character strings",
    class = "tima_validation_error"
  )
})

test_that("validate_all_with_predicate rejects unnamed inputs", {
  expect_error(
    validate_all_with_predicate("not a list", is_single_string),
    "must be a named list",
    class = "tima_validation_error"
  )
})
