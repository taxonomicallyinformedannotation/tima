# Test Suite: coerce_utils ----

library(testthat)

test_that(".parse_numeric_vector handles fast paths, sentinels, and malformed inputs", {
  expect_identical(.parse_numeric_vector(character(0)), numeric(0))
  expect_identical(
    .parse_numeric_vector(c(1L, 2L, NA_integer_)),
    c(1, 2, NA_real_)
  )
  expect_identical(.parse_numeric_vector(c(TRUE, FALSE, NA)), c(1, 0, NA_real_))
  expect_identical(
    .parse_numeric_vector(c(1.5, NaN, Inf, -Inf)),
    c(1.5, NaN, Inf, -Inf)
  )

  vals <- c(
    " 1.25 ",
    "-3e-4",
    ".5",
    "10.",
    "Inf",
    "-Inf",
    "NaN",
    "",
    "NA",
    "null",
    "NULL",
    "ND",
    "N/A",
    "not_a_number",
    " 1.25 "
  )
  expect_no_warning(
    res <- .parse_numeric_vector(vals)
  )
  expect_identical(
    res,
    c(
      1.25,
      -3e-4,
      0.5,
      10,
      Inf,
      -Inf,
      NaN,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      1.25
    )
  )

  expect_warning(
    res_warn <- .parse_numeric_vector(
      c("1.0", "bad_val", "NA"),
      warn_invalid = TRUE,
      context = "test_col"
    ),
    "Invalid numeric value\\(s\\) in test_col: bad_val"
  )
  expect_identical(res_warn, c(1.0, NA_real_, NA_real_))
})

test_that(".parse_integer_vector handles integer/numeric inputs, overflow, and malformed text", {
  expect_identical(.parse_integer_vector(character(0)), integer(0))
  expect_identical(
    .parse_integer_vector(c(1L, NA_integer_)),
    c(1L, NA_integer_)
  )
  expect_identical(
    .parse_integer_vector(c(TRUE, FALSE, NA)),
    c(1L, 0L, NA_integer_)
  )

  expect_no_warning(
    num_res <- .parse_integer_vector(c(1.0, 2.5, Inf, NA_real_, 1e12))
  )
  expect_identical(
    num_res,
    c(1L, NA_integer_, NA_integer_, NA_integer_, NA_integer_)
  )

  expect_warning(
    .parse_integer_vector(
      c(1.0, 2.5),
      warn_invalid = TRUE,
      context = "num_col"
    ),
    "Invalid integer value\\(s\\) in num_col: 2.5"
  )

  chr_vals <- c(
    " 42 ",
    "-7",
    "+0",
    "",
    "NA",
    "ND",
    "3.14",
    "9999999999999",
    "abc"
  )
  expect_no_warning(
    chr_res <- .parse_integer_vector(chr_vals)
  )
  expect_identical(
    chr_res,
    c(
      42L,
      -7L,
      0L,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_,
      NA_integer_
    )
  )

  expect_warning(
    .parse_integer_vector(
      c("5", "abc", "9999999999999"),
      warn_invalid = TRUE,
      context = "chr_col"
    ),
    "Invalid integer value\\(s\\) in chr_col: abc, 9999999999999"
  )

  expect_warning(
    .parse_numeric_vector("abc", warn_invalid = TRUE, context = NULL),
    "^Invalid numeric value\\(s\\): abc$"
  )
  expect_warning(
    .parse_integer_vector(1.5, warn_invalid = TRUE, context = NULL),
    "^Invalid integer value\\(s\\): 1\\.5$"
  )
  expect_warning(
    .parse_integer_vector("abc", warn_invalid = TRUE, context = ""),
    "^Invalid integer value\\(s\\): abc$"
  )
})

test_that(".fast_match matches base::match semantics across vectors, NAs, and factors", {
  expect_identical(
    .fast_match(c("a", "b", "c"), c("b", "a")),
    c(2L, 1L, NA_integer_)
  )
  expect_identical(
    .fast_match(c("a", NA_character_, "b"), c("b", NA_character_)),
    match(c("a", NA_character_, "b"), c("b", NA_character_))
  )
  expect_identical(
    .fast_match(c(1L, NA_integer_, 2L), c(2L, 1L)),
    c(2L, NA_integer_, 1L)
  )
  fx <- factor(c("b", "a", "c"))
  ft <- factor(c("a", "b"))
  expect_identical(.fast_match(fx, ft), match(fx, ft))
  expect_identical(.fast_match(c("a", "b"), ft), match(c("a", "b"), ft))
})

test_that("coerce_utils helpers enforce exact int max, NA sentinel non-warnings, duplicates, and empty context", {
  expect_no_warning(
    expect_identical(
      .parse_numeric_vector(c("1.5", NA_character_), warn_invalid = TRUE),
      c(1.5, NA_real_)
    )
  )
  expect_no_warning(
    expect_identical(
      .parse_integer_vector(c("1", NA_character_), warn_invalid = TRUE),
      c(1L, NA_integer_)
    )
  )
  expect_no_warning(
    expect_identical(
      .parse_integer_vector(c(1.0, 2.0), warn_invalid = TRUE),
      c(1L, 2L)
    )
  )

  max_i <- .Machine$integer.max
  expect_identical(
    .parse_integer_vector(c(as.double(max_i), -as.double(max_i))),
    c(max_i, -max_i)
  )
  expect_identical(
    .parse_integer_vector(c(as.character(max_i), paste0("-", max_i))),
    c(max_i, -max_i)
  )
  expect_identical(
    .parse_integer_vector(c("1", "1", "2")),
    c(1L, 1L, 2L)
  )

  expect_warning(
    .parse_numeric_vector("bad", warn_invalid = TRUE, context = ""),
    "^Invalid numeric value\\(s\\): bad$"
  )
  expect_warning(
    .parse_integer_vector(1.5, warn_invalid = TRUE, context = ""),
    "^Invalid integer value\\(s\\): 1\\.5$"
  )
})

test_that(".is_intensity_covariance_edge returns empty logical for NULL and empty tables", {
  expect_identical(.is_intensity_covariance_edge(NULL), logical(0L))
  expect_identical(.is_intensity_covariance_edge(data.frame()), logical(0L))
})
