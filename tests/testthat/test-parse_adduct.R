# Test Suite: parse_adduct ----

library(testthat)

## Setup ----

# Known adduct patterns and their expected outputs
ADDUCT_TEST_CASES <- list(
  list(
    adduct = "[M+H]+",
    n_mer = 1,
    n_iso = 0,
    n_charges = 1,
    charge = 1,
    description = "Simple protonation"
  ),
  list(
    adduct = "[M-H]-",
    n_mer = 1,
    n_iso = 0,
    n_charges = 1,
    charge = -1,
    description = "Simple deprotonation"
  ),
  list(
    adduct = "[M+Na]+",
    n_mer = 1,
    n_iso = 0,
    n_charges = 1,
    charge = 1,
    description = "Sodium adduct"
  ),
  list(
    adduct = "[2M+H]+",
    n_mer = 2,
    n_iso = 0,
    n_charges = 1,
    charge = 1,
    description = "Dimer"
  ),
  list(
    adduct = "[M+1+H]+",
    n_mer = 1,
    n_iso = 1,
    n_charges = 1,
    charge = 1,
    description = "M+1 isotopologue"
  ),
  list(
    adduct = "[M1+H]+",
    n_mer = 1,
    n_iso = 1,
    n_charges = 1,
    charge = 1,
    description = "M1 isotopologue (alternative notation)"
  ),
  list(
    adduct = "[M+2+H]+",
    n_mer = 1,
    n_iso = 2,
    n_charges = 1,
    charge = 1,
    description = "M+2 isotopologue"
  ),
  list(
    adduct = "[2M+1+Na]+",
    n_mer = 2,
    n_iso = 1,
    n_charges = 1,
    charge = 1,
    description = "Dimer with M+1 isotopologue"
  ),
  list(
    adduct = "[M+2H]2+",
    n_mer = 1,
    n_iso = 0,
    n_charges = 2,
    charge = 1,
    description = "Doubly charged"
  )
)

## Input Validation Tests ----

test_that("parse_adduct handles NULL input", {
  result <- parse_adduct(NULL)

  expect_type(result, "double")
  expect_named(
    result,
    c("n_mer", "n_iso", "los_add_clu", "n_charges", "charge")
  )
  expect_equal(sum(result), 0) # All zeros
})

test_that("parse_adduct handles NA input", {
  result <- parse_adduct(NA)
  expect_equal(sum(result), 0)

  result <- parse_adduct(NA_character_)
  expect_equal(sum(result), 0)
})

test_that("parse_adduct handles empty string", {
  result <- parse_adduct("")
  expect_equal(sum(result), 0)
})

test_that("parse_adduct handles whitespace-only string", {
  result <- parse_adduct("   ")
  expect_equal(sum(result), 0)
})

test_that("parse_adduct handles missing argument", {
  result <- parse_adduct()
  expect_equal(sum(result), 0)
})

test_that("parse_adduct handles invalid types", {
  expect_warning(
    parse_adduct(123),
    class = "warning"
  )
  result <- suppressWarnings(parse_adduct(123))
  expect_equal(sum(result), 0)
})

test_that("parse_adduct handles vector input", {
  result <- parse_adduct(c("[M+H]+", "[M+Na]+"))
  expect_equal(sum(result), 0)
})

## Basic Adduct Parsing Tests ----

test_that("parse_adduct parses [M+H]+ correctly", {
  result <- parse_adduct("[M+H]+")

  expect_named(
    result,
    c("n_mer", "n_iso", "los_add_clu", "n_charges", "charge")
  )
  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_iso"]], 0)
  expect_equal(result[["n_charges"]], 1)
  expect_equal(result[["charge"]], 1)
  expect_gt(result[["los_add_clu"]], 0) # Mass of H+
})

test_that("parse_adduct parses [M-H]- correctly", {
  result <- parse_adduct("[M-H]-")

  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 1)
  expect_equal(result[["charge"]], -1)
  expect_lt(result[["los_add_clu"]], 0) # Loss of H
})

test_that("parse_adduct parses [M+Na]+ correctly", {
  result <- parse_adduct("[M+Na]+")

  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 1)
  expect_equal(result[["charge"]], 1)
  # Sodium mass ~22.99 Da
  expect_gt(result[["los_add_clu"]], 20)
  expect_lt(result[["los_add_clu"]], 25)
})

test_that("parse_adduct parses [M+K]+ correctly", {
  result <- parse_adduct("[M+K]+")

  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 1)
  # Potassium mass ~38.96 Da
  expect_gt(result[["los_add_clu"]], 35)
  expect_lt(result[["los_add_clu"]], 42)
})

## Complex Adduct Tests ----

test_that("parse_adduct handles dimers [2M+H]+", {
  result <- parse_adduct("[2M+H]+")

  expect_equal(result[["n_mer"]], 2)
  expect_equal(result[["n_iso"]], 0)
  expect_equal(result[["n_charges"]], 1)
})

test_that("parse_adduct handles trimers [3M+Na]+", {
  result <- parse_adduct("[3M+Na]+")

  expect_equal(result[["n_mer"]], 3)
  expect_equal(result[["n_charges"]], 1)
})

test_that("parse_adduct handles double charge [M+2H]2+", {
  result <- parse_adduct("[M+2H]2+")

  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 2)
  expect_equal(result[["charge"]], 1)
})

test_that("parse_adduct handles triple charge [M+3H]3+", {
  result <- parse_adduct("[M+3H]3+")

  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 3)
})

test_that("parse_adduct handles water loss [M+H-H2O]+", {
  result <- parse_adduct("[M+H-H2O]+")

  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 1)
  # Net: +H -H2O = 1.008 - 18.011 = -17.003 Da
  expect_lt(result[["los_add_clu"]], -15)
  expect_gt(result[["los_add_clu"]], -20)
})

test_that("parse_adduct handles ammonia loss [M+H-NH3]+", {
  result <- parse_adduct("[M+H-NH3]+")

  expect_equal(result[["n_mer"]], 1)
  # Net: +H -NH3 = 1.008 - 17.027 = -16.019 Da
  expect_lt(result[["los_add_clu"]], -14)
  expect_gt(result[["los_add_clu"]], -18)
})

test_that("parse_adduct handles isotopes [M+1+H]+", {
  result <- parse_adduct("[M+1+H]+")

  expect_equal(result[["n_iso"]], 1)
  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 1)
})

test_that("parse_adduct handles M+2 isotope [M2+H]+", {
  result <- parse_adduct("[M2+H]+")

  expect_equal(result[["n_iso"]], 2)
})

test_that("parse_adduct handles M+3 isotope [M3+H]+", {
  result <- parse_adduct("[M3+H]+")

  expect_equal(result[["n_iso"]], 3)
  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 1)
})

test_that("parse_adduct handles isotope in negative mode [M1-H]-", {
  result <- parse_adduct("[M1-H]-")

  expect_equal(result[["n_iso"]], 1)
  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 1)
  expect_equal(result[["charge"]], -1)
})

test_that("parse_adduct handles isotope with alternative notation [M+2+Na]+", {
  result <- parse_adduct("[M+2+Na]+")

  expect_equal(result[["n_iso"]], 2)
  expect_equal(result[["n_mer"]], 1)
  # Should have Na mass contribution
  expect_gt(result[["los_add_clu"]], 20)
})

test_that("parse_adduct handles isotope with water loss [M1+H-H2O]+", {
  result <- parse_adduct("[M1+H-H2O]+")

  expect_equal(result[["n_iso"]], 1)
  expect_equal(result[["n_mer"]], 1)
  # Net: +H -H2O = ~-17 Da
  expect_lt(result[["los_add_clu"]], -15)
  expect_gt(result[["los_add_clu"]], -20)
})

test_that("parse_adduct handles trimer with M+1 isotope [3M1+H]+", {
  result <- parse_adduct("[3M1+H]+")

  expect_equal(result[["n_iso"]], 1)
  expect_equal(result[["n_mer"]], 3)
  expect_equal(result[["n_charges"]], 1)
})

test_that("parse_adduct handles isotope with multiple charges [M2+2H]2+", {
  result <- parse_adduct("[M2+2H]2+")

  expect_equal(result[["n_iso"]], 2)
  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 2)
  expect_equal(result[["charge"]], 1)
})

test_that("parse_adduct handles complex isotope notation [2M+1+Na]+", {
  result <- parse_adduct("[2M+1+Na]+")

  expect_equal(result[["n_iso"]], 1)
  expect_equal(result[["n_mer"]], 2)
  expect_equal(result[["n_charges"]], 1)
})

test_that("parse_adduct isotope shift is always positive", {
  # Even if notation suggests negative, isotope shift should be absolute
  result1 <- parse_adduct("[M1+H]+")
  result2 <- parse_adduct("[M+1+H]+")

  expect_equal(result1[["n_iso"]], 1)
  expect_equal(result2[["n_iso"]], 1)
})

test_that("parse_adduct handles M+0 (monoisotopic) explicitly", {
  # M+0 or M0 should be treated same as M (no isotope shift)
  result1 <- parse_adduct("[M+H]+")
  result2 <- parse_adduct("[M0+H]+")

  expect_equal(result1[["n_iso"]], 0)
  expect_equal(result2[["n_iso"]], 0)
})

test_that("parse_adduct distinguishes isotope from multimer", {
  # [2M+H]+ is dimer, not M+2 isotope
  # [M2+H]+ is M+2 isotope
  dimer <- parse_adduct("[2M+H]+")
  isotope <- parse_adduct("[M2+H]+")

  expect_equal(dimer[["n_mer"]], 2)
  expect_equal(dimer[["n_iso"]], 0)

  expect_equal(isotope[["n_mer"]], 1)
  expect_equal(isotope[["n_iso"]], 2)
})

test_that("parse_adduct handles large isotope numbers [M13+H]+", {
  # For highly enriched labeled compounds (e.g., fully 13C labeled)
  result <- parse_adduct("[M13+H]+")

  expect_equal(result[["n_iso"]], 13)
  expect_equal(result[["n_mer"]], 1)
})

test_that("parse_adduct isotopes work with all common adducts", {
  # Test isotope notation compatibility with various adducts
  test_adducts <- c(
    "[M1+H]+",
    "[M1+Na]+",
    "[M1+K]+",
    "[M1+NH4]+",
    "[M1-H]-",
    "[M1+Cl]-",
    "[M1+HCOO]-"
  )

  invisible(vapply(
    X = test_adducts,
    FUN = function(adduct) {
      result <- parse_adduct(adduct)
      expect_equal(
        result[["n_iso"]],
        1,
        label = paste("Isotope parsing failed for", adduct)
      )
      expect_false(
        all(result == 0),
        label = paste("Complete parse failure for", adduct)
      )
      TRUE
    },
    FUN.VALUE = logical(1L)
  ))
})

## Isotope Label Notation Tests ----

test_that("parse_adduct does not treat 13C label as isotope shift", {
  # [M+13C+H]+ has 13C as a label (modification), not M+1 isotope
  result <- parse_adduct("[M+13C+H]+")

  expect_equal(result[["n_iso"]], 0)
  expect_equal(result[["n_mer"]], 1)
  expect_false(all(result == 0))
})

test_that("parse_adduct handles 15N label without isotope confusion", {
  result <- parse_adduct("[M+15N+H]+")

  expect_equal(result[["n_iso"]], 0)
  expect_equal(result[["n_mer"]], 1)
  expect_false(all(result == 0))
})

test_that("parse_adduct distinguishes isotope shift from isotopic label", {
  # [M+1+H]+ has isotope shift +1 and proton adduct
  # [M+13C+H]+ has a carbon-13 atom added and proton adduct
  iso_result <- parse_adduct("[M+1+H]+")
  label_result <- parse_adduct("[M+13C+H]+")

  expect_equal(iso_result[["n_iso"]], 1)
  expect_equal(label_result[["n_iso"]], 0)

  # 13C label adds full atom mass (~13.0034) + H, while isotope shift
  # only adds ISOTOPE_MASS_SHIFT_DALTONS (~1.0034) + H
  expect_gt(label_result[["los_add_clu"]], iso_result[["los_add_clu"]])
})

test_that("parse_adduct calculates correct mass for 13C isotopic label", {
  # IUPAC/PSI convention: 13C in adduct notation means one carbon-13 atom added.
  # [M+13C+H]+: 13C atom (13.0034) + H (1.0078) = 14.0112 Da total
  result <- parse_adduct("[M+13C+H]+")

  expect_equal(result[["n_iso"]], 0)
  expect_equal(result[["n_mer"]], 1)
  # 13.00335 (13C atom) + 1.007825 (H) = 14.01118
  expect_gt(result[["los_add_clu"]], 13.5)
  expect_lt(result[["los_add_clu"]], 14.5)
})

test_that("parse_adduct calculates correct mass for 15N isotopic label", {
  # [M+15N+H]+: 15N atom (15.0001) + H (1.0078) = 16.008 Da total
  result <- parse_adduct("[M+15N+H]+")

  expect_equal(result[["n_iso"]], 0)
  expect_gt(result[["los_add_clu"]], 15.5)
  expect_lt(result[["los_add_clu"]], 16.5)
})

test_that("parse_adduct calculates correct mass for 18O isotopic label", {
  # [M+18O+H]+: 18O atom (17.9992) + H (1.0078) = 19.007 Da total
  result <- parse_adduct("[M+18O+H]+")

  expect_equal(result[["n_iso"]], 0)
  expect_gt(result[["los_add_clu"]], 18.5)
  expect_lt(result[["los_add_clu"]], 19.5)
})

## Multiple Modifications Tests ----

test_that("parse_adduct handles multiple additions [M+H+Na]+", {
  result <- parse_adduct("[M+H+Na]+")

  expect_equal(result[["n_mer"]], 1)
  expect_equal(result[["n_charges"]], 1)
  # H + Na = ~1.008 + 22.990 = ~24 Da
  expect_gt(result[["los_add_clu"]], 22)
  expect_lt(result[["los_add_clu"]], 26)
})

test_that("parse_adduct handles multiple losses [M-2H2O+H]+", {
  result <- parse_adduct("[M-2H2O+H]+")

  expect_equal(result[["n_mer"]], 1)
  # +H -2*H2O = 1.008 - 36.022 = -35.014 Da
  expect_lt(result[["los_add_clu"]], -30)
  expect_gt(result[["los_add_clu"]], -40)
})

test_that("parse_adduct handles complex sugar loss", {
  result <- parse_adduct("[M-C6H12O6+H]+")

  expect_equal(result[["n_mer"]], 1)
  # Should have significant negative mass change from glucose loss
  expect_lt(result[["los_add_clu"]], -150)
})

## Alternative Notation Tests ----

test_that("parse_adduct handles alternative notations with /", {
  result <- parse_adduct("[M+H]+/[M+Na]+")

  # Should parse first alternative
  expect_equal(result[["n_mer"]], 1)
  expect_false(all(result == 0))
})

test_that("parse_adduct handles alternative notations with |", {
  result <- parse_adduct("[M+H]+|[M+Na]+")

  # Should parse first alternative
  expect_false(all(result == 0))
})

test_that("parse_adduct handles commented alternatives", {
  # Comments in parentheses should not trigger alternative parsing
  result <- parse_adduct("[M-C6H10O4 (methylpentose/desoxyhexose-H2O)+H]+")

  expect_equal(result[["n_mer"]], 1)
  expect_false(all(result == 0))
})

## Edge Cases ----

test_that("parse_adduct rejects a lowercase molecule symbol", {
  expect_true(all(parse_adduct("[m+H]+") == 0))
})

test_that("parse_adduct handles extra whitespace", {
  result <- parse_adduct(" [M+H]+ ")

  expect_equal(result[["n_mer"]], 1)
  expect_false(all(result == 0))
})

test_that("parse_adduct handles internal whitespace", {
  # [M + K]+ should parse the same as [M+K]+
  result_spaces <- parse_adduct("[M + K]+")
  result_no_spaces <- parse_adduct("[M+K]+")

  expect_equal(result_spaces, result_no_spaces)
  expect_equal(result_spaces[["n_mer"]], 1)
  expect_false(all(result_spaces == 0))

  # [M + H]+ should parse the same as [M+H]+
  result_spaces2 <- parse_adduct("[M + H]+")
  result_no_spaces2 <- parse_adduct("[M+H]+")

  expect_equal(result_spaces2, result_no_spaces2)
})

test_that("parse_adduct handles completely invalid adduct strings", {
  # These should return all zeros because they completely fail parsing
  invalid_adducts <- c(
    "M+H", # Missing brackets entirely
    "garbage", # Random string
    "[garbage]" # Invalid content
  )

  invisible(vapply(
    X = invalid_adducts,
    FUN = function(adduct) {
      result <- parse_adduct(adduct)
      expect_equal(sum(result), 0, label = paste("Failed for:", adduct))
      expect_named(
        result,
        c("n_mer", "n_iso", "los_add_clu", "n_charges", "charge")
      )
      TRUE
    },
    FUN.VALUE = logical(1L)
  ))
})

test_that("parse_adduct rejects malformed adducts and missing charge signs", {
  bad_cases <- c(
    "[M?]+", # Invalid character inside brackets
    "[M+H]", # Missing charge sign
    "[M-H]", # Missing charge sign
    "[M++]+", # Double plus / empty modification
    "[M+]+" # Empty modification
  )

  invisible(vapply(
    X = bad_cases,
    FUN = function(adduct) {
      result <- parse_adduct(adduct)
      expect_length(result, 5)
      expect_named(
        result,
        c("n_mer", "n_iso", "los_add_clu", "n_charges", "charge")
      )
      expect_identical(unname(result), c(0, 0, 0, 0, 0))
      TRUE
    },
    FUN.VALUE = logical(1L)
  ))
})

## Return Value Tests ----

test_that("parse_adduct always returns named numeric vector", {
  result <- parse_adduct("[M+H]+")

  expect_type(result, "double")
  expect_named(result)
  expect_length(result, 5)
})

test_that("parse_adduct return names are consistent", {
  expected_names <- c("n_mer", "n_iso", "los_add_clu", "n_charges", "charge")

  result1 <- parse_adduct("[M+H]+")
  result2 <- parse_adduct("[M+Na]+")
  result3 <- parse_adduct("invalid")

  expect_named(result1, expected_names)
  expect_named(result2, expected_names)
  expect_named(result3, expected_names)
})

test_that("parse_adduct n_charges is always positive", {
  result_pos <- parse_adduct("[M+H]+")
  result_neg <- parse_adduct("[M-H]-")

  # Charge sign indicated separately
  expect_equal(result_pos[["charge"]], 1)
  expect_equal(result_neg[["charge"]], -1)
})

## Regression Tests ----

test_that("parse_adduct handles all test cases correctly", {
  invisible(vapply(
    X = seq_along(ADDUCT_TEST_CASES),
    FUN = function(idx) {
      test_case <- ADDUCT_TEST_CASES[[idx]]
      result <- parse_adduct(test_case$adduct)
      expect_equal(
        result[["n_mer"]],
        test_case$n_mer,
        label = paste(test_case$description, "- n_mer")
      )
      expect_equal(
        result[["n_iso"]],
        test_case$n_iso,
        label = paste(test_case$description, "- n_iso")
      )
      expect_equal(
        result[["n_charges"]],
        test_case$n_charges,
        label = paste(test_case$description, "- n_charges")
      )
      expect_equal(
        result[["charge"]],
        test_case$charge,
        label = paste(test_case$description, "- charge")
      )
      TRUE
    },
    FUN.VALUE = logical(1L)
  ))
})

test_that("parse_adduct is deterministic", {
  adduct <- "[M+H-H2O]+]+"

  result1 <- parse_adduct(adduct)
  result2 <- parse_adduct(adduct)

  expect_identical(result1, create_failed_parse_result())
  expect_identical(result1, result2)
})

## Performance Tests ----

test_that("parse_adduct is reasonably fast", {
  skip_on_cran()
  timing <- system.time(replicate(
    n = 100L,
    expr = parse_adduct("[2M+Na-H2O]2+")
  ))

  # Should parse in microseconds
  expect_fast(timing["elapsed"], 0.5)
})

test_that("parse_adduct works via apply", {
  adducts <- c("[M+H]+", "[M+Na]+", "[M-H]-", "[2M+H]+")

  results <- lapply(adducts, parse_adduct)

  expect_length(results, 4)
  expect_true(all(vapply(results, function(x) !all(x == 0), logical(1L))))
})

test_that("parse_adduct handles non-standard trailing charge [M+2H]+2", {
  # Some databases emit charge as "]+2" instead of canonical "]2+".
  res <- parse_adduct("[M+2H]+2")
  expect_equal(unname(res["n_charges"]), 2L)
  expect_equal(unname(res["charge"]), 1L)
})

test_that("parse_adduct handles radical marker [M]+*", {
  # MassBank / NIST style odd-electron markers.
  for (a in c("[M]+*", "[M+Li]+*", "[M-H+Na]+*")) {
    res <- parse_adduct(a)
    expect_false(
      all(res == 0),
      info = paste0("Failed on radical adduct: ", a)
    )
  }
})

test_that("parse_adduct expands solvent aliases (ACN, IsoProp, DMSO, MeOH, DMF)", {
  cases <- c(
    "[M+ACN+H]+",
    "[M+IsoProp+H]+",
    "[M+DMSO+H]+",
    "[M+MeOH+H]+",
    "[M+DMF+H]+",
    "[M+ACN+Na]+",
    "[M+ACN+NH4]+"
  )
  for (a in cases) {
    res <- parse_adduct(a)
    expect_false(
      all(res == 0),
      info = paste0("Failed on solvent adduct: ", a)
    )
  }
})

test_that("parse_adduct handles multiplicity-prefixed solvent aliases (+2ACN)", {
  res <- parse_adduct("[M+2ACN+2H]2+")
  expect_false(all(res == 0))
  expect_equal(unname(res["n_charges"]), 2L)
  expect_equal(unname(res["charge"]), 1L)
})

test_that("normalize_adduct_string is idempotent on canonical input", {
  skip_if_not(exists("normalize_adduct_string", inherits = TRUE))
  norm <- normalize_adduct_string
  for (a in c("[M+H]+", "[M-H]-", "[2M+Na]+", "[M+2H]2+")) {
    expect_equal(norm(a), a)
  }
})

test_that("parse_adduct helper branches handle failures and normalization", {
  failed <- get("create_failed_parse_result", envir = asNamespace("tima"))
  validate <- get("validate_adduct_string", envir = asNamespace("tima"))
  remove_comments <- get("remove_comments", envir = asNamespace("tima"))
  extract_multimer_count <- get(
    "extract_multimer_count",
    envir = asNamespace("tima")
  )
  extract_isotope_shift <- get(
    "extract_isotope_shift",
    envir = asNamespace("tima")
  )
  extract_charge_info <- get("extract_charge_info", envir = asNamespace("tima"))
  parse_mods <- get(
    "parse_modification_components",
    envir = asNamespace("tima")
  )
  calc_mods <- get("calculate_modification_masses", envir = asNamespace("tima"))
  is_parseable <- get(".is_parseable_adduct", envir = asNamespace("tima"))

  expect_identical(unname(failed()), c(0, 0, 0, 0, 0))

  expect_false(validate(123)$valid)
  expect_false(validate(character(0))$valid)
  expect_false(validate("")$valid)
  expect_true(validate("[M+H]+")$valid)

  expect_identical(
    remove_comments("[M-C6H10O4 (methylpentose/desoxyhexose-H2O)+H]+"),
    "[M-C6H10O4+H]+"
  )
  expect_identical(extract_multimer_count(NA_character_), 1L)
  expect_identical(extract_multimer_count(""), 1L)
  expect_identical(extract_multimer_count("3"), 3L)
  expect_identical(extract_isotope_shift(NA_character_), 0L)
  expect_identical(extract_isotope_shift(""), 0L)
  expect_identical(extract_isotope_shift("+2"), 2L)
  expect_identical(extract_isotope_shift("-2"), -2L)
  expect_identical(
    extract_charge_info(NA_character_, NA_character_),
    list(n_charges = 1L, charge_sign = 1L)
  )
  expect_identical(
    extract_charge_info("2", "-"),
    list(n_charges = 2L, charge_sign = -1L)
  )

  expect_false(parse_mods(NA_character_)$valid)
  expect_false(parse_mods("")$valid)
  expect_false(parse_mods("foo")$valid)

  expect_true(suppressWarnings(
    calc_mods(c("NO_SUCH_ELEMENT"), c(1L), c(1L))$valid
  ))

  expect_true(is_parseable("[M+H]+", ADDUCT_REGEX_PATTERN, failed(), "[M+H]+"))
  expect_false(is_parseable("[bad]", ADDUCT_REGEX_PATTERN, failed(), "[bad]"))
})

test_that("parse_adduct handles invalid inputs without crashing", {
  expect_silent(parse_adduct("invalid-adduct"))
  expect_warning(parse_adduct(123))
})

test_that("parse_adduct alternative parsing returns first valid branch", {
  result <- parse_adduct("[bad]|[M+H]+")
  expect_equal(result[["n_mer"]], 1L)
  expect_equal(result[["n_charges"]], 1L)
  expect_equal(result[["charge"]], 1L)
})

test_that("parse_adduct returns failure for fully invalid alternatives", {
  result <- parse_adduct("[bad]/[also-bad]")
  expect_identical(unname(result), c(0, 0, 0, 0, 0))
})

test_that("normalize_adduct_string handles comments, whitespace, radicals, and aliases", {
  norm <- get("normalize_adduct_string", envir = asNamespace("tima"))

  expect_identical(norm("[M + H]+"), "[M+H]+")
  expect_identical(norm("[M]+*"), "[M]+")
  expect_identical(norm("[M+2H]+2"), "[M+2H]2+")
  expect_identical(norm("[M+ACN+H]+"), "[M+C2H3N+H]+")
})

test_that("parse_adduct preserves deterministic output for equivalent notations", {
  res1 <- parse_adduct("[M + H]+")
  res2 <- parse_adduct("[M+H]+")
  expect_identical(res1, res2)
})

test_that("parse_adduct internal helpers handle NULL/NA normalization, regex errors, and mass calculation failures", {
  expect_null(normalize_adduct_string(NULL))
  expect_identical(normalize_adduct_string(NA_character_), NA_character_)
  expect_identical(
    suppressWarnings(extract_isotope_shift("not_an_int")),
    0L
  )

  # Invalid regex in match_adduct_regex returns valid = FALSE
  res_re <- suppressWarnings(match_adduct_regex(
    "[M+H]+",
    regex = "[invalid_regex"
  ))
  expect_false(res_re$valid)
  expect_null(res_re$matches)

  # process_modifications when parse_modification_components fails
  res_pm_bad <- process_modifications("no_sign")
  expect_false(res_pm_bad$valid)
  expect_identical(res_pm_bad$total_mass, 0)

  # calculate_modification_masses when calculate_formula_mass throws an error
  local_mocked_bindings(
    calculate_formula_mass = function(x) stop("formula mass error")
  )
  res_cm_err <- calculate_modification_masses("H", 1L, 1L)
  expect_false(res_cm_err$valid)
  expect_identical(res_cm_err$total_mass, 0)
  expect_match(res_cm_err$message, "Mass calculation failed")

  res_pm_err <- process_modifications("+H")
  expect_false(res_pm_err$valid)

  # parse_adduct when process_modifications fails or returns NA total_mass
  rec <- new.env(parent = emptyenv())
  rec$msgs <- character(0)
  with_mocked_bindings(
    log_debug = function(fmt, ...) {
      rec$msgs <- c(
        rec$msgs,
        if (length(list(...)) > 0L) sprintf(fmt, ...) else fmt
      )
      invisible(NULL)
    },
    {
      out_fail <- parse_adduct("[7M+H]+")
      expect_identical(unname(out_fail), c(0, 0, 0, 0, 0))
      expect_false(any(grepl("%s", rec$msgs, fixed = TRUE)))
      expect_true(any(grepl(
        "Failed to process modifications in: \\[7M\\+H\\]\\+",
        rec$msgs
      )))
    }
  )

  rec$msgs <- character(0)
  with_mocked_bindings(
    calculate_formula_mass = function(x) NA_real_,
    log_debug = function(fmt, ...) {
      rec$msgs <- c(
        rec$msgs,
        if (length(list(...)) > 0L) sprintf(fmt, ...) else fmt
      )
      invisible(NULL)
    },
    {
      out_na <- parse_adduct("[8M+H]+")
      expect_identical(unname(out_na), c(0, 0, 0, 0, 0))
      expect_false(any(grepl("%s", rec$msgs, fixed = TRUE)))
      expect_true(any(grepl(
        "Unexpected NA values during adduct parsing for: \\[8M\\+H\\]\\+",
        rec$msgs
      )))
    }
  )
})

test_that("parse_modification_components handles stri_split_regex errors and excess element tokens", {
  with_mocked_bindings(
    stri_split_regex = function(...) stop("split error"),
    {
      res <- parse_modification_components("+H")
      expect_false(res$valid)
    }
  )

  with_mocked_bindings(
    stri_split_regex = function(...) list(c("", "H", "Na", "Extra")),
    stri_extract_all_regex = function(...) list(c("+", "+")),
    {
      res2 <- parse_modification_components("+H+Na")
      expect_true(res2$valid)
      expect_identical(res2$elements, c("H", "Na"))
    }
  )

  # Fewer extracted elements than signs pads with "" so lengths match.
  res_short <- parse_modification_components("+H +Na")
  expect_true(res_short$valid)
  expect_identical(res_short$elements, c("H", ""))
  expect_identical(res_short$signs, c(1L, 1L))
  expect_identical(res_short$multiplicities, c(1L, 1L))
})

test_that("parse_adduct keeps the sign of a nominal isotope shift", {
  expect_identical(parse_adduct("[M-1+H]+")[["n_iso"]], -1)
  expect_identical(parse_adduct("[M+2+H]+")[["n_iso"]], 2)
  expect_equal(
    calculate_mass_of_m(100, "[M-1+H]+") - calculate_mass_of_m(100, "[M+H]+"),
    ISOTOPE_MASS_SHIFT_DALTONS
  )
})

test_that("parse_adduct distinguishes isotope mass numbers from counts", {
  m <- ISOTOPE_MONOISOTOPIC_MASS
  expect_equal(
    parse_adduct("[M+13C2+H]+")[["los_add_clu"]],
    2 * m[["13C"]] + m[["H"]],
    tolerance = 1e-9
  )
  expect_equal(
    parse_adduct("[M+13C+H]+")[["los_add_clu"]],
    m[["13C"]] + m[["H"]],
    tolerance = 1e-9
  )
  for (main in list(c("35Cl", "Cl"), c("79Br", "Br"), c("23Na", "Na"))) {
    expect_equal(
      parse_adduct(paste0("[M+", main[[1L]], "]+")),
      parse_adduct(paste0("[M+", main[[2L]], "]+"))
    )
  }
  ten_h <- parse_adduct("[M+10H]10+")
  expect_equal(ten_h[["los_add_clu"]], 10 * m[["H"]], tolerance = 1e-9)
  expect_identical(ten_h[["n_charges"]], 10)
  expect_equal(
    parse_adduct("[M+2H]2+")[["los_add_clu"]],
    2 * m[["H"]],
    tolerance = 1e-9
  )
})

## Parse core helpers (P2.3 split) ----

test_that(".is_nonempty_scalar_string accepts one non-empty string only", {
  expect_true(.is_nonempty_scalar_string("[M+H]+"))
  expect_false(.is_nonempty_scalar_string(""))
  expect_false(.is_nonempty_scalar_string(NA_character_))
  expect_false(.is_nonempty_scalar_string(NA))
  expect_false(.is_nonempty_scalar_string(character()))
  expect_false(.is_nonempty_scalar_string(c("a", "b")))
  expect_false(.is_nonempty_scalar_string(1))
  expect_false(.is_nonempty_scalar_string(NULL))
})

test_that(".parse_adduct_input_failed rejects unusable input", {
  expect_true(.parse_adduct_input_failed(NULL))
  expect_true(.parse_adduct_input_failed(character()))
  expect_true(.parse_adduct_input_failed(NA_character_))
  expect_false(.parse_adduct_input_failed("[M+H]+"))
  # Garbage strings pass this stage; they fail later, in the regex match.
  expect_false(.parse_adduct_input_failed("garbage"))
  expect_warning(
    expect_true(.parse_adduct_input_failed(1)),
    "must be character type"
  )
  # Empty and vector input fail silently.
  expect_no_warning(expect_true(.parse_adduct_input_failed("")))
  expect_no_warning(
    expect_true(.parse_adduct_input_failed(c("[M+H]+", "[M+Na]+")))
  )
  expect_no_warning(
    expect_true(.with_quiet_adduct_parse(.parse_adduct_input_failed(1)))
  )
})

test_that(".parse_adduct_alternatives returns the first parseable alternative", {
  failed <- create_failed_parse_result()
  expect_identical(
    .parse_adduct_alternatives(
      "garbage/[M+Na]+",
      adduct_string = "garbage/[M+Na]+",
      regex = ADDUCT_REGEX_PATTERN,
      failed_parse = failed
    ),
    parse_adduct("[M+Na]+")
  )
  expect_identical(
    .parse_adduct_alternatives(
      "garbage|nope",
      adduct_string = "garbage|nope",
      regex = ADDUCT_REGEX_PATTERN,
      failed_parse = failed
    ),
    failed
  )
  expect_identical(
    .parse_adduct_alternatives(
      "/",
      adduct_string = "/",
      regex = ADDUCT_REGEX_PATTERN,
      failed_parse = failed
    ),
    failed
  )
})

test_that("parse_adduct caches successes only and only for the default regex", {
  key <- "[M+H]+/[M+K]+"
  rm(
    list = intersect(c(key, "garbage"), ls(.PARSE_ADDUCT_CACHE)),
    envir = .PARSE_ADDUCT_CACHE
  )
  res <- parse_adduct(key)
  expect_identical(res, parse_adduct("[M+H]+"))
  expect_identical(.PARSE_ADDUCT_CACHE[[key]], res)

  parse_adduct("garbage")
  expect_null(.PARSE_ADDUCT_CACHE[["garbage"]])

  custom <- "[M+K]+ "
  rm(
    list = intersect(custom, ls(.PARSE_ADDUCT_CACHE)),
    envir = .PARSE_ADDUCT_CACHE
  )
  res_custom <- parse_adduct(
    custom,
    regex = paste0("(?:)", ADDUCT_REGEX_PATTERN)
  )
  expect_identical(res_custom, parse_adduct("[M+K]+"))
  expect_null(.PARSE_ADDUCT_CACHE[[custom]])
})

test_that(".store_parsed_adduct skips failed parses", {
  key <- "__p23_store_test__"
  on.exit(
    rm(
      list = intersect(key, ls(.PARSE_ADDUCT_CACHE)),
      envir = .PARSE_ADDUCT_CACHE
    ),
    add = TRUE
  )
  .store_parsed_adduct(key, create_failed_parse_result())
  expect_null(.PARSE_ADDUCT_CACHE[[key]])
  .store_parsed_adduct(key, parse_adduct("[M+H]+"))
  expect_identical(.PARSE_ADDUCT_CACHE[[key]], parse_adduct("[M+H]+"))
})

test_that("parse_adduct returns the failed result for missing input", {
  expect_identical(parse_adduct(), create_failed_parse_result())
  expect_identical(parse_adduct(NULL), create_failed_parse_result())
})

test_that("formic acid adducts written with FA and a proton loss add CH2O2", {
  formate <- calculate_mz_from_mass(100, "[M+HCOO]-")
  expect_equal(calculate_mz_from_mass(100, "[M+FA-H]-"), formate)
  expect_equal(calculate_mz_from_mass(100, "[M-H+FA]-"), formate)
  expect_equal(calculate_mz_from_mass(100, "[M+FA]-"), formate)
  expect_equal(calculate_mz_from_mass(100, "[2M+FA-H]-") - 100, formate)
})

test_that("acetic and trifluoroacetic acid are anions when they carry the charge", {
  mz <- function(adduct) calculate_mz_from_mass(300, adduct)
  expect_equal(mz("[M+HAc]-"), mz("[M+CH3COO]-"))
  expect_equal(mz("[M+HAc]-"), mz("[M+HAc-H]-"))
  expect_equal(mz("[M+TFA]-"), mz("[M+TFA-H]-"))
  expect_equal(mz("[2M+TFA]-"), mz("[2M+TFA-H]-"))
  expect_equal(mz("[M+TFA+Cl]-"), mz("[M+C2HF3O2+Cl]-"))
  expect_equal(mz("[M+FA+Cl]-"), mz("[M+CH2O2+Cl]-"))
  expect_equal(mz("[M+HAc+H]+"), mz("[M+C2H4O2+H]+"))
})

test_that("FA is formic acid next to any charge carrier, formate otherwise", {
  mz <- function(adduct) calculate_mz_from_mass(300, adduct)
  expect_equal(mz("[M+FA+H]+"), mz("[M+CH2O2+H]+"))
  expect_equal(mz("[M+FA+Na]+"), mz("[M+CH2O2+Na]+"))
  expect_equal(mz("[M+FA-2H]2-"), mz("[M+CH2O2-2H]2-"))
  expect_equal(mz("[M-H-H2O+FA]-"), mz("[M-H-H2O+CH2O2]-"))
  expect_equal(mz("[M-H+2FA]-"), mz("[M-H+2CH2O2]-"))
  # CO2 and H lost with the water: 300 - 18.0106 + 44.9977 + electron
  expect_equal(mz("[M-H2O+FA]-"), 326.98764, tolerance = 1e-7)
})
