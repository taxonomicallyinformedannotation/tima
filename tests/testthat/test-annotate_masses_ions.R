# Test Suite: explicit adduct modifier helpers ----

library(testthat)

test_that(".adduct_modifier_tokens extracts signed tokens of bracketed adducts", {
  expect_identical(.adduct_modifier_tokens("[2M1-H2O+H]+"), c("-H2O", "+H"))
  expect_identical(.adduct_modifier_tokens("[M+2H]2+"), "+2H")
  expect_identical(.adduct_modifier_tokens("[M]+"), character())
  expect_identical(.adduct_modifier_tokens("[]+"), character())
  expect_identical(.adduct_modifier_tokens("M-H2O"), character())
  expect_identical(.adduct_modifier_tokens("[M-H2O+H]"), character())
})

test_that(".is_positive_integer_multiple requires one shared integer >= 1", {
  expect_true(.is_positive_integer_multiple(c(1, 1)))
  expect_true(.is_positive_integer_multiple(c(2, 2, 2)))
  expect_false(.is_positive_integer_multiple(c(1, 2)))
  expect_false(.is_positive_integer_multiple(c(1.5, 1.5)))
  expect_false(.is_positive_integer_multiple(c(0, 0)))
  expect_true(.is_positive_integer_multiple(1 + 1e-10))
})

test_that(".has_same_formula_elements compares element sets", {
  h2o <- parse_atomic_formula("H2O")
  expect_true(.has_same_formula_elements(h2o, parse_atomic_formula("H4O2")))
  expect_false(.has_same_formula_elements(h2o, parse_atomic_formula("NH3")))
  expect_false(.has_same_formula_elements(NULL, h2o))
  expect_false(.has_same_formula_elements(h2o, NULL))
})

test_that(".modifier_token_matches checks prefix, identity and multiples", {
  mod_norm <- normalize_modifier_formula_term("H2O")
  mod_parsed <- parse_atomic_formula(mod_norm)
  expect_true(.modifier_token_matches("-H2O", "-", mod_norm, mod_parsed))
  expect_false(.modifier_token_matches("+H2O", "-", mod_norm, mod_parsed))
  expect_true(.modifier_token_matches("-2H2O", "-", mod_norm, mod_parsed))
  expect_true(.modifier_token_matches("-H4O2", "-", mod_norm, mod_parsed))
  expect_false(.modifier_token_matches("-H3O", "-", mod_norm, mod_parsed))
  expect_false(.modifier_token_matches("-NH3", "-", mod_norm, mod_parsed))
})

test_that("adduct_has_explicit_loss and _cluster cover edge cases", {
  expect_true(adduct_has_explicit_loss("[M-H2O+H]+", "H2O"))
  expect_true(adduct_has_explicit_loss("[M-H2O+H]+", "H2O (water)"))
  expect_true(adduct_has_explicit_loss("[M-H4O2+H]+", "H2O"))
  expect_false(adduct_has_explicit_loss("[M+H2O+H]+", "H2O"))
  expect_false(adduct_has_explicit_loss("[M+H]+", "H2O"))
  expect_false(adduct_has_explicit_loss("[M-H2O+H]+", ""))
  expect_false(adduct_has_explicit_loss("[M-H2O+H]+", NA))
  expect_false(adduct_has_explicit_loss(NA, "H2O"))
  expect_false(adduct_has_explicit_loss("", "H2O"))
  expect_false(adduct_has_explicit_loss("M-H2O", "H2O"))
  expect_true(adduct_has_explicit_cluster("[M+2NaCl+H]+", "NaCl"))
  expect_true(adduct_has_explicit_cluster("[M+Na2Cl2+H]+", "NaCl"))
  expect_false(adduct_has_explicit_cluster("[M-NaCl+H]+", "NaCl"))
  # Vector adducts are not supported (scalar `||` guard).
  expect_error(adduct_has_explicit_loss(c("[M-H2O+H]+", "[M+H]+"), "H2O"))
})

test_that("only configured ions are tested on every feature", {
  baseline <- function(adducts, clusters, ms_mode) {
    build_annotate_masses_ion_tables(
      adducts_list = adducts,
      clusters_list = clusters,
      solvents_list = NULL,
      neutral_losses_list = NULL,
      ms_mode = ms_mode
    )$baseline_adducts
  }
  expect_identical(
    baseline(list(pos = "[M+H]+"), NULL, "pos"),
    "[M+H]+"
  )
  expect_identical(
    baseline(list(pos = c("[M+Na]+", "[M+2H]2+")), NULL, "pos"),
    c("[M+2H]2+", "[M+H]+", "[M+Na]+")
  )
  expect_identical(
    baseline(list(neg = "[M-H]-"), "CH2O2", "neg"),
    c("[M-H]-", "[M-H+CH2O2]-")
  )
})
