# Test Suite: annotate_masses_modifiers ----

library(testthat)

.tok_mats_for <- function(mods) {
  regmatches(
    mods,
    gregexec(.SIMPLIFY_ADDUCT_TOKEN_RE, mods, perl = TRUE)
  )
}

## .simplify_adduct_after_modifier ----

test_that(".simplify_adduct_after_modifier keeps carriers distinct", {
  expect_identical(.simplify_adduct_after_modifier("[M-H2O+H]+"), "[M-H2O+H]+")
  expect_identical(
    .simplify_adduct_after_modifier("[M-H2+CH2O2+Na]-"),
    "[M-H2+CH2O2+Na]-"
  )
  expect_identical(.simplify_adduct_after_modifier("[M+H+H]+"), "[M+2H]+")
  expect_identical(.simplify_adduct_after_modifier("[2M-H2+H]2+"), "[2M-H]2+")
})

test_that(".simplify_adduct_after_modifier nets modifiers atomically", {
  expect_identical(
    .simplify_adduct_after_modifier("[M+C2H4O2-C2H4O2+H]+"),
    "[M+H]+"
  )
  expect_identical(
    .simplify_adduct_after_modifier(c(
      "[M+2C2H4O2+H]+",
      NA,
      "",
      "[M+2C2H4O2+H]+"
    )),
    c("[M+C4H8O4+H]+", NA, "", "[M+C4H8O4+H]+")
  )
})

test_that(".simplify_adduct_after_modifier treats H3N as carrier only with +H", {
  expect_identical(.simplify_adduct_after_modifier("[M+H3N+H]+"), "[M+H+H3N]+")
  expect_identical(.simplify_adduct_after_modifier("[M-H3N+H]+"), "[M-H3N+H]+")
  expect_identical(
    .simplify_adduct_after_modifier("[M+H3N+Na]+"),
    "[M+H3N+Na]+"
  )
})

test_that(".simplify_adduct_after_modifier leaves unparsable input alone", {
  expect_identical(.simplify_adduct_after_modifier(character(0)), character(0))
  expect_identical(
    .simplify_adduct_after_modifier(c(NA_character_, "")),
    c(NA_character_, "")
  )
  expect_identical(
    .simplify_adduct_after_modifier(c("NOT", "[M]+", "[M+H?]+", "[M+Zz9+H]+")),
    c("NOT", "[M]+", "[M+H?]+", "[M+Zz9+H]+")
  )
  expect_identical(
    .simplify_adduct_after_modifier(c("M+H", "plain")),
    c("M+H", "plain")
  )
})

## Stage helpers ----

test_that(".simplify_adduct_split_candidates splits core, tail and charge", {
  out <- .simplify_adduct_split_candidates(c(
    "[M+H2O+H]+",
    "NOT",
    "[M]+",
    "[M+H?]+",
    "[2M-H]2-"
  ))
  expect_identical(out$idx, c(1L, 5L))
  expect_identical(out$cores, c("M", "2M"))
  expect_identical(out$mods, c("+H2O+H", "-H"))
  expect_identical(out$suffixes, c("+", "2-"))
  expect_null(.simplify_adduct_split_candidates(c("[M]+", "NOT")))
  expect_null(.simplify_adduct_split_candidates("[M+H?]+"))
})

test_that(".simplify_adduct_non_carrier_table decomposes non-carriers", {
  nc <- .simplify_adduct_non_carrier_table(
    .tok_mats_for(c("+C2H4O2+H", "-H3N+Zz9"))
  )
  expect_identical(nc$forms, c("C2H4O2", "Zz9", "H3N"))
  expect_identical(nc$valid, c(TRUE, FALSE, TRUE))
  expect_identical(nc$gs, c(2L, 1L, 1L))
  expect_identical(nc$emp_fs, c("CH2O", NA, "H3N"))
  expect_identical(nc$emp_atoms[[1L]], list(C = 1L, H = 2L, O = 1L))
  expect_null(nc$emp_atoms[[2L]])

  only_carriers <- .simplify_adduct_non_carrier_table(.tok_mats_for("+H+Na"))
  expect_identical(only_carriers$forms, character(0))
  expect_identical(only_carriers$emp_fs, character(0))
})

test_that(".simplify_adduct_rebuild_mods rebuilds one tail", {
  tm <- .tok_mats_for(c("-H2+H", "+C2H4O2-H3N+Na", "+Zz9+H"))
  nc <- .simplify_adduct_non_carrier_table(tm)
  expect_identical(.simplify_adduct_rebuild_mods(tm[[1L]], nc), "-H")
  expect_identical(
    .simplify_adduct_rebuild_mods(tm[[2L]], nc),
    "-H3N+C2H4O2+Na"
  )
  expect_null(.simplify_adduct_rebuild_mods(tm[[3L]], nc))
})

test_that(".simplify_adduct_carrier_net sums signed counts per carrier", {
  expect_identical(
    .simplify_adduct_carrier_net(c(1L, -1L, 2L), c("H", "Na", "H")),
    list(H = 3L, Na = -1L)
  )
  expect_identical(
    .simplify_adduct_carrier_net(integer(0), character(0)),
    list()
  )
})

test_that(".simplify_adduct_modifier_atoms splits losses and additions", {
  nc <- .simplify_adduct_non_carrier_table(
    .tok_mats_for(c("+C2H4O2+H", "-H3N+Zz9"))
  )
  expect_identical(
    .simplify_adduct_modifier_atoms(c(1L, -1L), c("C2H4O2", "H3N"), nc),
    list(neg = list(H = 3L, N = 1L), pos = list(C = 2L, H = 4L, O = 2L))
  )
  expect_identical(
    .simplify_adduct_modifier_atoms(c(1L, -1L), c("C2H4O2", "C2H4O2"), nc),
    list(neg = list(), pos = list())
  )
  expect_null(.simplify_adduct_modifier_atoms(1L, "Zz9", nc))
})

test_that(".simplify_adduct_sum_atoms weights atom counts", {
  expect_identical(
    .simplify_adduct_sum_atoms(
      list(list(C = 1L, H = 2L), list(H = 1L, O = 1L)),
      c(2L, 3L)
    ),
    list(C = 2L, H = 7L, O = 3L)
  )
  expect_identical(.simplify_adduct_sum_atoms(list(), integer(0)), list())
})

test_that(".simplify_adduct_merge_h_carriers merges opposite H carriers", {
  expect_identical(
    .simplify_adduct_merge_h_carriers(list(H2 = -1L, H = 1L, Na = 1L)),
    list(Na = 1L, H = -1L)
  )
  expect_identical(
    .simplify_adduct_merge_h_carriers(list(H2 = 1L, H = -2L)),
    stats::setNames(list(), character(0))
  )
  expect_identical(
    .simplify_adduct_merge_h_carriers(list(H = 2L, Na = 1L)),
    list(H = 2L, Na = 1L)
  )
  expect_identical(.simplify_adduct_merge_h_carriers(list()), list())
})

test_that(".simplify_adduct_format_mods orders terms canonically", {
  expect_identical(
    .simplify_adduct_format_mods(
      list(H = 2L, O = 1L),
      list(Na = 1L, K = -1L, H = 2L),
      list(C = 1L)
    ),
    c("-H2O", "-K", "+C", "+2H", "+Na")
  )
  expect_identical(
    .simplify_adduct_format_mods(list(), list(), list()),
    character(0)
  )
})

test_that(".simplify_adduct_format_atoms writes one Hill term", {
  expect_identical(
    .simplify_adduct_format_atoms(list(O = 1L, C = 2L, H = 0L), "+"),
    "+C2O"
  )
  expect_identical(
    .simplify_adduct_format_atoms(list(H = 0L), "-"),
    character()
  )
  expect_identical(.simplify_adduct_format_atoms(list(), "+"), character())
})

test_that(".simplify_adduct_format_carriers sorts carriers by name", {
  expect_identical(
    .simplify_adduct_format_carriers(list(Na = -1L, H = -3L), "-"),
    c("-3H", "-Na")
  )
  expect_identical(.simplify_adduct_format_carriers(list(), "+"), character())
})
