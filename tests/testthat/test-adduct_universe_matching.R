# Test Suite: adduct_universe_matching ----

## Helpers ----

# Ion masses derived independently from atomic masses and the electron mass.
mass_h <- ATOMIC_MONOISOTOPIC_MASS[["H"]]
mass_na <- ATOMIC_MONOISOTOPIC_MASS[["Na"]]
mass_k <- ATOMIC_MONOISOTOPIC_MASS[["K"]]
mass_h2o <- 2 * mass_h + ATOMIC_MONOISOTOPIC_MASS[["O"]]
proton <- mass_h - ELECTRON_MASS_DALTONS
sodium_ion <- mass_na - ELECTRON_MASS_DALTONS

# Hand-built typed universe rows (same schema as empty_adduct_universe()).
universe_rows <- function(
  adduct,
  n_mer = 1L,
  n_iso = 0L,
  z = 1L,
  adduct_mass,
  clusters = NULL,
  losses = NULL,
  carriers = NULL
) {
  n <- length(adduct)
  as_list_col <- function(x) {
    x %||% rep(list(integer()), n)
  }
  tidytable::tidytable(
    adduct = adduct,
    n_mer = as.integer(rep_len(n_mer, n)),
    n_iso = as.integer(rep_len(n_iso, n)),
    z = as.integer(rep_len(z, n)),
    adduct_mass = adduct_mass,
    adduct_mass_per_monomer = 0,
    carriers = as_list_col(carriers),
    clusters = as_list_col(clusters),
    losses = as_list_col(losses)
  )
}

structured_universe <- function(
  n_mer = 1L,
  carriers = c("H", "Na"),
  charges = 1L,
  clusters = character(),
  losses = character()
) {
  build_adduct_universe(
    adducts_list = list(
      M = n_mer,
      charge_carriers = list(pos = carriers),
      charges = list(pos = charges)
    ),
    clusters_list = list(pos = clusters),
    neutral_losses_list = losses,
    polarity = "pos"
  )
}

## component_count_key ----

test_that("component_count_key is empty for NULL, empty or all-zero input", {
  expect_identical(component_count_key(NULL), "")
  expect_identical(component_count_key(integer()), "")
  expect_identical(component_count_key(c(H2O = 0L, Na = 0L)), "")
  expect_identical(component_count_key(c(H2O = NA_integer_)), "")
})

test_that("component_count_key drops zeros and unnamed terms and sorts names", {
  x <- c(Na = 1L, H2O = 0L, H = 2L)
  expect_identical(component_count_key(x), "H:2|Na:1")

  unnamed <- c(1L, 3L)
  names(unnamed) <- c("", "K")
  expect_identical(component_count_key(unnamed), "K:3")
})

test_that("component_count_key is order invariant and coerces doubles", {
  a <- c(CO2 = 1, H2O = 2)
  b <- c(H2O = 2L, CO2 = 1L)
  expect_identical(component_count_key(a), component_count_key(b))
  expect_identical(component_count_key(a), "CO2:1|H2O:2")
})

## single_component_increment ----

test_that("single_component_increment names the one term added by +1", {
  expect_identical(single_component_increment(NULL, c(H2O = 1L)), "H2O")
  expect_identical(
    single_component_increment(c(H2O = 1L), c(H2O = 2L)),
    "H2O"
  )
  expect_identical(
    single_component_increment(c(H2O = 1L), c(CH4O = 1L, H2O = 1L)),
    "CH4O"
  )
  # Doubles are coerced like integers.
  expect_identical(single_component_increment(c(H2O = 1), c(H2O = 2)), "H2O")
})

test_that("single_component_increment rejects anything but a single +1 step", {
  # No components at all.
  expect_identical(single_component_increment(NULL, NULL), NA_character_)
  expect_identical(
    single_component_increment(integer(), integer()),
    NA_character_
  )
  # Identical vectors (delta 0).
  expect_identical(
    single_component_increment(c(H2O = 1L), c(H2O = 1L)),
    NA_character_
  )
  # +2 of the same term.
  expect_identical(
    single_component_increment(NULL, c(H2O = 2L)),
    NA_character_
  )
  # Two different terms each +1.
  expect_identical(
    single_component_increment(NULL, c(H2O = 1L, CH4O = 1L)),
    NA_character_
  )
  # A decrease (reverse direction).
  expect_identical(
    single_component_increment(c(H2O = 1L), NULL),
    NA_character_
  )
  # Swap: one term removed, another added (net +0).
  expect_identical(
    single_component_increment(c(H2O = 1L), c(CH4O = 1L)),
    NA_character_
  )
})

## calculate_mz_from_lookup ----

test_that("lookup m/z matches hand-computed values and recycles scalar M", {
  lookup <- build_adduct_lookup(structured_universe(
    n_mer = c(1L, 2L),
    charges = c(1L, 2L)
  ))
  m <- 180.0634
  adducts <- c("[M+H]+", "[M+Na]+", "[2M+H]+", "[M+2H]2+")
  expected <- c(
    m + proton,
    m + sodium_ion,
    2 * m + proton,
    (m + 2 * proton) / 2
  )

  # Scalar neutral mass is recycled over all adducts.
  out <- calculate_mz_from_lookup(
    neutral_mass = m,
    adducts = adducts,
    adduct_lookup = lookup,
    fallback = FALSE
  )
  expect_equal(out, expected, tolerance = 1e-9)
})

test_that("calculate_mz_from_lookup adds n_iso isotope shifts per row", {
  m <- 250.1
  uni <- universe_rows(
    adduct = c("[M+H]+", "[M1+H]+", "[M2+H]+", "[M1+2H]2+"),
    n_iso = c(0L, 1L, 2L, 1L),
    z = c(1L, 1L, 1L, 2L),
    adduct_mass = c(proton, proton, proton, 2 * proton)
  )
  lookup <- build_adduct_lookup(uni)

  out <- calculate_mz_from_lookup(
    neutral_mass = c(m, m, m, m),
    adducts = uni$adduct,
    adduct_lookup = lookup,
    fallback = FALSE
  )
  expect_equal(
    out,
    c(
      m + proton,
      m + proton + ISOTOPE_MASS_SHIFT_DALTONS,
      m + proton + 2 * ISOTOPE_MASS_SHIFT_DALTONS,
      (m + 2 * proton + ISOTOPE_MASS_SHIFT_DALTONS) / 2
    ),
    tolerance = 1e-9
  )
  # The lookup path agrees with the string-parsing path for isotopologues.
  expect_equal(
    out,
    unname(vapply(
      uni$adduct,
      calculate_mz_from_mass,
      numeric(1L),
      neutral_mass = m
    )),
    tolerance = 1e-9
  )
  # And the neutral-mass lookup inverts it.
  expect_equal(
    calculate_neutral_mass_from_lookup(
      mzs = out,
      adducts = uni$adduct,
      adduct_lookup = lookup,
      fallback = FALSE
    ),
    rep(m, 4L),
    tolerance = 1e-9
  )
})

test_that("calculate_mz_from_lookup uses parsing fallback only when asked", {
  lookup <- build_adduct_lookup(structured_universe(carriers = "H"))
  m <- 300.2
  adducts <- c("[M+H]+", "[M+K]+", NA_character_)

  with_fallback <- calculate_mz_from_lookup(
    neutral_mass = m,
    adducts = adducts,
    adduct_lookup = lookup,
    fallback = TRUE
  )
  expect_equal(with_fallback[[1L]], m + proton, tolerance = 1e-9)
  expect_equal(
    with_fallback[[2L]],
    m + mass_k - ELECTRON_MASS_DALTONS,
    tolerance = 1e-9
  )
  expect_true(is.na(with_fallback[[3L]]))

  without_fallback <- calculate_mz_from_lookup(
    neutral_mass = m,
    adducts = adducts,
    adduct_lookup = lookup,
    fallback = FALSE
  )
  expect_equal(without_fallback[[1L]], m + proton, tolerance = 1e-9)
  expect_true(is.na(without_fallback[[2L]]))
  expect_true(is.na(without_fallback[[3L]]))
})

test_that("lookup m/z and neutral-mass conversions are mutual inverses", {
  uni <- structured_universe(
    n_mer = c(1L, 2L),
    charges = c(1L, 2L),
    clusters = c("H2O"),
    losses = c("H2O")
  )
  lookup <- build_adduct_lookup(uni)
  m <- 212.0874

  mz <- calculate_mz_from_lookup(
    neutral_mass = m,
    adducts = lookup$adduct,
    adduct_lookup = lookup,
    fallback = FALSE
  )
  expect_false(anyNA(mz))
  back <- calculate_neutral_mass_from_lookup(
    mzs = mz,
    adducts = lookup$adduct,
    adduct_lookup = lookup,
    fallback = FALSE
  )
  expect_equal(back, rep(m, nrow(lookup)), tolerance = 1e-9)
})

test_that(".fast_component_count_keys and .fast_single_component_increments match scalar helpers", {
  comp_list <- list(
    integer(),
    c(H2O = 1L),
    c(H2O = 0L),
    c(H2O = 1L, CH3OH = 1L),
    c(CH3OH = 1L, H2O = 2L)
  )
  expect_identical(
    .fast_component_count_keys(comp_list),
    vapply(comp_list, component_count_key, character(1L))
  )
  expect_identical(.fast_component_count_keys(list()), character(0L))

  from_idx <- c(1L, 1L, 2L, 2L, 4L, 2L)
  to_idx <- c(2L, 3L, 4L, 5L, 5L, 1L)
  expect_identical(
    .fast_single_component_increments(comp_list, from_idx, to_idx),
    vapply(
      seq_along(from_idx),
      function(i) {
        single_component_increment(
          comp_list[[from_idx[[i]]]],
          comp_list[[to_idx[[i]]]]
        )
      },
      character(1L)
    )
  )
  expect_identical(
    .fast_single_component_increments(comp_list, integer(), integer()),
    character(0L)
  )

  comp_neg <- list(c(H2O = -1L), c(H2O = 1L))
  expect_identical(
    .fast_single_component_increments(comp_neg, 1L, 2L),
    NA_character_
  )
})

test_that("adduct_universe_matching and adduct_universe_config cover all edge cases", {
  # 1. build_adduct_lookup without adduct_mass_per_monomer column
  uni_no_ampm <- structured_universe(carriers = "H")
  uni_no_ampm$adduct_mass_per_monomer <- NULL
  lu_no_ampm <- build_adduct_lookup(uni_no_ampm)
  expect_equal(lu_no_ampm$adduct_mass_per_monomer, 0)

  # 2. calculate_neutral_mass_from_lookup with fallback = TRUE on unmatched adduct,
  # and calculate_mz_from_lookup with adduct_lookup = NULL
  m_fb <- calculate_neutral_mass_from_lookup(
    mzs = c(100 + proton, 100 + mass_na - ELECTRON_MASS_DALTONS),
    adducts = c("[M+H]+", "[M+Na]+"),
    adduct_lookup = lu_no_ampm,
    fallback = TRUE
  )
  expect_equal(m_fb, c(100, 100), tolerance = 1e-6)

  mz_null_lu <- calculate_mz_from_lookup(
    neutral_mass = 100,
    adducts = "[M+H]+",
    adduct_lookup = NULL
  )
  expect_equal(mz_null_lu, 100 + proton, tolerance = 1e-6)

  # 3. adduct_to_string validation and generate_adduct_hypotheses edge cases
  expect_error(
    adduct_to_string(0L, c(H = 1L), integer(), integer(), 1L),
    "n_mer must be a positive integer",
    class = "tima_validation_error"
  )
  expect_error(
    adduct_to_string(1L, c(H = 1L), integer(), integer(), 0L),
    "z must be a non-zero integer",
    class = "tima_validation_error"
  )
  expect_error(
    generate_adduct_hypotheses(
      list(M = 1L, charge_carriers = list(pos = character()), charges = list()),
      polarity = "pos"
    ),
    "empty charge_carriers/charges",
    class = "tima_validation_error"
  )
  expect_error(
    generate_adduct_hypotheses(
      list(
        M = 1L,
        charge_carriers = list(pos = "???"),
        charges = list(pos = 1L)
      ),
      polarity = "pos"
    ),
    "Unparseable charge carrier",
    class = "tima_validation_error"
  )

  # Negative mode normalization + max_clusters_per_adduct = 0 + max_losses_per_adduct = 0
  u_neg <- generate_adduct_hypotheses(
    list(
      M = 1L,
      charge_carriers = list(neg = c("H", "Na")),
      charges = list(neg = -1L)
    ),
    polarity = "neg",
    max_clusters_per_adduct = 0L,
    max_losses_per_adduct = 0L
  )
  expect_true("[M-H]-" %in% u_neg$adduct)

  # Out-of-bounds z (z_abs > 6) or impossible plausible_mz_range -> empty_adduct_universe()
  u_empty_z <- generate_adduct_hypotheses(
    list(
      M = 1L,
      charge_carriers = list(pos = "H"),
      charges = list(pos = 7L)
    ),
    polarity = "pos"
  )
  expect_identical(nrow(u_empty_z), 0L)

  u_empty_mz <- generate_adduct_hypotheses(
    list(
      M = 1L,
      charge_carriers = list(pos = "K"),
      charges = list(pos = 1L)
    ),
    polarity = "pos",
    plausible_mz_range = c(1, 10)
  )
  expect_identical(nrow(u_empty_mz), 0L)
})
