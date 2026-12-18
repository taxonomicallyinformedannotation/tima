test_that("typed adduct lookup recovers inside-multimer neutral mass", {
  proton <- ATOMIC_MONOISOTOPIC_MASS[["H"]] - ELECTRON_MASS_DALTONS
  h2o <- 2 * ATOMIC_MONOISOTOPIC_MASS[["H"]] + ATOMIC_MONOISOTOPIC_MASS[["O"]]
  M <- 212.0874
  mz_inside <- 2 * (M - h2o) + proton

  uni <- build_adduct_universe(
    adducts_list = list(
      M = c(1L, 2L),
      charge_carriers = list(pos = c("H")),
      charges = list(pos = c(1L))
    ),
    clusters_list = list(pos = character()),
    neutral_losses_list = c("H2O"),
    polarity = "pos"
  )
  lookup <- build_adduct_lookup(uni)

  recovered <- calculate_neutral_mass_from_lookup(
    mzs = mz_inside,
    adducts = "[2(M-H2O)+H]+",
    adduct_lookup = lookup,
    fallback = FALSE
  )

  expect_equal(recovered, M, tolerance = 1e-7)
})

test_that("calculate_mz_from_lookup falls back to batch conversion for unmatched adducts", {
  lookup <- build_adduct_lookup_from_strings(character(0))

  neutral_mass <- c(122.45, 145.44)
  adducts <- c("[M+H]+", "[M+Na]+")
  expected <- c(
    calculate_mz_from_mass(122.45, "[M+H]+"),
    calculate_mz_from_mass(145.44, "[M+Na]+")
  )

  recovered <- calculate_mz_from_lookup(
    neutral_mass = neutral_mass,
    adducts = adducts,
    adduct_lookup = lookup,
    fallback = TRUE
  )

  expect_equal(recovered, expected, tolerance = 1e-9)
})
