# Test Suite: calculate_mass_of_m ----

library(testthat)

## Helper Functions ----

# Helper to assert mass calculation within strict tolerance (0.0001 Da = 0.1 mDa)
# Uses constants from tima package for maximum accuracy
expect_mass_equal <- function(calculated, expected, tolerance = 0.0001) {
  expect_true(
    abs(calculated - expected) < tolerance,
    label = paste0(
      "Mass differs: calculated=",
      format(calculated, digits = 10),
      " expected=",
      format(expected, digits = 10),
      " (diff=",
      format(abs(calculated - expected), digits = 10),
      " Da)"
    )
  )
}

# Helper to assert m/z calculation within strict tolerance (0.0001 Da = 0.1 mDa)
expect_mz_equal <- function(calculated, expected, tolerance = 0.0001) {
  expect_true(
    abs(calculated - expected) < tolerance,
    label = paste0(
      "m/z differs: calculated=",
      format(calculated, digits = 10),
      " expected=",
      format(expected, digits = 10),
      " (diff=",
      format(abs(calculated - expected), digits = 10),
      " Da)"
    )
  )
}

# Helper for round-trip testing with strict tolerance
expect_round_trip <- function(original_mass, adduct, tolerance = 0.0001) {
  mz <- calculate_mz_from_mass(
    neutral_mass = original_mass,
    adduct_string = adduct
  )
  mass_back <- calculate_mass_of_m(mz = mz, adduct_string = adduct)
  expect_mass_equal(mass_back, original_mass, tolerance = tolerance)
}

## Basic mass calculation ----

# Define neutral atomic/group masses then derive charge-corrected ion offsets.
ADDUCT_MASSES <- list(
  H = ATOMIC_MONOISOTOPIC_MASS[["H"]],
  Li = ATOMIC_MONOISOTOPIC_MASS[["Li"]],
  H4N = 4 * ATOMIC_MONOISOTOPIC_MASS[["H"]] + ATOMIC_MONOISOTOPIC_MASS[["N"]],
  Na = ATOMIC_MONOISOTOPIC_MASS[["Na"]],
  Mg = ATOMIC_MONOISOTOPIC_MASS[["Mg"]],
  Cl = ATOMIC_MONOISOTOPIC_MASS[["Cl"]],
  K = ATOMIC_MONOISOTOPIC_MASS[["K"]],
  Ca = ATOMIC_MONOISOTOPIC_MASS[["Ca"]],
  HCOO = formula_mass(parse_atomic_formula("CHO2")),
  Fe = ATOMIC_MONOISOTOPIC_MASS[["Fe"]],
  CH3COO = formula_mass(parse_atomic_formula("C2H3O2")),
  Br = ATOMIC_MONOISOTOPIC_MASS[["Br"]],
  CF3COO = formula_mass(parse_atomic_formula("C2HF3O2"))
)
# Positive-carrier ion mass offsets include electron removal.
H_MASS <- ADDUCT_MASSES$H - ELECTRON_MASS_DALTONS
Na_MASS <- ADDUCT_MASSES$Na - ELECTRON_MASS_DALTONS
K_MASS <- ADDUCT_MASSES$K - ELECTRON_MASS_DALTONS
NH4_MASS <- ADDUCT_MASSES$H4N - ELECTRON_MASS_DALTONS
H2O_LOSS <- 18.010565 # Water loss (exact)
NH3_LOSS <- 17.026549 # Ammonia loss (exact)

test_that("calculate_mass_of_m calculates mass from [M+H]+", {
  mz <- 195.0877 # Caffeine [M+H]+
  mass <- calculate_mass_of_m(mz = mz, adduct_string = "[M+H]+")

  expect_type(mass, "double")
  expect_true(mass > 0)
  expect_mass_equal(mass, 195.0877 - H_MASS)
})

test_that("calculate_mass_of_m calculates mass from [M-H]-", {
  mz <- 199.0
  mass <- calculate_mass_of_m(mz = mz, adduct_string = "[M-H]-")

  expect_true(mass > 0)
  expect_mass_equal(mass, 199.0 + H_MASS)
})

test_that("calculate_mass_of_m calculates mass from [M+Na]+", {
  mz <- 223.0
  mass <- calculate_mass_of_m(mz = mz, adduct_string = "[M+Na]+")

  expect_mass_equal(mass, 223.0 - Na_MASS)
})

## Required parameters validation ----

test_that("calculate_mass_of_m requires mz parameter", {
  expect_error(
    calculate_mass_of_m(adduct_string = "[M+H]+"),
    "must be provided"
  )
})

test_that("calculate_mass_of_m requires adduct_string parameter", {
  expect_error(
    calculate_mass_of_m(mz = 100),
    "must be provided"
  )
})

## mz validation ----

test_that("calculate_mass_of_m rejects negative m/z", {
  expect_error(
    calculate_mass_of_m(mz = -100, adduct_string = "[M+H]+"),
    "Fix: Use a value between 0 and Inf",
    fixed = TRUE
  )
})

test_that("calculate_mass_of_m rejects NA m/z", {
  expect_error(
    calculate_mass_of_m(mz = NA_real_, adduct_string = "[M+H]+"),
    "mz cannot be NA"
  )
})

test_that("calculate_mass_of_m rejects NA m/z", {
  expect_error(
    calculate_mass_of_m(mz = NA, adduct_string = "[M+H]+"),
    "Invalid type for mz"
  )
})

test_that("calculate_mass_of_m rejects non-numeric m/z", {
  expect_error(
    calculate_mass_of_m(mz = "100", adduct_string = "[M+H]+"),
    "numeric"
  )
})

test_that("calculate_mass_of_m rejects multiple m/z values", {
  expect_error(
    calculate_mass_of_m(mz = c(100, 200), adduct_string = "[M+H]+"),
    "Invalid type for mz"
  )
})

## Invalid adduct handling ----

test_that("calculate_mass_of_m returns 0 for invalid adduct with warning", {
  expect_warning(
    mass <- calculate_mass_of_m(mz = 100, adduct_string = "invalid"),
    "Failed to parse"
  )
  expect_equal(mass, 0)
})

test_that("calculate_mass_of_m returns 0 for empty adduct", {
  expect_warning(
    result <- calculate_mass_of_m(mz = 100, adduct_string = ""),
    "Failed to parse"
  )
  expect_equal(result, 0)
})

## Division by zero protection ----

test_that("calculate_mass_of_m handles zero multimer count", {
  # This would require a malformed adduct that parse_adduct returns n_mer=0
  # Typically handled by parse_adduct returning failed parse
  expect_silent(parse_adduct("[M+H]+")) # Sanity check
})

test_that("calculate_mass_of_m handles zero charges", {
  # Parse_adduct should fail gracefully
  expect_warning(parse_adduct("[M]"), NA) # May or may not warn
})

## Electron mass validation ----

test_that("calculate_mass_of_m accepts custom electron mass", {
  mass <- calculate_mass_of_m(
    mz = 195.0877,
    adduct_string = "[M+H]+",
    electron_mass = 0.0005486
  )

  expect_true(mass > 0)
})

test_that("calculate_mass_of_m rejects negative electron mass", {
  expect_error(
    calculate_mass_of_m(mz = 100, adduct_string = "[M+H]+", electron_mass = -1),
    "electron_mass out of valid range"
  )
})

test_that("calculate_mass_of_m rejects non-numeric electron mass", {
  expect_error(
    calculate_mass_of_m(
      mz = 100,
      adduct_string = "[M+H]+",
      electron_mass = "0.0005"
    ),
    "single numeric value"
  )
})

## Multimer handling ----

test_that("calculate_mass_of_m handles dimer correctly", {
  neutral_mass <- 100.0
  mz_dimer <- neutral_mass * 2 + H_MASS # [2M+H]+

  mass <- calculate_mass_of_m(mz = mz_dimer, adduct_string = "[2M+H]+")
  expect_mass_equal(mass, neutral_mass)
})

test_that("calculate_mass_of_m handles trimer correctly", {
  neutral_mass <- 100.0
  mz_trimer <- neutral_mass * 3 + H_MASS # [3M+H]+

  mass <- calculate_mass_of_m(mz = mz_trimer, adduct_string = "[3M+H]+")
  expect_mass_equal(mass, neutral_mass)
})

## Multiple charges ----

test_that("calculate_mass_of_m handles doubly charged ions", {
  neutral_mass <- 500.0
  # [M+2H]2+ has m/z = (500 + 2*H_MASS) / 2
  mz_double <- (neutral_mass + 2 * H_MASS) / 2

  mass <- calculate_mass_of_m(mz = mz_double, adduct_string = "[M+2H]2+")
  expect_mass_equal(mass, neutral_mass)
})

test_that("calculate_mass_of_m handles triply charged ions", {
  neutral_mass <- 1000.0
  mz_triple <- (neutral_mass + 3 * H_MASS) / 3

  mass <- calculate_mass_of_m(mz = mz_triple, adduct_string = "[M+3H]3+")
  expect_mass_equal(mass, neutral_mass)
})

## Isotopologues ----

## Complex modifications ----

test_that("calculate_mass_of_m handles water loss", {
  neutral_mass <- 180.0634 # Glucose
  # [M+H-H2O]+ = glucose + H - H2O
  mz_loss <- neutral_mass + H_MASS - H2O_LOSS

  mass <- calculate_mass_of_m(mz = mz_loss, adduct_string = "[M+H-H2O]+")
  expect_mass_equal(mass, neutral_mass)
})

test_that("calculate_mass_of_m handles ammonia loss", {
  neutral_mass <- 150.0
  mz_loss <- neutral_mass + H_MASS - NH3_LOSS

  mass <- calculate_mass_of_m(mz = mz_loss, adduct_string = "[M+H-NH3]+")
  expect_mass_equal(mass, neutral_mass)
})

## Edge cases ----

test_that("calculate_mass_of_m handles very small masses", {
  neutral_mass <- 1.0
  mz <- neutral_mass + H_MASS

  mass <- calculate_mass_of_m(mz = mz, adduct_string = "[M+H]+")
  expect_mass_equal(mass, neutral_mass)
})

test_that("calculate_mass_of_m handles very large masses", {
  neutral_mass <- 4000.0
  mz <- neutral_mass + H_MASS

  mass <- calculate_mass_of_m(mz = mz, adduct_string = "[M+H]+")
  expect_mass_equal(mass, neutral_mass)
})

## Logging ----

test_that("calculate_mass_of_m logs warnings appropriately", {
  expect_warning(
    calculate_mass_of_m(mz = 100, adduct_string = "bad"),
    "Failed to parse"
  )
})

## Real-world metabolites ----

test_that("calculate_mass_of_m works with glucose", {
  glucose_mass <- 180.0634
  glucose_mz <- glucose_mass + Na_MASS # [M+Na]+

  mass <- calculate_mass_of_m(mz = glucose_mz, adduct_string = "[M+Na]+")
  expect_mass_equal(mass, glucose_mass)
})

test_that("calculate_mass_of_m works with caffeine", {
  caffeine_mass <- 194.0803
  caffeine_mz <- caffeine_mass + H_MASS # [M+H]+

  mass <- calculate_mass_of_m(mz = caffeine_mz, adduct_string = "[M+H]+")
  expect_mass_equal(mass, caffeine_mass)
})

test_that("calculate_mass_of_m works with cholesterol", {
  cholesterol_mass <- 386.3549
  cholesterol_mz <- cholesterol_mass + NH4_MASS # [M+H4N]+

  mass <- calculate_mass_of_m(mz = cholesterol_mz, adduct_string = "[M+H4N]+")
  expect_mass_equal(mass, cholesterol_mass)
})

## Performance ----

test_that("calculate_mass_of_m is fast for batch processing", {
  mz_values <- runif(1000, 100, 1000)

  start_time <- Sys.time()
  masses <- vapply(
    mz_values,
    function(mz) {
      calculate_mass_of_m(mz = mz, adduct_string = "[M+H]+")
    },
    numeric(1L)
  )
  elapsed <- as.numeric(Sys.time() - start_time, units = "secs")

  # ~1 s for 1000 calls on a laptop
  expect_fast(elapsed, 1)
  expect_equal(length(masses), 1000)
})

test_that("calculate_mass_of_m_batch matches scalar implementation", {
  adducts <- c(
    "[M+H]+",
    "[M+Na]+",
    "[M+H]+",
    "[M-H]-",
    "[M+Na]+"
  )
  mzs <- c(123.4567, 145.4421, 200.2, 199.0, 180.0634 + Na_MASS)

  expected <- vapply(
    seq_along(adducts),
    function(i) {
      calculate_mass_of_m(mz = mzs[[i]], adduct_string = adducts[[i]])
    },
    numeric(1L)
  )
  actual <- calculate_mass_of_m_batch(adducts = adducts, mzs = mzs)

  expect_equal(actual, expected, tolerance = 1e-10)
})

test_that("calculate_mass_of_m_batch handles scalar mz and unparseable adducts", {
  adducts <- c("[M+H]+", "invalid", NA_character_, "[M+Na]+")
  out <- calculate_mass_of_m_batch(adducts = adducts, mzs = 0)

  expect_equal(length(out), length(adducts))
  expect_true(is.finite(out[[1L]]))
  expect_true(is.na(out[[2L]]))
  expect_true(is.na(out[[3L]]))
  expect_true(is.finite(out[[4L]]))
})

# Test Suite: calculate_mz_from_mass ----

## Basic m/z calculation ----

test_that("calculate_mz_from_mass calculates m/z from neutral mass [M+H]+", {
  neutral_mass <- 194.0803 # Caffeine
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+H]+"
  )

  expect_type(mz, "double")
  expect_true(mz > 0)
  # Expected m/z: (mass + H_MASS + electron) / 1
  expected_mz <- (neutral_mass + H_MASS) / 1
  expect_mz_equal(mz, expected_mz)
})

test_that("calculate_mz_from_mass calculates m/z [M+Na]+", {
  neutral_mass <- 180.0634 # Glucose
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+Na]+"
  )

  expect_true(mz > 0)
  # Expected: (mass + Na_MASS + electron) / 1
  expected_mz <- (neutral_mass + Na_MASS) / 1
  expect_mz_equal(mz, expected_mz)
})

test_that("calculate_mz_from_mass calculates m/z [M-H]-", {
  neutral_mass <- 200.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M-H]-"
  )

  expect_true(mz > 0)
  expect_true(abs(mz - 199.0) < 0.1)
})

## Required parameters validation ----

test_that("calculate_mz_from_mass requires neutral_mass parameter", {
  expect_error(
    calculate_mz_from_mass(adduct_string = "[M+H]+"),
    "must be provided"
  )
})

test_that("calculate_mz_from_mass requires adduct_string parameter", {
  expect_error(
    calculate_mz_from_mass(neutral_mass = 100),
    "must be provided"
  )
})

## Mass validation ----

test_that("calculate_mz_from_mass rejects negative mass", {
  expect_error(
    calculate_mz_from_mass(neutral_mass = -100, adduct_string = "[M+H]+"),
    "neutral_mass out of valid range"
  )
})

test_that("calculate_mz_from_mass rejects non-numeric mass", {
  expect_error(
    calculate_mz_from_mass(neutral_mass = "100", adduct_string = "[M+H]+"),
    "numeric"
  )
})

## Invalid adduct handling ----

test_that("calculate_mz_from_mass returns 0 for invalid adduct with warning", {
  expect_warning(
    mz <- calculate_mz_from_mass(neutral_mass = 100, adduct_string = "invalid"),
    "Failed to parse"
  )
  expect_equal(mz, 0)
})

## Multimer handling ----

test_that("calculate_mz_from_mass handles dimer [2M+H]+", {
  neutral_mass <- 100.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[2M+H]+"
  )

  # Expected: (2*100 + H_MASS + electron) / 1
  expected_mz <- (2 * neutral_mass + H_MASS) / 1
  expect_mz_equal(mz, expected_mz)
})

test_that("calculate_mz_from_mass handles trimer [3M+H]+", {
  neutral_mass <- 100.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[3M+H]+"
  )

  # Expected: (3*100 + H_MASS + electron) / 1
  expected_mz <- (3 * neutral_mass + H_MASS) / 1
  expect_mz_equal(mz, expected_mz)
})

## Multiple charges ----

test_that("calculate_mz_from_mass handles doubly charged [M+2H]2+", {
  neutral_mass <- 500.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+2H]2+"
  )

  # Expected: (500 + 2*H_MASS + 2*electron) / 2
  expected_mz <- (neutral_mass + 2 * H_MASS) / 2
  expect_mz_equal(mz, expected_mz)
})

test_that("calculate_mz_from_mass handles triply charged [M+3H]3+", {
  neutral_mass <- 1000.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+3H]3+"
  )

  # Expected: (1000 + 3*H_MASS + 3*electron) / 3
  expected_mz <- (neutral_mass + 3 * H_MASS) / 3
  expect_mz_equal(mz, expected_mz)
})

## Isotopologue handling ----

test_that("calculate_mz_from_mass handles M+1 isotopologue [M1+H]+", {
  neutral_mass <- 200.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M1+H]+"
  )

  # Expected: ((200 + 1.007825) / 1) - 1 = 200.007825 Da (after isotope shift subtraction)
  expect_type(mz, "double")
  expect_true(mz > 0)
})

test_that("calculate_mz_from_mass handles M+2 isotopologue [M2+H]+", {
  neutral_mass <- 200.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M2+H]+"
  )

  expect_type(mz, "double")
  expect_true(mz > 0)
})

test_that("calculate_mz_from_mass handles M+1 alternative notation [M+1+H]+", {
  neutral_mass <- 150.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+1+H]+"
  )

  expect_type(mz, "double")
  expect_true(mz > 0)
})

test_that("calculate_mz_from_mass handles dimer with M+1 [2M1+Na]+", {
  neutral_mass <- 100.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[2M1+Na]+"
  )

  # Expected: ((2*100 + 22.989) / 1) - 1 = 221.989
  expect_type(mz, "double")
  expect_true(mz > 0)
})

## Complex modifications ----

test_that("calculate_mz_from_mass handles water loss [M+H-H2O]+", {
  neutral_mass <- 180.0634 # Glucose
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+H-H2O]+"
  )

  # Expected: (180.0634 + H_MASS - H2O_LOSS + electron) / 1
  expected_mz <- (neutral_mass + H_MASS - H2O_LOSS) / 1
  expect_mz_equal(mz, expected_mz)
})

test_that("calculate_mz_from_mass handles ammonia loss [M+H-NH3]+", {
  neutral_mass <- 150.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+H-NH3]+"
  )

  # Expected: (150 + H_MASS - NH3_LOSS + electron) / 1
  expected_mz <- (neutral_mass + H_MASS - NH3_LOSS) / 1
  expect_mz_equal(mz, expected_mz)
})

## Round-trip calculations ----

test_that("calculate_mz_from_mass and calculate_mass_of_m are inverses [M+H]+", {
  expect_round_trip(122.45, "[M+H]+")
})

test_that("round-trip works for [M+Na]+", {
  expect_round_trip(180.0634, "[M+Na]+")
})

test_that("round-trip works for [2M+H]+", {
  expect_round_trip(100.0, "[2M+H]+")
})

test_that("round-trip works for [M+2H]2+", {
  expect_round_trip(500.0, "[M+2H]2+")
})

test_that("round-trip works for [M1+H]+", {
  expect_round_trip(200.0, "[M1+H]+")
})

test_that("round-trip works for [M+H-H2O]+", {
  expect_round_trip(180.0634, "[M+H-H2O]+")
})

## Edge cases ----

test_that("calculate_mz_from_mass handles very small masses", {
  neutral_mass <- 1.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+H]+"
  )

  expect_true(mz > 0)
  expected_mz <- (neutral_mass + H_MASS) / 1
  expect_mz_equal(mz, expected_mz)
})

test_that("calculate_mz_from_mass handles very large masses", {
  neutral_mass <- 4000.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+H]+"
  )

  expect_true(mz > 0)
  expected_mz <- (neutral_mass + H_MASS) / 1
  expect_mz_equal(mz, expected_mz)
})

## Consistency with real metabolites ----

test_that("calculate_mz_from_mass works with glucose", {
  glucose_mass <- 180.0634
  # Expected: (mass + Na_MASS + electron) / 1
  expected_mz <- (glucose_mass + Na_MASS) / 1

  mz <- calculate_mz_from_mass(
    neutral_mass = glucose_mass,
    adduct_string = "[M+Na]+"
  )
  expect_mz_equal(mz, expected_mz)
})

test_that("calculate_mz_from_mass works with caffeine", {
  caffeine_mass <- 194.0803
  # Expected: (mass + H_MASS + electron) / 1
  expected_mz <- (caffeine_mass + H_MASS) / 1

  mz <- calculate_mz_from_mass(
    neutral_mass = caffeine_mass,
    adduct_string = "[M+H]+"
  )
  expect_mz_equal(mz, expected_mz)
})

test_that("calculate_mz_from_mass works with cholesterol", {
  cholesterol_mass <- 386.3549
  # Expected: (mass + NH4_MASS + electron) / 1
  expected_mz <- (cholesterol_mass + NH4_MASS) / 1

  mz <- calculate_mz_from_mass(
    neutral_mass = cholesterol_mass,
    adduct_string = "[M+H4N]+"
  )
  expect_mz_equal(mz, expected_mz)
})

## Isotopologues ----

test_that("calculate_mass_of_m correctly handles M+1 isotope [M1+H]+", {
  # Test with glucose M+1
  # Glucose exact mass: 180.0634 Da
  # [M1+H]+ m/z calculation:
  # From mass: ((180.0634 + H_MASS) / 1) - 1 = 180.0707
  # To mass: should recover 180.0634 Da

  glucose_mass <- 180.0634
  mz_m1 <- calculate_mz_from_mass(
    neutral_mass = glucose_mass,
    adduct_string = "[M1+H]+"
  )

  # Reverse calculation
  mass_calculated <- calculate_mass_of_m(
    mz = mz_m1,
    adduct_string = "[M1+H]+"
  )

  expect_mz_equal(mass_calculated, glucose_mass)
})

test_that("calculate_mass_of_m correctly handles M+2 isotope [M2+Na]+", {
  # Test M+2 with sodium adduct
  neutral_mass <- 200.0
  mz_m2 <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M2+Na]+"
  )

  mass_calculated <- calculate_mass_of_m(
    mz = mz_m2,
    adduct_string = "[M2+Na]+"
  )

  expect_mz_equal(mass_calculated, neutral_mass)
})

test_that("calculate_mass_of_m handles isotope alternative notation [M+1+H]+", {
  neutral_mass <- 150.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M+1+H]+"
  )

  mass_back <- calculate_mass_of_m(
    mz = mz,
    adduct_string = "[M+1+H]+"
  )

  expect_mz_equal(mass_back, neutral_mass)
})

test_that("isotope shifts are correctly subtracted in m/z calculation", {
  # For [M1+H]+, the m/z formula is: ((M + H_MASS) / 1) + ISOTOPE_SHIFT
  # The isotope shift (1.0033548 Da) is added to get the higher m/z
  neutral_mass <- 100.0
  mz_m0 <- calculate_mz_from_mass(neutral_mass, "[M+H]+")
  mz_m1 <- calculate_mz_from_mass(neutral_mass, "[M1+H]+")

  # M+1 should be exactly ISOTOPE_MASS_SHIFT_DALTONS higher than M+0
  expect_equal(mz_m1 - mz_m0, ISOTOPE_MASS_SHIFT_DALTONS, tolerance = 1e-6)
})

test_that("isotope calculations work with multiple charges [M2+2H]2+", {
  neutral_mass <- 500.0
  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M2+2H]2+"
  )

  mass_back <- calculate_mass_of_m(
    mz = mz,
    adduct_string = "[M2+2H]2+"
  )

  expect_mz_equal(mass_back, neutral_mass)
})

test_that("isotope calculations work with dimers [2M1+Na]+", {
  neutral_mass <- 100.0

  # Calculate expected m/z for dimer M+1
  # Formula: ((2 * M + Na_MASS) / 1) + ISOTOPE_SHIFT
  expected_mz <- ((2 * neutral_mass + Na_MASS) / 1) + ISOTOPE_MASS_SHIFT_DALTONS

  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[2M1+Na]+"
  )

  expect_mz_equal(mz, expected_mz)

  # Verify round-trip
  mass_back <- calculate_mass_of_m(
    mz = mz,
    adduct_string = "[2M1+Na]+"
  )

  expect_mz_equal(mass_back, neutral_mass)
})

test_that("M+0 and monoisotopic calculations are identical", {
  neutral_mass <- 122.45

  # M+0 and M (no isotope designation) should give same results
  # Both have n_iso = 0, so no isotope shift is applied
  mz_m <- calculate_mz_from_mass(neutral_mass, "[M+H]+")
  mz_m0 <- calculate_mz_from_mass(neutral_mass, "[M0+H]+")

  expect_equal(mz_m, mz_m0)
})

test_that("isotope calculations work in negative mode [M1-H]-", {
  neutral_mass <- 150.0

  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M1-H]-"
  )

  mass_back <- calculate_mass_of_m(
    mz = mz,
    adduct_string = "[M1-H]-"
  )

  expect_mz_equal(mass_back, neutral_mass)
})

test_that("isotope with water loss [M1+H-H2O]+ calculates correctly", {
  # Test combined isotope and neutral loss
  neutral_mass <- 180.0634 # Glucose

  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M1+H-H2O]+"
  )

  mass_back <- calculate_mass_of_m(
    mz = mz,
    adduct_string = "[M1+H-H2O]+"
  )

  expect_mz_equal(mass_back, neutral_mass)
})

test_that("large isotope shifts work correctly [M13+H]+", {
  # For fully 13C-labeled glucose (6 carbons)
  # Or other heavily labeled compounds
  neutral_mass <- 180.0634

  mz <- calculate_mz_from_mass(
    neutral_mass = neutral_mass,
    adduct_string = "[M13+H]+"
  )

  # M+13 should be 13 * ISOTOPE_MASS_SHIFT_DALTONS more than M+0 in m/z
  mz_m0 <- calculate_mz_from_mass(neutral_mass, "[M+H]+")
  expect_equal(
    mz - mz_m0,
    13.0 * ISOTOPE_MASS_SHIFT_DALTONS,
    tolerance = 1e-6
  )

  # Verify round-trip
  mass_back <- calculate_mass_of_m(
    mz = mz,
    adduct_string = "[M13+H]+"
  )

  expect_mz_equal(mass_back, neutral_mass)
})

test_that("isotope annotation distinguishes from regular mass differences", {
  # Verify that M+1 isotope gives different m/z than M+Na
  # Both add mass, but in different ways
  neutral_mass <- 100.0

  mz_m1 <- calculate_mz_from_mass(neutral_mass, "[M1+H]+")
  mz_mna <- calculate_mz_from_mass(neutral_mass, "[M+Na]+")

  # These should be different values
  expect_false(abs(mz_m1 - mz_mna) < 0.01)

  # M+1 with H should be less than M with Na
  # [M1+H]+ = ((100 + 1.008) / 1) - 1 = 100.008
  # [M+Na]+ = ((100 + 22.990) / 1) = 122.990
  expect_lt(mz_m1, mz_mna)
})

test_that("realistic 13C-glucose example", {
  # 13C6-glucose (all 6 carbons labeled)
  # Natural glucose: 180.0634 Da
  # When measuring 13C6-glucose, the M+6 peak appears at higher m/z
  # But we annotate using natural mass with M6 designation

  natural_glucose <- 180.0634

  # The m/z for [M6+H]+ of natural glucose mass
  # Formula: ((180.0634 + H_MASS) / 1) + 6 * ISOTOPE_SHIFT
  mz_m6 <- calculate_mz_from_mass(
    neutral_mass = natural_glucose,
    adduct_string = "[M6+H]+"
  )

  # Should be 6 * ISOTOPE_MASS_SHIFT_DALTONS higher than M+0
  mz_m0 <- calculate_mz_from_mass(natural_glucose, "[M+H]+")
  expect_equal(
    mz_m6 - mz_m0,
    6.0 * ISOTOPE_MASS_SHIFT_DALTONS,
    tolerance = 1e-6
  )

  # Verify we can back-calculate the natural mass
  mass_back <- calculate_mass_of_m(
    mz = mz_m6,
    adduct_string = "[M6+H]+"
  )

  expect_mz_equal(mass_back, natural_glucose)
})

test_that("isotope round-trips work for all common adducts", {
  neutral_mass <- 200.0
  isotope_adducts <- c(
    "[M1+H]+",
    "[M1+Na]+",
    "[M1+K]+",
    "[M1-H]-",
    "[M2+H]+",
    "[2M1+H]+",
    "[M1+2H]2+"
  )

  invisible(vapply(
    X = isotope_adducts,
    FUN = function(adduct) {
      mz <- calculate_mz_from_mass(neutral_mass, adduct)
      mass_back <- calculate_mass_of_m(mz, adduct)
      expect_mz_equal(mass_back, neutral_mass)
      TRUE
    },
    FUN.VALUE = logical(1L)
  ))
})

# Test Suite: degenerate adducts, batch converters and validators ----

# Electron mass close enough to CODATA (< 1 %) to avoid the validator warning,
# but not identical, so calculate_mass_of_m() takes the fully validated path.
ALT_ELECTRON_MASS <- ELECTRON_MASS_DALTONS * (1 + 1e-3)

test_that("calculate_mass_of_m returns 0 for zero multimer or zero charge", {
  # parse_adduct() yields n_mer = 0 for "[0M+H]+" and n_charges = 0 for
  # "[M+H]0+"; both would divide by zero.
  for (e_mass in c(ELECTRON_MASS_DALTONS, ALT_ELECTRON_MASS)) {
    expect_identical(
      suppressWarnings(calculate_mass_of_m(
        mz = 200,
        adduct_string = "[0M+H]+",
        electron_mass = e_mass
      )),
      0
    )
    expect_identical(
      suppressWarnings(calculate_mass_of_m(
        mz = 200,
        adduct_string = "[M+H]0+",
        electron_mass = e_mass
      )),
      0
    )
  }
})

test_that("calculate_mass_of_m logs zero-charge adducts without R warnings", {
  expect_no_warning(calculate_mass_of_m(mz = 200, adduct_string = "[0M+H]+"))
  expect_no_warning(calculate_mass_of_m(mz = 200, adduct_string = "[M+H]0+"))
  expect_no_warning(validate_mz(MAX_MASS_DALTONS + 1))
  expect_no_warning(validate_electron_mass(ELECTRON_MASS_DALTONS * 1.5))
})

test_that("calculate_mass_of_m returns 0 when the result is not finite", {
  local_mocked_bindings(
    parse_adduct = function(...) {
      c(
        n_mer = 1,
        n_iso = 0,
        los_add_clu = Inf,
        n_charges = 1,
        charge = 1
      )
    }
  )
  for (e_mass in c(ELECTRON_MASS_DALTONS, ALT_ELECTRON_MASS)) {
    expect_identical(
      suppressWarnings(calculate_mass_of_m(
        mz = 200,
        adduct_string = "[M+X]+",
        electron_mass = e_mass
      )),
      0
    )
  }
})

test_that("validated path applies the signed electron correction exactly", {
  m <- 412.2
  e_mass <- ALT_ELECTRON_MASS
  h <- ADDUCT_MASSES$H

  # [M+2H]2+: m/z = (M + 2H - 2e) / 2; [M-2H]2-: m/z = (M - 2H + 2e) / 2;
  # [3M+Na]+: m/z = 3M + Na - e.
  cases <- list(
    list(adduct = "[M+2H]2+", mz = (m + 2 * h - 2 * e_mass) / 2),
    list(adduct = "[M-2H]2-", mz = (m - 2 * h + 2 * e_mass) / 2),
    list(adduct = "[3M+Na]+", mz = 3 * m + ADDUCT_MASSES$Na - e_mass)
  )
  for (case in cases) {
    expect_equal(
      calculate_mass_of_m(
        mz = case$mz,
        adduct_string = case$adduct,
        electron_mass = e_mass
      ),
      m,
      tolerance = 1e-10
    )
    expect_equal(
      calculate_mz_from_mass(
        neutral_mass = m,
        adduct_string = case$adduct,
        electron_mass = e_mass
      ),
      case$mz,
      tolerance = 1e-10
    )
  }

  # Changing only the electron mass shifts M by z * delta_e / n_mer.
  mz <- 500
  delta <- calculate_mass_of_m(mz, "[2M-3H]3-", electron_mass = e_mass) -
    calculate_mass_of_m(mz, "[2M-3H]3-")
  # Absolute check: delta (~1e-6 Da) comes from subtracting ~250 Da values.
  expect_lt(abs(delta - (-3 * (e_mass - ELECTRON_MASS_DALTONS) / 2)), 1e-10)
})

test_that("calculate_mz_from_mass returns 0 for zero-charge adducts", {
  expect_identical(calculate_mz_from_mass(200, "[M+H]0+"), 0)
})

test_that("calculate_mass_of_m_batch skips zero-multimer and zero-charge", {
  adducts <- c("[M+H]+", "[0M+H]+", "[M+Na]+", "[M+H]0+", "", "[M+H]+")
  mzs <- c(201, 300, 223, 400, 500, 101)
  out <- calculate_mass_of_m_batch(adducts = adducts, mzs = mzs)

  expect_equal(
    out,
    c(201 - H_MASS, NA, 223 - Na_MASS, NA, NA, 101 - H_MASS),
    tolerance = 1e-10
  )
})

test_that("calculate_mz_from_mass_batch matches hand-computed m/z", {
  m <- c(180.0634, 180.0634, 300, 300, 150, 150)
  adducts <- c(
    "[M+H]+",
    "[2M+Na]+",
    "[M+2H]2+",
    "[M-H]-",
    "[M1+H]+",
    "[M2+2H]2+"
  )
  expected <- c(
    m[[1L]] + H_MASS,
    2 * m[[2L]] + Na_MASS,
    (m[[3L]] + 2 * H_MASS) / 2,
    m[[4L]] - H_MASS,
    m[[5L]] + H_MASS + ISOTOPE_MASS_SHIFT_DALTONS,
    (m[[6L]] + 2 * H_MASS + 2 * ISOTOPE_MASS_SHIFT_DALTONS) / 2
  )

  out <- calculate_mz_from_mass_batch(neutral_masses = m, adducts = adducts)
  expect_equal(out, expected, tolerance = 1e-10)
  # Agrees element-wise with the scalar implementation.
  expect_equal(
    out,
    mapply(calculate_mz_from_mass, m, adducts, USE.NAMES = FALSE),
    tolerance = 1e-10
  )
  # And the batch inverse recovers the neutral masses.
  expect_equal(
    calculate_mass_of_m_batch(adducts = adducts, mzs = out),
    m,
    tolerance = 1e-10
  )
})

test_that("calculate_mz_from_mass_batch recycles a scalar adduct", {
  m <- c(100, 200, 300)
  expect_equal(
    calculate_mz_from_mass_batch(neutral_masses = m, adducts = "[M+Na]+"),
    m + Na_MASS,
    tolerance = 1e-10
  )
})

test_that("calculate_mz_from_mass_batch yields NA for unusable rows only", {
  m <- c(100, NA, 300, 400, 500, 600)
  adducts <- c("[M+H]+", "[M+H]+", NA, "invalid", "[M+H]0+", "[M+K]+")
  out <- calculate_mz_from_mass_batch(neutral_masses = m, adducts = adducts)

  expect_equal(
    out,
    c(100 + H_MASS, NA, NA, NA, NA, 600 + K_MASS),
    tolerance = 1e-10
  )
  expect_true(all(is.na(calculate_mz_from_mass_batch(
    neutral_masses = c(NA_real_, NA_real_),
    adducts = "[M+H]+"
  ))))
})

test_that("validate_mz accepts the max-mass boundary and errors below 0", {
  expect_invisible(validate_mz(MAX_MASS_DALTONS))
  expect_true(validate_mz(MAX_MASS_DALTONS))
  # Above the typical range it only logs; it does not error.
  expect_true(suppressWarnings(validate_mz(MAX_MASS_DALTONS * 2)))
  expect_error(validate_mz(-1))
})

test_that("validate_electron_mass bounds the electron mass", {
  expect_true(validate_electron_mass(ELECTRON_MASS_DALTONS))
  expect_true(validate_electron_mass(ALT_ELECTRON_MASS))
  # Off by > 1 % only logs a warning.
  expect_true(suppressWarnings(
    validate_electron_mass(ELECTRON_MASS_DALTONS * 1.5)
  ))
  expect_error(validate_electron_mass(0.002))
  expect_error(validate_electron_mass(-1e-4))

  # Doubly charged isotopologue round-trip: isotope shift is divided by |z|,
  # not subtracted directly from m/z before multiplying by |z|.
  m_iso2 <- 400.0
  mz_iso2 <- calculate_mz_from_mass(m_iso2, "[M1+2H]2+")
  expect_equal(
    mz_iso2,
    (m_iso2 + 2 * H_MASS + ISOTOPE_MASS_SHIFT_DALTONS) / 2,
    tolerance = 1e-10
  )
  expect_equal(
    calculate_mass_of_m(mz_iso2, "[M1+2H]2+"),
    m_iso2,
    tolerance = 1e-10
  )
  mz_iso2_alt <- calculate_mz_from_mass(
    m_iso2,
    "[M1+2H]2+",
    electron_mass = ALT_ELECTRON_MASS
  )
  expect_equal(
    calculate_mass_of_m(
      mz_iso2_alt,
      "[M1+2H]2+",
      electron_mass = ALT_ELECTRON_MASS
    ),
    m_iso2,
    tolerance = 1e-10
  )
})

test_that("calculate_mass_of_m returns NA for a negative neutral mass", {
  expect_true(is.na(calculate_mass_of_m(mz = 10, adduct_string = "[M+K]+")))
  expect_true(is.na(calculate_mass_of_m(
    mz = 10,
    adduct_string = "[M+K]+",
    electron_mass = ELECTRON_MASS_DALTONS * (1 + 1e-12)
  )))
})

test_that(".parse_adduct_batch_matrix returns NA rows for empty or invalid entries", {
  mat <- .parse_adduct_batch_matrix(c("", NA_character_, "[M+H]+"))
  expect_true(all(is.na(mat[, 1L])))
  expect_true(all(is.na(mat[, 2L])))
  expect_true(all(is.finite(mat[, 3L])))
})

test_that("calculate_mass_of_m handles NA adduct cleanly without fast-path crash", {
  suppressWarnings(
    res <- calculate_mass_of_m(mz = 100, adduct_string = NA_character_)
  )
  expect_identical(res, 0)
})

test_that("calculate_mass_of_m returns exact zero (not NA) when neutral mass is zero", {
  h_ion_mz <- ATOMIC_MONOISOTOPIC_MASS[["H"]] - ELECTRON_MASS_DALTONS
  expect_equal(
    calculate_mass_of_m(mz = h_ion_mz, adduct_string = "[M+H]+"),
    0,
    tolerance = 1e-15
  )
})

## Mass core helpers (P2.3 split) ----

test_that(".is_positive_finite_scalar accepts only one finite positive number", {
  expect_true(.is_positive_finite_scalar(1e-9))
  expect_true(.is_positive_finite_scalar(5000L))
  expect_false(.is_positive_finite_scalar(0))
  expect_false(.is_positive_finite_scalar(-1))
  expect_false(.is_positive_finite_scalar(NA_real_))
  expect_false(.is_positive_finite_scalar(Inf))
  expect_false(.is_positive_finite_scalar(c(1, 2)))
  expect_false(.is_positive_finite_scalar(numeric()))
  expect_false(.is_positive_finite_scalar("100"))
})

test_that(".is_scalar_mass_fast_path requires default electron mass and scalars", {
  expect_true(.is_scalar_mass_fast_path(100, "[M+H]+", ELECTRON_MASS_DALTONS))
  expect_false(.is_scalar_mass_fast_path(100, "[M+H]+", 0.0006))
  expect_false(.is_scalar_mass_fast_path(100, "", ELECTRON_MASS_DALTONS))
  expect_false(.is_scalar_mass_fast_path(
    100,
    c("[M+H]+", "[M+Na]+"),
    ELECTRON_MASS_DALTONS
  ))
  expect_false(.is_scalar_mass_fast_path(0, "[M+H]+", ELECTRON_MASS_DALTONS))
})

test_that(".has_valid_mass_components logs path-specific texts", {
  log_env <- new.env(parent = emptyenv())
  log_env$msgs <- character()
  local_mocked_bindings(log_error = function(msg, ...) {
    log_env$msgs <- c(log_env$msgs, sprintf(msg, ...))
    invisible(NULL)
  })
  ok <- parse_adduct("[M+H]+")
  zero_mer <- replace(ok, "n_mer", 0)
  zero_z <- replace(ok, "n_charges", 0)

  expect_true(.has_valid_mass_components(ok, "[M+H]+", fast_path = TRUE))
  expect_length(log_env$msgs, 0L)

  expect_false(.has_valid_mass_components(zero_mer, "a", fast_path = TRUE))
  expect_false(.has_valid_mass_components(zero_z, "b", fast_path = TRUE))
  expect_false(.has_valid_mass_components(zero_mer, "c", fast_path = FALSE))
  expect_false(.has_valid_mass_components(zero_z, "d", fast_path = FALSE))
  expect_match(
    log_env$msgs[[1L]],
    "Invalid adduct components for 'a'",
    fixed = TRUE
  )
  expect_match(
    log_env$msgs[[2L]],
    "Invalid adduct components for 'b'",
    fixed = TRUE
  )
  expect_match(log_env$msgs[[3L]], "n_mer = 0) in adduct 'c'", fixed = TRUE)
  expect_match(log_env$msgs[[4L]], "n_charges = 0) in adduct 'd'", fixed = TRUE)
})

test_that("calculate_mass_of_m gives identical values on fast and validated paths", {
  for (adduct in c("[M+H]+", "[M-H]-", "[2M+Na]+", "[M1-H2O+2H]2+")) {
    fast <- calculate_mass_of_m(300.1, adduct)
    # A numerically equal but non-identical electron mass forces validation.
    slow <- calculate_mass_of_m(
      300.1,
      adduct,
      electron_mass = ELECTRON_MASS_DALTONS + 0
    )
    expect_identical(fast, slow)
    expect_identical(
      slow,
      calculate_neutral_mass_formula(
        mz = 300.1,
        n_charges = parse_adduct(adduct)[["n_charges"]],
        charge_sign = parse_adduct(adduct)[["charge"]],
        n_iso = parse_adduct(adduct)[["n_iso"]],
        mass_modifications = parse_adduct(adduct)[["los_add_clu"]],
        n_mer = parse_adduct(adduct)[["n_mer"]],
        electron_mass = ELECTRON_MASS_DALTONS
      )
    )
  }
})

test_that("calculate_mass_of_m returns 0 for zero multimer or zero charge", {
  expect_identical(calculate_mass_of_m(100, "[0M+H]+"), 0)
  expect_identical(
    calculate_mass_of_m(100, "[0M+H]+", electron_mass = 0.0005),
    0
  )
})

test_that("calculate_mass_of_m validates inputs outside the fast path", {
  expect_error(calculate_mass_of_m(-1, "[M+H]+"), class = "tima_error")
  expect_error(calculate_mass_of_m(NA_real_, "[M+H]+"))
  expect_error(calculate_mass_of_m(c(100, 200), "[M+H]+"))
  expect_error(
    calculate_mass_of_m(100, "[M+H]+", electron_mass = 0.002),
    class = "tima_error"
  )
  expect_warning(
    res <- calculate_mass_of_m(100, "not an adduct"),
    "Failed to parse adduct 'not an adduct'"
  )
  expect_identical(res, 0)
})

test_that(".parse_batch_adduct parses strings and skips non-strings", {
  expect_null(.parse_batch_adduct(NA_character_, FALSE))
  expect_null(.parse_batch_adduct("", FALSE))
  expect_null(.parse_batch_adduct(1, FALSE))
  expect_null(.parse_batch_adduct(c("[M+H]+", "[M+Na]+"), FALSE))
  expect_identical(
    .parse_batch_adduct("[M+H]+", TRUE),
    parse_adduct("[M+H]+")
  )
  expect_no_warning(.parse_batch_adduct("Na", suppress_warn = TRUE))
})

test_that(".is_unusable_batch_parse honors require_mer", {
  ok <- parse_adduct("[M+H]+")
  zero_mer <- replace(ok, "n_mer", 0)
  expect_true(.is_unusable_batch_parse(NULL, TRUE))
  expect_true(.is_unusable_batch_parse(create_failed_parse_result(), FALSE))
  expect_true(.is_unusable_batch_parse(zero_mer, TRUE))
  expect_false(.is_unusable_batch_parse(zero_mer, FALSE))
  expect_true(.is_unusable_batch_parse(replace(ok, "n_charges", 0), FALSE))
  expect_false(.is_unusable_batch_parse(ok, TRUE))
})

test_that(".adduct_batch_row builds the coefficient column", {
  p <- parse_adduct("[2M1-H]-")
  row <- .adduct_batch_row(
    "[2M1-H]-",
    electron_mass = ELECTRON_MASS_DALTONS,
    require_mer = TRUE,
    suppress_warn = FALSE
  )
  expect_identical(
    row,
    c(
      p[["n_charges"]],
      p[["n_mer"]],
      p[["n_iso"]] * ISOTOPE_MASS_SHIFT_DALTONS,
      p[["los_add_clu"]],
      -ELECTRON_MASS_DALTONS
    )
  )
  expect_identical(
    .adduct_batch_row("[0M+H]+", ELECTRON_MASS_DALTONS, TRUE, FALSE),
    rep(NA_real_, 5L)
  )
  expect_false(anyNA(
    .adduct_batch_row("[0M+H]+", ELECTRON_MASS_DALTONS, FALSE, FALSE)
  ))
})
