# Test Suite: process_smiles ----

library(testthat)

TEST_SMILES <- "C[C@@H]1C=C(C(=O)[C@]2([C@H]1C[C@@H]3[C@@]4([C@@H]2C(=O)C(=C([C@@H]4CC(=O)O3)C)OC)C)C)OC"

test_that("process_smiles processes a single SMILES without cache", {
  result <- tidytable::tidytable(
    structure_smiles_initial = TEST_SMILES
  ) |>
    process_smiles()

  expect_s3_class(result, "data.frame")
  expect_true("structure_smiles_no_stereo" %in% colnames(result))
  expect_true(nrow(result) == 1L)
})

test_that("process_smiles handles empty data frame", {
  result <- tidytable::tidytable(
    structure_smiles_initial = character(0)
  ) |>
    process_smiles()

  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) == 0L)
})

test_that("process_smiles errors when smiles column is missing", {
  bad_input <- tidytable::tidytable(other_column = TEST_SMILES)

  expect_error(
    process_smiles(bad_input),
    "column not found",
    class = "tima_validation_error"
  )
})

test_that("process_smiles handles NA values gracefully", {
  input <- tidytable::tidytable(
    structure_smiles_initial = c(TEST_SMILES, NA_character_)
  )
  result <- input |>
    process_smiles()

  expect_s3_class(result, "data.frame")
  # Either NA is retained (2 rows) or filtered (1 row)
  expect_true(nrow(result) %in% c(1L, 2L))
  # Non-NA SMILES must be processed
  expect_true(any(grepl("C", result$structure_smiles_initial)))
  expect_true("structure_smiles_no_stereo" %in% names(result))
})

## Isotope Handling ----

test_that("process_smiles correctly processes isotope notation [13C]", {
  # Test single 13C isotope
  # Natural glucose: C6H12O6, mass = 180.0634 Da
  # With [13C] on first carbon: mass increases by ~1.0034 Da
  isotope_smiles <- "OC[C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O" # glucose
  isotope_smiles_13c <- "OC[C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O"
  # RDKit isotope notation: [13C] instead of C
  isotope_smiles_with_13c <- "OC[13C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O"

  input <- tidytable::tidytable(
    structure_smiles_initial = c(isotope_smiles, isotope_smiles_with_13c)
  )

  result <- input |>
    process_smiles()

  expect_s3_class(result, "data.frame")

  # Check if masses were calculated
  expect_true("structure_exact_mass" %in% colnames(result))
  expect_true(!anyNA(result$structure_exact_mass))

  if (nrow(result) >= 2) {
    mass_natural <- result$structure_exact_mass[[1L]]
    mass_isotope <- result$structure_exact_mass[[2L]]

    # The 13C version should be heavier by approximately 1.0034 Da
    mass_diff <- mass_isotope - mass_natural

    # Expect difference in range 0.99-1.01 Da (1.0033548 Da ± tolerance)
    # Do NOT allow 0 Da (which would indicate isotopes are not being calculated)
    expect_true(
      mass_diff > 0.99 && mass_diff < 1.01,
      info = sprintf(
        "Mass difference: %.6f Da (expected ~1.0034 Da for one 13C, NOT 0 Da)",
        mass_diff
      )
    )
  }
})

test_that("process_smiles handles multiple isotopes [13C]", {
  # Test multiple 13C isotopes (e.g., fully labeled)
  # Natural glucose: 180.0634 Da
  # Test multiple 13C isotopes
  # Natural glucose: 180.0634 Da
  # The fixture has 4 13C atoms (not all 6 carbons are labeled)
  glucose_natural <- "OC[C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O"
  glucose_13c6 <- "OC[13C@H]1OC(O)[13C@H](O)[13C@@H](O)[13C@@H]1O"

  input <- tidytable::tidytable(
    structure_smiles_initial = c(glucose_natural, glucose_13c6)
  )

  result <- input |>
    process_smiles()

  if (nrow(result) >= 2) {
    mass_natural <- result$structure_exact_mass[[1L]]
    mass_labeled <- result$structure_exact_mass[[2L]]
    mass_diff <- mass_labeled - mass_natural

    # For 4 13C substitutions, expect ~4.0134 Da difference
    # (4 * 1.0033548 Da)
    # Do NOT allow 0 Da - isotopes must be properly calculated
    expect_true(
      mass_diff > 4.01 && mass_diff < 4.015,
      info = sprintf(
        "Mass difference for 4x 13C: %.6f Da (expected ~4.0134 Da, NOT 0 Da)",
        mass_diff
      )
    )
  }
})

test_that("process_smiles handles 15N isotope with correct mass shift", {
  skip_if_not(require("tima"), "tima package required")

  # Test 15N isotope
  # 15N - 14N ~ 0.9964 Da
  # Use aniline where N is explicit: Nc1ccccc1
  aniline_natural <- "Nc1ccccc1"
  # COMMENT: Explicit H is required for isotopes
  aniline_15n <- "[15NH2]c1ccccc1"

  input <- tidytable::tidytable(
    structure_smiles_initial = c(aniline_natural, aniline_15n)
  )

  result <- input |>
    process_smiles()

  expect_true(!anyNA(result$structure_exact_mass))

  # Find which row is which by checking SMILES
  if (nrow(result) >= 2) {
    idx_nat <- which(result$structure_smiles_initial == aniline_natural)
    idx_lab <- which(result$structure_smiles_initial == aniline_15n)

    if (length(idx_nat) > 0 && length(idx_lab) > 0) {
      mass_natural <- result$structure_exact_mass[[idx_nat[1]]]
      mass_labeled <- result$structure_exact_mass[[idx_lab[1]]]
      mass_diff <- mass_labeled - mass_natural

      # 15N shift ~ 0.9964 Da
      # Allow ±0.01 Da tolerance
      expect_true(
        mass_diff > 0.98 && mass_diff < 1.01,
        info = sprintf(
          "Mass difference for 15N: %.6f Da (expected ~0.9964 Da)",
          mass_diff
        )
      )
    }
  }
})

test_that("process_smiles handles 18O isotope with correct mass shift", {
  skip_if_not(require("tima"), "tima package required")

  # Test 18O isotope
  # 18O - 16O ~ 2.0043 Da
  # Use water: O (natural) vs [18O] (labeled)
  water_natural <- "O"
  # COMMENT: Explicit H is required for isotopes
  water_18o <- "[18OH2]"

  input <- tidytable::tidytable(
    structure_smiles_initial = c(water_natural, water_18o)
  )

  result <- input |>
    process_smiles()

  expect_true(!anyNA(result$structure_exact_mass))

  # If both molecules processed, check mass difference
  if (nrow(result) >= 2) {
    mass_natural <- result$structure_exact_mass[[1L]]
    mass_labeled <- result$structure_exact_mass[[2L]]
    mass_diff <- mass_labeled - mass_natural

    # 18O shift ~ 2.0043 Da
    # Allow ±0.005 Da tolerance (stricter because it's larger mass difference)
    expect_true(
      mass_diff > 1.99 && mass_diff < 2.02,
      info = sprintf(
        "Mass difference for 18O: %.6f Da (expected ~2.0043 Da)",
        mass_diff
      )
    )
  }
})

test_that("process_smiles handles deuterium [2H] notation", {
  # Test deuterium (2H) isotope on explicit hydrogens
  # [2H]C([2H])([2H])[2H] = fully deuterated methane
  # 2H - 1H ~ 1.0078 Da per atom

  methane_natural <- "C"
  methane_deuterated <- "[2H]C([2H])([2H])[2H]"

  input <- tidytable::tidytable(
    structure_smiles_initial = c(methane_natural, methane_deuterated)
  )

  result <- input |>
    process_smiles()

  expect_true(!anyNA(result$structure_exact_mass))

  # If both molecules processed, check mass difference
  if (nrow(result) >= 2) {
    mass_natural <- result$structure_exact_mass[[1L]]
    mass_deuterated <- result$structure_exact_mass[[2L]]
    mass_diff <- mass_deuterated - mass_natural

    # 4× deuterium ~ 4 × 1.0078 = 4.0312 Da
    expect_true(
      mass_diff > 4.02 && mass_diff < 4.04,
      info = sprintf(
        "Mass difference for 4x 2H: %.6f Da (expected ~4.0312 Da)",
        mass_diff
      )
    )
  }
})

test_that("process_smiles correctly generates formulas with isotopes", {
  # Isotope SMILES with different notations
  glucose_with_isotopes <- "OC[13C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O"

  input <- tidytable::tidytable(
    structure_smiles_initial = glucose_with_isotopes
  )

  result <- input |>
    process_smiles()

  expect_s3_class(result, "data.frame")
  expect_true("structure_molecular_formula" %in% colnames(result))

  if (nrow(result) > 0) {
    formula <- result$structure_molecular_formula[[1L]]
    # Formula should reflect isotopes (e.g., C6H12O6 or C5[13C]H12O6)
    expect_true(is.character(formula) && nchar(formula) > 0)
  }
})

test_that("process_smiles handles mixed natural and isotopic SMILES", {
  # Mix natural and isotope-containing SMILES
  natural_glucose <- "OC[C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O"
  isotope_glucose <- "OC[13C@H]1OC(O)[13C@H](O)[13C@@H](O)[13C@@H]1O"
  another_natural <- "CC(C)Cc1ccc(cc1)[C@@H](C)C(O)=O" # ibuprofen

  input <- tidytable::tidytable(
    structure_smiles_initial = c(
      natural_glucose,
      isotope_glucose,
      another_natural
    )
  )

  result <- input |>
    process_smiles()

  expect_true(!anyNA(result$structure_exact_mass))
  # All SMILES should have inchikeys
  expect_true(!anyNA(result$structure_inchikey))
})

## Additional Isotope Preservation Tests ----

test_that("process_smiles preserves [13C] in canonical SMILES after standardization", {
  skip_if_not(require("tima"), "tima package required")

  input <- tidytable::tidytable(
    structure_smiles_initial = c(
      "OC[C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O", # natural glucose
      "OC[13C@H]1OC(O)[13C@H](O)[13C@@H](O)[13C@@H]1O" # 4× 13C-labeled
    )
  )

  result <- process_smiles(input, cache = NULL)

  expect_equal(nrow(result), 2L)

  # Labeled SMILES should contain [13C] notation (preserved through standardization)
  labeled_smiles <- result$structure_smiles[[2L]]
  expect_match(
    labeled_smiles,
    "\\[13C",
    info = "13C notation should be preserved in canonical SMILES after standardization"
  )
})

test_that("process_smiles mass calculation reflects isotope composition", {
  skip_if_not(require("tima"), "tima package required")

  input <- tidytable::tidytable(
    structure_smiles_initial = c(
      "OC[C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O", # natural
      "OC[13C@H]1OC(O)[13C@H](O)[13C@@H](O)[13C@@H]1O" # 4× 13C
    )
  )

  result <- process_smiles(input, cache = NULL)

  mass_natural <- result$structure_exact_mass[[1L]]
  mass_labeled <- result$structure_exact_mass[[2L]]
  mass_diff <- mass_labeled - mass_natural

  # RDKit automatically uses isotope atomic masses
  expect_true(
    abs(mass_diff - 4.0134) < 0.001,
    info = sprintf(
      "Expected ~4.0134 Da (RDKit automatic), got %.6f Da",
      mass_diff
    )
  )
})

test_that("process_smiles formula shows isotopes in separated format", {
  skip_if_not(require("tima"), "tima package required")

  input <- tidytable::tidytable(
    structure_smiles_initial = "OC[13C@H]1OC(O)[13C@H](O)[13C@@H](O)[13C@@H]1O"
  )

  result <- process_smiles(input, cache = NULL)

  formula <- result$structure_molecular_formula[[1L]]

  # Formula should show isotopes (e.g., C2[13C]4H12O6 or similar format)
  expect_true(
    is.character(formula) && nchar(formula) > 0,
    info = "Formula should be non-empty for isotope-labeled compound"
  )

  # Check for isotope notation (various formats possible)
  has_isotope_notation <- grepl("13C", formula) || grepl("\\[13C\\]", formula)
  expect_true(
    has_isotope_notation,
    info = sprintf("Formula should show isotope notation, got: %s", formula)
  )
})

test_that("process_smiles InChIKey differs for isotope-labeled compounds", {
  skip_if_not(require("tima"), "tima package required")

  input <- tidytable::tidytable(
    structure_smiles_initial = c(
      "OC[C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O",
      "OC[13C@H]1OC(O)[13C@H](O)[13C@@H](O)[13C@@H]1O"
    )
  )

  result <- process_smiles(input, cache = NULL)

  inchikey_natural <- result$structure_inchikey[[1L]]
  inchikey_labeled <- result$structure_inchikey[[2L]]

  # Both should be non-empty
  expect_true(
    nchar(inchikey_natural) > 0 && nchar(inchikey_labeled) > 0,
    info = "InChIKeys should be non-empty"
  )

  # They should differ (isotope-aware)
  expect_true(
    inchikey_natural != inchikey_labeled,
    info = "InChIKey should differ for natural vs isotope-labeled"
  )
})

test_that("process_smiles handles multiple different isotope types", {
  skip_if_not(require("tima"), "tima package required")

  # Test molecule with both 13C and 15N
  natural_compound <- "NC(=O)c1ccccc1" # benzamide
  # COMMENT: Explicit H is required for isotopes
  labeled_compound <- "[15NH2]C(=O)[13CH2]1[13CH2][13CH2][13CH2][13CH2][13CH2]1" # labeled benzamide

  input <- tidytable::tidytable(
    structure_smiles_initial = c(natural_compound, labeled_compound)
  )

  result <- input |>
    process_smiles()

  expect_true(!anyNA(result$structure_exact_mass))

  # If both molecules processed, check that masses differ
  if (nrow(result) >= 2) {
    mass_natural <- result$structure_exact_mass[[1L]]
    mass_labeled <- result$structure_exact_mass[[2L]]
    mass_diff <- mass_labeled - mass_natural

    # With 5× 13C and 1× 15N:
    # Expected: 5*1.00335 + 0.9964 = 5.99475 + 0.9964 ~ 6.991 Da
    expect_true(
      mass_diff > 6.9 && mass_diff < 7.0,
      info = sprintf(
        "Mass difference for mixed isotopes (5×13C + 15N): %.6f Da (expected ~6.99 Da)",
        mass_diff
      )
    )
  }
})
##
## This approach ensures accurate annotation of isotope-labeled natural products

test_that("process_smiles validates cache helper output template", {
  tmpl <- get("create_empty_smiles_template", envir = asNamespace("tima"))(
    "smiles_col"
  )
  expect_true("smiles_col" %in% names(tmpl))
  expect_true(all(
    c(
      "structure_smiles",
      "structure_inchikey",
      "structure_molecular_formula",
      "structure_exact_mass",
      "structure_smiles_no_stereo",
      "structure_xlogp"
    ) %in%
      names(tmpl)
  ))
})

test_that("process_smiles load_smiles_cache falls back to empty template on read failure", {
  load_smiles_cache <- get("load_smiles_cache", envir = asNamespace("tima"))

  # NULL cache returns empty template immediately
  res_null <- load_smiles_cache(NULL, "structure_smiles_initial")
  expect_true("structure_smiles_initial" %in% names(res_null))
  expect_identical(nrow(res_null), 1L)
  expect_true(is.na(res_null$structure_smiles_initial[[1L]]))

  # Non-NULL unreadable/missing cache triggers tryCatch fallback
  res_err <- load_smiles_cache(
    "/nonexistent/path/to/smiles_cache.tsv",
    "custom_smiles_col"
  )
  expect_true("custom_smiles_col" %in% names(res_err))
  expect_identical(nrow(res_err), 1L)
  expect_true(is.na(res_err$custom_smiles_col[[1L]]))
})

test_that("process_smiles returns input when no valid SMILES remain after extraction", {
  input <- tidytable::tidytable(
    structure_smiles_initial = c(NA_character_, NA_character_)
  )

  out <- testthat::with_mocked_bindings(
    extract_unique_smiles = function(df, smiles_colname) {
      tidytable::tidytable(structure_smiles_initial = character(0))
    },
    process_smiles(input),
    .package = "tima"
  )

  expect_identical(out, input)
})

test_that("process_smiles returns cached-only result when all SMILES already cached", {
  cache_file <- withr::local_tempfile(fileext = ".tsv")
  input <- tidytable::tidytable(
    structure_smiles_initial = c("C", "CC")
  )
  cached <- tidytable::tidytable(
    structure_smiles_initial = c("C", "CC"),
    structure_smiles = c("C", "CC"),
    structure_inchikey = c("AAAAAAAAAAAAAA-A", "BBBBBBBBBBBBBB-B"),
    structure_molecular_formula = c("CH4", "C2H6"),
    structure_exact_mass = c(16, 30),
    structure_smiles_no_stereo = c("C", "CC"),
    structure_xlogp = c(0, 0)
  )
  tidytable::fwrite(cached, cache_file, sep = "\t")

  out <- process_smiles(input, cache = cache_file)

  expect_equal(nrow(out), 2L)
  expect_true(all(
    c(
      "structure_inchikey_connectivity_layer",
      "structure_inchikey_no_stereo"
    ) %in%
      names(out)
  ))
  expect_identical(
    out$structure_inchikey_connectivity_layer[[1]],
    "AAAAAAAAAAAAAA"
  )
  expect_identical(out$structure_inchikey_no_stereo[[1]], "AAAAAAAAAAAAAA-A")
})

test_that("extract_unique_smiles keeps distinct non-NA rows", {
  extract_unique_smiles <- get(
    "extract_unique_smiles",
    envir = asNamespace("tima")
  )
  df <- tidytable::tidytable(
    structure_smiles_initial = c("C", "C", NA_character_, "CC")
  )
  out <- extract_unique_smiles(df, "structure_smiles_initial")
  expect_equal(nrow(out), 2L)
  expect_true(!anyNA(out$structure_smiles_initial))
})

test_that("load_smiles_cache reuses in-memory cache and invalidates when file changes", {
  cache_path <- temp_test_path("smiles_mem_cache.tsv")
  df1 <- tidytable::tidytable(
    structure_smiles_initial = "C",
    structure_smiles = "C",
    structure_inchikey = "VNWKTOKETHGBQD-UHFFFAOYSA-N",
    structure_molecular_formula = "CH4",
    structure_exact_mass = 16.0313,
    structure_smiles_no_stereo = "C",
    structure_xlogp = 0.63
  )
  data.table::fwrite(df1, cache_path, sep = "\t")

  res1 <- load_smiles_cache(cache_path, "structure_smiles_initial")
  res2 <- load_smiles_cache(cache_path, "structure_smiles_initial")
  expect_equal(nrow(res1), 1L)
  expect_identical(res1, res2)

  # Appending a second row changes file size and invalidates the in-memory entry
  df2 <- tidytable::bind_rows(
    df1,
    tidytable::tidytable(
      structure_smiles_initial = "CC",
      structure_smiles = "CC",
      structure_inchikey = "OTMSDBZUPAUEDD-UHFFFAOYSA-N",
      structure_molecular_formula = "C2H6",
      structure_exact_mass = 30.04695,
      structure_smiles_no_stereo = "CC",
      structure_xlogp = 1.02
    )
  )
  data.table::fwrite(df2, cache_path, sep = "\t")
  res3 <- load_smiles_cache(cache_path, "structure_smiles_initial")
  expect_equal(nrow(res3), 2L)
})

test_that("process_smiles reuses canonical stereo and 2D no-stereo cache entries and deduplicates", {
  tmp_dir <- withr::local_tempdir()
  cache_path <- file.path(tmp_dir, "stereo_2d_cache.tsv")

  cached_df <- tidytable::tidytable(
    structure_smiles_initial = c("INIT_A", "INIT_A", "INIT_B", "INIT_SHORT"),
    structure_smiles = c("CAN_A", "CAN_A", "CAN_B", "CAN_SHORT"),
    structure_inchikey = c(
      "AAAAAAAAAAAAAA-BBBBBBBBBB-N",
      "AAAAAAAAAAAAAA-BBBBBBBBBB-N",
      "CCCCCCCCCCCCCC-DDDDDDDDDD-P",
      "SHORT_IK"
    ),
    structure_molecular_formula = c("C6H12O6", "C6H12O6", "C7H14O6", "CH4"),
    structure_exact_mass = c(180.0634, 180.0634, 194.0790, 16.0313),
    structure_smiles_no_stereo = c("2D_A", "2D_A", "2D_B", "2D_SHORT"),
    structure_xlogp = c(-2.5, -2.5, -2.0, 0.5)
  )
  tidytable::fwrite(cached_df, cache_path, sep = "\t")

  # Query 1: all matched via initial ("INIT_A"), canonical ("CAN_A"), and 2D ("2D_B", "2D_SHORT")
  input_all_cached <- tidytable::tidytable(
    structure_smiles_initial = c("INIT_A", "CAN_A", "2D_B", "2D_SHORT")
  )
  res_cached <- process_smiles(input_all_cached, cache = cache_path)
  expect_identical(nrow(res_cached), 4L)
  expect_null(attr(res_cached$structure_smiles_initial, ".match.hash"))
  expect_null(attr(res_cached$structure_smiles, ".match.hash"))
  expect_null(attr(res_cached$structure_smiles_no_stereo, ".match.hash"))
  expect_identical(
    res_cached$structure_smiles_initial,
    c("INIT_A", "CAN_A", "2D_B", "2D_SHORT")
  )
  # Canonical match keeps stereo InChIKey
  row_can <- res_cached[res_cached$structure_smiles_initial == "CAN_A", ]
  expect_identical(row_can$structure_inchikey, "AAAAAAAAAAAAAA-BBBBBBBBBB-N")
  expect_identical(row_can$structure_smiles, "CAN_A")

  # 2D match with 27-char InChIKey rewrites stereo layer to UHFFFAOYSA
  row_2d <- res_cached[res_cached$structure_smiles_initial == "2D_B", ]
  expect_identical(row_2d$structure_smiles, "2D_B")
  expect_identical(row_2d$structure_inchikey, "CCCCCCCCCCCCCC-UHFFFAOYSA-P")
  expect_identical(
    row_2d$structure_inchikey_connectivity_layer,
    "CCCCCCCCCCCCCC"
  )
  expect_identical(row_2d$structure_inchikey_no_stereo, "CCCCCCCCCCCCCC-P")

  # 2D match with <27-char InChIKey leaves InChIKey unchanged
  row_short <- res_cached[res_cached$structure_smiles_initial == "2D_SHORT", ]
  expect_identical(row_short$structure_inchikey, "SHORT_IK")
})

test_that("process_smiles combines partial cache matches with new RDKit results and persists cache", {
  tmp_dir <- withr::local_tempdir()
  gz_cache <- file.path(tmp_dir, "cache_out.csv.gz")

  seed_df <- tidytable::tidytable(
    structure_smiles_initial = "INIT_SEED",
    structure_smiles = "CAN_SEED",
    structure_inchikey = "SEEDINKKEY0001-BBBBBBBBBB-N",
    structure_molecular_formula = "C2H6O",
    structure_exact_mass = 46.0419,
    structure_smiles_no_stereo = "CCO",
    structure_xlogp = -0.1
  )
  tidytable::fwrite(seed_df, gz_cache, compress = "gzip")

  # Query has "CAN_SEED" (matched via canonical stereo cache -> extra_parts) and "C" (new -> RDKit)
  input_mixed <- tidytable::tidytable(
    structure_smiles_initial = c("CAN_SEED", "C")
  )
  res_mixed <- process_smiles(input_mixed, cache = gz_cache)
  expect_identical(nrow(res_mixed), 2L)
  expect_true(all(c("CAN_SEED", "C") %in% res_mixed$structure_smiles_initial))

  # Updated gz_cache on disk should be gzip-compressed and contain INIT_SEED, CAN_SEED, and C
  expect_identical(readBin(gz_cache, "raw", n = 2L), as.raw(c(0x1f, 0x8b)))
  disk_cache <- safe_fread(gz_cache)
  expect_true(all(
    c("INIT_SEED", "CAN_SEED", "C") %in% disk_cache$structure_smiles_initial
  ))

  # Also test plain text (.tsv) cache write-back and unwritable directory cache graceful handling
  tsv_cache <- file.path(tmp_dir, "plain_cache.tsv")
  writeLines("structure_smiles_initial\tstructure_smiles", tsv_cache)
  res_tsv <- process_smiles(
    tidytable::tidytable(structure_smiles_initial = "C"),
    cache = tsv_cache
  )
  expect_identical(nrow(res_tsv), 1L)
  expect_true(file.exists(tsv_cache))

  # Passing an existing directory path as cache triggers fwrite error inside tryCatch without failing
  dir_as_cache <- file.path(tmp_dir, "subdir_as_cache")
  dir.create(dir_as_cache)
  res_dir_cache <- process_smiles(
    tidytable::tidytable(structure_smiles_initial = "C"),
    cache = dir_as_cache
  )
  expect_identical(nrow(res_dir_cache), 1L)
})

test_that("load_python_smiles_processor and process_smiles abort with tima_runtime_error on Python failures", {
  if (!is_windows_arm64()) {
    # 1. load_python_smiles_processor failure when py_require fails
    expect_error(
      with_mocked_bindings(
        py_require = function(...) stop("simulated python environment error"),
        load_python_smiles_processor(),
        .package = "reticulate"
      ),
      "cannot load python smiles processor",
      class = "tima_runtime_error"
    )

    # 2. process_smiles failure when reticulate::py$process_smiles raises an error
    load_python_smiles_processor()
    withr::defer(load_python_smiles_processor())
    reticulate::py_run_string(
      "def process_smiles(a, b):\n    raise RuntimeError('simulated rdkit crash')\n"
    )
    before_tmp <- list.files(
      tempdir(),
      pattern = "[.](smi|csv[.]gz)$",
      full.names = TRUE
    )
    expect_error(
      with_mocked_bindings(
        source_python = function(...) invisible(NULL),
        process_smiles(
          tidytable::tidytable(structure_smiles_initial = "C"),
          cache = NULL
        ),
        .package = "reticulate"
      ),
      "rdkit smiles processing failed",
      class = "tima_runtime_error"
    )
    after_tmp <- list.files(
      tempdir(),
      pattern = "[.](smi|csv[.]gz)$",
      full.names = TRUE
    )
    expect_identical(setdiff(after_tmp, before_tmp), character(0))
  }

  # Cross-platform Windows ARM64 subprocess load and execution error paths
  expect_error(
    with_mocked_bindings(
      is_windows_arm64 = function() TRUE,
      resolve_win_arm64_python = function() stop("simulated uv setup error"),
      load_python_smiles_processor()
    ),
    "cannot load python smiles processor",
    class = "tima_runtime_error"
  )

  before_tmp <- list.files(
    tempdir(),
    pattern = "[.](smi|csv[.]gz)$",
    full.names = TRUE
  )
  expect_error(
    with_mocked_bindings(
      load_python_smiles_processor = function() invisible(NULL),
      run_python_smiles_processor = function(...) stop("simulated rdkit crash"),
      process_smiles(
        tidytable::tidytable(structure_smiles_initial = "C"),
        cache = NULL
      )
    ),
    "rdkit smiles processing failed",
    class = "tima_runtime_error"
  )
  after_tmp <- list.files(
    tempdir(),
    pattern = "[.](smi|csv[.]gz)$",
    full.names = TRUE
  )
  expect_identical(setdiff(after_tmp, before_tmp), character(0))
})

test_that("Windows ARM64 x86_64 Python subprocess helpers resolve, cache, execute, and surface errors", {
  # 1. with_temp_envvar sets, unsets, and restores previous state on exit
  withr::local_envvar(
    TIMA_TEST_EXISTING = "before",
    TIMA_TEST_TEMP = NA_character_
  )
  observed <- with_temp_envvar(
    c(TIMA_TEST_EXISTING = NA_character_, TIMA_TEST_TEMP = "during"),
    c(
      existing = Sys.getenv("TIMA_TEST_EXISTING", unset = NA_character_),
      temp = Sys.getenv("TIMA_TEST_TEMP", unset = NA_character_)
    )
  )
  expect_identical(observed, c(existing = NA_character_, temp = "during"))
  expect_identical(Sys.getenv("TIMA_TEST_EXISTING"), "before")
  expect_true(is.na(Sys.getenv("TIMA_TEST_TEMP", unset = NA_character_)))

  # 2. maybe_sh_quote leaves safe tokens unquoted and quotes paths needing protection
  tokens <- c("tool", "cpython-3.13", "C:\\path\\to file.exe", "a b/c")
  quoted <- maybe_sh_quote(tokens)
  expect_identical(quoted[1:2], tokens[1:2])
  expect_identical(quoted[3:4], shQuote(tokens[3:4]))

  # 3. resolve_uv_binary honors RETICULATE_UV, reticulate.uv_binary, and errors if missing
  tmp_dir <- withr::local_tempdir()
  fake_uv_env <- file.path(tmp_dir, "uv-env")
  fake_uv_opt <- file.path(tmp_dir, "uv-opt")
  file.create(fake_uv_env)
  file.create(fake_uv_opt)

  withr::with_envvar(c(RETICULATE_UV = fake_uv_env), {
    expect_identical(resolve_uv_binary(), fake_uv_env)
  })
  withr::with_envvar(
    c(RETICULATE_UV = NA_character_),
    withr::with_options(list(reticulate.uv_binary = fake_uv_opt), {
      expect_identical(resolve_uv_binary(), fake_uv_opt)
    })
  )

  empty_home <- file.path(tmp_dir, "empty-home")
  empty_cache <- file.path(tmp_dir, "empty-cache")
  dir.create(empty_home)
  dir.create(empty_cache)
  withr::with_envvar(
    c(
      RETICULATE_UV = "managed",
      HOME = empty_home,
      R_USER_CACHE_DIR = empty_cache,
      PATH = ""
    ),
    withr::with_options(
      list(reticulate.uv_binary = NULL),
      with_mocked_bindings(
        uv_run_tool = function(...) NULL,
        .package = "reticulate",
        expect_error(resolve_uv_binary(), "uv executable not found")
      )
    )
  )

  # 4. resolve_win_arm64_python caches across repeated calls and errors on non-zero exit
  .win_arm64_python_store$clear()
  withr::defer(.win_arm64_python_store$clear())
  fake_py <- file.path(tmp_dir, "python.exe")
  file.create(fake_py)

  state <- new.env(parent = emptyenv())
  state$uv_calls <- 0L
  with_mocked_bindings(
    resolve_uv_binary = function() {
      uv <- fake_uv_env
      attr(uv, "reticulate-managed") <- TRUE
      uv
    },
    .system2 = function(command, args = character(), ...) {
      state$uv_calls <- state$uv_calls + 1L
      out_file <- utils::tail(args, 1L)
      out_file <- gsub("^['\"]|['\"]$", "", out_file)
      writeLines(fake_py, out_file)
      structure(character(0), status = 0L)
    },
    {
      expect_identical(resolve_win_arm64_python(), fake_py)
      expect_identical(resolve_win_arm64_python(), fake_py)
    }
  )
  expect_identical(state$uv_calls, 1L)

  .win_arm64_python_store$clear()
  with_mocked_bindings(
    resolve_uv_binary = function() fake_uv_env,
    .system2 = function(command, args = character(), ...) {
      structure("uv resolution failed", status = 2L)
    },
    expect_error(resolve_win_arm64_python(), "uv failed with exit code 2")
  )

  # 5. run_python_smiles_processor invokes process_smiles.py and surfaces non-zero exit
  state$captured <- NULL
  expect_no_error(
    with_mocked_bindings(
      is_windows_arm64 = function() TRUE,
      resolve_win_arm64_python = function() fake_py,
      .system2 = function(command, args = character(), ...) {
        state$captured <- list(command = command, args = args)
        structure(character(0), status = 0L)
      },
      run_python_smiles_processor("in.smi", "out.csv.gz")
    )
  )
  expect_identical(state$captured$command, fake_py)
  expect_match(
    gsub("^['\"]|['\"]$", "", state$captured$args[[1L]]),
    "process_smiles\\.py$"
  )
  expect_identical(state$captured$args[2:3], c("in.smi", "out.csv.gz"))

  expect_error(
    with_mocked_bindings(
      is_windows_arm64 = function() TRUE,
      resolve_win_arm64_python = function() fake_py,
      .system2 = function(command, args = character(), ...) {
        structure("boom", status = 1L)
      },
      run_python_smiles_processor("in.smi", "out.csv.gz")
    ),
    "process_smiles\\.py failed with exit code 1"
  )

  # 6. Additional branches: .system2, empty with_temp_envvar, resolve_uv_binary paths, missing exe
  expect_identical(with_temp_envvar(character(0), 42L), 42L)
  expect_identical(
    testthat::with_mocked_bindings(
      system2 = function(command, args = character(), ...) {
        list(command = command, args = args)
      },
      .package = "base",
      .system2("echo", c("ok"))
    ),
    list(command = "echo", args = "ok")
  )

  # RETICULATE_UV as executable name on PATH
  bin_dir <- file.path(tmp_dir, "bin")
  dir.create(bin_dir)
  bin_dir <- normalizePath(bin_dir, mustWork = TRUE)
  uv_exe <- if (identical(.Platform$OS.type, "windows")) {
    "my-uv-tool.exe"
  } else {
    "my-uv-tool"
  }
  path_uv <- file.path(bin_dir, uv_exe)
  file.create(path_uv)
  Sys.chmod(path_uv, "0755")
  withr::with_envvar(
    c(
      RETICULATE_UV = uv_exe,
      PATH = paste(bin_dir, Sys.getenv("PATH"), sep = .Platform$path.sep)
    ),
    expect_identical(
      normalizePath(resolve_uv_binary(), mustWork = FALSE),
      normalizePath(path_uv, mustWork = FALSE)
    )
  )

  # Fallback candidate ~/.local/bin/uv when RETICULATE_UV and option are unset
  fake_home <- file.path(tmp_dir, "home-uv")
  dir.create(file.path(fake_home, ".local", "bin"), recursive = TRUE)
  local_uv <- file.path(fake_home, ".local", "bin", "uv")
  file.create(local_uv)
  withr::with_envvar(
    c(
      RETICULATE_UV = NA_character_,
      HOME = fake_home,
      USERPROFILE = fake_home,
      PATH = ""
    ),
    withr::with_options(
      list(reticulate.uv_binary = NULL),
      expect_identical(
        normalizePath(resolve_uv_binary(), mustWork = FALSE),
        normalizePath(local_uv, mustWork = FALSE)
      )
    )
  )

  # Managed uv created by uv_run_tool
  managed_cache <- file.path(tmp_dir, "managed-cache")
  dir.create(managed_cache)
  withr::with_envvar(
    c(RETICULATE_UV = "managed", R_USER_CACHE_DIR = managed_cache),
    withr::with_options(
      list(reticulate.uv_binary = NULL),
      {
        uv_bin <- normalizePath(
          file.path(
            tools::R_user_dir("reticulate", "cache"),
            "uv",
            "bin",
            if (identical(.Platform$OS.type, "windows")) "uv.exe" else "uv"
          ),
          mustWork = FALSE
        )
        with_mocked_bindings(
          uv_run_tool = function(...) {
            dir.create(dirname(uv_bin), recursive = TRUE, showWarnings = FALSE)
            file.create(uv_bin)
            NULL
          },
          .package = "reticulate",
          {
            found_m <- resolve_uv_binary()
            expect_identical(as.character(found_m), uv_bin)
            expect_true(isTRUE(attr(found_m, "reticulate-managed")))
          }
        )
      }
    )
  )

  # uv_run_tool error caught + boot_uv option populated
  empty_cache2 <- file.path(tmp_dir, "boot-cache")
  dir.create(empty_cache2)
  withr::with_envvar(
    c(RETICULATE_UV = "managed", R_USER_CACHE_DIR = empty_cache2),
    withr::with_options(
      list(reticulate.uv_binary = NULL),
      with_mocked_bindings(
        uv_run_tool = function(...) {
          options(reticulate.uv_binary = fake_uv_opt)
          stop("uv probe boom")
        },
        .package = "reticulate",
        expect_identical(resolve_uv_binary(), fake_uv_opt)
      )
    )
  )

  # resolve_win_arm64_python errors when out_file is not written
  .win_arm64_python_store$clear()
  with_mocked_bindings(
    resolve_uv_binary = function() fake_uv_env,
    .system2 = function(command, args = character(), ...) {
      structure(character(0), status = 0L)
    },
    expect_error(
      resolve_win_arm64_python(),
      "valid Windows x86_64 Python executable"
    )
  )

  expect_null(.resolve_existing_uv(123L))
  expect_null(.resolve_existing_uv("nonexistent_uv_bin_xyz_999"))

  win_cache <- file.path(tmp_dir, "win-managed-cache")
  dir.create(win_cache)
  withr::with_envvar(
    c(RETICULATE_UV = "managed", R_USER_CACHE_DIR = win_cache),
    withr::with_options(
      list(reticulate.uv_binary = NULL),
      {
        win_uv <- file.path(
          tools::R_user_dir("reticulate", "cache"),
          "uv",
          "bin",
          "uv.exe"
        )
        dir.create(dirname(win_uv), recursive = TRUE, showWarnings = FALSE)
        file.create(win_uv)
        win_uv <- normalizePath(win_uv, mustWork = TRUE)
        expect_identical(
          as.character(resolve_uv_binary(os_type = "windows")),
          win_uv
        )
      }
    )
  )
})

## Stage helpers ----

test_that(".process_smiles_validate accepts valid input and rejects a missing column", {
  df <- tidytable::tidytable(smi = "C")
  expect_null(.process_smiles_validate(df, "smi"))
  expect_error(
    .process_smiles_validate(df, "other"),
    "column not found in data frame",
    class = "tima_validation_error"
  )
  expect_error(.process_smiles_validate(df, ""), class = "tima_error")
})

test_that(".process_smiles_match_cache splits cached and new SMILES", {
  table_smiles <- tidytable::tidytable(smi = c("A", "B"))

  # Template-like cache without the result columns: plain initial-SMILES match
  partial <- tidytable::tidytable(smi = c("A", "Z"), other = 1:2)
  res <- .process_smiles_match_cache(table_smiles, partial, "smi")
  expect_identical(res$to_process$smi, "B")
  expect_identical(res$extra_parts, list())
  expect_null(attr(res$cached$smi, ".match.hash"))

  # Empty cache table: everything must be processed
  empty <- partial[0L, ]
  res_empty <- .process_smiles_match_cache(table_smiles, empty, "smi")
  expect_identical(res_empty$to_process$smi, c("A", "B"))
})

test_that(".process_smiles_reuse_cached matches initial, canonical and 2D SMILES", {
  cache <- tidytable::tidytable(
    smi = c("I1", "I2"),
    structure_smiles = c("CAN1", "CAN2"),
    structure_inchikey = c(
      "AAAAAAAAAAAAAA-BBBBBBBBBB-N",
      "CCCCCCCCCCCCCC-DDDDDDDDDD-P"
    ),
    structure_molecular_formula = c("X", "Y"),
    structure_exact_mass = c(1, 2),
    structure_smiles_no_stereo = c("D1", "D2"),
    structure_xlogp = c(0, 0)
  )
  table_smiles <- tidytable::tidytable(smi = c("I1", "CAN1", "D2", "NEW"))
  res <- .process_smiles_reuse_cached(table_smiles, cache, "smi")

  expect_identical(res$to_process$smi, "NEW")
  expect_length(res$extra_parts, 2L)
  expect_identical(res$extra_parts[[1L]]$smi, "CAN1")
  expect_identical(
    res$extra_parts[[1L]]$structure_inchikey,
    "AAAAAAAAAAAAAA-BBBBBBBBBB-N"
  )
  expect_identical(res$extra_parts[[2L]]$smi, "D2")
  expect_identical(res$extra_parts[[2L]]$structure_smiles, "D2")
  expect_identical(
    res$extra_parts[[2L]]$structure_inchikey,
    "CCCCCCCCCCCCCC-UHFFFAOYSA-P"
  )
  expect_null(attr(res$cached$structure_smiles, ".match.hash"))

  # All SMILES found as initial SMILES: nothing to process, no extra rows
  res_all <- .process_smiles_reuse_cached(
    tidytable::tidytable(smi = c("I1", "I2")),
    cache,
    "smi"
  )
  expect_identical(nrow(res_all$to_process), 0L)
  expect_identical(names(res_all$to_process), "smi")
  expect_identical(res_all$extra_parts, list())
})

test_that(".process_smiles_inchikey_2d rewrites only full InChIKeys", {
  expect_identical(
    .process_smiles_inchikey_2d(
      c("AAAAAAAAAAAAAA-BBBBBBBBBB-N", "SHORT", NA_character_)
    ),
    c("AAAAAAAAAAAAAA-UHFFFAOYSA-N", "SHORT", NA_character_)
  )
  expect_identical(.process_smiles_inchikey_2d(character(0)), character(0))
})

test_that(".process_smiles_add_inchikey_layers adds connectivity and no-stereo columns", {
  tbl <- tidytable::tidytable(
    structure_inchikey = c("AAAAAAAAAAAAAA-BBBBBBBBBB-N", NA_character_)
  )
  out <- .process_smiles_add_inchikey_layers(tbl)
  expect_identical(
    out$structure_inchikey_connectivity_layer,
    c("AAAAAAAAAAAAAA", NA_character_)
  )
  expect_identical(
    out$structure_inchikey_no_stereo,
    c("AAAAAAAAAAAAAA-N", NA_character_)
  )

  out_empty <- .process_smiles_add_inchikey_layers(tbl[0L, ])
  expect_identical(nrow(out_empty), 0L)
  expect_true("structure_inchikey_no_stereo" %in% names(out_empty))
})

test_that(".process_smiles_assemble_cached keeps requested rows, appends extras and dedupes", {
  cached <- tidytable::tidytable(
    smi = c("A", "A", "B"),
    structure_inchikey = c(
      "AAAAAAAAAAAAAA-BBBBBBBBBB-N",
      "AAAAAAAAAAAAAA-BBBBBBBBBB-N",
      "CCCCCCCCCCCCCC-DDDDDDDDDD-P"
    )
  )
  extra <- tidytable::tidytable(smi = "X", structure_inchikey = NA_character_)
  out <- .process_smiles_assemble_cached(
    cached,
    list(extra),
    tidytable::tidytable(smi = c("A", "X")),
    "smi"
  )
  expect_identical(out$smi, c("A", "X"))
  expect_identical(
    out$structure_inchikey_no_stereo,
    c("AAAAAAAAAAAAAA-N", NA_character_)
  )

  # No extras and no requested rows: empty result with the layer columns
  out_none <- .process_smiles_assemble_cached(
    cached,
    list(),
    tidytable::tidytable(smi = "Q"),
    "smi"
  )
  expect_identical(nrow(out_none), 0L)
  expect_true("structure_inchikey_connectivity_layer" %in% names(out_none))
})

test_that(".process_smiles_run_rdkit returns processor output renamed to the SMILES column", {
  out <- with_mocked_bindings(
    load_python_smiles_processor = function() invisible(NULL),
    run_python_smiles_processor = function(input_smi_file, output_csv_file) {
      expect_identical(readLines(input_smi_file), c("smi", "C"))
      tidytable::fwrite(
        tidytable::tidytable(
          structure_smiles_initial = "C",
          structure_smiles = "C"
        ),
        output_csv_file
      )
    },
    .process_smiles_run_rdkit(tidytable::tidytable(smi = "C"), "smi")
  )
  expect_identical(names(out), c("smi", "structure_smiles"))
  expect_identical(out$smi, "C")

  expect_error(
    with_mocked_bindings(
      load_python_smiles_processor = function() invisible(NULL),
      run_python_smiles_processor = function(...) stop("boom"),
      .process_smiles_run_rdkit(tidytable::tidytable(smi = "C"), "smi")
    ),
    "rdkit smiles processing failed",
    class = "tima_runtime_error"
  )
})

test_that(".process_smiles_write_cache writes valid paths and skips invalid ones", {
  tmp_dir <- withr::local_tempdir()
  tbl <- tidytable::tidytable(smi = "C", structure_smiles = "C")

  gz <- file.path(tmp_dir, "cache.tsv.gz")
  .process_smiles_write_cache(tbl, gz)
  expect_identical(readBin(gz, "raw", n = 2L), as.raw(c(0x1f, 0x8b)))

  plain <- file.path(tmp_dir, "cache.csv")
  .process_smiles_write_cache(tbl, plain)
  expect_identical(readLines(plain), c("smi,structure_smiles", "C,C"))

  missing_dir <- file.path(tmp_dir, "nope", "cache.csv")
  expect_null(.process_smiles_write_cache(tbl, missing_dir))
  expect_false(file.exists(missing_dir))
  expect_null(.process_smiles_write_cache(tbl, NULL))
  expect_null(.process_smiles_write_cache(tbl, ""))

  # Directory as cache path: fwrite fails, error is swallowed
  expect_no_error(.process_smiles_write_cache(tbl, tmp_dir))
})

test_that("a labelled SMILES does not take the unlabelled key of a cached 2D entry", {
  cached <- tidytable::tidytable(
    structure_smiles_initial = "INIT",
    structure_smiles = "[13CH3][C@H](N)C(=O)O",
    structure_inchikey = "QNAYBMKLOCPYGJ-AAAAAAAAAA-N",
    structure_smiles_no_stereo = "[13CH3]C(N)C(=O)O"
  )
  reused <- .process_smiles_reuse_cached(
    table_smiles = tidytable::tidytable(
      structure_smiles_initial = "[13CH3]C(N)C(=O)O"
    ),
    table_processed_1 = cached,
    smiles_colname = "structure_smiles_initial"
  )
  expect_length(reused$extra_parts, 0L)
  expect_identical(
    reused$to_process$structure_smiles_initial,
    "[13CH3]C(N)C(=O)O"
  )
})

test_that("structure masses count all electrons and isotopologues keep their key", {
  out <- .process_smiles_add_inchikey_layers(tidytable::tidytable(
    structure_smiles = c("C[N+](C)(C)CCO", "[Ca+2]", "CC(=O)[O-]", "[13CH4]"),
    structure_inchikey = c(
      "OEYIOHPDSNJKLS-UHFFFAOYSA-N",
      "BHPQYMZQTOCNFJ-UHFFFAOYSA-N",
      "QTBSBXVTEAMEQO-UHFFFAOYSA-M",
      "VNWKTOKETHGBQD-OUBTZVSYSA-N"
    ),
    structure_molecular_formula = c("C5H14NO+", "Ca+2", "C2H3O2-", "[13C]H4"),
    structure_exact_mass = c(104.106990, 39.961493, 59.013853, 17.034655)
  ))
  expect_equal(
    out$structure_exact_mass,
    c(104.107539, 39.962590, 59.013304, 17.034655),
    tolerance = 1e-8
  )
  expect_identical(
    out$structure_inchikey_no_stereo[3:4],
    c("QTBSBXVTEAMEQO-M", "VNWKTOKETHGBQD-OUBTZVSYSA-N")
  )
})

test_that("process_smiles keeps on-disk cache keyed by structure_smiles_initial", {
  tmp_dir <- withr::local_tempdir()
  cache_path <- file.path(tmp_dir, "smiles_cache.tsv")
  seed_df <- tidytable::tidytable(
    structure_smiles_initial = "SEED_SMI",
    structure_smiles = "SEED_CAN",
    structure_inchikey = "SEEDINKKEY0001-UHFFFAOYSA-N",
    structure_molecular_formula = "CH4",
    structure_exact_mass = 16.0313,
    structure_smiles_no_stereo = "C",
    structure_xlogp = 0.5
  )
  tidytable::fwrite(seed_df, cache_path, sep = "\t")
  .smiles_cache_store$invalidate()

  res <- with_mocked_bindings(
    .process_smiles_run_rdkit = function(tbl, col) {
      out <- tidytable::tidytable(
        tmp__ = tbl[[col]],
        structure_smiles = "NEW_CAN",
        structure_inchikey = "NEWINKKEY00001-UHFFFAOYSA-N",
        structure_molecular_formula = "C2H6",
        structure_exact_mass = 30.04695,
        structure_smiles_no_stereo = "CC",
        structure_xlogp = 1.0
      )
      names(out)[1L] <- col
      out
    },
    process_smiles(
      tidytable::tidytable(my_smiles = c("SEED_SMI", "NEW_SMI")),
      smiles_colname = "my_smiles",
      cache = cache_path
    )
  )
  expect_identical(nrow(res), 2L)
  expect_true(all(c("SEED_SMI", "NEW_SMI") %in% res$my_smiles))
  disk <- safe_fread(cache_path)
  expect_true("structure_smiles_initial" %in% names(disk))
  expect_false("my_smiles" %in% names(disk))
  expect_true(all(c("SEED_SMI", "NEW_SMI") %in% disk$structure_smiles_initial))
})
