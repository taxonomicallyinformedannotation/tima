# Test Suite: benchmark_taxize_spectra ----

library(testthat)

## Validation ----

test_that("test-benchmark_taxize_spectra validates input file exists", {
  expect_error(
    benchmark_taxize_spectra(
      input = temp_test_path("missing.tsv"),
      keys = temp_test_path("keys.tsv"),
      org_tax_ott = temp_test_path("tax.tsv"),
      output = temp_test_path("out.tsv")
    ),
    "Please verify file paths and ensure all required files are present."
  )
})

test_that("test-benchmark_taxize_spectra validates keys file exists", {
  input <- temp_test_path("input.tsv")
  writeLines("feature_id", input)

  expect_error(
    benchmark_taxize_spectra(
      input = input,
      keys = temp_test_path("missing.tsv"),
      org_tax_ott = temp_test_path("tax.tsv"),
      output = temp_test_path("out.tsv")
    ),
    "Please verify file paths and ensure all required files are present."
  )
})

test_that("test-benchmark_taxize_spectra validates taxonomy file exists", {
  input <- temp_test_path("input.tsv")
  keys <- temp_test_path("keys.tsv")
  writeLines("feature_id", input)
  writeLines("structure_inchikey", keys)

  expect_error(
    benchmark_taxize_spectra(
      input = input,
      keys = keys,
      org_tax_ott = temp_test_path("missing.tsv"),
      output = temp_test_path("out.tsv")
    ),
    "Please verify file paths and ensure all required files are present."
  )
})

## Behavior ----

test_that("test-benchmark_taxize_spectra processes minimal valid input", {
  # Create minimal features file
  features <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    inchikey_connectivity_layer = c("AAAAAAAAAAAAAA", "BBBBBBBBBBBBBB")
  )
  input <- temp_test_path("features.tsv")
  tidytable::fwrite(x = features, file = input, sep = "\t")

  # Create minimal SOP keys
  sop <- tidytable::tidytable(
    structure_inchikey = c("AAAAAAAAAAAAAA-XXXXXXXX-X"),
    organism_name = c("Test organism")
  )
  keys <- temp_test_path("keys.tsv")
  tidytable::fwrite(x = sop, file = keys, sep = "\t")

  # Create minimal taxonomy with all required columns
  tax <- tidytable::tidytable(
    organism_name = c("Test organism"),
    organism_taxonomy_01domain = c("Eukaryota"),
    organism_taxonomy_02kingdom = c("Plantae"),
    organism_taxonomy_03phylum = c("TestPhylum"),
    organism_taxonomy_04class = c("TestClass"),
    organism_taxonomy_05order = c("TestOrder"),
    organism_taxonomy_06family = c("TestFamily"),
    organism_taxonomy_07tribe = c("TestTribe"),
    organism_taxonomy_08genus = c("TestGenus"),
    organism_taxonomy_09species = c("Test organism"),
    organism_taxonomy_10varietas = c(NA_character_)
  )
  org_tax_ott <- temp_test_path("tax.tsv")
  tidytable::fwrite(x = tax, file = org_tax_ott, sep = "\t")

  output <- temp_test_path("output.tsv")

  res <- benchmark_taxize_spectra(
    input = input,
    keys = keys,
    org_tax_ott = org_tax_ott,
    output = output
  )

  expect_equal(res, output)
  expect_true(file.exists(output))
  result <- tidytable::fread(output)
  expect_true("feature_id" %in% names(result))
})

test_that("test-benchmark_taxize_spectra handles features without organisms", {
  features <- tidytable::tidytable(
    feature_id = c("F1"),
    inchikey_connectivity_layer = c("ZZZZZZZZZZZZZZ")
  )
  input <- temp_test_path("features.tsv")
  tidytable::fwrite(x = features, file = input, sep = "\t")

  # Empty keys
  sop <- tidytable::tidytable(
    structure_inchikey = character(),
    organism_name = character()
  )
  keys <- temp_test_path("keys.tsv")
  tidytable::fwrite(x = sop, file = keys, sep = "\t")

  tax <- tidytable::tidytable(
    organism_name = character(),
    organism_taxonomy_01domain = character(),
    organism_taxonomy_02kingdom = character(),
    organism_taxonomy_03phylum = character(),
    organism_taxonomy_04class = character(),
    organism_taxonomy_05order = character(),
    organism_taxonomy_06family = character(),
    organism_taxonomy_07tribe = character(),
    organism_taxonomy_08genus = character(),
    organism_taxonomy_09species = character(),
    organism_taxonomy_10varietas = character()
  )
  org_tax_ott <- temp_test_path("tax.tsv")
  tidytable::fwrite(x = tax, file = org_tax_ott, sep = "\t")

  output <- temp_test_path("output.tsv")

  res <- benchmark_taxize_spectra(
    input = input,
    keys = keys,
    org_tax_ott = org_tax_ott,
    output = output
  )

  expect_true(file.exists(output))
  result <- tidytable::fread(output)
  expect_equal(nrow(result), 1)
})

## Fixture-based behavior tests ----

test_that("test-benchmark_taxize_spectra basic successful run with helpers", {
  fx <- create_bench_full_set(
    dir = tempdir(),
    feature_ids = c("F1", "F2"),
    inchikey_layers = c("AAAAAAAAAAAAAA", "BBBBBBBBBBBBBB"),
    structure_inchikeys = c("AAAAAAAAAAAAAA-XXXX-XX", "CCCCCCCCCCCCCC-YYYY-YY"),
    organisms = c("OrgA", "OrgB")
  )
  res <- benchmark_taxize_spectra(
    input = fx$features,
    keys = fx$keys,
    org_tax_ott = fx$taxonomy,
    output = fx$output
  )
  expect_equal(res, fx$output)
  out <- read_bench_output(res)
  expect_true("feature_id" %in% names(out))
  expect_equal(nrow(out), 2)
})

test_that("test-benchmark_taxize_spectra handles missing taxonomy levels gracefully", {
  fx <- create_bench_full_set(
    dir = tempdir(),
    feature_ids = c("F1"),
    inchikey_layers = c("AAAAAAAAAAAAAA"),
    structure_inchikeys = c("AAAAAAAAAAAAAA-ZZZ-ZZ"),
    organisms = c("OrgA"),
    with_missing_tax = TRUE
  )
  res <- benchmark_taxize_spectra(
    input = fx$features,
    keys = fx$keys,
    org_tax_ott = fx$taxonomy,
    output = fx$output
  )
  out <- read_bench_output(res)
  expect_true("sample_organism_01_domain" %in% names(out))
  expect_true(anyNA(out$sample_organism_01_domain))
})

test_that("test-benchmark_taxize_spectra samples one organism per feature when multiple available", {
  # Same feature mapped to two organisms via duplicated inchikey connectivity layer
  feature_ids <- c("F1", "F2")
  inchikey_layers <- c("AAAAAAAAAAAAAA", "CCCCCCCCCCCCCC")
  features_path <- create_bench_features(
    tempdir(),
    feature_ids,
    inchikey_layers
  )
  keys_path <- create_bench_keys(
    dir = tempdir(),
    structure_inchikeys = c("AAAAAAAAAAAAAA-AAAA-AA", "AAAAAAAAAAAAAA-BBBB-BB"),
    organisms = c("OrgA", "OrgB")
  )
  tax_path <- create_bench_taxonomy(tempdir(), organisms = c("OrgA", "OrgB"))
  output <- temp_test_path("out.tsv")
  res <- benchmark_taxize_spectra(
    input = features_path,
    keys = keys_path,
    org_tax_ott = tax_path,
    output = output
  )
  out <- read_bench_output(res)
  # Only one row for F1 should be present (sampled) plus F2 with no organism
  expect_true(nrow(out) <= length(feature_ids))
})

test_that("test-benchmark_taxize_spectra retains features without organism match", {
  fx <- create_bench_full_set(
    dir = tempdir(),
    feature_ids = c("F1", "F2"),
    inchikey_layers = c("AAAAAAAAAAAAAA", "BBBBBBBBBBBBBB"),
    structure_inchikeys = c("AAAAAAAAAAAAAA-ZZZ-ZZ"),
    organisms = c("OrgA")
  )
  # Modify keys to only match first feature
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = "AAAAAAAAAAAAAA-ZZZ-ZZ",
      organism_name = "OrgA"
    ),
    fx$keys,
    sep = "\t"
  )
  res <- benchmark_taxize_spectra(
    input = fx$features,
    keys = fx$keys,
    org_tax_ott = fx$taxonomy,
    output = fx$output
  )
  out <- read_bench_output(res)
  expect_equal(length(unique(out$feature_id)), 2)
})

test_that("test-benchmark_taxize_spectra supports repeated taxonomy entries", {
  fx <- create_bench_full_set(
    dir = tempdir(),
    feature_ids = c("F1"),
    inchikey_layers = c("AAAAAAAAAAAAAA"),
    structure_inchikeys = c("AAAAAAAAAAAAAA-AAAA-AA", "AAAAAAAAAAAAAA-BBBB-BB"),
    organisms = c("OrgA", "OrgA")
  )
  res <- benchmark_taxize_spectra(
    input = fx$features,
    keys = fx$keys,
    org_tax_ott = fx$taxonomy,
    output = fx$output
  )
  out <- read_bench_output(res)
  expect_equal(length(unique(out$feature_id)), 1)
  expect_equal(nrow(out), 1)
})

test_that("benchmark_taxize_spectra preserves caller .Random.seed", {
  features_path <- create_bench_features(
    tempdir(),
    c("F1", "F2"),
    c("AAAAAAAAAAAAAA", "CCCCCCCCCCCCCC")
  )
  keys_path <- create_bench_keys(
    dir = tempdir(),
    structure_inchikeys = c("AAAAAAAAAAAAAA-AAAA-AA", "AAAAAAAAAAAAAA-BBBB-BB"),
    organisms = c("OrgA", "OrgB")
  )
  tax_path <- create_bench_taxonomy(tempdir(), organisms = c("OrgA", "OrgB"))

  set.seed(12345L)
  seed_before <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  out1 <- temp_test_path("rng_out1.tsv")
  benchmark_taxize_spectra(
    input = features_path,
    keys = keys_path,
    org_tax_ott = tax_path,
    output = out1
  )
  expect_identical(
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE),
    seed_before
  )
  out2 <- temp_test_path("rng_out2.tsv")
  benchmark_taxize_spectra(
    input = features_path,
    keys = keys_path,
    org_tax_ott = tax_path,
    output = out2
  )
  expect_identical(read_bench_output(out1), read_bench_output(out2))

  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  saved_seed <- if (had_seed) {
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  } else {
    NULL
  }
  withr::defer(
    if (had_seed) {
      assign(".Random.seed", saved_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  )
  if (had_seed) {
    rm(".Random.seed", envir = .GlobalEnv)
  }
  benchmark_taxize_spectra(
    input = features_path,
    keys = keys_path,
    org_tax_ott = tax_path,
    output = temp_test_path("rng_out3.tsv")
  )
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
})

test_that("benchmark_hold_out_pairs removes the sampled species of each true structure", {
  write <- function(x, name) {
    path <- temp_test_path(name)
    tidytable::fwrite(x = x, file = path, sep = "\t")
    path
  }
  input <- write(
    tidytable::tidytable(
      feature_id = c("F1", "F2", "F3"),
      inchikey_connectivity_layer = c(
        "AAAAAAAAAAAAAA",
        "BBBBBBBBBBBBBB",
        "CCCCCCCCCCCCCC"
      )
    ),
    "features.tsv"
  )
  taxed <- write(
    tidytable::tidytable(
      feature_id = c("F1", "F2", "F3"),
      sample_organism_name = c("Gentiana lutea", "Unranked taxon", NA),
      sample_organism_09_species = c("Gentiana lutea", NA, NA)
    ),
    "taxed.tsv"
  )
  keys <- write(
    tidytable::tidytable(
      structure_inchikey = c(
        "AAAAAAAAAAAAAA-XXXXXXXXXX-N",
        "AAAAAAAAAAAAAA-YYYYYYYYYY-N",
        "AAAAAAAAAAAAAA-XXXXXXXXXX-N",
        "BBBBBBBBBBBBBB-XXXXXXXXXX-N",
        "BBBBBBBBBBBBBB-XXXXXXXXXX-N",
        "CCCCCCCCCCCCCC-XXXXXXXXXX-N"
      ),
      organism_name = c(
        "Gentiana lutea",
        "Gentiana lutea subsp. lutea",
        "Gentiana acaulis",
        "Unranked taxon",
        "Another unranked taxon",
        "Gentiana lutea"
      )
    ),
    "keys.tsv"
  )
  org_tax_ott <- write(
    tidytable::tidytable(
      organism_name = c(
        "Gentiana lutea",
        "Gentiana lutea subsp. lutea",
        "Gentiana acaulis",
        "Unranked taxon",
        "Another unranked taxon"
      ),
      organism_taxonomy_09species = c(
        "Gentiana lutea",
        "Gentiana lutea",
        "Gentiana acaulis",
        "notClassified",
        "notClassified"
      )
    ),
    "tax.tsv"
  )
  output <- temp_test_path("held_out.tsv")

  res <- benchmark_hold_out_pairs(input, taxed, keys, org_tax_ott, output)

  expect_identical(res, output)
  kept <- tidytable::fread(output)
  expect_identical(
    paste(substr(kept$structure_inchikey, 1L, 1L), kept$organism_name),
    c("A Gentiana acaulis", "B Another unranked taxon", "C Gentiana lutea")
  )
})

test_that("benchmark_fingerprint_spectra recognizes copies of one acquisition", {
  spectrum <- cbind(
    mz = c(50.011, 77.039, 91.054, 105.07, 119.086, 133.101, 150.2),
    intensity = c(3, 100, 45.2, 12, 60, 0.4, 25)
  )
  rescaled <- spectrum
  rescaled[, 2L] <- rescaled[, 2L] * 9.99
  # Another export of the same acquisition, m/z written with more decimals
  rescaled[, 1L] <- rescaled[, 1L] + 0.0004
  denoised <- spectrum[spectrum[, 2L] > 1, ]
  replicate <- spectrum
  replicate[, 2L] <- c(3, 100, 52, 12, 48, 0.4, 25)

  prints <- benchmark_fingerprint_spectra(
    list(spectrum, rescaled, denoised, replicate)
  )
  expect_identical(prints[[2L]], prints[[1L]])
  expect_identical(prints[[3L]], prints[[1L]])
  expect_false(prints[[4L]] == prints[[1L]])
})
