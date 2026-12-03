# Test Suite: prepare_libraries_sop_merged taxonomy ----

library(testthat)

test_that("complete_organism_taxonomy handles empty missing data", {
  table_keys <- tidytable::tidytable(
    organism_name = c("Org1", "Org2")
  )

  table_org_tax_ott <- tidytable::tidytable(
    organism_name = c("Org1", "Org2"),
    kingdom = c("Plantae", "Plantae")
  )

  result <- complete_organism_taxonomy(table_keys, table_org_tax_ott)

  expect_equal(nrow(result), 2)
})

test_that("apply_taxonomic_filter filters correctly", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_filter_test")
  table_org_tax_ott <- load_fixture("organism_taxonomy_family")

  result <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "family",
    value = "Fam1"
  )

  expect_equal(nrow(result), 2)
  expect_true(all(c("Plant1", "Plant3") %in% result$organism_name))
})

test_that("apply_taxonomic_filter errors on no matches", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_single")
  table_org_tax_ott <- load_fixture("organism_taxonomy_single_family")

  expect_error(
    apply_taxonomic_filter(
      table_keys,
      table_org_tax_ott,
      level = "family",
      value = "NonExistent"
    ),
    "filter led to no entries",
    class = "tima_validation_error"
  )
})

## complete_organism_taxonomy ----

test_that("test-complete_organism_taxonomy returns original when all organisms present", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("organism_keys_basic")
  table_org_tax_ott <- load_fixture("organism_taxonomy_basic")

  result <- complete_organism_taxonomy(table_keys, table_org_tax_ott)

  expect_equal(nrow(result), 2)
  expect_equal(sort(result$organism_name), sort(c("Org1", "Org2")))
})

test_that("test-complete_organism_taxonomy handles all missing organisms", {
  skip_if_no_network("https://api.opentreeoflife.org")
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("organism_keys_new")
  table_org_tax_ott <- load_fixture("organism_taxonomy_empty")

  # This will try to fetch taxonomy - may fail in test environment
  # We just check it doesn't error
  expect_warning(
    complete_organism_taxonomy(table_keys, table_org_tax_ott),
    "NewOrg2, NewOrg1 are not matched",
    fixed = TRUE
  )
})

test_that("test-complete_organism_taxonomy handles mixed missing/present", {
  skip_if_no_network("https://api.opentreeoflife.org")
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("organism_keys_mixed")
  table_org_tax_ott <- load_fixture("organism_taxonomy_partial")

  # Should attempt to fetch taxonomy for NewOrg
  expect_warning(
    complete_organism_taxonomy(table_keys, table_org_tax_ott),
    "NewOrg are not matched",
    fixed = TRUE
  )
})

test_that("test-complete_organism_taxonomy preserves existing data", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("organism_keys_basic")
  table_org_tax_ott <- load_fixture("organism_taxonomy_multi_level")

  result <- complete_organism_taxonomy(table_keys, table_org_tax_ott)

  expect_equal(result$organism_taxonomy_ottol_kingdom, c("Plantae", "Animalia"))
  expect_equal(result$organism_taxonomy_ottol_family, c("Fam1", "Fam2"))
})

## apply_taxonomic_filter ----

test_that("test-apply_taxonomic_filter filters by kingdom", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_kingdom")
  table_org_tax_ott <- load_fixture("organism_taxonomy_kingdom")

  result <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "kingdom",
    value = "Plantae"
  )

  expect_equal(nrow(result), 2)
  expect_true(all(c("Plant1", "Plant2") %in% result$organism_name))
})

test_that("test-apply_taxonomic_filter filters by genus", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_genus")
  table_org_tax_ott <- load_fixture("organism_taxonomy_genus")

  result <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "genus",
    value = "Genus1"
  )

  expect_equal(nrow(result), 2)
  expect_true(all(c("Species1", "Species3") %in% result$organism_name))
})

test_that("test-apply_taxonomic_filter filters by species", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_species")
  table_org_tax_ott <- load_fixture("organism_taxonomy_species")

  result <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "species",
    value = "Homo sapiens"
  )

  expect_equal(nrow(result), 1)
  expect_equal(result$organism_name, "Homo sapiens")
})

test_that("test-apply_taxonomic_filter handles case sensitivity", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_two_orgs")
  table_org_tax_ott <- load_fixture("organism_taxonomy_case_test")

  # Test exact case match
  result <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "family",
    value = "Fabaceae"
  )

  expect_equal(nrow(result), 1)
  expect_equal(result$organism_name, "Org1")
})

test_that("test-apply_taxonomic_filter handles NA taxonomy values", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_three_orgs")
  table_org_tax_ott <- load_fixture("organism_taxonomy_order_na")

  result <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "order",
    value = "Order1"
  )

  # Should only match Org1 and Org3
  expect_equal(nrow(result), 2)
  expect_false("Org2" %in% result$organism_name)
})

test_that("apply_taxonomic_filter distinguishes order from infraorder and supports sub-ranks", {
  table_keys <- data.frame(
    structure_inchikey = c("IK1", "IK2"),
    organism_name = c("OrgA", "OrgB")
  )
  table_org_tax_ott <- data.frame(
    organism_name = c("OrgA", "OrgB"),
    organism_taxonomy_05_1infraorder = c("Order1", "Infra2"),
    organism_taxonomy_05order = c("OtherOrder", "Order1"),
    organism_taxonomy_06_1subfamily = c("SubfamA", "SubfamB")
  )

  res_order <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "order",
    value = "Order1"
  )
  expect_identical(res_order$organism_name, "OrgB")

  res_subfamily <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "subfamily",
    value = "SubfamA"
  )
  expect_identical(res_subfamily$organism_name, "OrgA")

  expect_silent(call_validate_sop_merged(
    files = "dummy.csv",
    filter = TRUE,
    level = "subfamily",
    value = "SubfamA"
  ))
})

test_that("test-apply_taxonomic_filter returns unique structures", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_duplicate_structures")
  table_org_tax_ott <- load_fixture("organism_taxonomy_class")

  result <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "class",
    value = "Class1"
  )

  # Should return both rows for structure A (different organisms)
  expect_equal(nrow(result), 2)
  expect_equal(sum(result$structure_inchikey == "A"), 2)
})

test_that("test-apply_taxonomic_filter handles empty result", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_two_orgs")
  table_org_tax_ott <- load_fixture("organism_taxonomy_phylum")

  # Filter by non-existent value
  expect_error(
    apply_taxonomic_filter(
      table_keys,
      table_org_tax_ott,
      level = "phylum",
      value = "NonExistentPhylum"
    ),
    "filter led to no entries",
    class = "tima_validation_error"
  )
})

test_that("test-apply_taxonomic_filter handles missing taxonomy column", {
  # Load fixtures instead of creating inline
  table_keys <- load_fixture("structure_keys_single")
  table_org_tax_ott <- load_fixture("organism_taxonomy_missing_column")

  expect_error(
    apply_taxonomic_filter(
      table_keys,
      table_org_tax_ott,
      level = "tribe",
      value = "TestTribe"
    ),
    "no column found matching requested taxonomic level",
    class = "tima_validation_error"
  )
})

test_that("test-complete_organism_taxonomy handles duplicate organism names", {
  table_keys <- tidytable::tidytable(
    organism_name = c("Org1", "Org1", "Org2")
  )

  table_org_tax_ott <- tidytable::tidytable(
    organism_name = c("Org1", "Org2"),
    organism_taxonomy_ottol_kingdom = c("Plantae", "Animalia")
  )

  result <- complete_organism_taxonomy(table_keys, table_org_tax_ott)

  # Should still return 2 unique organisms
  expect_true(nrow(result) >= 2)
})

## enrich_taxonomy_from_cache ----

test_that("enrich_taxonomy_from_cache returns taxonomy_table when cache_path is NULL", {
  taxonomy <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "PathA",
    structure_tax_npc_02sup = "SuperA",
    structure_tax_npc_03cla = "ClassA"
  )
  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = NULL,
    key_col = "structure_smiles",
    all_keys = c("C", "CC"),
    taxonomy_name = "NPClassifier"
  )
  expect_equal(nrow(result), 1)
})

test_that("enrich_taxonomy_from_cache returns taxonomy_table when cache file does not exist", {
  taxonomy <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "PathA",
    structure_tax_npc_02sup = "SuperA",
    structure_tax_npc_03cla = "ClassA"
  )
  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = "/nonexistent/file.tsv",
    key_col = "structure_smiles",
    all_keys = c("C", "CC"),
    taxonomy_name = "NPClassifier"
  )
  expect_equal(nrow(result), 1)
})

test_that("enrich_taxonomy_from_cache enriches NPC taxonomy from cache with internal column names", {
  tmpdir <- withr::local_tempdir()

  taxonomy <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "PathA",
    structure_tax_npc_02sup = "SuperA",
    structure_tax_npc_03cla = "ClassA"
  )

  # Cache with same internal column names
  cache <- tidytable::tidytable(
    structure_smiles = c("CC", "CCC"),
    structure_tax_npc_01pat = c("PathB", "PathC"),
    structure_tax_npc_02sup = c("SuperB", "SuperC"),
    structure_tax_npc_03cla = c("ClassB", "ClassC")
  )
  cache_path <- file.path(tmpdir, "npc_cache.tsv")
  tidytable::fwrite(cache, cache_path, sep = "\t")

  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = cache_path,
    key_col = "structure_smiles",
    all_keys = c("C", "CC", "CCC"),
    taxonomy_name = "NPClassifier"
  )
  expect_equal(nrow(result), 3)
  expect_true("CC" %in% result$structure_smiles)
  expect_true("CCC" %in% result$structure_smiles)
})

test_that("enrich_taxonomy_from_cache applies column mapping for external format", {
  tmpdir <- withr::local_tempdir()

  taxonomy <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "PathA",
    structure_tax_npc_02sup = "SuperA",
    structure_tax_npc_03cla = "ClassA"
  )

  # Cache with external column names (from NPClassifier API)
  cache <- tidytable::tidytable(
    structure_smiles = c("CC"),
    pathway = c("PathB"),
    superclass = c("SuperB"),
    class = c("ClassB")
  )
  cache_path <- file.path(tmpdir, "npc_cache_ext.tsv")
  tidytable::fwrite(cache, cache_path, sep = "\t")

  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = cache_path,
    key_col = "structure_smiles",
    all_keys = c("C", "CC"),
    col_mapping = list(
      "structure_smiles" = "structure_smiles",
      "structure_tax_npc_01pat" = "pathway",
      "structure_tax_npc_02sup" = "superclass",
      "structure_tax_npc_03cla" = "class"
    ),
    taxonomy_name = "NPClassifier"
  )
  expect_equal(nrow(result), 2)
  added <- result[result$structure_smiles == "CC", ]
  expect_equal(added$structure_tax_npc_01pat, "PathB")
})

test_that("enrich_taxonomy_from_cache does not duplicate existing entries", {
  tmpdir <- withr::local_tempdir()

  taxonomy <- tidytable::tidytable(
    structure_smiles = c("C", "CC"),
    structure_tax_npc_01pat = c("PathA", "PathB"),
    structure_tax_npc_02sup = c("SuperA", "SuperB"),
    structure_tax_npc_03cla = c("ClassA", "ClassB")
  )

  # Cache also has "CC" but all keys are already covered

  cache <- tidytable::tidytable(
    structure_smiles = c("CC"),
    structure_tax_npc_01pat = c("PathB_alt"),
    structure_tax_npc_02sup = c("SuperB_alt"),
    structure_tax_npc_03cla = c("ClassB_alt")
  )
  cache_path <- file.path(tmpdir, "npc_cache.tsv")
  tidytable::fwrite(cache, cache_path, sep = "\t")

  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = cache_path,
    key_col = "structure_smiles",
    all_keys = c("C", "CC"),
    taxonomy_name = "NPClassifier"
  )
  # Should not add anything since all keys already have taxonomy
  expect_equal(nrow(result), 2)
})

test_that("enrich_taxonomy_from_cache enriches ClassyFire taxonomy", {
  tmpdir <- withr::local_tempdir()

  taxonomy <- tidytable::tidytable(
    structure_inchikey = "AAAAA",
    structure_tax_cla_chemontid = "0001",
    structure_tax_cla_01kin = "Organic",
    structure_tax_cla_02sup = "Lipids",
    structure_tax_cla_03cla = "Fatty acyls",
    structure_tax_cla_04dirpar = "Fatty acids"
  )

  cache <- tidytable::tidytable(
    structure_inchikey = c("BBBBB"),
    structure_tax_cla_chemontid = c("0002"),
    structure_tax_cla_01kin = c("Organic"),
    structure_tax_cla_02sup = c("Alkaloids"),
    structure_tax_cla_03cla = c("Amines"),
    structure_tax_cla_04dirpar = c("Primary amines")
  )
  cache_path <- file.path(tmpdir, "cla_cache.tsv")
  tidytable::fwrite(cache, cache_path, sep = "\t")

  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = cache_path,
    key_col = "structure_inchikey",
    all_keys = c("AAAAA", "BBBBB"),
    taxonomy_name = "ClassyFire"
  )
  expect_equal(nrow(result), 2)
  expect_true("BBBBB" %in% result$structure_inchikey)
})

test_that("enrich_taxonomy_from_cache writes back library entries to cache for persistence", {
  tmpdir <- withr::local_tempdir()

  # Library already has taxonomy for "C"
  taxonomy <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "PathA",
    structure_tax_npc_02sup = "SuperA",
    structure_tax_npc_03cla = "ClassA"
  )

  # Cache has taxonomy for "CC" only
  cache <- tidytable::tidytable(
    structure_smiles = c("CC"),
    structure_tax_npc_01pat = c("PathB"),
    structure_tax_npc_02sup = c("SuperB"),
    structure_tax_npc_03cla = c("ClassB")
  )
  cache_path <- file.path(tmpdir, "npc_cache.tsv")
  tidytable::fwrite(cache, cache_path, sep = "\t")

  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = cache_path,
    key_col = "structure_smiles",
    all_keys = c("C", "CC"),
    taxonomy_name = "NPClassifier"
  )

  # Result should have both

  expect_equal(nrow(result), 2)

  # Cache file should now also contain "C" (written back from library)
  updated_cache <- tidytable::fread(cache_path)
  expect_true("C" %in% updated_cache$structure_smiles)
  expect_true("CC" %in% updated_cache$structure_smiles)
  expect_equal(nrow(updated_cache), 2)
})

test_that("enrich_taxonomy_from_cache handles classy_magic long-name NPC format", {
  tmpdir <- withr::local_tempdir()

  taxonomy <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "PathA",
    structure_tax_npc_02sup = "SuperA",
    structure_tax_npc_03cla = "ClassA"
  )

  # Cache with classy_magic long-name format
  cache <- tidytable::tidytable(
    structure_smiles = c("CC"),
    structure_taxonomy_npclassifier_01pathway = c("PathB"),
    structure_taxonomy_npclassifier_02superclass = c("SuperB"),
    structure_taxonomy_npclassifier_03class = c("ClassB")
  )
  cache_path <- file.path(tmpdir, "npc_long.tsv")
  tidytable::fwrite(cache, cache_path, sep = "\t")

  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = cache_path,
    key_col = "structure_smiles",
    all_keys = c("C", "CC"),
    col_mapping = list(
      "structure_smiles" = "structure_smiles",
      "structure_tax_npc_01pat" = c(
        "pathway",
        "structure_taxonomy_npclassifier_01pathway"
      ),
      "structure_tax_npc_02sup" = c(
        "superclass",
        "structure_taxonomy_npclassifier_02superclass"
      ),
      "structure_tax_npc_03cla" = c(
        "class",
        "structure_taxonomy_npclassifier_03class"
      )
    ),
    taxonomy_name = "NPClassifier"
  )
  expect_equal(nrow(result), 2)
  added <- result[result$structure_smiles == "CC", ]
  expect_equal(added$structure_tax_npc_01pat, "PathB")
})

test_that("enrich_taxonomy_from_cache handles marimo CSV format (smiles key column)", {
  tmpdir <- withr::local_tempdir()

  taxonomy <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "PathA",
    structure_tax_npc_02sup = "SuperA",
    structure_tax_npc_03cla = "ClassA"
  )

  # Cache with marimo format: 'smiles' key, 'pathway', 'superclass', 'class'
  cache <- tidytable::tidytable(
    smiles = c("CC"),
    pathway = c("PathB"),
    superclass = c("SuperB"),
    class = c("ClassB"),
    isglycoside = c("False"),
    error = c("")
  )
  cache_path <- file.path(tmpdir, "npc_marimo.csv")
  tidytable::fwrite(cache, cache_path, sep = ",")

  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = cache_path,
    key_col = "structure_smiles",
    all_keys = c("C", "CC"),
    col_mapping = list(
      "structure_smiles" = "smiles",
      "structure_tax_npc_01pat" = c(
        "pathway",
        "structure_taxonomy_npclassifier_01pathway"
      ),
      "structure_tax_npc_02sup" = c(
        "superclass",
        "structure_taxonomy_npclassifier_02superclass"
      ),
      "structure_tax_npc_03cla" = c(
        "class",
        "structure_taxonomy_npclassifier_03class"
      )
    ),
    taxonomy_name = "NPClassifier"
  )
  expect_equal(nrow(result), 2)
  added <- result[result$structure_smiles == "CC", ]
  expect_equal(added$structure_tax_npc_01pat, "PathB")
})

test_that("enrich_taxonomy_from_cache parses headerless TSV ClassyFire cache (.csv extension)", {
  tmpdir <- withr::local_tempdir()

  taxonomy <- tidytable::tidytable(
    structure_inchikey = "EXISTINGIK00001-UHFFFAOYSA-N",
    structure_tax_cla_chemontid = "CHEMONTID:0000001",
    structure_tax_cla_01kin = "Organic compounds",
    structure_tax_cla_02sup = "Lipids",
    structure_tax_cla_03cla = "Fatty Acyls",
    structure_tax_cla_04dirpar = "Fatty acids"
  )

  # Exact format from production classyfire_cache.csv (headerless TSV with spaces and commas in values)
  cache_path <- file.path(tmpdir, "classyfire_cache.csv")
  writeLines(
    c(
      paste(
        "AAABBEXKLPHOMC-UHFFFAOYSA-N",
        "CHEMONTID:0003469",
        "Organic compounds",
        "Benzenoids",
        "Benzene and substituted derivatives",
        "N-benzylbenzamides",
        sep = "\t"
      ),
      paste(
        "BBBBBBBBBBBBBB-UHFFFAOYSA-N",
        "CHEMONTID:0001234",
        "Organic compounds",
        "Phenylpropanoids and polyketides",
        "Flavonoids, 3-substituted",
        "Flavones",
        sep = "\t"
      )
    ),
    con = cache_path
  )

  result <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = cache_path,
    key_col = "structure_inchikey",
    all_keys = c(
      "EXISTINGIK00001-UHFFFAOYSA-N",
      "AAABBEXKLPHOMC-UHFFFAOYSA-N"
    ),
    col_mapping = list(
      "structure_inchikey" = "inchikey",
      "structure_tax_cla_chemontid" = c(
        "chemontid",
        "structure_taxonomy_classyfire_chemontid"
      ),
      "structure_tax_cla_01kin" = c(
        "kingdom",
        "structure_taxonomy_classyfire_01kingdom"
      ),
      "structure_tax_cla_02sup" = c(
        "superclass",
        "structure_taxonomy_classyfire_02superclass"
      ),
      "structure_tax_cla_03cla" = c(
        "class",
        "structure_taxonomy_classyfire_03class"
      ),
      "structure_tax_cla_04dirpar" = c(
        "directparent",
        "structure_taxonomy_classyfire_04directparent"
      )
    ),
    taxonomy_name = "ClassyFire"
  )

  expect_equal(nrow(result), 2L)
  added <- result[
    result$structure_inchikey == "AAABBEXKLPHOMC-UHFFFAOYSA-N",
  ]
  expect_equal(added$structure_tax_cla_chemontid, "CHEMONTID:0003469")
  expect_equal(added$structure_tax_cla_01kin, "Organic compounds")
  expect_equal(added$structure_tax_cla_02sup, "Benzenoids")
  expect_equal(
    added$structure_tax_cla_03cla,
    "Benzene and substituted derivatives"
  )
  expect_equal(added$structure_tax_cla_04dirpar, "N-benzylbenzamides")
})

test_that("apply_taxonomic_filter matches organisms without expanding non-matching keys", {
  keys <- tidytable::tidytable(
    structure_inchikey = c(
      "IK1-UHFFFAOYSA-N",
      "IK2-UHFFFAOYSA-N",
      "IK1-UHFFFAOYSA-N"
    ),
    structure_smiles_no_stereo = c("C", "CC", "C"),
    organism_name = c("Rosa canina", "Pinus sylvestris", "Rosa canina"),
    reference_doi = c("10.1/a", "10.1/b", "10.1/a")
  )
  tax <- tidytable::tidytable(
    organism_name = c("Rosa canina", "Pinus sylvestris"),
    organism_taxonomy_06family = c("Rosaceae", "Pinaceae")
  )
  out <- apply_taxonomic_filter(keys, tax, level = "family", value = "Rosaceae")
  expect_equal(nrow(out), 1L)
  expect_equal(out$organism_name, "Rosa canina")
})

test_that("enrich_taxonomy_from_cache skips disk rewrite when cache is already normalized and complete", {
  tmpdir <- withr::local_tempdir()

  taxonomy <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "PathA",
    structure_tax_npc_02sup = "SuperA",
    structure_tax_npc_03cla = "ClassA"
  )
  cache <- tidytable::tidytable(
    structure_smiles = c("C", "CC"),
    structure_tax_npc_01pat = c("PathA", "PathB"),
    structure_tax_npc_02sup = c("SuperA", "SuperB"),
    structure_tax_npc_03cla = c("ClassA", "ClassB")
  )
  cache_path <- file.path(tmpdir, "npc_cache.tsv")
  tidytable::fwrite(cache, cache_path, sep = "\t")
  old_time <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC")
  Sys.setFileTime(cache_path, old_time)

  res1 <- enrich_taxonomy_from_cache(
    taxonomy_table = taxonomy,
    cache_path = cache_path,
    key_col = "structure_smiles",
    all_keys = c("C", "CC"),
    taxonomy_name = "NPClassifier"
  )
  expect_equal(nrow(res1), 2L)
  expect_equal(as.numeric(file.mtime(cache_path)), as.numeric(old_time))
})

test_that(".normalize_and_write_cache normalizes columns, replaces notClassified, writes tsv/gz, and handles write errors", {
  tmp_dir <- withr::local_tempdir()
  raw_cache <- tidytable::tidytable(
    structure_smiles = c("C", "CC", "C"),
    structure_tax_npc_01pat = c("Alkaloids", "notClassified", "Alkaloids"),
    num_col = factor(c("notClassified", "Terpenoids", "notClassified")),
    extra_col = c("drop1", "drop2", "drop3")
  )
  expected_cols <- c("structure_smiles", "structure_tax_npc_01pat", "num_col")

  # 1. Plain TSV output
  tsv_path <- file.path(tmp_dir, "norm_cache.tsv")
  ok_tsv <- .normalize_and_write_cache(
    cache_data = raw_cache,
    cache_path = tsv_path,
    expected_cols = expected_cols,
    taxonomy_name = "NPClassifier"
  )
  expect_true(ok_tsv)
  read_back <- tidytable::fread(tsv_path, na.strings = "")
  expect_identical(nrow(read_back), 2L)
  expect_identical(colnames(read_back), expected_cols)
  expect_identical(read_back$structure_smiles, c("C", "CC"))
  expect_identical(
    read_back$structure_tax_npc_01pat,
    c("Alkaloids", NA_character_)
  )
  expect_identical(read_back$num_col, c(NA_character_, "Terpenoids"))

  # 2. Gzipped TSV.gz output
  gz_path <- file.path(tmp_dir, "norm_cache.tsv.gz")
  ok_gz <- .normalize_and_write_cache(
    cache_data = raw_cache,
    cache_path = gz_path,
    expected_cols = expected_cols,
    taxonomy_name = "NPClassifier"
  )
  expect_true(ok_gz)
  read_gz <- safe_fread(gz_path, na.strings = "")
  expect_identical(nrow(read_gz), 2L)

  # 3. Error fallback returns FALSE without throwing
  bad_path <- file.path(tmp_dir, "nonexistent_subdir", "fail.tsv")
  ok_err <- .normalize_and_write_cache(
    cache_data = raw_cache,
    cache_path = bad_path,
    expected_cols = expected_cols,
    taxonomy_name = "NPClassifier"
  )
  expect_false(ok_err)

  # 4. enrich_taxonomy_from_cache triggers .normalize_and_write_cache when supplement is NULL but needs_disk_norm is TRUE
  csv_cache_path <- file.path(tmp_dir, "dirty_cache.tsv")
  writeLines(
    c(
      "structure_smiles,structure_tax_npc_01pat",
      "C,notClassified"
    ),
    csv_cache_path
  )
  tax_tbl <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "Alkaloids"
  )
  res_enr <- enrich_taxonomy_from_cache(
    taxonomy_table = tax_tbl,
    cache_path = csv_cache_path,
    key_col = "structure_smiles",
    all_keys = "C",
    taxonomy_name = "NPClassifier"
  )
  expect_identical(res_enr$structure_tax_npc_01pat, "Alkaloids")
  norm_lines <- readLines(csv_cache_path)
  expect_true(grepl("\t", norm_lines[[1]], fixed = TRUE))
  expect_false(any(grepl("notClassified", norm_lines, fixed = TRUE)))
})

test_that("complete_organism_taxonomy handles all-NA keys and enriches missing organisms with type coercion", {
  tax_init <- tidytable::tidytable(
    organism_name = "Gentiana lutea",
    organism_taxonomy_ottid = "100",
    flag_col = "TRUE",
    list_col = "a"
  )

  # 1. All-NA organism_name returns table_org_tax_ott unchanged
  keys_na <- tidytable::tidytable(
    organism_name = c(NA_character_, NA_character_)
  )
  expect_identical(complete_organism_taxonomy(keys_na, tax_init), tax_init)

  # 2. Missing organism triggers get_organism_taxonomy_ott and coerces numeric/list/logical cols to character
  keys_missing <- tidytable::tidytable(
    organism_name = c("Gentiana lutea", "Arabidopsis thaliana", NA_character_)
  )
  local_mocked_bindings(
    get_organism_taxonomy_ott = function(df, retry = FALSE) {
      expect_identical(df$organism, "Arabidopsis thaliana")
      expect_false(retry)
      data.frame(
        organism_name = "Arabidopsis thaliana",
        organism_taxonomy_ottid = 200L,
        flag_col = FALSE,
        list_col = I(list("b")),
        stringsAsFactors = FALSE
      )
    }
  )

  res <- complete_organism_taxonomy(keys_missing, tax_init)
  expect_identical(nrow(res), 2L)
  expect_identical(
    res$organism_name,
    c("Gentiana lutea", "Arabidopsis thaliana")
  )
  expect_identical(res$organism_taxonomy_ottid, c("100", "200"))
  expect_identical(res$flag_col, c("TRUE", "FALSE"))
  expect_identical(res$list_col, c("a", "b"))
})

test_that("taxonomy cache internal helpers cover all compression, headerless, normalization, and write-back branches", {
  tmp_dir <- withr::local_tempdir()

  # 1. .get_existing_keys on NULL/empty table
  expect_identical(
    .get_existing_keys(NULL, "structure_smiles"),
    character(0)
  )
  expect_identical(
    .get_existing_keys(tidytable::tidytable(), "structure_smiles"),
    character(0)
  )

  # 2. .prepare_cache_supplement with empty existing_keys, no matching keys, and missing expected_cols
  cache_data <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "Alkaloids"
  )
  expect_null(
    .prepare_cache_supplement(
      cache_data = cache_data,
      key_col = "structure_smiles",
      all_keys = "UNMATCHED_SMI",
      existing_keys = character(0),
      expected_cols = c("structure_smiles", "structure_tax_npc_01pat"),
      taxonomy_name = "NPClassifier"
    )
  )
  supp_filled <- .prepare_cache_supplement(
    cache_data = cache_data,
    key_col = "structure_smiles",
    all_keys = "C",
    existing_keys = character(0),
    expected_cols = c(
      "structure_smiles",
      "structure_tax_npc_01pat",
      "missing_col"
    ),
    taxonomy_name = "NPClassifier"
  )
  expect_identical(nrow(supp_filled), 1L)
  expect_identical(supp_filled$missing_col, NA_character_)

  # 3. .read_taxonomy_cache_file: empty file, single-col, .gz, .bz2, and headerless with col_mapping / empty expected_cols
  empty_file <- file.path(tmp_dir, "empty.tsv")
  writeLines("", empty_file)
  expect_identical(
    nrow(
      .read_taxonomy_cache_file(
        cache_path = empty_file,
        taxonomy_name = "NPC",
        key_col = "structure_smiles",
        all_keys = "C",
        expected_cols = character(0),
        col_mapping = NULL
      )
    ),
    0L
  )

  single_col_file <- file.path(tmp_dir, "single.tsv")
  writeLines(c("structure_smiles", "C"), single_col_file)
  res_single <- .read_taxonomy_cache_file(
    cache_path = single_col_file,
    taxonomy_name = "NPC",
    key_col = "structure_smiles",
    all_keys = "C",
    expected_cols = "structure_smiles",
    col_mapping = NULL
  )
  expect_identical(res_single$structure_smiles, "C")

  # .gz and .bz2 compressed headerless files with col_mapping vs NULL
  gz_file <- file.path(tmp_dir, "cache.tsv.gz")
  gz_con <- gzfile(gz_file, "wt")
  writeLines("VNWKTOKETHGBQD-UHFFFAOYSA-N\tCHEMONTID:0000001", gz_con)
  close(gz_con)
  res_gz <- .read_taxonomy_cache_file(
    cache_path = gz_file,
    taxonomy_name = "CLA",
    key_col = "structure_inchikey",
    all_keys = "VNWKTOKETHGBQD-UHFFFAOYSA-N",
    expected_cols = character(0),
    col_mapping = list(
      structure_inchikey = "inchikey",
      structure_tax_cla_chemontid = "chemontid"
    )
  )
  expect_identical(
    names(res_gz),
    c("structure_inchikey", "structure_tax_cla_chemontid")
  )

  bz_file <- file.path(tmp_dir, "cache.tsv.bz2")
  bz_con <- bzfile(bz_file, "wt")
  writeLines("VNWKTOKETHGBQD-UHFFFAOYSA-N\tCHEMONTID:0000001", bz_con)
  close(bz_con)
  res_bz <- .read_taxonomy_cache_file(
    cache_path = bz_file,
    taxonomy_name = "CLA",
    key_col = "structure_inchikey",
    all_keys = "VNWKTOKETHGBQD-UHFFFAOYSA-N",
    expected_cols = character(0),
    col_mapping = NULL
  )
  expect_identical(nrow(res_bz), 1L)

  # 4. .cache_needs_disk_normalization branches
  clean_df <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "Alkaloids"
  )
  expect_true(
    .cache_needs_disk_normalization(
      cache_data = clean_df,
      expected_cols = c("structure_smiles", "other_col")
    )
  )
  nc_df <- tidytable::tidytable(
    structure_smiles = "C",
    structure_tax_npc_01pat = "notClassified"
  )
  expect_true(
    .cache_needs_disk_normalization(
      cache_data = nc_df,
      expected_cols = c("structure_smiles", "structure_tax_npc_01pat")
    )
  )

  # 5. .write_enriched_taxonomy_to_cache branches
  # 5a. Early return FALSE when taxonomy_table is NULL and needs_disk_norm is FALSE
  expect_false(
    .write_enriched_taxonomy_to_cache(
      enriched = clean_df,
      cache_path = file.path(tmp_dir, "noop.tsv"),
      expected_cols = names(clean_df),
      col_mapping = NULL,
      taxonomy_name = "NPC",
      existing_cache = clean_df,
      taxonomy_table = NULL,
      key_col = "structure_smiles",
      needs_disk_norm = FALSE
    )
  )

  # 5b. existing_cache = NULL reads from disk, applies col_mapping, fills missing cols, handles non-char/notClassified, key_col = NULL, writes .gz
  wb_gz <- file.path(tmp_dir, "wb_cache.tsv.gz")
  tidytable::fwrite(
    tidytable::tidytable(smiles = "C", pat = "notClassified"),
    wb_gz,
    sep = "\t",
    compress = "gzip"
  )
  src_tbl <- tidytable::tidytable(
    structure_smiles = "CC",
    num_col = factor("notClassified")
  )
  ok_wb <- .write_enriched_taxonomy_to_cache(
    enriched = src_tbl,
    cache_path = wb_gz,
    expected_cols = c(
      "structure_smiles",
      "structure_tax_npc_01pat",
      "num_col"
    ),
    col_mapping = list(
      structure_smiles = "smiles",
      structure_tax_npc_01pat = "pat"
    ),
    taxonomy_name = "NPC",
    existing_cache = NULL,
    taxonomy_table = src_tbl,
    key_col = NULL,
    needs_disk_norm = TRUE
  )
  expect_true(ok_wb)
  wb_read <- safe_fread(wb_gz, na.strings = "")
  expect_identical(nrow(wb_read), 2L)
  expect_true(all(is.na(wb_read$structure_tax_npc_01pat)))

  # 5c. existing_cache = NULL with nonexistent file & empty source_for_new, and error fallback when path is a directory
  wb_empty <- file.path(tmp_dir, "wb_empty.tsv")
  expect_true(
    suppressWarnings(
      .write_enriched_taxonomy_to_cache(
        enriched = tidytable::tidytable(),
        cache_path = wb_empty,
        expected_cols = "structure_smiles",
        col_mapping = NULL,
        taxonomy_name = "NPC",
        existing_cache = NULL,
        taxonomy_table = NULL,
        key_col = NULL,
        needs_disk_norm = TRUE
      )
    )
  )
  dir_path <- file.path(tmp_dir, "as_dir")
  dir.create(dir_path)
  expect_false(
    .write_enriched_taxonomy_to_cache(
      enriched = clean_df,
      cache_path = dir_path,
      expected_cols = names(clean_df),
      col_mapping = NULL,
      taxonomy_name = "NPC",
      existing_cache = clean_df,
      taxonomy_table = clean_df,
      key_col = "structure_smiles",
      needs_disk_norm = TRUE
    )
  )

  # 6. enrich_taxonomy_from_cache edge branches: NULL taxonomy_table, empty cache file, missing key_col, read error
  valid_cache_path <- file.path(tmp_dir, "valid_npc.tsv")
  tidytable::fwrite(clean_df, valid_cache_path, sep = "\t")
  res_null_tax <- enrich_taxonomy_from_cache(
    taxonomy_table = NULL,
    cache_path = valid_cache_path,
    key_col = "structure_smiles",
    all_keys = "C",
    col_mapping = list(structure_smiles = "structure_smiles"),
    taxonomy_name = "NPC"
  )
  expect_identical(nrow(res_null_tax), 1L)

  res_null_tax_nomap <- enrich_taxonomy_from_cache(
    taxonomy_table = NULL,
    cache_path = empty_file,
    key_col = "structure_smiles",
    all_keys = "C",
    col_mapping = NULL,
    taxonomy_name = "NPC"
  )
  expect_null(res_null_tax_nomap)

  wrong_key_path <- file.path(tmp_dir, "wrong_key.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      other_col = "C",
      structure_tax_npc_01pat = "Terpenoids"
    ),
    wrong_key_path,
    sep = "\t"
  )
  orig_wrong_lines <- readLines(wrong_key_path)
  expect_no_warning(
    expect_identical(
      enrich_taxonomy_from_cache(
        taxonomy_table = clean_df,
        cache_path = wrong_key_path,
        key_col = "structure_smiles",
        all_keys = c("C", "CC"),
        taxonomy_name = "NPC"
      ),
      clean_df
    )
  )
  expect_identical(readLines(wrong_key_path), orig_wrong_lines)

  # Directory as cache_path triggers read error in .read_taxonomy_cache_file and returns taxonomy_table
  expect_identical(
    suppressWarnings(
      enrich_taxonomy_from_cache(
        taxonomy_table = clean_df,
        cache_path = dir_path,
        key_col = "structure_smiles",
        all_keys = c("C", "CC"),
        taxonomy_name = "NPC"
      )
    ),
    clean_df
  )

  # fake_pubchemlite validation and placeholder generation
  expect_error(fake_pubchemlite(123), class = "tima_validation_error")
  fake_pcl <- withr::local_tempfile(fileext = ".csv")
  expect_identical(fake_pubchemlite(fake_pcl), fake_pcl)
  expect_true(file.exists(fake_pcl))
})
