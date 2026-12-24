# Test Suite: prepare_libraries_sop_merged ----

library(testthat)

## Validation ----

test_that("validate_sop_merged_inputs accepts valid inputs", {
  expect_silent(call_validate_sop_merged())
})

test_that("validate_sop_merged_inputs rejects invalid filter", {
  expect_error(
    call_validate_sop_merged(filter = "yes"),
    "filter must be a single logical value",
    class = "tima_validation_error"
  )
})

test_that("validate_sop_merged_inputs rejects invalid level", {
  expect_error(
    call_validate_sop_merged(filter = TRUE, level = "invalid_level"),
    "supported taxonomic ranks",
    class = "tima_validation_error"
  )
})

## validate_sop_merged_inputs - Additional edge cases ----

test_that("test-validate_sop_merged_inputs accepts all valid taxonomic levels", {
  valid_levels <- c(
    "domain",
    "kingdom",
    "phylum",
    "class",
    "order",
    "family",
    "tribe",
    "genus",
    "species",
    "varietas"
  )

  invisible(vapply(
    X = valid_levels,
    FUN = function(lvl) {
      expect_silent(
        call_validate_sop_merged(
          filter = TRUE,
          level = lvl,
          value = "TestValue"
        )
      )
      TRUE
    },
    FUN.VALUE = logical(1L)
  ))
})

test_that("test-validate_sop_merged_inputs rejects non-character output paths", {
  expect_error(
    call_validate_sop_merged(output_key = 123),
    "Output parameter\\(s\\) must be single character strings.*output_key",
    class = "tima_validation_error"
  )
})

test_that("test-validate_sop_merged_inputs rejects vector output paths", {
  expect_error(
    call_validate_sop_merged(output_org_tax_ott = c("org1.tsv", "org2.tsv")),
    "Output parameter\\(s\\) must be single character strings.*output_org_tax_ott",
    class = "tima_validation_error"
  )
})

test_that("test-validate_sop_merged_inputs requires value when filtering", {
  expect_error(
    call_validate_sop_merged(filter = TRUE, value = 123),
    "value must be a single character string",
    class = "tima_validation_error"
  )
})

test_that("test-validate_sop_merged_inputs accepts filter=FALSE without checking level/value", {
  # When filter=FALSE, level and value are not validated
  expect_silent(call_validate_sop_merged(level = "invalid_level"))
})

test_that("test-validate_sop_merged_inputs rejects NULL filter", {
  expect_error(
    call_validate_sop_merged(filter = NULL),
    "filter must be a single logical value",
    class = "tima_validation_error"
  )
})

test_that("test-validate_sop_merged_inputs validates all output parameters", {
  # Test each output parameter individually
  output_params <- c(
    "output_key",
    "output_org_tax_ott",
    "output_str_can",
    "output_str_stereo",
    "output_str_met",
    "output_str_tax_cla",
    "output_str_tax_npc"
  )

  invisible(vapply(
    X = output_params,
    FUN = function(param) {
      args <- c(
        list(
          files = c("file1.tsv"),
          filter = FALSE,
          level = "family",
          value = "Test"
        ),
        sop_merged_outputs()
      )
      args[[param]] <- c("path1.tsv", "path2.tsv")
      expect_error(
        do.call(validate_sop_merged_inputs, args),
        paste0(
          "Output parameter\\(s\\) must be single character strings.*",
          param
        ),
        class = "tima_validation_error"
      )
      TRUE
    },
    FUN.VALUE = logical(1L)
  ))
})

## Integration ----

test_that("test-prepare_libraries_sop_merged validates inputs before processing", {
  # Test that validation happens first
  expect_error(
    call_prepare_libraries_sop_merged(
      files = c("file.tsv"),
      filter = "invalid",
      level = "family",
      value = "Test",
      output_key = "key.tsv",
      output_org_tax_ott = "org.tsv"
    ),
    "filter must be a single logical value",
    class = "tima_validation_error"
  )
})

## Edge cases and boundary conditions ----

test_that("test-validate_sop_merged_inputs accepts empty value when filter=FALSE", {
  expect_silent(call_validate_sop_merged(value = ""))
})

test_that("test-apply_taxonomic_filter preserves core columns", {
  table_keys <- tidytable::tidytable(
    structure_inchikey = c("A", "B"),
    structure_smiles_no_stereo = c("S1", "S2"),
    organism_name = c("Org1", "Org2"),
    reference_doi = c("doi1", "doi2")
  )

  table_org_tax_ott <- tidytable::tidytable(
    organism_name = c("Org1", "Org2"),
    organism_taxonomy_ottol_domain = c("Eukaryota", "Eukaryota")
  )

  result <- apply_taxonomic_filter(
    table_keys,
    table_org_tax_ott,
    level = "domain",
    value = "Eukaryota"
  )

  # Should preserve core columns
  expect_true("structure_inchikey" %in% names(result))
  expect_true("organism_name" %in% names(result))
  expect_true("structure_smiles_no_stereo" %in% names(result))
})

# ==== SUCCESS PATH TESTS FOR EXPORTED FUNCTION ====

test_that("prepare_libraries_sop_merged() runs without filtering", {
  # Create minimal library data
  tmpdir <- withr::local_tempdir()

  # Minimal structure-organism-pair data
  sop_data <- tidytable::tidytable(
    structure_inchikey = c("AAAAA", "BBBBB", "CCCCC"),
    structure_smiles = c("CCC", "CCCC", "CCCCC"),
    structure_smiles_no_stereo = c("CCC", "CCCC", "CCCCC"),
    structure_molecular_formula = c("C3H8", "C4H10", "C5H12"),
    structure_name = c("nameA", "nameB", "nameC"),
    structure_exact_mass = c(44.06, 58.08, 72.09),
    structure_xlogp = c(1.5, 2.0, 2.5),
    structure_tag = c("foo", "bar", "bim"),
    structure_tax_npc_01pat = c("A", "A", "A"),
    structure_tax_npc_02sup = c(NA, NA, NA),
    structure_tax_npc_03cla = c(NA, NA, NA),
    structure_tax_cla_chemontid = c(NA, NA, NA),
    structure_tax_cla_01kin = c("O", "O", "O"),
    structure_tax_cla_02sup = c(NA, NA, NA),
    structure_tax_cla_03cla = c(NA, NA, NA),
    structure_tax_cla_04dirpar = c(NA, NA, NA),
    organism_name = c("Plant1", "Plant2", "Plant3"),
    organism_taxonomy_ottid = c("123", "456", "789"),
    organism_taxonomy_01domain = c("Eukaryota", "Eukaryota", "Eukaryota"),
    organism_taxonomy_02kingdom = c("Plantae", "Plantae", "Plantae"),
    organism_taxonomy_03phylum = c(
      "Tracheophyta",
      "Tracheophyta",
      "Tracheophyta"
    ),
    reference_doi = c("10.1234/test1", "10.1234/test2", "10.1234/test3")
  )

  input_file <- file.path(tmpdir, "library.tsv")
  tidytable::fwrite(x = sop_data, file = input_file, sep = "\t")

  # Mock get_params and export_params
  local_mocked_bindings(
    get_params = function(step) list(step = "prepare_libraries_sop_merged"),
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )

  # Run function
  outputs <- sop_merged_outputs(tmpdir)
  result <- call_prepare_libraries_sop_merged(
    files = input_file,
    outputs = outputs
  )

  # Verify outputs created
  expect_true(file.exists(outputs$output_key))
  expect_true(file.exists(outputs$output_org_tax_ott))

  # Verify data
  keys <- tidytable::fread(outputs$output_key)
  expect_equal(nrow(keys), 3)
  expect_true(all(c("structure_inchikey", "organism_name") %in% names(keys)))
})

test_that("prepare_libraries_sop_merged() filters by taxonomy", {
  tmpdir <- withr::local_tempdir()

  # Data with different families
  sop_data <- tidytable::tidytable(
    structure_inchikey = c("AAAAA", "BBBBB", "CCCCC", "DDDDD"),
    structure_smiles = c("C", "CC", "CCC", "CCCC"),
    structure_smiles_no_stereo = c("C", "CC", "CCC", "CCCC"),
    structure_molecular_formula = c("CH4", "C2H6", "C3H8", "C4H10"),
    structure_name = c("nameA", "nameB", "nameC", "nameD"),
    structure_exact_mass = c(16, 30, 44, 58),
    structure_xlogp = c(1, 1.5, 2, 2.5),
    structure_tag = c("foo", "bar", "bim", "boum"),
    structure_tax_npc_01pat = c("A", "A", "A", "A"),
    structure_tax_npc_02sup = c(NA, NA, NA, NA),
    structure_tax_npc_03cla = c(NA, NA, NA, NA),
    structure_tax_cla_chemontid = c(NA, NA, NA, NA),
    structure_tax_cla_01kin = c("O", "O", "O", "O"),
    structure_tax_cla_02sup = c(NA, NA, NA, NA),
    structure_tax_cla_03cla = c(NA, NA, NA, NA),
    structure_tax_cla_04dirpar = c(NA, NA, NA, NA),
    organism_name = c("Plant1", "Plant2", "Plant3", "Plant4"),
    organism_taxonomy_ottid = c("1", "2", "3", "4"),
    organism_taxonomy_01domain = c("E", "E", "E", "E"),
    organism_taxonomy_02kingdom = c("P", "P", "P", "P"),
    organism_taxonomy_03phylum = c("T", "T", "T", "T"),
    organism_taxonomy_06family = c("Fam1", "Fam1", "Fam2", "Fam2"),
    reference_doi = c("d1", "d2", "d3", "d4")
  )

  input_file <- file.path(tmpdir, "library.tsv")
  tidytable::fwrite(x = sop_data, file = input_file, sep = "\t")

  local_mocked_bindings(
    get_params = function(step) list(step = "prepare_libraries_sop_merged"),
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )

  # Filter by family
  outputs <- sop_merged_outputs(tmpdir)
  result <- call_prepare_libraries_sop_merged(
    files = input_file,
    filter = TRUE,
    level = "family",
    value = "Fam1",
    outputs = outputs
  )

  # Verify filtered output
  keys <- tidytable::fread(outputs$output_key)
  expect_equal(nrow(keys), 2) # Only Fam1 entries
  expect_true(all(c("Plant1", "Plant2") %in% keys$organism_name))
  expect_false("Plant3" %in% keys$organism_name)
})

test_that("prepare_libraries_sop_merged() merges multiple input files", {
  tmpdir <- withr::local_tempdir()

  # Create two separate library files
  minimal_cols <- c(
    "structure_inchikey",
    "structure_smiles_no_stereo",
    "structure_molecular_formula",
    "structure_exact_mass",
    "structure_xlogp",
    "structure_tag",
    "structure_taxonomy_npclassifier_01pathway",
    "structure_taxonomy_npclassifier_02superclass",
    "structure_taxonomy_npclassifier_03class",
    "structure_taxonomy_classyfire_chemontid",
    "structure_taxonomy_classyfire_01kingdom",
    "structure_taxonomy_classyfire_02superclass",
    "structure_taxonomy_classyfire_03class",
    "structure_taxonomy_classyfire_04directparent",
    "organism_name",
    "organism_taxonomy_ottid",
    "organism_taxonomy_01domain",
    "organism_taxonomy_02kingdom",
    "organism_taxonomy_03phylum",
    "reference_doi"
  )

  sop_data1 <- tidytable::tidytable(
    structure_inchikey = "AAAAA",
    structure_smiles = "C",
    structure_smiles_no_stereo = "C",
    structure_molecular_formula = "CH4",
    structure_exact_mass = 16,
    structure_xlogp = 1,
    structure_tag = "foo",
    structure_tax_npc_01pat = "A",
    structure_tax_npc_02sup = NA,
    structure_tax_npc_03cla = NA,
    structure_tax_cla_chemontid = NA,
    structure_tax_cla_01kin = "O",
    structure_tax_cla_02sup = NA,
    structure_tax_cla_03cla = NA,
    structure_tax_cla_04dirpar = NA,
    organism_name = "Plant1",
    organism_taxonomy_ottid = "1",
    organism_taxonomy_01domain = "E",
    organism_taxonomy_02kingdom = "P",
    organism_taxonomy_03phylum = "T",
    reference_doi = "d1"
  )

  sop_data2 <- tidytable::tidytable(
    structure_inchikey = "BBBBB",
    structure_smiles_no_stereo = "CC",
    structure_molecular_formula = "C2H6",
    structure_name = "nameA",
    structure_exact_mass = 30,
    structure_xlogp = 1.5,
    structure_tag = "A",
    structure_tax_npc_01pat = "A",
    structure_tax_npc_02sup = NA,
    structure_tax_npc_03cla = NA,
    structure_tax_cla_chemontid = NA,
    structure_tax_cla_01kin = "O",
    structure_tax_cla_02sup = NA,
    structure_tax_cla_03cla = NA,
    structure_tax_cla_04dirpar = NA,
    organism_name = "Plant2",
    organism_taxonomy_ottid = "2",
    organism_taxonomy_01domain = "E",
    organism_taxonomy_02kingdom = "P",
    organism_taxonomy_03phylum = "T",
    reference_doi = "d2"
  )

  file1 <- file.path(tmpdir, "lib1.tsv")
  file2 <- file.path(tmpdir, "lib2.tsv")
  tidytable::fwrite(x = sop_data1, file = file1, sep = "\t")
  tidytable::fwrite(x = sop_data2, file = file2, sep = "\t")

  local_mocked_bindings(
    get_params = function(step) list(step = "prepare_libraries_sop_merged"),
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )

  # Merge both files
  outputs <- sop_merged_outputs(tmpdir)
  result <- call_prepare_libraries_sop_merged(
    files = c(file1, file2),
    outputs = outputs
  )

  # Verify merged output
  keys <- tidytable::fread(outputs$output_key)
  expect_equal(nrow(keys), 2)
})

test_that("prepare_libraries_sop_merged() enriches taxonomy from additional caches", {
  tmpdir <- withr::local_tempdir()

  # Library data with some structures missing taxonomy
  sop_data <- tidytable::tidytable(
    structure_inchikey = c("AAAAA", "BBBBB"),
    structure_smiles = c("C", "CC"),
    structure_smiles_no_stereo = c("C", "CC"),
    structure_molecular_formula = c("CH4", "C2H6"),
    structure_name = c("nameA", "nameB"),
    structure_exact_mass = c(16, 30),
    structure_xlogp = c(1, 1.5),
    structure_tag = c("foo", "bar"),
    # Only first structure has NPC taxonomy
    structure_tax_npc_01pat = c("PathA", NA),
    structure_tax_npc_02sup = c(NA, NA),
    structure_tax_npc_03cla = c(NA, NA),
    structure_tax_cla_chemontid = c(NA, NA),
    # Only first structure has CLA taxonomy
    structure_tax_cla_01kin = c("Organic", NA),
    structure_tax_cla_02sup = c(NA, NA),
    structure_tax_cla_03cla = c(NA, NA),
    structure_tax_cla_04dirpar = c(NA, NA),
    organism_name = c("Plant1", "Plant2"),
    organism_taxonomy_ottid = c("1", "2"),
    organism_taxonomy_01domain = c("E", "E"),
    organism_taxonomy_02kingdom = c("P", "P"),
    organism_taxonomy_03phylum = c("T", "T"),
    reference_doi = c("d1", "d2")
  )

  input_file <- file.path(tmpdir, "library.tsv")
  tidytable::fwrite(x = sop_data, file = input_file, sep = "\t")

  # Create additional NPC cache that has taxonomy for "CC"
  npc_cache <- tidytable::tidytable(
    structure_smiles = c("CC"),
    structure_tax_npc_01pat = c("PathB"),
    structure_tax_npc_02sup = c("SuperB"),
    structure_tax_npc_03cla = c("ClassB")
  )
  npc_cache_path <- file.path(tmpdir, "n.tsv")
  tidytable::fwrite(npc_cache, npc_cache_path, sep = "\t")

  # Create additional CLA cache that has taxonomy for "CC"'s real InChIKey
  # process_smiles computes OTMSDBZUPAUEDD-UHFFFAOYSA-N for SMILES "CC"
  cla_cache <- tidytable::tidytable(
    structure_inchikey = c("OTMSDBZUPAUEDD-UHFFFAOYSA-N"),
    structure_tax_cla_chemontid = c("0002"),
    structure_tax_cla_01kin = c("Organic"),
    structure_tax_cla_02sup = c("Alkaloids"),
    structure_tax_cla_03cla = c("Amines"),
    structure_tax_cla_04dirpar = c("Primary amines")
  )
  cla_cache_path <- file.path(tmpdir, "c.tsv")
  tidytable::fwrite(cla_cache, cla_cache_path, sep = "\t")

  local_mocked_bindings(
    get_params = function(step) list(step = "prepare_libraries_sop_merged"),
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )

  outputs <- sop_merged_outputs(tmpdir)
  result <- call_prepare_libraries_sop_merged(
    files = input_file,
    npc_cache = npc_cache_path,
    cla_cache = cla_cache_path,
    outputs = outputs
  )

  # Check that NPC taxonomy was enriched
  npc_result <- tidytable::fread(outputs$output_str_tax_npc)
  expect_true("CC" %in% npc_result$structure_smiles)

  # Check that CLA taxonomy was enriched
  cla_result <- tidytable::fread(outputs$output_str_tax_cla)
  expect_true("OTMSDBZUPAUEDD-UHFFFAOYSA-N" %in% cla_result$structure_inchikey)
})

test_that("11_targets_libraries seed cache targets do not track mutable files with format = 'file'", {
  lib_src <- readLines(
    system.file("targets/11_targets_libraries.R", package = "tima"),
    warn = FALSE
  )
  helpers_src <- readLines(
    system.file("targets/11_targets_libraries_helpers.R", package = "tima"),
    warn = FALSE
  )
  expect_true(any(grepl("\\.lib_sop_cache_targets\\(\\)", lib_src)))
  helpers_txt <- paste(helpers_src, collapse = "\n")
  pat <- "\\.lib_sop_cache_targets\\s*<-\\s*function\\(\\)[\\s\\S]*?\\n\\}"
  m <- regmatches(helpers_txt, regexpr(pat, helpers_txt, perl = TRUE))
  expect_length(m, 1L)
  for (tname in c(
    "lib_sop_mer_str_pro",
    "lib_sop_mer_npc_cache",
    "lib_sop_mer_cla_cache"
  )) {
    expect_true(grepl(tname, m, fixed = TRUE))
  }
  expect_false(grepl('format\\s*=\\s*"file"', m))
})

test_that("load_and_merge_libraries, export_library_tables, and apply_taxonomic_filter edge branches work", {
  tmp_dir <- withr::local_tempdir()

  # 1. load_and_merge_libraries reads and binds multiple library files then splits
  f1 <- file.path(tmp_dir, "l1.tsv")
  f2 <- file.path(tmp_dir, "l2.tsv")
  lib_row <- tidytable::tidytable(
    structure_inchikey = "VNWKTOKETHGBQD-UHFFFAOYSA-N",
    structure_smiles = "C",
    structure_smiles_no_stereo = "C",
    structure_molecular_formula = "CH4",
    structure_name = "methane",
    structure_exact_mass = "16.0313",
    structure_xlogp = "0.6",
    structure_tag = "alkane",
    structure_tax_npc_01pat = "PathA",
    structure_tax_npc_02sup = "SupA",
    structure_tax_npc_03cla = "ClaA",
    structure_tax_cla_chemontid = "0000001",
    structure_tax_cla_01kin = "Organic",
    structure_tax_cla_02sup = "Hydrocarbons",
    structure_tax_cla_03cla = "Alkanes",
    structure_tax_cla_04dirpar = "Methane",
    organism_name = "Gentiana lutea",
    organism_taxonomy_ottid = "100",
    organism_taxonomy_01domain = "Eukaryota",
    organism_taxonomy_02kingdom = "Plantae",
    organism_taxonomy_03phylum = "Tracheophyta",
    reference_doi = "10.1000/1"
  )
  tidytable::fwrite(lib_row, f1, sep = "\t")
  tidytable::fwrite(lib_row, f2, sep = "\t")
  cache_smi <- file.path(tmp_dir, "smi_cache.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles_initial = "C",
      structure_smiles = "C",
      structure_inchikey = "VNWKTOKETHGBQD-UHFFFAOYSA-N",
      structure_molecular_formula = "CH4",
      structure_exact_mass = 16.0313,
      structure_smiles_no_stereo = "C",
      structure_xlogp = 0.6
    ),
    cache_smi,
    sep = "\t"
  )

  merged_split <- load_and_merge_libraries(c(f1, f2), cache = cache_smi)
  expect_type(merged_split, "list")
  expect_true("key" %in% names(merged_split))
  expect_identical(nrow(merged_split$key), 1L)

  # 2. export_library_tables writes all 7 tables and returns named path vector
  paths <- file.path(
    tmp_dir,
    c("k.tsv", "o.tsv", "c.tsv", "s.tsv", "m.tsv", "cla.tsv", "npc.tsv")
  )
  dummy_tbl <- tidytable::tidytable(col = "val")
  ret_paths <- export_library_tables(
    table_keys = dummy_tbl,
    table_org_tax_ott = dummy_tbl,
    table_structures_canonical = dummy_tbl,
    table_structures_stereo = dummy_tbl,
    table_structures_metadata = dummy_tbl,
    table_structures_taxonomy_cla = dummy_tbl,
    table_structures_taxonomy_npc = dummy_tbl,
    output_key = paths[[1]],
    output_org_tax_ott = paths[[2]],
    output_str_can = paths[[3]],
    output_str_stereo = paths[[4]],
    output_str_met = paths[[5]],
    output_str_tax_cla = paths[[6]],
    output_str_tax_npc = paths[[7]]
  )
  expect_identical(
    names(ret_paths),
    c(
      "key",
      "org_tax_ott",
      "str_can",
      "str_stereo",
      "str_met",
      "str_tax_cla",
      "str_tax_npc"
    )
  )
  expect_true(all(file.exists(ret_paths)))

  # 3. apply_taxonomic_filter aborts when matching_orgs is non-empty in taxonomy table but absent from table_keys
  expect_error(
    call_validate_sop_merged(
      files = character(0),
      output_key = "k.tsv",
      output_org_tax_ott = "o.tsv",
      output_str_can = "c.tsv",
      output_str_stereo = "s.tsv",
      output_str_met = "m.tsv",
      output_str_tax_cla = "cla.tsv",
      output_str_tax_npc = "npc.tsv"
    ),
    "files must be a non-empty character vector",
    class = "tima_validation_error"
  )

  keys_unmatched <- tidytable::tidytable(
    structure_inchikey = "IK1",
    structure_smiles_no_stereo = "C",
    organism_name = "Unrelated_Org",
    reference_doi = "10.1/x"
  )
  tax_matched <- tidytable::tidytable(
    organism_name = "Matched_Org",
    organism_taxonomy_06family = "Gentianaceae"
  )
  expect_error(
    apply_taxonomic_filter(
      table_keys = keys_unmatched,
      table_org_tax_ott = tax_matched,
      level = "family",
      value = "Gentianaceae"
    ),
    "filter led to no entries",
    class = "tima_validation_error"
  )
})

test_that("a configured raw library is used in place of the default one", {
  env <- new.env()
  sys.source(
    system.file("targets/11_targets_libraries_helpers.R", package = "tima"),
    envir = env
  )
  own <- withr::local_tempfile(lines = "own")
  expect_identical(
    env$.lib_sop_raw(own, "default.csv", stop("downloaded")),
    own
  )
  expect_error(
    env$.lib_sop_raw("missing.csv", "default.csv", NULL),
    "missing.csv"
  )
  downloaded <- withr::local_tempfile()
  expect_identical(
    env$.lib_sop_raw("default.csv", "default.csv", file.create(downloaded)),
    "default.csv"
  )
  expect_true(file.exists(downloaded))

  # Every configurable raw path reaches the pipeline
  configured <- yaml::read_yaml(
    system.file("params/prepare_params_advanced.yaml", package = "tima")
  )$files$libraries$sop$raw
  defaults <- get_default_paths()
  expect_identical(
    configured[names(configured) != "closed"],
    defaults$data$source$libraries$sop[setdiff(names(configured), "closed")]
  )
})
