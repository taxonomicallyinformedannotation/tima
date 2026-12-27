# Test Suite: prepare_taxa ----

library(testthat)

write_arabidopsis_ott <- function(ott) {
  write_test_ott_tsv(
    make_test_ott_taxonomy(
      organism_name = "Arabidopsis thaliana",
      ottid = "309275",
      kingdom = "Plantae",
      phylum = "Streptophyta",
      class = "Magnoliopsida",
      order = "Brassicales",
      family = "Brassicaceae",
      genus = "Arabidopsis"
    ),
    path = ott
  )
}

write_arabidopsis_oryza_ott <- function(ott) {
  write_test_ott_tsv(
    make_test_ott_taxonomy(
      organism_name = c("Arabidopsis thaliana", "Oryza sativa"),
      ottid = c("309275", "4530"),
      kingdom = c("Plantae", "Plantae"),
      phylum = c("Streptophyta", "Streptophyta"),
      class = c("Magnoliopsida", "Magnoliopsida"),
      order = c("Brassicales", "Poales"),
      family = c("Brassicaceae", "Poaceae"),
      genus = c("Arabidopsis", "Oryza")
    ),
    path = ott
  )
}

write_two_org_ott <- function(ott) {
  write_test_ott_tsv(
    make_test_ott_taxonomy(
      organism_name = c("Org1", "Org2"),
      ottid = c("1001", "1002"),
      kingdom = c("Plantae", "Plantae"),
      phylum = NA_character_,
      class = NA_character_,
      order = NA_character_,
      family = NA_character_,
      genus = c("Genus1", "Genus2")
    ),
    path = ott
  )
}

test_that("prepare_taxa validates input parameter", {
  # Test non-character input
  expect_error(
    prepare_taxa(
      input = 123,
      output = "output.tsv"
    ),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )

  # Test vector input
  expect_error(
    prepare_taxa(
      input = c("file1.tsv", "file2.tsv"),
      output = "output.tsv"
    ),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )
})

test_that("prepare_taxa validates output parameter", {
  temp_input <- tempfile(fileext = ".tsv")
  temp_ott <- tempfile(fileext = ".tsv")

  writeLines("feature_id\tintensity\nFT001\t1000", temp_input)
  writeLines(
    "organism\torganism_taxonomy_ottid\nHomo sapiens\t770309",
    temp_ott
  )

  # Test non-character output
  expect_error(
    prepare_taxa(
      input = temp_input,
      org_tax_ott = temp_ott,
      taxon = "Homo sapiens",
      output = 123
    ),
    "must be a single character string",
    class = "tima_validation_error"
  )

  # Test vector output
  expect_error(
    prepare_taxa(
      input = temp_input,
      org_tax_ott = temp_ott,
      taxon = "Homo sapiens",
      output = c("out1.tsv", "out2.tsv")
    ),
    "must be a single character string",
    class = "tima_validation_error"
  )

  unlink(temp_input)
  unlink(temp_ott)
})

test_that("prepare_taxa validates org_tax_ott parameter", {
  temp_input <- tempfile(fileext = ".tsv")
  writeLines("feature_id\tintensity\nFT001\t1000", temp_input)

  # Test non-character org_tax_ott
  expect_error(
    prepare_taxa(
      input = temp_input,
      org_tax_ott = 123,
      output = "output.tsv"
    ),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )

  # Test vector org_tax_ott
  expect_error(
    prepare_taxa(
      input = temp_input,
      org_tax_ott = c("ott1.tsv", "ott2.tsv"),
      output = "output.tsv"
    ),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )

  unlink(temp_input)
})

test_that("prepare_taxa validates extension parameter", {
  temp_input <- tempfile(fileext = ".tsv")
  temp_ott <- tempfile(fileext = ".tsv")

  writeLines("feature_id\tintensity\nFT001\t1000", temp_input)
  writeLines("organism\tottid\nHomo sapiens\t770309", temp_ott)

  # Test non-logical extension
  expect_error(
    prepare_taxa(
      input = temp_input,
      org_tax_ott = temp_ott,
      extension = "yes",
      output = "output.tsv"
    ),
    "must be a single logical value",
    class = "tima_validation_error"
  )

  # Test vector extension
  expect_error(
    prepare_taxa(
      input = temp_input,
      org_tax_ott = temp_ott,
      extension = c(TRUE, FALSE),
      output = "output.tsv"
    ),
    "must be a single logical value",
    class = "tima_validation_error"
  )

  unlink(temp_input)
  unlink(temp_ott)
})

test_that("prepare_taxa checks input file existence", {
  # Test non-existent input file
  expect_error(
    prepare_taxa(
      input = "nonexistent_features.tsv",
      org_tax_ott = "ott.tsv",
      output = "output.tsv"
    ),
    "not found"
  )
})

test_that("prepare_taxa checks OTT file existence", {
  temp_input <- tempfile(fileext = ".tsv")
  writeLines("feature_id\tintensity\nFT001\t1000", temp_input)

  # Test non-existent OTT file
  expect_error(
    prepare_taxa(
      input = temp_input,
      org_tax_ott = "nonexistent_ott.tsv",
      output = "output.tsv"
    ),
    "not found"
  )

  unlink(temp_input)
})

test_that("prepare_taxa works with single taxon assignment", {
  input <- temp_test_path("features.tsv")
  ott <- temp_test_path("ott.tsv")
  output <- temp_test_path("output.tsv")

  # Create minimal valid files
  writeLines("feature_id\trt\tmz\nFT001\t1.5\t200\nFT002\t2.0\t300", input)
  write_test_ott_tsv(
    make_test_ott_taxonomy(kingdom = "Animalia"),
    path = ott
  )

  result <- prepare_taxa(
    input = input,
    org_tax_ott = ott,
    taxon = "Homo sapiens",
    output = output,
    extension = FALSE,
    metadata = NULL
  )

  expect_equal(result, output)
  expect_true(file.exists(output))

  # Check output content
  df <- tidytable::fread(output)
  expect_true(all(df$sample_organism_name == "Homo sapiens"))
  expect_true(all(
    c(
      "sample_organism_01_domain",
      "sample_organism_02_kingdom",
      "sample_organism_03_phylum",
      "sample_organism_04_class",
      "sample_organism_05_order",
      "sample_organism_05_1_infraorder",
      "sample_organism_06_family",
      "sample_organism_06_1_subfamily",
      "sample_organism_07_tribe",
      "sample_organism_07_1_subtribe",
      "sample_organism_08_genus",
      "sample_organism_08_1_subgenus",
      "sample_organism_09_species",
      "sample_organism_09_1_subspecies",
      "sample_organism_10_varietas"
    ) %in%
      names(df)
  ))
  expect_identical(unique(df$sample_organism_05_1_infraorder), "ND")
  expect_identical(unique(df$sample_organism_06_family), "Hominidae")
  expect_equal(nrow(df), 2) # Both features assigned to same organism
})

test_that("prepare_taxa preserves all 5 sub-ranks and weights cleanly in weight_bio", {
  input <- temp_test_path("features.tsv")
  ott <- temp_test_path("ott_subranks.tsv")
  output <- temp_test_path("output_subranks.tsv")

  writeLines("feature_id\trt\tmz\nFT001\t1.5\t200", input)
  write_test_ott_tsv(
    make_test_ott_taxonomy(
      organism_name = "Homo sapiens neanderthalensis",
      ottid = "990001",
      species = "Homo sapiens",
      include_subranks = TRUE,
      infraorder = "Simiiformes",
      subfamily = "Homininae",
      tribe = "Hominini",
      subtribe = "Hominina",
      subgenus = "Homo (subgenus)",
      subspecies = "Homo sapiens neanderthalensis"
    ),
    path = ott
  )

  prepare_taxa(
    input = input,
    org_tax_ott = ott,
    taxon = "Homo sapiens neanderthalensis",
    output = output,
    extension = FALSE,
    metadata = NULL
  )
  taxa_tbl <- tidytable::fread(output)
  expect_identical(taxa_tbl$sample_organism_05_1_infraorder, "Simiiformes")
  expect_identical(taxa_tbl$sample_organism_06_1_subfamily, "Homininae")
  expect_identical(taxa_tbl$sample_organism_07_1_subtribe, "Hominina")
  expect_identical(taxa_tbl$sample_organism_08_1_subgenus, "Homo (subgenus)")
  expect_identical(
    taxa_tbl$sample_organism_09_1_subspecies,
    "Homo sapiens neanderthalensis"
  )

  annot_tbl <- tidytable::tidytable(
    feature_id = "FT001",
    candidate_structure_inchikey_connectivity_layer = "IK1",
    candidate_score_similarity = 0.8,
    candidate_score_sirius_csi = NA_real_
  ) |>
    tidytable::left_join(taxa_tbl, by = "feature_id")

  sop_tbl <- tidytable::tidytable(
    structure_inchikey_connectivity_layer = "IK1",
    organism_name = "Other primate",
    organism_taxonomy_ottid = "990099",
    organism_taxonomy_01domain = "Eukaryota",
    organism_taxonomy_02kingdom = "Metazoa",
    organism_taxonomy_03phylum = "Chordata",
    organism_taxonomy_04class = "Mammalia",
    organism_taxonomy_05order = "Primates",
    organism_taxonomy_05_1infraorder = "Simiiformes",
    organism_taxonomy_06family = "OtherFamily",
    organism_taxonomy_06_1subfamily = "OtherSubfamily",
    organism_taxonomy_07tribe = "OtherTribe",
    organism_taxonomy_07_1subtribe = "OtherSubtribe",
    organism_taxonomy_08genus = "OtherGenus",
    organism_taxonomy_08_1subgenus = "OtherSubgenus",
    organism_taxonomy_09species = "OtherSpecies",
    organism_taxonomy_09_1subspecies = "OtherSubspecies",
    organism_taxonomy_10varietas = "OtherVariety"
  )

  weighted <- do.call(
    weight_bio,
    c(
      list(
        annotation_table_taxed = annot_tbl,
        structure_organism_pairs_table = sop_tbl,
        weight_spectral = 0.5,
        weight_biological = 0.5
      ),
      default_bio_scores(score_biological_biota = 1.0)
    )
  )
  expect_equal(weighted$score_biological, 0.55)
})

test_that("prepare_taxa works with multiple taxon assignment", {
  skip_if_no_network("https://api.opentreeoflife.org")
  input <- temp_test_path("features.tsv")
  ott <- temp_test_path("ott.tsv")
  output <- temp_test_path("output.tsv")

  # Create minimal valid files
  writeLines("feature_id\trt\tmz\nFT001\t1.5\t200\nFT002\t2.0\t300", input)
  write_test_ott_tsv(
    make_test_ott_taxonomy(
      organism_name = "Homo sapiens $ Arabidopsis thaliana",
      ottid = "770309 $ 309275",
      kingdom = "Animalia $ Plantae",
      phylum = "Chordata $ Streptophyta",
      class = "Mammalia $ Magnoliopsida",
      order = "Primates $ Brassicales",
      family = "Hominidae $ Brassicaceae",
      genus = "Homo $Arabidopsis"
    ),
    path = ott
  )

  result <- prepare_taxa(
    input = input,
    org_tax_ott = ott,
    taxon = "Homo sapiens|Arabidopsis thaliana",
    output = output,
    extension = FALSE,
    metadata = NULL
  )

  expect_equal(result, output)
  expect_true(file.exists(output))

  # Check output content
  df <- tidytable::fread(output)
  expect_true(all(
    df$sample_organism_name == "Arabidopsis thaliana $ Homo sapiens"
  ))
  expect_equal(nrow(df), 2) # Both features assigned to same organism
})

test_that("prepare_taxa labels several taxa in the order OTT returns them", {
  input <- temp_test_path("features.tsv")
  ott <- temp_test_path("ott.tsv")
  writeLines("feature_id\trt\tmz\nFT001\t1.5\t200", input)
  write_test_ott_tsv(make_test_ott_taxonomy(kingdom = "Animalia"), path = ott)
  local_mocked_bindings(
    get_organism_taxonomy_ott = function(df, ...) {
      make_test_ott_taxonomy(
        organism_name = c("Arabidopsis thaliana", "Oryza sativa"),
        ottid = c("309275", "709898"),
        kingdom = "Plantae"
      )
    }
  )
  output <- prepare_taxa(
    input = input,
    org_tax_ott = ott,
    taxon = "Oryza sativa|Arabidopsis thaliana",
    output = temp_test_path("output.tsv"),
    extension = FALSE,
    metadata = NULL
  )
  expect_identical(
    tidytable::fread(output)$sample_organism_name,
    "Arabidopsis thaliana $ Oryza sativa"
  )
})

test_that("prepare_taxa works with metadata-based assignment", {
  input <- temp_test_path("features.tsv")
  ott <- temp_test_path("ott.tsv")
  metadata <- temp_test_path("metadata.tsv")
  output <- temp_test_path("output.tsv")

  # Create features with sample column
  writeLines(
    "feature_id\trt\tmz\tsample\nFT001\t1.5\t200\tfile1\nFT002\t2.0\t300\tfile2",
    input
  )

  # Create OTT taxonomy for two organisms
  write_arabidopsis_oryza_ott(ott)

  # Create metadata mapping files to organisms
  writeLines(
    "filename\torganism\nfile1\tArabidopsis thaliana\nfile2\tOryza sativa",
    metadata
  )

  result <- prepare_taxa(
    input = input,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = metadata,
    name_filename = "filename",
    colname = "organism",
    output = output,
    extension = FALSE
  )

  expect_equal(result, output)
  expect_true(file.exists(output))

  # Check output content
  df <- tidytable::fread(output)
  expect_equal(nrow(df), 2)
  expect_true("Arabidopsis thaliana" %in% df$sample_organism_name)
  expect_true("Oryza sativa" %in% df$sample_organism_name)
})

test_that("prepare_taxa handles pipe-separated organisms", {
  input <- temp_test_path("features.tsv")
  ott <- temp_test_path("ott.tsv")
  metadata <- temp_test_path("metadata.tsv")
  output <- temp_test_path("output.tsv")

  writeLines("feature_id\trt\tmz\tsample\nFT001\t1.5\t200\tfile1", input)

  write_two_org_ott(ott)

  # Metadata with pipe-separated organisms
  writeLines("filename\torganism\nfile1\tOrg1|Org2", metadata)

  result <- prepare_taxa(
    input = input,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = metadata,
    name_filename = "filename",
    colname = "organism",
    output = output,
    extension = FALSE
  )

  expect_true(file.exists(output))
  df <- tidytable::fread(output)

  # Should have collapsed multiple organisms
  expect_true(grepl("Org1|Org2", df$sample_organism_name[1]))
})

test_that("prepare_taxa falls back to ATTRIBUTE_species when requested taxon column is missing", {
  input <- temp_test_path("features.tsv")
  ott <- temp_test_path("ott.tsv")
  metadata <- temp_test_path("metadata.tsv")
  output <- temp_test_path("output.tsv")

  writeLines(
    "feature_id\trt\tmz\tsample\nFT001\t1.5\t200\tfile1\nFT002\t2.0\t300\tfile2",
    input
  )

  write_arabidopsis_oryza_ott(ott)

  # No 'organism' column on purpose, only ATTRIBUTE_species.
  writeLines(
    "filename\tATTRIBUTE_species\nfile1\tArabidopsis thaliana\nfile2\tOryza sativa",
    metadata
  )

  expect_no_error(
    prepare_taxa(
      input = input,
      org_tax_ott = ott,
      taxon = NULL,
      metadata = metadata,
      name_filename = "filename",
      colname = "organism",
      output = output,
      extension = FALSE
    )
  )

  df <- tidytable::fread(output)
  expect_equal(nrow(df), 2L)
  expect_true("Arabidopsis thaliana" %in% df$sample_organism_name)
  expect_true("Oryza sativa" %in% df$sample_organism_name)
})

test_that("prepare_taxa exports ND taxonomy when metadata lacks organism values", {
  input <- temp_test_path("features.tsv")
  ott <- temp_test_path("ott.tsv")
  metadata <- temp_test_path("metadata.tsv")
  output <- temp_test_path("output.tsv")

  writeLines(
    "feature_id\trt\tmz\tsample\nFT001\t1.5\t200\tfile1\nFT002\t2.0\t300\tfile2",
    input
  )

  # OTT file exists (validated early), but should not be required for ND fallback.
  write_test_ott_tsv(
    make_test_ott_taxonomy(
      organism_name = "dummy",
      ottid = "1",
      domain = NA_character_,
      kingdom = NA_character_,
      phylum = NA_character_,
      class = NA_character_,
      order = NA_character_,
      family = NA_character_,
      genus = NA_character_,
      species = NA_character_
    ),
    path = ott
  )

  # No organism-like columns at all.
  writeLines("filename\tbatch\nfile1\tA\nfile2\tB", metadata)

  expect_no_error(
    prepare_taxa(
      input = input,
      org_tax_ott = ott,
      taxon = NULL,
      metadata = metadata,
      name_filename = "filename",
      colname = "organism",
      output = output,
      extension = FALSE
    )
  )

  df <- tidytable::fread(output)
  expect_equal(nrow(df), 2L)
  expect_true(all(df$sample_organism_name == "ND"))
  expect_true(all(df$sample_organism_01_domain == "ND"))
})

test_that("prepare_taxa treats empty taxon string as metadata mode", {
  input <- temp_test_path("features-empty-taxon.tsv")
  ott <- temp_test_path("ott-empty-taxon.tsv")
  metadata <- temp_test_path("metadata-empty-taxon.tsv")
  output <- temp_test_path("output-empty-taxon.tsv")

  writeLines(
    "feature_id\trt\tmz\tsample\nFT001\t1.5\t200\tfile1",
    input
  )

  write_arabidopsis_ott(ott)

  writeLines("filename\torganism\nfile1\tArabidopsis thaliana", metadata)

  expect_no_error(
    prepare_taxa(
      input = input,
      org_tax_ott = ott,
      taxon = "",
      metadata = metadata,
      name_filename = "filename",
      colname = "organism",
      output = output,
      extension = FALSE
    )
  )

  df <- tidytable::fread(output)
  expect_equal(nrow(df), 1L)
  expect_identical(df$sample_organism_name[[1]], "Arabidopsis thaliana")
})

test_that("prepare_taxa errors when OTT table misses required schema", {
  input <- temp_test_path("features-bad-ott.tsv")
  ott <- temp_test_path("ott-bad-schema.tsv")

  writeLines("feature_id\trt\tmz\nFT001\t1.5\t200", input)
  writeLines(
    "organism_name\torganism_taxonomy_ottid\nHomo sapiens\t770309",
    ott
  )

  expect_error(
    prepare_taxa(
      input = input,
      org_tax_ott = ott,
      taxon = "Homo sapiens",
      output = temp_test_path("out-bad-ott.tsv")
    ),
    "missing required columns",
    class = "tima_validation_error"
  )
})

test_that("prepare_taxa errors when features sample column is missing", {
  input <- temp_test_path("features-no-sample.tsv")
  ott <- temp_test_path("ott-no-sample.tsv")
  metadata <- temp_test_path("metadata-no-sample.tsv")

  writeLines("feature_id\trt\tmz\nFT001\t1.5\t200", input)
  write_arabidopsis_ott(ott)
  writeLines("filename\torganism\nfile1\tArabidopsis thaliana", metadata)

  expect_error(
    prepare_taxa(
      input = input,
      org_tax_ott = ott,
      taxon = NULL,
      metadata = metadata,
      name_filename = "filename",
      colname = "organism",
      output = temp_test_path("out-no-sample.tsv"),
      extension = FALSE
    ),
    "does not contain the 'sample' column",
    class = "tima_validation_error"
  )
})

test_that("prepare_taxa errors when metadata filename key is missing", {
  input <- temp_test_path("features-no-filename-key.tsv")
  ott <- temp_test_path("ott-no-filename-key.tsv")
  metadata <- temp_test_path("metadata-no-filename-key.tsv")

  writeLines("feature_id\trt\tmz\tsample\nFT001\t1.5\t200\tfile1", input)
  write_arabidopsis_ott(ott)
  writeLines("wrong_key\torganism\nfile1\tArabidopsis thaliana", metadata)

  expect_error(
    prepare_taxa(
      input = input,
      org_tax_ott = ott,
      taxon = NULL,
      metadata = metadata,
      name_filename = "filename",
      colname = "organism",
      output = temp_test_path("out-no-filename-key.tsv"),
      extension = TRUE
    ),
    "does not contain the filename column",
    class = "tima_validation_error"
  )
})

test_that("prepare_taxa strips known MS file extensions when extension is FALSE", {
  input <- temp_test_path("features-extension-strip.tsv")
  ott <- temp_test_path("ott-extension-strip.tsv")
  metadata <- temp_test_path("metadata-extension-strip.tsv")
  output <- temp_test_path("output-extension-strip.tsv")

  writeLines(
    paste(
      "feature_id\trt\tmz\tsample",
      "FT001\t1.5\t200\tfileA",
      "FT002\t2.0\t300\tfileB",
      sep = "\n"
    ),
    input
  )

  write_two_org_ott(ott)

  writeLines(
    paste(
      "filename\torganism",
      "fileA.mzML\tOrg1",
      "fileB.mzXML\tOrg2",
      sep = "\n"
    ),
    metadata
  )

  expect_no_error(
    prepare_taxa(
      input = input,
      org_tax_ott = ott,
      taxon = NULL,
      metadata = metadata,
      name_filename = "filename",
      colname = "organism",
      output = output,
      extension = FALSE
    )
  )

  df <- tidytable::fread(output)
  expect_equal(nrow(df), 2L)
  expect_true("Org1" %in% df$sample_organism_name)
  expect_true("Org2" %in% df$sample_organism_name)
})

test_that("prepare_taxa strips extensions from a custom filename column", {
  input <- temp_test_path("features-extension-strip.tsv")
  ott <- temp_test_path("ott-extension-strip.tsv")
  metadata <- temp_test_path("metadata-extension-strip.tsv")
  output <- temp_test_path("output-extension-strip.tsv")

  writeLines(
    paste(
      "feature_id\trt\tmz\tsample",
      "FT001\t1.5\t200\tfileA",
      "FT002\t2.0\t300\tfileB",
      sep = "\n"
    ),
    input
  )

  write_two_org_ott(ott)

  writeLines(
    paste(
      "file\torganism",
      "fileA.mzML\tOrg1",
      "fileB.mzXML\tOrg2",
      sep = "\n"
    ),
    metadata
  )

  expect_no_error(
    prepare_taxa(
      input = input,
      org_tax_ott = ott,
      taxon = NULL,
      metadata = metadata,
      name_filename = "file",
      colname = "organism",
      output = output,
      extension = FALSE
    )
  )

  df <- tidytable::fread(output)
  expect_equal(nrow(df), 2L)
  expect_true("Org1" %in% df$sample_organism_name)
  expect_true("Org2" %in% df$sample_organism_name)
})

test_that("prepare_taxa high-volume combination collapse (>256 rows) matches small-table collapse", {
  input <- temp_test_path("features-high-vol.tsv")
  ott <- temp_test_path("ott-high-vol.tsv")
  metadata <- temp_test_path("metadata-high-vol.tsv")
  output <- temp_test_path("output-high-vol.tsv")

  f_ids <- sprintf("FT%04d", 1:150)
  feat_df <- tidytable::tidytable(
    feature_id = rep(f_ids, each = 2L),
    rt = "2.5",
    mz = "300.1",
    sample = rep(c("s1", "s2", "s3"), length.out = 300L)
  )
  tidytable::fwrite(feat_df, input, sep = "\t")

  write_two_org_ott(ott)

  writeLines(
    paste(
      "filename\torganism",
      "s1\tOrg1 | Org2",
      "s2\tOrg1",
      "s3\tOrg2",
      sep = "\n"
    ),
    metadata
  )

  prepare_taxa(
    input = input,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = metadata,
    name_filename = "filename",
    colname = "organism",
    output = output,
    extension = TRUE
  )

  df <- tidytable::fread(output)
  expect_equal(nrow(df), 150L)
  expect_identical(df$feature_id, f_ids)
  expect_true(all(grepl("Org1", df$sample_organism_name)))
  expect_true(all(grepl("Org2", df$sample_organism_name)))

  # Also test high-volume single-organism per feature fast path (>256 rows)
  input_single <- temp_test_path("features-high-vol-single.tsv")
  output_single <- temp_test_path("output-high-vol-single.tsv")
  f_ids_s <- sprintf("FTS%04d", 1:300)
  feat_single <- tidytable::tidytable(
    feature_id = f_ids_s,
    rt = "2.5",
    mz = "300.1",
    sample = rep(c("s2", "s3"), length.out = 300L)
  )
  tidytable::fwrite(feat_single, input_single, sep = "\t")

  prepare_taxa(
    input = input_single,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = metadata,
    name_filename = "filename",
    colname = "organism",
    output = output_single,
    extension = TRUE
  )
  df_s <- tidytable::fread(output_single)
  expect_equal(nrow(df_s), 300L)
  expect_identical(df_s$feature_id, f_ids_s)
  expect_identical(df_s$sample_organism_name[1:2], c("Org1", "Org2"))
})

test_that("prepare_taxa covers intensity filtering, missing OTT lookups, missing columns, and >256 mixed batching", {
  ott <- temp_test_path("ott-cov.tsv")
  write_two_org_ott(ott)

  # 1. Missing feature_id column in features file with single taxon -> hits wanted_feat_cols == 0,
  # else (!is.null(taxon)) branch, and missing_select_cols abort
  input_nofid <- temp_test_path("features-nofid.tsv")
  output_nofid <- temp_test_path("output-nofid.tsv")
  writeLines("rt\tmz\n1.5\t200.0", input_nofid)
  expect_error(
    prepare_taxa(
      input = input_nofid,
      org_tax_ott = ott,
      taxon = "Org1",
      output = output_nofid,
      extension = TRUE,
      metadata = NULL
    ),
    "Missing columns"
  )

  # 2. Metadata column present but all organism values NA/empty -> exports ND taxonomy
  input_nd <- temp_test_path("features-nd.tsv")
  meta_nd <- temp_test_path("meta-nd.tsv")
  output_nd <- temp_test_path("output-nd.tsv")
  writeLines("feature_id\tsample\nFT1\ts1", input_nd)
  writeLines("filename\torganism\ns1\t", meta_nd)
  prepare_taxa(
    input = input_nd,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = meta_nd,
    name_filename = "filename",
    colname = "organism",
    output = output_nd,
    extension = TRUE
  )
  df_nd <- tidytable::fread(output_nd)
  expect_identical(df_nd$sample_organism_name, "ND")

  # 3. Missing organism in OTT triggers get_organism_taxonomy_ott
  local_mocked_bindings(
    get_organism_taxonomy_ott = function(df) {
      make_test_ott_taxonomy(
        organism_name = df$organism,
        ottid = "9999",
        kingdom = "Plantae",
        phylum = NA_character_,
        class = NA_character_,
        order = NA_character_,
        family = NA_character_,
        genus = "Genus3"
      )
    }
  )
  meta_new <- temp_test_path("meta-new.tsv")
  output_new <- temp_test_path("output-new.tsv")
  writeLines("filename\torganism\ns1\tOrg1|Org3", meta_new)
  prepare_taxa(
    input = input_nd,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = meta_new,
    name_filename = "filename",
    colname = "organism",
    output = output_new,
    extension = TRUE
  )
  df_new <- tidytable::fread(output_new)
  expect_true(grepl("Org3", df_new$sample_organism_name))

  # 4. Intensity-weighted taxon attribution (both unique-filename and pipe-expanded metadata)
  input_int <- temp_test_path("features-int.tsv")
  meta_int1 <- temp_test_path("meta-int1.tsv")
  meta_int2 <- temp_test_path("meta-int2.tsv")
  output_int1 <- temp_test_path("output-int1.tsv")
  output_int2 <- temp_test_path("output-int2.tsv")
  writeLines(
    "feature_id\tsample\tintensity\nFT1\ts1\t1000\nFT1\ts2\t1\nFT2\ts1\t500",
    input_int
  )
  writeLines("filename\torganism\ns1\tOrg1\ns2\tOrg2", meta_int1)
  prepare_taxa(
    input = input_int,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = meta_int1,
    name_filename = "filename",
    colname = "organism",
    output = output_int1,
    extension = TRUE,
    min_rel_intensity = 0.05
  )
  df_int1 <- tidytable::fread(output_int1)
  expect_identical(
    df_int1$sample_organism_name[df_int1$feature_id == "FT1"],
    "Org1"
  )

  writeLines("filename\torganism\ns1\tOrg1|Org2\ns2\tOrg2", meta_int2)
  prepare_taxa(
    input = input_int,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = meta_int2,
    name_filename = "filename",
    colname = "organism",
    output = output_int2,
    extension = TRUE,
    min_rel_intensity = 0.05
  )
  expect_true(file.exists(output_int2))

  # 5. 0-row features with metadata -> exports ND taxonomy
  input_empty_f <- temp_test_path("features-empty.tsv")
  output_empty_f <- temp_test_path("output-empty.tsv")
  writeLines("feature_id\tsample\tintensity", input_empty_f)
  prepare_taxa(
    input = input_empty_f,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = meta_int1,
    name_filename = "filename",
    colname = "organism",
    output = output_empty_f,
    extension = TRUE
  )
  expect_equal(nrow(tidytable::fread(output_empty_f)), 0L)

  # 6. >256 rows with whitespace in organism, NA organism (unmatched sample), and mixed 1- and 2-org features in interleaved order
  input_mix <- temp_test_path("features-mix.tsv")
  meta_mix <- temp_test_path("meta-mix.tsv")
  output_mix <- temp_test_path("output-mix.tsv")
  f_interleaved <- c(
    sprintf("FTM%04d", 1:200),
    sprintf("FTM%04d", 1:100)
  )
  s_interleaved <- c(
    rep(c("s1", "s_unmatched"), length.out = 200L),
    rep("s2", 100L)
  )
  tidytable::fwrite(
    tidytable::tidytable(feature_id = f_interleaved, sample = s_interleaved),
    input_mix,
    sep = "\t"
  )
  writeLines("filename\torganism\ns1\t Org1 \ns2\tOrg2", meta_mix)
  prepare_taxa(
    input = input_mix,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = meta_mix,
    name_filename = "filename",
    colname = "organism",
    output = output_mix,
    extension = TRUE
  )
  df_mix <- tidytable::fread(output_mix)
  expect_equal(nrow(df_mix), 200L)
})

test_that(".prepare_taxa_filter_intensity returns input unchanged on empty or missing weight column", {
  empty_tbl <- tidytable::tidytable(
    feature_id = character(0),
    organismOriginal = character(0),
    .int_w = numeric(0)
  )
  expect_identical(
    .prepare_taxa_filter_intensity(empty_tbl, min_rel_intensity = 0.01),
    empty_tbl
  )

  no_w <- tidytable::tidytable(
    feature_id = "F1",
    organismOriginal = "Gentiana lutea"
  )
  expect_identical(
    .prepare_taxa_filter_intensity(no_w, min_rel_intensity = 0.01),
    no_w
  )
})

test_that("prepare_taxa logs per-taxon SOP counts and warns on zero/low species coverage", {
  td <- withr::local_tempdir()
  withr::local_envvar(TIMA_LOG_FILE = file.path(td, "taxa_test.log"))
  ensure_logging_initialized()
  lg <- lgr::get_logger("tima")
  old_thresh <- lg$threshold
  withr::defer(lg$set_threshold(old_thresh))
  lg$set_threshold(400L)

  feat_tsv <- file.path(td, "features.tsv")
  writeLines(
    c(
      "feature_id\tsample\tintensity",
      "F1\ts1\t1000",
      "F2\ts2\t500"
    ),
    feat_tsv
  )

  meta_tsv <- file.path(td, "meta.tsv")
  writeLines(
    c(
      "filename\torganism",
      "s1\tMus musculus",
      "s2\tBacteroides caecimuris"
    ),
    meta_tsv
  )

  ott_tsv <- file.path(td, "ott.tsv")
  write_test_ott_tsv(
    make_test_ott_taxonomy(
      organism_name = c(
        "Mus musculus",
        "Bacteroides caecimuris",
        "Arabidopsis thaliana"
      ),
      ottid = c("10090", "90001", "3702"),
      kingdom = c("Metazoa", "Bacteria", "Plantae"),
      phylum = c("Chordata", "Bacteroidota", "Streptophyta"),
      class = c("Mammalia", "Bacteroidia", "Magnoliopsida"),
      order = c("Rodentia", "Bacteroidales", "Brassicales"),
      family = c("Muridae", "Bacteroidaceae", "Brassicaceae"),
      genus = c("Mus", "Bacteroides", "Arabidopsis")
    ),
    path = ott_tsv
  )

  sop_tsv <- file.path(td, "sop_keys.tsv")
  # 5 pairs for Mus musculus (low < 200), 0 for Bacteroides caecimuris, 250 for Arabidopsis
  sop_df <- tidytable::tidytable(
    structure_inchikey_connectivity_layer = paste0("IK", seq_len(255L)),
    organism_name = c(
      rep("Mus musculus", 5L),
      rep("Arabidopsis thaliana", 250L)
    )
  )
  data.table::fwrite(sop_df, sop_tsv, sep = "\t")

  app <- lgr::AppenderBuffer$new()
  lgr::get_logger("tima")$add_appender(app, name = "test_mem_taxa")
  withr::defer(lgr::get_logger("tima")$remove_appender("test_mem_taxa"))

  out_tsv <- file.path(td, "taxed.tsv")
  prepare_taxa(
    input = feat_tsv,
    metadata = meta_tsv,
    org_tax_ott = ott_tsv,
    output = out_tsv,
    name_filename = "filename",
    colname = "organism",
    sop_library = sop_tsv
  )

  logs_df <- app$data
  info_msgs <- logs_df$msg[logs_df$level == 400L]
  warn_msgs <- logs_df$msg[logs_df$level == 300L]
  expect_true(any(grepl(
    "Mus musculus.*5 species pair\\(s\\), 5 genus pair\\(s\\)",
    info_msgs
  )))
  expect_true(any(grepl(
    "Bacteroides caecimuris.*0 species pair\\(s\\), 0 genus pair\\(s\\)",
    info_msgs
  )))
  expect_true(any(grepl(
    "Low SOP taxonomy coverage.*1 with 0 species pairs.*Class matches only",
    warn_msgs
  )))

  # High-coverage single taxon (>= 200 pairs) emits info without low-coverage warning
  app2 <- lgr::AppenderBuffer$new()
  lgr::get_logger("tima")$add_appender(app2, name = "test_mem_taxa2")
  withr::defer(lgr::get_logger("tima")$remove_appender("test_mem_taxa2"))
  out_ok <- file.path(td, "taxed_ok.tsv")
  prepare_taxa(
    input = feat_tsv,
    org_tax_ott = ott_tsv,
    output = out_ok,
    taxon = "Arabidopsis thaliana",
    sop_library = sop_tsv
  )
  warn_ok <- app2$data$msg[app2$data$level == 300L]
  expect_false(any(grepl("Low SOP taxonomy coverage", warn_ok)))
})

test_that("SOP coverage helpers handle empty, missing, pipe-delimited, and >25 taxa cases", {
  expect_identical(.split_pipe_taxa(character(0L)), character(0L))
  expect_identical(
    .fast_rank_freq(c("A", "B"), weights = c(0, -1)),
    stats::setNames(integer(0L), character(0L))
  )

  # sop_table missing species and genus columns fills empty named integers
  sop_only_fam <- data.frame(
    organism_taxonomy_06family = c("Fam1", "Fam1", "Fam2"),
    stringsAsFactors = FALSE
  )
  c_fam <- .count_sop_pairs_by_rank(sop_table = sop_only_fam)
  expect_identical(c_fam$species, stats::setNames(integer(0L), character(0L)))
  expect_identical(c_fam$genus, stats::setNames(integer(0L), character(0L)))
  expect_identical(c_fam$family, c(Fam1 = 2L, Fam2 = 1L))

  # Empty/NULL/ND/unmatched/pipe-separated inputs to .count_sop_pairs_by_rank
  empty_cnt <- list(
    species = stats::setNames(integer(0L), character(0L)),
    genus = stats::setNames(integer(0L), character(0L))
  )
  ott <- make_test_ott_taxonomy(
    organism_name = c("OrgA", "OrgB"),
    ottid = c("1", "2"),
    kingdom = c("Plantae", "Plantae"),
    phylum = c("P1", "P1"),
    class = c("C1", "C1"),
    order = c("O1", "O1"),
    family = c("F1", "F1"),
    genus = c("GenA", "GenB")
  )
  expect_identical(.count_sop_pairs_by_rank(NULL, ott), empty_cnt)
  expect_identical(.count_sop_pairs_by_rank("OrgA", data.frame()), empty_cnt)
  expect_identical(.count_sop_pairs_by_rank(c("ND", NA), ott), empty_cnt)
  expect_identical(.count_sop_pairs_by_rank("NoMatch", ott), empty_cnt)
  c_pipe <- .count_sop_pairs_by_rank(c("OrgA | OrgB", "OrgA | ND"), ott)
  expect_identical(c_pipe$species, c(OrgA = 2L, OrgB = 1L))
  expect_identical(c_pipe$genus, c(GenA = 2L, GenB = 1L))

  # .extract_sample_species_genus_pairs edge shapes
  expect_identical(nrow(.extract_sample_species_genus_pairs(NULL)), 0L)
  expect_identical(nrow(.extract_sample_species_genus_pairs(data.frame())), 0L)
  ge_only <- .extract_sample_species_genus_pairs(data.frame(
    sample_organism_08_genus = c("GenA", "ND"),
    stringsAsFactors = FALSE
  ))
  expect_identical(ge_only$species, "GenA")
  expect_identical(ge_only$genus, "GenA")
  sp_only <- .extract_sample_species_genus_pairs(data.frame(
    sample_organism_09_species = "GenA sp1",
    stringsAsFactors = FALSE
  ))
  expect_identical(sp_only$species, "GenA sp1")
  expect_identical(sp_only$genus, "GenA")
  shared_ge <- .extract_sample_species_genus_pairs(data.frame(
    sample_organism_09_species = "TaxonA sp1 | TaxonB sp2",
    sample_organism_08_genus = "SharedGenus",
    stringsAsFactors = FALSE
  ))
  expect_identical(shared_ge$species, c("TaxonA sp1", "TaxonB sp2"))
  expect_identical(shared_ge$genus, c("SharedGenus", "SharedGenus"))
  expect_identical(
    nrow(.extract_sample_species_genus_pairs(data.frame(
      sample_organism_09_species = c(NA_character_, "ND"),
      stringsAsFactors = FALSE
    ))),
    0L
  )

  # .summarize_sop_taxon_coverage empty and >25 taxa truncation log
  empty_cov <- .summarize_sop_taxon_coverage(
    data.frame(),
    species_counts = integer(0L),
    genus_counts = integer(0L)
  )
  expect_identical(nrow(empty_cov), 0L)
  expect_identical(
    names(empty_cov),
    c(
      "species",
      "genus",
      "species_sop_pairs",
      "genus_sop_pairs",
      "low_coverage"
    )
  )

  td <- withr::local_tempdir()
  withr::local_envvar(TIMA_LOG_FILE = file.path(td, "taxa_cov.log"))
  ensure_logging_initialized()
  lg <- lgr::get_logger("tima")
  old_thresh <- lg$threshold
  withr::defer(lg$set_threshold(old_thresh))
  lg$set_threshold(400L)
  app <- lgr::AppenderBuffer$new()
  lg$add_appender(app, name = "test_mem_taxa_cap")
  withr::defer(lg$remove_appender("test_mem_taxa_cap"))

  sp26 <- paste("Gen", sprintf("sp%02d", seq_len(26L)))
  df26 <- data.frame(
    sample_organism_09_species = sp26,
    sample_organism_08_genus = rep("Gen", 26L),
    stringsAsFactors = FALSE
  )
  cov26 <- .summarize_sop_taxon_coverage(
    df26,
    species_counts = stats::setNames(rep(300L, 26L), sp26),
    genus_counts = c(Gen = 7800L)
  )
  expect_identical(nrow(cov26), 26L)
  expect_true(any(grepl(
    "Logged SOP coverage for top 25 of 26 configured sample taxa",
    app$data$msg
  )))

  # Exactly 25 taxa does NOT emit the truncation summary line.
  app25 <- lgr::AppenderBuffer$new()
  lg$add_appender(app25, name = "test_mem_taxa_25")
  withr::defer(lg$remove_appender("test_mem_taxa_25"))
  cov25 <- .summarize_sop_taxon_coverage(
    df26[seq_len(25L), , drop = FALSE],
    species_counts = stats::setNames(rep(300L, 25L), sp26[seq_len(25L)]),
    genus_counts = c(Gen = 7500L)
  )
  expect_identical(nrow(cov25), 25L)
  expect_false(any(grepl(
    "Logged SOP coverage for top",
    app25$data$msg
  )))

  # .prepare_taxa_log_sop_coverage guard paths and explicit taxonomy columns
  expect_null(.prepare_taxa_log_sop_coverage(df26, ott, NULL))
  expect_null(.prepare_taxa_log_sop_coverage(
    df26,
    ott,
    file.path(td, "missing.tsv")
  ))
  sop_cols <- file.path(td, "sop_cols.tsv")
  writeLines(
    c(
      "organism_taxonomy_09species\torganism_taxonomy_08genus",
      "OrgA\tGenA",
      "OrgA\tGenA"
    ),
    sop_cols
  )
  expect_null(.prepare_taxa_log_sop_coverage(data.frame(), ott, sop_cols))
  sop_other <- file.path(td, "sop_other.tsv")
  writeLines("unrelated_col\nfoo", sop_other)
  expect_null(.prepare_taxa_log_sop_coverage(df26, ott, sop_other))
  res_cov <- .prepare_taxa_log_sop_coverage(
    data.frame(
      sample_organism_09_species = "OrgA",
      sample_organism_08_genus = "GenA",
      stringsAsFactors = FALSE
    ),
    ott,
    sop_cols
  )
  expect_identical(res_cov$species_sop_pairs, 2L)
  expect_identical(res_cov$genus_sop_pairs, 2L)
})

test_that("prepare_taxa keeps the requested taxa that OTT does not know", {
  input <- temp_test_path("features.tsv")
  ott <- temp_test_path("ott.tsv")
  writeLines("feature_id\trt\tmz\nFT001\t1.5\t200\nFT002\t2.0\t300", input)
  write_test_ott_tsv(make_test_ott_taxonomy(kingdom = "Animalia"), path = ott)
  local_mocked_bindings(
    get_organism_taxonomy_ott = function(df, ...) {
      make_test_ott_taxonomy(kingdom = "Animalia")[0L, ]
    }
  )
  names_for <- function(taxon) {
    out <- prepare_taxa(
      input = input,
      org_tax_ott = ott,
      taxon = taxon,
      output = temp_test_path("output.tsv"),
      extension = FALSE,
      metadata = NULL
    )
    tidytable::fread(out)$sample_organism_name
  }
  expect_identical(names_for("Nomen nudum"), rep("Nomen nudum", 2L))
  expect_identical(
    unique(names_for("Homo sapiens|Nomen nudum")),
    "Homo sapiens $ Nomen nudum"
  )
})

test_that("prepare_taxa warns when no sample is in the metadata", {
  input <- temp_test_path("features-other-names.tsv")
  metadata <- temp_test_path("metadata-other-names.tsv")
  ott <- temp_test_path("ott-other-names.tsv")
  writeLines("feature_id\trt\tmz\tsample\nFT1\t1\t200\tQC_1.mzML", input)
  writeLines("filename\torganism\nQC_1\tOrg1", metadata)
  write_two_org_ott(ott)
  rec <- new.env()
  local_mocked_bindings(log_warn = function(msg, ...) {
    rec$warned <- c(rec$warned, sprintf(msg, ...))
  })
  output <- prepare_taxa(
    input = input,
    org_tax_ott = ott,
    taxon = NULL,
    metadata = metadata,
    name_filename = "filename",
    colname = "organism",
    output = temp_test_path("output-other-names.tsv"),
    extension = TRUE
  )
  expect_match(rec$warned, "samples: QC_1.mzML", fixed = TRUE, all = FALSE)
  expect_identical(tidytable::fread(output)$sample_organism_name, "ND")
})
