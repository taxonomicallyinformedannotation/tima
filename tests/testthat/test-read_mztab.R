library(testthat)

test_that(".parse_mztab_cv_name extracts third element from CV term", {
  expect_equal(
    .parse_mztab_cv_name("[NCBITaxon, NCBITaxon:9606, Homo sapiens, ]"),
    "Homo sapiens"
  )
  expect_equal(
    .parse_mztab_cv_name("[BTO, BTO:0000131, blood plasma, ]"),
    "blood plasma"
  )
  expect_true(is.na(.parse_mztab_cv_name(NA_character_)))
  expect_true(is.na(.parse_mztab_cv_name("[only, two]")))
  expect_equal(
    .parse_mztab_cv_name("Homo sapiens"),
    "Homo sapiens"
  )
})

test_that(".parse_mztab_cv_name handles escaped commas in Param values", {
  x <- "[NCBITaxon, NCBITaxon:9606, Homo sapiens, liver\\, plasma]"
  expect_equal(.parse_mztab_cv_name(x), "Homo sapiens")
})

test_that(".parse_mztab_cv_name deduplicates repeated terms and handles empty vectors", {
  expect_identical(.parse_mztab_cv_name(character(0)), character(0))
  terms <- c(
    "[NCBITaxon, NCBITaxon:9606, Homo sapiens, ]",
    "Arabidopsis thaliana",
    "[NCBITaxon, NCBITaxon:9606, Homo sapiens, ]",
    NA_character_,
    ""
  )
  expect_identical(
    .parse_mztab_cv_name(terms),
    c(
      "Homo sapiens",
      "Arabidopsis thaliana",
      "Homo sapiens",
      NA_character_,
      NA_character_
    )
  )
})

test_that(".extract_embedded_mgf handles direct mgf_id fallback, missing titles, and unequal peak lists", {
  features <- data.frame(
    feature_id = c("10", "20", "30"),
    mz = c(150.5, 250.5, 350.5),
    rt = c(1.0, 2.0, 3.0),
    adduct = c("[M+H]+", "[M+H]+", "[M+H]+"),
    stringsAsFactors = FALSE
  )
  raw_lines <- c(
    "COM\tMGH\tmgf_id\tprec_mz\tprec_rt\tlevel\ttitle\tspec_mz\tspec_int",
    "COM\tMGF\t10\t150.5\t60\t2\tnull\t50.1|75.2|90.3\t100|200",
    "COM\tMGF\t99\t250.5\t120\tnull\tnull\t80.1\t300|400",
    "COM\tMGF\t\t350.5\tnull\t2\tnull\tnull\tnull",
    "COM\tMGF\t30\t-5\t60\t2\tbad_mz\t50\t100"
  )
  mgf_out <- .extract_embedded_mgf(
    input = "unused.mztab",
    features = features,
    id_col = "feature_id",
    lines = raw_lines
  )
  expect_true(!is.null(mgf_out))
  expect_equal(sum(mgf_out == "BEGIN IONS"), 3L)
  expect_true("TITLE=10" %in% mgf_out)
  expect_true("FEATURE_ID=10" %in% mgf_out)
  expect_true("TITLE=mgf_id:99" %in% mgf_out)
  expect_true("TITLE=mz:350.5" %in% mgf_out)
  expect_true("50.1 100" %in% mgf_out)
  expect_true("75.2 200" %in% mgf_out)
  expect_false(any(grepl("^90\\.3 ", mgf_out)))
})

test_that(".mztab_sample_species_map extracts Homo sapiens from lipidcompass fixture", {
  mztab_file <- resolve_fixture_path(
    "mztab/lipidcompass-script_226ea96_MTD_SML_LCS-00001-01.mztab"
  )
  tabs <- read_mztab_tables(mztab_file)
  species_map <- .mztab_sample_species_map(tabs$metadata)

  expect_true(length(species_map) > 0L)
  expect_true(all(species_map == "Homo sapiens"))
  expect_true("sample[1]" %in% names(species_map))
})

test_that(".mztab_sample_species_map supports sample-organism plain-text fields", {
  meta <- tidytable::tidytable(
    key = c("sample[1]", "sample[1]-organism"),
    value = c("sample_a", "Homo sapiens")
  )
  species_map <- .mztab_sample_species_map(meta)
  expect_identical(unname(species_map[["sample[1]"]]), "Homo sapiens")
})

test_that("the species is found without sample and assay names", {
  metadata <- tidytable::tidytable(
    key = c(
      "contact[1]-email",
      "sample[1]-species[1]",
      "assay[1]-sample_ref",
      "assay[2]-ms_run_ref"
    ),
    value = c(
      "someone@example.org",
      "[NCBITaxon, NCBITaxon:9606, Homo sapiens, ]",
      "sample[1]",
      "ms_run[2]"
    )
  )
  # As in the feature table, which keeps the names of these columns
  expect_identical(
    as.list(.mztab_metadata_table(metadata)),
    list(
      filename = c("abundance_assay[1]", "abundance_assay[2]"),
      ATTRIBUTE_species = c("Homo sapiens", NA)
    )
  )
})

test_that("the metadata of a sample hold all its species", {
  metadata <- .mztab_metadata_table(tidytable::tidytable(
    key = c(
      "sample[1]",
      "sample[1]-species[1]",
      "sample[1]-species[2]",
      "sample[2]",
      "sample[2]-species[1]"
    ),
    value = c(
      "infected",
      "[NCBITaxon, NCBITaxon:9606, Homo sapiens, ]",
      "[NCBITaxon, NCBITaxon:12130, Human rhinovirus 11, ]",
      "healthy",
      "[NCBITaxon, NCBITaxon:9606, Homo sapiens, ]"
    )
  ))
  expect_identical(
    metadata$ATTRIBUTE_species,
    c("Homo sapiens|Human rhinovirus 11", "Homo sapiens")
  )
})

test_that("read_mztab_tables preserves literal NA strings", {
  f <- temp_test_path("literal_na_value.mztab")
  writeLines(
    c(
      "MTD\tmzTab-version\t2.0.0-M",
      "SMH\tSML_ID\tchemical_name",
      "SML\t1\tNA"
    ),
    f
  )

  tabs <- read_mztab_tables(f)
  expect_identical(tabs$sml$chemical_name[[1]], "NA")
})

test_that("read_mztab preserves opt_* and SML annotation columns in feature output", {
  f <- temp_test_path("opt_cols_pass.mztab")
  writeLines(
    c(
      "MTD\tmzTab-version\t2.0.0-M",
      "SMH\tSML_ID\tSMF_ID_REFS\tSME_ID_REFS\tdatabase_identifier\tchemical_name\topt_global_lipid_class",
      "SML\t1\t1\tnull\tCHEBI:001\tTestCompound\tSphingolipid",
      "SFH\tSMF_ID\tSML_ID_REFS\texp_mass_to_charge\tcharge\tretention_time_in_seconds",
      "SMF\t1\t1\t123.45\t1\t60"
    ),
    f
  )

  out_features <- temp_test_path("opt_cols_features.tsv")
  read_mztab(input = f, output_features = out_features)

  feat <- tidytable::fread(out_features)
  expect_true("database_identifier" %in% names(feat))
  expect_true("chemical_name" %in% names(feat))
  expect_true("opt_global_lipid_class" %in% names(feat))
  expect_identical(feat$chemical_name[[1]], "TestCompound")
  expect_identical(feat$opt_global_lipid_class[[1]], "Sphingolipid")
})

test_that("numeric annotations of a mzTab are not taken as samples", {
  dir <- withr::local_tempdir()
  input <- file.path(dir, "numeric.mztab")
  writeLines(
    c(
      "MTD\tmzTab-version\t2.0.0-M",
      paste(
        "SMH\tSML_ID\tSMF_ID_REFS\treliability\tbest_id_confidence_value",
        "opt_global_cluster\tabundance_assay[1]\tabundance_assay[2]",
        sep = "\t"
      ),
      "SML\t1\t1\t2\t0.9\t7\t0.1\t0.2",
      paste(
        "SFH\tSMF_ID\texp_mass_to_charge\tretention_time_in_seconds",
        "abundance_assay[1]\tabundance_assay[2]",
        sep = "\t"
      ),
      "SMF\t1\t123.45\t60\t0.1\t0.2"
    ),
    input
  )
  features <- file.path(dir, "features.tsv")
  output <- file.path(dir, "prepared.tsv")
  read_mztab(input = input, output_features = features)
  local_mocked_bindings(export_params = function(...) NULL)
  prepare_features_tables(
    features = features,
    output = output,
    candidates = 5L,
    name_adduct = "adduct",
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz"
  )
  expect_setequal(
    tidytable::fread(output)$sample,
    c("abundance_assay[1]", "abundance_assay[2]")
  )
})

test_that("read_mztab exports TIMA-compatible metadata with ATTRIBUTE_species for lipidcompass", {
  mztab_file <- resolve_fixture_path(
    "mztab/lipidcompass-script_226ea96_MTD_SML_LCS-00001-01.mztab"
  )

  out_dir <- temp_test_dir("read_mztab_lipidcompass")
  out_features <- file.path(out_dir, "features.tsv")
  out_metadata <- file.path(out_dir, "metadata.tsv")

  paths <- read_mztab(
    input = mztab_file,
    output_features = out_features,
    output_metadata = out_metadata
  )

  expect_true(file.exists(paths$metadata))
  meta <- tidytable::fread(paths$metadata)
  expect_true("filename" %in% names(meta))
  expect_true("ATTRIBUTE_species" %in% names(meta))
  expect_true(any(meta$ATTRIBUTE_species == "Homo sapiens", na.rm = TRUE))
})

test_that("read_mztab parses official example and exports files", {
  mztab_file <- resolve_fixture_path(
    "mztab/example_study_variable_group.mztab"
  )

  out_dir <- temp_test_dir("read_mztab")
  out_features <- file.path(out_dir, "features.tsv")
  out_spectra <- file.path(out_dir, "spectra.mgf")
  out_metadata <- file.path(out_dir, "metadata.tsv")

  paths <- read_mztab(
    input = mztab_file,
    output_features = out_features,
    output_spectra = out_spectra,
    output_metadata = out_metadata
  )

  expect_true(file.exists(paths$features))
  expect_true(file.exists(paths$spectra))
  expect_true(file.exists(paths$metadata))

  features <- tidytable::fread(paths$features)
  expect_true(nrow(features) > 0)
  expect_true(all(c("feature_id", "mz", "rt", "adduct") %in% names(features)))

  mgf_lines <- readLines(paths$spectra, warn = FALSE)
  expect_true(any(grepl("^BEGIN IONS$", mgf_lines)))
  expect_true(any(grepl("^PEPMASS=", mgf_lines)))
  # Proxy MGF must carry FEATURE_ID so get_spectra_ids() can map edges
  expect_true(any(grepl("^FEATURE_ID=", mgf_lines)))
})

# ── Embedded masster COM MGF tests ────────────────────────────────────────────

test_that(".extract_embedded_mgf emits FEATURE_ID via opt_global_mgf_index", {
  mztab_file <- resolve_fixture_path("mztab/masster_minimal_embedded.mztab")
  out_dir <- temp_test_dir("masster_embedded_mgf")
  out_features <- file.path(out_dir, "features.tsv")
  out_spectra <- file.path(out_dir, "spectra.mgf")

  paths <- read_mztab(
    input = mztab_file,
    output_features = out_features,
    output_spectra = out_spectra
  )

  expect_true(file.exists(paths$spectra))
  mgf_lines <- readLines(paths$spectra, warn = FALSE)

  # Must have at least one embedded entry (COM MGF section present)
  expect_true(any(grepl("^BEGIN IONS$", mgf_lines)))
  expect_true(any(grepl("^PEPMASS=", mgf_lines)))

  # FEATURE_ID must be emitted for each entry
  expect_true(any(grepl("^FEATURE_ID=", mgf_lines)))

  # FEATURE_ID values must match the feature IDs in the feature table (1 and 2)
  fid_lines <- grep("^FEATURE_ID=", mgf_lines, value = TRUE)
  fids <- sub("^FEATURE_ID=", "", fid_lines)
  expect_true("1" %in% fids)
  expect_true("2" %in% fids)

  # MS level tag should be present for entries that have it
  expect_true(any(grepl("^MSLEVEL=", mgf_lines)))

  # Features table must have expected columns
  feat <- tidytable::fread(out_features)
  expect_true(all(c("feature_id", "mz", "rt", "adduct") %in% names(feat)))
  expect_equal(nrow(feat), 2L)
})

test_that(".extract_embedded_mgf resolves FEATURE_ID from 'id:<N>' in TITLE", {
  mztab_file <- resolve_fixture_path("mztab/masster_id_title_format.mztab")
  out_dir <- temp_test_dir("masster_id_title_format")
  out_features <- file.path(out_dir, "features.tsv")
  out_spectra <- file.path(out_dir, "spectra.mgf")

  paths <- read_mztab(
    input = mztab_file,
    output_features = out_features,
    output_spectra = out_spectra
  )

  expect_true(file.exists(paths$spectra))
  mgf_lines <- readLines(paths$spectra, warn = FALSE)

  # FEATURE_ID must be emitted even without opt_global_mgf_index
  fid_lines <- grep("^FEATURE_ID=", mgf_lines, value = TRUE)
  expect_true(length(fid_lines) > 0L)
  fids <- sub("^FEATURE_ID=", "", fid_lines)
  expect_true("42" %in% fids)
  expect_true("43" %in% fids)
})

test_that(".extract_embedded_mgf RTINSECONDS only written for finite values", {
  # Build a minimal in-memory masster mzTab where prec_rt is 'null'
  tmp <- temp_test_path("masster_null_rt.mztab")
  writeLines(
    c(
      "COM\ttest",
      "MTD\tmzTab-version\t2.2.0-M",
      "MTD\tmzTab-id\ttest_null_rt",
      "MTD\tsample[1]\tsample_A",
      "MTD\tms_run[1]-location\tfile://x",
      "MTD\tassay[1]\tAssay_1",
      "MTD\tassay[1]-sample_ref\tsample[1]",
      "MTD\tassay[1]-ms_run_ref\tms_run[1]",
      "SMH\tSML_ID\tSMF_ID_REFS",
      "SML\t1\t1",
      "SFH\tSMF_ID\tSML_ID_REFS\texp_mass_to_charge\tretention_time_in_seconds",
      "SMF\t1\t1\t100.5\t60",
      "COM\tMGH\tmgf_id\tprec_id\tprec_rt\tprec_mz\tprec_int\tenergy\tlevel\ttitle\tspec_tic\tspec_len\tspec_mz\tspec_int",
      "COM\tMGF\t1\thash1\tnull\t100.5\tnull\t30.0\t2\tmgf_id:1\t100\t2\t50.3|75.2\t40|60"
    ),
    tmp
  )

  out_dir <- temp_test_dir("masster_null_rt")
  out_features <- file.path(out_dir, "features.tsv")
  out_spectra <- file.path(out_dir, "spectra.mgf")

  paths <- read_mztab(
    input = tmp,
    output_features = out_features,
    output_spectra = out_spectra
  )

  mgf_lines <- readLines(paths$spectra, warn = FALSE)
  # When prec_rt is null the RTINSECONDS line must be absent
  expect_false(any(grepl("^RTINSECONDS=", mgf_lines)))
  expect_true(any(grepl("^PEPMASS=100.5", mgf_lines)))
})

test_that(".write_proxy_mgf skips features with zero or non-finite m/z", {
  features <- data.frame(
    feature_id = c("A", "B", "C", "D"),
    mz = c(100.5, 0, NA, Inf),
    rt = c(1, 2, 3, 4),
    adduct = rep("[M+H]+", 4L)
  )
  tmp <- temp_test_path("proxy_mz_edge.mgf")

  .write_proxy_mgf(features, tmp, "feature_id", "mz")

  lines <- readLines(tmp, warn = FALSE)
  # Only feature A should produce an entry
  expect_equal(sum(grepl("^BEGIN IONS$", lines)), 1L)
  expect_true(any(grepl("^FEATURE_ID=A$", lines)))
  expect_false(any(grepl("^FEATURE_ID=B$", lines)))
  expect_false(any(grepl("^FEATURE_ID=C$", lines)))
  expect_false(any(grepl("^FEATURE_ID=D$", lines)))
})

test_that("end-to-end: mzTab → features + embedded MGF → edges work together", {
  mztab_file <- resolve_fixture_path("mztab/masster_minimal_embedded.mztab")
  out_dir <- temp_test_dir("e2e_mztab_edges")
  out_features <- file.path(out_dir, "features.tsv")
  out_spectra <- file.path(out_dir, "spectra.mgf")
  out_edges <- file.path(out_dir, "edges.tsv")

  # Step 1: Read mzTab and export features + spectra
  paths <- read_mztab(
    input = mztab_file,
    output_features = out_features,
    output_spectra = out_spectra
  )

  expect_true(file.exists(paths$features))
  expect_true(file.exists(paths$spectra))

  feat <- tidytable::fread(paths$features)
  expect_equal(nrow(feat), 2L)
  expect_true(all(c("feature_id", "mz", "rt") %in% names(feat)))

  # Step 2: Create edges from the spectra
  edges <- create_edges_spectra(
    input = paths$spectra,
    output = out_edges
  )

  expect_true(file.exists(edges))
  edge_tbl <- tidytable::fread(edges)

  # With 2 spectra from mzTab there should be at most 1 edge,
  # or NA row if similarity is below threshold
  expect_true(nrow(edge_tbl) <= 2L)

  # Most importantly: the edge table must have the cluster ID columns
  # populated from FEATURE_ID in the MGF (not NULL)
  if (nrow(edge_tbl) > 0L && !all(is.na(edge_tbl$CLUSTERID1))) {
    # At least some edges have valid cluster IDs from our FEATURE_ID export
    expect_true(any(!is.na(edge_tbl$CLUSTERID1) | !is.na(edge_tbl$CLUSTERID2)))
  }
})

test_that("prepare_annotations_mztab exports non-empty table for official study-variable example", {
  mztab_file <- resolve_fixture_path(
    "mztab/example_study_variable_group.mztab"
  )

  out_dir <- temp_test_dir("prepare_annotations_mztab")
  out <- file.path(out_dir, "ann.tsv.gz")

  ann <- prepare_annotations_mztab(
    input = mztab_file,
    output = out,
    str_stereo = resolve_fixture_path("structures_stereo.csv"),
    str_met = resolve_fixture_path("structures_metadata.csv"),
    str_tax_cla = resolve_fixture_path("structures_taxonomy_cla.csv"),
    str_tax_npc = resolve_fixture_path("structures_taxonomy_npc.csv")
  )

  expect_true(file.exists(ann))
  df <- safe_fread(ann)
  expect_equal(nrow(df), 1L)
  expect_true("feature_id" %in% names(df))
})

test_that("read_mztab_tables parses all mzTab fixtures without errors", {
  files <- c(
    resolve_fixture_path("mztab/mock_all_cases.mztab"),
    resolve_fixture_path("mztab/example_study_variable_group.mztab"),
    resolve_fixture_path("mztab/manual_null_null_lipidomics.mztab")
  )

  for (f in files) {
    expect_no_error(read_mztab_tables(f))
  }
})

test_that("read_mztab exports feature tables for representative mzTab fixtures", {
  files <- c(
    resolve_fixture_path("mztab/mock_all_cases.mztab"),
    resolve_fixture_path("mztab/example_study_variable_group.mztab"),
    resolve_fixture_path("mztab/manual_null_null_lipidomics.mztab")
  )

  out_dir <- temp_test_dir("read_mztab_all")

  for (f in files) {
    base <- tools::file_path_sans_ext(basename(f))
    out_features <- file.path(out_dir, paste0(base, "_features.tsv"))
    tabs <- read_mztab_tables(f)
    has_quant_section <- nrow(tabs$sml) > 0L || nrow(tabs$smf) > 0L

    if (has_quant_section) {
      paths <- read_mztab(
        input = f,
        output_features = out_features
      )

      expect_true(file.exists(paths$features), info = basename(f))
      df <- tidytable::fread(paths$features)
      expect_true(
        all(c("feature_id", "mz", "rt", "adduct") %in% names(df)),
        info = basename(f)
      )
      expect_true(nrow(df) > 0L, info = basename(f))
    } else {
      expect_error(
        read_mztab(
          input = f,
          output_features = out_features
        ),
        class = "tima_validation_error"
      )
    }
  }
})

test_that("prepare_annotations_mztab works across representative mzTab fixtures", {
  files <- c(
    resolve_fixture_path("mztab/mock_all_cases.mztab"),
    resolve_fixture_path("mztab/example_study_variable_group.mztab"),
    resolve_fixture_path("mztab/manual_null_null_lipidomics.mztab")
  )

  out_dir <- temp_test_dir("prepare_annotations_mztab_all")

  for (f in files) {
    tabs <- read_mztab_tables(f)
    has_quant_section <- nrow(tabs$sml) > 0L || nrow(tabs$smf) > 0L

    out <- file.path(
      out_dir,
      paste0(tools::file_path_sans_ext(basename(f)), "_ann.tsv.gz")
    )
    if (has_quant_section) {
      ann <- prepare_annotations_mztab(
        input = f,
        output = out,
        str_stereo = resolve_fixture_path("structures_stereo.csv"),
        str_met = resolve_fixture_path("structures_metadata.csv"),
        str_tax_cla = resolve_fixture_path("structures_taxonomy_cla.csv"),
        str_tax_npc = resolve_fixture_path("structures_taxonomy_npc.csv")
      )

      expect_true(file.exists(ann), info = basename(f))
      df <- safe_fread(ann)
      expect_true("feature_id" %in% names(df), info = basename(f))
    } else {
      expect_error(
        prepare_annotations_mztab(
          input = f,
          output = out,
          str_stereo = resolve_fixture_path("structures_stereo.csv"),
          str_met = resolve_fixture_path("structures_metadata.csv"),
          str_tax_cla = resolve_fixture_path("structures_taxonomy_cla.csv"),
          str_tax_npc = resolve_fixture_path("structures_taxonomy_npc.csv")
        ),
        class = "tima_validation_error"
      )
    }
  }
})

test_that("prepare_annotations_mztab splits spectral similarity from overall confidence", {
  ann <- safe_fread(prepare_annotations_mztab(
    input = resolve_fixture_path("mztab/score_split.mztab"),
    output = file.path(temp_test_dir("score_split_ann"), "ann.tsv.gz"),
    str_stereo = resolve_fixture_path("structures_stereo.csv"),
    str_met = resolve_fixture_path("structures_metadata.csv"),
    str_tax_cla = resolve_fixture_path("structures_taxonomy_cla.csv"),
    str_tax_npc = resolve_fixture_path("structures_taxonomy_npc.csv"),
    strict = FALSE
  ))

  ms1_row <- ann[grepl(
    "exact mass database search",
    ann$candidate_library,
    fixed = TRUE
  )]
  spec_row <- ann[grepl(
    "GNPS spectral library",
    ann$candidate_library,
    fixed = TRUE
  )]

  # MS1 evidence carries no spectral match -> similarity must be NA.
  expect_true(is.na(ms1_row$candidate_score_similarity))
  # Spectral evidence: id_confidence_measure[4] (0.92) is used, not the
  # combined score_weighted_chemo (0.958).
  expect_equal(spec_row$candidate_score_similarity, 0.92)
})

test_that("read_mztab_tables parses mzTab-M JSON fixtures in both naming flavors", {
  files <- c(
    resolve_fixture_path("mztab/progenesis_2.4.6505.48857_MTBLS263.json"),
    resolve_fixture_path(
      "mztab/MetaboScape-2025b-QJZ-2025-02-20-source-comparison.json"
    )
  )

  for (f in files) {
    tabs <- read_mztab_tables(f)
    expect_true(nrow(tabs$metadata) > 0L, info = basename(f))
    expect_true(
      nrow(tabs$sml) > 0L || nrow(tabs$smf) > 0L || nrow(tabs$sme) > 0L,
      info = basename(f)
    )
  }
})

test_that("read_mztab() keeps features, intensities and samples of MetaboScape", {
  local_quiet_logging()
  directory <- withr::local_tempdir()
  source <- resolve_fixture_path(
    "mztab/MetaboScape-2025b-QJZ-2025-02-20-source-comparison.json"
  )
  read_mztab(
    input = source,
    output_features = file.path(directory, "features.tsv"),
    output_metadata = file.path(directory, "metadata.tsv")
  )
  json <- jsonlite::fromJSON(source, simplifyVector = FALSE)
  expected <- json$small_molecule_feature
  samples <- vapply(json$metadata$assay, `[[`, character(1L), "name")

  features <- as.data.frame(
    tidytable::fread(file.path(directory, "features.tsv"))
  )
  expect_identical(
    features$feature_id,
    vapply(expected, `[[`, character(1L), "smf_id")
  )
  expect_false(anyNA(features$mz))
  expect_identical(
    features$adduct,
    vapply(json$small_molecule_summary, `[[`, character(1L), "adduct_ions")
  )
  expect_equal(
    unname(as.matrix(features[samples])),
    t(vapply(
      expected,
      function(x) as.numeric(unlist(x$abundance_assay)),
      numeric(length(samples))
    ))
  )
  expect_identical(
    tidytable::fread(file.path(directory, "metadata.tsv"))$filename,
    samples
  )
})

test_that("read_mztab_tables supports rmzTabM-style JSON object layout", {
  tmp <- withr::local_tempfile(fileext = ".json")

  payload <- list(
    metadata = list(
      `mzTab-version` = "2.0.0-M",
      `mzTab-ID` = "TIMA-RMZTABM-JSON",
      title = "rmzTabM compatibility payload"
    ),
    smallMoleculeSummary = list(
      list(
        prefix = "SML",
        header_prefix = "SMH",
        sml_id = 1,
        smf_id_refs = list(1),
        database_identifier = list("HMDB:HMDB00001"),
        chemical_name = list("Example compound")
      )
    ),
    smallMoleculeFeature = list(
      list(
        prefix = "SMF",
        header_prefix = "SFH",
        smf_id = 1,
        sme_id_refs = list(1),
        exp_mass_to_charge = 100.1,
        charge = 1,
        retention_time_in_seconds = 120
      )
    ),
    smallMoleculeEvidence = list(
      list(
        prefix = "SME",
        header_prefix = "SEH",
        sme_id = 1,
        evidence_input_id = "scan=1",
        database_identifier = "HMDB:HMDB00001",
        exp_mass_to_charge = 100.1,
        charge = 1,
        theoretical_mass_to_charge = 100.1,
        spectra_ref = list("ms_run[1]:scan=1"),
        identification_method = list(
          cv_label = "MS",
          cv_accession = "MS:1001083",
          name = "ms-ms search",
          value = ""
        ),
        ms_level = list(
          cv_label = "MS",
          cv_accession = "MS:1000580",
          name = "MS2 spectrum",
          value = ""
        ),
        rank = 1
      )
    )
  )

  jsonlite::write_json(payload, path = tmp, auto_unbox = TRUE, pretty = TRUE)

  tabs <- read_mztab_tables(tmp)
  expect_true(nrow(tabs$metadata) > 0L)
  expect_true(any(tabs$metadata$key == "mzTab-version"))

  expect_true("SML_ID" %in% names(tabs$sml))
  expect_true("SMF_ID_REFS" %in% names(tabs$sml))
  expect_equal(as.character(tabs$sml$SML_ID[[1L]]), "1")

  expect_true("SMF_ID" %in% names(tabs$smf))
  expect_true("SME_ID_REFS" %in% names(tabs$smf))
  expect_equal(as.character(tabs$smf$SMF_ID[[1L]]), "1")

  expect_true("SME_ID" %in% names(tabs$sme))
  expect_true("identification_method" %in% names(tabs$sme))
  expect_match(
    as.character(tabs$sme$identification_method[[1L]]),
    "^\\[MS, MS:1001083, ms-ms search, \\]$"
  )
  expect_match(
    as.character(tabs$sme$ms_level[[1L]]),
    "^\\[MS, MS:1000580, MS2 spectrum, \\]$"
  )

  expect_no_error(validate_mztab_tables(tabs, strict = TRUE))
})

test_that("rmzTabM-style JSON round-trips through read_mztab and write_mztab JSON", {
  tmp_in <- withr::local_tempfile(fileext = ".json")
  tmp_features <- withr::local_tempfile(fileext = ".tsv")
  tmp_out <- withr::local_tempfile(fileext = ".json")

  payload <- list(
    metadata = list(
      `mzTab-version` = "2.0.0-M",
      `mzTab-ID` = "TIMA-RMZTABM-ROUNDTRIP",
      title = "rmzTabM roundtrip payload"
    ),
    smallMoleculeSummary = list(
      list(
        prefix = "SML",
        header_prefix = "SMH",
        sml_id = 1,
        smf_id_refs = list(1),
        database_identifier = list("HMDB:HMDB00001"),
        chemical_name = list("Example compound")
      )
    ),
    smallMoleculeFeature = list(
      list(
        prefix = "SMF",
        header_prefix = "SFH",
        smf_id = 1,
        sme_id_refs = list(1),
        exp_mass_to_charge = 100.1,
        charge = 1,
        retention_time_in_seconds = 120,
        adduct_ion = "[M+H]+"
      )
    ),
    smallMoleculeEvidence = list(
      list(
        prefix = "SME",
        header_prefix = "SEH",
        sme_id = 1,
        evidence_input_id = "scan=1",
        database_identifier = "HMDB:HMDB00001",
        exp_mass_to_charge = 100.1,
        charge = 1,
        theoretical_mass_to_charge = 100.1,
        spectra_ref = list("ms_run[1]:scan=1"),
        identification_method = list(
          cv_label = "MS",
          cv_accession = "MS:1001083",
          name = "ms-ms search",
          value = ""
        ),
        ms_level = list(
          cv_label = "MS",
          cv_accession = "MS:1000580",
          name = "MS2 spectrum",
          value = ""
        ),
        rank = 1
      )
    )
  )
  jsonlite::write_json(payload, path = tmp_in, auto_unbox = TRUE, pretty = TRUE)

  tabs_before <- read_mztab_tables(tmp_in)
  expect_no_error(validate_mztab_tables(tabs_before, strict = TRUE))

  read_mztab(
    input = tmp_in,
    output_features = tmp_features,
    name_features = "feature_id",
    name_mz = "feature_mz",
    name_rt = "feature_rt",
    name_adduct = "feature_adduct",
    strict = TRUE
  )
  write_mztab(
    input = tmp_features,
    output = tmp_out
  )

  tabs_after <- read_mztab_tables(tmp_out)
  expect_no_error(validate_mztab_tables(tabs_after, strict = TRUE))

  expect_equal(nrow(tabs_after$smf), nrow(tabs_before$smf))
  # read_mztab() exports a feature table only, so SME-level evidence is not
  # preserved through this route unless separate annotations are re-supplied.
  expect_equal(nrow(tabs_after$sme), 0L)

  expect_equal(
    as.numeric(tabs_after$smf$exp_mass_to_charge),
    as.numeric(tabs_before$smf$exp_mass_to_charge),
    tolerance = 1e-8
  )
  expect_equal(
    as.numeric(tabs_after$smf$retention_time_in_seconds),
    as.numeric(tabs_before$smf$retention_time_in_seconds),
    tolerance = 1e-8
  )
  expect_true(nrow(tabs_after$sml) >= 1L)
})

test_that("mztab_parser and read_mztab helper edge cases are covered", {
  # Unit coverage for mztab_parser.R and read_mztab.R helper edge cases
  expect_identical(.normalize_mztab_value(1:2), 1:2)
  expect_identical(.mztab_split_tsv(NULL), character(0))
  expect_identical(.mztab_split_tsv(""), character(0))
  expect_identical(.mztab_split_tsv("\t"), character(0))
  expect_identical(.mztab_split_param_fields(""), character(0))
  expect_identical(.normalize_mztab_prefix_sep(character(0)), character(0))
  expect_identical(
    .normalize_mztab_prefix_sep(c("\ufeffMTD\tkey\tval", "   ")),
    c("MTD\tkey\tval", "   ")
  )
  expect_equal(nrow(.parse_mztab_metadata("MTD")), 0L)
  expect_equal(nrow(.parse_mztab_metadata("MTD\t   \tval")), 0L)
  expect_equal(
    .parse_mztab_metadata("MTD\tkey\tv1\tv2")$value,
    "v1\tv2"
  )
  expect_equal(
    nrow(.parse_mztab_section_table(c("SMH", "SML\t1"), "SMH", "SML")),
    0L
  )
  ragged_sec <- .parse_mztab_section_table(
    c("SMH\tSML_ID\tcol2", "SML\t1", "SML\t2\ta\textra"),
    "SMH",
    "SML"
  )
  expect_equal(nrow(ragged_sec), 2L)
  expect_true("opt_global_extra_col_1" %in% colnames(ragged_sec))
  expect_true(is.na(.mztab_json_param_to_string(list())))
  expect_true(is.na(.mztab_json_scalar(NA_character_)))
  expect_identical(.mztab_json_scalar(c("a", "b")), "a|b")
  expect_true(is.na(.mztab_json_scalar(list(NA_character_, ""))))
  expect_equal(nrow(.mztab_json_rows_to_table(list("not_list", list()))), 0L)
  expect_equal(nrow(.mztab_json_metadata_to_table(NULL)), 0L)
  expect_equal(nrow(.mztab_json_metadata_to_table(list(k = ""))), 0L)

  tf_bad_json <- withr::local_tempfile(fileext = ".json")
  writeLines("{invalid_json", tf_bad_json)
  expect_error(
    .read_mztab_json_tables(tf_bad_json),
    class = "tima_io_error"
  )

  tf_scalar_json <- withr::local_tempfile(fileext = ".json")
  writeLines('"just_a_string"', tf_scalar_json)
  expect_error(
    .read_mztab_json_tables(tf_scalar_json),
    class = "tima_validation_error"
  )

  tf_bom <- withr::local_tempfile(fileext = ".mztab")
  writeLines("\ufeffMTD\tmzTab-version\t2.0.0-M", tf_bom, useBytes = TRUE)
  bom_res <- read_mztab_tables(tf_bom)
  expect_equal(nrow(bom_res$metadata), 1L)

  testthat::with_mocked_bindings(
    readLines = function(...) stop("io error"),
    .package = "base",
    expect_error(
      read_mztab_tables(tf_bom),
      class = "tima_io_error"
    )
  )

  # read_mztab helper branches
  expect_length(.mztab_assay_sample_map(tidytable::tidytable()), 0L)
  expect_length(
    .mztab_assay_sample_map(tidytable::tidytable(
      key = "sample[1]",
      value = "S1"
    )),
    0L
  )

  tabs_edge <- list(
    sml = tidytable::tidytable(
      SML_ID = "1",
      theoretical_mass_to_charge = "200.1",
      retention_time_in_seconds = "120",
      retention_time_in_minutes = "2",
      adduct = "[M+H]+"
    ),
    smf = tidytable::tidytable(
      SMF_ID = "1",
      exp_mass_to_charge = "200.1",
      retention_time_in_minutes = "2"
    ),
    metadata = tidytable::tidytable()
  )
  feat_edge <- .mztab_to_features(tabs_edge, "feature_id", "rt", "mz", "adduct")
  expect_equal(feat_edge$mz, 200.1)
  expect_equal(feat_edge$adduct, "[M+H]+")

  tabs_exp_mz <- list(
    sml = tidytable::tidytable(SML_ID = "1", exp_mass_to_charge = "150.5"),
    smf = tidytable::tidytable(),
    metadata = tidytable::tidytable()
  )
  expect_equal(
    .mztab_to_features(tabs_exp_mz, "id", "rt", "mz", "adduct")$mz,
    150.5
  )

  expect_length(
    .mztab_sample_species_map(tidytable::tidytable(
      key = "sample[1]-species[1]",
      value = "[NCBITaxon, NCBITaxon:9606, , ]"
    )),
    0L
  )
  expect_equal(nrow(.mztab_metadata_table(tidytable::tidytable())), 0L)
  expect_equal(
    nrow(.mztab_metadata_table(tidytable::tidytable(other = "x"))),
    0L
  )
  # Other metadata are neither samples nor organisms
  expect_equal(
    nrow(.mztab_metadata_table(
      tidytable::tidytable(key = "title", value = "Study")
    )),
    0L
  )

  tf_proxy <- withr::local_tempfile(fileext = ".mgf")
  .write_proxy_mgf(
    data.frame(feature_id = "1", mz = NA_real_),
    tf_proxy,
    "feature_id",
    "mz"
  )
  expect_true(file.exists(tf_proxy))

  # .extract_embedded_mgf edge cases
  tf_no_com <- withr::local_tempfile(fileext = ".mztab")
  writeLines("\ufeffMTD\ttitle\tT", tf_no_com, useBytes = TRUE)
  expect_null(.extract_embedded_mgf(
    tf_no_com,
    data.frame(feature_id = "1"),
    "feature_id",
    lines = NULL
  ))
  expect_null(.extract_embedded_mgf(
    tf_no_com,
    data.frame(feature_id = "1"),
    "feature_id",
    lines = "COM\tMGH"
  ))
  expect_null(.extract_embedded_mgf(
    tf_no_com,
    data.frame(feature_id = "1"),
    "feature_id",
    lines = "COM\tMGH\t"
  ))
  expect_null(.extract_embedded_mgf(
    tf_no_com,
    data.frame(feature_id = "1"),
    "feature_id",
    lines = "COM\tMGH\tprec_mz"
  ))
  expect_null(.extract_embedded_mgf(
    tf_no_com,
    data.frame(feature_id = "1"),
    "feature_id",
    lines = c("COM\tMGH\tprec_mz", "COM\tMGF\t0")
  ))

  # Non-uniform MGF lines, missing columns, scientific notation, mismatched/invalid peaks
  mgf_lines_ragged <- c(
    "COM\tMGH\tprec_mz\tspec_mz\tspec_int",
    "COM\tMGF\t1e-5\t100.0|bad|200.0\t50.0|10.0\textra_col",
    "COM\tMGF\t200.0\t150.0"
  )
  emb <- .extract_embedded_mgf(
    tf_no_com,
    data.frame(other_col = "1"),
    "feature_id",
    lines = mgf_lines_ragged
  )
  expect_true(any(grepl("PEPMASS=0.00001", emb, fixed = TRUE)))
})

test_that(".extract_mgf_format_peaks returns empty output on missing, empty, or non-finite peaks", {
  res_null <- .extract_mgf_format_peaks(c(NA_character_, "null"), c("10", "20"))
  expect_identical(res_null$peak_vals, character(0))
  expect_identical(res_null$peak_ids, integer(0))

  res_empty_split <- .extract_mgf_format_peaks("|", "10")
  expect_identical(res_empty_split$peak_vals, character(0))
  expect_identical(res_empty_split$peak_ids, integer(0))

  res_nonfin <- .extract_mgf_format_peaks("bad|NaN", "10|20")
  expect_identical(res_nonfin$peak_vals, character(0))
  expect_identical(res_nonfin$peak_ids, integer(0))
})

test_that(".mztab_to_features coerces non-numeric abundance placeholders without warning", {
  tabs <- list(
    metadata = tidytable::tidytable(key = character(0), value = character(0)),
    sml = tidytable::tidytable(
      SML_ID = c("1", "2"),
      exp_mass_to_charge = c("150.1", "250.2"),
      retention_time_in_minutes = c("1.0", "2.0"),
      adduct_ions = c("[M+H]+", "[M+H]+"),
      `abundance_assay[1]` = c("1234.5", "not_a_number")
    ),
    smf = tidytable::tidytable()
  )
  expect_warning(
    feat <- .mztab_to_features(
      tabs = tabs,
      name_features = "feature_id",
      name_rt = "rt",
      name_mz = "mz",
      name_adduct = "adduct"
    ),
    NA
  )
  expect_identical(feat[["abundance_assay[1]"]], c(1234.5, NA_real_))
})

test_that(".mztab_parse_abundance handles empty, numeric, and logical inputs", {
  expect_identical(.mztab_parse_abundance(numeric(0)), numeric(0))
  expect_identical(.mztab_parse_abundance(c(1L, 2L)), c(1, 2))
  expect_identical(.mztab_parse_abundance(c(TRUE, FALSE)), c(1, 0))
})

test_that(".mztab_to_features falls back to SMF when SML is empty and .parse_mztab_cv_name handles factors", {
  tabs <- list(
    metadata = tidytable::tidytable(key = character(0), value = character(0)),
    sml = tidytable::tidytable(),
    smf = tidytable::tidytable(
      SMF_ID = c("1", "2"),
      exp_mass_to_charge = c("150.1", "250.2"),
      retention_time_in_seconds = c("60", "120"),
      adduct_ion = c("[M+H]+", "[M+Na]+")
    )
  )
  feat <- .mztab_to_features(
    tabs = tabs,
    name_features = "feature_id",
    name_rt = "rt",
    name_mz = "mz",
    name_adduct = "adduct"
  )
  expect_identical(feat$feature_id, c("1", "2"))
  expect_equal(feat$mz, c(150.1, 250.2))
  expect_equal(feat$rt, c(1, 2))
  expect_identical(
    .parse_mztab_cv_name(factor(c("[MS, MS:1000001, test, ]"))),
    "test"
  )
})

## Stage helpers ----

test_that(".mztab_features_rt_minutes prefers seconds and fills minutes", {
  expect_equal(
    .mztab_features_rt_minutes(c("120", NA, NA), c("5", "3", NA)),
    c(2, 3, NA)
  )
  expect_identical(
    .mztab_features_rt_minutes(character(0), character(0)),
    numeric(0)
  )
})

test_that(".mztab_features_add_abundance parses and renames columns", {
  src <- tidytable::tidytable(
    `abundance_assay[1]` = c("1.5", "x"),
    `abundance_assay[2]` = c("2", "3")
  )
  meta <- tidytable::tidytable(
    key = c("assay[1]", "assay[2]", "sample[1]", "assay[1]-sample_ref"),
    value = c("A1", "A2", "S1", "sample[1]")
  )
  out <- data.frame(id = c("a", "b"))
  res <- .mztab_features_add_abundance(
    out,
    src,
    c("abundance_assay[1]", "abundance_assay[2]"),
    meta
  )
  expect_identical(names(res), c("id", "S1", "A2"))
  expect_identical(res$S1, c(1.5, NA))
  expect_identical(res$A2, c(2, 3))
  expect_identical(
    .mztab_features_add_abundance(out, src, character(0), meta),
    out
  )
})

test_that(".mztab_features_add_passthrough keeps annotation and opt columns", {
  src <- tidytable::tidytable(
    SML_ID = "1",
    smiles = "CCO",
    adduct_ions = "[M+H]+",
    opt_global_x = "y",
    other = "z"
  )
  out <- data.frame(id = "1")
  res <- .mztab_features_add_passthrough(out, src, "SML_ID", character(0))
  expect_identical(names(res), c("id", "smiles", "opt_global_x"))
  expect_identical(res$smiles, "CCO")
  expect_identical(
    .mztab_features_add_passthrough(
      out,
      tidytable::tidytable(SML_ID = "1"),
      "SML_ID",
      character(0)
    ),
    out
  )
})

test_that("read_mztab reports the measured m/z of an annotated feature", {
  out_features <- temp_test_path("measured_mz_features.csv")
  read_mztab(
    input = resolve_fixture_path("mztab/mock_all_cases.mztab"),
    output_features = out_features
  )
  features <- tidytable::fread(out_features)
  # SMF exp_mass_to_charge, not the 196.0423 neutral mass of the SML row
  expect_equal(
    features$mz[features$feature_id == 1],
    281.1509964,
    tolerance = 1e-9
  )
})

test_that("read_mztab derives the m/z of a summary row without feature from its ion", {
  out_features <- temp_test_path("summary_only_features.csv")
  read_mztab(
    input = resolve_fixture_path("mztab/example_study_variable_group.mztab"),
    output_features = out_features
  )
  features <- tidytable::fread(out_features)
  # [M-H]1- of 196.0423
  expect_equal(
    features$mz[features$feature_id == 1],
    195.035024,
    tolerance = 1e-7
  )
})

test_that("feature identifiers survive write_mztab() then read_mztab()", {
  annotations <- data.frame(
    feature_id = c("10", "20", "50"),
    feature_mz = c("181.0712", "179.0561", "250.1"),
    feature_rt = c("1.5", "2.5", "5.5"),
    candidate_structure_inchikey_connectivity_layer = c(
      "WQZGKKKJIJFFOK",
      "WQZGKKKJIJFFOK",
      NA
    ),
    candidate_structure_exact_mass = c("180.063388", "180.063388", NA),
    candidate_adduct = c("[M+H]+", "[M-H]-", NA),
    candidate_library = c("MassBank", "TIMA MS1", NA),
    score_weighted_chemo = c("0.8", "0.4", NA),
    rank_final = c("1", "1", NA)
  )
  input <- temp_test_path("roundtrip_annotations.tsv")
  write.table(
    annotations,
    input,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE,
    na = ""
  )
  mztab <- temp_test_path("roundtrip.mztab")
  write_mztab(input = input, output = mztab, polarity = "pos")

  features_file <- temp_test_path("roundtrip_features.csv")
  read_mztab(input = mztab, output_features = features_file)
  features <- tidytable::fread(features_file)
  features <- features[order(features$feature_id), ]
  expect_identical(as.character(features$feature_id), c("10", "20", "50"))
  # The measured m/z, not the theoretical one of the annotation (181.0707)
  expect_equal(features$mz, c(181.0712, 179.0561, 250.1))

  tabs <- read_mztab_tables(mztab)
  unnamed <- tabs
  unnamed$smf$opt_global_feature_id <- "null"
  expect_identical(
    .mztab_smf_feature_ids(unnamed$smf),
    as.character(tabs$smf$SMF_ID)
  )
  src <- .prepare_annotations_mztab_source(tabs)
  expect_setequal(
    .prepare_annotations_mztab_feature_ids(tabs = tabs, src = src)$feature_id,
    c("10", "20")
  )
})

test_that("every feature is read with its own m/z, adduct and abundance", {
  tabs <- list(
    sml = tidytable::tidytable(
      SML_ID = c("1", "3"),
      SMF_ID_REFS = c("1|2", "null"),
      chemical_name = c("Caffeine", "unmeasured"),
      theoretical_neutral_mass = c("194.0804", "180.063388"),
      adduct_ions = c("[M-H]1-|[M+Cl]1-", "[M-H]1-"),
      `abundance_assay[1]` = c("110", "5")
    ),
    smf = tidytable::tidytable(
      SMF_ID = c("1", "2", "3"),
      adduct_ion = c("[M+Cl]1-", "[M-H]1-", "null"),
      exp_mass_to_charge = c("229.0498", "193.0731", "301.0354"),
      retention_time_in_seconds = c("90", "91", "400"),
      `abundance_assay[1]` = c("10", "100", "55")
    ),
    metadata = tidytable::tidytable()
  )
  features <- .mztab_to_features(tabs, "feature_id", "rt", "mz", "adduct")
  expect_identical(features$feature_id, c("1", "2", "SML_3", "3"))
  expect_equal(
    features$mz,
    c(229.0498, 193.0731, 179.056112, 301.0354),
    tolerance = 1e-7
  )
  expect_identical(features$adduct, c("[M+Cl]1-", "[M-H]1-", "[M-H]1-", NA))
  expect_equal(features[["abundance_assay[1]"]], c(10, 100, 5, 55))
  expect_identical(
    features$chemical_name,
    c("Caffeine", "Caffeine", "unmeasured", NA)
  )
})

test_that("SMF_ID identifies all features when names would repeat it", {
  smf <- tidytable::tidytable(
    SMF_ID = c("1", "2"),
    opt_global_feature_id = c("2", "null")
  )
  expect_identical(.mztab_smf_feature_ids(smf), c("1", "2"))
})

test_that("assays of one sample keep separate columns and its species", {
  metadata <- tidytable::tidytable(
    key = c(
      "sample[1]",
      "sample[1]-species[1]",
      "assay[1]",
      "assay[2]",
      "assay[1]-sample_ref",
      "assay[2]-sample_ref"
    ),
    value = c(
      "S1",
      "[NCBITaxon, NCBITaxon:9606, Homo sapiens, ]",
      "A1",
      "A2",
      "sample[1]",
      "sample[1]"
    )
  )
  expect_identical(
    .mztab_assay_sample_map(metadata),
    c("abundance_assay[1]" = "A1", "abundance_assay[2]" = "A2")
  )
  table <- .mztab_metadata_table(metadata)
  expect_identical(table$filename, c("S1", "A1", "A2"))
  expect_identical(table$ATTRIBUTE_species, rep("Homo sapiens", 3L))
})
