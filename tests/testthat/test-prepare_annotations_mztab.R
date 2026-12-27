# Test Suite: prepare_annotations_mztab ----

library(testthat)

.create_mztab_lookup_fixtures <- function(dir) {
  stereo <- file.path(dir, "stereo.tsv")
  met <- file.path(dir, "met.tsv")
  cla <- file.path(dir, "cla.tsv")
  npc <- file.path(dir, "npc.tsv")

  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_connectivity_layer = "RYYVLZVUVIJVGH",
      structure_inchikey = "RYYVLZVUVIJVGH-UHFFFAOYSA-N",
      structure_smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
      structure_smiles_no_stereo = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C"
    ),
    stereo,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_connectivity_layer = "RYYVLZVUVIJVGH",
      structure_inchikey = "RYYVLZVUVIJVGH-UHFFFAOYSA-N",
      structure_smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
      structure_name = "Caffeine",
      structure_molecular_formula = "C8H10N4O2",
      structure_exact_mass = 194.0804,
      structure_xlogp = -0.07
    ),
    met,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_connectivity_layer = "RYYVLZVUVIJVGH",
      structure_inchikey = "RYYVLZVUVIJVGH-UHFFFAOYSA-N",
      structure_smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
      structure_tax_cla_chemontid = "CHEMONTID:0000001",
      structure_tax_cla_01kin = "Organic compounds",
      structure_tax_cla_02sup = "Organoheterocyclic compounds",
      structure_tax_cla_03cla = "Imidazopyrimidines",
      structure_tax_cla_04dirpar = "Xanthines"
    ),
    cla,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
      structure_tax_npc_01pat = "Alkaloids",
      structure_tax_npc_02sup = "Pseudoalkaloids",
      structure_tax_npc_03cla = "Purine alkaloids"
    ),
    npc,
    sep = "\t"
  )
  list(stereo = stereo, met = met, cla = cla, npc = npc)
}

test_that("prepare_annotations_mztab exports empty annotations when input is NULL, NA, empty, or missing", {
  tmp_dir <- withr::local_tempdir()
  fx <- .create_mztab_lookup_fixtures(tmp_dir)

  for (bad_in in list(
    NULL,
    NA,
    NA_character_,
    "",
    character(0L),
    file.path(tmp_dir, "missing.mztab")
  )) {
    out_file <- tempfile(tmpdir = tmp_dir, fileext = ".tsv")
    res <- prepare_annotations_mztab(
      input = bad_in,
      output = out_file,
      str_stereo = fx$stereo,
      str_met = fx$met,
      str_tax_cla = fx$cla,
      str_tax_npc = fx$npc
    )
    expect_identical(res, out_file)
    expect_true(file.exists(out_file))
    tbl <- tidytable::fread(out_file)
    expect_identical(nrow(tbl), 1L)
    expect_true(all(is.na(tbl$feature_id)))
  }
})

test_that("prepare_annotations_mztab maps pipe-separated SME_ID_REFS, handles fallback IDs, and supports SMF-only tables", {
  tmp_dir <- withr::local_tempdir()
  fx <- .create_mztab_lookup_fixtures(tmp_dir)
  dummy_in <- file.path(tmp_dir, "dummy.mztab")
  writeLines("MTD\tmzTab-version\t2.0.0-M", dummy_in)

  # 1. Pipe-separated SME_ID_REFS + unmapped SME row falling back to evidence_input_id
  local_mocked_bindings(
    read_mztab_tables = function(input) {
      list(
        metadata = tidytable::tidytable(),
        sml = tidytable::tidytable(
          SML_ID = c("10", "20"),
          SME_ID_REFS = c("1|2", "null")
        ),
        smf = tidytable::tidytable(),
        sme = tidytable::tidytable(
          SME_ID = c("1", "2", "3", "4"),
          evidence_input_id = c("E1", "E2", "fallback_feat", "null"),
          identification_method = c(
            "[, , GNPS spectral library matching, ]",
            "[, , exact mass database search, ]",
            "",
            NA_character_
          ),
          `id_confidence_measure[4]` = c("0.92", "0.80", "0.75", "bad"),
          chemical_name = rep("Caffeine", 4L),
          smiles = rep("CN1C=NC2=C1C(=O)N(C(=O)N2C)C", 4L),
          database_identifier = rep("RYYVLZVUVIJVGH", 4L),
          chemical_formula = rep("C8H10N4O2", 4L),
          theoretical_neutral_mass = rep("194.0804", 4L),
          adduct_ion = rep("[M+H]+", 4L),
          rank = c("1", "1", "2", "3")
        )
      )
    },
    validate_mztab_tables = function(tabs, strict = FALSE) invisible(TRUE)
  )

  out_sme <- file.path(tmp_dir, "out_sme.tsv")
  prepare_annotations_mztab(
    input = dummy_in,
    output = out_sme,
    str_stereo = fx$stereo,
    str_met = fx$met,
    str_tax_cla = fx$cla,
    str_tax_npc = fx$npc
  )
  tbl_sme <- tidytable::fread(out_sme)
  expect_true(all(
    c("10", "fallback_feat") %in% as.character(tbl_sme$feature_id)
  ))

  # 2. All SME_ID_REFS null/empty -> length(refs_flat) == 0L branch
  local_mocked_bindings(
    read_mztab_tables = function(input) {
      list(
        metadata = tidytable::tidytable(),
        sml = tidytable::tidytable(
          SML_ID = "10",
          SME_ID_REFS = "null"
        ),
        smf = tidytable::tidytable(),
        sme = tidytable::tidytable(
          SME_ID = "1",
          evidence_input_id = "F_FALLBACK",
          identification_method = "gnps",
          best_id_confidence_value = "0.88",
          smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
          database_identifier = "RYYVLZVUVIJVGH"
        )
      )
    },
    validate_mztab_tables = function(tabs, strict = FALSE) invisible(TRUE)
  )
  out_null_refs <- file.path(tmp_dir, "out_null_refs.tsv")
  prepare_annotations_mztab(
    input = dummy_in,
    output = out_null_refs,
    str_stereo = fx$stereo,
    str_met = fx$met,
    str_tax_cla = fx$cla,
    str_tax_npc = fx$npc
  )
  tbl_null_refs <- tidytable::fread(out_null_refs)
  expect_identical(as.character(tbl_null_refs$feature_id), "F_FALLBACK")

  # 3. SMF-only table when SME and SML are empty (id_col = "SMF_ID")
  local_mocked_bindings(
    read_mztab_tables = function(input) {
      list(
        metadata = tidytable::tidytable(),
        sml = tidytable::tidytable(),
        sme = tidytable::tidytable(),
        smf = tidytable::tidytable(
          SMF_ID = "SMF_42",
          smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
          database_identifier = "RYYVLZVUVIJVGH",
          exp_mass_to_charge = "195.0877",
          adduct_ion = "[M+H]+"
        )
      )
    },
    validate_mztab_tables = function(tabs, strict = FALSE) invisible(TRUE)
  )
  out_smf <- file.path(tmp_dir, "out_smf.tsv")
  prepare_annotations_mztab(
    input = dummy_in,
    output = out_smf,
    str_stereo = fx$stereo,
    str_met = fx$met,
    str_tax_cla = fx$cla,
    str_tax_npc = fx$npc
  )
  tbl_smf <- tidytable::fread(out_smf)
  expect_identical(as.character(tbl_smf$feature_id), "SMF_42")
})

test_that(".mztab_inchikey_connectivity keeps only InChIKey identifiers", {
  expect_identical(
    .mztab_inchikey_connectivity(c(
      "RYYVLZVUVIJVGH",
      "RYYVLZVUVIJVGH-UHFFFAOYSA-N",
      "IK:RYYVLZVUVIJVGH",
      "chebi:15377",
      NA
    )),
    c("RYYVLZVUVIJVGH", "RYYVLZVUVIJVGH", "RYYVLZVUVIJVGH", NA, NA)
  )
})

test_that("prepare_annotations_mztab handles non-piped SMF_ID_REFS and null-only SMF_ID_REFS fallbacks", {
  tmp_dir <- withr::local_tempdir()
  fx <- .create_mztab_lookup_fixtures(tmp_dir)
  dummy_in <- file.path(tmp_dir, "dummy2.mztab")
  writeLines("MTD\tmzTab-version\t2.0.0-M", dummy_in)

  local_mocked_bindings(
    read_mztab_tables = function(input) {
      list(
        metadata = tidytable::tidytable(),
        sml = tidytable::tidytable(
          SML_ID = c("10", "20"),
          SMF_ID_REFS = c("1", "2")
        ),
        smf = tidytable::tidytable(),
        sme = tidytable::tidytable(
          SME_ID = c("1", "2"),
          evidence_input_id = c("1", "2"),
          identification_method = rep("[, , TIMA, ]", 2L),
          `id_confidence_measure[4]` = c("0.9", "0.8"),
          chemical_name = rep("Caffeine", 2L),
          smiles = rep("CN1C=NC2=C1C(=O)N(C(=O)N2C)C", 2L),
          database_identifier = rep("RYYVLZVUVIJVGH", 2L),
          chemical_formula = rep("C8H10N4O2", 2L),
          theoretical_neutral_mass = rep("194.0804", 2L),
          adduct_ion = rep("[M+H]+", 2L),
          rank = c("1", "1")
        )
      )
    },
    validate_mztab_tables = function(tabs, strict = FALSE) invisible(TRUE)
  )
  out_nopipe <- file.path(tmp_dir, "out_nopipe.tsv")
  prepare_annotations_mztab(
    input = dummy_in,
    output = out_nopipe,
    str_stereo = fx$stereo,
    str_met = fx$met,
    str_tax_cla = fx$cla,
    str_tax_npc = fx$npc
  )
  tbl_nopipe <- tidytable::fread(out_nopipe)
  expect_identical(as.character(tbl_nopipe$feature_id), c("10", "20"))

  local_mocked_bindings(
    read_mztab_tables = function(input) {
      list(
        metadata = tidytable::tidytable(),
        sml = tidytable::tidytable(
          SML_ID = "10",
          SMF_ID_REFS = "null"
        ),
        smf = tidytable::tidytable(),
        sme = tidytable::tidytable(
          SME_ID = c("1", "2"),
          evidence_input_id = c("E1", "null"),
          identification_method = rep("[, , TIMA, ]", 2L),
          `id_confidence_measure[4]` = c("0.9", "0.8"),
          chemical_name = rep("Caffeine", 2L),
          smiles = rep("CN1C=NC2=C1C(=O)N(C(=O)N2C)C", 2L),
          database_identifier = rep("RYYVLZVUVIJVGH", 2L),
          chemical_formula = rep("C8H10N4O2", 2L),
          theoretical_neutral_mass = rep("194.0804", 2L),
          adduct_ion = rep("[M+H]+", 2L),
          rank = c("1", "1")
        )
      )
    },
    validate_mztab_tables = function(tabs, strict = FALSE) invisible(TRUE)
  )
  out_null <- file.path(tmp_dir, "out_null.tsv")
  prepare_annotations_mztab(
    input = dummy_in,
    output = out_null,
    str_stereo = fx$stereo,
    str_met = fx$met,
    str_tax_cla = fx$cla,
    str_tax_npc = fx$npc
  )
  tbl_null <- tidytable::fread(out_null)
  expect_true("E1" %in% as.character(tbl_null$feature_id))
})

test_that("prepare_annotations_mztab prepares real mzTab-M fixtures", {
  tmp_dir <- withr::local_tempdir()
  fx <- .create_mztab_lookup_fixtures(tmp_dir)

  for (fixture in c(
    "score_split.mztab",
    "masster_minimal_embedded.mztab",
    "masster_id_title_format.mztab",
    "manual_null_null_lipidomics.mztab",
    "example_study_variable_group.mztab"
  )) {
    out_file <- file.path(tmp_dir, sub("[.]mztab$", ".tsv", fixture))
    res <- prepare_annotations_mztab(
      input = test_path("fixtures", "mztab", fixture),
      output = out_file,
      str_stereo = fx$stereo,
      str_met = fx$met,
      str_tax_cla = fx$cla,
      str_tax_npc = fx$npc
    )
    expect_identical(res, out_file)
    expect_true(file.exists(out_file))
  }
})

## Stage helpers ----

test_that(".prepare_annotations_mztab_source prefers SME, then SML, then SMF", {
  sme <- tidytable::tidytable(SME_ID = "1")
  sml <- tidytable::tidytable(SML_ID = "10")
  smf <- tidytable::tidytable(SMF_ID = "100")
  empty <- tidytable::tidytable()
  expect_identical(
    .prepare_annotations_mztab_source(list(sme = sme, sml = sml, smf = smf)),
    sme
  )
  expect_identical(
    .prepare_annotations_mztab_source(list(sme = empty, sml = sml, smf = smf)),
    sml
  )
  expect_identical(
    .prepare_annotations_mztab_source(
      list(sme = empty, sml = empty, smf = smf)
    ),
    smf
  )
})

test_that(".prepare_annotations_mztab_feature_ids picks the id column and ref mapping", {
  empty <- tidytable::tidytable()
  # SML source uses SML_ID directly
  sml <- tidytable::tidytable(SML_ID = c(1L, 2L), SME_ID_REFS = c("1", "2"))
  expect_identical(
    .prepare_annotations_mztab_feature_ids(
      tabs = list(sme = empty, sml = sml, smf = empty),
      src = sml
    )$feature_id,
    c("1", "2")
  )
  # SME source mapped via SME_ID_REFS on SME_ID
  sme <- tidytable::tidytable(
    SME_ID = c("1", "2"),
    evidence_input_id = c("E1", "E2")
  )
  expect_identical(
    .prepare_annotations_mztab_feature_ids(
      tabs = list(sme = sme, sml = sml, smf = empty),
      src = sme
    )$feature_id,
    c("1", "2")
  )
  # SME source mapped via SMF_ID_REFS on evidence_input_id
  sml_smf <- tidytable::tidytable(SML_ID = "10", SMF_ID_REFS = "E2")
  expect_identical(
    .prepare_annotations_mztab_feature_ids(
      tabs = list(sme = sme, sml = sml_smf, smf = empty),
      src = sme
    )$feature_id,
    c("E1", "10")
  )
  # No SML section: evidence_input_id as is
  expect_identical(
    .prepare_annotations_mztab_feature_ids(
      tabs = list(sme = sme, sml = empty, smf = empty),
      src = sme
    )$feature_id,
    c("E1", "E2")
  )
  # SML present but lacking SME_ID_REFS and SMF_ID_REFS: fall back to evidence_input_id
  sml_no_refs <- tidytable::tidytable(SML_ID = "10")
  expect_identical(
    .prepare_annotations_mztab_feature_ids(
      tabs = list(sme = sme, sml = sml_no_refs, smf = empty),
      src = sme
    )$feature_id,
    c("E1", "E2")
  )
  # SMF-only source
  smf <- tidytable::tidytable(SMF_ID = 7L)
  expect_identical(
    .prepare_annotations_mztab_feature_ids(
      tabs = list(sme = empty, sml = empty, smf = smf),
      src = smf
    )$feature_id,
    "7"
  )
})

test_that("only a declared spectral similarity is read as one", {
  similarity <- function(src, ...) {
    measures <- c(...)
    .prepare_annotations_mztab_similarity(
      src = src,
      metadata = tidytable::tidytable(
        key = as.character(names(measures)),
        value = as.character(measures)
      )
    )
  }
  src <- tidytable::tidytable(
    `id_confidence_measure[2]` = c("0.9", "85", "bad", "Inf"),
    `id_confidence_measure[4]` = c("0.7", "0.1", "0.2", "0.3")
  )
  expect_identical(
    similarity(
      src,
      "id_confidence_measure[2]" = "[, , cosine score, ]",
      "id_confidence_measure[4]" = "[, , mass error in ppm, ]"
    ),
    c(0.9, NA, NA, NA)
  )
  expect_identical(similarity(src), rep(NA_real_, 4L))

  summary <- tidytable::tidytable(
    best_id_confidence_measure = c(
      "[, , TIMA combined annotation score, ]",
      "[, , TIMA spectral similarity score, ]"
    ),
    best_id_confidence_value = c("0.35", "0.91")
  )
  expect_identical(similarity(summary), c(NA, 0.91))
})

test_that("evidence goes to the features that refer to it", {
  tabs <- list(
    sml = tidytable::tidytable(SML_ID = "1", SMF_ID_REFS = "1|2"),
    smf = tidytable::tidytable(
      SMF_ID = c("1", "2", "3"),
      SME_ID_REFS = c("8", "7", "7")
    ),
    sme = tidytable::tidytable(
      SME_ID = c("7", "8", "9"),
      evidence_input_id = c("1", "ms_run[1]:229.05", "null")
    )
  )
  map <- .prepare_annotations_mztab_feature_ids(tabs, tabs$sme)
  expect_identical(map$row, c(1L, 1L, 2L, 3L))
  expect_identical(map$feature_id, c("2", "3", "1", NA))
})

test_that(".prepare_annotations_mztab_candidates maps source columns", {
  src <- tidytable::tidytable(
    identification_method = c("[, , exact mass database search, ]", ""),
    candidate_score_similarity = c("null", "0.6"),
    chemical_name = c("Caffeine", "X"),
    database_identifier = c("RYYVLZVUVIJVGH-UHFFFAOYSA-N", "chebi:1"),
    theoretical_neutral_mass = c("194.08", "null"),
    rank = c("1", "2")
  )
  ann <- .prepare_annotations_mztab_candidates(
    src = src,
    mapped = c("f1", "f2"),
    metadata = tidytable::tidytable()
  )
  expect_identical(ann$feature_id, c("f1", "f2"))
  expect_identical(
    ann$candidate_library,
    c("[, , exact mass database search, ]", "mztab")
  )
  expect_identical(ann$candidate_structure_name, c("Caffeine", "X"))
  expect_identical(
    ann$candidate_structure_inchikey_connectivity_layer,
    c("RYYVLZVUVIJVGH", NA)
  )
  expect_identical(ann$candidate_structure_exact_mass, c(194.08, NA))
  expect_identical(ann$candidate_score_similarity, c(NA, 0.6))
  expect_identical(
    ann$candidate_structure_smiles_no_stereo,
    c(NA_character_, NA)
  )
  expect_identical(ann$rank_final, c("1", "2"))
  expect_identical(ncol(ann), 22L)

  empty <- .prepare_annotations_mztab_candidates(
    src = tidytable::tidytable(SMF_ID = character(0L)),
    mapped = character(0L),
    metadata = tidytable::tidytable()
  )
  expect_identical(nrow(empty), 0L)
  expect_identical(ncol(empty), 22L)
})

test_that("the candidates of an ambiguous summary row are split", {
  tabs <- list(
    sme = tidytable::tidytable(),
    sml = tidytable::tidytable(
      SML_ID = c("1", "2", "3"),
      SMF_ID_REFS = c("1|2", "3", "3"),
      database_identifier = c(
        "RYYVLZVUVIJVGH-UHFFFAOYSA-N|",
        "CHEBI:1",
        "CHEBI:2|CHEBI:3"
      ),
      chemical_formula = c("C8H10N4O2|C7H8N4O2", "C34H66NO8P", NA),
      smiles = c(NA, NA, "C|CC|CCC"),
      chemical_name = c("caffeine|theobromine", "PC 34:1|PC 16:0_18:1", NA),
      adduct_ions = c("[M+H]1+", "[M+H]1+|[M+Na]1+", NA),
      best_id_confidence_measure = "[, , spectral similarity, ]",
      best_id_confidence_value = "0.9"
    ),
    smf = tidytable::tidytable(SMF_ID = c("1", "2", "3"))
  )
  tabs$sml <- .prepare_annotations_mztab_split_summary(tabs$sml)
  map <- .prepare_annotations_mztab_feature_ids(tabs, tabs$sml)
  ann <- .prepare_annotations_mztab_candidates(
    src = tabs$sml[map$row, ],
    mapped = map$feature_id,
    metadata = tidytable::tidytable()
  )
  expect_identical(ann$feature_id, c("1", "2", "1", "2", "3", "3"))
  expect_identical(
    ann$candidate_structure_molecular_formula,
    rep(c("C8H10N4O2", "C7H8N4O2", "C34H66NO8P", NA), c(2L, 2L, 1L, 1L))
  )
  expect_identical(
    ann$candidate_structure_inchikey_connectivity_layer,
    rep(c("RYYVLZVUVIJVGH", NA), c(2L, 4L))
  )
  # Values that do not correspond to one another are left as they are
  expect_identical(
    ann$candidate_structure_name[c(1L, 3L, 5L)],
    c("caffeine", "theobromine", "PC 34:1|PC 16:0_18:1")
  )
  # Several adducts do not tell that of a feature, nor the best score that of
  # a candidate
  expect_identical(ann$candidate_adduct, rep(c("[M+H]1+", NA), c(4L, 2L)))
  expect_identical(
    ann$candidate_score_similarity,
    rep(c(NA, 0.9), c(4L, 2L))
  )
})

test_that("prepare_annotations_mztab does not split SML rows when SME exists", {
  mztab_path <- withr::local_tempfile(fileext = ".mztab")
  out_path <- withr::local_tempfile(fileext = ".tsv.gz")
  writeLines(
    c(
      "MTD\tmzTab-version\t2.0.0-M",
      "MTD\tmzTab-ID\tTIMA-SME-SPLIT",
      "MTD\tsmall_molecule-identification_reliability\t[MS, MS:1002896, compound identification confidence level, ]",
      "MTD\tid_confidence_measure[1]\t[,, TIMA combined score, ]",
      "SMH\tSML_ID\tSMF_ID_REFS\tdatabase_identifier\tchemical_formula\tsmiles\tinchi\tchemical_name\turi\ttheoretical_neutral_mass\tadduct_ions\treliability\tbest_id_confidence_measure\tbest_id_confidence_value",
      "SML\t1\t1\tIK:RYYVLZVUVIJVGH|IK:YAPQBXQYLJRXSA\tC8H10N4O2|C7H8N4O2\tCn1cnc2c1c(=O)n(C)c(=O)n2C|Cn1cnc2c1c(=O)[nH]c(=O)n2C\tnull|null\tcaffeine|theobromine\tnull|null\t194.08|180.06\t[M+H]1+\t3\t[,, TIMA combined score, ]\t0.9",
      "SFH\tSMF_ID\tSME_ID_REFS\tchemical_formula\tsmiles\tinchi\tadduct_ion\texp_mass_to_charge\tcharge\tretention_time_in_seconds\tspectra_ref",
      "SFH\t1\t1\tC8H10N4O2\tCn1cnc2c1c(=O)n(C)c(=O)n2C\tnull\t[M+H]1+\t195.088\t1\t60\tms_run[1]",
      "SEH\tSME_ID\tevidence_input_id\tdatabase_identifier\tchemical_formula\tsmiles\tinchi\tchemical_name\turi\tderivatized_form\tadduct_ion\texp_mass_to_charge\tcharge\ttheoretical_mass_to_charge\tspectra_ref\tidentification_method\tms_level\tid_confidence_measure[1]\trank",
      "SME\t1\t1\tIK:RYYVLZVUVIJVGH\tC8H10N4O2\tCn1cnc2c1c(=O)n(C)c(=O)n2C\tnull\tcaffeine\tnull\tnull\t[M+H]1+\t195.088\t1\t195.088\tms_run[1]\t[,, TIMA, ]\t[MS, MS:1000580, , ]\t0.9\t1"
    ),
    mztab_path
  )
  # Replace SFH duplicate line with SMF row
  lines <- readLines(mztab_path)
  lines[
    8L
  ] <- "SMF\t1\t1\tC8H10N4O2\tCn1cnc2c1c(=O)n(C)c(=O)n2C\tnull\t[M+H]1+\t195.088\t1\t60\tms_run[1]"
  writeLines(lines, mztab_path)
  fx <- .create_mztab_lookup_fixtures(withr::local_tempdir())
  prepare_annotations_mztab(
    input = mztab_path,
    output = out_path,
    str_stereo = fx$stereo,
    str_met = fx$met,
    str_tax_cla = fx$cla,
    str_tax_npc = fx$npc
  )
  res <- safe_fread(out_path)
  expect_identical(nrow(res), 1L)
})
