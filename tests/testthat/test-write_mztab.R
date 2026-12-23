# Test Suite: write_mztab ----

library(testthat)

# ── Validation tests ──────────────────────────────────────────────────────────

test_that("write_mztab validates input parameter", {
  tmp <- withr::local_tempfile(fileext = ".mztab")
  expect_error(
    write_mztab(input = NULL, output = tmp),
    class = "tima_error"
  )
  expect_error(
    write_mztab(input = 123, output = tmp),
    class = "tima_error"
  )
  expect_error(
    write_mztab(input = "nonexistent_file.tsv", output = tmp),
    class = "tima_error"
  )
})

test_that("write_mztab validates output parameter", {
  tmp_in <- withr::local_tempfile(fileext = ".tsv")
  writeLines("feature_id\tfeature_mz\n1\t100", tmp_in)
  expect_error(
    write_mztab(input = tmp_in, output = NULL),
    class = "tima_error"
  )
  expect_error(
    write_mztab(input = tmp_in, output = 123),
    class = "tima_error"
  )
})

test_that("write_mztab coerces vector-valued scalar parameters", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  out <- file.path(tmpdir, "vector_params.mztab")

  ret <- write_mztab(
    input = c(results, "ignored.tsv"),
    output = c(out, "ignored.mztab"),
    ms_run_location = c("file:///run1.mzML", "file:///run2.mzML")
  )

  expect_identical(ret, out)
  expect_true(file.exists(out))
})

test_that("write_mztab writes output in the same folder as input", {
  input_dir <- withr::local_tempdir()
  other_dir <- withr::local_tempdir()
  results <- .make_tima_results(input_dir, n_features = 1L, n_candidates = 1L)
  requested_out <- file.path(other_dir, "elsewhere.mztab")

  ret <- write_mztab(input = results, output = requested_out)

  expected_out <- file.path(dirname(results), "elsewhere.mztab")
  expect_identical(ret, expected_out)
  expect_true(file.exists(expected_out))
  expect_false(file.exists(requested_out))
})

# ── Core behaviour tests ──────────────────────────────────────────────────────

test_that("write_mztab produces a file for a typical TIMA results table", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir)
  out <- file.path(tmpdir, "out.mztab")

  ret <- write_mztab(input = results, output = out)

  expect_identical(ret, out)
  expect_true(file.exists(out))
  expect_gt(file.info(out)$size, 0L)
})

test_that("write_mztab produces valid MTD section", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir)
  out <- file.path(tmpdir, "annotations.mztab")

  write_mztab(input = results, output = out)

  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\t", lines, value = TRUE)

  expect_true(any(grepl("mzTab-version\t2\\.1\\.0-M", mtd)))
  expect_true(any(grepl("mzTab-profile\tM\\+S\\+F\\+E", mtd)))
  expect_false(any(grepl("^MTD\\t(mzTab-mode|mzTab-type)\\t", mtd)))
  # id_confidence_measure uses mzTab-M user parameters
  expect_true(any(grepl(
    "id_confidence_measure\\[1\\].*\\[, , TIMA combined annotation score, \\]",
    mtd
  )))
  expect_true(any(grepl(
    "id_confidence_measure\\[2\\].*\\[, , TIMA biological \\(taxonomic context\\) score, \\]",
    mtd
  )))
  expect_true(any(grepl(
    "id_confidence_measure\\[3\\].*\\[, , TIMA chemical \\(structural consistency\\) score, \\]",
    mtd
  )))
  # database URI should be the LOTUS URL
  expect_true(any(grepl("database\\[1\\]-uri.*naturalproducts\\.net", mtd)))
})

test_that("write_mztab emits ontology-aligned experiment metadata defaults", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir)
  out <- file.path(tmpdir, "metadata_defaults.mztab")

  write_mztab(input = results, output = out)

  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\\t", lines, value = TRUE)

  expect_true(any(grepl(
    "quantification_method\\t\\[MS, MS:1001834, LC-MS label-free quantitation analysis, \\]",
    mtd
  )))
  expect_false(any(grepl("assay\\[1\\]-quantification_reagent", mtd)))
  expect_true(any(grepl(
    "sample\\[1\\]-description\\tTIMA metabolomics sample",
    mtd
  )))
  expect_true(any(grepl(
    "study_variable\\[1\\]-assay_refs\\tassay\\[1\\]",
    mtd
  )))
  expect_true(any(grepl(
    "study_variable_group\\[1\\]\\t\\[, , annotation_group, \\]",
    mtd
  )))
  expect_true(any(grepl(
    "study_variable_group\\[1\\]-study_variable_refs\\tstudy_variable\\[1\\]",
    mtd
  )))
  expect_true(any(grepl(
    "small_molecule-identification_reliability\\t\\[MS, MS:1002896, compound identification confidence level, \\]",
    mtd
  )))
  expect_true(any(grepl("^MTD\\tcv\\[1\\]-label\\tMS$", mtd)))
  expect_true(any(grepl("^MTD\\tcv\\[2\\]-label\\tUO$", mtd)))
  expect_true(any(grepl("^MTD\\tcv\\[3\\]-label\\tSTATO$", mtd)))
  expect_false(any(grepl("^MTD\\tcv\\[\\d+\\]-label\\tTIMA$", mtd)))
  expect_true(any(grepl(
    "small_molecule_feature-quantification_unit\\t\\[MS, MS:1001844, MS1 feature area, \\]",
    mtd
  )))
  expect_true(any(grepl(
    "small_molecule-quantification_unit\\t\\[MS, MS:1001844, MS1 feature area, \\]",
    mtd
  )))
  expect_true(any(grepl("^MTD\\tmzTab-ID\\tmetadata_defaults$", mtd)))
  expect_true(any(grepl(
    "^MTD\\turi\\[1\\]\\thttps://github.com/taxonomicallyinformedannotation/tima$",
    mtd
  )))
})

test_that("write_mztab writes SMF evidence references and ambiguity code", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "ambiguity.tsv")
  out <- file.path(tmpdir, "ambiguity.mztab")

  df <- data.frame(
    feature_id = c("F1", "F1"),
    feature_mz = c("120.0", "120.0"),
    feature_rt = c("1.0", "1.0"),
    candidate_structure_name = c("CmpdA", "CmpdB"),
    candidate_structure_inchikey_connectivity_layer = c(
      "AAAAAAAAAAAAAA",
      "BBBBBBBBBBBBBB"
    ),
    candidate_structure_molecular_formula = c("C5H10O", "C6H12O"),
    candidate_adduct = c("[M+H]+", "[M+H]+"),
    candidate_library = c("spectral", "spectral"),
    score_final = c("0.8", "0.7"),
    rank_final = c("1", "2"),
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  sfh <- lines[grep("^SFH\\t", lines)[[1L]]]
  smf <- lines[grep("^SMF\\t", lines)[[1L]]]
  sfh_cols <- strsplit(sfh, "\t", fixed = TRUE)[[1L]][-1L]
  smf_vals <- strsplit(smf, "\t", fixed = TRUE)[[1L]][-1L]

  pos_refs <- which(sfh_cols == "SME_ID_REFS")
  pos_amb <- which(sfh_cols == "SME_ID_REF_ambiguity_code")

  expect_equal(length(pos_refs), 1L)
  expect_equal(length(pos_amb), 1L)
  expect_match(smf_vals[[pos_refs]], "^[0-9]+\\|[0-9]+$")
  expect_identical(smf_vals[[pos_amb]], "1")
})

test_that("write_mztab emits publication and instrument metadata when provided", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir)
  out <- file.path(tmpdir, "metadata_custom.mztab")

  write_mztab(
    input = results,
    output = out,
    publication = "doi:10.0000/example.1",
    instrument = "[MS, MS:1001742, LTQ Orbitrap Velos, ]",
    sample_name = "Liver extract"
  )

  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\\t", lines, value = TRUE)

  expect_true(any(grepl("publication\\[1\\]\\tdoi:10\\.0000/example\\.1", mtd)))
  expect_true(any(grepl(
    "instrument\\[1\\]-name\\t\\[MS, MS:1001742, LTQ Orbitrap Velos, \\]",
    mtd
  )))
  expect_true(any(grepl("sample\\[1\\]-description\\tLiver extract", mtd)))
})

test_that("write_mztab omits publication metadata for empty-like publication inputs", {
  for (pub in list(NULL, "null")) {
    tmpdir <- withr::local_tempdir()
    results <- .make_tima_results(tmpdir)
    out <- file.path(
      tmpdir,
      paste0("metadata_no_publication_", tempfile(), ".mztab")
    )

    ret <- write_mztab(
      input = results,
      output = out,
      publication = pub
    )

    lines <- readLines(ret, warn = FALSE)
    mtd <- grep("^MTD\\t", lines, value = TRUE)

    expect_false(any(grepl("^MTD\\tpublication\\[1\\]\\t", mtd)))
  }
})

test_that("write_mztab retains TIMA result columns as canonical or opt_global fields", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "coverage.tsv")
  out <- file.path(tmpdir, "coverage.mztab")

  df <- data.frame(
    feature_id = "64",
    feature_mz = "175.0",
    feature_rt = "2.0",
    feature_spectrum_entropy = "2.38",
    feature_spectrum_peaks = "44",
    feature_pred_tax_cla_01kin_val = "Organic compounds",
    feature_pred_tax_cla_01kin_score = "1.000",
    feature_pred_tax_npc_01pat_val = "Amino acids and Peptides",
    feature_pred_tax_npc_01pat_score = "1.000",
    component_id = "2",
    candidate_spectrum_entropy = "2.38",
    candidate_structure_molecular_formula = "C6H14N4O2",
    candidate_score_sirius_tree = "66.437",
    candidate_score_sirius_confidence = "0.955",
    candidate_library = "gnps",
    candidate_spectrum_id = "CCMSLIB00005884102",
    candidate_adduct = "[M+H]+",
    candidate_score_similarity = "0.81",
    candidate_score_similarity_forward = "0.85",
    candidate_score_similarity_reverse = "0.94",
    candidate_structure_exact_mass = "174.111675688",
    candidate_structure_xlogp = "-1.5481",
    candidate_structure_inchikey_connectivity_layer = "ODKSFYDXXFIFQN",
    candidate_structure_inchikey_no_stereo = "ODKSFYDXXFIFQN-N",
    candidate_structure_smiles_no_stereo = "NC(N)=NCCCC(N)C(=O)O",
    candidate_structure_tax_cla_01kin = "Organic compounds",
    candidate_structure_tax_npc_01pat = "Amino acids and Peptides",
    candidate_structure_organism_occurrence_closest = "Biota",
    candidate_structure_id_CHEBI = "16467",
    candidate_structure_id_cas = "74-79-3",
    candidate_structure_id_chembl.compound = "CHEMBL1485",
    candidate_structure_id_hmdb = "HMDB0000517",
    candidate_structure_id_kegg = "C00062",
    candidate_structure_id_pubchem.compound = "28782",
    candidate_structure_id_wikidata = "Q173670",
    candidate_structure_id_lipidmaps = "LMFA00000001",
    candidate_structure_id_drugbank = "DB00125",
    candidate_structure_id_SLM = "SLM:0001",
    rank_initial = "2",
    rank_final = "1",
    score_initial = "0.885086322494474",
    score_biological = "1.007276",
    score_chemical = "1",
    score_final = "0.965337082473133",
    annotation_note = "ok",
    candidates_evaluated = "618",
    candidates_best = "618",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  sfh_cols <- strsplit(
    lines[grep("^SFH\\t", lines)[[1L]]],
    "\t",
    fixed = TRUE
  )[[1L]][-1L]
  seh_cols <- strsplit(
    lines[grep("^SEH\\t", lines)[[1L]]],
    "\t",
    fixed = TRUE
  )[[1L]][-1L]
  smh_cols <- strsplit(
    lines[grep("^SMH\\t", lines)[[1L]]],
    "\t",
    fixed = TRUE
  )[[1L]][-1L]
  all_cols <- unique(c(sfh_cols, seh_cols, smh_cols))

  canonical_map <- c(
    feature_mz = "exp_mass_to_charge",
    feature_rt = "retention_time_in_seconds",
    candidate_structure_inchikey_connectivity_layer = "database_identifier",
    candidate_structure_molecular_formula = "chemical_formula",
    candidate_structure_smiles_no_stereo = "smiles",
    candidate_adduct = "adduct_ion",
    candidate_structure_exact_mass = "theoretical_mass_to_charge",
    candidate_library = "identification_method",
    candidate_spectrum_id = "spectra_ref",
    rank_final = "rank",
    score_final = "id_confidence_measure[1]",
    score_biological = "id_confidence_measure[2]",
    score_chemical = "id_confidence_measure[3]",
    candidate_score_similarity = "id_confidence_measure[4]"
  )

  src_cols <- colnames(df)
  dropped <- src_cols[
    !vapply(
      src_cols,
      function(col) {
        opt <- .mztab_opt_colname(col)
        canonical <- if (col %in% names(canonical_map)) {
          canonical_map[[col]]
        } else {
          NULL
        }
        col %in%
          c("feature_id") ||
          (!is.null(canonical) && canonical %in% all_cols) ||
          (opt %in% all_cols)
      },
      logical(1L)
    )
  ]

  expect_equal(
    length(dropped),
    0L,
    info = paste("Dropped columns:", paste(dropped, collapse = ", "))
  )
})

test_that("write_mztab covers full final-results schema and emits provenance COM comments", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "final_schema.tsv")
  out <- file.path(tmpdir, "final_schema.mztab")

  final_cols <- c(
    "feature_id",
    "feature_mz",
    "feature_rt",
    "feature_spectrum_entropy",
    "feature_spectrum_peaks",
    "feature_pred_tax_cla_01kin_val",
    "feature_pred_tax_cla_01kin_score",
    "feature_pred_tax_cla_02sup_val",
    "feature_pred_tax_cla_02sup_score",
    "feature_pred_tax_cla_03cla_val",
    "feature_pred_tax_cla_03cla_score",
    "feature_pred_tax_cla_04dirpar_val",
    "feature_pred_tax_cla_04dirpar_score",
    "feature_pred_tax_npc_01pat_val",
    "feature_pred_tax_npc_01pat_score",
    "feature_pred_tax_npc_02sup_val",
    "feature_pred_tax_npc_02sup_score",
    "feature_pred_tax_npc_03cla_val",
    "feature_pred_tax_npc_03cla_score",
    "component_id",
    "candidate_spectrum_entropy",
    "candidate_structure_molecular_formula",
    "candidate_count_sirius_peaks_explained",
    "candidate_score_sirius_intensity",
    "candidate_score_sirius_isotope",
    "candidate_score_sirius_sirius",
    "candidate_score_sirius_tree",
    "candidate_score_sirius_zodiac",
    "candidate_score_sirius_confidence",
    "candidate_score_sirius_csi",
    "candidate_score_sirius_msnovelist",
    "candidate_library",
    "candidate_spectrum_id",
    "candidate_adduct",
    "candidate_count_similarity_peaks_matched",
    "candidate_score_similarity",
    "candidate_score_similarity_forward",
    "candidate_score_similarity_reverse",
    "candidate_structure_exact_mass",
    "candidate_structure_xlogp",
    "candidate_structure_inchikey_connectivity_layer",
    "candidate_structure_inchikey_no_stereo",
    "candidate_structure_smiles_no_stereo",
    "candidate_structure_tax_cla_chemontid",
    "candidate_structure_tax_cla_01kin",
    "candidate_structure_tax_cla_02sup",
    "candidate_structure_tax_cla_03cla",
    "candidate_structure_tax_cla_04dirpar",
    "candidate_structure_tax_npc_01pat",
    "candidate_structure_tax_npc_02sup",
    "candidate_structure_tax_npc_03cla",
    "candidate_structure_organism_occurrence_closest",
    "candidate_structure_organism_occurrence_reference",
    "candidate_structure_tag",
    "candidate_structure_error_mz",
    "candidate_structure_id_CHEBI",
    "candidate_structure_id_cas",
    "candidate_structure_id_chembl.compound",
    "candidate_structure_id_chemspider",
    "candidate_structure_id_hmdb",
    "candidate_structure_id_kegg",
    "candidate_structure_id_pubchem.compound",
    "candidate_structure_id_surechembl",
    "candidate_structure_id_wikidata",
    "candidate_structure_id_lipidmaps",
    "candidate_structure_id_drugbank",
    "candidate_structure_id_SLM",
    "rank_initial",
    "rank_final",
    "score_initial",
    "score_biological",
    "score_chemical",
    "score_final",
    "annotation_note",
    "candidates_evaluated",
    "candidates_best"
  )

  vals <- as.list(rep("1", length(final_cols)))
  names(vals) <- final_cols
  vals$feature_id <- "FT001"
  vals$feature_mz <- "175.0"
  vals$feature_rt <- "2.0"
  vals$candidate_adduct <- "[M+H]+"
  vals$candidate_library <- "gnps"
  vals$candidate_spectrum_id <- "CCMSLIB00005884102"
  vals$candidate_structure_exact_mass <- "174.111675688"
  vals$candidate_structure_inchikey_connectivity_layer <- "ODKSFYDXXFIFQN"
  vals$rank_final <- "1"
  vals$score_biological <- "1.0"
  vals$score_chemical <- "1.0"
  vals$score_final <- "0.9"
  vals$candidate_score_similarity <- "0.81"

  df <- as.data.frame(vals, stringsAsFactors = FALSE, check.names = FALSE)
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  expect_true(any(grepl("^COM\\tTIMA export:", lines)))

  sfh_cols <- strsplit(
    lines[grep("^SFH\\t", lines)[[1L]]],
    "\t",
    fixed = TRUE
  )[[1L]][-1L]
  seh_cols <- strsplit(
    lines[grep("^SEH\\t", lines)[[1L]]],
    "\t",
    fixed = TRUE
  )[[1L]][-1L]
  smh_cols <- strsplit(
    lines[grep("^SMH\\t", lines)[[1L]]],
    "\t",
    fixed = TRUE
  )[[1L]][-1L]
  all_cols <- unique(c(sfh_cols, seh_cols, smh_cols))

  canonical_map <- c(
    feature_mz = "exp_mass_to_charge",
    feature_rt = "retention_time_in_seconds",
    candidate_structure_inchikey_connectivity_layer = "database_identifier",
    candidate_structure_molecular_formula = "chemical_formula",
    candidate_structure_smiles_no_stereo = "smiles",
    candidate_adduct = "adduct_ion",
    candidate_structure_exact_mass = "theoretical_mass_to_charge",
    candidate_library = "identification_method",
    candidate_spectrum_id = "spectra_ref",
    rank_final = "rank",
    score_final = "id_confidence_measure[1]",
    score_biological = "id_confidence_measure[2]",
    score_chemical = "id_confidence_measure[3]",
    candidate_score_similarity = "id_confidence_measure[4]"
  )

  dropped <- final_cols[
    !vapply(
      final_cols,
      function(col) {
        opt <- .mztab_opt_colname(col)
        canonical <- if (col %in% names(canonical_map)) {
          canonical_map[[col]]
        } else {
          NULL
        }
        col %in%
          c("feature_id") ||
          (!is.null(canonical) && canonical %in% all_cols) ||
          (opt %in% all_cols)
      },
      logical(1L)
    )
  ]

  expect_equal(
    length(dropped),
    0L,
    info = paste("Dropped columns:", paste(dropped, collapse = ", "))
  )
})

test_that("write_mztab embeds optional edges table as COM extension lines", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 1L)
  edges_path <- file.path(tmpdir, "edges.tsv")
  out <- file.path(tmpdir, "with_edges.mztab")

  edges <- data.frame(
    source = c("FT001", "FT001"),
    target = c("FT002", "FT003"),
    score = c("0.91", "0.72"),
    stringsAsFactors = FALSE
  )
  write.table(edges, edges_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = results, output = out, edges_file = edges_path)

  lines <- readLines(out, warn = FALSE)
  expect_true(any(grepl(
    "^COM\\tTIMA edges\\trows=2; cols=source\\|target\\|score$",
    lines
  )))
  edge_lines <- grep("^COM\\tTIMA edge\\t", lines, value = TRUE)
  expect_length(edge_lines, 2L)
  expect_true(any(grepl('"source":"FT001"', edge_lines, fixed = TRUE)))
  expect_true(any(grepl('"target":"FT002"', edge_lines, fixed = TRUE)))
  expect_true(any(grepl('"score":"0.91"', edge_lines, fixed = TRUE)))
})

test_that("write_mztab emits COM ambiguity cardinality summary", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 2L)
  out <- file.path(tmpdir, "ambiguity_com.mztab")

  write_mztab(input = results, output = out)

  lines <- readLines(out, warn = FALSE)
  amb <- grep("^COM\tTIMA ambiguity\t", lines, value = TRUE)
  expect_length(amb, 2L)
  expect_true(grepl("features=2", amb[[1L]], fixed = TRUE))
  expect_true(grepl("candidate_rows=4", amb[[1L]], fixed = TRUE))
  expect_true(grepl("1-candidate=0", amb[[1L]], fixed = TRUE))
  expect_true(grepl("2-candidate=2", amb[[1L]], fixed = TRUE))
  expect_true(grepl("3+-candidate=0", amb[[1L]], fixed = TRUE))
  expect_true(grepl(
    "aligned_fields=database_identifier|chemical_formula|smiles|inchi|chemical_name|uri|adduct_ions",
    amb[[2L]],
    fixed = TRUE
  ))
})

test_that("write_mztab embeds optional edges table in JSON exports", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 1L)
  edges_path <- file.path(tmpdir, "edges_json.tsv")
  out <- file.path(tmpdir, "with_edges.json")

  edges <- data.frame(
    source = c("FT001", "FT001"),
    target = c("FT002", "FT003"),
    score = c("0.91", "0.72"),
    stringsAsFactors = FALSE
  )
  write.table(edges, edges_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = results, output = out, edges_file = edges_path)

  payload <- jsonlite::fromJSON(out, simplifyVector = FALSE)
  expect_true("tima_edges" %in% names(payload))
  expect_length(payload$tima_edges, 2L)
  expect_equal(payload$tima_edges[[1]]$source, "FT001")
  expect_equal(payload$tima_edges[[1]]$target, "FT002")
  expect_equal(payload$tima_edges[[1]]$score, "0.91")
})

test_that("write_mztab produces SMF section with one row per feature", {
  tmpdir <- withr::local_tempdir()
  n_feat <- 4L
  results <- .make_tima_results(tmpdir, n_features = n_feat)
  out <- file.path(tmpdir, "out.mztab")

  write_mztab(input = results, output = out)

  lines <- readLines(out, warn = FALSE)
  sfh_idx <- grep("^SFH\t", lines)
  smf_idx <- grep("^SMF\t", lines)

  expect_length(sfh_idx, 1L) # exactly one header
  expect_length(smf_idx, n_feat) # one row per feature
})

test_that("write_mztab produces SME section with one row per annotation", {
  tmpdir <- withr::local_tempdir()
  n_feat <- 3L
  n_cand <- 2L
  results <- .make_tima_results(
    tmpdir,
    n_features = n_feat,
    n_candidates = n_cand
  )
  out <- file.path(tmpdir, "out.mztab")

  write_mztab(input = results, output = out)

  lines <- readLines(out, warn = FALSE)
  seh_idx <- grep("^SEH\t", lines)
  sme_idx <- grep("^SME\t", lines)

  expect_length(seh_idx, 1L)
  expect_length(sme_idx, n_feat * n_cand)
})

test_that("write_mztab produces SML section with feature-level ambiguity grouping", {
  tmpdir <- withr::local_tempdir()
  # 2 features, each with 2 candidates -> 2 ambiguity-aware SML rows.
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 2L)
  out <- file.path(tmpdir, "out.mztab")

  write_mztab(input = results, output = out)

  lines <- readLines(out, warn = FALSE)
  smh_idx <- grep("^SMH\t", lines)
  sml_idx <- grep("^SML\t", lines)

  expect_length(smh_idx, 1L)
  expect_length(sml_idx, 2L)
})

test_that("write_mztab encodes aligned multi-candidate SML identifier fields", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "sml_multicandidate.tsv")
  out <- file.path(tmpdir, "sml_multicandidate.mztab")

  df <- data.frame(
    feature_id = c("F1", "F1"),
    feature_mz = c("250.123", "250.123"),
    feature_rt = c("2.0", "2.0"),
    candidate_structure_name = c("CmpdA", "CmpdB"),
    candidate_structure_inchikey_connectivity_layer = c(
      "AAAAAAAAAAAAAA",
      "BBBBBBBBBBBBBB"
    ),
    candidate_structure_molecular_formula = c("C10H12O2", "C11H14O2"),
    candidate_structure_smiles_no_stereo = c("CC1", "CC2"),
    candidate_adduct = c("[M+H]+", "[M+Na]+"),
    candidate_library = c("spectral", "TIMA MS1"),
    score_final = c("0.92", "0.41"),
    rank_final = c("1", "2"),
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  smh_line <- lines[grep("^SMH\\t", lines)[[1L]]]
  smh_cols <- strsplit(smh_line, "\t", fixed = TRUE)[[1L]][-1L]
  sml_line <- lines[grep("^SML\\t", lines)[[1L]]]
  sml_vals <- strsplit(sml_line, "\t", fixed = TRUE)[[1L]][-1L]

  db_val <- sml_vals[[which(smh_cols == "database_identifier")]]
  formula_val <- sml_vals[[which(smh_cols == "chemical_formula")]]
  smiles_val <- sml_vals[[which(smh_cols == "smiles")]]
  adduct_val <- sml_vals[[which(smh_cols == "adduct_ions")]]

  expect_identical(db_val, "IK:AAAAAAAAAAAAAA|IK:BBBBBBBBBBBBBB")
  expect_identical(formula_val, "C10H12O2|C11H14O2")
  expect_identical(smiles_val, "CC1|CC2")
  expect_identical(adduct_val, "[M+H]1+|[M+Na]1+")

  n_db <- length(strsplit(db_val, "|", fixed = TRUE)[[1L]])
  n_formula <- length(strsplit(formula_val, "|", fixed = TRUE)[[1L]])
  n_smiles <- length(strsplit(smiles_val, "|", fixed = TRUE)[[1L]])
  n_adduct <- length(strsplit(adduct_val, "|", fixed = TRUE)[[1L]])
  expect_identical(n_db, n_formula)
  expect_identical(n_db, n_smiles)
  expect_identical(n_db, n_adduct)
})

test_that("write_mztab uses 'null' for missing optional fields", {
  tmpdir <- withr::local_tempdir()
  # Minimal results without score columns
  minimal_path <- file.path(tmpdir, "minimal.tsv")
  writeLines(
    c(
      "feature_id\tfeature_mz\tfeature_rt",
      "FT001\t200.1\t1.2",
      "FT002\t350.5\t2.5"
    ),
    minimal_path
  )

  out <- file.path(tmpdir, "minimal.mztab")
  write_mztab(input = minimal_path, output = out)

  expect_true(file.exists(out))
  lines <- readLines(out, warn = FALSE)
  # Should still have MTD and SMF sections
  expect_true(any(grepl("^MTD\t", lines)))
  expect_true(any(grepl("^SMF\t", lines)))
})

test_that("write_mztab MTD references custom title and description", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir)
  out <- file.path(tmpdir, "custom_title.mztab")

  write_mztab(
    input = results,
    output = out,
    title = "My custom study title",
    description = "Description for the test experiment."
  )

  lines <- readLines(out, warn = FALSE)
  expect_true(any(grepl("My custom study title", lines, fixed = TRUE)))
  expect_true(any(grepl(
    "Description for the test experiment",
    lines,
    fixed = TRUE
  )))
})

test_that("mzTab reliability follows the kind of evidence, never the score", {
  method <- .mztab_library_to_identification_method(
    c("MassBank", "GNPS", "SIRIUS", "ISDB - Wikidata", "TIMA MS1", NA, "GNPS")
  )
  identifier <- c(rep("IK:AAAAAAAAAAAAAA", 6L), "null")
  expect_identical(
    .mztab_method_to_reliability(method, identifier),
    c(2L, 2L, 3L, 3L, 3L, 3L, 4L)
  )
  expect_identical(.mztab_method_to_reliability("null", "IK:A"), 3L)
  expect_identical(.mztab_method_to_reliability(NA_character_, "null"), 4L)
})

test_that(".mztab_library_to_identification_method returns proper Param syntax", {
  fmt <- function(lib) .mztab_library_to_identification_method(lib)

  # All results must be Param strings
  expect_match(fmt("spectral"), "^\\[.*,.*,.*,.*\\]$")
  expect_match(fmt("TIMA MS1"), "^\\[.*,.*,.*,.*\\]$")
  expect_match(fmt("sirius"), "^\\[.*,.*,.*,.*\\]$")
  expect_match(fmt("gnps"), "^\\[.*,.*,.*,.*\\]$")
  expect_match(fmt("mzmine_lib"), "^\\[.*,.*,.*,.*\\]$")

  # Specific expected names
  expect_match(fmt("spectral"), "spectral library matching", fixed = FALSE)
  expect_match(fmt("TIMA MS1"), "exact mass database search", fixed = FALSE)
  expect_match(fmt("sirius"), "SIRIUS", fixed = FALSE)
  expect_match(fmt("gnps"), "GNPS", fixed = FALSE)

  # Already-formatted Param passes through unchanged
  already <- "[MS, MS:1003082, MS-DIAL, 5.5]"
  expect_identical(fmt(already), already)
})

# ── New ontology/CV-alignment tests ──────────────────────────────────────────

test_that("write_mztab uses TIMA spectral similarity user param (not PSM-specific MS:1001143)", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "with_sim.tsv")
  out <- file.path(tmpdir, "with_sim.mztab")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "180.1",
    feature_rt = "1.0",
    candidate_structure_name = "TestCmpd",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_molecular_formula = "C6H12O6",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    candidate_score_similarity = "0.91",
    score_final = "0.88",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\t", lines, value = TRUE)

  # id_confidence_measure[4] must be a user parameter, NOT PSI-MS PSM or TIMA:004
  measure4_lines <- grep("id_confidence_measure\\[4\\]", mtd, value = TRUE)
  expect_gt(length(measure4_lines), 0L)
  expect_true(
    all(grepl(
      "[, , TIMA spectral similarity score, ]",
      measure4_lines,
      fixed = TRUE
    )),
    info = paste(
      "Expected TIMA spectral similarity user param, got:",
      measure4_lines
    )
  )
  # Must NOT reference the PSMs-specific accession MS:1001143 or TIMA:004
  expect_false(any(grepl("MS:1001143|TIMA:004", measure4_lines)))
})

test_that("write_mztab spectra_ref is formatted as 'ms_run[1]:{id}'", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "spectraref.tsv")
  out <- file.path(tmpdir, "spectraref.mztab")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "200.1",
    feature_rt = "1.5",
    candidate_structure_name = "Cmpd",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_molecular_formula = "C8H10O2",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    candidate_spectrum_id = "CCMSLIB00001234",
    score_final = "0.75",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  seh_line <- lines[grep("^SEH\t", lines)[[1L]]]
  seh_cols <- strsplit(seh_line, "\t", fixed = TRUE)[[1L]][-1L]
  sme_line <- lines[grep("^SME\t", lines)[[1L]]]
  sme_vals <- strsplit(sme_line, "\t", fixed = TRUE)[[1L]][-1L]

  ref_pos <- which(seh_cols == "spectra_ref")
  expect_length(ref_pos, 1L)
  ref_val <- sme_vals[ref_pos]
  expect_match(ref_val, "^ms_run\\[1\\]:", info = paste("Got:", ref_val))
  expect_true(grepl("CCMSLIB00001234", ref_val))
})

test_that("write_mztab emits ms_run[1]-scan_polarity with PSI-MS CV term", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  out_pos <- file.path(tmpdir, "pos.mztab")
  out_neg <- file.path(tmpdir, "neg.mztab")
  out_null <- file.path(tmpdir, "unknown.mztab")

  write_mztab(input = results, output = out_pos, polarity = "positive")
  write_mztab(input = results, output = out_neg, polarity = "negative")
  write_mztab(input = results, output = out_null, polarity = NULL)

  lines_pos <- readLines(out_pos, warn = FALSE)
  lines_neg <- readLines(out_neg, warn = FALSE)
  lines_null <- readLines(out_null, warn = FALSE)

  mtd_pos <- grep("^MTD\t", lines_pos, value = TRUE)
  mtd_neg <- grep("^MTD\t", lines_neg, value = TRUE)
  mtd_null <- grep("^MTD\t", lines_null, value = TRUE)

  # Positive polarity → MS:1000130
  expect_true(any(grepl("MS:1000130", mtd_pos)))
  # Negative polarity → MS:1000129
  expect_true(any(grepl("MS:1000129", mtd_neg)))
  # Unknown polarity → no scan_polarity line
  expect_false(any(grepl("scan_polarity", mtd_null)))
})

test_that("write_mztab polarity abbreviations are accepted", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  out <- file.path(tmpdir, "abbr.mztab")

  # "pos" should be expanded to "positive"
  write_mztab(input = results, output = out, polarity = "pos")
  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\t", lines, value = TRUE)
  expect_true(any(grepl("MS:1000130", mtd)))
})

test_that("write_mztab emits software[1]-setting[1] with TIMA repository URL", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  out <- file.path(tmpdir, "sw.mztab")

  write_mztab(input = results, output = out)
  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\t", lines, value = TRUE)

  expect_true(any(grepl(
    "software\\[1\\]-setting\\[1\\].*github.*tima",
    mtd,
    ignore.case = TRUE
  )))
})

test_that("write_mztab emits colunit-small_molecule for neutral mass (UO:0000221)", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  out <- file.path(tmpdir, "colunit.mztab")

  write_mztab(input = results, output = out)
  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\t", lines, value = TRUE)

  expect_true(any(grepl("UO:0000221", mtd)), info = "Dalton colunit missing")
})

test_that("write_mztab emits id_confidence_measure[1] in MTD instead of invalid colunit", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  out <- file.path(tmpdir, "colunit_ev.mztab")

  write_mztab(input = results, output = out)
  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\t", lines, value = TRUE)

  expect_false(any(grepl("colunit-small_molecule_evidence", mtd)))
  expect_true(any(grepl("id_confidence_measure\\[1\\]", mtd)))
})

test_that("write_mztab contact info is emitted when provided", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  out <- file.path(tmpdir, "contact.mztab")

  write_mztab(
    input = results,
    output = out,
    contact = list(
      name = "Jane Doe",
      email = "jane@example.com",
      affiliation = "Example University"
    )
  )

  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\t", lines, value = TRUE)
  expect_true(any(grepl("contact\\[1\\]-name.*Jane Doe", mtd)))
  expect_true(any(grepl("contact\\[1\\]-email.*jane@example.com", mtd)))
  expect_true(any(grepl("contact\\[1\\]-affiliation.*Example University", mtd)))
})

test_that("write_mztab xrefs enrichment populates uri from Wikidata", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "xrefs_ann.tsv")
  out <- file.path(tmpdir, "xrefs.mztab")
  xrefs_tsv <- file.path(tmpdir, "xrefs.tsv")

  # Annotation with a known InChIKey connectivity layer
  df <- data.frame(
    feature_id = "F1",
    feature_mz = "180.1",
    feature_rt = "1.0",
    candidate_structure_name = "Caffeine",
    candidate_structure_inchikey_connectivity_layer = "RYYVLZVUVIJVGH",
    candidate_structure_molecular_formula = "C8H10N4O2",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    score_final = "0.9",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  # Minimal xrefs fixture (InChIKey connectivity layer → Wikidata QID)
  xrefs_df <- data.frame(
    inchikey = "RYYVLZVUVIJVGH",
    prefix = "wikidata",
    id = "Q60235",
    stringsAsFactors = FALSE
  )
  write.table(xrefs_df, xrefs_tsv, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out, xrefs_file = xrefs_tsv)
  lines <- readLines(out, warn = FALSE)

  # SME uri should contain the Wikidata URL
  seh_line <- lines[grep("^SEH\t", lines)[[1L]]]
  seh_cols <- strsplit(seh_line, "\t", fixed = TRUE)[[1L]][-1L]
  sme_line <- lines[grep("^SME\t", lines)[[1L]]]
  sme_vals <- strsplit(sme_line, "\t", fixed = TRUE)[[1L]][-1L]

  uri_pos <- which(seh_cols == "uri")
  expect_length(uri_pos, 1L)
  uri_val <- sme_vals[uri_pos]
  expect_true(
    grepl("wikidata", uri_val, ignore.case = TRUE) ||
      grepl("Q60235", uri_val),
    info = paste("Expected Wikidata URI, got:", uri_val)
  )
})

test_that("write_mztab xrefs adds additional database[n] blocks for ChEBI", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "db_ann.tsv")
  out <- file.path(tmpdir, "db_extra.mztab")
  xrefs_tsv <- file.path(tmpdir, "db_xrefs.tsv")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "181.1",
    feature_rt = "1.0",
    candidate_structure_name = "Caffeine",
    candidate_structure_inchikey_connectivity_layer = "RYYVLZVUVIJVGH",
    candidate_structure_molecular_formula = "C8H10N4O2",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    score_final = "0.9",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  # Provide ChEBI xref → should trigger database[2] registration
  xrefs_df <- data.frame(
    inchikey = "RYYVLZVUVIJVGH",
    prefix = "chebi",
    id = "27732",
    stringsAsFactors = FALSE
  )
  write.table(xrefs_df, xrefs_tsv, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out, xrefs_file = xrefs_tsv)
  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\t", lines, value = TRUE)

  expect_true(
    any(grepl("database\\[2\\]\\t", mtd)),
    info = "Expected database[2] registration for ChEBI"
  )
  expect_true(any(grepl("ChEBI|chebi|CHEBI", mtd, ignore.case = TRUE)))
})

test_that("write_mztab prefers prefixed database_identifier from xrefs and preserves source InChIKey", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "dbid_ann.tsv")
  out <- file.path(tmpdir, "dbid_prefixed.mztab")
  xrefs_tsv <- file.path(tmpdir, "dbid_xrefs.tsv")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "181.1",
    feature_rt = "1.0",
    candidate_structure_name = "Caffeine",
    candidate_structure_inchikey_connectivity_layer = "RYYVLZVUVIJVGH",
    candidate_structure_molecular_formula = "C8H10N4O2",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    score_final = "0.9",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  xrefs_df <- data.frame(
    inchikey = "RYYVLZVUVIJVGH",
    prefix = "chebi",
    id = "27732",
    stringsAsFactors = FALSE
  )
  write.table(xrefs_df, xrefs_tsv, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out, xrefs_file = xrefs_tsv)
  lines <- readLines(out, warn = FALSE)

  seh <- lines[grep("^SEH\\t", lines)[[1L]]]
  sme <- lines[grep("^SME\\t", lines)[[1L]]]
  seh_cols <- strsplit(seh, "\t", fixed = TRUE)[[1L]][-1L]
  sme_vals <- strsplit(sme, "\t", fixed = TRUE)[[1L]][-1L]

  db_pos <- which(seh_cols == "database_identifier")
  ik_pos <- which(
    seh_cols == "opt_global_candidate_structure_inchikey_connectivity_layer"
  )
  expect_length(db_pos, 1L)
  expect_length(ik_pos, 1L)
  expect_identical(sme_vals[[db_pos]], "CHEBI:27732")
  expect_identical(sme_vals[[ik_pos]], "RYYVLZVUVIJVGH")
})

test_that(".mztab_build_xrefs_index returns NULL for missing file", {
  expect_null(.mztab_build_xrefs_index(NULL))
  expect_null(.mztab_build_xrefs_index("nonexistent_file.tsv"))
})

test_that(".mztab_pick_best_uri prefers Wikidata over ChEBI", {
  rows <- data.frame(
    prefix = c("chebi", "wikidata"),
    id = c("12345", "Q99999"),
    stringsAsFactors = FALSE
  )
  uri <- .mztab_pick_best_uri(rows)
  expect_match(uri, "wikidata", ignore.case = TRUE)
})

test_that(".mztab_pick_best_uri handles single row correctly", {
  rows <- data.frame(
    prefix = "hmdb",
    id = "HMDB0000001",
    stringsAsFactors = FALSE
  )
  uri <- .mztab_pick_best_uri(rows)
  expect_match(uri, "hmdb", ignore.case = TRUE)
  expect_match(uri, "HMDB0000001")
})

test_that("write_mztab ms_run_format and ms_run_id_format are emitted when set", {
  tmpdir <- .make_mztab_test_dir()
  results <- .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  out <- file.path(tmpdir, "format.mztab")

  write_mztab(
    input = results,
    output = out,
    ms_run_format = "[MS, MS:1000584, mzML file, ]",
    ms_run_id_format = "[MS, MS:1000776, scan number only nativeID format, ]"
  )

  lines <- readLines(out, warn = FALSE)
  mtd <- grep("^MTD\t", lines, value = TRUE)

  expect_true(any(grepl("ms_run\\[1\\]-format.*MS:1000584", mtd)))
  expect_true(any(grepl("ms_run\\[1\\]-id_format.*MS:1000776", mtd)))
})

test_that("write_mztab theoretical_neutral_mass is rounded to 6 decimal places when available", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "mass.tsv")
  out <- file.path(tmpdir, "mass.mztab")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "195.09",
    feature_rt = "2.0",
    candidate_structure_name = "Cmpd",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_molecular_formula = "C9H10N2O",
    candidate_structure_exact_mass = "162.0793",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    score_final = "0.8",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  smh_line <- lines[grep("^SMH\t", lines)[[1L]]]
  smh_cols <- strsplit(smh_line, "\t", fixed = TRUE)[[1L]][-1L]
  sml_line <- lines[grep("^SML\t", lines)[[1L]]]
  sml_vals <- strsplit(sml_line, "\t", fixed = TRUE)[[1L]][-1L]

  mass_pos <- which(smh_cols == "theoretical_neutral_mass")
  expect_length(mass_pos, 1L)
  mass_val <- sml_vals[mass_pos]
  # Should be a numeric string, not "null"
  expect_false(mass_val == "null", info = "Neutral mass should not be null")
  expect_true(nchar(mass_val) > 0L)
  expect_true(!is.na(suppressWarnings(as.numeric(mass_val))))
})

test_that("write_mztab SMF exp_mass_to_charge matches feature_mz", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 1L)
  out <- file.path(tmpdir, "out.mztab")

  write_mztab(input = results, output = out)

  lines <- readLines(out, warn = FALSE)
  sfh_line <- lines[grep("^SFH\t", lines)[[1L]]]
  sfh_cols <- strsplit(sfh_line, "\t", fixed = TRUE)[[1L]][-1L]
  mz_pos <- which(sfh_cols == "exp_mass_to_charge")

  smf_lines <- lines[grep("^SMF\t", lines)]
  for (ln in smf_lines) {
    vals <- strsplit(ln, "\t", fixed = TRUE)[[1L]][-1L]
    expect_true(nzchar(vals[mz_pos]) && vals[mz_pos] != "null")
  }
})

test_that("write_mztab SME identification_method is valid Param syntax", {
  tmpdir <- withr::local_tempdir()
  results <- .make_tima_results(tmpdir, n_features = 2L, n_candidates = 2L)
  out <- file.path(tmpdir, "out.mztab")

  write_mztab(input = results, output = out)

  lines <- readLines(out, warn = FALSE)
  seh_line <- lines[grep("^SEH\t", lines)[[1L]]]
  seh_cols <- strsplit(seh_line, "\t", fixed = TRUE)[[1L]][-1L]
  id_pos <- which(seh_cols == "identification_method")

  sme_lines <- lines[grep("^SME\t", lines)]
  for (ln in sme_lines) {
    vals <- strsplit(ln, "\t", fixed = TRUE)[[1L]][-1L]
    method <- vals[id_pos]
    # Must be a Param: starts with "[" and ends with "]"
    expect_match(
      method,
      "^\\[.*\\]$",
      info = paste("bad identification_method:", method)
    )
  }
})

test_that("write_mztab exports extra filtered-result columns as opt_global fields", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "ann_extra.tsv")
  out <- file.path(tmpdir, "out_extra.mztab")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "101.0",
    feature_rt = "1.0",
    candidate_structure_name = "Cmpd",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_molecular_formula = "C5H10O",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    candidate_score_sirius_tree = "66.4",
    candidate_structure_organism_occurrence_closest = "Biota",
    score_final = "0.9",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  seh_line <- lines[grep("^SEH\\t", lines)[[1L]]]
  expect_true(grepl(
    "opt_global_candidate_score_sirius_tree",
    seh_line,
    fixed = TRUE
  ))
  expect_true(grepl(
    "opt_global_candidate_structure_organism_occurrence_closest",
    seh_line,
    fixed = TRUE
  ))
})

test_that("write_mztab maps InChI and derives charge from adduct", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "ann.tsv")
  out <- file.path(tmpdir, "out.mztab")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "101.0",
    feature_rt = "1.0",
    candidate_structure_name = "Cmpd",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_molecular_formula = "C5H10O",
    candidate_structure_exact_mass = "86.07",
    candidate_structure_inchi = "InChI=1S/C5H10O/c1-2-3-4-5-6/h2-5H2,1H3",
    candidate_adduct = "[M+2H]2+",
    candidate_library = "spectral",
    score_final = "0.9",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  seh_line <- lines[grep("^SEH\\t", lines)[[1L]]]
  seh_cols <- strsplit(seh_line, "\t", fixed = TRUE)[[1L]][-1L]
  sme_line <- lines[grep("^SME\\t", lines)[[1L]]]
  sme_vals <- strsplit(sme_line, "\t", fixed = TRUE)[[1L]][-1L]

  pos_inchi <- which(seh_cols == "inchi")
  pos_charge <- which(seh_cols == "charge")
  expect_true(length(pos_inchi) == 1L)
  expect_true(length(pos_charge) == 1L)
  expect_true(grepl("^InChI=", sme_vals[pos_inchi]))
  expect_identical(sme_vals[pos_charge], "2")
})

test_that("write_mztab exports id_confidence_measure[4] only when spectral similarity exists", {
  tmpdir <- withr::local_tempdir()
  in_yes <- file.path(tmpdir, "with_similarity.tsv")
  out_yes <- file.path(tmpdir, "with_similarity.mztab")
  in_no <- file.path(tmpdir, "without_similarity.tsv")
  out_no <- file.path(tmpdir, "without_similarity.mztab")

  df_yes <- data.frame(
    feature_id = "F1",
    feature_mz = "150.1",
    feature_rt = "1.0",
    candidate_structure_name = "Cmpd",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_structure_molecular_formula = "C6H6O",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    candidate_score_similarity = "0.88",
    score_final = "0.9",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df_yes, in_yes, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_yes, output = out_yes)
  lines_yes <- readLines(out_yes, warn = FALSE)
  mtd_yes <- grep("^MTD\\t", lines_yes, value = TRUE)
  seh_yes <- lines_yes[grep("^SEH\\t", lines_yes)[[1L]]]
  expect_true(any(grepl("^MTD\\tid_confidence_measure\\[4\\]\\t", mtd_yes)))
  expect_true(grepl("id_confidence_measure[4]", seh_yes, fixed = TRUE))

  df_no <- subset(df_yes, select = -candidate_score_similarity)
  write.table(df_no, in_no, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_no, output = out_no)
  lines_no <- readLines(out_no, warn = FALSE)
  mtd_no <- grep("^MTD\\t", lines_no, value = TRUE)
  seh_no <- lines_no[grep("^SEH\\t", lines_no)[[1L]]]
  expect_false(any(grepl("^MTD\\tid_confidence_measure\\[4\\]\\t", mtd_no)))
  expect_false(grepl("id_confidence_measure[4]", seh_no, fixed = TRUE))
})

test_that("write_mztab keeps feature_* optional columns in SMF, not SME", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "feature_opt.tsv")
  out <- file.path(tmpdir, "feature_opt.mztab")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "120.0",
    feature_rt = "0.5",
    feature_entropy = "0.42",
    candidate_structure_name = "Cmpd",
    candidate_structure_inchikey_connectivity_layer = "ABCDEFGHIJKLMN",
    candidate_adduct = "[M+H]+",
    candidate_library = "spectral",
    candidate_score_custom = "12.3",
    score_final = "0.95",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  sfh <- lines[grep("^SFH\\t", lines)[[1L]]]
  seh <- lines[grep("^SEH\\t", lines)[[1L]]]

  expect_true(grepl("opt_global_feature_entropy", sfh, fixed = TRUE))
  expect_false(grepl("opt_global_feature_entropy", seh, fixed = TRUE))
  expect_true(grepl("opt_global_candidate_score_custom", seh, fixed = TRUE))
})

test_that("write_mztab creates SME rows from sparse annotation signals beyond name and InChIKey", {
  tmpdir <- withr::local_tempdir()
  in_path <- file.path(tmpdir, "sparse_annotation.tsv")
  out <- file.path(tmpdir, "sparse_annotation.mztab")

  df <- data.frame(
    feature_id = "F1",
    feature_mz = "180.1",
    feature_rt = "1.2",
    candidate_structure_molecular_formula = "C7H8O",
    candidate_adduct = "[M+H]+",
    candidate_library = "TIMA MS1",
    rank_final = "1",
    stringsAsFactors = FALSE
  )
  write.table(df, in_path, sep = "\t", row.names = FALSE, quote = FALSE)

  write_mztab(input = in_path, output = out)
  lines <- readLines(out, warn = FALSE)

  expect_length(grep("^SME\\t", lines), 1L)
})

test_that("mztab helpers deduplicate SML tuples, compute ambiguity codes, and preserve adduct names", {
  charges <- .mztab_charge_from_adduct(c(
    "[M+H]+",
    "[M+2H]2+",
    "[M-H]-",
    "[M+H]+",
    "null"
  ))
  expect_identical(
    unname(charges),
    c("1", "2", "-1", "1", "null")
  )
  expect_identical(
    names(charges),
    c("[M+H]+", "[M+2H]2+", "[M-H]-", "[M+H]+", "null")
  )

  expect_identical(
    .mztab_escape(c("clean", "with\ttab\nand\rcr", "also clean")),
    c("clean", "with tab and cr", "also clean")
  )

  smf <- tidytable::tidytable(
    SMF_ID = c("1", "2", "3", "4"),
    feature_id = c("F1", "F2", "F3", "F4")
  )
  sme <- tidytable::tidytable(
    SME_ID = c("10", "11", "11", "20", "21", "30", "31", "40"),
    feature_id = c("F1", "F1", "F1", "F2", "F2", "F3", "F3", "F4"),
    database_identifier = c(
      "IK1",
      "IK2",
      "IK2",
      "IK1",
      "IK1",
      "IK1",
      "IK2",
      "IK1"
    ),
    chemical_formula = c(
      "C6H12O6",
      "C6H12O6",
      "C6H12O6",
      "C6H12O6",
      "C6H12O6",
      "C6H12O6",
      "C7H14O6",
      "C6H12O6"
    ),
    smiles = "CCO",
    inchi = "null",
    chemical_name = c("A", "B", "B", "A", "A", "A", "B", "A"),
    uri = "null",
    adduct_ion = "[M+H]+",
    identification_method = c(
      "[, , spectral library matching, ]",
      "[, , spectral library matching, ]",
      "[, , spectral library matching, ]",
      "[, , spectral library matching, ]",
      "[, , exact mass database search, ]",
      "[, , spectral library matching, ]",
      "[, , exact mass database search, ]",
      "[, , spectral library matching, ]"
    ),
    rank = c("2", "1", "1", "1", "2", "1", "2", "1"),
    `id_confidence_measure[1]` = c(
      "0.6",
      "0.9",
      "0.8",
      "0.85",
      "0.5",
      "0.9",
      "0.4",
      "0.75"
    )
  )
  res_df <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2"),
    score_final = c("0.6", "0.9"),
    candidate_structure_exact_mass = c("180.063388", "194.079038")
  )

  sml <- .mztab_build_sml(res_df, smf, sme)
  expect_identical(sml$database_identifier[[1L]], "IK2|IK1")
  expect_false("SME_ID_REFS" %in% names(sml))
  expect_identical(
    sml$theoretical_neutral_mass[[1L]],
    "194.079038|180.063388"
  )
  expect_identical(sml$best_id_confidence_value[[1L]], "0.9")

  smf_ref <- .mztab_refresh_smf_sme_refs(smf, sme)
  expect_identical(smf_ref$SME_ID_REFS, c("10|11", "20|21", "30|31", "40"))
  expect_identical(
    smf_ref$SME_ID_REF_ambiguity_code,
    c("1", "2", "3", "null")
  )
})

test_that("write_mztab handles get_params failure when base_mztab is NULL", {
  td <- withr::local_tempdir()
  in_tsv <- file.path(td, "ann.tsv")
  out_mztab <- file.path(td, "out.mztab")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = "F1",
      feature_mz = 195.0877,
      feature_rt = 1.5
    ),
    in_tsv,
    sep = "\t"
  )

  with_mocked_bindings(
    get_params = function(...) stop("no params in temp dir"),
    {
      res <- write_mztab(
        input = in_tsv,
        output = out_mztab,
        base_mztab = NULL
      )
      expect_identical(
        normalizePath(res, mustWork = FALSE),
        normalizePath(out_mztab, mustWork = FALSE)
      )
      expect_true(file.exists(out_mztab))
    }
  )
})

test_that("write_mztab preserves UTF-8 and latin1 text without truncation under C locale", {
  withr::local_locale(c(LC_CTYPE = "C"))
  rm(list = ls(envir = .mztab_schema_cache), envir = .mztab_schema_cache)
  rm(
    list = ls(envir = .mztab_schema_catalog_cache),
    envir = .mztab_schema_catalog_cache
  )

  td <- withr::local_tempdir()
  in_tsv <- file.path(td, "ann.tsv")
  out_mztab <- file.path(td, "utf8_c_locale.mztab")
  lat_out <- file.path(td, "latin1_c_locale.txt")
  name_utf8 <- "6-Deoxy-alpha-L-talopyranose $ \u03b2-L-fucopyranose"
  Encoding(name_utf8) <- "UTF-8"
  class_unk <- "Apocarotenoids (\u03b2-)"
  Encoding(class_unk) <- "unknown"
  note_lat1 <- "caf\xe9"
  Encoding(note_lat1) <- "latin1"

  results_tbl <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    feature_mz = c(164.0685, 208.1463),
    feature_rt = c(1.2, 2.4),
    candidate_structure_name = c(name_utf8, "beta-Ionone"),
    candidate_structure_tax_npc_03cla = c(
      class_unk,
      "Apocarotenoids (\u03b5-)"
    ),
    candidate_structure_inchikey_connectivity_layer = c(
      "SHZGCJCMOBCMKK",
      "HFRZSVYKDDZRQY"
    ),
    candidate_structure_molecular_formula = c("C6H12O5", "C13H20O"),
    candidate_adduct = c("[M-H]1-", "[M-H]1-"),
    score_final = c(0.9, 0.8),
    rank_final = c(1L, 1L)
  )
  tidytable::fwrite(results_tbl, in_tsv, sep = "\t")

  expect_no_warning({
    catalog <- .mztab_schema_catalog()
    expect_true("required_columns" %in% names(catalog))
    write_mztab(
      input = in_tsv,
      output = out_mztab,
      title = "Apocarotenoids (\u03b2-) \u03b5-test"
    )
    lat_con <- file(lat_out, open = "wb")
    tryCatch(
      .mztab_write_lines(c(name_utf8, class_unk, note_lat1), lat_con),
      finally = close(lat_con)
    )
  })

  lines <- readLines(out_mztab, warn = FALSE, encoding = "UTF-8")
  sml_lines <- grep("^SML\t", lines, value = TRUE)
  sme_lines <- grep("^SME\t", lines, value = TRUE)
  smh_line <- grep("^SMH\t", lines, value = TRUE)
  seh_line <- grep("^SEH\t", lines, value = TRUE)

  expect_length(sml_lines, 2L)
  expect_length(sme_lines, 2L)
  n_sml_cols <- length(strsplit(smh_line, "\t", fixed = TRUE)[[1L]])
  n_sme_cols <- length(strsplit(seh_line, "\t", fixed = TRUE)[[1L]])
  expect_true(all(
    lengths(strsplit(sml_lines, "\t", fixed = TRUE)) == n_sml_cols
  ))
  expect_true(all(
    lengths(strsplit(sme_lines, "\t", fixed = TRUE)) == n_sme_cols
  ))
  expect_true(any(grepl("\u03b2-L-fucopyranose", sml_lines, useBytes = TRUE)))
  expect_true(any(grepl("\u03b5-", sme_lines, useBytes = TRUE)))
  lat_raw <- readBin(lat_out, "raw", file.info(lat_out)$size)
  expect_identical(
    tail(lat_raw, 6L),
    as.raw(c(0x63L, 0x61L, 0x66L, 0xc3L, 0xa9L, 0x0aL))
  )
  lat_lines <- readLines(lat_out, warn = FALSE, encoding = "UTF-8")
  expect_length(lat_lines, 3L)
  expect_true(grepl("\u03b2-L-fucopyranose", lat_lines[[1L]], useBytes = TRUE))
  expect_true(grepl("\u03b2-", lat_lines[[2L]], useBytes = TRUE))
})

test_that("write_mztab formats spectra_ref to match declared id_format", {
  td <- withr::local_tempdir()
  in_tsv <- file.path(td, "sref_fmt.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = c("1000", "2000", "3000"),
      feature_mz = c(200.1, 201.1, 202.1),
      feature_rt = c(1.0, 2.0, 3.0),
      candidate_structure_name = c("A", "B", "C"),
      candidate_structure_inchikey_connectivity_layer = c(
        "AAAAAAAAAAAAAA",
        "BBBBBBBBBBBBBB",
        "CCCCCCCCCCCCCC"
      ),
      candidate_structure_molecular_formula = c(
        "C8H10O2",
        "C8H10O2",
        "C8H10O2"
      ),
      candidate_adduct = c("[M-H]1-", "[M-H]1-", "[M-H]1-"),
      candidate_spectrum_id = c("null", "scan=42", "ms_run[2]:scan=5"),
      score_final = c(0.9, 0.8, 0.7),
      rank_final = c(1L, 1L, 1L)
    ),
    in_tsv,
    sep = "\t"
  )

  extract_refs <- function(path) {
    lines <- readLines(path, warn = FALSE)
    seh <- strsplit(
      grep("^SEH\t", lines, value = TRUE)[[1L]],
      "\t",
      fixed = TRUE
    )[[1L]]
    ref_i <- which(seh == "spectra_ref")
    vapply(
      strsplit(grep("^SME\t", lines, value = TRUE), "\t", fixed = TRUE),
      `[[`,
      character(1L),
      ref_i
    )
  }

  out_scan <- file.path(td, "scan.mztab")
  write_mztab(input = in_tsv, output = out_scan)
  expect_identical(
    extract_refs(out_scan),
    c("ms_run[1]:scan=1000", "ms_run[1]:scan=42", "ms_run[2]:scan=5")
  )

  out_idx <- file.path(td, "idx.mztab")
  write_mztab(
    input = in_tsv,
    output = out_idx,
    ms_run_id_format = "[MS, MS:1000774, multiple peak list nativeID format, ]"
  )
  expect_identical(
    extract_refs(out_idx),
    c("ms_run[1]:index=1000", "ms_run[1]:scan=42", "ms_run[2]:scan=5")
  )

  out_none <- file.path(td, "none.mztab")
  write_mztab(
    input = in_tsv,
    output = out_none,
    ms_run_id_format = "[MS, MS:1000824, no nativeID format, ]"
  )
  expect_identical(
    extract_refs(out_none),
    c("ms_run[1]", "ms_run[1]", "ms_run[1]")
  )

  base_path <- file.path(td, "base.mztab")
  writeLines(
    c(
      "MTD\tmzTab-version\t2.1.0-M",
      "MTD\tmzTab-profile\tM+S+F",
      "MTD\tmzTab-ID\tBASE",
      "MTD\tcv[1]-label\tMS",
      "MTD\tcv[1]-full_name\tPSI-MS controlled vocabulary",
      "MTD\tcv[1]-version\t4.1.199",
      "MTD\tcv[1]-uri\thttps://raw.githubusercontent.com/HUPO-PSI/psi-ms-CV/master/psi-ms.obo",
      "MTD\tquantification_method\t[MS, MS:1001834, LC-MS label-free quantitation analysis, ]",
      "MTD\tsmall_molecule-quantification_unit\t[MS, MS:1001844, MS1 feature area, ]",
      "MTD\tsmall_molecule_feature-quantification_unit\t[MS, MS:1001844, MS1 feature area, ]",
      "MTD\tsample[1]\tS1",
      "MTD\tms_run[1]-location\thttps://example.org/a.cdf",
      "MTD\tms_run[1]-format\t[MS, MS:1002441, Andi-MS format, ]",
      "MTD\tms_run[1]-id_format\t[MS, MS:1000776, scan number only nativeID format, ]",
      "MTD\tassay[1]\tAssay_1",
      "MTD\tassay[1]-sample_ref\tsample[1]",
      "MTD\tassay[1]-ms_run_ref\tms_run[1]",
      "MTD\tstudy_variable_group[1]\t[, , grp, ]",
      "MTD\tstudy_variable[1]\tsv1",
      "",
      "SMH\tSML_ID\tSMF_ID_REFS\tdatabase_identifier\tchemical_formula\tsmiles\tinchi\tchemical_name\turi\ttheoretical_neutral_mass\tadduct_ions\treliability\tbest_id_confidence_measure\tbest_id_confidence_value",
      "SML\t1\t1\tnull\tnull\tnull\tnull\tnull\tnull\tnull\tnull\tnull\tnull\tnull",
      "",
      "SFH\tSMF_ID\tSME_ID_REFS\tSME_ID_REF_ambiguity_code\tadduct_ion\tisotopomer\texp_mass_to_charge\tcharge\tretention_time_in_seconds\tretention_time_in_seconds_start\tretention_time_in_seconds_end\tfeature_id",
      "SMF\t1\tnull\tnull\tnull\tnull\t200.1\t-1\t60\tnull\tnull\t1000"
    ),
    base_path
  )
  out_base <- file.path(td, "merged_sref.mztab")
  write_mztab(input = in_tsv, output = out_base, base_mztab = base_path)
  expect_identical(
    extract_refs(out_base),
    c("ms_run[1]:scan=1000", "ms_run[1]:scan=42", "ms_run[2]:scan=5")
  )
})

test_that("write_mztab expands pos/neg polarity abbreviations and treats character(0) optional params as NULL", {
  td <- withr::local_tempdir()
  results <- .make_tima_results(td, n_features = 1L, n_candidates = 1L)
  out_pos <- file.path(td, "pos.mztab")
  out_neg <- file.path(td, "neg.mztab")

  write_mztab(
    input = results,
    output = out_pos,
    instrument = character(0),
    polarity = "pos"
  )
  write_mztab(
    input = results,
    output = out_neg,
    instrument = character(0),
    polarity = "neg"
  )

  lines_pos <- readLines(out_pos, warn = FALSE)
  lines_neg <- readLines(out_neg, warn = FALSE)
  expect_true(any(grepl("positive scan", lines_pos, fixed = TRUE)))
  expect_true(any(grepl("negative scan", lines_neg, fixed = TRUE)))
  expect_false(any(grepl("^MTD\tinstrument", lines_pos)))
})

test_that(".mztab_write_edges_comments streams identical lines to .mztab_build_edges_comments", {
  td <- withr::local_tempdir()
  edges_path <- file.path(td, "edges.tsv")
  data.table::fwrite(
    data.table::data.table(
      feature_source = c("F1", "F2", "F3"),
      feature_target = c("F2", "F3", "F1"),
      score = c("0.8", NA_character_, "0.6")
    ),
    edges_path,
    sep = "\t"
  )

  expected <- .mztab_build_edges_comments(edges_path)
  out_file <- file.path(td, "streamed.txt")
  con <- file(out_file, open = "wb")
  .mztab_write_edges_comments(con, edges_path, chunk_size = 2L)
  close(con)
  actual <- readLines(out_file, warn = FALSE)
  expect_identical(actual[seq_along(expected)], expected)
})

test_that(".mztab_write_edges_comments covers empty, passthrough, large, and escaped inputs", {
  td <- withr::local_tempdir()
  stream <- function(path, ...) {
    out_file <- tempfile(tmpdir = td)
    con <- file(out_file, open = "wb")
    .mztab_write_edges_comments(con, path, ...)
    close(con)
    readLines(out_file, warn = FALSE)
  }

  empty_path <- file.path(td, "empty.tsv")
  writeLines("feature_source\tfeature_target", empty_path)
  empty_line <- "COM\tTIMA edges\tedges_file present but empty"
  expect_identical(stream(empty_path), c(empty_line, ""))
  expect_length(stream(empty_path, passthrough_lines = empty_line), 0L)

  esc_path <- file.path(td, "escaped.tsv")
  data.table::fwrite(
    data.table::data.table(
      feature_source = c("F1", "F2"),
      feature_target = c("F2", "F1"),
      label = c("a\\b", "plain")
    ),
    esc_path,
    sep = "\t"
  )
  expected <- .mztab_build_edges_comments(esc_path)
  escaped <- stream(esc_path)
  expect_identical(escaped[seq_along(expected)], expected)
  expect_true(any(grepl("a\\\\\\\\b", escaped)))

  # Header already passed through: only missing rows are re-emitted
  expect_identical(
    stream(esc_path, passthrough_lines = expected[[1L]]),
    c(expected, "")
  )
  expect_length(stream(esc_path, passthrough_lines = expected), 0L)

  big_path <- file.path(td, "big.tsv")
  data.table::fwrite(
    data.table::data.table(
      feature_source = sprintf("F%d", seq_len(501L)),
      feature_target = sprintf("G%d", seq_len(501L))
    ),
    big_path,
    sep = "\t"
  )
  big <- stream(big_path, chunk_size = 200L)
  expect_identical(
    big[[1L]],
    "COM\tTIMA edges\trows=501; cols=feature_source|feature_target"
  )
  expect_identical(sum(startsWith(big, "COM\tTIMA edge\t{")), 501L)
})

test_that("write_mztab rejects empty character input path cleanly", {
  expect_error(
    write_mztab(input = character(0), output = withr::local_tempfile()),
    regexp = "."
  )
})

## Stage helpers ----

test_that(".write_mztab_scalar_chr keeps the first value or NULL", {
  expect_identical(.write_mztab_scalar_chr(c("a", "b"), "x"), "a")
  expect_identical(.write_mztab_scalar_chr("a", "x"), "a")
  expect_null(.write_mztab_scalar_chr(NULL, "x"))
  expect_null(.write_mztab_scalar_chr(character(0), "x"))
  expect_identical(
    .write_mztab_scalar_chr(character(0), "x", allow_null = FALSE),
    character(0)
  )
  expect_identical(.write_mztab_scalar_chr(1:3, "x"), 1:3)
})

test_that(".write_mztab_coerce_params keeps names and NULL entries", {
  p <- .write_mztab_coerce_params(list(
    input = character(0),
    polarity = character(0),
    title = c("t1", "t2"),
    edges_file = NULL
  ))
  expect_identical(names(p), c("input", "polarity", "title", "edges_file"))
  expect_identical(p$input, character(0))
  expect_null(p$polarity)
  expect_identical(p$title, "t1")
  expect_null(p$edges_file)
  expect_identical(.write_mztab_coerce_params(list()), list())
})

test_that(".write_mztab_validate_params checks inputs and optional files", {
  tmp_in <- withr::local_tempfile(fileext = ".tsv")
  writeLines("feature_id\n1", tmp_in)
  ok <- list(input = tmp_in, output = "out.mztab")
  expect_null(.write_mztab_validate_params(ok))
  expect_error(
    .write_mztab_validate_params(list(input = tmp_in, output = 1)),
    class = "tima_error"
  )
  expect_error(
    .write_mztab_validate_params(c(ok, list(instrument = 1))),
    class = "tima_error"
  )
  expect_error(
    .write_mztab_validate_params(c(ok, list(edges_file = "missing.tsv"))),
    class = "tima_error"
  )
})

test_that(".write_mztab_normalize_polarity maps to positive/negative/NULL", {
  expect_identical(.write_mztab_normalize_polarity(" POS "), "positive")
  expect_identical(.write_mztab_normalize_polarity("neg"), "negative")
  expect_identical(.write_mztab_normalize_polarity("Negative"), "negative")
  expect_null(.write_mztab_normalize_polarity(NULL))
  expect_null(.write_mztab_normalize_polarity(NA_character_))
  expect_null(.write_mztab_normalize_polarity(""))
  expect_null(.write_mztab_normalize_polarity("null"))
  expect_null(.write_mztab_normalize_polarity("sideways"))
})

test_that(".write_mztab_resolve_base uses step params and validates", {
  tmp <- withr::local_tempfile(fileext = ".mztab")
  writeLines("MTD\tmzTab-version\t2.1.0-M", tmp)
  expect_identical(.write_mztab_resolve_base(tmp, NULL), tmp)
  sp <- list(files = list(mztab = list(raw = tmp)))
  expect_identical(.write_mztab_resolve_base(NULL, sp), tmp)
  expect_null(.write_mztab_resolve_base(NULL, list(files = list())))
  expect_error(
    .write_mztab_resolve_base("missing.mztab", NULL),
    class = "tima_error"
  )
})

test_that(".write_mztab_read_results reads rows and builds a skeleton", {
  tmp <- withr::local_tempfile(fileext = ".tsv")
  writeLines(c("feature_id\tfeature_mz", "1\t100.5", "2\tNA"), tmp)
  res <- .write_mztab_read_results(tmp)
  expect_identical(nrow(res), 2L)
  expect_identical(res$feature_mz, c("100.5", NA))

  empty <- withr::local_tempfile(fileext = ".tsv")
  writeLines("feature_id\tfeature_mz", empty)
  res0 <- .write_mztab_read_results(empty)
  expect_identical(nrow(res0), 0L)
  expect_true(all(c("feature_id", "feature_mz", "feature_rt") %in% names(res0)))
})

test_that(".write_mztab_effective_id_format falls back to base metadata", {
  meta <- data.frame(
    key = c("mzTab-version", "ms_run[1]-id_format"),
    value = c("2.1.0-M", "[MS, MS:1000776, scan number only nativeID format, ]")
  )
  expect_identical(
    .write_mztab_effective_id_format("null", meta),
    "[MS, MS:1000776, scan number only nativeID format, ]"
  )
  expect_identical(
    .write_mztab_effective_id_format(NULL, meta),
    "[MS, MS:1000776, scan number only nativeID format, ]"
  )
  expect_identical(.write_mztab_effective_id_format("fmt", meta), "fmt")
  expect_identical(.write_mztab_effective_id_format("null", NULL), "null")
  expect_identical(
    .write_mztab_effective_id_format("", meta[1L, , drop = FALSE]),
    ""
  )
})

test_that(".write_mztab_build_tables builds linked SML/SMF/SME tables", {
  tmpdir <- .make_mztab_test_dir()
  results <- .write_mztab_read_results(
    .make_tima_results(tmpdir, n_features = 2L, n_candidates = 1L)
  )
  tables <- .write_mztab_build_tables(results, NULL, NULL, "null")
  expect_identical(names(tables), c("sml", "smf", "sme"))
  expect_identical(nrow(tables$smf), 2L)
  expect_identical(nrow(tables$sme), 2L)

  empty <- tidytable::tidytable(
    feature_id = character(0),
    feature_mz = character(0),
    feature_rt = character(0)
  )
  tables0 <- .write_mztab_build_tables(empty, NULL, NULL, "null")
  expect_identical(nrow(tables0$smf), 0L)
  expect_identical(nrow(tables0$sme), 0L)
})

test_that(".write_mztab_metadata and .write_mztab_export write a text file", {
  tmpdir <- .make_mztab_test_dir()
  results <- .write_mztab_read_results(
    .make_tima_results(tmpdir, n_features = 1L, n_candidates = 1L)
  )
  tables <- .write_mztab_build_tables(results, NULL, NULL, "null")
  p <- list(
    title = "T",
    description = "D",
    software_version = "1.0",
    ms_run_location = "null",
    ms_run_format = "null",
    ms_run_id_format = "null"
  )
  out <- file.path(tmpdir, "stage.mztab")
  meta <- .write_mztab_metadata(p, out, NULL, NULL, tables, NULL)
  expect_true("stage" %in% meta$value)
  expect_null(.write_mztab_export(out, results, meta, tables, "COM\tx", NULL))
  lines <- readLines(out)
  expect_identical(lines[[1L]], "MTD\tmzTab-version\t2.1.0-M")
  expect_true(any(startsWith(lines, "SMH\t")))
  expect_true(any(startsWith(lines, "SFH\t")))
  expect_true(any(startsWith(lines, "SEH\t")))
  expect_true("COM\tx" %in% lines)
})

test_that(".mztab_mark_utf8, .mztab_prepare_df_for_write, and .write_mztab_write_text handle edge inputs", {
  lat1 <- iconv("caf\u00e9", from = "UTF-8", to = "latin1")
  utf8_out <- .mztab_mark_utf8(lat1)
  expect_identical(Encoding(utf8_out), "UTF-8")
  expect_identical(utf8_out, "caf\u00e9")

  expect_null(.mztab_prepare_df_for_write(data.frame(feature_id = "F1")))
  prep <- .mztab_prepare_df_for_write(data.frame(
    feature_id = c("F1", "F2"),
    num_col = c(1.12345678, 2.5),
    int_col = c(1L, 2L),
    chr_col = c(NA_character_, ""),
    stringsAsFactors = FALSE
  ))
  expect_identical(names(prep), c("num_col", "int_col", "chr_col"))
  expect_equal(prep$num_col, c(1.123457, 2.5), tolerance = 1e-12)
  expect_identical(prep$int_col, c(1L, 2L))
  expect_identical(prep$chr_col, c("null", "null"))

  out_empty_meta <- withr::local_tempfile(fileext = ".mztab")
  empty_res <- tidytable::tidytable(
    feature_id = character(0),
    feature_mz = character(0),
    feature_rt = character(0)
  )
  expect_null(.write_mztab_write_text(
    output = out_empty_meta,
    results = empty_res,
    metadata_table = data.frame(
      key = character(0),
      value = character(0),
      stringsAsFactors = FALSE
    ),
    tables = list(
      sml = tidytable::tidytable(),
      smf = tidytable::tidytable(),
      sme = tidytable::tidytable()
    ),
    passthrough_lines = character(0),
    edges_file = NULL
  ))
  expect_true(file.exists(out_empty_meta))
})
