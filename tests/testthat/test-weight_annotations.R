# Test Suite: weight_annotations ----

library(testthat)

# Fixture staging ----

#' Stage weight_annotations test fixtures
#'
#' @param root Root directory for staging (created if needed)
#' @return Named list of file paths for all required inputs
stage_weight_annotations_fixtures <- function(
  root = temp_test_dir("weight_ann")
) {
  dir.create(root, recursive = TRUE, showWarnings = FALSE)

  # Copy fixtures to temp location
  ann_file <- file.path(root, "annotations.tsv")
  lib_file <- file.path(root, "library.tsv")
  comp_file <- file.path(root, "components.tsv")
  edges_file <- file.path(root, "edges.tsv")
  taxa_file <- file.path(root, "taxa.tsv")
  canopus_file <- file.path(root, "canopus.tsv")
  formula_file <- file.path(root, "formula.tsv")
  org_tax_file <- file.path(root, "taxonomy_ott.tsv")
  output_file <- file.path(root, "weighted.tsv")

  copy_fixture_to("annotations_weighted.csv", ann_file)
  copy_fixture_to("library_weighted.csv", lib_file)
  # Ensure fixture library always contains non-empty tags for propagation tests.
  lib_df <- utils::read.csv(
    file = lib_file,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  if (!"tag" %in% names(lib_df)) {
    lib_df$tag <- "serum"
  } else {
    lib_df$tag[is.na(lib_df$tag) | lib_df$tag == ""] <- "serum"
  }
  utils::write.csv(lib_df, file = lib_file, row.names = FALSE)
  copy_fixture_to("components_weighted.csv", comp_file)
  copy_fixture_to("edges_weighted.csv", edges_file)
  copy_fixture_to("taxa_weighted.csv", taxa_file)
  copy_fixture_to("organism_taxonomy_gentiana.csv", org_tax_file)

  # Create empty canopus, formula files (required but can be empty)
  writeLines("feature_id", canopus_file)
  writeLines("feature_id", formula_file)

  list(
    tmpdir = root,
    library = lib_file,
    annotations = ann_file,
    components = comp_file,
    edges = edges_file,
    taxa = taxa_file,
    canopus = canopus_file,
    formula = formula_file,
    org_tax_ott = org_tax_file,
    output = output_file
  )
}

call_weight_annotations <- function(f, ..., include_scores = FALSE) {
  files <- list(
    library = f$library,
    annotations = f$annotations,
    components = f$components,
    edges = f$edges,
    taxa = f$taxa,
    canopus = f$canopus,
    formula = f$formula,
    org_tax_ott = f$org_tax_ott,
    output = f$output,
    pattern = "test"
  )
  weights <- NULL
  bio_scores <- NULL
  chemo_scores <- NULL
  candidates <- NULL
  thresholds <- NULL
  options <- NULL

  if (include_scores) {
    bio_raw <- default_bio_scores()
    names(bio_raw) <- sub("^score_biological_", "", names(bio_raw))
    chemo_raw <- default_chemo_scores()
    names(chemo_raw) <- sub("^score_chemical_", "", names(chemo_raw))
    candidates <- list(
      neighbors = 3L,
      final = 1L,
      best_percentile = 0.9
    )
    weights <- list(
      spectral = 0.2,
      chemical = 0.3,
      biological = 0.5
    )
    bio_scores <- bio_raw
    chemo_scores <- chemo_raw
    thresholds <- list(
      minimal_consistency = 0.6,
      minimal_ms1_bio = 0.6,
      minimal_ms1_chemo = 0.6,
      minimal_ms1_condition = "AND"
    )
    options <- list(
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = TRUE,
      summarize = FALSE,
      force = FALSE
    )
  }

  sections <- list(
    files = files,
    weights = weights,
    bio_scores = bio_scores,
    chemo_scores = chemo_scores,
    candidates = candidates,
    thresholds = thresholds,
    options = options
  )

  overrides <- list(...)
  for (nm in names(overrides)) {
    loc <- .WEIGHT_LEGACY_ARG_MAP[[nm]]
    if (is.null(sections[[loc[[1L]]]])) {
      sections[[loc[[1L]]]] <- list()
    }
    sections[[loc[[1L]]]][loc[[2L]]] <- list(overrides[[nm]])
  }

  params <- weight_annotations_params(
    files = sections$files,
    weights = sections$weights,
    bio_scores = sections$bio_scores,
    chemo_scores = sections$chemo_scores,
    candidates = sections$candidates,
    thresholds = sections$thresholds,
    options = sections$options,
    defaults = f$base_params
  )
  weight_annotations(params = params)
}

setup_weight_annotations_env <- function(.local_envir = parent.frame()) {
  fixtures <- stage_weight_annotations_fixtures()
  fixtures$base_params <- weight_annotations_params()
  withr::local_dir(new = fixtures$tmpdir, .local_envir = .local_envir)
  local_mocked_bindings(
    get_default_paths = function() {
      list(
        data = list(
          processed = list(path = file.path(fixtures$tmpdir, "processed"))
        )
      )
    },
    get_params = function(step) list(step = "prepare_params"),
    export_params = function(...) invisible(NULL),
    .package = "tima",
    .env = .local_envir
  )
  dir.create(
    file.path(fixtures$tmpdir, "processed"),
    recursive = TRUE,
    showWarnings = FALSE
  )
  fixtures
}

# Validation ----

test_that("weight_annotations() validates required file existence", {
  params <- weight_annotations_params(
    files = list(
      library = "nonexistent.tsv",
      annotations = "fake.tsv",
      components = "fake.tsv",
      edges = "fake.tsv",
      taxa = "fake.tsv",
      canopus = tempfile(),
      formula = tempfile(),
      output = tempfile(),
      pattern = "test"
    )
  )
  expect_error(
    weight_annotations(params = params),
    "Required file.*not found",
    class = "tima_validation_error"
  )
})

test_that("weight_annotations() validates weight sum", {
  fixtures <- stage_weight_annotations_fixtures()

  expect_error(
    call_weight_annotations(
      fixtures,
      weight_spectral = 0.5,
      weight_chemical = 0.5,
      weight_biological = 0.5 # Sum = 1.5, invalid
    ),
    "Weights must sum to 1",
    class = "tima_validation_error"
  )
})

test_that("weight_annotations() validates minimal_ms1_condition", {
  fixtures <- stage_weight_annotations_fixtures()

  expect_error(
    call_weight_annotations(
      fixtures,
      weight_spectral = 0.5,
      weight_chemical = 0.3,
      weight_biological = 0.2,
      minimal_ms1_condition = "INVALID"
    ),
    "Must be one of: OR, AND"
  )
})

test_that("weight_annotations() rejects negative weights", {
  fixtures <- stage_weight_annotations_fixtures()

  expect_error(
    call_weight_annotations(
      fixtures,
      weight_spectral = -0.1,
      weight_chemical = 0.6,
      weight_biological = 0.5
    ),
    "must be non-negative",
    class = "tima_validation_error"
  )
})

test_that("weight_annotations() rejects invalid logical parameters", {
  fixtures <- stage_weight_annotations_fixtures()

  expect_error(
    call_weight_annotations(
      fixtures,
      weight_spectral = 0.5,
      weight_chemical = 0.3,
      weight_biological = 0.2,
      ms1_only = "yes" # Should be logical
    ),
    "ms1_only must be a single TRUE or FALSE"
  )
})

test_that("weight_annotations() rejects invalid candidate counts", {
  fixtures <- stage_weight_annotations_fixtures()

  expect_error(
    call_weight_annotations(
      fixtures,
      weight_spectral = 0.5,
      weight_chemical = 0.3,
      weight_biological = 0.2,
      candidates_neighbors = 0 # Invalid: must be > 0
    ),
    "candidates_neighbors must be > 0"
  )
})

# Other paths ----

test_that("weight_annotations() runs successfully with minimal inputs", {
  fixtures <- setup_weight_annotations_env()

  warnings <- testthat::capture_warnings({
    result <- call_weight_annotations(
      fixtures,
      include_scores = TRUE,
      ms1_only = TRUE,
      compounds_names = TRUE,
      remove_ties = FALSE,
      summarize = TRUE
    )
  })

  expect_true(any(grepl(
    "no non-missing arguments to max; returning -Inf|Empty results table provided",
    warnings
  )))

  # Should return output paths
  expect_type(result, "character")
  expect_true(length(result) >= 1)
})

test_that("weight_annotations() gives no references of a homonymous genus", {
  fixtures <- setup_weight_annotations_env()
  library <- utils::read.csv(fixtures$library)
  library <- library[c(1L, 1L, seq_len(nrow(library))[-1L]), ]
  ranks <- grep("^organism_taxonomy_[0-9]", names(library))
  shrub <- c(
    "Eukaryota",
    "Archaeplastida",
    "Streptophyta",
    "Magnoliopsida",
    "Ericales",
    "Ericaceae",
    NA,
    "Pieris",
    "Pieris floribunda",
    NA
  )
  butterfly <- c(
    "Eukaryota",
    "Metazoa",
    "Arthropoda",
    "Insecta",
    "Lepidoptera",
    "Pieridae",
    NA,
    "Pieris",
    "Pieris rapae",
    NA
  )
  library[1L, ranks] <- as.list(shrub)
  library[2L, ranks] <- as.list(butterfly)
  library$reference_doi[1:2] <- c("10.1000/shrub", "10.1000/butterfly")
  utils::write.csv(library, fixtures$library, row.names = FALSE)

  annotations <- utils::read.csv(fixtures$annotations)
  annotations$candidate_structure_organism_occurrence_reference <- NULL
  utils::write.csv(annotations, fixtures$annotations, row.names = FALSE)

  taxa <- utils::read.csv(fixtures$taxa)
  sampled <- replace(shrub, 9L, "Pieris japonica")
  taxa[taxa$feature_id == "F1", -1L] <- as.list(c("Pieris japonica", sampled))
  utils::write.csv(taxa, fixtures$taxa, row.names = FALSE)

  result <- call_weight_annotations(fixtures, include_scores = TRUE)
  full <- utils::read.delim(result[["full"]])
  full <- full[
    full$feature_id == "F1" &
      full$candidate_structure_inchikey_connectivity_layer %in% "AAAAAAAAAAAAA",
  ]
  expect_identical(
    full$candidate_structure_organism_occurrence_closest,
    "Pieris"
  )
  expect_identical(
    full$candidate_structure_organism_occurrence_reference,
    "10.1000/shrub"
  )
})

test_that("weight_annotations() writes the result files it returns", {
  fixtures <- setup_weight_annotations_env()
  result <- call_weight_annotations(fixtures, include_scores = TRUE)
  expect_type(result, "character")
  expect_true(all(file.exists(result)))
})

test_that("weight_annotations() covers xrefs_file, duplicate/NA taxa feature_id, and missing needed_structures", {
  fixtures <- setup_weight_annotations_env()

  # 1. With NA feature_id in taxa_table and xrefs_file provided
  taxa_na <- file.path(fixtures$tmpdir, "taxa_na.tsv")
  taxa_orig <- tidytable::fread(fixtures$taxa)
  tidytable::fwrite(
    tidytable::bind_rows(
      taxa_orig,
      tidytable::tidytable(feature_id = NA_character_)
    ),
    taxa_na,
    sep = "\t"
  )
  xrefs_path <- file.path(fixtures$tmpdir, "xrefs.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_connectivity_layer = "IK1",
      xref = "X1"
    ),
    xrefs_path,
    sep = "\t"
  )

  res_na_xref <- call_weight_annotations(
    fixtures,
    include_scores = TRUE,
    taxa = taxa_na,
    xrefs_file = xrefs_path,
    pattern = "test_na"
  )
  expect_type(res_na_xref, "character")

  # 2. Duplicate feature_id in taxa_table -> triggers left_join fallback
  taxa_dup <- file.path(fixtures$tmpdir, "taxa_dup.tsv")
  tidytable::fwrite(
    tidytable::bind_rows(taxa_orig, taxa_orig[1L, ]),
    taxa_dup,
    sep = "\t"
  )
  res_dup <- call_weight_annotations(
    fixtures,
    include_scores = TRUE,
    taxa = taxa_dup,
    pattern = "test_dup"
  )
  expect_type(res_dup, "character")
})

test_that("weight_annotations() exports propagated tag columns", {
  fixtures <- setup_weight_annotations_env()
  result <- call_weight_annotations(
    fixtures,
    include_scores = TRUE,
    compounds_names = TRUE,
    remove_ties = FALSE,
    pattern = "tagtest"
  )

  full_path <- unname(result[["full"]])
  filtered_path <- unname(result[["filtered"]])
  mini_path <- sub("\\.tsv$", "_mini.tsv", full_path)

  expect_true(file.exists(full_path))
  expect_true(file.exists(filtered_path))
  expect_true(file.exists(mini_path))

  full_tbl <- tidytable::fread(full_path)
  filtered_tbl <- tidytable::fread(filtered_path)
  mini_tbl <- tidytable::fread(mini_path)

  expect_true(
    "candidate_structure_tag" %in% names(full_tbl)
  )
  expect_true(
    "candidate_structure_tag" %in% names(filtered_tbl)
  )
  expect_true("tag" %in% names(mini_tbl))

  expect_true(
    any(
      full_tbl$candidate_structure_tag == "foo",
      na.rm = TRUE
    ) ||
      any(
        filtered_tbl$candidate_structure_tag == "foo",
        na.rm = TRUE
      ) ||
      any(mini_tbl$tag == "foo", na.rm = TRUE)
  )
})

# rearrange_annotations ----

test_that("rearrange_annotations merges SIRIUS scores into spectral entries with same inchikey", {
  # Annotation table: spectral + SIRIUS entries for the same structure.
  # Glutamine (RWQNBRDOKXIBIV) is a real-world example where tautomers

  # produce different SMILES (amide vs enol form) but share the same
  # InChIKey connectivity layer.  The merge must succeed on InChIKey
  # even when the SMILES differ due to tautomerism.
  annotation_table <- tidytable::tidytable(
    feature_id = c("1", "1", "2"),
    feature_mz = c("147.0764", "147.0764", "200.0"),
    feature_rt = c("5.0", "5.0", "6.0"),
    candidate_library = c("ISDB", "SIRIUS", "SIRIUS"),
    candidate_spectrum_id = c("spec_1", NA_character_, NA_character_),
    candidate_adduct = c("[M+H]+", "[M+H]+", "[M+Na]+"),
    candidate_count_similarity_peaks_matched = c(
      "5",
      NA_character_,
      NA_character_
    ),
    candidate_score_similarity = c("0.85", NA_character_, NA_character_),
    candidate_spectrum_entropy = c(NA_character_, NA_character_, NA_character_),
    candidate_structure_name = c("L-Glutamine", "Glutamine", "Compound2"),
    candidate_structure_exact_mass = c("146.069", "146.069", "199.0"),
    candidate_structure_molecular_formula = c(
      "C5H10N2O3",
      "C5H10N2O3",
      "C8H10N2"
    ),
    candidate_structure_xlogp = c("-3.1", "-3.1", "1.0"),
    candidate_structure_inchikey_connectivity_layer = c(
      "RWQNBRDOKXIBIV",
      "RWQNBRDOKXIBIV",
      "UNIQUE123456"
    ),
    candidate_structure_inchikey_no_stereo = c(
      "RWQNBRDOKXIBIV-UHFFFAOYSA",
      "RWQNBRDOKXIBIV-UHFFFAOYSA",
      "UNIQUE123456-ZZZZZZZZZZ"
    ),
    # Tautomeric SMILES: amide form (spectral) vs enol form (SIRIUS)
    candidate_structure_smiles_no_stereo = c(
      "NC(=O)CCC(N)C(O)=O",
      "NC(O)=CCC(N)C(O)=O",
      "c1ccc2[nH]ccc2c1"
    ),
    candidate_structure_tax_npc_01pat = c(
      "Amino acids and Peptides",
      NA_character_,
      NA_character_
    ),
    candidate_structure_tax_npc_02sup = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_tax_npc_03cla = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_tax_cla_chemontid = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_tax_cla_01kin = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_tax_cla_02sup = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_tax_cla_03cla = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_tax_cla_04dirpar = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_organism_occurrence_closest = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_organism_occurrence_reference = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_structure_tag = c(NA_character_, NA_character_, NA_character_),
    candidate_structure_error_mz = c("0.001", "0.002", "0.003"),
    candidate_structure_error_rt = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_score_sirius_confidence = c(NA_character_, "0.9", "0.8"),
    candidate_score_sirius_csi = c(NA_character_, "-50", "-80"),
    candidate_score_sirius_msnovelist = c(NA_character_, "0.5", "0.3")
  )

  formula_table <- tidytable::tidytable(
    feature_id = c("1", "2"),
    feature_mz = c("147.0764", "200.0"),
    feature_rt = c("5.0", "6.0"),
    candidate_structure_molecular_formula = c("C5H10N2O3", "C8H10N2"),
    candidate_count_sirius_peaks_explained = c("10", "8"),
    candidate_score_sirius_intensity = c("0.95", "0.85"),
    candidate_score_sirius_isotope = c("0.99", "0.90"),
    candidate_score_sirius_sirius = c("-20", "-30"),
    candidate_score_sirius_tree = c("-15", "-25"),
    candidate_score_sirius_zodiac = c("0.8", "0.7")
  )

  canopus_table <- tidytable::tidytable(
    feature_id = c("1", "2"),
    feature_mz = c("147.0764", "200.0"),
    feature_rt = c("5.0", "6.0"),
    feature_spectrum_entropy = c("2.5", "3.0"),
    feature_spectrum_peaks = c("20", "30"),
    feature_pred_tax_npc_01pat_val = c("Amino acids and Peptides", "Alkaloids"),
    feature_pred_tax_npc_01pat_score = c("0.9", "0.8"),
    feature_pred_tax_npc_02sup_val = c(NA_character_, NA_character_),
    feature_pred_tax_npc_02sup_score = c(NA_character_, NA_character_),
    feature_pred_tax_npc_03cla_val = c(NA_character_, NA_character_),
    feature_pred_tax_npc_03cla_score = c(NA_character_, NA_character_),
    feature_pred_tax_cla_01kin_val = c(NA_character_, NA_character_),
    feature_pred_tax_cla_01kin_score = c(NA_character_, NA_character_),
    feature_pred_tax_cla_02sup_val = c(NA_character_, NA_character_),
    feature_pred_tax_cla_02sup_score = c(NA_character_, NA_character_),
    feature_pred_tax_cla_03cla_val = c(NA_character_, NA_character_),
    feature_pred_tax_cla_03cla_score = c(NA_character_, NA_character_),
    feature_pred_tax_cla_04dirpar_val = c(NA_character_, NA_character_),
    feature_pred_tax_cla_04dirpar_score = c(NA_character_, NA_character_)
  )

  edges_table <- tidytable::tidytable(
    feature_source = c("1", "2"),
    feature_spectrum_entropy = c("2.5", "3.0"),
    feature_spectrum_peaks = c("20", "30"),
    candidate_score_similarity = c("0.7", "0.6")
  )

  result <- rearrange_annotations(
    annotation_table = annotation_table,
    formula_table = formula_table,
    canopus_table = canopus_table,
    edges_table = edges_table
  )

  # Feature 1: spectral entry (ISDB, sim=0.85) and SIRIUS entry (CSI=-50)
  # share inchikey RWQNBRDOKXIBIV (glutamine).  The spectral entry wins in

  # table_1 (higher similarity).  SIRIUS scores should be MERGED into the
  # spectral entry despite different tautomeric SMILES.
  f1 <- result[
    result$feature_id == "1" &
      !is.na(result$candidate_structure_inchikey_connectivity_layer) &
      result$candidate_structure_inchikey_connectivity_layer ==
        "RWQNBRDOKXIBIV",
  ]

  # There should be exactly one row for feature_1 + RWQNBRDOKXIBIV
  expect_equal(nrow(f1), 1L)

  # The merged row should have BOTH spectral and SIRIUS scores
  expect_equal(f1$candidate_score_similarity, 0.85)
  expect_false(is.na(f1$candidate_score_sirius_csi))
  expect_equal(f1$candidate_score_sirius_csi, -50)
  expect_equal(f1$candidate_library, "ISDB")

  # Feature 2: SIRIUS-only entry (unique inchikey UNIQUE123456)
  f2 <- result[
    result$feature_id == "2" &
      !is.na(result$candidate_structure_inchikey_connectivity_layer) &
      result$candidate_structure_inchikey_connectivity_layer == "UNIQUE123456",
  ]

  expect_equal(nrow(f2), 1L)
  expect_false(is.na(f2$candidate_score_sirius_csi))
  expect_equal(f2$candidate_library, "SIRIUS")

  # Formula scores should be present
  expect_true("candidate_score_sirius_zodiac" %in% names(result))

  # CANOPUS predictions should be present

  expect_true("feature_pred_tax_npc_01pat_val" %in% names(result))
})

test_that("load_edges_table slices top N neighbors numerically per source", {
  tf <- temp_test_path("edges_slice.tsv")
  edges_df <- tidytable::tidytable(
    feature_source = c("F2", "F2", "F2", "F1", "F1"),
    feature_target = c("T1", "T2", "T3", "F1", "T4"),
    candidate_score_similarity = c(
      "0.15",
      "0.95",
      "0.50",
      NA_character_,
      "0.80"
    ),
    feature_spectrum_entropy = c("1.0", "1.0", "1.0", "2.0", "2.0"),
    feature_spectrum_peaks = c("10", "10", "10", "5", "5")
  )
  tidytable::fwrite(edges_df, tf, sep = "\t")

  res <- load_edges_table(tf, candidates_neighbors = 2L)
  f2_rows <- res[res$feature_source == "F2", ]
  expect_equal(f2_rows$feature_target, c("T2", "T3"))
  f1_rows <- res[res$feature_source == "F1", ]
  expect_equal(f1_rows$feature_target, c("T4", "F1"))
})

test_that("log_annotation_stats logs distinct feature-library-inchikey counts", {
  ann_df <- tidytable::tidytable(
    feature_id = c("1", "1", "1", "2", "3"),
    candidate_library = c("GNPS", "GNPS", "ISDB", "ISDB", "ISDB"),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK1",
      "IK1",
      "IK1",
      "IK2",
      NA_character_
    )
  )
  local_restore_lgr()
  log_file <- withr::local_tempfile(fileext = ".log")
  setup_logger(filename = log_file, threshold = 400)

  log_annotation_stats(ann_df)
  logged <- paste(readLines(log_file, warn = FALSE), collapse = "\n")
  expect_true(grepl("ISDB\\s+2\\s+66\\.67%", logged))
  expect_true(grepl("GNPS\\s+1\\s+33\\.33%", logged))

  # Also test when all inchikey connectivity layers are NA (length(keep) == 0L)
  ann_na <- tidytable::tidytable(
    feature_id = "1",
    candidate_library = "ISDB",
    candidate_structure_inchikey_connectivity_layer = NA_character_
  )
  expect_null(log_annotation_stats(ann_na))
})

test_that("validate_weight_annotations_inputs, load_annotation_tables, load_structure_organism_pairs, and load_edges_table cover all branches", {
  tmp_dir <- withr::local_tempdir()
  req_f <- file.path(tmp_dir, "req.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = c("1", "2", "3"),
      structure_inchikey_connectivity_layer = c("IK1", "IK2", "IK3"),
      organism_name = c("Org1", "Org2", "Org3")
    ),
    req_f,
    sep = "\t"
  )

  # 1. validate_weight_annotations_inputs: missing annotation file and non-numeric/NA weight
  expect_error(
    validate_weight_annotations_inputs(
      library = req_f,
      components = req_f,
      edges = req_f,
      taxa = req_f,
      annotations = c(req_f, file.path(tmp_dir, "missing_ann.tsv")),
      minimal_ms1_condition = "OR",
      weight_spectral = 0.5,
      weight_chemical = 0.3,
      weight_biological = 0.2,
      minimal_consistency = 0.5,
      minimal_ms1_bio = 0.5,
      minimal_ms1_chemo = 0.5,
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = FALSE,
      summarize = FALSE,
      force = FALSE,
      candidates_neighbors = 1L,
      candidates_final = 1L
    ),
    "Annotation file\\(s\\) not found",
    class = "tima_validation_error"
  )

  expect_error(
    validate_weight_annotations_inputs(
      library = req_f,
      components = req_f,
      edges = req_f,
      taxa = req_f,
      annotations = req_f,
      minimal_ms1_condition = "OR",
      weight_spectral = NA_real_,
      weight_chemical = 0.5,
      weight_biological = 0.5,
      minimal_consistency = 0.5,
      minimal_ms1_bio = 0.5,
      minimal_ms1_chemo = 0.5,
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = FALSE,
      summarize = FALSE,
      force = FALSE,
      candidates_neighbors = 1L,
      candidates_final = 1L
    ),
    "must be numeric and non-NA",
    class = "tima_validation_error"
  )

  # 2. load_annotation_tables: multiple files, ms1_only with sirius_confidence, all-pass, empty result, and read error
  ann1 <- file.path(tmp_dir, "ann1.tsv")
  ann2 <- file.path(tmp_dir, "ann2.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = c("1", "2"),
      candidate_score_similarity = c(NA_character_, NA_character_),
      candidate_score_sirius_csi = c(NA_character_, NA_character_),
      candidate_score_sirius_confidence = c("0", "0.8")
    ),
    ann1,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = "3",
      candidate_score_similarity = NA_character_,
      candidate_score_sirius_csi = NA_character_,
      candidate_score_sirius_confidence = NA_character_
    ),
    ann2,
    sep = "\t"
  )
  res_multi <- load_annotation_tables(c(ann1, ann2), ms1_only = TRUE)
  expect_identical(res_multi$feature_id, c("1", "3"))

  # All rows pass ms1_only filter (hits else branch rm(keep_mask))
  res_all_ms1 <- load_annotation_tables(ann2, ms1_only = TRUE)
  expect_identical(nrow(res_all_ms1), 1L)

  # No rows pass ms1_only filter (hits nrow == 0L warn)
  ann_ms2_only <- file.path(tmp_dir, "ann_ms2.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = "1",
      candidate_score_similarity = "0.9"
    ),
    ann_ms2_only,
    sep = "\t"
  )
  res_empty <- load_annotation_tables(ann_ms2_only, ms1_only = TRUE)
  expect_identical(nrow(res_empty), 0L)

  expect_error(
    load_annotation_tables(
      file.path(tmp_dir, "nonexistent_ann.tsv"),
      ms1_only = FALSE
    ),
    "Failed to load annotation files",
    class = "tima_runtime_error"
  )

  # 3. load_structure_organism_pairs: error path, needed_structures with/without stereo, 2-key join, and duplicate-key left_join fallback
  expect_error(
    load_structure_organism_pairs(
      library = file.path(tmp_dir, "nonexistent_lib.tsv"),
      str_stereo = NULL,
      org_tax_ott = NULL
    ),
    "Failed to load library file",
    class = "tima_runtime_error"
  )

  lib_path <- file.path(tmp_dir, "lib.tsv")
  stereo_path <- file.path(tmp_dir, "stereo.tsv")
  org_path <- file.path(tmp_dir, "org.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_connectivity_layer = c("IK1", "IK2"),
      structure_inchikey = c("IK1-A", "IK2-A"),
      organism_name = c("Org1", "Org2")
    ),
    lib_path,
    sep = "\t"
  )
  # 2-key join on (structure_inchikey_connectivity_layer, structure_inchikey)
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_connectivity_layer = c("IK1", "IK2"),
      structure_inchikey = c("IK1-A", "IK2-A"),
      structure_smiles_no_stereo = c("C", "CC")
    ),
    stereo_path,
    sep = "\t"
  )
  # Duplicate organism_name triggers left_join fallback
  tidytable::fwrite(
    tidytable::tidytable(
      organism_name = c("Org1", "Org1"),
      organism_taxonomy_01domain = c("Eukaryota", "Eukaryota")
    ),
    org_path,
    sep = "\t"
  )

  sop_with_stereo <- load_structure_organism_pairs(
    library = lib_path,
    str_stereo = stereo_path,
    org_tax_ott = org_path,
    needed_structures = "IK1"
  )
  expect_true(all(
    sop_with_stereo$structure_inchikey_connectivity_layer == "IK1"
  ))

  sop_no_stereo <- load_structure_organism_pairs(
    library = lib_path,
    str_stereo = NULL,
    org_tax_ott = NULL,
    needed_structures = "IK2"
  )
  expect_identical(
    sop_no_stereo$structure_inchikey_connectivity_layer,
    "IK2"
  )

  # 1-key join on structure_inchikey_connectivity_layer and unique organism_name
  stereo_1key_path <- file.path(tmp_dir, "stereo_1key.tsv")
  org_uniq_path <- file.path(tmp_dir, "org_uniq.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_connectivity_layer = c("IK1", "IK2"),
      structure_smiles_no_stereo = c("C", "CC")
    ),
    stereo_1key_path,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      organism_name = c("Org1", "Org2"),
      organism_taxonomy_01domain = c("Eukaryota", "Bacteria")
    ),
    org_uniq_path,
    sep = "\t"
  )
  sop_1key <- load_structure_organism_pairs(
    library = lib_path,
    str_stereo = stereo_1key_path,
    org_tax_ott = org_uniq_path
  )
  expect_identical(nrow(sop_1key), 2L)

  # 0-row library returns 0-row table with NULL sop_taxonomy_counts attr
  empty_lib_path <- file.path(tmp_dir, "empty_lib.tsv")
  writeLines(
    "structure_inchikey_connectivity_layer\tstructure_inchikey\torganism_name",
    empty_lib_path
  )
  sop_empty <- load_structure_organism_pairs(
    library = empty_lib_path,
    str_stereo = NULL,
    org_tax_ott = NULL
  )
  expect_identical(nrow(sop_empty), 0L)
  expect_null(attr(sop_empty, "sop_taxonomy_counts"))

  # Direct validate_weight_annotations_inputs happy path (with missing optional str_stereo), missing required file, negative weight, and sum != 1 errors
  expect_null(
    validate_weight_annotations_inputs(
      library = lib_path,
      org_tax_ott = org_uniq_path,
      str_stereo = file.path(tmp_dir, "missing_opt_stereo.tsv"),
      annotations = ann1,
      canopus = lib_path,
      formula = lib_path,
      components = lib_path,
      edges = lib_path,
      taxa = lib_path,
      candidates_neighbors = 1L,
      candidates_final = 1L,
      weight_spectral = 0.5,
      weight_chemical = 0.3,
      weight_biological = 0.2,
      minimal_consistency = 0.5,
      minimal_ms1_bio = 0.5,
      minimal_ms1_chemo = 0.5,
      minimal_ms1_condition = "OR",
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = FALSE,
      summarize = FALSE,
      force = FALSE
    )
  )
  expect_error(
    validate_weight_annotations_inputs(
      library = file.path(tmp_dir, "missing_req_lib.tsv"),
      org_tax_ott = org_uniq_path,
      str_stereo = NULL,
      annotations = ann1,
      canopus = lib_path,
      formula = lib_path,
      components = lib_path,
      edges = lib_path,
      taxa = lib_path,
      candidates_neighbors = 1L,
      candidates_final = 1L,
      weight_spectral = 0.5,
      weight_chemical = 0.3,
      weight_biological = 0.2,
      minimal_consistency = 0.5,
      minimal_ms1_bio = 0.5,
      minimal_ms1_chemo = 0.5,
      minimal_ms1_condition = "OR",
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = FALSE,
      summarize = FALSE,
      force = FALSE
    ),
    "Required file\\(s\\) not found",
    class = "tima_validation_error"
  )
  expect_error(
    validate_weight_annotations_inputs(
      library = lib_path,
      org_tax_ott = org_uniq_path,
      str_stereo = NULL,
      annotations = ann1,
      canopus = lib_path,
      formula = lib_path,
      components = lib_path,
      edges = lib_path,
      taxa = lib_path,
      candidates_neighbors = 1L,
      candidates_final = 1L,
      weight_spectral = -0.1,
      weight_chemical = 0.6,
      weight_biological = 0.5,
      minimal_consistency = 0.5,
      minimal_ms1_bio = 0.5,
      minimal_ms1_chemo = 0.5,
      minimal_ms1_condition = "OR",
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = FALSE,
      summarize = FALSE,
      force = FALSE
    ),
    "All weights must be non-negative",
    class = "tima_validation_error"
  )
  expect_error(
    validate_weight_annotations_inputs(
      library = lib_path,
      org_tax_ott = org_uniq_path,
      str_stereo = NULL,
      annotations = ann1,
      canopus = lib_path,
      formula = lib_path,
      components = lib_path,
      edges = lib_path,
      taxa = lib_path,
      candidates_neighbors = 1L,
      candidates_final = 1L,
      weight_spectral = 0.5,
      weight_chemical = 0.5,
      weight_biological = 0.5,
      minimal_consistency = 0.5,
      minimal_ms1_bio = 0.5,
      minimal_ms1_chemo = 0.5,
      minimal_ms1_condition = "OR",
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = FALSE,
      summarize = FALSE,
      force = FALSE
    ),
    "Weights must sum to 1",
    class = "tima_validation_error"
  )

  # 4. load_edges_table error path, missing similarity col, and .safe_fread_selected_columns empty selector fallback
  expect_error(
    load_edges_table(file.path(tmp_dir, "missing_edges.tsv"), 2L),
    "Failed to load edges file",
    class = "tima_runtime_error"
  )

  edges_nosim <- file.path(tmp_dir, "edges_nosim.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_source = c("F1", "F1"),
      feature_target = c("T1", "T2")
    ),
    edges_nosim,
    sep = "\t"
  )
  res_nosim <- load_edges_table(edges_nosim, 1L)
  expect_identical(res_nosim$feature_source, c("F1", "T1", "T2"))

  unmatched_cols_file <- file.path(tmp_dir, "unmatched.tsv")
  tidytable::fwrite(
    tidytable::tidytable(unrelated_col = c("a", "b")),
    unmatched_cols_file,
    sep = "\t"
  )
  res_unm <- .safe_fread_selected_columns(
    file = unmatched_cols_file,
    file_type = "unmatched test",
    selector = .select_edges_working_columns
  )
  expect_identical(res_unm$unrelated_col, c("a", "b"))
})

test_that("rearrange_annotations and export_results cover consume_input, join fallbacks, and export paths", {
  tmp_dir <- withr::local_tempdir()

  # 1. n_in == 1L with consume_input = FALSE and consume_input = TRUE, missing similarity col, identical no_stereo & connectivity_layer
  single_ann <- tidytable::tidytable(
    feature_id = "1",
    candidate_structure_inchikey_no_stereo = "IK1",
    candidate_structure_inchikey_connectivity_layer = "IK1",
    candidate_score_sirius_confidence = NA_character_,
    extra_drop_col = "drop_me"
  )
  empty_for <- tidytable::tidytable(feature_id = character(0))
  empty_can <- tidytable::tidytable(feature_id = character(0))
  empty_edg <- tidytable::tidytable(feature_source = character(0))

  res_single_copy <- rearrange_annotations(
    annotation_table = data.table::copy(single_ann),
    formula_table = empty_for,
    canopus_table = empty_can,
    edges_table = empty_edg,
    consume_input = FALSE
  )
  expect_identical(nrow(res_single_copy), 1L)

  res_single_consume <- rearrange_annotations(
    annotation_table = tidytable::tidytable(
      feature_id = "1",
      candidate_structure_inchikey_no_stereo = "IK1",
      candidate_structure_inchikey_connectivity_layer = "IK1",
      candidate_score_similarity = "0.9",
      candidate_score_sirius_csi = NA_character_,
      extra_drop_col = "drop_me"
    ),
    formula_table = empty_for,
    canopus_table = empty_can,
    edges_table = empty_edg,
    consume_input = TRUE
  )
  expect_identical(nrow(res_single_consume), 1L)
  expect_false("extra_drop_col" %in% names(res_single_consume))

  # 2. n_in > 1L with consume_input = TRUE when all rows are unique vs when duplicates exist,
  # plus 1-col formula join, duplicate formula join fallback, duplicate canopus join fallback, and edges metadata join
  ann_unique <- tidytable::tidytable(
    feature_id = c("1", "2"),
    candidate_structure_inchikey_no_stereo = c("IK1", "IK2"),
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2"),
    candidate_score_similarity = c("0.9", "0.8"),
    candidate_score_sirius_csi = c(NA_character_, NA_character_),
    extra_drop_col = c("x", "y")
  )
  for_1key <- tidytable::tidytable(
    feature_id = c("1", "2"),
    candidate_score_sirius_zodiac = c("0.95", "0.85")
  )
  can_dup <- tidytable::tidytable(
    feature_id = c("1", "1"),
    feature_pred_tax_npc_01pat_val = c("Path1", "Path1")
  )
  edg_meta <- tidytable::tidytable(
    feature_source = c("1", "2"),
    feature_spectrum_entropy = c("1.5", "2.5"),
    feature_spectrum_peaks = c("12", "24")
  )
  res_unique_consume <- rearrange_annotations(
    annotation_table = data.table::copy(ann_unique),
    formula_table = for_1key,
    canopus_table = can_dup,
    edges_table = edg_meta,
    consume_input = TRUE
  )
  expect_identical(nrow(res_unique_consume), 3L)
  expect_identical(
    res_unique_consume$candidate_score_sirius_zodiac,
    c("0.95", "0.95", "0.85")
  )
  expect_identical(
    res_unique_consume$feature_spectrum_entropy,
    c("1.5", "1.5", "2.5")
  )

  # Duplicate rows with consume_input = TRUE and duplicate 2-key formula_table (triggers left_join fallback)
  ann_dups <- tidytable::tidytable(
    feature_id = c("1", "1", NA_character_),
    candidate_structure_inchikey_no_stereo = c("IK1", "IK1", NA_character_),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK1",
      "IK1",
      NA_character_
    ),
    candidate_structure_molecular_formula = c(
      "C6H12O6",
      "C6H12O6",
      NA_character_
    ),
    candidate_score_similarity = c("0.9", "0.5", "0.1"),
    candidate_score_sirius_csi = c("-10", "-20", "-30"),
    extra_drop_col = c("a", "b", "c")
  )
  for_dup_2key <- tidytable::tidytable(
    feature_id = c("1", "1", NA_character_),
    candidate_structure_molecular_formula = c(
      "C6H12O6",
      "C6H12O6",
      NA_character_
    ),
    candidate_score_sirius_zodiac = c("0.99", "0.99", "0.10")
  )
  res_dups_consume <- rearrange_annotations(
    annotation_table = data.table::copy(ann_dups),
    formula_table = for_dup_2key,
    canopus_table = empty_can,
    edges_table = empty_edg,
    consume_input = TRUE
  )
  expect_true(nrow(res_dups_consume) >= 2L)

  # 3. export_results writes mini, filtered, and full tables
  local_mocked_bindings(
    get_default_paths = function() {
      list(data = list(processed = list(path = tmp_dir)))
    },
    # Would read the flags of weight_annotations() as those of another step
    get_params = function(step) stop("command line arguments of ", step),
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )
  exp_res <- export_results(
    results_list = list(
      mini = tidytable::tidytable(a = 1L),
      filtered = tidytable::tidytable(a = 1L),
      full = tidytable::tidytable(a = 1L)
    ),
    output = file.path(tmp_dir, "nested", "out.tsv"),
    pattern = "pat",
    params = list()
  )
  expect_identical(names(exp_res), c("filtered", "full"))
  expect_identical(basename(exp_res[["filtered"]]), "out_filtered.tsv")
  expect_identical(basename(exp_res[["full"]]), "out.tsv")
  expect_true(all(file.exists(exp_res)))
  # The three tables never share a file, whatever the extension of the output
  one_row <- tidytable::tidytable(a = 1L)
  for (output in c("out.csv", "out.tsv.gz", "v1.2_out")) {
    exp_res <- export_results(
      results_list = list(
        mini = one_row,
        filtered = one_row[c(1L, 1L), ],
        full = one_row[c(1L, 1L, 1L), ]
      ),
      output = output,
      pattern = sub(".", "_", output, fixed = TRUE),
      params = list()
    )
    written <- dir(dirname(exp_res[["full"]]))
    expect_setequal(
      written,
      switch(
        output,
        out.csv = c("out.csv", "out_filtered.csv", "out_mini.csv"),
        out.tsv.gz = c("out.tsv.gz", "out_filtered.tsv.gz", "out_mini.tsv.gz"),
        c("v1.2_out", "v1.2_out_filtered", "v1.2_out_mini")
      )
    )
  }

  # 4. .dedup_ordered_tuple_indices across 32-bit, 53-bit, and table-fallback regimes
  tup_df <- tidytable::tidytable(
    k1 = c("A", "A", "B", "A"),
    k2 = c("X", "X", "Y", "Z")
  )
  ord_tup <- c(2L, 1L, 3L, 4L)
  idx_32 <- .dedup_ordered_tuple_indices(tup_df, c("k1", "k2"), ord_tup)
  idx_53 <- .dedup_ordered_tuple_indices(
    tup_df,
    c("k1", "k2"),
    ord_tup,
    bases_override = c(65536, 65536)
  )
  idx_fb <- .dedup_ordered_tuple_indices(
    tup_df,
    c("k1", "k2"),
    ord_tup,
    bases_override = c(1e9, 1e9)
  )
  expect_identical(idx_32, c(2L, 3L, 4L))
  expect_identical(idx_53, c(2L, 3L, 4L))
  expect_identical(idx_fb, c(2L, 3L, 4L))
})

test_that("weight_annotations forwards spectral_fusion and use_zodiac to weight_bio", {
  td <- withr::local_tempdir()
  seen <- new.env(parent = emptyenv())
  seen$spectral_fusion <- NULL
  seen$use_zodiac <- NULL

  dummy <- file.path(td, "dummy.tsv")
  writeLines("feature_id\t1", dummy)

  local_mocked_bindings(
    validate_weight_annotations_inputs = function(...) invisible(NULL),
    safe_fread = function(...) tidytable::tidytable(feature_id = "1"),
    load_edges_table = function(...) tidytable::tidytable(),
    load_annotation_tables = function(...) {
      tidytable::tidytable(
        feature_id = "1",
        rt = "1",
        mz = "100",
        candidate_structure_inchikey_connectivity_layer = "AAAAAAAAAAAAAA"
      )
    },
    log_annotation_stats = function(...) invisible(NULL),
    rearrange_annotations = function(annotation_table, ...) annotation_table,
    select_weight_annotations_working_columns = function(x) x,
    load_structure_organism_pairs = function(...) tidytable::tidytable(),
    weight_bio = function(..., spectral_fusion, use_zodiac) {
      seen$spectral_fusion <- spectral_fusion
      seen$use_zodiac <- use_zodiac
      cli::cli_abort("stop_after_capture", class = "capture_stop")
    },
    .package = "tima"
  )

  base_params <- weight_annotations_params(
    files = list(
      library = dummy,
      org_tax_ott = dummy,
      str_stereo = dummy,
      annotations = dummy,
      canopus = dummy,
      formula = dummy,
      components = dummy,
      edges = dummy,
      taxa = dummy,
      output = file.path(td, "out.tsv"),
      pattern = "p"
    ),
    candidates = list(
      neighbors = 1L,
      final = 1L,
      best_percentile = 0
    ),
    weights = c(spectral = 0.4, chemical = 0.2, biological = 0.4),
    bio_scores = c(
      domain = 0.1,
      kingdom = 0.2,
      phylum = 0.3,
      class = 0.4,
      order = 0.5,
      infraorder = 0.55,
      family = 0.6,
      subfamily = 0.65,
      tribe = 0.7,
      subtribe = 0.75,
      genus = 0.8,
      subgenus = 0.85,
      species = 0.9,
      subspecies = 0.95,
      variety = 1.0,
      biota = 1.0
    ),
    chemo_scores = c(
      cla_kingdom = 0.25,
      cla_superclass = 0.5,
      cla_class = 0.75,
      cla_parent = 1.0,
      npc_pathway = 0.333,
      npc_superclass = 0.666,
      npc_class = 1.0
    ),
    thresholds = list(
      minimal_consistency = 0,
      minimal_ms1_bio = 0,
      minimal_ms1_chemo = 0,
      minimal_ms1_condition = "OR"
    ),
    options = list(
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = FALSE,
      summarize = FALSE,
      force = FALSE,
      spectral_fusion = "corroborated",
      use_zodiac = TRUE
    )
  )

  expect_error(
    weight_annotations(params = base_params),
    class = "capture_stop"
  )
  expect_identical(seen$spectral_fusion, "corroborated")
  expect_true(isTRUE(seen$use_zodiac))

  expect_error(
    weight_annotations_params(
      options = list(spectral_fusion = "invalid_method"),
      defaults = base_params
    ),
    class = "tima_validation_error"
  )
})

test_that("exported results TSVs never contain NA or empty feature_id rows when stub inputs are omitted", {
  fixtures <- setup_weight_annotations_env()
  td <- fixtures$tmpdir

  # Map F1/F2/F3 to integer feature IDs matching real LC-MS feature tables
  fid_map <- c(F1 = "7589", F2 = "7590", F3 = "7591")
  remap_fids <- function(df, cols = "feature_id") {
    for (col in intersect(cols, names(df))) {
      m <- fid_map[as.character(df[[col]])]
      df[[col]] <- ifelse(is.na(m), as.character(df[[col]]), unname(m))
    }
    df
  }

  ann_real_df <- data.table::fread(
    fixtures$annotations,
    colClasses = "character"
  ) |>
    remap_fids()
  ann_real_path <- file.path(td, "ann_real.tsv")
  tidytable::fwrite(ann_real_df, ann_real_path, sep = "\t", na = "")

  # Omitted GNPS, MZmine, SIRIUS stub files with 1-row NA feature_id placeholders
  gnps_stub <- file.path(td, "gnps_empty.tsv")
  mzmine_stub <- file.path(td, "mzmine_empty.tsv")
  sirius_stub <- file.path(td, "sirius_empty.tsv")
  tidytable::fwrite(fake_annotations_columns(), gnps_stub, sep = "\t", na = "")
  tidytable::fwrite(
    fake_annotations_columns(),
    mzmine_stub,
    sep = "\t",
    na = ""
  )
  tidytable::fwrite(
    fake_annotations_columns(),
    sirius_stub,
    sep = "\t",
    na = ""
  )

  feat_path <- file.path(td, "features_int.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = c("7589", "7590", "7591"),
      rt = c("1.2", "2.5", "3.1"),
      mz = c("100.05", "150.08", "200.10")
    ),
    feat_path,
    sep = "\t"
  )

  comp_path <- file.path(td, "comp_int.tsv")
  data.table::fread(fixtures$components, colClasses = "character") |>
    remap_fids() |>
    tidytable::bind_rows(tidytable::tidytable(
      feature_id = NA_character_,
      component_id = NA_character_
    )) |>
    tidytable::fwrite(comp_path, sep = "\t", na = "")

  edges_path <- file.path(td, "edges_int.tsv")
  data.table::fread(fixtures$edges, colClasses = "character") |>
    remap_fids(cols = c("feature_source", "feature_target")) |>
    tidytable::fwrite(edges_path, sep = "\t", na = "")

  taxa_path <- file.path(td, "taxa_int.tsv")
  data.table::fread(fixtures$taxa, colClasses = "character") |>
    remap_fids() |>
    tidytable::bind_rows(tidytable::tidytable(feature_id = NA_character_)) |>
    tidytable::fwrite(taxa_path, sep = "\t", na = "")

  filtered_path <- file.path(td, "filtered_ann.tsv")
  filter_annotations(
    annotations = c(ann_real_path, gnps_stub, mzmine_stub, sirius_stub),
    features = feat_path,
    rts = character(0),
    output = filtered_path,
    tolerance_rt = 0.5
  )

  # Direct multi-input weight_annotations test also including raw stub files
  out_paths <- call_weight_annotations(
    list(
      library = fixtures$library,
      annotations = c(filtered_path, gnps_stub, mzmine_stub, sirius_stub),
      components = comp_path,
      edges = edges_path,
      taxa = taxa_path,
      canopus = fixtures$canopus,
      formula = fixtures$formula,
      org_tax_ott = fixtures$org_tax_ott,
      output = file.path(td, "custom_results.tsv"),
      base_params = fixtures$base_params
    ),
    include_scores = TRUE,
    pattern = "custom"
  )

  full_file <- unname(out_paths[["full"]])
  filtered_file <- unname(out_paths[["filtered"]])
  mini_file <- sub("\\.tsv$", "_mini.tsv", full_file)

  for (p in c(full_file, filtered_file, mini_file)) {
    expect_true(file.exists(p))
    raw_chr <- data.table::fread(
      p,
      sep = "\t",
      na.strings = character(0),
      colClasses = "character"
    )
    expect_gt(nrow(raw_chr), 0L)
    expect_false(anyNA(raw_chr$feature_id))
    expect_true(all(nzchar(trimws(raw_chr$feature_id))))

    parsed_auto <- data.table::fread(p, sep = "\t", na.strings = c("", "NA"))
    expect_type(parsed_auto$feature_id, "integer")
  }
})

test_that("export_results strips NA and blank feature_id rows before writing TSV tiers", {
  td <- withr::local_tempdir("export_results_empty_fids")
  local_mocked_bindings(
    get_default_paths = function() {
      list(data = list(processed = list(path = td)))
    },
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )

  stub_tbl <- tidytable::tidytable(
    feature_id = c("7589", NA_character_, "", "  ", "7590"),
    score = c(0.9, NA_real_, 0.1, 0.2, 0.8)
  )
  out_paths <- export_results(
    results_list = list(mini = stub_tbl, filtered = stub_tbl, full = stub_tbl),
    output = file.path(td, "custom_results.tsv"),
    pattern = "custom",
    params = list()
  )
  mini_path <- sub("\\.tsv$", "_mini.tsv", unname(out_paths[["full"]]))

  for (p in c(
    unname(out_paths[["full"]]),
    unname(out_paths[["filtered"]]),
    mini_path
  )) {
    tbl_chr <- data.table::fread(
      p,
      sep = "\t",
      na.strings = character(0),
      colClasses = "character"
    )
    expect_identical(tbl_chr$feature_id, c("7589", "7590"))
    tbl_int <- data.table::fread(p, sep = "\t")
    expect_type(tbl_int$feature_id, "integer")
  }
})

# Backward compatibility & params equivalence ----

test_that("weight_annotations() legacy ... emits one deprecation warning and matches params object", {
  withr::local_options(lifecycle_verbosity = "warning")
  fixtures <- setup_weight_annotations_env()

  params_obj <- weight_annotations_params(
    files = list(
      library = fixtures$library,
      annotations = fixtures$annotations,
      components = fixtures$components,
      edges = fixtures$edges,
      taxa = fixtures$taxa,
      canopus = fixtures$canopus,
      formula = fixtures$formula,
      org_tax_ott = fixtures$org_tax_ott,
      output = file.path(fixtures$tmpdir, "equiv_new.tsv"),
      pattern = "equiv_new"
    ),
    candidates = list(neighbors = 3L, final = 1L, best_percentile = 0.9),
    weights = c(spectral = 0.2, chemical = 0.3, biological = 0.5),
    thresholds = list(
      minimal_consistency = 0.6,
      minimal_ms1_bio = 0.6,
      minimal_ms1_chemo = 0.6,
      minimal_ms1_condition = "AND"
    ),
    options = list(
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = TRUE,
      summarize = FALSE,
      force = FALSE
    ),
    defaults = fixtures$base_params
  )

  res_new <- weight_annotations(params = params_obj)

  warnings_legacy <- testthat::capture_warnings({
    res_legacy <- weight_annotations(
      params = fixtures$base_params,
      library = fixtures$library,
      annotations = fixtures$annotations,
      components = fixtures$components,
      edges = fixtures$edges,
      taxa = fixtures$taxa,
      canopus = fixtures$canopus,
      formula = fixtures$formula,
      org_tax_ott = fixtures$org_tax_ott,
      output = file.path(fixtures$tmpdir, "equiv_legacy.tsv"),
      pattern = "equiv_legacy",
      candidates_neighbors = 3L,
      candidates_final = 1L,
      best_percentile = 0.9,
      weight_spectral = 0.2,
      weight_chemical = 0.3,
      weight_biological = 0.5,
      minimal_consistency = 0.6,
      minimal_ms1_bio = 0.6,
      minimal_ms1_chemo = 0.6,
      minimal_ms1_condition = "AND",
      ms1_only = FALSE,
      compounds_names = FALSE,
      high_evidence = FALSE,
      remove_ties = TRUE,
      summarize = FALSE,
      force = FALSE
    )
  })

  dep_warnings <- grep("deprecated", warnings_legacy, value = TRUE)
  expect_length(dep_warnings, 1L)

  expect_equal(
    data.table::fread(res_new[["full"]]),
    data.table::fread(res_legacy[["full"]])
  )
  expect_equal(
    data.table::fread(res_new[["filtered"]]),
    data.table::fread(res_legacy[["filtered"]])
  )
})

test_that("weight_annotations() accepts a raw YAML parameter list via params", {
  fixtures <- stage_weight_annotations_fixtures()
  withr::local_dir(new = fixtures$tmpdir)
  raw_yaml <- get_params(step = "weight_annotations")
  raw_yaml$files$libraries$sop$merged$keys <- fixtures$library
  raw_yaml$files$libraries$sop$merged$organisms$taxonomies$ott <-
    fixtures$org_tax_ott
  raw_yaml$files$libraries$sop$merged$structures$stereo <- NULL
  raw_yaml$files$annotations$filtered <- fixtures$annotations
  raw_yaml$files$annotations$prepared$canopus <- fixtures$canopus
  raw_yaml$files$annotations$prepared$formula <- fixtures$formula
  raw_yaml$files$networks$spectral$components$prepared <- fixtures$components
  raw_yaml$files$networks$spectral$edges$prepared <- fixtures$edges
  raw_yaml$files$metadata$prepared <- fixtures$taxa
  raw_yaml$files$annotations$processed <- file.path(
    fixtures$tmpdir,
    "raw_yaml.tsv"
  )
  raw_yaml$files$pattern <- "raw_yaml"

  local_mocked_bindings(
    get_default_paths = function() {
      list(
        data = list(
          processed = list(path = file.path(fixtures$tmpdir, "processed"))
        )
      )
    },
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )
  dir.create(
    file.path(fixtures$tmpdir, "processed"),
    recursive = TRUE,
    showWarnings = FALSE
  )

  res <- weight_annotations(params = raw_yaml)
  expect_true(all(file.exists(res)))
})

test_that("weight_annotations() rejects unnamed, unknown, and duplicate legacy args", {
  expect_error(
    weight_annotations(NULL, "unnamed_val"),
    "Unnamed arguments",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations(not_a_real_param = 123),
    "Unknown argument",
    class = "tima_validation_error"
  )
  expect_error(
    do.call(
      weight_annotations,
      stats::setNames(list("a", "b"), c("pattern", "pattern"))
    ),
    "Duplicate argument",
    class = "tima_validation_error"
  )
})

test_that("load_annotation_tables restores superseded MS1 annotations when restricted to MS1", {
  annotations <- withr::local_tempfile(fileext = ".tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = "F1",
      candidate_library = c("spectral", "ms1", "ms1"),
      candidate_structure_inchikey_connectivity_layer = c("A", "B", "A"),
      candidate_score_similarity = c(0.9, NA, NA),
      candidate_superseded = c(NA, NA, TRUE)
    ),
    annotations,
    sep = "\t"
  )
  structures <- function(ms1_only) {
    out <- load_annotation_tables(annotations, ms1_only = ms1_only)
    expect_false("candidate_superseded" %in% names(out))
    paste(
      out$candidate_library,
      out$candidate_structure_inchikey_connectivity_layer
    )
  }
  expect_identical(structures(FALSE), c("spectral A", "ms1 B"))
  expect_identical(structures(TRUE), c("ms1 B", "ms1 A"))
})

test_that("export_results saves the parameters used in a form that reads back", {
  withr::local_dir(new = temp_test_dir("export_results_params"))
  params <- weight_annotations_params(
    candidates = list(final = 7L),
    options = list(remove_ties = TRUE)
  )
  one_row <- tidytable::tidytable(feature_id = "1")
  paths <- export_results(
    results_list = list(mini = one_row, filtered = one_row, full = one_row),
    output = "out.tsv",
    pattern = "pat",
    params = params
  )
  saved <- list.files(
    dirname(paths[["full"]]),
    pattern = "_weight_annotations.yaml$",
    full.names = TRUE
  )
  read_back <- do.call(weight_annotations_params, yaml::read_yaml(saved))
  expect_equal(read_back, params)
})
