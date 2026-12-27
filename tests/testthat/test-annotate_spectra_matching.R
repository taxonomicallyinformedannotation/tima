# Test Suite: annotate_spectra matching helpers ----

library(testthat)

# Internal helper function tests ----

test_that("compute_similarity_safe uses precursor_mz fallback metadata", {
  temp_dir <- tempdir()
  query_path <- file.path(temp_dir, "query_precursor_mz.mgf")
  lib_path <- file.path(temp_dir, "lib_precursor_mz.mgf")
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)
  write_minimal_mgf(query_path, precursors = c(200))
  write_minimal_mgf(lib_path, precursors = c(200))

  query_sp <- import_spectra(
    query_path,
    cutoff = 0,
    dalton = 0.01,
    min_fragments = 1L,
    polarity = "pos",
    ppm = 10
  )
  lib_sp <- import_spectra(
    lib_path,
    cutoff = 0,
    dalton = 0.01,
    min_fragments = 1L,
    polarity = "pos",
    ppm = 10
  )

  query_sp@backend@spectraData$precursor_mz <-
    query_sp@backend@spectraData$precursorMz
  query_sp@backend@spectraData$precursorMz <- NULL
  query_sp@backend@spectraData$spectrum_id <- "Q1"
  lib_sp@backend@spectraData$precursor_mz <- lib_sp@backend@spectraData$precursorMz
  lib_sp@backend@spectraData$precursorMz <- NULL
  lib_sp@backend@spectraData$spectrum_id <- "L1"

  out <- compute_similarity_safe(
    lib_sp = lib_sp,
    query_sp = query_sp,
    query_meta = tidytable::tidytable(
      feature_id = "F1",
      query_adduct = NA_character_
    ),
    method = "cosine",
    dalton = 0.01,
    ppm = 10,
    threshold = 0,
    approx = TRUE
  )

  expect_s3_class(out, "data.frame")
  expect_true(nrow(out) >= 1L)
})

test_that("normalize_input_files handles different input types", {
  # Character vector
  result <- normalize_input_files(c("file1.mgf", "file2.mgf"), "Test")
  expect_equal(result, c("file1.mgf", "file2.mgf"))

  # List
  result <- normalize_input_files(list("file1.mgf", "file2.mgf"), "Test")
  expect_equal(result, c("file1.mgf", "file2.mgf"))

  # Named list
  result <- normalize_input_files(
    list(pos = "file1.mgf", neg = "file2.mgf"),
    "Test"
  )
  expect_equal(result, c("file1.mgf", "file2.mgf"))

  # Error on invalid type
  expect_error(
    normalize_input_files(123, "Test"),
    "Test elements must be character strings"
  )
})

test_that("resolve_annotation_output handles paths correctly", {
  result <- resolve_annotation_output("path1.tsv")
  expect_equal(result, "path1.tsv")

  result <- resolve_annotation_output(c("path1.tsv", "path2.tsv"))
  expect_equal(result, "path1.tsv")

  expect_error(
    resolve_annotation_output(123),
    "output path must be a character string"
  )

  expect_error(
    resolve_annotation_output(character(0)),
    "output must contain at least one file path"
  )
})

test_that("filter_library_paths_by_polarity filters correctly", {
  paths <- c(
    "lib_pos.mgf",
    "lib_neg.mgf",
    "lib_pos_2.mgf",
    "neutral.mgf"
  )

  # A library whose name marks no polarity is searched in both
  expect_identical(
    filter_library_paths_by_polarity(paths, "pos"),
    c("lib_pos.mgf", "lib_pos_2.mgf", "neutral.mgf")
  )
  expect_identical(
    filter_library_paths_by_polarity(paths, "neg"),
    c("lib_neg.mgf", "neutral.mgf")
  )
  expect_identical(
    filter_library_paths_by_polarity(
      c("composite_neg.mgf", "libPos.mgf"),
      "pos"
    ),
    "libPos.mgf"
  )

  # Single path unchanged
  result <- filter_library_paths_by_polarity("lib.mgf", "pos")
  expect_equal(result, "lib.mgf")

  # Empty list
  result <- filter_library_paths_by_polarity(character(0), "pos")
  expect_equal(length(result), 0)
})

test_that("resolve_annotation_output validates type and length", {
  expect_error(
    resolve_annotation_output(1),
    "output path must be a character string",
    class = "tima_validation_error"
  )

  expect_error(
    resolve_annotation_output(character(0)),
    "output must contain at least one file path",
    class = "tima_validation_error"
  )

  expect_identical(resolve_annotation_output(c("a.tsv", "b.tsv")), "a.tsv")
})

test_that("normalize_input_files flattens lists and validates element types", {
  expect_equal(
    normalize_input_files(list("a.mgf", "b.mgf"), "Input"),
    c("a.mgf", "b.mgf")
  )

  expect_error(
    normalize_input_files(1:3, "Input"),
    "Input elements must be character strings",
    class = "tima_validation_error"
  )

  expect_equal(
    normalize_input_files(list("a.mgf", 2), "Input"),
    c("a.mgf", "2")
  )
})

test_that("filter_library_paths_by_polarity keeps single path and filters vectors", {
  expect_identical(
    filter_library_paths_by_polarity("lib_pos.mgf", "pos"),
    "lib_pos.mgf"
  )

  expect_equal(
    filter_library_paths_by_polarity(
      c("lib_pos_a.mgf", "lib_neg_b.mgf", "lib_pos_c.mgf"),
      "pos"
    ),
    c("lib_pos_a.mgf", "lib_pos_c.mgf")
  )
})

test_that("finalize_results uses SMILES for deduplication", {
  df_sim <- tidytable::tidytable(
    feature_id = "F1",
    target_id = 1L,
    precursorMz = 100,
    candidate_spectrum_entropy = "0.8",
    candidate_score_similarity = "0.7",
    candidate_count_similarity_peaks_matched = "3"
  )

  meta <- tidytable::tidytable(
    target_id = 1L,
    target_adduct = "[M+H]+",
    target_library = "lib",
    target_spectrum_id = "sp1",
    target_smiles = "CCO",
    target_smiles_no_stereo = NA_character_,
    target_name = "ethanol",
    target_precursorMz = 101,
    target_neutral_mass = 100
  )
  query_meta <- tidytable::tidytable(
    feature_id = "F1",
    query_adduct = "[M+H]+",
    query_precursorMz = 100,
    query_neutral_mass = 99
  )

  out <- finalize_results(df_sim = df_sim, meta = meta, query_meta = query_meta)

  expect_equal(out$candidate_structure_smiles_no_stereo, "CCO")
  expect_false(
    "candidate_structure_inchikey_connectivity_layer" %in% names(out)
  )
})

test_that("finalize_results returns empty tidytable for empty similarity input", {
  out <- finalize_results(
    df_sim = tidytable::tidytable(),
    meta = tidytable::tidytable()
  )

  expect_equal(nrow(out), 0L)
})

test_that("compute_similarity_safe does not report a failed calculation as no match", {
  withr::local_dir(new = temp_test_dir("ann_spe_compute_safe"))
  query_path <- tempfile(fileext = ".mgf")
  lib_path <- tempfile(fileext = ".mgf")
  write_minimal_mgf(query_path, precursors = c(200))
  write_minimal_mgf(lib_path, precursors = c(200))

  query_sp <- import_spectra(
    query_path,
    cutoff = 0,
    dalton = 0.01,
    polarity = "pos",
    ppm = 10
  )
  lib_sp <- import_spectra(
    lib_path,
    cutoff = 0,
    dalton = 0.01,
    polarity = "pos",
    ppm = 10
  )

  local_mocked_bindings(
    calculate_entropy_and_similarity = function(...) {
      stop("forced similarity failure")
    }
  )

  expect_error(
    compute_similarity_safe(
      lib_sp = lib_sp,
      query_sp = query_sp,
      method = "gnps",
      dalton = 0.01,
      ppm = 10,
      threshold = 0,
      approx = TRUE
    ),
    "forced similarity failure"
  )
})

test_that("annotate_spectra_handle_empty_result returns path and writes empty template", {
  withr::local_dir(new = temp_test_dir("ann_spe_mock_empty_result"))
  output_file <- temp_test_path("out.tsv")

  out <- annotate_spectra_handle_empty_result(
    path = output_file,
    params = list(a = 1L),
    message = NULL
  )

  expect_equal(out, output_file)
  expect_true(file.exists(output_file))
})

test_that("extract_vector uses fill when field is missing", {
  obj <- Spectra::Spectra(data.frame(
    precursorMz = 123.4,
    mz = I(list(c(50, 100))),
    intensity = I(list(c(1, 2)))
  ))

  out <- extract_vector(
    obj = obj,
    field = "nonexistent_field",
    len = 3L,
    fill = "missing"
  )

  expect_equal(out, rep("missing", 3L))
})

test_that("get_precursors extracts precursorMz when available", {
  sp <- Spectra::Spectra(data.frame(
    precursorMz = c(123.4, 234.5),
    mz = I(list(c(50, 100), c(60, 120))),
    intensity = I(list(c(1, 2), c(3, 4)))
  ))

  out <- get_precursors(sp)
  expect_equal(out, c(123.4, 234.5))
})

test_that("get_precursors falls back to precursor_mz alias", {
  sp <- Spectra::Spectra(data.frame(
    precursor_mz = c(111.1, 222.2),
    mz = I(list(c(40, 80), c(55, 110))),
    intensity = I(list(c(2, 4), c(3, 6)))
  ))

  out <- get_precursors(sp)
  expect_equal(out, c(111.1, 222.2))
})

test_that("extract_vector resolves alias names with exact and case-insensitive matching", {
  obj <- Spectra::Spectra(data.frame(
    precursorMz = c(123.4, 234.5),
    smiles_no_stereo = c("CCO", "CCC"),
    FORMULA = c("C2H6O", "C3H8"),
    mz = I(list(c(50, 100), c(60, 120))),
    intensity = I(list(c(1, 2), c(3, 4)))
  ))

  out_smiles <- extract_vector(
    obj = obj,
    field = c("smiles_2D", "smiles_no_stereo"),
    len = 2L,
    fill = NA_character_
  )
  out_formula <- extract_vector(
    obj = obj,
    field = c("formula", "FORMULA"),
    len = 2L,
    fill = NA_character_
  )

  expect_equal(out_smiles, c("CCO", "CCC"))
  expect_equal(out_formula, c("C2H6O", "C3H8"))
})

test_that("build_library_metadata extracts SMILES-based metadata aliases", {
  lib_sp <- Spectra::Spectra(data.frame(
    precursorMz = c(100, 200),
    adduct = c("[M+H]+", "[M+Na]+"),
    structure_smiles = c("CCO", "CCC"),
    structure_smiles_no_stereo = c("CCO", "CCC"),
    structure_name = c("ethanol", "propane"),
    structure_tag = c("well_formed", "trusted"),
    library = c("GNPS", "ISDB - Wikidata"),
    mz = I(list(c(50, 100), c(80, 120))),
    intensity = I(list(c(10, 20), c(30, 40)))
  ))

  meta <- build_library_metadata(lib_sp = lib_sp, lib_precursors = c(100, 200))

  expect_equal(meta$target_name, c("ethanol", "propane"))
  expect_equal(meta$target_smiles_no_stereo, c("CCO", "CCC"))
  expect_equal(meta$target_tag, c("well_formed", "trusted"))
  ## InChIKey, formula, mass, xlogp are no longer extracted;
  ## they are recomputed from SMILES downstream via process_smiles().
  expect_false("target_inchikey" %in% names(meta))
  expect_false("target_formula" %in% names(meta))
})

test_that("resolve_ms1_query_adduct_map selects the best adduct per feature", {
  ms1_tbl <- data.frame(
    feature_id = c("A", "A", "B", "C", "C"),
    candidate_adduct = c("[M+H]+", "[M+Na]+", "[M+H]+", "[M+H]+", "[M+H]+"),
    candidate_annotation_level = c(
      "secondary",
      "primary",
      "primary",
      "secondary",
      "secondary"
    ),
    candidate_evidence_tier = c(
      "baseline",
      "supported_strong",
      "supported_weak",
      "baseline",
      "supported_weak"
    ),
    candidate_structure_error_mz = c(0.2, 0.0, 0.5, 0.3, 0.1)
  )

  out <- resolve_ms1_query_adduct_map(ms1_tbl)

  expect_equal(out$feature_id, c("A", "B", "C"))
  expect_equal(out$ms1_query_adduct, c("[M+Na]+", "[M+H]+", "[M+H]+"))
})

test_that("finalize_results outputs SMILES-based structure identification only", {
  df_sim <- tidytable::tidytable(
    feature_id = "F1",
    target_id = 1L,
    precursorMz = 100,
    candidate_spectrum_entropy = "0.8",
    candidate_score_similarity = "0.7",
    candidate_count_similarity_peaks_matched = "3"
  )

  meta <- tidytable::tidytable(
    target_id = 1L,
    target_adduct = "[M+H]+",
    target_library = "lib",
    target_spectrum_id = "sp1",
    target_smiles = "CCO",
    target_smiles_no_stereo = "CCO",
    target_name = "ethanol",
    target_precursorMz = 101,
    target_neutral_mass = 100
  )
  query_meta <- tidytable::tidytable(
    feature_id = "F1",
    query_adduct = "[M+H]+",
    query_precursorMz = 100,
    query_neutral_mass = 99
  )

  out <- finalize_results(df_sim = df_sim, meta = meta, query_meta = query_meta)

  expect_equal(out$candidate_structure_smiles_no_stereo, "CCO")
  ## InChIKey columns are no longer derived in finalize_results;

  ## they are recomputed from SMILES downstream via process_smiles().
  expect_false("candidate_structure_inchikey_no_stereo" %in% names(out))
  expect_false(
    "candidate_structure_inchikey_connectivity_layer" %in% names(out)
  )
})

test_that("finalize_results keeps the highest-similarity structure when deduplicating", {
  df_sim <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    target_id = c(1L, 2L),
    precursorMz = c(100, 100),
    candidate_spectrum_entropy = c("0.6", "0.6"),
    candidate_score_similarity = c("0.40", "0.90"),
    candidate_score_similarity_forward = c("0.40", "0.90"),
    candidate_score_similarity_reverse = c("0.40", "0.90"),
    candidate_count_similarity_peaks_matched = c("3", "3")
  )

  meta <- tidytable::tidytable(
    target_id = c(1L, 2L),
    target_adduct = c("[M+H]+", "[M+Na]+"),
    target_library = c("lib", "lib"),
    target_spectrum_id = c("sp1", "sp2"),
    target_smiles = c("CCO", "CCO"),
    target_smiles_no_stereo = c("CCO", "CCO"),
    target_name = c("ethanol", "ethanol"),
    target_precursorMz = c(101, 123),
    target_neutral_mass = c(100, 100)
  )
  query_meta <- tidytable::tidytable(
    feature_id = "F1",
    query_adduct = "[M+H]+",
    query_precursorMz = 100,
    query_neutral_mass = 99
  )

  out <- finalize_results(df_sim = df_sim, meta = meta, query_meta = query_meta)

  expect_identical(out$candidate_spectrum_id[[1L]], "sp2")
  expect_identical(out$candidate_score_similarity[[1L]], 0.90)
})

test_that("extract_vector handles empty fields and length reconciliation branches", {
  obj_one <- Spectra::Spectra(data.frame(
    precursorMz = 123.4,
    name = "n1",
    mz = I(list(c(50, 100))),
    intensity = I(list(c(1, 2)))
  ))

  expect_equal(
    extract_vector(obj_one, field = character(0), len = 3L, fill = "x"),
    c("x", "x", "x")
  )

  expect_equal(
    extract_vector(obj_one, field = "name", len = 3L, fill = NA_character_),
    c("n1", "n1", "n1")
  )

  obj_two <- Spectra::Spectra(data.frame(
    precursorMz = c(100, 200),
    name = c("A", "B"),
    mz = I(list(c(50, 80), c(60, 90))),
    intensity = I(list(c(1, 2), c(3, 4)))
  ))

  expect_equal(
    extract_vector(obj_two, field = "name", len = 3L, fill = "pad"),
    c("A", "B", "pad")
  )

  expect_equal(
    extract_vector(obj_two, field = "name", len = 1L, fill = "pad"),
    "A"
  )
})

test_that("get_precursors returns NA vector when precursor columns are missing", {
  sp <- Spectra::Spectra(data.frame(
    spectrum_id = c("s1", "s2"),
    mz = I(list(c(40, 80), c(60, 90))),
    intensity = I(list(c(2, 4), c(3, 6)))
  ))

  out <- get_precursors(sp)
  expect_equal(length(out), 2L)
  expect_true(all(is.na(out)))
})

test_that("reduce_library_by_precursor keeps only overlapping precursor windows", {
  lib_sp <- Spectra::Spectra(data.frame(
    precursorMz = c(100, 200, 300),
    mz = I(list(c(50, 90), c(60, 120), c(80, 140))),
    intensity = I(list(c(10, 20), c(30, 40), c(50, 60)))
  ))

  kept <- reduce_library_by_precursor(
    lib_sp = lib_sp,
    query_precursors = 200.01,
    dalton = 0.05,
    ppm = 5
  )
  expect_equal(length(kept), 1L)
  expect_equal(get_precursors(kept), 200)

  none <- reduce_library_by_precursor(
    lib_sp = lib_sp,
    query_precursors = 500,
    dalton = 0.01,
    ppm = 1
  )
  expect_equal(length(none), 0L)
})

test_that("reduce_library_by_precursor keeps adduct-shifted library spectra via neutral mass", {
  query_m <- 300
  query_prec <- calculate_mz_from_mass(query_m, "[M+H4N]+")
  lib_prec <- calculate_mz_from_mass(query_m, "[M+H]+")

  lib_sp <- Spectra::Spectra(data.frame(
    precursorMz = c(lib_prec, 500),
    adduct = c("[M+H]+", "[M+H]+"),
    mz = I(list(c(50, 80), c(60, 100))),
    intensity = I(list(c(10, 20), c(30, 40)))
  ))

  kept <- reduce_library_by_precursor(
    lib_sp = lib_sp,
    query_precursors = query_prec,
    query_adducts = "[M+H4N]+",
    dalton = 0.01,
    ppm = 5
  )

  expect_equal(length(kept), 1L)
  expect_equal(get_precursors(kept)[[1L]], lib_prec, tolerance = 1e-8)
})

test_that("compute_similarity_safe returns calculation output on success", {
  query_sp <- Spectra::Spectra(data.frame(
    precursorMz = 100,
    spectrum_id = "q1",
    mz = I(list(c(50, 80))),
    intensity = I(list(c(10, 20)))
  ))
  lib_sp <- Spectra::Spectra(data.frame(
    precursorMz = 100,
    mz = I(list(c(50, 80))),
    intensity = I(list(c(10, 20)))
  ))

  local_mocked_bindings(
    calculate_entropy_and_similarity = function(...) {
      tidytable::tidytable(target_id = 1L, feature_id = "q1")
    }
  )

  out <- compute_similarity_safe(
    lib_sp = lib_sp,
    query_sp = query_sp,
    method = "entropy",
    dalton = 0.01,
    ppm = 10,
    threshold = 0,
    approx = TRUE
  )

  expect_equal(nrow(out), 1L)
  expect_true(all(c("target_id", "feature_id") %in% names(out)))
})

test_that("finalize_results flags exact adduct and neutral-mass rescued matches", {
  df_sim <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    target_id = c(1L, 2L),
    precursorMz = c(100, 200),
    candidate_spectrum_entropy = c("0.8", "0.8"),
    candidate_score_similarity = c("0.9", "0.7"),
    candidate_score_similarity_forward = c("0.9", "0.7"),
    candidate_score_similarity_reverse = c("0.9", "0.7"),
    candidate_count_similarity_peaks_matched = c("3", "3"),
    .similarity_space = c("precursor_mz", "neutral_M")
  )
  meta <- tidytable::tidytable(
    target_id = c(1L, 2L),
    target_adduct = c("[M+H]+", "[M+H]+"),
    target_library = c("lib", "lib"),
    target_spectrum_id = c("sp1", "sp2"),
    target_smiles = c("CCO", "CCC"),
    target_smiles_no_stereo = c("CCO", "CCC"),
    target_name = c("ethanol", "propane"),
    target_precursorMz = c(101, 201),
    target_neutral_mass = c(100, 200)
  )
  query_meta <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    query_adduct = c("[M+H]+", "[M+H4N]+"),
    query_precursorMz = c(100, 200),
    query_neutral_mass = c(99, 199)
  )

  out <- finalize_results(df_sim = df_sim, meta = meta, query_meta = query_meta)

  expect_identical(
    out$candidate_adduct_match_mode[out$feature_id == "F1"],
    "exact_adduct"
  )
  expect_identical(
    out$candidate_adduct_match_mode[out$feature_id == "F2"],
    "m_delta_rescued"
  )
  expect_identical(
    out$candidate_query_adduct[out$feature_id == "F2"],
    "[M+H4N]+"
  )
})

test_that("build_query_metadata prefers annotate_masses adduct assignments over MGF metadata", {
  query_sp <- Spectra::Spectra(data.frame(
    FEATURE_ID = "F10",
    precursorMz = calculate_mz_from_mass(300, "[M+H4N]+"),
    adduct = "[M+H]+",
    mz = I(list(c(50, 80))),
    intensity = I(list(c(10, 20)))
  ))
  ms1_tbl <- tidytable::tidytable(
    feature_id = "F10",
    candidate_adduct = "[M+H4N]+",
    candidate_annotation_level = "primary",
    candidate_evidence_tier = "supported_strong"
  )

  out <- build_query_metadata(
    query_sp = query_sp,
    ms1_annotations = ms1_tbl
  )

  expect_identical(
    adduct_to_state_key(out$query_adduct[[1L]]),
    adduct_to_state_key("[M+H4N]+")
  )
})

test_that("log_library_stats handles spectra without library metadata", {
  lib_sp <- Spectra::Spectra(data.frame(
    precursorMz = c(100, 200),
    mz = I(list(c(50, 80), c(60, 90))),
    intensity = I(list(c(10, 20), c(30, 40)))
  ))

  expect_null(log_library_stats(lib_sp))
})

test_that("annotate_spectra_handle_empty_result logs warnings when message is provided", {
  withr::local_dir(new = temp_test_dir("ann_spe_empty_with_msg"))
  output_file <- temp_test_path("out_with_message.tsv")
  saw_warn <- new.env(parent = emptyenv())
  saw_warn$called <- FALSE

  local_mocked_bindings(
    log_warn = function(message) {
      if (identical(message, "nothing left")) {
        saw_warn$called <- TRUE
      }
      invisible(NULL)
    }
  )

  out <- annotate_spectra_handle_empty_result(
    path = output_file,
    params = list(a = 1L),
    message = "nothing left"
  )

  expect_true(saw_warn$called)
  expect_identical(out, output_file)
  expect_true(file.exists(output_file))
})

test_that(".match_precursor_windows matches closed Da and ppm intervals accurately", {
  lib_prec <- c(100.0, 200.0, 500.0, 1000.0, NA_real_, -10.0)
  qry_prec <- c(100.01, 1000.01, NA_real_)

  # At m/z 100, dalton = 0.01 covers 100.01 (exact boundary);
  # at m/z 1000, ppm = 10 covers 1000.01 (10 ppm = 0.01 Da).
  keep <- .match_precursor_windows(
    library_precursors = lib_prec,
    query_precursors = qry_prec,
    dalton = 0.01,
    ppm = 10
  )
  expect_equal(keep, c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE))

  # Empty or non-finite inputs return all FALSE
  expect_equal(
    .match_precursor_windows(c(NA_real_, -1), c(100), dalton = 0.01, ppm = 10),
    c(FALSE, FALSE)
  )
})

test_that("finalize_results breaks score ties using adduct match mode rank", {
  # Same feature, library, structure, and similarity score (0.85),
  # but target 1 is neutral_M rescued while target 2 is exact_adduct.
  df_sim <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    target_id = c(1L, 2L),
    precursorMz = c(100, 100),
    candidate_spectrum_entropy = c(0.5, 0.5),
    candidate_score_similarity = c(0.85, 0.85),
    candidate_score_similarity_forward = c(0.85, 0.85),
    candidate_score_similarity_reverse = c(0.85, 0.85),
    candidate_count_similarity_peaks_matched = c(4L, 4L),
    .similarity_space = c("neutral_M", "precursor_mz")
  )
  meta <- tidytable::tidytable(
    target_id = c(1L, 2L),
    target_adduct = c("[M+Na]+", "[M+H]+"),
    target_library = c("GNPS", "GNPS"),
    target_spectrum_id = c("sp_rescued", "sp_exact"),
    target_smiles = c("CCO", "CCO"),
    target_smiles_no_stereo = c("CCO", "CCO"),
    target_name = c("ethanol", "ethanol"),
    target_precursorMz = c(123, 101),
    target_neutral_mass = c(100, 100)
  )
  query_meta <- tidytable::tidytable(
    feature_id = "F1",
    query_adduct = "[M+H]+",
    query_precursorMz = 101,
    query_neutral_mass = 100
  )

  out <- finalize_results(df_sim = df_sim, meta = meta, query_meta = query_meta)
  expect_equal(nrow(out), 1L)
  expect_identical(out$candidate_spectrum_id[[1L]], "sp_exact")
  expect_identical(out$candidate_adduct_match_mode[[1L]], "exact_adduct")
  expect_true(is.na(out$annotation_note[[1L]]))
})

test_that("resolve_ms1_query_adduct_map filters to requested feature_ids and breaks ties by m/z error", {
  ms1_tbl <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2"),
    candidate_adduct = c("[M+H]+", "[M+Na]+", "[M+K]+"),
    candidate_annotation_level = c("primary", "primary", "primary"),
    candidate_evidence_tier = c(
      "supported_strong",
      "supported_strong",
      "supported_strong"
    ),
    candidate_structure_error_mz = c("-0.005", "0.001", "0.000")
  )

  out <- resolve_ms1_query_adduct_map(ms1_tbl, feature_ids = "F1")
  expect_equal(nrow(out), 1L)
  expect_identical(out$feature_id[[1L]], "F1")
  expect_identical(out$ms1_query_adduct[[1L]], "[M+Na]+")
})

test_that("log_library_stats handles missing/empty library column and computes exact per-library structure counts", {
  # 1. Missing 'library' column returns NULL silently
  sp_no_lib <- Spectra::Spectra(data.frame(
    precursorMz = 100.0,
    mz = I(list(50.0)),
    intensity = I(list(10.0))
  ))
  expect_null(log_library_stats(sp_no_lib))

  # 2. Empty Spectra with 'library' column returns NULL
  sp_empty <- Spectra::Spectra(data.frame(
    precursorMz = numeric(0),
    library = character(0),
    mz = I(list()),
    intensity = I(list())
  ))
  expect_null(log_library_stats(sp_empty))

  # 3. All-NA 'library' column returns NULL
  sp_na_lib <- Spectra::Spectra(data.frame(
    precursorMz = c(100.0, 200.0),
    library = c(NA_character_, NA_character_),
    mz = I(list(50.0, 60.0)),
    intensity = I(list(10.0, 20.0))
  ))
  expect_null(log_library_stats(sp_na_lib))

  # 4. Multi-library with partial NA library and fallback across smiles_no_stereo -> smiles -> inchikey
  sp_multi <- Spectra::Spectra(data.frame(
    precursorMz = c(100, 101, 102, 103, 104),
    library = c("LibB", "LibA", NA_character_, "LibA", "LibA"),
    smiles_no_stereo = c("CCO", NA_character_, "CCC", "CCO", NA_character_),
    smiles = c(NA_character_, "CCN", "CCC", NA_character_, NA_character_),
    inchikey = c(
      NA_character_,
      NA_character_,
      NA_character_,
      NA_character_,
      "IK_3"
    ),
    mz = I(list(50, 50, 50, 50, 50)),
    intensity = I(list(10, 10, 10, 10, 10))
  ))

  rec <- new.env(parent = emptyenv())
  rec$msg <- NULL
  local_mocked_bindings(
    log_info = function(fmt, ...) {
      rec$msg <- sprintf(fmt, ...)
      invisible(NULL)
    }
  )

  expect_null(log_library_stats(sp_multi))
  expect_type(rec$msg, "character")
  # LibA has 3 spectra and 3 unique structures (CCN, CCO, IK_3); LibB has 1 spectrum and 1 unique structure (CCO)
  expect_match(rec$msg, "LibA\\s+3\\s+3\\s+75\\.00%")
  expect_match(rec$msg, "LibB\\s+1\\s+1\\s+25\\.00%")
})

test_that("resolve_ms1_query_adduct_map, compute_similarity_safe, and finalize_results cover file, neutral_M, and fallback branches", {
  tmp_dir <- withr::local_tempdir()

  # 1. resolve_ms1_query_adduct_map: file path with and without required cols, non-df input, missing cols, NA feature_ids, unmatched feature_ids
  ms1_valid_file <- file.path(tmp_dir, "ms1_valid.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = c("1", "2"),
      candidate_adduct = c("[M+H]+", "[M+Na]+"),
      candidate_annotation_level = c("primary", "secondary"),
      candidate_evidence_tier = c("supported_strong", "supported_weak"),
      candidate_structure_error_mz = c("0.001", "0.005")
    ),
    ms1_valid_file,
    sep = "\t"
  )
  res_file <- resolve_ms1_query_adduct_map(ms1_valid_file, feature_ids = "1")
  expect_identical(res_file$ms1_query_adduct, "[M+H]+")

  ms1_bad_file <- file.path(tmp_dir, "ms1_bad.tsv")
  tidytable::fwrite(
    tidytable::tidytable(other_col = "x"),
    ms1_bad_file,
    sep = "\t"
  )
  expect_identical(nrow(resolve_ms1_query_adduct_map(ms1_bad_file)), 0L)
  expect_identical(nrow(resolve_ms1_query_adduct_map(123L)), 0L)
  expect_identical(
    nrow(resolve_ms1_query_adduct_map(data.frame(feature_id = "1"))),
    0L
  )
  expect_identical(
    nrow(resolve_ms1_query_adduct_map(
      ms1_valid_file,
      feature_ids = NA_character_
    )),
    0L
  )
  expect_identical(
    nrow(resolve_ms1_query_adduct_map(ms1_valid_file, feature_ids = "999")),
    0L
  )

  # 2. compute_similarity_safe: non-Spectra guard and neutral_M space rescue
  expect_identical(nrow(compute_similarity_safe(list(), list())), 0L)

  # Query at [M+Na]+ (mz = 122.989221) and library at [M+H]+ (mz = 101.007276) share neutral mass ~ 100.0
  qry_mgf <- file.path(tmp_dir, "qry_neutral.mgf")
  lib_mgf <- file.path(tmp_dir, "lib_neutral.mgf")
  write_minimal_mgf(qry_mgf, precursors = c(122.989221))
  write_minimal_mgf(lib_mgf, precursors = c(101.007276))
  sp_qry <- import_spectra(
    qry_mgf,
    cutoff = 0,
    dalton = 0.05,
    min_fragments = 1L,
    polarity = "pos",
    ppm = 20
  )
  sp_lib <- import_spectra(
    lib_mgf,
    cutoff = 0,
    dalton = 0.05,
    min_fragments = 1L,
    polarity = "pos",
    ppm = 20
  )
  sp_qry@backend@spectraData$spectrum_id <- "Q1"
  sp_lib@backend@spectraData$spectrum_id <- "L1"
  sp_lib@backend@spectraData$adduct <- "[M+H]+"
  sp_qry@backend@peaksData[[1L]][, 1L] <- sp_lib@backend@peaksData[[1L]][, 1L]
  expect_identical(length(remove_empty_peak_spectra(sp_lib)), 1L)
  sim_res <- compute_similarity_safe(
    lib_sp = sp_lib,
    query_sp = sp_qry,
    query_meta = tidytable::tidytable(
      feature_id = "Q1",
      query_adduct = "[M+Na]+",
      query_neutral_mass = 100.0
    ),
    method = "gnps",
    dalton = 0.05,
    ppm = 20,
    threshold = 0.1,
    approx = FALSE
  )
  expect_true("neutral_M" %in% sim_res$.similarity_space)

  # Zero-similarity / zero-matched-peak pairs are rejected even when threshold = 0
  sp_qry_disjoint <- sp_qry
  sp_qry_disjoint@backend@peaksData[[1L]][, 1L] <- c(25.0, 35.0)
  sim_zero <- compute_similarity_safe(
    lib_sp = sp_lib,
    query_sp = sp_qry_disjoint,
    query_meta = tidytable::tidytable(
      feature_id = "Q1",
      query_adduct = "[M+Na]+",
      query_neutral_mass = 100.0
    ),
    method = "gnps",
    dalton = 0.05,
    ppm = 20,
    threshold = 0,
    approx = FALSE
  )
  expect_identical(nrow(sim_zero), 0L)

  # 3. finalize_results with query_meta = NULL (extracting query_adduct / query_neutral_mass from df_sim or defaulting to NA)
  meta_tbl <- tidytable::tidytable(
    target_id = 1L,
    target_adduct = "[M+H]+",
    target_library = "GNPS",
    target_smiles = "CCO",
    target_smiles_no_stereo = "CCO",
    target_inchikey = "IK1",
    target_inchikey_no_stereo = "IK1",
    target_inchikey_connectivity_layer = "IK1",
    target_formula = "C2H6O",
    target_exact_mass = 46.04186,
    target_name = "Ethanol",
    target_spectrum_id = "SP1",
    target_spl = NA_character_,
    target_precursor = 101.0073
  )
  fin_no_qmeta <- finalize_results(
    df_sim = tidytable::tidytable(
      feature_id = "Q1",
      target_id = 1L,
      candidate_score_similarity = 0.95,
      candidate_spectrum_entropy = 1.2,
      candidate_count_similarity_peaks_matched = 2L,
      query_adduct = "[M+Na]+",
      query_neutral_mass = 100.0,
      .similarity_space = "neutral_M"
    ),
    meta = meta_tbl,
    query_meta = NULL
  )
  expect_identical(nrow(fin_no_qmeta), 1L)
  expect_identical(fin_no_qmeta$candidate_adduct_match_mode, "m_delta_rescued")

  # 4. MS1 zero-similarity tracker records 0.00 only for MS1 candidates whose
  # structure had a precursor-matching reference spectrum and no positive match
  sp_lib_zero <- sp_lib
  sp_lib_zero@backend@spectraData$smiles_no_stereo <- "CCO"
  sp_lib_zero@backend@spectraData$library <- "ISDB"
  sp_lib_zero@backend@spectraData$spectrum_id <- "SP_ZERO_1"
  sp_lib_zero@backend@spectraData$adduct <- "[M+H]+"
  sp_lib_zero@backend@spectraData$precursorMz <- 101.0073

  qmeta_zero <- tidytable::tidytable(
    feature_id = c("Q_ZERO", "Q_UNMEASURED"),
    query_adduct = c("[M+H]+", "[M+H]+"),
    query_precursorMz = c(101.0073, 250.0000),
    query_neutral_mass = c(100.0, 249.0)
  )
  ms1_zero_df <- tidytable::tidytable(
    feature_id = c("Q_ZERO", "Q_ZERO", "Q_UNMEASURED"),
    candidate_structure_smiles_no_stereo = c("CCO", "CCC", "CCO"),
    candidate_adduct = c("[M+H]+", "[M+H]+", "[M+H]+"),
    candidate_structure_error_mz = c("0.0001", "0.0002", "0.0001"),
    candidate_structure_name = c("Ethanol", "Propane", "Ethanol")
  )
  trk <- init_ms1_zero_tracker(
    ms1_annotations = ms1_zero_df,
    query_meta = qmeta_zero,
    dalton = 0.01,
    ppm = 10
  )
  update_ms1_zero_tracker(trk, sp_lib_zero)
  zero_rows <- finalize_ms1_zero_tracker(
    tracker = trk,
    df_final = tidytable::tidytable()
  )
  expect_identical(nrow(zero_rows), 1L)
  expect_identical(zero_rows$feature_id, "Q_ZERO")
  expect_identical(zero_rows$candidate_structure_smiles_no_stereo, "CCO")
  expect_identical(zero_rows$candidate_score_similarity, 0)
  expect_identical(zero_rows$candidate_count_similarity_peaks_matched, 0L)
  expect_identical(zero_rows$candidate_adduct_match_mode, "exact_adduct")

  # When Q_ZERO + CCO already has a positive match in df_final, no 0.00 row is emitted
  zero_rows_suppressed <- finalize_ms1_zero_tracker(
    tracker = trk,
    df_final = tidytable::tidytable(
      feature_id = "Q_ZERO",
      candidate_structure_smiles_no_stereo = "CCO",
      candidate_score_similarity = 0.85
    )
  )
  expect_identical(nrow(zero_rows_suppressed), 0L)
})

test_that("finalize_results deduplicates by exact 4-key group across adducts, NA keys, and 1-row inputs", {
  meta <- tidytable::tidytable(
    target_id = c(1L, 2L, 3L, 4L, 5L),
    target_adduct = c("[M+Na]+", "[M+H]+", "[M+Na]+", "[M+H]+", "[M+H]+"),
    target_library = c("Lib1", "Lib1", "Lib1", NA_character_, NA_character_),
    target_spectrum_id = c("s1", "s2", "s3", "s4", "s5"),
    target_smiles = c("CCO", "CCO", "CCO", NA_character_, NA_character_),
    target_smiles_no_stereo = c(
      "CCO",
      "CCO",
      "CCO",
      NA_character_,
      NA_character_
    ),
    target_name = c("A", "A", "A", "B", "B"),
    target_precursorMz = c(100, 100, 122, 150, 150),
    target_neutral_mass = c(99, 99, 99, 149, 149)
  )

  # Single-row fast path (n_sim == 1L)
  out_one <- finalize_results(
    df_sim = tidytable::tidytable(
      feature_id = "F1",
      target_id = 1L,
      precursorMz = 100,
      candidate_spectrum_entropy = 0.5,
      candidate_score_similarity = 0.8,
      candidate_count_similarity_peaks_matched = 3L,
      .similarity_space = "precursor_mz"
    ),
    meta = meta,
    query_meta = tidytable::tidytable(
      feature_id = "F1",
      query_adduct = "[M+H]+",
      query_precursorMz = 100,
      query_neutral_mass = 99
    )
  )
  expect_identical(nrow(out_one), 1L)
  expect_identical(out_one$candidate_spectrum_id[[1L]], "s1")

  # Same (F1, Lib1, CCO) across two distinct query adducts must retain both,
  # while duplicate hits within the same 4-key group keep highest score / best mode_rank;
  # NA library + NA SMILES group also deduplicates cleanly.
  df_sim <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1", "F2", "F2"),
    target_id = c(1L, 2L, 3L, 4L, 5L),
    precursorMz = c(100, 100, 122, 150, 150),
    candidate_spectrum_entropy = rep(0.5, 5L),
    candidate_score_similarity = c(0.9, 0.9, 0.7, 0.6, 0.85),
    candidate_count_similarity_peaks_matched = rep(3L, 5L),
    .similarity_space = c(
      "neutral_M",
      "precursor_mz",
      "precursor_mz",
      "precursor_mz",
      "precursor_mz"
    )
  )
  df_sim$query_adduct <- c(
    "[M+H]+",
    "[M+H]+",
    "[M+Na]+",
    NA_character_,
    NA_character_
  )
  out_multi <- finalize_results(df_sim = df_sim, meta = meta, query_meta = NULL)
  expect_identical(nrow(out_multi), 3L)
  expect_true("s2" %in% out_multi$candidate_spectrum_id)
  expect_true("s3" %in% out_multi$candidate_spectrum_id)
  expect_identical(
    out_multi$candidate_spectrum_id[out_multi$feature_id == "F2"],
    "s5"
  )
})

test_that("log_library_stats filters partial NA structure IDs when no fallback column exists", {
  sp_partial <- Spectra::Spectra(data.frame(
    precursorMz = c(100, 101, 102),
    library = c("LibA", "LibA", "LibB"),
    smiles_no_stereo = c("CCO", NA_character_, NA_character_),
    mz = I(list(50, 50, 50)),
    intensity = I(list(10, 10, 10))
  ))

  rec <- new.env(parent = emptyenv())
  rec$msg <- NULL
  local_mocked_bindings(
    log_info = function(fmt, ...) {
      rec$msg <- sprintf(fmt, ...)
      invisible(NULL)
    }
  )

  expect_null(log_library_stats(sp_partial))
  expect_match(rec$msg, "LibA\\s+2\\s+1")
  expect_match(rec$msg, "LibB\\s+1\\s+0")
})

test_that("finalize_results separates 1-row groups before 2-row groups across all four dedup keys", {
  meta <- tidytable::tidytable(
    target_id = c(1L, 2L, 3L),
    target_adduct = c("[M+H]+", "[M+H]+", "[M+H]+"),
    target_library = c("LibA", "LibB", "LibA"),
    target_spectrum_id = c("s1", "s2", "s3"),
    target_smiles = c("SAME_SMILES", "SAME_SMILES", "SAME_SMILES"),
    target_smiles_no_stereo = c("CC", "CC", "CCC"),
    target_name = c("CompA", "CompB", "CompC"),
    target_precursorMz = c(100, 100, 120),
    target_neutral_mass = c(99, 99, 119)
  )

  # Group layout in sorted deduplication order (feature_id, query_adduct, library, smiles_no_stereo):
  # F0: 1 row  -> F1: 2 rows  (feature_id boundary)
  # F2: [M+H]+ (1 row) -> [M+Na]+ (2 rows) (query_adduct boundary)
  # F3: LibA (1 row) -> LibB (2 rows) (library boundary)
  # F4: CC (1 row) -> CCC (2 rows, same target_smiles!) (smiles_no_stereo boundary)
  # F5: 1 trailing row
  df_sim <- tidytable::tidytable(
    feature_id = c(
      "F0",
      "F1",
      "F1",
      "F2",
      "F2",
      "F2",
      "F3",
      "F3",
      "F3",
      "F4",
      "F4",
      "F4",
      "F5"
    ),
    target_id = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 1L, 3L, 3L, 1L),
    precursorMz = rep(100, 13L),
    candidate_spectrum_entropy = rep(0.5, 13L),
    candidate_score_similarity = c(
      0.90,
      0.85,
      0.40,
      0.80,
      0.82,
      0.30,
      0.80,
      0.84,
      0.25,
      0.80,
      0.86,
      0.20,
      0.95
    ),
    candidate_count_similarity_peaks_matched = rep(3L, 13L),
    .similarity_space = rep("precursor_mz", 13L),
    query_adduct = c(
      "[M+H]+",
      "[M+H]+",
      "[M+H]+",
      "[M+H]+",
      "[M+Na]+",
      "[M+Na]+",
      "[M+H]+",
      "[M+H]+",
      "[M+H]+",
      "[M+H]+",
      "[M+H]+",
      "[M+H]+",
      "[M+H]+"
    )
  )

  out <- finalize_results(df_sim = df_sim, meta = meta, query_meta = NULL)
  expect_identical(nrow(out), 9L)
  expect_identical(
    out$candidate_score_similarity[out$feature_id == "F0"],
    0.90
  )
  expect_identical(
    out$candidate_score_similarity[out$feature_id == "F1"],
    0.85
  )
  expect_identical(
    out$candidate_score_similarity[out$feature_id == "F2"],
    c(0.80, 0.82)
  )
  expect_identical(
    out$candidate_library[out$feature_id == "F3"],
    c("LibA", "LibB")
  )
  expect_identical(
    out$candidate_score_similarity[out$feature_id == "F3"],
    c(0.80, 0.84)
  )
  expect_identical(
    out$candidate_structure_smiles_no_stereo[out$feature_id == "F4"],
    c("CC", "CCC")
  )
  expect_identical(
    out$candidate_score_similarity[out$feature_id == "F4"],
    c(0.80, 0.86)
  )
  expect_identical(
    out$candidate_score_similarity[out$feature_id == "F5"],
    0.95
  )

  # Separate 2-row inputs sharing feature_id so index 1->2 difference relies
  # solely on query_adduct, candidate_library, or smiles_no_stereo respectively.
  base2 <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    target_id = c(1L, 1L),
    precursorMz = c(100, 100),
    candidate_spectrum_entropy = c(0.5, 0.5),
    candidate_score_similarity = c(0.8, 0.7),
    candidate_count_similarity_peaks_matched = c(3L, 3L),
    .similarity_space = c("precursor_mz", "precursor_mz"),
    query_adduct = c("[M+H]+", "[M+H]+")
  )
  q2 <- base2
  q2$query_adduct <- c("[M+H]+", "[M+Na]+")
  expect_identical(nrow(finalize_results(q2, meta)), 2L)

  l2 <- base2
  l2$target_id <- c(1L, 2L)
  expect_identical(nrow(finalize_results(l2, meta)), 2L)

  s2 <- base2
  s2$target_id <- c(1L, 3L)
  expect_identical(nrow(finalize_results(s2, meta)), 2L)
})

test_that("resolve_ms1_query_adduct_map prefers canonical monomers over baseline multimers/exotic losses", {
  ms1_tbl <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F2"),
    candidate_adduct = c("[3M-H]-", "[M-H]-", "[M-C12H20O8-H]-", "[M-H]-"),
    candidate_annotation_level = rep("secondary", 4L),
    candidate_evidence_tier = rep("baseline", 4L),
    candidate_structure_error_mz = c(0.00001, 0.00005, 0.00001, 0.00004)
  )
  out <- resolve_ms1_query_adduct_map(ms1_tbl)
  expect_identical(out$ms1_query_adduct, c("[M-H]-", "[M-H]-"))

  # Primary + supported_strong exotic multimer still yields to simple monomer
  ms1_strong <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    candidate_adduct = c("[2M-H]-", "[M-H]-"),
    candidate_annotation_level = c("primary", "primary"),
    candidate_evidence_tier = c("supported_strong", "supported_strong"),
    candidate_structure_error_mz = c(0.00001, 0.00005)
  )
  expect_identical(
    resolve_ms1_query_adduct_map(ms1_strong)$ms1_query_adduct,
    "[M-H]-"
  )
})

test_that("finalize_results keeps library adduct and precursor mass error for precursor_mz matches", {
  df_sim <- tidytable::tidytable(
    feature_id = "F_CIT",
    target_id = 1L,
    precursorMz = 191.0198,
    candidate_spectrum_entropy = "0.8",
    candidate_score_similarity = "0.958",
    candidate_count_similarity_peaks_matched = "6",
    .similarity_space = "precursor_mz"
  )
  meta <- tidytable::tidytable(
    target_id = 1L,
    target_adduct = "[M-H]-",
    target_library = "massbank",
    target_spectrum_id = "sp_cit",
    target_smiles = "C(C(=O)O)C(CC(=O)O)(C(=O)O)O",
    target_smiles_no_stereo = "C(C(=O)O)C(CC(=O)O)(C(=O)O)O",
    target_name = "Citric Acid",
    target_precursorMz = 191.0197,
    target_neutral_mass = 192.0270
  )
  query_meta <- tidytable::tidytable(
    feature_id = "F_CIT",
    query_adduct = "[3M-H]-",
    query_precursorMz = 191.0198,
    query_neutral_mass = 64.0090
  )
  out <- finalize_results(df_sim = df_sim, meta = meta, query_meta = query_meta)
  expect_identical(out$candidate_adduct, "[M-H]-")
  expect_identical(out$candidate_adduct_match_mode, "precursor_mz")
  expect_equal(out$candidate_structure_error_mz, 0.0001, tolerance = 1e-6)
})

.annotate_mgf_blocks <- function(query, library, ...) {
  dir <- withr::local_tempdir()
  annotate_spectra(
    input = write_test_mgf(query, file.path(dir, "query.mgf")),
    libraries = write_test_mgf(library, file.path(dir, "library.mgf")),
    polarity = "pos",
    output = file.path(dir, "annotations.tsv"),
    method = "cosine",
    threshold = 0,
    ppm = 10,
    dalton = 0.01,
    cutoff = 0,
    min_fragments = 2L,
    ...
  ) |>
    tidytable::fread()
}
.caffeine_block <- function(adduct, headers, offset = 0) {
  format_mgf_block(
    pepmass = calculate_mz_from_mass(194.0804, adduct) + offset,
    peaks = c("83.0604 40", "110.0713 100", "138.0662 80", "163.039 60"),
    extra_headers = c(paste0("ADDUCT=", adduct), headers)
  )
}
.library_headers <- c(
  "SPECTRUMID=A",
  "NAME=caffeine",
  "SMILES=CN1C=NC2=C1C(=O)N(C(=O)N2C)C"
)

test_that("the spectral mass error is measured minus theoretical m/z", {
  error_mz <- function(query_adduct, library_adduct) {
    .annotate_mgf_blocks(
      query = .caffeine_block(query_adduct, "FEATURE_ID=1", offset = 0.001),
      library = .caffeine_block(library_adduct, .library_headers),
      approx = FALSE
    )$candidate_structure_error_mz
  }
  expect_equal(error_mz("[M+H]+", "[M+H]+"), 0.001, tolerance = 1e-3)
  # Matched by neutral mass: still the error of the measured ion
  expect_equal(error_mz("[2M+H]+", "[M+H]+"), 0.001, tolerance = 1e-3)
})

test_that("approx mode rescues no spectrum of another neutral mass", {
  hexose <- format_mgf_block(
    pepmass = 198.0972,
    peaks = c("60.02 40", "83.0604 40", "110.0713 100", "138.0662 80"),
    extra_headers = c(
      "SPECTRUMID=B",
      "NAME=hexose",
      "ADDUCT=[M+NH4]+",
      "SMILES=OCC1OC(O)C(O)C(O)C1O"
    )
  )
  out <- .annotate_mgf_blocks(
    query = c(
      .caffeine_block("[M+H]+", "FEATURE_ID=1"),
      format_mgf_block(
        pepmass = 203.0526,
        peaks = c("60.02 100", "90.03 80"),
        extra_headers = c("FEATURE_ID=2", "ADDUCT=[M+Na]+")
      )
    ),
    library = c(.caffeine_block("[M+Na]+", .library_headers), hexose),
    approx = TRUE
  )
  rescued <- out[out$candidate_adduct_match_mode == "m_delta_rescued", ]
  expect_identical(
    paste(rescued$feature_id, rescued$candidate_structure_name),
    c("1 caffeine", "2 hexose")
  )
  expect_true("precursor_mz" %in% out$candidate_adduct_match_mode)
})

test_that("a raw spectral library is sanitized like the query", {
  # Two peaks within tolerance and a precursor peak
  block <- function(headers) {
    format_mgf_block(
      pepmass = 301,
      peaks = c(
        "100.0001 50",
        "100.005 50",
        "150.1 60",
        "200.2 80",
        "300.999 10",
        "301.0 300"
      ),
      extra_headers = headers
    )
  }
  out <- .annotate_mgf_blocks(
    query = block("FEATURE_ID=1"),
    library = block(.library_headers),
    approx = FALSE
  )
  expect_equal(out$candidate_score_similarity, 1, tolerance = 1e-6)
})

test_that("a similarity of zero keeps the entropy of the library spectrum", {
  query <- .caffeine_block("[M+H]+", "FEATURE_ID=1")
  query <- sub("^(83|110|138|163)[.]", "\\1.5", query)
  out <- .annotate_mgf_blocks(
    query = query,
    library = .caffeine_block("[M+H]+", .library_headers),
    approx = FALSE,
    ms1_annotations = tidytable::tidytable(
      feature_id = "1",
      candidate_structure_smiles_no_stereo = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
      candidate_adduct = "[M+H]+",
      candidate_structure_error_mz = 0,
      candidate_structure_name = "caffeine"
    )
  )
  expect_identical(as.numeric(out$candidate_score_similarity), 0)
  expect_equal(
    out$candidate_spectrum_entropy,
    msentropy::calculate_spectral_entropy(cbind(1:4, c(40, 100, 80, 60))),
    tolerance = 1e-5
  )
})

test_that("filter_library_paths_by_polarity ignores directory names", {
  paths <- c("/repository/a_pos.rds", "/repository/a_neg.rds")
  expect_identical(filter_library_paths_by_polarity(paths, "pos"), paths[[1L]])
})

test_that("a match without library adduct has none that is not verified", {
  exact_mass <- 478.40221
  precursor <- calculate_mz_from_mass(exact_mass, "[M-H4O2+H]+")
  adduct_with <- function(
    query_adduct,
    target_adduct = NA_character_,
    mass_field = "exact_mass"
  ) {
    library <- data.frame(
      msLevel = 2L,
      precursorMz = precursor,
      exact_mass = exact_mass,
      spectrum_id = "S1",
      library = "lib",
      smiles = "C"
    )
    names(library)[names(library) == "exact_mass"] <- mass_field
    meta <- Spectra::Spectra(library) |>
      build_library_metadata(precursor, target_ids = 1L)
    meta$target_adduct <- target_adduct
    finalize_results(
      df_sim = tidytable::tidytable(
        feature_id = "F1",
        target_id = 1L,
        precursorMz = precursor + 0.001,
        candidate_spectrum_entropy = 1,
        candidate_score_similarity = 0.7,
        candidate_count_similarity_peaks_matched = 3L,
        query_adduct = query_adduct,
        query_neutral_mass = calculate_mass_of_m(precursor, query_adduct)
      ),
      meta = meta
    )$candidate_adduct
  }

  expect_identical(adduct_with("[M-C12H20O10]+"), NA_character_)
  expect_identical(adduct_with("[M-H4O2+H]+"), "[M-H4O2+H]+")
  # Raw libraries
  expect_identical(
    adduct_with("[M-C12H20O10]+", mass_field = "EXACTMASS"),
    NA_character_
  )
  expect_identical(
    adduct_with("[M-H4O2+H]+", mass_field = "EXACTMASS"),
    "[M-H4O2+H]+"
  )
  expect_identical(
    adduct_with("[M-H4O2+H]+", mass_field = "comment"),
    NA_character_
  )
  expect_identical(adduct_with("[M+H]+", "[M-H4O2+H]+"), "[M-H4O2+H]+")
})

test_that("import_and_clean_library_collection sanitizes raw mgf libraries", {
  tmp_mgf <- tempfile(fileext = ".mgf")
  on.exit(unlink(tmp_mgf), add = TRUE)
  writeLines(
    c(
      "BEGIN IONS",
      "TITLE=unsorted_zero",
      "PEPMASS=200.0",
      "CHARGE=1+",
      "150.0 100.0",
      "50.0 0.0",
      "100.0 0.0001",
      "END IONS"
    ),
    tmp_mgf
  )
  res <- import_and_clean_library_collection(
    paths = tmp_mgf,
    dalton = 0.01,
    polarity = "pos",
    ppm = 10
  )
  mzs <- Spectra::mz(res)[[1L]]
  ints <- Spectra::intensity(res)[[1L]]
  expect_false(is.unsorted(mzs))
  expect_true(all(is.finite(mzs) & is.finite(ints) & ints > 0))
  expect_equal(mzs, c(100.0, 150.0))
})
