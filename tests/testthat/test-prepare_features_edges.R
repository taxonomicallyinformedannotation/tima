# Test Suite: prepare_features_edges ----

library(testthat)

test_that("prepare_features_edges validates input structure", {
  # Test input without required elements
  expect_error(
    prepare_features_edges(
      input = list("only_one" = "file.tsv"),
      output = "output.tsv"
    ),
    "must contain 'ms1' and 'spectral'",
    class = "tima_validation_error"
  )

  # Test input with NULL names
  expect_error(
    prepare_features_edges(
      input = list("file1.tsv", "file2.tsv"),
      output = "output.tsv"
    ),
    "must contain 'ms1' and 'spectral'",
    class = "tima_validation_error"
  )

  # Test input missing 'spectral'
  expect_error(
    prepare_features_edges(
      input = list("ms1" = "file1.tsv", "other" = "file2.tsv"),
      output = "output.tsv"
    ),
    "must contain 'ms1' and 'spectral'",
    class = "tima_validation_error"
  )
})

test_that("prepare_features_edges validates output parameter", {
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  temp_spectral <- withr::local_tempfile(fileext = ".tsv")

  writeLines("ID1\tID2\n1\t2", temp_ms1)
  writeLines("ID1\tID2\n1\t2", temp_spectral)

  # Test non-character output
  expect_error(
    prepare_features_edges(
      input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
      output = 123
    ),
    "must be a single character string",
    class = "tima_validation_error"
  )

  # Test vector output
  expect_error(
    prepare_features_edges(
      input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
      output = c("out1.tsv", "out2.tsv")
    ),
    "must be a single character string",
    class = "tima_validation_error"
  )
})

test_that("prepare_features_edges validates column name parameters", {
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  temp_spectral <- withr::local_tempfile(fileext = ".tsv")

  writeLines("ID1\tID2\n1\t2", temp_ms1)
  writeLines("ID1\tID2\n1\t2", temp_spectral)

  # Test non-character name_source
  expect_error(
    prepare_features_edges(
      input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
      output = "output.tsv",
      name_source = 123
    ),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )

  # Test vector name_target
  expect_error(
    prepare_features_edges(
      input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
      output = "output.tsv",
      name_source = "ID1",
      name_target = c("ID2", "ID3")
    ),
    "Fix: Ensure the parameter is a length-1 character value",
    fixed = TRUE
  )
})

test_that("prepare_features_edges checks file existence", {
  # Test non-existent ms1 file
  expect_error(
    prepare_features_edges(
      input = list(
        "ms1" = "missing_ms1.tsv",
        "spectral" = "missing_spectral.tsv"
      ),
      output = "output.tsv"
    ),
    "not found",
    class = "tima_validation_error"
  )

  # Test one existing, one missing
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  writeLines("ID1\tID2\n1\t2", temp_ms1)

  expect_error(
    prepare_features_edges(
      input = list("ms1" = temp_ms1, "spectral" = "missing.tsv"),
      output = "output.tsv"
    ),
    "not found",
    class = "tima_validation_error"
  )
})

test_that("prepare_features_edges combines ms1 and spectral edges", {
  # Create MS1 edges file
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  ms1_data <- data.frame(
    ID1 = c("FT001", "FT002"),
    ID2 = c("FT003", "FT004"),
    EdgeType = c("MS1_annotation", "MS1_annotation"),
    stringsAsFactors = FALSE
  )
  write.table(ms1_data, temp_ms1, sep = "\t", row.names = FALSE, quote = FALSE)

  # Create spectral edges file
  temp_spectral <- withr::local_tempfile(fileext = ".tsv")
  spectral_data <- data.frame(
    ID1 = c("FT001", "FT005"),
    ID2 = c("FT002", "FT006"),
    feature_spectrum_entropy = c("0.8", "0.9"),
    feature_spectrum_peaks = c("10", "15"),
    Cosine = c("0.95", "0.88"),
    stringsAsFactors = FALSE
  )
  write.table(
    spectral_data,
    temp_spectral,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  temp_output <- withr::local_tempfile(fileext = ".tsv")

  result <- prepare_features_edges(
    input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
    output = temp_output,
    name_source = "ID1",
    name_target = "ID2"
  )

  expect_equal(result, temp_output)
  expect_true(file.exists(temp_output))

  # Verify combined output
  output_data <- tidytable::fread(temp_output)
  expect_gt(nrow(output_data), 0)
  expect_true("feature_source" %in% colnames(output_data))
  expect_true("feature_target" %in% colnames(output_data))
})

test_that("prepare_features_edges extracts entropy information", {
  # Create MS1 edges file (minimal)
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  ms1_data <- data.frame(
    ID1 = c("FT001"),
    ID2 = c("FT002"),
    stringsAsFactors = FALSE
  )
  write.table(ms1_data, temp_ms1, sep = "\t", row.names = FALSE, quote = FALSE)

  # Create spectral edges with entropy info
  temp_spectral <- withr::local_tempfile(fileext = ".tsv")
  spectral_data <- data.frame(
    ID1 = c("FT001", "FT003"),
    ID2 = c("FT002", "FT004"),
    feature_spectrum_entropy = c("0.85", "0.92"),
    feature_spectrum_peaks = c("12", "18"),
    Cosine = c("0.95", "0.88"),
    stringsAsFactors = FALSE
  )
  write.table(
    spectral_data,
    temp_spectral,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  temp_output <- withr::local_tempfile(fileext = ".tsv")

  result <- prepare_features_edges(
    input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
    output = temp_output,
    name_source = "ID1",
    name_target = "ID2"
  )

  # Verify entropy information is preserved
  output_data <- tidytable::fread(temp_output)
  expect_true("feature_spectrum_entropy" %in% colnames(output_data))
  expect_true("feature_spectrum_peaks" %in% colnames(output_data))
})

test_that("prepare_features_edges standardizes column names", {
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  temp_spectral <- withr::local_tempfile(fileext = ".tsv")

  ms1_data <- data.frame(
    SourceID = c("FT001"),
    TargetID = c("FT002"),
    stringsAsFactors = FALSE
  )
  write.table(ms1_data, temp_ms1, sep = "\t", row.names = FALSE, quote = FALSE)

  spectral_data <- data.frame(
    SourceID = c("FT001"),
    TargetID = c("FT003"),
    feature_spectrum_entropy = c("0.9"),
    feature_spectrum_peaks = c("15"),
    stringsAsFactors = FALSE
  )
  write.table(
    spectral_data,
    temp_spectral,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  temp_output <- withr::local_tempfile(fileext = ".tsv")

  result <- prepare_features_edges(
    input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
    output = temp_output,
    name_source = "SourceID",
    name_target = "TargetID"
  )

  # Verify standardized names
  output_data <- tidytable::fread(temp_output)
  expect_true("feature_source" %in% colnames(output_data))
  expect_true("feature_target" %in% colnames(output_data))
  expect_false("SourceID" %in% colnames(output_data))
  expect_false("TargetID" %in% colnames(output_data))
})

test_that("prepare_features_edges standardizes legacy similarity columns", {
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  temp_spectral <- withr::local_tempfile(fileext = ".tsv")

  ms1_data <- data.frame(
    ID1 = c("FT001"),
    ID2 = c("FT002"),
    stringsAsFactors = FALSE
  )
  write.table(ms1_data, temp_ms1, sep = "\t", row.names = FALSE, quote = FALSE)

  spectral_data <- data.frame(
    ID1 = c("FT001"),
    ID2 = c("FT002"),
    score = c("0.91"),
    matched_peaks = c("2"),
    stringsAsFactors = FALSE
  )
  write.table(
    spectral_data,
    temp_spectral,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  temp_output <- withr::local_tempfile(fileext = ".tsv")

  result <- prepare_features_edges(
    input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
    output = temp_output,
    name_source = "ID1",
    name_target = "ID2"
  )

  output_data <- tidytable::fread(temp_output)
  expect_false("score" %in% colnames(output_data))
  expect_false("matched_peaks" %in% colnames(output_data))
  expect_true("candidate_score_similarity" %in% colnames(output_data))
  expect_true(
    "candidate_count_similarity_peaks_matched" %in% colnames(output_data)
  )
  expect_equal(as.numeric(output_data$candidate_score_similarity[[1]]), 0.91)
  expect_equal(
    as.integer(output_data$candidate_count_similarity_peaks_matched[[1]]),
    2L
  )

  expect_equal(result, temp_output)
})

test_that("prepare_features_edges handles empty input files", {
  # Create empty MS1 edges
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  ms1_empty <- data.frame(
    ID1 = character(0),
    ID2 = character(0)
  )
  write.table(ms1_empty, temp_ms1, sep = "\t", row.names = FALSE, quote = FALSE)

  # Create empty spectral edges
  temp_spectral <- withr::local_tempfile(fileext = ".tsv")
  spectral_empty <- data.frame(
    ID1 = character(0),
    ID2 = character(0),
    feature_spectrum_entropy = character(0),
    feature_spectrum_peaks = character(0)
  )
  write.table(
    spectral_empty,
    temp_spectral,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  temp_output <- withr::local_tempfile(fileext = ".tsv")

  result <- prepare_features_edges(
    input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
    output = temp_output,
    name_source = "ID1",
    name_target = "ID2"
  )

  expect_equal(result, temp_output)
  expect_true(file.exists(temp_output))
})

test_that("prepare_features_edges fills missing target with source", {
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  temp_spectral <- withr::local_tempfile(fileext = ".tsv")

  # MS1 file with some missing targets
  writeLines("ID1\tID2\nFT001\t\nFT003\tFT004", temp_ms1)

  spectral_data <- data.frame(
    ID1 = c("FT001"),
    ID2 = c("FT002"),
    feature_spectrum_entropy = c("0.9"),
    feature_spectrum_peaks = c("15"),
    stringsAsFactors = FALSE
  )
  write.table(
    spectral_data,
    temp_spectral,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  temp_output <- withr::local_tempfile(fileext = ".tsv")

  result <- prepare_features_edges(
    input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
    output = temp_output,
    name_source = "ID1",
    name_target = "ID2"
  )

  # Verify missing targets were filled
  output_data <- tidytable::fread(temp_output, na.strings = c("", "NA"))
  expect_true(!anyNA(output_data$feature_target))
})

test_that("prepare_features_edges merges shared (source, target) edges and retains unmatched entropy self-loops", {
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  temp_spectral <- withr::local_tempfile(fileext = ".tsv")
  temp_output <- withr::local_tempfile(fileext = ".tsv")

  ms1_data <- data.frame(
    ID1 = c("FT001", "FT002"),
    ID2 = c("FT002", "FT003"),
    EdgeType = c("adduct", "adduct"),
    stringsAsFactors = FALSE
  )
  write.table(ms1_data, temp_ms1, sep = "\t", row.names = FALSE, quote = FALSE)

  spectral_data <- data.frame(
    ID1 = c("FT001", "FT004"),
    ID2 = c("FT002", "FT005"),
    feature_spectrum_entropy = c("0.85", "0.92"),
    feature_spectrum_peaks = c("12", "18"),
    candidate_score_similarity = c("0.95", "0.88"),
    candidate_count_similarity_peaks_matched = c("6", "9"),
    stringsAsFactors = FALSE
  )
  write.table(
    spectral_data,
    temp_spectral,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  prepare_features_edges(
    input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
    output = temp_output,
    name_source = "ID1",
    name_target = "ID2"
  )

  output_data <- tidytable::fread(temp_output, na.strings = c("", "NA"))
  shared_row <- output_data[
    output_data$feature_source == "FT001" &
      output_data$feature_target == "FT002",
  ]
  expect_equal(nrow(shared_row), 1L)
  expect_equal(shared_row$EdgeType[[1L]], "adduct")
  expect_equal(as.numeric(shared_row$candidate_score_similarity[[1L]]), 0.95)
  expect_true(any(
    output_data$feature_source == "FT004" &
      output_data$feature_target == "FT004"
  ))

  # Edge cases: read error, no entropy columns in spectral edges, and duplicate edges_ms2 rows triggering full_join fallback
  expect_error(
    testthat::with_mocked_bindings(
      safe_fread = function(...) stop("simulated edge read error"),
      prepare_features_edges(
        input = list("ms1" = temp_ms1, "spectral" = temp_spectral),
        output = temp_output,
        name_source = "ID1",
        name_target = "ID2"
      )
    ),
    regexp = "failed to read edge files",
    class = "tima_runtime_error"
  )

  # Spectral edges without ID1/entropy columns -> features_entropy is empty -> full_join fallback
  temp_spec_no_ent <- withr::local_tempfile(fileext = ".tsv")
  writeLines("OtherCol\tID2\nX1\tFT002", temp_spec_no_ent)
  out_no_ent <- withr::local_tempfile(fileext = ".tsv")
  expect_no_error(
    prepare_features_edges(
      input = list("ms1" = temp_ms1, "spectral" = temp_spec_no_ent),
      output = out_no_ent,
      name_source = "ID1",
      name_target = "ID2"
    )
  )

  # Duplicate (ID1, ID2) with differing and identical entropy in spectral edges -> triggers full_join fallbacks
  temp_spec_dup <- withr::local_tempfile(fileext = ".tsv")
  writeLines(
    "ID1\tID2\tfeature_spectrum_entropy\tCosine\nFT001\tFT002\t0.5\t0.9\nFT001\tFT002\t0.6\t0.8\nFT001\tFT002\t0.6\t0.7",
    temp_spec_dup
  )
  out_dup <- withr::local_tempfile(fileext = ".tsv")
  expect_no_error(
    prepare_features_edges(
      input = list("ms1" = temp_ms1, "spectral" = temp_spec_dup),
      output = out_dup,
      name_source = "ID1",
      name_target = "ID2"
    )
  )
})

## Stage helpers ----

test_that(".prepare_features_edges_check_input requires ms1 and spectral", {
  expect_null(
    .prepare_features_edges_check_input(list(ms1 = "a", spectral = "b"))
  )
  expect_error(
    .prepare_features_edges_check_input(list("a", "b")),
    class = "tima_validation_error"
  )
  expect_error(
    .prepare_features_edges_check_input(list(ms1 = "a")),
    regexp = "input must contain 'ms1' and 'spectral' elements"
  )
})

test_that(".prepare_features_edges_check_files lists missing files", {
  tmp <- withr::local_tempfile(fileext = ".tsv")
  writeLines("a", tmp)
  expect_null(.prepare_features_edges_check_files(list(ms1 = tmp)))
  expect_error(
    .prepare_features_edges_check_files(
      list(ms1 = tmp, spectral = "does_not_exist.tsv")
    ),
    regexp = "does_not_exist.tsv",
    class = "tima_validation_error"
  )
})

test_that(".prepare_features_edges_load reads character tables", {
  tmp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  tmp_ms2 <- withr::local_tempfile(fileext = ".tsv")
  writeLines("ID1\tID2\n1\t2", tmp_ms1)
  writeLines("ID1\tID2\n3\t4\n5\t", tmp_ms2)
  res <- .prepare_features_edges_load(list(ms1 = tmp_ms1, spectral = tmp_ms2))
  expect_identical(names(res), c("ms1", "spectral"))
  expect_identical(res$ms1$ID1, "1")
  expect_identical(res$spectral$ID2, c("4", NA))
})

test_that(".prepare_features_edges_standardize_spectral maps legacy columns", {
  dt <- tidytable::tidytable(score = c("0.5", "1"), matched_peaks = c("3", "4"))
  res <- .prepare_features_edges_standardize_spectral(dt)
  expect_identical(res$candidate_score_similarity, c(0.5, 1))
  expect_identical(res$candidate_count_similarity_peaks_matched, c(3L, 4L))

  kept <- tidytable::tidytable(score = "0.5", candidate_score_similarity = 9)
  res2 <- .prepare_features_edges_standardize_spectral(kept)
  expect_identical(res2$candidate_score_similarity, 9)
  expect_false("candidate_count_similarity_peaks_matched" %in% names(res2))
})

test_that(".prepare_features_edges_drop_legacy removes score columns", {
  dt <- tidytable::tidytable(a = 1, score = 2, matched_peaks = 3)
  expect_identical(names(.prepare_features_edges_drop_legacy(dt)), "a")
  dt0 <- tidytable::tidytable(a = 1)
  expect_identical(.prepare_features_edges_drop_legacy(dt0), dt0)
})

test_that(".prepare_features_edges_entropy keeps distinct entropy rows", {
  ms2 <- tidytable::tidytable(
    ID1 = c("A", "A", "B"),
    ID2 = c("X", "Y", "Z"),
    feature_spectrum_entropy = c("0.1", "0.1", "0.2")
  )
  res <- .prepare_features_edges_entropy(
    ms2,
    c("ID1", "feature_spectrum_entropy"),
    "ID1"
  )
  expect_identical(nrow(res), 2L)
  expect_identical(res$feature_spectrum_entropy, c("0.1", "0.2"))
  expect_identical(
    nrow(.prepare_features_edges_entropy(ms2, character(0), "ID1")),
    0L
  )
})

test_that(".prepare_features_edges_merge_entropy attaches entropy by key", {
  ms1 <- tidytable::tidytable(ID1 = c("A", "C"), ID2 = c("B", "D"))
  ent <- tidytable::tidytable(
    ID1 = c("A", "E"),
    feature_spectrum_entropy = c("0.1", "0.5")
  )
  cols <- c("ID1", "feature_spectrum_entropy")
  res <- .prepare_features_edges_merge_entropy(ms1, ent, cols, "ID1")
  expect_identical(as.character(res$ID1), c("A", "C", "E"))
  expect_identical(res$feature_spectrum_entropy, c("0.1", NA, "0.5"))
  # ms1 is not modified by reference
  expect_identical(names(ms1), c("ID1", "ID2"))

  empty <- .prepare_features_edges_merge_entropy(
    ms1,
    tidytable::tidytable(),
    character(0),
    "ID1"
  )
  expect_identical(empty, ms1)
})

test_that(".prepare_features_edges_merge_spectral fills matched rows", {
  step2 <- tidytable::tidytable(ID1 = c("A", "C"), ID2 = c("B", "D"))
  ms2 <- tidytable::tidytable(
    ID1 = c("A", "E"),
    ID2 = c("B", "F"),
    Cosine = c("0.9", "0.8")
  )
  res <- .prepare_features_edges_merge_spectral(step2, ms2)
  expect_identical(as.character(res$ID1), c("A", "C", "E"))
  expect_identical(res$Cosine, c("0.9", NA, "0.8"))

  none <- .prepare_features_edges_merge_spectral(
    tidytable::tidytable(ID1 = character(0), ID2 = character(0)),
    ms2
  )
  expect_identical(nrow(none), 2L)
})

test_that(".prepare_features_edges_finalize renames, fills and dedups", {
  dt <- data.table::data.table(
    ID1 = c("A", "A", "B"),
    ID2 = c("X", "X", NA),
    score = c("1", "1", "2")
  )
  res <- .prepare_features_edges_finalize(dt, "ID1", "ID2")
  expect_identical(names(res), c("feature_source", "feature_target"))
  expect_identical(res$feature_source, c("A", "B"))
  expect_identical(res$feature_target, c("X", "B"))
})

test_that("prepare_features_edges tags edge_type distinctly and prioritizes structural/spectral over covariance", {
  temp_ms1 <- withr::local_tempfile(fileext = ".tsv")
  writeLines(
    c(
      "feature_source\tfeature_target\tlabel\tp_value\tcorrelation",
      "F1\tF2\t[M+Na]+-[M+H]+\tNA\tNA",
      "F1\tF3\tcovariance\t0.001\t0.95",
      "F2\tF4\tcovariance\t0.002\t0.92",
      "F2\tF4\t[M+K]+-[M+H]+\tNA\tNA",
      "F5\tF5\tNA\tNA\tNA"
    ),
    temp_ms1
  )

  temp_spec <- withr::local_tempfile(fileext = ".tsv")
  writeLines(
    c(
      "feature_source\tfeature_target\tcandidate_score_similarity\tcandidate_count_similarity_peaks_matched\tfeature_spectrum_entropy",
      "F1\tF2\t0.88\t5\t1.2",
      "F6\tF7\t0.75\t4\t0.9"
    ),
    temp_spec
  )

  out_file <- withr::local_tempfile(fileext = ".tsv")
  prepare_features_edges(
    input = list(ms1 = temp_ms1, spectral = temp_spec),
    output = out_file,
    name_source = "feature_source",
    name_target = "feature_target"
  )

  res <- safe_fread(out_file)
  expect_true("edge_type" %in% names(res))
  et_of <- function(s, t) {
    res$edge_type[res$feature_source == s & res$feature_target == t][[1L]]
  }
  expect_identical(et_of("F1", "F2"), "ms1_structural;spectral")
  expect_identical(et_of("F1", "F3"), "intensity_covariance")
  expect_identical(et_of("F2", "F4"), "ms1_structural")
  expect_identical(et_of("F5", "F5"), "self")
  expect_identical(et_of("F6", "F7"), "spectral")
  expect_true("p_value" %in% names(res))
  expect_true("correlation" %in% names(res))
})

test_that("edge tagging helpers handle missing columns and source-based covariance", {
  ms1_src_cov <- tidytable::tidytable(
    ID1 = "F1",
    ID2 = "F2",
    source = "intensity_covariance"
  )
  expect_identical(
    .prepare_features_edges_tag_ms1(ms1_src_cov, "ID1", "ID2")$.edge_type_ms1,
    "intensity_covariance"
  )
  ms1_no_src <- tidytable::tidytable(ID2 = "F2")
  expect_identical(
    .prepare_features_edges_tag_ms1(ms1_no_src, "ID1", "ID2")$.edge_type_ms1,
    "ms1_structural"
  )
  ms1_no_tgt <- tidytable::tidytable(ID1 = "F1")
  expect_identical(
    .prepare_features_edges_tag_ms1(ms1_no_tgt, "ID1", "ID2")$.edge_type_ms1,
    "self"
  )
  ms2_no_tgt <- tidytable::tidytable(ID1 = "F1")
  expect_identical(
    .prepare_features_edges_tag_ms2(ms2_no_tgt, "ID1", "ID2")$.edge_type_ms2,
    "self"
  )

  only_ms2 <- tidytable::tidytable(
    feature_source = "F1",
    feature_target = "F2",
    .edge_type_ms2 = "spectral"
  )
  out_ms2 <- .prepare_features_edges_assign_edge_type(only_ms2)
  expect_identical(out_ms2$edge_type, "spectral")
  expect_false(".edge_type_ms2" %in% names(out_ms2))

  only_ms1 <- tidytable::tidytable(
    feature_source = "F1",
    feature_target = "F2",
    .edge_type_ms1 = "ms1_structural"
  )
  out_ms1 <- .prepare_features_edges_assign_edge_type(only_ms1)
  expect_identical(out_ms1$edge_type, "ms1_structural")
  expect_false(".edge_type_ms1" %in% names(out_ms1))
})

test_that("prepare_features_edges gives one edge per pair in any direction", {
  ms1 <- withr::local_tempfile(fileext = ".tsv")
  writeLines(
    c(
      "ID1\tID2\tlabel\tcorrelation",
      "A\tB\tcovariance\t0.99",
      "B\tA\tH2O loss\t",
      "C\tD\tcovariance\t0.98"
    ),
    ms1
  )
  edges_with <- function(...) {
    spectral <- withr::local_tempfile(fileext = ".tsv")
    writeLines(
      c(
        paste(
          c(
            "ID1",
            "ID2",
            "feature_spectrum_entropy",
            "feature_spectrum_peaks",
            "candidate_score_similarity"
          ),
          collapse = "\t"
        ),
        ...
      ),
      spectral
    )
    output <- withr::local_tempfile(fileext = ".tsv")
    prepare_features_edges(
      input = list(ms1 = ms1, spectral = spectral),
      output = output,
      name_source = "ID1",
      name_target = "ID2"
    )
    edges <- tidytable::fread(output, na.strings = c("", "NA"))
    edges[order(edges$feature_source, edges$feature_target), ]
  }
  one_way <- edges_with(
    "A\tB\t1.1\t11\t0.9",
    "C\tD\t1.3\t13\t0.8",
    "B\tB\t1.2\t12\t",
    "D\tD\t1.4\t14\t"
  )
  other_way <- edges_with(
    "B\tA\t1.2\t12\t0.9",
    "D\tC\t1.4\t14\t0.8",
    "A\tA\t1.1\t11\t",
    "C\tC\t1.3\t13\t"
  )

  for (edges in list(one_way, other_way)) {
    pairs <- edges[edges$feature_source != edges$feature_target, ]
    expect_identical(pairs$feature_source, c("B", "C"))
    expect_identical(pairs$feature_target, c("A", "D"))
    expect_identical(pairs$label, c("H2O loss", "covariance"))
    expect_identical(
      pairs$edge_type,
      c("ms1_structural;spectral", "intensity_covariance;spectral")
    )
    expect_equal(pairs$candidate_score_similarity, c(0.9, 0.8))
    # The entropy is the one of the source
    expect_equal(pairs$feature_spectrum_entropy, c(1.2, 1.3))
    expect_equal(
      edges$feature_spectrum_entropy[match(LETTERS[1:4], edges$feature_source)],
      c(1.1, 1.2, 1.3, 1.4)
    )
  }
})
