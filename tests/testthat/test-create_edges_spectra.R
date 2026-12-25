# Test Suite: create_edges_spectra ----

library(testthat)

.write_two_spec_mgf <- function(
  mz2 = 200,
  peaks2 = c("50 15", "75 25", paste0(mz2, " 35")),
  fid1 = "1",
  fid2 = "2",
  peaks1 = c("50 10", "75 20", "100 30"),
  title1 = "Spectrum1",
  title2 = "Spectrum2",
  .local_envir = parent.frame()
) {
  local_test_mgf(
    c(
      format_mgf_block(
        pepmass = 100,
        peaks = peaks1,
        title = title1,
        extra_headers = paste0("FEATURE_ID=", fid1),
        trailing_blank = TRUE
      ),
      format_mgf_block(
        pepmass = mz2,
        peaks = peaks2,
        title = title2,
        extra_headers = paste0("FEATURE_ID=", fid2)
      )
    ),
    .local_envir = .local_envir
  )
}

.write_minimal_mgf <- function(.local_envir = parent.frame()) {
  local_test_mgf(
    format_mgf_block(pepmass = 100, peaks = "100 10"),
    .local_envir = .local_envir
  )
}

test_that("create_edges_spectra validates input parameter", {
  expect_error(
    create_edges_spectra(input = NULL),
    "must be"
  )

  expect_error(
    create_edges_spectra(input = 123),
    "must be"
  )
})

test_that("create_edges_spectra uses the full similarity graph by default", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_default"))
  mgf_file <- .write_two_spec_mgf(
    mz2 = 101,
    peaks2 = c("50 15", "75 25", "100 35")
  )

  output <- create_edges_spectra(input = mgf_file)
  expect_true(file.exists(output))
})

test_that("create_edges_spectra validates ppm parameter", {
  mgf_file <- .write_minimal_mgf()

  expect_error(
    create_edges_spectra(input = mgf_file, ppm = -10),
    "ppm"
  )
})

test_that("create_edges_spectra validates dalton parameter", {
  mgf_file <- .write_minimal_mgf()

  expect_error(
    create_edges_spectra(input = mgf_file, dalton = -0.01),
    "dalton"
  )
})

test_that("create_edges_spectra validates method parameter", {
  mgf_file <- .write_minimal_mgf()

  expect_error(
    create_edges_spectra(input = mgf_file, method = "unknown_method"),
    "method"
  )
})

test_that("create_edges_spectra validates cutoff parameter", {
  mgf_file <- .write_minimal_mgf()

  expect_error(
    create_edges_spectra(input = mgf_file, cutoff = -0.5),
    "cutoff"
  )
})

test_that("create_edges_spectra validates output parameter", {
  mgf_file <- .write_minimal_mgf()

  expect_error(
    create_edges_spectra(input = mgf_file, output = 123),
    "output must be a single character string",
    class = "tima_validation_error"
  )
})

test_that("create_edges_spectra validates list input file entries", {
  expect_error(
    create_edges_spectra(input = list(1, 2)),
    "all input elements must be character strings",
    class = "tima_validation_error"
  )

  expect_error(
    create_edges_spectra(input = list("missing_a.mgf", "missing_b.mgf")),
    "input file\\(s\\) not found",
    class = "tima_validation_error"
  )
})

test_that("create_edges_spectra checks input file exists", {
  expect_error(
    create_edges_spectra(input = "nonexistent.mgf"),
    "not found|does not exist"
  )
})

test_that("create_edges_spectra handles single spectrum", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_single"))
  mgf_file <- local_test_mgf(format_mgf_block(
    pepmass = "100.5",
    peaks = c("100 10", "101 20"),
    title = "Spectrum1"
  ))

  output <- create_edges_spectra(
    input = mgf_file,
    ppm = 10,
    dalton = 0.01,
    min_fragments = 1L
  )

  expect_true(file.exists(output))

  df <- tidytable::fread(output)
  # Single spectrum should produce zero-row schema with no NA placeholder row
  expect_identical(nrow(df), 0L)
  expect_true(all(
    c(
      "CLUSTERID1",
      "CLUSTERID2",
      "feature_spectrum_entropy",
      "feature_spectrum_peaks",
      "candidate_score_similarity",
      "candidate_count_similarity_peaks_matched"
    ) %in%
      names(df)
  ))
})

test_that("create_edges_spectra creates output file", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_output"))
  mgf_file <- .write_two_spec_mgf()
  saved <- function() {
    list.files(
      get_default_paths()$data$interim$params$path,
      pattern = "_create_edges_spectra.yaml$",
      full.names = TRUE
    )
  }
  unlink(saved())

  output <- create_edges_spectra(
    input = mgf_file,
    ppm = 7
  )

  expect_true(file.exists(output))
  expect_match(output, "\\.tsv$")
  expect_identical(yaml::read_yaml(saved())$ms$tolerances$mass$ppm$ms2, 7)

  df <- tidytable::fread(output)
  expect_false("componentindex" %in% colnames(df))
  expect_false("score" %in% colnames(df))
  expect_false("matched_peaks" %in% colnames(df))
  expect_true("candidate_score_similarity" %in% colnames(df))
  expect_true("candidate_count_similarity_peaks_matched" %in% colnames(df))
})

test_that("create_edges_spectra ignores thresholds and uses the full graph", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_no_threshold"))
  mgf_file <- .write_two_spec_mgf(
    mz2 = 101,
    peaks2 = c("50 15", "75 25", "100 35")
  )

  out <- create_edges_spectra(
    input = mgf_file
  )

  exported <- tidytable::fread(out)
  expect_true(nrow(exported) >= 1)
})

test_that("create_edges_spectra attributes edges by Louvain community", {
  edges <- tidytable::tidytable(
    feature_source = c("A", "B", "C", "D", "E", "F", "A"),
    feature_target = c("B", "C", "A", "E", "F", "D", "D"),
    weight = c(0.95, 0.95, 0.95, 0.95, 0.95, 0.95, 0.05)
  )

  result <- build_components_from_edges(
    edges = edges,
    name_source = "feature_source",
    name_target = "feature_target",
    resolution = 0.1,
    n_iterations = 50L,
    seed = 42,
    label_column = "componentindex",
    cut_to_communities = TRUE
  )

  expect_equal(length(unique(result$components_table$componentindex)), 2)
  expect_equal(nrow(result$edges), 6)
  expect_false(any(
    result$edges$feature_source == "A" & result$edges$feature_target == "D"
  ))
  expect_false(any(
    result$edges$feature_source == "D" & result$edges$feature_target == "A"
  ))
  expect_false("componentindex" %in% names(result$edges))
})

test_that("create_edges_spectra keeps feature IDs from FEATURE_ID (mzTab proxy MGF style)", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_feature_ids"))
  mgf_file <- .write_two_spec_mgf(
    mz2 = 101,
    peaks1 = c("50 10", "75 20"),
    peaks2 = c("50 12", "75 18"),
    title1 = "1",
    title2 = "2"
  )

  output <- create_edges_spectra(
    input = mgf_file
  )

  df <- tidytable::fread(output)
  expect_true(all(c("CLUSTERID1", "CLUSTERID2") %in% colnames(df)))
  expect_true(any(df$CLUSTERID1 == "1" | df$CLUSTERID2 == "2"))
})

test_that("create_edges_spectra() creates edges from two spectra with entropy", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_entropy"))
  mgf_file <- .write_two_spec_mgf()
  out <- create_edges_spectra(
    input = mgf_file,
    method = "entropy"
  )
  expect_true(file.exists(out))
  df <- tidytable::fread(out)
  expect_true(
    nrow(df) <= 1 || all(c("CLUSTERID1", "CLUSTERID2") %in% names(df))
  )
})

test_that("create_edges_spectra() runs with cosine method", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_cosine"))
  mgf_file <- .write_two_spec_mgf()
  out <- create_edges_spectra(
    input = mgf_file,
    method = "cosine"
  )
  expect_true(file.exists(out))
})

test_that("create_edges_spectra handles empty MGF file gracefully", {
  withr::local_dir(new = temp_test_dir("create_edges_empty"))
  mgf_file <- local_test_mgf("")

  # Empty MGF now degrades gracefully with a warning, returns empty output
  expect_warning(
    create_edges_spectra(input = mgf_file, method = "cosine"),
    "No MS2 spectra were found|cannot be annotated by spectral matching"
  )
})

test_that("create_edges_spectra handles invalid/no-content MGF format", {
  withr::local_dir(new = temp_test_dir("create_edges_invalid"))
  mgf_file <- local_test_mgf("INVALID MGF CONTENT")

  # MGF without BEGIN IONS markers yields no spectra; degrades gracefully
  expect_warning(
    create_edges_spectra(input = mgf_file, method = "cosine"),
    "No MS2 spectra were found|cannot be annotated by spectral matching"
  )
})

test_that("create_edges_spectra completes downstream edge-building from parsed spectra", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_downstream"))

  input_file <- .write_two_spec_mgf(
    mz2 = 101,
    peaks2 = c("50 15", "75 25", "100 35"),
    fid1 = "F1",
    fid2 = "F2"
  )

  output_file <- withr::local_tempfile(fileext = ".tsv")

  out <- create_edges_spectra(
    input = input_file,
    output = output_file,
    name_source = "CLUSTERID1",
    name_target = "CLUSTERID2",
    method = "gnps",
    ppm = 10,
    dalton = 0.01,
    cutoff = 0
  )

  expect_identical(out, output_file)

  exported <- tidytable::fread(out)
  expect_true(all(c("CLUSTERID1", "CLUSTERID2") %in% names(exported)))
  expect_true(all(
    c("feature_spectrum_entropy", "feature_spectrum_peaks") %in%
      names(exported)
  ))
  expect_true(any(exported$CLUSTERID1 == "F1" | exported$CLUSTERID2 == "F2"))
})

test_that("create_edges_spectra uses precursor_mz metadata when present", {
  spec_rds <- withr::local_tempfile(fileext = ".rds")
  output_file <- withr::local_tempfile(fileext = ".tsv")

  spectra <- Spectra::Spectra(
    data.frame(
      FEATURE_ID = c("1", "2"),
      precursor_mz = c(100.1, 100.2),
      precursorCharge = c(1L, 1L),
      mz = I(list(c(10, 20), c(10, 20))),
      intensity = I(list(c(100, 90), c(100, 90)))
    )
  )
  saveRDS(spectra, file = spec_rds)

  out <- create_edges_spectra(
    input = spec_rds,
    output = output_file,
    method = "cosine",
    ppm = 10,
    dalton = 0.01,
    cutoff = 0,
    min_fragments = 1L,
    resolution = 0.1,
    n_iterations = 1L,
    seed = 1L
  )

  expect_identical(out, output_file)
  expect_true(file.exists(output_file))

  # Parameter validations and empty-name / community-cut edge cases
  expect_error(
    create_edges_spectra(
      input = spec_rds,
      output = output_file,
      resolution = 0
    ),
    class = "tima_validation_error"
  )
  expect_error(
    create_edges_spectra(
      input = spec_rds,
      output = output_file,
      n_iterations = 0L
    ),
    class = "tima_validation_error"
  )
  expect_error(
    create_edges_spectra(
      input = spec_rds,
      output = output_file,
      seed = NA_real_
    ),
    class = "tima_validation_error"
  )

  out_empty_cut <- withr::local_tempfile(fileext = ".tsv")
  testthat::with_mocked_bindings(
    .prune_intra_community_edges = function(edges, ...) edges[0L, ],
    create_edges_spectra(
      input = spec_rds,
      output = out_empty_cut,
      name_source = "",
      name_target = "",
      method = "cosine",
      ppm = 10,
      dalton = 0.01,
      cutoff = 0,
      min_fragments = 1L
    )
  )
  cut_df <- tidytable::fread(out_empty_cut)
  expect_true(all(c("source", "target") %in% names(cut_df)))
  expect_equal(nrow(cut_df), 2L)
  expect_false(anyNA(cut_df$feature_spectrum_entropy))
  expect_true(all(is.finite(cut_df$feature_spectrum_entropy)))
  expect_false(anyNA(cut_df$feature_spectrum_peaks))
  expect_true(all(cut_df$feature_spectrum_peaks == 2))

  out_ms1_skip <- withr::local_tempfile(fileext = ".tsv")
  testthat::with_mocked_bindings(
    import_spectra = function(...) structure(list(), tima_ms1_skipped = 2L),
    expect_warning(
      create_edges_spectra(input = spec_rds, output = out_ms1_skip),
      class = "tima_ms1_skipped_warning"
    )
  )
})

test_that("create_edges_spectra applies the edge score and matched-peak thresholds", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_thresholds"))
  mgf_file <- .write_two_spec_mgf(
    mz2 = 101,
    peaks2 = c("50 15", "75 25", "100 35")
  )
  n_edges <- function(...) {
    out <- create_edges_spectra(input = mgf_file, ...)
    df <- tidytable::fread(out)
    sum(!is.na(df$candidate_score_similarity))
  }
  expect_gt(n_edges(threshold = 0, matched_peaks = 1L), 0L)
  expect_identical(n_edges(threshold = 0, matched_peaks = 10L), 0L)
  expect_null(.validate_create_edges_input_files(list(mgf_file)))
})

test_that(".prune_and_retain_isolated_edges attaches 1-row entropy_df and handles NULL entropy_df", {
  edges_in <- tidytable::tidytable(
    CLUSTERID1 = "F1",
    CLUSTERID2 = "F2",
    candidate_score_similarity = 0.9,
    candidate_count_similarity_peaks_matched = 3L
  )
  comm <- list(component_membership = c(F1 = 1L, F2 = 2L))
  ent_one <- tidytable::tidytable(
    CLUSTERID1 = "F1",
    feature_spectrum_entropy = 0.75,
    feature_spectrum_peaks = 4L
  )

  res <- .prune_and_retain_isolated_edges(
    edges = edges_in,
    community_result = comm,
    source_col = "CLUSTERID1",
    target_col = "CLUSTERID2",
    entropy_df = ent_one
  )
  expect_identical(nrow(res), 2L)
  f1_row <- res[res$CLUSTERID1 == "F1", ]
  f2_row <- res[res$CLUSTERID1 == "F2", ]
  expect_identical(f1_row$CLUSTERID2[[1L]], "F1")
  expect_equal(f1_row$feature_spectrum_entropy[[1L]], 0.75, tolerance = 1e-12)
  expect_identical(as.integer(f1_row$feature_spectrum_peaks[[1L]]), 4L)
  expect_identical(f2_row$CLUSTERID2[[1L]], "F2")
  expect_true(is.na(f2_row$feature_spectrum_entropy[[1L]]))
  expect_true(is.na(f2_row$feature_spectrum_peaks[[1L]]))

  res_null <- .prune_and_retain_isolated_edges(
    edges = edges_in,
    community_result = comm,
    source_col = "CLUSTERID1",
    target_col = "CLUSTERID2",
    entropy_df = NULL
  )
  expect_identical(nrow(res_null), 2L)
  expect_true(all(is.na(res_null$feature_spectrum_entropy)))
  expect_true(all(is.na(res_null$feature_spectrum_peaks)))

  # Exactly 1 isolated feature (length == 1L) and 0 isolated features (length == 0L)
  edges_3 <- tidytable::tidytable(
    CLUSTERID1 = c("F1", "F1"),
    CLUSTERID2 = c("F2", "F3"),
    candidate_score_similarity = c(0.9, 0.8),
    candidate_count_similarity_peaks_matched = c(3L, 2L)
  )
  res_one_iso <- .prune_and_retain_isolated_edges(
    edges = edges_3,
    community_result = list(
      component_membership = c(F1 = 1L, F2 = 1L, F3 = 2L)
    ),
    source_col = "CLUSTERID1",
    target_col = "CLUSTERID2",
    entropy_df = ent_one
  )
  # F2 is only a target and F3 is isolated: both get a row of their own
  expect_identical(res_one_iso$CLUSTERID1, c("F1", "F2", "F3"))
  expect_identical(res_one_iso$CLUSTERID2, c("F2", "F2", "F3"))

  res_zero_iso <- .prune_and_retain_isolated_edges(
    edges = edges_in,
    community_result = list(component_membership = c(F1 = 1L, F2 = 1L)),
    source_col = "CLUSTERID1",
    target_col = "CLUSTERID2",
    entropy_df = ent_one
  )
  expect_identical(res_zero_iso$CLUSTERID1, c("F1", "F2"))
  expect_identical(res_zero_iso$CLUSTERID2, c("F2", "F2"))
})

.write_family_mgf <- function(order = 1:6, ids = TRUE) {
  # Six spectra sharing fragments, with 3 to 8 peaks each
  blocks <- lapply(order, function(i) {
    peaks <- c(100, 150, 200, 50 + 10 * seq_len(i - 1L) + i / 10)
    format_mgf_block(
      pepmass = 300 + i,
      peaks = paste(sort(peaks), 10 + seq_along(peaks) * i),
      extra_headers = if (ids) paste0("FEATURE_ID=F", i),
      trailing_blank = TRUE
    )
  })
  local_test_mgf(unlist(blocks), .local_envir = parent.frame())
}

test_that("create_edges_spectra gives every feature a row with its entropy and peaks", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_own_rows"))
  out <- create_edges_spectra(
    input = .write_family_mgf(),
    output = "edges.tsv",
    name_source = "source",
    name_target = "target",
    method = "cosine",
    threshold = 0,
    matched_peaks = 1L,
    cutoff = 0
  )
  df <- tidytable::fread(out)
  expect_true(any(df$source != df$target))
  own <- df[!duplicated(df$source), ]
  expect_setequal(own$source, paste0("F", 1:6))
  expect_equal(
    own$feature_spectrum_peaks[order(own$source)],
    3:8
  )
  expect_false(anyNA(own$feature_spectrum_entropy))
})

test_that("create_edges_spectra weighs an edge the same whichever spectrum comes first", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_order"))
  kept <- function(order) {
    out <- create_edges_spectra(
      input = .write_family_mgf(order),
      output = "edges.tsv",
      name_source = "source",
      name_target = "target",
      method = "cosine",
      threshold = 0,
      matched_peaks = 1L,
      cutoff = 0
    )
    df <- tidytable::fread(out)
    df <- df[df$source != df$target, ]
    sort(paste(pmin(df$source, df$target), pmax(df$source, df$target)))
  }
  expect_identical(kept(6:1), kept(1:6))
})

test_that("create_edges_spectra stops when the spectra carry no feature identifier", {
  withr::local_dir(new = temp_test_dir("create_edges_spectra_no_id"))
  expect_error(
    create_edges_spectra(
      input = .write_family_mgf(ids = FALSE),
      output = "edges.tsv"
    ),
    "no feature identifier",
    class = "tima_validation_error"
  )
})

test_that("create_edges_spectra breaks spurious recurring electronic-spike edges when masking enabled", {
  withr::local_dir(new = temp_test_dir("edg_spe_art_mask"))
  n_spec <- 22L
  blocks <- lapply(
    seq_len(n_spec),
    function(i) {
      pre <- 300 + i * 25
      p_real <- c(
        sprintf("%.4f 80", 110 + i * 7.13),
        sprintf("%.4f 70", 140 + i * 9.31)
      )
      format_mgf_block(
        pepmass = pre,
        peaks = c("53.1400 500", "154.6300 450", p_real),
        title = paste0("F", i),
        mslevel = "2",
        extra_headers = paste0("FEATURE_ID=F", i),
        trailing_blank = TRUE
      )
    }
  )
  mgf <- temp_test_path("spikes.mgf")
  writeLines(unlist(blocks), mgf)

  out_unmasked <- temp_test_path("edges_unmasked.tsv")
  suppressWarnings(
    create_edges_spectra(
      input = mgf,
      output = out_unmasked,
      threshold = 0.05,
      matched_peaks = 2L,
      cutoff = 0,
      relative_intensity = 0,
      mask_recurring_artifacts = FALSE
    )
  )
  ed_unmasked <- safe_fread(out_unmasked)
  cross_unmasked <- ed_unmasked[CLUSTERID1 != CLUSTERID2, ]
  expect_gt(nrow(cross_unmasked), 0L)

  out_masked <- temp_test_path("edges_masked.tsv")
  suppressWarnings(
    create_edges_spectra(
      input = mgf,
      output = out_masked,
      threshold = 0.05,
      matched_peaks = 2L,
      cutoff = 0,
      relative_intensity = 0,
      mask_recurring_artifacts = TRUE
    )
  )
  ed_masked <- safe_fread(out_masked)
  cross_masked <- ed_masked[CLUSTERID1 != CLUSTERID2, ]
  expect_identical(nrow(cross_masked), 0L)
})
