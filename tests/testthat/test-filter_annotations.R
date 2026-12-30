# Test Suite: filter_annotations (mother-function only) ----

library(testthat)

# Minimal fixtures for mother-function tests only

.make_ann <- function(path) {
  write.table(
    data.frame(
      feature_id = c("F1", "F2"),
      candidate_library = c("ms1", "spectral"),
      candidate_structure_inchikey_connectivity_layer = c("A", "B"),
      rt = c("1.0", "2.0"),
      candidate_score_similarity = c(NA, 0.8)
    ),
    path,
    sep = "\t",
    row.names = FALSE
  )
  path
}

.make_feat <- function(path) {
  write.table(
    data.frame(
      feature_id = c("F1", "F2"),
      rt = c(1.0, 2.0),
      mz = c(100.05, 150.08)
    ),
    path,
    sep = "\t",
    row.names = FALSE
  )
  path
}

.make_rt <- function(path) {
  write.table(
    data.frame(
      candidate_structure_inchikey_connectivity_layer = c("A", "B"),
      rt_target = c("1.02", "2.05")
    ),
    path,
    sep = "\t",
    row.names = FALSE
  )
  path
}

test_that("annotations without a usable structure do not hide the others", {
  local_quiet_logging()
  directory <- withr::local_tempdir()
  path <- function(name) file.path(directory, name)
  write.table(
    data.frame(
      feature_id = c("F1", "F1", "F2", "F2"),
      candidate_library = c("GNPS", "SIRIUS", "SIRIUS", "TIMA MS1"),
      candidate_structure_name = c("Name only", "Caffeine", NA, NA),
      candidate_structure_smiles_no_stereo = c(NA, "CN", "[PH](=O)(=O)", NA),
      candidate_structure_inchikey_connectivity_layer = c(NA, "A", NA, NA),
      candidate_adduct = "[M+H]+"
    ),
    path("annotations.tsv"),
    sep = "\t",
    row.names = FALSE
  )
  withr::local_dir(directory)
  out <- filter_annotations(
    annotations = path("annotations.tsv"),
    features = .make_feat(path("features.tsv")),
    rts = character(0),
    output = path("out.tsv")
  )
  kept <- tidytable::fread(out)
  expect_identical(kept$feature_id, c("F1", "F2"))
  expect_identical(kept$candidate_library, c("SIRIUS", "TIMA MS1"))
})

test_that("an ion has the same adduct notation in all annotation sources", {
  local_quiet_logging()
  directory <- withr::local_tempdir()
  withr::local_dir(directory)
  write_annotations <- function(name, adducts, library) {
    write.table(
      data.frame(
        feature_id = paste0("F", seq_along(adducts)),
        candidate_library = library,
        candidate_structure_inchikey_connectivity_layer = paste0(
          library,
          seq_along(adducts)
        ),
        candidate_adduct = adducts
      ),
      name,
      sep = "\t",
      row.names = FALSE
    )
    name
  }
  out <- filter_annotations(
    annotations = c(
      mztab = write_annotations(
        "mztab.tsv",
        c("[M+H]1+", "[M+2H]2+", "[M+NH4]+", "[M+?]+"),
        "Other"
      ),
      ms1 = write_annotations("ms1.tsv", c("[M+H]+", "[M+H2]2+"), "TIMA MS1")
    ),
    features = .make_feat("features.tsv"),
    rts = character(0),
    output = "out.tsv"
  )
  kept <- tidytable::fread(out, na.strings = "")
  expect_identical(
    kept$candidate_adduct[kept$candidate_library %in% "Other"],
    c("[M+H]+", "[M+H2]2+", "[M+H4N]+", "[M+?]+")
  )
})

# Validation through mother function

test_that("filter_annotations() errors on missing annotations file", {
  feat <- tempfile(fileext = ".tsv")
  out <- tempfile(fileext = ".tsv")
  .make_feat(feat)
  expect_error(
    filter_annotations(
      annotations = "nope.tsv",
      features = feat,
      rts = character(0),
      output = out
    ),
    "annotation file"
  )
})

test_that("filter_annotations() errors on missing features file", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  out <- tempfile(fileext = ".tsv")
  expect_error(
    filter_annotations(
      annotations = ann,
      features = "nope.tsv",
      rts = character(0),
      output = out
    ),
    "features file"
  )
})

test_that("filter_annotations() keeps every annotation when no RT library is given", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)
  out <- tempfile(fileext = ".tsv")
  res <- filter_annotations(
    annotations = ann,
    features = feat,
    rts = character(0),
    output = out,
    tolerance_rt = 0.5
  )
  kept <- tidytable::fread(res)
  expect_identical(kept$feature_id, c("F1", "F2"))
  expect_identical(
    kept$candidate_structure_inchikey_connectivity_layer,
    c("A", "B")
  )
  expect_true(all(is.na(kept$candidate_structure_error_rt)))
})

test_that("filter_annotations() keeps every annotation when features have no rt column", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  write.table(
    data.frame(
      feature_id = c("F1", "F2"),
      mz = c(100.05, 150.08)
    ),
    feat,
    sep = "\t",
    row.names = FALSE
  )
  out <- tempfile(fileext = ".tsv")
  res <- filter_annotations(
    annotations = ann,
    features = feat,
    rts = character(0),
    output = out,
    tolerance_rt = 0.5
  )
  kept <- tidytable::fread(res)
  expect_identical(kept$feature_id, c("F1", "F2"))
  expect_identical(
    kept$candidate_structure_inchikey_connectivity_layer,
    c("A", "B")
  )
  expect_true(all(is.na(kept$candidate_structure_error_rt)))
})

test_that("filter_annotations() skips RT filtering when features lack rt column", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  write.table(
    data.frame(
      feature_id = c("F1", "F2"),
      mz = c(100.05, 150.08)
    ),
    feat,
    sep = "\t",
    row.names = FALSE
  )
  rts <- tempfile(fileext = ".tsv")
  .make_rt(rts)
  out <- tempfile(fileext = ".tsv")
  # Should succeed (log_warn is issued but doesn't raise R warning)
  res <- filter_annotations(
    annotations = ann,
    features = feat,
    rts = rts,
    output = out,
    tolerance_rt = 0.5
  )
  expect_true(file.exists(res))
})

test_that("filter_annotations() errors on invalid tolerance_rt with RT library", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)
  rts <- tempfile(fileext = ".tsv")
  .make_rt(rts)
  out <- tempfile(fileext = ".tsv")
  expect_error(
    filter_annotations(
      annotations = ann,
      features = feat,
      rts = rts,
      output = out,
      tolerance_rt = -1
    ),
    "tolerance_rt must be"
  )
})

## Internal Helper Tests ----

test_that("validate_filter_annotations_inputs validates tolerance_rt with RT library", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)
  rts <- tempfile(fileext = ".tsv")
  .make_rt(rts)

  expect_error(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = feat,
      rts = rts,
      output = tempfile(),
      tolerance_rt = 0
    ),
    "tolerance_rt must be a positive number"
  )

  expect_error(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = feat,
      rts = rts,
      output = tempfile(),
      tolerance_rt = -5
    ),
    "tolerance_rt must be a positive number"
  )

  expect_error(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = feat,
      rts = rts,
      output = tempfile(),
      tolerance_rt = "invalid"
    ),
    "tolerance_rt must be a positive number"
  )
})

test_that("validate_filter_annotations_inputs allows invalid tolerance_rt without RT library", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)

  # Should NOT error when rts is empty, even with bad tolerance_rt
  expect_silent(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = feat,
      rts = character(0),
      output = tempfile(),
      tolerance_rt = -5
    )
  )
})

test_that("validate_filter_annotations_inputs validates output path", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)

  expect_error(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = feat,
      rts = character(0),
      output = c("path1", "path2"),
      tolerance_rt = 0.5
    ),
    "output must be a single character string"
  )

  expect_error(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = feat,
      rts = character(0),
      output = 123,
      tolerance_rt = 0.5
    ),
    "output must be a single character string"
  )
})

test_that("validate_filter_annotations_inputs validates features", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)

  expect_error(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = "nonexistent.tsv",
      rts = character(0),
      output = tempfile(),
      tolerance_rt = 0.5
    ),
    "features file not found"
  )

  expect_error(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = c("feat1", "feat2"),
      rts = character(0),
      output = tempfile(),
      tolerance_rt = 0.5
    ),
    "features must be a single character string"
  )
})

test_that("validate_filter_annotations_inputs validates annotations list", {
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)

  expect_error(
    validate_filter_annotations_inputs(
      annotations = list(),
      features = feat,
      rts = character(0),
      output = tempfile(),
      tolerance_rt = 0.5
    ),
    "annotations must be a non-empty"
  )
})

test_that("validate_filter_annotations_inputs accepts valid character vector annotations", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)

  expect_silent(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = feat,
      rts = character(0),
      output = tempfile(),
      tolerance_rt = 0.5
    )
  )
})

test_that("filter_ms1_redundancy filters correctly with quality gate", {
  ms1_data <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F4"),
    candidate_structure_inchikey_connectivity_layer = c("A", "B", "C", "D"),
    candidate_library = c("ms1", "ms1", "ms1", "ms1"),
    score = c(0.5, 0.6, 0.7, 0.8)
  )

  spectral_data <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F4"),
    candidate_structure_inchikey_connectivity_layer = c("A", "B", "D"),
    candidate_library = c("spectral", "spectral", "spectral"),
    score = c(0.8, 0.9, 0.3),
    candidate_score_similarity = c("0.8", "0.9", "0.1"),
    candidate_count_similarity_peaks_matched = c("3", "5", "0")
  )

  ann_list <- list(
    ms1 = ms1_data,
    spectral = spectral_data
  )

  result <- filter_ms1_redundancy(ann_list)

  # F1, F2: high-quality spectral → MS1 suppressed
  # F3: no spectral match → MS1 kept
  # F4: low-quality spectral (sim=0.1, peaks=0) → MS1 NOT suppressed
  ms1_results <- result |>
    tidytable::filter(candidate_library == "ms1")
  expect_equal(nrow(ms1_results), 2)
  expect_true(all(c("F3", "F4") %in% ms1_results$feature_id))

  # All spectral annotations preserved regardless of quality
  spectral_results <- result |>
    tidytable::filter(candidate_library == "spectral")
  expect_equal(nrow(spectral_results), 3)
})

test_that("filter_ms1_redundancy handles no MS1 annotations", {
  spectral_data <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c("A", "B"),
    candidate_library = c("spectral", "spectral")
  )

  ann_list <- list(spectral = spectral_data)

  result <- filter_ms1_redundancy(ann_list)
  expect_equal(nrow(result), 2)
  expect_true(all(result$candidate_library == "spectral"))
})

test_that("filter_ms1_redundancy keeps MS1 annotations that come alone", {
  ms1 <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = "IK1"
  )
  expect_equal(filter_ms1_redundancy(list(ms1 = ms1)), ms1)
})

test_that("apply_rt_filter computes RT errors without hard cutoff", {
  features_ann <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    candidate_structure_inchikey_connectivity_layer = c("A", "B", "C"),
    rt = c("1.0", "2.0", "3.0")
  )

  rt_lib <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("A", "B", "C"),
    rt_target = c("1.02", "2.5", "3.01")
  )

  result <- apply_rt_filter(features_ann, rt_lib)

  # All rows should be kept (no hard cutoff); RT errors are computed

  expect_equal(nrow(result), 3)
  expect_true("candidate_structure_error_rt" %in% names(result))
  # F1: error = -0.02, F2: error = -0.5, F3: error = -0.01
  expect_true(!anyNA(result$candidate_structure_error_rt))
  # F2 has the largest error
  expect_true(
    abs(result$candidate_structure_error_rt[result$feature_id == "F2"]) > 0.4
  )
})

test_that("apply_rt_filter keeps annotations without RT target", {
  features_ann <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c("A", "B"),
    rt = c("1.0", "2.0")
  )

  rt_lib <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("A"),
    rt_target = c("1.02")
  )

  result <- apply_rt_filter(features_ann, rt_lib)

  # F1 should pass (within tolerance), F2 should also pass (no RT target)
  expect_equal(nrow(result), 2)
})

test_that("filter_annotations handles multiple annotation files", {
  ann1 <- tempfile(fileext = ".tsv")
  ann2 <- tempfile(fileext = ".tsv")
  .make_ann(ann1)
  .make_ann(ann2)
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)
  out <- tempfile(fileext = ".tsv")

  result <- filter_annotations(
    annotations = c(ann1, ann2),
    features = feat,
    rts = character(0),
    output = out,
    tolerance_rt = 0.5
  )

  expect_true(file.exists(result))
})

test_that("validate_filter_annotations_inputs rejects non-character list elements", {
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)

  expect_error(
    validate_filter_annotations_inputs(
      annotations = list(123),
      features = feat,
      rts = character(0),
      output = tempfile(),
      tolerance_rt = 0.5
    ),
    "all annotation elements must be character strings"
  )
})

test_that("validate_filter_annotations_inputs rejects missing RT library files", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)

  expect_error(
    validate_filter_annotations_inputs(
      annotations = ann,
      features = feat,
      rts = "does_not_exist_rt.tsv",
      output = tempfile(),
      tolerance_rt = 0.5
    ),
    "retention time file\\(s\\) not found"
  )
})

test_that("apply_rt_filter deduplicates multiple RT matches to best one", {
  features_ann <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = "A",
    rt = "1.0"
  )

  # Two RT entries for same structure -> duplicate join rows
  rt_lib <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("A", "A"),
    rt_target = c("1.00", "1.10")
  )

  result <- apply_rt_filter(features_ann, rt_lib)

  # Should deduplicate to best match (error = 0.0)
  expect_equal(nrow(result), 1L)
  expect_true("candidate_structure_error_rt" %in% names(result))
  expect_equal(result$candidate_structure_error_rt[[1L]], 0.0)
})

test_that("apply_rt_filter deduplicates to best RT match when tolerance is finite", {
  features_ann <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = "A",
    rt = "1.0"
  )

  rt_lib <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("A", "A"),
    rt_target = c("1.20", "1.01")
  )

  result <- apply_rt_filter(features_ann, rt_lib)

  expect_equal(nrow(result), 1L)
  expect_true(abs(result$candidate_structure_error_rt[[1L]]) < 0.05)
})

test_that("filter_annotations errors when RT table has neither rt nor rt_target", {
  ann <- tempfile(fileext = ".tsv")
  .make_ann(ann)
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)
  bad_rt <- tempfile(fileext = ".tsv")
  write.table(
    data.frame(
      candidate_structure_inchikey_connectivity_layer = c("A", "B"),
      wrong_col = c("1", "2")
    ),
    bad_rt,
    sep = "\t",
    row.names = FALSE
  )

  expect_error(
    filter_annotations(
      annotations = ann,
      features = feat,
      rts = bad_rt,
      output = tempfile(fileext = ".tsv"),
      tolerance_rt = 0.5
    ),
    "retention time library must contain column 'rt' or 'rt_target'",
    class = "tima_validation_error"
  )
})

test_that("filter_annotations accepts RT libraries already using rt_target", {
  ann <- tempfile(fileext = ".tsv")
  # Keep annotation table without rt column to avoid rt/rt suffix ambiguity.
  write.table(
    data.frame(
      feature_id = c("F1", "F2"),
      candidate_library = c("ms1", "spectral"),
      candidate_structure_inchikey_connectivity_layer = c("A", "B"),
      candidate_score_similarity = c(NA, 0.8)
    ),
    ann,
    sep = "\t",
    row.names = FALSE
  )
  feat <- tempfile(fileext = ".tsv")
  .make_feat(feat)
  rt_target_file <- tempfile(fileext = ".tsv")
  write.table(
    data.frame(
      candidate_structure_inchikey_connectivity_layer = c("A", "B"),
      rt_target = c("1.02", "2.05")
    ),
    rt_target_file,
    sep = "\t",
    row.names = FALSE
  )

  out <- tempfile(fileext = ".tsv")
  res <- filter_annotations(
    annotations = ann,
    features = feat,
    rts = rt_target_file,
    output = out,
    tolerance_rt = 0.2
  )

  expect_true(file.exists(res))
})

test_that("filter_annotations removes candidates beyond a finite RT tolerance", {
  dir <- withr::local_tempdir()
  write <- function(name, ...) {
    path <- file.path(dir, name)
    tidytable::fwrite(data.frame(...), path, sep = "\t")
    path
  }
  annotations <- write(
    "ann.tsv",
    feature_id = "F1",
    candidate_library = "spectral",
    candidate_structure_inchikey_connectivity_layer = c("NEAR", "FAR", "NONE"),
    candidate_score_similarity = 0.8
  )
  features <- write("feat.tsv", feature_id = "F1", rt = 1, mz = 200)
  rts <- write(
    "rt.tsv",
    candidate_structure_inchikey_connectivity_layer = c("NEAR", "FAR"),
    rt = c(1.1, 3)
  )
  kept <- function(tolerance_rt) {
    out <- filter_annotations(
      annotations = annotations,
      features = features,
      rts = rts,
      output = file.path(dir, "out.tsv"),
      tolerance_rt = tolerance_rt
    )
    sort(
      tidytable::fread(out)$candidate_structure_inchikey_connectivity_layer
    )
  }
  expect_identical(kept(0.2), c("NEAR", "NONE"))
  expect_identical(kept(Inf), c("FAR", "NEAR", "NONE"))
})

test_that("enforce_ms1_adduct_semantics drops incompatible non-MS1 adducts and keeps exact matches", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1"),
    mz = c(200, 200, 200),
    candidate_library = c("TIMA MS1", "spectral", "spectral"),
    candidate_adduct = c("[M+NH4]+", "[M+H]+", "[M+NH4]+"),
    candidate_annotation_level = c("primary", NA, NA),
    candidate_evidence_tier = c("supported_strong", NA, NA)
  )

  out <- enforce_ms1_adduct_semantics(df)

  # A library match has a similarity, whatever the name of its library
  named <- df
  named$candidate_library[2:3] <- "gnps"
  named$candidate_score_similarity <- c(NA, "0.9", "0.9")
  audit <- attr(enforce_ms1_adduct_semantics(named), "adduct_semantics_audit")
  expect_identical(audit$n_removed_spectral, 1L)

  # Non-MS1 [M+H]+ is incompatible with strong [M+NH4]+ at same m/z and must drop.
  expect_false(any(
    out$candidate_library == "spectral" & out$candidate_adduct == "[M+H]+"
  ))
  expect_true(any(
    out$candidate_library == "spectral" & out$candidate_adduct == "[M+NH4]+"
  ))
  expect_true(any(out$candidate_adduct_match_mode == "exact_adduct"))
})

test_that("enforce_ms1_adduct_semantics tags neutral-mass rescue as m_delta_rescued", {
  m_ref <- 300
  mz_ms1 <- calculate_mz_from_mass(m_ref, "[M+NH4]+")
  mz_spec <- calculate_mz_from_mass(m_ref, "[M+H]+")

  df <- tidytable::tidytable(
    feature_id = c("F2", "F2"),
    mz = c(mz_ms1, mz_spec),
    candidate_library = c("TIMA MS1", "spectral"),
    candidate_adduct = c("[M+NH4]+", "[M+H]+"),
    candidate_annotation_level = c("primary", NA),
    candidate_evidence_tier = c("supported_strong", NA)
  )

  out <- enforce_ms1_adduct_semantics(df)
  rescued <- out |>
    tidytable::filter(candidate_library == "spectral")

  expect_equal(nrow(rescued), 1L)
  expect_identical(rescued$candidate_adduct_match_mode[[1L]], "m_delta_rescued")
})

test_that("enforce_ms1_adduct_semantics populates default rescue annotation_note and preserves existing note", {
  m_ref <- 300
  mz_ms1 <- calculate_mz_from_mass(m_ref, "[M+NH4]+")
  mz_spec <- calculate_mz_from_mass(m_ref, "[M+H]+")

  df <- tidytable::tidytable(
    feature_id = c("F2", "F2", "F2"),
    mz = c(mz_ms1, mz_spec, mz_spec),
    candidate_library = c("TIMA MS1", "spectral", "spectral"),
    candidate_adduct = c("[M+NH4]+", "[M+H]+", "[M+H]+"),
    candidate_annotation_level = c("primary", NA, NA),
    candidate_evidence_tier = c("supported_strong", NA, NA),
    annotation_note = c(NA_character_, "prior_note", NA_character_)
  )

  out <- enforce_ms1_adduct_semantics(df)
  rescued <- out |>
    tidytable::filter(candidate_library == "spectral")

  expect_equal(nrow(rescued), 2L)
  expect_identical(rescued$annotation_note[[1L]], "prior_note")
  expect_identical(
    rescued$annotation_note[[2L]],
    "Adduct differs from strong MS1 state; retained by neutral-mass delta consistency"
  )
})

test_that("filter_ms1_redundancy handles NA connectivity layer consistently with anti_join", {
  ms1_data <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    candidate_structure_inchikey_connectivity_layer = c(
      NA_character_,
      "B",
      NA_character_
    ),
    candidate_library = c("ms1", "ms1", "ms1")
  )
  spectral_data <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c(NA_character_, "B"),
    candidate_library = c("spectral", "spectral"),
    candidate_score_similarity = c("0.9", "0.9"),
    candidate_count_similarity_peaks_matched = c("5", "5")
  )
  res <- filter_ms1_redundancy(list(ms1 = ms1_data, spectral = spectral_data))
  ms1_kept <- res |> tidytable::filter(candidate_library == "ms1")
  expect_equal(ms1_kept$feature_id, "F3")
})

test_that("apply_rt_filter handles mixed single/multi RT entries and pre-existing duplicates", {
  features_ann <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F3"),
    candidate_structure_inchikey_connectivity_layer = c("A", "A", "B", "C"),
    candidate_library = c("ms1", "ms1", "spectral", "sirius"),
    rt = c("5.0", "5.0", "8.0", NA_character_)
  )
  rt_lib <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c(
      "A",
      "A",
      "B",
      "C",
      "C"
    ),
    rt_target = c("5.5", "4.9", "8.2", "3.0", "4.0"),
    type = "experimental"
  )
  res <- apply_rt_filter(features_ann, rt_lib)
  expect_equal(nrow(res), 3L)
  expect_equal(
    res$candidate_structure_error_rt[res$feature_id == "F1"],
    0.1,
    tolerance = 1e-6
  )
  expect_equal(
    res$candidate_structure_error_rt[res$feature_id == "F2"],
    -0.2,
    tolerance = 1e-6
  )
  expect_true(is.na(res$candidate_structure_error_rt[res$feature_id == "F3"]))
})

test_that("validate_filter_annotations_inputs, filter_ms1_redundancy, apply_rt_filter, and enforce_ms1_adduct_semantics cover remaining branches", {
  tmp_dir <- withr::local_tempdir()
  valid_file <- file.path(tmp_dir, "valid.tsv")
  writeLines("feature_id\nF1", valid_file)

  # 1. validate_filter_annotations_inputs error paths
  expect_error(
    validate_filter_annotations_inputs(
      annotations = list(file.path(tmp_dir, "missing_list.tsv")),
      features = valid_file,
      rts = NULL,
      output = "out.tsv",
      tolerance_rt = 0.5
    ),
    "annotation file\\(s\\) not found",
    class = "tima_validation_error"
  )
  expect_error(
    validate_filter_annotations_inputs(
      annotations = character(0),
      features = valid_file,
      rts = NULL,
      output = "out.tsv",
      tolerance_rt = 0.5
    ),
    "annotations must be a non-empty character vector or list",
    class = "tima_validation_error"
  )

  expect_error(
    validate_filter_annotations_inputs(
      annotations = valid_file,
      features = valid_file,
      rts = valid_file,
      output = "out.tsv",
      tolerance_rt = 0
    ),
    "tolerance_rt must be a positive number",
    class = "tima_validation_error"
  )

  # 2. filter_ms1_redundancy: exact boundary (sim == 0.3, peaks == 2), inchikey_no_stereo key, NA feature_id in spectral, and 1-col anti_join fallback
  res_nostereo <- filter_ms1_redundancy(list(
    ms1 = tidytable::tidytable(
      feature_id = c("F1", "F2", NA_character_),
      candidate_structure_inchikey_no_stereo = c("IK1", "IK2", "IK3"),
      candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2", "IK3")
    ),
    spectral = tidytable::tidytable(
      feature_id = c("F1", NA_character_),
      candidate_structure_inchikey_no_stereo = c("IK1", NA_character_),
      candidate_structure_inchikey_connectivity_layer = c("IK1", NA_character_),
      candidate_score_similarity = c("0.3", "0.9"),
      candidate_count_similarity_peaks_matched = c("2", "5")
    )
  ))
  expect_identical(nrow(res_nostereo), 4L)

  res_1col_join <- filter_ms1_redundancy(list(
    ms1 = tidytable::tidytable(feature_id = c("F1", "F2")),
    spectral = tidytable::tidytable(
      feature_id = "F1",
      candidate_score_similarity = "0.9",
      candidate_count_similarity_peaks_matched = "5"
    )
  ))
  expect_identical(res_1col_join$feature_id, c("F2", "F1"))

  # 3. apply_rt_filter: empty rt_table, single-RT drop_rt_cols, multi-RT drop_rt_cols, and left_join fallback (extra column in rt_table)
  f_ann_type <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c("A", "B"),
    candidate_library = c("ms1", "spectral"),
    rt = c("5.0", "8.0"),
    type = c("old1", "old2")
  )
  res_empty_rt <- apply_rt_filter(
    f_ann_type,
    tidytable::tidytable()
  )
  expect_true(all(is.na(res_empty_rt$candidate_structure_error_rt)))
  expect_false("type" %in% names(res_empty_rt))

  res_single_drop <- apply_rt_filter(
    f_ann_type,
    tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = "A",
      rt_target = "4.5"
    )
  )
  expect_false("type" %in% names(res_single_drop))
  expect_equal(res_single_drop$candidate_structure_error_rt, c(0.5, NA_real_))

  res_multi_drop <- apply_rt_filter(
    f_ann_type,
    tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = c("A", "A"),
      rt_target = c(NA_character_, NA_character_)
    )
  )
  expect_false("type" %in% names(res_multi_drop))

  res_lj_fallback <- apply_rt_filter(
    tidytable::tidytable(
      feature_id = c("F1", "F2"),
      candidate_structure_inchikey_connectivity_layer = c("A", "B"),
      candidate_library = c("ms1", "spectral"),
      rt = c("5.0", "8.0")
    ),
    tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = c("A", "A", "B"),
      rt_target = c("4.8", "6.0", "8.5"),
      extra_rt_col = c("e1", "e2", "e3")
    )
  )
  expect_identical(nrow(res_lj_fallback), 2L)
  expect_equal(
    res_lj_fallback$candidate_structure_error_rt[
      res_lj_fallback$feature_id == "F1"
    ],
    0.2,
    tolerance = 1e-6
  )

  # 4. enforce_ms1_adduct_semantics: 0-row, missing library col, missing mz col,
  # multiple primary strong MS1 adducts per feature, and pre-populated match_mode
  expect_identical(
    nrow(enforce_ms1_adduct_semantics(tidytable::tidytable())),
    0L
  )

  res_nomz <- enforce_ms1_adduct_semantics(
    tidytable::tidytable(
      feature_id = c("F1", "F2"),
      candidate_adduct = c("[M+H]+", "[M+Na]+")
    )
  )
  expect_identical(
    res_nomz$candidate_adduct_match_mode,
    c("unconstrained", "unconstrained")
  )

  res_multi_strong <- enforce_ms1_adduct_semantics(
    tidytable::tidytable(
      feature_id = c("F1", "F1", "F1", "F2"),
      mz = c(101.0073, 101.0073, 101.0073, 200.0),
      candidate_adduct = c("[M+H]+", "[M+Na]+", "[M+H]+", "[M+H]+"),
      candidate_library = c("ms1", "ms1", "spectral", "ms1"),
      candidate_annotation_level = c("primary", "primary", NA, "primary"),
      candidate_evidence_tier = c(
        "supported_strong",
        "supported_strong",
        NA,
        "supported_strong"
      ),
      candidate_structure_error_mz = c("0.0001", "0.0050", "0.0002", "0.0001"),
      candidate_adduct_match_mode = c("preset", NA, NA, NA)
    )
  )
  expect_true("preset" %in% res_multi_strong$candidate_adduct_match_mode)
  expect_true("exact_adduct" %in% res_multi_strong$candidate_adduct_match_mode)

  # 5. filter_ms1_redundancy transfers 0.00 spectral similarity onto MS1 row
  # in-place without duplicating rows and drops unassociated 0.00 spectral rows
  res_zero_merge <- filter_ms1_redundancy(list(
    ms1 = tidytable::tidytable(
      feature_id = c("F1", "F2"),
      candidate_structure_inchikey_no_stereo = c(
        "IK_MEASURED_ZERO",
        "IK_MS1_ONLY"
      ),
      candidate_structure_inchikey_connectivity_layer = c(
        "IK_MEASURED_ZERO",
        "IK_MS1_ONLY"
      ),
      candidate_library = c("TIMA MS1", "TIMA MS1"),
      candidate_annotation_level = c("primary", "primary"),
      candidate_evidence_tier = c("supported_strong", "supported_strong"),
      candidate_score_similarity = c(NA_character_, NA_character_),
      candidate_count_similarity_peaks_matched = c(NA_character_, NA_character_)
    ),
    spectral = tidytable::tidytable(
      feature_id = c("F1", "F1"),
      candidate_structure_inchikey_no_stereo = c(
        "IK_MEASURED_ZERO",
        "IK_NON_MS1_ZERO"
      ),
      candidate_structure_inchikey_connectivity_layer = c(
        "IK_MEASURED_ZERO",
        "IK_NON_MS1_ZERO"
      ),
      candidate_library = c("ISDB", "ISDB"),
      candidate_annotation_level = c(NA_character_, NA_character_),
      candidate_evidence_tier = c(NA_character_, NA_character_),
      candidate_score_similarity = c("0", "0"),
      candidate_count_similarity_peaks_matched = c("0", "0")
    )
  ))
  expect_identical(nrow(res_zero_merge), 2L)
  expect_identical(res_zero_merge$candidate_library, c("TIMA MS1", "TIMA MS1"))
  expect_identical(
    res_zero_merge$candidate_annotation_level,
    c("primary", "primary")
  )
  expect_identical(
    res_zero_merge$candidate_score_similarity,
    c("0", NA_character_)
  )
  expect_identical(
    res_zero_merge$candidate_count_similarity_peaks_matched,
    c("0", NA_character_)
  )

  # 6. Additional edge cases: zero-transfer when ms1_tbl lacks column, apply_rt_filter with no matches,
  # enforce_ms1_adduct_semantics without error_mz / without candidate_library / empty chosen_strong_idx,
  # and filter_annotations with duplicate feature_id, rt column in rts, duplicate RT standards, and unannotated features
  res_zero_newcol <- filter_ms1_redundancy(list(
    ms1 = tidytable::tidytable(
      feature_id = "F1",
      candidate_structure_inchikey_no_stereo = "IK_Z",
      candidate_structure_inchikey_connectivity_layer = "IK_Z"
    ),
    spectral = tidytable::tidytable(
      feature_id = "F1",
      candidate_structure_inchikey_no_stereo = "IK_Z",
      candidate_structure_inchikey_connectivity_layer = "IK_Z",
      candidate_score_similarity = "0",
      candidate_count_similarity_peaks_matched = "0",
      candidate_spectrum_id = "SP1"
    )
  ))
  expect_identical(res_zero_newcol$candidate_spectrum_id, "SP1")

  res_no_rt_match <- apply_rt_filter(
    f_ann_type,
    tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = "UNMATCHED_IK",
      rt_target = "4.5"
    )
  )
  expect_true(all(is.na(res_no_rt_match$candidate_structure_error_rt)))

  res_no_errmz_nolib <- enforce_ms1_adduct_semantics(
    tidytable::tidytable(
      feature_id = c("F1", "F1", "F1"),
      mz = c(101.0073, 101.0073, 101.0073),
      candidate_adduct = c("[M+H]+", "[M+Na]+", "[M+H]+"),
      candidate_annotation_level = c("primary", "primary", NA),
      candidate_evidence_tier = c(
        "supported_strong",
        "supported_strong",
        NA
      ),
      candidate_score_similarity = c(NA_real_, NA_real_, 0.9)
    )
  )
  expect_identical(nrow(res_no_errmz_nolib), 3L)

  # filter_annotations end-to-end with duplicate feature_id in features, 'rt' col in rts, and unannotated feature
  td <- withr::local_tempdir()
  f_path <- file.path(td, "feat.tsv")
  a_path <- file.path(td, "ann.tsv")
  r_path <- file.path(td, "rt.tsv")
  o_path <- file.path(td, "out.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = c("F1", "F1", "F2"),
      rt = c("5.0", "5.0", "6.0"),
      mz = c("101.0073", "101.0073", "200.0")
    ),
    f_path,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = c("F1", "F1"),
      candidate_structure_inchikey_connectivity_layer = c("IK1", "IK1"),
      candidate_adduct = c("[M+H]+", "[M+H]+"),
      candidate_library = c("ms1", "ms1")
    ),
    a_path,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = c("IK1", "IK1"),
      rt = c("5.0", "5.1")
    ),
    r_path,
    sep = "\t"
  )
  local_mocked_bindings(
    get_params = function(step) list(step = step),
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )
  out_f <- filter_annotations(
    annotations = a_path,
    features = f_path,
    rts = r_path,
    output = o_path,
    tolerance_rt = 0.5
  )
  expect_true(file.exists(out_f))
})

test_that(".is_superseded_by_spectral and .transfer_zero_sim_to_ms1 handle non-matching guards", {
  ms1 <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2"),
    candidate_score_similarity = c(NA_real_, NA_real_)
  )
  spec_no_fid <- tidytable::tidytable(
    feature_id = "F99",
    candidate_structure_inchikey_connectivity_layer = "IK1",
    candidate_score_similarity = c(0.9)
  )
  expect_identical(
    .is_superseded_by_spectral(
      ms1,
      spec_no_fid,
      qual_idx = 1L,
      join_cols = c(
        "feature_id",
        "candidate_structure_inchikey_connectivity_layer"
      )
    ),
    c(FALSE, FALSE)
  )
  expect_identical(
    .transfer_zero_sim_to_ms1(
      ms1,
      spec_no_fid,
      zero_idx = 1L,
      join_cols = c(
        "feature_id",
        "candidate_structure_inchikey_connectivity_layer"
      )
    ),
    ms1
  )

  spec_no_ik <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_inchikey_connectivity_layer = "IK99",
    candidate_score_similarity = c(0.9)
  )
  expect_identical(
    .is_superseded_by_spectral(
      ms1,
      spec_no_ik,
      qual_idx = 1L,
      join_cols = c(
        "feature_id",
        "candidate_structure_inchikey_connectivity_layer"
      )
    ),
    c(FALSE, FALSE)
  )
  expect_identical(
    .transfer_zero_sim_to_ms1(
      ms1,
      spec_no_ik,
      zero_idx = 1L,
      join_cols = c(
        "feature_id",
        "candidate_structure_inchikey_connectivity_layer"
      )
    ),
    ms1
  )

  spec_cross <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c("IK2", "IK1"),
    candidate_score_similarity = c(0.9, 0.0)
  )
  expect_identical(
    .is_superseded_by_spectral(
      ms1,
      spec_cross,
      qual_idx = c(1L, 2L),
      join_cols = c(
        "feature_id",
        "candidate_structure_inchikey_connectivity_layer"
      )
    ),
    c(FALSE, FALSE)
  )
  expect_identical(
    .transfer_zero_sim_to_ms1(
      ms1,
      spec_cross,
      zero_idx = c(1L, 2L),
      join_cols = c(
        "feature_id",
        "candidate_structure_inchikey_connectivity_layer"
      )
    ),
    ms1
  )

  expect_identical(
    .transfer_zero_sim_to_ms1(
      ms1[0L, ],
      spec_cross,
      zero_idx = 2L,
      join_cols = c(
        "feature_id",
        "candidate_structure_inchikey_connectivity_layer"
      )
    ),
    ms1[0L, ]
  )
  expect_identical(
    .transfer_zero_sim_to_ms1(
      ms1,
      spec_cross,
      zero_idx = 2L,
      join_cols = "feature_id"
    ),
    ms1
  )
})

test_that("filter_annotations drops NA and blank feature_id placeholder rows from omitted sources", {
  td <- withr::local_tempdir("filter_ann_stubs")
  feat <- file.path(td, "features.tsv")
  tidytable::fwrite(
    tidytable::tidytable(
      feature_id = c("7589", "7590"),
      rt = c(1.0, 2.0),
      mz = c(100.05, 150.08)
    ),
    feat,
    sep = "\t"
  )

  ann_ms1 <- file.path(td, "ms1.tsv")
  ms1_df <- tidytable::as_tidytable(fake_annotations_columns())
  ms1_df$feature_id <- "7589"
  ms1_df$candidate_library <- "MS1"
  ms1_df$candidate_structure_inchikey_connectivity_layer <- "AAAAAAAAAAAAAA"
  tidytable::fwrite(ms1_df, ann_ms1, sep = "\t", na = "")

  ann_gnps_stub <- file.path(td, "gnps_stub.tsv")
  ann_sirius_stub <- file.path(td, "sirius_stub.tsv")
  ann_mzmine_stub <- file.path(td, "mzmine_stub.tsv")
  tidytable::fwrite(
    fake_annotations_columns(),
    ann_gnps_stub,
    sep = "\t",
    na = ""
  )
  tidytable::fwrite(
    fake_annotations_columns(),
    ann_sirius_stub,
    sep = "\t",
    na = ""
  )
  tidytable::fwrite(
    fake_annotations_columns(),
    ann_mzmine_stub,
    sep = "\t",
    na = ""
  )

  local_mocked_bindings(
    get_params = function(step) list(step = step),
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )

  out_mixed <- file.path(td, "filtered_mixed.tsv")
  filter_annotations(
    annotations = c(ann_ms1, ann_gnps_stub, ann_sirius_stub, ann_mzmine_stub),
    features = feat,
    rts = character(0),
    output = out_mixed,
    tolerance_rt = 0.5
  )
  res_mixed <- data.table::fread(
    out_mixed,
    sep = "\t",
    na.strings = character(0),
    colClasses = "character"
  )
  expect_false(anyNA(res_mixed$feature_id))
  expect_true(all(nzchar(trimws(res_mixed$feature_id))))
  expect_setequal(res_mixed$feature_id, c("7589", "7590"))

  # Also when all annotation files are 1-row NA stubs
  out_all_stubs <- file.path(td, "filtered_all_stubs.tsv")
  filter_annotations(
    annotations = c(ann_gnps_stub, ann_sirius_stub),
    features = feat,
    rts = character(0),
    output = out_all_stubs,
    tolerance_rt = 0.5
  )
  res_stubs <- data.table::fread(
    out_all_stubs,
    sep = "\t",
    na.strings = character(0),
    colClasses = "character"
  )
  expect_false(anyNA(res_stubs$feature_id))
  expect_true(all(nzchar(trimws(res_stubs$feature_id))))
  expect_setequal(res_stubs$feature_id, c("7589", "7590"))
})

test_that("apply_rt_filter prefers measured over predicted retention times", {
  res <- apply_rt_filter(
    tidytable::tidytable(
      feature_id = c("F1", "F2"),
      candidate_structure_inchikey_connectivity_layer = c("A", "B"),
      candidate_library = "lib",
      rt = "5.0"
    ),
    tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = c("A", "A", "B"),
      rt_target = c("9.0", "5.1", "5.2"),
      type = c("experimental", "predicted", "predicted")
    )
  )
  expect_equal(res$candidate_structure_error_rt, c(-4, -0.2))
})

test_that("an adduct that cannot be read does not contradict the MS1 one", {
  annotations <- tidytable::tidytable(
    feature_id = "F1",
    mz = "181.0707",
    candidate_library = c("TIMA MS1", "GNPS", "GNPS"),
    candidate_adduct = c("[M+H]+", "unknown", "[M+Na]+"),
    candidate_annotation_level = c("primary", NA, NA),
    candidate_evidence_tier = c("supported_strong", NA, NA)
  )
  for (ms1_mode in c(NA, "ms1_reference")) {
    annotations$candidate_adduct_match_mode <- c(ms1_mode, NA, NA)
    kept <- enforce_ms1_adduct_semantics(annotations)
    expect_identical(kept$candidate_adduct, c("[M+H]+", "unknown"))
    expect_identical(kept$candidate_adduct_match_mode[[2L]], "unconstrained")
  }
})

test_that("apply_rt_filter keeps every annotation when a structure has several standards", {
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1", "F2", "F2"),
    candidate_structure_inchikey_connectivity_layer = c("A", "A", "B", NA, NA),
    candidate_library = "library",
    candidate_structure_molecular_formula = c("X", "X", "Y", "Z1", "Z2"),
    candidate_spectrum_id = c("S1", "S2", "S3", NA, NA),
    candidate_score_similarity = c("0.45", "0.97", "0.6", NA, NA),
    rt = c("5", "5", "5", "8", "8")
  )
  errors <- list(
    unrelated = rep(NA_real_, 5L),
    own = c(0.1, 0.1, NA, NA, NA)
  )
  for (structure in names(errors)) {
    standards <- tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = c(
        if (structure == "own") c("A", "A") else c("C", "C"),
        NA
      ),
      rt_target = c("3.0", "4.9", "8.0"),
      source = c("one", "two", "three")
    )
    res <- apply_rt_filter(annotations, standards)
    expect_identical(
      res$candidate_spectrum_id,
      annotations$candidate_spectrum_id
    )
    expect_identical(
      res$candidate_structure_molecular_formula,
      annotations$candidate_structure_molecular_formula
    )
    expect_equal(res$candidate_structure_error_rt, errors[[structure]])
  }
})

test_that("filter_annotations keeps superseded MS1 annotations apart", {
  td <- withr::local_tempdir()
  write_tsv <- function(x, name) {
    path <- file.path(td, name)
    tidytable::fwrite(x, path, sep = "\t")
    path
  }
  local_mocked_bindings(
    get_params = function(step) list(step = step),
    export_params = function(...) invisible(NULL),
    .package = "tima"
  )
  ms1 <- tidytable::tidytable(
    feature_id = "F1",
    candidate_adduct = "[M+H]+",
    candidate_library = "ms1",
    candidate_structure_inchikey_connectivity_layer = c("A", "B")
  )
  spectral <- ms1[1L, ]
  spectral$candidate_library <- "spectral"
  spectral$candidate_score_similarity <- 0.9
  run <- function(ms1, spectral) {
    filter_annotations(
      annotations = list(
        ms1 = write_tsv(ms1, "ms1.tsv"),
        spectral = write_tsv(spectral, "spectral.tsv")
      ),
      features = write_tsv(
        tidytable::tidytable(feature_id = "F1", rt = 5, mz = 101.0073),
        "features.tsv"
      ),
      rts = write_tsv(
        tidytable::tidytable(
          candidate_structure_inchikey_connectivity_layer = "A",
          rt = 4.9
        ),
        "rt.tsv"
      ),
      output = file.path(td, "out.tsv"),
      tolerance_rt = Inf
    ) |>
      tidytable::fread()
  }
  out <- run(ms1, spectral)
  expect_identical(out$candidate_library, c("ms1", "spectral", "ms1"))
  expect_identical(
    out$candidate_structure_inchikey_connectivity_layer,
    c("B", "A", "A")
  )
  expect_identical(out$candidate_superseded, c(NA, NA, TRUE))

  # A spectral match of the structure with the strong adduct confirms it
  strong <- ms1[1L, ]
  strong$candidate_annotation_level <- "primary"
  strong$candidate_evidence_tier <- "supported_strong"
  other <- spectral
  other$candidate_structure_inchikey_connectivity_layer <- "C"
  other$candidate_adduct <- "[M+Na]+"
  confirmed <- run(strong, tidytable::bind_rows(spectral, other))
  expect_identical(
    confirmed$candidate_structure_inchikey_connectivity_layer,
    c("A", "A")
  )
  expect_identical(
    unique(confirmed$candidate_adduct_match_mode),
    "exact_adduct"
  )
  expect_equal(out$candidate_structure_error_rt, c(NA, 0.1, 0.1))
})

test_that("adduct-only input survives filtering before library metadata is joined", {
  ions <- data.frame(feature_id = "1", candidate_adduct = "[M+H]+")
  expect_identical(.drop_annotations_without_structure(ions), ions)
})
