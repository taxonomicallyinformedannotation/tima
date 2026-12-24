# Test Suite: weight_annotations_params ----

library(testthat)

test_that("weight_annotations_params() reads defaults once and builds a 7-section S3 object", {
  real_yaml <- get_params(step = "weight_annotations")
  state <- new.env(parent = emptyenv())
  state$n_calls <- 0L

  local_mocked_bindings(
    get_params = function(step) {
      expect_identical(step, "weight_annotations")
      state$n_calls <- state$n_calls + 1L
      real_yaml
    },
    .package = "tima"
  )

  params <- weight_annotations_params()

  expect_identical(state$n_calls, 1L)
  expect_true(is_weight_annotations_params(params))
  expect_s3_class(params, "tima_weight_params")
  expect_identical(
    names(params),
    c(
      "files",
      "weights",
      "bio_scores",
      "chemo_scores",
      "candidates",
      "thresholds",
      "options"
    )
  )
  expect_null(params$files$xrefs_file)
  expect_identical(params$options$spectral_fusion, "mean")
  expect_identical(params$options$use_zodiac, FALSE)
  expect_identical(
    params$bio_scores$biota,
    real_yaml$weights$biological$biota
  )
})

test_that("weight_annotations_params() performs zero get_params reads with defaults object or YAML list", {
  base_params <- weight_annotations_params()
  raw_yaml <- get_params(step = "weight_annotations")
  raw_yaml$options$spectral_fusion <- NULL
  raw_yaml$options$use_zodiac <- NULL

  state <- new.env(parent = emptyenv())
  state$n_calls <- 0L

  local_mocked_bindings(
    get_params = function(step) {
      state$n_calls <- state$n_calls + 1L
      cli::cli_abort("should not call get_params")
    },
    .package = "tima"
  )

  derived <- weight_annotations_params(
    candidates = list(final = 5L),
    options = list(high_evidence = TRUE),
    defaults = base_params
  )
  expect_identical(state$n_calls, 0L)
  expect_identical(derived$candidates$final, 5L)
  expect_identical(
    derived$candidates$neighbors,
    base_params$candidates$neighbors
  )
  expect_true(derived$options$high_evidence)
  expect_identical(derived$weights, base_params$weights)

  from_yaml <- weight_annotations_params(
    files = list(pattern = "yaml_derived"),
    defaults = raw_yaml
  )
  expect_identical(state$n_calls, 0L)
  expect_identical(from_yaml$files$pattern, "yaml_derived")
  expect_identical(from_yaml$options$spectral_fusion, "mean")
  expect_identical(from_yaml$options$use_zodiac, FALSE)
  expect_null(from_yaml$files$xrefs_file)
})

test_that("weight_annotations_params() supports partial overrides, explicit NULL, and atomic vectors", {
  base_params <- weight_annotations_params()

  p <- weight_annotations_params(
    files = list(
      library = "does_not_exist_yet_lib.tsv",
      str_stereo = NULL,
      org_tax_ott = NULL,
      canopus = NULL,
      formula = NULL,
      xrefs_file = "does_not_exist_yet_xrefs.tsv"
    ),
    weights = c(spectral = 0.5, chemical = 0.2, biological = 0.3),
    bio_scores = c(domain = 0.05, species = 0.95),
    chemo_scores = c(cla_kingdom = 0.1, npc_class = 0.9),
    candidates = list(neighbors = 10L, final = 2L, best_percentile = 0.8),
    thresholds = list(
      minimal_consistency = 0.4,
      minimal_ms1_bio = 0.2,
      minimal_ms1_chemo = 0.3,
      minimal_ms1_condition = "AND"
    ),
    options = list(
      ms1_only = TRUE,
      spectral_fusion = "noisy_or",
      use_zodiac = TRUE
    ),
    defaults = base_params
  )

  # Does not require files to exist on disk at construction time
  expect_identical(p$files$library, "does_not_exist_yet_lib.tsv")
  expect_identical(p$files$xrefs_file, "does_not_exist_yet_xrefs.tsv")
  expect_null(p$files$str_stereo)
  expect_null(p$files$org_tax_ott)
  expect_null(p$files$canopus)
  expect_null(p$files$formula)

  # Partial overrides preserve untouched keys
  expect_identical(p$files$pattern, base_params$files$pattern)
  expect_identical(p$weights$spectral, 0.5)
  expect_identical(p$bio_scores$domain, 0.05)
  expect_identical(p$bio_scores$genus, base_params$bio_scores$genus)
  expect_identical(p$chemo_scores$cla_kingdom, 0.1)
  expect_identical(
    p$chemo_scores$cla_parent,
    base_params$chemo_scores$cla_parent
  )
  expect_identical(p$options$spectral_fusion, "noisy_or")
  expect_true(p$options$use_zodiac)

  # Explicit NULL preserved on optional biological subranks
  p_sub <- weight_annotations_params(
    bio_scores = list(
      infraorder = NULL,
      subfamily = NULL,
      subtribe = NULL,
      subgenus = NULL,
      subspecies = NULL
    ),
    defaults = base_params
  )
  expect_null(p_sub$bio_scores$infraorder)
  expect_null(p_sub$bio_scores$subfamily)
  expect_null(p_sub$bio_scores$subtribe)
  expect_null(p_sub$bio_scores$subgenus)
  expect_null(p_sub$bio_scores$subspecies)

  # Empty list override is a no-op
  p_empty <- weight_annotations_params(
    files = list(),
    weights = list(),
    defaults = base_params
  )
  expect_identical(p_empty, base_params)
})

test_that("weight_annotations_params() rejects invalid sections, keys, and values", {
  base_params <- weight_annotations_params()

  # Invalid defaults
  expect_error(
    weight_annotations_params(defaults = "invalid"),
    "defaults",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(defaults = data.frame(a = 1)),
    "defaults",
    class = "tima_validation_error"
  )

  # Invalid section types, unnamed, duplicate, unknown keys
  expect_error(
    weight_annotations_params(files = c(pattern = "x"), defaults = base_params),
    "named list",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      files = data.frame(pattern = "x"),
      defaults = base_params
    ),
    "named list",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(files = list("x"), defaults = base_params),
    "must be named",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      files = stats::setNames(list("a", "b"), c("pattern", "pattern")),
      defaults = base_params
    ),
    "Duplicate field",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      options = list(typo_option = TRUE),
      defaults = base_params
    ),
    "Unknown field",
    class = "tima_validation_error"
  )

  # Invalid file field types
  expect_error(
    weight_annotations_params(
      files = list(library = 123),
      defaults = base_params
    ),
    "files\\$library",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      files = list(annotations = character(0)),
      defaults = base_params
    ),
    "files\\$annotations",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      files = list(str_stereo = c("a", "b")),
      defaults = base_params
    ),
    "files\\$str_stereo",
    class = "tima_validation_error"
  )

  # Invalid weights
  expect_error(
    weight_annotations_params(
      weights = c(spectral = 0.5, chemical = 0.5, biological = 0.5),
      defaults = base_params
    ),
    "Weights must sum to 1",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      weights = c(spectral = -0.1, chemical = 0.6, biological = 0.5),
      defaults = base_params
    ),
    "non-negative",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      weights = list(spectral = NA_real_, chemical = 0.5, biological = 0.5),
      defaults = base_params
    ),
    "numeric and non-NA",
    class = "tima_validation_error"
  )

  # Invalid candidates, thresholds, options, scores
  expect_error(
    weight_annotations_params(
      candidates = list(best_percentile = 1.5),
      defaults = base_params
    ),
    "best_percentile",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      thresholds = list(minimal_ms1_condition = "XOR"),
      defaults = base_params
    ),
    "minimal_ms1_condition",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      options = list(spectral_fusion = "bogus"),
      defaults = base_params
    ),
    "spectral_fusion",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      options = list(use_zodiac = "yes"),
      defaults = base_params
    ),
    "use_zodiac",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      bio_scores = list(species = NULL),
      defaults = base_params
    ),
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      bio_scores = list(species = 1.5),
      defaults = base_params
    ),
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      chemo_scores = list(npc_class = -0.1),
      defaults = base_params
    ),
    class = "tima_validation_error"
  )

  # Malformed raw structure passed to validator
  expect_error(
    .validate_weight_params_values(list(files = list())),
    "all 7 sections",
    class = "tima_validation_error"
  )
  bad_sec <- unclass(base_params)
  bad_sec$files <- "not_a_list"
  expect_error(
    .validate_weight_params_values(bad_sec),
    "must be a list",
    class = "tima_validation_error"
  )
})

test_that("as_weight_annotations_params(), is_weight_annotations_params(), and print() behave properly", {
  expect_false(is_weight_annotations_params(NULL))
  expect_false(is_weight_annotations_params(list()))

  p_null <- as_weight_annotations_params(NULL)
  expect_true(is_weight_annotations_params(p_null))
  expect_identical(as_weight_annotations_params(p_null), p_null)

  raw_yaml <- get_params(step = "weight_annotations")
  p_yaml <- as_weight_annotations_params(raw_yaml)
  expect_true(is_weight_annotations_params(p_yaml))
  expect_identical(p_yaml$weights, p_null$weights)

  expect_error(
    as_weight_annotations_params("bad"),
    "weight_annotations_params",
    class = "tima_validation_error"
  )
  expect_error(
    as_weight_annotations_params(data.frame(a = 1)),
    "weight_annotations_params",
    class = "tima_validation_error"
  )

  out <- utils::capture.output({
    ret <- print(p_null)
  })
  expect_identical(ret, p_null)
  expect_true(any(grepl("<tima_weight_params>", out, fixed = TRUE)))
  expect_true(any(grepl("Weights:", out, fixed = TRUE)))
  expect_true(any(grepl("Candidates:", out, fixed = TRUE)))
  expect_true(any(grepl("Thresholds:", out, fixed = TRUE)))
  expect_true(any(grepl("Options:", out, fixed = TRUE)))
  expect_true(any(grepl("Files:", out, fixed = TRUE)))
})

test_that("legacy weight_annotations() reads get_params at most once (0 times when all 52 YAML args supplied)", {
  withr::local_options(lifecycle_verbosity = "warning")
  real_yaml <- get_params(step = "weight_annotations")
  base_p <- as_weight_annotations_params(real_yaml)
  state <- new.env(parent = emptyenv())
  state$n_calls <- 0L

  local_mocked_bindings(
    get_params = function(step) {
      state$n_calls <- state$n_calls + 1L
      real_yaml
    },
    .package = "tima"
  )

  # Partial legacy args -> 1 get_params() call
  expect_warning(
    resolved_partial <- .resolve_weight_annotations_call_params(
      params = NULL,
      dots = list(pattern = "partial_legacy")
    ),
    "deprecated"
  )
  expect_identical(state$n_calls, 1L)
  expect_identical(resolved_partial$files$pattern, "partial_legacy")

  # All 52 YAML-backed legacy args -> 0 get_params() calls
  state$n_calls <- 0L
  all_dots <- list()
  for (nm in .WEIGHT_LEGACY_YAML_ARGS) {
    loc <- .WEIGHT_LEGACY_ARG_MAP[[nm]]
    all_dots[nm] <- list(base_p[[loc[[1L]]]][[loc[[2L]]]])
  }
  expect_warning(
    resolved_all <- .resolve_weight_annotations_call_params(
      params = NULL,
      dots = all_dots
    ),
    "deprecated"
  )
  expect_identical(state$n_calls, 0L)
  expect_true(is_weight_annotations_params(resolved_all))

  # Explicit NULL for spectral_fusion / use_zodiac / sop_coverage_* falls back cleanly
  all_dots["spectral_fusion"] <- list(NULL)
  all_dots["use_zodiac"] <- list(NULL)
  all_dots["sop_coverage_pseudocount"] <- list(NULL)
  all_dots["sop_coverage_min_rank"] <- list(NULL)
  all_dots["sop_coverage_residual"] <- list(NULL)
  expect_warning(
    resolved_fb <- .resolve_weight_annotations_call_params(
      params = NULL,
      dots = all_dots
    ),
    "deprecated"
  )
  expect_identical(resolved_fb$options$spectral_fusion, "mean")
  expect_identical(resolved_fb$options$use_zodiac, FALSE)
  expect_identical(resolved_fb$options$sop_coverage_pseudocount, 0)
  expect_identical(
    resolved_fb$options$sop_coverage_min_rank,
    DEFAULT_SOP_COVERAGE_MIN_RANK
  )
  expect_identical(
    resolved_fb$options$sop_coverage_residual,
    DEFAULT_SOP_COVERAGE_RESIDUAL
  )
})

test_that("weight_annotations_params handles high_evidence_thresholds YAML extraction, override, and validation", {
  raw_yaml <- get_params(step = "weight_annotations")
  raw_yaml$annotations$thresholds$high_evidence <- list(
    score_initial_min = 0.72,
    spectral_entropy = NULL
  )
  parsed <- as_weight_annotations_params(raw_yaml)
  expect_identical(
    parsed$thresholds$high_evidence_thresholds,
    list(score_initial_min = 0.72, spectral_entropy = NULL)
  )

  overridden <- weight_annotations_params(
    thresholds = list(
      high_evidence_thresholds = list(allow_ms1_only = TRUE)
    ),
    defaults = parsed
  )
  expect_identical(
    overridden$thresholds$high_evidence_thresholds,
    list(allow_ms1_only = TRUE)
  )

  expect_error(
    weight_annotations_params(
      thresholds = list(high_evidence_thresholds = 0.5),
      defaults = parsed
    ),
    "high_evidence_thresholds",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      thresholds = list(high_evidence_thresholds = data.frame(a = 1)),
      defaults = parsed
    ),
    "high_evidence_thresholds",
    class = "tima_validation_error"
  )
})

test_that("weight_annotations_params parses and validates sop_coverage_* backoff options", {
  raw_yaml <- get_params(step = "weight_annotations")
  p_default <- as_weight_annotations_params(raw_yaml)
  expect_equal(p_default$options$sop_coverage_pseudocount, 1000)
  expect_identical(p_default$options$sop_coverage_min_rank, "class")
  expect_equal(p_default$options$sop_coverage_residual, 0.10)

  p_legacy <- as_weight_annotations_params(within(raw_yaml, {
    weights$biological$sop_coverage_pseudocount <- NULL
    weights$biological$sop_coverage_min_rank <- NULL
    weights$biological$sop_coverage_residual <- NULL
  }))
  expect_equal(p_legacy$options$sop_coverage_pseudocount, 0)
  expect_identical(p_legacy$options$sop_coverage_min_rank, "class")
  expect_equal(p_legacy$options$sop_coverage_residual, 0.10)

  expect_error(
    weight_annotations_params(
      options = list(sop_coverage_pseudocount = -5),
      defaults = p_default
    ),
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      options = list(sop_coverage_min_rank = "kingdom"),
      defaults = p_default
    ),
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      options = list(sop_coverage_residual = 0),
      defaults = p_default
    ),
    class = "tima_validation_error"
  )
})

test_that("weight_annotations_params exposes tie retention and cluster consensus", {
  defaults <- weight_annotations_params()
  expect_identical(defaults$candidates$per_score, 7L)
  expect_true(defaults$options$cluster_consensus)
  expect_error(
    weight_annotations_params(
      candidates = list(per_score = 0L),
      defaults = defaults
    ),
    "per_score",
    class = "tima_validation_error"
  )
  expect_error(
    weight_annotations_params(
      options = list(cluster_consensus = NA),
      defaults = defaults
    ),
    "cluster_consensus",
    class = "tima_validation_error"
  )
})
