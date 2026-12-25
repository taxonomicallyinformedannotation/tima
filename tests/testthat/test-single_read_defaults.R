# Test Suite: Single-Read Default Argument Resolution (P2.2) ----

library(testthat)

test_that(".pluck_path() traverses nested lists and returns NULL on missing or non-list nodes", {
  nested <- list(a = list(b = list(c = 42L, empty = NULL)), leaf = "x")
  expect_identical(.pluck_path(nested, c("a", "b", "c")), 42L)
  expect_null(.pluck_path(nested, c("a", "b", "empty")))
  expect_null(.pluck_path(nested, c("a", "missing", "c")))
  expect_null(.pluck_path(nested, c("leaf", "deeper")))
  expect_null(.pluck_path(NULL, c("a", "b")))
})

test_that(".resolve_step_defaults() handles 0-read, 1-read, explicit NULL, and do.call()", {
  state <- new.env(parent = emptyenv())
  state$n_calls <- 0L
  fake_params <- list(
    files = list(input = "yaml_in.tsv", output = "yaml_out.tsv"),
    ms = list(ppm = 10)
  )

  local_mocked_bindings(
    get_params = function(step) {
      expect_identical(step, "mock_step")
      state$n_calls <- state$n_calls + 1L
      fake_params
    },
    .package = "tima"
  )

  demo_fn <- function(input = NULL, output = NULL, ppm = NULL) {
    step_params <- .resolve_step_defaults(
      step = "mock_step",
      paths = list(
        input = c("files", "input"),
        output = c("files", "output"),
        ppm = c("ms", "ppm")
      )
    )
    list(input = input, output = output, ppm = ppm, step_params = step_params)
  }

  # 1. All arguments provided -> 0 reads, step_params holds them
  res_all <- demo_fn(input = "a", output = "b", ppm = 5)
  expect_identical(state$n_calls, 0L)
  expect_identical(res_all$input, "a")
  expect_identical(res_all$output, "b")
  expect_identical(res_all$ppm, 5)
  expect_identical(
    res_all$step_params,
    list(files = list(input = "a", output = "b"), ms = list(ppm = 5))
  )

  # 2. Explicit NULL is preserved and does NOT trigger YAML fallback
  res_null <- demo_fn(input = NULL, output = "b", ppm = 5)
  expect_identical(state$n_calls, 0L)
  expect_null(res_null$input)

  # 3. Multiple omitted arguments -> exactly 1 get_params() read
  res_missing <- demo_fn()
  expect_identical(state$n_calls, 1L)
  expect_identical(res_missing$input, "yaml_in.tsv")
  expect_identical(res_missing$output, "yaml_out.tsv")
  expect_identical(res_missing$ppm, 10)
  expect_identical(res_missing$step_params, fake_params)

  # 4. Partial omission + explicit NULL -> 1 read, explicit NULL preserved
  state$n_calls <- 0L
  res_mix <- demo_fn(input = NULL)
  expect_identical(state$n_calls, 1L)
  expect_null(res_mix$input)
  expect_identical(res_mix$output, "yaml_out.tsv")
  expect_identical(res_mix$ppm, 10)
  expect_identical(
    demo_fn(input = NULL, ppm = 3)$step_params,
    list(
      files = list(input = NULL, output = "yaml_out.tsv"),
      ms = list(ppm = 3)
    )
  )

  # 5. do.call() semantics: omitted args read once; explicit args (incl. NULL) read 0 times
  state$n_calls <- 0L
  res_dc_all <- do.call(demo_fn, list(input = NULL, output = "x", ppm = 2))
  expect_identical(state$n_calls, 0L)
  expect_null(res_dc_all$input)
  expect_identical(res_dc_all$output, "x")

  state$n_calls <- 0L
  res_dc_partial <- do.call(demo_fn, list(output = "custom.tsv"))
  expect_identical(state$n_calls, 1L)
  expect_identical(res_dc_partial$input, "yaml_in.tsv")
  expect_identical(res_dc_partial$output, "custom.tsv")
  expect_identical(res_dc_partial$ppm, 10)
})

test_that("representative step functions read get_params() at most once when defaults are omitted", {
  fa_params <- get_params(step = "filter_annotations")
  as_params <- get_params(step = "annotate_spectra")
  ces_params <- get_params(step = "create_edges_spectra")
  pt_params <- get_params(step = "prepare_taxa")
  sop_params <- get_params(step = "prepare_libraries_sop_merged")

  # 1. filter_annotations
  state <- new.env(parent = emptyenv())
  state$n_calls <- 0L
  with_mocked_bindings(
    get_params = function(step) {
      state$n_calls <- state$n_calls + 1L
      fa_params
    },
    validate_filter_annotations_inputs = function(...) {
      cli::cli_abort("stop_check", class = "capture_stop")
    },
    .package = "tima",
    {
      expect_error(filter_annotations(), class = "capture_stop")
      expect_identical(state$n_calls, 1L)

      state$n_calls <- 0L
      expect_error(
        filter_annotations(
          annotations = "a",
          features = "f",
          rts = NULL,
          output = "o",
          tolerance_rt = 0.1
        ),
        class = "capture_stop"
      )
      expect_identical(state$n_calls, 0L)
    }
  )

  # 2. annotate_spectra (and qutoff precedence)
  state$n_calls <- 0L
  seen_cutoff <- new.env(parent = emptyenv())
  with_mocked_bindings(
    get_params = function(step) {
      state$n_calls <- state$n_calls + 1L
      as_params
    },
    .validate_annotate_spectra_inputs = function(..., cutoff) {
      seen_cutoff$val <- cutoff
      cli::cli_abort("stop_check", class = "capture_stop")
    },
    .package = "tima",
    {
      withr::with_options(list(lifecycle_verbosity = "warning"), {
        expect_warning(
          expect_error(annotate_spectra(qutoff = 99), class = "capture_stop"),
          "deprecated"
        )
      })
      expect_identical(state$n_calls, 1L)
      expect_identical(seen_cutoff$val, 99)
    }
  )

  # 3. create_edges_spectra
  state$n_calls <- 0L
  with_mocked_bindings(
    get_params = function(step) {
      state$n_calls <- state$n_calls + 1L
      ces_params
    },
    .validate_create_edges_spectra_inputs = function(...) {
      cli::cli_abort("stop_check", class = "capture_stop")
    },
    .package = "tima",
    {
      expect_error(create_edges_spectra(), class = "capture_stop")
      expect_identical(state$n_calls, 1L)

      state$n_calls <- 0L
      expect_error(
        create_edges_spectra(
          input = "i",
          output = "o",
          name_source = "s",
          name_target = "t",
          method = "gnps",
          threshold = 0.7,
          matched_peaks = 6,
          ppm = 10,
          dalton = 0.01,
          cutoff = 0,
          min_fragments = 2,
          relative_intensity = 0.0001,
          adaptive_noise = TRUE,
          artifact_min_prevalence = 0.25,
          mask_recurring_artifacts = FALSE
        ),
        class = "capture_stop"
      )
      expect_identical(state$n_calls, 0L)
    }
  )

  # 4. prepare_taxa
  state$n_calls <- 0L
  with_mocked_bindings(
    get_params = function(step) {
      state$n_calls <- state$n_calls + 1L
      pt_params
    },
    .prepare_taxa_validate_inputs = function(...) {
      cli::cli_abort("stop_check", class = "capture_stop")
    },
    .package = "tima",
    {
      expect_error(prepare_taxa(), class = "capture_stop")
      expect_identical(state$n_calls, 1L)
    }
  )

  # 5. prepare_libraries_sop_merged (verifying "n" and "c" cache keys)
  state$n_calls <- 0L
  with_mocked_bindings(
    get_params = function(step) {
      state$n_calls <- state$n_calls + 1L
      sop_params
    },
    validate_sop_merged_inputs = function(files, ...) {
      expect_type(files, "character")
      cli::cli_abort("stop_check", class = "capture_stop")
    },
    .package = "tima",
    {
      expect_error(prepare_libraries_sop_merged(), class = "capture_stop")
      expect_identical(state$n_calls, 1L)
    }
  )
  expect_false(is.null(.pluck_path(
    sop_params,
    c("files", "libraries", "sop", "merged", "structures", "taxonomies", "n")
  )))
  expect_false(is.null(.pluck_path(
    sop_params,
    c("files", "libraries", "sop", "merged", "structures", "taxonomies", "c")
  )))
})

test_that("replace_id(), prepare_params(), and write_mztab() avoid redundant get_params() calls", {
  # replace_id: 0 reads when both supplied; 1 read of prepare_params when both omitted and gnps id present
  state <- new.env(parent = emptyenv())
  state$steps <- character(0)
  local_mocked_bindings(
    get_params = function(step) {
      state$steps <- c(state$steps, step)
      if (identical(step, "prepare_params")) {
        list(files = list(pattern = "pat1"), gnps = list(id = "gnps42"))
      } else {
        list(gnps = list(id = "adv99"))
      }
    },
    .package = "tima"
  )

  expect_identical(
    replace_id("old_file.tsv", user_filename = "my", user_gnps = NULL),
    "my_file.tsv"
  )
  expect_length(state$steps, 0L)

  expect_identical(replace_id("old_file.tsv"), "gnps42_file.tsv")
  expect_identical(state$steps, "prepare_params")

  # prepare_params: 0 reads when both supplied, 1 per omitted arg
  state$steps <- character(0)
  local_mocked_bindings(
    get_params = function(step) {
      state$steps <- c(state$steps, step)
      list(dummy = TRUE)
    },
    load_yaml_files = function(...) {
      cli::cli_abort("stop_check", class = "capture_stop")
    },
    .package = "tima"
  )
  expect_error(
    prepare_params(params_small = list(a = 1), params_advanced = list(b = 2)),
    class = "capture_stop"
  )
  expect_length(state$steps, 0L)

  expect_error(prepare_params(), class = "capture_stop")
  expect_identical(state$steps, c("prepare_params", "prepare_params_advanced"))

  # write_mztab: single read reused for base_mztab when input/output omitted
  td <- withr::local_tempdir()
  in_tsv <- file.path(td, "ann.tsv")
  out_mztab <- file.path(td, "out.mztab")
  tidytable::fwrite(
    tidytable::tidytable(feature_id = "F1", feature_mz = 100.1, feature_rt = 1),
    in_tsv,
    sep = "\t"
  )
  state$steps <- character(0)
  local_mocked_bindings(
    get_params = function(step) {
      state$steps <- c(state$steps, step)
      list(
        files = list(
          annotations = list(processed = in_tsv),
          output = list(mztab = out_mztab),
          mztab = list(raw = NULL)
        )
      )
    },
    .package = "tima"
  )
  res_mz <- write_mztab()
  expect_true(file.exists(res_mz))
  expect_identical(state$steps, "write_mztab")
})

test_that(".prepare_taxa_read_inputs() logs requested colname without calling get_params()", {
  td <- withr::local_tempdir()
  feat_file <- file.path(td, "feat.tsv")
  meta_file <- file.path(td, "meta.tsv")
  tidytable::fwrite(
    tidytable::tidytable(feature_id = "1", s1 = "10"),
    feat_file,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(filename = "s1", organism = "Homo sapiens"),
    meta_file,
    sep = "\t"
  )

  state <- new.env(parent = emptyenv())
  state$n_calls <- 0L
  local_mocked_bindings(
    get_params = function(step) {
      state$n_calls <- state$n_calls + 1L
      cli::cli_abort("should not call get_params")
    },
    .package = "tima"
  )

  local_restore_lgr()
  log_file <- withr::local_tempfile(fileext = ".log")
  setup_logger(filename = log_file, threshold = 300)

  res <- .prepare_taxa_read_inputs(
    input = feat_file,
    metadata = meta_file,
    colname = "custom_missing_col",
    taxon = NULL
  )
  expect_identical(state$n_calls, 0L)
  expect_identical(res$colname, "organism")
  logged <- paste(readLines(log_file, warn = FALSE), collapse = "\n")
  expect_true(grepl("custom_missing_col", logged, fixed = TRUE))
})

test_that("no function in R/ calls get_params() in its formal argument defaults", {
  r_dir <- NULL
  for (cand in c("R", file.path("..", "..", "R"))) {
    if (dir.exists(cand) && file.exists(file.path(cand, "get_params.R"))) {
      r_dir <- cand
      break
    }
  }
  skip_if(is.null(r_dir), "Package source R/ directory not available")

  has_get_params <- function(expr) {
    if (missing(expr) || is.null(expr)) {
      return(FALSE)
    }
    if (is.call(expr)) {
      if (identical(expr[[1L]], as.symbol("get_params"))) {
        return(TRUE)
      }
      for (i in seq_along(expr)) {
        if (has_get_params(expr[[i]])) {
          return(TRUE)
        }
      }
      return(FALSE)
    }
    if (is.pairlist(expr)) {
      for (i in seq_along(expr)) {
        if (has_get_params(expr[[i]])) {
          return(TRUE)
        }
      }
      return(FALSE)
    }
    FALSE
  }

  offenders <- new.env(parent = emptyenv())
  offenders$hits <- character(0)

  walk_expr <- function(expr, file) {
    if (missing(expr) || is.null(expr)) {
      return(invisible(NULL))
    }
    if (is.call(expr)) {
      if (identical(expr[[1L]], as.symbol("function"))) {
        formals_pl <- expr[[2L]]
        if (is.pairlist(formals_pl)) {
          for (i in seq_along(formals_pl)) {
            if (has_get_params(formals_pl[[i]])) {
              offenders$hits <- c(
                offenders$hits,
                paste0(basename(file), "::", names(formals_pl)[[i]])
              )
            }
          }
        }
      }
      for (i in seq_along(expr)) {
        walk_expr(expr[[i]], file)
      }
    }
  }

  r_files <- sort(list.files(r_dir, pattern = "[.]R$", full.names = TRUE))
  expect_gt(length(r_files), 100L)
  for (f in r_files) {
    exprs <- parse(file = f, keep.source = FALSE)
    for (i in seq_along(exprs)) {
      walk_expr(exprs[[i]], f)
    }
  }

  expect_identical(offenders$hits, character(0))
})
