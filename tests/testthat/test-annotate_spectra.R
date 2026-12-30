# Test Suite: annotate_spectra ----

library(testthat)

# Validation tests ----

test_that("annotate_spectra validates parameters", {
  withr::local_dir(new = temp_test_dir("ann_spe_validate"))
  paths <- get_default_paths()
  write_minimal_mgf(paths$data$source$spectra, precursors = c(150))
  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_minimal_mgf(lib_path, precursors = c(150))
  expect_error(
    annotate_spectra(libraries = list(pos = lib_path), polarity = "invalid"),
    "pos.*neg"
  )
  expect_error(
    annotate_spectra(libraries = list(pos = lib_path), threshold = 1.2),
    "between 0 and 1"
  )
  expect_error(
    annotate_spectra(libraries = list(pos = lib_path), ppm = -2),
    "must be between"
  )
  expect_error(
    annotate_spectra(libraries = list(pos = lib_path), dalton = -0.01),
    "must be between"
  )
  expect_error(
    annotate_spectra(libraries = list(pos = lib_path), cutoff = -10),
    "cutoff"
  )
  expect_error(
    annotate_spectra(
      input = "nope.mgf",
      libraries = list(pos = lib_path),
      polarity = "pos"
    ),
    "Input data validation failed"
  )
  expect_error(
    annotate_spectra(libraries = list(pos = "nope.mgf"), polarity = "pos"),
    "library file"
  )
})

# Basic run & output ----

test_that("annotate_spectra produces output file and columns", {
  withr::local_dir(new = temp_test_dir("ann_spe_basic"))
  paths <- get_default_paths()
  stage_spectra_mini_fixture(paths$data$source$spectra)
  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_minimal_mgf(lib_path, precursors = c(200, 250))
  expect_warning(
    out <- annotate_spectra(
      libraries = list(pos = lib_path),
      polarity = "pos",
      ppm = 20,
      dalton = 0.05
    ),
    "Skipped.*MS1.*spectrum|cannot be annotated by spectral matching"
  )
  expect_true(file.exists(out))
  df <- safe_fread(out)
  expect_true(all(
    c(
      "feature_id",
      "candidate_structure_name",
      "candidate_score_similarity"
    ) %in%
      names(df)
  ))
})

test_that("library spectra keep their own adduct whatever the order of the matches", {
  withr::local_dir(new = temp_test_dir("ann_spe_adducts"))
  paths <- get_default_paths()
  precursors <- c(195.0877, 203.0526, 219.0265)
  adducts <- c("[M+H]+", "[M+Na]+", "[M+K]+")
  spectrum <- function(i, headers) {
    format_mgf_block(
      pepmass = precursors[[i]],
      peaks = paste(precursors[[i]] - c(80, 50, 0), "100"),
      charge = "1+",
      mslevel = "2",
      extra_headers = headers,
      trailing_blank = TRUE
    )
  }
  lib_path <- file.path("data", "interim", "libraries", "lib_pos.mgf")
  write_test_mgf(
    lapply(1:3, function(i) {
      spectrum(
        i,
        c(
          paste0("ADDUCT=", adducts[[i]]),
          paste0("SPECTRUM_ID=S", i),
          "SMILES=CCC"
        )
      )
    }),
    lib_path
  )
  write_test_mgf(
    lapply(3:1, function(i) spectrum(i, paste0("FEATURE_ID=", i))),
    paths$data$source$spectra
  )
  out <- safe_fread(annotate_spectra(
    libraries = list(pos = lib_path),
    polarity = "pos"
  ))
  expect_identical(nrow(out), 3L)
  expect_identical(out$candidate_adduct, adducts[as.integer(out$feature_id)])
})

# Threshold filtering ----

test_that("threshold filtering removes low similarity candidates", {
  withr::local_dir(new = temp_test_dir("ann_spe_threshold"))
  query <- get_default_paths()$data$source$spectra
  write_minimal_mgf(query, precursors = 300)
  lib <- file.path("data", "interim", "libraries", "lib_pos.mgf")
  write_test_mgf(
    list(format_mgf_block(
      pepmass = 300,
      peaks = c("100 100", "150 100", "200 100"),
      charge = "1+",
      mslevel = "2",
      extra_headers = c("SPECTRUM_ID=S1", "SMILES=CCC")
    )),
    lib
  )
  hits <- function(threshold) {
    safe_fread(annotate_spectra(
      input = query,
      libraries = list(pos = lib),
      polarity = "pos",
      threshold = threshold
    ))
  }
  low <- hits(0)
  expect_true(any(low$candidate_score_similarity > 0))
  high <- hits(0.99)
  expect_identical(nrow(high), 1L)
  expect_true(all(is.na(high$feature_id)))
  expect_true(all(is.na(high$candidate_score_similarity)))
})

# Approx vs strict precursor reduction ----

test_that("approx mode keeps more library spectra than strict mode", {
  withr::local_dir(new = temp_test_dir("ann_spe_approx"))
  # Build query with specific precursor values
  query_path <- get_params(step = "annotate_spectra")$files$spectral$raw[1]
  dir.create(dirname(query_path), recursive = TRUE, showWarnings = FALSE)
  write_minimal_mgf(query_path, precursors = c(150, 500))
  # Library with broad precursor range; only some overlap
  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_minimal_mgf(lib_path, precursors = c(100, 150, 200, 450, 500, 700))
  out_strict <- annotate_spectra(
    input = query_path,
    libraries = list(pos = lib_path),
    polarity = "pos",
    approx = FALSE,
    ppm = 5,
    dalton = 0.01,
    threshold = 0
  )
  df_strict <- safe_fread(out_strict)
  out_approx <- annotate_spectra(
    input = query_path,
    libraries = list(pos = lib_path),
    polarity = "pos",
    approx = TRUE,
    ppm = 5,
    dalton = 0.01,
    threshold = 0
  )
  df_approx <- safe_fread(out_approx)
  expect_true(nrow(df_strict) > 0L)
  expect_true(nrow(df_approx) >= nrow(df_strict))
})

test_that("query spectra without a feature identifier are an error, not an absence of match", {
  query <- withr::local_tempfile(fileext = ".mgf")
  library <- withr::local_tempfile(fileext = ".mgf")
  write_minimal_mgf(query, precursors = 150, ids = FALSE)
  write_minimal_mgf(library, precursors = 150)
  expect_error(
    annotate_spectra(
      input = query,
      libraries = library,
      polarity = "pos",
      output = withr::local_tempfile(fileext = ".tsv")
    ),
    "no feature identifier",
    class = "tima_validation_error"
  )
})

# Empty template behavior ----

test_that("empty result exports template", {
  withr::local_dir(new = temp_test_dir("ann_spe_empty"))
  # Query precursors far from library (strict reduction eliminates all)
  query_path <- get_params(step = "annotate_spectra")$files$spectral$raw[1]
  dir.create(dirname(query_path), recursive = TRUE, showWarnings = FALSE)
  write_minimal_mgf(query_path, precursors = c(50))
  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_minimal_mgf(lib_path, precursors = c(5000))
  out <- annotate_spectra(
    input = query_path,
    libraries = list(pos = lib_path),
    polarity = "pos",
    approx = FALSE,
    dalton = 0.01,
    ppm = 5,
    threshold = 0.5
  )
  df <- safe_fread(out)
  expect_true(all(fake_annotations_columns() |> names() %in% names(df)))
  expect_equal(nrow(df), 1) # template has single row
})

# Polarity-based library filtering ----

test_that("polarity filtering drops non-matching libraries and handles none left", {
  withr::local_dir(new = temp_test_dir("ann_spe_polarity_filter"))
  paths <- get_default_paths()
  stage_spectra_mini_fixture(paths$data$source$spectra)
  # Create two libs: one pos, one neg
  lib_pos <- file.path("data", "interim", "libraries", "spectra", "lib_pos.mgf")
  lib_neg <- file.path("data", "interim", "libraries", "spectra", "lib_neg.mgf")
  write_minimal_mgf(lib_pos, precursors = c(150))
  write_minimal_mgf(lib_neg, precursors = c(150), charge = "1-")
  # When polarity is pos, neg library path should be filtered out
  expect_warning(
    out <- annotate_spectra(
      libraries = c(lib_pos, lib_neg),
      polarity = "pos",
      threshold = 0
    ),
    "Skipped.*MS1.*spectrum|cannot be annotated by spectral matching"
  )
  expect_true(file.exists(out))
  # When only neg libraries provided for pos polarity, expect empty template
  expect_warning(
    out2 <- annotate_spectra(
      libraries = c(lib_neg),
      polarity = "pos",
      threshold = 0
    ),
    "Skipped.*MS1.*spectrum|cannot be annotated by spectral matching"
  )
  df2 <- safe_fread(out2)
  expect_equal(nrow(df2), 1)
})

# Empty peaks in library cleaning ----

test_that("library spectra with empty peaks are removed before concatenation", {
  withr::local_dir(new = temp_test_dir("ann_spe_empty_peaks"))
  paths <- get_default_paths()
  stage_spectra_mini_fixture(paths$data$source$spectra)
  # Create a normal library and an 'empty' one with MSLEVEL but no peaks
  lib_ok <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_ok_pos.mgf"
  )
  lib_empty <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_empty_pos.mgf"
  )
  write_minimal_mgf(lib_ok, precursors = c(200))
  write_test_mgf(
    format_mgf_block(
      pepmass = 300,
      peaks = character(0),
      title = "EmptySpectrum",
      mslevel = "2",
      trailing_blank = TRUE
    ),
    lib_empty
  )
  expect_warning(
    out <- annotate_spectra(
      libraries = c(lib_ok, lib_empty),
      polarity = "pos",
      threshold = 0
    ),
    "Skipped.*MS1.*spectrum|cannot be annotated by spectral matching"
  )
  expect_true(file.exists(out))
  df <- safe_fread(out)
  expect_true(nrow(df) >= 1)
})

# High intensity cutoff yields no query spectra ----

test_that("high cutoff removes all query peaks leading to empty template", {
  withr::local_dir(new = temp_test_dir("ann_spe_high_cutoff"))
  paths <- get_default_paths()
  # Place query in expected path
  query_path <- get_params(step = "annotate_spectra")$files$spectral$raw[1]
  dir.create(dirname(query_path), recursive = TRUE, showWarnings = FALSE)
  write_minimal_mgf(query_path, precursors = c(250))
  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_minimal_mgf(lib_path, precursors = c(250))
  # Use an extremely high cutoff to drop all peaks
  out <- annotate_spectra(
    input = query_path,
    libraries = list(pos = lib_path),
    polarity = "pos",
    cutoff = 1e9,
    threshold = 0
  )
  df <- safe_fread(out)
  expect_equal(nrow(df), 1)
})

# Duplicate candidate collapse by connectivity layer ----

test_that("duplicate candidates collapsed by SMILES are unique", {
  withr::local_dir(new = temp_test_dir("ann_spe_dedupe"))
  paths <- get_default_paths()
  stage_spectra_mini_fixture(paths$data$source$spectra)
  # Build two libraries with same SMILES but different spectrum IDs
  lib1 <- file.path("data", "interim", "libraries", "spectra", "lib1_pos.mgf")
  lib2 <- file.path("data", "interim", "libraries", "spectra", "lib2_pos.mgf")
  write_minimal_mgf(lib1, precursors = c(300))
  # For lib2, reuse same precursor; SMILES is fixed by write_minimal_mgf
  write_minimal_mgf(lib2, precursors = c(300))
  expect_warning(
    out <- annotate_spectra(
      libraries = c(lib1, lib2),
      polarity = "pos",
      threshold = 0
    ),
    "Skipped.*MS1.*spectrum|cannot be annotated by spectral matching"
  )
  df <- safe_fread(out)
  uniq <- tidytable::distinct(
    df,
    feature_id,
    candidate_structure_smiles_no_stereo
  )
  expect_equal(nrow(uniq), nrow(df))
})

# NA metadata fallback handling ----

test_that("NA fallback for smiles is applied", {
  withr::local_dir(new = temp_test_dir("ann_spe_na_fallback"))
  paths <- get_default_paths()
  stage_spectra_mini_fixture(paths$data$source$spectra)
  # Create a library entry missing SMILES_2D to trigger fallback to SMILES
  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos_missing_meta.mgf"
  )
  write_test_mgf(
    format_mgf_block(
      pepmass = 200,
      peaks = c("100 100", "150 200", "200 300"),
      title = "MetaMissing",
      mslevel = "2",
      extra_headers = c("NAME=Example", "SMILES=CCO"),
      trailing_blank = TRUE
    ),
    lib_path
  )
  expect_warning(
    out <- annotate_spectra(
      libraries = list(pos = lib_path),
      polarity = "pos",
      threshold = 0
    ),
    "Skipped.*MS1.*spectrum|cannot be annotated by spectral matching"
  )
  df <- safe_fread(out)
  expect_true("candidate_structure_smiles_no_stereo" %in% names(df))
  # Filter out placeholder/template rows (no similarity score)
  actual <- df[!is.na(df$candidate_score_similarity), ]
  # SMILES fallback should use target_smiles when target_smiles_no_stereo is NA
  if (nrow(actual) > 0L) {
    expect_true(!anyNA(actual$candidate_structure_smiles_no_stereo))
  }
})

test_that("annotate_spectra handles empty library error", {
  withr::local_dir(new = temp_test_dir("ann_spe_empty_lib"))
  paths <- get_default_paths()
  stage_spectra_mini_fixture(paths$data$source$spectra)

  expect_error(
    annotate_spectra(libraries = character(0), polarity = "pos"),
    "at least one library must be provided",
    class = "tima_validation_error"
  )

  expect_error(
    annotate_spectra(libraries = list(), polarity = "pos"),
    "Library elements must be character strings"
  )
})

test_that("annotate_spectra applies intensity cutoff", {
  withr::local_dir(new = temp_test_dir("ann_spe_cutoff"))
  paths <- get_default_paths()
  stage_spectra_mini_fixture(paths$data$source$spectra)

  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_minimal_mgf(lib_path, precursors = c(200))

  # High cutoff
  expect_warning(
    out <- annotate_spectra(
      libraries = list(pos = lib_path),
      polarity = "pos",
      cutoff = 50,
      threshold = 0
    ),
    "Skipped.*MS1.*spectrum|cannot be annotated by spectral matching"
  )

  expect_true(file.exists(out))
})

test_that("annotate_spectra handles different similarity methods", {
  withr::local_dir(new = temp_test_dir("ann_spe_methods"))
  paths <- get_default_paths()
  stage_spectra_mini_fixture(paths$data$source$spectra)

  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_minimal_mgf(lib_path, precursors = c(200))

  # Test entropy method
  expect_warning(
    out <- annotate_spectra(
      libraries = list(pos = lib_path),
      polarity = "pos",
      method = "entropy",
      threshold = 0
    ),
    "Skipped.*MS1.*spectrum|cannot be annotated by spectral matching"
  )

  expect_true(file.exists(out))
})

test_that("annotate_spectra validates method parameter", {
  skip_on_cran()
  withr::local_dir(new = temp_test_dir("ann_spe_method_invalid"))
  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_minimal_mgf(lib_path, precursors = c(150))

  expect_error(
    annotate_spectra(
      libraries = list(pos = lib_path),
      polarity = "pos",
      method = "invalid_method"
    ),
    "method"
  )
})

test_that("annotate_spectra validates approx parameter", {
  skip_on_cran()
  withr::local_dir(new = temp_test_dir("ann_spe_approx_invalid"))
  lib_path <- file.path(
    "data",
    "interim",
    "libraries",
    "spectra",
    "lib_pos.mgf"
  )
  write_minimal_mgf(lib_path, precursors = c(150))

  expect_error(
    annotate_spectra(
      libraries = list(pos = lib_path),
      polarity = "pos",
      approx = "yes"
    ),
    "approx"
  )
})

test_that("annotate_spectra maps deprecated qutoff to cutoff", {
  withr::local_options(lifecycle_verbosity = "warning")
  withr::local_dir(new = temp_test_dir("ann_spe_mock_qutoff"))
  query_file <- tempfile(fileext = ".mgf")
  lib_file <- tempfile(fileext = ".mgf")
  write_minimal_mgf(query_file, precursors = c(100))
  write_minimal_mgf(lib_file, precursors = c(101))
  output_file <- temp_test_path("out.tsv")

  expect_warning(
    out <- annotate_spectra(
      input = query_file,
      libraries = lib_file,
      polarity = "pos",
      output = output_file,
      qutoff = 42,
      approx = TRUE
    ),
    "deprecated"
  )

  expect_identical(out, output_file)
  expect_true(file.exists(out))

  # Also works when evaluated in a non-namespace package environment (e.g. covr)
  fn_pkg_env <- annotate_spectra
  ns_list <- as.list(asNamespace("tima"), all.names = TRUE)
  ns_list[[".__NAMESPACE__."]] <- NULL
  environment(fn_pkg_env) <- list2env(ns_list, parent = globalenv())
  caller <- new.env(parent = globalenv())
  caller$fn_pkg_env <- fn_pkg_env
  caller$query_file <- query_file
  caller$lib_file <- lib_file
  caller$output_file <- output_file
  expect_warning(
    evalq(
      fn_pkg_env(
        input = query_file,
        libraries = lib_file,
        polarity = "pos",
        output = output_file,
        qutoff = 42,
        approx = TRUE
      ),
      caller
    ),
    "deprecated"
  )
})

test_that("annotate_spectra reports missing input files after pre-flight checks", {
  withr::local_dir(new = temp_test_dir("ann_spe_mock_missing_input"))

  expect_error(
    annotate_spectra(
      input = "missing_query.mgf",
      libraries = "lib_pos.mgf",
      polarity = "pos",
      output = temp_test_path("out.tsv"),
      approx = TRUE
    ),
    "Input data validation failed",
    class = "tima_validation_error"
  )
})

test_that("annotate_spectra reports missing library files after pre-flight checks", {
  withr::local_dir(new = temp_test_dir("ann_spe_mock_missing_library"))
  query_file <- local_test_mgf(format_mgf_block(pepmass = 100))

  expect_error(
    annotate_spectra(
      input = query_file,
      libraries = "missing_library.mgf",
      polarity = "pos",
      output = temp_test_path("out.tsv"),
      approx = TRUE
    ),
    "library file\\(s\\) not found",
    class = "tima_validation_error"
  )
})

test_that("annotate_spectra returns empty template when polarity filtering removes all libraries", {
  withr::local_dir(new = temp_test_dir("ann_spe_mock_empty_libs"))
  query_file <- tempfile(fileext = ".mgf")
  lib_a <- tempfile(fileext = ".mgf")
  lib_b <- tempfile(fileext = ".mgf")
  write_minimal_mgf(query_file, precursors = c(200))
  write_minimal_mgf(lib_a, precursors = c(210))
  write_minimal_mgf(lib_b, precursors = c(220))
  output_file <- temp_test_path("out.tsv")

  local_mocked_bindings(
    get_params = function(step) list(),
    export_params = function(...) invisible(NULL),
    resolve_annotation_output = function(output) output,
    assert_choice = function(...) invisible(NULL),
    assert_flag = function(...) invisible(NULL),
    assert_scalar_numeric = function(...) invisible(NULL),
    normalize_input_files = function(x, label) x,
    sanitize_all_inputs = function(mgf_file) invisible(NULL),
    import_spectra = function(
      input,
      cutoff,
      dalton,
      min_fragments,
      polarity,
      ppm
    ) {
      list("query")
    },
    filter_library_paths_by_polarity = function(paths, polarity) character(0),
    annotate_spectra_handle_empty_result = function(
      path,
      params,
      message = NULL
    ) {
      expect_identical(message, "No libraries remain after polarity filtering")
      path
    }
  )

  out <- annotate_spectra(
    input = query_file,
    libraries = c(lib_a, lib_b),
    polarity = "pos",
    output = output_file,
    approx = TRUE
  )

  expect_identical(out, output_file)
})

test_that("annotate_spectra returns empty template when cleaned library is empty", {
  withr::local_dir(new = temp_test_dir("ann_spe_mock_clean_empty"))
  query_file <- tempfile(fileext = ".mgf")
  lib_file <- tempfile(fileext = ".mgf")
  write_minimal_mgf(query_file, precursors = c(300))
  write_minimal_mgf(lib_file, precursors = c(301))
  output_file <- temp_test_path("out.tsv")

  local_mocked_bindings(
    get_params = function(step) list(),
    export_params = function(...) invisible(NULL),
    resolve_annotation_output = function(output) output,
    assert_choice = function(...) invisible(NULL),
    assert_flag = function(...) invisible(NULL),
    assert_scalar_numeric = function(...) invisible(NULL),
    normalize_input_files = function(x, label) x,
    sanitize_all_inputs = function(mgf_file) invisible(NULL),
    import_spectra = function(
      input,
      cutoff,
      dalton,
      min_fragments,
      polarity,
      ppm
    ) {
      list("query")
    },
    filter_library_paths_by_polarity = function(paths, polarity) paths,
    import_and_clean_library_collection = function(
      libs_vec,
      dalton,
      polarity,
      ppm,
      approx = TRUE,
      query_precursors = NULL,
      query_adducts = NULL
    ) {
      invisible(approx)
      invisible(query_precursors)
      invisible(query_adducts)
      list()
    },
    annotate_spectra_handle_empty_result = function(
      path,
      params,
      message = NULL
    ) {
      expect_identical(message, "No spectra left in library after cleaning")
      path
    }
  )

  out <- annotate_spectra(
    input = query_file,
    libraries = lib_file,
    polarity = "pos",
    output = output_file,
    approx = TRUE
  )

  expect_identical(out, output_file)
})

test_that("annotate_spectra returns empty template when precursor reduction removes all library spectra", {
  withr::local_dir(new = temp_test_dir("ann_spe_mock_precursor_empty"))
  query_file <- tempfile(fileext = ".mgf")
  lib_file <- tempfile(fileext = ".mgf")
  write_minimal_mgf(query_file, precursors = c(400))
  write_minimal_mgf(lib_file, precursors = c(401))
  output_file <- temp_test_path("out.tsv")

  local_mocked_bindings(
    get_params = function(step) list(),
    export_params = function(...) invisible(NULL),
    resolve_annotation_output = function(output) output,
    assert_choice = function(...) invisible(NULL),
    assert_flag = function(...) invisible(NULL),
    assert_scalar_numeric = function(...) invisible(NULL),
    normalize_input_files = function(x, label) x,
    sanitize_all_inputs = function(mgf_file) invisible(NULL),
    import_spectra = function(
      input,
      cutoff,
      dalton,
      min_fragments,
      polarity,
      ppm
    ) {
      list("query")
    },
    filter_library_paths_by_polarity = function(paths, polarity) paths,
    import_and_clean_library_collection = function(
      libs_vec,
      dalton,
      polarity,
      ppm,
      approx = TRUE,
      query_precursors = NULL,
      query_adducts = NULL
    ) {
      invisible(libs_vec)
      invisible(dalton)
      invisible(polarity)
      invisible(ppm)
      invisible(query_precursors)
      invisible(query_adducts)
      if (isTRUE(approx)) {
        list("lib")
      } else {
        list()
      }
    },
    log_library_stats = function(spectral_library) invisible(NULL),
    get_precursors = function(x) 100,
    annotate_spectra_handle_empty_result = function(
      path,
      params,
      message = NULL
    ) {
      expect_identical(
        message,
        "No spectra remain after precursor-based reduction"
      )
      path
    }
  )

  out <- annotate_spectra(
    input = query_file,
    libraries = lib_file,
    polarity = "pos",
    output = output_file,
    approx = FALSE
  )

  expect_identical(out, output_file)
})

test_that("annotate_spectra and helpers cover validation, preflight, RDS libraries, and edge cases", {
  td <- withr::local_tempdir()
  q_mgf <- file.path(td, "query.mgf")
  lib_mgf <- file.path(td, "lib_pos.mgf")
  out_tsv <- file.path(td, "out.tsv")

  q1_block <- format_mgf_block(
    pepmass = "101.0073",
    peaks = c("40.0 100", "50.0 200", "60.0 300", "101.0073 1000"),
    mslevel = "2",
    extra_headers = c("FEATURE_ID=Q1", "ADDUCT=[M+H]+"),
    trailing_blank = TRUE
  )
  q2_block <- format_mgf_block(
    pepmass = "101.0073",
    peaks = c("70.0 100", "75.0 200", "80.0 300"),
    mslevel = "2",
    extra_headers = c("FEATURE_ID=Q2", "ADDUCT=[M+H]+"),
    trailing_blank = TRUE
  )
  q_ms1_block <- format_mgf_block(
    pepmass = "101.0073",
    peaks = "101.0073 1000",
    charge = NULL,
    mslevel = "1",
    extra_headers = "FEATURE_ID=Q_MS1",
    trailing_blank = TRUE
  )

  write_test_mgf(q1_block, q_mgf)
  write_test_mgf(
    format_mgf_block(
      pepmass = "101.0073",
      peaks = c("40.0 100", "50.0 200", "60.0 300", "101.0073 1000"),
      mslevel = "2",
      extra_headers = c(
        "SPECTRUM_ID=LIB1",
        "ADDUCT=[M+H]+",
        "SMILES=CCO",
        "NAME=Ethanol",
        "LIBRARY=GNPS"
      ),
      trailing_blank = TRUE
    ),
    lib_mgf
  )

  # 1. Invalid cutoff (< 0) and empty libraries error
  expect_error(
    annotate_spectra(
      input = q_mgf,
      libraries = lib_mgf,
      polarity = "pos",
      output = out_tsv,
      cutoff = -1
    ),
    "must be non-negative or NULL"
  )
  expect_error(
    annotate_spectra(
      input = q_mgf,
      libraries = character(0),
      polarity = "pos",
      output = out_tsv
    ),
    "at least one library must be provided"
  )

  # 2. Missing input file errors via .preflight_mgf_fatal_issues
  expect_error(
    annotate_spectra(
      input = file.path(td, "missing.mgf"),
      libraries = lib_mgf,
      polarity = "pos",
      output = out_tsv
    ),
    "Input data validation failed"
  )

  # 3. Recoverable empty MGF & MS1-only MGF return template output
  empty_mgf <- file.path(td, "empty.mgf")
  writeLines(character(0), empty_mgf)
  expect_warning(
    res_empty <- annotate_spectra(
      input = empty_mgf,
      libraries = lib_mgf,
      polarity = "pos",
      output = out_tsv
    ),
    "No MS2 spectra"
  )
  expect_true(file.exists(res_empty))

  ms1_only_mgf <- file.path(td, "ms1_only.mgf")
  write_test_mgf(q_ms1_block, ms1_only_mgf)
  expect_warning(
    res_ms1 <- annotate_spectra(
      input = ms1_only_mgf,
      libraries = lib_mgf,
      polarity = "pos",
      output = out_tsv
    ),
    "MS1"
  )
  expect_true(file.exists(res_ms1))

  # 4. Mixed MS1+MS2 query MGF + real match + ms1_annotations file (producing both positive match and 0.00 row)
  mixed_mgf <- file.path(td, "mixed.mgf")
  write_test_mgf(c(q_ms1_block, q1_block, q2_block), mixed_mgf)
  ms1_file <- file.path(td, "ms1_ann.tsv")
  write_test_tsv(
    tidytable::tidytable(
      feature_id = c("Q1", "Q2"),
      candidate_structure_smiles_no_stereo = c("CCO", "CCO"),
      candidate_adduct = c("[M+H]+", "[M+H]+"),
      candidate_structure_error_mz = c("0.0001", "0.0001"),
      candidate_structure_name = c("Ethanol", "Ethanol")
    ),
    ms1_file
  )
  expect_warning(
    res_mixed <- annotate_spectra(
      input = mixed_mgf,
      libraries = lib_mgf,
      polarity = "pos",
      output = out_tsv,
      threshold = 0,
      ms1_annotations = ms1_file
    ),
    "MS1"
  )
  df_mixed <- tidytable::fread(res_mixed)
  expect_true(all(c("Q1", "Q2") %in% df_mixed$feature_id))
  expect_true(any(df_mixed$candidate_score_similarity == 0))

  # 5. Also cover annotate_spectra when ONLY ms1_zero_rows are produced (no positive hits above threshold)
  zero_only_mgf <- file.path(td, "zero_only.mgf")
  write_test_mgf(c(q_ms1_block, q2_block), zero_only_mgf)
  expect_warning(
    res_zero_only <- annotate_spectra(
      input = zero_only_mgf,
      libraries = lib_mgf,
      polarity = "pos",
      output = out_tsv,
      threshold = 0,
      ms1_annotations = ms1_file
    ),
    "MS1"
  )
  expect_true(file.exists(res_zero_only))

  # 6. .preflight_mgf_fatal_issues with non-character issues and .annotate_spectra_warn_no_ms2 mixed
  expect_identical(
    .preflight_mgf_fatal_issues(list(valid = FALSE, issues = 123L)),
    character(0L)
  )
  expect_warning(
    .annotate_spectra_warn_no_ms2(
      c("No spectra found", "No MS2 spectra found"),
      c("a.mgf", "b.mgf")
    ),
    "One or more input files are empty"
  )

  # 7. import_and_clean_library_collection with .rds (valid Spectra, non-Spectra RDS, and multiple libraries)
  sp_lib_obj <- import_spectra(lib_mgf)
  rds_valid <- file.path(td, "lib_valid.rds")
  rds_invalid <- file.path(td, "lib_invalid.rds")
  saveRDS(sp_lib_obj, rds_valid)
  saveRDS(list(not_spectra = 1), rds_invalid)

  expect_identical(
    import_and_clean_library_collection(
      character(0),
      dalton = 0.01,
      polarity = "pos",
      ppm = 10
    ),
    list()
  )
  expect_error(
    import_and_clean_library_collection(
      rds_invalid,
      dalton = 0.01,
      polarity = "pos",
      ppm = 10
    ),
    "library source did not produce a Spectra object",
    class = "tima_validation_error"
  )
  sp_multi <- suppressWarnings(import_and_clean_library_collection(
    c(rds_valid, lib_mgf),
    dalton = 0.01,
    polarity = "pos",
    ppm = 10
  ))
  expect_s4_class(sp_multi, "Spectra")
  expect_identical(length(sp_multi), 2L)

  testthat::with_mocked_bindings(
    reduce_library_by_precursor = function(...) stop("mock_reduce_err"),
    {
      sp_err_red <- suppressWarnings(import_and_clean_library_collection(
        rds_valid,
        dalton = 0.01,
        polarity = "pos",
        ppm = 10,
        approx = FALSE,
        query_precursors = 101.0073
      ))
      expect_s4_class(sp_err_red, "Spectra")
    }
  )
  sp_query_obj <- sp_lib_obj
  sp_query_obj$FEATURE_ID <- "Q1"
  expect_identical(
    nrow(compute_similarity_safe(
      lib_sp = sp_lib_obj,
      query_sp = sp_query_obj,
      method = "gnps",
      dalton = 0.01,
      ppm = 10,
      threshold = 0.99,
      approx = FALSE,
      query_precursors = 999.0
    )),
    0L
  )

  # 8. extract_vector edge cases: case-insensitive match, length == 1, length < len, length > len
  sp_ev <- sp_lib_obj
  sp_ev@backend@spectraData$CUSTOM_CI <- "val_ci"
  expect_identical(
    extract_vector(sp_ev, "custom_ci", length(sp_ev), NA_character_),
    "val_ci"
  )
  # Multiple spectra to test length == 1, length < len, length > len
  sp_ev2 <- suppressWarnings(Spectra::concatenateSpectra(
    sp_lib_obj,
    sp_lib_obj
  ))
  expect_identical(
    extract_vector(sp_ev, "CUSTOM_CI", 2L, NA_character_),
    c("val_ci", "val_ci")
  )
  expect_identical(
    extract_vector(sp_ev2, "SPECTRUM_ID", 3L, "FILL"),
    c("LIB1", "LIB1", "FILL")
  )
  expect_identical(
    extract_vector(sp_ev2, "SPECTRUM_ID", 1L, "FILL", subset_idx = 1L),
    "LIB1"
  )

  # 9. build_library_metadata with target_adduct_raw (subset and full length)
  meta_sub <- build_library_metadata(
    sp_ev2,
    c(101.0073, 101.0073),
    target_ids = 1L,
    target_adduct_raw = "[M+H]+"
  )
  expect_identical(nrow(meta_sub), 1L)
  meta_full <- build_library_metadata(
    sp_ev2,
    c(101.0073, 101.0073),
    target_ids = 1:2,
    target_adduct_raw = c("[M+H]+", "[M+Na]+")
  )
  expect_identical(nrow(meta_full), 2L)

  # 10. init_ms1_zero_tracker / update_ms1_zero_tracker / finalize_ms1_zero_tracker edge cases
  qmeta_1 <- tidytable::tidytable(
    feature_id = "Q1",
    query_precursorMz = 101.0073
  )
  expect_null(init_ms1_zero_tracker(NULL, qmeta_1, 0.01, 10))
  expect_null(init_ms1_zero_tracker(123L, qmeta_1, 0.01, 10))
  bad_ms1_file <- file.path(td, "bad_ms1.tsv")
  tidytable::fwrite(tidytable::tidytable(other_col = "x"), bad_ms1_file)
  expect_null(init_ms1_zero_tracker(bad_ms1_file, qmeta_1, 0.01, 10))
  expect_null(init_ms1_zero_tracker(
    tidytable::tidytable(other_col = "x"),
    qmeta_1,
    0.01,
    10
  ))
  expect_null(init_ms1_zero_tracker(
    tidytable::tidytable(
      feature_id = "NO_MATCH",
      candidate_structure_smiles_no_stereo = "CCO"
    ),
    qmeta_1,
    0.01,
    10
  ))

  # Duplicate (feature_id, smiles) and filtered rows, plus missing error_mz / structure_name / query_adduct
  trk_dup <- init_ms1_zero_tracker(
    tidytable::tidytable(
      feature_id = c("Q1", "Q1", "OTHER"),
      candidate_structure_smiles_no_stereo = c("CCO", "CCO", "CCC")
    ),
    qmeta_1,
    0.01,
    10
  )
  expect_identical(length(trk_dup$feature_id), 1L)
  expect_true(is.na(trk_dup$query_adduct))
  expect_true(is.na(trk_dup$error_mz))
  expect_true(is.na(trk_dup$structure_name))

  trk_cadd <- init_ms1_zero_tracker(
    tidytable::tidytable(
      feature_id = "Q1",
      candidate_structure_smiles_no_stereo = "CCO",
      candidate_adduct = "[M+H]+"
    ),
    qmeta_1,
    0.01,
    10
  )
  expect_identical(trk_cadd$query_adduct, "[M+H]+")

  # update_ms1_zero_tracker with empty spectra, non-matching smiles, non-finite precursors, partial valid precursors, and duplicate library smiles
  expect_null(update_ms1_zero_tracker(NULL, sp_ev2))
  expect_null(update_ms1_zero_tracker(trk_dup, sp_ev2[integer(0)]))
  sp_nomatch <- sp_ev2
  sp_nomatch@backend@spectraData$SMILES <- c("C1CCCCC1", "C1CCCCC1")
  expect_null(update_ms1_zero_tracker(trk_dup, sp_nomatch))

  sp_naprec <- sp_ev2
  sp_naprec@backend@spectraData$precursorMz <- c(NA_real_, -1)
  expect_null(update_ms1_zero_tracker(trk_dup, sp_naprec))

  # Partial valid precursors (1 NA, 1 out-of-window) -> hits !all(valid_lp) and length(matched_unm) == 0L
  sp_partial <- sp_ev2
  sp_partial@backend@spectraData$precursorMz <- c(NA_real_, 500.0)
  sp_partial@backend@spectraData$SMILES <- c("CCO", "CCO")
  expect_null(update_ms1_zero_tracker(trk_dup, sp_partial))
  expect_false(trk_dup$measured[[1L]])

  # Duplicate SMILES in library where first spectrum precursor is far (200.0) and second matches (101.0073)
  sp_dup_sm <- sp_ev2
  sp_dup_sm@backend@spectraData$precursorMz <- c(200.0, 101.0073)
  sp_dup_sm@backend@spectraData$SMILES <- c("CCO", "CCO")
  update_ms1_zero_tracker(trk_dup, sp_dup_sm)
  expect_true(trk_dup$measured[[1L]])
  # Calling update again when all measured returns NULL early
  expect_null(update_ms1_zero_tracker(trk_dup, sp_dup_sm))
  expect_identical(
    nrow(finalize_ms1_zero_tracker(NULL, tidytable::tidytable())),
    0L
  )

  # 11. convert_precursor_to_neutral_if_possible empty
  expect_identical(
    convert_precursor_to_neutral_if_possible(numeric(0), NULL),
    numeric(0)
  )

  # 12. finalize_results missing query_adduct / query_neutral_mass in both query_meta and df_sim
  fin_min <- finalize_results(
    df_sim = tidytable::tidytable(
      feature_id = "Q1",
      target_id = 1L,
      candidate_score_similarity = 0.9,
      candidate_spectrum_entropy = 1.0,
      candidate_count_similarity_peaks_matched = 2L
    ),
    meta = meta_sub,
    query_meta = tidytable::tidytable(feature_id = "Q1")
  )
  expect_identical(nrow(fin_min), 1L)
  fin_min2 <- finalize_results(
    df_sim = tidytable::tidytable(
      feature_id = "Q1",
      target_id = 1L,
      candidate_score_similarity = 0.9,
      candidate_spectrum_entropy = 1.0,
      candidate_count_similarity_peaks_matched = 2L
    ),
    meta = meta_sub,
    query_meta = NULL
  )
  expect_identical(nrow(fin_min2), 1L)

  # 13. log_library_stats with multiple ID columns where first has NAs and second fills them
  sp_stats <- sp_ev2
  sp_stats@backend@spectraData$library <- c("GNPS", "ISDB")
  sp_stats@backend@spectraData$smiles_no_stereo <- c(NA_character_, "CCO")
  sp_stats@backend@spectraData$smiles <- c("CCC", "CCO")
  sp_stats@backend@spectraData$inchikey <- c("IK1", "IK2")
  expect_null(log_library_stats(sp_stats))
})

test_that("update_ms1_zero_tracker handles duplicated library SMILES outside tolerance", {
  ms1_tbl <- tidytable::tidytable(
    feature_id = "F1",
    candidate_structure_smiles_no_stereo = "CCO"
  )
  q_meta <- tidytable::tidytable(
    feature_id = "F1",
    query_precursorMz = 200.0
  )
  tracker <- init_ms1_zero_tracker(
    ms1_annotations = ms1_tbl,
    query_meta = q_meta,
    dalton = 0.01,
    ppm = 10
  )

  df_lib <- data.frame(
    msLevel = c(2L, 2L),
    precursorMz = c(300.0, 400.0),
    smiles_no_stereo = c("CCO", "CCO")
  )
  df_lib$mz <- list(c(100, 200), c(100, 200))
  df_lib$intensity <- list(c(10, 20), c(10, 20))
  lib_sp <- Spectra::Spectra(df_lib)

  update_ms1_zero_tracker(tracker, lib_sp)
  expect_false(tracker$measured[[1L]])
})

test_that("convert_precursor_to_neutral_if_possible returns NA_real_ on unconvertible inputs", {
  res <- convert_precursor_to_neutral_if_possible(
    precursors = c(101.0073, 100.0, 0.5, NA_real_, Inf),
    adducts = c("[M+H]+", "NOT_AN_ADDUCT", "[M+H]+", "[M+H]+", "[M+H]+")
  )
  expect_true(is.finite(res[[1L]]) && res[[1L]] > 99 && res[[1L]] < 101)
  expect_identical(res[2:5], rep(NA_real_, 4L))
  expect_identical(
    convert_precursor_to_neutral_if_possible(c(101.0073, 201.0073), NULL),
    c(NA_real_, NA_real_)
  )
  expect_identical(
    convert_precursor_to_neutral_if_possible(c(101.0073, 201.0073), "[M+H]+"),
    c(NA_real_, NA_real_)
  )
})

test_that(".adduct_simplicity_rank handles empty input and orders adduct tiers", {
  expect_identical(.adduct_simplicity_rank(character(0)), integer(0L))
  expect_identical(
    .adduct_simplicity_rank(c(
      " [M+H]+ ",
      "[M-H]-",
      "[M+Na]+",
      "[M+H-H2O]+",
      "[2M+Na]+"
    )),
    c(1L, 1L, 2L, 3L, 4L)
  )
})

test_that("annotate_spectra() searches the prepared library of the user by default", {
  withr::local_dir(new = temp_test_dir("ann_spe_own"))
  expect_identical(
    .add_own_spectral_library(list(pos = "a_pos.rds", neg = "a_neg.rds")),
    c("a_pos.rds", "a_neg.rds")
  )
  own <- file.path(
    get_default_paths()$data$interim$libraries$spectra$exp$path,
    paste0(
      get_params("prepare_libraries_spectra")$names$libraries,
      "_pos.rds"
    )
  )
  dir.create(dirname(own), recursive = TRUE)
  file.create(own)
  local_mocked_bindings(
    .validate_annotate_spectra_inputs = function(libraries, ...) {
      stop(paste(basename(libraries), collapse = " "))
    }
  )
  expect_error(annotate_spectra(), basename(own), fixed = TRUE)
  expect_error(annotate_spectra(libraries = "b.rds"), "^b.rds$")
})
