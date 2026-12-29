# Test Suite: run_app ----

library(testthat)

test_that("run_app validates parameters", {
  expect_error(run_app(host = ""), "host")
  expect_error(run_app(port = 0), "port")
  expect_error(
    run_app(port = 3838.5, reinstall = FALSE),
    "port",
    class = "tima_validation_error"
  )
  expect_error(run_app(port = 70000), "port")
  expect_error(run_app(browser = "yes"), "browser")
})

test_that("app_path_exists reports file existence", {
  tmp <- tempfile(fileext = ".R")
  writeLines("# app stub", tmp)

  expect_true(app_path_exists(tmp))
  expect_false(app_path_exists(paste0(tmp, ".missing")))
})

test_that("is_docker_env returns a scalar logical", {
  out <- is_docker_env()
  expect_type(out, "logical")
  expect_length(out, 1)
})

test_that("get_app_path returns a character scalar", {
  out <- get_app_path()
  expect_type(out, "character")
  expect_length(out, 1)
})

test_that("run_app launches shiny app in standard mode", {
  calls <- new.env(parent = emptyenv())
  calls$run <- NULL
  calls$installed <- 0L

  with_mocked_bindings(
    is_docker_env = function() FALSE,
    log_info = function(...) invisible(NULL),
    install_tima = function() {
      calls$installed <- calls$installed + 1L
      invisible(NULL)
    },
    get_app_path = function() "dummy/app.R",
    app_path_exists = function(path) identical(path, "dummy/app.R"),
    build_shiny_app_dir = function(app_path) paste0("APPDIR::", app_path),
    run_shiny_app = function(appDir, port, host, launch.browser) {
      calls$run <- list(
        appDir = appDir,
        port = port,
        host = host,
        launch.browser = launch.browser
      )
      invisible(NULL)
    },
    {
      expect_null(run_app(
        host = "127.0.0.1",
        port = 3838,
        browser = TRUE,
        reinstall = FALSE
      ))
    }
  )

  expect_identical(calls$installed, 0L)
  expect_identical(calls$run$appDir, "APPDIR::dummy/app.R")
  expect_identical(calls$run$host, "127.0.0.1")
  expect_identical(calls$run$port, 3838L)
  expect_true(calls$run$launch.browser)
})

test_that("run_app enforces Docker host/browser overrides and reinstall", {
  calls <- new.env(parent = emptyenv())
  calls$installed <- 0L
  calls$run <- NULL

  with_mocked_bindings(
    is_docker_env = function() TRUE,
    log_info = function(...) invisible(NULL),
    install_tima = function() {
      calls$installed <- calls$installed + 1L
      invisible(NULL)
    },
    get_app_path = function() "dummy/app.R",
    app_path_exists = function(path) identical(path, "dummy/app.R"),
    build_shiny_app_dir = function(app_path) app_path,
    run_shiny_app = function(appDir, port, host, launch.browser) {
      calls$run <- list(
        appDir = appDir,
        port = port,
        host = host,
        launch.browser = launch.browser
      )
      invisible(NULL)
    },
    {
      expect_null(run_app(
        host = "127.0.0.1",
        port = 9999,
        browser = TRUE,
        reinstall = TRUE
      ))
    }
  )

  expect_identical(calls$installed, 1L)
  expect_identical(calls$run$host, "0.0.0.0")
  expect_false(calls$run$launch.browser)
  expect_identical(calls$run$port, 9999L)
})

test_that("run_app aborts when app file is missing", {
  with_mocked_bindings(
    is_docker_env = function() FALSE,
    log_info = function(...) invisible(NULL),
    get_app_path = function() "",
    app_path_exists = function(path) FALSE,
    {
      expect_error(
        run_app(reinstall = FALSE),
        class = "tima_runtime_error"
      )
    }
  )

  # Direct helper coverage for build_shiny_app_dir and run_shiny_app
  testthat::with_mocked_bindings(
    shinyAppFile = function(appFile) paste0("built:", appFile),
    runApp = function(appDir, port, host, launch.browser) {
      list(appDir = appDir, port = port, host = host, lb = launch.browser)
    },
    .package = "shiny",
    {
      expect_identical(build_shiny_app_dir("app.R"), "built:app.R")
      res_run <- run_shiny_app("app.R", 3838L, "127.0.0.1", TRUE)
      expect_identical(res_run$port, 3838L)
    }
  )
})

test_that("run_app validates reinstall and sets and restores app options", {
  expect_error(
    run_app(reinstall = "yes"),
    class = "tima_validation_error"
  )

  old_opts <- options(tima.app.port = 1234L, tima.app.host = "0.0.0.0")
  on.exit(options(old_opts), add = TRUE)

  captured <- new.env(parent = emptyenv())
  with_mocked_bindings(
    is_docker_env = function() FALSE,
    log_info = function(...) invisible(NULL),
    get_app_path = function() "mock_app.R",
    app_path_exists = function(path) TRUE,
    build_shiny_app_dir = function(app_path) paste0("dir:", app_path),
    run_shiny_app = function(appDir, port, host, launch.browser) {
      captured$port <- getOption("tima.app.port")
      captured$host <- getOption("tima.app.host")
      NULL
    },
    {
      run_app(
        host = "127.0.0.1",
        port = 4567,
        browser = FALSE,
        reinstall = FALSE
      )
    }
  )

  expect_identical(captured$port, 4567L)
  expect_identical(captured$host, "127.0.0.1")
  expect_identical(getOption("tima.app.port"), 1234L)
  expect_identical(getOption("tima.app.host"), "0.0.0.0")
})

test_that("app_ui.R and app_server.R load cleanly from modules", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("shinyjs")
  skip_if_not_installed("shinyhelper")
  skip_if_not_installed("shinyvalidate")

  ui_path <- system.file("app_ui.R", package = "tima")
  server_path <- system.file("app_server.R", package = "tima")
  if (!nzchar(ui_path)) {
    ui_path <- testthat::test_path("..", "..", "inst", "app_ui.R")
    server_path <- testthat::test_path("..", "..", "inst", "app_server.R")
  }

  app_env <- new.env(parent = globalenv())
  source(ui_path, local = app_env)
  source(server_path, local = app_env)

  expect_s3_class(app_env$ui, "shiny.tag.list")
  expect_true(is.function(app_env$server))
  expect_identical(names(formals(app_env$server)), c("input", "output"))

  ui_html <- as.character(app_env$ui)
  expect_match(ui_html, 'id="rt_unit"', fixed = TRUE)

  adv_path <- system.file(
    "params",
    "prepare_params_advanced.yaml",
    package = "tima"
  )
  if (!nzchar(adv_path)) {
    adv_path <- testthat::test_path(
      "..",
      "..",
      "inst",
      "params",
      "prepare_params_advanced.yaml"
    )
  }
  out_adv <- withr::local_tempfile(fileext = ".yaml")
  test_env <- new.env(parent = app_env)
  test_env$.get_params <- function(...) {
    list(files = list(pattern = "custom_pat"), gnps = list(id = NULL))
  }
  environment(app_env$.save_write_advanced_yaml) <- test_env

  app_env$.save_write_advanced_yaml(
    input = list(rt_unit = "seconds", remove_ties = FALSE),
    yamls_params = list(
      prepare_params_advanced = yaml::read_yaml(adv_path)
    ),
    default_paths = list(
      data = list(source = list(path = tempdir())),
      gnps = list(example = "41c6068e905d482db5698ad81d145d7c"),
      params = list(prepare_params_advanced = out_adv)
    ),
    staged = list(
      fil_pat = "custom_pat",
      gnps_job_id = "gnps999"
    )
  )

  saved_adv <- yaml::read_yaml(out_adv)
  expect_identical(saved_adv$options$rt_unit, "seconds")
  expect_match(
    saved_adv$files$annotations$filtered[[1L]],
    "gnps999_"
  )
})

test_that("the app stages the last upload and tells result tables apart", {
  app <- new.env()
  sys.source(
    system.file("app_modules", "server_helpers.R", package = "tima"),
    envir = app
  )
  withr::local_dir(withr::local_tempdir())
  upload <- function(content) {
    path <- withr::local_tempfile(.local_envir = parent.frame())
    writeLines(content, path)
    data.frame(name = "f.csv", size = 1, type = "", datapath = path)
  }
  app$.stage_single_upload(upload("old"), "one")
  expect_identical(
    readLines(app$.stage_single_upload(upload("new"), "one")),
    "new"
  )
  app$.stage_multi_upload(upload("old"), "many")
  expect_identical(
    readLines(app$.stage_multi_upload(upload("new"), "many")),
    "new"
  )

  files <- c("R.tsv", "R_filtered.tsv", "R_mini.tsv", "old.tsv")
  dir.create("processed")
  file.create(file.path("processed", files))
  Sys.setFileTime(file.path("processed", "old.tsv"), Sys.time() - 60)
  results <- app$.latest_result_files("processed")
  expect_identical(
    basename(results[c("full", "filtered", "mini")]),
    files[1:3]
  )
})

test_that("the app reads each uploaded mzTab, also next to other files", {
  app <- new.env()
  for (module in c("server_helpers.R", "server_save.R")) {
    sys.source(
      system.file("app_modules", module, package = "tima"),
      envir = app
    )
  }
  withr::local_dir(withr::local_tempdir())
  upload <- function(name, content) {
    path <- tempfile(tmpdir = getwd())
    writeLines(content, path)
    data.frame(name = name, size = 1, type = "", datapath = path)
  }
  mztab <- function(mz) {
    upload(
      "study.mztab",
      c(
        "MTD\tmzTab-version\t2.0.0-M",
        paste(
          c(
            "SFH",
            "SMF_ID",
            "exp_mass_to_charge",
            "retention_time_in_seconds",
            "abundance_assay[1]"
          ),
          collapse = "\t"
        ),
        paste("SMF", 1, mz, 120, 1000, sep = "\t")
      )
    )
  }
  paths <- list(
    data = list(
      source = list(path = "source"),
      interim = list(annotations = list(path = "interim"))
    )
  )
  for (mz in c(100.5, 200.5)) {
    staged <- app$.save_stage_uploads(list(fil_mzt_raw = mztab(mz)), paths)
    expect_equal(tidytable::fread(staged$fil_fea_raw)$mz, mz)
  }

  # In minutes, also when seconds are chosen for the unit of the features
  prepared <- tempfile(fileext = ".tsv")
  prepare_features_tables(
    features = staged$fil_fea_raw,
    output = prepared,
    candidates = 1L,
    name_adduct = "best ion",
    name_features = "row ID",
    name_rt = "row retention time",
    name_mz = "row m/z",
    rt_unit = "seconds"
  )
  expect_equal(tidytable::fread(prepared)$rt, 2)

  # An uploaded table is not overwritten, whatever its name
  staged <- app$.save_stage_uploads(
    list(
      fil_mzt_raw = mztab(100.5),
      fil_fea_raw = upload("study_features.tsv", "mine")
    ),
    paths
  )
  expect_identical(readLines(staged$fil_fea_raw), "mine")
  expect_true(file.exists(staged$fil_met_raw))
})

test_that("inputs not given in the app are not those of the example", {
  app <- new.env()
  sys.source(
    system.file("app_modules", "server_save.R", package = "tima"),
    envir = app
  )
  app$.log_trace <- function(...) NULL
  app$.create_dir <- create_dir
  withr::local_dir(withr::local_tempdir())
  shipped <- system.file("params", "prepare_params.yaml", package = "tima")
  app$.save_write_small_yaml(
    yamls_params = list(prepare_params = yaml::read_yaml(shipped)),
    default_paths = get_default_paths(),
    staged = list(
      fil_pat = "mine",
      fil_fea_raw = "mine.csv",
      fil_spe_raw = "mine.mgf",
      org_tax = "Homo sapiens",
      ms_pol = "pos",
      hig_evi = FALSE,
      summarize = FALSE
    )
  )
  files <- get_params(step = "prepare_params")$files
  expect_identical(files$features$raw, "mine.csv")
  expect_null(files$annotations$raw$sirius)
  expect_null(files$annotations$raw$spectral$mzmine)
  expect_null(files$metadata$raw)
})

test_that("the app starts from the parameters shipped with the package", {
  skip_if_not_installed("shiny")
  skip_if_not_installed("shinyjs")
  skip_if_not_installed("shinyhelper")
  input <- new.env()
  record <- function(argument) {
    function(inputId, ...) {
      assign(inputId, list(...)[[argument]], envir = input)
      NULL
    }
  }
  local_mocked_bindings(
    sliderInput = record("value"),
    numericInput = record("value"),
    textInput = record("value"),
    checkboxInput = record("value"),
    selectInput = record("selected"),
    checkboxGroupInput = record("selected"),
    .package = "shiny"
  )
  local_mocked_bindings(
    helper = function(shiny_tag, ...) shiny_tag,
    .package = "shinyhelper"
  )
  app <- new.env(parent = globalenv())
  sys.source(system.file("app_ui.R", package = "tima"), envir = app)
  sys.source(
    system.file("app_modules", "server_save.R", package = "tima"),
    envir = app
  )
  app$.log_trace <- function(...) NULL
  app$.get_params <- function(...) list(files = list(pattern = "example"))
  app$.replace_id <- function(x, ...) x
  app$.replace_gnps_table_id <- app$.replace_id
  app$.stage_multi_upload <- function(..., default = NULL) default

  shipped <- yaml::read_yaml(
    system.file("params", "prepare_params_advanced.yaml", package = "tima")
  )
  saved <- withr::local_tempfile(fileext = ".yaml")
  input <- as.list(input)
  save_inputs <- function() {
    app$.save_write_advanced_yaml(
      input = input,
      yamls_params = list(prepare_params_advanced = shipped),
      default_paths = list(params = list(prepare_params_advanced = saved)),
      staged = list(
        ms_pol = input$ms_pol,
        hig_evi = input$high_evidence,
        summarize = input$summarize
      )
    )
  }
  save_inputs()
  sections <- c(
    "annotations",
    "ms",
    "names",
    "options",
    "organisms",
    "similarities",
    "tools",
    "units",
    "weights"
  )
  flat <- function(x) {
    x <- unlist(x[sections])
    x[order(names(x))]
  }
  expect_equal(flat(yaml::read_yaml(saved)), flat(shipped))

  # The retention times of an uploaded spectral library are used too
  app$.stage_multi_upload <- function(...) "own.mgf"
  save_inputs()
  libraries <- yaml::read_yaml(saved)$files$libraries
  expect_identical(libraries$spectral$raw, "own.mgf")
  expect_identical(
    libraries$temporal$exp$mgf,
    list(neg = list(), pos = "own.mgf")
  )
})

test_that("a taxon that cannot be checked does not stop the app", {
  app <- new.env()
  for (module in c("server_helpers.R", "server_run.R")) {
    sys.source(
      system.file("app_modules", module, package = "tima"),
      envir = app
    )
  }
  local_mocked_bindings(
    tnrs_match_names = function(names, ...) {
      if (names == "Unknown") data.frame(ott_id = NA) else stop("API is down")
    },
    .package = "rotl"
  )
  expect_null(app$.check_taxon("Arnica montana"))
  expect_match(app$.check_taxon("Unknown"), "not found")
})
