# Test Suite: targets pipeline wiring ----

local_pipeline <- function(files) {
  env <- new.env(parent = asNamespace("targets"))
  for (file in c("00_targets_setup.R", files)) {
    exprs <- parse(system.file("targets", file, package = "tima"))
    # Only the definitions: the setup of the pipeline itself is not evaluated
    for (expr in as.list(exprs)) {
      if (is.call(expr) && identical(expr[[1L]], as.name("<-"))) {
        eval(expr, env)
      }
    }
  }
  env
}

target_commands <- function(x) {
  if (inherits(x, "tar_target")) {
    return(stats::setNames(list(x$command$expr[[1L]]), x$settings$name))
  }
  unlist(lapply(x, target_commands), recursive = FALSE)
}

test_that("the configured spectral libraries of the polarity used are searched", {
  env <- local_pipeline(c(
    "11_targets_libraries_helpers.R",
    "13_targets_annotations.R"
  ))
  commands <- target_commands(env$targets_section_annotations())
  configured <- list(pos = list("own_pos.rds"), neg = "own_neg.rds")
  for (pol in c("pos", "neg")) {
    expect_identical(
      eval(
        commands$ann_spe[[2L]]$libraries,
        list(
          par_ann_spe = list(ms = list(polarity = pol)),
          lib_spe_pos = "pos",
          lib_spe_neg = "neg"
        )
      ),
      pol
    )
    command <- commands[[paste0("lib_spe_", pol)]]
    upstream <- grep("^lib_spe_", all.vars(command), value = TRUE)
    values <- c(
      stats::setNames(as.list(upstream), upstream),
      list(
        par_ann_spe = list(
          files = list(libraries = list(spectral = configured))
        )
      )
    )
    expect_identical(
      eval(command, values),
      c(paste0("own_", pol, ".rds"), paste0("lib_spe_exp_int_pre_", pol))
    )
  }
})

test_that("the default spectral libraries are the downloaded ones", {
  configured <- yaml::read_yaml(
    system.file("params/prepare_params_advanced.yaml", package = "tima")
  )$files$libraries$spectral
  downloaded <- get_default_paths()$data$interim$libraries$spectra
  for (pol in c("pos", "neg")) {
    expect_setequal(
      unlist(configured[[pol]]),
      unlist(c(
        downloaded$is[[pol]][c("nor", "isdb")],
        downloaded$exp[[pol]][
          c("enveda", "gnps", "massbank", "merlin", "multims2")
        ]
      ))
    )
  }
})

test_that("the configured column names reach the features step", {
  env <- local_pipeline("14_targets_features.R")
  commands <- target_commands(env$targets_section_features())
  expect_true(
    "name_adduct" %in% names(as.list(commands$fea_pre[[2L]]))
  )
})

test_that("a failed library download leaves a placeholder and is tried again", {
  env <- local_pipeline("11_targets_libraries_helpers.R")
  withr::local_dir(temp_test_dir("failed_download"))
  default <- "data/source/libraries/sop/lotus.csv.gz"
  dir.create(dirname(default), recursive = TRUE)
  expect_identical(env$.lib_sop_cue()$mode, "thorough")

  failed <- env$.lib_sop_raw(NULL, default, stop("no network"), "fake_lotus")
  expect_identical(
    failed,
    "data/source/libraries/sop/placeholder_lotus.csv.gz"
  )
  expect_true(file.exists(failed))
  expect_false(file.exists(default))
  expect_identical(env$.lib_sop_cue()$mode, "always")

  expect_identical(
    env$.lib_sop_raw(
      NULL,
      default,
      writeLines("downloaded", default),
      "fake_lotus"
    ),
    default
  )
  expect_false(file.exists(failed))
  expect_identical(env$.lib_sop_cue()$mode, "thorough")

  # A library downloaded earlier is better than a placeholder
  expect_identical(
    env$.lib_sop_raw(NULL, default, stop("no network"), "fake_lotus"),
    default
  )
})

test_that("an empty taxonomy cache path is skipped", {
  env <- local_pipeline("11_targets_libraries_helpers.R")
  env$get_file <- function(url, export) export
  expect_identical(env$.lib_sop_optional_cache("url", NULL), "")
  expect_identical(env$.lib_sop_optional_cache("url", ""), "")
  expect_identical(env$.lib_sop_optional_cache("url", "own.csv"), "own.csv")
})

test_that("the benchmark does not depend on the parameters of the user", {
  env <- local_pipeline("30_targets_benchmark_helpers.R")
  commands <- target_commands(env$.benchmark_pol_targets("pos"))
  steps <- list(
    benchmark_edg_spe_pos = create_edges_spectra,
    benchmark_ann_spe_pos = annotate_spectra,
    benchmark_ann_ms1_pre_pos = annotate_masses
  )
  for (target in names(steps)) {
    given <- names(as.list(commands[[target]])[-1L])
    # Optional inputs without default
    configurable <- Filter(is.null, as.list(formals(steps[[target]])))
    expect_identical(
      setdiff(names(configurable), c(given, "ms1_annotations", "str_nam")),
      character(0L)
    )
  }
})

test_that("the pipeline runs again after a change of the package", {
  withr::defer(targets::tar_option_reset())
  setup <- parse(system.file("targets/00_targets_setup.R", package = "tima"))
  options <- Filter(
    function(x) is.call(x) && identical(x[[1L]], as.name("tar_option_set")),
    as.list(setup)
  )
  eval(options[[1L]], asNamespace("targets"))
  expect_identical(targets::tar_option_get("imports"), "tima")
})

test_that("every script that runs a part of the pipeline selects targets", {
  sources <- list.files(
    system.file("targets", package = "tima"),
    pattern = "^(0[12]|[1-3]).*[.]R$"
  )
  env <- local_pipeline(sources)
  sections <- grep("^targets_section_", ls(env), value = TRUE)
  available <- unlist(lapply(sections, function(section) {
    names(target_commands(env[[section]]()))
  }))
  scripts <- list.files(
    system.file("scripts", package = "tima"),
    pattern = "[.]R$",
    full.names = TRUE
  )
  for (script in scripts) {
    line <- grep("tar_make(", readLines(script), fixed = TRUE, value = TRUE)
    selected <- regmatches(
      line,
      regexpr('(?<=matches[(]")[^"]+', line, perl = TRUE)
    )
    for (pattern in selected) {
      expect_true(any(grepl(pattern, available)), info = basename(script))
    }
  }
})
