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

test_that("benchmark queries keep the identifier of their library spectrum", {
  env <- local_pipeline("30_targets_benchmark_helpers.R")
  withr::local_dir(temp_test_dir("benchmark_ids"))
  spectrum <- function(id, adduct, charge) {
    c(
      "BEGIN IONS",
      paste0("spectrum_id=", id),
      paste0("adduct=", adduct),
      "inchikey=RYYVLZVUVIJVGH-UHFFFAOYSA-N",
      "inchi=InChI=1S/C8H10N4O2",
      "smiles=CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
      "name=caffeine",
      "precursor_mz=195.0877",
      "PEPMASS=195.0877",
      paste0("CHARGE=", charge),
      paste(c(50.1, 60.2, 100.3, 120.1, 130.2, 140.3), c(1, 2, 5, 6, 7, 9)),
      "END IONS",
      ""
    )
  }
  writeLines(
    c(
      spectrum("CCMSLIB00000000077", "[M+H]+", "1+"),
      spectrum("CCMSLIB00000000099", "[M-H]-", "1-")
    ),
    "benchmark.mgf"
  )
  written <- env$.benchmark_prepare_spectra_files(
    "benchmark.mgf",
    "pos.mgf",
    "neg.mgf",
    libraries = character(0L)
  )
  meta <- tidytable::fread(written[["meta_pos"]])
  expect_identical(meta$ccmslib, "CCMSLIB00000000077")
  expect_identical(meta$feature_id, 1L)
  expect_true("ccmslib=CCMSLIB00000000077" %in% readLines("pos.mgf"))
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

test_that("prepared libraries are written where they are configured", {
  env <- local_pipeline(c(
    "11_targets_libraries.R",
    "11_targets_libraries_helpers.R"
  ))
  withr::local_dir(temp_test_dir("prepared_paths"))
  urls <- get_default_paths()
  configured <- list(
    enveda = "e.tsv",
    gnps = "g.tsv",
    massbank = "mb.tsv",
    merlin = "me.tsv",
    multims2 = "mu.tsv",
    isdbnormansusdat = "n.tsv",
    wikidata = "w.tsv"
  )
  params <- list(
    files = list(
      libraries = list(
        sop = list(
          prepared = configured
        )
      )
    )
  )
  commands <- target_commands(env$.lib_spe_download_targets())
  exports <- vapply(
    commands[endsWith(names(commands), "_sop")],
    eval,
    character(1L),
    envir = list(
      paths = urls,
      par_pre_lib_sop_mer = params,
      get_file = function(url, export) export
    )
  )
  expect_setequal(exports, unlist(configured))

  families <- names(urls$urls$hmdb_family)
  configured <- stats::setNames(paste0(families, "_own.tsv.gz"), families)
  raw <- stats::setNames(rep("missing.zip", length(families)), families)
  written <- suppressWarnings(env$.lib_prepare_hmdb_family_sources(
    paths = urls,
    raw_hmdb_family_files = raw,
    prepared = as.list(configured)
  ))
  expect_setequal(written, configured)

  # A failed download of BiGG leaves a file that the next run has to replace
  targets_of <- env$targets_section_libraries()
  flat <- function(x) {
    if (inherits(x, "tar_target")) list(x) else unlist(lapply(x, flat), FALSE)
  }
  big <- Filter(
    function(x) x$settings$name == "lib_sop_big_pre",
    flat(targets_of)
  )
  expect_identical(big[[1L]]$cue$mode, "always")
})

test_that("steps run again when the content of a file of the user changes", {
  env <- local_pipeline(c(
    "10_targets_inputs.R",
    "11_targets_libraries_helpers.R",
    "11_targets_libraries.R",
    "13_targets_annotations.R",
    "15_targets_taxa.R",
    "20_targets_export_mztab.R"
  ))
  inputs <- unlist(list(env$targets_section_inputs()))
  inputs <- inputs[vapply(inputs, inherits, logical(1L), "tar_target")]
  names(inputs) <- vapply(inputs, function(x) x$settings$name, character(1L))
  commands <- target_commands(list(
    env$targets_section_libraries(),
    env$targets_section_annotations(),
    env$targets_section_taxa(),
    env$targets_section_export_mztab()
  ))
  steps <- c(
    tax_pre = "input_metadata",
    ann_spe_exp_gnp_pre = "input_gnps",
    ann_spe_exp_mzm_pre = "input_mzmine",
    ann_spe_exp_mzt_pre = "input_mztab",
    exp_mzt = "input_mztab",
    ann_sir_pre = "input_sirius",
    lib_spe_exp_int_pre = "input_lib_spe",
    lib_rt = "input_lib_rt",
    lib_sop_clo_pre = "input_lib_sop_clo"
  )
  for (step in names(steps)) {
    expect_true(steps[[step]] %in% all.vars(commands[[step]]), info = step)
    input <- inputs[[steps[[step]]]]
    expect_identical(input$settings$format, "file")
    expect_identical(input$cue$mode, "always")
  }

  # Files that do not exist yet are left out
  existing <- withr::local_tempfile(lines = "a")
  expect_identical(
    eval(
      target_commands(inputs$input_lib_rt)$input_lib_rt,
      list(
        par_pre_lib_rt = list(
          files = list(
            libraries = list(
              temporal = list(
                exp = list(csv = list(existing, "missing.csv")),
                is = list(csv = list()),
                prepared = "prepared.tsv"
              )
            )
          )
        )
      )
    ),
    existing
  )
})

test_that("taxonomy and cross-references are asked again after an outage", {
  env <- local_pipeline(c("12_targets_xrefs.R", "15_targets_taxa.R"))
  withr::local_dir(temp_test_dir("outage"))
  cue <- function(section) {
    target <- env[[paste0("targets_section_", section)]]()
    if (!inherits(target, "tar_target")) {
      target <- target[[1L]]
    }
    target$cue$mode
  }
  expect_identical(cue("taxa"), "thorough")
  expect_identical(cue("xrefs"), "thorough")

  xrefs <- get_default_paths()$data$interim$xrefs$compounds
  dir.create(dirname(xrefs), recursive = TRUE)
  tidytable::fwrite(data.frame(id = character()), xrefs)
  expect_identical(cue("xrefs"), "always")
  tidytable::fwrite(data.frame(id = "Q1"), xrefs)
  expect_identical(cue("xrefs"), "thorough")

  writeLines("FALSE", "available")
  targets::tar_script(
    list(
      targets::tar_target(lib_pre, 1),
      targets::tar_target(tax_pre, {
        if (readLines("available") == "FALSE") {
          getFromNamespace(".check_ott_api_available", "tima")(
            "file:///nowhere",
            1L
          )
        }
        1
      })
    ),
    ask = FALSE
  )
  make <- function(target = "tax_pre") {
    suppressWarnings(
      targets::tar_make(
        names = tidyselect::all_of(target),
        callr_function = NULL,
        reporter = "silent"
      )
    )
  }
  # A run that stopped before the taxonomy
  make("lib_pre")
  expect_identical(cue("taxa"), "thorough")
  make()
  expect_identical(cue("taxa"), "always")
  writeLines("TRUE", "available")
  targets::tar_invalidate("tax_pre")
  make()
  expect_identical(cue("taxa"), "thorough")
})
