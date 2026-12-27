# Test Suite: parse_cli_params ----

library(testthat)

test_that("parse_cli_params merges CLI arguments into parameters", {
  params <- get_params(step = "prepare_params_advanced")

  arguments <- list()
  arguments$ann_can_fin <- 666L

  result <- parse_cli_params(arguments = arguments, parameters = params)

  expect_type(result, "list")
  expect_equal(
    result$annotations$candidates$final,
    666L,
    info = "CLI argument should override parameter"
  )
})

test_that("parse_cli_params handles empty arguments list", {
  params <- get_params(step = "prepare_params_advanced")

  result <- parse_cli_params(arguments = list(), parameters = params)

  expect_type(result, "list")
  expect_identical(
    result,
    params,
    info = "Empty args should return original params"
  )
})

test_that("parse_cli_params preserves unmodified parameters", {
  params <- get_params(step = "prepare_params_advanced")

  # Modify only one parameter
  arguments <- list(ann_can_fin = 100L)

  result <- parse_cli_params(arguments = arguments, parameters = params)

  expect_type(result, "list")
  # Other parameters should remain unchanged
  expect_true(length(result) >= length(params))
})

test_that("parse_cli_params maps SIRIUS analog mz-error CLI argument", {
  params <- get_params(step = "prepare_params_advanced")

  result <- parse_cli_params(
    arguments = list(
      too_sir_max_analog_abs_mz_error = 0.005,
      ms_clu = "H2O, CH3OH",
      ms_sol = "ACN, MeOH"
    ),
    parameters = params
  )

  expect_equal(
    result$tools$sirius$max_analog_abs_mz_error,
    0.005
  )
  expect_equal(result$ms$clusters, c("H2O", "CH3OH"))
  expect_equal(result$ms$solvents, c("ACN", "MeOH"))
})

test_that("docopt options round-trip through parse_cli_params", {
  doc_wt <- paste(
    readLines(
      system.file(
        "scripts",
        "docopt",
        "weight_annotations.txt",
        package = "tima"
      )
    ),
    collapse = "\n"
  )
  args_wt <- docopt::docopt(doc_wt, args = "--wei-che-11=0.9")
  res_wt <- parse_cli_params(
    arguments = args_wt,
    parameters = list(
      weights = list(chemical = list(cla = list(kingdom = 0.5)))
    )
  )
  expect_identical(res_wt$weights$chemical$cla$kingdom, 0.9)

  args_biota <- docopt::docopt(doc_wt, args = "--wei-bio-16=0.5")
  res_biota <- parse_cli_params(
    arguments = args_biota,
    parameters = list(weights = list(biological = list(biota = 1)))
  )
  expect_identical(res_biota$weights$biological$biota, 0.5)
  expect_null(res_biota$weights$biological$Biota)

  doc_rt <- paste(
    readLines(
      system.file(
        "scripts",
        "docopt",
        "prepare_libraries_rt.txt",
        package = "tima"
      )
    ),
    collapse = "\n"
  )
  args_rt <- docopt::docopt(doc_rt, args = "--names-mgf-rt=RT")
  res_rt <- parse_cli_params(
    arguments = args_rt,
    parameters = list(names = list(mgf = list(retention_time = "RTINSECONDS")))
  )
  expect_identical(res_rt$names$mgf$retention_time, "RT")

  doc_sp <- paste(
    readLines(
      system.file(
        "scripts",
        "docopt",
        "prepare_annotations_spectra.txt",
        package = "tima"
      )
    ),
    collapse = "\n"
  )
  args_sp <- docopt::docopt(doc_sp, args = "--fil-ann-raw-spe=foo.tsv")
  res_sp <- parse_cli_params(
    arguments = args_sp,
    parameters = list(
      files = list(
        annotations = list(raw = list(spectral = list(spectral = "")))
      )
    )
  )
  expect_identical(
    res_sp$files$annotations$raw$spectral$spectral,
    "foo.tsv"
  )
})

test_that(".modify_nested replaces non-list intermediate values with a nested list", {
  res <- .modify_nested(list(a = 1L), c("a", "b"), 2L)
  expect_identical(res, list(a = list(b = 2L)))
})

test_that("prepare_features_tables --rt-unit round-trips through parse_cli_params", {
  doc_ft <- paste(
    readLines(
      system.file(
        "scripts",
        "docopt",
        "prepare_features_tables.txt",
        package = "tima"
      )
    ),
    collapse = "\n"
  )
  args_ft <- docopt::docopt(doc_ft, args = "--rt-unit=seconds")
  res_ft <- parse_cli_params(
    arguments = args_ft,
    parameters = list(options = list(rt_unit = "auto"))
  )
  expect_identical(res_ft$options$rt_unit, "seconds")
})

test_that("pipeline step scripts refuse flags they would ignore", {
  expect_null(.refuse_cli_flags(character(0L)))
  expect_error(
    .refuse_cli_flags("--wei-glo-bio=0.9"),
    "not applied",
    class = "tima_validation_error"
  )
  scripts <- system.file("scripts", package = "tima")
  steps <- sub(
    "[.]txt$",
    ".R",
    list.files(file.path(scripts, "docopt"), pattern = "[.]txt$")
  )
  guarded <- vapply(
    file.path(scripts, steps),
    function(path) {
      any(grepl(".refuse_cli_flags", readLines(path), fixed = TRUE))
    },
    logical(1L)
  )
  expect_true(length(guarded) > 0L && all(guarded))
})

test_that("flags set the parameter that the step reads", {
  with_flags <- function(step, ...) {
    doc <- readLines(
      system.file("scripts", "docopt", paste0(step, ".txt"), package = "tima")
    )
    parse_cli_params(
      arguments = docopt::docopt(paste(doc, collapse = "\n"), args = c(...)),
      parameters = yaml::read_yaml(system.file(
        "params",
        "default",
        paste0(step, ".yaml"),
        package = "tima"
      ))
    )
  }
  for (source_name in c("gnps", "mzmine", "sirius", "spectra")) {
    step <- paste0("prepare_annotations_", source_name)
    files <- with_flags(step, "--fil-ann-pre-str=own.tsv")$files
    expect_identical(
      unlist(unname(files$annotations$prepared$structural)),
      "own.tsv"
    )
    expect_named(
      files$annotations$prepared$structural,
      sub("spectra", "spectral", source_name)
    )
  }
  for (lib in c("bigg", "closed", "ecmdb", "hmdb", "lotus")) {
    step <- paste0("prepare_libraries_sop_", lib)
    files <- with_flags(step, "--fil-lib-sop-pre=own.tsv")$files
    expect_identical(files$libraries$sop$prepared[[lib]], "own.tsv")
  }
  for (step in c("create_edges_spectra", "prepare_features_edges")) {
    edges <- with_flags(step, "--fil-net-spe-edg-raw=own.tsv")$files$networks
    expect_identical(edges$spectral$edges$raw$spectral, "own.tsv")
  }
  merged <- with_flags("prepare_libraries_sop_merged", "--fil-lib-sop-pre=a,b")
  expect_identical(merged$files$libraries$sop$prepared, c("a", "b"))

  ms <- with_flags(
    "annotate_masses",
    "--ms-add-pos=[M+H]+,[M+Na]+",
    "--ms-neu=H2O,C6H10O5"
  )$ms
  expect_identical(ms$adducts$pos, c("[M+H]+", "[M+Na]+"))
  expect_identical(ms$neutral_losses, c("H2O", "C6H10O5"))
  expect_false(
    with_flags("prepare_taxa", "--names-extension=FALSE")$names$extension
  )
})
test_that("names_extension CLI flag parses as logical", {
  res_false <- parse_cli_params(
    arguments = list(names_extension = "FALSE"),
    parameters = list(names = list(extension = TRUE))
  )
  expect_identical(res_false$names$extension, FALSE)
  res_true <- parse_cli_params(
    arguments = list(names_extension = "TRUE"),
    parameters = list(names = list(extension = FALSE))
  )
  expect_identical(res_true$names$extension, TRUE)
})
