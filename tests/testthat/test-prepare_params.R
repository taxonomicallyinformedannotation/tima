# Test Suite: prepare_params & get_params ----

library(testthat)

stage_installed_params <- function() {
  params_root <- system.file("params", package = "tima")
  skip_if(!nzchar(params_root), "Installed params directory not available")

  src_files <- list.files(params_root, recursive = TRUE, full.names = TRUE)
  rel_files <- list.files(params_root, recursive = TRUE, full.names = FALSE)
  dst_files <- file.path("params", rel_files)

  for (dst in unique(dirname(dst_files))) {
    dir.create(dst, recursive = TRUE, showWarnings = FALSE)
  }
  ok <- file.copy(from = src_files, to = dst_files, overwrite = TRUE)
  stopifnot(all(ok))
}

test_that("prepare_params returns YAML export paths in a temp project", {
  withr::local_dir(new = temp_test_dir("prepare_params_integration"))
  stage_installed_params()

  paths <- prepare_params()
  expect_type(paths, "character")
  expect_true(length(paths) > 0L)
  expect_true(all(file.exists(paths)))
})

test_that("prepare_params validates list inputs", {
  withr::local_dir(new = temp_test_dir("prepare_params_validate"))
  stage_installed_params()

  expect_error(
    prepare_params(params_small = "bad"),
    "In index: 1\\.|invalid for atomic vectors"
  )
  expect_error(
    prepare_params(params_advanced = "bad"),
    "In index: 1\\.|invalid for atomic vectors"
  )
})

test_that("get_params rejects missing or invalid step values", {
  expect_error(
    get_params(NULL),
    "must be provided",
    class = "tima_validation_error"
  )
  expect_error(
    get_params(""),
    "must be provided",
    class = "tima_validation_error"
  )
  expect_error(
    get_params(NA_character_),
    "must be provided",
    class = "tima_validation_error"
  )
  expect_error(
    get_params(c("a", "b")),
    "single character",
    class = "tima_validation_error"
  )
})

test_that("prepare_params accepts explicit fixture lists", {
  withr::local_dir(new = temp_test_dir("prepare_params_manual"))
  stage_installed_params()

  ps <- get_params(step = "prepare_params")
  pa <- get_params(step = "prepare_params_advanced")
  expect_silent(prepare_params(
    params_small = ps,
    params_advanced = pa
  ))

  ps_empty_tax <- ps
  ps_empty_tax$organisms$taxon <- ""
  expect_silent(prepare_params(
    params_small = ps_empty_tax,
    params_advanced = pa
  ))

  ps_tax <- ps
  ps_tax$organisms$taxon <- "Homo sapiens"
  expect_silent(prepare_params(
    params_small = ps_tax,
    params_advanced = pa,
    step = "annotate_masses"
  ))
})

test_that("prepare_params copies the correlation p-value into annotate_masses", {
  withr::local_dir(new = temp_test_dir("prepare_params_correlation"))
  stage_installed_params()

  adv <- get_params(step = "prepare_params_advanced")
  adv$ms$tolerances$correlation$p_value <- 0.01
  paths <- prepare_params(params_advanced = adv)
  am <- yaml::read_yaml(paths[grepl("annotate_masses", paths)][[1L]])
  expect_identical(am$ms$tolerances$correlation$p_value, 0.01)
  expect_null(am$ms$tolerances$intensity)
})

test_that("prepare_params copies the edge thresholds into create_edges_spectra", {
  withr::local_dir(new = temp_test_dir("prepare_params_edge_thresholds"))
  stage_installed_params()

  adv <- get_params(step = "prepare_params_advanced")
  adv$similarities$thresholds$edges <- 0.7
  adv$similarities$thresholds$matched_peaks <- 6L
  paths <- prepare_params(params_advanced = adv)
  ce <- yaml::read_yaml(paths[grepl("create_edges_spectra", paths)][[1L]])
  expect_identical(ce$similarities$thresholds$edges, 0.7)
  expect_identical(ce$similarities$thresholds$matched_peaks, 6L)
})

test_that("prepare_params propagates spectral_fusion and use_zodiac to weight_annotations", {
  withr::local_dir(new = temp_test_dir("prepare_params_fusion_zodiac"))
  stage_installed_params()

  adv <- get_params(step = "prepare_params_advanced")
  adv$options$spectral_fusion <- "corroborated"
  adv$options$use_zodiac <- TRUE
  paths <- prepare_params(params_advanced = adv)
  wa <- yaml::read_yaml(paths[grepl("weight_annotations", paths)][[1L]])
  expect_identical(wa$options$spectral_fusion, "corroborated")
  expect_true(isTRUE(wa$options$use_zodiac))
})

test_that("change_params_small and prepare_params propagate custom paths and null sirius", {
  home <- local_test_home()
  tmp_cache <- file.path(home, "cache")
  copy_backbone(cache_dir = tmp_cache)
  withr::local_dir(new = tmp_cache)
  if (!dir.exists("params")) {
    stage_installed_params()
  }

  src_dir <- withr::local_tempdir("custom_inputs")
  custom_fea <- file.path(src_dir, "custom_features.csv")
  custom_mgf <- file.path(src_dir, "custom.mgf")
  writeLines("row ID,row m/z,row retention time\n1,100.1,1.0", custom_fea)
  writeLines("BEGIN IONS\nFEATURE_ID=1\nPEPMASS=100.1\nEND IONS", custom_mgf)

  change_params_small(
    fil_pat = "custom",
    fil_fea_raw = custom_fea,
    fil_spe_raw = custom_mgf,
    fil_sir_raw = NULL,
    cache_dir = tmp_cache
  )

  # Test both direct prepare_params() and targets-style explicit params_small /
  # params_advanced (where params_advanced on disk still has example_* defaults)
  par_small <- parse_yaml_params(
    def = "params/prepare_params.yaml",
    usr = "params/prepare_params.yaml"
  )
  par_adv <- parse_yaml_params(
    def = "params/prepare_params_advanced.yaml",
    usr = "params/prepare_params_advanced.yaml"
  )
  expect_identical(
    par_adv$files$spectral$raw,
    "data/source/example_spectra.mgf"
  )

  paths_targets <- prepare_params(
    params_small = par_small,
    params_advanced = par_adv
  )
  expect_true(all(file.exists(paths_targets)))
  expect_identical(
    yaml::read_yaml("params/user/annotate_spectra.yaml")$files$spectral$raw,
    "data/source/custom.mgf"
  )
  expect_identical(
    yaml::read_yaml("params/user/create_edges_spectra.yaml")$files$spectral$raw,
    "data/source/custom.mgf"
  )

  paths <- prepare_params()
  expect_true(all(file.exists(paths)))

  as_cfg <- yaml::read_yaml("params/user/annotate_spectra.yaml")
  ce_cfg <- yaml::read_yaml("params/user/create_edges_spectra.yaml")
  ft_cfg <- yaml::read_yaml("params/user/prepare_features_tables.yaml")
  sir_cfg <- yaml::read_yaml("params/user/prepare_annotations_sirius.yaml")
  adv_cfg <- yaml::read_yaml("params/prepare_params_advanced.yaml")

  expect_identical(as_cfg$files$spectral$raw, "data/source/custom.mgf")
  expect_identical(ce_cfg$files$spectral$raw, "data/source/custom.mgf")
  expect_identical(adv_cfg$files$spectral$raw, "data/source/custom.mgf")
  expect_identical(
    ft_cfg$files$features$raw,
    "data/source/custom_features.csv"
  )
  expect_identical(
    adv_cfg$files$features$raw,
    "data/source/custom_features.csv"
  )

  expect_false(grepl("example_spectra", as_cfg$files$spectral$raw))
  expect_false(grepl("example_spectra", ce_cfg$files$spectral$raw))
  expect_false(grepl("example_spectra", adv_cfg$files$spectral$raw))
  expect_false(grepl("example_features", ft_cfg$files$features$raw))

  expect_null(adv_cfg$files$annotations$raw$sirius)
  expect_null(sir_cfg$files$annotations$raw$sirius)
  expect_null(
    get_params(step = "prepare_annotations_sirius")$files$annotations$raw$sirius
  )

  expect_match(
    as_cfg$files$annotations$raw$spectral$spectral[[1L]],
    "custom_spectralMatches"
  )
  expect_match(
    ce_cfg$files$networks$spectral$edges$raw$spectral[[1L]],
    "custom_edgesSpectra"
  )
  expect_match(ft_cfg$files$features$prepared[[1L]], "custom_features")
})

test_that("get_params('prepare_params_advanced') reads prepare_params_advanced.yaml", {
  withr::local_dir(new = temp_test_dir("get_params_adv_user"))
  stage_installed_params()

  adv <- yaml::read_yaml("params/prepare_params_advanced.yaml")
  adv$options$spectral_fusion <- "noisy_or"
  yaml::write_yaml(adv, "params/prepare_params_advanced.yaml")

  loaded <- get_params(step = "prepare_params_advanced")
  expect_identical(loaded$options$spectral_fusion, "noisy_or")
})

test_that("prepare_params propagates options$rt_unit to prepare_features_tables", {
  home <- local_test_home()
  tmp_cache <- file.path(home, "cache")
  copy_backbone(cache_dir = tmp_cache)
  withr::local_dir(new = tmp_cache)
  if (!dir.exists("params")) {
    stage_installed_params()
  }

  adv <- get_params(step = "prepare_params_advanced")
  adv$options$rt_unit <- "seconds"
  paths <- prepare_params(params_advanced = adv)
  ft <- yaml::read_yaml(
    paths[grepl("prepare_features_tables", paths)][[1L]]
  )
  expect_identical(ft$options$rt_unit, "seconds")
})

test_that("prepare_params resolves custom gnps$id from prepare_params_advanced without breaking custom pattern", {
  home <- local_test_home()
  tmp_cache <- file.path(home, "cache")
  copy_backbone(cache_dir = tmp_cache)
  withr::local_dir(new = tmp_cache)
  if (!dir.exists("params")) {
    stage_installed_params()
  }

  small <- yaml::read_yaml("params/prepare_params.yaml")
  small$files$pattern <- "custom"
  yaml::write_yaml(small, "params/prepare_params.yaml")

  # Untouched example gnps$id should leave custom pattern intact
  paths_pat <- prepare_params()
  expect_match(
    yaml::read_yaml(
      paths_pat[grepl("weight_annotations", paths_pat)][[1L]]
    )$files$annotations$processed[[1L]],
    "custom_results"
  )

  # Custom gnps$id in prepare_params_advanced overrides output step paths
  adv <- get_params(step = "prepare_params_advanced")
  adv$gnps$id <- "abc999"
  paths_gnps <- prepare_params(params_advanced = adv)
  expect_match(
    yaml::read_yaml(
      paths_gnps[grepl("weight_annotations", paths_gnps)][[1L]]
    )$files$annotations$processed[[1L]],
    "abc999_results"
  )
})

test_that(".set_yaml_field and .prepare_params_resolve_ids handle NULL, list, and scalar edge values", {
  expect_identical(.set_yaml_field(NULL, "a", 1L), list(a = 1L))
  expect_identical(.set_yaml_field("bad", "a", NULL), list(a = NULL))

  params_in <- list(
    weight_annotations = list(
      files = list(
        metadata = list(prepared = NULL)
      )
    ),
    write_mztab = list(
      files = list(
        annotations = list(processed = list("data/processed/custom_a.tsv")),
        output = list(mztab = NULL)
      )
    )
  )
  out_list <- .prepare_params_resolve_ids(
    yamls_params = params_in,
    params_small = list(files = list(pattern = "custom"), gnps = list(id = "")),
    params_advanced = list(gnps = list(id = ""))
  )
  expect_null(out_list$weight_annotations$files$metadata$prepared)
  expect_identical(
    out_list$write_mztab$files$annotations$processed,
    list("data/processed/custom_a.tsv")
  )
  expect_null(out_list$write_mztab$files$output$mztab)

  params_in$write_mztab$files$output$mztab <- NA
  out_na <- .prepare_params_resolve_ids(
    yamls_params = params_in,
    params_small = list(files = list(pattern = "custom"), gnps = list(id = "")),
    params_advanced = list(gnps = list(id = ""))
  )
  expect_true(is.na(out_na$write_mztab$files$output$mztab))

  # Named character vectors and lists on resolve_preserve(), plus NULL edge cases
  params_edge <- list(
    write_mztab = list(
      files = list(
        annotations = list(
          processed = c(
            a = "data/example_ann1.tsv",
            b = "data/example_ann2.tsv"
          )
        ),
        output = list(
          mztab = list(
            x = "data/example_x.mztab",
            y = "data/example_y.mztab"
          )
        )
      )
    )
  )
  out_edge <- .prepare_params_resolve_ids(
    yamls_params = params_edge,
    params_small = list(files = list(pattern = "custom"), gnps = list(id = "")),
    params_advanced = list(gnps = list(id = ""))
  )
  expect_null(names(out_edge$write_mztab$files$annotations$processed))
  expect_identical(
    out_edge$write_mztab$files$annotations$processed,
    c("data/custom_ann1.tsv", "data/custom_ann2.tsv")
  )
  expect_identical(
    out_edge$write_mztab$files$output$mztab,
    list(x = "data/custom_x.mztab", y = "data/custom_y.mztab")
  )

  params_null_containers <- list(
    prepare_features_tables = list(files = NULL),
    write_mztab = list(files = list(annotations = NULL, output = NULL))
  )
  out_null_c <- .prepare_params_resolve_ids(
    yamls_params = params_null_containers,
    params_small = list(files = list(pattern = "custom"), gnps = list(id = "")),
    params_advanced = list(gnps = list(id = ""))
  )
  expect_null(out_null_c$write_mztab$files$annotations)
  expect_null(out_null_c$write_mztab$files$output)

  params_null_leaves <- list(
    write_mztab = list(
      files = list(
        annotations = list(processed = NULL),
        output = list(mztab = NULL)
      )
    )
  )
  out_null_l <- .prepare_params_resolve_ids(
    yamls_params = params_null_leaves,
    params_small = list(files = list(pattern = "custom"), gnps = list(id = "")),
    params_advanced = list(gnps = list(id = ""))
  )
  expect_null(out_null_l$write_mztab$files$annotations$processed)
  expect_null(out_null_l$write_mztab$files$output$mztab)
})

test_that(".prepare_params_extract_inputs and .prepare_params_update_advanced_yaml handle defaults and NULL spectral", {
  inp_default <- .prepare_params_extract_inputs(
    params_small = list(
      files = list(pattern = "p1", spectral = list(raw = "s.mgf")),
      ms = list(),
      names = list(),
      organisms = list(),
      tools = list(),
      gnps = list(),
      options = list()
    ),
    params_advanced = list(
      files = list(),
      ms = list(),
      names = list(),
      organisms = list(),
      tools = list(),
      gnps = list(),
      options = list()
    )
  )
  expect_identical(inp_default$opt_use_zod, FALSE)
  expect_null(inp_default$org_tax)

  inp_empty_tax <- .prepare_params_extract_inputs(
    params_small = list(
      files = list(
        pattern = "p1",
        spectral = list(raw = "s.mgf"),
        metadata = list(raw = "meta.tsv")
      ),
      ms = list(),
      names = list(),
      organisms = list(taxon = ""),
      tools = list(),
      gnps = list(),
      options = list()
    ),
    params_advanced = list(
      files = list(),
      ms = list(),
      names = list(),
      organisms = list(),
      tools = list(),
      gnps = list(),
      options = list(use_zodiac = TRUE)
    )
  )
  expect_null(inp_empty_tax$org_tax)
  expect_identical(inp_empty_tax$fil_met_raw, "meta.tsv")
  expect_identical(inp_empty_tax$opt_use_zod, TRUE)

  inp_set_tax <- .prepare_params_extract_inputs(
    params_small = list(
      files = list(
        pattern = "p1",
        spectral = list(raw = "s.mgf"),
        metadata = list(raw = "meta.tsv")
      ),
      ms = list(),
      names = list(),
      organisms = list(taxon = "Plantae"),
      tools = list(),
      gnps = list(),
      options = list()
    ),
    params_advanced = list(
      files = list(),
      ms = list(),
      names = list(),
      organisms = list(),
      tools = list(),
      gnps = list(),
      options = list()
    )
  )
  expect_identical(inp_set_tax$org_tax, "Plantae")
  expect_null(inp_set_tax$fil_met_raw)

  adv_updated <- .prepare_params_update_advanced_yaml(
    adv_yaml = list(files = list(pattern = "old", spectral = NULL)),
    params_small = list(
      files = list(pattern = "new_pat", spectral = list(raw = "new.mgf"))
    )
  )
  expect_identical(adv_updated$files$pattern, "new_pat")
  expect_identical(adv_updated$files$spectral$raw, "new.mgf")
})

test_that("prepare_params and parse_cli_params propagate high_evidence and MS2 sanitization settings", {
  adv <- yaml::read_yaml(
    system.file("params", "prepare_params_advanced.yaml", package = "tima")
  )
  expect_identical(adv$annotations$thresholds$high_evidence$initial, 0.7)
  expect_identical(adv$annotations$thresholds$high_evidence$rt_error_max, 0.5)
  expect_false(adv$annotations$thresholds$high_evidence$allow_ms1_only)
  expect_identical(adv$ms$thresholds$ms2$relative_intensity, 0.0001)
  expect_true(adv$ms$thresholds$ms2$adaptive_noise)
  expect_identical(adv$ms$thresholds$ms2$artifact_min_prevalence, 0.25)
  expect_false(adv$ms$thresholds$ms2$mask_recurring_artifacts)

  doc_wt <- paste(
    readLines(system.file(
      "scripts",
      "docopt",
      "weight_annotations.txt",
      package = "tima"
    )),
    collapse = "\n"
  )
  args_wt <- docopt::docopt(
    doc_wt,
    args = c(
      "--ann-thr-he-ini=0.68",
      "--ann-thr-he-rt=0.4",
      "--ann-thr-he-ms1=true",
      "--ann-thr-he-rt-cor=true"
    )
  )
  parsed_wt <- parse_cli_params(arguments = args_wt, parameters = adv)
  expect_equal(parsed_wt$annotations$thresholds$high_evidence$initial, 0.68)
  expect_equal(parsed_wt$annotations$thresholds$high_evidence$rt_error_max, 0.4)
  expect_true(parsed_wt$annotations$thresholds$high_evidence$allow_ms1_only)
  expect_true(
    parsed_wt$annotations$thresholds$high_evidence$rt_offset_correction
  )

  doc_as <- paste(
    readLines(system.file(
      "scripts",
      "docopt",
      "annotate_spectra.txt",
      package = "tima"
    )),
    collapse = "\n"
  )
  args_as <- docopt::docopt(
    doc_as,
    args = c(
      "--ms-thr-ms2-rel-int=0.02",
      "--ms-thr-ms2-ada-noi=false",
      "--ms-thr-ms2-art-pre=0.3",
      "--ms-thr-ms2-mas-art=true"
    )
  )
  parsed_as <- parse_cli_params(arguments = args_as, parameters = adv)
  expect_equal(parsed_as$ms$thresholds$ms2$relative_intensity, 0.02)
  expect_false(parsed_as$ms$thresholds$ms2$adaptive_noise)
  expect_equal(parsed_as$ms$thresholds$ms2$artifact_min_prevalence, 0.3)
  expect_true(parsed_as$ms$thresholds$ms2$mask_recurring_artifacts)
})

test_that("the parameters given to prepare_params() are those of the next run", {
  withr::local_dir(new = temp_test_dir("prepare_params_small"))
  stage_installed_params()
  small <- get_params(step = "prepare_params")
  small$files$pattern <- "my_job"
  small$ms$polarity <- "neg"
  small$organisms$taxon <- "Gentiana lutea"
  small$files$annotations$raw$sirius <- NULL
  invisible(prepare_params(params_small = small))
  written <- yaml::read_yaml(get_default_paths()$params$prepare_params)
  expect_identical(written$files$pattern, "my_job")
  expect_identical(written$ms$polarity, "neg")
  expect_identical(written$organisms$taxon, "Gentiana lutea")
  expect_null(get_params("prepare_params")$files$annotations$raw$sirius)
})
