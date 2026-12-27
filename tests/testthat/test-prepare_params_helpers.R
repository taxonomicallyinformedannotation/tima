# Test Suite: prepare_params_helpers ----
# Direct tests for the internal list transforms of R/prepare_params_helpers.R
# that are otherwise only exercised through prepare_params().

ppp_cfg <- function(small = create_fixture_params_small()) {
  .prepare_params_extract_inputs(small, create_fixture_params_advanced())
}

ppp_structures <- list(
  stereo = "str_stereo.tsv",
  metadata = "str_metadata.tsv",
  taxonomies = list(cla = "str_cla.tsv", npc = "str_npc.tsv")
)

## .prepare_params_extract_inputs ----

test_that(".prepare_params_extract_inputs drops the metadata path for a taxon", {
  cfg <- ppp_cfg()
  expect_identical(cfg$org_tax, "Gentiana lutea")
  expect_null(cfg$fil_met_raw)
  expect_identical(
    cfg$adv,
    .prepare_params_update_advanced_yaml(
      create_fixture_params_advanced(),
      create_fixture_params_small()
    )
  )
  expect_identical(cfg$small, create_fixture_params_small())
  expect_identical(cfg$ms_clu, create_fixture_params_advanced()$ms$clusters)
  expect_identical(cfg$ms_sol, c("H2O", "C2H3N"))
  # Defaults when the advanced params do not set them
  expect_identical(cfg$opt_spe_fus, "mean")
  expect_false(cfg$opt_use_zod)
  # mzmine path falls back to the advanced params (absent in both here)
  expect_null(cfg$fil_ann_raw_spe_mzm)
})

test_that(".prepare_params_extract_inputs keeps the metadata path without a taxon", {
  small <- create_fixture_params_small()
  small$organisms$taxon <- ""
  cfg <- ppp_cfg(small)
  expect_null(cfg$org_tax)
  expect_identical(cfg$fil_met_raw, "metadata_raw_TESTID.tsv")

  small$organisms$taxon <- NULL
  cfg_null <- ppp_cfg(small)
  expect_null(cfg_null$org_tax)
  expect_identical(cfg_null$fil_met_raw, "metadata_raw_TESTID.tsv")
})

test_that(".prepare_params_extract_inputs errors on an NA taxon", {
  small <- create_fixture_params_small()
  small$organisms$taxon <- NA_character_
  # Current behaviour: `if (org_tax == "")` gets NA and errors.
  expect_error(ppp_cfg(small), "missing value where TRUE/FALSE needed")
})

test_that(".prepare_params_extract_inputs resolves the mzmine path and options", {
  small <- create_fixture_params_small()
  adv <- create_fixture_params_advanced()
  adv$files$annotations$raw$spectral$mzmine <- "adv_mzmine.csv"
  adv$options$spectral_fusion <- "noisy_or"
  adv$options$use_zodiac <- TRUE
  adv$ms$clusters <- c("NaCl", "NaCl", "ClK")
  adv$ms$solvents <- NULL

  cfg <- .prepare_params_extract_inputs(small, adv)
  expect_identical(cfg$fil_ann_raw_spe_mzm, "adv_mzmine.csv")
  expect_identical(cfg$opt_spe_fus, "noisy_or")
  expect_true(cfg$opt_use_zod)
  expect_identical(cfg$ms_clu, c("NaCl", "ClK"))
  expect_identical(cfg$ms_sol, character(0L))

  small$files$annotations$raw$spectral$mzmine <- "small_mzmine.csv"
  expect_identical(
    .prepare_params_extract_inputs(small, adv)$fil_ann_raw_spe_mzm,
    "small_mzmine.csv"
  )
})

## .prepare_params_update_advanced_yaml ----

test_that(".prepare_params_update_advanced_yaml copies the small params", {
  adv <- create_fixture_params_advanced()
  small <- create_fixture_params_small(id = "NEW")
  small$ms$polarity <- "neg"
  out <- .prepare_params_update_advanced_yaml(adv, small)
  expect_identical(out$files$pattern, "{id}")
  expect_identical(out$files$features$raw, "features_raw_NEW.tsv")
  expect_identical(out$files$metadata$raw, "metadata_raw_NEW.tsv")
  expect_identical(out$files$spectral$raw, "spectral_raw_NEW.mgf")
  expect_identical(out$files$annotations$raw$sirius, "sirius_raw_NEW")
  expect_identical(out$ms$polarity, "neg")
  expect_identical(out$organisms$taxon, "Gentiana lutea")
  expect_true(out$options$high_evidence)
  expect_false(out$options$summarize)
  # Untouched fields stay
  expect_identical(out$ms$neutral_losses, "H2O")
  expect_identical(
    out$files$features$prepared,
    adv$files$features$prepared
  )
})

test_that(".prepare_params_update_advanced_yaml clears optional keys via .set_yaml_field", {
  adv <- create_fixture_params_advanced()
  adv$files$annotations$raw$spectral$mzmine <- "adv_mzmine.csv"
  adv$files$mztab$raw <- "adv.mztab"
  small <- create_fixture_params_small()
  out <- .prepare_params_update_advanced_yaml(adv, small)
  expect_null(out$files$mztab$raw)
  expect_identical(
    out$files$annotations$raw$spectral$mzmine,
    "adv_mzmine.csv"
  )
  expect_true("gnps" %in% names(out$files$annotations$raw$spectral))

  small$files$annotations$raw$spectral <- list(mzmine = NULL)
  out_cleared <- .prepare_params_update_advanced_yaml(adv, small)
  expect_null(out_cleared$files$annotations$raw$spectral$mzmine)

  empty <- .prepare_params_update_advanced_yaml(list(), list())
  expect_identical(length(unlist(empty)), 0L)
})

## .set_merged_sop_structure_paths ----

test_that(".set_merged_sop_structure_paths sets the four structure paths", {
  out <- .set_merged_sop_structure_paths(
    list(other = 1L, files = list(keep = "x")),
    ppp_structures
  )
  merged <- out$files$libraries$sop$merged$structures
  expect_identical(merged$stereo, "str_stereo.tsv")
  expect_identical(merged$metadata, "str_metadata.tsv")
  expect_identical(merged$taxonomies$cla, "str_cla.tsv")
  expect_identical(merged$taxonomies$npc, "str_npc.tsv")
  expect_identical(out$other, 1L)
  expect_identical(out$files$keep, "x")

  # NULL structures leave no structure path behind
  none <- .set_merged_sop_structure_paths(list(), NULL)
  expect_null(none$files$libraries$sop$merged$structures$stereo)
  expect_identical(length(unlist(none)), 0L)
})

## .apply_ms_and_network_overrides ----

test_that(".apply_ms_and_network_overrides sets polarity, adducts and tolerances", {
  cfg <- ppp_cfg()
  out <- .apply_ms_and_network_overrides(
    create_fixture_yamls_params()$yamls_params,
    cfg,
    "neg"
  )
  am <- out$annotate_masses
  expect_identical(am$ms$polarity, "neg")
  expect_identical(am$ms$adducts$pos, "[M+H]+")
  expect_identical(am$ms$adducts$neg, "[M-H]-")
  # Clusters and solvents come from cfg, not from the step defaults
  expect_identical(am$ms$clusters, cfg$ms_clu)
  expect_identical(am$ms$solvents, cfg$ms_sol)
  # An emptied list removes the entries instead of restoring the defaults
  cfg$adv$ms$neutral_losses <- NULL
  cfg$adv$ms$adducts$neg <- NULL
  emptied <- .apply_ms_and_network_overrides(
    create_fixture_yamls_params()$yamls_params,
    cfg,
    "neg"
  )$annotate_masses
  expect_identical(emptied$ms$neutral_losses, character(0L))
  expect_identical(emptied$ms$adducts$neg, character(0L))
  expect_identical(am$ms$tolerances$mass$ppm$ms1, 5)
  expect_identical(am$names$source, "feature_source")
  expect_true(am$options$force)
  expect_identical(
    am$files$libraries$sop$merged$keys,
    "keys_TESTID.tsv"
  )

  expect_identical(out$annotate_spectra$ms$polarity, "neg")
  expect_identical(out$annotate_spectra$ms$tolerances$mass$ppm$ms2, 10)
  expect_identical(
    out$annotate_spectra$files$libraries$spectral$pos,
    "lib_pos_TESTID.mgf"
  )
  expect_true(out$annotate_spectra$annotations$ms2approx)
  expect_identical(out$create_edges_spectra$names$target, "feature_target")
  expect_identical(
    out$filter_annotations$files$annotations$filtered,
    "annotations_filtered_TESTID.tsv"
  )
  # The weighting step is not this helper's job
  expect_identical(
    out$weight_annotations,
    create_fixture_yamls_params()$yamls_params$weight_annotations
  )
})

## .apply_annotation_prep_overrides ----

test_that(".apply_annotation_prep_overrides sets annotation and feature paths", {
  small <- create_fixture_params_small()
  small$files$mztab$raw <- "run.mztab"
  cfg <- ppp_cfg(small)
  cfg$adv$names$adduct <- "ion"
  out <- .apply_annotation_prep_overrides(list(), cfg, ppp_structures)

  for (step in c(
    "prepare_annotations_gnps",
    "prepare_annotations_mzmine",
    "prepare_annotations_mztab",
    "prepare_annotations_sirius",
    "prepare_annotations_spectra"
  )) {
    expect_identical(
      out[[step]]$files$libraries$sop$merged$structures$stereo,
      "str_stereo.tsv"
    )
  }
  expect_identical(
    out$prepare_annotations_gnps$files$annotations$raw$spectral$gnps,
    "gnps_raw_TESTID.mgf"
  )
  expect_identical(out$prepare_annotations_mztab$files$mztab$raw, "run.mztab")
  expect_identical(
    out$prepare_annotations_sirius$files$annotations$raw$sirius,
    "sirius_raw_TESTID"
  )
  expect_identical(
    out$prepare_annotations_sirius$files$annotations$prepared$canopus,
    "canopus_pre_TESTID.tsv"
  )
  expect_identical(
    out$prepare_features_tables$files$features$raw,
    "features_raw_TESTID.tsv"
  )
  expect_identical(
    out$prepare_features_tables$annotations$candidates$samples,
    3L
  )
  expect_identical(
    out$prepare_features_tables$names$adduct,
    "ion"
  )
  expect_identical(out$prepare_features_edges$names$source, "feature_source")
  # No mzmine path anywhere: the key is absent
  expect_null(
    out$prepare_annotations_mzmine$files$annotations$raw$spectral$mzmine
  )
})

## .apply_library_and_taxa_overrides ----

test_that(".apply_library_and_taxa_overrides sets library and taxa paths", {
  adv <- create_fixture_params_advanced()
  adv$files$libraries$sop$raw <- list(lotus = "lotus_raw.csv", hmdb = "h.zip")
  adv$files$libraries$sop$prepared <- list(lotus = "lotus_pre.tsv")
  adv$names$mgf <- list(inchikey = "INCHIKEY", retention_time = "RTINSECONDS")
  cfg <- .prepare_params_extract_inputs(create_fixture_params_small(), adv)

  out <- .apply_library_and_taxa_overrides(list(), cfg)
  expect_identical(
    out$prepare_libraries_sop_lotus$files$libraries$sop$raw$lotus,
    "lotus_raw.csv"
  )
  expect_identical(
    out$prepare_libraries_sop_lotus$files$libraries$sop$prepared$lotus,
    "lotus_pre.tsv"
  )
  expect_identical(
    out$prepare_libraries_sop_hmdb$files$libraries$sop$raw$hmdb,
    "h.zip"
  )
  expect_identical(
    out$prepare_libraries_sop_merged$files$libraries$sop$merged$keys,
    "keys_TESTID.tsv"
  )
  # The spectral library step drops the MGF retention-time name, the RT
  # library step keeps it
  expect_identical(
    out$prepare_libraries_spectra$names$mgf,
    list(inchikey = "INCHIKEY")
  )
  expect_identical(
    out$prepare_libraries_rt$names$mgf$retention_time,
    "RTINSECONDS"
  )

  tx <- out$prepare_taxa
  expect_identical(tx$organisms$taxon, "Gentiana lutea")
  expect_null(tx$files$metadata$raw)
  expect_identical(
    tx$files$metadata$prepared,
    list(tsv = "metadata_pre_TESTID.tsv")
  )
})

test_that(".apply_library_and_taxa_overrides uses metadata without a taxon", {
  small <- create_fixture_params_small()
  small$organisms$taxon <- ""
  out <- .apply_library_and_taxa_overrides(list(), ppp_cfg(small))
  expect_null(out$prepare_taxa$organisms$taxon)
  expect_identical(
    out$prepare_taxa$files$metadata$raw,
    "metadata_raw_TESTID.tsv"
  )
})

## .apply_weighting_and_mztab_overrides ----

test_that(".apply_weighting_and_mztab_overrides sets weights and the mzTab path", {
  out <- .apply_weighting_and_mztab_overrides(
    create_fixture_yamls_params()$yamls_params,
    ppp_cfg()
  )
  wa <- out$weight_annotations
  expect_identical(wa$annotations$candidates$final, 5L)
  expect_identical(wa$files$pattern, "{id}")
  expect_identical(wa$options$spectral_fusion, "mean")
  expect_false(wa$options$use_zodiac)
  expect_true(wa$options$high_evidence)
  expect_false(wa$options$remove_ties)
  expect_identical(out$write_mztab$ms$polarity, "pos")
  expect_identical(
    out$write_mztab$files$annotations$processed,
    "annotations_processed_TESTID.tsv"
  )
  expect_identical(
    out$write_mztab$files$output$mztab,
    "annotations_processed_TESTID.mztab"
  )
})

test_that(".apply_weighting_and_mztab_overrides rewrites compressed outputs", {
  adv <- create_fixture_params_advanced()
  for (ext in c("tsv.gz", "CSV", "csv.gz")) {
    adv$files$annotations$processed <- paste0("out/processed.", ext)
    cfg <- .prepare_params_extract_inputs(create_fixture_params_small(), adv)
    out <- .apply_weighting_and_mztab_overrides(list(), cfg)
    expect_identical(out$write_mztab$files$output$mztab, "out/processed.mztab")
  }
  # Another extension stays: the name must differ from that of the table
  adv$files$annotations$processed <- "out/processed.parquet"
  cfg <- .prepare_params_extract_inputs(create_fixture_params_small(), adv)
  expect_identical(
    .apply_weighting_and_mztab_overrides(
      list(),
      cfg
    )$write_mztab$files$output$mztab,
    "out/processed.parquet.mztab"
  )
})

## .prepare_params_apply_step_overrides ----

test_that(".prepare_params_apply_step_overrides chains every override", {
  cfg <- ppp_cfg()
  out <- .prepare_params_apply_step_overrides(
    create_fixture_yamls_params()$yamls_params,
    cfg
  )
  expect_identical(out$prepare_params_advanced$ms$polarity, "pos")
  expect_identical(
    out$prepare_params_advanced$organisms$taxon,
    "Gentiana lutea"
  )
  expect_identical(out$annotate_masses$ms$polarity, "pos")
  expect_identical(out$annotate_spectra$ms$polarity, "pos")
  expect_identical(out$prepare_taxa$organisms$taxon, "Gentiana lutea")
  expect_identical(out$weight_annotations$options$spectral_fusion, "mean")
  expect_identical(
    out$write_mztab$files$output$mztab,
    "annotations_processed_TESTID.mztab"
  )
  expect_true(
    all(
      c(
        "prepare_annotations_gnps",
        "prepare_libraries_sop_merged",
        "prepare_features_tables",
        "create_edges_spectra"
      ) %in%
        names(out)
    )
  )
  # A step missing from the input whose override values are all NULL in the
  # params (no lotus paths in the fixture) is not created
  expect_false("prepare_libraries_sop_lotus" %in% names(out))
})

## .prepare_params_resolve_ids ----

test_that(".prepare_params_resolve_ids replaces the file-name prefix", {
  local_mocked_bindings(
    get_params = function(step) {
      list(files = list(pattern = "MYRUN"), gnps = list(id = NULL))
    }
  )
  yamls <- list(
    annotate_masses = list(
      files = list(
        features = list(
          prepared = list(tsv = "data/interim/features/example_features.tsv")
        )
      )
    ),
    weight_annotations = list(
      files = list(
        annotations = list(
          processed = c(
            "data/processed/example_results.tsv",
            "other_results.tsv"
          )
        )
      )
    ),
    untouched = list(path = "data/example_x.tsv")
  )
  out <- .prepare_params_resolve_ids(yamls)
  expect_identical(
    out$annotate_masses$files$features$prepared,
    list(tsv = "data/interim/features/MYRUN_features.tsv")
  )
  # Current behaviour: a character vector leaf comes back as a list
  expect_identical(
    out$weight_annotations$files$annotations$processed,
    list("data/processed/MYRUN_results.tsv", "MYRUN_results.tsv")
  )
  expect_identical(out$untouched, list(path = "data/example_x.tsv"))
})

test_that(".prepare_params_resolve_ids prefers the GNPS id", {
  local_mocked_bindings(
    get_params = function(step) {
      list(files = list(pattern = "MYRUN"), gnps = list(id = "abc123"))
    }
  )
  yamls <- list(
    prepare_taxa = list(
      files = list(metadata = list(prepared = list(tsv = "x/old_meta.tsv")))
    )
  )
  out <- .prepare_params_resolve_ids(yamls)
  expect_identical(
    out$prepare_taxa$files$metadata$prepared,
    list(tsv = "x/abc123_meta.tsv")
  )
})

test_that(".prepare_params_resolve_ids keeps the GNPS results of the user", {
  resolved <- function(path, id = NULL) {
    .prepare_params_resolve_ids(
      list(
        prepare_annotations_gnps = list(
          files = list(
            annotations = list(raw = list(spectral = list(gnps = path)))
          )
        )
      ),
      params_small = list(
        files = list(pattern = "MYRUN"),
        gnps = list(id = id)
      ),
      params_advanced = list()
    )$prepare_annotations_gnps$files$annotations$raw$spectral$gnps
  }
  own <- c(
    "data/source/gnps.tsv",
    "data/source/DB_result.tsv",
    "data/source/DB_gnps.tsv",
    "data/interim/annotations/METABOLOMICS-SNETS-V2_view.tsv"
  )
  expect_identical(vapply(own, resolved, "", USE.NAMES = FALSE), own)
  # Written by `get_gnps_tables()`
  expect_identical(
    resolved("data/interim/annotations/example_gnps.tsv", id = "abc123"),
    "data/interim/annotations/abc123_gnps.tsv"
  )
})

test_that(".prepare_params_resolve_ids leaves missing targets absent", {
  local_mocked_bindings(
    get_params = function(step) {
      list(files = list(pattern = "MYRUN"), gnps = list(id = NULL))
    }
  )
  out <- .prepare_params_resolve_ids(list())
  expect_identical(out, list())
})

## .prepare_params_export_yamls ----

ppp_yaml_data <- function(dir) {
  list(
    yaml_files = file.path(
      dir,
      "default",
      c("prepare_taxa.yaml", "weight_annotations.yaml")
    ),
    yaml_names = c("prepare_taxa", "weight_annotations")
  )
}

test_that(".prepare_params_export_yamls writes every step for NA", {
  dir <- temp_test_dir("ppp_export_all")
  yamls <- list(
    prepare_taxa = list(organisms = list(taxon = "Gentiana lutea")),
    weight_annotations = list(options = list(summarize = FALSE))
  )
  out <- .prepare_params_export_yamls(yamls, ppp_yaml_data(dir), NA)
  expect_identical(
    unname(out),
    file.path(dir, "user", c("prepare_taxa.yaml", "weight_annotations.yaml"))
  )
  expect_identical(names(out), c("prepare_taxa", "weight_annotations"))
  expect_true(all(file.exists(out)))
  expect_identical(yaml::read_yaml(out[[1L]]), yamls$prepare_taxa)
  expect_identical(yaml::read_yaml(out[[2L]]), yamls$weight_annotations)
})

test_that(".prepare_params_export_yamls writes only the requested step", {
  dir <- temp_test_dir("ppp_export_step")
  yamls <- list(
    prepare_taxa = list(organisms = list(taxon = "Gentiana lutea")),
    weight_annotations = list(options = list(summarize = FALSE))
  )
  out <- .prepare_params_export_yamls(
    yamls,
    ppp_yaml_data(dir),
    "weight_annotations"
  )
  expect_identical(names(out), "weight_annotations")
  expect_identical(yaml::read_yaml(out[[1L]]), yamls$weight_annotations)
  expect_false(file.exists(file.path(dir, "user", "prepare_taxa.yaml")))

  # Current behaviour: the step is a regex suffix, so "taxa" selects
  # "prepare_taxa"
  partial <- .prepare_params_export_yamls(yamls, ppp_yaml_data(dir), "taxa")
  expect_identical(names(partial), "prepare_taxa")

  # A step that matches nothing fails on the first export path
  expect_error(
    .prepare_params_export_yamls(yamls, ppp_yaml_data(dir), "no_such_step"),
    "subscript out of bounds"
  )
})

test_that(".prepare_params_export_yamls replaces every 'default' in the path", {
  dir <- temp_test_dir("ppp_export_paths")
  data <- ppp_yaml_data(file.path(dir, "my_defaults"))
  out <- .prepare_params_export_yamls(
    list(prepare_taxa = list(a = 1L), weight_annotations = list(b = 2L)),
    data,
    NA
  )
  # Current behaviour: the replacement is not limited to the last directory;
  # any "default" in the absolute path (here "my_defaults") is rewritten
  expect_identical(
    unname(out[[1L]]),
    file.path(dir, "my_users", "user", "prepare_taxa.yaml")
  )
})

test_that(".prepare_params_export_yamls pairs steps and files by position", {
  dir <- temp_test_dir("ppp_export_order")
  yamls <- list(
    weight_annotations = list(options = list(summarize = FALSE)),
    prepare_taxa = list(organisms = list(taxon = "Gentiana lutea"))
  )
  out <- .prepare_params_export_yamls(yamls, ppp_yaml_data(dir), NA)
  # Current behaviour: with step = NA the i-th params list goes to the i-th
  # file whatever the names, so a different order writes the wrong content.
  expect_identical(
    yaml::read_yaml(out[["prepare_taxa"]]),
    yamls$weight_annotations
  )
})

test_that(".apply_annotation_prep_overrides propagates names.adduct", {
  cfg <- ppp_cfg()
  cfg$adv$names$adduct <- "my_adduct_col"
  yamls <- list(
    prepare_annotations_gnps = list(
      files = list(
        annotations = list(
          raw = list(spectral = list()),
          prepared = list(structural = list())
        )
      ),
      annotations = list(candidates = list())
    ),
    prepare_annotations_sirius = list(
      files = list(
        annotations = list(raw = list(), prepared = list(structural = list()))
      ),
      tools = list(sirius = list())
    ),
    prepare_annotations_spectra = list(
      files = list(
        annotations = list(
          raw = list(spectral = list()),
          prepared = list(structural = list())
        )
      )
    ),
    prepare_features_components = list(
      files = list(networks = list(spectral = list(components = list())))
    ),
    prepare_features_edges = list(
      files = list(
        networks = list(spectral = list(edges = list(raw = list())))
      ),
      names = list()
    ),
    prepare_features_tables = list(
      annotations = list(candidates = list()),
      files = list(features = list()),
      names = list(rt = list()),
      options = list()
    )
  )
  out <- .apply_annotation_prep_overrides(yamls, cfg, ppp_structures)
  expect_identical(out$prepare_features_tables$names$adduct, "my_adduct_col")
})
