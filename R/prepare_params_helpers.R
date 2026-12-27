#' @include create_dir.R
#' @include get_default_paths.R
#' @include get_params.R
#' @include replace_id.R
#' @noRd
.set_yaml_field <- function(lst, key, val) {
  if (!is.list(lst)) {
    lst <- list()
  }
  if (is.null(val)) {
    lst[key] <- list(NULL)
  } else {
    lst[[key]] <- val
  }
  lst
}

#' @noRd
.prepare_params_extract_inputs <- function(params_small, params_advanced) {
  adv <- .prepare_params_update_advanced_yaml(params_advanced, params_small)
  fil_ann_raw_spe_mzm <- adv$files$annotations$raw$spectral$mzmine
  org_tax <- params_small$organisms$taxon
  fil_met_raw <- params_small$files$metadata$raw
  if (!is.null(org_tax)) {
    if (org_tax == "") {
      org_tax <- NULL
    } else {
      fil_met_raw <- NULL
    }
  }

  list(
    adv = adv,
    small = params_small,
    fil_ann_raw_spe_mzm = fil_ann_raw_spe_mzm,
    fil_met_raw = fil_met_raw,
    org_tax = org_tax,
    ms_clu = unique(as.character(adv$ms$clusters)),
    ms_sol = unique(as.character(adv$ms$solvents)),
    opt_rt_unit = adv$options$rt_unit %||% "auto",
    opt_spe_fus = adv$options$spectral_fusion %||% "mean",
    opt_use_zod = adv$options$use_zodiac %||% FALSE
  )
}

#' @noRd
.prepare_params_update_advanced_yaml <- function(adv_yaml, params_small) {
  adv_yaml$files$pattern <- params_small$files$pattern
  adv_yaml$files$features$raw <- params_small$files$features$raw
  adv_yaml$files$metadata <- .set_yaml_field(
    adv_yaml$files$metadata,
    "raw",
    params_small$files$metadata$raw
  )
  adv_yaml$files$spectral$raw <- params_small$files$spectral$raw
  adv_yaml$files$mztab <- .set_yaml_field(
    adv_yaml$files$mztab,
    "raw",
    params_small$files$mztab$raw
  )
  if (!is.null(params_small$files$annotations$raw$spectral)) {
    adv_yaml$files$annotations$raw$spectral <- .set_yaml_field(
      adv_yaml$files$annotations$raw$spectral,
      "mzmine",
      params_small$files$annotations$raw$spectral$mzmine
    )
  }
  adv_yaml$files$annotations$raw <- .set_yaml_field(
    adv_yaml$files$annotations$raw,
    "sirius",
    params_small$files$annotations$raw$sirius
  )
  adv_yaml$ms$polarity <- params_small$ms$polarity
  adv_yaml$organisms <- .set_yaml_field(
    adv_yaml$organisms,
    "taxon",
    params_small$organisms$taxon
  )
  adv_yaml$options$high_evidence <- params_small$options$high_evidence
  adv_yaml$options$summarize <- params_small$options$summarize
  adv_yaml
}

#' @noRd
.set_merged_sop_structure_paths <- function(step_cfg, adv_structures) {
  step_cfg$files$libraries$sop$merged$structures$stereo <-
    adv_structures$stereo
  step_cfg$files$libraries$sop$merged$structures$metadata <-
    adv_structures$metadata
  step_cfg$files$libraries$sop$merged$structures$taxonomies$cla <-
    adv_structures$taxonomies$cla
  step_cfg$files$libraries$sop$merged$structures$taxonomies$npc <-
    adv_structures$taxonomies$npc
  step_cfg
}

#' @noRd
.prepare_params_apply_step_overrides <- function(yamls_params, cfg) {
  yamls_params$prepare_params <- .prepare_params_update_advanced_yaml(
    yamls_params$prepare_params,
    cfg$small
  )
  yamls_params$prepare_params_advanced <- .prepare_params_update_advanced_yaml(
    yamls_params$prepare_params_advanced,
    cfg$small
  )
  cfg$adv <- .prepare_params_update_advanced_yaml(cfg$adv, cfg$small)
  cfg$fil_ann_raw_spe_mzm <- cfg$adv$files$annotations$raw$spectral$mzmine
  cfg$opt_rt_unit <- cfg$adv$options$rt_unit %||% "auto"

  adv_str <- cfg$adv$files$libraries$sop$merged$structures
  ms_pol <- cfg$small$ms$polarity

  yamls_params <- .apply_ms_and_network_overrides(yamls_params, cfg, ms_pol)
  yamls_params <- .apply_annotation_prep_overrides(
    yamls_params,
    cfg,
    adv_str
  )
  yamls_params <- .apply_library_and_taxa_overrides(yamls_params, cfg)
  .apply_weighting_and_mztab_overrides(yamls_params, cfg)
}

#' @noRd
.apply_ms_and_network_overrides <- function(yamls_params, cfg, ms_pol) {
  adv <- cfg$adv

  am <- yamls_params$annotate_masses
  am$files$annotations$prepared$structural <-
    adv$files$annotations$prepared$structural
  am$files$features$prepared <- adv$files$features$prepared
  am$files$libraries$sop$merged$keys <- adv$files$libraries$sop$merged$keys
  am <- .set_merged_sop_structure_paths(
    am,
    adv$files$libraries$sop$merged$structures
  )
  am$files$networks$spectral$edges$raw$ms1 <-
    adv$files$networks$spectral$edges$raw$ms1
  # An emptied list means none: `NULL` would bring the defaults back
  am$ms$adducts$neg <- as.character(adv$ms$adducts$neg)
  am$ms$adducts$pos <- as.character(adv$ms$adducts$pos)
  am$ms$clusters <- cfg$ms_clu
  am$ms$solvents <- cfg$ms_sol
  am$ms$neutral_losses <- as.character(adv$ms$neutral_losses)
  am$ms$polarity <- ms_pol
  am$ms$tolerances$mass$ppm$ms1 <- adv$ms$tolerances$mass$ppm$ms1
  am$ms$tolerances$mass$dalton$ms1 <- adv$ms$tolerances$mass$dalton$ms1
  am$ms$tolerances$rt$adducts <- adv$ms$tolerances$rt$adducts
  am$ms$tolerances$correlation$p_value <- adv$ms$tolerances$correlation$p_value
  am$names$source <- adv$names$source
  am$names$target <- adv$names$target
  am$options$force <- adv$options$force
  yamls_params$annotate_masses <- am

  as_cfg <- yamls_params$annotate_spectra
  as_cfg$annotations$ms2approx <- adv$annotations$ms2approx
  as_cfg$files$annotations$raw$spectral$spectral <-
    adv$files$annotations$raw$spectral$spectral
  as_cfg$files$libraries$spectral$neg <- adv$files$libraries$spectral$neg
  as_cfg$files$libraries$spectral$pos <- adv$files$libraries$spectral$pos
  as_cfg$files$spectral$raw <- adv$files$spectral$raw
  as_cfg$ms$thresholds$ms2$intensity <- adv$ms$thresholds$ms2$intensity
  as_cfg$ms$thresholds$ms2$relative_intensity <-
    adv$ms$thresholds$ms2$relative_intensity
  as_cfg$ms$thresholds$ms2$adaptive_noise <-
    adv$ms$thresholds$ms2$adaptive_noise
  as_cfg$ms$thresholds$ms2$min_fragments <- adv$ms$thresholds$ms2$min_fragments
  as_cfg$ms$thresholds$ms2$artifact_min_prevalence <-
    adv$ms$thresholds$ms2$artifact_min_prevalence
  as_cfg$ms$thresholds$ms2$mask_recurring_artifacts <-
    adv$ms$thresholds$ms2$mask_recurring_artifacts
  as_cfg$ms$polarity <- ms_pol
  as_cfg$ms$tolerances$mass$ppm$ms2 <- adv$ms$tolerances$mass$ppm$ms2
  as_cfg$ms$tolerances$mass$dalton$ms2 <- adv$ms$tolerances$mass$dalton$ms2
  as_cfg$similarities$methods$annotations <- adv$similarities$methods$annotations
  as_cfg$similarities$thresholds$annotations <-
    adv$similarities$thresholds$annotations
  yamls_params$annotate_spectra <- as_cfg

  yamls_params$create_components$files$networks$spectral$edges$prepared <-
    adv$files$networks$spectral$edges$prepared
  yamls_params$create_components$files$networks$spectral$components$raw <-
    adv$files$networks$spectral$components$raw

  ce <- yamls_params$create_edges_spectra
  ce$files$networks$spectral$edges$raw$spectral <-
    adv$files$networks$spectral$edges$raw$spectral
  ce$files$spectral$raw <- adv$files$spectral$raw
  ce$ms$thresholds$ms2$intensity <- adv$ms$thresholds$ms2$intensity
  ce$ms$thresholds$ms2$relative_intensity <-
    adv$ms$thresholds$ms2$relative_intensity
  ce$ms$thresholds$ms2$adaptive_noise <-
    adv$ms$thresholds$ms2$adaptive_noise
  ce$ms$thresholds$ms2$min_fragments <- adv$ms$thresholds$ms2$min_fragments
  ce$ms$thresholds$ms2$artifact_min_prevalence <-
    adv$ms$thresholds$ms2$artifact_min_prevalence
  ce$ms$thresholds$ms2$mask_recurring_artifacts <-
    adv$ms$thresholds$ms2$mask_recurring_artifacts
  ce$ms$tolerances$mass$ppm$ms2 <- adv$ms$tolerances$mass$ppm$ms2
  ce$ms$tolerances$mass$dalton$ms2 <- adv$ms$tolerances$mass$dalton$ms2
  ce$names$source <- adv$names$source
  ce$names$target <- adv$names$target
  ce$similarities$methods$edges <- adv$similarities$methods$edges
  ce$similarities$thresholds$edges <- adv$similarities$thresholds$edges
  ce$similarities$thresholds$matched_peaks <-
    adv$similarities$thresholds$matched_peaks
  yamls_params$create_edges_spectra <- ce

  fa <- yamls_params$filter_annotations
  fa$files$annotations$filtered <- adv$files$annotations$filtered
  fa$files$annotations$prepared$structural <-
    adv$files$annotations$prepared$structural
  fa$files$features$prepared <- adv$files$features$prepared
  fa$files$libraries$temporal$prepared <- adv$files$libraries$temporal$prepared
  fa$ms$tolerances$rt$library <- adv$ms$tolerances$rt$library
  yamls_params$filter_annotations <- fa

  yamls_params
}

#' @noRd
.apply_annotation_prep_overrides <- function(yamls_params, cfg, adv_str) {
  adv <- cfg$adv
  small <- cfg$small

  gnp <- yamls_params$prepare_annotations_gnps
  gnp$files$annotations$raw$spectral$gnps <-
    adv$files$annotations$raw$spectral$gnps
  gnp$files$annotations$prepared$structural$gnps <-
    adv$files$annotations$prepared$structural$gnps
  yamls_params$prepare_annotations_gnps <- .set_merged_sop_structure_paths(
    gnp,
    adv_str
  )

  mzm <- yamls_params$prepare_annotations_mzmine
  mzm$files$annotations$raw$spectral <- .set_yaml_field(
    mzm$files$annotations$raw$spectral,
    "mzmine",
    cfg$fil_ann_raw_spe_mzm
  )
  mzm$files$annotations$prepared$structural$mzmine <-
    adv$files$annotations$prepared$structural$mzmine
  yamls_params$prepare_annotations_mzmine <- .set_merged_sop_structure_paths(
    mzm,
    adv_str
  )

  mzt <- yamls_params$prepare_annotations_mztab
  mzt$files$mztab <- .set_yaml_field(
    mzt$files$mztab,
    "raw",
    small$files$mztab$raw
  )
  mzt$files$annotations$prepared$structural$mztab <-
    adv$files$annotations$prepared$structural$mztab
  yamls_params$prepare_annotations_mztab <- .set_merged_sop_structure_paths(
    mzt,
    adv_str
  )

  sir <- yamls_params$prepare_annotations_sirius
  sir$files$annotations$raw <- .set_yaml_field(
    sir$files$annotations$raw,
    "sirius",
    small$files$annotations$raw$sirius
  )
  sir$files$annotations$prepared$canopus <-
    adv$files$annotations$prepared$canopus
  sir$files$annotations$prepared$formula <-
    adv$files$annotations$prepared$formula
  sir$files$annotations$prepared$structural$sirius <-
    adv$files$annotations$prepared$structural$sirius
  sir <- .set_merged_sop_structure_paths(sir, adv_str)
  sir$tools$sirius$version <- adv$tools$sirius$version
  sir$tools$sirius$max_analog_abs_mz_error <-
    adv$tools$sirius$max_analog_abs_mz_error
  yamls_params$prepare_annotations_sirius <- sir

  spe <- yamls_params$prepare_annotations_spectra
  spe$files$annotations$raw$spectral$spectral <-
    adv$files$annotations$raw$spectral$spectral
  spe$files$annotations$prepared$structural$spectral <-
    adv$files$annotations$prepared$structural$spectral
  yamls_params$prepare_annotations_spectra <- .set_merged_sop_structure_paths(
    spe,
    adv_str
  )

  yamls_params$prepare_features_components$files$networks$spectral$components$raw <-
    adv$files$networks$spectral$components$raw
  yamls_params$prepare_features_components$files$networks$spectral$components$prepared <-
    adv$files$networks$spectral$components$prepared

  fe <- yamls_params$prepare_features_edges
  fe$files$networks$spectral$edges$raw$ms1 <-
    adv$files$networks$spectral$edges$raw$ms1
  fe$files$networks$spectral$edges$raw$spectral <-
    adv$files$networks$spectral$edges$raw$spectral
  fe$files$networks$spectral$edges$prepared <-
    adv$files$networks$spectral$edges$prepared
  fe$names$source <- adv$names$source
  fe$names$target <- adv$names$target
  yamls_params$prepare_features_edges <- fe

  ft <- yamls_params$prepare_features_tables
  ft$annotations$candidates$samples <- adv$annotations$candidates$samples
  ft$files$features$raw <- small$files$features$raw
  ft$files$features$prepared <- adv$files$features$prepared
  ft$names$adduct <- adv$names$adduct
  ft$names$features <- adv$names$features
  ft$names$precursor <- adv$names$precursor
  ft$names$rt$features <- adv$names$rt$features
  ft$options$rt_unit <- cfg$opt_rt_unit
  yamls_params$prepare_features_tables <- ft

  yamls_params
}

#' @noRd
.apply_library_and_taxa_overrides <- function(yamls_params, cfg) {
  adv <- cfg$adv

  rt <- yamls_params$prepare_libraries_rt
  rt$files$libraries$sop$prepared$rt <- adv$files$libraries$sop$prepared$rt
  rt$files$libraries$temporal <- adv$files$libraries$temporal
  rt$names$compound_name <- adv$names$compound_name
  rt$names$inchikey <- adv$names$inchikey
  rt$names$mgf$inchikey <- adv$names$mgf$inchikey
  rt$names$mgf$name <- adv$names$mgf$name
  rt$names$mgf$retention_time <- adv$names$mgf$retention_time
  rt$names$mgf$smiles <- adv$names$mgf$smiles
  rt$names$rt$library <- adv$names$rt$library
  rt$names$smiles <- adv$names$smiles
  rt$units$rt <- adv$units$rt
  yamls_params$prepare_libraries_rt <- rt

  yamls_params$prepare_libraries_sop_bigg$files$libraries$sop$prepared$bigg <-
    adv$files$libraries$sop$prepared$bigg

  for (src_name in c("closed", "ecmdb", "hmdb", "pubchemlite", "lotus")) {
    step_key <- paste0("prepare_libraries_sop_", src_name)
    yamls_params[[step_key]]$files$libraries$sop$raw[[src_name]] <-
      adv$files$libraries$sop$raw[[src_name]]
    yamls_params[[step_key]]$files$libraries$sop$prepared[[src_name]] <-
      adv$files$libraries$sop$prepared[[src_name]]
  }

  sm <- yamls_params$prepare_libraries_sop_merged
  sm$files$libraries$sop$prepared <- adv$files$libraries$sop$prepared
  sm$files$libraries$sop$merged <- adv$files$libraries$sop$merged
  sm$organisms$filter <- adv$organisms$filter
  yamls_params$prepare_libraries_sop_merged <- sm

  ls <- yamls_params$prepare_libraries_spectra
  ls$files$libraries$spectral$raw <- adv$files$libraries$spectral$raw
  ls$ms$thresholds$ms2$min_fragments <- adv$ms$thresholds$ms2$min_fragments
  ls$names$libraries <- adv$names$libraries
  ls$names$mgf <- adv$names$mgf
  ls$names$mgf$retention_time <- NULL
  yamls_params$prepare_libraries_spectra <- ls

  tx <- yamls_params$prepare_taxa
  tx$files$features$prepared <- adv$files$features$prepared
  tx$files$metadata <- .set_yaml_field(
    tx$files$metadata,
    "raw",
    cfg$fil_met_raw
  )
  tx$files$metadata$prepared <- adv$files$metadata$prepared
  tx$files$libraries$sop$merged$organisms$taxonomies$ott <-
    adv$files$libraries$sop$merged$organisms$taxonomies$ott
  tx$names$extension <- adv$names$extension
  tx$names$filename <- adv$names$filename
  tx$names$taxon <- adv$names$taxon
  tx$organisms <- .set_yaml_field(
    tx$organisms,
    "taxon",
    cfg$org_tax
  )
  yamls_params$prepare_taxa <- tx

  yamls_params
}

#' @noRd
.apply_weighting_and_mztab_overrides <- function(yamls_params, cfg) {
  adv <- cfg$adv
  small <- cfg$small

  wa <- yamls_params$weight_annotations
  wa$annotations$candidates$best_percentile <-
    adv$annotations$candidates$best_percentile
  wa$annotations$candidates$final <- adv$annotations$candidates$final
  wa$annotations$candidates$neighbors <- adv$annotations$candidates$neighbors
  wa$annotations$ms1only <- adv$annotations$ms1only
  wa$annotations$thresholds <- adv$annotations$thresholds
  wa$files$pattern <- small$files$pattern
  wa$files$annotations$filtered <- adv$files$annotations$filtered
  wa$files$annotations$prepared$canopus <- adv$files$annotations$prepared$canopus
  wa$files$annotations$prepared$formula <- adv$files$annotations$prepared$formula
  wa$files$annotations$processed <- adv$files$annotations$processed
  wa$files$libraries$sop$merged$keys <- adv$files$libraries$sop$merged$keys
  wa$files$libraries$sop$merged$organisms$taxonomies$ott <-
    adv$files$libraries$sop$merged$organisms$taxonomies$ott
  wa$files$libraries$sop$merged$structures$stereo <-
    adv$files$libraries$sop$merged$structures$stereo
  wa$files$networks$spectral$components$prepared <-
    adv$files$networks$spectral$components$prepared
  wa$files$networks$spectral$edges$prepared <-
    adv$files$networks$spectral$edges$prepared
  wa$files$metadata$prepared <- adv$files$metadata$prepared
  wa$weights <- adv$weights
  wa$options$compounds_names <- adv$options$compounds_names
  wa$options$force <- adv$options$force
  wa$options$high_evidence <- small$options$high_evidence
  wa$options$remove_ties <- adv$options$remove_ties
  wa$options$spectral_fusion <- cfg$opt_spe_fus
  wa$options$summarize <- small$options$summarize
  wa$options$use_zodiac <- cfg$opt_use_zod
  yamls_params$weight_annotations <- wa

  yamls_params$write_mztab$files$mztab <- .set_yaml_field(
    yamls_params$write_mztab$files$mztab,
    "raw",
    small$files$mztab$raw
  )
  yamls_params$write_mztab$ms <- .set_yaml_field(
    yamls_params$write_mztab$ms,
    "polarity",
    small$ms$polarity
  )
  yamls_params$write_mztab$files$annotations$processed <-
    wa$files$annotations$processed
  yamls_params$write_mztab$files$output$mztab <- paste0(
    sub(
      "\\.[ct]sv(\\.gz)?$",
      "",
      wa$files$annotations$processed[[1L]],
      ignore.case = TRUE
    ),
    ".mztab"
  )

  yamls_params
}

#' @noRd
.prepare_params_resolve_ids <- function(
  yamls_params,
  params_small = NULL,
  params_advanced = NULL
) {
  prep_params_for_id <- params_small %||% get_params(step = "prepare_params")
  adv_params_for_id <- params_advanced %||%
    get_params(step = "prepare_params_advanced")
  user_filename_for_id <- prep_params_for_id$files$pattern
  user_gnps_for_id <- prep_params_for_id$gnps$id %||%
    adv_params_for_id$gnps$id
  example_gnps_for_id <- get_default_paths()$gnps$example
  replace_id_cached <- function(x, replace = replace_id) {
    replace(
      x = x,
      user_filename = user_filename_for_id,
      user_gnps = user_gnps_for_id,
      example_gnps = example_gnps_for_id
    )
  }

  id_targets <- list(
    c("annotate_masses", "files", "annotations", "prepared", "structural"),
    c("annotate_masses", "files", "features", "prepared"),
    c("annotate_masses", "files", "networks", "spectral", "edges", "raw"),
    c(
      "annotate_spectra",
      "files",
      "annotations",
      "raw",
      "spectral",
      "spectral"
    ),
    c(
      "create_edges_spectra",
      "files",
      "networks",
      "spectral",
      "edges",
      "raw"
    ),
    c(
      "create_components",
      "files",
      "networks",
      "spectral",
      "edges",
      "prepared"
    ),
    c(
      "create_components",
      "files",
      "networks",
      "spectral",
      "components",
      "raw"
    ),
    c("filter_annotations", "files", "annotations", "filtered"),
    c(
      "filter_annotations",
      "files",
      "annotations",
      "prepared",
      "structural",
      "gnps"
    ),
    c(
      "filter_annotations",
      "files",
      "annotations",
      "prepared",
      "structural",
      "ms1"
    ),
    c(
      "filter_annotations",
      "files",
      "annotations",
      "prepared",
      "structural",
      "mzmine"
    ),
    c(
      "filter_annotations",
      "files",
      "annotations",
      "prepared",
      "structural",
      "mztab"
    ),
    c(
      "filter_annotations",
      "files",
      "annotations",
      "prepared",
      "structural",
      "sirius"
    ),
    c(
      "filter_annotations",
      "files",
      "annotations",
      "prepared",
      "structural",
      "spectral"
    ),
    c("filter_annotations", "files", "features", "prepared"),
    c("prepare_features_tables", "files", "features", "prepared"),
    c(
      "prepare_features_components",
      "files",
      "networks",
      "spectral",
      "components",
      "raw"
    ),
    c(
      "prepare_features_components",
      "files",
      "networks",
      "spectral",
      "components",
      "prepared"
    ),
    c(
      "prepare_features_edges",
      "files",
      "networks",
      "spectral",
      "edges",
      "raw",
      "ms1"
    ),
    c(
      "prepare_features_edges",
      "files",
      "networks",
      "spectral",
      "edges",
      "raw",
      "spectral"
    ),
    c(
      "prepare_features_edges",
      "files",
      "networks",
      "spectral",
      "edges",
      "prepared"
    ),
    c(
      "prepare_annotations_gnps",
      "files",
      "annotations",
      "prepared",
      "structural",
      "gnps"
    ),
    c(
      "prepare_annotations_mzmine",
      "files",
      "annotations",
      "prepared",
      "structural",
      "mzmine"
    ),
    c(
      "prepare_annotations_mztab",
      "files",
      "annotations",
      "prepared",
      "structural",
      "mztab"
    ),
    c(
      "prepare_annotations_sirius",
      "files",
      "annotations",
      "prepared",
      "canopus"
    ),
    c(
      "prepare_annotations_sirius",
      "files",
      "annotations",
      "prepared",
      "formula"
    ),
    c(
      "prepare_annotations_sirius",
      "files",
      "annotations",
      "prepared",
      "structural"
    ),
    c(
      "prepare_annotations_spectra",
      "files",
      "annotations",
      "raw",
      "spectral",
      "spectral"
    ),
    c(
      "prepare_annotations_spectra",
      "files",
      "annotations",
      "prepared",
      "structural"
    ),
    c("prepare_taxa", "files", "features", "prepared"),
    c("prepare_taxa", "files", "metadata", "prepared"),
    c("weight_annotations", "files", "annotations", "filtered"),
    c("weight_annotations", "files", "annotations", "prepared", "canopus"),
    c("weight_annotations", "files", "annotations", "prepared", "formula"),
    c("weight_annotations", "files", "annotations", "processed"),
    c("weight_annotations", "files", "features", "prepared"),
    c(
      "weight_annotations",
      "files",
      "networks",
      "spectral",
      "components",
      "prepared"
    ),
    c(
      "weight_annotations",
      "files",
      "networks",
      "spectral",
      "edges",
      "prepared"
    ),
    c("weight_annotations", "files", "metadata", "prepared")
  )

  apply_at <- function(lst, path) {
    if (length(path) == 1L) {
      if (is.null(lst[[path]])) {
        return(lst)
      }
      lst[[path]] <- lapply(lst[[path]], replace_id_cached)
      return(lst)
    }
    if (is.null(lst[[path[[1L]]]])) {
      return(lst)
    }
    lst[[path[[1L]]]] <- apply_at(lst[[path[[1L]]]], path[-1L])
    lst
  }

  res <- Reduce(apply_at, id_targets, init = yamls_params)
  gnps_results <- .pluck_path(
    res,
    c("prepare_annotations_gnps", "files", "annotations", "raw", "spectral")
  )$gnps
  if (!is.null(gnps_results)) {
    res$prepare_annotations_gnps$files$annotations$raw$spectral$gnps <-
      replace_id_cached(gnps_results, replace = replace_gnps_table_id)
  }

  resolve_preserve <- function(val) {
    if (is.null(val)) {
      return(NULL)
    }
    if (is.character(val)) {
      return(vapply(val, replace_id_cached, character(1L), USE.NAMES = FALSE))
    }
    if (is.list(val)) {
      return(lapply(val, replace_id_cached))
    }
    val
  }
  if (is.list(res$write_mztab$files$annotations)) {
    res$write_mztab$files$annotations$processed <- resolve_preserve(
      res$write_mztab$files$annotations$processed
    )
  }
  if (is.list(res$write_mztab$files$output)) {
    res$write_mztab$files$output$mztab <- resolve_preserve(
      res$write_mztab$files$output$mztab
    )
  }

  res
}

#' @noRd
.prepare_params_export_yamls <- function(yamls_params, yaml_data, step) {
  yaml_export <- yaml_data$yaml_files |>
    gsub(pattern = "default", replacement = "user", fixed = TRUE)
  names(yaml_export) <- yaml_data$yaml_names

  if (!is.na(step)) {
    yamls_params <- yamls_params[grepl(
      pattern = paste0(step[[1L]], "$"),
      x = names(yamls_params),
      perl = TRUE
    )]
    yaml_export <- yaml_export[grepl(
      pattern = paste0(step[[1L]], "\\."),
      x = yaml_export,
      perl = TRUE
    )]
  }

  create_dir(export = yaml_export[[1L]])
  for (idx in seq_along(yaml_export)) {
    yaml::write_yaml(x = yamls_params[[idx]], file = yaml_export[[idx]])
  }
  yaml_export
}
