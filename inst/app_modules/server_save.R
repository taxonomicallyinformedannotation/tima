# Shiny server input staging and YAML parameter persistence

.save_stage_uploads <- function(input, default_paths) {
  paths_data_source <- default_paths$data$source$path
  paths_data_interim_annotations <-
    default_paths$data$interim$annotations$path
  .create_dir(paths_data_source)

  fil_fea_raw <- .stage_single_upload(input$fil_fea_raw, paths_data_source)
  fil_spe_raw <- .stage_single_upload(input$fil_spe_raw, paths_data_source)
  fil_met_raw <- .stage_single_upload(input$fil_met_raw, paths_data_source)
  fil_mzm_raw <- .stage_single_upload(
    input$fil_ann_raw_mzm,
    paths_data_interim_annotations
  )
  fil_mzt_raw <- .stage_single_upload(input$fil_mzt_raw, paths_data_source)
  fil_sir_raw <- .stage_single_upload(
    input$fil_ann_raw_sir,
    paths_data_interim_annotations
  )

  if (
    !is.null(fil_mzt_raw) &&
      (is.null(fil_fea_raw) || is.null(fil_spe_raw) || is.null(fil_met_raw))
  ) {
    mztab_plan <- .plan_mztab_app_outputs(
      mztab_path = fil_mzt_raw,
      data_source_path = paths_data_source,
      features_path = fil_fea_raw,
      spectra_path = fil_spe_raw,
      metadata_path = fil_met_raw
    )
    fil_fea_raw <- mztab_plan$resolved$features
    fil_spe_raw <- mztab_plan$resolved$spectra
    fil_met_raw <- mztab_plan$resolved$metadata

    if (mztab_plan$needs_read) {
      .log_trace("Deriving source files from the mzTab ...")
      mztab_outputs <- tima::read_mztab(
        input = fil_mzt_raw,
        output_features = mztab_plan$write$features %||%
          tempfile(fileext = ".tsv"),
        output_spectra = mztab_plan$write$spectra,
        output_metadata = mztab_plan$write$metadata,
        # Names the unit, so that `rt_unit` does not apply to it
        name_rt = "retention_time_in_minutes"
      )
      fil_fea_raw <- fil_fea_raw %||% mztab_outputs$features
      fil_spe_raw <- fil_spe_raw %||% mztab_outputs$spectra
      fil_met_raw <- fil_met_raw %||% mztab_outputs$metadata
    }
  }

  gnps_job_id <- .empty_to_null(input$gnps_id)
  if (!is.null(gnps_job_id) && is.null(fil_met_raw)) {
    fil_met_raw <- file.path(
      paths_data_source,
      paste0(gnps_job_id, "_metadata.tsv")
    )
  }

  list(
    fil_pat = input$fil_pat,
    fil_fea_raw = fil_fea_raw,
    fil_spe_raw = fil_spe_raw,
    fil_met_raw = fil_met_raw,
    fil_mzm_raw = fil_mzm_raw,
    fil_mzt_raw = fil_mzt_raw,
    fil_sir_raw = fil_sir_raw,
    lib_tmp_exp_csv = .stage_multi_upload(
      upload_df = input$lib_tmp_exp_csv,
      dest_dir = file.path(paths_data_source, "libraries", "temporal", "exp")
    ),
    lib_tmp_is_csv = .stage_multi_upload(
      upload_df = input$lib_tmp_is_csv,
      dest_dir = file.path(paths_data_source, "libraries", "temporal", "is")
    ),
    gnps_job_id = gnps_job_id,
    org_tax = .empty_to_null(input$org_tax),
    hig_evi = input$high_evidence,
    ms_pol = input$ms_pol,
    summarize = input$summarize
  )
}

.save_write_small_yaml <- function(yamls_params, default_paths, staged) {
  .log_trace("... Small")
  # Inputs not given are written as null: a missing key means the shipped example
  yaml_small <- yamls_params[["prepare_params"]]
  yaml_small$files$pattern <- staged$fil_pat
  yaml_small$files$features$raw <- staged$fil_fea_raw
  yaml_small$files$metadata["raw"] <- list(staged$fil_met_raw)
  yaml_small$files$annotations$raw$spectral["mzmine"] <- list(
    staged$fil_mzm_raw
  )
  yaml_small$files$mztab["raw"] <- list(staged$fil_mzt_raw)
  yaml_small$files$annotations$raw["sirius"] <- list(staged$fil_sir_raw)
  yaml_small$files$spectral$raw <- staged$fil_spe_raw
  yaml_small$ms$polarity <- staged$ms_pol
  yaml_small$organisms["taxon"] <- list(staged$org_tax)
  yaml_small$options$high_evidence <- staged$hig_evi
  yaml_small$options$summarize <- staged$summarize
  .create_dir("params")
  yaml::write_yaml(x = yaml_small, file = default_paths$params$prepare_params)
}

.save_write_advanced_yaml <- function(
  input,
  yamls_params,
  default_paths,
  staged
) {
  par_small <- .get_params(step = "prepare_params")
  replace_path <- function(x, replace = .replace_id) {
    replace(
      x = x,
      user_filename = par_small$files$pattern,
      user_gnps = staged$gnps_job_id,
      example_gnps = default_paths$gnps$example
    )
  }
  paths_data_source <- default_paths$data$source$path

  .log_trace("... Advanced")
  ya <- yamls_params[["prepare_params_advanced"]]
  ya$annotations$candidates$final <- input$ann_can_fin
  ya$annotations$candidates$neighbors <- input$ann_can_nei
  ya$annotations$candidates$samples <- input$ann_can_sam
  ya$annotations$candidates$best_percentile <- input$ann_can_bes
  ya$annotations$ms1only <- input$ann_ms1only
  ya$annotations$ms2approx <- input$ann_ms2_app
  ya$annotations$thresholds$consistency <- input$ann_thr_con
  ya$annotations$thresholds$ms1$biological <- input$ann_thr_ms1_bio
  ya$annotations$thresholds$ms1$chemical <- input$ann_thr_ms1_che
  ya$annotations$thresholds$ms1$condition <- input$ann_thr_ms1_con

  ya$files$pattern <- staged$fil_pat
  ya$files$annotations$raw$spectral$gnps <- replace_path(
    ya$files$annotations$raw$spectral$gnps,
    replace = .replace_gnps_table_id
  )
  ya$files$annotations$raw$spectral["mzmine"] <- list(staged$fil_mzm_raw)
  ya$files$annotations$raw$spectral$spectral <- replace_path(
    ya$files$annotations$raw$spectral$spectral
  )
  ya$files$mztab["raw"] <- list(staged$fil_mzt_raw)
  ya$files$annotations$raw["sirius"] <- list(staged$fil_sir_raw)
  ya$files$annotations$prepared$canopus <- replace_path(
    ya$files$annotations$prepared$canopus
  )
  ya$files$annotations$prepared$formula <- replace_path(
    ya$files$annotations$prepared$formula
  )
  for (nm in c("gnps", "ms1", "sirius", "spectral")) {
    ya$files$annotations$prepared$structural[[nm]] <- replace_path(
      ya$files$annotations$prepared$structural[[nm]]
    )
  }
  ya$files$annotations$filtered <- replace_path(ya$files$annotations$filtered)
  ya$files$features$raw <- staged$fil_fea_raw
  ya$files$features$prepared <- replace_path(ya$files$features$prepared)
  lib_spe_mgf <- .stage_multi_upload(
    upload_df = input$lib_spe_mgf,
    dest_dir = file.path(paths_data_source, "libraries", "spectra", "exp")
  )
  if (!is.null(lib_spe_mgf)) {
    ya$files$libraries$spectral$raw <- lib_spe_mgf
    # Spectra without retention time are ignored by `prepare_libraries_rt()`
    ya$files$libraries$temporal$exp$mgf[[staged$ms_pol]] <- lib_spe_mgf
  }
  ya$files$libraries$temporal$exp$csv <- staged$lib_tmp_exp_csv
  ya$files$libraries$temporal$is$csv <- staged$lib_tmp_is_csv
  ya$files$networks$spectral$edges$raw$ms1 <- replace_path(
    ya$files$networks$spectral$edges$raw$ms1
  )
  ya$files$networks$spectral$edges$raw$spectral <- replace_path(
    ya$files$networks$spectral$edges$raw$spectral
  )
  ya$files$networks$spectral$edges$prepared <- replace_path(
    ya$files$networks$spectral$edges$prepared
  )
  ya$files$networks$spectral$components$raw <- replace_path(
    ya$files$networks$spectral$components$raw
  )
  ya$files$networks$spectral$components$prepared <- replace_path(
    ya$files$networks$spectral$components$prepared
  )
  ya$files$metadata["raw"] <- list(staged$fil_met_raw)
  ya$files$metadata$prepared <- replace_path(ya$files$metadata$prepared)
  ya$files$spectral$raw <- staged$fil_spe_raw

  ya$gnps["id"] <- list(staged$gnps_job_id)
  ya$gnps$workflow <- input$gnps_workflow
  ya$ms$adducts$neg <- unique(as.character(input$ms_add_neg))
  ya$ms$adducts$pos <- unique(as.character(input$ms_add_pos))
  ya$ms$clusters <- unique(as.character(input$ms_clu))
  ya$ms$solvents <- unique(as.character(input$ms_sol))
  ya$ms$neutral_losses <- unique(as.character(input$ms_neu))
  ya$ms$polarity <- staged$ms_pol
  ya$ms$thresholds$ms2$intensity <- input$ms_thr_ms2_int
  ya$ms$thresholds$ms2$min_fragments <- input$ms_thr_ms2_min_fragments
  ya$ms$tolerances$mass$ppm$ms1 <- input$ms_tol_mas_ppm_ms1
  ya$ms$tolerances$mass$ppm$ms2 <- input$ms_tol_mas_ppm_ms2
  ya$ms$tolerances$mass$dalton$ms1 <- input$ms_tol_mas_dal_ms1
  ya$ms$tolerances$mass$dalton$ms2 <- input$ms_tol_mas_dal_ms2
  ya$ms$tolerances$rt$adducts <- input$ms_tol_rt_add
  ya$ms$tolerances$rt$library <- if (isTRUE(input$ms_tol_rt_lib > 0)) {
    input$ms_tol_rt_lib
  } else {
    Inf
  }

  ya$names$adduct <- input$names_adduct
  ya$names$compound_name <- input$names_compound_name
  ya$names$extension <- input$names_extension
  ya$names$features <- input$names_features
  ya$names$filename <- input$names_filename
  ya$names$inchikey <- input$names_inchikey
  ya$names$libraries <- input$names_libraries
  mgf_map <- c(
    adduct = "names_mgf_ad",
    collision_energy = "names_mgf_ce",
    compound_id = "names_mgf_ci",
    inchi = "names_mgf_in",
    inchi_no_stereo = "names_mgf_io",
    inchikey = "names_mgf_ik",
    inchikey_connectivity_layer = "names_mgf_il",
    name = "names_mgf_na",
    polarity = "names_mgf_po",
    retention_time = "names_mgf_rt",
    smiles = "names_mgf_sm",
    smiles_no_stereo = "names_mgf_sn",
    spectrum_id = "names_mgf_si",
    splash = "names_mgf_sp",
    synonyms = "names_mgf_sy"
  )
  for (nm in names(mgf_map)) {
    ya$names$mgf[[nm]] <- input[[mgf_map[[nm]]]]
  }
  ya$names$precursor <- input$names_precursor
  ya$names$rt$features <- input$names_rt
  ya$names$rt$library <- input$names_rt_2
  ya$names$smiles <- input$names_smiles
  ya$names$source <- input$names_source
  ya$names$target <- input$names_target
  ya$names$taxon <- input$names_taxon

  ya$organisms$filter$mode <- input$org_fil_mod
  ya$organisms$filter$level <- input$org_fil_lev
  ya$organisms$filter$value <- input$org_fil_val
  ya$organisms["taxon"] <- list(staged$org_tax)
  ya$similarities$methods$annotations <- input$sim_met_ann
  ya$similarities$methods$edges <- input$sim_met_edg
  ya$similarities$thresholds$annotations <- input$sim_thr_ann
  ya$similarities$thresholds$edges <- input$sim_thr_edg
  ya$similarities$thresholds$matched_peaks <- input$sim_thr_mat
  ya$tools$sirius$version <- input$too_sir_ver
  ya$tools$sirius$max_analog_abs_mz_error <- input$too_sir_max_analog_abs_mz_error
  ya$units$rt <- input$uni_rt

  ya$weights$global$biological <- input$wei_glo_bio
  ya$weights$global$chemical <- input$wei_glo_che
  ya$weights$global$spectral <- input$wei_glo_spe
  bio_ranks <- c(
    "domain",
    "kingdom",
    "phylum",
    "class",
    "order",
    "infraorder",
    "family",
    "subfamily",
    "tribe",
    "subtribe",
    "genus",
    "subgenus",
    "species",
    "subspecies",
    "variety",
    "biota"
  )
  for (i in seq_along(bio_ranks)) {
    ya$weights$biological[[bio_ranks[[i]]]] <- input[[sprintf(
      "wei_bio_%02d",
      i
    )]]
  }
  che_cla_map <- c(
    kingdom = "wei_che_11",
    superclass = "wei_che_12",
    class = "wei_che_13",
    parent = "wei_che_14"
  )
  for (nm in names(che_cla_map)) {
    ya$weights$chemical$cla[[nm]] <- input[[che_cla_map[[nm]]]]
  }
  che_npc_map <- c(
    pathway = "wei_che_21",
    superclass = "wei_che_22",
    class = "wei_che_23"
  )
  for (nm in names(che_npc_map)) {
    ya$weights$chemical$npc[[nm]] <- input[[che_npc_map[[nm]]]]
  }

  ya$options$compounds_names <- input$compounds_names
  ya$options$high_evidence <- staged$hig_evi
  ya$options$force <- input$force
  ya$options$remove_ties <- input$remove_ties
  ya$options$rt_unit <- input$rt_unit %||% "auto"
  ya$options$summarize <- staged$summarize
  yaml::write_yaml(
    x = ya,
    file = default_paths$params$prepare_params_advanced
  )
}

.save_input <- function(input) {
  default_paths <- .get_default_paths()
  yamls_params <- .load_yaml_files()$yamls_params
  staged <- .save_stage_uploads(input = input, default_paths = default_paths)
  .log_trace("Changing parameters ...")
  .save_write_small_yaml(
    yamls_params = yamls_params,
    default_paths = default_paths,
    staged = staged
  )
  .save_write_advanced_yaml(
    input = input,
    yamls_params = yamls_params,
    default_paths = default_paths,
    staged = staged
  )
}
