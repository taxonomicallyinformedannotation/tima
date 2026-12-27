targets_section_features <- function() {
  list(
    tar_target(
      name = fea_edg_spe,
      command = {
        create_edges_spectra(
          input = input_spectra,
          output = par_cre_edg_spe$files$networks$spectral$edges$raw$spectral,
          name_source = par_cre_edg_spe$names$source,
          name_target = par_cre_edg_spe$names$target,
          method = par_cre_edg_spe$similarities$methods$edges,
          threshold = par_cre_edg_spe$similarities$thresholds$edges,
          matched_peaks = par_cre_edg_spe$similarities$thresholds$matched_peaks,
          ppm = par_cre_edg_spe$ms$tolerances$mass$ppm$ms2,
          dalton = par_cre_edg_spe$ms$tolerances$mass$dalton$ms2,
          cutoff = par_cre_edg_spe$ms$thresholds$ms2$intensity,
          min_fragments = par_cre_edg_spe$ms$thresholds$ms2$min_fragments,
          relative_intensity = par_cre_edg_spe$ms$thresholds$ms2$relative_intensity,
          adaptive_noise = par_cre_edg_spe$ms$thresholds$ms2$adaptive_noise,
          artifact_min_prevalence = par_cre_edg_spe$ms$thresholds$ms2$artifact_min_prevalence,
          mask_recurring_artifacts = par_cre_edg_spe$ms$thresholds$ms2$mask_recurring_artifacts
        )
      },
      format = "file",
      garbage_collection = TRUE
    ),
    tar_target(
      name = fea_com,
      command = {
        create_components(
          input = fea_edg_pre,
          output = par_cre_com$files$networks$spectral$components$raw
        )
      },
      format = "file"
    ),
    tar_target(
      name = fea_edg_pre,
      command = {
        prepare_features_edges(
          input = c(ms1 = ann_ms1_pre_edg, spectral = fea_edg_spe),
          output = par_pre_fea_edg$files$networks$spectral$edges$prepared,
          name_source = par_pre_fea_edg$names$source,
          name_target = par_pre_fea_edg$names$target
        )
      },
      format = "file"
    ),
    tar_target(
      name = fea_com_pre,
      command = {
        prepare_features_components(
          input = fea_com,
          output = par_pre_fea_com$files$networks$spectral$components$prepared
        )
      },
      format = "file"
    ),
    tar_target(
      name = fea_pre,
      command = {
        prepare_features_tables(
          features = input_features,
          output = par_pre_fea_tab$files$features$prepared,
          candidates = par_pre_fea_tab$annotations$candidates$samples,
          name_adduct = par_pre_fea_tab$names$adduct,
          name_features = par_pre_fea_tab$names$features,
          name_rt = par_pre_fea_tab$names$rt$features,
          name_mz = par_pre_fea_tab$names$precursor,
          rt_unit = par_pre_fea_tab$options$rt_unit %||% "auto"
        )
      },
      format = "file"
    )
  )
}
