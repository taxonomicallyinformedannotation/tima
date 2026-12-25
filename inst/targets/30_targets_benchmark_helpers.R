# Helper constructors and runtime builders for benchmark targets

.benchmark_prepare_spectra_files <- function(
  benchmark_converted,
  benchmark_path_mgf_pos,
  benchmark_path_mgf_neg,
  libraries
) {
  .ik_short <- function(x) sub("-.*", "", x)
  fingerprint <- getFromNamespace("benchmark_fingerprint_spectra", "tima")
  library_fingerprints <- unique(unlist(lapply(libraries, function(library) {
    fingerprint(import_spectra(library, sanitize = FALSE)@backend@peaksData)
  })))
  sp <- import_spectra(benchmark_converted, sanitize = FALSE)
  sp@backend@spectraData$precursorMz <- as.numeric(
    sp@backend@spectraData$precursor_mz
  )
  getFromNamespace("log_trace", "tima")("Imported")
  getFromNamespace("log_trace", "tima")("Cleaned")
  df_meta <- tidytable::tidytable(
    adduct = sp$adduct,
    inchikey = sp$inchikey,
    fragments = lengths(sp@backend@peaksData) / 2,
    in_library = fingerprint(sp@backend@peaksData) %in% library_fingerprints,
    precursorMz = sp$precursorMz,
    smiles = sp$smiles,
    ccmslib = sp$spectrum_id,
    charge = sp$precursorCharge,
    name = sp$name
  ) |>
    tidytable::mutate(
      tidytable::across(
        .cols = tidyselect::where(is.character),
        .fns = function(x) tidytable::na_if(x, "")
      )
    )
  getFromNamespace("log_trace", "tima")("Framed")
  df_clean <- df_meta |>
    tidytable::filter(
      !is.na(inchikey),
      # The same acquisition deposited in a reference library is not a query
      !in_library,
      fragments >= 5,
      fragments <= 250,
      !grepl(pattern = "ReSpect", x = name, fixed = TRUE),
      !grepl(pattern = "Spectral Match to", x = name, fixed = TRUE),
      !grepl(pattern = "putative", x = name, fixed = TRUE)
    ) |>
    tidytable::select(-name, -in_library) |>
    tidytable::mutate(mass = precursorMz) |>
    tidytable::separate(col = mass, sep = "\\.", into = c("a", "b")) |>
    tidytable::filter(!is.na(b)) |>
    tidytable::filter(nchar(as.character(as.numeric(b))) > 1L) |>
    tidytable::select(-a, -b) |>
    tidytable::mutate(inchikey_connectivity_layer = .ik_short(inchikey)) |>
    tidytable::distinct(
      inchikey_connectivity_layer,
      adduct,
      .keep_all = TRUE
    ) |>
    tidytable::mutate(mz = precursorMz)

  extract_benchmark_spectra <- function(x, mode) {
    getFromNamespace("extract_spectra", "tima")(x) |>
      tidytable::mutate(acquisitionNum = tidytable::row_number()) |>
      tidytable::mutate(
        ccmslib = spectrum_id,
        spectrum_id = acquisitionNum
      ) |>
      tidytable::mutate(
        precursorCharge = if (mode == "pos") 1L else -1L,
        MS_LEVEL = 2L
      ) |>
      tidytable::select(
        acquisitionNum,
        precursorCharge,
        precursorMz,
        MS_LEVEL,
        name,
        smiles,
        inchi,
        inchikey,
        reference_adduct = adduct,
        ccmslib,
        spectrum_id,
        mz,
        intensity
      ) |>
      data.frame()
  }
  select_benchmark_columns <- function(x) {
    x |>
      tidytable::select(
        # Named so that no step reads it as the adduct of the feature
        reference_adduct,
        inchikey,
        smiles,
        ccmslib,
        charge = precursorCharge,
        mz = precursorMz,
        feature_id = spectrum_id
      ) |>
      tidytable::mutate(inchikey_connectivity_layer = .ik_short(inchikey)) |>
      data.frame()
  }

  sp_pos <- sp[
    sp$spectrum_id %in%
      tidytable::filter(df_clean, grepl("]+", adduct, fixed = TRUE))$ccmslib
  ]
  sp_neg <- sp[
    sp$spectrum_id %in%
      tidytable::filter(df_clean, grepl("]-", adduct, fixed = TRUE))$ccmslib
  ]
  spectra_harmonized_pos <- extract_benchmark_spectra(sp_pos, mode = "pos")
  spectra_harmonized_neg <- extract_benchmark_spectra(sp_neg, mode = "neg")
  df_clean_pos <- select_benchmark_columns(spectra_harmonized_pos)
  df_clean_neg <- select_benchmark_columns(spectra_harmonized_neg)

  dir.create(
    dirname(benchmark_path_mgf_pos),
    recursive = TRUE,
    showWarnings = FALSE
  )
  dir.create(
    dirname(benchmark_path_mgf_neg),
    recursive = TRUE,
    showWarnings = FALSE
  )
  Spectra::export(
    Spectra::Spectra(spectra_harmonized_pos),
    backend = MsBackendMgf::MsBackendMgf(),
    file = benchmark_path_mgf_pos
  )
  Spectra::export(
    Spectra::Spectra(spectra_harmonized_neg),
    backend = MsBackendMgf::MsBackendMgf(),
    file = benchmark_path_mgf_neg
  )
  getFromNamespace("export_output", "tima")(
    df_clean_pos,
    "data/interim/benchmark/benchmark_meta_pos.tsv"
  )
  getFromNamespace("export_output", "tima")(
    df_clean_neg,
    "data/interim/benchmark/benchmark_meta_neg.tsv"
  )
  c(
    spectra_pos = benchmark_path_mgf_pos,
    spectra_neg = benchmark_path_mgf_neg,
    meta_pos = "data/interim/benchmark/benchmark_meta_pos.tsv",
    meta_neg = "data/interim/benchmark/benchmark_meta_neg.tsv"
  )
}

.benchmark_pol_targets <- function(pol) {
  pre_mgf <- as.symbol(paste0("benchmark_pre_mgf_", pol))
  pre_meta <- as.symbol(paste0("benchmark_pre_meta_", pol))
  taxed <- as.symbol(paste0("benchmark_taxed_", pol))
  sop <- as.symbol(paste0("benchmark_sop_", pol))
  ms1_pre <- as.symbol(paste0("benchmark_ann_ms1_pre_", pol))
  edg_spe <- as.symbol(paste0("benchmark_edg_spe_", pol))
  edg_pre <- as.symbol(paste0("benchmark_edg_pre_", pol))
  com <- as.symbol(paste0("benchmark_com_", pol))
  com_pre <- as.symbol(paste0("benchmark_com_pre_", pol))
  ann_spe <- as.symbol(paste0("benchmark_ann_spe_", pol))
  ann_spe_pre <- as.symbol(paste0("benchmark_ann_spe_pre_", pol))
  spe_libs <- as.call(c(
    quote(c),
    lapply(
      paste0(
        c(
          "lib_spe_is_nor_pre_",
          "lib_spe_is_wik_pre_",
          "lib_spe_exp_env_pre_",
          "lib_spe_exp_int_pre_",
          "lib_spe_exp_mb_pre_",
          "lib_spe_exp_mer_pre_",
          "lib_spe_exp_mul_pre_"
        ),
        pol
      ),
      as.symbol
    )
  ))
  list(
    targets::tar_target_raw(
      name = paste0("benchmark_taxed_", pol),
      command = substitute(
        getFromNamespace("benchmark_taxize_spectra", "tima")(
          pre_meta,
          keys = lib_mer_key,
          org_tax_ott = lib_mer_org_tax_ott,
          output = out_path
        ),
        list(
          pre_meta = pre_meta,
          out_path = sprintf(
            "data/interim/benchmark/benchmark_taxed_%s.tsv.gz",
            pol
          )
        )
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      name = paste0("benchmark_sop_", pol),
      command = substitute(
        getFromNamespace("benchmark_hold_out_pairs", "tima")(
          pre_meta,
          taxed = taxed,
          keys = lib_mer_key,
          org_tax_ott = lib_mer_org_tax_ott,
          output = out_path
        ),
        list(
          pre_meta = pre_meta,
          taxed = taxed,
          out_path = sprintf(
            "data/interim/benchmark/benchmark_sop_%s.tsv.gz",
            pol
          )
        )
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      name = paste0("benchmark_ann_ms1_pre_", pol),
      command = substitute(
        annotate_masses(
          features = pre_meta,
          library = lib_mer_key,
          output_annotations = out_ann,
          output_edges = out_edg,
          name_source = benchmark_def_ann_mas$names$source,
          name_target = benchmark_def_ann_mas$names$target,
          str_stereo = lib_mer_str_stereo,
          str_met = lib_mer_str_met,
          str_tax_cla = lib_mer_str_tax_cla,
          str_tax_npc = lib_mer_str_tax_npc,
          adducts_list = benchmark_def_ann_mas$ms$adducts,
          clusters_list = benchmark_def_ann_mas$ms$clusters,
          solvents_list = benchmark_def_ann_mas$ms$solvents,
          neutral_losses_list = benchmark_def_ann_mas$ms$neutral_losses,
          ms_mode = pol,
          tolerance_ppm = benchmark_def_ann_mas$ms$tolerances$mass$ppm$ms1,
          tolerance_dalton = benchmark_def_ann_mas$ms$tolerances$mass$dalton$ms1,
          tolerance_rt = benchmark_def_ann_mas$ms$tolerances$rt$adducts,
          correlation_p_threshold = benchmark_def_ann_mas$ms$tolerances$correlation$p_value
        ),
        list(
          pre_meta = pre_meta,
          pol = pol,
          out_ann = sprintf(
            "data/interim/benchmark/benchmark_ann_ms1_%s.tsv.gz",
            pol
          ),
          out_edg = sprintf(
            "data/interim/benchmark/benchmark_edges_ms1_%s.tsv.gz",
            pol
          )
        )
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      name = paste0("benchmark_edg_spe_", pol),
      command = substitute(
        create_edges_spectra(
          input = pre_mgf,
          output = out_path,
          name_source = benchmark_def_cre_edg_spe$names$source,
          name_target = benchmark_def_cre_edg_spe$names$target,
          method = benchmark_def_cre_edg_spe$similarities$methods$edges,
          threshold = benchmark_def_cre_edg_spe$similarities$thresholds$edges,
          matched_peaks = benchmark_def_cre_edg_spe$similarities$thresholds$matched_peaks,
          ppm = benchmark_def_cre_edg_spe$ms$tolerances$mass$ppm$ms2,
          dalton = benchmark_def_cre_edg_spe$ms$tolerances$mass$dalton$ms2,
          cutoff = 0,
          min_fragments = benchmark_def_cre_edg_spe$ms$thresholds$ms2$min_fragments,
          relative_intensity = benchmark_def_cre_edg_spe$ms$thresholds$ms2$relative_intensity,
          adaptive_noise = benchmark_def_cre_edg_spe$ms$thresholds$ms2$adaptive_noise,
          artifact_min_prevalence = benchmark_def_cre_edg_spe$ms$thresholds$ms2$artifact_min_prevalence,
          mask_recurring_artifacts = benchmark_def_cre_edg_spe$ms$thresholds$ms2$mask_recurring_artifacts
        ),
        list(
          pre_mgf = pre_mgf,
          out_path = sprintf(
            "data/interim/benchmark/benchmark_edges_spe_%s.tsv.gz",
            pol
          )
        )
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      name = paste0("benchmark_edg_pre_", pol),
      command = substitute(
        prepare_features_edges(
          input = list(spectral = edg_spe, ms1 = ms1_pre[[2L]]),
          output = out_path,
          name_source = benchmark_def_pre_fea_edg$names$source,
          name_target = benchmark_def_pre_fea_edg$names$target
        ),
        list(
          edg_spe = edg_spe,
          ms1_pre = ms1_pre,
          out_path = sprintf(
            "data/interim/benchmark/benchmark_edges_%s.tsv.gz",
            pol
          )
        )
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      name = paste0("benchmark_com_", pol),
      command = substitute(
        create_components(input = edg_pre, output = out_path),
        list(
          edg_pre = edg_pre,
          out_path = sprintf(
            "data/interim/benchmark/benchmark_components_%s.tsv.gz",
            pol
          )
        )
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      name = paste0("benchmark_com_pre_", pol),
      command = substitute(
        prepare_features_components(input = com, output = out_path),
        list(
          com = com,
          out_path = sprintf(
            "data/interim/benchmark/benchmark_com_pre_%s.tsv.gz",
            pol
          )
        )
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      name = paste0("benchmark_ann_spe_", pol),
      command = substitute(
        annotate_spectra(
          input = pre_mgf,
          libraries = spe_libs,
          polarity = pol,
          output = out_path,
          method = benchmark_def_ann_spe$similarities$methods$annotations,
          threshold = benchmark_def_ann_spe$similarities$thresholds$annotations,
          ppm = benchmark_def_ann_spe$ms$tolerances$mass$ppm$ms2,
          dalton = benchmark_def_ann_spe$ms$tolerances$mass$dalton$ms2,
          cutoff = 0,
          min_fragments = benchmark_def_ann_spe$ms$thresholds$ms2$min_fragments,
          relative_intensity = benchmark_def_ann_spe$ms$thresholds$ms2$relative_intensity,
          adaptive_noise = benchmark_def_ann_spe$ms$thresholds$ms2$adaptive_noise,
          artifact_min_prevalence = benchmark_def_ann_spe$ms$thresholds$ms2$artifact_min_prevalence,
          mask_recurring_artifacts = benchmark_def_ann_spe$ms$thresholds$ms2$mask_recurring_artifacts,
          approx = benchmark_def_ann_spe$annotations$ms2approx
        ),
        list(
          pre_mgf = pre_mgf,
          spe_libs = spe_libs,
          pol = pol,
          out_path = sprintf(
            "data/interim/benchmark/benchmark_ann_spe_%s.tsv.gz",
            pol
          )
        )
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      name = paste0("benchmark_ann_spe_pre_", pol),
      command = substitute(
        prepare_annotations_spectra(
          input = ann_spe,
          output = out_path,
          str_stereo = lib_mer_str_stereo,
          str_met = lib_mer_str_met,
          str_tax_cla = lib_mer_str_tax_cla,
          str_tax_npc = lib_mer_str_tax_npc
        ),
        list(
          ann_spe = ann_spe,
          out_path = sprintf(
            "data/interim/benchmark/benchmark_ann_spe_pre_%s.tsv.gz",
            pol
          )
        )
      ),
      format = "file"
    ),
    targets::tar_target_raw(
      name = paste0("benchmark_files_", pol),
      command = substitute(
        list(
          components = com_pre,
          edges = edg_pre,
          taxa = taxed,
          library = sop
        ),
        list(com_pre = com_pre, edg_pre = edg_pre, taxed = taxed, sop = sop)
      )
    )
  )
}

.benchmark_filter_targets <- function(pol) {
  spe_pre <- as.symbol(paste0("benchmark_ann_spe_pre_", pol))
  ms1_pre_ann <- call(
    "[[",
    as.symbol(paste0("benchmark_ann_ms1_pre_", pol)),
    1L
  )
  feat_sym <- as.symbol(paste0("benchmark_pre_meta_", pol))
  fil_specs <- list(
    spe = list(
      anns = substitute(
        c(spe_pre, benchmark_ann_sir_pre_str),
        list(spe_pre = spe_pre)
      ),
      out = "spe"
    ),
    spe_ms1 = list(
      anns = substitute(
        c(spe_pre, ms1_pre_ann, benchmark_ann_sir_pre_str),
        list(spe_pre = spe_pre, ms1_pre_ann = ms1_pre_ann)
      ),
      out = "spe_ms1"
    ),
    ms1 = list(
      anns = substitute(
        c(ms1_pre_ann, benchmark_ann_sir_pre_str),
        list(ms1_pre_ann = ms1_pre_ann)
      ),
      out = "ms1"
    )
  )
  lapply(names(fil_specs), function(kind) {
    spec <- fil_specs[[kind]]
    targets::tar_target_raw(
      name = sprintf("benchmark_ann_fil_%s_%s", kind, pol),
      command = substitute(
        filter_annotations(
          annotations = anns,
          features = feat_sym,
          rts = list(),
          output = out_path,
          tolerance_rt = benchmark_def_fil_ann$ms$tolerances$rt$library
        ),
        list(
          anns = spec$anns,
          feat_sym = feat_sym,
          out_path = sprintf(
            "data/interim/benchmark/benchmark_ann_%s_fil_%s.tsv.gz",
            spec$out,
            pol
          )
        )
      ),
      format = "file"
    )
  })
}

.benchmark_weight_targets <- function(pol) {
  files_sym <- as.symbol(paste0("benchmark_files_", pol))
  wei_specs <- list(
    list("ms2_b", "spe", 0, 0.666, "ms2_bio"),
    list("ms1_ms2_b", "spe_ms1", 0, 0.666, "ms1_ms2_bio"),
    list("ms2_b_c", "spe", 0.166, 0.5, "ms2_bio_chemo"),
    list("ms1_ms2_b_c", "spe_ms1", 0.166, 0.5, "ms1_ms2_bio_chemo")
  )
  lapply(wei_specs, function(s) {
    targets::tar_target_raw(
      name = sprintf("benchmark_ann_pre_%s_%s", s[[1L]], pol),
      command = substitute(
        {
          wei_par <- weight_annotations_params(
            files = c(
              files_sym,
              list(annotations = ann_sym, output = out_path)
            ),
            weights = c(
              spectral = 0.333,
              chemical = w_che,
              biological = w_bio
            ),
            options = list(ms1_only = FALSE),
            defaults = benchmark_wei_par
          )
          res <- weight_annotations(params = wei_par)
          dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
          ok <- file.copy(from = res[["full"]], to = out_path, overwrite = TRUE)
          if (!isTRUE(ok)) {
            stop(
              sprintf("Failed to copy benchmark output to %s", out_path),
              call. = FALSE
            )
          }
          out_path
        },
        list(
          files_sym = files_sym,
          ann_sym = as.symbol(sprintf(
            "benchmark_ann_fil_%s_%s",
            s[[2L]],
            pol
          )),
          w_che = s[[3L]],
          w_bio = s[[4L]],
          out_path = sprintf(
            "data/interim/benchmark/benchmark_lotus_%s_%s.tsv.gz",
            s[[5L]],
            pol
          )
        )
      ),
      format = "file",
      garbage_collection = TRUE
    )
  })
}
