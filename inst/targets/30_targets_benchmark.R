.bench_helpers_dir <- if (exists(".targets_dir", inherits = TRUE)) {
  .targets_dir
} else {
  file.path("inst", "targets")
}
source(file.path(.bench_helpers_dir, "30_targets_benchmark_helpers.R"))

targets_section_benchmark <- function() {
  list(
    tar_target(name = benchmark_path_mgf_neg, command = {
      paths$data$source$benchmark$mgf$neg
    }),
    tar_target(name = benchmark_path_mgf_pos, command = {
      paths$data$source$benchmark$mgf$pos
    }),
    tar_target(
      name = benchmark_file,
      command = c(lib_spe_exp_gnp_pre_pos, lib_spe_exp_gnp_pre_neg),
      format = "file"
    ),
    tar_target(
      name = benchmark_converted,
      command = {
        sp <- getFromNamespace("import_and_clean_library_collection", "tima")(
          benchmark_file,
          dalton = 0.01,
          polarity = NA,
          ppm = 10
        )
        getFromNamespace("export_spectra_rds", "tima")(
          Spectra::filterEmptySpectra(sp),
          file = "data/interim/benchmark/benchmark_spectra.rds"
        )
        "data/interim/benchmark/benchmark_spectra.rds"
      },
      format = "file"
    ),
    tar_target(
      name = benchmark_prepared,
      command = .benchmark_prepare_spectra_files(
        benchmark_converted = benchmark_converted,
        benchmark_path_mgf_pos = benchmark_path_mgf_pos,
        benchmark_path_mgf_neg = benchmark_path_mgf_neg,
        libraries = c(
          lib_spe_exp_env_pre_pos,
          lib_spe_exp_env_pre_neg,
          lib_spe_exp_int_pre_pos,
          lib_spe_exp_int_pre_neg,
          lib_spe_exp_mb_pre_pos,
          lib_spe_exp_mb_pre_neg,
          lib_spe_exp_mer_pre_pos,
          lib_spe_exp_mer_pre_neg,
          lib_spe_exp_mul_pre_pos,
          lib_spe_exp_mul_pre_neg
        )
      ),
      format = "file"
    ),
    .tar_file_slice(
      "benchmark_prepared",
      c(
        benchmark_pre_mgf_pos = 1L,
        benchmark_pre_mgf_neg = 2L,
        benchmark_pre_meta_pos = 3L,
        benchmark_pre_meta_neg = 4L
      )
    ),
    lapply(
      c(
        "ann_mas",
        "cre_edg_spe",
        "pre_fea_edg",
        "ann_spe",
        "pre_ann_sir",
        "fil_ann",
        "wei_ann"
      ),
      function(step_abbr) {
        tar_target_raw(
          name = paste0("benchmark_def_", step_abbr),
          command = substitute(
            getFromNamespace("parse_yaml_params", "tima")(
              def = par_def,
              usr = par_def
            ),
            list(par_def = as.symbol(paste0("par_def_", step_abbr)))
          ),
          format = "rds"
        )
      }
    ),
    lapply(c("pos", "neg"), .benchmark_pol_targets),
    tar_target(
      name = benchmark_ann_sir_pre,
      command = {
        prepare_annotations_sirius(
          input_directory = "doesNotExist4Now",
          output_ann = "data/interim/benchmark/benchmark_ann_sir_pre.tsv.gz",
          output_can = "data/interim/benchmark/benchmark_ann_sir_pre_can.tsv.gz",
          output_for = "data/interim/benchmark/benchmark_ann_sir_pre_for.tsv.gz",
          max_analog_abs_mz_error = benchmark_def_pre_ann_sir$tools$sirius$max_analog_abs_mz_error,
          str_stereo = lib_mer_str_stereo,
          str_met = lib_mer_str_met,
          str_tax_cla = lib_mer_str_tax_cla,
          str_tax_npc = lib_mer_str_tax_npc
        )
      },
      format = "file"
    ),
    .tar_file_slice(
      "benchmark_ann_sir_pre",
      c(
        benchmark_ann_sir_pre_can = 1L,
        benchmark_ann_sir_pre_for = 2L,
        benchmark_ann_sir_pre_str = 3L
      )
    ),
    lapply(c("neg", "pos"), .benchmark_filter_targets),
    tar_target(name = benchmark_wei_par, command = {
      weight_annotations_params(
        files = list(
          canopus = benchmark_ann_sir_pre_can,
          formula = benchmark_ann_sir_pre_for,
          library = lib_mer_key,
          org_tax_ott = lib_mer_org_tax_ott,
          str_stereo = lib_mer_str_stereo,
          pattern = "benchmark"
        ),
        # Queries are unrelated spectra, and ties are kept to be counted
        candidates = list(final = 500L, per_score = 500L),
        options = list(high_evidence = FALSE, cluster_consensus = FALSE),
        defaults = benchmark_def_wei_ann
      )
    }),
    lapply(c("pos", "neg"), .benchmark_weight_targets)
  )
}
