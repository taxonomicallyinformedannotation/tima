# Steps get the paths of these optional files from their parameters. Naming this
# target in their command runs them again when a file appears, changes or
# disappears.
.input_target <- function(name, paths) {
  tar_target_raw(
    name = name,
    command = substitute(
      {
        files <- as.character(unlist(paths))
        files[file.exists(files)]
      },
      list(paths = paths)
    ),
    format = "file",
    cue = tar_cue(mode = "always")
  )
}

targets_section_inputs <- function() {
  list(
    .input_target("input_metadata", quote(par_pre_tax$files$metadata$raw)),
    .input_target(
      "input_gnps",
      quote(par_pre_ann_gnp$files$annotations$raw$spectral$gnps)
    ),
    .input_target(
      "input_mzmine",
      quote(par_pre_ann_mzm$files$annotations$raw$spectral$mzmine)
    ),
    .input_target(
      "input_mztab",
      quote(list(par_pre_ann_mzt$files$mztab$raw, par_exp_mzt$files$mztab$raw))
    ),
    .input_target(
      "input_sirius",
      quote(par_pre_ann_sir$files$annotations$raw$sirius)
    ),
    .input_target(
      "input_lib_spe",
      quote(par_pre_lib_spe$files$libraries$spectral$raw)
    ),
    .input_target(
      "input_lib_rt",
      quote(par_pre_lib_rt$files$libraries$temporal[c("exp", "is")])
    ),
    .input_target(
      "input_lib_sop_clo",
      quote(par_pre_lib_sop_clo$files$libraries$sop$raw$closed)
    ),
    tar_target(
      name = input_features,
      command = par_pre_fea_tab$files$features$raw,
      format = "file"
    ),
    tar_target(
      name = input_spectra,
      command = {
        if (!isTRUE(paths$tests$mode)) {
          par_ann_spe$files$spectral$raw
        } else {
          get_file(
            url = paths$urls$examples$spectra_mini,
            export = paths$data$source$spectra
          )
        }
      },
      format = "file"
    )
  )
}
