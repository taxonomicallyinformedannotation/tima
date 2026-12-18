# Weighting targets section.

targets_section_weighting <- function() {
  tar_target(
    name = ann_wei,
    command = {
      weight_annotations(
        params = weight_annotations_params(
          files = list(
            library = lib_mer_key,
            org_tax_ott = lib_mer_org_tax_ott,
            str_stereo = lib_mer_str_stereo,
            annotations = ann_fil,
            canopus = ann_sir_pre_can,
            formula = ann_sir_pre_for,
            components = fea_com_pre,
            edges = fea_edg_pre,
            taxa = tax_pre,
            xrefs_file = lib_xrefs,
            output = par_wei_ann$files$annotations$processed,
            pattern = par_wei_ann$files$pattern
          ),
          defaults = par_wei_ann
        )
      )
    },
    format = "file",
    garbage_collection = TRUE
  )
}
