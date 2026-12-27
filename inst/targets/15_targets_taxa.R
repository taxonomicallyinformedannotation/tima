# The taxonomy is asked again as long as Open Tree of Life was unavailable
.taxa_cue <- function() {
  unavailable <- targets::tar_exist_meta() &&
    any(grepl(
      "Open Tree of Life API is unavailable",
      targets::tar_meta(
        names = tidyselect::any_of("tax_pre"),
        fields = "warnings"
      )$warnings,
      fixed = TRUE
    ))
  targets::tar_cue(mode = if (unavailable) "always" else "thorough")
}

targets_section_taxa <- function() {
  tar_target(
    name = tax_pre,
    command = {
      input_metadata
      prepare_taxa(
        input = fea_pre,
        name_filename = par_pre_tax$names$filename,
        extension = par_pre_tax$names$extension,
        colname = par_pre_tax$names$taxon,
        metadata = par_pre_tax$files$metadata$raw,
        org_tax_ott = lib_mer_org_tax_ott,
        output = par_pre_tax$files$metadata$prepared,
        taxon = par_pre_tax$organisms$taxon,
        sop_library = lib_mer_key
      )
    },
    format = "file",
    cue = .taxa_cue()
  )
}
