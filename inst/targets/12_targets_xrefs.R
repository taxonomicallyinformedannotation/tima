# A failed query leaves an empty file, so that the next run tries again
.xrefs_cue <- function() {
  file <- getFromNamespace(
    "get_default_paths",
    "tima"
  )()$data$interim$xrefs$compounds
  failed <- file.exists(file) &&
    getFromNamespace(".is_empty_xrefs_file", "tima")(file)
  targets::tar_cue(mode = if (failed) "always" else "thorough")
}

targets_section_xrefs <- function() {
  list(tar_target(
    name = lib_xrefs,
    command = {
      get_compounds_xrefs(output = paths$data$interim$xrefs$compounds)
    },
    format = "file",
    garbage_collection = TRUE,
    cue = .xrefs_cue()
  ))
}
