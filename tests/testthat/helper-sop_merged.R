# Shared fixture helpers for prepare_libraries_sop_merged tests ----

sop_merged_outputs <- function(prefix_dir = NULL) {
  if (is.null(prefix_dir)) {
    list(
      output_key = temp_test_path("key.tsv"),
      output_org_tax_ott = temp_test_path("org.tsv"),
      output_str_can = temp_test_path("can.tsv"),
      output_str_stereo = temp_test_path("stereo.tsv"),
      output_str_met = temp_test_path("met.tsv"),
      output_str_tax_cla = temp_test_path("cla.tsv"),
      output_str_tax_npc = temp_test_path("npc.tsv")
    )
  } else {
    list(
      output_key = file.path(prefix_dir, "keys.tsv"),
      output_org_tax_ott = file.path(prefix_dir, "org_tax.tsv"),
      output_str_can = file.path(prefix_dir, "canonical.tsv"),
      output_str_stereo = file.path(prefix_dir, "stereo.tsv"),
      output_str_met = file.path(prefix_dir, "metadata.tsv"),
      output_str_tax_cla = file.path(prefix_dir, "classyfire.tsv"),
      output_str_tax_npc = file.path(prefix_dir, "npc.tsv")
    )
  }
}

call_validate_sop_merged <- function(..., outputs = sop_merged_outputs()) {
  args <- c(
    list(
      files = c("file1.tsv"),
      filter = FALSE,
      level = "family",
      value = "Test"
    ),
    outputs
  )
  overrides <- list(...)
  if (length(overrides) > 0L) {
    args[names(overrides)] <- overrides
  }
  do.call(validate_sop_merged_inputs, args)
}

call_prepare_libraries_sop_merged <- function(
  ...,
  outputs = sop_merged_outputs()
) {
  args <- c(list(files = c("file1.tsv"), filter = FALSE), outputs)
  overrides <- list(...)
  if (length(overrides) > 0L) {
    args[names(overrides)] <- overrides
  }
  do.call(prepare_libraries_sop_merged, args)
}
