#' @title Fake HMDB
#'
#' @description This function creates a minimal fake HMDB SDF file when the
#'     real download fails. Used as a fallback to prevent pipeline failures
#'     during testing or when external resources are unavailable.
#'
#' @include fake_ecmdb.R
#' @include logs_utils.R
#' @include move_file_safely.R
#' @param export Character string path where the fake HMDB zip file should be
#'     saved
#'
#' @return Character string path to the created fake file
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' fake_hmdb(export = "data/source/hmdb.sdf.zip")
#' }
fake_hmdb <- function(export) {
  .assert_single_char(export, "export path")

  log_warn(
    "HMDB download failed. Creating minimal placeholder SDF file."
  )

  # Extract filename and convert .zip to .sdf
  fake_export <- basename(export) |>
    gsub(
      pattern = ".zip",
      replacement = ".sdf",
      fixed = TRUE
    )

  # Create minimal valid SDF structure with one compound (1-Methylhistidine)
  fake_sdf <- paste0(
    "",
    "> <DATABASE_ID>",
    "HMDB0000001",
    "> <SMILES>",
    "[H]OC(=O)[C@@]([H])(N([H])[H])C([H])([H])C1=C([H])N(C([H]) =
      N1)C([H])([H])[H]",
    "> <INCHI_KEY>",
    "BRMWTNUJHUMWMS-LURJTMIESA-N",
    "> <FORMULA>",
    "C7H11N3O2",
    "> <GENERIC_NAME>",
    "1-Methylhistidine",
    ""
  )

  if (!grepl("\\.zip$", export, ignore.case = TRUE)) {
    export_dir <- dirname(export)
    if (!dir.exists(export_dir)) {
      dir.create(export_dir, recursive = TRUE, showWarnings = FALSE)
    }
    writeLines(fake_sdf, export)
    log_debug("Created fake HMDB file at: %s", export)
    return(export)
  }

  .write_fake_zip_archive(
    export = export,
    fake_export = fake_export,
    content = fake_sdf,
    label = "HMDB"
  )
}
