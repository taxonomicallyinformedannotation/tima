.fake_zip_cmd <- function(export, fake_export) {
  system2(
    "zip",
    args = c(basename(export), fake_export),
    stdout = FALSE,
    stderr = FALSE
  )
}

.fake_zip_fallback <- function(export, fake_export) {
  utils::zip(zipfile = basename(export), files = fake_export)
}

.fake_archive_exists <- function(export) {
  file.exists(basename(export))
}

#' Write fake payload to temp file, zip it, move to destination, and clean up
#' @noRd
.write_fake_zip_archive <- function(
  export,
  fake_export,
  content,
  label,
  zip_cmd = .fake_zip_cmd,
  zip_fallback = .fake_zip_fallback,
  archive_exists = .fake_archive_exists
) {
  writeLines(content, fake_export)
  on.exit(unlink(fake_export), add = TRUE)

  zip_result <- zip_cmd(export = export, fake_export = fake_export)

  if (zip_result != 0) {
    log_warn("Failed to create zip file, trying alternative method")
    zip_fallback(export = export, fake_export = fake_export)
  }

  # Move to final location (handles cross-device moves in Docker)
  if (archive_exists(export)) {
    moved <- move_file_safely(basename(export), export)
    if (!isTRUE(moved)) {
      cli::cli_abort(
        c(
          "failed to move temporary archive",
          "x" = export
        ),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  }

  log_debug("Created fake %s file at: %s", label, export)
  export
}

#' Create minimal fake ECMDB JSON zip placeholder
#'
#' @include create_dir.R
#' @include logs_utils.R
#' @noRd
fake_ecmdb <- function(export) {
  .assert_single_char(export, "export path")

  log_warn("ECMDB download failed. Creating empty placeholder file.")

  # Extract filename without path and .zip extension
  fake_export <- basename(export) |>
    gsub(
      pattern = ".zip",
      replacement = "",
      fixed = TRUE
    )

  # Create minimal valid JSON structure
  fake_json <- paste0(
    "[{",
    "\"name\":null,",
    "\"moldb_inchikey\":null,",
    "\"moldb_smiles\":null,",
    "\"moldb_formula\":null,",
    "\"moldb_mono_mass\":null,",
    "\"moldb_logp\":null",
    "}]"
  )

  .write_fake_zip_archive(
    export = export,
    fake_export = fake_export,
    content = fake_json,
    label = "ECMDB"
  )
}

#' Create minimal valid fake HMDB SDF (or zipped SDF) placeholder
#' @noRd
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
  fake_sdf <- paste(
    c(
      "",
      "> <DATABASE_ID>",
      "HMDB0000001",
      "",
      "> <SMILES>",
      "[H]OC(=O)[C@@]([H])(N([H])[H])C([H])([H])C1=C([H])N(C([H])=N1)C([H])([H])[H]",
      "",
      "> <INCHI_KEY>",
      "BRMWTNUJHUMWMS-LURJTMIESA-N",
      "",
      "> <FORMULA>",
      "C7H11N3O2",
      "",
      "> <GENERIC_NAME>",
      "1-Methylhistidine",
      "",
      "$$$$"
    ),
    collapse = "\n"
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

#' Create empty fake LOTUS TSV placeholder with expected schema
#' @noRd
fake_lotus <- function(export) {
  .assert_single_char(export, "export path")

  log_warn(
    "LOTUS download failed. Creating empty placeholder file with proper structure."
  )

  # Create empty data frame with all expected LOTUS columns
  fake_data <- tidytable::tidytable(
    structure_wikidata = character(0),
    structure_inchikey = character(0),
    structure_inchi = character(0),
    structure_smiles = character(0),
    structure_molecular_formula = character(0),
    structure_exact_mass = numeric(0),
    structure_xlogp = numeric(0),
    structure_smiles_2D = character(0),
    structure_cid = character(0),
    structure_nameIupac = character(0),
    structure_nameTraditional = character(0),
    structure_stereocenters_total = integer(0),
    structure_stereocenters_unspecified = integer(0),
    structure_taxonomy_npclassifier_01pathway = character(0),
    structure_taxonomy_npclassifier_02superclass = character(0),
    structure_taxonomy_npclassifier_03class = character(0),
    structure_taxonomy_classyfire_chemontid = character(0),
    structure_taxonomy_classyfire_01kingdom = character(0),
    structure_taxonomy_classyfire_02superclass = character(0),
    structure_taxonomy_classyfire_03class = character(0),
    structure_taxonomy_classyfire_04directparent = character(0),
    organism_wikidata = character(0),
    organism_name = character(0),
    organism_taxonomy_gbifid = character(0),
    organism_taxonomy_ncbiid = character(0),
    organism_taxonomy_ottid = character(0),
    organism_taxonomy_01domain = character(0),
    organism_taxonomy_02kingdom = character(0),
    organism_taxonomy_03phylum = character(0),
    organism_taxonomy_04class = character(0),
    organism_taxonomy_05order = character(0),
    organism_taxonomy_06family = character(0),
    organism_taxonomy_07tribe = character(0),
    organism_taxonomy_08genus = character(0),
    organism_taxonomy_09species = character(0),
    organism_taxonomy_10varietas = character(0),
    reference_wikidata = character(0),
    reference_doi = character(0),
    manual_validation = logical(0)
  )

  # Write to file
  create_dir(export = export)
  tidytable::fwrite(x = fake_data, file = export)

  log_debug("Created fake LOTUS file at: %s", export)
  export
}

#' Create header-only fake PubChem Lite CSV placeholder
#' @noRd
fake_pubchemlite <- function(export) {
  .assert_single_char(export, "export path")

  log_warn("PubChem Lite download failed. Creating empty placeholder CSV.")

  dir.create(dirname(export), recursive = TRUE, showWarnings = FALSE)

  header <- paste(
    c(
      "Identifier",
      "FirstBlock",
      "PubMed_Count",
      "Patent_Count",
      "Related_CIDs",
      "Synonym",
      "MolecularFormula",
      "SMILES",
      "InChI",
      "InChIKey",
      "MonoisotopicMass",
      "XLogP",
      "CompoundName",
      "AnnoTypeCount",
      "AgroChemInfo",
      "BioPathway",
      "DrugMedicInfo",
      "FoodRelated",
      "PharmacoInfo",
      "SafetyInfo",
      "ToxicityInfo",
      "KnownUse",
      "DisorderDisease",
      "Identification",
      "ChemClass",
      "pred_CCS_A2_[M+H]+",
      "pred_CCS_A2_[M+Na]+",
      "pred_CCS_A2_[M-H]-",
      "pred_CCS_A2_[M+NH4]+",
      "pred_CCS_A2_[M+K]+",
      "pred_CCS_A2_[M+H-H2O]+",
      "pred_CCS_A2_[M+HCOO]-",
      "pred_CCS_A2_[M+CH3COO]-",
      "pred_CCS_A2_[M+Na-2H]-",
      "pred_CCS_A2_[M]+",
      "pred_CCS_A2_[M]-"
    ),
    collapse = ","
  )

  writeLines(header, con = export, sep = "\n")
  export
}
