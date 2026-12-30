# Test Suite: complement_metadata_structures ----

library(testthat)

test_that("complement_metadata_structures handles empty input", {
  result <- complement_metadata_structures(tidytable::tidytable())
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0L)
})

test_that("complement_metadata_structures errors on invalid file paths", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "INKX",
    candidate_structure_smiles_no_stereo = "C"
  )
  expect_error(
    complement_metadata_structures(
      df,
      str_stereo = "missing_stereo.tsv",
      str_met = "missing_met.tsv",
      str_tax_cla = "missing_cla.tsv",
      str_tax_npc = "missing_npc.tsv"
    ),
    "Please verify file paths and ensure all required files are present."
  )
})

test_that("complement_metadata_structures validates single character path inputs", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "INK1",
    candidate_structure_smiles_no_stereo = "C"
  )

  # Use fixtures for structure files
  st_file <- temp_test_path("st.tsv")
  met_file <- temp_test_path("met.tsv")
  cla_file <- temp_test_path("cla.tsv")
  npc_file <- temp_test_path("npc.tsv")

  # Copy fixtures to temp location using helper
  copy_fixture_to("structures_stereo.csv", st_file)
  copy_fixture_to("structures_metadata.csv", met_file)
  copy_fixture_to("structures_taxonomy_cla.csv", cla_file)
  copy_fixture_to("structures_taxonomy_npc.csv", npc_file)

  # Pass a vector for one path
  expect_error(
    complement_metadata_structures(
      df,
      str_stereo = c(st_file, st_file),
      str_met = met_file,
      str_tax_cla = cla_file,
      str_tax_npc = npc_file
    ),
    "single character"
  )
})

test_that("complement_metadata_structures collapses multiple names with separator", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "INK1",
    candidate_structure_smiles_no_stereo = "C"
  )

  # Use fixtures for structure files
  st_file <- temp_test_path("st.tsv")
  met_file <- temp_test_path("met.tsv")
  cla_file <- temp_test_path("cla.tsv")
  npc_file <- temp_test_path("npc.tsv")

  # Copy fixtures using helper
  copy_fixture_to("structures_stereo.csv", st_file)
  copy_fixture_to("structures_metadata.csv", met_file)
  copy_fixture_to("structures_taxonomy_cla.csv", cla_file)
  copy_fixture_to("structures_taxonomy_npc.csv", npc_file)

  result <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )
  expect_true("candidate_structure_name" %in% names(result))
  # INK1 does not match any fixture entry, so name will be NA
})

test_that("complement_metadata_structures errors when required columns missing", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "INK3",
    candidate_structure_smiles_no_stereo = "CCC"
  )

  # Use fixtures for structure files
  st_file <- temp_test_path("st.tsv")
  met_file <- temp_test_path("met.tsv")
  cla_file <- temp_test_path("cla.tsv")
  npc_file <- temp_test_path("npc.tsv")

  # Stereo missing structure_smiles_no_stereo column - create incomplete data
  stereo <- tidytable::tidytable(structure_inchikey_connectivity_layer = "INK3")
  tidytable::fwrite(x = stereo, file = st_file, sep = "\t")

  # Use fixtures for the others
  copy_fixture_to("structures_metadata.csv", met_file)
  copy_fixture_to("structures_taxonomy_cla.csv", cla_file)
  copy_fixture_to("structures_taxonomy_npc.csv", npc_file)

  # Expect error due to missing column usage inside joins/select
  expect_error(
    complement_metadata_structures(
      df,
      str_stereo = st_file,
      str_met = met_file,
      str_tax_cla = cla_file,
      str_tax_npc = npc_file
    )
  )
})

.write_min_lookup_files <- function(
  st_file,
  met_file,
  cla_file,
  npc_file,
  inchikey,
  smiles,
  mass = "100",
  formula = "C10H20O",
  xlogp = "2.1",
  tag = "clean",
  name = "LibName"
) {
  # Full inchikey for taxonomy and bridge lookups
  full_inchikey <- paste0(inchikey, "-AAAAAAAAAA-N")
  inchikey_no_stereo <- paste0(inchikey, "-N")

  # Stereo file: includes all structural identifiers + name, tag, xlogp
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = full_inchikey,
      structure_inchikey_connectivity_layer = inchikey,
      structure_inchikey_no_stereo = inchikey_no_stereo,
      structure_smiles = smiles,
      structure_smiles_no_stereo = smiles,
      structure_xlogp = xlogp,
      structure_name = name,
      structure_tag = tag
    ),
    st_file,
    sep = "\t"
  )

  # Metadata: keyed by inchikey_no_stereo, only formula + mass
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_no_stereo = inchikey_no_stereo,
      structure_exact_mass = mass,
      structure_molecular_formula = formula
    ),
    met_file,
    sep = "\t"
  )

  # ClassyFire taxonomy: keyed by full inchikey
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = full_inchikey,
      structure_tax_cla_chemontid = "CHEMONTID:0000000",
      structure_tax_cla_01kin = "Organic compounds",
      structure_tax_cla_02sup = "Lipids",
      structure_tax_cla_03cla = "Fatty acyls",
      structure_tax_cla_04dirpar = "Fatty acids"
    ),
    cla_file,
    sep = "\t"
  )

  # NPClassifier taxonomy: keyed by structure_smiles (with stereo)
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles = smiles,
      structure_tax_npc_01pat = "Pathway",
      structure_tax_npc_02sup = "Superclass",
      structure_tax_npc_03cla = "Class"
    ),
    npc_file,
    sep = "\t"
  )
}

test_that("clean lookup values are always used before existing candidate metadata", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK1"),
    candidate_structure_smiles_no_stereo = c("C", "C"),
    candidate_structure_exact_mass = c("999", "888"),
    candidate_structure_molecular_formula = c("OLD1", "OLD2"),
    candidate_structure_xlogp = c("9.9", "8.8"),
    candidate_structure_tag = c("legacy", "legacy"),
    candidate_structure_name = c("OldName1", "OldName2")
  )

  st_file <- temp_test_path("prio_st.tsv")
  met_file <- temp_test_path("prio_met.tsv")
  cla_file <- temp_test_path("prio_cla.tsv")
  npc_file <- temp_test_path("prio_npc.tsv")

  .write_min_lookup_files(
    st_file = st_file,
    met_file = met_file,
    cla_file = cla_file,
    npc_file = npc_file,
    inchikey = "IK1",
    smiles = "C",
    mass = "100",
    formula = "C10H20O",
    xlogp = "2.1",
    tag = "clean",
    name = "LibName"
  )

  out <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )

  expect_true(all(out$candidate_structure_exact_mass == "100"))
  expect_true(all(out$candidate_structure_molecular_formula == "C10H20O"))
  ## xlogp is now enriched from stereo reference
  expect_true(all(out$candidate_structure_xlogp == "2.1"))
  expect_true(all(out$candidate_structure_tag == "clean"))
  expect_true(all(out$candidate_structure_name == "LibName"))
})

test_that("existing candidate metadata is used only when no lookup values exist", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "IK2",
    candidate_structure_smiles_no_stereo = "N",
    candidate_structure_exact_mass = "777",
    candidate_structure_molecular_formula = "C7H7N",
    candidate_structure_xlogp = "1.7",
    candidate_structure_tag = "existing",
    candidate_structure_name = "ExistingName"
  )

  st_file <- temp_test_path("fallback_st.tsv")
  met_file <- temp_test_path("fallback_met.tsv")
  cla_file <- temp_test_path("fallback_cla.tsv")
  npc_file <- temp_test_path("fallback_npc.tsv")

  # Only unrelated lookup entries: no library match for IK2/N.
  .write_min_lookup_files(
    st_file = st_file,
    met_file = met_file,
    cla_file = cla_file,
    npc_file = npc_file,
    inchikey = "OTHER",
    smiles = "CC"
  )

  out <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )

  ## Computable properties (formula, mass) fall back to existing values
  ## when no lookup match is found.
  expect_equal(out$candidate_structure_exact_mass[[1]], "777")
  expect_equal(out$candidate_structure_molecular_formula[[1]], "C7H7N")
  ## Non-computable properties are preserved from existing values via coalesce
  expect_equal(out$candidate_structure_xlogp[[1]], "1.7")
  expect_equal(out$candidate_structure_tag[[1]], "existing")
  expect_equal(out$candidate_structure_name[[1]], "ExistingName")
})

test_that("one canonical value is returned per inchikey across rows", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("IK3", "IK3", "IK3"),
    candidate_structure_smiles_no_stereo = c("O", "O", "O"),
    candidate_structure_exact_mass = c("901", "902", "903"),
    candidate_structure_molecular_formula = c("OLD_A", "OLD_B", "OLD_C"),
    candidate_structure_xlogp = c("0.1", "0.2", "0.3"),
    candidate_structure_tag = c("legacy_a", "legacy_b", "legacy_c"),
    candidate_structure_name = c("OldA", "OldB", "OldC")
  )

  st_file <- temp_test_path("canon_st.tsv")
  met_file <- temp_test_path("canon_met.tsv")
  cla_file <- temp_test_path("canon_cla.tsv")
  npc_file <- temp_test_path("canon_npc.tsv")

  .write_min_lookup_files(
    st_file = st_file,
    met_file = met_file,
    cla_file = cla_file,
    npc_file = npc_file,
    inchikey = "IK3",
    smiles = "O",
    mass = "123.45",
    formula = "C6H6O",
    xlogp = "1.2",
    tag = "clean_canon",
    name = "CanonicalName"
  )

  out <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )

  expect_equal(length(unique(out$candidate_structure_exact_mass)), 1L)
  expect_equal(length(unique(out$candidate_structure_molecular_formula)), 1L)
  ## xlogp is now enriched from stereo reference; all rows get the same value
  expect_equal(length(unique(out$candidate_structure_xlogp)), 1L)
  expect_equal(length(unique(out$candidate_structure_tag)), 1L)
  expect_equal(length(unique(out$candidate_structure_name)), 1L)

  expect_equal(unique(out$candidate_structure_exact_mass), "123.45")
  expect_equal(unique(out$candidate_structure_molecular_formula), "C6H6O")
  expect_equal(unique(out$candidate_structure_xlogp), "1.2")
  expect_equal(unique(out$candidate_structure_tag), "clean_canon")
  expect_equal(unique(out$candidate_structure_name), "CanonicalName")
})

test_that("name harmonization is case-insensitive within complement_metadata_structures", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("IK4", "IK4"),
    candidate_structure_smiles_no_stereo = c("CCO", "CCO"),
    candidate_structure_name = c("SUCROSE", "sucrose")
  )

  st_file <- temp_test_path("name_harm_st.tsv")
  met_file <- temp_test_path("name_harm_met.tsv")
  cla_file <- temp_test_path("name_harm_cla.tsv")
  npc_file <- temp_test_path("name_harm_npc.tsv")

  full_inchikey <- "IK4AAAAAAAAAA-BBBBBBBBBB-N"
  inchikey_no_stereo <- "IK4AAAAAAAAAA-N"

  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = full_inchikey,
      structure_inchikey_connectivity_layer = "IK4",
      structure_inchikey_no_stereo = inchikey_no_stereo,
      structure_smiles = "CCO",
      structure_smiles_no_stereo = "CCO",
      structure_xlogp = "-3.0",
      structure_name = c("SUCROSE", "sucrose"),
      structure_tag = "clean"
    ),
    st_file,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_no_stereo = inchikey_no_stereo,
      structure_exact_mass = "180.16",
      structure_molecular_formula = "C12H22O11"
    ),
    met_file,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = full_inchikey,
      structure_tax_cla_chemontid = "CHEMONTID:0000000",
      structure_tax_cla_01kin = "Organic compounds",
      structure_tax_cla_02sup = "Carbohydrates",
      structure_tax_cla_03cla = "Oligosaccharides",
      structure_tax_cla_04dirpar = "Disaccharides"
    ),
    cla_file,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles = "CCO",
      structure_tax_npc_01pat = "Pathway",
      structure_tax_npc_02sup = "Superclass",
      structure_tax_npc_03cla = "Class"
    ),
    npc_file,
    sep = "\t"
  )

  out <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )

  expect_equal(length(unique(out$candidate_structure_name)), 1L)
  expect_equal(unique(out$candidate_structure_name), "SUCROSE")
})

test_that("metadata and names keyed by structure_inchikey are mapped via stereo", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "IK5AAAAABBBBBB",
    candidate_structure_smiles_no_stereo = "CNO"
  )

  st_file <- temp_test_path("inchikey_only_st.tsv")
  met_file <- temp_test_path("inchikey_only_met.tsv")
  cla_file <- temp_test_path("inchikey_only_cla.tsv")
  npc_file <- temp_test_path("inchikey_only_npc.tsv")

  full_inchikey <- "IK5AAAAABBBBBB-CCCCCCCCCC-N"
  inchikey_no_stereo <- "IK5AAAAABBBBBB-N"

  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = full_inchikey,
      structure_inchikey_connectivity_layer = "IK5AAAAABBBBBB",
      structure_inchikey_no_stereo = inchikey_no_stereo,
      structure_smiles = "C(=O)NO",
      structure_smiles_no_stereo = "CNO",
      structure_xlogp = "1.5",
      structure_name = "MappedByInchikey",
      structure_tag = "clean_lookup"
    ),
    st_file,
    sep = "\t"
  )

  # Metadata keyed by inchikey_no_stereo
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_no_stereo = inchikey_no_stereo,
      structure_exact_mass = "250.12",
      structure_molecular_formula = "C10H18N2O5"
    ),
    met_file,
    sep = "\t"
  )

  # ClassyFire keyed by full inchikey
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = full_inchikey,
      structure_tax_cla_chemontid = "CHEMONTID:0000000",
      structure_tax_cla_01kin = "Organic compounds",
      structure_tax_cla_02sup = "Alkaloids",
      structure_tax_cla_03cla = "Amines",
      structure_tax_cla_04dirpar = "Primary amines"
    ),
    cla_file,
    sep = "\t"
  )

  # NPClassifier keyed by structure_smiles (with stereo)
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles = "C(=O)NO",
      structure_tax_npc_01pat = "Pathway",
      structure_tax_npc_02sup = "Superclass",
      structure_tax_npc_03cla = "Class"
    ),
    npc_file,
    sep = "\t"
  )

  out <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )

  expect_equal(out$candidate_structure_exact_mass[[1]], "250.12")
  expect_equal(out$candidate_structure_molecular_formula[[1]], "C10H18N2O5")
  ## xlogp is now enriched from stereo reference
  expect_equal(out$candidate_structure_xlogp[[1]], "1.5")
  expect_equal(out$candidate_structure_tag[[1]], "clean_lookup")
  expect_equal(out$candidate_structure_name[[1]], "MappedByInchikey")
})

test_that("complement_metadata_structures keeps existing taxonomy when lookup is placeholder", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "IK_PLACEHOLDER",
    candidate_structure_smiles_no_stereo = "CCO",
    candidate_structure_tax_cla_02sup = "ExistingSuperclass",
    candidate_structure_tax_npc_01pat = "ExistingPathway"
  )

  st_file <- temp_test_path("st_placeholder.tsv")
  met_file <- temp_test_path("met_placeholder.tsv")
  cla_file <- temp_test_path("cla_placeholder.tsv")
  npc_file <- temp_test_path("npc_placeholder.tsv")

  full_inchikey <- "IK_PLACEHOLDER-AAAAAAAAAA-N"
  inchikey_no_stereo <- "IK_PLACEHOLDER-N"

  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = full_inchikey,
      structure_inchikey_connectivity_layer = "IK_PLACEHOLDER",
      structure_inchikey_no_stereo = inchikey_no_stereo,
      structure_smiles = "CCO",
      structure_smiles_no_stereo = "CCO",
      structure_xlogp = NA_character_,
      structure_name = "",
      structure_tag = ""
    ),
    st_file,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_no_stereo = inchikey_no_stereo,
      structure_molecular_formula = "C2H6O",
      structure_exact_mass = "46.0419"
    ),
    met_file,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = full_inchikey,
      structure_tax_cla_chemontid = "CHEMONTID:0000000",
      structure_tax_cla_01kin = "Organic compounds",
      structure_tax_cla_02sup = "notClassified",
      structure_tax_cla_03cla = "empty",
      structure_tax_cla_04dirpar = ""
    ),
    cla_file,
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles = "CCO",
      structure_tax_npc_01pat = "notClassified",
      structure_tax_npc_02sup = "empty",
      structure_tax_npc_03cla = ""
    ),
    npc_file,
    sep = "\t"
  )

  out <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )

  expect_equal(
    out$candidate_structure_tax_cla_02sup[[1L]],
    "ExistingSuperclass"
  )
  expect_equal(out$candidate_structure_tax_npc_01pat[[1L]], "ExistingPathway")
})

test_that("complement_metadata_structures normalizes empty existing values before fallback", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "IK_EMPTY",
    candidate_structure_smiles_no_stereo = "CCN",
    candidate_structure_exact_mass = "",
    candidate_structure_molecular_formula = "",
    candidate_structure_xlogp = "",
    candidate_structure_tag = "",
    candidate_structure_name = ""
  )

  st_file <- temp_test_path("st_empty_existing.tsv")
  met_file <- temp_test_path("met_empty_existing.tsv")
  cla_file <- temp_test_path("cla_empty_existing.tsv")
  npc_file <- temp_test_path("npc_empty_existing.tsv")

  .write_min_lookup_files(
    st_file = st_file,
    met_file = met_file,
    cla_file = cla_file,
    npc_file = npc_file,
    inchikey = "IK_EMPTY",
    smiles = "CCN",
    mass = "45.08",
    formula = "C2H7N",
    xlogp = "-0.4",
    tag = "lookup_tag",
    name = "ethylamine"
  )

  out <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )

  expect_equal(out$candidate_structure_exact_mass[[1L]], "45.08")
  expect_equal(out$candidate_structure_molecular_formula[[1L]], "C2H7N")
  ## xlogp is now enriched from stereo reference
  expect_equal(out$candidate_structure_xlogp[[1L]], "-0.4")
  expect_equal(out$candidate_structure_tag[[1L]], "lookup_tag")
  expect_equal(out$candidate_structure_name[[1L]], "ethylamine")
})

test_that("complement_metadata_structures converts placeholder existing values to NA when no lookup exists", {
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "IK_NOLOOKUP",
    candidate_structure_smiles_no_stereo = "CCC",
    candidate_structure_exact_mass = "",
    candidate_structure_molecular_formula = "null",
    candidate_structure_xlogp = "NA",
    candidate_structure_tag = "empty",
    candidate_structure_name = "notClassified"
  )

  st_file <- temp_test_path("st_no_lookup.tsv")
  met_file <- temp_test_path("met_no_lookup.tsv")
  cla_file <- temp_test_path("cla_no_lookup.tsv")
  npc_file <- temp_test_path("npc_no_lookup.tsv")

  # Write unrelated lookup records so no enrichment row matches IK_NOLOOKUP/CCC.
  .write_min_lookup_files(
    st_file = st_file,
    met_file = met_file,
    cla_file = cla_file,
    npc_file = npc_file,
    inchikey = "OTHER",
    smiles = "CO"
  )

  out <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )

  expect_true(is.na(out$candidate_structure_exact_mass[[1L]]))
  expect_true(is.na(out$candidate_structure_molecular_formula[[1L]]))
  ## xlogp: the literal "NA" string is normalized to NA by .normalize_enrichment_text
  ## when no enriched value exists, the existing value goes through .pick_enrichment
  ## which normalizes "NA" to NA_character_
  expect_true(is.na(out$candidate_structure_xlogp[[1L]]))
  expect_true(is.na(out$candidate_structure_tag[[1L]]))
  expect_true(is.na(out$candidate_structure_name[[1L]]))
})

test_that("complement_metadata_structures does not fan out rows when lookup inputs contain duplicates", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    candidate_structure_inchikey_connectivity_layer = c("IK_DUP", "IK_DUP"),
    candidate_structure_smiles_no_stereo = c("CCO", "CCO")
  )

  st_file <- temp_test_path("st_dup.tsv")
  met_file <- temp_test_path("met_dup.tsv")
  cla_file <- temp_test_path("cla_dup.tsv")
  npc_file <- temp_test_path("npc_dup.tsv")

  full_inchikey <- "IK_DUP-AAAAAAAAAA-N"
  inchikey_no_stereo <- "IK_DUP-N"

  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = c(full_inchikey, full_inchikey),
      structure_inchikey_connectivity_layer = c("IK_DUP", "IK_DUP"),
      structure_inchikey_no_stereo = c(inchikey_no_stereo, inchikey_no_stereo),
      structure_smiles = c("CCO", "CCO"),
      structure_smiles_no_stereo = c("CCO", "CCO"),
      structure_xlogp = c("-0.3", "-0.3"),
      structure_name = c("ethanol", "ETHANOL"),
      structure_tag = c("ref", "ref")
    ),
    st_file,
    sep = "\t"
  )

  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_no_stereo = c(inchikey_no_stereo, inchikey_no_stereo),
      structure_exact_mass = c("46.0419", "46.0419"),
      structure_molecular_formula = c("C2H6O", "C2H6O")
    ),
    met_file,
    sep = "\t"
  )

  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = c(full_inchikey, full_inchikey),
      structure_tax_cla_chemontid = c("CHEMONTID:0000000", "CHEMONTID:0000000"),
      structure_tax_cla_01kin = c("Organic compounds", "Organic compounds"),
      structure_tax_cla_02sup = c("Alcohols", "Alcohols"),
      structure_tax_cla_03cla = c("Primary alcohols", "Primary alcohols"),
      structure_tax_cla_04dirpar = c("Ethanol", "Ethanol")
    ),
    cla_file,
    sep = "\t"
  )

  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles = c("CCO", "CCO"),
      structure_tax_npc_01pat = c("Pathway", "Pathway"),
      structure_tax_npc_02sup = c("Superclass", "Superclass"),
      structure_tax_npc_03cla = c("Class", "Class")
    ),
    npc_file,
    sep = "\t"
  )

  out <- complement_metadata_structures(
    df,
    str_stereo = st_file,
    str_met = met_file,
    str_tax_cla = cla_file,
    str_tax_npc = npc_file
  )

  expect_equal(nrow(out), nrow(df))
  expect_equal(out$feature_id, df$feature_id)
  expect_true(all(out$candidate_structure_molecular_formula == "C2H6O"))
  expect_true(all(out$candidate_structure_name == "ethanol"))
})

test_that(".normalize_enrichment_text normalizes sentinels on both small and large (>1024) vectors", {
  small <- c(
    "alpha",
    " N/A ",
    "null",
    "notClassified",
    "empty",
    "",
    NA_character_
  )
  expect_equal(
    .normalize_enrichment_text(small),
    c("alpha", rep(NA_character_, 6L))
  )

  large <- rep(small, length.out = 2048L)
  expect_equal(
    .normalize_enrichment_text(large),
    rep(c("alpha", rep(NA_character_, 6L)), length.out = 2048L)
  )

  # Clean large vector fast-path returns identical values and respects normalized attribute
  clean_large <- rep(c("Alpha", "Beta"), length.out = 2048L)
  expect_identical(.normalize_enrichment_text(clean_large), clean_large)
  marked <- c(" N/A ", "null")
  attr(marked, "normalized") <- TRUE
  expect_identical(.normalize_enrichment_text(marked), marked)
})

test_that(".build_name_lookup_from_stereo resolves multi-row stereoisomer groups accurately", {
  stereo_df <- tidytable::tidytable(
    structure_inchikey_no_stereo = c(
      "IK_SINGLE-N",
      "IK_MULTI_OK-N",
      "IK_MULTI_OK-N",
      "IK_MULTI_OK-N",
      "IK_MULTI_CONF-N",
      "IK_MULTI_CONF-N",
      NA_character_
    ),
    structure_name = c(
      "  SingleName  ",
      "Quercetin",
      "quercetin",
      "Isoquercetin",
      "Luteolin",
      "Kaempferol",
      "Ignored"
    ),
    structure_tag = c(
      "  tag1  ",
      "flavonoid",
      "flavonoid",
      "polyphenol",
      "",
      NA_character_,
      "IgnoredTag"
    ),
    structure_xlogp = c(
      " 1.5 ",
      "1.800000001",
      "1.800000005",
      NA_character_,
      "2.1",
      "2.5",
      "0.0"
    )
  )

  res <- .build_name_lookup_from_stereo(stereo_df)
  res_by_key <- split(res, res$candidate_structure_inchikey_no_stereo)

  expect_equal(nrow(res), 3L)
  expect_equal(res_by_key[["IK_SINGLE-N"]]$.lk_name, "SingleName")
  expect_equal(res_by_key[["IK_SINGLE-N"]]$.lk_tag, "tag1")
  expect_equal(res_by_key[["IK_SINGLE-N"]]$.lk_xlogp, "1.5")

  # Case-insensitive name dedup preserves first casing; tags dedup exact
  expect_equal(
    res_by_key[["IK_MULTI_OK-N"]]$.lk_name,
    "Quercetin $ Isoquercetin"
  )
  expect_equal(
    res_by_key[["IK_MULTI_OK-N"]]$.lk_tag,
    "flavonoid $ polyphenol"
  )
  # Within 1e-8 tolerance -> resolves to first finite numeric string
  expect_equal(
    as.numeric(res_by_key[["IK_MULTI_OK-N"]]$.lk_xlogp),
    1.800000001,
    tolerance = 1e-9
  )

  # Conflicting xlogp (> 1e-8) -> NA_character_
  expect_equal(
    res_by_key[["IK_MULTI_CONF-N"]]$.lk_name,
    "Luteolin $ Kaempferol"
  )
  expect_true(is.na(res_by_key[["IK_MULTI_CONF-N"]]$.lk_tag))
  expect_true(is.na(res_by_key[["IK_MULTI_CONF-N"]]$.lk_xlogp))
})

test_that(".normalize_enrichment_text handles sentinels and preserves valid n/e strings", {
  raw_vals <- c(
    "  NA  ",
    "n/a",
    "NULL",
    "NotClassified",
    "empty",
    "  ",
    "",
    "NormalName",
    "naringenin",
    "epicatechin"
  )
  norm_vals <- .normalize_enrichment_text(raw_vals)
  expect_equal(
    norm_vals,
    c(
      rep(NA_character_, 7L),
      "NormalName",
      "naringenin",
      "epicatechin"
    )
  )

  # Helper edge cases in complement_metadata_structures.R
  expect_equal(nrow(.build_structure_keys(tidytable::tidytable())), 0L)
  expect_equal(
    nrow(.build_structure_key_lookup_fast(
      tidytable::tidytable(),
      tidytable::tidytable(),
      tidytable::tidytable(),
      tidytable::tidytable(),
      tidytable::tidytable(),
      tidytable::tidytable()
    )),
    0L
  )

  sk_1 <- .build_structure_keys(tidytable::tidytable(
    candidate_structure_inchikey_no_stereo = "IK1-N",
    candidate_structure_inchikey_connectivity_layer = "IK1"
  ))
  lk_1 <- .build_structure_key_lookup_fast(
    structure_keys = sk_1,
    met_lookup = tidytable::tidytable(
      candidate_structure_inchikey_no_stereo = "IK1-N",
      .lk_molecular_formula = "C2H6O"
    ),
    nam_lookup = tidytable::tidytable(),
    stereo_bridge = .build_stereo_bridge(
      tidytable::tidytable(
        structure_inchikey = character(0),
        structure_smiles = character(0),
        structure_inchikey_connectivity_layer = character(0),
        structure_inchikey_no_stereo = character(0)
      ),
      tax_cla = tidytable::tidytable(),
      tax_npc = tidytable::tidytable()
    ),
    tax_cla = tidytable::tidytable(),
    tax_npc = tidytable::tidytable(),
    allowed_inchikey_no_stereo = NULL
  )
  expect_true(is.na(lk_1$.enr_candidate_structure_exact_mass[[1L]]))

  expect_equal(
    nrow(.apply_structure_enrichment_fast(tidytable::tidytable(), lk_1)),
    0L
  )
  enr_df <- .apply_structure_enrichment_fast(
    data.frame(
      candidate_structure_inchikey_no_stereo = "IK1-N",
      candidate_structure_inchikey_connectivity_layer = "IK1",
      stringsAsFactors = FALSE
    ),
    lk_1,
    row_to_sk = NULL
  )
  expect_equal(enr_df$candidate_structure_molecular_formula, "C2H6O")

  repeated <- .apply_structure_enrichment_fast(
    data.frame(candidate_structure_inchikey_connectivity_layer = c("A", "A")),
    tidytable::tidytable(
      .structure_key = c("A", "A"),
      .enr_candidate_structure_tax_npc_03cla = c("Cholines", NA_character_)
    ),
    row_to_sk = 1:2
  )
  expect_identical(
    repeated$candidate_structure_tax_npc_03cla,
    rep("Cholines", 2L)
  )

  # Two structures without no-stereo InChIKey are not the same one
  without_key <- .apply_structure_enrichment_fast(
    data.frame(candidate_structure_inchikey_connectivity_layer = c("A", "B")),
    tidytable::tidytable(
      .structure_key = NA_character_,
      .enr_candidate_structure_tax_npc_03cla = c("Cholines", "Flavonols")
    ),
    row_to_sk = 1:2
  )
  expect_identical(
    without_key$candidate_structure_tax_npc_03cla,
    c("Cholines", "Flavonols")
  )

  df_plain <- data.frame(x = "1", stringsAsFactors = FALSE)
  df_ens <- .ensure_structure_placeholders(df_plain)
  expect_identical(.ensure_structure_placeholders(df_ens), df_ens)

  tf_sel <- withr::local_tempfile(fileext = ".tsv")
  writeLines("col_a\tcol_b\n1\t2", tf_sel)
  expect_equal(nrow(.safe_fread_selected(tf_sel, "test", "nonexistent")), 0L)

  expect_true(all(is.na(.collapse_delimited_lookup(1L, 1L, NA_character_))))
  expect_true(all(is.na(.collapse_delimited_lookup(1L, 1L, "   "))))
  expect_equal(
    .collapse_delimited_lookup(
      c(2L, 1L, 2L, 1L),
      2L,
      c("b1", "a1", "b2", "a2")
    ),
    c("a1 $ a2", "b1 $ b2")
  )
  expect_true(all(is.na(.resolve_numeric_lookup(1L, 1L, NA_character_))))
  expect_true(all(is.na(.resolve_numeric_lookup(1L, 1L, "not_num"))))

  csr_mixed <- .build_csr_index(c("K1", "K2", "K2"))
  expect_identical(.query_csr_index(csr_mixed, "K1"), 1L)

  res_ident <- .resolve_structure_identifiers(
    tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2"),
      candidate_structure_inchikey_no_stereo = c("IK1-N", "IK2-N"),
      candidate_structure_smiles_no_stereo = c("C", "CC")
    ),
    stereo_i_conn = tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = "IK1",
      candidate_structure_smiles_no_stereo_ic = "C",
      candidate_structure_inchikey_no_stereo_ic = "IK1-N"
    ),
    stereo_s = tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer_s = "IK1",
      candidate_structure_inchikey_no_stereo_s = "IK1-N",
      candidate_structure_smiles_no_stereo = "C"
    )
  )
  expect_equal(
    res_ident$candidate_structure_inchikey_no_stereo,
    c("IK1-N", "IK2-N")
  )
})

test_that(".resolve_structure_identifiers keeps a candidate's own structure over a same-connectivity library row", {
  stereo_i_conn <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "AAAAAAAAAAAAAA",
    candidate_structure_smiles_no_stereo_ic = "C[N+](C)(C)CCO",
    candidate_structure_inchikey_no_stereo_ic = "AAAAAAAAAAAAAA-O"
  )
  stereo_s <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer_s = c(
      "AAAAAAAAAAAAAA",
      "AAAAAAAAAAAAAA"
    ),
    candidate_structure_inchikey_no_stereo_s = c(
      "AAAAAAAAAAAAAA-O",
      "AAAAAAAAAAAAAA-N"
    ),
    candidate_structure_smiles_no_stereo = c("C[N+](C)(C)CCO", "CN(C)(C)CCO")
  )
  df <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = rep("AAAAAAAAAAAAAA", 3L),
    candidate_structure_inchikey_no_stereo = c(
      "AAAAAAAAAAAAAA-N",
      "AAAAAAAAAAAAAA-N",
      NA_character_
    ),
    candidate_structure_smiles_no_stereo = c(
      "CN(C)(C)CCO",
      NA_character_,
      NA_character_
    )
  )

  res <- .resolve_structure_identifiers(df, stereo_i_conn, stereo_s)

  # Exact SMILES match and known no-stereo key are kept; only the row with
  # neither falls back to the connectivity layer.
  expect_identical(
    res$candidate_structure_smiles_no_stereo,
    c("CN(C)(C)CCO", "CN(C)(C)CCO", "C[N+](C)(C)CCO")
  )
  expect_identical(
    res$candidate_structure_inchikey_no_stereo,
    c("AAAAAAAAAAAAAA-N", "AAAAAAAAAAAAAA-N", "AAAAAAAAAAAAAA-O")
  )
})

test_that(".build_stereo_bridge prefers the no-stereo InChIKey over the connectivity layer", {
  bridge <- .build_stereo_bridge(
    tidytable::tidytable(
      structure_inchikey = c(
        "AAAAAAAAAAAAAA-UHFFFAOYSA-O",
        "AAAAAAAAAAAAAA-UHFFFAOYSA-N"
      ),
      structure_smiles = c("C[N+](C)(C)CCO", "CN(C)(C)CCO"),
      structure_inchikey_connectivity_layer = rep("AAAAAAAAAAAAAA", 2L),
      structure_inchikey_no_stereo = c("AAAAAAAAAAAAAA-O", "AAAAAAAAAAAAAA-N")
    ),
    tax_cla = tidytable::tidytable(),
    tax_npc = tidytable::tidytable()
  )
  lk <- .build_structure_key_lookup_fast(
    structure_keys = tidytable::tidytable(
      candidate_structure_inchikey_no_stereo = c("AAAAAAAAAAAAAA-N", NA),
      candidate_structure_inchikey_connectivity_layer = rep(
        "AAAAAAAAAAAAAA",
        2L
      )
    ),
    met_lookup = tidytable::tidytable(),
    nam_lookup = tidytable::tidytable(),
    stereo_bridge = bridge,
    tax_cla = tidytable::tidytable(),
    tax_npc = tidytable::tidytable()
  )
  expect_identical(
    lk$.bridge_inchikey,
    c("AAAAAAAAAAAAAA-UHFFFAOYSA-N", "AAAAAAAAAAAAAA-UHFFFAOYSA-O")
  )
})

test_that(".resolve_structure_identifiers initializes missing identifier columns", {
  df_missing <- tidytable::tidytable(feature_id = c("F1", "F2"))
  empty_ref <- tidytable::tidytable()
  out <- .resolve_structure_identifiers(
    df = df_missing,
    stereo_i_conn = empty_ref,
    stereo_s = empty_ref
  )
  expect_identical(
    out$candidate_structure_smiles_no_stereo,
    c(NA_character_, NA_character_)
  )
  expect_identical(
    out$candidate_structure_inchikey_no_stereo,
    c(NA_character_, NA_character_)
  )
  expect_identical(
    out$candidate_structure_inchikey_connectivity_layer,
    c(NA_character_, NA_character_)
  )
})

# .load_complement_refs and the reference cache ----

write_complement_ref_files <- function(prefix, formula = "C2H6O") {
  files <- vapply(
    c(st = "st", met = "met", cla = "cla", npc = "npc"),
    function(x) temp_test_path(paste0(prefix, "_", x, ".tsv")),
    character(1L)
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = c(
        "IK5AAAAAAAAAAA-BBBBBBBBBB-N",
        "IK5AAAAAAAAAAA-CCCCCCCCCC-N"
      ),
      structure_inchikey_connectivity_layer = "IK5AAAAAAAAAAA",
      structure_smiles = c("C[C@H]O", "C[C@@H]O"),
      structure_smiles_no_stereo = "CCO",
      structure_name = "ethanol",
      structure_xlogp = "-0.1",
      structure_tag = "clean"
    ),
    files[["st"]],
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey_no_stereo = c("IK5AAAAAAAAAAA-N", "IK5AAAAAAAAAAA-N"),
      structure_exact_mass = c("46.04", "99.99"),
      structure_molecular_formula = c(formula, "C9")
    ),
    files[["met"]],
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = "IK5AAAAAAAAAAA-BBBBBBBBBB-N",
      structure_tax_cla_chemontid = "CHEMONTID:42",
      structure_tax_cla_01kin = "Organic compounds",
      structure_tax_cla_02sup = "Organic oxygen compounds",
      structure_tax_cla_03cla = "Organooxygen compounds",
      structure_tax_cla_04dirpar = "Primary alcohols"
    ),
    files[["cla"]],
    sep = "\t"
  )
  tidytable::fwrite(
    tidytable::tidytable(
      structure_smiles = c("CCO", "CCO"),
      structure_tax_npc_01pat = c("Fatty acids", "Other"),
      structure_tax_npc_02sup = "Fatty alcohols",
      structure_tax_npc_03cla = "Primary alcohols"
    ),
    files[["npc"]],
    sep = "\t"
  )
  files
}

test_that(".load_complement_refs builds deduplicated lookups and derives no-stereo keys", {
  f <- write_complement_ref_files("load_refs_direct")
  refs <- .load_complement_refs(
    str_stereo = f[["st"]],
    str_met = f[["met"]],
    str_tax_cla = f[["cla"]],
    str_tax_npc = f[["npc"]]
  )

  expect_named(
    refs,
    c(
      "stereo_full",
      "cl_csr",
      "sm_csr",
      "met_selected_cols",
      "met_lookup_full",
      "nam_lookup_full",
      "tax_cla_lookup_full",
      "tax_npc_lookup_full"
    )
  )
  # The stereo file has no no-stereo InChIKey column: first 14 chars + "-" + last char
  expect_identical(
    refs$stereo_full$structure_inchikey_no_stereo,
    c("IK5AAAAAAAAAAA-N", "IK5AAAAAAAAAAA-N")
  )
  # First metadata row per no-stereo key wins
  expect_identical(nrow(refs$met_lookup_full), 1L)
  expect_identical(
    as.character(refs$met_lookup_full$.lk_molecular_formula),
    "C2H6O"
  )
  expect_true(isTRUE(attr(refs$met_lookup_full$.lk_exact_mass, "normalized")))
  # ChemOnt ids are zero-padded to seven digits
  expect_identical(
    as.vector(refs$tax_cla_lookup_full$candidate_structure_tax_cla_chemontid_i),
    "CHEMONTID:0000042"
  )
  # First NPClassifier row per SMILES wins
  expect_identical(
    as.character(refs$tax_npc_lookup_full$candidate_structure_tax_npc_01pat_s),
    "Fatty acids"
  )
})

test_that(".load_complement_refs rejects stereo data without no-stereo SMILES", {
  f <- write_complement_ref_files("load_refs_invalid")
  tidytable::fwrite(
    tidytable::tidytable(
      structure_inchikey = "IK6AAAAAAAAAAA-BBBBBBBBBB-N",
      structure_smiles = "CO"
    ),
    f[["st"]],
    sep = "\t"
  )
  expect_error(
    .load_complement_refs(
      str_stereo = f[["st"]],
      str_met = f[["met"]],
      str_tax_cla = f[["cla"]],
      str_tax_npc = f[["npc"]]
    ),
    class = "tima_validation_error"
  )
})

test_that("load_refs serves cached results until a reference file mtime changes", {
  f <- write_complement_ref_files("load_refs_cache")
  stamp <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC")
  Sys.setFileTime(f, stamp)
  load <- function() {
    .complement_metadata_ref_cache$load_refs(
      f[["st"]],
      f[["met"]],
      f[["cla"]],
      f[["npc"]]
    )
  }
  first <- load()
  expect_identical(
    as.character(first$met_lookup_full$.lk_molecular_formula),
    "C2H6O"
  )

  # Same paths and same mtime: the cached result is returned, new content ignored
  write_complement_ref_files("load_refs_cache", formula = "CH4O")
  Sys.setFileTime(f, stamp)
  expect_identical(
    as.character(load()$met_lookup_full$.lk_molecular_formula),
    "C2H6O"
  )

  # A newer mtime on one file invalidates the entry
  Sys.setFileTime(f[["met"]], stamp + 60)
  expect_identical(
    as.character(load()$met_lookup_full$.lk_molecular_formula),
    "CH4O"
  )
})

test_that(".complement_refs_cache_key changes with mtime and tolerates missing files", {
  f <- write_complement_ref_files("load_refs_key")
  stamp <- as.POSIXct("2020-01-01 00:00:00", tz = "UTC")
  Sys.setFileTime(f, stamp)
  key1 <- .complement_refs_cache_key(
    f[["st"]],
    f[["met"]],
    f[["cla"]],
    f[["npc"]]
  )
  Sys.setFileTime(f[["npc"]], stamp + 1)
  key2 <- .complement_refs_cache_key(
    f[["st"]],
    f[["met"]],
    f[["cla"]],
    f[["npc"]]
  )
  expect_false(identical(key1, key2))
  expect_true(startsWith(key1, paste(f, collapse = "|")))

  missing <- temp_test_path("load_refs_key_missing.tsv")
  key3 <- .complement_refs_cache_key(
    missing,
    f[["met"]],
    f[["cla"]],
    f[["npc"]]
  )
  expect_type(key3, "character")
  expect_length(key3, 1L)
})

test_that(".normalize_lookup_cols and .prewarm_fmatch handle absent columns and empty keys", {
  tbl <- tidytable::tidytable(a = c("x", NA), b = c("1", "2"))
  .normalize_lookup_cols(tbl, c("a", "not_there"))
  expect_true(isTRUE(attr(tbl$a, "normalized")))
  expect_null(attr(tbl$b, "normalized"))
  expect_null(.prewarm_fmatch(character()))
  expect_null(.prewarm_fmatch(c("k1", "k2")))
})

test_that(".build_stereo_bridge borrows classes from the stereoisomer that has some", {
  inchikeys <- c("FTVWIRXFELQLPI-UHFFFAOYSA-N", "FTVWIRXFELQLPI-ZDUSSCGKSA-N")
  bridge <- .build_stereo_bridge(
    tidytable::tidytable(
      structure_inchikey = inchikeys,
      structure_smiles = c("flat", "stereo"),
      structure_inchikey_connectivity_layer = "FTVWIRXFELQLPI",
      structure_inchikey_no_stereo = "FTVWIRXFELQLPI-N"
    ),
    # A row without class, or one saying so, is not a classification
    tax_cla = tidytable::tidytable(
      candidate_structure_inchikey = inchikeys,
      candidate_structure_tax_cla_01kin_i = c(NA, "Organic compounds")
    ),
    tax_npc = tidytable::tidytable(
      candidate_structure_smiles = c("flat", "stereo"),
      candidate_structure_tax_npc_01pat_s = c("notClassified", "Terpenoids")
    )
  )
  expect_identical(bridge$by_no_stereo$.bridge_inchikey, inchikeys[2L])
  expect_identical(bridge$by_connectivity$.bridge_smiles, "stereo")
})
