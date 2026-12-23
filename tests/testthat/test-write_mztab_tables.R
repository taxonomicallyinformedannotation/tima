# Test Suite: write_mztab_tables ----
# Tests for internal mzTab table serialization helpers in write_mztab_tables.R

library(testthat)

ns <- asNamespace("tima")
mztab_expand_summarized <- get(".mztab_expand_summarized", envir = ns)

# ── .mztab_expand_summarized ──────────────────────────────────────────────────

test_that(".mztab_expand_summarized returns unchanged df when no pipe-sep columns", {
  df <- data.frame(
    feature_id = c("f1", "f2"),
    candidate_score = c("0.8", "0.7"),
    stringsAsFactors = FALSE
  )
  result <- mztab_expand_summarized(df)
  expect_equal(nrow(result), 2L)
  expect_equal(result$feature_id, c("f1", "f2"))
})

test_that(".mztab_expand_summarized expands pipe-separated candidate columns", {
  df <- data.frame(
    feature_id = c("f1"),
    candidate_smiles = c("CC|CCC"),
    rank_1 = c("1|2"),
    stringsAsFactors = FALSE
  )
  result <- mztab_expand_summarized(df)
  expect_equal(nrow(result), 2L)
  expect_equal(result$feature_id, c("f1", "f1"))
  expect_equal(trimws(result$candidate_smiles), c("CC", "CCC"))
})

test_that(".mztab_expand_summarized handles rows with and without pipe", {
  df <- data.frame(
    feature_id = c("f1", "f2"),
    candidate_smiles = c("CC|CCC", "CCC"),
    stringsAsFactors = FALSE
  )
  result <- mztab_expand_summarized(df)
  expect_equal(nrow(result), 3L)
})

test_that(".mztab_expand_summarized pads shorter multi-value rows with NA", {
  df <- data.frame(
    feature_id = c("f1", "f2"),
    candidate_smiles = c("CC|CCC", "DDD"),
    rank_final = c("1|2", "1"),
    score_final = c("0.8|0.7", "0.6"),
    stringsAsFactors = FALSE
  )

  result <- mztab_expand_summarized(df)

  expect_equal(nrow(result), 3L)
  expect_equal(result$feature_id, c("f1", "f1", "f2"))
  expect_equal(result$candidate_smiles, c("CC", "CCC", "DDD"))
  expect_equal(result$rank_final, c("1", "2", "1"))
  expect_equal(result$score_final, c("0.8", "0.7", "0.6"))
})

test_that(".mztab_expand_summarized returns df unchanged when no candidate/rank/score cols", {
  df <- data.frame(
    feature_id = c("f1"),
    mz = c(100.0),
    stringsAsFactors = FALSE
  )
  result <- mztab_expand_summarized(df)
  expect_equal(nrow(result), 1L)
  expect_equal(result$feature_id, "f1")
})

mztab_build_smf <- get(".mztab_build_smf", envir = ns)
mztab_build_sme <- get(".mztab_build_sme", envir = ns)
mztab_build_sml <- get(".mztab_build_sml", envir = ns)

test_that(".mztab_build_smf preserves feature-level metadata and defaults", {
  results <- data.frame(
    feature_id = c("F1", "F1", "F2"),
    feature_mz = c("100.0", "100.0", "200.0"),
    feature_rt = c("1.2", "1.2", "2.3"),
    component_id = c("C1", "C1", "C2"),
    candidates_evaluated = c("2", "2", "1"),
    stringsAsFactors = FALSE
  )

  smf <- mztab_build_smf(results)

  expect_equal(nrow(smf), 2L)
  expect_equal(smf$feature_id, c("F1", "F2"))
  expect_equal(smf$opt_global_component_id, c("C1", "C2"))
  expect_equal(smf$SMF_ID, c("1", "2"))
  expect_false("SML_ID_REFS" %in% names(smf))
  expect_equal(smf$exp_mass_to_charge, c("100", "200"))
})

test_that(".mztab_build_sme handles empty and populated annotation tables", {
  empty_smf <- data.frame(
    SMF_ID = character(0),
    SML_ID_REFS = character(0),
    SME_ID_REFS = character(0),
    SME_ID_REF_ambiguity_code = character(0),
    exp_mass_to_charge = character(0),
    charge = character(0),
    retention_time_in_seconds = character(0),
    feature_id = character(0),
    stringsAsFactors = FALSE
  )

  empty_sme <- mztab_build_sme(
    results = data.frame(feature_id = character(0), stringsAsFactors = FALSE),
    smf_table = empty_smf
  )

  expect_equal(nrow(empty_sme), 0L)

  results <- data.frame(
    feature_id = c("F1", "F1"),
    feature_mz = c("100.1", "100.1"),
    candidate_structure_name = c("CmpdA", "CmpdB"),
    candidate_structure_molecular_formula = c("C10H10", "C11H12"),
    candidate_structure_smiles_no_stereo = c("CCO", "CCN"),
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2"),
    candidate_structure_exact_mass = c("100.1", "101.1"),
    candidate_adduct = c("[M+H]+", "[M+Na]+"),
    candidate_library = c("spectral", "spectral"),
    rank_final = c("1", "2"),
    score_final = c("0.9", "0.1"),
    score_biological = c("0.8", "0.05"),
    score_chemical = c("0.7", "0.02"),
    stringsAsFactors = FALSE
  )

  smf <- data.frame(
    SMF_ID = "1",
    SML_ID_REFS = NA_character_,
    SME_ID_REFS = NA_character_,
    SME_ID_REF_ambiguity_code = "null",
    exp_mass_to_charge = "100.1",
    charge = "null",
    retention_time_in_seconds = "null",
    feature_id = "F1",
    stringsAsFactors = FALSE
  )

  sme <- mztab_build_sme(results, smf)

  expect_equal(nrow(sme), 2L)
  expect_equal(sme$evidence_input_id, c("1", "1"))
  expect_equal(sme$rank, c("1", "2"))
  expect_equal(sme$chemical_name, c("CmpdA", "CmpdB"))
  expect_equal(sme$adduct_ion, c("[M+H]1+", "[M+Na]1+"))
  expect_false("id_confidence_measure[4]" %in% names(sme))
})

test_that(".mztab_build_sml emits one row per feature and aligns ambiguity values", {
  smf <- data.frame(
    SMF_ID = c("1", "2"),
    SML_ID_REFS = NA_character_,
    SME_ID_REFS = NA_character_,
    SME_ID_REF_ambiguity_code = "null",
    exp_mass_to_charge = c("100.0", "200.0"),
    charge = "null",
    retention_time_in_seconds = c("72", "144"),
    feature_id = c("F1", "F2"),
    stringsAsFactors = FALSE
  )

  sme <- data.frame(
    SME_ID = c(1L, 2L),
    evidence_input_id = c("1", "1"),
    database_identifier = c("IK1", "IK2"),
    chemical_formula = c("C10H10", "C11H12"),
    smiles = c("CCO", "CCN"),
    inchi = c("null", "null"),
    chemical_name = c("CmpdA", "CmpdB"),
    uri = c("null", "null"),
    derivatized_form = c("null", "null"),
    adduct_ion = c("[M+H]+", "[M+Na]+"),
    exp_mass_to_charge = c("100.0", "100.0"),
    charge = c("1", "1"),
    theoretical_mass_to_charge = c("100.0", "101.0"),
    spectra_ref = c("null", "null"),
    identification_method = c(
      "[MS, MS:1002825, spectral library match, ]",
      "[MS, MS:1002825, spectral library match, ]"
    ),
    ms_level = c(
      "[MS, MS:1000579, MS1 spectrum, ]",
      "[MS, MS:1000579, MS1 spectrum, ]"
    ),
    rank = c("1", "2"),
    `id_confidence_measure[1]` = c("0.9", "0.1"),
    `id_confidence_measure[2]` = c("null", "null"),
    `id_confidence_measure[3]` = c("null", "null"),
    feature_id = c("F1", "F1"),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  sml <- mztab_build_sml(
    results = data.frame(
      feature_id = "F1",
      candidate_structure_exact_mass = "100.1",
      score_final = "0.9",
      stringsAsFactors = FALSE
    ),
    smf_table = smf,
    sme_table = sme
  )

  expect_equal(nrow(sml), 1L)
  expect_equal(sml$SMF_ID_REFS, "1")
  expect_false("SME_ID_REFS" %in% names(sml))
  expect_equal(sml$chemical_name, "CmpdA|CmpdB")
  expect_equal(sml$adduct_ions, "[M+H]1+|[M+Na]1+")
  expect_equal(sml$best_id_confidence_value, "0.9")
})

test_that(".mztab_build_sml returns a skeleton row for empty SME data", {
  sml <- mztab_build_sml(
    results = data.frame(feature_id = character(0), stringsAsFactors = FALSE),
    smf_table = data.frame(
      SMF_ID = "1",
      feature_id = "F1",
      stringsAsFactors = FALSE
    ),
    sme_table = tidytable::tidytable(
      SME_ID = integer(0),
      feature_id = character(0),
      stringsAsFactors = FALSE
    )
  )

  expect_equal(nrow(sml), 1L)
  expect_equal(sml$SMF_ID_REFS, "1")
  expect_false("SME_ID_REFS" %in% names(sml))
  expect_equal(sml$database_identifier, "null")
})

test_that(".mztab_compute_theoretical_neutral_mass returns 'null' when no feature_ids match", {
  res_src <- tidytable::tidytable(
    feature_id = "F_OTHER",
    candidate_structure_exact_mass = "180.0634"
  )
  expect_identical(
    .mztab_compute_theoretical_neutral_mass(res_src, c("F1", "F2")),
    c("null", "null")
  )
})

test_that(".mztab_expand_summarized skips multi-DOI occurrence metadata and sanitizes formulas", {
  df <- data.frame(
    feature_id = "F1",
    feature_mz = "521.1396",
    candidate_structure_name = "Anthocyanin",
    candidate_structure_molecular_formula = "C24H25O13+",
    candidate_structure_organism_occurrence_reference = "10.1021/a | 10.1021/b ",
    rank_final = "1",
    score_final = "0.7",
    stringsAsFactors = FALSE
  )
  exp_df <- mztab_expand_summarized(df)
  expect_equal(nrow(exp_df), 1L)
  sme <- mztab_build_sme(
    exp_df,
    data.frame(SMF_ID = "1", feature_id = "F1", stringsAsFactors = FALSE)
  )
  expect_identical(sme$chemical_formula, "C24H25O13")
  expect_identical(.mztab_sanitize_formula("bad formula!"), "null")
  expect_identical(.mztab_escape("  trimmed\tval  "), "trimmed val")
})

test_that(".mztab_expand_summarized handles non-character/factor candidate cols and format utils handle empty/invalid inputs", {
  df <- data.frame(
    feature_id = "F1",
    candidate_structure_name = as.Date("2026-01-01"),
    stringsAsFactors = FALSE
  )
  expect_identical(nrow(mztab_expand_summarized(df)), 1L)

  expect_identical(.mztab_format_decimal(numeric(0)), character(0))
  expect_identical(.mztab_normalize_adduct(character(0)), character(0))
  expect_identical(
    .mztab_normalize_adduct(c("no_brackets", "[INVALID]+")),
    c("null", "null")
  )
  expect_identical(.mztab_prefix_db_id(character(0)), character(0))
  expect_identical(.mztab_sanitize_formula(character(0)), character(0))
})

test_that(".mztab_build_sml falls back to name+formula exact mass lookup and .mztab_format_spectra_ref formats MS:1000777, MS:1001508, and strict_int", {
  smf <- data.frame(
    SMF_ID = "1",
    feature_id = "F1",
    stringsAsFactors = FALSE
  )
  sme <- data.frame(
    SME_ID = "1",
    feature_id = "F1",
    database_identifier = "CUSTOM:999",
    chemical_formula = "C6H12O6",
    smiles = "OCC1OC(O)C(O)C(O)C1O",
    inchi = "InChI=1S/C6H12O6/c7-1-2-3(8)4(9)5(10)6(11)12-2/h2-11H,1H2",
    chemical_name = "Glucose",
    uri = "https://example.org/glucose",
    adduct_ion = "[M+H]+",
    identification_method = "[, , TIMA, ]",
    `id_confidence_measure[1]` = "0.9",
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  results <- data.frame(
    feature_id = "F1",
    candidate_structure_exact_mass = "180.0634",
    candidate_structure_inchikey_connectivity_layer = "WQZGKKKJIJFFOK",
    candidate_structure_name = "Glucose",
    candidate_structure_molecular_formula = "C6H12O6",
    score_final = "0.9",
    stringsAsFactors = FALSE
  )
  sml <- mztab_build_sml(results = results, smf_table = smf, sme_table = sme)
  expect_identical(sml$theoretical_neutral_mass, "180.0634")

  fmt_ref <- get(".mztab_format_spectra_ref", envir = ns)
  expect_identical(
    fmt_ref(
      c("10", "spec_42", "no_digits"),
      c("1", "2", "3"),
      ms_run_id_format = "[MS, MS:1000777, spectrum identifier nativeID format, ]"
    ),
    c("ms_run[1]:spectrum=10", "ms_run[1]:spectrum=42", "ms_run[1]:spectrum=1")
  )
  expect_identical(
    fmt_ref(
      "7",
      "1",
      ms_run_id_format = "[MS, MS:1001508, Agilent MassHunter nativeID format, ]"
    ),
    "ms_run[1]:scanId=7"
  )
  expect_identical(
    fmt_ref(
      c("spec_42", "no_digits"),
      c("1", "2"),
      ms_run_id_format = "[MS, MS:1000774, multiple peak list nativeID format, ]"
    ),
    c("ms_run[1]:index=42", "ms_run[1]:index=1")
  )
})

## Stage helpers ----

test_that(".mztab_safe_scalar fills absent columns and normalizes present ones", {
  safe_scalar <- get(".mztab_safe_scalar", envir = ns)
  expect_identical(safe_scalar(NULL, n = 3L), rep("null", 3L))
  expect_identical(safe_scalar(character(0), n = 2L), c("null", "null"))
  expect_identical(safe_scalar(c("a", NA, ""), n = 99L), c("a", "null", "null"))
  expect_identical(safe_scalar(c(1.5, NA), n = 2L), c("1.5", "null"))
})

test_that(".mztab_sme_annotated_rows keeps rows with an annotation signal", {
  annotated_rows <- get(".mztab_sme_annotated_rows", envir = ns)
  ann <- data.frame(
    feature_id = c("F1", "F2", "F3"),
    candidate_structure_name = c("A", "NA", ""),
    score_final = c(NA, NA, 0.4),
    stringsAsFactors = FALSE
  )
  out <- annotated_rows(ann)
  expect_identical(out$feature_id, c("F1", "F3"))

  all_kept <- annotated_rows(ann[c(1L, 3L), ])
  expect_identical(all_kept, ann[c(1L, 3L), ])

  none <- data.frame(
    feature_id = c("F1", "F2"),
    candidate_adduct = c("null", NA),
    stringsAsFactors = FALSE
  )
  expect_null(annotated_rows(none))
  expect_null(annotated_rows(data.frame(feature_id = "F1")))
})

test_that(".mztab_sme_theoretical_mz computes m/z only for valid mass-adduct pairs", {
  theoretical_mz <- get(".mztab_sme_theoretical_mz", envir = ns)
  # [M+H]+ of 100: 100 + 1.007276 (proton) = 101.007276
  out <- theoretical_mz(
    exact_mass_raw = c(100, 100, NA, 0, 100),
    adduct_raw = c("[M+H]+", "[M+H]+", "[M+H]+", "[M+H]+", "null")
  )
  expect_identical(out, c("101.007276", "101.007276", "null", "null", "null"))
  expect_identical(theoretical_mz(numeric(0), character(0)), character(0))
})

test_that(".mztab_sme_ms_level maps only the TIMA MS1 library to ms level 1", {
  ms_level <- get(".mztab_sme_ms_level", envir = ns)
  expect_identical(
    ms_level(c("TIMA MS1", "MS1QuantDB", "tima ms1", "null")),
    c(
      "[MS, MS:1000511, ms level, 1]",
      "[MS, MS:1000511, ms level, 2]",
      "[MS, MS:1000511, ms level, 1]",
      "[MS, MS:1000511, ms level, 2]"
    )
  )
  # ifelse() on zero-length input yields logical(0); callers never pass it.
  expect_length(ms_level(character(0)), 0L)
})

test_that(".mztab_sme_identifiers prefixes InChIKeys or resolves via xrefs", {
  identifiers <- get(".mztab_sme_identifiers", envir = ns)
  no_xrefs <- identifiers(
    inchikey_col = c("AAAA", "null", "CHEBI:1"),
    uri_col = c("u1", "null", "null"),
    xrefs_index = NULL
  )
  expect_identical(
    no_xrefs$database_identifier,
    c("IK:AAAA", "null", "CHEBI:1")
  )
  expect_identical(no_xrefs$uri, c("u1", "null", "null"))

  # Non-empty index without a hit: identifiers become "null", URIs keep
  # their own value and "null" URIs take the (null) xref URI.
  unmatched <- identifiers(
    inchikey_col = c("AAAA", "BBBB"),
    uri_col = c("null", "u2"),
    xrefs_index = list(ZZZZ = data.frame())
  )
  expect_identical(unmatched$database_identifier, c("null", "null"))
  expect_identical(unmatched$uri, c("null", "u2"))
})

test_that(".mztab_sme_evidence_input_id maps features to SMF_IDs", {
  evidence_input_id <- get(".mztab_sme_evidence_input_id", envir = ns)
  smf <- data.frame(SMF_ID = c("1", "2"), feature_id = c("F1", "F2"))
  expect_identical(
    evidence_input_id(c("F2", "F9", "F1"), smf),
    c("2", "null", "1")
  )
  expect_identical(evidence_input_id(character(0), smf), character(0))
})

test_that(".mztab_sme_append_extra_cols appends unconsumed columns as opt_", {
  append_extra <- get(".mztab_sme_append_extra_cols", envir = ns)
  sme <- data.frame(SME_ID = 1:2, rank = c("1", "2"))
  ann <- data.frame(
    feature_id = c("F1", "F1"),
    feature_rt = c("1", "1"),
    candidate_structure_inchikey_connectivity_layer = c("IK1", "IK2"),
    "My Note" = c("x", NA),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  out <- append_extra(sme, ann, xrefs_index = NULL)
  expect_identical(colnames(out), c("SME_ID", "rank", "opt_global_my_note"))
  expect_identical(out$opt_global_my_note, c("x", "null"))

  with_xrefs <- append_extra(sme, ann, xrefs_index = list(IK1 = NULL))
  expect_identical(
    colnames(with_xrefs),
    c(
      "SME_ID",
      "rank",
      "opt_global_candidate_structure_inchikey_connectivity_layer",
      "opt_global_my_note"
    )
  )

  nothing_extra <- append_extra(sme, ann[, 1:2], xrefs_index = NULL)
  expect_identical(nothing_extra, sme)
})

test_that(".mztab_sml_skeleton builds all-null rows or the empty schema", {
  skeleton <- get(".mztab_sml_skeleton", envir = ns)
  sk <- skeleton(n_sk = 2L, smf_id_refs = c("1", "2"))
  expect_identical(sk$SML_ID, c("1", "2"))
  expect_identical(sk$SMF_ID_REFS, c("1", "2"))
  expect_identical(sk$reliability, c("null", "null"))
  expect_identical(ncol(sk), 16L)

  empty <- skeleton(n_sk = 0L, smf_id_refs = character(0))
  expect_identical(nrow(empty), 0L)
  expect_identical(colnames(empty), colnames(sk))
})

test_that(".mztab_sml_sme_columns normalizes the SME vectors", {
  sme_columns <- get(".mztab_sml_sme_columns", envir = ns)
  sme_src <- data.frame(
    database_identifier = c("IK:A", NA),
    chemical_formula = c("C6H12O6", ""),
    smiles = c("C", "null"),
    inchi = c(NA, "InChI=1S"),
    chemical_name = c("glucose", NA),
    uri = c("u", NA),
    adduct_ion = c("[M+H]+", "junk"),
    identification_method = c("m1", NA),
    "id_confidence_measure[1]" = c("0.5", "null"),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  cols <- sme_columns(sme_src)
  expect_identical(cols$db, c("IK:A", "null"))
  expect_identical(cols$cf, c("C6H12O6", "null"))
  expect_identical(cols$inchi, c("null", "InChI=1S"))
  expect_identical(cols$cn, c("glucose", "null"))
  expect_identical(cols$ad, c("[M+H]1+", "null"))
  expect_identical(cols$method, c("m1", "null"))
  expect_identical(cols$score_raw, c(0.5, NA_real_))
})

test_that(".mztab_sml_sme_neutral_mass matches by InChIKey, then name+formula, then feature", {
  sme_neutral_mass <- get(".mztab_sml_sme_neutral_mass", envir = ns)
  results_src <- data.frame(
    feature_id = c("F1", "F2"),
    candidate_structure_exact_mass = c("180.0634", "120"),
    candidate_structure_inchikey_connectivity_layer = c("AAAA", NA),
    candidate_structure_name = c("glc", "x"),
    candidate_structure_molecular_formula = c("C6H12O6", "C8H8"),
    stringsAsFactors = FALSE
  )
  cols <- list(
    db = c("IK:AAAA", "null", "null"),
    cn = c("null", "x", "other"),
    cf = c("null", "C8H8", "C1")
  )
  # Row 1: InChIKey hit; row 2: name+formula hit; row 3: feature fallback.
  out <- sme_neutral_mass(
    results_src = results_src,
    sme_fids_chr = c("F1", "F2", "F3"),
    cols = cols,
    fid_idx = 1:3,
    theoretical_neutral_mass = c("180.0634", "120", "99")
  )
  expect_identical(out, c("180.0634", "120", "99"))

  # Without exact masses in the results, every row takes its feature's mass.
  no_mass <- sme_neutral_mass(
    results_src = data.frame(feature_id = "F1"),
    sme_fids_chr = c("F1", "F1"),
    cols = cols,
    fid_idx = c(1L, 1L),
    theoretical_neutral_mass = "50"
  )
  expect_identical(no_mass, c("50", "50"))
})

test_that(".mztab_sml_single_rows orders one SME row per feature", {
  single_rows <- get(".mztab_sml_single_rows", envir = ns)
  cols <- list(
    db = c("IK:B", "IK:A"),
    cf = c("C2", "C1"),
    sm = c("CC", "C"),
    inchi = c("null", "null"),
    cn = c("b", "a"),
    ur = c("null", "null"),
    ad = c("[M+H]1+", "null"),
    method = c(
      "[, , spectral library matching, ]",
      "[, , exact mass database search, ]"
    ),
    score_raw = c(0.9, NA)
  )
  # SME rows are (F2, F1): fid_idx = c(2, 1) puts row 2 first.
  out <- single_rows(
    fid_idx = c(2L, 1L),
    n_fids = 2L,
    smf_id_refs = c("10", "20"),
    sme_em_vec = c("2", "1"),
    cols = cols,
    best_icm_param = "ICM"
  )
  expect_identical(out$SML_ID, c("1", "2"))
  expect_identical(out$SMF_ID_REFS, c("10", "20"))
  expect_identical(out$database_identifier, c("IK:A", "IK:B"))
  expect_identical(out$theoretical_neutral_mass, c("1", "2"))
  expect_identical(out$best_id_confidence_value, c("null", "0.9"))
  expect_identical(out$best_id_confidence_measure, c("null", "ICM"))
  expect_identical(out$reliability, c("3", "2"))
  expect_identical(out[["abundance_assay[1]"]], c("null", "null"))
})

test_that(".mztab_build_smf writes retention time in seconds from minutes", {
  smf <- mztab_build_smf(data.frame(
    feature_id = c("F1", "F2"),
    feature_mz = c(200.5, 300.25),
    feature_rt = c(1.5, 0.25)
  ))
  expect_identical(smf$retention_time_in_seconds, c("90", "15"))
  expect_identical(smf$exp_mass_to_charge, c("200.5", "300.25"))
})
