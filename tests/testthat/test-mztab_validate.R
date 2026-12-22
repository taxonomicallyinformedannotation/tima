library(testthat)

test_that("validate_mztab_tables accepts official mzTab-M file with SML rows", {
  mztab_file <- resolve_fixture_path(
    "mztab/example_study_variable_group.mztab"
  )

  tabs <- read_mztab_tables(mztab_file)
  expect_no_error(validate_mztab_tables(tabs, strict = FALSE))
})

test_that("validate_mztab_tables strict mode accepts official file with SME rows", {
  mztab_file <- resolve_fixture_path(
    "mztab/manual_null_null_lipidomics.mztab"
  )

  tabs <- read_mztab_tables(mztab_file)
  expect_gt(nrow(tabs$sme), 0L)
  expect_no_error(validate_mztab_tables(tabs, strict = TRUE))
})

test_that("validate_mztab_tables strict mode fails when required SME columns are missing", {
  base_file <- resolve_fixture_path(
    "mztab/example_study_variable_group.mztab"
  )
  tabs <- read_mztab_tables(base_file)

  required_sme <- get_mztab_required_columns()$SME
  expect_gt(length(required_sme), 1L)

  # Construct a one-row SME table with all required columns, then drop one.
  good_sme <- as.data.frame(
    as.list(rep("1", length(required_sme))),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  names(good_sme) <- required_sme

  tabs$sme <- good_sme
  expect_no_error(validate_mztab_tables(tabs, strict = TRUE))

  tabs$sme <- good_sme[, -1, drop = FALSE]
  expect_error(
    validate_mztab_tables(tabs, strict = TRUE),
    regexp = "Missing required columns in SME section",
    class = "tima_validation_error"
  )
})

test_that("validate_mztab_tables fails when MTD section is missing", {
  bad_file <- temp_test_path("bad_no_mtd.mztab")
  writeLines(
    c(
      "SMH\tSML_ID\texp_mass_to_charge",
      "SML\t1\t123.45"
    ),
    bad_file
  )

  tabs <- read_mztab_tables(bad_file)

  expect_error(
    validate_mztab_tables(tabs),
    regexp = "metadata section",
    class = "tima_validation_error"
  )
})

test_that("validate_mztab_tables strict mode rejects invalid mzTab-version format", {
  mztab_file <- resolve_fixture_path("mztab/example_study_variable_group.mztab")
  tabs <- read_mztab_tables(mztab_file)

  idx <- which(tabs$metadata$key == "mzTab-version")
  expect_true(length(idx) >= 1L)
  tabs$metadata$value[[idx[[1L]]]] <- "2.1-M"

  expect_error(
    validate_mztab_tables(tabs, strict = TRUE),
    regexp = "Invalid mzTab-version format",
    class = "tima_validation_error"
  )
})

test_that("validate_mztab_tables strict mode rejects incomplete cv registry blocks", {
  mztab_file <- resolve_fixture_path("mztab/example_study_variable_group.mztab")
  tabs <- read_mztab_tables(mztab_file)

  tabs$metadata <- tabs$metadata |>
    tidytable::bind_rows(tidytable::tidytable(
      key = "cv[99]-label",
      value = "TESTCV"
    ))

  expect_error(
    validate_mztab_tables(tabs, strict = TRUE),
    regexp = "Incomplete CV registry entries",
    class = "tima_validation_error"
  )
})

test_that("validate_mztab_tables strict mode rejects unknown cross-section reference IDs", {
  mztab_file <- resolve_fixture_path("mztab/manual_null_null_lipidomics.mztab")
  tabs <- read_mztab_tables(mztab_file)
  expect_gt(nrow(tabs$sml), 0L)
  expect_gt(nrow(tabs$smf), 0L)

  tabs$sml$SMF_ID_REFS[[1L]] <- "999999"

  expect_error(
    validate_mztab_tables(tabs, strict = TRUE),
    regexp = "unknown SMF_ID",
    class = "tima_validation_error"
  )
})

test_that("validate_mztab_tables strict mode enforces SMF ambiguity code formalism", {
  mztab_file <- resolve_fixture_path("mztab/manual_null_null_lipidomics.mztab")
  tabs <- read_mztab_tables(mztab_file)

  if (nrow(tabs$sml) > 0L && "SMF_ID_REFS" %in% names(tabs$sml)) {
    tabs$sml$SMF_ID_REFS <- "1"
  }
  if (nrow(tabs$sml) > 0L && "SME_ID_REFS" %in% names(tabs$sml)) {
    tabs$sml$SME_ID_REFS <- "1|2"
  }

  tabs$smf <- tidytable::tidytable(
    SMF_ID = "1",
    exp_mass_to_charge = "100",
    charge = "1",
    SME_ID_REFS = "1|2",
    SME_ID_REF_ambiguity_code = "null"
  )
  tabs$sme <- tidytable::tidytable(
    SME_ID = c("1", "2"),
    evidence_input_id = c("1", "1"),
    database_identifier = c("A", "B"),
    exp_mass_to_charge = c("100", "100"),
    charge = c("1", "1"),
    theoretical_mass_to_charge = c("100", "100"),
    spectra_ref = c("null", "null"),
    identification_method = c(
      "[, , spectral library matching, ]",
      "[, , spectral library matching, ]"
    ),
    ms_level = c(
      "[MS, MS:1000580, MS2 spectrum, ]",
      "[MS, MS:1000580, MS2 spectrum, ]"
    ),
    rank = c("1", "2")
  )

  expect_error(
    validate_mztab_tables(tabs, strict = TRUE),
    regexp = "SME_ID_REF_ambiguity_code",
    class = "tima_validation_error"
  )
})

test_that("validate_mztab_tables strict mode enforces SML pipe-aligned ambiguity fields", {
  mztab_file <- resolve_fixture_path("mztab/manual_null_null_lipidomics.mztab")
  tabs <- read_mztab_tables(mztab_file)
  expect_gt(nrow(tabs$sml), 0L)

  tabs$sml$database_identifier[[1L]] <- "CHEBI:1|HMDB:2"
  tabs$sml$chemical_formula[[1L]] <- "C1H2"
  tabs$sml$smiles[[1L]] <- "CC|CO"
  tabs$sml$inchi[[1L]] <- "null|null"
  tabs$sml$chemical_name[[1L]] <- "a|b"
  tabs$sml$uri[[1L]] <- "https://example.org/a|https://example.org/b"
  tabs$sml$adduct_ions[[1L]] <- "[M+H]+|[M+Na]+"

  expect_error(
    validate_mztab_tables(tabs, strict = TRUE),
    regexp = "ambiguity alignment",
    class = "tima_validation_error"
  )
})

test_that("validate_required_cols returns early for empty data frames", {
  fn <- get(".validate_required_cols", envir = asNamespace("tima"))
  expect_invisible(fn(tidytable::tidytable(), c("a", "b"), "SML"))
})

test_that("mztab metadata helpers handle missing and malformed values", {
  get_meta <- get(".mztab_get_metadata_value", envir = asNamespace("tima"))
  parse_ver <- get(".mztab_parse_version", envir = asNamespace("tima"))

  meta <- tidytable::tidytable(
    key = c("mzTab-version", "cv[1]-label"),
    value = c("2.1.0-M", "TEST")
  )

  expect_identical(get_meta(meta, "mzTab-version"), "2.1.0-M")
  expect_true(is.na(get_meta(meta, "missing-key")))
  expect_null(parse_ver(NA_character_))
  expect_null(parse_ver(""))
  expect_null(parse_ver("2.1-M"))
  expect_identical(parse_ver("2.1.0-M"), c(major = 2L, minor = 1L, patch = 0L))
})

test_that("mztab metadata semantics warn on missing recommended fields", {
  fn <- get(".mztab_validate_metadata_semantics", envir = asNamespace("tima"))
  meta <- tidytable::tidytable(
    key = c("mzTab-version", "mzTab-mode"),
    value = c("2.1.0-M", "Summary")
  )

  expect_no_error(fn(meta, strict = FALSE))
})

test_that("mztab cv registry helper is a no-op when no labels exist", {
  fn <- get(".mztab_validate_cv_registry", envir = asNamespace("tima"))
  meta <- tidytable::tidytable(
    key = c("mzTab-version", "mzTab-mode"),
    value = c("2.1.0-M", "Summary")
  )
  expect_no_error(fn(meta, strict = TRUE))
})

test_that("mztab cv registry helper warns in non-strict mode", {
  fn <- get(".mztab_validate_cv_registry", envir = asNamespace("tima"))
  meta <- tidytable::tidytable(
    key = c("cv[1]-label", "cv[1]-full_name"),
    value = c("TEST", "Test Name")
  )

  expect_no_error(fn(meta, strict = FALSE))
})

test_that("mztab reference helpers filter nulls", {
  miss <- get(".mztab_missing_ref_ids", envir = asNamespace("tima"))

  expect_identical(miss(c("1|2", "null", NA_character_, ""), c("1", "3")), "2")
})

test_that("mztab reference integrity helper warns in non-strict mode", {
  fn <- get(".mztab_validate_reference_integrity", envir = asNamespace("tima"))

  tabs <- list(
    sml = tidytable::tidytable(
      SMF_ID_REFS = "999",
      SME_ID_REFS = "888",
      database_identifier = "CHEBI:1",
      chemical_formula = "C1H2",
      smiles = "CC",
      inchi = "null",
      chemical_name = "name",
      uri = "uri",
      adduct_ions = "[M+H]+"
    ),
    smf = tidytable::tidytable(
      SMF_ID = "1",
      SME_ID_REFS = "888"
    ),
    sme = tidytable::tidytable(SME_ID = "1")
  )

  expect_no_error(fn(tabs, strict = FALSE))
})

test_that("validate_mztab_tables rejects missing mzTab-version before deeper checks", {
  tabs <- list(
    metadata = tidytable::tidytable(
      key = "mzTab-type",
      value = "Quantification"
    ),
    sml = tidytable::tidytable(SML_ID = "1"),
    smf = tidytable::tidytable(SMF_ID = "1"),
    sme = tidytable::tidytable()
  )

  expect_error(
    validate_mztab_tables(tabs),
    regexp = "Missing required mzTab metadata field: mzTab-version",
    class = "tima_validation_error"
  )
})

test_that("validate_mztab_tables rejects empty SML and SMF sections", {
  tabs <- list(
    metadata = tidytable::tidytable(
      key = c("mzTab-version", "mzTab-type"),
      value = c("2.1.0-M", "Quantification")
    ),
    sml = tidytable::tidytable(),
    smf = tidytable::tidytable(),
    sme = tidytable::tidytable()
  )

  expect_error(
    validate_mztab_tables(tabs),
    regexp = "must contain SML and/or SMF rows",
    class = "tima_validation_error"
  )
})

test_that("validate_mztab_tables non-strict mode warns on missing SME columns", {
  tabs <- list(
    metadata = tidytable::tidytable(
      key = c("mzTab-version", "mzTab-type"),
      value = c("2.1.0-M", "Quantification")
    ),
    sml = tidytable::tidytable(SML_ID = "1"),
    smf = tidytable::tidytable(SMF_ID = "1", exp_mass_to_charge = "100"),
    sme = tidytable::tidytable(SME_ID = "1")
  )

  expect_no_error(validate_mztab_tables(tabs, strict = FALSE))
})

test_that("mztab reference integrity validates single-ref SMF ambiguity code and comma refs", {
  fn <- get(".mztab_validate_reference_integrity", envir = asNamespace("tima"))
  miss <- get(".mztab_missing_ref_ids", envir = asNamespace("tima"))

  expect_identical(
    miss(c("1, 2", " 3|4 ", "null", "NA", ""), c("1", "2", "3")),
    "4"
  )

  tabs_bad_single <- list(
    sml = tidytable::tidytable(),
    smf = tidytable::tidytable(
      SMF_ID = "1",
      SME_ID_REFS = "10",
      SME_ID_REF_ambiguity_code = "1"
    ),
    sme = tidytable::tidytable(SME_ID = "10")
  )
  expect_error(
    fn(tabs_bad_single, strict = TRUE),
    regexp = "SME_ID_REF_ambiguity_code",
    class = "tima_validation_error"
  )

  # Additional edge cases in mztab_validate.R
  tbl_or_empty <- get(".mztab_table_or_empty", envir = asNamespace("tima"))
  expect_equal(nrow(tbl_or_empty(NULL)), 0L)
  expect_equal(nrow(tbl_or_empty(list(a = 1:2))), 2L)
  expect_equal(nrow(tbl_or_empty(123)), 0L)

  get_meta <- get(".mztab_get_metadata_value", envir = asNamespace("tima"))
  expect_true(is.na(get_meta(tidytable::tidytable(), "mzTab-version")))

  val_sem <- get(
    ".mztab_validate_metadata_semantics",
    envir = asNamespace("tima")
  )
  expect_error(
    val_sem(
      tidytable::tidytable(key = "mzTab-version", value = "1.0.0-M"),
      strict = TRUE
    ),
    regexp = "Unsupported mzTab-version",
    class = "tima_validation_error"
  )

  val_cv <- get(".mztab_validate_cv_registry", envir = asNamespace("tima"))
  expect_invisible(val_cv(tidytable::tidytable(other = "x"), strict = TRUE))

  expect_identical(miss(character(0), "1"), character(0))
  expect_identical(miss(c("|", ","), "1"), character(0))

  # Strict errors on SML unknown SME_ID_REFS and SMF unknown SME_ID_REFS, and non-strict SML pipe mismatch warning
  expect_error(
    fn(
      list(
        sml = tidytable::tidytable(SME_ID_REFS = "999"),
        smf = tidytable::tidytable(),
        sme = tidytable::tidytable(SME_ID = "1")
      ),
      strict = TRUE
    ),
    regexp = "SML references unknown SME_ID",
    class = "tima_validation_error"
  )
  expect_error(
    fn(
      list(
        sml = tidytable::tidytable(),
        smf = tidytable::tidytable(SME_ID_REFS = "999"),
        sme = tidytable::tidytable(SME_ID = "1")
      ),
      strict = TRUE
    ),
    regexp = "SMF references unknown SME_ID",
    class = "tima_validation_error"
  )
  expect_no_error(
    fn(
      list(
        sml = tidytable::tidytable(
          database_identifier = "A|B",
          chemical_formula = "C1",
          smiles = "C|CC",
          inchi = "null|null",
          chemical_name = "a|b",
          uri = "u1|u2",
          adduct_ions = "[M+H]+|[M+Na]+"
        ),
        smf = tidytable::tidytable(),
        sme = tidytable::tidytable()
      ),
      strict = FALSE
    )
  )
})

test_that(".mztab_missing_ref_ids handles all-null vectors and reference integrity accepts non-character aligned columns", {
  miss <- get(".mztab_missing_ref_ids", envir = asNamespace("tima"))
  expect_identical(
    miss(c("null", "", NA_character_), c("1", "2")),
    character(0)
  )
  expect_setequal(miss(c("1|2", "3"), character(0)), c("1", "2", "3"))
  expect_setequal(miss(c("1|2", "3"), NULL), c("1", "2", "3"))

  fn <- get(".mztab_validate_reference_integrity", envir = asNamespace("tima"))
  expect_no_error(
    fn(
      list(
        sml = tidytable::tidytable(
          database_identifier = "A",
          chemical_formula = "CH4",
          smiles = "C",
          inchi = "null",
          chemical_name = "Methane",
          uri = "u1",
          theoretical_neutral_mass = 16.0313
        ),
        smf = tidytable::tidytable(),
        sme = tidytable::tidytable()
      ),
      strict = TRUE
    )
  )
})

## Stage helpers ----

test_that(".mztab_reference_issue bundles message and fix", {
  issue_fn <- get(".mztab_reference_issue", envir = asNamespace("tima"))
  expect_identical(issue_fn("m", "f"), list(msg = "m", fix = "f"))
})

test_that(".mztab_report_reference_issue ignores NULL, warns or aborts", {
  report <- get(".mztab_report_reference_issue", envir = asNamespace("tima"))
  expect_false(report(NULL, strict = TRUE))
  issue <- list(msg = "Broken refs", fix = "Fix refs")
  expect_true(report(issue, strict = FALSE))
  expect_error(
    report(issue, strict = TRUE),
    "Broken refs",
    class = "tima_validation_error"
  )
})

test_that(".mztab_check_id_refs reports unknown IDs and skips missing inputs", {
  check <- get(".mztab_check_id_refs", envir = asNamespace("tima"))
  from <- tidytable::tidytable(SMF_ID_REFS = c("1|7", "9"))
  to <- tidytable::tidytable(SMF_ID = c("1", "2"))

  issue <- check(from, to, "SML", "SMF", "SMF_ID_REFS", "SMF_ID")
  expect_identical(issue$msg, "SML references unknown SMF_ID(s): 9, 7")
  expect_identical(
    issue$fix,
    "Ensure SML SMF_ID_REFS only contains SMF_ID values present in SMF"
  )

  ok_from <- tidytable::tidytable(SMF_ID_REFS = "1|2")
  expect_null(check(ok_from, to, "SML", "SMF", "SMF_ID_REFS", "SMF_ID"))
  expect_null(
    check(tidytable::tidytable(), to, "SML", "SMF", "SMF_ID_REFS", "SMF_ID")
  )
  expect_null(
    check(to, to, "SML", "SMF", "SMF_ID_REFS", "SMF_ID")
  )

  # Exact column lookup must not partially match SMF_ID_REFS as SMF_ID
  to_partial <- tidytable::tidytable(SMF_ID_REFS = c("1", "2"))
  issue_partial <- check(
    from,
    to_partial,
    "SML",
    "SMF",
    "SMF_ID_REFS",
    "SMF_ID"
  )
  expect_identical(
    issue_partial$msg,
    "SML references unknown SMF_ID(s): 9, 1, 7"
  )
})

test_that(".mztab_count_pipe_parts counts parts per value", {
  count <- get(".mztab_count_pipe_parts", envir = asNamespace("tima"))
  expect_identical(
    count(c("a|b|c", "a", NA_character_, "a|b"), 4L),
    c(3L, 1L, 1L, 2L)
  )
  expect_identical(count(c(1.5, 2), 2L), c(1L, 1L))
  expect_identical(count(character(0), 0L), integer(0))
})

test_that(".mztab_check_sml_alignment flags misaligned pipe fields", {
  check <- get(".mztab_check_sml_alignment", envir = asNamespace("tima"))
  sml <- tidytable::tidytable(
    database_identifier = "A|B",
    chemical_formula = "CH4|C2H6",
    smiles = "C|CC",
    inchi = "null",
    chemical_name = "x|y",
    uri = "u1|u2"
  )
  issue <- check(sml)
  expect_identical(
    issue$msg,
    paste0(
      "Invalid SML multi-candidate ambiguity alignment: ",
      "pipe-separated identifier fields must be cardinality-aligned"
    )
  )
  expect_identical(
    issue$fix,
    paste0(
      "Align pipe-separated counts across database_identifier, ",
      "chemical_formula, smiles, inchi, chemical_name, uri"
    )
  )

  sml$inchi <- "i1|i2"
  expect_null(check(sml))
  expect_null(check(tidytable::tidytable(database_identifier = "A")))
  expect_null(check(tidytable::tidytable()))
})

test_that(".mztab_count_sme_refs counts distinct references per row", {
  count <- get(".mztab_count_sme_refs", envir = asNamespace("tima"))
  expect_identical(
    count(c("1|2", "1, 1", "3", "null", NA_character_, "", " | null")),
    c(2L, 1L, 1L, 0L, 0L, 0L, 0L)
  )
  expect_identical(count(character(0)), integer(0))
})

test_that(".mztab_check_sme_ambiguity enforces code semantics", {
  check <- get(".mztab_check_sme_ambiguity", envir = asNamespace("tima"))
  ok <- tidytable::tidytable(
    SME_ID_REFS = c("1|2", "3"),
    SME_ID_REF_ambiguity_code = c("2", "null")
  )
  expect_null(check(ok))

  bad <- ok
  bad$SME_ID_REF_ambiguity_code <- c("null", "1")
  issue <- check(bad)
  expect_identical(
    issue$fix,
    "Set SME_ID_REF_ambiguity_code according to SME_ID_REFS cardinality"
  )
  expect_match(issue$msg, "multi-ref rows must use 1/2/3", fixed = TRUE)

  expect_null(check(tidytable::tidytable(SME_ID_REFS = "1|2")))
  expect_null(check(tidytable::tidytable()))
})

test_that(".mztab_validate_reference_integrity aborts on the first issue in order", {
  fn <- get(".mztab_validate_reference_integrity", envir = asNamespace("tima"))
  tabs <- list(
    sml = tidytable::tidytable(SMF_ID_REFS = "9", SME_ID_REFS = "8"),
    smf = tidytable::tidytable(SMF_ID = "1", SME_ID_REFS = "7"),
    sme = tidytable::tidytable(SME_ID = "1")
  )
  expect_error(
    fn(tabs, strict = TRUE),
    "SML references unknown SMF_ID(s): 9",
    fixed = TRUE,
    class = "tima_validation_error"
  )
  tabs$sml$SMF_ID_REFS <- "1"
  expect_error(
    fn(tabs, strict = TRUE),
    "SML references unknown SME_ID(s): 8",
    fixed = TRUE,
    class = "tima_validation_error"
  )
  tabs$sml$SME_ID_REFS <- "1"
  expect_error(
    fn(tabs, strict = TRUE),
    "SMF references unknown SME_ID(s): 7",
    fixed = TRUE,
    class = "tima_validation_error"
  )
})

test_that("validate_mztab_tables warns on mztabm syntax/structure errors only in strict mode", {
  mztab_file <- resolve_fixture_path("mztab/example_study_variable_group.mztab")
  tabs <- read_mztab_tables(mztab_file)
  attr(tabs, ".mztab_findings") <- data.frame(
    code = c("MZT-S001", "MZT-W001", "MZT-M001"),
    severity = c("error", "warning", "error"),
    layer = c("syntax", "structure", "semantic"),
    location = c("line 3", "line 4", "line 5"),
    summary = c("bad syntax", "minor note", "semantic note"),
    stringsAsFactors = FALSE
  )

  rec <- new.env(parent = emptyenv())
  rec$msgs <- character(0)
  capture_warn <- function(msg, ...) {
    rec$msgs <- c(rec$msgs, if (...length() > 0L) sprintf(msg, ...) else msg)
    invisible(NULL)
  }

  with_mocked_bindings(
    log_warn = capture_warn,
    validate_mztab_tables(tabs, strict = TRUE)
  )
  expect_true(any(grepl(
    "mztabm reported 1 syntax/structure error\\(s\\); first: MZT-S001 \\(line 3\\): bad syntax",
    rec$msgs
  )))

  rec$msgs <- character(0)
  with_mocked_bindings(
    log_warn = capture_warn,
    validate_mztab_tables(tabs, strict = FALSE)
  )
  expect_false(any(grepl("mztabm reported", rec$msgs, fixed = TRUE)))

  attr(tabs, ".mztab_findings") <- data.frame(
    code = c("MZT-W001", "MZT-M001"),
    severity = c("warning", "error"),
    layer = c("structure", "semantic"),
    location = c("line 4", "line 5"),
    summary = c("minor note", "semantic note"),
    stringsAsFactors = FALSE
  )
  rec$msgs <- character(0)
  with_mocked_bindings(
    log_warn = capture_warn,
    validate_mztab_tables(tabs, strict = TRUE)
  )
  expect_false(any(grepl("mztabm reported", rec$msgs, fixed = TRUE)))
})
