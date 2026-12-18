library(testthat)

build_meta <- .mztab_build_metadata_table
write_meta <- .mztab_write_metadata
write_section <- .mztab_write_section
opt_colname <- .mztab_opt_colname

test_that(".mztab_opt_colname normalizes names", {
  expect_equal(opt_colname("Candidate Score!"), "opt_global_candidate_score")
  expect_equal(opt_colname("___"), "opt_global_extra")
})

test_that(".mztab_build_metadata_table includes mandatory keys", {
  sme <- tidytable::tidytable(`id_confidence_measure[1]` = "0.9")
  meta <- build_meta(
    mztab_id = "test_id",
    title = "Test",
    description = "Desc",
    software_version = "1.0.0",
    ms_run_location = "file://spectra.mzML",
    polarity = "positive",
    sample_name = "Sample A",
    publication = NULL,
    contact = NULL,
    xrefs_index = NULL,
    sme_table = sme,
    existing_metadata = NULL
  )
  expect_true(all(c("key", "value") %in% names(meta)))
  expect_true(any(meta$key == "mzTab-version"))
  expect_true(any(meta$key == "mzTab-ID"))
  expect_true(any(meta$key == "software[1]"))
  expect_true(any(meta$key == "ms_run[1]-location"))
})

test_that(".mztab_build_metadata_table respects existing metadata entries", {
  existing <- tidytable::tidytable(
    key = c("mzTab-version", "title"),
    value = c("custom", "Existing Title")
  )
  sme <- tidytable::tidytable(`id_confidence_measure[1]` = "0.9")
  meta <- build_meta(
    mztab_id = "id",
    title = "New Title",
    description = "Desc",
    software_version = "1.0.0",
    ms_run_location = "file://x",
    xrefs_index = NULL,
    sme_table = sme,
    existing_metadata = existing
  )
  expect_identical(
    meta$value[meta$key == "mzTab-version"][1],
    MZTAB_TERM_FALLBACKS$metadata$mzTab_version
  )
  expect_identical(meta$value[meta$key == "title"][1], "Existing Title")
})

test_that(".mztab_build_metadata_table uses shared mzTab term defaults", {
  sme <- tidytable::tidytable(`id_confidence_measure[1]` = "0.9")
  meta <- build_meta(
    mztab_id = "id",
    title = "Title",
    description = "Desc",
    software_version = "1.0.0",
    ms_run_location = "file://x",
    xrefs_index = NULL,
    sme_table = sme,
    existing_metadata = NULL
  )

  expect_equal(
    meta$value[meta$key == "quantification_method"][1],
    MZTAB_TERM_FALLBACKS$params$quantification$label_free
  )
  expect_equal(
    meta$value[meta$key == "sample[1]"][1],
    MZTAB_TERM_FALLBACKS$params$sample
  )
})

test_that(".mztab_write_metadata writes null for NA values", {
  meta <- tidytable::tidytable(
    key = c("a", "b"),
    value = c(NA_character_, "x")
  )
  out <- withr::local_tempfile(fileext = ".mztab")
  local({
    con <- file(out, open = "wt")
    on.exit(close(con))
    write_meta(con, meta)
  })

  txt <- readLines(out, warn = FALSE)
  expect_true(any(grepl("MTD\ta\tnull$", txt)))
  expect_true(any(grepl("MTD\tb\tx$", txt)))
})

test_that(".mztab_write_section writes header and rows without feature_id", {
  tbl <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    database_identifier = c("CHEBI:1", NA),
    chemical_name = c("A", "")
  )
  out <- withr::local_tempfile(fileext = ".mztab")
  local({
    con <- file(out, open = "wt")
    on.exit(close(con))
    write_section(con, "SMH", "SML", tbl)
  })

  txt <- readLines(out, warn = FALSE)
  expect_true(any(grepl("^SMH\tdatabase_identifier\tchemical_name$", txt)))
  expect_true(any(grepl("^SML\tCHEBI:1\tA$", txt)))
  expect_true(any(grepl("^SML\tnull\tnull$", txt)))
})

test_that(".mztab_write_section no-op on empty table", {
  tbl <- tidytable::tidytable(a = character(0))
  out <- withr::local_tempfile(fileext = ".mztab")
  con <- file(out, open = "wt")
  withr::defer(close(con))
  expect_invisible(write_section(con, "SMH", "SML", tbl))
})

test_that(".mztab_meta_* helpers cover null-set, remove, empty/non-numeric next_index, profiles, and fallback branches", {
  meta_set <- get(".mztab_meta_set", envir = asNamespace("tima"))
  meta_add <- get(".mztab_meta_add", envir = asNamespace("tima"))
  meta_remove <- get(".mztab_meta_remove", envir = asNamespace("tima"))
  meta_next <- get(".mztab_meta_next_index", envir = asNamespace("tima"))
  add_header <- get(
    ".mztab_meta_add_header_and_cv",
    envir = asNamespace("tima")
  )
  catalog <- get(".mztab_schema_catalog", envir = asNamespace("tima"))("1.0.0")

  m0 <- meta_add(list(), "k1", "v1")
  expect_identical(meta_set(m0, "k1", NULL)$env[["k1"]], "v1")
  m_rem <- meta_remove(m0, "k1")
  expect_identical(length(m_rem$order), 0L)

  expect_identical(meta_next(list(order = list()), "^cv\\[(\\d+)\\]"), 1L)
  m_bad <- meta_add(list(), "cv[abc]", "x")
  expect_identical(meta_next(m_bad, "^cv\\[(.+)\\]$"), 1L)

  cat_edam <- catalog
  cat_edam$terms$cv_registry <- c(
    list(list(
      label = "EDAM",
      full_name = "EDAM",
      version = "1",
      uri = "https://edamontology.org"
    )),
    catalog$terms$cv_registry
  )
  m_mfe <- add_header(
    meta = list(),
    mztab_id = "id",
    title = "t",
    description = "d",
    publication = NULL,
    catalog = cat_edam,
    has_sml = FALSE,
    has_smf = TRUE,
    has_sme = TRUE
  )
  expect_identical(m_mfe$env[["mzTab-profile"]], "M+F+E")
  m_mf <- add_header(
    meta = list(),
    mztab_id = "id",
    title = "t",
    description = "d",
    publication = NULL,
    catalog = catalog,
    has_sml = FALSE,
    has_smf = TRUE,
    has_sme = FALSE
  )
  expect_identical(m_mf$env[["mzTab-profile"]], "M+F")
  m_ms <- add_header(
    meta = list(),
    mztab_id = "id",
    title = "t",
    description = "d",
    publication = NULL,
    catalog = catalog,
    has_sml = TRUE,
    has_smf = FALSE,
    has_sme = FALSE
  )
  expect_identical(m_ms$env[["mzTab-profile"]], "M+S")

  # Unknown polarity, study_variable[1]-assay_refs fallback, and existing db prefix skip
  existing_sv_dash <- tidytable::tidytable(
    key = c("study_variable[1]-assay_refs", "database[1]-prefix"),
    value = c("assay[1]", "CHEBI")
  )
  meta_sv_dash <- build_meta(
    mztab_id = "id",
    title = "t",
    description = "d",
    software_version = "1.0.0",
    ms_run_location = "file://x",
    polarity = "unknown_pol",
    xrefs_index = list(
      IK1 = data.frame(prefix = "chebi", id = "1", stringsAsFactors = FALSE)
    ),
    sme_table = tidytable::tidytable(`id_confidence_measure[1]` = "0.9"),
    existing_metadata = existing_sv_dash
  )
  expect_identical(
    meta_sv_dash$value[
      meta_sv_dash$key == "study_variable_group[1]-study_variable_refs"
    ][1L],
    "study_variable[1]"
  )

  # study_variable[1]extra triggers fallback "study_variable[1]"
  existing_sv_other <- tidytable::tidytable(
    key = "study_variable[1]extra",
    value = "x"
  )
  meta_sv_other <- build_meta(
    mztab_id = "id",
    title = "t",
    description = "d",
    software_version = "1.0.0",
    ms_run_location = "file://x",
    sme_table = tidytable::tidytable(`id_confidence_measure[1]` = "0.9"),
    existing_metadata = existing_sv_other
  )
  expect_identical(
    meta_sv_other$value[
      meta_sv_other$key == "study_variable_group[1]-study_variable_refs"
    ][1L],
    "study_variable[1]"
  )

  # .mztab_write_section coerces factor/logical columns via as.character()
  tbl_fac <- tidytable::tidytable(
    tag = factor(c("A", "B")),
    flag = c(TRUE, FALSE)
  )
  out_fac <- withr::local_tempfile(fileext = ".mztab")
  local({
    con <- file(out_fac, open = "wt")
    on.exit(close(con))
    write_section(con, "SMH", "SML", tbl_fac)
  })
  txt_fac <- readLines(out_fac, warn = FALSE)
  expect_true(any(grepl("^SML\tA\tTRUE$", txt_fac)))
})

## Stage helpers ----

mztab_meta_keys <- function(meta) unlist(meta$order, use.names = FALSE)

test_that(".mztab_meta_add_spec adds entries in order and skips NULL/existing", {
  m <- .mztab_meta_add(list(), "b", "old")
  m <- .mztab_meta_add_spec(m, list(a = "1", b = "new", c = NULL, d = "4"))
  expect_identical(mztab_meta_keys(m), c("b", "a", "d"))
  expect_identical(m$env[["b"]], "old")
  expect_identical(.mztab_meta_add_spec(list(), list()), list())
})

test_that(".mztab_meta_is_set and .mztab_meta_if_set treat NULL, empty and 'null' as unset", {
  expect_false(.mztab_meta_is_set(NULL))
  expect_false(.mztab_meta_is_set(""))
  expect_false(.mztab_meta_is_set("null"))
  expect_true(.mztab_meta_is_set("x"))
  expect_identical(.mztab_meta_if_set("x"), "x")
  expect_identical(.mztab_meta_if_set("x", "y", "z"), "y")
  expect_identical(.mztab_meta_if_set("null", "y", "z"), "z")
  expect_null(.mztab_meta_if_set("", stop("not evaluated")))
})

test_that(".mztab_meta_profile maps section flags to the mzTab-M profile", {
  expect_identical(.mztab_meta_profile(TRUE, TRUE, TRUE), "M+S+F+E")
  expect_identical(.mztab_meta_profile(TRUE, TRUE, FALSE), "M+S+F")
  expect_identical(.mztab_meta_profile(FALSE, TRUE, TRUE), "M+F+E")
  expect_identical(.mztab_meta_profile(FALSE, TRUE, FALSE), "M+F")
  expect_identical(.mztab_meta_profile(TRUE, FALSE, TRUE), "M+S")
  expect_identical(.mztab_meta_profile(FALSE, FALSE, TRUE), "M")
  expect_identical(.mztab_meta_profile(FALSE, FALSE, FALSE), "M")
})

test_that(".mztab_meta_values_matching returns named values or character(0)", {
  m <- .mztab_meta_add_spec(
    list(),
    list("cv[1]-label" = "MS", "cv[1]-uri" = "u", "cv[2]-label" = "UO")
  )
  expect_identical(
    .mztab_meta_values_matching(m, "^cv\\[\\d+\\]-label$"),
    c("cv[1]-label" = "MS", "cv[2]-label" = "UO")
  )
  expect_identical(.mztab_meta_values_matching(m, "^x$"), character(0))
  expect_identical(.mztab_meta_values_matching(list(), "^x$"), character(0))
})

test_that(".mztab_meta_indexed_spec and .mztab_meta_cv_wanted", {
  expect_identical(
    .mztab_meta_indexed_spec("cv", 3L, list("-label" = "MS", "-uri" = NULL)),
    list("cv[3]-label" = "MS", "cv[3]-uri" = NULL)
  )
  rules <- c(EDAM = FALSE, UO = TRUE)
  expect_false(.mztab_meta_cv_wanted("EDAM", rules))
  expect_true(.mztab_meta_cv_wanted("UO", rules))
  expect_true(.mztab_meta_cv_wanted("MS", rules))
  expect_true(.mztab_meta_cv_wanted("MS", logical(0)))
})

test_that(".mztab_meta_add_cv applies the registry rule table", {
  registry <- lapply(c("MS", "EDAM", "TIMA", "UO", "STATO"), function(l) {
    list(label = l, full_name = paste(l, "full"), version = "1", uri = "u")
  })
  m <- .mztab_meta_add_cv(list(), registry, has_sml = FALSE, has_smf = FALSE)
  expect_identical(
    .mztab_meta_values_matching(m, "-label$"),
    c("cv[1]-label" = "MS", "cv[2]-label" = "STATO")
  )
  expect_identical(
    mztab_meta_keys(m)[1:4],
    c("cv[1]-label", "cv[1]-full_name", "cv[1]-version", "cv[1]-uri")
  )
  # existing MS label kept, svg without STATO drops STATO, UO needed for SMF
  existing <- .mztab_meta_add_spec(
    list(),
    list("cv[4]-label" = "MS", "study_variable_group[1]" = "g")
  )
  m2 <- .mztab_meta_add_cv(existing, registry, has_sml = FALSE, has_smf = TRUE)
  expect_identical(
    .mztab_meta_values_matching(m2, "-label$"),
    c("cv[4]-label" = "MS", "cv[5]-label" = "UO")
  )
  expect_identical(.mztab_meta_add_cv(list(), list(), TRUE, TRUE), list())
})

test_that(".mztab_meta_add_software registers TIMA once", {
  defaults <- list("software[1]" = "SW", "software[1]-setting[1]" = "URL")
  m <- .mztab_meta_add_software(list(), defaults)
  expect_identical(
    mztab_meta_keys(m),
    c("software[1]", "software[1]-setting[1]")
  )
  m2 <- .mztab_meta_add_software(
    .mztab_meta_add(list(), "software[2]", "other"),
    defaults
  )
  expect_identical(
    mztab_meta_keys(m2),
    c("software[2]", "software[3]", "software[3]-setting[1]")
  )
  m3 <- .mztab_meta_add(list(), "software[1]", "[, , TIMA, 1]")
  expect_identical(.mztab_meta_add_software(m3, defaults), m3)
})

test_that(".mztab_meta_add_header_and_cv writes publication and keeps key order", {
  catalog <- .mztab_schema_catalog("1.0.0")
  m <- .mztab_meta_add_header_and_cv(
    meta = .mztab_meta_add(list(), "mzTab-mode", "Summary"),
    mztab_id = "id",
    title = "t",
    description = "d",
    publication = "doi:10.1/x",
    catalog = catalog
  )
  keys <- mztab_meta_keys(m)
  expect_false("mzTab-mode" %in% keys)
  expect_identical(
    keys[1:6],
    c(
      "mzTab-version",
      "mzTab-profile",
      "mzTab-ID",
      "title",
      "description",
      "uri[1]"
    )
  )
  expect_identical(m$env[["publication[1]"]], "doi:10.1/x")
  expect_identical(
    which(keys == "publication[1]") + 1L,
    which(keys == "software[1]")
  )
  m_null <- .mztab_meta_add_header_and_cv(
    meta = list(),
    mztab_id = "id",
    title = "t",
    description = "d",
    publication = "null",
    catalog = catalog
  )
  expect_false("publication[1]" %in% mztab_meta_keys(m_null))
})

test_that(".mztab_meta_contact_spec keeps non-empty fields at the next index", {
  m <- .mztab_meta_add(list(), "contact[1]-name", "A")
  expect_identical(
    .mztab_meta_contact_spec(
      m,
      list(name = "B", email = "", affiliation = "U")
    ),
    list("contact[2]-name" = "B", "contact[2]-affiliation" = "U")
  )
  expect_identical(.mztab_meta_contact_spec(list(), list(other = "x")), list())
})

test_that(".mztab_meta_sv_refs joins study variables or falls back", {
  m <- .mztab_meta_add_spec(
    list(),
    list("study_variable[1]" = "a", "study_variable[2]" = "b")
  )
  expect_identical(
    .mztab_meta_sv_refs(m),
    "study_variable[1]|study_variable[2]"
  )
  m2 <- .mztab_meta_add(list(), "study_variable[3]-description", "x")
  expect_identical(.mztab_meta_sv_refs(m2), "study_variable[3]")
  expect_identical(.mztab_meta_sv_refs(list()), "study_variable[1]")
})

test_that(".mztab_meta_run_blocks and .mztab_meta_study_design_blocks declare guarded specs", {
  catalog <- .mztab_schema_catalog("1.0.0")
  run <- .mztab_meta_run_blocks(
    ms_run_location = "file://x",
    ms_run_format = "null",
    ms_run_id_format = "[MS, MS:1, id, ]",
    polarity = "Negative",
    instrument = "null",
    contact = list(),
    catalog = catalog
  )
  expect_length(run, 4L)
  expect_false(run[[1L]]$when)
  expect_false(run[[2L]]$when)
  expect_identical(run[[3L]]$unless, "^ms_run\\[\\d+\\]-location$")
  expect_identical(
    run[[3L]]$spec(list()),
    list(
      "ms_run[1]-location" = "file://x",
      "ms_run[1]-format" = NULL,
      "ms_run[1]-id_format" = "[MS, MS:1, id, ]",
      "ms_run[1]-scan_polarity[1]" = catalog$terms$params$polarity$negative
    )
  )
  design <- .mztab_meta_study_design_blocks(NULL, catalog)
  expect_identical(
    vapply(design, `[[`, character(1L), "unless"),
    c(
      "^sample\\[\\d+\\]$",
      "^assay\\[\\d+\\]",
      "^study_variable\\[\\d+\\]",
      "^study_variable_group\\[\\d+\\]"
    )
  )
  expect_identical(
    design[[1L]]$spec(list())[["sample[1]-description"]],
    catalog$terms$metadata_defaults[["sample[1]-description"]]
  )
})

test_that(".mztab_meta_add_run_and_design adds instrument, contact and skips existing blocks", {
  catalog <- .mztab_schema_catalog("1.0.0")
  existing <- .mztab_meta_init(tidytable::tidytable(
    key = c("ms_run[1]-location", "sample[2]", "instrument[1]-name"),
    value = c("file://old", "s", "I0")
  ))
  m <- .mztab_meta_add_run_and_design(
    meta = existing,
    ms_run_location = "file://new",
    ms_run_format = "null",
    ms_run_id_format = "null",
    polarity = "positive",
    instrument = "Orbitrap",
    contact = list(name = "Ann", email = "a@b.c"),
    sample_name = "S1",
    catalog = catalog
  )
  keys <- mztab_meta_keys(m)
  expect_identical(
    keys[4:6],
    c("instrument[2]-name", "contact[1]-name", "contact[1]-email")
  )
  expect_identical(m$env[["ms_run[1]-location"]], "file://old")
  expect_false("ms_run[1]-scan_polarity[1]" %in% keys)
  expect_false("sample[1]" %in% keys)
  expect_identical(keys[7], "quantification_method")
  expect_true(all(c("assay[1]", "study_variable_group[1]") %in% keys))

  m_empty <- .mztab_meta_add_run_and_design(
    meta = list(),
    ms_run_location = "file://x",
    ms_run_format = NULL,
    ms_run_id_format = NULL,
    polarity = NULL,
    instrument = NULL,
    contact = NULL,
    sample_name = "S1",
    catalog = catalog
  )
  expect_identical(mztab_meta_keys(m_empty)[1], "ms_run[1]-location")
  expect_identical(m_empty$env[["sample[1]-description"]], "S1")
})
