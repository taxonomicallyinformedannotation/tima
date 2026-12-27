# Test Suite: prepare_taxa_helpers ----
# Direct tests for the internal helpers of R/prepare_taxa_helpers.R that are
# otherwise only exercised through prepare_taxa(). The OTT lookup
# (get_organism_taxonomy_ott) is mocked so that nothing goes to the network.

ptx_collapse_cols <- c("sample_organism_name", names(.SAMPLE_FROM_OTT_COLS))

ptx_write <- function(lines, name) {
  path <- temp_test_path(name, subdir = "prepare_taxa_helpers")
  writeLines(lines, path)
  path
}

# Biological metadata as returned by .prepare_taxa_resolve_ott()
ptx_bio <- function() {
  .ensure_ott_subrank_cols(tidytable::bind_rows(
    make_test_ott_taxonomy(
      organism_name = "Gentiana lutea",
      ottid = "346679",
      kingdom = "Archaeplastida",
      phylum = "Streptophyta",
      class = "Magnoliopsida",
      order = "Gentianales",
      family = "Gentianaceae",
      tribe = "Gentianeae",
      genus = "Gentiana"
    ),
    make_test_ott_taxonomy()
  ))
}

ptx_ott_file <- function() {
  path <- temp_test_path("ott.tsv", subdir = "prepare_taxa_helpers")
  tidytable::fwrite(ptx_bio(), path, sep = "\t")
  path
}

ptx_no_lookup <- function(.env = parent.frame()) {
  local_mocked_bindings(
    get_organism_taxonomy_ott = function(...) {
      stop("get_organism_taxonomy_ott() must not be called here")
    },
    .env = .env
  )
}

## .prepare_taxa_make_nd_table ----

test_that(".prepare_taxa_make_nd_table gives one ND row per unique feature", {
  out <- .prepare_taxa_make_nd_table(c("F1", "F1", "F2"))
  expect_identical(out$feature_id, c("F1", "F2"))
  expect_identical(
    names(out),
    c("feature_id", ptx_collapse_cols)
  )
  for (col in ptx_collapse_cols) {
    expect_identical(out[[col]], c("ND", "ND"))
  }
})

test_that(".prepare_taxa_make_nd_table handles empty, NULL and NA ids", {
  empty <- .prepare_taxa_make_nd_table(character(0L))
  expect_identical(nrow(empty), 0L)
  expect_identical(ncol(empty), 17L)
  expect_identical(nrow(.prepare_taxa_make_nd_table(NULL)), 0L)
  # NA ids are kept as one row, numeric ids become character
  expect_identical(
    .prepare_taxa_make_nd_table(c(NA, NA, 1))$feature_id,
    c(NA, "1")
  )
})

## .prepare_taxa_validate_inputs ----

test_that(".prepare_taxa_validate_inputs checks files and the extension flag", {
  local_quiet_logging()
  input <- ptx_write("feature_id\nF1", "val_features.tsv")
  ott <- ptx_write("organism_name", "val_ott.tsv")
  meta <- ptx_write("filename\torganism", "val_meta.tsv")
  missing_file <- file.path(dirname(input), "does_not_exist.tsv")

  expect_error(
    .prepare_taxa_validate_inputs(missing_file, ott, "out", TRUE, NULL, meta),
    class = "tima_validation_error"
  )
  expect_error(
    .prepare_taxa_validate_inputs(input, missing_file, "out", TRUE, NULL, meta),
    class = "tima_validation_error"
  )
  expect_error(
    .prepare_taxa_validate_inputs(input, ott, "out", "yes", NULL, meta),
    class = "tima_validation_error"
  )
  expect_error(
    .prepare_taxa_validate_inputs(
      input,
      ott,
      "out",
      c(TRUE, FALSE),
      NULL,
      meta
    ),
    class = "tima_validation_error"
  )
  # Without a taxon the metadata file must exist
  expect_error(
    .prepare_taxa_validate_inputs(
      input,
      ott,
      "out",
      TRUE,
      NULL,
      missing_file
    ),
    class = "tima_validation_error"
  )
  expect_null(
    .prepare_taxa_validate_inputs(input, ott, "out", TRUE, NULL, meta)
  )
})

test_that(".prepare_taxa_validate_inputs resolves the taxon", {
  local_quiet_logging()
  input <- ptx_write("feature_id\nF1", "val_features.tsv")
  ott <- ptx_write("organism_name", "val_ott.tsv")
  meta <- ptx_write("filename\torganism", "val_meta.tsv")

  # A taxon skips metadata validation entirely
  expect_identical(
    .prepare_taxa_validate_inputs(
      input,
      ott,
      "out",
      FALSE,
      "Gentiana lutea",
      NULL
    ),
    "Gentiana lutea"
  )
  # Current behaviour: "" counts as a taxon for the metadata check, so the
  # metadata file is not validated, and is then turned into NULL, which
  # sends the caller down the metadata path.
  expect_null(
    .prepare_taxa_validate_inputs(input, ott, "out", TRUE, "", NULL)
  )
})

test_that(".prepare_taxa_validate_inputs errors on an NA taxon", {
  local_quiet_logging()
  input <- ptx_write("feature_id\nF1", "val_features.tsv")
  ott <- ptx_write("organism_name", "val_ott.tsv")
  meta <- ptx_write("filename\torganism", "val_meta.tsv")
  # Current behaviour: NA passes the metadata branch, then reaches
  # `taxon == ""`, whose NA condition errors in `if ()`.
  expect_error(
    .prepare_taxa_validate_inputs(input, ott, "out", TRUE, NA_character_, meta),
    "missing value where TRUE/FALSE needed"
  )
})

## .prepare_taxa_read_inputs ----

test_that(".prepare_taxa_read_inputs builds a one-row metadata table for a taxon", {
  local_quiet_logging()
  input <- ptx_write(
    c("feature_id\tsample\tintensity", "F1\ts1\t10", "F2\ts1\t20"),
    "read_features.tsv"
  )
  out <- .prepare_taxa_read_inputs(
    input = input,
    metadata = NULL,
    colname = "ATTRIBUTE_species",
    taxon = "Gentiana lutea"
  )
  # Only feature_id is read for a single taxon
  expect_identical(names(out$feature_table_0), "feature_id")
  expect_identical(out$feature_table_0$feature_id, c("F1", "F2"))
  expect_identical(
    out$metadata_table,
    data.frame(ATTRIBUTE_species = "Gentiana lutea")
  )
  expect_identical(out$colname, "ATTRIBUTE_species")
  expect_null(out$nd_early)
})

test_that(".prepare_taxa_read_inputs reads the metadata column", {
  local_quiet_logging()
  input <- ptx_write(
    c("feature_id\tsample\tintensity\tother", "F1\ts1\t10\tx"),
    "read_features.tsv"
  )
  meta <- ptx_write(
    c("filename\tATTRIBUTE_species", "s1\tGentiana lutea", "s2\t"),
    "read_meta.tsv"
  )
  out <- .prepare_taxa_read_inputs(input, meta, "ATTRIBUTE_species", NULL)
  expect_identical(
    names(out$feature_table_0),
    c("feature_id", "sample", "intensity")
  )
  # Values are read as character, "" as NA
  expect_identical(out$feature_table_0$intensity, "10")
  expect_identical(
    out$metadata_table$ATTRIBUTE_species,
    c("Gentiana lutea", NA)
  )
  expect_identical(out$colname, "ATTRIBUTE_species")
  expect_null(out$nd_early)
})

test_that(".prepare_taxa_read_inputs falls back to the organism column", {
  input <- ptx_write(c("feature_id\tsample", "F1\ts1"), "read_features.tsv")
  meta <- ptx_write(
    c("filename\torganism", "s1\tGentiana lutea"),
    "read_meta.tsv"
  )
  seen <- new.env(parent = emptyenv())
  seen$warned <- character(0L)
  local_mocked_bindings(
    log_warn = function(msg, ...) {
      seen$warned <- c(seen$warned, sprintf(msg, ...))
    }
  )
  out <- .prepare_taxa_read_inputs(input, meta, "my_species_col", NULL)
  expect_identical(out$colname, "organism")
  expect_null(out$nd_early)
  expect_identical(
    seen$warned,
    "Metadata column 'my_species_col' not found; using 'organism' instead"
  )
})

test_that(".prepare_taxa_read_inputs returns an ND table without organisms", {
  local_quiet_logging()
  input <- ptx_write(
    c("feature_id\tsample", "F1\ts1", "F2\ts1", "F1\ts2"),
    "read_features.tsv"
  )
  no_col <- ptx_write(c("filename\tother", "s1\tx"), "read_meta_nocol.tsv")
  out <- .prepare_taxa_read_inputs(input, no_col, "ATTRIBUTE_species", NULL)
  expect_identical(out$nd_early$feature_id, c("F1", "F2"))
  expect_identical(out$nd_early$sample_organism_name, c("ND", "ND"))

  blank <- ptx_write(
    c("filename\tATTRIBUTE_species", "s1\t ", "s2\t"),
    "read_meta_blank.tsv"
  )
  out_blank <- .prepare_taxa_read_inputs(
    input,
    blank,
    "ATTRIBUTE_species",
    NULL
  )
  expect_identical(out_blank$nd_early$feature_id, c("F1", "F2"))
})

## .prepare_taxa_resolve_ott ----

test_that(".prepare_taxa_resolve_ott matches organisms in the OTT file", {
  local_quiet_logging()
  ptx_no_lookup()
  meta <- tidytable::tidytable(
    org = c("Gentiana lutea", " Homo sapiens |Gentiana lutea", NA)
  )
  out <- .prepare_taxa_resolve_ott(meta, "org", ptx_ott_file())
  expect_setequal(out$organism_name, c("Gentiana lutea", "Homo sapiens"))
  expect_true(all(unname(.OTT_RANK_COL_MAP) %in% names(out)))
  # Current behaviour: names are made unique before the "|" split and the
  # trim, so "Gentiana lutea" (alone and inside the pipe list) comes back
  # twice. The caller's join_and_collapse() runs distinct(), so this costs
  # work but does not change the result.
  expect_identical(
    as.vector(out$organism_name),
    c("Gentiana lutea", "Homo sapiens", "Gentiana lutea")
  )
  expect_identical(
    out$organism_taxonomy_08genus[out$organism_name == "Gentiana lutea"],
    c("Gentiana", "Gentiana")
  )
})

test_that(".prepare_taxa_resolve_ott looks up organisms missing from the file", {
  local_quiet_logging()
  seen <- new.env(parent = emptyenv())
  local_mocked_bindings(
    get_organism_taxonomy_ott = function(df, ...) {
      seen$looked_up <- df$organism
      make_test_ott_taxonomy(organism_name = df$organism, ottid = "9999")
    }
  )
  meta <- tidytable::tidytable(org = c("Gentiana lutea", "Unknown plant"))
  out <- .prepare_taxa_resolve_ott(meta, "org", ptx_ott_file())
  expect_identical(as.vector(seen$looked_up), "Unknown plant")
  expect_identical(
    as.vector(out$organism_name),
    c("Gentiana lutea", "Unknown plant")
  )
  expect_identical(out$organism_taxonomy_ottid, c("346679", "9999"))
  # Subrank columns are added to the looked-up rows too
  expect_true(all(.OTT_SUBRANK_COLS %in% names(out)))
})

test_that("a rank that one organism of a sample lacks is not taken from the others", {
  local_quiet_logging()
  local_mocked_bindings(
    get_organism_taxonomy_ott = function(df, ...) {
      found <- make_test_ott_taxonomy(
        organism_name = "Equisetum telmateia",
        ottid = "9999"
      )
      found$organism_taxonomy_08genus <- NA_character_
      found
    }
  )
  meta <- tidytable::tidytable(
    org = "Gentiana lutea|Equisetum telmateia|Unknown plant"
  )
  collapsed <- .prepare_taxa_resolve_ott(meta, "org", ptx_ott_file()) |>
    .prepare_taxa_join_and_collapse(
      dt = tidytable::tidytable(
        feature_id = "F1",
        organismOriginal = strsplit(meta$org, "|", fixed = TRUE)[[1L]]
      ),
      collapse_cols = ptx_collapse_cols
    )
  expect_identical(
    collapsed$sample_organism_08_genus,
    "Gentiana $ notClassified $ ND"
  )
})

test_that("an unknown organism has the same ranks from `taxon` as from metadata", {
  organisms <- c("Gentiana lutea", "Homo sapiens", "Unknown plant")
  from_taxon <- .prepare_taxa_single_taxon_table(
    feature_table_0 = tidytable::tidytable(feature_id = "F1"),
    biological_metadata = tidytable::bind_rows(
      ptx_bio(),
      tidytable::tidytable(organism_name = organisms[[3L]])
    ),
    collapse_cols = ptx_collapse_cols
  )
  from_metadata <- .prepare_taxa_join_and_collapse(
    dt = tidytable::tidytable(feature_id = "F1", organismOriginal = organisms),
    biological_metadata = ptx_bio(),
    collapse_cols = ptx_collapse_cols
  )
  expect_identical(
    from_taxon$sample_organism_02_kingdom,
    "Archaeplastida $ Metazoa $ ND"
  )
  expect_identical(
    as.list(from_taxon)[ptx_collapse_cols],
    as.list(from_metadata)[ptx_collapse_cols]
  )
})

test_that(".prepare_taxa_resolve_ott handles no organisms and bad OTT files", {
  local_quiet_logging()
  ptx_no_lookup()
  out <- .prepare_taxa_resolve_ott(
    tidytable::tidytable(org = c(NA_character_, NA_character_)),
    "org",
    ptx_ott_file()
  )
  expect_identical(nrow(out), 0L)
  expect_true("organism_name" %in% names(out))

  expect_error(
    .prepare_taxa_resolve_ott(
      tidytable::tidytable(org = "Org1"),
      "org",
      resolve_fixture_path("organism_taxonomy_missing_column.csv")
    ),
    class = "tima_validation_error"
  )
})

test_that(".prepare_taxa_resolve_ott reads the shipped Gentiana fixture", {
  local_quiet_logging()
  ptx_no_lookup()
  out <- .prepare_taxa_resolve_ott(
    tidytable::tidytable(org = "Gentiana lutea"),
    "org",
    resolve_fixture_path("organism_taxonomy_gentiana.csv")
  )
  expect_identical(out$organism_taxonomy_ottid, "346679")
  expect_identical(out$organism_taxonomy_10varietas, "notClassified")
})

## .prepare_taxa_single_taxon_table ----

test_that(".prepare_taxa_single_taxon_table assigns one organism to every feature", {
  bio <- ptx_bio()[1L, ]
  out <- .prepare_taxa_single_taxon_table(
    feature_table_0 = tidytable::tidytable(feature_id = c("F1", "F2", "F1")),
    biological_metadata = bio,
    collapse_cols = ptx_collapse_cols
  )
  expect_identical(names(out), c("feature_id", ptx_collapse_cols))
  expect_identical(out$feature_id, c("F1", "F2"))
  expect_identical(out$sample_organism_name, rep("Gentiana lutea", 2L))
  expect_identical(out$sample_organism_08_genus, rep("Gentiana", 2L))
  # NA ranks become "ND"
  expect_identical(out$sample_organism_10_varietas, rep("ND", 2L))
  expect_identical(out$sample_organism_08_1_subgenus, rep("ND", 2L))
})

test_that(".prepare_taxa_single_taxon_table collapses several organism rows", {
  out <- .prepare_taxa_single_taxon_table(
    feature_table_0 = tidytable::tidytable(feature_id = "F1"),
    biological_metadata = ptx_bio(),
    collapse_cols = ptx_collapse_cols
  )
  expect_identical(
    out$sample_organism_name,
    "Gentiana lutea $ Homo sapiens"
  )
  expect_identical(out$sample_organism_01_domain, "Eukaryota")
})

test_that(".prepare_taxa_single_taxon_table handles zero features", {
  out <- .prepare_taxa_single_taxon_table(
    feature_table_0 = tidytable::tidytable(feature_id = character(0L)),
    biological_metadata = ptx_bio()[1L, ],
    collapse_cols = ptx_collapse_cols
  )
  expect_identical(nrow(out), 0L)
  expect_identical(names(out), c("feature_id", ptx_collapse_cols))
})

## .prepare_taxa_join_metadata ----

test_that(".prepare_taxa_join_metadata requires the sample and filename columns", {
  meta <- tidytable::tidytable(filename = "s1", organism = "Gentiana lutea")
  expect_error(
    .prepare_taxa_join_metadata(
      tidytable::tidytable(feature_id = "F1"),
      meta,
      "filename",
      "organism",
      NULL
    ),
    class = "tima_validation_error"
  )
  expect_error(
    .prepare_taxa_join_metadata(
      tidytable::tidytable(feature_id = "F1", sample = "s1"),
      meta,
      "file",
      "organism",
      NULL
    ),
    class = "tima_validation_error"
  )
})

test_that(".prepare_taxa_join_metadata maps samples to organisms", {
  feats <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F3"),
    sample = c("s1", "s1", "s2", "s9")
  )
  meta <- tidytable::tidytable(
    filename = c("s1", "s2"),
    organism = c("Gentiana lutea", "Homo sapiens|Gentiana lutea")
  )
  out <- .prepare_taxa_join_metadata(feats, meta, "filename", "organism", NULL)
  expect_identical(names(out)[1:2], c("feature_id", "organismOriginal"))
  # Duplicate (feature, sample) rows collapse; pipes split into rows; an
  # unknown sample keeps an NA organism
  expect_identical(out$feature_id, c("F1", "F2", "F2", "F3"))
  expect_identical(
    out$organismOriginal,
    c("Gentiana lutea", "Homo sapiens", "Gentiana lutea", NA)
  )
})

test_that(".prepare_taxa_join_metadata joins duplicated filenames", {
  feats <- tidytable::tidytable(feature_id = "F1", sample = "s1")
  meta <- tidytable::tidytable(
    filename = c("s1", "s1"),
    organism = c("Gentiana lutea", "Homo sapiens")
  )
  out <- .prepare_taxa_join_metadata(feats, meta, "filename", "organism", NULL)
  expect_identical(out$feature_id, c("F1", "F1"))
  expect_identical(out$organismOriginal, c("Gentiana lutea", "Homo sapiens"))

  # Also when one of the rows holds several organisms
  meta$organism[[1L]] <- "Gentiana lutea|Vitis vinifera"
  out <- .prepare_taxa_join_metadata(feats, meta, "filename", "organism", NULL)
  expect_identical(
    out$organismOriginal,
    c("Gentiana lutea", "Vitis vinifera", "Homo sapiens")
  )
})

test_that(".prepare_taxa_join_metadata filters minor organisms by intensity", {
  feats <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2"),
    sample = c("s1", "s2", "s2"),
    intensity = c("1000", "1", "NA")
  )
  meta <- tidytable::tidytable(
    filename = c("s1", "s2"),
    organism = c("Gentiana lutea", "Homo sapiens")
  )
  filtered <- .prepare_taxa_join_metadata(
    feats,
    meta,
    "filename",
    "organism",
    0.1
  )
  # F1: Homo sapiens has 1 / 1001 < 10% of the intensity and is dropped. F2
  # has no usable intensity (total 0) and keeps its organism.
  expect_identical(filtered$feature_id, c("F1", "F2"))
  expect_identical(
    filtered$organismOriginal,
    c("Gentiana lutea", "Homo sapiens")
  )
  expect_false(".int_w" %in% names(filtered))

  # A missing or zero threshold disables the filter
  for (thr in list(NULL, 0, NA_real_)) {
    expect_identical(
      nrow(.prepare_taxa_join_metadata(
        feats,
        meta,
        "filename",
        "organism",
        thr
      )),
      3L
    )
  }
})

test_that(".prepare_taxa_join_metadata handles an empty feature table", {
  feats <- tidytable::tidytable(
    feature_id = character(0L),
    sample = character(0L)
  )
  meta <- tidytable::tidytable(filename = "s1", organism = "Gentiana lutea")
  out <- .prepare_taxa_join_metadata(feats, meta, "filename", "organism", NULL)
  expect_identical(nrow(out), 0L)
  expect_true("organismOriginal" %in% names(out))
})

## .prepare_taxa_join_and_collapse ----

test_that(".prepare_taxa_join_and_collapse collapses organisms per feature", {
  dt <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F3", "F1"),
    organismOriginal = c(
      "Gentiana lutea",
      "Homo sapiens",
      NA,
      "Unknown plant",
      "Gentiana lutea"
    )
  )
  out <- .prepare_taxa_join_and_collapse(dt, ptx_bio(), ptx_collapse_cols)
  expect_identical(names(out), c("feature_id", ptx_collapse_cols))
  expect_identical(out$feature_id, c("F1", "F2", "F3"))
  expect_identical(
    out$sample_organism_name,
    c("Gentiana lutea $ Homo sapiens", "ND", "Unknown plant")
  )
  expect_identical(
    out$sample_organism_02_kingdom,
    c("Archaeplastida $ Metazoa", "ND", "ND")
  )
  # Shared values collapse to one
  expect_identical(out$sample_organism_01_domain, c("Eukaryota", "ND", "ND"))
})

test_that(".prepare_taxa_join_and_collapse handles zero rows", {
  dt <- tidytable::tidytable(
    feature_id = character(0L),
    organismOriginal = character(0L)
  )
  out <- .prepare_taxa_join_and_collapse(dt, ptx_bio(), ptx_collapse_cols)
  expect_identical(nrow(out), 0L)
})

## .prepare_taxa_collapse_unique ----

# n features cycling through: one organism, two organisms, NA, padded name,
# unknown organism. Two-organism features take two rows.
ptx_joined <- function(n) {
  patterns <- list(
    "Gentiana lutea",
    c("Homo sapiens", "Gentiana lutea"),
    NA_character_,
    " Homo sapiens ",
    "Unknown plant"
  )
  rows <- lapply(seq_len(n), function(i) {
    orgs <- patterns[[(i - 1L) %% length(patterns) + 1L]]
    tidytable::tidytable(
      feature_id = sprintf("F%03d", i),
      organismOriginal = orgs
    )
  })
  tidytable::bind_rows(rows)
}

test_that(".prepare_taxa_collapse_unique gives the same result above and below 256 rows", {
  big <- ptx_joined(250L)
  expect_gt(nrow(big), 256L)
  small <- big[seq_len(10L), ]
  expect_lte(nrow(small), 256L)

  out_big <- .prepare_taxa_collapse_unique(big, ptx_bio(), ptx_collapse_cols)
  out_small <- .prepare_taxa_collapse_unique(
    small,
    ptx_bio(),
    ptx_collapse_cols
  )
  # The plain path (<= 256 rows) on the same full input, called directly
  out_plain <- big |>
    tidytable::mutate(organismOriginal = trimws(organismOriginal)) |>
    .prepare_taxa_join_and_collapse(ptx_bio(), ptx_collapse_cols)

  expect_identical(out_big$feature_id, unique(big$feature_id))
  expect_identical(as.list(out_big), as.list(out_plain))
  expect_identical(
    as.list(out_big[seq_len(nrow(out_small)), ]),
    as.list(out_small)
  )

  expect_identical(
    out_big$sample_organism_name[1:5],
    c(
      "Gentiana lutea",
      "Homo sapiens $ Gentiana lutea",
      "ND",
      "Homo sapiens",
      "Unknown plant"
    )
  )
})

test_that(".prepare_taxa_collapse_unique uses the one-row-per-feature shortcut", {
  big <- tidytable::tidytable(
    feature_id = sprintf("F%03d", 1:300),
    organismOriginal = rep(c("Gentiana lutea", NA, " Homo sapiens"), 100L)
  )
  out <- .prepare_taxa_collapse_unique(big, ptx_bio(), ptx_collapse_cols)
  expect_identical(out$feature_id, big$feature_id)
  expect_identical(
    out$sample_organism_name[1:3],
    c("Gentiana lutea", "ND", "Homo sapiens")
  )
  expect_identical(
    as.list(out),
    as.list(
      big |>
        tidytable::mutate(organismOriginal = trimws(organismOriginal)) |>
        .prepare_taxa_join_and_collapse(ptx_bio(), ptx_collapse_cols)
    )
  )
})

test_that(".prepare_taxa_collapse_unique takes the plain path without feature_id", {
  dt <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    organismOriginal = c(" Gentiana lutea", NA)
  )
  out <- .prepare_taxa_collapse_unique(dt, ptx_bio(), ptx_collapse_cols)
  expect_identical(out$sample_organism_name, c("Gentiana lutea", "ND"))

  empty <- .prepare_taxa_collapse_unique(dt[0L, ], ptx_bio(), ptx_collapse_cols)
  expect_identical(nrow(empty), 0L)
})
