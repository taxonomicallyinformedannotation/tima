# Test Suite: weight_bio_helpers ----
# Direct tests for the internal helpers of R/weight_bio_helpers.R that are
# otherwise only exercised through weight_bio(). Expected values are computed
# by hand from small inline tables.

wbh_rank_suffixes <- c(
  "01_domain",
  "02_kingdom",
  "03_phylum",
  "04_class",
  "05_order",
  "06_family",
  "07_tribe",
  "08_genus",
  "09_species",
  "10_varietas"
)

wbh_sop_rank_cols <- c(
  "organism_taxonomy_01domain",
  "organism_taxonomy_02kingdom",
  "organism_taxonomy_03phylum",
  "organism_taxonomy_04class",
  "organism_taxonomy_05order",
  "organism_taxonomy_06family",
  "organism_taxonomy_07tribe",
  "organism_taxonomy_08genus",
  "organism_taxonomy_09species",
  "organism_taxonomy_10varietas"
)

# Gentiana lutea, ten core ranks
wbh_lutea <- c(
  "Eukaryota",
  "Archaeplastida",
  "Streptophyta",
  "Magnoliopsida",
  "Gentianales",
  "Gentianaceae",
  "Gentianeae",
  "Gentiana",
  "Gentiana lutea",
  NA_character_
)
# Gentiana acaulis: same lineage down to genus
wbh_acaulis <- replace(wbh_lutea, 9L, "Gentiana acaulis")
# Swertia perennis: same lineage down to tribe
wbh_swertia <- replace(wbh_lutea, 8:9, c("Swertia", "Swertia perennis"))

wbh_rank_scores <- function(scores = default_bio_scores()) {
  list(
    domain = scores$score_biological_domain,
    kingdom = scores$score_biological_kingdom,
    phylum = scores$score_biological_phylum,
    class = scores$score_biological_class,
    order = scores$score_biological_order,
    family = scores$score_biological_family,
    tribe = scores$score_biological_tribe,
    genus = scores$score_biological_genus,
    species = scores$score_biological_species,
    variety = scores$score_biological_variety,
    biota = scores$score_biological_biota
  )
}

wbh_subrank_scores <- function(scores = default_bio_scores()) {
  list(
    infraorder = scores$score_biological_infraorder,
    subfamily = scores$score_biological_subfamily,
    subtribe = scores$score_biological_subtribe,
    subgenus = scores$score_biological_subgenus,
    subspecies = scores$score_biological_subspecies
  )
}

# One df2 row (sample x candidate pair) per element of the tax lists
wbh_df2 <- function(samp_name, cand_name, samp_tax, cand_tax) {
  out <- list(
    sample_organism_name = samp_name,
    candidate_organism_name = cand_name
  )
  for (i in seq_along(wbh_rank_suffixes)) {
    out[[paste0("sample_organism_", wbh_rank_suffixes[[i]])]] <-
      vapply(samp_tax, `[[`, character(1L), i)
    out[[paste0("candidate_organism_", wbh_rank_suffixes[[i]])]] <-
      vapply(cand_tax, `[[`, character(1L), i)
  }
  tidytable::as_tidytable(out)
}

# Structure-organism pairs table with one row per (inchikey, organism)
wbh_sop <- function(ik, org, ott, tax) {
  out <- list(
    structure_inchikey_connectivity_layer = ik,
    organism_name = org,
    organism_taxonomy_ottid = ott
  )
  for (i in seq_along(wbh_sop_rank_cols)) {
    out[[wbh_sop_rank_cols[[i]]]] <- vapply(tax, `[[`, character(1L), i)
  }
  tidytable::as_tidytable(out)
}

# Annotation table with sample taxonomy columns
wbh_annotation <- function(ik, samp_name, samp_tax, feature_id = NULL) {
  out <- list(
    candidate_structure_inchikey_connectivity_layer = ik,
    sample_organism_name = samp_name
  )
  if (!is.null(feature_id)) {
    out <- c(list(feature_id = feature_id), out)
  }
  for (i in seq_along(wbh_rank_suffixes)) {
    out[[paste0("sample_organism_", wbh_rank_suffixes[[i]])]] <-
      vapply(samp_tax, `[[`, character(1L), i)
  }
  tidytable::as_tidytable(out)
}

wbh_subgenus_spec <- list(
  score = 0.85,
  sop_col = "organism_taxonomy_08_1subgenus",
  cand_col = "candidate_organism_08_1_subgenus",
  samp_col = "sample_organism_08_1_subgenus"
)

## .weight_bio_na_if_empty_chr ----

test_that(".weight_bio_na_if_empty_chr turns empty strings into NA", {
  expect_identical(.weight_bio_na_if_empty_chr(character(0L)), character(0L))
  expect_identical(.weight_bio_na_if_empty_chr(NULL), character(0L))
  expect_identical(
    .weight_bio_na_if_empty_chr(c("a", "", NA, "a", "")),
    c("a", NA, NA, "a", NA)
  )
  expect_identical(
    .weight_bio_na_if_empty_chr(factor(c("x", "", "x"))),
    c("x", NA, "x")
  )
  expect_identical(.weight_bio_na_if_empty_chr(c("", "")), c(NA_character_, NA))
  expect_identical(.weight_bio_na_if_empty_chr(NA), NA_character_)
})

test_that(".weight_bio_na_if_empty_chr returns input without empties as character", {
  expect_identical(.weight_bio_na_if_empty_chr(c("b", "a")), c("b", "a"))
  expect_identical(.weight_bio_na_if_empty_chr(1:2), c("1", "2"))
})

## .weight_bio_active_subranks ----

test_that(".weight_bio_active_subranks keeps all five subranks in rank order", {
  sop_cols <- c(
    "organism_taxonomy_05_1infraorder",
    "organism_taxonomy_06_1subfamily",
    "organism_taxonomy_07_1subtribe",
    "organism_taxonomy_08_1subgenus",
    "organism_taxonomy_09_1subspecies"
  )
  samp_cols <- c(
    "sample_organism_05_1_infraorder",
    "sample_organism_06_1_subfamily",
    "sample_organism_07_1_subtribe",
    "sample_organism_08_1_subgenus",
    "sample_organism_09_1_subspecies"
  )
  sop <- tidytable::as_tidytable(stats::setNames(
    as.list(rep(NA_character_, 5L)),
    sop_cols
  ))
  ann <- tidytable::as_tidytable(stats::setNames(
    as.list(rep(NA_character_, 5L)),
    samp_cols
  ))

  all_active <- .weight_bio_active_subranks(sop, ann, wbh_subrank_scores())
  expect_length(all_active, 5L)
  expect_identical(
    vapply(all_active, `[[`, character(1L), "sop_col"),
    sop_cols
  )
  expect_identical(
    vapply(all_active, `[[`, character(1L), "samp_col"),
    samp_cols
  )
  expect_identical(
    vapply(all_active, `[[`, numeric(1L), "score"),
    c(0.55, 0.65, 0.75, 0.85, 0.95)
  )

  # A NULL score drops the subrank
  no_subfamily <- .weight_bio_active_subranks(
    sop,
    ann,
    wbh_subrank_scores(default_bio_scores(score_biological_subfamily = NULL))
  )
  expect_false(
    "candidate_organism_06_1_subfamily" %in%
      vapply(no_subfamily, `[[`, character(1L), "cand_col")
  )
  expect_length(no_subfamily, 4L)

  # A missing SOP column or a missing sample column drops the subrank
  expect_length(
    .weight_bio_active_subranks(
      sop[, -"organism_taxonomy_08_1subgenus"],
      ann,
      wbh_subrank_scores()
    ),
    4L
  )
  expect_length(
    .weight_bio_active_subranks(
      sop,
      ann[, -c("sample_organism_05_1_infraorder")],
      wbh_subrank_scores()
    ),
    4L
  )
})

test_that(".weight_bio_active_subranks returns an empty list without subranks", {
  sop <- tidytable::tidytable(organism_name = character(0L))
  ann <- tidytable::tidytable(sample_organism_name = character(0L))
  expect_identical(
    .weight_bio_active_subranks(sop, ann, wbh_subrank_scores()),
    list()
  )
  expect_identical(
    .weight_bio_active_subranks(
      sop,
      ann,
      wbh_subrank_scores(default_bio_scores(include_subranks = FALSE))
    ),
    list()
  )
})

## .weight_bio_build_cand_tax ----

test_that(".weight_bio_build_cand_tax builds one row per candidate organism", {
  sop <- wbh_sop(
    ik = c("IK_A", "IK_B", "IK_C"),
    org = c("Gentiana lutea", "Gentiana acaulis", "Gentiana lutea"),
    ott = c(1, 2, 1),
    tax = list(wbh_lutea, replace(wbh_acaulis, 7L, ""), wbh_lutea)
  )
  out <- .weight_bio_build_cand_tax(
    structure_organism_pairs_table = sop,
    sop_org_sub = sop$organism_name,
    first_org_idx = 1:3,
    active_subranks = list()
  )

  expect_identical(
    names(out),
    c(
      "candidate_organism_name",
      paste0("candidate_organism_", wbh_rank_suffixes)
    )
  )
  # Duplicate organism names collapse to one row
  expect_identical(
    out$candidate_organism_name,
    c("Gentiana lutea", "Gentiana acaulis")
  )
  # "" ranks become NA
  expect_identical(out$candidate_organism_07_tribe, c("Gentianeae", NA))
  expect_identical(
    out$candidate_organism_09_species,
    c("Gentiana lutea", "Gentiana acaulis")
  )
})

test_that(".weight_bio_build_cand_tax appends active subrank columns", {
  sop <- wbh_sop(
    ik = "IK_A",
    org = "Gentiana lutea",
    ott = 1,
    tax = list(wbh_lutea)
  )
  sop$organism_taxonomy_08_1subgenus <- ""
  out <- .weight_bio_build_cand_tax(
    structure_organism_pairs_table = sop,
    sop_org_sub = "Gentiana lutea",
    first_org_idx = 1L,
    active_subranks = list(wbh_subgenus_spec)
  )
  expect_identical(
    utils::tail(names(out), 1L),
    "candidate_organism_08_1_subgenus"
  )
  expect_identical(out$candidate_organism_08_1_subgenus, NA_character_)
})

test_that(".weight_bio_build_cand_tax handles zero organisms", {
  sop <- wbh_sop(
    ik = "IK_A",
    org = "Gentiana lutea",
    ott = 1,
    tax = list(wbh_lutea)
  )
  out <- .weight_bio_build_cand_tax(
    structure_organism_pairs_table = sop,
    sop_org_sub = character(0L),
    first_org_idx = integer(0L),
    active_subranks = list()
  )
  expect_identical(nrow(out), 0L)
  expect_identical(ncol(out), 11L)
})

## .weight_bio_prepare_taxonomy ----

test_that(".weight_bio_prepare_taxonomy takes the single-organism fast path", {
  local_quiet_logging()
  sop <- wbh_sop(
    ik = c("IK_A", "IK_A", "IK_B", "IK_X", NA, "IK_A"),
    org = c(
      "Gentiana acaulis",
      "Gentiana acaulis",
      "Swertia perennis",
      "Gentiana lutea",
      "Gentiana lutea",
      "Gentiana lutea"
    ),
    ott = c(2, 2, 3, 1, 1, NA),
    tax = list(
      wbh_acaulis,
      wbh_acaulis,
      wbh_swertia,
      wbh_lutea,
      wbh_lutea,
      wbh_lutea
    )
  )
  ann <- wbh_annotation(
    ik = c("IK_A", "IK_B", NA),
    samp_name = "Gentiana lutea",
    samp_tax = rep(list(wbh_lutea), 3L),
    feature_id = c("F1", "F1", "F2")
  )

  out <- .weight_bio_prepare_taxonomy(ann, sop, active_subranks = list())

  expect_true(out$single_so_fast)
  # IK_X is not annotated; NA InChIKey and NA OTT id rows are dropped; the
  # duplicated (IK_A, acaulis) pair is kept once
  expect_identical(
    out$df1$candidate_structure_inchikey_connectivity_layer,
    c("IK_A", "IK_B")
  )
  expect_identical(
    out$df1$candidate_organism_name,
    c("Gentiana acaulis", "Swertia perennis")
  )
  expect_identical(nrow(out$df2), 2L)
  expect_identical(
    unique(out$df2$sample_organism_name),
    "Gentiana lutea"
  )
  expect_identical(
    out$df2$candidate_organism_08_genus,
    c("Gentiana", "Swertia")
  )
})

test_that(".weight_bio_prepare_taxonomy takes the multi-organism path", {
  local_quiet_logging()
  sop <- wbh_sop(
    ik = c("IK_A", "IK_B"),
    org = c("Gentiana acaulis", "Swertia perennis"),
    ott = c(2, 3),
    tax = list(wbh_acaulis, wbh_swertia)
  )
  ann <- wbh_annotation(
    ik = c("IK_A", "IK_B"),
    samp_name = c("Gentiana lutea", "Swertia perennis"),
    samp_tax = list(wbh_lutea, wbh_swertia),
    feature_id = c("F1", "F2")
  )

  out <- .weight_bio_prepare_taxonomy(ann, sop, active_subranks = list())

  expect_false(out$single_so_fast)
  expect_named(out$df1, c("ann_ik_u", "ann_so_u", "sop_ik_org"))
  expect_identical(out$df1$ann_ik_u, c("IK_A", "IK_B"))
  expect_identical(
    out$df2$sample_organism_name,
    c("Gentiana lutea", "Swertia perennis")
  )
  expect_identical(
    out$df2$candidate_organism_name,
    c("Gentiana acaulis", "Swertia perennis")
  )
})

test_that(".weight_bio_prepare_taxonomy keeps every SOP pair when no structure is annotated", {
  local_quiet_logging()
  sop <- wbh_sop(
    ik = c("IK_A", "IK_B"),
    org = c("Gentiana acaulis", "Swertia perennis"),
    ott = c(2, 3),
    tax = list(wbh_acaulis, wbh_swertia)
  )
  ann <- wbh_annotation(
    ik = NA_character_,
    samp_name = "Gentiana lutea",
    samp_tax = list(wbh_lutea)
  )

  out <- .weight_bio_prepare_taxonomy(ann, sop, active_subranks = list())

  # Current behaviour: with zero non-NA annotated structures the structure
  # filter is skipped, so every SOP pair is kept rather than none.
  expect_true(out$single_so_fast)
  expect_identical(
    out$df1$candidate_structure_inchikey_connectivity_layer,
    c("IK_A", "IK_B")
  )
})

test_that(".weight_bio_prepare_taxonomy does not take the fast path for an NA sample", {
  local_quiet_logging()
  sop <- wbh_sop(
    ik = "IK_A",
    org = "Gentiana acaulis",
    ott = 2,
    tax = list(wbh_acaulis)
  )
  ann <- wbh_annotation(
    ik = "IK_A",
    samp_name = NA_character_,
    samp_tax = list(rep(NA_character_, 10L))
  )

  out <- .weight_bio_prepare_taxonomy(ann, sop, active_subranks = list())

  expect_false(out$single_so_fast)
  # The NA sample organism is dropped from the annotation pairs
  expect_identical(out$df1$ann_ik_u, character(0L))
  expect_identical(nrow(out$df2), 0L)
})

## .weight_bio_score_ranks ----

test_that(".weight_bio_score_ranks returns the empty schema for zero rows", {
  df2 <- wbh_df2(character(0L), character(0L), list(), list())
  out <- .weight_bio_score_ranks(df2, wbh_rank_scores(), list())
  expect_identical(nrow(out), 0L)
  expect_identical(
    names(out),
    c(
      "sample_organism_name",
      "candidate_organism_name",
      "score_biological",
      "candidate_structure_organism_occurrence_closest"
    )
  )
  expect_type(out$score_biological, "double")
})

test_that(".weight_bio_score_ranks scores the deepest shared rank", {
  df2 <- wbh_df2(
    samp_name = c("Gentiana lutea", "Gentiana lutea", "Gentiana lutea"),
    cand_name = c("Gentiana acaulis", "Swertia perennis", "Gentiana lutea"),
    samp_tax = rep(list(wbh_lutea), 3L),
    cand_tax = list(wbh_acaulis, wbh_swertia, wbh_lutea)
  )
  out <- .weight_bio_score_ranks(df2, wbh_rank_scores(), list())

  expect_identical(
    out$candidate_organism_name,
    c("Gentiana acaulis", "Swertia perennis", "Gentiana lutea")
  )
  expect_identical(out$score_biological, c(0.8, 0.7, 0.9))
  expect_identical(
    out$candidate_structure_organism_occurrence_closest,
    c("Gentiana", "Gentianeae", "Gentiana lutea")
  )
})

test_that(".weight_bio_score_ranks drops ND, notClassified, NA and unrelated pairs", {
  unrelated <- c(
    "Bacteria",
    rep(NA_character_, 9L)
  )
  df2 <- wbh_df2(
    samp_name = c("ND", "Gentiana lutea", NA, "Gentiana lutea"),
    cand_name = c(
      "Gentiana acaulis",
      "notClassified",
      "Gentiana acaulis",
      "Escherichia coli"
    ),
    samp_tax = list(wbh_lutea, wbh_lutea, wbh_lutea, wbh_lutea),
    cand_tax = list(wbh_acaulis, wbh_acaulis, wbh_acaulis, unrelated)
  )
  out <- .weight_bio_score_ranks(df2, wbh_rank_scores(), list())
  # Pairs sharing no rank score 0, which matches no rank weight, so they get no
  # occurrence label and no row either.
  expect_identical(nrow(out), 0L)
})

test_that(".weight_bio_score_ranks ignores notClassified and NA rank values", {
  samp <- replace(wbh_lutea, 8L, "notClassified")
  cand <- replace(wbh_acaulis, 8L, "notClassified")
  cand_na <- replace(wbh_acaulis, 8L, NA)
  df2 <- wbh_df2(
    samp_name = c("Gentiana lutea", "Gentiana lutea"),
    cand_name = c("Gentiana acaulis", "Gentiana acaulis"),
    samp_tax = list(samp, wbh_lutea),
    cand_tax = list(cand, cand_na)
  )
  out <- .weight_bio_score_ranks(df2, wbh_rank_scores(), list())
  # The genus does not count, so the tribe is the deepest shared rank
  expect_identical(out$score_biological, c(0.7, 0.7))
  expect_identical(
    out$candidate_structure_organism_occurrence_closest,
    c("Gentianeae", "Gentianeae")
  )
})

test_that(".weight_bio_score_ranks gives Biota candidates the biota score", {
  biota <- c("Biota", rep(NA_character_, 9L))
  df2 <- wbh_df2(
    samp_name = c("Gentiana lutea", "ND"),
    cand_name = c("Biota", "Biota"),
    samp_tax = list(wbh_lutea, wbh_lutea),
    cand_tax = list(biota, biota)
  )
  out <- .weight_bio_score_ranks(
    df2,
    wbh_rank_scores(default_bio_scores(score_biological_biota = 0.33)),
    list()
  )
  # Only the pair with a known sample organism is scored
  expect_identical(out$sample_organism_name, "Gentiana lutea")
  expect_identical(out$score_biological, 0.33)
  expect_identical(
    out$candidate_structure_organism_occurrence_closest,
    "Biota"
  )
})

test_that(".weight_bio_score_ranks matches multi-valued samples by token", {
  samp <- replace(wbh_lutea, 8:9, c("Gentiana $ Swertia", NA))
  df2 <- wbh_df2(
    samp_name = c("Mixed sample", "Mixed sample", "Mixed sample"),
    cand_name = c("Swertia perennis", "Gentiana acaulis", "Swert"),
    samp_tax = rep(list(samp), 3L),
    cand_tax = list(
      wbh_swertia,
      wbh_acaulis,
      replace(wbh_swertia, 8L, "Swert")
    )
  )
  out <- .weight_bio_score_ranks(df2, wbh_rank_scores(), list())
  # Either token matches the genus; a prefix ("Swert") does not
  expect_identical(out$score_biological, c(0.8, 0.8, 0.7))
  expect_identical(
    out$candidate_structure_organism_occurrence_closest,
    c("Swertia", "Gentiana", "Gentianeae")
  )
})

test_that(".weight_bio_score_ranks lets a subrank beat its parent rank", {
  df2 <- wbh_df2(
    samp_name = c("Gentiana lutea", "Gentiana lutea"),
    cand_name = c("Gentiana acaulis", "Gentiana x"),
    samp_tax = list(wbh_lutea, wbh_lutea),
    cand_tax = list(wbh_acaulis, wbh_acaulis)
  )
  df2$sample_organism_08_1_subgenus <- c("Gentiana sect. A", "Gentiana sect. A")
  df2$candidate_organism_08_1_subgenus <- c("Gentiana sect. A", "Other")

  out <- .weight_bio_score_ranks(
    df2,
    wbh_rank_scores(),
    list(wbh_subgenus_spec)
  )
  expect_identical(out$score_biological, c(0.85, 0.8))
  expect_identical(
    out$candidate_structure_organism_occurrence_closest,
    c("Gentiana sect. A", "Gentiana")
  )
})

test_that(".weight_bio_score_ranks labels ties between equal weights with the deepest matched rank", {
  df2 <- wbh_df2(
    samp_name = c("Gentiana lutea", "Gentiana lutea"),
    cand_name = c("Gentiana acaulis", "Gentiana acaulis"),
    samp_tax = list(wbh_lutea, wbh_lutea),
    cand_tax = list(wbh_acaulis, replace(wbh_acaulis, 1L, NA))
  )
  out <- .weight_bio_score_ranks(
    df2,
    wbh_rank_scores(default_bio_scores(.all = 1)),
    list()
  )
  # Forward coarsest-to-finest pass checks that each rank actually matched,
  # so equal weights report the deepest shared rank (genus) and NA domain
  # does not drop the scored pair.
  expect_identical(
    out$candidate_organism_name,
    c("Gentiana acaulis", "Gentiana acaulis")
  )
  expect_identical(out$score_biological, c(1, 1))
  expect_identical(
    out$candidate_structure_organism_occurrence_closest,
    c("Gentiana", "Gentiana")
  )
})

## .weight_bio_attach_single ----

test_that(".weight_bio_attach_single returns all-NA vectors for empty inputs", {
  ann <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("IK_A", "IK_B")
  )
  init <- tidytable::tidytable(
    sample_organism_name = "Gentiana lutea",
    candidate_organism_name = "Gentiana acaulis",
    score_biological = 0.8,
    candidate_structure_organism_occurrence_closest = "Gentiana"
  )
  df1 <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "IK_A",
    candidate_organism_name = "Gentiana acaulis"
  )
  all_na <- list(
    score_biological = c(NA_real_, NA_real_),
    occ_closest = c(NA_character_, NA_character_)
  )
  expect_identical(.weight_bio_attach_single(ann, init[0L, ], df1), all_na)
  expect_identical(.weight_bio_attach_single(ann, init, df1[0L, ]), all_na)
  expect_identical(
    .weight_bio_attach_single(ann[0L, ], init, df1),
    list(score_biological = numeric(0L), occ_closest = character(0L))
  )
})

test_that(".weight_bio_attach_single keeps the best candidate per structure", {
  ann <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_C",
      "IK_A"
    )
  )
  init <- tidytable::tidytable(
    sample_organism_name = "Gentiana lutea",
    candidate_organism_name = c(
      "Swertia perennis",
      "Gentiana acaulis",
      "Gentiana punctata"
    ),
    score_biological = c(0.7, 0.8, 0.8),
    candidate_structure_organism_occurrence_closest = c(
      "Gentianeae",
      "Gentiana",
      "Gentiana"
    )
  )
  df1 <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_A",
      "IK_B",
      "IK_B",
      "IK_C"
    ),
    candidate_organism_name = c(
      "Swertia perennis",
      "Gentiana acaulis",
      "Gentiana punctata",
      "Gentiana acaulis",
      "Unscored organism"
    )
  )
  out <- .weight_bio_attach_single(ann, init, df1)
  # IK_A: 0.8 beats 0.7; IK_B: tie at 0.8, first in df1 order wins
  # (punctata); IK_C: its only organism has no score
  expect_identical(out$score_biological, c(0.8, 0.8, NA, 0.8))
  expect_identical(
    out$occ_closest,
    c("Gentiana", "Gentiana", NA, "Gentiana")
  )
})

test_that(".weight_bio_attach_single keeps the highest score for duplicate candidates", {
  ann <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "IK_A"
  )
  init <- tidytable::tidytable(
    sample_organism_name = "Gentiana lutea",
    candidate_organism_name = c("Gentiana acaulis", "Gentiana acaulis"),
    score_biological = c(0.5, 0.8),
    candidate_structure_organism_occurrence_closest = c(
      "Gentianales",
      "Gentiana"
    )
  )
  df1 <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "IK_A",
    candidate_organism_name = "Gentiana acaulis"
  )
  out <- .weight_bio_attach_single(ann, init, df1)
  expect_identical(out$score_biological, 0.8)
  expect_identical(out$occ_closest, "Gentiana")
})

## .weight_bio_attach_scores ----

test_that(".weight_bio_attach_scores dispatches and drops organism columns", {
  ann <- wbh_annotation(
    ik = c("IK_A", "IK_B"),
    samp_name = "Gentiana lutea",
    samp_tax = list(wbh_lutea, wbh_lutea),
    feature_id = c("F1", "F2")
  )
  ann$candidate_organism_extra <- "x"
  init <- tidytable::tidytable(
    sample_organism_name = "Gentiana lutea",
    candidate_organism_name = "Gentiana acaulis",
    score_biological = 0.8,
    candidate_structure_organism_occurrence_closest = "Gentiana"
  )
  df1_single <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = "IK_A",
    candidate_organism_name = "Gentiana acaulis"
  )

  single <- .weight_bio_attach_scores(ann, init, df1_single, TRUE)
  expect_identical(
    names(single),
    c(
      "feature_id",
      "candidate_structure_inchikey_connectivity_layer",
      "score_biological",
      "candidate_structure_organism_occurrence_closest"
    )
  )
  expect_identical(single$score_biological, c(0.8, NA))
  expect_identical(
    single$candidate_structure_organism_occurrence_closest,
    c("Gentiana", NA)
  )
  # The input table is not modified by reference
  expect_true("sample_organism_name" %in% names(ann))

  multi <- .weight_bio_attach_scores(
    ann,
    init,
    list(
      ann_ik_u = c("IK_A", "IK_B"),
      ann_so_u = c("Gentiana lutea", "Gentiana lutea"),
      sop_ik_org = df1_single
    ),
    FALSE
  )
  expect_identical(multi$score_biological, c(0.8, NA))
  expect_identical(names(multi), names(single))
})

test_that(".weight_bio_attach_scores handles an empty annotation table", {
  ann <- wbh_annotation(character(0L), character(0L), list())
  init <- tidytable::tidytable(
    sample_organism_name = character(0L),
    candidate_organism_name = character(0L),
    score_biological = numeric(0L),
    candidate_structure_organism_occurrence_closest = character(0L)
  )
  out <- .weight_bio_attach_scores(
    ann,
    init,
    tidytable::tidytable(
      candidate_structure_inchikey_connectivity_layer = character(0L),
      candidate_organism_name = character(0L)
    ),
    TRUE
  )
  expect_identical(nrow(out), 0L)
  expect_identical(
    names(out),
    c(
      "candidate_structure_inchikey_connectivity_layer",
      "score_biological",
      "candidate_structure_organism_occurrence_closest"
    )
  )
})

## .weight_bio_combine_spectral ----

test_that(".weight_bio_combine_spectral adds a missing confidence column", {
  tbl <- tidytable::tidytable(
    candidate_score_sirius_csi = c(-100, NA),
    candidate_score_similarity = c(NA, 0.6),
    score_biological = c(0.4, NA)
  )
  out <- .weight_bio_combine_spectral(
    tbl,
    weight_biological = 1,
    weight_spectral = 1,
    spectral_fusion = "mean",
    use_zodiac = FALSE
  )
  expect_identical(
    out$candidate_score_sirius_confidence,
    c(NA_real_, NA_real_)
  )
  # sigmoid((-100 + 100) / 20) = 0.5; similarity alone stays as is
  expect_equal(out$candidate_score_pseudo_initial, c(0.5, 0.6))
  expect_equal(
    out$score_weighted_bio,
    compute_weighted_sum(c(0.4, NA), c(0.5, 0.6), weights = c(1, 1))
  )
})

test_that(".weight_bio_combine_spectral prefers SIRIUS confidence over CSI", {
  tbl <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    candidate_score_sirius_csi = c(-100, -100, -100),
    candidate_score_sirius_confidence = c(0.9, NA, 0.2),
    candidate_score_sirius_zodiac = c(2, 0.5, NA),
    candidate_score_similarity = c(NA, NA, 0.6),
    score_biological = c(0.4, 0.4, 0.4)
  )

  no_zodiac <- .weight_bio_combine_spectral(
    data.table::copy(tbl),
    weight_biological = 1,
    weight_spectral = 3,
    spectral_fusion = "mean",
    use_zodiac = FALSE
  )
  # row 3: mean(0.6, 0.2) = 0.4
  expect_equal(no_zodiac$candidate_score_pseudo_initial, c(0.9, 0.5, 0.4))
  expect_equal(
    no_zodiac$score_weighted_bio,
    compute_weighted_sum(
      c(0.4, 0.4, 0.4),
      c(0.9, 0.5, 0.4),
      weights = c(1, 3)
    )
  )

  with_zodiac <- .weight_bio_combine_spectral(
    data.table::copy(tbl),
    weight_biological = 1,
    weight_spectral = 3,
    spectral_fusion = "mean",
    use_zodiac = TRUE
  )
  # row 1: ZODIAC 2 is clamped to 1, so 0.9; row 2: CSI 0.5 * ZODIAC 0.5;
  # row 3: NA ZODIAC leaves the confidence 0.2, mean with 0.6 is 0.4
  expect_equal(with_zodiac$candidate_score_pseudo_initial, c(0.9, 0.25, 0.4))
})

test_that(".weight_bio_combine_spectral keeps the CSI order below the confident top hit", {
  csi <- transform_score_sirius_csi(c(-50, -100, -150))
  expected <- c(0.3 * csi / csi[[1L]], NA, 0.6)
  score <- function(confidence) {
    .weight_bio_combine_spectral(
      tidytable::tidytable(
        feature_id = c("F1", "F1", "F1", "F1", "F2"),
        candidate_score_sirius_csi = c(-50, -100, -150, NA, NA),
        candidate_score_sirius_confidence = confidence,
        candidate_score_similarity = NA_real_,
        score_biological = NA_real_
      ),
      weight_biological = 1,
      weight_spectral = 1,
      spectral_fusion = "mean",
      use_zodiac = FALSE
    )$candidate_score_pseudo_initial
  }
  # Confidence written on the top hit only, or repeated on every candidate.
  expect_equal(score(c(0.3, NA, NA, NA, 0.6)), expected)
  expect_equal(score(c(0.3, 0.3, 0.3, NA, 0.6)), expected)
})

test_that("a de novo structure does not take the COSMIC confidence of the database hit", {
  csi <- c(-75, -142, -150, -170, -140)
  out <- .weight_bio_combine_spectral(
    tidytable::tidytable(
      feature_id = "F1",
      candidate_score_sirius_csi = csi,
      # Structures without confidence only come from MSNovelist.
      candidate_score_sirius_confidence = c(NA, 0.3, 0.3, NA, NA),
      candidate_score_similarity = NA_real_,
      score_biological = NA_real_
    ),
    1,
    1,
    "mean",
    FALSE
  )
  score <- transform_score_sirius_csi(csi)
  expect_equal(
    out$candidate_score_pseudo_initial,
    c(
      0.3 + 0.7 * (score[[1L]] - score[[2L]]) / (1 - score[[2L]]),
      0.3,
      0.3 * score[3:4] / score[[2L]],
      0.3 + 0.7 * (score[[5L]] - score[[2L]]) / (1 - score[[2L]])
    )
  )
  expect_identical(order(out$candidate_score_pseudo_initial), order(csi))
  expect_identical(
    out$candidate_score_sirius_confidence,
    c(NA, 0.3, NA, NA, NA)
  )
})

test_that("the COSMIC confidence of the best CSI hit is no evidence for the other candidates", {
  candidates <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2"),
    candidate_score_sirius_csi = c(-50, -150, NA),
    candidate_score_sirius_confidence = c(0.95, 0.95, 0.6),
    candidate_score_similarity = NA_real_,
    score_biological = 1
  )
  out <- .weight_bio_combine_spectral(candidates, 1, 1, "mean", FALSE)
  expect_identical(
    out$candidate_score_sirius_confidence,
    c(0.95, NA_real_, 0.6)
  )
  kept <- filter_high_evidence_only(tidytable::mutate(
    out,
    score_weighted_chemo = 0.95
  ))
  expect_identical(kept$candidate_score_sirius_csi, c(-50, NA_real_))
})

test_that(".weight_bio_combine_spectral handles all-NA and empty tables", {
  tbl <- tidytable::tidytable(
    candidate_score_sirius_csi = NA_real_,
    candidate_score_similarity = NA_real_,
    score_biological = NA_real_
  )
  out <- .weight_bio_combine_spectral(tbl, 1, 1, "mean", FALSE)
  expect_identical(out$candidate_score_pseudo_initial, NA_real_)
  # Current behaviour: compute_weighted_sum() treats NA components as 0, so a
  # row with no biological and no spectral evidence scores 0, not NA as its
  # roxygen ("NA for rows with no evidence") says.
  expect_identical(out$score_weighted_bio, 0)

  empty <- .weight_bio_combine_spectral(tbl[0L, ], 1, 1, "mean", FALSE)
  expect_identical(nrow(empty), 0L)
  expect_true(
    all(
      c(
        "candidate_score_sirius_confidence",
        "candidate_score_pseudo_initial",
        "score_weighted_bio"
      ) %in%
        names(empty)
    )
  )
})

test_that(".weight_bio_combine_spectral guards best_csi == 1 against NaN", {
  tbl <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    candidate_score_sirius_csi = c(1000, 1000),
    candidate_score_sirius_confidence = c(0.6, NA_real_),
    candidate_score_similarity = c(NA_real_, NA_real_),
    score_biological = c(0, 0)
  )
  out <- .weight_bio_combine_spectral(tbl, 0, 1, "mean", FALSE)
  expect_false(any(is.nan(out$candidate_score_pseudo_initial)))
  expect_equal(out$candidate_score_pseudo_initial, c(0.6, 1))
})

test_that(".weight_bio_blank_homonyms ignores NA sample genera", {
  sop <- tidytable::tidytable(
    organism_taxonomy_02kingdom = c("Archaeplastida", "Metazoa", NA_character_),
    organism_taxonomy_08genus = c("Pieris", "Pieris", NA_character_),
    organism_taxonomy_09species = c(
      "Pieris japonica",
      "Pieris rapae",
      "Unknown sp."
    )
  )
  taxed_mixed <- tidytable::tidytable(
    sample_organism_02_kingdom = c("Archaeplastida", "Archaeplastida"),
    sample_organism_08_genus = c("Pieris", NA_character_),
    sample_organism_09_species = c("Pieris japonica", NA_character_)
  )
  other <- tidytable::tidytable(
    sample_organism_02_kingdom = "Archaeplastida",
    sample_organism_08_genus = "Rosa",
    sample_organism_09_species = "Rosa canina"
  )
  expect_identical(.weight_bio_blank_homonyms(sop, other), sop)

  out_mixed <- .weight_bio_blank_homonyms(sop, taxed_mixed)
  expect_identical(
    out_mixed$organism_taxonomy_09species[[1L]],
    "Pieris japonica"
  )
  expect_true(is.na(out_mixed$organism_taxonomy_08genus[[2L]]))
  expect_true(is.na(out_mixed$organism_taxonomy_09species[[2L]]))
  expect_identical(out_mixed$organism_taxonomy_09species[[3L]], "Unknown sp.")

  taxed_all_na <- tidytable::tidytable(
    sample_organism_02_kingdom = NA,
    sample_organism_08_genus = NA,
    sample_organism_09_species = NA
  )
  out_na <- .weight_bio_blank_homonyms(sop, taxed_all_na)
  expect_identical(
    out_na$organism_taxonomy_09species,
    sop$organism_taxonomy_09species
  )
})
