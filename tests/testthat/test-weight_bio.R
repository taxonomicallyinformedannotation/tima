# Test Suite: weight_bio ----
# Tests the biological weighting step. Uses shared helpers to avoid
# repeating 25-line SOP builder boilerplate in every test.

library(testthat)

# ---- shared helpers ----------------------------------------------------------

# Default weight_bio score parameters (avoid repeating 11 args everywhere)
DEFAULT_BIO_SCORES <- c(
  list(weight_spectral = 0.5, weight_biological = 0.5),
  default_bio_scores(include_subranks = FALSE)
)

# Build a minimal SOP row for the given inchikey and organism taxonomy
sop_for <- function(
  inchikey,
  organism = "Gentiana lutea",
  ottid = "123456",
  domain = "Eukaryota",
  kingdom = "Plantae",
  phylum = "Tracheophyta",
  class_tax = "Magnoliopsida",
  order_tax = "Gentianales",
  family = "Gentianaceae",
  tribe = NA_character_,
  genus = "Gentiana",
  species = "Gentiana lutea",
  varietas = NA_character_
) {
  tidytable::tidytable(
    structure_inchikey_connectivity_layer = inchikey,
    organism_name = organism,
    organism_taxonomy_ottid = ottid,
    organism_taxonomy_01domain = domain,
    organism_taxonomy_02kingdom = kingdom,
    organism_taxonomy_03phylum = phylum,
    organism_taxonomy_04class = class_tax,
    organism_taxonomy_05order = order_tax,
    organism_taxonomy_06family = family,
    organism_taxonomy_07tribe = tribe,
    organism_taxonomy_08genus = genus,
    organism_taxonomy_09species = species,
    organism_taxonomy_10varietas = varietas
  )
}

# Thin wrapper that calls weight_bio with default scores
call_wb <- function(annotations, sop, ...) {
  do.call(
    weight_bio,
    c(
      list(
        annotation_table_taxed = annotations,
        structure_organism_pairs_table = sop
      ),
      DEFAULT_BIO_SCORES,
      list(...)
    )
  )
}

create_test_annotation <- function(
  feature_ids,
  inchikeys,
  sample_organism = "Gentiana lutea",
  domain = "Eukaryota",
  kingdom = "Plantae",
  phylum = "Tracheophyta",
  class_tax = "Magnoliopsida",
  order_tax = "Gentianales",
  family = "Gentianaceae",
  tribe = NA_character_,
  genus = "Gentiana",
  species = "Gentiana lutea",
  varietas = NA_character_,
  score_similarity = 0.8,
  score_sirius = NA_real_
) {
  n <- length(feature_ids)
  tidytable::tidytable(
    feature_id = feature_ids,
    candidate_structure_inchikey_connectivity_layer = inchikeys,
    sample_organism_name = rep_len(sample_organism, n),
    sample_organism_01_domain = rep_len(domain, n),
    sample_organism_02_kingdom = rep_len(kingdom, n),
    sample_organism_03_phylum = rep_len(phylum, n),
    sample_organism_04_class = rep_len(class_tax, n),
    sample_organism_05_order = rep_len(order_tax, n),
    sample_organism_06_family = rep_len(family, n),
    sample_organism_07_tribe = rep_len(tribe, n),
    sample_organism_08_genus = rep_len(genus, n),
    sample_organism_09_species = rep_len(species, n),
    sample_organism_10_varietas = rep_len(varietas, n),
    candidate_score_similarity = rep_len(score_similarity, n),
    candidate_score_sirius_csi = rep_len(score_sirius, n)
  )
}

# ---- input validation --------------------------------------------------------

test_that("weight_bio rejects non-data-frame annotation_table_taxed", {
  expect_error(
    call_wb("not_a_df", sop_for("IK1")),
    "data frame"
  )
})

test_that("weight_bio rejects out-of-range score parameters", {
  ann <- create_test_annotation("F1", "IK1")
  sop <- sop_for("IK1")
  expect_error(
    do.call(
      weight_bio,
      c(
        list(
          annotation_table_taxed = ann,
          structure_organism_pairs_table = sop
        ),
        modifyList(DEFAULT_BIO_SCORES, list(score_biological_domain = -0.5))
      )
    ),
    "between 0 and 1"
  )
})

test_that("weight_bio rejects a Biota score above 1", {
  ann <- create_test_annotation("F1", "IK1")
  sop <- sop_for("IK1")
  expect_error(
    do.call(
      weight_bio,
      c(
        list(
          annotation_table_taxed = ann,
          structure_organism_pairs_table = sop
        ),
        modifyList(DEFAULT_BIO_SCORES, list(score_biological_biota = 1.007276))
      )
    ),
    "between 0 and 1"
  )
})

# ---- empty input -------------------------------------------------------------

test_that("weight_bio returns 0-row data frame for empty annotation table", {
  empty <- create_test_annotation(character(0), character(0))
  result <- call_wb(empty, sop_for("IK1"))
  expect_equal(nrow(result), 0L)
  expect_s3_class(result, "data.frame")
})

# ---- taxonomic score hierarchy -----------------------------------------------

test_that("weight_bio assigns species-level score for exact species match", {
  ik <- "IK_SPECIES"
  ann <- create_test_annotation("F1", ik, species = "Gentiana lutea")
  sop <- sop_for(ik, species = "Gentiana lutea")
  out <- call_wb(ann, sop)
  expect_equal(out$score_biological[[1L]], 0.9)
})

test_that("weight_bio assigns genus-level score for same-genus different-species", {
  ik <- "IK_GENUS"
  ann <- create_test_annotation(
    "F1",
    ik,
    species = "Gentiana lutea",
    genus = "Gentiana"
  )
  sop <- sop_for(ik, species = "Gentiana acaulis", genus = "Gentiana")
  out <- call_wb(ann, sop)
  expect_equal(out$score_biological[[1L]], 0.8)
})

test_that("weight_bio assigns family-level score for same-family different-genus", {
  ik <- "IK_FAM"
  ann <- create_test_annotation(
    "F1",
    ik,
    genus = "Gentiana",
    family = "Gentianaceae"
  )
  sop <- sop_for(
    ik,
    genus = "Swertia",
    species = "Swertia perennis",
    family = "Gentianaceae"
  )
  out <- call_wb(ann, sop)
  expect_equal(out$score_biological[[1L]], 0.6)
})

test_that("weight_bio assigns 0 for unmatched structures", {
  ann <- create_test_annotation(c("F1", "F2"), c("IK_A", "IK_B"))
  sop <- sop_for("IK_DIFFERENT")
  out <- call_wb(ann, sop)
  expect_true(all(out$score_biological %in% c(0, NA_real_)))
})

# ---- Biota domain --------------------------------------------------------

test_that("weight_bio gives max score (biota) to Biota domain candidates", {
  ik <- "BDAGIHXWWSANSR"
  ann <- create_test_annotation(
    "F1",
    ik,
    domain = "Eukaryota",
    kingdom = "Metazoa"
  )
  sop <- sop_for(
    ik,
    organism = "Biota",
    ottid = "0",
    domain = "Biota",
    kingdom = NA_character_,
    phylum = NA_character_,
    class_tax = NA_character_,
    order_tax = NA_character_,
    family = NA_character_,
    genus = NA_character_,
    species = NA_character_
  )
  out <- call_wb(ann, sop)
  expect_equal(out$score_biological[[1L]], 1.0)
  expect_equal(
    out$candidate_structure_organism_occurrence_closest[[1L]],
    "Biota"
  )
})

test_that("Biota score beats exact species match", {
  ik <- "SHARED_IK"
  ann <- create_test_annotation(c("F1", "F2"), rep(ik, 2))
  sop <- tidytable::bind_rows(
    sop_for(
      ik,
      organism = "Biota",
      ottid = "0",
      domain = "Biota",
      kingdom = NA_character_,
      phylum = NA_character_,
      class_tax = NA_character_,
      order_tax = NA_character_,
      family = NA_character_,
      genus = NA_character_,
      species = NA_character_
    ),
    sop_for(ik) # exact match
  )
  out <- call_wb(ann, sop)
  expect_true(max(out$score_biological, na.rm = TRUE) == 1.0)
})

# ---- output columns ----------------------------------------------------------

test_that("weight_bio result contains score_biological and score_weighted_bio", {
  ik <- "IK_OUT"
  out <- call_wb(
    create_test_annotation("F1", ik),
    sop_for(ik)
  )
  expect_true("score_biological" %in% names(out))
  expect_true("score_weighted_bio" %in% names(out))
  expect_true("feature_id" %in% names(out))
})

test_that("weight_bio handles multiple sample organisms and SIRIUS confidence fallback", {
  ann <- tidytable::bind_rows(
    create_test_annotation(
      "F1",
      "IK1",
      sample_organism = "Gentiana lutea",
      species = "Gentiana lutea",
      score_similarity = 0.8,
      score_sirius = -100
    ) |>
      tidytable::mutate(candidate_score_sirius_confidence = 0.6),
    create_test_annotation(
      "F2",
      "IK1",
      sample_organism = "Swertia perennis",
      genus = "Swertia",
      species = "Swertia perennis",
      score_similarity = NA_real_,
      score_sirius = NA_real_
    ) |>
      tidytable::mutate(candidate_score_sirius_confidence = NA_real_)
  )
  sop <- sop_for("IK1", organism = "Gentiana lutea", species = "Gentiana lutea")

  out <- call_wb(ann, sop)
  expect_equal(nrow(out), 2L)
  # F1 matches species (0.9); F2 matches family Gentianaceae (0.6)
  expect_equal(out$score_biological[out$feature_id == "F1"], 0.9)
  expect_equal(out$score_biological[out$feature_id == "F2"], 0.6)
  # F1 pseudo initial is average of similarity (0.8) and confidence (0.6) = 0.7
  expect_equal(
    out$candidate_score_pseudo_initial[out$feature_id == "F1"],
    0.7,
    tolerance = 1e-6
  )
  # F2 has no MS2 scores so pseudo initial is NA
  expect_true(is.na(out$candidate_score_pseudo_initial[out$feature_id == "F2"]))
  # Temporary organism columns should be removed
  expect_false(any(grepl("^(candidate_organism|sample_organism)", names(out))))
})

test_that("weight_bio single_so_fast picks highest score when organism name has multiple OTT entries", {
  ann <- create_test_annotation(
    "F1",
    "IK_MULTI_OTT",
    sample_organism = "Gentiana lutea",
    species = "Gentiana lutea"
  )
  sop <- tidytable::bind_rows(
    sop_for(
      "IK_MULTI_OTT",
      organism = "Homonym sp",
      ottid = "111",
      family = "Asteraceae",
      genus = "Homonym",
      species = "Homonym sp"
    ),
    sop_for(
      "IK_MULTI_OTT",
      organism = "Homonym sp",
      ottid = "222",
      family = "Gentianaceae",
      genus = "Gentiana",
      species = "Gentiana lutea"
    )
  )

  out <- call_wb(ann, sop)
  expect_equal(out$score_biological, 0.9)
  expect_equal(
    out$candidate_structure_organism_occurrence_closest,
    "Gentiana lutea"
  )
})

test_that("corroborate_spectral_scores and weight_bio cover subranks, zodiac modulation, and empty organism matches", {
  # 1. corroborate_spectral_scores methods and edge cases
  expect_identical(
    corroborate_spectral_scores(numeric(0), numeric(0)),
    numeric(0)
  )
  expect_equal(
    corroborate_spectral_scores(
      c(NA_real_, 0.8),
      c(0.6, 0.4),
      method = "corroborated"
    ),
    c(0.6, 0.8 + 0.5 * 0.4 * 0.2)
  )
  expect_equal(
    corroborate_spectral_scores(
      c(0.5, NA_real_),
      c(0.5, 0.7),
      method = "noisy_or"
    ),
    c(0.75, 0.7)
  )

  # 2. Subranks, empty strings in SOP, missing feature_id, and Zodiac modulation of confidence & CSI
  ann_sub <- create_test_annotation(
    "F1",
    "IK_SUB",
    sample_organism = "Gentiana lutea",
    family = "Gentianaceae",
    genus = "Swertia",
    species = "Swertia perennis",
    score_similarity = 0.8,
    score_sirius = -50
  ) |>
    tidytable::mutate(
      sample_organism_05_1_infraorder = "Gentianineae",
      candidate_score_sirius_zodiac = 0.9,
      candidate_score_sirius_confidence = 0.8,
      feature_id = NULL
    )
  sop_sub <- sop_for(
    "IK_SUB",
    organism = "Gentiana lutea",
    family = "Gentianaceae",
    genus = "",
    species = ""
  ) |>
    tidytable::mutate(organism_taxonomy_05_1infraorder = "Gentianineae")

  out_sub <- call_wb(
    ann_sub,
    sop_sub,
    score_biological_infraorder = 0.65,
    spectral_fusion = "corroborated",
    use_zodiac = TRUE
  )
  expect_equal(out_sub$score_biological, 0.65)
  expect_equal(
    out_sub$candidate_structure_organism_occurrence_closest,
    "Gentianineae"
  )

  # 3. Single-organism and multi-organism paths with no matching SOP rows
  sop_empty <- sop_for("IK_OTHER")[0L, ]
  out_single_empty <- call_wb(
    create_test_annotation("F1", "IK_A", sample_organism = "OrgA"),
    sop_empty
  )
  expect_true(is.na(out_single_empty$score_biological))

  out_multi_empty <- call_wb(
    tidytable::bind_rows(
      create_test_annotation("F1", "IK_A", sample_organism = "OrgA"),
      create_test_annotation("F2", "IK_B", sample_organism = "OrgB")
    ),
    sop_empty
  )
  expect_true(all(is.na(out_multi_empty$score_biological)))
})

test_that("Biota candidates get no biological score without sample taxonomy", {
  ik <- "SHARED_IK"
  ann <- create_test_annotation("F1", ik, sample_organism = "ND")
  sop <- sop_for(
    ik,
    organism = "Biota",
    ottid = "0",
    domain = "Biota",
    kingdom = NA_character_,
    phylum = NA_character_,
    class_tax = NA_character_,
    order_tax = NA_character_,
    family = NA_character_,
    genus = NA_character_,
    species = NA_character_
  )
  out <- call_wb(ann, sop)
  expect_true(all(is.na(out$score_biological) | out$score_biological == 0))
})

test_that("weight_bio scores multiple sample organisms sharing candidate structures without Cartesian drift", {
  ann <- tidytable::bind_rows(
    create_test_annotation("F1", "IK_SHARED", sample_organism = "OrgA"),
    create_test_annotation("F2", "IK_SHARED", sample_organism = "OrgB")
  )
  sop <- tidytable::bind_rows(
    sop_for("IK_SHARED", organism = "OrgA", ottid = "1001"),
    sop_for("IK_SHARED", organism = "OrgB", ottid = "1002")
  )
  out_multi <- call_wb(ann, sop)
  out_single_a <- call_wb(ann[1L, ], sop)
  out_single_b <- call_wb(ann[2L, ], sop)
  expect_equal(
    out_multi$score_biological[[1L]],
    out_single_a$score_biological[[1L]]
  )
  expect_equal(
    out_multi$score_biological[[2L]],
    out_single_b$score_biological[[1L]]
  )
})

test_that("multi-organism helpers return empty results when structures or organisms do not overlap", {
  sop_ik_org <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("IK_A", "IK_B"),
    candidate_organism_name = c("CandA", "CandB")
  )
  sample_tax <- tidytable::tidytable(
    sample_organism_name = c("OrgA", "OrgB"),
    sample_organism_01_domain = "Eukaryota"
  )
  cand_tax <- tidytable::tidytable(
    candidate_organism_name = c("CandA", "CandB"),
    candidate_organism_01_domain = "Eukaryota"
  )

  # No annotated structure has any structure-organism pair
  no_overlap <- .weight_bio_build_df2_multi(
    ann_ik = c("IK_X", "IK_Y"),
    ann_so = c("OrgA", "OrgB"),
    u_ann_so = c("OrgA", "OrgB"),
    sop_ik_org = sop_ik_org,
    sample_tax_distinct = sample_tax,
    cand_tax_distinct = cand_tax
  )
  expect_identical(nrow(no_overlap$df2), 0L)
  expect_identical(no_overlap$df1$ann_ik_u, c("IK_X", "IK_Y"))

  overlap <- .weight_bio_build_df2_multi(
    ann_ik = c("IK_A", "IK_B"),
    ann_so = c("OrgA", "OrgB"),
    u_ann_so = c("OrgA", "OrgB"),
    sop_ik_org = sop_ik_org,
    sample_tax_distinct = sample_tax,
    cand_tax_distinct = cand_tax
  )
  expect_identical(overlap$df2$sample_organism_name, c("OrgA", "OrgB"))
  expect_identical(overlap$df2$candidate_organism_name, c("CandA", "CandB"))

  annot <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = c("IK_A", "IK_B"),
    sample_organism_name = c("OrgA", "OrgB")
  )
  init <- tidytable::tidytable(
    sample_organism_name = "OrgA",
    candidate_organism_name = "CandA",
    score_biological = 0.5,
    candidate_structure_organism_occurrence_closest = "CandA"
  )
  all_na <- list(
    score_biological = rep(NA_real_, 2L),
    occ_closest = rep(NA_character_, 2L)
  )

  # Structure-organism pairs reference no annotated structure
  expect_identical(
    .weight_bio_attach_multi(
      annot,
      init,
      list(
        ann_ik_u = c("IK_X", "IK_Y"),
        ann_so_u = c("OrgA", "OrgB"),
        sop_ik_org = sop_ik_org
      )
    ),
    all_na
  )

  # OrgA's structure has no pair (IK_C) and OrgB has no initial score, so
  # every sample organism is skipped and no winner is recorded
  expect_identical(
    .weight_bio_attach_multi(
      tidytable::tidytable(
        candidate_structure_inchikey_connectivity_layer = c("IK_C", "IK_B"),
        sample_organism_name = c("OrgA", "OrgB")
      ),
      tidytable::bind_rows(
        init,
        tidytable::tidytable(
          sample_organism_name = "OrgB",
          candidate_organism_name = "CandA",
          score_biological = 0.2,
          candidate_structure_organism_occurrence_closest = "CandA"
        )
      ),
      list(
        ann_ik_u = c("IK_C", "IK_B", "IK_A"),
        ann_so_u = c("OrgA", "OrgB", "OrgC"),
        sop_ik_org = sop_ik_org
      )
    ),
    all_na
  )

  # Scored path: OrgA wins CandA's score for IK_A
  scored <- .weight_bio_attach_multi(
    annot,
    init,
    list(
      ann_ik_u = c("IK_A", "IK_B"),
      ann_so_u = c("OrgA", "OrgB"),
      sop_ik_org = sop_ik_org
    )
  )
  expect_identical(scored$score_biological, c(0.5, NA_real_))
  expect_identical(scored$occ_closest, c("CandA", NA_character_))
})

test_that("weight_bio logs SOP coverage warnings and respects pre-pushdown sop_taxonomy_counts attribute", {
  ann <- create_test_annotation(
    feature_ids = c("F1", "F2"),
    inchikeys = c("IK_A", "IK_B"),
    sample_organism = c("Mus musculus", "Bacteroides caecimuris"),
    domain = c("Eukaryota", "Bacteria"),
    kingdom = c("Metazoa", "Bacteria"),
    phylum = c("Chordata", "Bacteroidota"),
    class_tax = c("Mammalia", "Bacteroidia"),
    order_tax = c("Rodentia", "Bacteroidales"),
    family = c("Muridae", "Bacteroidaceae"),
    genus = c("Mus", "Bacteroides"),
    species = c("Mus musculus", "Bacteroides caecimuris")
  )
  sop <- sop_for(
    inchikey = "IK_A",
    organism = "Rattus norvegicus",
    domain = "Eukaryota",
    kingdom = "Metazoa",
    phylum = "Chordata",
    class_tax = "Mammalia",
    order_tax = "Rodentia",
    family = "Muridae",
    genus = "Rattus",
    species = "Rattus norvegicus"
  )

  td <- withr::local_tempdir()
  withr::local_envvar(TIMA_LOG_FILE = file.path(td, "wb_test.log"))
  ensure_logging_initialized()
  old_thresh <- lgr::lgr$threshold
  withr::defer(lgr::lgr$set_threshold(old_thresh))
  lgr::lgr$set_threshold(400L)

  # Direct call without pre-computed attribute sees 0 pairs for Mus musculus / Bacteroides
  app <- lgr::AppenderBuffer$new()
  lgr::lgr$add_appender(app, name = "test_mem_wb")
  withr::defer(lgr::lgr$remove_appender("test_mem_wb"))

  out <- call_wb(ann, sop)
  expect_true(is.data.frame(out))
  warn_msgs <- app$data$msg[app$data$level == 300L]
  info_msgs <- app$data$msg[app$data$level == 400L]
  expect_true(any(grepl(
    "\\[weight_bio\\] SOP coverage for Mus musculus",
    info_msgs
  )))
  expect_true(any(grepl(
    "\\[weight_bio\\] Low SOP taxonomy coverage.*2/2",
    warn_msgs
  )))

  # Pushdown-safe sop_taxonomy_counts attribute takes precedence
  attr(sop, "sop_taxonomy_counts") <- list(
    species = c("Mus musculus" = 119L, "Arabidopsis thaliana" = 5000L),
    genus = c("Mus" = 130L, "Arabidopsis" = 6000L)
  )
  app2 <- lgr::AppenderBuffer$new()
  lgr::lgr$add_appender(app2, name = "test_mem_wb2")
  withr::defer(lgr::lgr$remove_appender("test_mem_wb2"))
  call_wb(ann, sop)
  info2 <- app2$data$msg[app2$data$level == 400L]
  expect_true(any(grepl(
    "Mus musculus.*119 species pair\\(s\\), 130 genus pair\\(s\\)",
    info2
  )))
})

test_that(".weight_bio_score_ranks resolves equal rank scores, ties, and zero domain weight", {
  rank_scores <- list(
    domain = 0.0,
    kingdom = 0.1,
    phylum = 0.2,
    class = 0.3,
    order = 0.4,
    family = 0.5,
    tribe = 0.5,
    genus = 0.5,
    species = 0.9,
    variety = 1.0,
    biota = 0.05
  )

  df2 <- tidytable::tidytable(
    sample_organism_name = c("S1", "S2", "S3"),
    candidate_organism_name = c("C1", "C2", "C3"),
    sample_organism_01_domain = c("Eukaryota", "Eukaryota", "Eukaryota"),
    candidate_organism_01_domain = c("Eukaryota", "Eukaryota", "Eukaryota"),
    sample_organism_02_kingdom = c(NA_character_, NA_character_, NA_character_),
    candidate_organism_02_kingdom = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    sample_organism_03_phylum = c(NA_character_, NA_character_, NA_character_),
    candidate_organism_03_phylum = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    sample_organism_04_class = c(NA_character_, NA_character_, NA_character_),
    candidate_organism_04_class = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    sample_organism_05_order = c(NA_character_, NA_character_, NA_character_),
    candidate_organism_05_order = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    sample_organism_06_family = c(NA_character_, "FamMatch", NA_character_),
    candidate_organism_06_family = c(NA_character_, "FamMatch", NA_character_),
    sample_organism_07_tribe = c(NA_character_, NA_character_, NA_character_),
    candidate_organism_07_tribe = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    sample_organism_08_genus = c("GenusHit", "GenusTie", NA_character_),
    candidate_organism_08_genus = c("GenusHit", "GenusTie", NA_character_),
    sample_organism_09_species = c(NA_character_, NA_character_, NA_character_),
    candidate_organism_09_species = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    sample_organism_10_varietas = c(
      NA_character_,
      NA_character_,
      NA_character_
    ),
    candidate_organism_10_varietas = c(
      NA_character_,
      NA_character_,
      NA_character_
    )
  )

  res <- .weight_bio_score_ranks(
    df2 = df2,
    rank_scores = rank_scores,
    active_subranks = list()
  )
  # Row 1: tribe = NA with equal score (0.5) must not clobber genus match
  # Row 2: equal fine/coarse tie (family = 0.5, genus = 0.5) picks finest (genus)
  # Row 3: domain = 0.0 must not emit a bogus closest-occurrence match
  expect_identical(res$sample_organism_name, c("S1", "S2"))
  expect_identical(res$score_biological, c(0.5, 0.5))
  expect_identical(
    res$candidate_structure_organism_occurrence_closest,
    c("GenusHit", "GenusTie")
  )
})
