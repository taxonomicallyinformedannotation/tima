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

  # The score does not depend on the other organisms of the study
  other <- create_test_annotation(
    "F2",
    "IK_MULTI_OTT",
    sample_organism = "Homo sapiens",
    species = "Homo sapiens"
  )
  with_other <- call_wb(tidytable::bind_rows(ann, other), sop)
  expect_equal(with_other$score_biological[[1L]], 0.9)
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
  lg <- lgr::get_logger("tima")
  old_thresh <- lg$threshold
  withr::defer(lg$set_threshold(old_thresh))
  lg$set_threshold(400L)

  # Direct call without pre-computed attribute sees 0 pairs for Mus musculus / Bacteroides
  app <- lgr::AppenderBuffer$new()
  lg$add_appender(app, name = "test_mem_wb")
  withr::defer(lg$remove_appender("test_mem_wb"))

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
  lg$add_appender(app2, name = "test_mem_wb2")
  withr::defer(lg$remove_appender("test_mem_wb2"))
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

# ---- SOP-coverage taxonomic backoff ------------------------------------------

test_that("SOP-coverage backoff leaves pseudocount=0 identical and keeps well-sampled species near static", {
  base_scores <- list(
    domain = 0.1,
    kingdom = 0.2,
    phylum = 0.3,
    class = 0.4,
    order = 0.5,
    family = 0.6,
    tribe = 0.7,
    genus = 0.8,
    species = 0.9,
    variety = 1.0,
    biota = 1.0
  )
  lin_well <- c(
    domain = "Eukaryota",
    kingdom = "Metazoa",
    phylum = "Chordata",
    class = "Mammalia",
    order = "Primates",
    family = "Hominidae",
    tribe = NA_character_,
    genus = "Homo",
    species = "Homo sapiens",
    variety = NA_character_
  )
  counts_well <- list(
    class = c(Mammalia = 200000L),
    order = c(Primates = 180000L),
    family = c(Hominidae = 180000L),
    tribe = integer(0L),
    genus = c(Homo = 180000L),
    species = c("Homo sapiens" = 180000L)
  )

  # Disabled (m = 0)
  eff_off <- .compute_effective_bio_rank_scores(
    member_lineage = lin_well,
    rank_scores = base_scores,
    active_subranks = list(),
    rank_counts = counts_well,
    pseudocount = 0,
    min_rank = "class",
    residual = 0.10
  )
  expect_equal(eff_off[["class"]], 0.4)
  expect_equal(eff_off[["genus"]], 0.8)
  expect_equal(eff_off[["species"]], 0.9)

  # Well-sampled organism (n = 180000, m = 1000) stays within < 0.01 of static,
  # and NA tribe does NOT inflate scores.
  eff_well <- .compute_effective_bio_rank_scores(
    member_lineage = lin_well,
    rank_scores = base_scores,
    active_subranks = list(),
    rank_counts = counts_well,
    pseudocount = 1000,
    min_rank = "class",
    residual = 0.10
  )
  expect_lt(abs(eff_well[["class"]] - 0.4), 0.01)
  expect_lt(abs(eff_well[["order"]] - 0.5), 0.01)
  expect_lt(abs(eff_well[["family"]] - 0.6), 0.01)
  expect_lt(abs(eff_well[["genus"]] - 0.8), 0.01)
  expect_equal(eff_well[["species"]], 0.9)
})

test_that("SOP-coverage backoff lifts sparse organism class match while keeping monotonicity and coarse ranks fixed", {
  base_scores <- list(
    domain = 0.1,
    kingdom = 0.2,
    phylum = 0.3,
    class = 0.4,
    order = 0.5,
    family = 0.6,
    tribe = 0.7,
    genus = 0.8,
    species = 0.9,
    variety = 1.0,
    biota = 1.0
  )
  lin_sparse <- c(
    domain = "Eukaryota",
    kingdom = "Metazoa",
    phylum = "Chordata",
    class = "Mammalia",
    order = "Rodentia",
    family = "Muridae",
    tribe = NA_character_,
    genus = "Mus",
    species = "Mus musculus",
    variety = NA_character_
  )
  counts_sparse <- list(
    class = c(Mammalia = 200000L),
    order = c(Rodentia = 150L),
    family = c(Muridae = 120L),
    tribe = integer(0L),
    genus = c(Mus = 100L),
    species = c("Mus musculus" = 100L)
  )

  eff <- .compute_effective_bio_rank_scores(
    member_lineage = lin_sparse,
    rank_scores = base_scores,
    active_subranks = list(),
    rank_counts = counts_sparse,
    pseudocount = 1000,
    min_rank = "class",
    residual = 0.10
  )
  expect_gt(eff[["class"]], 0.75)
  expect_lt(eff[["class"]], eff[["order"]])
  expect_lt(eff[["order"]], eff[["family"]])
  expect_lt(eff[["family"]], eff[["genus"]])
  expect_lt(eff[["genus"]], eff[["species"]])
  expect_equal(eff[["species"]], 0.9)
  # Coarser than min_rank = "class" stays untouched
  expect_equal(eff[["phylum"]], 0.3)
  expect_equal(eff[["kingdom"]], 0.2)
  expect_equal(eff[["domain"]], 0.1)
})

test_that("weight_bio isolates consortium backoff per member and validates backoff args", {
  sop_tbl <- rbind(
    sop_for(
      "IK_MAMMAL",
      organism = "Homo sapiens",
      ottid = "770315",
      kingdom = "Metazoa",
      phylum = "Chordata",
      class_tax = "Mammalia",
      order_tax = "Primates",
      family = "Hominidae",
      genus = "Homo",
      species = "Homo sapiens"
    ),
    sop_for(
      "IK_CHORDATE",
      organism = "Danio rerio",
      ottid = "68500",
      kingdom = "Metazoa",
      phylum = "Chordata",
      class_tax = "Actinopteri",
      order_tax = "Cypriniformes",
      family = "Danionidae",
      genus = "Danio",
      species = "Danio rerio"
    ),
    sop_for(
      "IK_WELL_FAM",
      organism = "Shigella flexneri",
      ottid = "2",
      domain = "Bacteria",
      kingdom = "Bacteria",
      phylum = "Pseudomonadota",
      class_tax = "Gammaproteobacteria",
      order_tax = "Enterobacterales",
      family = "Enterobacteriaceae",
      genus = "Shigella",
      species = "Shigella flexneri"
    )
  )
  # Pre-filter SOP counts: Mus musculus sparse, E. coli heavily covered
  attr(sop_tbl, "sop_taxonomy_counts") <- list(
    class = c(Mammalia = 200000L, Gammaproteobacteria = 50000L),
    order = c(Rodentia = 10L, Enterobacterales = 50000L),
    family = c(Muridae = 10L, Enterobacteriaceae = 50000L),
    tribe = integer(0L),
    genus = c(Mus = 10L, Escherichia = 50000L),
    species = c("Mus musculus" = 10L, "Escherichia coli" = 50000L)
  )

  ann_cons <- create_test_annotation(
    feature_ids = c("F1", "F2", "F3"),
    inchikeys = c("IK_MAMMAL", "IK_CHORDATE", "IK_WELL_FAM"),
    sample_organism = "Mus musculus|Escherichia coli",
    domain = "Eukaryota|Bacteria",
    kingdom = "Metazoa|Bacteria",
    phylum = "Chordata|Pseudomonadota",
    class_tax = "Mammalia|Gammaproteobacteria",
    order_tax = "Rodentia|Enterobacterales",
    family = "Muridae|Enterobacteriaceae",
    tribe = NA_character_,
    genus = "Mus|Escherichia",
    species = "Mus musculus|Escherichia coli"
  )

  res <- call_wb(
    ann_cons,
    sop_tbl,
    sop_coverage_pseudocount = 1000,
    sop_coverage_min_rank = "class",
    sop_coverage_residual = 0.10
  )
  # Sparse mouse backs off strongly at class (Mammalia > 0.80)
  expect_gt(res$score_biological[res$feature_id == "F1"], 0.80)
  expect_identical(
    res$candidate_structure_organism_occurrence_closest[res$feature_id == "F1"],
    "Mammalia"
  )
  # Phylum match stays untouched at 0.30
  expect_equal(res$score_biological[res$feature_id == "F2"], 0.30)
  # Heavily covered E. coli co-member stays near static family weight (0.60)
  expect_lt(res$score_biological[res$feature_id == "F3"], 0.62)
  expect_gte(res$score_biological[res$feature_id == "F3"], 0.60)

  # Validation errors
  expect_error(
    call_wb(ann_cons, sop_tbl, sop_coverage_pseudocount = -1),
    class = "tima_validation_error"
  )
  expect_error(
    call_wb(ann_cons, sop_tbl, sop_coverage_min_rank = "phylum"),
    class = "tima_validation_error"
  )
  expect_error(
    call_wb(ann_cons, sop_tbl, sop_coverage_residual = 0),
    class = "tima_validation_error"
  )
  expect_error(
    call_wb(ann_cons, sop_tbl, sop_coverage_residual = 1.5),
    class = "tima_validation_error"
  )
})

test_that("load_structure_organism_pairs keeps full pre-filter multi-rank SOP counts", {
  td <- temp_test_dir("sop_full_counts")
  dir.create(td, recursive = TRUE, showWarnings = FALSE)
  lib_path <- file.path(td, "lib.tsv")
  df <- rbind(
    sop_for(
      "IK1",
      class_tax = "Mammalia",
      order_tax = "Primates",
      family = "Hominidae",
      genus = "Homo",
      species = "Homo sapiens"
    ),
    sop_for(
      "IK2",
      class_tax = "Mammalia",
      order_tax = "Primates",
      family = "Hominidae",
      genus = "Homo",
      species = "Homo sapiens"
    ),
    sop_for(
      "IK3",
      class_tax = "Mammalia",
      order_tax = "Rodentia",
      family = "Muridae",
      genus = "Mus",
      species = "Mus musculus"
    )
  )
  utils::write.table(df, lib_path, sep = "\t", row.names = FALSE, quote = FALSE)

  loaded <- load_structure_organism_pairs(
    library = lib_path,
    str_stereo = NULL,
    org_tax_ott = NULL,
    needed_structures = "IK3"
  )
  expect_identical(nrow(loaded), 1L)
  cnts <- attr(loaded, "sop_taxonomy_counts")
  expect_identical(unname(cnts$class[["Mammalia"]]), 3L)
  expect_identical(unname(cnts$species[["Homo sapiens"]]), 2L)
  expect_identical(unname(cnts$species[["Mus musculus"]]), 1L)
})

test_that("weight_bio handles collapsed consortium ranks (1 < ln < n_members) and pipe tokens", {
  base_scores <- list(
    domain = 0.1,
    kingdom = 0.2,
    phylum = 0.3,
    class = 0.4,
    order = 0.5,
    family = 0.6,
    tribe = 0.7,
    genus = 0.8,
    species = 0.9,
    variety = 1.0,
    biota = 1.0
  )
  specs <- .weight_bio_backoff_spec(list())
  s_row <- list(
    sample_organism_name = "OrgA|OrgB|OrgC",
    sample_organism_01_domain = "Eukaryota",
    sample_organism_02_kingdom = "Plantae",
    sample_organism_03_phylum = "Tracheophyta",
    sample_organism_04_class = "Magnoliopsida",
    sample_organism_05_order = "Ord1|Ord2",
    sample_organism_06_family = "Fam1|Fam2",
    sample_organism_07_tribe = NA_character_,
    sample_organism_08_genus = "GenA|GenB|GenC",
    sample_organism_09_species = "OrgA|OrgB|OrgC",
    sample_organism_10_varietas = NA_character_
  )
  members <- .weight_bio_split_member_lineages(s_row, specs)
  expect_length(members, 3L)
  # Ambiguous collapsed ranks must NOT be pasted together into members
  expect_true(all(vapply(
    members,
    function(m) is.na(m[["family"]]),
    logical(1)
  )))
  amb <- attr(members, "ambiguous_ranks")
  expect_identical(amb$family, c("Fam1", "Fam2"))

  # Partial cached sop_taxonomy_counts preserves pre-filter counts for present ranks
  sop_partial <- rbind(
    sop_for(
      "IK_F1",
      organism = "Org1",
      ottid = "1",
      class_tax = "Magnoliopsida",
      order_tax = "Ord1",
      family = "Fam1",
      genus = "Gen1",
      species = "Org1"
    ),
    sop_for(
      "IK_F2",
      organism = "Org2",
      ottid = "2",
      class_tax = "Magnoliopsida",
      order_tax = "Ord2",
      family = "Fam2",
      genus = "Gen2",
      species = "Org2"
    )
  )
  attr(sop_partial, "sop_taxonomy_counts") <- list(
    class = c(Magnoliopsida = 99999L),
    species = c(Org1 = 500L)
  )
  rc <- .weight_bio_extract_rank_counts(sop_partial, list())
  expect_identical(unname(rc$class[["Magnoliopsida"]]), 99999L)
  expect_true("family" %in% names(rc))

  # Ambiguous collapsed family matches conservatively at base weight (0.60),
  # never summing Fam1 + Fam2 or inheriting a sparse member's boosted weight
  df2_amb <- tidytable::tidytable(
    sample_organism_name = rep("OrgA|OrgB|OrgC", 2L),
    candidate_organism_name = c("CandFam1", "CandFam2"),
    sample_organism_01_domain = rep("Eukaryota", 2L),
    candidate_organism_01_domain = rep("Eukaryota", 2L),
    sample_organism_02_kingdom = rep("Plantae", 2L),
    candidate_organism_02_kingdom = rep("Plantae", 2L),
    sample_organism_03_phylum = rep("Tracheophyta", 2L),
    candidate_organism_03_phylum = rep("Tracheophyta", 2L),
    sample_organism_04_class = rep("Magnoliopsida", 2L),
    candidate_organism_04_class = rep("Magnoliopsida", 2L),
    sample_organism_05_order = rep("Ord1|Ord2", 2L),
    candidate_organism_05_order = c(NA_character_, NA_character_),
    sample_organism_06_family = rep("Fam1|Fam2", 2L),
    candidate_organism_06_family = c("Fam1", "Fam2"),
    sample_organism_07_tribe = rep(NA_character_, 2L),
    candidate_organism_07_tribe = rep(NA_character_, 2L),
    sample_organism_08_genus = rep("GenA|GenB|GenC", 2L),
    candidate_organism_08_genus = rep(NA_character_, 2L),
    sample_organism_09_species = rep("OrgA|OrgB|OrgC", 2L),
    candidate_organism_09_species = rep(NA_character_, 2L),
    sample_organism_10_varietas = rep(NA_character_, 2L),
    candidate_organism_10_varietas = rep(NA_character_, 2L)
  )
  counts_amb <- list(
    class = c(Magnoliopsida = 100000L),
    order = integer(0L),
    family = c(Fam1 = 10L, Fam2 = 50000L),
    tribe = integer(0L),
    genus = c(GenA = 1L, GenB = 1L, GenC = 50000L),
    species = c(OrgA = 1L, OrgB = 1L, OrgC = 50000L)
  )
  res_amb <- .weight_bio_score_ranks_backoff(
    df2 = df2_amb,
    rank_scores = base_scores,
    active_subranks = list(),
    rank_counts = counts_amb,
    pseudocount = 1000,
    min_rank = "class",
    residual = 0.10
  )
  # Wait: class Magnoliopsida IS unambiguously shared (ln=1) and boosted by sparse member,
  # so check directly that Fam1/Fam2 without shared class stay at base 0.60
  df2_amb$sample_organism_04_class <- rep(NA_character_, 2L)
  df2_amb$sample_organism_03_phylum <- rep(NA_character_, 2L)
  df2_amb$sample_organism_02_kingdom <- rep(NA_character_, 2L)
  df2_amb$sample_organism_01_domain <- rep(NA_character_, 2L)
  res_amb2 <- .weight_bio_score_ranks_backoff(
    df2 = df2_amb,
    rank_scores = base_scores,
    active_subranks = list(),
    rank_counts = counts_amb,
    pseudocount = 1000,
    min_rank = "class",
    residual = 0.10
  )
  expect_equal(res_amb2$score_biological, c(0.60, 0.60))
  expect_identical(
    res_amb2$candidate_structure_organism_occurrence_closest,
    c("Fam1", "Fam2")
  )
  # Pipe separator also works when pseudocount == 0
  res_static <- .weight_bio_score_ranks(
    df2 = df2_amb,
    rank_scores = base_scores,
    active_subranks = list(),
    sop_coverage_pseudocount = 0
  )
  expect_equal(res_static$score_biological, c(0.60, 0.60))
  expect_identical(
    res_static$candidate_structure_organism_occurrence_closest,
    c("Fam1", "Fam2")
  )
  expect_true(all(is.finite(res_amb$score_biological)))
})

test_that("weight_bio helpers handle subranks, empty tokens, NA weights, and uncached SOP tables", {
  sop_plain <- data.frame(
    organism_taxonomy_06family = c("Fam1", "Fam2"),
    stringsAsFactors = FALSE
  )
  subranks <- list(
    list(name = "subfamily", cand_col = "candidate_organism_06_2_subfamily"),
    list(cand_col = "candidate_organism_07_2_subtribe")
  )
  rc_uncached <- .weight_bio_extract_rank_counts(sop_plain, subranks)
  expect_identical(rc_uncached$family, c(Fam1 = 1L, Fam2 = 1L))

  sop_sub_cached <- data.frame(
    organism_taxonomy_06family = c("Fam1", "Fam2"),
    organism_taxonomy_06_1subfamily = c("SubF1", "SubF1"),
    stringsAsFactors = FALSE
  )
  attr(sop_sub_cached, "sop_taxonomy_counts") <- list(
    class = integer(0L),
    order = integer(0L),
    family = c(Fam1 = 9L),
    tribe = integer(0L),
    genus = integer(0L),
    species = integer(0L)
  )
  rc_sub <- .weight_bio_extract_rank_counts(
    sop_sub_cached,
    list(list(
      name = "subfamily",
      cand_col = "candidate_organism_06_1_subfamily"
    ))
  )
  expect_identical(rc_sub$subfamily, c(SubF1 = 2L))
  expect_identical(rc_sub$family, c(Fam1 = 9L))

  expect_identical(.weight_bio_split_rank_tokens("   "), character(0L))
  expect_identical(.weight_bio_token_count(NA_character_, c(A = 1L)), 0)
  expect_identical(.weight_bio_token_count("A", integer(0L)), 0)
  expect_identical(.weight_bio_token_count("ND | notClassified", c(A = 1L)), 0)
  expect_identical(.weight_bio_token_count("MissingTaxon", c(A = 1L)), 0)
  expect_identical(.weight_bio_token_count("A $ B", c(A = 2L, B = 3L)), 5)

  expect_true(.weight_bio_detect_token("A $ B", "C|B"))
  expect_false(.weight_bio_detect_token("A $ B", "C|D"))

  expect_silent(.weight_bio_log_backoff_shift(
    so = "OrgA",
    eff_list = list(c(class = NA_real_)),
    base_min_w = 0.4,
    pseudocount = 1000,
    min_rank = "class",
    residual = 0.1
  ))

  df2_inactive <- tidytable::tidytable(
    sample_organism_name = c("ND", "OrgA"),
    candidate_organism_name = c("Cand1", "notClassified"),
    candidate_organism_01_domain = c("Eukaryota", "Eukaryota"),
    sample_organism_04_class = c(NA_character_, NA_character_),
    sample_organism_05_order = c(NA_character_, NA_character_),
    sample_organism_06_family = c(NA_character_, NA_character_),
    sample_organism_07_tribe = c(NA_character_, NA_character_),
    sample_organism_08_genus = c(NA_character_, NA_character_),
    sample_organism_09_species = c(NA_character_, NA_character_),
    candidate_organism_04_class = c(NA_character_, NA_character_),
    candidate_organism_05_order = c(NA_character_, NA_character_),
    candidate_organism_06_family = c(NA_character_, NA_character_),
    candidate_organism_07_tribe = c(NA_character_, NA_character_),
    candidate_organism_08_genus = c(NA_character_, NA_character_),
    candidate_organism_09_species = c(NA_character_, NA_character_),
    sample_organism_01_domain = c(NA_character_, NA_character_),
    sample_organism_02_kingdom = c(NA_character_, NA_character_),
    candidate_organism_02_kingdom = c(NA_character_, NA_character_),
    sample_organism_03_phylum = c(NA_character_, NA_character_),
    candidate_organism_03_phylum = c(NA_character_, NA_character_),
    sample_organism_10_varietas = c(NA_character_, NA_character_),
    candidate_organism_10_varietas = c(NA_character_, NA_character_)
  )
  res_inact <- .weight_bio_score_ranks_backoff(
    df2 = df2_inactive,
    rank_scores = list(
      domain = 0.1,
      kingdom = 0.2,
      phylum = 0.3,
      class = 0.4,
      order = 0.5,
      family = 0.6,
      tribe = 0.7,
      genus = 0.8,
      species = 0.9,
      variety = 1.0,
      biota = 1.0
    ),
    active_subranks = list(),
    rank_counts = list(),
    pseudocount = 1000,
    min_rank = "class",
    residual = 0.1
  )
  expect_identical(nrow(res_inact), 0L)
  expect_identical(res_inact$score_biological, numeric(0))

  cov_log <- .log_weight_bio_sop_coverage(
    annotation_table_taxed = data.frame(
      sample_organism_09_species = "OrgA",
      sample_organism_08_genus = "GenA",
      stringsAsFactors = FALSE
    ),
    structure_organism_pairs_table = data.frame(x = 1L)
  )
  expect_identical(cov_log$species_sop_pairs, 0L)
  expect_identical(cov_log$genus_sop_pairs, 0L)
})

test_that("SOP-coverage backoff matches the documented recurrence", {
  base_scores <- list(
    domain = 0.1,
    kingdom = 0.2,
    phylum = 0.3,
    class = 0.4,
    order = 0.5,
    family = 0.6,
    tribe = 0.7,
    genus = 0.8,
    species = 0.9,
    variety = 1.0,
    biota = 1.0
  )
  lineage <- c(
    domain = "Eukaryota",
    kingdom = "Metazoa",
    phylum = "Chordata",
    class = "Mammalia",
    order = "Rodentia",
    family = "Muridae",
    tribe = NA_character_,
    genus = "Mus",
    species = "Mus musculus",
    variety = NA_character_
  )
  counts <- list(
    class = c(Mammalia = 200000L),
    order = c(Rodentia = 150L),
    family = c(Muridae = 120L),
    tribe = integer(0L),
    genus = c(Mus = 100L),
    species = c("Mus musculus" = 100L)
  )
  backoff <- function(min_rank) {
    .compute_effective_bio_rank_scores(
      member_lineage = lineage,
      rank_scores = base_scores,
      active_subranks = list(),
      rank_counts = counts,
      pseudocount = 1000,
      min_rank = min_rank,
      residual = 0.10
    )
  }

  # eff_lower = eff_upper - (base_upper - base_lower) * (0.1 + 0.9 * n / (n + 1000))
  # with n the pair count of the upper rank:
  # genus  = 0.9       - 0.1 * (0.1 + 0.9 * 100 / 1100) = 0.8818182
  # family = 0.8818182 - 0.2 * (0.1 + 0.9 * 100 / 1100) = 0.8454545
  # order  = 0.8454545 - 0.1 * (0.1 + 0.9 * 120 / 1120) = 0.8258117
  # class  = 0.8258117 - 0.1 * (0.1 + 0.9 * 150 / 1150) = 0.8040726
  eff <- backoff("class")
  expect_equal(
    unname(eff[c("class", "order", "family", "genus", "species")]),
    c(0.8040726, 0.8258117, 0.8454545, 0.8818182, 0.9),
    tolerance = 1e-6
  )

  # With only genus and species eligible, genus is still lifted.
  eff_two <- backoff("genus")
  expect_equal(
    unname(eff_two[c("family", "genus", "species")]),
    c(0.6, 0.8818182, 0.9),
    tolerance = 1e-6
  )
})

test_that("a formula without ZODIAC score cannot outrank the best scored one", {
  init <- function(zodiac) {
    .weight_bio_combine_spectral(
      tidytable::tidytable(
        feature_id = "F1",
        candidate_score_sirius_csi = c("-20", "-20"),
        candidate_score_sirius_zodiac = zodiac,
        candidate_score_similarity = NA_character_,
        score_biological = 0
      ),
      weight_biological = 0.5,
      weight_spectral = 0.5,
      spectral_fusion = "mean",
      use_zodiac = TRUE
    )$candidate_score_pseudo_initial
  }
  scores <- init(c("0.6", NA))
  expect_equal(scores[[2L]] / scores[[1L]], 0.4 / 0.6)
  unscored <- init(c(NA, NA))
  expect_identical(unscored[[1L]], unscored[[2L]])
  expect_gt(unscored[[1L]], scores[[1L]])
})

test_that("a genus of animals and plants with the same name is not shared", {
  butterfly <- sop_for(
    "IK1",
    organism = "Pieris rapae",
    kingdom = "Metazoa",
    phylum = "Arthropoda",
    class_tax = "Insecta",
    order_tax = "Lepidoptera",
    family = "Pieridae",
    genus = "Pieris",
    species = "Pieris rapae"
  )
  shrub <- function(organism, genus) {
    create_test_annotation(
      "F1",
      "IK1",
      sample_organism = organism,
      order_tax = "Ericales",
      family = "Ericaceae",
      genus = genus,
      species = organism
    )
  }
  for (pseudocount in c(0, 1000)) {
    closest <- function(annotations, sop) {
      out <- call_wb(annotations, sop, sop_coverage_pseudocount = pseudocount)
      out$candidate_structure_organism_occurrence_closest
    }
    expect_identical(
      closest(shrub("Pieris japonica", "Pieris"), butterfly),
      "Eukaryota"
    )
    # Also when the ranks of several samples cannot be told apart
    expect_identical(
      closest(
        shrub("Pieris japonica $ Pieris floribunda $ Erica", "Pieris $ Erica"),
        butterfly
      ),
      "Eukaryota"
    )
    # Ranks above the genus that are unknown do not contradict it
    unknown <- butterfly
    ranks <- c("02kingdom", "03phylum", "04class", "05order", "06family")
    unknown[, paste0("organism_taxonomy_", ranks)] <- NA_character_
    expect_identical(
      closest(shrub("Pieris japonica", "Pieris"), unknown),
      "Pieris"
    )
  }
})
