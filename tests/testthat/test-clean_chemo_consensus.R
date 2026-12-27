# Test Suite: clean_chemo_consensus ----
# Direct tests for the internal helpers of R/clean_chemo_consensus.R that are
# otherwise only exercised through enforce_cluster_entity_consensus().

# Feature A ([M+H]+) and feature B ([M+Na]+) share one neutral mass (200) in
# component C1. B's rank-1 candidate (IK2, 0.99) outscores A's (IK1, 0.95),
# so B anchors the group and A should promote IK2 to rank 1.
ccc_ranked <- function() {
  tidytable::tidytable(
    feature_id = c("A", "A", "B", "B"),
    mz = c(201.007, 201.007, 222.989, 222.989),
    candidate_adduct = c("[M+H]+", "[M+H]+", "[M+Na]+", "[M+Na]+"),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK1",
      "IK2",
      "IK2",
      "IK1"
    ),
    candidate_structure_exact_mass = rep(200, 4L),
    score_weighted_chemo = c(0.95, 0.60, 0.99, 0.40),
    rank_final = c(1L, 2L, 1L, 2L)
  )
}

ccc_consensus_cols <- c(
  "cluster_consensus_applied",
  "cluster_consensus_promoted_from_anchor",
  "cluster_consensus_group_id",
  "cluster_consensus_anchor_feature_id",
  "cluster_consensus_anchor_inchikey",
  "annotation_note"
)

ccc_anchors <- function(df, has_ms2 = rep(FALSE, nrow(df))) {
  .compute_consensus_anchors(
    df_out = .init_consensus_columns(df),
    row_comp = rep("C1", nrow(df)),
    cand_m_key = df$candidate_structure_exact_mass,
    has_ms2 = has_ms2
  )
}

ccc_promote <- function(df, has_ms2 = rep(FALSE, nrow(df))) {
  local_quiet_logging(.local_envir = parent.frame())
  df_out <- .init_consensus_columns(df)
  .reorder_and_promote_consensus(
    df_out = df_out,
    anc = ccc_anchors(df, has_ms2),
    has_ms2 = has_ms2
  )
}

## .init_consensus_columns ----

test_that(".init_consensus_columns adds the six default columns", {
  out <- .init_consensus_columns(ccc_ranked())
  expect_s3_class(out, "tidytable")
  expect_true(all(ccc_consensus_cols %in% names(out)))
  expect_identical(out$cluster_consensus_applied, rep(FALSE, 4L))
  expect_identical(out$cluster_consensus_promoted_from_anchor, rep(FALSE, 4L))
  expect_identical(out$cluster_consensus_group_id, rep(NA_character_, 4L))
  expect_identical(out$annotation_note, rep(NA_character_, 4L))
})

test_that(".init_consensus_columns keeps existing columns and the input", {
  df <- as.data.frame(ccc_ranked())
  df$annotation_note <- c("kept", NA, NA, NA)
  out <- .init_consensus_columns(df)
  expect_identical(out$annotation_note, c("kept", NA, NA, NA))
  # The input is copied, not modified by reference
  expect_false("cluster_consensus_applied" %in% names(df))
})

test_that(".init_consensus_columns handles zero rows", {
  out <- .init_consensus_columns(ccc_ranked()[0L, ])
  expect_identical(nrow(out), 0L)
  expect_true(all(ccc_consensus_cols %in% names(out)))
  expect_identical(out$cluster_consensus_applied, logical(0L))
})

## .resolve_consensus_neutral_mass ----

test_that(".resolve_consensus_neutral_mass rounds exact masses", {
  local_quiet_logging()
  df <- tidytable::tidytable(
    candidate_structure_exact_mass = c(200.00004, 200.00006, NA),
    mz = c(NA, NA, NA),
    candidate_adduct = c(NA, NA, NA)
  )
  out <- .resolve_consensus_neutral_mass(df, TRUE, FALSE)
  expect_identical(NEUTRAL_MASS_GROUP_DECIMALS, 4L)
  expect_identical(out, c(200, 200.0001, NA))
})

test_that(".resolve_consensus_neutral_mass falls back to mz/adduct only for NA exact mass", {
  local_quiet_logging()
  df <- tidytable::tidytable(
    candidate_structure_exact_mass = c(150, NA, NA),
    mz = c(201.007, 201.007, NA),
    candidate_adduct = c("[M+H]+", "[M+H]+", "[M+H]+")
  )
  out <- .resolve_consensus_neutral_mass(df, TRUE, TRUE)
  # Row 1 keeps its exact mass; row 2 gets 201.007 - 1.00727645 = 199.99972,
  # rounded to four decimals.
  expect_equal(out, c(150, 199.9997, NA), tolerance = 1e-9)

  # Without the fallback the NA exact mass stays NA
  expect_identical(
    .resolve_consensus_neutral_mass(df, TRUE, FALSE),
    c(150, NA, NA)
  )
})

test_that(".resolve_consensus_neutral_mass uses mz/adduct when the exact mass column is absent", {
  local_quiet_logging()
  df <- tidytable::tidytable(
    candidate_structure_exact_mass = c(999, 999),
    mz = c(201.007, 222.989),
    candidate_adduct = c("[M+H]+", "[M+Na]+")
  )
  out <- .resolve_consensus_neutral_mass(df, FALSE, TRUE)
  # 201.007 - 1.00727645 = 199.99972; 222.989 - 22.98922070 = 199.99978
  expect_equal(out, c(199.9997, 199.9998), tolerance = 1e-9)
  expect_identical(
    .resolve_consensus_neutral_mass(df, FALSE, FALSE),
    c(NA_real_, NA_real_)
  )
})

test_that(".resolve_consensus_neutral_mass handles all-NA and empty input", {
  local_quiet_logging()
  df <- tidytable::tidytable(
    candidate_structure_exact_mass = c(NA_real_, NA_real_),
    mz = c(NA_real_, NA_real_),
    candidate_adduct = c(NA_character_, "[M+H]+")
  )
  expect_identical(
    .resolve_consensus_neutral_mass(df, TRUE, TRUE),
    c(NA_real_, NA_real_)
  )
  expect_identical(
    .resolve_consensus_neutral_mass(df[0L, ], TRUE, TRUE),
    numeric(0L)
  )
})

## .compute_consensus_anchors ----

test_that(".compute_consensus_anchors picks the best-scoring rank-1 row", {
  anc <- ccc_anchors(ccc_ranked())
  expect_identical(anc$anchor_fid, "B")
  expect_identical(anc$anchor_ik, "IK2")
  expect_identical(anc$anchor_grp_id, "C1::200.0000")
  expect_identical(anc$has_anchor_ik, c(FALSE, TRUE, TRUE, FALSE))
  expect_identical(anc$m_anc, rep(1L, 4L))
  # Both features carry the anchor InChIKey, so every row takes part
  expect_identical(anc$in_part, rep(TRUE, 4L))
})

test_that(".compute_consensus_anchors prefers MS2-backed rank-1 rows", {
  anc <- ccc_anchors(ccc_ranked(), has_ms2 = c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(anc$anchor_fid, "A")
  expect_identical(anc$anchor_ik, "IK1")
})

test_that(".compute_consensus_anchors breaks tied scores canonically by feature_id and inchikey", {
  df <- ccc_ranked()
  df$score_weighted_chemo <- c(0.9, 0.6, 0.9, 0.4)
  expect_identical(ccc_anchors(df)$anchor_fid, "A")
  # Reversing row order must still select canonical feature_id "A"
  df_rev <- df[c(3L, 4L, 1L, 2L), ]
  expect_identical(ccc_anchors(df_rev)$anchor_fid, "A")
  # NA scores sort last
  df$score_weighted_chemo <- c(NA, 0.6, 0.1, 0.4)
  expect_identical(ccc_anchors(df)$anchor_fid, "B")
})

test_that(".compute_consensus_anchors splits rows beyond the RT tolerance", {
  df <- ccc_ranked()
  df$rt <- c(1.00, 1.00, 1.00 + 2 * COELUTION_RT_TOLERANCE_MIN, 1.10)
  anc <- ccc_anchors(df)
  expect_identical(anc$anchor_fid, c("B", "A"))
  expect_identical(anc$anchor_ik, c("IK2", "IK1"))
  # Each anchor now only sees its own feature
  expect_identical(anc$m_anc, c(2L, 2L, 1L, 1L))

  # Within the tolerance they stay one group
  df$rt <- c(1.00, 1.00, 1.00 + COELUTION_RT_TOLERANCE_MIN / 2, 1.00)
  expect_identical(ccc_anchors(df)$anchor_fid, "B")
})

test_that(".compute_consensus_anchors returns NULL without a usable rank-1 row", {
  df <- ccc_ranked()
  no_r1 <- df
  no_r1$rank_final <- c(2L, 3L, 2L, 3L)
  expect_null(ccc_anchors(no_r1))

  na_ik <- df
  na_ik$candidate_structure_inchikey_connectivity_layer[c(1L, 3L)] <- NA
  expect_null(ccc_anchors(na_ik))

  na_mass <- df
  na_mass$candidate_structure_exact_mass[c(1L, 3L)] <- NA
  expect_null(ccc_anchors(na_mass))

  expect_null(
    .compute_consensus_anchors(
      df_out = .init_consensus_columns(df),
      row_comp = rep(NA_character_, 4L),
      cand_m_key = df$candidate_structure_exact_mass,
      has_ms2 = rep(FALSE, 4L)
    )
  )
  expect_null(
    .compute_consensus_anchors(
      df_out = .init_consensus_columns(df[0L, ]),
      row_comp = character(0L),
      cand_m_key = numeric(0L),
      has_ms2 = logical(0L)
    )
  )
})

## .reorder_and_promote_consensus ----

test_that(".reorder_and_promote_consensus promotes the anchor InChIKey", {
  out <- ccc_promote(ccc_ranked())

  expect_identical(out$feature_id, c("A", "A", "B", "B"))
  expect_identical(
    out$candidate_structure_inchikey_connectivity_layer,
    c("IK2", "IK1", "IK2", "IK1")
  )
  expect_identical(out$rank_final, c(1L, 2L, 1L, 2L))
  expect_identical(
    out$cluster_consensus_promoted_from_anchor,
    c(TRUE, FALSE, FALSE, FALSE)
  )
  expect_identical(
    out$annotation_note,
    c(
      "Promoted to rank 1: cluster entity consensus (same M across component)",
      NA,
      NA,
      NA
    )
  )
  expect_identical(out$cluster_consensus_applied, rep(TRUE, 4L))
  expect_identical(out$cluster_consensus_anchor_feature_id, rep("B", 4L))
  expect_identical(out$cluster_consensus_anchor_inchikey, rep("IK2", 4L))
  expect_identical(out$cluster_consensus_group_id, rep("C1::200.0000", 4L))
})

test_that(".reorder_and_promote_consensus only ranks promoted features again", {
  df <- ccc_ranked()
  df$rank_final <- c(1L, 5L, 1L, 3L)
  out <- ccc_promote(df)
  expect_identical(out$rank_final, c(1L, 2L, 1L, 3L))
  expect_identical(
    out$candidate_structure_inchikey_connectivity_layer,
    c("IK2", "IK1", "IK2", "IK1")
  )
})

test_that(".reorder_and_promote_consensus leaves MS2-backed children in place", {
  # Both rank-1 rows have MS2, so B still anchors on score, and A's MS2-backed
  # rank 1 is not reordered
  has_ms2 <- c(TRUE, FALSE, TRUE, FALSE)
  out <- ccc_promote(ccc_ranked(), has_ms2 = has_ms2)
  expect_identical(
    out$candidate_structure_inchikey_connectivity_layer,
    c("IK1", "IK2", "IK2", "IK1")
  )
  expect_identical(out$rank_final, c(1L, 2L, 1L, 2L))
  expect_false(any(out$cluster_consensus_promoted_from_anchor))
  expect_identical(out$cluster_consensus_applied, rep(TRUE, 4L))
})

test_that(".reorder_and_promote_consensus leaves non-participating features alone", {
  df <- tidytable::bind_rows(
    ccc_ranked(),
    tidytable::tidytable(
      feature_id = "C",
      mz = 301,
      candidate_adduct = "[M+H]+",
      candidate_structure_inchikey_connectivity_layer = "IK9",
      candidate_structure_exact_mass = 300,
      score_weighted_chemo = 0.5,
      rank_final = 1L
    )
  )
  out <- ccc_promote(df)
  c_row <- out[out$feature_id == "C", ]
  expect_identical(c_row$rank_final, 1L)
  # C is a singleton in (C1, 300), so cluster consensus does not apply
  expect_false(c_row$cluster_consensus_applied)
  expect_false(c_row$cluster_consensus_promoted_from_anchor)
  expect_identical(c_row$cluster_consensus_anchor_feature_id, NA_character_)
  expect_identical(c_row$cluster_consensus_group_id, NA_character_)
})

test_that(".reorder_and_promote_consensus keeps an existing group id", {
  df <- ccc_ranked()
  df$cluster_consensus_group_id <- c("preset", NA, NA, NA)
  out <- ccc_promote(df)
  expect_identical(
    sort(out$cluster_consensus_group_id),
    c("C1::200.0000", "C1::200.0000", "C1::200.0000", "preset")
  )
})

test_that(".reorder_and_promote_consensus keeps ranks and ties of features that already rank the anchor first", {
  df <- tidytable::tidytable(
    feature_id = c(rep("A", 5L), "B", "B"),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK1",
      "IK2",
      "IK3",
      "IK4",
      "IK5",
      "IK1",
      "IK5"
    ),
    # IK5 belongs to another mass group, shared with B as well
    candidate_structure_exact_mass = c(200, 200, 200, 200, 300, 200, 300),
    score_weighted_chemo = c(0.9, 0.9, 0.5, 0.5, 0.7, 0.8, 0.8),
    rank_final = c(1L, 1L, 4L, 4L, 3L, 1L, 1L)
  )
  out <- ccc_promote(df)
  key <- paste0(
    out$feature_id,
    out$candidate_structure_inchikey_connectivity_layer
  )
  # B agrees with A on both masses and keeps its tie
  expect_identical(
    out$rank_final[match(c("BIK1", "BIK5"), key)],
    c(1L, 1L)
  )
  expect_identical(
    out$cluster_consensus_promoted_from_anchor[match("BIK1", key)],
    TRUE
  )
  expect_true(is.na(out$annotation_note[match("BIK1", key)]))
  # A ranks its candidates across both masses, ties included
  expect_identical(
    out$rank_final[match(paste0("AIK", 1:5), key)],
    c(1L, 1L, 4L, 4L, 3L)
  )
})

test_that(".reorder_and_promote_consensus promotes in the mass of the rank-1 candidate only", {
  df <- tidytable::tidytable(
    feature_id = c("A", "B", rep("C", 5L)),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK1",
      "IK2",
      "IK3",
      "IK2",
      "IK4",
      "IK5",
      "IK1"
    ),
    candidate_structure_exact_mass = c(200, 300, 300, 300, 300, 300, 200),
    score_weighted_chemo = c(0.9, 0.9, 0.8, 0.5, 0.7, 0.7, 0.6),
    rank_final = c(1L, 1L, 1L, 5L, 2L, 2L, 4L)
  )
  out <- ccc_promote(df)
  c_rows <- out[out$feature_id == "C", ]
  expect_identical(c_rows$rank_final, c(1L, 2L, 3L, 3L, 5L))
  expect_identical(
    c_rows$candidate_structure_inchikey_connectivity_layer,
    c("IK2", "IK3", "IK4", "IK5", "IK1")
  )
  expect_identical(!is.na(c_rows$annotation_note), 1:5 == 1L)
})
