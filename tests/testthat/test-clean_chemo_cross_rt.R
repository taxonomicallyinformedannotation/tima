# Test Suite: clean_chemo cross-RT deduplication ----

library(testthat)

test_that("clean_chemo disambiguates cross-RT duplicate final candidates while preserving co-eluting adducts", {
  annot <- tidytable::tidytable(
    feature_id = c("F_RT2", "F_RT2_COEL", "F_RT8", "F_RT8", "F_RT12"),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_SHARED",
      "IK_SHARED",
      "IK_SHARED",
      "IK_ALT",
      "IK_SHARED"
    ),
    candidate_structure_name = c(
      "Shared",
      "Shared",
      "Shared",
      "Alt",
      "Shared"
    ),
    candidate_structure_smiles_no_stereo = c("C1", "C1", "C1", "C2", "C1"),
    candidate_library = rep("SOP", 5L),
    score_weighted_chemo = c(0.95, 0.90, 0.85, 0.80, 0.70),
    score_biological = rep(0.8, 5L),
    score_chemical = rep(0.8, 5L),
    candidate_adduct = c("[M+H]+", "[M+Na]+", "[M+H]+", "[M+H]+", "[M+H]+"),
    candidate_score_pseudo_initial = c(0.95, 0.90, 0.85, 0.80, 0.70),
    candidate_structure_organism_occurrence_closest = rep("Taxon", 5L),
    candidate_score_similarity = c(0.92, 0.88, 0.75, 0.72, 0.65),
    candidate_count_similarity_peaks_matched = c(8L, 7L, 6L, 6L, 5L),
    candidate_structure_error_mz = rep(0.0005, 5L),
    candidate_structure_error_rt = rep(0.01, 5L),
    candidate_score_sirius_csi = rep(NA_real_, 5L),
    candidate_structure_tax_cla_04dirpar = rep("Par", 5L),
    candidate_structure_tax_cla_03cla = rep("Cla", 5L),
    candidate_structure_tax_cla_02sup = rep("Sup", 5L),
    candidate_structure_tax_cla_01kin = rep("Kin", 5L),
    candidate_structure_tax_npc_03cla = rep("NCla", 5L),
    candidate_structure_tax_npc_02sup = rep("NSup", 5L),
    candidate_structure_tax_npc_01pat = rep("NPat", 5L)
  )
  features <- tidytable::tidytable(
    feature_id = c("F_RT2", "F_RT2_COEL", "F_RT8", "F_RT12"),
    rt = c(2.00, 2.02, 8.00, 12.00),
    mz = c(301.1, 323.1, 301.1, 301.1)
  )
  components <- tidytable::tidytable(
    feature_id = c("F_RT2", "F_RT2_COEL", "F_RT8", "F_RT12"),
    component_id = c(1L, 1L, 1L, 2L)
  )
  sop <- tidytable::tidytable(
    structure_inchikey_connectivity_layer = c("IK_SHARED", "IK_ALT"),
    reference_doi = c("10.1/a", "10.1/b"),
    organism_name = c("OrgA", "OrgB"),
    organism_taxonomy_ottid = c(1L, 2L),
    organism_taxonomy_01domain = c("Eukaryota", "Eukaryota"),
    organism_taxonomy_02kingdom = c("Plantae", "Plantae"),
    organism_taxonomy_03phylum = c("P", "P"),
    organism_taxonomy_04class = c("C", "C"),
    organism_taxonomy_05order = c("O", "O"),
    organism_taxonomy_06family = c("F", "F"),
    organism_taxonomy_07tribe = c("T", "T"),
    organism_taxonomy_08genus = c("G", "G"),
    organism_taxonomy_09species = c("S", "S"),
    organism_taxonomy_10varietas = c("V", "V")
  )

  res <- clean_chemo(
    annot_table_wei_chemo = annot,
    components_table = components,
    features_table = features,
    structure_organism_pairs_table = sop,
    candidates_final = 1L,
    best_percentile = 0.8,
    minimal_ms1_bio = 0.5,
    minimal_ms1_chemo = 0.5,
    minimal_ms1_condition = "OR",
    compounds_names = TRUE,
    high_evidence = FALSE,
    remove_ties = TRUE,
    summarize = FALSE
  )

  mini <- res$mini
  expect_identical(
    mini$inchikey_connectivity_layer[mini$feature_id == "F_RT2"],
    "IK_SHARED"
  )
  # Co-eluting feature within RT tolerance keeps IK_SHARED
  expect_identical(
    mini$inchikey_connectivity_layer[mini$feature_id == "F_RT2_COEL"],
    "IK_SHARED"
  )
  # Feature at RT = 8.0 min promotes its runner-up IK_ALT instead of duplicating IK_SHARED
  expect_identical(
    mini$inchikey_connectivity_layer[mini$feature_id == "F_RT8"],
    "IK_ALT"
  )
  expect_match(
    mini$note[mini$feature_id == "F_RT8"],
    "^Promoted to rank 1: cross-RT duplicate InChIKey IK_SHARED assigned to feature F_RT2"
  )
  expect_match(
    res$filtered$annotation_note[res$filtered$feature_id == "F_RT8"],
    "^Promoted to rank 1: cross-RT duplicate InChIKey IK_SHARED assigned to feature F_RT2"
  )
  # Feature at RT = 12.0 min with only IK_SHARED does not duplicate IK_SHARED in mini/filtered
  expect_true(is.na(mini$inchikey_connectivity_layer[
    mini$feature_id == "F_RT12"
  ]))
})

test_that("resolve_cross_rt_duplicate_candidates finds globally optimal bipartite combination", {
  # F1 (RT = 2.0) has IK_A (0.90) and IK_B (0.89)
  # F2 (RT = 8.0) has IK_A (0.88) and IK_B (0.20)
  # Greedy would assign F1 -> IK_A (0.90) and F2 -> IK_B (0.20), total = 1.10.
  # Globally optimal bipartite assignment picks F1 -> IK_B (0.89) and F2 -> IK_A (0.88), total = 1.77.
  df <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F2"),
    rt = c(2.00, 2.00, 8.00, 8.00),
    rank_final = c(1L, 2L, 1L, 2L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_A",
      "IK_B"
    ),
    score_weighted_chemo = c(0.90, 0.89, 0.88, 0.20),
    candidate_score_similarity = c(0.85, 0.84, 0.83, 0.15)
  )
  out <- resolve_cross_rt_duplicate_candidates(df, rt_tolerance = 0.05)
  r1_f1 <- out[out$feature_id == "F1" & out$rank_final == 1L, ]
  r1_f2 <- out[out$feature_id == "F2" & out$rank_final == 1L, ]

  expect_identical(
    r1_f1$candidate_structure_inchikey_connectivity_layer,
    "IK_B"
  )
  expect_identical(
    r1_f2$candidate_structure_inchikey_connectivity_layer,
    "IK_A"
  )
  expect_true(r1_f1$cluster_consensus_promoted_from_anchor)
  expect_identical(
    r1_f1$annotation_note,
    "Promoted to rank 1: cross-RT duplicate InChIKey IK_A assigned to feature F2"
  )
})

test_that("resolve_cross_rt_duplicate_candidates handles exact ties without randomness or row-order bias", {
  # 1. Within-feature exact tie among promoted alternatives:
  # F1 wins IK_SAME (0.95). F2 has IK_SAME (0.80, rank 1) and two tied
  # rank-2 alternatives IK_ALT_1 (0.70) and IK_ALT_2 (0.70).
  # Both IK_ALT_1 and IK_ALT_2 must be promoted together to rank_final == 1.
  df_within_tie <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F2", "F2"),
    rt = c(2.00, 8.50, 8.50, 8.50),
    rank_final = c(1L, 1L, 2L, 2L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_SAME",
      "IK_SAME",
      "IK_ALT_2",
      "IK_ALT_1"
    ),
    score_weighted_chemo = c(0.95, 0.80, 0.70, 0.70)
  )
  out_wt <- resolve_cross_rt_duplicate_candidates(df_within_tie, 0.05)
  f2_r1 <- out_wt[out_wt$feature_id == "F2" & out_wt$rank_final == 1L, ]
  expect_identical(
    f2_r1$candidate_structure_inchikey_connectivity_layer,
    c("IK_ALT_1", "IK_ALT_2")
  )
  expect_true(all(f2_r1$cluster_consensus_promoted_from_anchor))
  expect_true(all(
    f2_r1$annotation_note ==
      "Promoted to rank 1: cross-RT duplicate InChIKey IK_SAME assigned to feature F1"
  ))

  # 2. Supermodular quality coupling on 2x2 isomer conflict:
  # F1 (|error_mz| = 0.1 mDa) and F2 (|error_mz| = 0.4 mDa) share the exact same
  # candidate scores IK_A (0.85, rank 1) and IK_B (0.84, rank 2).
  # F1 (smaller mass error) must strictly win IK_A (0.85) and F2 gets IK_B (0.84),
  # regardless of input row permutation.
  df_qual <- tidytable::tidytable(
    feature_id = c("F2", "F2", "F1", "F1"),
    rt = c(8.50, 8.50, 2.00, 2.00),
    rank_final = c(2L, 1L, 2L, 1L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_B",
      "IK_A",
      "IK_B",
      "IK_A"
    ),
    score_weighted_chemo = c(0.84, 0.85, 0.84, 0.85),
    candidate_structure_error_mz = c(4e-4, 4e-4, 1e-4, 1e-4)
  )
  out_q <- resolve_cross_rt_duplicate_candidates(df_qual, 0.05)
  expect_identical(
    out_q$candidate_structure_inchikey_connectivity_layer[
      out_q$feature_id == "F1" & out_q$rank_final == 1L
    ],
    "IK_A"
  )
  expect_identical(
    out_q$candidate_structure_inchikey_connectivity_layer[
      out_q$feature_id == "F2" & out_q$rank_final == 1L
    ],
    "IK_B"
  )

  # 3. True 100% exact cross-RT tie (all scores and errors identical):
  # Neither feature is arbitrarily chosen as sole winner; on both features,
  # IK_B is promoted to tie at rank 1 alongside IK_A.
  df_sym <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F2"),
    rt = c(2.00, 2.00, 8.50, 8.50),
    rank_final = c(1L, 2L, 1L, 2L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_A",
      "IK_B"
    ),
    score_weighted_chemo = c(0.85, 0.75, 0.85, 0.75)
  )
  out_sym <- resolve_cross_rt_duplicate_candidates(df_sym, 0.05)
  expect_identical(
    out_sym$candidate_structure_inchikey_connectivity_layer[
      out_sym$feature_id == "F1" & out_sym$rank_final == 1L
    ],
    c("IK_A", "IK_B")
  )
  expect_identical(
    out_sym$candidate_structure_inchikey_connectivity_layer[
      out_sym$feature_id == "F2" & out_sym$rank_final == 1L
    ],
    c("IK_A", "IK_B")
  )
  expect_identical(
    out_sym$annotation_note[
      out_sym$feature_id == "F1" &
        out_sym$candidate_structure_inchikey_connectivity_layer == "IK_B"
    ],
    "Promoted to rank 1: cross-RT duplicate InChIKey IK_A tied with feature F2"
  )

  # Edge cases for .attach_candidate_counts, .restore_annotation_notes (duplicate keys & missing feature_id), and retain_promoted_rank1_in_filtered
  cnt_na <- .attach_candidate_counts(
    tidytable::tidytable(
      feature_id = "F1",
      candidate_structure_inchikey_connectivity_layer = NA_character_
    ),
    tidytable::tidytable(
      feature_id = "F1",
      candidates_evaluated = 3L,
      candidates_best = 2L
    )
  )
  expect_true(is.na(cnt_na$candidates_best))

  # .restore_annotation_notes without feature_id in join cols, and with duplicate lookup keys
  res_nofid <- .restore_annotation_notes(
    tidytable::tidytable(rank_final = 1L),
    tidytable::tidytable(rank_final = 1L, annotation_note = "note1")
  )
  expect_identical(res_nofid$annotation_note, "note1")

  res_dup_notes1 <- .restore_annotation_notes(
    tidytable::tidytable(feature_id = "F1", annotation_note = NA_character_),
    tidytable::tidytable(
      feature_id = c("F1", "F1"),
      annotation_note = c("n1", "n1")
    )
  )
  expect_true(all(res_dup_notes1$annotation_note == "n1"))

  res_dup_notes2 <- .restore_annotation_notes(
    tidytable::tidytable(feature_id = "F1"),
    tidytable::tidytable(
      feature_id = c("F1", "F1"),
      annotation_note = c("n1", "n1")
    )
  )
  expect_true(all(res_dup_notes2$annotation_note == "n1"))

  # retain_promoted_rank1_in_filtered when promoted feature_id is NA
  df_f_na <- tidytable::tidytable(feature_id = "F1", rank_final = 1L)
  expect_identical(
    retain_promoted_rank1_in_filtered(
      df_f_na,
      tidytable::tidytable(
        feature_id = NA_character_,
        annotation_note = "Promoted to rank 1: anchor"
      )
    ),
    df_f_na
  )
})

test_that("resolve_cross_rt_duplicate_candidates solves large sparse conflict component cleanly", {
  k_feat <- 500L
  fids <- sprintf("F%04d", seq_len(k_feat))
  rts <- seq(1.0, by = 0.2, length.out = k_feat)
  # Chain of overlapping rank-1 / rank-2 isomers across 500 distinct RT clusters
  df <- tidytable::tidytable(
    feature_id = rep(fids, each = 2L),
    rt = rep(rts, each = 2L),
    rank_final = rep(1:2, times = k_feat),
    candidate_structure_inchikey_connectivity_layer = c(rbind(
      sprintf("IK%04d", seq_len(k_feat)),
      sprintf("IK%04d", c(seq_len(k_feat - 1L) + 1L, k_feat + 1L))
    )),
    score_weighted_chemo = c(rbind(
      rep(c(0.95, 0.94), length.out = k_feat),
      rep(c(0.89, 0.50), length.out = k_feat)
    ))
  )
  # Force initial rank-1 duplicates on consecutive pairs (F1, F2 share IK0002, etc.)
  idx_swap <- seq(1L, k_feat, by = 2L)
  r1_rows <- 2L * idx_swap - 1L
  r2_rows <- 2L * idx_swap
  tmp_ik <- df$candidate_structure_inchikey_connectivity_layer[r1_rows]
  df$candidate_structure_inchikey_connectivity_layer[r1_rows] <-
    df$candidate_structure_inchikey_connectivity_layer[r2_rows]
  df$candidate_structure_inchikey_connectivity_layer[r2_rows] <- tmp_ik

  out <- resolve_cross_rt_duplicate_candidates(df, rt_tolerance = 0.05)
  r1 <- out[out$rank_final == 1L, ]
  expect_identical(nrow(r1), k_feat)
  expect_identical(
    anyDuplicated(r1$candidate_structure_inchikey_connectivity_layer),
    0L
  )
})

test_that("resolve_cross_rt_duplicate_candidates leaves rankings untouched when no feature needs reassignment", {
  # Tied rank-1 alternatives already give each RT cluster a distinct candidate
  df_distinct <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1", "F2", "F2"),
    rt = c(1.01, 1.01, 1.01, 5.0, 5.0),
    rank_final = c(1L, 1L, 3L, 1L, 1L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_D",
      "IK_A",
      "IK_D",
      "IK_C",
      "IK_D"
    ),
    score_weighted_chemo = c(0.8, 0.8, 0.2, 0.5, 0.5),
    candidate_score_similarity = c(0.5, 0.9, NA, 0.5, NA)
  )
  out_distinct <- resolve_cross_rt_duplicate_candidates(df_distinct, 0.05)
  expect_identical(out_distinct$rank_final, df_distinct$rank_final)
  expect_identical(
    out_distinct$candidate_structure_inchikey_connectivity_layer,
    df_distinct$candidate_structure_inchikey_connectivity_layer
  )

  # Exact cross-RT tie where the second feature has no valid alternative
  df_no_alt <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F3"),
    rt = c(5.0, 3.0, 8.0, 8.0),
    rank_final = c(1L, 1L, 1L, 2L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_D",
      "IK_B",
      "IK_B",
      NA_character_
    ),
    score_weighted_chemo = c(0.5, 0.8, 0.8, 0.5)
  )
  out_no_alt <- resolve_cross_rt_duplicate_candidates(df_no_alt, 0.05)
  expect_identical(out_no_alt$rank_final, df_no_alt$rank_final)
  expect_identical(
    out_no_alt$candidate_structure_inchikey_connectivity_layer,
    df_no_alt$candidate_structure_inchikey_connectivity_layer
  )
})

## Stage helpers ----

# Two features 6 min apart share IK_A at rank 1; the optimal assignment gives
# IK_B to feature "1" (cluster 1) and IK_A to feature "2" (cluster 2).
cross_rt_stage_df <- function() {
  tidytable::tidytable(
    feature_id = c("1", "1", "2", "2"),
    rt = c(2, 2, 8, 8),
    rank_final = c(1L, 2L, 1L, 2L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_A",
      "IK_B"
    ),
    score_weighted_chemo = c(0.90, 0.89, 0.88, 0.20)
  )
}

cross_rt_stage_resolve_state <- function() {
  inp <- list(
    n = 4L,
    fids = c("1", "1", "2", "2"),
    rt_cid = c(1L, 1L, 2L, 2L),
    iks = c("IK_A", "IK_B", "IK_A", "IK_B"),
    valid_ik = rep(TRUE, 4L),
    col_rk = c(1L, 2L, 1L, 2L),
    row_rt = c(2, 2, 8, 8),
    row_prio_rank = 1:4,
    row_weights = c(101, 101, 101, 100)
  )
  opt <- list(
    rt_cid = c(1L, 1L, 2L, 2L),
    active_cids = 1:2,
    active_fids = c("1", "2"),
    act_iks = c("IK_A", "IK_B"),
    opt_cid_pos = 1:2,
    opt_ik_id = c(2L, 1L),
    opt_holder_fid = c("1", "2")
  )
  list(inp = inp, opt = opt, lkp = .build_cross_rt_lookup(opt))
}

test_that(".resolve_cross_rt_inputs prepares rows or signals a no-op", {
  df <- cross_rt_stage_df()
  inp <- .resolve_cross_rt_inputs(df, 0.05)
  expect_identical(inp$n, 4L)
  expect_identical(inp$fids, c("1", "1", "2", "2"))
  expect_identical(inp$rt_cid, c(1L, 1L, 2L, 2L))
  expect_identical(inp$col_rk, c(1L, 2L, 1L, 2L))
  expect_identical(inp$valid_ik, rep(TRUE, 4L))
  expect_identical(inp$row_rt, c(2, 2, 8, 8))
  expect_length(inp$row_weights, 4L)

  expect_null(.resolve_cross_rt_inputs(df[0L], 0.05))
  expect_null(.resolve_cross_rt_inputs(df[, -"rank_final"], 0.05))
  expect_null(.resolve_cross_rt_inputs(df[, -"rt"], 0.05))
  # Distinct rank-1 InChIKeys: nothing to disambiguate
  df_distinct <- df
  df_distinct$candidate_structure_inchikey_connectivity_layer[3L] <- "IK_C"
  expect_null(.resolve_cross_rt_inputs(df_distinct, 0.05))
})

test_that(".resolve_cross_rt_active_rows flags rows taken by another cluster", {
  st <- cross_rt_stage_resolve_state()
  act <- .resolve_cross_rt_active_rows(st$inp, st$opt, st$lkp)
  expect_identical(act$in_act_fid, 1:4)
  expect_identical(act$a_ik_id, c(1L, 2L, 1L, 2L))
  expect_identical(act$a_cid_pos, c(1L, 1L, 2L, 2L))
  # IK_A belongs to cluster 2 and IK_B to cluster 1
  expect_identical(act$a_taken, c(TRUE, FALSE, FALSE, TRUE))
  expect_identical(act$fid_pos_a, c(1L, 1L, 2L, 2L))
  expect_identical(act$need_feat, 1:2)

  # No row in an active cluster: no feature needs re-ranking
  opt_none <- st$opt
  opt_none$rt_cid <- rep(NA_integer_, 4L)
  act_none <- .resolve_cross_rt_active_rows(st$inp, opt_none, st$lkp)
  expect_identical(act_none$in_act_fid, integer(0L))
  expect_length(act_none$need_feat, 0L)
})

test_that(".resolve_cross_rt_feature_update re-ranks the losing feature", {
  st <- cross_rt_stage_resolve_state()
  act <- .resolve_cross_rt_active_rows(st$inp, st$opt, st$lkp)

  up <- .resolve_cross_rt_feature_update(
    1:2,
    st$inp,
    act,
    st$lkp,
    st$opt$act_iks
  )
  expect_identical(up$f_rows_s, c(2L, 1L))
  expect_identical(up$new_rk_f, c(1L, 2L))
  expect_true(up$reordered)
  expect_identical(up$f_rows, 1:2)
  expect_identical(up$r1_promoted, 2L)
  expect_identical(
    up$note_str,
    "Promoted to rank 1: cross-RT duplicate InChIKey IK_A assigned to feature 2"
  )

  # The winning feature keeps its rank-1 InChIKey: ranks only, no promotion
  up_win <- .resolve_cross_rt_feature_update(
    3:4,
    st$inp,
    act,
    st$lkp,
    st$opt$act_iks
  )
  expect_identical(up_win$f_rows_s, 3:4)
  expect_identical(up_win$new_rk_f, 1:2)
  expect_false(up_win$reordered)
  expect_identical(up_win$r1_promoted, integer(0L))
  expect_identical(up_win$note_str, NA_character_)

  # Nothing taken and rank-1 already optimal: no update at all
  act_clean <- act
  act_clean$a_taken[4L] <- FALSE
  expect_null(
    .resolve_cross_rt_feature_update(
      3:4,
      st$inp,
      act_clean,
      st$lkp,
      st$opt$act_iks
    )
  )
})

test_that(".resolve_cross_rt_promotion_note names the holder or the tie", {
  lkp <- list(
    holders_by_ik = list(c("F1", "F2"), c("F1", "F3")),
    holder_cids_by_ik = list(c(1L, 2L), c(1L, 3L))
  )
  expect_identical(
    .resolve_cross_rt_promotion_note(
      lkp = lkp,
      orig_iks = c("IK_X", "IK_Y"),
      orig_ik_ids = 1:2,
      disp_idx = 2L,
      cid_pos = 1L,
      tied_idx = integer(0L)
    ),
    "Promoted to rank 1: cross-RT duplicate InChIKey IK_Y assigned to feature F3"
  )
  expect_identical(
    .resolve_cross_rt_promotion_note(
      lkp = lkp,
      orig_iks = c("IK_X", "IK_Y"),
      orig_ik_ids = 1:2,
      disp_idx = integer(0L),
      cid_pos = 2L,
      tied_idx = 1L
    ),
    "Promoted to rank 1: cross-RT duplicate InChIKey IK_X tied with feature F1"
  )
})

test_that(".resolve_cross_rt_write_output sets ranks, flags and notes", {
  df <- cross_rt_stage_df()
  reord_up <- list(list(f_rows = 1:2, r1_promoted = 2L, note_str = "moved"))
  out <- .resolve_cross_rt_write_output(df, 4L, c(2L, 1L, 1L, 2L), reord_up)
  expect_identical(out$rank_final, c(2L, 1L, 1L, 2L))
  expect_identical(
    out$cluster_consensus_promoted_from_anchor,
    c(FALSE, TRUE, FALSE, FALSE)
  )
  expect_identical(out$annotation_note, c(NA, "moved", NA, NA))
  # The input is not modified
  expect_false("annotation_note" %in% names(df))

  # Existing columns: NA flags become FALSE, re-ranked rows are reset
  df_cols <- df
  df_cols$cluster_consensus_promoted_from_anchor <- c(TRUE, NA, TRUE, NA)
  df_cols$annotation_note <- c("old", NA, "keep", NA)
  out_cols <- .resolve_cross_rt_write_output(
    df_cols,
    4L,
    df$rank_final,
    list(list(f_rows = 1:2, r1_promoted = integer(0L), note_str = "x"))
  )
  expect_identical(
    out_cols$cluster_consensus_promoted_from_anchor,
    c(FALSE, FALSE, TRUE, FALSE)
  )
  expect_identical(out_cols$annotation_note, c("old", NA, "keep", NA))
})

# Feature "1" only has IK_A; feature "2" has IK_A (rank 1) and IK_B (rank 2).
# The optimal assignment gives IK_A to feature "1" and IK_B to feature "2".
cross_rt_stage_drop_state <- function() {
  inp <- list(
    n = 3L,
    fids = c("1", "2", "2"),
    rt_cid = c(1L, 2L, 2L),
    iks = c("IK_A", "IK_A", "IK_B"),
    valid_ik = rep(TRUE, 3L),
    col_rk = c(1L, 1L, 2L),
    row_rt = c(2, 8, 8),
    row_prio_rank = 1:3,
    row_weights = c(101, 101, 100)
  )
  opt <- list(
    rt_cid = c(1L, 2L, 2L),
    active_cids = 1:2,
    active_fids = c("1", "2"),
    act_iks = c("IK_A", "IK_B"),
    opt_cid_pos = 1:2,
    opt_ik_id = 1:2,
    opt_holder_fid = c("1", "2")
  )
  list(inp = inp, opt = opt, lkp = .build_cross_rt_lookup(opt))
}

test_that(".drop_cross_rt_inputs prepares rows or signals a no-op", {
  df <- cross_rt_stage_df()[c(1L, 3L, 4L)]
  inp <- .drop_cross_rt_inputs(df, 0.05)
  expect_identical(inp$n, 3L)
  expect_identical(inp$rt_cid, c(1L, 2L, 2L))
  expect_identical(inp$iks, c("IK_A", "IK_A", "IK_B"))
  expect_identical(inp$col_rk, c(1L, 1L, 2L))
  expect_identical(inp$valid_ik, rep(TRUE, 3L))

  expect_null(.drop_cross_rt_inputs(df[1L], 0.05))
  expect_null(.drop_cross_rt_inputs(df[, -"feature_id"], 0.05))
  expect_null(.drop_cross_rt_inputs(df[, -"rt"], 0.05))
})

test_that(".drop_cross_rt_keep_rows drops rows assigned to another cluster", {
  st <- cross_rt_stage_drop_state()
  kr <- .drop_cross_rt_keep_rows(st$inp, st$opt, st$lkp)
  expect_identical(kr$cid_pos, c(1L, 2L, 2L))
  expect_identical(kr$ik_id, c(1L, 1L, 2L))
  expect_identical(kr$keep_row, c(TRUE, FALSE, TRUE))
  expect_equal(as.vector(kr$act_fids), c("1", "2"))
  expect_identical(unname(kr$rows_by_fid), list(1L, 2:3))

  # Each cluster holds its own InChIKey: every row is kept
  inp_ok <- st$inp
  inp_ok$iks <- c("IK_A", "IK_B", "IK_B")
  kr_ok <- .drop_cross_rt_keep_rows(inp_ok, st$opt, st$lkp)
  expect_identical(kr_ok$keep_row, rep(TRUE, 3L))
})

test_that(".drop_cross_rt_feature_update promotes the kept alternative", {
  st <- cross_rt_stage_drop_state()
  kr <- .drop_cross_rt_keep_rows(st$inp, st$opt, st$lkp)
  notes <- rep(NA_character_, 3L)

  up <- .drop_cross_rt_feature_update(
    2:3,
    st$inp,
    kr,
    st$lkp,
    st$opt$act_iks,
    notes
  )
  expect_identical(up$ord_rem, 3L)
  expect_identical(up$new_rk, 1L)
  expect_identical(up$note_rows, 3L)
  expect_identical(
    up$note_str,
    "Promoted to rank 1: cross-RT duplicate InChIKey IK_A assigned to feature 1"
  )

  # The winning feature keeps its row and gets no note
  up_win <- .drop_cross_rt_feature_update(
    1L,
    st$inp,
    kr,
    st$lkp,
    st$opt$act_iks,
    notes
  )
  expect_identical(up_win$ord_rem, 1L)
  expect_identical(up_win$new_rk, 1L)
  expect_identical(up_win$note_rows, integer(0L))
  expect_identical(up_win$note_str, NA_character_)
})

test_that(".drop_cross_rt_promotion_note only annotates rows without a note", {
  lkp <- list(
    holders_by_ik = list(c("F1", "F2")),
    holder_cids_by_ik = list(c(1L, 2L))
  )
  notes <- c(NA, " ", "existing")
  disp <- .drop_cross_rt_promotion_note(
    lkp = lkp,
    col_note = notes,
    r1_promoted = 2:3,
    orig_iks = "IK_X",
    orig_ik_ids = 1L,
    disp_idx = 1L,
    tied_idx = integer(0L),
    c_pos = 2L
  )
  expect_identical(disp$note_rows, 2L)
  expect_identical(
    disp$note_str,
    "Promoted to rank 1: cross-RT duplicate InChIKey IK_X assigned to feature F1"
  )

  tied <- .drop_cross_rt_promotion_note(
    lkp = lkp,
    col_note = notes,
    r1_promoted = 1L,
    orig_iks = "IK_X",
    orig_ik_ids = 1L,
    disp_idx = integer(0L),
    tied_idx = 1L,
    c_pos = 1L
  )
  expect_identical(tied$note_rows, 1L)
  expect_identical(
    tied$note_str,
    "Promoted to rank 1: cross-RT duplicate InChIKey IK_X tied with feature F2"
  )

  # A tie with no promoted row, or only annotated rows: no note
  expect_identical(
    .drop_cross_rt_promotion_note(
      lkp = lkp,
      col_note = notes,
      r1_promoted = integer(0L),
      orig_iks = "IK_X",
      orig_ik_ids = 1L,
      disp_idx = integer(0L),
      tied_idx = 1L,
      c_pos = 1L
    ),
    list(note_rows = integer(0L), note_str = NA_character_)
  )
  expect_identical(
    .drop_cross_rt_promotion_note(
      lkp = lkp,
      col_note = notes,
      r1_promoted = 3L,
      orig_iks = "IK_X",
      orig_ik_ids = 1L,
      disp_idx = 1L,
      tied_idx = integer(0L),
      c_pos = 2L
    ),
    list(note_rows = integer(0L), note_str = NA_character_)
  )
})

test_that(".drop_cross_rt_apply_updates writes ranks and notes", {
  ups <- list(
    list(ord_rem = 1L, new_rk = 1L, note_rows = integer(0L), note_str = NA),
    list(ord_rem = c(3L, 2L), new_rk = 1:2, note_rows = 3L, note_str = "n3")
  )
  res <- .drop_cross_rt_apply_updates(ups, c(5L, 5L, 5L), c("a", NA, NA))
  expect_identical(res$col_rk, c(1L, 2L, 1L))
  expect_identical(res$col_note, c("a", NA, "n3"))
  expect_true(res$added_note)

  # Ranks only, no note
  res_rk <- .drop_cross_rt_apply_updates(ups[1L], c(5L, 5L), c(NA, NA))
  expect_identical(res_rk$col_rk, c(1L, 5L))
  expect_false(res_rk$added_note)

  # No feature: everything unchanged
  empty <- .drop_cross_rt_apply_updates(list(), c(2L, 1L), c("x", NA))
  expect_identical(
    empty,
    list(col_rk = c(2L, 1L), col_note = c("x", NA), added_note = FALSE)
  )
})

test_that("resolve_cross_rt_duplicate_candidates never lets MS1-only or weak MS2 displace strong MS2", {
  # Reproduces the DB080 Pantothenic Acid failure mode:
  # F_MS2 has IK_TRUE (sim = 0.971, swc = 0.989) and IK_JUNK (sim = 0.181, swc = 0.272).
  # F_MS1 has only IK_TRUE (MS1-only, sim = NA, swc = 0.400) at a distinct RT.
  df_ms1_vs_ms2 <- tidytable::tidytable(
    feature_id = c("F_MS2", "F_MS2", "F_MS1"),
    rt = c(2.62, 2.62, 2.39),
    rank_final = c(1L, 2L, 1L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_TRUE",
      "IK_JUNK",
      "IK_TRUE"
    ),
    score_weighted_chemo = c(0.989, 0.272, 0.400),
    candidate_score_similarity = c(0.971, 0.181, NA_real_),
    candidate_count_similarity_peaks_matched = c(4L, 2L, NA_integer_)
  )
  out_ms1 <- resolve_cross_rt_duplicate_candidates(df_ms1_vs_ms2, 0.05)
  expect_identical(
    out_ms1$candidate_structure_inchikey_connectivity_layer[
      out_ms1$feature_id == "F_MS2" & out_ms1$rank_final == 1L
    ],
    "IK_TRUE"
  )

  # Even between two MS2 features, a strong MS2 match (sim = 0.97) must not be
  # downgraded to a weak MS2 candidate (sim = 0.18) just to satisfy a competing
  # feature with weaker MS2 support (sim = 0.85, single candidate).
  df_weak_vs_strong <- tidytable::tidytable(
    feature_id = c("F_STRONG", "F_STRONG", "F_COMP"),
    rt = c(2.62, 2.62, 4.10),
    rank_final = c(1L, 2L, 1L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_TRUE",
      "IK_JUNK",
      "IK_TRUE"
    ),
    score_weighted_chemo = c(0.989, 0.272, 0.850),
    candidate_score_similarity = c(0.971, 0.181, 0.850),
    candidate_count_similarity_peaks_matched = c(4L, 2L, 3L)
  )
  out_ws <- resolve_cross_rt_duplicate_candidates(df_weak_vs_strong, 0.05)
  expect_identical(
    out_ws$candidate_structure_inchikey_connectivity_layer[
      out_ws$feature_id == "F_STRONG" & out_ws$rank_final == 1L
    ],
    "IK_TRUE"
  )
})

test_that("cross-RT promotion never inherits a different molecule's anchor MS2 score", {
  df <- tidytable::tidytable(
    feature_id = c("F_ANC", "F_PROM"),
    candidate_structure_inchikey_connectivity_layer = c("IK_ANC", "IK_OTHER"),
    rank_final = c(1L, 1L),
    cluster_consensus_group_id = c("G1", "G1"),
    cluster_consensus_anchor_feature_id = c("F_ANC", "F_ANC"),
    cluster_consensus_promoted_from_anchor = c(FALSE, TRUE),
    annotation_note = c(
      NA_character_,
      "Promoted to rank 1: cross-RT duplicate InChIKey IK_X assigned to feature F9"
    ),
    score_biological = c(0.9, 0.1),
    score_weighted_chemo = c(0.9, 0.2),
    candidate_score_pseudo_initial = c(0.9, NA_real_),
    candidate_score_similarity = c(0.9, NA_real_),
    candidate_count_similarity_peaks_matched = c(5L, NA_integer_)
  )
  res <- filter_high_evidence_only(df)
  expect_identical(res$feature_id, "F_ANC")

  # Even without the cross-RT note, mismatched InChIKeys must not inherit scores
  df_no_note <- df
  df_no_note$annotation_note <- NA_character_
  res_no_note <- filter_high_evidence_only(df_no_note)
  expect_identical(res_no_note$feature_id, "F_ANC")
})

test_that("clean_chemo avoids percentile starvation and promotes surviving runner-ups after cross-RT drop", {
  # F1: low-sim MS2 (sim = 0.25) has higher swc (0.60) than high-evidence MS2
  # (sim = 0.72, swc = 0.35 < 0.8 * 0.60 = 0.48). The high-evidence hit must survive.
  # F2 & F3 (distinct RT): F2 wins IK_SHARED; F3 has IK_SHARED (rank 1) and
  # IK_RUNNER (rank 2) -> with candidates_final = 1L, IK_RUNNER must be promoted!
  annot <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F3", "F3"),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_NOISE_HIGH_SWC",
      "IK_REAL_MS2",
      "IK_SHARED",
      "IK_SHARED",
      "IK_RUNNER"
    ),
    candidate_structure_name = c("Noise", "RealMS2", "Shared", "Shared", "Run"),
    candidate_structure_smiles_no_stereo = c("C1", "C2", "C3", "C3", "C4"),
    candidate_library = rep("gnps", 5L),
    score_weighted_chemo = c(0.60, 0.35, 0.95, 0.85, 0.80),
    score_biological = c(0.5, 0.2, 0.8, 0.8, 0.8),
    score_chemical = c(0.5, 0.2, 0.8, 0.8, 0.8),
    candidate_adduct = rep("[M+H]+", 5L),
    candidate_score_pseudo_initial = c(0.25, 0.72, 0.95, 0.85, 0.80),
    candidate_structure_organism_occurrence_closest = rep("Taxon", 5L),
    candidate_score_similarity = c(0.25, 0.72, 0.92, 0.82, 0.78),
    candidate_count_similarity_peaks_matched = c(1L, 5L, 6L, 5L, 5L),
    candidate_structure_error_mz = rep(0.0005, 5L),
    candidate_structure_error_rt = rep(0.01, 5L),
    candidate_score_sirius_csi = rep(NA_real_, 5L),
    candidate_structure_tax_cla_04dirpar = rep("Par", 5L),
    candidate_structure_tax_cla_03cla = rep("Cla", 5L),
    candidate_structure_tax_cla_02sup = rep("Sup", 5L),
    candidate_structure_tax_cla_01kin = rep("Kin", 5L),
    candidate_structure_tax_npc_03cla = rep("NCla", 5L),
    candidate_structure_tax_npc_02sup = rep("NSup", 5L),
    candidate_structure_tax_npc_01pat = rep("NPat", 5L)
  )
  features <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    rt = c(1.0, 2.0, 8.0),
    mz = c(200.1, 300.1, 300.1)
  )
  components <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    component_id = c(1L, 2L, 3L)
  )
  sop <- tidytable::tidytable(
    structure_inchikey_connectivity_layer = c(
      "IK_NOISE_HIGH_SWC",
      "IK_REAL_MS2",
      "IK_SHARED",
      "IK_RUNNER"
    ),
    reference_doi = rep("10.1/a", 4L),
    organism_name = rep("OrgA", 4L),
    organism_taxonomy_ottid = rep(1L, 4L),
    organism_taxonomy_01domain = rep("Eukaryota", 4L),
    organism_taxonomy_02kingdom = rep("Plantae", 4L),
    organism_taxonomy_03phylum = rep("P", 4L),
    organism_taxonomy_04class = rep("C", 4L),
    organism_taxonomy_05order = rep("O", 4L),
    organism_taxonomy_06family = rep("F", 4L),
    organism_taxonomy_07tribe = rep("T", 4L),
    organism_taxonomy_08genus = rep("G", 4L),
    organism_taxonomy_09species = rep("S", 4L),
    organism_taxonomy_10varietas = rep("V", 4L)
  )
  res <- clean_chemo(
    annot_table_wei_chemo = annot,
    components_table = components,
    features_table = features,
    structure_organism_pairs_table = sop,
    candidates_final = 1L,
    best_percentile = 0.8,
    minimal_ms1_bio = 0.5,
    minimal_ms1_chemo = 0.5,
    minimal_ms1_condition = "OR",
    compounds_names = TRUE,
    high_evidence = FALSE,
    remove_ties = TRUE,
    summarize = FALSE
  )
  expect_identical(
    res$filtered$candidate_structure_inchikey_connectivity_layer[
      res$filtered$feature_id == "F1"
    ],
    "IK_REAL_MS2"
  )
  expect_identical(
    res$filtered$candidate_structure_inchikey_connectivity_layer[
      res$filtered$feature_id == "F3"
    ],
    "IK_RUNNER"
  )
})

test_that("drop_cross_rt_duplicate_final_candidates keeps the ranks of features without duplicate", {
  df <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F2", "F2", "F3", "F3", "F3"),
    rt = c(2, 8, 8, 8, 20, 20, 20),
    rank_final = c(1L, 1L, 2L, 2L, 2L, 2L, 7L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_A",
      "IK_B",
      "IK_C",
      "IK_D",
      "IK_E",
      "IK_F"
    ),
    score_weighted_chemo = c(0.95, 0.9, 0.5, 0.5, 0.8, 0.8, 0.7)
  )
  out <- drop_cross_rt_duplicate_final_candidates(df)
  expect_identical(
    out$rank_final[out$feature_id == "F3"],
    c(2L, 2L, 7L)
  )
  expect_identical(out$rank_final[out$feature_id == "F2"], c(1L, 1L))
})

test_that("resolve_cross_rt_duplicate_candidates never assigns another feature's rank 1", {
  ms2_candidates <- function(feature_id, iks, similarities) {
    tidytable::tidytable(
      feature_id = feature_id,
      rt = as.numeric(sub("F", "", feature_id, fixed = TRUE)),
      candidate_structure_inchikey_connectivity_layer = iks,
      rank_final = seq_along(iks),
      score_weighted_chemo = 0.36 + 0.4 * similarities,
      candidate_score_similarity = similarities,
      candidate_count_similarity_peaks_matched = 10
    )
  }
  # F2 and F4 compete for IK_F. IK_B, the third choice of F4, is the rank 1 of
  # F1, which takes no part in that conflict
  df <- tidytable::bind_rows(
    ms2_candidates("F1", "IK_B", 0.88),
    ms2_candidates("F2", "IK_F", 0.87),
    ms2_candidates("F3", "IK_D", 0.96),
    ms2_candidates("F4", c("IK_F", "IK_D", "IK_B"), c(0.97, 0.83, 0.77))
  )
  out <- resolve_cross_rt_duplicate_candidates(df)
  r1 <- out[out$rank_final == 1L, ]
  expect_identical(
    r1$candidate_structure_inchikey_connectivity_layer[match(
      c("F1", "F3", "F4"),
      r1$feature_id
    )],
    c("IK_B", "IK_D", "IK_F")
  )

  # Without equal scores, which stay tied, no structure is left at two
  # retention times after the filtered-tier gate
  set.seed(1L)
  n_dup <- vapply(
    seq_len(300L),
    function(i) {
      similarities <- matrix(sample(750:990, 20L) / 1000, nrow = 4L)
      d <- tidytable::bind_rows(lapply(seq_len(5L), function(f) {
        k <- sample(4L, 1L)
        ms2_candidates(
          paste0("F", f),
          paste0("IK_", sample(LETTERS[1:7], k)),
          sort(similarities[seq_len(k), f], decreasing = TRUE)
        )
      }))
      kept <- drop_cross_rt_duplicate_final_candidates(
        resolve_cross_rt_duplicate_candidates(d)
      )
      anyDuplicated(
        kept$candidate_structure_inchikey_connectivity_layer[
          kept$rank_final == 1L
        ]
      )
    },
    integer(1L)
  )
  expect_identical(sum(n_dup > 0L), 0L)
})

test_that("a candidate that moves up is not the first one of another peak", {
  # F1 and F4 are ions of one peak that F6 wins IK_C from. The next candidate
  # of F1 is the first one of F3.
  similarities <- c(NA, 0.3, NA, 0.8, 0.3, 0.73, 0.56, 0.5)
  df <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1", "F3", "F3", "F4", "F4", "F6"),
    rt = c(2.02, 2.02, 2.02, 0.67, 0.67, 2.04, 2.04, 1.68),
    candidate_structure_inchikey_connectivity_layer = paste0(
      "IK_",
      c("C", "A", "G", "A", "G", "C", "I", "C")
    ),
    rank_final = c(1L, 2L, 3L, 1L, 2L, 1L, 2L, 1L),
    score_weighted_chemo = c(0.53, 0.3, 0.23, 0.8, 0.3, 0.73, 0.56, 0.5),
    candidate_score_similarity = similarities
  )
  out <- resolve_cross_rt_duplicate_candidates(df)
  r1 <- out[out$rank_final == 1L, ]
  expect_identical(
    r1$candidate_structure_inchikey_connectivity_layer[
      match(c("F1", "F3", "F4", "F6"), r1$feature_id)
    ],
    c("IK_G", "IK_A", "IK_I", "IK_C")
  )
  # IK_A was first for F1 in between, and IK_C of F4 came from the consensus
  df$annotation_note <- NA_character_
  df$annotation_note[[6L]] <- "Promoted to rank 1: cluster entity consensus"
  out <- resolve_cross_rt_duplicate_candidates(df)
  promoted <- startsWith(out$annotation_note, "Promoted to rank 1")
  expect_identical(
    paste(
      out$feature_id,
      out$candidate_structure_inchikey_connectivity_layer
    )[which(promoted)],
    c("F1 IK_G", "F4 IK_I")
  )
})

test_that("resolve_cross_rt_duplicate_candidates ranks taken structures last without any promotion", {
  # F1 keeps IK_A although F3 only has that one, and IK_B belongs to F4
  df <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F1", "F3", "F4"),
    rt = c(2, 2, 2, 8, 14),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_C",
      "IK_A",
      "IK_B"
    ),
    rank_final = c(1L, 2L, 3L, 1L, 1L),
    score_weighted_chemo = c(0.95, 0.6, 0.5, 0.4, 0.9)
  )
  rank_in_f1 <- function(x) {
    out <- resolve_cross_rt_duplicate_candidates(x)
    f1 <- out[out$feature_id == "F1", ]
    f1$rank_final[match(
      c("IK_A", "IK_B", "IK_C"),
      f1$candidate_structure_inchikey_connectivity_layer
    )]
  }
  expect_identical(rank_in_f1(df), c(1L, 3L, 2L))
  # The same with an unrelated feature that gets a promotion
  unrelated <- tidytable::tidytable(
    feature_id = c("F5", "F6", "F6"),
    rt = c(20, 26, 26),
    candidate_structure_inchikey_connectivity_layer = c("IK_X", "IK_X", "IK_Y"),
    rank_final = c(1L, 1L, 2L),
    score_weighted_chemo = c(0.9, 0.5, 0.4)
  )
  expect_identical(
    rank_in_f1(tidytable::bind_rows(df, unrelated)),
    c(1L, 3L, 2L)
  )
})

test_that("a structure ranked first by two peaks goes to one of them despite weak MS2 runners-up", {
  ranked <- function(best_mass_error) {
    tidytable::tidytable(
      feature_id = c("1", "1", "2", "2"),
      rt = c(2, 2, 8, 8),
      rank_final = c(1L, 2L, 1L, 2L),
      candidate_structure_inchikey_connectivity_layer = c(
        "IK_A",
        "IK_B",
        "IK_A",
        "IK_C"
      ),
      score_weighted_chemo = c(0.9, 0.3, 0.9, 0.3),
      candidate_score_similarity = c(NA, 0.2, NA, 0.2),
      candidate_structure_error_mz = c(0.001, 0.001, best_mass_error, 0.001)
    )
  }
  first <- function(out) {
    out <- out[out$rank_final == 1L, ]
    out$candidate_structure_inchikey_connectivity_layer
  }
  resolved <- resolve_cross_rt_duplicate_candidates(ranked(0))
  expect_identical(first(resolved), c("IK_B", "IK_A"))
  expect_identical(
    first(drop_cross_rt_duplicate_final_candidates(ranked(0))),
    c("IK_B", "IK_A")
  )
  # An exact tie is not broken
  tied <- resolve_cross_rt_duplicate_candidates(ranked(0.001))
  expect_identical(first(tied), c("IK_A", "IK_A"))
})

test_that("ions of a peak move on when another one holds the assigned structure", {
  df <- tidytable::tidytable(
    feature_id = c("1", "1", "2", "2", "3"),
    rt = c(2, 2, 2.01, 2.01, 8),
    rank_final = c(1L, 2L, 1L, 2L, 1L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_A",
      "IK_C",
      "IK_A"
    ),
    score_weighted_chemo = c(0.7, 0.6, 0.7, 0.5, 0.9),
    candidate_score_similarity = c(0.7, 0.6, 0.7, 0.5, 0.9)
  )
  out <- resolve_cross_rt_duplicate_candidates(df)
  out <- out[out$rank_final == 1L, ]
  expect_identical(
    out$candidate_structure_inchikey_connectivity_layer,
    c("IK_B", "IK_C", "IK_A")
  )
})

test_that("a structure of one ion of a peak is not taken from another one", {
  # IK_B goes to feature 1, which co-elutes with feature 2
  df <- tidytable::tidytable(
    feature_id = c("1", "1", "2", "2", "3", "4"),
    rt = c(2, 2, 2.01, 2.01, 8, 9),
    rank_final = c(1L, 2L, 1L, 2L, 1L, 1L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_D",
      "IK_B",
      "IK_A",
      "IK_D"
    ),
    score_weighted_chemo = c(0.7, 0.6, 0.7, 0.5, 0.9, 0.9),
    candidate_score_similarity = c(0.7, 0.6, 0.7, 0.5, 0.9, 0.9)
  )
  out <- resolve_cross_rt_duplicate_candidates(df)
  out <- out[out$rank_final == 1L, ]
  expect_identical(
    out$candidate_structure_inchikey_connectivity_layer,
    c("IK_B", "IK_B", "IK_A", "IK_D")
  )
  # A candidate that moves up can be the first one of another peak
  colliding <- tidytable::tidytable(
    feature_id = c("1", "2", "2", "3"),
    rt = c(2, 5, 5, 8),
    rank_final = c(1L, 1L, 2L, 1L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_A",
      "IK_B",
      "IK_B"
    ),
    score_weighted_chemo = c(0.9, 0.8, 0.5, 0.7)
  )
  kept <- drop_cross_rt_duplicate_final_candidates(colliding)
  expect_false(
    anyDuplicated(
      kept$candidate_structure_inchikey_connectivity_layer[
        kept$rank_final == 1L
      ]
    ) >
      0L
  )
})

test_that("a compound does not lose its structure because of a co-eluting one", {
  # Feature 3 has the structures of features 1 and 2, which are two compounds
  df <- tidytable::tidytable(
    feature_id = c("1", "1", "2", "2", "3", "3", "3"),
    rt = c(5, 5, 5.04, 5.04, 8, 8, 8),
    rank_final = c(1L, 2L, 1L, 2L, 1L, 1L, 3L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_C",
      "IK_B",
      "IK_C",
      "IK_A",
      "IK_B",
      "IK_C"
    ),
    score_weighted_chemo = c(0.92, 0.5, 0.9, 0.5, 0.4, 0.4, 0.3),
    candidate_score_similarity = c(0.92, NA, 0.9, NA, NA, NA, NA)
  )
  out <- resolve_cross_rt_duplicate_candidates(df)
  out <- out[out$rank_final == 1L, ]
  expect_identical(out$feature_id, c("1", "2", "3"))
  expect_identical(
    out$candidate_structure_inchikey_connectivity_layer,
    c("IK_A", "IK_B", "IK_C")
  )
})
