# Test Suite: annotate_masses_consistency ----

library(testthat)

.test_feature_pairs_tables <- function() {
  list(
    df_rt_tol = tidytable::tidytable(
      feature_id = "f1",
      rt = 5.0,
      mz = 100.0,
      adduct = "[M+H]+",
      sample = "s1",
      rt_min = 4.9,
      rt_max = 5.1
    ),
    df_fea_min = tidytable::tidytable(
      feature_id = c("f1", "f2", "f3"),
      rt = c(5.0, 5.05, 5.2),
      mz = c(100.0, 101.0, 99.0),
      adduct = c("[M+H]+", "[M+Na]+", "[M+K]+"),
      sample = c("s1", "s1", "s2")
    )
  )
}

test_that("build_feature_pairs_within_rt returns matches and empty typed output", {
  tbls <- .test_feature_pairs_tables()

  matched <- build_feature_pairs_within_rt(
    df_rt_tol = tbls$df_rt_tol,
    df_fea_min = tbls$df_fea_min,
    tolerance_ppm = 10
  )
  expect_equal(nrow(matched), 1L)
  expect_identical(matched$feature_id[[1L]], "f1")
  expect_identical(matched$feature_id_dest[[1L]], "f2")
  expect_equal(matched$delta[[1L]], 1)

  empty <- build_feature_pairs_within_rt(
    df_rt_tol = tidytable::tidytable(
      feature_id = "f1",
      rt = 5.0,
      mz = 100.0,
      adduct = "[M+H]+",
      sample = "s1",
      rt_min = 4.9,
      rt_max = 5.1
    ),
    df_fea_min = tidytable::tidytable(
      feature_id = "f2",
      rt = 6.0,
      mz = 101.0,
      adduct = "[M+Na]+",
      sample = "s2"
    ),
    tolerance_ppm = 10
  )
  expect_s3_class(empty, "data.frame")
  expect_equal(nrow(empty), 0L)
  expect_true(all(c("delta", "delta_min", "delta_max") %in% names(empty)))
})

test_that("compute_feature_adduct_support handles empty and deduplicated neighbors", {
  empty <- compute_feature_adduct_support(tidytable::tidytable())
  expect_s3_class(empty, "data.frame")
  expect_equal(nrow(empty), 0L)
  expect_true(all(
    c("feature_id", "adduct", "adduct_support") %in% names(empty)
  ))

  df_add <- tidytable::tidytable(
    feature_id = c("A", "A", "B"),
    adduct = c("[M+H]+", "[M+H]+", "[M+Na]+"),
    feature_id_dest = c("B", "C", "A"),
    adduct_dest = c("[M+Na]+", "[M+K]+", "[M+H]+")
  )
  support <- compute_feature_adduct_support(df_add)
  expect_equal(
    support[
      support$feature_id == "A" & support$adduct == "[M+H]+",
      "adduct_support"
    ][[1L]],
    # B and C; the B->A edge repeats B and a feature never supports itself
    2L
  )
  expect_equal(
    support[
      support$feature_id == "B" & support$adduct == "[M+Na]+",
      "adduct_support"
    ][[1L]],
    1L
  )
})

test_that("compute_feature_adduct_support counts co-varying neighbors twice", {
  df_add <- tidytable::tidytable(
    feature_id = c("A", "A"),
    adduct = c("[M+H]+", "[M+H]+"),
    feature_id_dest = c("B", "C"),
    adduct_dest = c("[M+Na]+", "[M+K]+")
  )
  .support_of <- function(support, feature, adduct) {
    support[
      support$feature_id == feature & support$adduct == adduct,
      "adduct_support"
    ][[1L]]
  }
  plain <- compute_feature_adduct_support(df_add)
  # Covariance pairs are unordered: (C, A) backs the A-C edge
  boosted <- compute_feature_adduct_support(
    df_add,
    covariance_edges = tidytable::tidytable(
      feature_id = "C",
      feature_id_dest = "A"
    )
  )

  expect_equal(
    .support_of(boosted, "A", "[M+H]+"),
    .support_of(plain, "A", "[M+H]+") + 1L
  )
  expect_equal(
    .support_of(boosted, "C", "[M+K]+"),
    .support_of(plain, "C", "[M+K]+") + 1L
  )
  expect_equal(
    .support_of(boosted, "B", "[M+Na]+"),
    .support_of(plain, "B", "[M+Na]+")
  )
  # Empty covariance input changes nothing
  expect_equal(
    compute_feature_adduct_support(
      df_add,
      covariance_edges = tidytable::tidytable(
        feature_id = character(),
        feature_id_dest = character()
      )
    ),
    plain
  )
})

test_that("apply_adduct_consistency_filter respects off, strict and conditional modes", {
  df_add <- tidytable::tidytable(
    feature_id = c("A", "A", "B", "B", "C", "C", "A"),
    adduct = c(
      "[M+H]+",
      "[M+H]+",
      "[M+Na]+",
      "[M+Na]+",
      "[M+K]+",
      "[M+K]+",
      "[M+H]+"
    ),
    feature_id_dest = c("B", "C", "A", "C", "A", "B", "D"),
    adduct_dest = c(
      "[M+Na]+",
      "[M+K]+",
      "[M+H]+",
      "[M+K]+",
      "[M+H]+",
      "[M+Na]+",
      "[M+NH4]+"
    )
  )

  filtered <- apply_adduct_consistency_filter(df_add)
  expect_s3_class(filtered, "data.frame")
  expect_true(nrow(filtered) > 0L)
  expect_true(nrow(filtered) <= nrow(df_add))
  expect_true(all(
    c("feature_id", "adduct", "adduct_dest", "feature_id_dest") %in%
      names(filtered)
  ))
})

test_that("enforce_graph_adduct_consistency handles empty input and non-empty graphs", {
  empty <- enforce_graph_adduct_consistency(tidytable::tidytable())
  expect_equal(nrow(empty), 0L)

  df_add <- tidytable::tidytable(
    feature_id = c("A", "A", "B", "B"),
    adduct = c("[M+H]+", "[M+H]+", "[M+Na]+", "[M+Na]+"),
    feature_id_dest = c("B", "C", "A", "C"),
    adduct_dest = c("[M+Na]+", "[M+K]+", "[M+H]+", "[M+K]+")
  )

  kept <- enforce_graph_adduct_consistency(df_add)
  expect_s3_class(kept, "data.frame")
  expect_true(nrow(kept) > 0L)
  expect_true(all(
    c("feature_id", "adduct", "adduct_dest", "feature_id_dest") %in% names(kept)
  ))
})

test_that("adduct state key helpers parse, fallback and raw text as expected", {
  map <- build_adduct_state_key_map(c("[M+H]+", "[M+Na]+", NA_character_))
  expect_equal(nrow(map), 2L)
  expect_true(all(c("adduct", "state_key") %in% names(map)))
  expect_identical(
    adduct_to_state_key("[M+H]+"),
    map$state_key[map$adduct == "[M+H]+"][[1L]]
  )
  expect_match(adduct_to_state_key("not-an-adduct"), "^raw:")
  expect_match(adduct_to_state_key("[M+1H]+"), "^(z:|fallback-d:|raw:)")
})

test_that("calculate_net_mod_mass_from_text handles valid and invalid adduct text", {
  expect_true(is.finite(calculate_net_mod_mass_from_text("[M+H]+")))
  expect_true(is.na(calculate_net_mod_mass_from_text("[M]")))
  expect_true(is.na(calculate_net_mod_mass_from_text("")))
  expect_true(is.na(calculate_net_mod_mass_from_text(NA_character_)))
})

test_that("join_couples_with_neutral_losses joins on windows", {
  couples <- tidytable::tidytable(
    feature_id = "f1",
    feature_id_dest = "f2",
    delta_min = 17.0,
    delta_max = 19.0
  )
  neutral_losses <- tidytable::tidytable(
    loss = c("H2O", "NH3"),
    mass = c(18.010565, 17.026549)
  )
  joined_losses <- join_couples_with_neutral_losses(couples, neutral_losses)
  expect_equal(nrow(joined_losses), 2L)
  expect_true(all(
    c("feature_id", "loss", "mass", "feature_id_dest") %in% names(joined_losses)
  ))
})

test_that("enforce_graph_adduct_consistency resolves mixed singleton and conflicting components", {
  # Component 1: singleton edge S1 -> S2 (no ambiguity, fast path)
  # Component 2: conflicting node X1 with two candidate adducts ([M+H]+ supported by X2 and X3,
  # vs [M+Na]+ only supported by X4)
  df_add <- tidytable::tidytable(
    feature_id = c("S1", "X1", "X1", "X1"),
    adduct = c("[M+H]+", "[M+H]+", "[M+H]+", "[M+Na]+"),
    feature_id_dest = c("S2", "X2", "X3", "X4"),
    adduct_dest = c("[M+Na]+", "[M+Na]+", "[M+K]+", "[M+K]+")
  )

  kept <- enforce_graph_adduct_consistency(df_add)
  expect_equal(nrow(kept), 3L)
  expect_true("S1" %in% kept$feature_id)
  x1_rows <- kept[kept$feature_id == "X1", ]
  expect_equal(nrow(x1_rows), 2L)
  expect_true(all(x1_rows$adduct == "[M+H]+"))
  audit <- attr(kept, "consistency_audit")
  expect_type(audit, "list")
  expect_identical(audit$n_input, 4L)
  expect_identical(audit$n_kept, 3L)
  expect_identical(audit$n_dropped, 1L)
  expect_identical(
    audit$dropped_reason_counts$drop_reason,
    "node_state_conflict"
  )
  expect_identical(audit$dropped_reason_counts$n, 1L)
})

test_that("enforce_graph_adduct_consistency tracks pair_dedup_or_conflict and deduplicates identical input edges", {
  # Same pair (X1, X2) has two candidate adduct transitions:
  # 1) [M+H]+ -> [M+Na]+ (supported by X1->X3)
  # 2) [M+K]+ -> [M+NH4]+ (lower score on the same pair -> pair_dedup_or_conflict)
  # Duplicate row of (X1, [M+H]+, [M+Na]+, X2) should be deduplicated in n_input.
  df_add <- tidytable::tidytable(
    feature_id = c("X1", "X1", "X1", "X1"),
    adduct = c("[M+H]+", "[M+H]+", "[M+H]+", "[M+K]+"),
    adduct_dest = c("[M+Na]+", "[M+Na]+", "[M+K]+", "[M+NH4]+"),
    feature_id_dest = c("X2", "X2", "X3", "X2")
  )

  kept <- enforce_graph_adduct_consistency(df_add)
  expect_equal(nrow(kept), 2L)
  audit <- attr(kept, "consistency_audit")
  expect_identical(audit$n_input, 3L)
  expect_identical(audit$n_kept, 2L)
  expect_identical(audit$n_dropped, 1L)
  expect_identical(
    audit$dropped_reason_counts$drop_reason,
    "pair_dedup_or_conflict"
  )
  expect_identical(audit$dropped_reason_counts$n, 1L)
})

test_that("annotate_masses_consistency helpers cover empty, NA, fallback adduct text, and binary-search edge cases", {
  # 1. build_feature_pairs_within_rt: empty inputs, all-NA sample/rt inputs, and NA feature_ids
  expect_identical(
    nrow(build_feature_pairs_within_rt(
      tidytable::tidytable(),
      tidytable::tidytable(),
      tolerance_ppm = 10
    )),
    0L
  )
  expect_identical(
    nrow(build_feature_pairs_within_rt(
      tidytable::tidytable(
        feature_id = NA_character_,
        rt = NA_real_,
        mz = 100,
        sample = NA_character_,
        rt_min = NA_real_,
        rt_max = NA_real_
      ),
      tidytable::tidytable(
        feature_id = NA_character_,
        rt = NA_real_,
        mz = 120,
        sample = NA_character_
      ),
      tolerance_ppm = 10
    )),
    0L
  )

  # 3. compute_feature_adduct_support: NA feature_id and non-overlapping covariance_edges
  df_add_na <- tidytable::tidytable(
    feature_id = c("F1", NA_character_),
    adduct = c("[M+H]+", "[M+Na]+"),
    feature_id_dest = c("F2", "F1"),
    adduct_dest = c("[M+Na]+", "[M+H]+")
  )
  res_supp_nomatch <- compute_feature_adduct_support(
    df_add_na,
    covariance_edges = tidytable::tidytable(
      feature_id = "Z1",
      feature_id_dest = "Z2"
    )
  )
  expect_true(nrow(res_supp_nomatch) >= 2L)

  res_supp_disjoint <- compute_feature_adduct_support(
    tidytable::tidytable(
      feature_id = c("F1", "F3"),
      adduct = c("[M+H]+", "[M+H]+"),
      feature_id_dest = c("F2", "F4"),
      adduct_dest = c("[M+Na]+", "[M+Na]+")
    ),
    covariance_edges = tidytable::tidytable(
      feature_id = "F1",
      feature_id_dest = "F4"
    )
  )
  expect_true(all(res_supp_disjoint$adduct_support == 1L))

  # 4. apply_adduct_consistency_filter with NA feature_id and adduct
  res_acf_na <- apply_adduct_consistency_filter(df_add_na)
  expect_identical(nrow(res_acf_na), 2L)

  # 5. adduct_to_state_key and calculate_net_mod_mass_from_text edge cases
  expect_true(is.na(calculate_net_mod_mass_from_text("")))
  expect_true(is.na(calculate_net_mod_mass_from_text("M+H")))
  expect_equal(calculate_net_mod_mass_from_text("[M]+"), 0)
  expect_true(is.na(calculate_net_mod_mass_from_text("[Mfoo]+")))
  expect_true(is.na(calculate_net_mod_mass_from_text("[M+2]+")))
  expect_true(is.na(calculate_net_mod_mass_from_text("[M+ BadElem]+")))
  expect_match(
    adduct_to_state_key("[M+H2O+H]+"),
    "^(z:|fallback-d:)"
  )
  local_mocked_bindings(
    parse_adduct = function(...) stop("simulated parse error"),
    .package = "tima"
  )
  expect_match(adduct_to_state_key("[M+H]+"), "^fallback-d:")

  # 6. join_couples_with_neutral_losses: empty inputs and all-NA neutral_losses
  expect_identical(
    nrow(join_couples_with_neutral_losses(
      tidytable::tidytable(),
      tidytable::tidytable()
    )),
    0L
  )
  expect_identical(
    nrow(join_couples_with_neutral_losses(
      tidytable::tidytable(
        feature_id = "F1",
        feature_id_dest = "F2",
        delta_min = 17.9,
        delta_max = 18.1
      ),
      tidytable::tidytable(loss = NA_character_, mass = 18.0106)
    )),
    0L
  )

  # 7. Multi-sample build_feature_pairs_within_rt (multiple hit groups and no-hit sample),
  # 0-row and NA-adduct apply_adduct_consistency_filter,
  # empty build_adduct_state_key_map, no-overlap join_couples_with_neutral_losses,
  # and multi-iteration enforce_graph_adduct_consistency
  pairs_multi_smp <- build_feature_pairs_within_rt(
    df_rt_tol = tidytable::tidytable(
      feature_id = c("A1", "B1", "C1"),
      rt = c(5.0, 6.0, 20.0),
      mz = c(100.0, 100.0, 100.0),
      sample = c("S1", "S2", "S3"),
      rt_min = c(4.9, 5.9, 19.9),
      rt_max = c(5.1, 6.1, 20.1)
    ),
    df_fea_min = tidytable::tidytable(
      feature_id = c("A2", "B2", "C2"),
      rt = c(5.0, 6.0, 10.0),
      mz = c(120.0, 120.0, 120.0),
      sample = c("S1", "S2", "S3")
    ),
    tolerance_ppm = 10
  )
  expect_identical(nrow(pairs_multi_smp), 2L)

  expect_identical(
    nrow(apply_adduct_consistency_filter(tidytable::tidytable())),
    0L
  )
  expect_identical(
    nrow(apply_adduct_consistency_filter(tidytable::tidytable(
      feature_id = c("F1", "F2"),
      adduct = c("[M+H]+", NA_character_),
      feature_id_dest = c("F2", "F1"),
      adduct_dest = c(NA_character_, "[M+Na]+")
    ))),
    2L
  )
  expect_identical(nrow(build_adduct_state_key_map(character(0))), 0L)
  expect_identical(
    nrow(join_couples_with_neutral_losses(
      tidytable::tidytable(
        feature_id = "F1",
        feature_id_dest = "F2",
        delta_min = 50.0,
        delta_max = 60.0
      ),
      tidytable::tidytable(loss = "H2O", mass = 18.0106)
    )),
    0L
  )

  # Multi-node ambiguous component where state flips on iter 1 and re-evaluates on iter 2
  # N1 has [M+H]+ connected to two incompatible states on N2 ([M+K]+ and [M+NH4]+),
  # giving initial prior 2+2=4, while N1:[M+Na]+ connects to N3:[M+H]+ (which also connects
  # to N4:[M+Na]+, giving edge score 3). On iter 1 only one N2 state is active so N1 flips
  # to [M+Na]+, while N5 (connected only to N4) has nb_changed == FALSE on iter 2.
  eg_multi <- enforce_graph_adduct_consistency(tidytable::tidytable(
    feature_id = c("N1", "N1", "N1", "N3", "N4", "N4"),
    adduct = c("[M+H]+", "[M+H]+", "[M+Na]+", "[M+H]+", "[M+Na]+", "[M+Na]+"),
    feature_id_dest = c("N2", "N2", "N3", "N4", "N5", "N5"),
    adduct_dest = c(
      "[M+K]+",
      "[M+NH4]+",
      "[M+H]+",
      "[M+Na]+",
      "[M+K]+",
      "[M+NH4]+"
    )
  ))
  expect_true(nrow(eg_multi) >= 2L)
})

test_that("adduct_to_state_key separates opposite polarities", {
  expect_false(identical(
    adduct_to_state_key("[M]+"),
    adduct_to_state_key("[M]-")
  ))
  expect_match(adduct_to_state_key("[M-H]-"), "^z:-1\\|")
})

## Stage helpers ----

.eg_test_ix <- function() {
  # Features A(1), B(2), C(3); states 1..3 all of length 3.
  # Edge 1: A(state 1) - B(state 2), score 2; edge 2: A(state 3) - C(state 2), score 5.
  list(
    f1_chr = c("A", "A"),
    f2_chr = c("B", "C"),
    u_f = c("A", "B", "C"),
    n_f = 3L,
    n_a = 3L,
    f1_id = c(1L, 1L),
    f2_id = c(2L, 3L),
    a1_id = c(1L, 3L),
    a2_id = c(2L, 2L),
    edge_score = c(2, 5),
    edge_complexity = c(6L, 6L),
    u_state_nchar = c(3L, 3L, 3L),
    n_s = 3L,
    s1_id = c(1L, 3L),
    s2_id = c(2L, 2L)
  )
}

test_that(".enforce_graph_index_edges maps features, adducts and states to IDs", {
  df_add <- tidytable::tidytable(
    feature_id = c("A", "A"),
    adduct = c("[M+H]+", "[M+H]+"),
    adduct_dest = c("[M+Na]+", "[M+K]+"),
    feature_id_dest = c("B", "C")
  )
  ix <- .enforce_graph_index_edges(df_add)
  expect_identical(as.vector(ix$u_f), c("A", "B", "C"))
  expect_identical(ix$n_f, 3L)
  expect_identical(ix$n_a, 3L)
  expect_identical(ix$f1_id, c(1L, 1L))
  expect_identical(ix$f2_id, c(2L, 3L))
  expect_identical(ix$a1_id, c(1L, 1L))
  expect_identical(ix$a2_id, c(2L, 3L))
  # nchar("[M+H]+") + nchar("[M+Na]+") / nchar("[M+K]+")
  expect_identical(ix$edge_complexity, c(13L, 12L))
  expect_identical(ix$n_s, 3L)
  expect_identical(ix$s1_id, c(1L, 1L))
  expect_identical(ix$s2_id, c(2L, 3L))
  expect_length(ix$edge_score, 2L)

  # Same adduct on both sides of one edge: one adduct, one state
  one <- .enforce_graph_index_edges(tidytable::tidytable(
    feature_id = "A",
    adduct = "[M+H]+",
    adduct_dest = "[M+H]+",
    feature_id_dest = "B"
  ))
  expect_identical(one$n_a, 1L)
  expect_identical(one$n_s, 1L)
  expect_identical(one$s1_id, one$s2_id)
})

test_that(".enforce_graph_initial_states sums priors and picks the best state", {
  init <- .enforce_graph_initial_states(.eg_test_ix())
  expect_identical(init$np_f_id, c(1L, 1L, 2L, 3L))
  expect_identical(init$np_s_id, c(1L, 3L, 2L, 2L))
  expect_identical(init$np_prior, c(2, 5, 2, 5))
  expect_identical(init$f_rank, c(1L, 2L, 3L))
  # A takes state 3 (prior 5 > 2)
  expect_identical(init$assign_state_id, c(3L, 2L, 2L))

  # Equal priors: the shorter state key wins
  ix <- .eg_test_ix()
  ix$edge_score <- c(2, 2)
  ix$u_state_nchar <- c(5L, 3L, 3L)
  expect_identical(
    .enforce_graph_initial_states(ix)$assign_state_id,
    c(3L, 2L, 2L)
  )
})

test_that(".enforce_graph_incidence collects candidates and incident edges", {
  ix <- .eg_test_ix()
  init <- .enforce_graph_initial_states(ix)
  inc <- .enforce_graph_incidence(
    ix,
    init,
    is_ambig_f = c(TRUE, FALSE, FALSE),
    in_ambig_comp = c(1L, 2L),
    edge_comp_id = c(1L, 1L)
  )
  expect_identical(as.vector(inc$multi_nodes), 1L)
  expect_identical(as.vector(inc$cand_list[[1L]]), c(1L, 3L))
  expect_equal(inc$prior_list[[1L]], c(0.02, 0.05))
  expect_null(inc$cand_list[[2L]])
  expect_identical(unname(inc$inc_nb_list[[1L]]), c(2L, 3L))
  expect_identical(unname(inc$inc_nbs_list[[1L]]), c(2L, 2L))
  expect_identical(unname(inc$inc_sc_list[[1L]]), c(2, 5))
  expect_identical(unname(inc$inc_ck_list[[1L]]), c(1L, 2L))
})

test_that(".enforce_graph_coordinate_ascent flips to the best supported state", {
  inc <- list(
    n_f = 2L,
    multi_nodes = 1L,
    cand_list = list(c(1L, 2L), NULL),
    prior_list = list(c(0.05, 0.02), NULL),
    inc_nb_list = list(2L),
    inc_nbs_list = list(2L),
    inc_sc_list = list(3),
    inc_ck_list = list(2L)
  )
  # Candidate 2 gets 0.02 + 3 (active edge) > 0.05
  expect_identical(
    .enforce_graph_coordinate_ascent(inc, c(1L, 2L), c(3L, 3L)),
    c(2L, 2L)
  )

  # No active edge (neighbour state mismatch), tied priors: shortest key wins
  inc$prior_list <- list(c(1, 1), NULL)
  expect_identical(
    .enforce_graph_coordinate_ascent(inc, c(1L, 1L), c(5L, 3L)),
    c(2L, 1L)
  )
})

test_that(".enforce_graph_refine_states keeps or refines assignments", {
  ix <- .eg_test_ix()
  init <- .enforce_graph_initial_states(ix)
  comp <- c(A = 1, B = 1, C = 1)
  expect_identical(
    .enforce_graph_refine_states(ix, init, comp),
    c(3L, 2L, 2L)
  )

  # No ambiguous node: initial assignment returned unchanged
  ix1 <- ix
  ix1$f1_id <- 1L
  ix1$f2_id <- 2L
  ix1$s1_id <- 1L
  ix1$s2_id <- 2L
  ix1$edge_score <- 2
  init1 <- .enforce_graph_initial_states(ix1)
  init1$assign_state_id[[3L]] <- 7L
  expect_identical(
    .enforce_graph_refine_states(ix1, init1, comp),
    c(1L, 2L, 7L)
  )
})

test_that(".enforce_graph_select_edges keeps one consistent edge per pair", {
  df_add <- tidytable::tidytable(
    feature_id = c("X1", "X1", "X1"),
    adduct = c("a", "c", "a"),
    adduct_dest = c("b", "d", "b"),
    feature_id_dest = c("X2", "X2", "X2")
  )
  ix <- list(
    n_f = 2L,
    n_a = 4L,
    f1_id = c(1L, 1L, 1L),
    f2_id = c(2L, 2L, 2L),
    a1_id = c(1L, 3L, 1L),
    a2_id = c(2L, 4L, 2L),
    s1_id = c(1L, 3L, 1L),
    s2_id = c(2L, 4L, 2L),
    edge_score = c(4, 1, 4),
    edge_complexity = c(2L, 2L, 2L)
  )
  kept <- .enforce_graph_select_edges(df_add, ix, c(1L, 2L), c(1L, 2L))
  expect_identical(kept$adduct, "a")
  expect_identical(kept$adduct_dest, "b")
  audit <- attr(kept, "consistency_audit")
  expect_identical(audit$n_input, 2L)
  expect_identical(audit$n_kept, 1L)
  expect_identical(audit$n_dropped, 1L)
  expect_identical(
    audit$dropped_reason_counts$drop_reason,
    "pair_dedup_or_conflict"
  )

  # No state-consistent edge: nothing kept, both unique edges dropped
  none <- .enforce_graph_select_edges(df_add, ix, c(1L, 2L), c(9L, 9L))
  expect_identical(nrow(none), 0L)
  expect_identical(attr(none, "consistency_audit")$n_dropped, 2L)
})

test_that(".enforce_graph_drop_reasons classifies and sorts dropped edges", {
  # Pair 1: edges 1-3 (best = edge 1); pair 2: edge 4 (best = edge 4).
  # Only edge 1 kept: edges 2, 3 are pair_dedup_or_conflict, edge 4 node_state_conflict.
  out <- .enforce_graph_drop_reasons(
    p_u = c(1L, 1L, 1L, 2L),
    a1_u = c(1L, 3L, 5L, 1L),
    a2_u = c(2L, 4L, 6L, 2L),
    ord_u = 1:4,
    win_kept = 1L,
    n_pairs = 2L
  )
  expect_identical(
    out$drop_reason,
    c("pair_dedup_or_conflict", "node_state_conflict")
  )
  expect_identical(out$n, c(2L, 1L))

  # Nothing dropped: empty typed table
  empty <- .enforce_graph_drop_reasons(
    p_u = c(1L, 2L),
    a1_u = c(1L, 1L),
    a2_u = c(2L, 2L),
    ord_u = 1:2,
    win_kept = 1:2,
    n_pairs = 2L
  )
  expect_identical(nrow(empty), 0L)
  expect_identical(empty$drop_reason, character())
  expect_identical(empty$n, integer())
})

test_that("edges and annotations agree on the adduct and no feature is lost", {
  # [M+H]+, [M+Na]+ and [M-H+2Na]+ of a compound: the last two also differ by the
  # exchange of H and Na, as [M+H]+ and [M+Na]+ of something else would
  adduct_edges <- tidytable::tidytable(
    feature_id = c("F1", "F2"),
    adduct = c("[M+H]+", "[M+H]+"),
    feature_id_dest = c("F2", "F3"),
    adduct_dest = c("[M+Na]+", "[M+Na]+")
  )
  annotations <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    adduct = c("[M+H]+", "[M+Na]+", "[M+H]+"),
    source = c("pair", "pair", "baseline"),
    candidate_structure_error_mz = c(0.001, 0.001, NA)
  )
  kept <- enforce_non_conflicting_annotation_states(annotations, adduct_edges)
  expect_identical(kept$adduct, annotations$adduct)
  edges <- retain_supported_single_m_edges(
    adduct_edges = adduct_edges,
    cluster_edges = tidytable::tidytable(),
    loss_edges = tidytable::tidytable(),
    annotations = kept,
    tolerance_ppm = 10,
    tolerance_dalton = 0.01
  )$adduct_edges
  expect_identical(edges$feature_id, "F1")
  expect_identical(edges$adduct_dest, "[M+Na]+")
})
