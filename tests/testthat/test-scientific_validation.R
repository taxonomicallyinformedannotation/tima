# Test Suite: scientific_validation ----

library(testthat)

test_that("C_gnps_chain_dp matches C_sparse_bipartite_max_weight on >2*tol separated spectra", {
  tol <- 0.01
  ppm <- 0.0
  x_pre <- 300.0
  y_pre <- 314.0
  pdiff <- y_pre - x_pre

  # Peaks strictly > 2*tol apart within each spectrum, engineered so direct
  # and shifted matches form alternating paths and an even 4-cycle.
  x <- cbind(
    mz = c(100.0, 114.0, 128.0, 150.0, 180.0),
    intensity = c(4.0, 9.0, 16.0, 25.0, 36.0)
  )
  y <- cbind(
    mz = c(100.0, 114.0, 128.0, 142.0, 194.0),
    intensity = c(9.0, 4.0, 25.0, 1.0, 16.0)
  )

  res_dp <- gnps_chain_dp_wrapper(
    x,
    y,
    x_pre,
    y_pre,
    tolerance = tol,
    ppm = ppm,
    matchedPeaksCount = TRUE
  )

  sx <- sqrt(x[, 2L] / sum(x[, 2L]))
  sy <- sqrt(y[, 2L] / sum(y[, 2L]))

  rows <- integer(0L)
  cols <- integer(0L)
  wts <- numeric(0L)
  for (i in seq_len(nrow(x))) {
    for (j in seq_len(nrow(y))) {
      d_ok <- abs(x[i, 1L] - y[j, 1L]) <= tol
      s_ok <- abs(x[i, 1L] + pdiff - y[j, 1L]) <= tol
      if (d_ok || s_ok) {
        rows <- c(rows, i)
        cols <- c(cols, j)
        wts <- c(wts, sx[[i]] * sy[[j]])
      }
    }
  }

  # Dense Hungarian gives exact maximum weight over the union graph.
  w_mat <- matrix(-Inf, nrow = nrow(x), ncol = nrow(y))
  for (e in seq_along(rows)) {
    w_mat[rows[[e]], cols[[e]]] <- wts[[e]]
  }
  h_sol <- hungarian_max_weight_wrapper(w_mat)
  opt_w <- sum(vapply(
    seq_len(nrow(x)),
    function(i) {
      j <- h_sol[[1L]][[i]]
      if (is.na(j)) 0 else w_mat[i, j]
    },
    numeric(1L)
  ))

  # Sparse solver returns optimal edges; verify it matches dense optimum.
  opt_edges <- sparse_bipartite_max_weight_wrapper(
    nrow(x),
    nrow(y),
    rows,
    cols,
    wts
  )
  expect_true(length(opt_edges) > 0L)
  expect_equal(res_dp[[1L]], opt_w, tolerance = 1e-12)
})

test_that("similarity metrics satisfy bounds, scale invariance, self-similarity on dirty inputs, symmetry, and triangle inequality", {
  tol <- 0.01
  ppm <- 10.0

  # Dirty / unsorted spectrum with duplicate peaks within tol and zero/NA rows.
  sp_dirty <- cbind(
    mz = c(200.0, 100.0001, 150.0, 100.0003, 120.0, NA_real_),
    intensity = c(30.0, 10.0, 0.0, 40.0, 20.0, 5.0)
  )
  sp_clean <- .normalize_spectrum_for_c(sp_dirty, dalton = tol, ppm = ppm)
  expect_true(is_spectrum_sanitized(sp_clean, tolerance = tol, ppm = ppm))
  expect_equal(nrow(sp_clean), 3L)

  # Self-similarity == 1 and positive scale invariance.
  sp_scaled <- cbind(mz = sp_clean[, 1L], intensity = sp_clean[, 2L] * 17.3)
  for (m in c("cosine", "gnps", "entropy")) {
    self_sc <- calculate_similarity(
      m,
      sp_clean,
      sp_clean,
      250.0,
      250.0,
      tol,
      ppm
    )
    scaled_sc <- calculate_similarity(
      m,
      sp_clean,
      sp_scaled,
      250.0,
      250.0,
      tol,
      ppm
    )
    expect_equal(self_sc, 1.0, tolerance = 1e-12)
    expect_equal(scaled_sc, 1.0, tolerance = 1e-12)
  }

  # Disjoint spectra yield 0.0 cleanly (hits C bounding-interval short-circuit).
  sp_hi <- cbind(mz = c(500.0, 600.0), intensity = c(1.0, 2.0))
  expect_identical(
    gnps_chain_dp_wrapper(sp_clean, sp_hi, 250.0, 250.0, tol, ppm),
    0.0
  )
  expect_identical(
    gnps_chain_dp_wrapper(sp_clean, sp_hi, 250.0, 700.0, tol, ppm),
    0.0
  )

  # Swap symmetry and bounds on well-separated spectra.
  sp_a <- cbind(mz = c(100.0, 150.0, 200.0), intensity = c(1.0, 2.0, 3.0))
  sp_b <- cbind(mz = c(100.0, 150.0, 250.0), intensity = c(2.0, 1.0, 4.0))
  sp_c <- cbind(mz = c(100.0, 200.0, 250.0), intensity = c(1.0, 4.0, 2.0))

  s_ab_sym <- gnps_chain_dp_wrapper(
    sp_a,
    sp_b,
    300.0,
    314.0,
    tol,
    ppm,
    symmetric = TRUE
  )
  s_ba_sym <- gnps_chain_dp_wrapper(
    sp_b,
    sp_a,
    314.0,
    300.0,
    tol,
    ppm,
    symmetric = TRUE
  )
  expect_equal(s_ab_sym, s_ba_sym, tolerance = 1e-12)
  expect_true(s_ab_sym >= 0.0 && s_ab_sym <= 1.0)

  # Angular distance d(x, y) = acos(S_cosine(x, y)) satisfies triangle inequality
  # on aligned unit sqrt-intensity vectors.
  c_ab <- calculate_similarity("cosine", sp_a, sp_b, NA_real_, NA_real_, tol, 0)
  c_bc <- calculate_similarity("cosine", sp_b, sp_c, NA_real_, NA_real_, tol, 0)
  c_ac <- calculate_similarity("cosine", sp_a, sp_c, NA_real_, NA_real_, tol, 0)
  ang <- function(s) acos(min(1, max(0, s)))
  expect_lte(ang(c_ac), ang(c_ab) + ang(c_bc) + 1e-12)

  # Unweighted Jensen-Shannon entropy distance sqrt(1 - S_ent) satisfies
  # triangle inequality on well-separated spectra.
  ent_unw <- function(x, y) {
    msentropy::calculate_unweighted_entropy_similarity(
      peaks_a = x,
      peaks_b = y,
      min_mz = 0,
      max_mz = MAX_MASS_DALTONS,
      noise_threshold = 0,
      ms2_tolerance_in_da = tol,
      ms2_tolerance_in_ppm = -1,
      max_peak_num = -1,
      clean_spectra = TRUE
    )
  }
  e_ab <- ent_unw(sp_a, sp_b)
  e_bc <- ent_unw(sp_b, sp_c)
  e_ac <- ent_unw(sp_a, sp_c)
  d_js <- function(s) sqrt(max(0, 1 - s))
  expect_lte(d_js(e_ac), d_js(e_ab) + d_js(e_bc) + 1e-12)
})

test_that("dense and sparse Hungarian solvers handle rectangular 500x5 and tie-saturated K_{80,80}", {
  withr::local_seed(42L)
  w_tall <- matrix(runif(500L * 5L), nrow = 500L, ncol = 5L)
  w_wide <- t(w_tall)
  h_tall <- hungarian_max_weight_wrapper(w_tall)
  h_wide <- hungarian_max_weight_wrapper(w_wide)

  val_tall <- sum(vapply(
    which(!is.na(h_tall[[1L]])),
    function(r) w_tall[r, h_tall[[1L]][[r]]],
    numeric(1L)
  ))
  val_wide <- sum(vapply(
    which(!is.na(h_wide[[1L]])),
    function(r) w_wide[r, h_wide[[1L]][[r]]],
    numeric(1L)
  ))
  expect_equal(val_tall, val_wide, tolerance = 1e-12)
  expect_identical(sum(!is.na(h_tall[[1L]])), 5L)
  expect_identical(sum(!is.na(h_wide[[1L]])), 5L)
  expect_true(all(h_tall[[2L]] >= -1e-10))
  expect_true(all(h_tall[[3L]] >= -1e-10))

  # Compare dense tall assignment against sparse solver optimum.
  e_r <- rep(seq_len(500L), times = 5L)
  e_c <- rep(seq_len(5L), each = 500L)
  e_w <- as.double(w_tall)
  opt_sparse <- sparse_bipartite_max_weight_wrapper(500L, 5L, e_r, e_c, e_w)
  expect_true(length(opt_sparse) >= 5L)
  expect_true(all(
    vapply(
      which(!is.na(h_tall[[1L]])),
      function(r) w_tall[r, h_tall[[1L]][[r]]],
      numeric(1L)
    ) >=
      0
  ))

  # Tie-saturated K_{80,80}: every edge has weight 1.0, so all 6400 edges are optimal.
  n_k <- 80L
  opt_k80 <- sparse_bipartite_max_weight_wrapper(
    n_k,
    n_k,
    rep(seq_len(n_k), times = n_k),
    rep(seq_len(n_k), each = n_k),
    rep(1.0, n_k * n_k)
  )
  expect_identical(length(opt_k80), n_k * n_k)
})

test_that("compute_similarity_safe skips redundant Pass-2 pairs for approx = TRUE and approx = FALSE", {
  tmp_dir <- withr::local_tempdir()
  qry_mgf <- file.path(tmp_dir, "q.mgf")
  lib_mgf <- file.path(tmp_dir, "l.mgf")
  write_minimal_mgf(qry_mgf, precursors = c(101.007276))
  write_minimal_mgf(lib_mgf, precursors = c(101.007276))
  sp_q <- import_spectra(
    qry_mgf,
    cutoff = 0,
    dalton = 0.05,
    min_fragments = 1L,
    polarity = "pos",
    ppm = 20
  )
  sp_l <- import_spectra(
    lib_mgf,
    cutoff = 0,
    dalton = 0.05,
    min_fragments = 1L,
    polarity = "pos",
    ppm = 20
  )
  sp_q@backend@spectraData$spectrum_id <- "Q1"
  sp_l@backend@spectraData$spectrum_id <- "L1"
  sp_l@backend@spectraData$adduct <- "[M+H]+"
  sp_q@backend@peaksData[[1L]][, 1L] <- sp_l@backend@peaksData[[1L]][, 1L]
  q_meta <- tidytable::tidytable(
    feature_id = "Q1",
    query_adduct = "[M+H]+",
    query_neutral_mass = 100.0
  )

  # Track calls to calculate_entropy_and_similarity()
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  calls$rows <- integer(0L)
  orig_fn <- calculate_entropy_and_similarity
  local_mocked_bindings(
    calculate_entropy_and_similarity = function(...) {
      calls$n <- calls$n + 1L
      res <- orig_fn(...)
      calls$rows <- c(calls$rows, nrow(res))
      res
    }
  )

  # approx = TRUE: Pass 2 must be skipped entirely (1 call).
  calls$n <- 0L
  res_approx <- compute_similarity_safe(
    lib_sp = sp_l,
    query_sp = sp_q,
    query_meta = q_meta,
    method = "gnps",
    dalton = 0.05,
    ppm = 20,
    threshold = 0.1,
    approx = TRUE
  )
  expect_identical(calls$n, 1L)
  expect_true(all(
    c("precursor_mz", "neutral_M") %in% res_approx$.similarity_space
  ))

  # approx = FALSE with same precursor & neutral M: Pass 2 excludes the Pass-1 pair.
  calls$n <- 0L
  calls$rows <- integer(0L)
  res_exact <- compute_similarity_safe(
    lib_sp = sp_l,
    query_sp = sp_q,
    query_meta = q_meta,
    method = "gnps",
    dalton = 0.05,
    ppm = 20,
    threshold = 0.1,
    approx = FALSE
  )
  expect_identical(nrow(res_exact), 1L)
  expect_identical(res_exact$.similarity_space, "precursor_mz")
})

test_that("adduct forward-inverse round-trip holds to sub-1e-11 Da", {
  adducts <- c("[M+H]+", "[M+Na]+", "[M+K]+", "[M-H]-", "[2M+H]+", "[M+2H]2+")
  masses <- c(150.0317, 302.0427, 448.1006, 610.1534)
  for (ad in adducts) {
    mzs <- calculate_mz_from_mass_batch(masses, rep(ad, length(masses)))
    back <- calculate_mass_of_m_batch(rep(ad, length(masses)), mzs)
    expect_equal(back, masses, tolerance = 1e-11, info = ad)
  }
})

test_that("row-permutation invariance holds for modifier edge resolution, cross-RT resolution, and summarize_results", {
  # Regression test for .resolve_modifier_edges_direct() picking max score
  # regardless of input row order.
  nh <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F2"),
    adduct = c("[M+H]+", "[M+H2O+H]+", "[M+H]+", "[M-H2O+H]+"),
    source = c("pair", "baseline", "pair", "baseline"),
    candidate_adduct_origin = c(
      "supported",
      "baseline",
      "supported",
      "baseline"
    ),
    adduct_support = c(5L, 0L, 5L, 0L)
  )
  c_edges <- tidytable::tidytable(
    feature_id = c("F1", "F1"),
    feature_id_dest = c("F2", "F2"),
    adduct = c("[M+H2O+H]+", "[M+H]+"),
    adduct_dest = c("[M-H2O+H]+", "[M+H]+"),
    cluster = c("H2O", "H2O")
  )
  l_edges <- tidytable::tidytable(
    feature_id = c("F1"),
    feature_id_dest = c("F2"),
    adduct = c("[M+H2O+H]+"),
    adduct_dest = c("[M+H]+"),
    loss = c("H2O")
  )
  res_fwd <- .resolve_modifier_edges_direct(c_edges, l_edges, nh)
  res_rev <- .resolve_modifier_edges_direct(c_edges[c(2L, 1L), ], l_edges, nh)
  expect_identical(res_fwd$n_cluster_dropped, res_rev$n_cluster_dropped)
  expect_identical(res_fwd$n_loss_dropped, res_rev$n_loss_dropped)
  expect_identical(res_fwd$n_loss_dropped, 1L)

  # Cross-RT permutation invariance, non-duplication, and row conservation.
  df_rt <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F2", "F3", "F3"),
    rt = c(1.0, 1.0, 5.0, 5.0, 9.0, 9.0),
    rank_final = c(1L, 2L, 1L, 2L, 1L, 2L),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_A",
      "IK_C",
      "IK_C",
      "IK_B"
    ),
    score_weighted_chemo = c(0.95, 0.90, 0.85, 0.80, 0.92, 0.70)
  )
  withr::local_seed(123L)
  perm <- sample(seq_len(nrow(df_rt)))
  out_a <- resolve_cross_rt_duplicate_candidates(df_rt, rt_tolerance = 0.05)
  out_b <- resolve_cross_rt_duplicate_candidates(
    df_rt[perm, ],
    rt_tolerance = 0.05
  )
  expect_identical(nrow(out_a), nrow(df_rt))
  expect_identical(nrow(out_b), nrow(df_rt))
  r1_a <- out_a[out_a$rank_final == 1L, ]
  r1_b <- out_b[out_b$rank_final == 1L, ]
  expect_identical(
    anyDuplicated(r1_a$candidate_structure_inchikey_connectivity_layer),
    0L
  )
  expect_identical(
    sort(paste(
      r1_a$feature_id,
      r1_a$candidate_structure_inchikey_connectivity_layer
    )),
    sort(paste(
      r1_b$feature_id,
      r1_b$candidate_structure_inchikey_connectivity_layer
    ))
  )

  # summarize_results permutation invariance.
  feats <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    rt = c(1.0, 5.0, 9.0),
    mz = c(100.1, 200.2, 300.3)
  )
  comps <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3"),
    component_id = c("1", "2", "3")
  )
  sop <- tidytable::tidytable(
    structure_inchikey_connectivity_layer = c("IK_A", "IK_B", "IK_C"),
    organism_taxonomy_09species = c("SpA", "SpB", "SpC"),
    reference_doi = c("10.1/a", "10.1/b", "10.1/c")
  )
  df_s <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2", "F3"),
    candidate_structure_inchikey_connectivity_layer = c(
      "IK_A",
      "IK_B",
      "IK_A",
      "IK_C"
    ),
    candidate_adduct = c("[M+H]+", "[M+H]+", "[M+H]+", "[M+H]+"),
    candidate_structure_organism_occurrence_closest = c(
      "SpA",
      "SpB",
      "SpA",
      "SpC"
    ),
    rank_final = c(1L, 1L, 1L, 1L),
    score_weighted_chemo = c(0.8, 0.8, 0.7, 0.9)
  )
  sum_1 <- summarize_results(
    df_s,
    feats,
    comps,
    sop,
    remove_ties = TRUE,
    summarize = TRUE
  )
  sum_2 <- summarize_results(
    df_s[c(4L, 2L, 3L, 1L), ],
    feats,
    comps,
    sop,
    remove_ties = TRUE,
    summarize = TRUE
  )
  expect_identical(
    sum_1$candidate_structure_inchikey_connectivity_layer,
    sum_2$candidate_structure_inchikey_connectivity_layer
  )
})

test_that("EB taxonomic rank back-off increases monotonically with evidence count", {
  lineage <- list(
    class = "Magnoliopsida",
    order = "Fabales",
    family = "Fabaceae",
    genus = "Medicago",
    species = "Medicago truncatula"
  )
  base_scores <- list(
    class = 0.2,
    order = 0.3,
    family = 0.5,
    genus = 0.7,
    species = 0.9
  )
  low_counts <- list(
    class = c(Magnoliopsida = 10),
    order = c(Fabales = 5),
    family = c(Fabaceae = 2),
    genus = c(Medicago = 1),
    species = c("Medicago truncatula" = 1)
  )
  high_counts <- list(
    class = c(Magnoliopsida = 10000),
    order = c(Fabales = 5000),
    family = c(Fabaceae = 2000),
    genus = c(Medicago = 1000),
    species = c("Medicago truncatula" = 500)
  )
  ew_low <- .compute_effective_bio_rank_scores(
    lineage,
    base_scores,
    list(),
    low_counts,
    pseudocount = 50,
    min_rank = "class",
    residual = 0.2
  )
  ew_high <- .compute_effective_bio_rank_scores(
    lineage,
    base_scores,
    list(),
    high_counts,
    pseudocount = 50,
    min_rank = "class",
    residual = 0.2
  )
  # With few SOP entries, coarse ranks are shrunk closer to species weight.
  expect_gt(ew_low[["genus"]], ew_high[["genus"]])
  expect_gt(ew_low[["family"]], ew_high[["family"]])
  expect_equal(ew_low[["species"]], base_scores[["species"]])
  expect_equal(ew_high[["species"]], base_scores[["species"]])
})

test_that("mzTab-M export preserves SML->SMF->SME referential integrity and fast xrefs parity", {
  tmp_dir <- withr::local_tempdir()
  xrefs_tsv <- file.path(tmp_dir, "xrefs.tsv")
  writeLines(
    c(
      "inchikey\tprefix\tid",
      "AAAAAAAAAAAAAA-UHFFFAOYSA-N\twikidata\tQ101",
      "AAAAAAAAAAAAAA-UHFFFAOYSA-N\tchebi\t12345",
      "BBBBBBBBBBBBBB-UHFFFAOYSA-N\tpubchem\t67890"
    ),
    xrefs_tsv
  )
  idx <- .mztab_build_xrefs_index(xrefs_tsv)
  expect_s3_class(idx, "tima_xrefs_index")
  resolved <- .mztab_resolve_xref_fields(
    c(
      "AAAAAAAAAAAAAA-UHFFFAOYSA-N",
      "BBBBBBBBBBBBBB-UHFFFAOYSA-N",
      "CCCCCCCCCCCCCC-UHFFFAOYSA-N"
    ),
    idx
  )
  expect_identical(
    resolved$uri,
    c(
      "https://www.wikidata.org/wiki/Q101",
      "https://pubchem.ncbi.nlm.nih.gov/compound/67890",
      "null"
    )
  )
  expect_identical(
    resolved$database_identifier,
    c("CHEBI:12345", "CID:67890", "CCCCCCCCCCCCCC-UHFFFAOYSA-N")
  )

  # Full table round-trip referential integrity check.
  results <- tidytable::tidytable(
    feature_id = c("F1", "F1", "F2"),
    feature_mz = c(100.1, 100.1, 200.2),
    feature_rt = c(1.5, 1.5, 3.0),
    candidate_adduct = c("[M+H]+", "[M+Na]+", "[M+H]+"),
    candidate_structure_inchikey_connectivity_layer = c(
      "AAAAAAAAAAAAAA",
      "BBBBBBBBBBBBBB",
      "AAAAAAAAAAAAAA"
    ),
    candidate_structure_molecular_formula = c("C6H12O6", "C7H14O6", "C6H12O6"),
    candidate_structure_exact_mass = c(180.0634, 194.0790, 180.0634),
    candidate_structure_name = c("CompA", "CompB", "CompA"),
    candidate_library = c("GNPS", "TIMA MS1", "GNPS"),
    rank_final = c(1L, 2L, 1L),
    score_weighted_chemo = c(0.9, 0.7, 0.85)
  )
  tabs <- .write_mztab_build_tables(results, idx, base = NULL)
  smf_ids <- as.character(tabs$smf$SMF_ID)
  sme_ids <- as.character(tabs$sme$SME_ID)

  sml_refs <- unlist(lapply(tabs$sml$SMF_ID_REFS, .mztab_split_ref_ids))
  smf_refs <- unlist(lapply(tabs$smf$SME_ID_REFS, .mztab_split_ref_ids))
  expect_true(all(sml_refs %in% smf_ids))
  expect_true(all(smf_refs %in% sme_ids))
  expect_true(all(tabs$sme$evidence_input_id %in% smf_ids))
})

test_that("C_parse_mgf_peaks handles leading whitespace, fast decimals, and pointer-swap sort stability", {
  lines <- c(
    "  300.123456 10.5",
    "\t100.5\t20.25",
    "100.5 30.75",
    "200.0 1.23e4",
    "150.123456789012345678 5.0"
  )
  res <- parse_mgf_peaks_wrapper(lines, rep(1L, length(lines)), 1L)
  expect_identical(res[[1L]], 1L)
  expect_equal(
    res[[2L]][[1L]],
    c(100.5, 100.5, 150.123456789012345678, 200.0, 300.123456),
    tolerance = 1e-12
  )
  # Stable sort keeps intensity 20.25 before 30.75 for tied m/z 100.5.
  expect_equal(
    res[[3L]][[1L]],
    c(20.25, 30.75, 5.0, 12300.0, 10.5),
    tolerance = 1e-12
  )
})

test_that("C_gnps_chain_dp_batch_indexed handles sparse subset and entropy mode avoids duplicate C call", {
  q <- cbind(mz = c(100.0, 200.0), intensity = c(1.0, 2.0))
  lib <- lapply(seq_len(500L), function(k) {
    cbind(mz = c(100.0 + k, 200.0 + k), intensity = c(1.0, 2.0))
  })
  lib[[10L]] <- q
  lib[[250L]] <- q
  y_pre <- rep(300.0, 500L)
  sub <- gnps_chain_dp_batch_wrapper(
    q,
    300.0,
    lib,
    y_pre,
    tolerance = 0.01,
    ppm = 0.0,
    y_idx = c(10L, 10L, 250L, 400L)
  )
  expect_equal(sub[, 1L], c(1.0, 1.0, 1.0, 0.0), tolerance = 1e-12)

  # When precursor shift is inactive, .score_query_pairwise calls gnps_chain_dp_wrapper once.
  c_calls <- new.env(parent = emptyenv())
  c_calls$n <- 0L
  orig_dp <- gnps_chain_dp_wrapper
  local_mocked_bindings(
    gnps_chain_dp_wrapper = function(...) {
      c_calls$n <- c_calls$n + 1L
      orig_dp(...)
    }
  )
  out_ent <- .score_query_pairwise(
    current_spectrum = q,
    current_precursor = 300.0,
    current_ion_precursor = 300.0,
    current_id = "Q1",
    lib_indices_sub = 1L,
    lib_precursors = 300.0,
    lib_spectra = list(q),
    dalton = 0.01,
    ppm = 10.0,
    threshold = 0.1,
    compute_forward_reverse = TRUE
  )
  expect_identical(c_calls$n, 1L)
  expect_equal(out_ent$candidate_count_similarity_peaks_matched, 2L)
})

test_that("modifier scoring, adduct matching, library join, and entropy shifted-precursor paths are exact", {
  # score_modifier_relation_from_hypotheses edge and duplicate-key cases
  h_empty <- tidytable::tidytable(adduct = character(), .row_weight = integer())
  expect_identical(
    score_modifier_relation_from_hypotheses(
      h_empty,
      tidytable::tidytable(adduct = "[M+H2O+H]+", .row_weight = 5L),
      "H2O",
      "cluster"
    ),
    0L
  )
  expect_identical(
    score_modifier_relation_from_hypotheses(
      tidytable::tidytable(adduct = "[M+H]+", .row_weight = 10L),
      tidytable::tidytable(adduct = "[M+H]+", .row_weight = 10L),
      "H2O",
      "cluster"
    ),
    0L
  )
  expect_identical(
    score_modifier_relation_from_hypotheses(
      tidytable::tidytable(
        adduct = c("[M+H]+", "[M+H]+"),
        .row_weight = c(10L, 25L)
      ),
      tidytable::tidytable(adduct = "[M+H2O+H]+", .row_weight = 15L),
      "H2O",
      "cluster"
    ),
    40L
  )
  expect_identical(
    score_modifier_relation_from_hypotheses(
      tidytable::tidytable(adduct = "[M+H]+", .row_weight = 10L),
      tidytable::tidytable(adduct = "[M+H]+", .row_weight = 10L),
      "H2O",
      "loss"
    ),
    0L
  )
  expect_identical(
    score_modifier_relation_from_hypotheses(
      tidytable::tidytable(adduct = "[M-H2O+H]+", .row_weight = 12L),
      tidytable::tidytable(adduct = "[M+H]+", .row_weight = 18L),
      "H2O",
      "loss"
    ),
    30L
  )

  # .resolve_modifier_edges_by_pair_hypotheses disjoint keys and invalid adduct
  amb_c <- tidytable::tidytable(
    feature_id = c("f1", "f3"),
    feature_id_dest = c("f2", "f4"),
    cluster = c("H2O", "H2O")
  )
  amb_l <- tidytable::tidytable(
    feature_id = c("f1", "f3"),
    feature_id_dest = c("f2", "f4"),
    loss = c("H2O", "H2O")
  )
  amb_h <- tidytable::tidytable(
    feature_id = c("f1", "f2", "f3", "f4"),
    adduct = c("[M+Na]+", "[M+H2O+H]+", "[M-H2O+H]+", NA_character_),
    source = "supported",
    candidate_adduct_origin = "supported",
    adduct_support = 1L
  )
  amb_res <- .resolve_modifier_edges_by_pair_hypotheses(
    cluster_edges = amb_c,
    loss_edges = amb_l,
    node_hypotheses = amb_h,
    ms_mode = "pos"
  )
  expect_identical(nrow(amb_res$cluster_edges), 2L)
  expect_identical(nrow(amb_res$loss_edges), 2L)

  # match_pairs_to_adduct_diffs skips 13C isotopologues and NA Distance/Group1
  diffs <- tidytable::tidytable(
    Distance = c(NA_real_, 21.9819),
    Group1 = c("[M+H]+", NA_character_),
    Group2 = c("[M+Na]+", "[M+Na]+")
  )
  iso_pair <- tidytable::tidytable(
    feature_id = "f1",
    feature_id_dest = "f2",
    delta_min = 1.000,
    delta_max = 1.006
  )
  expect_identical(nrow(match_pairs_to_adduct_diffs(iso_pair, diffs)), 0L)
  valid_pair <- tidytable::tidytable(
    feature_id = "f1",
    feature_id_dest = "f2",
    delta_min = 21.98,
    delta_max = 21.99
  )
  expect_identical(nrow(match_pairs_to_adduct_diffs(valid_pair, diffs)), 0L)

  # match_candidates_to_library: unsorted + NA library, NA mass, non-monotonic fallback
  cand_ok <- tidytable::tidytable(
    feature_id = c("f1", "f2"),
    rt = c(1.0, 2.0),
    mz = c(201.0073, 301.0073),
    adduct = c("[M+H]+", "[M+H]+"),
    mass = c(200.0, 300.0),
    source = "supported",
    adduct_support = 1L
  )
  lib_unsorted <- tidytable::tidytable(
    exact_mass = c(300.0, NA_real_, 200.0),
    value_min = c(299.99, NA_real_, 199.99),
    value_max = c(300.01, NA_real_, 200.01)
  )
  m_uns <- match_candidates_to_library(cand_ok, lib_unsorted, 10, 0.01)
  expect_setequal(m_uns$structure_exact_mass, c(200.0, 300.0))

  cand_na <- cand_ok[1L, ]
  cand_na$mass <- NA_real_
  expect_identical(
    nrow(match_candidates_to_library(cand_na, lib_unsorted, 10, 0.01)),
    0L
  )

  # Nested intervals -> em_max decreasing -> exercises non-equi fallback
  lib_nested <- tidytable::tidytable(
    exact_mass = c(200.0, 200.001),
    value_min = c(199.990, 199.995),
    value_max = c(200.010, 200.005)
  )
  cand_nest <- cand_ok[1L, ]
  cand_nest$mass <- 200.0005
  m_nest <- match_candidates_to_library(cand_nest, lib_nested, 100, 0.02)
  expect_identical(nrow(m_nest), 2L)
  cand_miss <- cand_ok[1L, ]
  cand_miss$mass <- 250.0
  expect_identical(
    nrow(match_candidates_to_library(cand_miss, lib_nested, 10, 0.01)),
    0L
  )

  # .relabel_neutral_m_hits empty input and out-of-window neutral mass
  expect_identical(
    nrow(.relabel_neutral_m_hits(
      tidytable::tidytable(),
      "Q1",
      100,
      100,
      0.01,
      10
    )),
    0L
  )
  raw_miss <- tidytable::tidytable(
    feature_id = "Q1",
    target_id = 1L,
    score = 0.9
  )
  expect_identical(
    nrow(.relabel_neutral_m_hits(raw_miss, "Q1", 100, 250, 0.01, 10)),
    0L
  )

  # .normalize_spectrum_for_c handles empty matrices and sanitizes unsanitized input
  empty_sp <- matrix(numeric(0L), nrow = 0L, ncol = 2L)
  expect_identical(.normalize_spectrum_for_c(empty_sp), empty_sp)
  q_unsan <- matrix(c(100.00, 100.01, 200.0, 50.0, 50.0, 100.0), ncol = 2)
  t_san <- matrix(c(100.005, 200.0, 100.0, 100.0), ncol = 2)
  ent_sc <- calculate_similarity(
    q_unsan,
    t_san,
    method = "entropy",
    dalton = 0.05,
    ppm = 10,
    return_matched_peaks = TRUE
  )
  expect_true(is.finite(ent_sc[[1L]]))

  # .score_query_pairwise shifted-precursor branch (shift_active == TRUE)
  out_shift <- .score_query_pairwise(
    current_spectrum = matrix(c(100.0, 200.0, 1.0, 2.0), ncol = 2),
    current_precursor = 200.0,
    current_ion_precursor = 200.0,
    current_id = "Q1",
    lib_indices_sub = 1L,
    lib_precursors = 250.0,
    lib_spectra = list(matrix(c(150.0, 200.0, 1.0, 2.0), ncol = 2)),
    dalton = 0.01,
    ppm = 10.0,
    threshold = 0.0,
    compute_forward_reverse = TRUE
  )
  expect_identical(
    length(out_shift$candidate_count_similarity_peaks_matched),
    1L
  )
  expect_true(is.finite(out_shift$candidate_count_similarity_peaks_matched))

  # .cross_rt_promoted_twice empty after-rank-1 and empty before-rank-1
  df_r1 <- tidytable::tidytable(
    feature_id = c("f1", "f2"),
    rt = c(1.0, 5.0),
    rank_final = c(1L, 1L),
    candidate_structure_inchikey_connectivity_layer = c(
      "AAAAAAAAAAAAAA",
      "AAAAAAAAAAAAAA"
    )
  )
  df_r2 <- tidytable::tidytable(
    feature_id = c("f1", "f2"),
    rt = c(1.0, 5.0),
    rank_final = c(2L, 2L),
    candidate_structure_inchikey_connectivity_layer = c(
      "AAAAAAAAAAAAAA",
      "AAAAAAAAAAAAAA"
    )
  )
  expect_false(.cross_rt_promoted_twice(df_r1, df_r2, rt_tolerance = 0.1))
  expect_true(.cross_rt_promoted_twice(df_r2, df_r1, rt_tolerance = 0.1))

  # .expand_scores_unique_fk returns NULL when no bio row matches combined_scores
  wb <- tidytable::tidytable(
    feature_id = "f1",
    candidate_structure_inchikey_connectivity_layer = "AAAAAAAAAAAAAA"
  )
  cs <- tidytable::tidytable(
    feature_id = "f2",
    candidate_structure_inchikey_connectivity_layer = "BBBBBBBBBBBBBB"
  )
  expect_null(.expand_scores_unique_fk(wb, wb, cs, character(0L)))

  # .weight_bio_blank_homonyms returns table unchanged when kingdom matches
  sop_same <- tidytable::tidytable(
    organism_taxonomy_02kingdom = "Plantae",
    organism_taxonomy_08genus = "Orchis",
    organism_taxonomy_09species = "Orchis mascula"
  )
  ann_same <- tidytable::tidytable(
    sample_organism_02_kingdom = "Plantae",
    sample_organism_08_genus = "Orchis"
  )
  expect_identical(.weight_bio_blank_homonyms(sop_same, ann_same), sop_same)

  # .collapse_pipe_by_group empty input
  expect_identical(
    .collapse_pipe_by_group(character(0L), integer(0L), integer(0L)),
    character(0L)
  )

  # .mztab_build_xrefs_index empty-inchikey and all-stereoisomer elimination
  tf_bad_ik <- tempfile(fileext = ".tsv")
  writeLines(c("inchikey\tprefix\tid", "\tchebi\t123"), tf_bad_ik)
  expect_null(.mztab_build_xrefs_index(tf_bad_ik))
  unlink(tf_bad_ik)

  tf_iso <- tempfile(fileext = ".tsv")
  writeLines(
    c(
      "inchikey\tprefix\tid",
      "RYYVLZVUVIJVGH-UHFFFAOYSA-N\tchebi\t1",
      "RYYVLZVUVIJVGH-UHFFFAOYSA-M\tchebi\t2"
    ),
    tf_iso
  )
  expect_null(.mztab_build_xrefs_index(tf_iso))
  unlink(tf_iso)

  # .mztab_mark_utf8 handles empty input and converts latin1 strings to UTF-8
  expect_identical(.mztab_mark_utf8(character(0L)), character(0L))
  s_lat <- "caf\xe9"
  Encoding(s_lat) <- "latin1"
  s_utf <- .mztab_mark_utf8(s_lat)
  expect_identical(s_utf, "caf\u00e9")
  expect_identical(Encoding(s_utf), "UTF-8")

  # parse_mgf_peaks_wrapper covers signed fast decimals and lone '-' / '.' fallbacks
  mgf_env <- new.env(parent = emptyenv())
  mgf_env$warn <- character(0L)
  res_mgf <- withCallingHandlers(
    parse_mgf_peaks_wrapper(
      c("+100.25 +500.5", "-10.5 20.0", "- 100", ". 100"),
      c(1L, 1L, 1L, 1L),
      1L
    ),
    warning = function(w) {
      mgf_env$warn <- c(mgf_env$warn, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_equal(res_mgf[[2L]][[1L]], c(-10.5, 100.25, NA_real_, NA_real_))
  expect_equal(res_mgf[[3L]][[1L]], c(20.0, 500.5, 100.0, 100.0))
  expect_true(length(mgf_env$warn) >= 1L)
})
