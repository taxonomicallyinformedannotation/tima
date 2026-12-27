# Test Suite: mass_evidence_hypothesis ----
# Direct tests for the internal helpers of R/mass_evidence_hypothesis.R that
# are otherwise only exercised through build_evidence_supported_hypotheses().
# Inputs are plain vectors built the way that caller builds them.

# Two adducts, both tier 1: [M+H]+ (index 1, baseline) and [M+Na]+ (index 2).
meh_adducts <- list(
  adduct_v = c("[M+H]+", "[M+Na]+"),
  n_mer_v = c(1L, 1L),
  z_v = c(1L, 1L),
  am_v = c(1.007276, 22.989218),
  am_pm_v = c(0, 0),
  niso_v = c(0L, 0L),
  tier_v = c(1L, 1L)
)

# F1 is [M+H]+ of M = 200; F2 is [M+Na]+ of M = 200.0108; F3 has no m/z.
meh_mzs <- c(201.007276, 223.0, NA)

meh_scan <- function(
  feature_mzs = meh_mzs,
  exact_masses_sorted = numeric(0L),
  tolerance_dalton = NULL,
  min_neutral_mass = 1,
  baseline_adduct = "[M+H]+",
  cap_in = Inf,
  cap_eff = Inf,
  tier_v = meh_adducts$tier_v
) {
  local_quiet_logging(.local_envir = parent.frame())
  .evidence_scan_adducts_and_cap(
    feature_mzs = feature_mzs,
    adduct_v = meh_adducts$adduct_v,
    n_mer_v = meh_adducts$n_mer_v,
    z_v = meh_adducts$z_v,
    am_v = meh_adducts$am_v,
    am_pm_v = meh_adducts$am_pm_v,
    niso_v = meh_adducts$niso_v,
    tier_v = tier_v,
    exact_masses_sorted = exact_masses_sorted,
    tol_ppm_num = 10,
    tolerance_dalton = tolerance_dalton,
    min_neutral_mass = min_neutral_mass,
    max_neutral_mass = 5000,
    use_library_prefilter = length(exact_masses_sorted) > 0L,
    baseline_adduct = baseline_adduct,
    cap_in = cap_in,
    cap_eff = cap_eff,
    max_hypotheses_per_feature = cap_in
  )
}

# The four (feature, adduct) hypotheses of F1 and F2, in scan order
meh_hyps <- function() {
  list(
    f_idx_vec = c(1L, 2L, 1L, 2L),
    a_idx_vec = c(1L, 1L, 2L, 2L),
    m_vec = c(
      201.007276 - 1.007276,
      223.0 - 1.007276,
      201.007276 - 22.989218,
      223.0 - 22.989218
    ),
    s_id_vec = c(1L, 1L, 1L, 1L),
    rt_vec = c(1.00, 1.01, 1.00, 1.01)
  )
}

meh_fallback <- function(h = meh_hyps(), tolerance_dalton = 0.02) {
  local_quiet_logging(.local_envir = parent.frame())
  .evidence_cluster_mass_fallback(
    f_idx_vec = h$f_idx_vec,
    a_idx_vec = h$a_idx_vec,
    m_vec = h$m_vec,
    s_id_vec = h$s_id_vec,
    rt_vec = h$rt_vec,
    tolerance_ppm = 10,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = 0.05
  )
}

meh_prefilter <- function(h = meh_hyps(), tolerance_dalton = NULL) {
  local_quiet_logging(.local_envir = parent.frame())
  .evidence_cluster_library_prefilter(
    f_idx_vec = h$f_idx_vec,
    a_idx_vec = h$a_idx_vec,
    m_vec = h$m_vec,
    s_id_vec = h$s_id_vec,
    rt_vec = h$rt_vec,
    exact_masses_sorted = 200,
    tol_ppm_num = 10,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = 0.05
  )
}

meh_finalize <- function(
  clustered,
  use_library_prefilter = FALSE,
  core_v = c(TRUE, TRUE),
  req_core_v = c(FALSE, FALSE),
  tier_v = meh_adducts$tier_v
) {
  local_quiet_logging(.local_envir = parent.frame())
  .evidence_finalize_hypotheses(
    clustered = clustered,
    n_feat = 2L,
    K = 2L,
    adduct_v = meh_adducts$adduct_v,
    core_v = core_v,
    req_core_v = req_core_v,
    tier_v = tier_v,
    n_mer_v = meh_adducts$n_mer_v,
    z_v = meh_adducts$z_v,
    am_v = meh_adducts$am_v,
    niso_v = meh_adducts$niso_v,
    baseline_adduct = "[M+H]+",
    feature_samples = c("S1", "S1"),
    feature_ids = c("F1", "F2"),
    feature_mzs = meh_mzs[1:2],
    use_library_prefilter = use_library_prefilter
  )
}

## .evidence_compute_effective_cap ----

test_that(".evidence_compute_effective_cap passes Inf through", {
  expect_identical(
    .evidence_compute_effective_cap(10L, Inf),
    list(cap_eff = Inf, cap_in = Inf)
  )
  expect_identical(
    .evidence_compute_effective_cap(1e7, Inf),
    list(cap_eff = Inf, cap_in = Inf)
  )
})

test_that(".evidence_compute_effective_cap applies the adaptive cap", {
  local_quiet_logging()
  # 1.5e6 / 100 = 15000 > 64, so the requested cap holds
  expect_identical(
    .evidence_compute_effective_cap(100L, 64L),
    list(cap_eff = 64L, cap_in = 64L)
  )
  # 1.5 million rows over 100000 features gives 15
  expect_identical(
    .evidence_compute_effective_cap(1e5, 64L),
    list(cap_eff = 15L, cap_in = 64L)
  )
  # 1.5e6 / 1e6 = 1.5, floored to 1, raised to the minimum of 8
  expect_identical(
    .evidence_compute_effective_cap(1e6, 64L),
    list(cap_eff = 8L, cap_in = 64L)
  )
  # Boundary: exactly 1.5e6 / 64 features keeps 64
  expect_identical(
    .evidence_compute_effective_cap(23437L, 64L)$cap_eff,
    64L
  )
  expect_identical(
    .evidence_compute_effective_cap(23438L, 64L)$cap_eff,
    63L
  )
})

test_that(".evidence_compute_effective_cap treats zero features as one", {
  expect_identical(
    .evidence_compute_effective_cap(0L, 64L),
    .evidence_compute_effective_cap(1L, 64L)
  )
  # A huge request is bounded by 1.5e6 / 1
  expect_identical(
    .evidence_compute_effective_cap(0L, 2e9)$cap_eff,
    1500000L
  )
})

test_that(".evidence_compute_effective_cap replaces invalid caps with 64", {
  # Current behaviour: NA, 0, negative and non-integer caps silently fall back
  # to 64 instead of raising an error.
  for (bad in list(NA, NA_integer_, 0L, -5L, 2.5, "abc")) {
    expect_identical(
      .evidence_compute_effective_cap(10L, bad),
      list(cap_eff = 64L, cap_in = 64L)
    )
  }
  # Numeric strings are parsed
  expect_identical(
    .evidence_compute_effective_cap(10L, "12")$cap_in,
    12L
  )
})

## .evidence_scan_adducts_and_cap ----

test_that(".evidence_scan_adducts_and_cap keeps hypotheses inside the mass bounds", {
  out <- meh_scan()
  expected <- meh_hyps()
  expect_false(out$empty)
  # F3 (NA m/z) gives no hypothesis, not even the baseline
  expect_identical(out$f_idx_vec, expected$f_idx_vec)
  expect_identical(out$a_idx_vec, expected$a_idx_vec)
  expect_equal(out$m_vec, expected$m_vec)
})

test_that(".evidence_scan_adducts_and_cap re-adds the baseline outside the bounds", {
  # M = 200 for F1 is below min_neutral_mass = 210, but the baseline adduct is
  # added back for every feature that lacks it
  out <- meh_scan(min_neutral_mass = 210)
  expect_identical(out$f_idx_vec, c(2L, 1L))
  expect_identical(out$a_idx_vec, c(1L, 1L))
  expect_equal(out$m_vec, c(223.0 - 1.007276, 200))
})

test_that(".evidence_scan_adducts_and_cap returns empty without any hit", {
  expect_identical(
    meh_scan(feature_mzs = c(NA_real_, NA_real_)),
    list(empty = TRUE)
  )
  expect_identical(meh_scan(feature_mzs = numeric(0L)), list(empty = TRUE))
  # Every implied mass is below the bound: no hit, so no baseline re-add
  expect_identical(
    meh_scan(min_neutral_mass = 4000),
    list(empty = TRUE)
  )
})

test_that(".evidence_scan_adducts_and_cap applies the library prefilter", {
  ppm_only <- meh_scan(exact_masses_sorted = 200)
  # Only F1 [M+H]+ is within 10 ppm of 200; F2 [M+H]+ is the baseline re-add
  expect_identical(ppm_only$f_idx_vec, c(1L, 2L))
  expect_identical(ppm_only$a_idx_vec, c(1L, 1L))

  # 0.02 Da also admits F2 [M+Na]+ (200.0108); F2 [M+H]+ is still re-added
  with_da <- meh_scan(exact_masses_sorted = 200, tolerance_dalton = 0.02)
  expect_identical(with_da$f_idx_vec, c(1L, 2L, 2L))
  expect_identical(with_da$a_idx_vec, c(1L, 2L, 1L))
})

test_that(".evidence_scan_adducts_and_cap caps per feature by tier", {
  # [M+Na]+ is the better tier; without a baseline adduct only it survives a
  # cap of 1
  out <- meh_scan(
    baseline_adduct = "none",
    cap_in = 64L,
    cap_eff = 1L,
    tier_v = c(2L, 1L)
  )
  expect_identical(out$f_idx_vec, c(1L, 2L))
  expect_identical(out$a_idx_vec, c(2L, 2L))

  # The baseline adduct is always kept on top of the cap
  with_baseline <- meh_scan(cap_in = 64L, cap_eff = 1L, tier_v = c(2L, 1L))
  expect_setequal(
    paste(with_baseline$f_idx_vec, with_baseline$a_idx_vec),
    c("1 1", "1 2", "2 1", "2 2")
  )

  # Ties within a tier keep the lower adduct index
  tied <- meh_scan(baseline_adduct = "none", cap_in = 64L, cap_eff = 1L)
  expect_identical(tied$a_idx_vec, c(1L, 1L))
})

## .evidence_cluster_mass_fallback ----

test_that(".evidence_cluster_mass_fallback clusters by mass, then RT", {
  out <- meh_fallback()
  # Sorted by mass: 178.02 (F1 Na), 200 (F1 H), 200.0108 (F2 Na), 221.99 (F2 H)
  expect_identical(out$f_idx_vec, c(1L, 1L, 2L, 2L))
  expect_identical(out$a_idx_vec, c(2L, 1L, 2L, 1L))
  # 0.0108 Da is within 0.02 Da, so 200 and 200.0108 share a mass cluster
  expect_identical(out$m_v, c(1L, 2L, 2L, 3L))
  expect_identical(out$m_cl_v, out$m_v)
  expect_identical(out$cid, c(1L, 2L, 2L, 3L))
  expect_identical(out$n_clusters, 3L)
  expect_identical(out$rt_cl, c(1L, 1L, 1L, 1L))
  expect_identical(out$ppm_err, rep(NA_real_, 4L))
})

test_that(".evidence_cluster_mass_fallback splits on ppm and RT tolerance", {
  # 10 ppm alone (2 mDa at 200) separates 200 and 200.0108
  expect_identical(meh_fallback(tolerance_dalton = NULL)$cid, 1:4)

  h <- meh_hyps()
  h$rt_vec <- c(1.0, 1.2, 1.0, 1.2)
  out <- meh_fallback(h)
  # The two ions of 200 Da do not co-elute, so they are clustered apart
  expect_identical(out$m_v, 1:4)
  expect_identical(out$cid, 1:4)
  expect_identical(out$rt_cl, rep(1L, 4L))
})

test_that(".evidence_cluster_mass_fallback keeps NA masses apart", {
  h <- meh_hyps()
  h$m_vec[[2L]] <- NA_real_
  out <- meh_fallback(h)
  expect_identical(out$f_idx_vec[[4L]], 2L)
  expect_true(is.na(out$m_vec[[4L]]))
  expect_identical(out$n_clusters, 3L)
})

test_that(".evidence_cluster_mass_fallback handles a single hypothesis", {
  h <- lapply(meh_hyps(), `[`, 1L)
  out <- meh_fallback(h)
  expect_identical(out$cid, 1L)
  expect_identical(out$n_clusters, 1L)
  expect_identical(out$rt_cl, 1L)
})

test_that(".evidence_cluster_mass_fallback handles empty input", {
  h <- lapply(meh_hyps(), `[`, 0L)
  out <- meh_fallback(h)
  expect_identical(out$f_idx_vec, integer(0L))
  expect_identical(out$n_clusters, integer(0L))
  expect_identical(out$cid, integer(0L))
  expect_identical(out$rt_cl, integer(0L))
})

## .evidence_cluster_library_prefilter ----

test_that(".evidence_cluster_library_prefilter anchors on library masses", {
  out <- meh_prefilter()
  # Only F1 [M+H]+ (200) matches within 10 ppm; unmatched rows sort last by RT
  expect_identical(out$f_idx_vec, c(1L, 1L, 2L, 2L))
  expect_identical(out$a_idx_vec, c(1L, 2L, 1L, 2L))
  expect_identical(out$m_v, c(1L, NA, NA, NA))
  expect_identical(out$m_cl_v, c(1L, NA, NA, NA))
  expect_identical(out$cid, c(1L, NA, NA, NA))
  expect_identical(out$n_clusters, 1L)
  expect_equal(out$ppm_err[[1L]], 0, tolerance = 1e-6)
  expect_equal(out$ppm_err[[4L]], 0.010782 / 200 * 1e6, tolerance = 1e-6)
})

test_that(".evidence_cluster_library_prefilter accepts the Dalton tolerance", {
  out <- meh_prefilter(tolerance_dalton = 0.02)
  expect_identical(out$f_idx_vec, c(1L, 2L, 1L, 2L))
  expect_identical(out$a_idx_vec, c(1L, 2L, 2L, 1L))
  expect_identical(out$m_cl_v, c(1L, 1L, NA, NA))
  # F1 and F2 co-elute within 0.05 min, so they share one evidence cluster
  expect_identical(out$cid, c(1L, 1L, NA, NA))
  expect_identical(out$n_clusters, 1L)

  h <- meh_hyps()
  h$rt_vec <- c(1.0, 1.2, 1.0, 1.2)
  split <- meh_prefilter(h, tolerance_dalton = 0.02)
  expect_identical(split$cid, c(1L, 2L, NA, NA))
  expect_identical(split$n_clusters, 2L)
})

test_that(".evidence_cluster_library_prefilter handles NA and single inputs", {
  h <- meh_hyps()
  h$m_vec[[1L]] <- NA_real_
  # Current behaviour: an NA implied mass makes `use_lo` NA and the
  # subscripted assignment errors. The caller never passes one, because the
  # scan keeps only finite implied masses.
  expect_error(
    meh_prefilter(h),
    "NAs are not allowed in subscripted assignments"
  )

  one <- meh_prefilter(lapply(meh_hyps(), `[`, 1L))
  expect_identical(one$cid, 1L)
  expect_identical(one$n_clusters, 1L)
})

## .evidence_finalize_hypotheses ----

test_that(".evidence_finalize_hypotheses keeps supported and baseline rows", {
  out <- meh_finalize(meh_fallback())
  # F1 [M+Na]+ (178.02) has no other feature in its cluster and is dropped;
  # the 200/200.0108 cluster supports F2 [M+Na]+; baselines are always kept
  expect_identical(out$feature_id, c("F1", "F2", "F2"))
  expect_identical(out$adduct, c("[M+H]+", "[M+Na]+", "[M+H]+"))
  expect_identical(out$n_evidence_features, c(2L, 2L, 1L))
  expect_identical(out$evidence_count, c(1L, 1L, 0L))
  expect_identical(out$evidence_score, out$evidence_count)
  expect_identical(out$source, c("evidence", "evidence", "baseline"))
  expect_identical(
    out$candidate_adduct_origin,
    c("supported", "supported", "enforced")
  )
  expect_identical(out$mass_cluster, c(2L, 2L, 3L))
  expect_identical(out$evidence_cluster, c("1|2|1", "1|2|1", "1|3|1"))
  expect_identical(out$mz, c(201.007276, 223.0, 223.0))
  expect_false("matched_exact_mass_idx" %in% names(out))
})

test_that(".evidence_finalize_hypotheses enforces core support", {
  out <- meh_finalize(
    meh_fallback(),
    core_v = c(FALSE, FALSE),
    req_core_v = c(FALSE, TRUE)
  )
  # [M+Na]+ needs a core adduct in its cluster and there is none
  expect_identical(out$adduct, c("[M+H]+", "[M+H]+"))

  with_core <- meh_finalize(
    meh_fallback(),
    core_v = c(TRUE, FALSE),
    req_core_v = c(FALSE, TRUE)
  )
  expect_identical(with_core$adduct, c("[M+H]+", "[M+Na]+", "[M+H]+"))
})

test_that(".evidence_finalize_hypotheses needs two adducts for exotic tiers", {
  # Tier 4 [M+Na]+ is kept because its cluster also holds [M+H]+
  out <- meh_finalize(meh_fallback(), tier_v = c(1L, 4L))
  expect_identical(out$adduct, c("[M+H]+", "[M+Na]+", "[M+H]+"))

  # Two [M+Na]+ rows alone in one cluster: support exists but only one adduct
  clustered <- list(
    f_idx_vec = c(1L, 2L),
    a_idx_vec = c(2L, 2L),
    m_vec = c(200, 200),
    ppm_err = c(NA_real_, NA_real_),
    rt_vec = c(1, 1),
    m_v = c(1L, 1L),
    m_cl_v = c(1L, 1L),
    rt_cl = c(1L, 1L),
    n_clusters = 1L,
    cid = c(1L, 1L)
  )
  expect_identical(
    nrow(meh_finalize(clustered, tier_v = c(1L, 4L))),
    0L
  )
  expect_identical(nrow(meh_finalize(clustered)), 2L)
})

test_that(".evidence_finalize_hypotheses labels library clusters", {
  out <- meh_finalize(
    meh_prefilter(tolerance_dalton = 0.02),
    use_library_prefilter = TRUE
  )
  expect_identical(out$feature_id, c("F1", "F2", "F2"))
  expect_identical(out$adduct, c("[M+H]+", "[M+Na]+", "[M+H]+"))
  expect_identical(out$matched_exact_mass_idx, c(1L, 1L, NA))
  # Unmatched rows have no evidence cluster label
  expect_identical(out$evidence_cluster, c("1|1|1", "1|1|1", NA))
  expect_false("mass_cluster" %in% names(out))
})

test_that(".evidence_finalize_hypotheses returns zero rows for empty input", {
  clustered <- list(
    f_idx_vec = integer(0L),
    a_idx_vec = integer(0L),
    m_vec = numeric(0L),
    ppm_err = numeric(0L),
    rt_vec = numeric(0L),
    m_v = integer(0L),
    m_cl_v = integer(0L),
    rt_cl = integer(0L),
    n_clusters = 0L,
    cid = integer(0L)
  )
  out <- meh_finalize(clustered)
  expect_identical(nrow(out), 0L)
  expect_true(all(c("feature_id", "adduct", "evidence_count") %in% names(out)))
})

test_that("ions eluting elsewhere do not separate two ions of the same mass", {
  proton <- 1.007276
  # F1 and F2 are [M-H]- and [2M-H]- of M = 312.1838, the others elute earlier
  features <- tidytable::tidytable(
    feature_id = c("F1", "F2", "F3", "F4"),
    rt = c(5, 5, 1, 1),
    mz = c(
      312.18376 - proton,
      2 * 312.18378 - proton,
      312.18065 - proton,
      312.1822 - proton
    ),
    sample = "S1"
  )
  for (exact_masses in list(c(312.181, 312.184), NULL)) {
    hyps <- build_evidence_supported_hypotheses(
      df_fea_min = features,
      universe = build_adduct_universe(
        adducts_list = list(neg = c("[M-H]-", "[2M-H]-")),
        clusters_list = list(neg = character()),
        neutral_losses_list = character(),
        polarity = "neg"
      ),
      tolerance_ppm = 10,
      tolerance_dalton = 0.0025,
      tolerance_rt = 0.02,
      ms_mode = "neg",
      exact_masses = exact_masses
    )
    edges <- build_evidence_edges(
      tidytable::filter(hyps, candidate_adduct_origin == "supported"),
      tolerance_ppm = 10,
      tolerance_dalton = 0.0025
    )
    ions <- paste(
      c(edges$feature_id, edges$feature_id_dest),
      c(edges$adduct, edges$adduct_dest)
    )
    expect_true(all(c("F1 [M-H]-", "F2 [2M-H]-") %in% ions))
  }
})
