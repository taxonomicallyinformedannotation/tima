#' Build the evidence-supported hypothesis table (scalable).
#'
#' @include coerce_utils.R
#' @include logs_utils.R
#' @include mass_evidence.R
#' @include mass_evidence_utils.R
#' @param df_fea_min tidytable with columns `feature_id`, `rt`, `mz`, `sample`.
#' @param universe typed universe returned by [build_adduct_universe()].
#' @param tolerance_ppm numeric mass tolerance (ppm).
#' @param tolerance_dalton numeric absolute mass tolerance (Da). When provided,
#'   the pre-filter uses max(dalton, ppm * mass * 1e-6) per mass.
#' @param tolerance_rt numeric RT tolerance.
#' @param ms_mode "pos" or "neg".
#' @param min_neutral_mass,max_neutral_mass plausibility bounds.
#' @param exact_masses optional numeric vector of library exact masses. When
#'   provided, only hypotheses whose implied neutral mass is within the combined
#'   tolerance of at least one library mass are retained. This is the primary
#'   memory-control lever.
#'
#' @return tidytable with one row per supported (feature, adduct) hypothesis.
#'
#' @keywords internal
build_evidence_supported_hypotheses <- function(
  df_fea_min,
  universe,
  tolerance_ppm,
  tolerance_dalton = NULL,
  tolerance_rt,
  ms_mode,
  min_neutral_mass = 1,
  max_neutral_mass = 5000,
  exact_masses = NULL
) {
  baseline_adduct <- switch(
    ms_mode,
    "pos" = "[M+H]+",
    "neg" = "[M-H]-",
    NA_character_
  )

  feats_dt <- tidytable::as_tidytable(df_fea_min) |>
    tidytable::select(feature_id, rt, mz, sample) |>
    tidytable::mutate(rt = as.numeric(rt), mz = as.numeric(mz)) |>
    tidytable::distinct()

  if (nrow(feats_dt) == 0L || nrow(universe) == 0L) {
    return(empty_evidence_table())
  }

  # Pre-extract feature columns to plain vectors.
  feature_ids <- as.character(feats_dt$feature_id)
  feature_rts <- as.numeric(feats_dt$rt)
  feature_mzs <- as.numeric(feats_dt$mz)
  feature_samples <- as.character(feats_dt$sample)

  uni_dt <- annotate_adduct_universe_metadata(universe, polarity = ms_mode)
  uni_dt <- uni_dt[,
    .(
      adduct,
      n_mer,
      z,
      adduct_mass,
      adduct_mass_per_monomer,
      n_iso,
      adduct_tier,
      is_core_adduct,
      requires_core_support
    )
  ]
  uni_dt <- unique(uni_dt)
  adduct_v <- as.character(uni_dt$adduct)
  n_mer_v <- as.integer(uni_dt$n_mer)
  z_v <- as.integer(uni_dt$z)
  am_v <- as.numeric(uni_dt$adduct_mass)
  am_pm_v <- as.numeric(uni_dt$adduct_mass_per_monomer)
  niso_v <- as.integer(uni_dt$n_iso)
  tier_v <- as.integer(uni_dt$adduct_tier)
  core_v <- as.logical(uni_dt$is_core_adduct)
  req_core_v <- as.logical(uni_dt$requires_core_support)
  K <- length(adduct_v)

  exact_masses_num <- as.numeric(exact_masses)
  exact_masses_num <- exact_masses_num[
    is.finite(exact_masses_num) & exact_masses_num > 0
  ]
  exact_masses_sorted <- sort(unique(exact_masses_num))
  rm(exact_masses_num)
  use_library_prefilter <- length(exact_masses_sorted) > 0L
  tol_ppm_num <- as.numeric(tolerance_ppm)

  n_feat <- length(feature_ids)
  log_info(
    "Evidence engine: %d features x %d adducts (prefilter=%s)",
    n_feat,
    K,
    ifelse(use_library_prefilter, "on", "off")
  )

  scanned <- .evidence_scan_adducts(
    feature_mzs = feature_mzs,
    adduct_v = adduct_v,
    n_mer_v = n_mer_v,
    z_v = z_v,
    am_v = am_v,
    am_pm_v = am_pm_v,
    niso_v = niso_v,
    exact_masses_sorted = exact_masses_sorted,
    tol_ppm_num = tol_ppm_num,
    tolerance_dalton = tolerance_dalton,
    min_neutral_mass = min_neutral_mass,
    max_neutral_mass = max_neutral_mass,
    use_library_prefilter = use_library_prefilter,
    baseline_adduct = baseline_adduct
  )
  if (isTRUE(scanned$empty)) {
    return(.materialize_baseline_only(
      feature_ids = feature_ids,
      feature_rts = feature_rts,
      feature_mzs = feature_mzs,
      feature_samples = feature_samples,
      universe = uni_dt,
      baseline_adduct = baseline_adduct
    ))
  }
  f_idx_vec <- scanned$f_idx_vec
  a_idx_vec <- scanned$a_idx_vec
  m_vec <- scanned$m_vec
  rm(scanned)

  u_samples <- sort(unique(feature_samples), method = "radix")
  feat_sample_id <- fastmatch::fmatch(feature_samples, u_samples)
  s_id_vec <- feat_sample_id[f_idx_vec]
  rt_vec <- feature_rts[f_idx_vec]

  clustered <- if (use_library_prefilter) {
    .evidence_cluster_library_prefilter(
      f_idx_vec = f_idx_vec,
      a_idx_vec = a_idx_vec,
      m_vec = m_vec,
      s_id_vec = s_id_vec,
      rt_vec = rt_vec,
      exact_masses_sorted = exact_masses_sorted,
      tol_ppm_num = tol_ppm_num,
      tolerance_dalton = tolerance_dalton,
      tolerance_rt = tolerance_rt
    )
  } else {
    .evidence_cluster_mass_fallback(
      f_idx_vec = f_idx_vec,
      a_idx_vec = a_idx_vec,
      m_vec = m_vec,
      s_id_vec = s_id_vec,
      rt_vec = rt_vec,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton,
      tolerance_rt = tolerance_rt
    )
  }
  rm(f_idx_vec, a_idx_vec, m_vec, s_id_vec, rt_vec)
  clustered$cid[.evidence_isotopologue_rows(
    clustered = clustered,
    feature_mzs = feature_mzs,
    feature_rts = feature_rts,
    feature_sample_ids = feat_sample_id,
    n_mer_v = n_mer_v,
    z_v = z_v,
    am_v = am_v,
    tolerance_ppm = tol_ppm_num,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = tolerance_rt
  )] <- NA_integer_

  .evidence_finalize_hypotheses(
    clustered = clustered,
    n_feat = n_feat,
    K = K,
    adduct_v = adduct_v,
    core_v = core_v,
    req_core_v = req_core_v,
    tier_v = tier_v,
    n_mer_v = n_mer_v,
    z_v = z_v,
    am_v = am_v,
    niso_v = niso_v,
    baseline_adduct = baseline_adduct,
    feature_samples = feature_samples,
    feature_ids = feature_ids,
    feature_mzs = feature_mzs,
    use_library_prefilter = use_library_prefilter
  )
}

.evidence_scan_adducts <- function(
  feature_mzs,
  adduct_v,
  n_mer_v,
  z_v,
  am_v,
  am_pm_v,
  niso_v,
  exact_masses_sorted,
  tol_ppm_num,
  tolerance_dalton,
  min_neutral_mass,
  max_neutral_mass,
  use_library_prefilter,
  baseline_adduct
) {
  K <- length(adduct_v)
  n_feat <- length(feature_mzs)
  t_loop <- Sys.time()
  slope_v <- abs(z_v) / n_mer_v
  offset_v <- (niso_v * ISOTOPE_MASS_SHIFT_DALTONS + am_v) / n_mer_v + am_pm_v
  adduct_hits <- lapply(seq_len(K), function(k) {
    implied_m <- feature_mzs * slope_v[[k]] - offset_v[[k]]
    ok <- which(
      is.finite(implied_m) &
        implied_m >= min_neutral_mass &
        implied_m <= max_neutral_mass
    )
    if (length(ok) > 0L && use_library_prefilter) {
      hit <- .has_library_match_within_tolerance(
        masses = implied_m[ok],
        exact_masses_sorted = exact_masses_sorted,
        tolerance_ppm = tol_ppm_num,
        tolerance_dalton = tolerance_dalton
      )
      ok <- ok[hit]
    }
    list(f_idx = ok, m_val = implied_m[ok])
  })
  hit_lens <- vapply(adduct_hits, function(x) length(x$f_idx), integer(1L))
  total_hits <- sum(hit_lens)
  log_debug(
    "Evidence pass: %d adducts in %.2fs (%d kept hypotheses)",
    K,
    as.numeric(Sys.time() - t_loop, units = "secs"),
    total_hits
  )
  if (total_hits == 0L) {
    return(list(empty = TRUE))
  }

  f_idx_vec <- unlist(lapply(adduct_hits, `[[`, "f_idx"), use.names = FALSE)
  a_idx_vec <- rep.int(seq_len(K), hit_lens)
  m_vec <- unlist(lapply(adduct_hits, `[[`, "m_val"), use.names = FALSE)
  log_info(
    "Evidence engine candidate materialization: %d rows",
    length(f_idx_vec)
  )

  baseline_idx <- which(adduct_v == baseline_adduct)
  if (length(baseline_idx) == 0L) {
    baseline_idx <- NA_integer_
  }

  if (!is.na(baseline_idx)) {
    b <- baseline_idx[1L]
    have_b <- logical(n_feat)
    have_b[f_idx_vec[a_idx_vec == b]] <- TRUE
    missing_feats <- which(!have_b)
    if (length(missing_feats) > 0L) {
      iso_shift_b <- niso_v[b] * ISOTOPE_MASS_SHIFT_DALTONS
      implied_b <- (abs(z_v[b]) *
        feature_mzs[missing_feats] -
        iso_shift_b -
        am_v[b]) /
        n_mer_v[b]
      ok_b <- is.finite(implied_b) & implied_b > 0
      if (any(ok_b)) {
        f_idx_vec <- c(f_idx_vec, as.integer(missing_feats[ok_b]))
        a_idx_vec <- c(a_idx_vec, rep.int(b, sum(ok_b)))
        m_vec <- c(m_vec, implied_b[ok_b])
      }
    }
  }

  list(
    empty = FALSE,
    f_idx_vec = f_idx_vec,
    a_idx_vec = a_idx_vec,
    m_vec = m_vec
  )
}

#' Shared RT clustering over mass-clustered evidence hypotheses
#' @noRd
.evidence_cluster_by_rt <- function(
  f_idx_vec,
  a_idx_vec,
  m_vec,
  ppm_err,
  s_id_vec,
  rt_vec,
  m_v,
  m_cl,
  tolerance_rt,
  allow_na_mass_cluster,
  log_label
) {
  t_rt <- Sys.time()
  ord_rt <- order(s_id_vec, m_cl, rt_vec, method = "radix")
  f_idx_vec <- f_idx_vec[ord_rt]
  a_idx_vec <- a_idx_vec[ord_rt]
  m_vec <- m_vec[ord_rt]
  ppm_err <- ppm_err[ord_rt]
  s_id_vec <- s_id_vec[ord_rt]
  m_v <- m_v[ord_rt]
  m_cl_v <- m_cl[ord_rt]
  rt_vec <- rt_vec[ord_rt]

  n_h <- length(f_idx_vec)
  same_sm <- if (n_h > 1L) {
    same_m <- if (allow_na_mass_cluster) {
      (is.na(m_cl_v[-1L]) & is.na(m_cl_v[-n_h])) |
        (!is.na(m_cl_v[-1L]) &
          !is.na(m_cl_v[-n_h]) &
          m_cl_v[-1L] == m_cl_v[-n_h])
    } else {
      m_cl_v[-1L] == m_cl_v[-n_h]
    }
    c(FALSE, s_id_vec[-1L] == s_id_vec[-n_h] & same_m)
  } else {
    FALSE
  }
  prev_rt <- if (n_h > 1L) c(NA_real_, rt_vec[-n_h]) else NA_real_
  step_rt <- !same_sm |
    is.na(prev_rt) |
    is.na(rt_vec) |
    (rt_vec - prev_rt) > tolerance_rt
  if (allow_na_mass_cluster) {
    step_rt <- step_rt | is.na(m_cl_v)
  }
  step_rt <- .split_transitive_rt_runs(step_rt, rt_vec, tolerance_rt)
  cs_step <- cumsum(step_rt)
  grp_base <- cummax(ifelse(!same_sm, cs_step, 0L))
  rt_cl <- cs_step - grp_base + 1L
  if (allow_na_mass_cluster) {
    valid_cl <- !is.na(m_cl_v)
    n_clusters <- sum(step_rt & valid_cl)
    cid <- ifelse(valid_cl, cumsum(step_rt & valid_cl), NA_integer_)
  } else {
    n_clusters <- cs_step[n_h]
    cid <- cs_step
  }
  log_debug(
    "%s: %d evidence clusters in %.2fs",
    log_label,
    n_clusters,
    as.numeric(Sys.time() - t_rt, units = "secs")
  )
  list(
    f_idx_vec = f_idx_vec,
    a_idx_vec = a_idx_vec,
    m_vec = m_vec,
    ppm_err = ppm_err,
    rt_vec = rt_vec,
    m_v = m_v,
    m_cl_v = m_cl_v,
    rt_cl = rt_cl,
    n_clusters = n_clusters,
    cid = cid
  )
}

.evidence_cluster_library_prefilter <- function(
  f_idx_vec,
  a_idx_vec,
  m_vec,
  s_id_vec,
  rt_vec,
  exact_masses_sorted,
  tol_ppm_num,
  tolerance_dalton,
  tolerance_rt
) {
  t_mc <- Sys.time()
  idx_em <- findInterval(m_vec, exact_masses_sorted, all.inside = FALSE)
  L_em <- length(exact_masses_sorted)
  lo_idx <- pmax.int(1L, idx_em)
  hi_idx <- pmin.int(L_em, idx_em + 1L)
  lo_em <- exact_masses_sorted[lo_idx]
  hi_em <- exact_masses_sorted[hi_idx]
  d_lo <- abs(m_vec - lo_em)
  d_hi <- abs(m_vec - hi_em)
  use_lo <- d_lo <= d_hi
  d_min <- pmin.int(d_lo, d_hi)
  ref_em <- hi_em
  ref_em[use_lo] <- lo_em[use_lo]
  ppm_err <- d_min / pmax.int(ref_em, 1e-9) * 1e6
  da_ok <- if (!is.null(tolerance_dalton) && is.finite(tolerance_dalton)) {
    d_min <= tolerance_dalton
  } else {
    rep.int(FALSE, length(d_min))
  }
  m_idx <- hi_idx
  m_idx[use_lo] <- lo_idx[use_lo]
  m_idx[ppm_err > tol_ppm_num & !da_ok] <- NA_integer_
  # Hypotheses support each other when their implied masses agree, not when
  # they merely match library masses that lie close to one another
  m_cl <- rep.int(NA_integer_, length(m_vec))
  anchored <- which(!is.na(m_idx))
  anchored <- anchored[order(m_vec[anchored], method = "radix")]
  m_cl[anchored] <- .ppm_cluster_sorted(
    m_vec[anchored],
    tol_ppm_num,
    tolerance_dalton = tolerance_dalton
  )
  log_debug(
    "Exact-mass anchoring: %d matched targets in %.2fs",
    length(unique(m_idx[!is.na(m_idx)])),
    as.numeric(Sys.time() - t_mc, units = "secs")
  )

  .evidence_cluster_by_rt(
    f_idx_vec = f_idx_vec,
    a_idx_vec = a_idx_vec,
    m_vec = m_vec,
    ppm_err = ppm_err,
    s_id_vec = s_id_vec,
    rt_vec = rt_vec,
    m_v = m_idx,
    m_cl = m_cl,
    tolerance_rt = tolerance_rt,
    allow_na_mass_cluster = TRUE,
    log_label = "RT clustering on exact-mass anchors"
  )
}

.evidence_cluster_mass_fallback <- function(
  f_idx_vec,
  a_idx_vec,
  m_vec,
  s_id_vec,
  rt_vec,
  tolerance_ppm,
  tolerance_dalton,
  tolerance_rt
) {
  t_mc <- Sys.time()
  ppm_err <- rep(NA_real_, length(f_idx_vec))
  ord_m <- order(m_vec, method = "radix")
  f_idx_vec <- f_idx_vec[ord_m]
  a_idx_vec <- a_idx_vec[ord_m]
  m_vec <- m_vec[ord_m]
  ppm_err <- ppm_err[ord_m]
  s_id_vec <- s_id_vec[ord_m]
  rt_vec <- rt_vec[ord_m]

  mc_v <- .ppm_cluster_sorted(
    m_vec,
    tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  )
  log_debug(
    "Mass clustering: %d clusters in %.2fs",
    mc_v[length(mc_v)],
    as.numeric(Sys.time() - t_mc, units = "secs")
  )

  .evidence_cluster_by_rt(
    f_idx_vec = f_idx_vec,
    a_idx_vec = a_idx_vec,
    m_vec = m_vec,
    ppm_err = ppm_err,
    s_id_vec = s_id_vec,
    rt_vec = rt_vec,
    m_v = mc_v,
    m_cl = mc_v,
    tolerance_rt = tolerance_rt,
    allow_na_mass_cluster = FALSE,
    log_label = "RT clustering"
  )
}

#' Hypotheses that read the 13C isotopologue of an ion as another adduct
#'
#' @description Within the mass tolerance, the 13C peak of `[M-H]-` can also be
#'   `[M]-`, and the one of `[M]+` can be `[M+H]+`. It is the isotopologue when
#'   the spacing to a co-eluting lighter peak is closer to 13C than to the
#'   adduct difference, and that peak also agrees with an ion of the cluster.
#'
#' @return Row indices of the hypotheses of the heavier peak
#' @noRd
.evidence_isotopologue_rows <- function(
  clustered,
  feature_mzs,
  feature_rts,
  feature_sample_ids,
  n_mer_v,
  z_v,
  am_v,
  tolerance_ppm,
  tolerance_dalton,
  tolerance_rt
) {
  adducts <- seq_along(am_v)
  pairs <- expand.grid(light = adducts, heavy = adducts)
  pairs <- pairs[
    n_mer_v[pairs$light] == n_mer_v[pairs$heavy] &
      z_v[pairs$light] == z_v[pairs$heavy] &
      round(am_v[pairs$heavy] - am_v[pairs$light]) == 1,
  ]
  clustered <- data.frame(
    row = seq_along(clustered$cid),
    cid = clustered$cid,
    feature = clustered$f_idx_vec,
    adduct = clustered$a_idx_vec,
    mass = clustered$m_vec
  )
  heavy <- merge(
    clustered[!is.na(clustered$cid), ],
    data.frame(adduct = pairs$heavy, light_adduct = pairs$light),
    by = "adduct"
  )
  tolerance <- pmax(tolerance_dalton %||% 0, tolerance_ppm * 1e-6 * heavy$mass)
  z <- abs(z_v[heavy$adduct])
  n_mer <- n_mer_v[heavy$adduct]
  difference <- am_v[heavy$adduct] - am_v[heavy$light_adduct]

  by_mz <- order(feature_mzs, na.last = NA)
  sorted_mzs <- feature_mzs[by_mz]
  widest <- (ISOTOPE_MASS_SHIFT_DALTONS + difference) / 2
  narrowest <- ISOTOPE_MASS_SHIFT_DALTONS - n_mer * tolerance
  heavy_mzs <- feature_mzs[heavy$feature]
  below <- findInterval(heavy_mzs - widest / z, sorted_mzs)
  n_light <- findInterval(heavy_mzs - narrowest / z, sorted_mzs) - below
  couples <- heavy[rep.int(seq_along(n_light), n_light), ]
  couples$light <- by_mz[sequence(n_light, from = below + 1L)]
  couples$tolerance <- rep.int(tolerance, n_light)
  couples <- couples[
    feature_sample_ids[couples$light] == feature_sample_ids[couples$feature] &
      abs(feature_rts[couples$light] - feature_rts[couples$feature]) <=
        tolerance_rt,
  ]
  couples$light_mass <- couples$mass +
    (abs(z_v[couples$adduct]) *
      (feature_mzs[couples$light] - feature_mzs[couples$feature]) +
      am_v[couples$adduct] -
      am_v[couples$light_adduct]) /
      n_mer_v[couples$adduct]

  mates <- merge(
    couples[c("row", "cid", "feature", "light_mass", "tolerance")],
    data.frame(
      cid = clustered$cid,
      mate = clustered$feature,
      mate_mass = clustered$mass
    )[clustered$cid %in% couples$cid, ],
    by = "cid"
  )
  unique(mates$row[
    mates$mate != mates$feature &
      abs(mates$mate_mass - mates$light_mass) <= mates$tolerance
  ])
}

.evidence_finalize_hypotheses <- function(
  clustered,
  n_feat,
  K,
  adduct_v,
  core_v,
  req_core_v,
  tier_v,
  n_mer_v,
  z_v,
  am_v,
  niso_v,
  baseline_adduct,
  feature_samples,
  feature_ids,
  feature_mzs,
  use_library_prefilter
) {
  f_idx_vec <- clustered$f_idx_vec
  a_idx_vec <- clustered$a_idx_vec
  m_vec <- clustered$m_vec
  ppm_err <- clustered$ppm_err
  rt_vec <- clustered$rt_vec
  m_v <- clustered$m_v
  m_cl_v <- clustered$m_cl_v
  rt_cl <- clustered$rt_cl
  n_clusters <- clustered$n_clusters
  cid <- clustered$cid

  t_score <- Sys.time()
  n_h <- length(f_idx_vec)
  valid_idx <- which(!is.na(cid))
  c_v <- cid[valid_idx]
  f_v <- f_idx_vec[valid_idx]
  a_v <- a_idx_vec[valid_idx]

  cf_key <- as.double(c_v - 1L) * (n_feat + 1) + f_v
  n_feat_lut <- tabulate(c_v[!duplicated(cf_key)], nbins = n_clusters)

  has_core_lut <- logical(n_clusters)
  has_core_lut[c_v[core_v[a_v]]] <- TRUE

  ca_key <- as.double(c_v - 1L) * (K + 1L) + a_v
  n_add_lut <- tabulate(c_v[!duplicated(ca_key)], nbins = n_clusters)

  n_ev_feat <- rep(1L, n_h)
  n_ev_feat[valid_idx] <- n_feat_lut[c_v]
  cl_has_core <- logical(n_h)
  cl_has_core[valid_idx] <- has_core_lut[c_v]
  cl_n_add <- rep(1L, n_h)
  cl_n_add[valid_idx] <- n_add_lut[c_v]

  ev_count <- as.integer(pmax.int(0L, n_ev_feat - 1L))
  keep_mask <- which(
    adduct_v[a_idx_vec] == baseline_adduct |
      (ev_count >= 1L &
        (!req_core_v[a_idx_vec] | cl_has_core) &
        (tier_v[a_idx_vec] <= 3L | cl_n_add >= 2L))
  )

  t_finalize <- Sys.time()
  f_k <- f_idx_vec[keep_mask]
  a_k <- a_idx_vec[keep_mask]
  m_k <- m_vec[keep_mask]
  ppm_k <- ppm_err[keep_mask]
  rt_k <- rt_vec[keep_mask]
  mv_k <- m_v[keep_mask]
  mcl_k <- m_cl_v[keep_mask]
  rtcl_k <- rt_cl[keep_mask]
  nev_k <- as.integer(n_ev_feat[keep_mask])
  evc_k <- ev_count[keep_mask]

  samp_k <- feature_samples[f_k]
  add_k <- adduct_v[a_k]
  is_supported <- evc_k >= 1L | add_k != baseline_adduct

  hyps <- tidytable::tidytable(
    implied_M = m_k,
    nearest_mass_error_ppm = ppm_k,
    rt = rt_k,
    sample = samp_k
  )
  if (use_library_prefilter) {
    ev_cl <- rep(NA_character_, length(f_k))
    ok_mv <- !is.na(mcl_k)
    if (any(ok_mv)) {
      ev_cl[ok_mv] <- paste(
        samp_k[ok_mv],
        mcl_k[ok_mv],
        rtcl_k[ok_mv],
        sep = "|"
      )
    }
    hyps$matched_exact_mass_idx <- mv_k
  } else {
    ev_cl <- paste(samp_k, mv_k, rtcl_k, sep = "|")
    hyps$mass_cluster <- mv_k
  }
  data.table::set(
    hyps,
    j = c(
      "rt_cluster",
      "n_evidence_features",
      "evidence_count",
      "evidence_cluster",
      "feature_id",
      "mz",
      "adduct",
      "n_mer",
      "z",
      "adduct_mass",
      "n_iso",
      "adduct_tier",
      "candidate_adduct_origin",
      "source",
      "evidence_score"
    ),
    value = list(
      rtcl_k,
      nev_k,
      evc_k,
      ev_cl,
      feature_ids[f_k],
      feature_mzs[f_k],
      add_k,
      n_mer_v[a_k],
      z_v[a_k],
      am_v[a_k],
      niso_v[a_k],
      tier_v[a_k],
      ifelse(is_supported, "supported", "enforced"),
      ifelse(is_supported, "evidence", "baseline"),
      evc_k
    )
  )

  log_debug(
    "Evidence counting: max count %d in %.2fs",
    if (nrow(hyps) > 0L) max(hyps$evidence_count, na.rm = TRUE) else 0L,
    as.numeric(Sys.time() - t_score, units = "secs")
  )
  log_debug(
    "Finalize join: %d rows in %.2fs",
    nrow(hyps),
    as.numeric(Sys.time() - t_finalize, units = "secs")
  )
  log_info(
    "Evidence engine complete: %d rows, %d supported clusters",
    nrow(hyps),
    tidytable::n_distinct(hyps$evidence_cluster)
  )
  tidytable::as_tidytable(hyps)
}

#' Split single-linkage RT runs whose span exceeds tolerance_rt.
#' @keywords internal
.split_transitive_rt_runs <- function(step_rt, rt_vec, tolerance_rt) {
  n_h <- length(step_rt)
  if (n_h > 2L && any(!step_rt[-1L] & !step_rt[-n_h])) {
    seq_h <- seq_len(n_h)
    repeat {
      run_start <- cummax(ifelse(step_rt, seq_h, 0L))
      idx_over <- which(!step_rt & (rt_vec - rt_vec[run_start]) > tolerance_rt)
      if (length(idx_over) == 0L) {
        break
      }
      step_rt[idx_over[!duplicated(run_start[idx_over])]] <- TRUE
    }
  }
  step_rt
}

#' Materialize baseline-only output when no library-supported hypothesis was
#' found so every feature still receives the protonated/deprotonated fallback.
#' @keywords internal
.materialize_baseline_only <- function(
  feature_ids,
  feature_rts,
  feature_mzs,
  feature_samples,
  universe,
  baseline_adduct
) {
  base_row <- universe[adduct == baseline_adduct]
  if (nrow(base_row) == 0L) {
    return(empty_evidence_table())
  }
  base_row <- base_row[1L]
  iso_shift <- base_row$n_iso * ISOTOPE_MASS_SHIFT_DALTONS
  implied <- (abs(base_row$z) *
    feature_mzs -
    iso_shift -
    base_row$adduct_mass) /
    base_row$n_mer
  ok <- is.finite(implied) & implied > 0
  if (!any(ok)) {
    return(empty_evidence_table())
  }
  hyps <- tidytable::tidytable(
    feature_id = feature_ids[ok],
    rt = feature_rts[ok],
    mz = feature_mzs[ok],
    sample = feature_samples[ok],
    adduct = baseline_adduct,
    n_mer = base_row$n_mer,
    z = base_row$z,
    adduct_mass = base_row$adduct_mass,
    n_iso = base_row$n_iso,
    implied_M = implied[ok],
    nearest_mass_error_ppm = NA_real_,
    mass_cluster = NA_integer_,
    rt_cluster = NA_integer_,
    evidence_cluster = NA_character_,
    n_evidence_features = 1L,
    evidence_count = 0L,
    evidence_score = 0L,
    candidate_adduct_origin = "enforced",
    source = "baseline"
  )
  tidytable::as_tidytable(hyps)
}

#' Empty hypothesis table with the canonical schema.
#' @keywords internal
