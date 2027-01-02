#' @include clean_chemo_candidates.R
NULL

#' Complete-linkage (diameter-bounded) 1D clustering on sorted coordinates
#' @keywords internal
.cluster_1d_complete_linkage <- function(
  x_sorted,
  tol,
  group_sorted = NULL
) {
  n_x <- length(x_sorted)
  if (n_x == 0L) {
    return(integer(0L))
  }
  if (n_x == 1L) {
    return(1L)
  }
  # Fast path: if single-linkage clusters already have diameter <= tol,
  # complete-linkage is identical to single-linkage!
  new_sl <- if (is.null(group_sorted)) {
    c(TRUE, (x_sorted[-1L] - x_sorted[-n_x]) > tol)
  } else {
    c(
      TRUE,
      group_sorted[-1L] != group_sorted[-n_x] |
        (x_sorted[-1L] - x_sorted[-n_x]) > tol
    )
  }
  cid_sl <- cumsum(new_sl)
  starts_sl <- which(new_sl)
  cluster_min <- x_sorted[starts_sl][cid_sl]
  if (all((x_sorted - cluster_min) <= tol)) {
    return(cid_sl)
  }
  # General case: split whenever diameter from current cluster start > tol
  starts <- starts_sl[cid_sl]
  repeat {
    exceed <- which((x_sorted - x_sorted[starts]) > tol)
    if (length(exceed) == 0L) {
      break
    }
    first_ex <- exceed[starts[exceed] != c(0L, starts[exceed[-length(exceed)]])]
    new_s <- starts
    new_s[first_ex] <- first_ex
    starts <- cummax(new_s)
  }
  match(starts, unique(starts))
}

#' Compute complete-linkage (diameter-bounded) RT cluster IDs per feature
#' @keywords internal
.compute_feature_rt_clusters <- function(
  fids,
  row_rt,
  rt_tolerance = COELUTION_RT_TOLERANCE_MIN
) {
  n <- length(fids)
  if (n == 0L || !any(is.finite(row_rt))) {
    return(rep.int(NA_integer_, n))
  }
  fin <- which(!is.na(fids) & is.finite(row_rt))
  if (length(fin) == 0L) {
    return(rep.int(NA_integer_, n))
  }
  first_f <- fin[!duplicated(fids[fin])]
  if (length(first_f) < 2L) {
    return(rep.int(NA_integer_, n))
  }
  u_fids <- fids[first_f]
  u_rt <- row_rt[first_f]
  ord <- order(u_rt, u_fids, method = "radix")
  u_fids_s <- u_fids[ord]
  u_rt_s <- u_rt[ord]
  u_cid <- .cluster_1d_complete_linkage(u_rt_s, rt_tolerance)
  if (u_cid[[length(u_rt_s)]] < 2L) {
    return(rep.int(NA_integer_, n))
  }
  u_cid[fastmatch::fmatch(fids, u_fids_s)]
}

#' Compute per-row evidence priority and weight vectors for cross-RT disambiguation
#' @keywords internal
.cross_rt_row_priority_and_weights <- function(df) {
  n <- nrow(df)
  sim <- if ("candidate_score_similarity" %in% names(df)) {
    .parse_numeric_vector(df$candidate_score_similarity)
  } else {
    rep.int(NA_real_, n)
  }
  sim_w <- sim
  sim_w[!is.finite(sim_w) | sim_w < 0] <- 0

  has_ms2 <- .has_ms2_evidence(df, sim_vec = sim)
  qual_spec <- if ("candidate_score_similarity" %in% names(df)) {
    qs <- !is.na(sim) & sim >= DEFAULT_HE_SCORE_SPECTRAL_MIN
    if ("candidate_count_similarity_peaks_matched" %in% names(df)) {
      pks <- .parse_numeric_vector(df$candidate_count_similarity_peaks_matched)
      qs <- qs & (is.na(pks) | pks >= DEFAULT_HE_SCORE_MIN_PEAKS)
    }
    qs
  } else {
    has_ms2 &
      if ("candidate_score_pseudo_initial" %in% names(df)) {
        .parse_numeric_vector(df$candidate_score_pseudo_initial) >=
          DEFAULT_HE_SCORE_SPECTRAL_MIN
      } else {
        rep.int(FALSE, n)
      }
  }
  qual_sir <- if ("candidate_score_sirius_confidence" %in% names(df)) {
    sir_c <- .parse_numeric_vector(df$candidate_score_sirius_confidence)
    !is.na(sir_c) & sir_c >= DEFAULT_HE_SCORE_SIRIUS_MIN
  } else if ("candidate_score_sirius_csi" %in% names(df)) {
    sir_csi <- .parse_numeric_vector(df$candidate_score_sirius_csi)
    !is.na(sir_csi) & is.finite(sir_csi)
  } else {
    rep.int(FALSE, n)
  }
  qual_spec[is.na(qual_spec)] <- FALSE
  qual_sir[is.na(qual_sir)] <- FALSE
  row_tier <- rep.int(1L, n)
  row_tier[has_ms2] <- 2L
  row_tier[has_ms2 & (qual_spec | qual_sir)] <- 3L

  swc <- if ("score_weighted_chemo" %in% names(df)) {
    .parse_numeric_vector(df$score_weighted_chemo)
  } else {
    rep.int(0, n)
  }
  swc_sort <- swc
  swc_sort[!is.finite(swc_sort)] <- -Inf
  swc_w <- swc
  swc_w[!is.finite(swc_w)] <- 0

  spi <- if ("candidate_score_pseudo_initial" %in% names(df)) {
    .parse_numeric_vector(df$candidate_score_pseudo_initial)
  } else {
    rep.int(0, n)
  }
  spi_sort <- spi
  spi_sort[!is.finite(spi_sort)] <- -Inf
  spi_w <- spi
  spi_w[!is.finite(spi_w)] <- 0

  err_rt <- if ("candidate_structure_error_rt" %in% names(df)) {
    abs(.parse_numeric_vector(df$candidate_structure_error_rt))
  } else {
    rep.int(Inf, n)
  }
  err_rt[!is.finite(err_rt)] <- Inf
  q_rt <- ifelse(is.finite(err_rt), 1 / (1 + err_rt), 0)

  err_mz <- if ("candidate_structure_error_mz" %in% names(df)) {
    abs(.parse_numeric_vector(df$candidate_structure_error_mz))
  } else {
    rep.int(Inf, n)
  }
  err_mz[!is.finite(err_mz)] <- Inf
  # In mDa: in Da, the differences between peaks are below the solver tolerance
  q_mz <- ifelse(is.finite(err_mz), 1 / (1 + 1000 * err_mz), 0)

  fids <- as.character(df$feature_id)
  iks <- if ("candidate_structure_inchikey_connectivity_layer" %in% names(df)) {
    as.character(df$candidate_structure_inchikey_connectivity_layer)
  } else {
    rep.int("", n)
  }
  adds <- if ("candidate_adduct" %in% names(df)) {
    as.character(df$candidate_adduct)
  } else {
    rep.int("", n)
  }

  ord <- order(
    -row_tier,
    -swc_sort,
    -sim_w,
    -spi_sort,
    err_rt,
    err_mz,
    fids,
    iks,
    adds,
    na.last = TRUE,
    method = "radix"
  )
  prio_rank <- integer(n)
  prio_rank[ord] <- seq_len(n)

  # Multiply RT/m/z quality by (1 + s_quad) so that when two peaks share the
  # same two isomer scores (s_A > s_B), the peak with smaller RT/m/z error
  # gets the higher-scoring isomer instead of the two errors canceling out.
  # Use convex quadratic score weights without an arbitrary cardinality offset
  # so a weak candidate is never forced onto a strong feature just to match
  # another cluster; evidence tiers are enforced lexicographically in the solver.
  s_eff <- pmax(swc_w, 0) + 1e-2 * sim_w + 1e-4 * spi_w
  s_quad <- s_eff * s_eff
  weights <- 1e-9 +
    s_quad +
    (1 + s_quad) * (1e-5 * q_rt + 1e-6 * q_mz)

  # Ensure a feature's rank_final == 1 candidate (including anchors promoted by
  # enforce_cluster_entity_consensus) is never out-weighted by its own
  # rank_final > 1 candidate of the same evidence tier unless displaced by
  # another RT cluster.
  if ("rank_final" %in% names(df)) {
    rk <- as.integer(df$rank_final)
    r1_idx <- which(!is.na(rk) & rk == 1L)
    other_idx <- which(!is.na(rk) & rk > 1L)
    if (length(r1_idx) > 0L && length(other_idx) > 0L) {
      ft_key <- paste(fids, row_tier, sep = "\r")
      u_f <- unique(ft_key[r1_idx])
      r1_f <- fastmatch::fmatch(ft_key[r1_idx], u_f)
      ot_f <- fastmatch::fmatch(ft_key[other_idx], u_f)
      keep_ot <- which(!is.na(ot_f))
      if (length(keep_ot) > 0L) {
        ot_idx_k <- other_idx[keep_ot]
        ot_f_k <- ot_f[keep_ot]
        ord_r1 <- order(r1_f, -weights[r1_idx], method = "radix")
        u_r1_f <- !duplicated(r1_f[ord_r1])
        max_r1_w <- rep.int(-Inf, length(u_f))
        max_r1_w[r1_f[ord_r1][u_r1_f]] <- weights[r1_idx[ord_r1][u_r1_f]]

        ex <- which(weights[ot_idx_k] >= max_r1_w[ot_f_k])
        if (length(ex) > 0L) {
          ot_idx_e <- ot_idx_k[ex]
          ot_f_e <- ot_f_k[ex]
          ord_ot <- order(ot_f_e, -weights[ot_idx_e], method = "radix")
          u_ot_f <- !duplicated(ot_f_e[ord_ot])
          need_f <- ot_f_e[ord_ot][u_ot_f]
          boost_delta <- (weights[ot_idx_e[ord_ot][u_ot_f]] -
            max_r1_w[need_f]) +
            1e-4
          m_bf <- fastmatch::fmatch(r1_f, need_f)
          in_b <- which(!is.na(m_bf))
          weights[r1_idx[in_b]] <- weights[r1_idx[in_b]] +
            boost_delta[m_bf[in_b]]
        }
      }
    }
  }

  list(prio_rank = prio_rank, weights = weights, tiers = row_tier)
}

#' Compute globally optimal RT-cluster to InChIKey assignment for conflicting clusters
#' @keywords internal
.solve_optimal_rt_cluster_assignment <- function(
  fids,
  rt_cid,
  iks,
  valid_ik,
  col_rk,
  row_prio_rank,
  row_weights,
  row_rt = NULL,
  rt_tolerance = COELUTION_RT_TOLERANCE_MIN,
  row_tiers = NULL
) {
  base_rt_cid <- rt_cid
  r1_rows <- which(col_rk == 1L & valid_ik & !is.na(base_rt_cid))
  if (length(r1_rows) < 2L) {
    return(NULL)
  }
  r1_iks <- iks[r1_rows]
  if (anyDuplicated(r1_iks) == 0L) {
    return(NULL)
  }

  r1_cids <- base_rt_cid[r1_rows]
  r1_fids <- fids[r1_rows]
  has_row_rt <- !is.null(row_rt) && any(is.finite(row_rt[r1_rows]))
  r1_rts <- if (has_row_rt) row_rt[r1_rows] else NULL
  conflict_iks <- .find_cross_rt_conflict_iks(
    r1_iks = r1_iks,
    r1_cids = r1_cids,
    r1_rts = r1_rts,
    has_row_rt = has_row_rt,
    rt_tolerance = rt_tolerance
  )
  if (length(conflict_iks) == 0L) {
    return(NULL)
  }

  active_fids <- sort(unique(r1_fids[
    fastmatch::fmatch(r1_iks, conflict_iks, nomatch = 0L) > 0L
  ]))
  valid_rows <- which(valid_ik & !is.na(base_rt_cid) & col_rk <= 8L)
  max_iter <- 3L
  repeat {
    closure <- .expand_cross_rt_conflict_closure(
      active_fids = active_fids,
      valid_rows = valid_rows,
      fids = fids,
      iks = iks,
      base_rt_cid = base_rt_cid,
      col_rk = col_rk,
      row_prio_rank = row_prio_rank,
      row_weights = row_weights,
      row_rt = row_rt,
      has_row_rt = has_row_rt,
      rt_tolerance = rt_tolerance,
      r1_iks = r1_iks,
      r1_fids = r1_fids,
      r1_cids = r1_cids,
      r1_rts = r1_rts,
      row_tiers = row_tiers,
      max_iter = max_iter
    )
    opt <- .solve_cross_rt_closure(
      closure = closure,
      base_rt_cid = base_rt_cid,
      fids = fids,
      iks = iks,
      col_rk = col_rk,
      row_prio_rank = row_prio_rank,
      row_weights = row_weights,
      row_tiers = row_tiers
    )

    # A structure may have been assigned that a feature outside the closure
    # ranks first: that feature competes for it too
    m_opt <- fastmatch::fmatch(r1_iks, opt$act_iks[opt$opt_ik_id])
    m_holder <- fastmatch::fmatch(opt$opt_holder_fid[m_opt], r1_fids)
    apart <- if (has_row_rt) {
      abs(r1_rts - r1_rts[m_holder]) > rt_tolerance + 1e-12
    } else {
      r1_cids != r1_cids[m_holder]
    }
    left_out <- setdiff(r1_fids[which(apart)], opt$active_fids)
    if (length(left_out) == 0L) {
      return(opt)
    }
    active_fids <- sort(c(opt$active_fids, left_out))
    max_iter <- 1L
  }
}

#' Assign InChIKeys to the RT clusters of a conflict closure
#' @noRd
.solve_cross_rt_closure <- function(
  closure,
  base_rt_cid,
  fids,
  iks,
  col_rk,
  row_prio_rank,
  row_weights,
  row_tiers
) {
  active_fids <- closure$active_fids
  u_orig_cid <- closure$cid_base_map
  max_cid <- max(base_rt_cid, na.rm = TRUE)
  dup_mask <- duplicated(u_orig_cid)
  u_orig_cid[dup_mask] <- max_cid + seq_len(sum(dup_mask))
  af_new_cid <- u_orig_cid[closure$af_local_cid]
  rt_cid <- af_new_cid[fastmatch::fmatch(fids, active_fids)]

  kept_keys <- closure$cid_ik_key[closure$u_cid_ik][closure$keep_u]
  act_rows <- closure$v_rows_s[
    !is.na(fastmatch::fmatch(closure$cid_ik_key, kept_keys))
  ]
  act_iks <- sort(unique(iks[act_rows]))
  ik_pos <- fastmatch::fmatch(iks[act_rows], act_iks)
  act_local_cid <- closure$af_local_cid[fastmatch::fmatch(
    fids[act_rows],
    active_fids
  )]
  comp_id <- max(closure$comp_cid)

  active_cids <- sort(unique(u_orig_cid))
  rows_by_comp <- split(
    seq_along(act_rows),
    factor(closure$comp_cid[act_local_cid], levels = seq_len(comp_id))
  )

  comp_sols <- lapply(seq_len(comp_id), function(cc) {
    .solve_cross_rt_component(
      c_idx = rows_by_comp[[cc]],
      act_rows = act_rows,
      rt_cid = rt_cid,
      active_cids = active_cids,
      ik_pos = ik_pos,
      fids = fids,
      row_weights = row_weights,
      row_prio_rank = row_prio_rank,
      col_rk = col_rk,
      row_tiers = row_tiers
    )
  })

  list(
    rt_cid = rt_cid,
    active_cids = active_cids,
    active_fids = active_fids,
    act_iks = act_iks,
    opt_cid_pos = unlist(
      lapply(comp_sols, `[[`, "opt_cid_pos"),
      use.names = FALSE
    ),
    opt_ik_id = unlist(
      lapply(comp_sols, `[[`, "opt_ik_id"),
      use.names = FALSE
    ),
    opt_holder_fid = unlist(
      lapply(comp_sols, `[[`, "opt_holder_fid"),
      use.names = FALSE
    )
  )
}

#' @noRd
.find_cross_rt_conflict_iks <- function(
  r1_iks,
  r1_cids,
  r1_rts,
  has_row_rt,
  rt_tolerance
) {
  if (!has_row_rt) {
    u_r1_pair <- !duplicated(paste(r1_iks, r1_cids, sep = "\r"))
    r1_iks_distinct <- r1_iks[u_r1_pair]
    return(sort(unique(r1_iks_distinct[duplicated(r1_iks_distinct)])))
  }
  dup_r1_iks <- unique(r1_iks[duplicated(r1_iks)])
  sub_r1 <- which(r1_iks %in% dup_r1_iks & is.finite(r1_rts))
  s_ik <- r1_iks[sub_r1]
  s_rt <- r1_rts[sub_r1]
  ord_min <- order(s_ik, s_rt, method = "radix")
  ord_max <- order(s_ik, -s_rt, method = "radix")
  u_min <- !duplicated(s_ik[ord_min])
  u_max <- !duplicated(s_ik[ord_max])
  u_iks <- s_ik[ord_min][u_min]
  span_rt <- s_rt[ord_max][u_max] - s_rt[ord_min][u_min]
  sort(u_iks[span_rt > rt_tolerance + 1e-12])
}

#' @noRd
.expand_cross_rt_conflict_closure <- function(
  active_fids,
  valid_rows,
  fids,
  iks,
  base_rt_cid,
  col_rk,
  row_prio_rank,
  row_weights,
  row_rt,
  has_row_rt,
  rt_tolerance,
  r1_iks,
  r1_fids,
  r1_cids,
  r1_rts,
  row_tiers = NULL,
  max_iter = 3L
) {
  v_fids <- fids[valid_rows]
  iter <- 0L
  repeat {
    iter <- iter + 1L
    # active_fids comes from sort(unique()), which drops NA
    af_v_rows <- valid_rows[
      fastmatch::fmatch(v_fids, active_fids, nomatch = 0L) > 0L
    ]
    n_af <- length(active_fids)
    af_pos_v <- fastmatch::fmatch(fids[af_v_rows], active_fids)

    af_r1_rows <- af_v_rows[col_rk[af_v_rows] == 1L]
    af_r1_iks <- sort(unique(iks[af_r1_rows]))
    n_r1_ik <- length(af_r1_iks)
    r1_af_pos <- fastmatch::fmatch(fids[af_r1_rows], active_fids)
    r1_ik_pos <- fastmatch::fmatch(iks[af_r1_rows], af_r1_iks)
    u_r1_edge <- !duplicated(
      as.double(r1_af_pos - 1L) * n_r1_ik + r1_ik_pos
    )
    g_r1 <- igraph::make_graph(
      edges = rbind(r1_af_pos[u_r1_edge], n_af + r1_ik_pos[u_r1_edge]),
      n = n_af + n_r1_ik,
      directed = FALSE
    )
    r1_comp_af <- as.integer(igraph::components(g_r1)$membership[seq_len(n_af)])
    first_v_by_af <- af_v_rows[match(seq_len(n_af), af_pos_v)]
    af_base_cid <- base_rt_cid[first_v_by_af]
    if (has_row_rt) {
      af_rt <- row_rt[first_v_by_af]
      ord_af <- order(r1_comp_af, af_rt, active_fids, method = "radix")
      cid_ord <- .cluster_1d_complete_linkage(
        af_rt[ord_af],
        tol = rt_tolerance,
        group_sorted = r1_comp_af[ord_af]
      )
      af_local_cid <- integer(n_af)
      af_local_cid[ord_af] <- cid_ord
      n_cids <- max(af_local_cid)
    } else {
      af_rt <- NULL
      r1_cid_key <- paste(af_base_cid, r1_comp_af, sep = ":")
      u_r1_cid <- unique(r1_cid_key)
      af_local_cid <- fastmatch::fmatch(r1_cid_key, u_r1_cid)
      n_cids <- length(u_r1_cid)
    }
    # Co-eluting features are ions of one peak when they share a structure
    # ranked first, not when a feature eluting elsewhere has those of both
    cid_r1_key <- as.double(af_local_cid[r1_af_pos] - 1L) * n_r1_ik + r1_ik_pos
    u_cid_r1 <- unique(cid_r1_key)
    af_peak <- igraph::components(igraph::make_graph(
      edges = rbind(r1_af_pos, n_af + fastmatch::fmatch(cid_r1_key, u_cid_r1)),
      n = n_af + length(u_cid_r1),
      directed = FALSE
    ))$membership[seq_len(n_af)]
    af_local_cid <- fastmatch::fmatch(af_peak, unique(af_peak))
    n_cids <- max(af_local_cid)
    v_local_cid <- af_local_cid[af_pos_v]

    ord_v <- if (!is.null(row_tiers)) {
      order(
        v_local_cid,
        -row_tiers[af_v_rows],
        -row_weights[af_v_rows],
        row_prio_rank[af_v_rows],
        method = "radix"
      )
    } else {
      order(
        v_local_cid,
        -row_weights[af_v_rows],
        row_prio_rank[af_v_rows],
        method = "radix"
      )
    }
    v_rows_s <- af_v_rows[ord_v]
    v_cid_s <- v_local_cid[ord_v]
    v_ik_s <- iks[v_rows_s]
    u_v_ik <- unique(v_ik_s)
    v_ik_id <- fastmatch::fmatch(v_ik_s, u_v_ik)
    cid_ik_key <- as.double(v_cid_s - 1L) * length(u_v_ik) + v_ik_id
    u_cid_ik <- !duplicated(cid_ik_key)
    u_cid <- v_cid_s[u_cid_ik]
    u_ik <- v_ik_s[u_cid_ik]
    u_w <- row_weights[v_rows_s[u_cid_ik]]
    n_u <- length(u_cid)
    start_u <- which(c(TRUE, u_cid[-1L] != u_cid[-n_u]))
    pos_in_cid <- seq_len(n_u) -
      rep.int(start_u, diff(c(start_u, n_u + 1L))) +
      1L
    new_w_u <- c(
      TRUE,
      u_cid[-1L] != u_cid[-n_u] | (u_w[-n_u] - u_w[-1L]) > 1e-12
    )
    w_rk_u <- pos_in_cid[cummax(ifelse(new_w_u, seq_len(n_u), 1L))]
    end_u <- c(start_u[-1L] - 1L, n_u)
    max_rk_by_cid <- w_rk_u[end_u]

    all_u_iks <- sort(unique(u_ik))
    m_u_iks <- length(all_u_iks)
    u_ik_id <- fastmatch::fmatch(u_ik, all_u_iks)

    top2_u <- w_rk_u <= 2L
    g_top2 <- igraph::make_graph(
      edges = rbind(u_cid[top2_u], n_cids + u_ik_id[top2_u]),
      n = n_cids + m_u_iks,
      directed = FALSE
    )
    comp_top2 <- as.integer(
      igraph::components(g_top2)$membership[seq_len(n_cids)]
    )
    comp_sz_top2 <- tabulate(comp_top2, nbins = max(comp_top2))
    k_limit <- pmin(max_rk_by_cid, pmax(2L, pmin(6L, comp_sz_top2[comp_top2])))

    # A structure ranked first competes even after many of a better tier
    first_u <- !is.na(fastmatch::fmatch(
      cid_ik_key[u_cid_ik],
      cid_ik_key[col_rk[v_rows_s] == 1L]
    ))
    keep_u <- w_rk_u <= k_limit[u_cid] | first_u
    g_fr <- igraph::make_graph(
      edges = rbind(u_cid[keep_u], n_cids + u_ik_id[keep_u]),
      n = n_cids + m_u_iks,
      directed = FALSE
    )
    comp_cid <- as.integer(
      igraph::components(g_fr)$membership[seq_len(n_cids)]
    )

    cid_base_map <- af_base_cid[match(seq_len(n_cids), af_local_cid)]
    exp_ik <- u_ik[top2_u]
    if (has_row_rt) {
      cid_rt_map <- af_rt[match(seq_len(n_cids), af_local_cid)]
      exp_rt <- cid_rt_map[u_cid[top2_u]]
      ord_exp_min <- order(exp_ik, exp_rt, method = "radix")
      ord_exp_max <- order(exp_ik, -exp_rt, method = "radix")
      u_exp_min <- !duplicated(exp_ik[ord_exp_min])
      u_exp_max <- !duplicated(exp_ik[ord_exp_max])
      exp_iks_u <- exp_ik[ord_exp_min][u_exp_min]
      min_ert <- exp_rt[ord_exp_min][u_exp_min]
      max_ert <- exp_rt[ord_exp_max][u_exp_max]
      r1_m <- fastmatch::fmatch(r1_iks, exp_iks_u)
      has_m <- !is.na(r1_m) & is.finite(r1_rts)
      cross_r1 <- has_m &
        ((r1_rts - min_ert[r1_m]) > rt_tolerance + 1e-12 |
          (max_ert[r1_m] - r1_rts) > rt_tolerance + 1e-12)
    } else {
      exp_base_cid <- cid_base_map[u_cid[top2_u]]
      ord_exp_min <- order(exp_ik, exp_base_cid, method = "radix")
      ord_exp_max <- order(exp_ik, -exp_base_cid, method = "radix")
      u_exp_min <- !duplicated(exp_ik[ord_exp_min])
      u_exp_max <- !duplicated(exp_ik[ord_exp_max])
      exp_iks_u <- exp_ik[ord_exp_min][u_exp_min]
      min_bcid <- exp_base_cid[ord_exp_min][u_exp_min]
      max_bcid <- exp_base_cid[ord_exp_max][u_exp_max]
      r1_m <- fastmatch::fmatch(r1_iks, exp_iks_u)
      has_m <- !is.na(r1_m)
      cross_r1 <- has_m &
        (min_bcid[r1_m] != r1_cids | max_bcid[r1_m] != r1_cids)
    }
    merged_fids <- sort(unique(c(active_fids, r1_fids[cross_r1])))
    if (length(merged_fids) == length(active_fids) || iter >= max_iter) {
      break
    }
    active_fids <- merged_fids
  }

  list(
    active_fids = active_fids,
    af_local_cid = af_local_cid,
    cid_base_map = cid_base_map,
    cid_ik_key = cid_ik_key,
    u_cid_ik = u_cid_ik,
    keep_u = keep_u,
    v_rows_s = v_rows_s,
    comp_cid = comp_cid
  )
}

#' Assign structures to RT clusters, one evidence tier after the other
#' @noRd
.assign_cross_rt_tiers <- function(e_row, e_col, e_w, e_tier, allowed) {
  used_row <- logical(max(e_row))
  used_col <- logical(max(e_col))
  opt_e <- integer(0L)
  for (t_val in sort(unique(e_tier), decreasing = TRUE)) {
    avail <- which(
      allowed & e_tier == t_val & !used_row[e_row] & !used_col[e_col]
    )
    if (length(avail) == 0L) {
      next
    }
    u_r <- sort(unique(e_row[avail]))
    u_c <- sort(unique(e_col[avail]))
    opt_t <- sparse_bipartite_max_weight_wrapper(
      k = length(u_r),
      m = length(u_c),
      row_idx = fastmatch::fmatch(e_row[avail], u_r),
      col_idx = fastmatch::fmatch(e_col[avail], u_c),
      weights = e_w[avail],
      tol = 1e-11
    )
    chosen <- avail[opt_t]
    opt_e <- c(opt_e, chosen)
    used_row[e_row[chosen]] <- TRUE
    used_col[e_col[chosen]] <- TRUE
  }
  opt_e
}

#' @noRd
.solve_cross_rt_component <- function(
  c_idx,
  act_rows,
  rt_cid,
  active_cids,
  ik_pos,
  fids,
  row_weights,
  row_prio_rank,
  col_rk,
  row_tiers = NULL
) {
  c_rows <- act_rows[c_idx]
  sub_cids <- sort(unique(rt_cid[c_rows]))
  sub_ci_global <- fastmatch::fmatch(sub_cids, active_cids)
  sub_js <- sort(unique(ik_pos[c_idx]))
  k_sub <- length(sub_cids)
  sub_cid_pos <- fastmatch::fmatch(rt_cid[c_rows], sub_cids)
  sub_ik_pos <- fastmatch::fmatch(ik_pos[c_idx], sub_js)

  ord_c <- if (!is.null(row_tiers)) {
    order(
      -row_tiers[c_rows],
      -row_weights[c_rows],
      row_prio_rank[c_rows],
      method = "radix"
    )
  } else {
    order(
      -row_weights[c_rows],
      row_prio_rank[c_rows],
      method = "radix"
    )
  }
  c_rows_s <- c_rows[ord_c]
  e_row_all <- sub_cid_pos[ord_c]
  e_col_all <- sub_ik_pos[ord_c]
  cell_idx <- as.double(e_col_all - 1L) * k_sub + e_row_all
  best_keep <- !duplicated(cell_idx)
  e_row <- e_row_all[best_keep]
  e_col <- e_col_all[best_keep]
  best_rows <- c_rows_s[best_keep]
  e_w <- row_weights[best_rows]

  e_tier <- if (is.null(row_tiers)) {
    rep.int(1L, length(best_rows))
  } else {
    row_tiers[best_rows]
  }
  is_first <- !is.na(fastmatch::fmatch(
    cell_idx[best_keep],
    cell_idx[col_rk[c_rows_s] == 1L]
  ))

  allowed <- rep.int(TRUE, length(e_w))
  repeat {
    opt_e <- .assign_cross_rt_tiers(
      e_row = e_row,
      e_col = e_col,
      e_w = e_w,
      e_tier = e_tier,
      allowed = allowed
    )
    # A peak only gives up the structure it ranks first to another peak. Where a
    # candidate of a better tier left that structure to nobody, take it back
    demoted <- is_first & e_row %in% e_row[opt_e[!is_first[opt_e]]]
    open <- setdiff(e_col[demoted], e_col[opt_e])
    if (length(open) == 0L) {
      break
    }
    claims <- which(e_col == open[[1L]] & demoted)
    claims <- claims[e_tier[claims] == max(e_tier[claims])]
    gain <- e_w[claims] - e_w[opt_e[match(e_row[claims], e_row[opt_e])]]
    best <- order(-gain, -e_w[claims])[[1L]]
    holders <- claims[
      abs(gain - gain[[best]]) <= 1e-11 &
        abs(e_w[claims] - e_w[claims[[best]]]) <= 1e-11
    ]
    allowed[e_row %in% e_row[holders] | e_col == open[[1L]]] <- FALSE
    allowed[holders] <- TRUE
  }

  list(
    opt_cid_pos = sub_ci_global[e_row[opt_e]],
    opt_ik_id = sub_js[e_col[opt_e]],
    opt_holder_fid = fids[best_rows[opt_e]]
  )
}

#' Resolve duplicate rank-1 InChIKeys across distinct retention-time clusters
#'
#' @description Ensures two peaks eluting at different retention times
#'   (`> rt_tolerance` min apart) do not keep the same planar structure
#'   (`candidate_structure_inchikey_connectivity_layer`) at `rank_final = 1`.
#'   Stereoisomers share it, so only one of those separated by the column keeps
#'   its structure.
#'
#'   Co-eluting ions within `rt_tolerance` (default `0.05` min, e.g. `[M+H]+`,
#'   `[M+Na]+`, and in-source fragments) are grouped into the same RT cluster
#'   and can share the same top candidate. Co-eluting ions that share none are
#'   different compounds, which each keep a structure. Across RT clusters, TIMA
#'   finds the best assignment of the leading candidates to the competing peaks
#'   (via the Hungarian algorithm). A peak that ranks an assigned structure
#'   first always competes for it. In the other peaks, an assigned structure is
#'   ranked after the remaining candidates, whatever its score. A feature
#'   without any other candidate keeps its rank 1 here, and
#'   `drop_cross_rt_duplicate_final_candidates()` removes it from the filtered
#'   tier. The assignment prioritizes:
#'   1. Evidence tiers strictly tier by tier: quality MS2/SIRIUS matches
#'      over weak MS2 matches over MS1-only matches (lower tiers never displace
#'      higher tiers). A peak still gives up the structure it ranks first only
#'      to another peak, not for a lower-ranked candidate of a higher tier,
#'   2. Higher convex quality-weighted score (`s_eff^2`, combining
#'      `score_weighted_chemo`, spectral similarity, and
#'      `candidate_score_pseudo_initial`, without an arbitrary cardinality
#'      offset),
#'   3. Smaller `|error_rt|` and `|error_mz|` (weighted by candidate score so
#'      the peak with smaller error gets the higher-scoring isomer).
#'
#'   Exact ties are never broken at random:
#'   - Tied runner-up candidates on the losing peak are promoted together to
#'     `rank_final = 1`.
#'   - If two RT clusters have 100% identical scores and errors across all
#'     metrics, all tied optimal candidates are kept at `rank_final = 1`.
#'   - Candidates tied within a peak, such as isomers known by their mass only,
#'     share its rank 1, also when another peak ranks one of them first.
#'
#'   Every promoted candidate receives an `annotation_note` (and `note` in
#'   `mini`):
#'   `"Promoted to rank 1: cross-RT duplicate InChIKey <IK> assigned to feature <id>"`
#'   (or `"tied with feature <id>"` on an exact cross-RT tie).
#'
#' @param df_ranked Ranked candidate table.
#' @param rt_tolerance Maximum RT difference (minutes) for co-eluting features.
#' @return Updated `df_ranked` with cross-RT rank-1 duplicates disambiguated.
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Example 1: Asymmetric isomer scores across two retention times
#' # Feature 1 (RT = 2.0 min) has IK_A (0.90) and IK_B (0.89).
#' # Feature 2 (RT = 8.0 min) has IK_A (0.88) and IK_B (0.20).
#' # Greedy selection would give IK_A to Feature 1 and force Feature 2 onto IK_B
#' # (total score = 1.10). Optimal bipartite matching assigns IK_B (0.89) to
#' # Feature 1 and IK_A (0.88) to Feature 2 (total score = 1.77), and records a
#' # promotion note on Feature 1.
#' df <- tidytable::tidytable(
#'   feature_id = c("1", "1", "2", "2"),
#'   rt = c(2.0, 2.0, 8.0, 8.0),
#'   rank_final = c(1L, 2L, 1L, 2L),
#'   candidate_structure_inchikey_connectivity_layer = c(
#'     "IK_A", "IK_B", "IK_A", "IK_B"
#'   ),
#'   score_weighted_chemo = c(0.90, 0.89, 0.88, 0.20)
#' )
#' resolve_cross_rt_duplicate_candidates(df)
#' }
resolve_cross_rt_duplicate_candidates <- function(
  df_ranked,
  rt_tolerance = COELUTION_RT_TOLERANCE_MIN
) {
  # A candidate that moved up can be the first one of another peak. Two peaks
  # can displace each other in turn, hence the limit.
  for (pass in seq_len(10L)) {
    before <- df_ranked
    df_ranked <- .resolve_cross_rt_once(before, rt_tolerance)
    if (!.cross_rt_promoted_twice(before, df_ranked, rt_tolerance)) {
      break
    }
  }
  df_ranked
}

#' Is a newly first structure also the first one of another peak?
#' @noRd
.cross_rt_promoted_twice <- function(before, after, rt_tolerance) {
  if (identical(before, after)) {
    return(FALSE)
  }
  r1_mask <- function(df) {
    which(
      df$rank_final == 1L &
        !is.na(df$candidate_structure_inchikey_connectivity_layer)
    )
  }
  b_idx <- r1_mask(before)
  a_idx <- r1_mask(after)
  if (length(a_idx) == 0L) {
    return(FALSE)
  }
  a_fid <- as.character(after$feature_id[a_idx])
  a_ik <- after$candidate_structure_inchikey_connectivity_layer[a_idx]
  a_rt <- .parse_numeric_vector((after$rt %||% after$feature_rt)[a_idx])
  b_fid <- as.character(before$feature_id[b_idx])
  b_ik <- before$candidate_structure_inchikey_connectivity_layer[b_idx]

  # Identify rank-1 (fid, ik) pairs newly added in `after` using composite keys
  u_f <- unique(c(a_fid, b_fid))
  u_k <- unique(c(a_ik, b_ik))
  dims_fk <- c(max(1L, length(u_f)), max(1L, length(u_k)))
  a_key <- .make_composite_key(
    fastmatch::fmatch(a_fid, u_f),
    fastmatch::fmatch(a_ik, u_k),
    dims = dims_fk
  )
  b_key <- if (length(b_idx) > 0L) {
    .make_composite_key(
      fastmatch::fmatch(b_fid, u_f),
      fastmatch::fmatch(b_ik, u_k),
      dims = dims_fk
    )
  } else {
    numeric(0L)
  }
  moved_idx <- which(is.na(fastmatch::fmatch(a_key, b_key)))
  if (length(moved_idx) == 0L) {
    return(FALSE)
  }
  moved_iks <- unique(a_ik[moved_idx])
  # O(|P|) RT-span check over rank-1 rows sharing a newly promoted InChIKey
  in_moved <- which(
    !is.na(fastmatch::fmatch(a_ik, moved_iks)) & is.finite(a_rt)
  )
  if (length(in_moved) < 2L) {
    return(FALSE)
  }
  m_ik <- a_ik[in_moved]
  m_rt <- a_rt[in_moved]
  ord_min <- order(m_ik, m_rt, method = "radix")
  ord_max <- order(m_ik, -m_rt, method = "radix")
  u_min <- !duplicated(m_ik[ord_min])
  u_max <- !duplicated(m_ik[ord_max])
  any((m_rt[ord_max][u_max] - m_rt[ord_min][u_min]) > rt_tolerance + 1e-12)
}

#' One pass of the cross-RT resolver
#' @noRd
.resolve_cross_rt_once <- function(df_ranked, rt_tolerance) {
  inp <- .resolve_cross_rt_inputs(df_ranked, rt_tolerance)
  if (is.null(inp)) {
    return(df_ranked)
  }

  opt <- .solve_optimal_rt_cluster_assignment(
    fids = inp$fids,
    rt_cid = inp$rt_cid,
    iks = inp$iks,
    valid_ik = inp$valid_ik,
    col_rk = inp$col_rk,
    row_prio_rank = inp$row_prio_rank,
    row_weights = inp$row_weights,
    row_rt = inp$row_rt,
    rt_tolerance = rt_tolerance,
    row_tiers = inp$row_tiers
  )

  lkp <- .build_cross_rt_lookup(opt)
  act <- .resolve_cross_rt_active_rows(inp = inp, opt = opt, lkp = lkp)
  if (length(act$need_feat) == 0L) {
    return(df_ranked)
  }

  rows_by_fid <- split(seq_along(act$in_act_fid), act$fid_pos_a)
  feat_updates <- lapply(act$need_feat, function(f_idx) {
    .resolve_cross_rt_feature_update(
      loc = rows_by_fid[[f_idx]],
      inp = inp,
      act = act,
      lkp = lkp,
      act_iks = opt$act_iks
    )
  })

  col_rk <- inp$col_rk
  valid_up <- Filter(Negate(is.null), feat_updates)
  if (length(valid_up) == 0L) {
    return(df_ranked)
  }
  all_f_rows_s <- unlist(lapply(valid_up, `[[`, "f_rows_s"), use.names = FALSE)
  all_new_rk <- unlist(lapply(valid_up, `[[`, "new_rk_f"), use.names = FALSE)
  col_rk[all_f_rows_s] <- all_new_rk
  reord_up <- Filter(function(u) isTRUE(u$reordered), valid_up)

  u_fids <- unique(inp$fids)
  fid_id <- fastmatch::fmatch(inp$fids, u_fids)
  final_ord <- order(fid_id, col_rk, inp$row_prio_rank, method = "radix")

  df_out <- .resolve_cross_rt_write_output(
    df_ranked = df_ranked,
    n = inp$n,
    col_rk = col_rk,
    reord_up = reord_up
  )

  log_info(
    "Disambiguated cross-RT duplicate rank-1 candidates across %d feature(s)",
    length(reord_up)
  )

  if (is.unsorted(final_ord)) {
    .reorder_tidytable_in_place(df_out, final_ord)
  } else {
    df_out
  }
}

#' Validate and prepare the per-row inputs of the cross-RT resolver
#'
#' @description Returns `NULL` when `resolve_cross_rt_duplicate_candidates()`
#'   must return its input unchanged (no rows, missing columns, no RT column,
#'   no RT cluster, or fewer than two duplicated rank-1 InChIKeys); otherwise a
#'   list of per-row vectors and the evidence priority and weights.
#'
#' @param df_ranked Ranked candidate table.
#' @param rt_tolerance Maximum RT difference (minutes) for co-eluting features.
#' @return `NULL` or a list (`n`, `fids`, `rt_cid`, `iks`, `valid_ik`,
#'   `col_rk`, `row_rt`, `row_prio_rank`, `row_weights`).
#' @noRd
.resolve_cross_rt_inputs <- function(df_ranked, rt_tolerance) {
  n <- nrow(df_ranked)
  if (n == 0L) {
    return(NULL)
  }
  req_cols <- c(
    "feature_id",
    "rank_final",
    "candidate_structure_inchikey_connectivity_layer"
  )
  if (!all(req_cols %in% names(df_ranked))) {
    return(NULL)
  }
  row_rt <- if ("rt" %in% names(df_ranked)) {
    .parse_numeric_vector(df_ranked$rt)
  } else if ("feature_rt" %in% names(df_ranked)) {
    .parse_numeric_vector(df_ranked$feature_rt)
  } else {
    return(NULL)
  }

  fids <- as.character(df_ranked$feature_id)
  rt_cid <- .compute_feature_rt_clusters(
    fids = fids,
    row_rt = row_rt,
    rt_tolerance = rt_tolerance
  )
  if (all(is.na(rt_cid))) {
    return(NULL)
  }

  iks <- as.character(
    df_ranked$candidate_structure_inchikey_connectivity_layer
  )
  valid_ik <- !is.na(iks) & nzchar(iks)
  col_rk <- as.integer(df_ranked$rank_final)

  r1_check <- which(col_rk == 1L & valid_ik & !is.na(rt_cid))
  if (length(r1_check) < 2L || anyDuplicated(iks[r1_check]) == 0L) {
    return(NULL)
  }
  has_row_rt <- any(is.finite(row_rt[r1_check]))
  if (
    length(
      .find_cross_rt_conflict_iks(
        r1_iks = iks[r1_check],
        r1_cids = rt_cid[r1_check],
        r1_rts = if (has_row_rt) row_rt[r1_check] else NULL,
        has_row_rt = has_row_rt,
        rt_tolerance = rt_tolerance
      )
    ) ==
      0L
  ) {
    return(NULL)
  }

  pw <- .cross_rt_row_priority_and_weights(df_ranked)
  list(
    n = n,
    fids = fids,
    rt_cid = rt_cid,
    iks = iks,
    valid_ik = valid_ik,
    col_rk = col_rk,
    row_rt = row_rt,
    row_prio_rank = pw$prio_rank,
    row_weights = pw$weights,
    row_tiers = pw$tiers
  )
}

#' Locate the rows of features touched by the optimal cross-RT assignment
#'
#' @description Restricts to features holding a valid rank-1 candidate in an
#'   active RT cluster, flags rows whose InChIKey is optimally assigned to
#'   another cluster (`a_taken`) or tied across clusters (`a_tied_r1`), and
#'   lists the features that need re-ranking (`need_feat`).
#'
#' @param inp Output of `.resolve_cross_rt_inputs()`.
#' @param opt Output of `.solve_optimal_rt_cluster_assignment()`.
#' @param lkp Output of `.build_cross_rt_lookup()`.
#' @return A list of row indices and per-row flags of the active features.
#' @noRd
.resolve_cross_rt_active_rows <- function(inp, opt, lkp) {
  fids <- inp$fids
  valid_ik <- inp$valid_ik
  col_rk <- inp$col_rk
  row_cid_pos <- fastmatch::fmatch(opt$rt_cid, opt$active_cids)
  act_fids <- unique(
    fids[col_rk == 1L & valid_ik & !is.na(row_cid_pos)]
  )
  # An empty in_act_fid yields an empty need_feat below, which returns early
  in_act_fid <- which(!is.na(fastmatch::fmatch(fids, act_fids)))

  a_ik_id <- fastmatch::fmatch(inp$iks[in_act_fid], opt$act_iks)
  a_cid_pos <- row_cid_pos[in_act_fid]
  a_valid <- valid_ik[in_act_fid]
  a_assigned <- !is.na(a_ik_id) & lkp$is_assigned_ik[a_ik_id]
  a_key <- as.double(a_cid_pos - 1L) * lkp$m_all + a_ik_id
  a_is_opt <- !is.na(a_key) & !is.na(fastmatch::fmatch(a_key, lkp$opt_edge_key))
  a_taken <- a_valid &
    a_assigned &
    !a_is_opt &
    !.coelutes_with_holder(
      rows = in_act_fid,
      ik_id = a_ik_id,
      inp = inp,
      lkp = lkp
    )
  a_tied_r1 <- a_valid &
    col_rk[in_act_fid] == 1L &
    a_is_opt &
    lkp$is_tied_ik[a_ik_id]

  fid_pos_a <- fastmatch::fmatch(fids[in_act_fid], act_fids)
  list(
    in_act_fid = in_act_fid,
    a_ik_id = a_ik_id,
    a_cid_pos = a_cid_pos,
    a_valid = a_valid,
    a_taken = a_taken,
    fid_pos_a = fid_pos_a,
    need_feat = unique(fid_pos_a[a_taken | a_tied_r1])
  )
}

#' Re-rank the candidates of one feature after cross-RT assignment
#'
#' @description Moves the feature's optimally assigned candidates to tier 0,
#'   candidates taken by another RT cluster to tier 2, and the rest to tier 1,
#'   then ranks them again (1, 1, 3 after ties). Returns `NULL` when nothing
#'   changes, and a promotion note when the rank-1 InChIKeys changed.
#'
#' @param loc Positions (into `act$in_act_fid`) of the feature's rows.
#' @param inp Output of `.resolve_cross_rt_inputs()`.
#' @param act Output of `.resolve_cross_rt_active_rows()`.
#' @param lkp Output of `.build_cross_rt_lookup()`.
#' @param act_iks Active InChIKeys of the optimal assignment.
#' @return `NULL` or a list (`f_rows_s`, `new_rk_f`, `reordered`, `f_rows`,
#'   `r1_promoted`, `note_str`).
#' @noRd
.resolve_cross_rt_feature_update <- function(loc, inp, act, lkp, act_iks) {
  iks <- inp$iks
  col_rk <- inp$col_rk
  row_prio_rank <- inp$row_prio_rank
  a_valid <- act$a_valid
  f_rows <- act$in_act_fid[loc]
  cid_pos <- act$a_cid_pos[loc[[1L]]]
  target_ik_ids <- lkp$target_ik_ids_by_cid[[cid_pos]]

  r1_loc <- loc[col_rk[f_rows] == 1L & a_valid[loc]]
  r1_f <- act$in_act_fid[r1_loc]
  r1_f_ord <- r1_f[order(row_prio_rank[r1_f])]
  orig_iks <- unique(iks[r1_f_ord])
  orig_ik_ids <- fastmatch::fmatch(orig_iks, act_iks)

  in_tgt <- !is.na(orig_ik_ids) &
    !is.na(match(orig_ik_ids, target_ik_ids))
  disp_idx <- which(orig_iks %in% iks[f_rows[act$a_taken[loc]]])
  tied_idx <- which(in_tgt & lkp$is_tied_ik[orig_ik_ids])

  taken_by_other <- act$a_taken[loc]
  f_iks <- iks[f_rows]
  is_target_row <- if (length(disp_idx) > 0L || length(tied_idx) > 0L) {
    f_ik_id <- act$a_ik_id[loc]
    a_valid[loc] &
      !is.na(f_ik_id) &
      !is.na(match(f_ik_id, target_ik_ids)) &
      !taken_by_other
  } else {
    a_valid[loc] & !is.na(match(f_iks, orig_iks)) & !taken_by_other
  }

  if (!any(is_target_row)) {
    # Another ion of the peak holds the assigned structure: the next candidates
    # of this one move up
    left <- a_valid[loc] & !taken_by_other
    if (length(disp_idx) == 0L || !any(left)) {
      return(NULL)
    }
    is_target_row <- left & col_rk[f_rows] == min(col_rk[f_rows][left])
  }

  f_target_iks <- unique(f_iks[is_target_row])
  if (
    length(orig_iks) == length(f_target_iks) &&
      all(orig_iks %in% f_target_iks) &&
      !any(taken_by_other)
  ) {
    return(NULL)
  }

  tier <- data.table::fcase(
    is_target_row  ,
    0L             ,
    taken_by_other ,
    2L             ,
    default = 1L
  )
  ord_f <- order(
    tier,
    col_rk[f_rows],
    row_prio_rank[f_rows],
    method = "radix"
  )
  f_rows_s <- f_rows[ord_f]
  tier_s <- tier[ord_f]
  rk_key_part <- ifelse(tier_s == 0L, 1L, col_rk[f_rows_s])
  new_rk_f <- .compute_cross_rt_new_ranks(tier_s, rk_key_part)

  r1_new <- f_rows_s[new_rk_f == 1L]
  new_top_iks <- unique(iks[r1_new])
  if (
    length(orig_iks) == length(new_top_iks) &&
      all(orig_iks %in% new_top_iks)
  ) {
    return(list(
      f_rows_s = f_rows_s,
      new_rk_f = new_rk_f,
      reordered = FALSE,
      f_rows = integer(0L),
      r1_promoted = integer(0L),
      note_str = NA_character_
    ))
  }

  list(
    f_rows_s = f_rows_s,
    new_rk_f = new_rk_f,
    reordered = TRUE,
    f_rows = f_rows,
    r1_promoted = r1_new[is.na(match(iks[r1_new], orig_iks))],
    note_str = .resolve_cross_rt_promotion_note(
      lkp = lkp,
      orig_iks = orig_iks,
      orig_ik_ids = orig_ik_ids,
      disp_idx = disp_idx,
      cid_pos = cid_pos,
      tied_idx = tied_idx
    )
  )
}

#' Build the promotion note of a feature re-ranked by the cross-RT resolver
#'
#' @description Names the first displaced InChIKey and the feature it was
#'   assigned to, or, when none was displaced, the first tied InChIKey and the
#'   feature it is tied with.
#'
#' @param lkp Output of `.build_cross_rt_lookup()`.
#' @param orig_iks Original rank-1 InChIKeys of the feature.
#' @param orig_ik_ids Their positions in the active InChIKeys.
#' @param disp_idx Positions in `orig_iks` of displaced InChIKeys.
#' @param cid_pos Active RT-cluster position of the feature.
#' @param tied_idx Positions in `orig_iks` of tied InChIKeys.
#' @return A single note string.
#' @noRd
.resolve_cross_rt_promotion_note <- function(
  lkp,
  orig_iks,
  orig_ik_ids,
  disp_idx,
  cid_pos,
  tied_idx
) {
  if (length(disp_idx) > 0L) {
    k_idx <- disp_idx[[1L]]
    holder_fid <- .pick_other_holder_fid(
      lkp = lkp,
      ik_id = orig_ik_ids[[k_idx]],
      cid_pos = cid_pos
    )
    paste0(
      "Promoted to rank 1: cross-RT duplicate InChIKey ",
      orig_iks[[k_idx]],
      " assigned to feature ",
      holder_fid
    )
  } else {
    k_idx <- tied_idx[[1L]]
    tied_fid <- .pick_other_holder_fid(
      lkp = lkp,
      ik_id = orig_ik_ids[[k_idx]],
      cid_pos = cid_pos
    )
    paste0(
      "Promoted to rank 1: cross-RT duplicate InChIKey ",
      orig_iks[[k_idx]],
      " tied with feature ",
      tied_fid
    )
  }
}

#' Write the re-ranked ranks, promotion flags and notes of the cross-RT resolver
#'
#' @description Copies `df_ranked`, adds the
#'   `cluster_consensus_promoted_from_anchor` and `annotation_note` columns
#'   when missing, resets the promotion flag of every re-ranked feature, flags
#'   and annotates the promoted rows, removes the promotion note of rows that are
#'   no longer first, and sets `rank_final` to `col_rk`.
#'
#' @param df_ranked Ranked candidate table.
#' @param n Number of rows of `df_ranked`.
#' @param col_rk New `rank_final` values.
#' @param reord_up Re-ordered feature updates from
#'   `.resolve_cross_rt_feature_update()`.
#' @return A new tidytable (rows not reordered).
#' @noRd
.resolve_cross_rt_write_output <- function(df_ranked, n, col_rk, reord_up) {
  df_out <- tidytable::as_tidytable(as.list(df_ranked))
  if (!"cluster_consensus_promoted_from_anchor" %in% names(df_out)) {
    data.table::set(
      df_out,
      j = "cluster_consensus_promoted_from_anchor",
      value = rep.int(FALSE, n)
    )
  }
  if (!"annotation_note" %in% names(df_out)) {
    data.table::set(
      df_out,
      j = "annotation_note",
      value = rep.int(NA_character_, n)
    )
  }

  col_prom <- as.logical(df_out$cluster_consensus_promoted_from_anchor)
  col_prom[is.na(col_prom)] <- FALSE
  col_note <- as.character(df_out$annotation_note)

  all_reset_rows <- unlist(
    lapply(reord_up, `[[`, "f_rows"),
    use.names = FALSE
  )
  all_prom_rows <- unlist(
    lapply(reord_up, `[[`, "r1_promoted"),
    use.names = FALSE
  )
  prom_lens <- vapply(
    reord_up,
    function(u) length(u$r1_promoted),
    integer(1L)
  )
  prom_notes <- rep.int(
    vapply(reord_up, `[[`, character(1L), "note_str"),
    prom_lens
  )
  col_prom[all_reset_rows] <- FALSE
  col_prom[all_prom_rows] <- TRUE
  col_note[startsWith(col_note, "Promoted to rank 1") & col_rk != 1L] <- NA
  col_note[all_prom_rows] <- prom_notes

  data.table::set(df_out, j = "rank_final", value = col_rk)
  data.table::set(
    df_out,
    j = "cluster_consensus_promoted_from_anchor",
    value = col_prom
  )
  data.table::set(df_out, j = "annotation_note", value = col_note)
  df_out
}

#' @noRd
.build_cross_rt_lookup <- function(opt) {
  k_all <- length(opt$active_cids)
  m_all <- length(opt$act_iks)
  opt_cid_pos <- opt$opt_cid_pos
  opt_ik_id <- opt$opt_ik_id
  opt_holder_fid <- opt$opt_holder_fid

  if (length(opt_ik_id) > 1L) {
    ord_opt <- order(opt_ik_id, opt_cid_pos, method = "radix")
    opt_cid_pos <- opt_cid_pos[ord_opt]
    opt_ik_id <- opt_ik_id[ord_opt]
    opt_holder_fid <- opt_holder_fid[ord_opt]
  }

  ik_opt_cnt <- tabulate(opt_ik_id, nbins = m_all)
  f_cid <- factor(opt_cid_pos, levels = seq_len(k_all))
  f_ik <- factor(opt_ik_id, levels = seq_len(m_all))
  list(
    m_all = m_all,
    is_assigned_ik = ik_opt_cnt > 0L,
    is_tied_ik = ik_opt_cnt > 1L,
    opt_edge_key = as.double(opt_cid_pos - 1L) * m_all + opt_ik_id,
    target_ik_ids_by_cid = split(opt_ik_id, f_cid),
    holders_by_ik = split(opt_holder_fid, f_ik),
    holder_cids_by_ik = split(opt_cid_pos, f_ik)
  )
}

#' Whether features co-elute with one their structure is assigned to
#'
#' @description Such ions of one peak can share it.
#' @noRd
.coelutes_with_holder <- function(rows, ik_id, inp, lkp) {
  out <- logical(length(rows))
  held <- which(!is.na(ik_id) & lkp$is_assigned_ik[ik_id])
  holders <- lkp$holders_by_ik[ik_id[held]]
  row_of <- rep.int(held, lengths(holders))
  holder_cid <- inp$rt_cid[
    fastmatch::fmatch(unlist(holders, use.names = FALSE), inp$fids)
  ]
  out[row_of[inp$rt_cid[rows[row_of]] == holder_cid]] <- TRUE
  out
}

#' @noRd
.pick_other_holder_fid <- function(lkp, ik_id, cid_pos) {
  hs <- lkp$holders_by_ik[[ik_id]]
  hcs <- lkp$holder_cids_by_ik[[ik_id]]
  hs[hcs != cid_pos][[1L]]
}

#' @noRd
.compute_cross_rt_new_ranks <- function(tier_s, rk_key_part) {
  m_f <- length(tier_s)
  if (m_f == 0L) {
    return(integer(0L))
  }
  if (m_f == 1L) {
    return(1L)
  }
  rk_na <- is.na(rk_key_part)
  rk_diff <- (rk_na[-1L] != rk_na[-m_f]) |
    (!rk_na[-1L] & rk_key_part[-1L] != rk_key_part[-m_f])
  new_rk <- c(TRUE, tier_s[-1L] != tier_s[-m_f] | rk_diff)
  cummax(ifelse(new_rk, seq_len(m_f), 1L))
}

#' Drop cross-RT duplicate rank-1 candidates from filtered-tier results
#'
#' @description Applies globally optimal RT-cluster assignment on `df_filtered`
#'   so that when a losing feature at a different retention time had no
#'   alternative candidate in `resolve_cross_rt_duplicate_candidates` (or when
#'   `filter_high_evidence_only` removed its promoted alternative), any
#'   candidate assigned exclusively to another RT cluster is removed from the
#'   losing RT cluster in `df_filtered`. Exact ties are preserved without
#'   randomness. If a remaining candidate in `df_filtered` is promoted to rank 1
#'   as a result, its promotion comment is recorded on `annotation_note`.
#'
#' @param df_filtered Filtered-tier candidate table.
#' @param rt_tolerance Maximum RT difference (minutes) for co-eluting features.
#' @return `df_filtered` with cross-RT duplicate rank-1 candidates removed and
#'   any resulting rank-1 promotions annotated in `annotation_note`.
#' @keywords internal
drop_cross_rt_duplicate_final_candidates <- function(
  df_filtered,
  rt_tolerance = COELUTION_RT_TOLERANCE_MIN
) {
  inp <- .drop_cross_rt_inputs(df_filtered, rt_tolerance)
  if (is.null(inp)) {
    return(df_filtered)
  }
  n <- inp$n

  opt <- .solve_optimal_rt_cluster_assignment(
    fids = inp$fids,
    rt_cid = inp$rt_cid,
    iks = inp$iks,
    valid_ik = inp$valid_ik,
    col_rk = inp$col_rk,
    row_prio_rank = inp$row_prio_rank,
    row_weights = inp$row_weights,
    row_rt = inp$row_rt,
    rt_tolerance = rt_tolerance,
    row_tiers = inp$row_tiers
  )

  lkp <- .build_cross_rt_lookup(opt)

  col_note <- if ("annotation_note" %in% names(df_filtered)) {
    as.character(df_filtered$annotation_note)
  } else {
    rep.int(NA_character_, n)
  }

  kr <- .drop_cross_rt_keep_rows(inp = inp, opt = opt, lkp = lkp)
  keep_row <- kr$keep_row

  drop_updates <- lapply(seq_along(kr$act_fids), function(f_idx) {
    .drop_cross_rt_feature_update(
      f_all = kr$rows_by_fid[[f_idx]],
      inp = inp,
      kr = kr,
      lkp = lkp,
      act_iks = opt$act_iks,
      col_note = col_note
    )
  })

  upd <- .drop_cross_rt_apply_updates(
    drop_updates = drop_updates,
    col_rk = inp$col_rk,
    col_note = col_note
  )
  col_rk <- upd$col_rk
  col_note <- upd$col_note
  added_note <- upd$added_note

  if (all(keep_row) && !added_note) {
    return(df_filtered)
  }

  keep_idx <- which(keep_row)
  out <- tidytable::as_tidytable(lapply(as.list(df_filtered), `[`, keep_idx))
  # Features without duplicate keep the ranks of the full table
  ranked_again <- inp$fids %in%
    inp$fids[!keep_row | col_rk != inp$col_rk]
  col_rk <- ifelse(ranked_again, col_rk, as.integer(df_filtered$rank_final))
  data.table::set(out, j = "rank_final", value = col_rk[keep_idx])
  if (added_note || "annotation_note" %in% names(out)) {
    data.table::set(out, j = "annotation_note", value = col_note[keep_idx])
  }
  if (!all(keep_row)) {
    log_info(
      "Filtered-tier cross-RT duplicate gate removed %d duplicate rank-1 row(s)",
      n - length(keep_idx)
    )
    # A candidate that moved up can be the first one of another peak
    out <- drop_cross_rt_duplicate_final_candidates(out, rt_tolerance)
  }
  out
}

#' Validate and prepare the per-row inputs of the filtered-tier cross-RT gate
#'
#' @description Returns `NULL` when
#'   `drop_cross_rt_duplicate_final_candidates()` must return its input
#'   unchanged (fewer than two rows, missing columns, no RT column, or no RT
#'   cluster); otherwise a list of per-row vectors and the evidence priority
#'   and weights.
#'
#' @param df_filtered Filtered-tier candidate table.
#' @param rt_tolerance Maximum RT difference (minutes) for co-eluting features.
#' @return `NULL` or a list (`n`, `fids`, `rt_cid`, `iks`, `valid_ik`,
#'   `col_rk`, `row_rt`, `row_prio_rank`, `row_weights`).
#' @noRd
.drop_cross_rt_inputs <- function(df_filtered, rt_tolerance) {
  n <- nrow(df_filtered)
  if (n < 2L) {
    return(NULL)
  }
  req_cols <- c(
    "feature_id",
    "rank_final",
    "candidate_structure_inchikey_connectivity_layer"
  )
  if (!all(req_cols %in% names(df_filtered))) {
    return(NULL)
  }
  row_rt <- if ("rt" %in% names(df_filtered)) {
    .parse_numeric_vector(df_filtered$rt)
  } else if ("feature_rt" %in% names(df_filtered)) {
    .parse_numeric_vector(df_filtered$feature_rt)
  } else {
    return(NULL)
  }

  fids <- as.character(df_filtered$feature_id)
  rt_cid <- .compute_feature_rt_clusters(
    fids = fids,
    row_rt = row_rt,
    rt_tolerance = rt_tolerance
  )
  if (all(is.na(rt_cid))) {
    return(NULL)
  }

  iks <- as.character(
    df_filtered$candidate_structure_inchikey_connectivity_layer
  )
  valid_ik <- !is.na(iks) & nzchar(iks)
  fid_id <- fastmatch::fmatch(fids, unique(fids))
  # The high-evidence filter may have removed the first ranks of a feature
  raw_rk <- as.integer(df_filtered$rank_final)
  # Early O(N_r1) exit before frankv/priority scoring when no cross-RT conflict exists
  min_rk_by_f <- rep.int(.Machine$integer.max, max(fid_id))
  ok_rk <- which(!is.na(raw_rk))
  if (length(ok_rk) > 0L) {
    ord_mr <- ok_rk[order(raw_rk[ok_rk], method = "radix")]
    first_mr <- ord_mr[!duplicated(fid_id[ord_mr])]
    min_rk_by_f[fid_id[first_mr]] <- raw_rk[first_mr]
  }
  r1_fast <- which(
    !is.na(raw_rk) &
      raw_rk == min_rk_by_f[fid_id] &
      valid_ik &
      !is.na(rt_cid)
  )
  if (length(r1_fast) < 2L || anyDuplicated(iks[r1_fast]) == 0L) {
    return(NULL)
  }
  has_row_rt <- any(is.finite(row_rt[r1_fast]))
  if (
    length(
      .find_cross_rt_conflict_iks(
        r1_iks = iks[r1_fast],
        r1_cids = rt_cid[r1_fast],
        r1_rts = if (has_row_rt) row_rt[r1_fast] else NULL,
        has_row_rt = has_row_rt,
        rt_tolerance = rt_tolerance
      )
    ) ==
      0L
  ) {
    return(NULL)
  }

  col_rk <- data.table::frankv(
    list(fid_id, raw_rk),
    ties.method = "min"
  ) -
    data.table::frankv(fid_id, ties.method = "min") +
    1L

  pw <- .cross_rt_row_priority_and_weights(df_filtered)
  list(
    n = n,
    fids = fids,
    rt_cid = rt_cid,
    iks = iks,
    valid_ik = valid_ik,
    col_rk = col_rk,
    row_rt = row_rt,
    row_prio_rank = pw$prio_rank,
    row_weights = pw$weights,
    row_tiers = pw$tiers
  )
}

#' Flag the filtered-tier rows to keep after cross-RT assignment
#'
#' @description Drops every valid row whose InChIKey is optimally assigned to
#'   a different RT cluster, and groups the remaining rows of each feature
#'   that keeps at least one row in an active RT cluster.
#'
#' @param inp Output of `.drop_cross_rt_inputs()`.
#' @param opt Output of `.solve_optimal_rt_cluster_assignment()`.
#' @param lkp Output of `.build_cross_rt_lookup()`.
#' @return A list (`cid_pos`, `ik_id`, `keep_row`, `act_fids`, `rows_by_fid`).
#' @noRd
.drop_cross_rt_keep_rows <- function(inp, opt, lkp) {
  fids <- inp$fids
  cid_pos <- fastmatch::fmatch(opt$rt_cid, opt$active_cids)
  ik_id <- fastmatch::fmatch(inp$iks, opt$act_iks)
  row_assigned <- !is.na(ik_id) & lkp$is_assigned_ik[ik_id]
  row_key <- as.double(cid_pos - 1L) * lkp$m_all + ik_id
  row_is_opt <- !is.na(row_key) &
    !is.na(fastmatch::fmatch(row_key, lkp$opt_edge_key))
  keep_row <- !(inp$valid_ik &
    !is.na(opt$rt_cid) &
    row_assigned &
    !row_is_opt &
    !.coelutes_with_holder(
      rows = seq_along(ik_id),
      ik_id = ik_id,
      inp = inp,
      lkp = lkp
    ))

  act_fids <- unique(fids[keep_row & !is.na(cid_pos)])
  in_act_fid <- which(!is.na(fastmatch::fmatch(fids, act_fids)))
  fid_pos_a <- fastmatch::fmatch(fids[in_act_fid], act_fids)
  list(
    cid_pos = cid_pos,
    ik_id = ik_id,
    keep_row = keep_row,
    act_fids = act_fids,
    rows_by_fid = split(in_act_fid, fid_pos_a)
  )
}

#' Re-rank the kept filtered-tier rows of one feature
#'
#' @description Moves the feature's optimally assigned (or original rank-1)
#'   kept candidates to tier 0 and the rest to tier 1, ranks them again,
#'   and prepares a promotion note for newly promoted rank-1 rows without a
#'   note.
#'
#' @param f_all All rows of the feature.
#' @param inp Output of `.drop_cross_rt_inputs()`.
#' @param kr Output of `.drop_cross_rt_keep_rows()`.
#' @param lkp Output of `.build_cross_rt_lookup()`.
#' @param act_iks Active InChIKeys of the optimal assignment.
#' @param col_note Current `annotation_note` values.
#' @return A list (`ord_rem`, `new_rk`, `note_rows`, `note_str`).
#' @noRd
.drop_cross_rt_feature_update <- function(
  f_all,
  inp,
  kr,
  lkp,
  act_iks,
  col_note
) {
  iks <- inp$iks
  valid_ik <- inp$valid_ik
  col_rk <- inp$col_rk
  r1_orig <- f_all[col_rk[f_all] == 1L & valid_ik[f_all]]
  orig_iks <- unique(iks[r1_orig])
  orig_ik_ids <- fastmatch::fmatch(orig_iks, act_iks)

  rem_f <- f_all[kr$keep_row[f_all]]
  c_pos <- kr$cid_pos[rem_f[[1L]]]
  target_ik_ids <- lkp$target_ik_ids_by_cid[[c_pos]]

  in_tgt <- !is.na(orig_ik_ids) &
    !is.na(match(orig_ik_ids, target_ik_ids))
  disp_idx <- which(orig_iks %in% iks[f_all[!kr$keep_row[f_all]]])
  tied_idx <- which(in_tgt & lkp$is_tied_ik[orig_ik_ids])

  is_target_rem <- if (length(disp_idx) > 0L || length(tied_idx) > 0L) {
    rem_ik_ids <- kr$ik_id[rem_f]
    valid_ik[rem_f] &
      !is.na(rem_ik_ids) &
      !is.na(match(rem_ik_ids, target_ik_ids))
  } else {
    valid_ik[rem_f] & !is.na(match(iks[rem_f], orig_iks))
  }
  tier <- ifelse(is_target_rem, 0L, 1L)
  ord_idx <- order(
    tier,
    col_rk[rem_f],
    inp$row_prio_rank[rem_f],
    method = "radix"
  )
  ord_rem <- rem_f[ord_idx]
  tier_s <- tier[ord_idx]
  rk_key_part <- ifelse(tier_s == 0L, 1L, col_rk[ord_rem])
  new_rk <- .compute_cross_rt_new_ranks(tier_s, rk_key_part)

  r1_new <- ord_rem[new_rk == 1L]
  new_top_iks <- unique(iks[r1_new])
  note <- list(note_rows = integer(0L), note_str = NA_character_)
  if (
    length(orig_iks) > 0L &&
      !(length(orig_iks) == length(new_top_iks) &&
        all(orig_iks %in% new_top_iks))
  ) {
    note <- .drop_cross_rt_promotion_note(
      lkp = lkp,
      col_note = col_note,
      r1_promoted = r1_new[is.na(match(iks[r1_new], orig_iks))],
      orig_iks = orig_iks,
      orig_ik_ids = orig_ik_ids,
      disp_idx = disp_idx,
      tied_idx = tied_idx,
      c_pos = c_pos
    )
  }
  list(
    ord_rem = ord_rem,
    new_rk = new_rk,
    note_rows = note$note_rows,
    note_str = note$note_str
  )
}

#' Build the promotion note of a feature re-ranked by the filtered-tier gate
#'
#' @description Only promoted rows without an existing (non-blank) note get a
#'   note. A displaced InChIKey names the feature it was assigned to; failing
#'   that, a tied InChIKey (with at least one promoted row) names the feature
#'   it is tied with.
#'
#' @param lkp Output of `.build_cross_rt_lookup()`.
#' @param col_note Current `annotation_note` values.
#' @param r1_promoted Rows newly promoted to rank 1.
#' @param orig_iks Original rank-1 InChIKeys of the feature.
#' @param orig_ik_ids Their positions in the active InChIKeys.
#' @param disp_idx Positions in `orig_iks` of displaced InChIKeys.
#' @param tied_idx Positions in `orig_iks` of tied InChIKeys.
#' @param c_pos Active RT-cluster position of the feature.
#' @return A list (`note_rows`, `note_str`).
#' @noRd
.drop_cross_rt_promotion_note <- function(
  lkp,
  col_note,
  r1_promoted,
  orig_iks,
  orig_ik_ids,
  disp_idx,
  tied_idx,
  c_pos
) {
  note_rows <- integer(0L)
  note_str <- NA_character_
  if (length(disp_idx) > 0L) {
    k_idx <- disp_idx[[1L]]
    holder_fid <- .pick_other_holder_fid(
      lkp = lkp,
      ik_id = orig_ik_ids[[k_idx]],
      cid_pos = c_pos
    )
    na_note <- is.na(col_note[r1_promoted]) |
      !nzchar(trimws(col_note[r1_promoted]))
    if (any(na_note)) {
      note_rows <- r1_promoted[na_note]
      note_str <- paste0(
        "Promoted to rank 1: cross-RT duplicate InChIKey ",
        orig_iks[[k_idx]],
        " assigned to feature ",
        holder_fid
      )
    }
  } else if (length(tied_idx) > 0L && length(r1_promoted) > 0L) {
    k_idx <- tied_idx[[1L]]
    tied_fid <- .pick_other_holder_fid(
      lkp = lkp,
      ik_id = orig_ik_ids[[k_idx]],
      cid_pos = c_pos
    )
    na_note <- is.na(col_note[r1_promoted]) |
      !nzchar(trimws(col_note[r1_promoted]))
    if (any(na_note)) {
      note_rows <- r1_promoted[na_note]
      note_str <- paste0(
        "Promoted to rank 1: cross-RT duplicate InChIKey ",
        orig_iks[[k_idx]],
        " tied with feature ",
        tied_fid
      )
    }
  }
  list(note_rows = note_rows, note_str = note_str)
}

#' Apply the per-feature re-ranks and notes of the filtered-tier gate
#'
#' @param drop_updates Per-feature updates from
#'   `.drop_cross_rt_feature_update()`.
#' @param col_rk Current `rank_final` values.
#' @param col_note Current `annotation_note` values.
#' @return A list (`col_rk`, `col_note`, `added_note`).
#' @noRd
.drop_cross_rt_apply_updates <- function(drop_updates, col_rk, col_note) {
  added_note <- FALSE
  if (length(drop_updates) > 0L) {
    all_ord_rem <- unlist(
      lapply(drop_updates, `[[`, "ord_rem"),
      use.names = FALSE
    )
    all_new_rk <- unlist(
      lapply(drop_updates, `[[`, "new_rk"),
      use.names = FALSE
    )
    col_rk[all_ord_rem] <- all_new_rk
    note_up <- Filter(function(u) length(u$note_rows) > 0L, drop_updates)
    if (length(note_up) > 0L) {
      all_note_rows <- unlist(
        lapply(note_up, `[[`, "note_rows"),
        use.names = FALSE
      )
      note_lens <- vapply(
        note_up,
        function(u) length(u$note_rows),
        integer(1L)
      )
      col_note[all_note_rows] <- rep.int(
        vapply(note_up, `[[`, character(1L), "note_str"),
        note_lens
      )
      added_note <- TRUE
    }
  }
  list(col_rk = col_rk, col_note = col_note, added_note = added_note)
}
