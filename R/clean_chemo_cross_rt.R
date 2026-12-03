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
  u_fids_s <- u_rt_s <- NULL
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
  q_mz <- ifelse(is.finite(err_mz), 1 / (1 + err_mz), 0)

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
    -as.integer(has_ms2),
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

  # Multiply RT/m/z quality by (1 + s_eff) so that when two peaks share the
  # same two isomer scores (s_A > s_B), the peak with smaller RT/m/z error
  # gets the higher-scoring isomer instead of the two errors canceling out.
  s_eff <- swc_w + 1e-2 * sim_w + 1e-4 * spi_w
  weights <- 100 +
    10 * as.double(has_ms2) +
    s_eff +
    (1 + s_eff) * (1e-5 * q_rt + 1e-6 * q_mz)

  # Ensure a feature's rank_final == 1 candidate (including anchors promoted by
  # enforce_cluster_entity_consensus) is never out-weighted by its own
  # rank_final > 1 candidate unless displaced by another RT cluster.
  if ("rank_final" %in% names(df)) {
    rk <- as.integer(df$rank_final)
    r1_idx <- which(!is.na(rk) & rk == 1L)
    other_idx <- which(!is.na(rk) & rk > 1L)
    if (length(r1_idx) > 0L && length(other_idx) > 0L) {
      u_f <- unique(fids[r1_idx])
      r1_f <- fastmatch::fmatch(fids[r1_idx], u_f)
      ot_f <- fastmatch::fmatch(fids[other_idx], u_f)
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

  list(prio_rank = prio_rank, weights = weights)
}

#' Solve exact maximum-weight bipartite assignment via Hungarian shortest augmenting paths
#'
#' @param weight_mat Numeric matrix (`K x M`) with `-Inf` for absent edges and
#'   positive weights for valid `(RT_cluster, InChIKey)` edges.
#' @return Integer vector of length `K` with matched column index in `1..M`, or
#'   `NA_integer_` when a row is best left unmatched.
#' @keywords internal
.solve_bipartite_max_weight <- function(weight_mat) {
  k <- nrow(weight_mat)
  m <- ncol(weight_mat)
  if (k == 0L || m == 0L) {
    return(rep.int(NA_integer_, k))
  }
  n_cols <- m + k
  big_cost <- 1e15
  cost <- matrix(big_cost, nrow = k, ncol = n_cols)
  fin <- is.finite(weight_mat)
  cost[, seq_len(m)][fin] <- -weight_mat[fin]
  cost[cbind(seq_len(k), m + seq_len(k))] <- 0

  u <- numeric(k + 1L)
  v <- numeric(n_cols + 1L)
  p <- integer(n_cols + 1L)
  way <- integer(n_cols + 1L)

  i <- 1L
  repeat {
    p[1L] <- i
    j0 <- 1L
    minv <- rep.int(Inf, n_cols + 1L)
    used <- logical(n_cols + 1L)
    repeat {
      used[j0] <- TRUE
      i0 <- p[j0]
      not_used <- which(!used[-1L]) + 1L
      cur <- cost[i0, not_used - 1L] - u[i0 + 1L] - v[not_used]
      imp <- cur < minv[not_used]
      if (any(imp)) {
        imp_j <- not_used[imp]
        minv[imp_j] <- cur[imp]
        way[imp_j] <- j0
      }
      j1 <- not_used[[which.min(minv[not_used])]]
      delta <- minv[[j1]]
      used_idx <- which(used)
      u[p[used_idx] + 1L] <- u[p[used_idx] + 1L] + delta
      v[used_idx] <- v[used_idx] - delta
      minv[not_used] <- minv[not_used] - delta
      j0 <- j1
      if (p[j0] == 0L) {
        break
      }
    }
    repeat {
      j1 <- way[j0]
      p[j0] <- p[j1]
      j0 <- j1
      if (j0 == 1L) {
        break
      }
    }
    if (i == k) {
      break
    }
    i <- i + 1L
  }

  match_col <- rep.int(NA_integer_, k)
  j_real <- seq_len(m)
  r_idx <- p[j_real + 1L]
  valid_m <- r_idx > 0L
  j_v <- j_real[valid_m]
  r_v <- r_idx[valid_m]
  fin_m <- is.finite(weight_mat[cbind(r_v, j_v)])
  match_col[r_v[fin_m]] <- j_v[fin_m]
  rc_mat <- cost[, seq_len(m), drop = FALSE] -
    outer(u[-1L], v[2L:(m + 1L)], "+")
  rc_dummy <- -u[-1L] - v[(m + 2L):(m + k + 1L)]
  attr(match_col, "reduced_cost") <- rc_mat
  attr(match_col, "reduced_cost_dummy") <- rc_dummy
  match_col
}

#' Compute total weight of a bipartite matching vector
#' @keywords internal
.bipartite_matching_weight <- function(w_mat, match_vec) {
  ok <- which(!is.na(match_vec))
  sum(w_mat[cbind(ok, match_vec[ok])])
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
  rt_tolerance = COELUTION_RT_TOLERANCE_MIN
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

  active_fids <- sort(unique(r1_fids[r1_iks %in% conflict_iks]))
  valid_rows <- which(valid_ik & !is.na(base_rt_cid) & col_rk <= 8L)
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
    r1_rts = r1_rts
  )

  active_fids <- closure$active_fids
  u_orig_cid <- closure$cid_base_map
  max_cid <- max(base_rt_cid, na.rm = TRUE)
  dup_mask <- duplicated(u_orig_cid)
  u_orig_cid[dup_mask] <- max_cid + seq_len(sum(dup_mask))
  af_new_cid <- u_orig_cid[closure$af_local_cid]
  rt_cid <- af_new_cid[fastmatch::fmatch(fids, active_fids)]

  kept_keys <- closure$cid_ik_key[closure$u_cid_ik][closure$keep_u]
  act_rows <- closure$v_rows_s[closure$cid_ik_key %in% kept_keys]
  act_iks <- sort(unique(iks[act_rows]))
  m_all <- length(act_iks)
  ik_pos <- fastmatch::fmatch(iks[act_rows], act_iks)
  act_local_cid <- closure$af_local_cid[fastmatch::fmatch(
    fids[act_rows],
    active_fids
  )]
  comp_id <- max(closure$comp_cid)

  active_cids <- sort(unique(u_orig_cid))
  k_all <- length(active_cids)
  target_iks_by_cid <- stats::setNames(
    vector("list", k_all),
    as.character(active_cids)
  )
  optimal_cids_by_ik <- stats::setNames(
    replicate(m_all, integer(0L), simplify = FALSE),
    act_iks
  )
  holder_fids_by_ik <- stats::setNames(
    replicate(m_all, character(0L), simplify = FALSE),
    act_iks
  )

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
      act_iks = act_iks,
      fids = fids,
      row_weights = row_weights,
      row_prio_rank = row_prio_rank
    )
  })

  all_ci_global <- unlist(
    lapply(comp_sols, `[[`, "sub_ci_global"),
    use.names = FALSE
  )
  target_iks_by_cid[all_ci_global] <- unlist(
    lapply(comp_sols, `[[`, "target_iks"),
    recursive = FALSE,
    use.names = FALSE
  )
  all_ik_idx <- unlist(
    lapply(comp_sols, `[[`, "ik_indices"),
    use.names = FALSE
  )
  optimal_cids_by_ik[all_ik_idx] <- unlist(
    lapply(comp_sols, `[[`, "opt_cids"),
    recursive = FALSE,
    use.names = FALSE
  )
  holder_fids_by_ik[all_ik_idx] <- unlist(
    lapply(comp_sols, `[[`, "holders"),
    recursive = FALSE,
    use.names = FALSE
  )

  list(
    rt_cid = rt_cid,
    active_cids = active_cids,
    active_fids = active_fids,
    target_iks_by_cid = target_iks_by_cid,
    optimal_cids_by_ik = optimal_cids_by_ik,
    holder_fids_by_ik = holder_fids_by_ik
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
  r1_rts
) {
  v_fids <- fids[valid_rows]
  iter <- 0L
  repeat {
    iter <- iter + 1L
    af_v_rows <- valid_rows[v_fids %in% active_fids]
    n_af <- length(active_fids)
    af_pos_v <- fastmatch::fmatch(fids[af_v_rows], active_fids)

    af_r1_rows <- af_v_rows[col_rk[af_v_rows] == 1L]
    af_r1_iks <- sort(unique(iks[af_r1_rows]))
    n_r1_ik <- length(af_r1_iks)
    r1_af_pos <- fastmatch::fmatch(fids[af_r1_rows], active_fids)
    r1_ik_pos <- fastmatch::fmatch(iks[af_r1_rows], af_r1_iks)
    u_r1_edge <- !duplicated((r1_af_pos - 1L) * n_r1_ik + r1_ik_pos)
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
    v_local_cid <- af_local_cid[af_pos_v]

    ord_v <- order(
      v_local_cid,
      -row_weights[af_v_rows],
      row_prio_rank[af_v_rows],
      method = "radix"
    )
    v_rows_s <- af_v_rows[ord_v]
    v_cid_s <- v_local_cid[ord_v]
    v_ik_s <- iks[v_rows_s]
    cid_ik_key <- paste(v_cid_s, v_ik_s, sep = "\r")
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

    keep_u <- w_rk_u <= k_limit[u_cid]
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
    if (length(merged_fids) == length(active_fids) || iter >= 3L) {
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

#' @noRd
.solve_cross_rt_component <- function(
  c_idx,
  act_rows,
  rt_cid,
  active_cids,
  ik_pos,
  act_iks,
  fids,
  row_weights,
  row_prio_rank
) {
  c_rows <- act_rows[c_idx]
  sub_cids <- sort(unique(rt_cid[c_rows]))
  sub_ci_global <- fastmatch::fmatch(sub_cids, active_cids)
  sub_js <- sort(unique(ik_pos[c_idx]))
  k_sub <- length(sub_cids)
  m_sub <- length(sub_js)
  sub_cid_pos <- fastmatch::fmatch(rt_cid[c_rows], sub_cids)
  sub_ik_pos <- fastmatch::fmatch(ik_pos[c_idx], sub_js)

  ord_c <- order(
    -row_weights[c_rows],
    row_prio_rank[c_rows],
    method = "radix"
  )
  c_rows_s <- c_rows[ord_c]
  cell_idx <- (sub_ik_pos[ord_c] - 1L) * k_sub + sub_cid_pos[ord_c]
  best_keep <- !duplicated(cell_idx)
  best_cells <- cell_idx[best_keep]
  best_rows <- c_rows_s[best_keep]
  sub_w <- matrix(-Inf, nrow = k_sub, ncol = m_sub)
  sub_best_row <- matrix(NA_integer_, nrow = k_sub, ncol = m_sub)
  sub_w[best_cells] <- row_weights[best_rows]
  sub_best_row[best_cells] <- best_rows

  col_keys <- do.call(
    paste,
    c(lapply(seq_len(k_sub), function(i) sub_w[i, ]), list(sep = ";"))
  )
  u_keys <- unique(col_keys)
  col_grp <- fastmatch::fmatch(col_keys, u_keys)
  n_grp <- length(u_keys)
  rep_cols <- unlist(
    lapply(seq_len(n_grp), function(g) {
      g_cols <- which(col_grp == g)
      g_cols[seq_len(min(length(g_cols), k_sub))]
    }),
    use.names = FALSE
  )
  red_w <- sub_w[, rep_cols, drop = FALSE]
  red_grp <- col_grp[rep_cols]
  first_rep <- match(seq_len(n_grp), red_grp)

  red_match <- .solve_bipartite_max_weight(red_w)
  rc_red <- attr(red_match, "reduced_cost")
  tight_dummy <- attr(red_match, "reduced_cost_dummy") <= 1e-9
  tight_red <- is.finite(red_w) & (rc_red <= 1e-9)
  repeat {
    deg1_rows <- which(
      rowSums(tight_red) == 1L & !tight_dummy & !is.na(red_match)
    )
    c_idx_d1 <- red_match[deg1_rows]
    n_before <- sum(tight_red)
    tight_red[, c_idx_d1] <- FALSE
    tight_red[cbind(deg1_rows, c_idx_d1)] <- TRUE
    if (sum(tight_red) == n_before) {
      break
    }
  }
  w_star <- .bipartite_matching_weight(red_w, red_match)
  tol <- 1e-13 * max(1, abs(w_star))

  opt_grp <- matrix(FALSE, nrow = k_sub, ncol = n_grp)
  ok_m <- which(!is.na(red_match))
  opt_grp[cbind(ok_m, red_grp[red_match[ok_m]])] <- TRUE
  cand_pairs <- which(
    !opt_grp & tight_red[, first_rep, drop = FALSE],
    arr.ind = TRUE
  )
  if (nrow(cand_pairs) > 0L && nrow(cand_pairs) <= 32L) {
    is_opt_pair <- vapply(
      seq_len(nrow(cand_pairs)),
      function(p_idx) {
        ii <- cand_pairs[p_idx, 1L]
        g <- cand_pairs[p_idx, 2L]
        r_col <- first_rep[[g]]
        w_rem <- if (ncol(red_w) == 1L) {
          0
        } else {
          sub_w_rem <- red_w[-ii, -r_col, drop = FALSE]
          rem_match <- .solve_bipartite_max_weight(sub_w_rem)
          .bipartite_matching_weight(sub_w_rem, rem_match)
        }
        (w_star - (red_w[ii, r_col] + w_rem)) <= tol
      },
      logical(1L)
    )
    opt_grp[cand_pairs[is_opt_pair, , drop = FALSE]] <- TRUE
  }
  opt_edge <- opt_grp[, col_grp, drop = FALSE]
  pos_jj <- which(colSums(opt_edge) > 0L)

  list(
    sub_ci_global = sub_ci_global,
    target_iks = lapply(
      seq_len(k_sub),
      function(ii) act_iks[sub_js[which(opt_edge[ii, ])]]
    ),
    ik_indices = sub_js[pos_jj],
    opt_cids = lapply(pos_jj, function(jj) sub_cids[which(opt_edge[, jj])]),
    holders = lapply(
      pos_jj,
      function(jj) {
        opt_ii <- which(opt_edge[, jj])
        stats::setNames(
          fids[sub_best_row[cbind(opt_ii, jj)]],
          as.character(sub_cids[opt_ii])
        )
      }
    )
  )
}

#' Resolve duplicate rank-1 InChIKeys across distinct retention-time clusters
#'
#' @description Ensures two peaks eluting at different retention times
#'   (`> rt_tolerance` min apart) do not keep the same planar structure
#'   (`candidate_structure_inchikey_connectivity_layer`) at `rank_final = 1`.
#'
#'   Co-eluting ions within `rt_tolerance` (default `0.05` min, e.g. `[M+H]+`,
#'   `[M+Na]+`, and in-source fragments) are grouped into the same RT cluster
#'   and can share the same top candidate. Across distinct RT clusters, TIMA
#'   finds the best global assignment of candidates to peaks (via the Hungarian
#'   algorithm), prioritizing:
#'   1. Assigning a distinct candidate to as many RT clusters as possible,
#'   2. MS2-supported matches over MS1-only matches,
#'   3. Higher `score_weighted_chemo`, spectral similarity, and
#'      `candidate_score_pseudo_initial`,
#'   4. Smaller `|error_rt|` and `|error_mz|` (weighted by candidate score so
#'      the peak with smaller error gets the higher-scoring isomer).
#'
#'   Exact ties are never broken at random:
#'   - Tied runner-up candidates on the losing peak are promoted together to
#'     `rank_final = 1`.
#'   - If two RT clusters have 100% identical scores and errors across all
#'     metrics, all tied optimal candidates are kept at `rank_final = 1`.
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
  n <- nrow(df_ranked)
  if (n == 0L) {
    return(df_ranked)
  }
  req_cols <- c(
    "feature_id",
    "rank_final",
    "candidate_structure_inchikey_connectivity_layer"
  )
  if (!all(req_cols %in% names(df_ranked))) {
    return(df_ranked)
  }
  row_rt <- if ("rt" %in% names(df_ranked)) {
    .parse_numeric_vector(df_ranked$rt)
  } else if ("feature_rt" %in% names(df_ranked)) {
    .parse_numeric_vector(df_ranked$feature_rt)
  } else {
    return(df_ranked)
  }

  fids <- as.character(df_ranked$feature_id)
  rt_cid <- .compute_feature_rt_clusters(
    fids = fids,
    row_rt = row_rt,
    rt_tolerance = rt_tolerance
  )
  if (all(is.na(rt_cid))) {
    return(df_ranked)
  }

  iks <- as.character(
    df_ranked$candidate_structure_inchikey_connectivity_layer
  )
  valid_ik <- !is.na(iks) & nzchar(iks)
  col_rk <- as.integer(df_ranked$rank_final)

  r1_check <- which(col_rk == 1L & valid_ik & !is.na(rt_cid))
  if (length(r1_check) < 2L || anyDuplicated(iks[r1_check]) == 0L) {
    return(df_ranked)
  }

  pw <- .cross_rt_row_priority_and_weights(df_ranked)
  row_prio_rank <- pw$prio_rank
  row_weights <- pw$weights

  opt <- .solve_optimal_rt_cluster_assignment(
    fids = fids,
    rt_cid = rt_cid,
    iks = iks,
    valid_ik = valid_ik,
    col_rk = col_rk,
    row_prio_rank = row_prio_rank,
    row_weights = row_weights,
    row_rt = row_rt,
    rt_tolerance = rt_tolerance
  )
  if (is.null(opt)) {
    return(df_ranked)
  }

  rt_cid <- opt$rt_cid
  active_cids <- opt$active_cids
  target_iks_by_cid <- opt$target_iks_by_cid
  optimal_cids_by_ik <- opt$optimal_cids_by_ik
  holder_fids_by_ik <- opt$holder_fids_by_ik
  holder_ik_names <- names(holder_fids_by_ik)
  assigned_iks <- names(optimal_cids_by_ik)[lengths(optimal_cids_by_ik) > 0L]

  act_fids <- intersect(
    unique(fids[!is.na(rt_cid) & rt_cid %in% active_cids]),
    unique(fids[col_rk == 1L & valid_ik])
  )
  in_act_fid <- which(fids %in% act_fids)
  rows_by_fid <- split(in_act_fid, fids[in_act_fid])
  row_fid_names <- names(rows_by_fid)
  act_fid_pos <- fastmatch::fmatch(act_fids, row_fid_names)
  feat_updates <- lapply(seq_along(act_fids), function(f_idx) {
    f_rows <- rows_by_fid[[act_fid_pos[[f_idx]]]]
    cid <- rt_cid[f_rows[[1L]]]
    cid_chr <- as.character(cid)
    target_iks <- target_iks_by_cid[[fastmatch::fmatch(cid, active_cids)]]

    r1_f <- f_rows[col_rk[f_rows] == 1L & valid_ik[f_rows]]
    r1_f_ord <- r1_f[order(row_prio_rank[r1_f])]
    orig_iks <- unique(iks[r1_f_ord])

    displaced_iks <- orig_iks[
      !(orig_iks %in% target_iks) & (orig_iks %in% assigned_iks)
    ]
    tied_iks <- orig_iks[
      (orig_iks %in% target_iks) & lengths(optimal_cids_by_ik[orig_iks]) > 1L
    ]
    eff_target_iks <- if (length(displaced_iks) > 0L || length(tied_iks) > 0L) {
      target_iks
    } else {
      orig_iks
    }

    # Determine which candidates on this feature belong exclusively to other RT clusters
    f_iks <- iks[f_rows]
    taken_by_other <- valid_ik[f_rows] &
      (f_iks %in% assigned_iks) &
      !(f_iks %in% target_iks)

    is_target_row <- valid_ik[f_rows] &
      (f_iks %in% eff_target_iks) &
      !taken_by_other

    if (!any(is_target_row)) {
      return(NULL)
    }

    f_target_iks <- unique(f_iks[is_target_row])
    if (
      length(orig_iks) == length(f_target_iks) &&
        all(orig_iks %in% f_target_iks) &&
        !any(taken_by_other)
    ) {
      return(NULL)
    }

    tier <- ifelse(is_target_row, 0L, ifelse(taken_by_other, 2L, 1L))
    ord_f <- order(
      tier,
      col_rk[f_rows],
      row_prio_rank[f_rows],
      method = "radix"
    )
    f_rows_s <- f_rows[ord_f]
    tier_s <- tier[ord_f]
    rk_key_part <- ifelse(tier_s == 0L, 1L, col_rk[f_rows_s])
    old_key <- paste(tier_s, rk_key_part, sep = ":")
    new_rk_f <- match(old_key, unique(old_key))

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

    if (length(displaced_iks) > 0L) {
      displaced_ik <- displaced_iks[[1L]]
      holders <- holder_fids_by_ik[[fastmatch::fmatch(
        displaced_ik,
        holder_ik_names
      )]]
      other_holders <- holders[names(holders) != cid_chr]
      holder_fid <- unname(other_holders[[1L]])
      r1_promoted <- r1_new[!(iks[r1_new] %in% orig_iks)]
      return(list(
        f_rows_s = f_rows_s,
        new_rk_f = new_rk_f,
        reordered = TRUE,
        f_rows = f_rows,
        r1_promoted = r1_promoted,
        note_str = paste0(
          "Promoted to rank 1: cross-RT duplicate InChIKey ",
          displaced_ik,
          " assigned to feature ",
          holder_fid
        )
      ))
    }

    tied_ik <- tied_iks[[1L]]
    holders <- holder_fids_by_ik[[fastmatch::fmatch(
      tied_ik,
      holder_ik_names
    )]]
    other_holders <- holders[names(holders) != cid_chr]
    tied_fid <- unname(other_holders[[1L]])
    r1_promoted <- r1_new[!(iks[r1_new] %in% orig_iks)]
    list(
      f_rows_s = f_rows_s,
      new_rk_f = new_rk_f,
      reordered = TRUE,
      f_rows = f_rows,
      r1_promoted = r1_promoted,
      note_str = paste0(
        "Promoted to rank 1: cross-RT duplicate InChIKey ",
        tied_ik,
        " tied with feature ",
        tied_fid
      )
    )
  })

  valid_up <- Filter(Negate(is.null), feat_updates)
  if (length(valid_up) > 0L) {
    all_f_rows_s <- unlist(
      lapply(valid_up, `[[`, "f_rows_s"),
      use.names = FALSE
    )
    all_new_rk <- unlist(lapply(valid_up, `[[`, "new_rk_f"), use.names = FALSE)
    col_rk[all_f_rows_s] <- all_new_rk

    reord_up <- Filter(function(u) isTRUE(u$reordered), valid_up)
    n_reordered <- length(reord_up)
  } else {
    n_reordered <- 0L
  }
  if (n_reordered == 0L) {
    return(df_ranked)
  }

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
  col_note[all_prom_rows] <- prom_notes

  u_fids <- unique(fids)
  fid_id <- fastmatch::fmatch(fids, u_fids)
  final_ord <- order(fid_id, col_rk, row_prio_rank, method = "radix")

  data.table::set(df_out, j = "rank_final", value = col_rk)
  data.table::set(
    df_out,
    j = "cluster_consensus_promoted_from_anchor",
    value = col_prom
  )
  data.table::set(df_out, j = "annotation_note", value = col_note)

  log_info(
    "Disambiguated cross-RT duplicate rank-1 candidates across %d feature(s)",
    n_reordered
  )

  if (is.unsorted(final_ord)) {
    tidytable::as_tidytable(lapply(as.list(df_out), `[`, final_ord))
  } else {
    df_out
  }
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
  n <- nrow(df_filtered)
  if (n < 2L) {
    return(df_filtered)
  }
  req_cols <- c(
    "feature_id",
    "rank_final",
    "candidate_structure_inchikey_connectivity_layer"
  )
  if (!all(req_cols %in% names(df_filtered))) {
    return(df_filtered)
  }
  row_rt <- if ("rt" %in% names(df_filtered)) {
    .parse_numeric_vector(df_filtered$rt)
  } else if ("feature_rt" %in% names(df_filtered)) {
    .parse_numeric_vector(df_filtered$feature_rt)
  } else {
    return(df_filtered)
  }

  fids <- as.character(df_filtered$feature_id)
  rt_cid <- .compute_feature_rt_clusters(
    fids = fids,
    row_rt = row_rt,
    rt_tolerance = rt_tolerance
  )
  if (all(is.na(rt_cid))) {
    return(df_filtered)
  }

  iks <- as.character(
    df_filtered$candidate_structure_inchikey_connectivity_layer
  )
  valid_ik <- !is.na(iks) & nzchar(iks)
  col_rk <- as.integer(df_filtered$rank_final)

  pw <- .cross_rt_row_priority_and_weights(df_filtered)
  row_prio_rank <- pw$prio_rank
  row_weights <- pw$weights

  opt <- .solve_optimal_rt_cluster_assignment(
    fids = fids,
    rt_cid = rt_cid,
    iks = iks,
    valid_ik = valid_ik,
    col_rk = col_rk,
    row_prio_rank = row_prio_rank,
    row_weights = row_weights,
    row_rt = row_rt,
    rt_tolerance = rt_tolerance
  )
  if (is.null(opt)) {
    return(df_filtered)
  }

  rt_cid <- opt$rt_cid
  target_iks_by_cid <- opt$target_iks_by_cid
  optimal_cids_by_ik <- opt$optimal_cids_by_ik
  holder_fids_by_ik <- opt$holder_fids_by_ik

  col_note <- if ("annotation_note" %in% names(df_filtered)) {
    as.character(df_filtered$annotation_note)
  } else {
    rep.int(NA_character_, n)
  }
  added_note <- FALSE

  assigned_iks <- names(optimal_cids_by_ik)[lengths(optimal_cids_by_ik) > 0L]
  opt_pairs <- paste(
    rep.int(names(target_iks_by_cid), lengths(target_iks_by_cid)),
    unlist(target_iks_by_cid, use.names = FALSE),
    sep = "\r"
  )
  row_pairs <- paste(rt_cid, iks, sep = "\r")
  keep_row <- !(valid_ik &
    !is.na(rt_cid) &
    (iks %in% assigned_iks) &
    !(row_pairs %in% opt_pairs))

  act_fids <- unique(
    fids[keep_row & !is.na(rt_cid) & rt_cid %in% opt$active_cids]
  )
  in_act_fid <- which(fids %in% act_fids)
  rows_by_fid <- split(in_act_fid, fids[in_act_fid])
  drop_updates <- lapply(act_fids, function(lfid) {
    f_all <- rows_by_fid[[lfid]]
    r1_orig <- f_all[col_rk[f_all] == 1L & valid_ik[f_all]]
    orig_iks <- unique(iks[r1_orig])
    rem_f <- f_all[keep_row[f_all]]
    cid_chr <- as.character(rt_cid[rem_f[[1L]]])
    target_iks <- target_iks_by_cid[[cid_chr]]
    displaced_iks <- orig_iks[
      !(orig_iks %in% target_iks) & (orig_iks %in% assigned_iks)
    ]
    tied_iks <- orig_iks[
      (orig_iks %in% target_iks) & lengths(optimal_cids_by_ik[orig_iks]) > 1L
    ]
    eff_target_iks <- if (length(displaced_iks) > 0L || length(tied_iks) > 0L) {
      target_iks
    } else {
      orig_iks
    }
    is_target_rem <- valid_ik[rem_f] & (iks[rem_f] %in% eff_target_iks)
    tier <- ifelse(is_target_rem, 0L, 1L)
    ord_idx <- order(
      tier,
      col_rk[rem_f],
      row_prio_rank[rem_f],
      method = "radix"
    )
    ord_rem <- rem_f[ord_idx]
    tier_s <- tier[ord_idx]
    rk_key_part <- ifelse(tier_s == 0L, 1L, col_rk[ord_rem])
    old_key <- paste(tier_s, rk_key_part, sep = ":")
    new_rk <- match(old_key, unique(old_key))

    r1_new <- ord_rem[new_rk == 1L]
    new_top_iks <- unique(iks[r1_new])
    note_rows <- integer(0L)
    note_str <- NA_character_
    if (
      length(orig_iks) > 0L &&
        !(length(orig_iks) == length(new_top_iks) &&
          all(orig_iks %in% new_top_iks))
    ) {
      if (length(displaced_iks) > 0L) {
        displaced_ik <- displaced_iks[[1L]]
        holders <- holder_fids_by_ik[[displaced_ik]]
        other_holders <- holders[names(holders) != cid_chr]
        holder_fid <- unname(other_holders[[1L]])
        r1_promoted <- r1_new[!(iks[r1_new] %in% orig_iks)]
        na_note <- is.na(col_note[r1_promoted]) |
          !nzchar(trimws(col_note[r1_promoted]))
        if (any(na_note)) {
          note_rows <- r1_promoted[na_note]
          note_str <- paste0(
            "Promoted to rank 1: cross-RT duplicate InChIKey ",
            displaced_ik,
            " assigned to feature ",
            holder_fid
          )
        }
      } else {
        tied_ik <- tied_iks[[1L]]
        holders <- holder_fids_by_ik[[tied_ik]]
        other_holders <- holders[names(holders) != cid_chr]
        tied_fid <- unname(other_holders[[1L]])
        r1_promoted <- r1_new[!(iks[r1_new] %in% orig_iks)]
        if (length(r1_promoted) > 0L) {
          na_note <- is.na(col_note[r1_promoted]) |
            !nzchar(trimws(col_note[r1_promoted]))
          if (any(na_note)) {
            note_rows <- r1_promoted[na_note]
            note_str <- paste0(
              "Promoted to rank 1: cross-RT duplicate InChIKey ",
              tied_ik,
              " tied with feature ",
              tied_fid
            )
          }
        }
      }
    }
    list(
      ord_rem = ord_rem,
      new_rk = new_rk,
      note_rows = note_rows,
      note_str = note_str
    )
  })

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

  if (all(keep_row) && !added_note) {
    return(df_filtered)
  }

  keep_idx <- which(keep_row)
  out <- tidytable::as_tidytable(lapply(as.list(df_filtered), `[`, keep_idx))
  data.table::set(out, j = "rank_final", value = col_rk[keep_idx])
  if (added_note || "annotation_note" %in% names(out)) {
    data.table::set(out, j = "annotation_note", value = col_note[keep_idx])
  }
  if (!all(keep_row)) {
    log_info(
      "Filtered-tier cross-RT duplicate gate removed %d duplicate rank-1 row(s)",
      n - length(keep_idx)
    )
  }
  out
}
