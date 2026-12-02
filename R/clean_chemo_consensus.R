#' @include clean_chemo_candidates.R
NULL

#' Enforce cluster-level entity consensus
#'
#' @description Ensures that all features within the same MS1 component/cluster
#'     with the same neutral mass M must agree on their best InChIKey candidate.
#'     This is a fundamental design constraint: if multiple features form an
#'     MS1-based cluster via adduct/loss edges, they should all resolve to the
#'     same chemical entity.
#'
#'     For each (component_id, neutral_M) group:
#'     - Identify the best-ranked feature by score_weighted_chemo
#'     - Extract its best InChIKey from rank_final == 1
#'     - All other features in the group reorder their rank=1 candidates
#'       such that the anchoring InChIKey becomes rank=1 (if present)
#'
#' @param df_ranked Data frame with ranked candidates
#' @param components_table Data frame with feature_id and component_id columns
#'
#' @return df_ranked with cluster-consensus-enforced rankings
#' @keywords internal
enforce_cluster_entity_consensus <- function(df_ranked, components_table) {
  n <- nrow(df_ranked)
  if (n == 0L) {
    return(df_ranked)
  }

  df_out <- tidytable::as_tidytable(as.list(df_ranked))
  if (!"cluster_consensus_applied" %in% names(df_out)) {
    data.table::set(
      df_out,
      j = "cluster_consensus_applied",
      value = rep.int(FALSE, n)
    )
  }
  if (!"cluster_consensus_promoted_from_anchor" %in% names(df_out)) {
    data.table::set(
      df_out,
      j = "cluster_consensus_promoted_from_anchor",
      value = rep.int(FALSE, n)
    )
  }
  if (!"cluster_consensus_group_id" %in% names(df_out)) {
    data.table::set(
      df_out,
      j = "cluster_consensus_group_id",
      value = rep.int(NA_character_, n)
    )
  }
  if (!"cluster_consensus_anchor_feature_id" %in% names(df_out)) {
    data.table::set(
      df_out,
      j = "cluster_consensus_anchor_feature_id",
      value = rep.int(NA_character_, n)
    )
  }
  if (!"cluster_consensus_anchor_inchikey" %in% names(df_out)) {
    data.table::set(
      df_out,
      j = "cluster_consensus_anchor_inchikey",
      value = rep.int(NA_character_, n)
    )
  }
  if (!"annotation_note" %in% names(df_out)) {
    data.table::set(
      df_out,
      j = "annotation_note",
      value = rep.int(NA_character_, n)
    )
  }

  df_work <- select_clean_chemo_consensus_working_columns(
    df_out[0L, , drop = FALSE]
  )
  has_component_col <- "component_id" %in% names(components_table)
  has_rank_col <- "rank_final" %in% names(df_work)
  has_ik_col <- "candidate_structure_inchikey_connectivity_layer" %in%
    names(df_work)
  has_score_col <- "score_weighted_chemo" %in% names(df_work)
  has_exact_mass_col <- "candidate_structure_exact_mass" %in% names(df_work)
  has_mz_col <- "mz" %in% names(df_work)
  has_adduct_col <- "candidate_adduct" %in% names(df_work)
  has_M_source <- has_exact_mass_col || (has_mz_col && has_adduct_col)

  if (
    !all(c(
      has_component_col,
      has_rank_col,
      has_ik_col,
      has_score_col,
      has_M_source
    ))
  ) {
    log_debug(
      "Skipping cluster entity consensus (missing required columns: %s)",
      paste(
        c(
          "component_id",
          "rank_final",
          "InChIKey",
          "score",
          "candidate_structure_exact_mass (or mz + adduct)"
        )[
          !c(
            has_component_col,
            has_rank_col,
            has_ik_col,
            has_score_col,
            has_M_source
          )
        ],
        collapse = ", "
      )
    )
    return(df_out)
  }

  first_c <- !duplicated(components_table$feature_id)
  comp_fids <- components_table$feature_id[first_c]
  comp_ids <- components_table$component_id[first_c]
  fids <- df_out$feature_id
  row_comp <- comp_ids[fastmatch::fmatch(fids, comp_fids)]

  has_ms2 <- if ("candidate_score_similarity" %in% names(df_out)) {
    sim <- .parse_numeric_vector(df_out$candidate_score_similarity)
    !is.na(sim) & sim > 0
  } else {
    rep.int(FALSE, n)
  }
  if ("candidate_score_sirius_csi" %in% names(df_out)) {
    has_ms2 <- has_ms2 | !is.na(df_out$candidate_score_sirius_csi)
  }
  if ("candidate_score_sirius_confidence" %in% names(df_out)) {
    conf <- .parse_numeric_vector(df_out$candidate_score_sirius_confidence)
    has_ms2 <- has_ms2 | (!is.na(conf) & conf > 0)
  }

  has_mz_adduct_fallback <- has_mz_col && has_adduct_col
  if (!has_exact_mass_col) {
    log_warn(paste0(
      "candidate_structure_exact_mass not found; ",
      "falling back to mz/adduct inversion for neutral-mass grouping. ",
      "Results may be less reliable for cross-adduct consensus."
    ))
  }

  cand_m_exact <- if (has_exact_mass_col) {
    .as_numeric_dedup(df_out$candidate_structure_exact_mass)
  } else {
    rep.int(NA_real_, n)
  }
  cand_m_mz <- rep.int(NA_real_, n)
  if (has_mz_adduct_fallback) {
    missing_exact <- which(is.na(cand_m_exact))
    if (length(missing_exact) > 0L) {
      cand_m_mz[missing_exact] <- compute_candidate_M(
        df_out$mz[missing_exact],
        df_out$candidate_adduct[missing_exact]
      )
    }
  }
  cand_m <- tidytable::coalesce(cand_m_exact, cand_m_mz)
  if (has_exact_mass_col && has_mz_adduct_fallback) {
    n_fallback_rows <- sum(is.na(cand_m_exact) & !is.na(cand_m_mz))
    if (n_fallback_rows > 0L) {
      log_info(
        "Cluster-consensus mass key used mz/adduct fallback for %d row(s) with missing exact mass",
        n_fallback_rows
      )
    }
  }
  cand_m_key <- round(cand_m, NEUTRAL_MASS_GROUP_DECIMALS)
  rm(cand_m_exact, cand_m_mz, cand_m)

  rks <- df_out$rank_final
  iks <- df_out$candidate_structure_inchikey_connectivity_layer
  r1_idx <- which(
    rks == 1L &
      !is.na(row_comp) &
      !is.na(cand_m_key) &
      !is.na(iks)
  )
  if (length(r1_idx) == 0L) {
    log_debug("No cluster entity consensus groups to enforce")
    return(df_out)
  }

  swc_r1 <- .as_numeric_dedup(df_out$score_weighted_chemo[r1_idx])
  ord_r1 <- r1_idx[order(
    -as.integer(has_ms2[r1_idx]),
    -swc_r1,
    na.last = TRUE,
    method = "radix"
  )]

  u_comp <- unique(row_comp[ord_r1])
  u_mkey <- unique(cand_m_key[ord_r1])
  c_id <- fastmatch::fmatch(row_comp, u_comp)
  m_id <- fastmatch::fmatch(cand_m_key, u_mkey)
  n_m <- length(u_mkey)
  base_cm_key <- (c_id - 1L) * n_m + m_id

  row_rt <- if ("rt" %in% names(df_out)) {
    .parse_numeric_vector(df_out$rt)
  } else if ("feature_rt" %in% names(df_out)) {
    .parse_numeric_vector(df_out$feature_rt)
  } else {
    rep.int(NA_real_, n)
  }
  rt_sub_id <- integer(n)
  fin_rt_idx <- which(!is.na(base_cm_key) & is.finite(row_rt))
  if (length(fin_rt_idx) > 0L) {
    ord_rt <- fin_rt_idx[order(
      base_cm_key[fin_rt_idx],
      row_rt[fin_rt_idx],
      method = "radix"
    )]
    bcm_s <- base_cm_key[ord_rt]
    rt_s <- row_rt[ord_rt]
    rt_sub_id[ord_rt] <- .cluster_1d_complete_linkage(
      x_sorted = rt_s,
      tol = COELUTION_RT_TOLERANCE_MIN,
      group_sorted = bcm_s
    )
  }
  n_rt_sub <- max(1L, max(rt_sub_id, na.rm = TRUE) + 1L)
  cm_key <- as.double(base_cm_key - 1L) * n_rt_sub + (rt_sub_id + 1L)

  cm_r1 <- cm_key[ord_r1]
  anchor_rows <- ord_r1[!duplicated(cm_r1)]
  anchor_cm <- cm_key[anchor_rows]
  anchor_fid <- fids[anchor_rows]
  anchor_ik <- iks[anchor_rows]
  anchor_grp_id <- paste(
    row_comp[anchor_rows],
    sprintf("%.*f", NEUTRAL_MASS_GROUP_DECIMALS, cand_m_key[anchor_rows]),
    sep = "::"
  )

  m_anc <- fastmatch::fmatch(cm_key, anchor_cm)
  has_anchor_ik <- !is.na(m_anc) & !is.na(iks) & (iks == anchor_ik[m_anc])

  u_fids <- sort(unique(fids), na.last = TRUE)
  fid_id <- fastmatch::fmatch(fids, u_fids)
  n_anc <- length(anchor_rows)
  fm_key <- as.double(fid_id - 1L) * n_anc + m_anc
  active_fm <- unique(fm_key[which(has_anchor_ik)])
  in_part <- !is.na(m_anc) & !is.na(fastmatch::fmatch(fm_key, active_fm))
  idx_part <- which(in_part)

  col_applied <- rep.int(FALSE, n)
  col_promoted <- rep.int(FALSE, n)
  col_grp_id <- as.character(df_out$cluster_consensus_group_id)
  col_anc_fid <- as.character(df_out$cluster_consensus_anchor_feature_id)
  col_anc_ik <- as.character(df_out$cluster_consensus_anchor_inchikey)
  col_note <- as.character(df_out$annotation_note)
  col_rk <- as.integer(rks)

  m_anc_p <- m_anc[idx_part]
  col_applied[idx_part] <- TRUE
  col_anc_fid[idx_part] <- anchor_fid[m_anc_p]
  col_anc_ik[idx_part] <- anchor_ik[m_anc_p]
  na_grp_p <- is.na(col_grp_id[idx_part])
  if (any(na_grp_p)) {
    col_grp_id[idx_part[na_grp_p]] <- anchor_grp_id[m_anc_p[na_grp_p]]
  }

  fid_p <- fid_id[idx_part]
  rk_p <- col_rk[idx_part]
  has_anc_p <- has_anchor_ik[idx_part]
  is_anc_feat_p <- fids[idx_part] == anchor_fid[m_anc_p]

  reorder_fids_id <- unique(fid_p[rk_p == 1L & !has_ms2[idx_part] & !has_anc_p])
  if (length(reorder_fids_id) > 0L) {
    in_reord_p <- !is.na(fastmatch::fmatch(fid_p, reorder_fids_id))
    idx_rp <- which(in_reord_p)
    idx_nrp <- which(!in_reord_p)

    mkey_rp <- cand_m_key[idx_part[idx_rp]]
    ord_rp <- idx_rp[order(
      fid_p[idx_rp],
      mkey_rp,
      -as.integer(has_anc_p[idx_rp]),
      rk_p[idx_rp],
      na.last = TRUE,
      method = "radix"
    )]
    fm_rp <- fm_key[idx_part[ord_rp]]
    n_rp <- length(ord_rp)
    new_g_rp <- if (n_rp > 1L) c(TRUE, fm_rp[-1L] != fm_rp[-n_rp]) else TRUE
    seq_rp <- seq_len(n_rp) - cummax(ifelse(new_g_rp, seq_len(n_rp), 1L)) + 1L
    rk_p[ord_rp] <- seq_rp

    comb_p <- c(ord_rp, idx_nrp)
    ord_p <- comb_p[order(
      fid_p[comb_p],
      rk_p[comb_p],
      na.last = TRUE,
      method = "radix"
    )]
  } else {
    ord_p <- seq_along(idx_part)
  }

  idx_part_ord <- idx_part[ord_p]
  rk_p_ord <- rk_p[ord_p]
  col_rk[idx_part_ord] <- rk_p_ord
  prom_p_ord <- has_anc_p[ord_p] & (rk_p_ord == 1L) & !is_anc_feat_p[ord_p]
  col_promoted[idx_part_ord] <- prom_p_ord
  if (any(prom_p_ord)) {
    col_note[idx_part_ord[
      prom_p_ord
    ]] <- "Promoted to rank 1: cluster entity consensus (same M across component)"
  }

  idx_unchanged <- which(!in_part)
  all_idx <- c(idx_part_ord, idx_unchanged)
  affected_fid_ids <- unique(fid_p)
  in_aff <- !is.na(fastmatch::fmatch(fid_id[all_idx], affected_fid_ids))
  aff_idx <- all_idx[in_aff]
  unaff_idx <- all_idx[!in_aff]

  ord_aff <- aff_idx[order(
    fid_id[aff_idx],
    -as.integer(col_promoted[aff_idx]),
    col_rk[aff_idx],
    na.last = TRUE,
    method = "radix"
  )]
  f_aff <- fid_id[ord_aff]
  n_aff <- length(ord_aff)
  new_g_aff <- if (n_aff > 1L) c(TRUE, f_aff[-1L] != f_aff[-n_aff]) else TRUE
  col_rk[ord_aff] <- seq_len(n_aff) -
    cummax(ifelse(new_g_aff, seq_len(n_aff), 1L)) +
    1L
  all_idx2 <- c(ord_aff, unaff_idx)

  final_ord <- all_idx2[order(
    fid_id[all_idx2],
    col_rk[all_idx2],
    na.last = TRUE,
    method = "radix"
  )]

  log_info(
    "Enforced cluster entity consensus for %d features (anchor InChIKey promoted to rank 1)",
    length(affected_fid_ids)
  )

  data.table::set(df_out, j = "rank_final", value = col_rk)
  data.table::set(df_out, j = "annotation_note", value = col_note)
  data.table::set(df_out, j = "cluster_consensus_applied", value = col_applied)
  data.table::set(
    df_out,
    j = "cluster_consensus_promoted_from_anchor",
    value = col_promoted
  )
  data.table::set(df_out, j = "cluster_consensus_group_id", value = col_grp_id)
  data.table::set(
    df_out,
    j = "cluster_consensus_anchor_feature_id",
    value = col_anc_fid
  )
  data.table::set(
    df_out,
    j = "cluster_consensus_anchor_inchikey",
    value = col_anc_ik
  )

  if (is.unsorted(final_ord)) {
    tidytable::as_tidytable(lapply(as.list(df_out), `[`, final_ord))
  } else {
    df_out
  }
}
