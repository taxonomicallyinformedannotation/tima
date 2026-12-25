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
#'     - Every other feature whose rank 1 candidates of that mass are other
#'       ones, without MS2 evidence, gets the anchoring InChIKey at rank 1 (if
#'       present). Its other candidates follow in their previous order, ties
#'       included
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

  df_out <- .init_consensus_columns(df_ranked)
  df_work <- select_clean_chemo_consensus_working_columns(
    df_out[0L, , drop = FALSE]
  )
  checks <- c(
    component_id = "component_id" %in% names(components_table),
    rank_final = "rank_final" %in% names(df_work),
    InChIKey = "candidate_structure_inchikey_connectivity_layer" %in%
      names(df_work),
    score = "score_weighted_chemo" %in% names(df_work),
    `candidate_structure_exact_mass (or mz + adduct)` = ("candidate_structure_exact_mass" %in%
      names(df_work)) ||
      ("mz" %in% names(df_work) && "candidate_adduct" %in% names(df_work))
  )
  if (!all(checks)) {
    log_debug(
      "Skipping cluster entity consensus (missing required columns: %s)",
      paste(names(checks)[!checks], collapse = ", ")
    )
    return(df_out)
  }

  first_c <- !duplicated(components_table$feature_id)
  comp_fids <- components_table$feature_id[first_c]
  comp_ids <- components_table$component_id[first_c]
  row_comp <- comp_ids[fastmatch::fmatch(df_out$feature_id, comp_fids)]
  has_ms2 <- .has_ms2_evidence(df_out)

  cand_m_key <- .resolve_consensus_neutral_mass(
    df_out = df_out,
    has_exact_mass_col = "candidate_structure_exact_mass" %in% names(df_work),
    has_mz_adduct_fallback = "mz" %in%
      names(df_work) &&
      "candidate_adduct" %in% names(df_work)
  )

  anc <- .compute_consensus_anchors(
    df_out = df_out,
    row_comp = row_comp,
    cand_m_key = cand_m_key,
    has_ms2 = has_ms2
  )
  if (is.null(anc)) {
    log_debug("No cluster entity consensus groups to enforce")
    return(df_out)
  }

  .reorder_and_promote_consensus(
    df_out = df_out,
    anc = anc,
    has_ms2 = has_ms2
  )
}

#' @noRd
.init_consensus_columns <- function(df_ranked) {
  n <- nrow(df_ranked)
  df_out <- tidytable::as_tidytable(as.list(df_ranked))
  defaults <- list(
    cluster_consensus_applied = rep.int(FALSE, n),
    cluster_consensus_promoted_from_anchor = rep.int(FALSE, n),
    cluster_consensus_group_id = rep.int(NA_character_, n),
    cluster_consensus_anchor_feature_id = rep.int(NA_character_, n),
    cluster_consensus_anchor_inchikey = rep.int(NA_character_, n),
    annotation_note = rep.int(NA_character_, n)
  )
  for (col_nm in names(defaults)) {
    if (!col_nm %in% names(df_out)) {
      data.table::set(df_out, j = col_nm, value = defaults[[col_nm]])
    }
  }
  df_out
}

#' @noRd
.resolve_consensus_neutral_mass <- function(
  df_out,
  has_exact_mass_col,
  has_mz_adduct_fallback
) {
  n <- nrow(df_out)
  if (!has_exact_mass_col) {
    log_warn(paste0(
      "candidate_structure_exact_mass not found; ",
      "falling back to mz/adduct inversion for neutral-mass grouping. ",
      "Results may be less reliable for cross-adduct consensus."
    ))
  }
  cand_m_exact <- if (has_exact_mass_col) {
    .parse_numeric_vector(df_out$candidate_structure_exact_mass)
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
  round(cand_m, NEUTRAL_MASS_GROUP_DECIMALS)
}

#' @noRd
.compute_consensus_anchors <- function(df_out, row_comp, cand_m_key, has_ms2) {
  n <- nrow(df_out)
  fids <- df_out$feature_id
  rks <- df_out$rank_final
  iks <- df_out$candidate_structure_inchikey_connectivity_layer
  r1_idx <- which(
    rks == 1L & !is.na(row_comp) & !is.na(cand_m_key) & !is.na(iks)
  )
  if (length(r1_idx) == 0L) {
    return(NULL)
  }

  swc_r1 <- .parse_numeric_vector(df_out$score_weighted_chemo[r1_idx])
  ord_r1 <- r1_idx[order(
    -as.integer(has_ms2[r1_idx]),
    -swc_r1,
    fids[r1_idx],
    iks[r1_idx],
    na.last = TRUE,
    method = "radix"
  )]

  u_comp <- unique(row_comp[ord_r1])
  u_mkey <- unique(cand_m_key[ord_r1])
  c_id <- fastmatch::fmatch(row_comp, u_comp)
  m_id <- fastmatch::fmatch(cand_m_key, u_mkey)
  base_cm_key <- as.double(c_id - 1L) * length(u_mkey) + m_id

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
    rt_sub_id[ord_rt] <- .cluster_1d_complete_linkage(
      x_sorted = row_rt[ord_rt],
      tol = COELUTION_RT_TOLERANCE_MIN,
      group_sorted = base_cm_key[ord_rt]
    )
  }
  n_rt_sub <- max(1L, max(rt_sub_id, na.rm = TRUE) + 1L)
  u_bcm <- unique(base_cm_key[!is.na(base_cm_key)])
  bcm_id <- fastmatch::fmatch(base_cm_key, u_bcm)
  cm_key <- as.double(bcm_id - 1L) * n_rt_sub + (rt_sub_id + 1L)

  anchor_rows <- ord_r1[!duplicated(cm_key[ord_r1])]
  anchor_ik <- iks[anchor_rows]
  m_anc <- fastmatch::fmatch(cm_key, cm_key[anchor_rows])
  has_anchor_ik <- !is.na(m_anc) & !is.na(iks) & (iks == anchor_ik[m_anc])

  u_fids <- sort(unique(fids), na.last = TRUE)
  fid_id <- fastmatch::fmatch(fids, u_fids)
  fm_key <- as.double(fid_id - 1L) * length(anchor_rows) + m_anc
  idx_has_anc <- which(has_anchor_ik)
  fm_unique_idx <- idx_has_anc[!duplicated(fm_key[idx_has_anc])]
  grp_n_fids <- tabulate(m_anc[fm_unique_idx], nbins = length(anchor_rows))
  multi_feat_anc <- which(grp_n_fids >= 2L)
  active_fm <- if (length(multi_feat_anc) > 0L) {
    fm_key[fm_unique_idx[
      !is.na(fastmatch::fmatch(m_anc[fm_unique_idx], multi_feat_anc))
    ]]
  } else {
    numeric(0L)
  }
  in_part <- !is.na(m_anc) & !is.na(fastmatch::fmatch(fm_key, active_fm))

  list(
    fids = fids,
    fid_id = fid_id,
    rks = rks,
    anchor_fid = fids[anchor_rows],
    anchor_ik = anchor_ik,
    anchor_grp_id = paste(
      row_comp[anchor_rows],
      sprintf("%.*f", NEUTRAL_MASS_GROUP_DECIMALS, cand_m_key[anchor_rows]),
      sep = "::"
    ),
    m_anc = m_anc,
    has_anchor_ik = has_anchor_ik,
    fm_key = fm_key,
    in_part = in_part
  )
}

#' Promote the anchor InChIKey of the features that rank another one first
#'
#' @description Only the anchor of the neutral mass of the rank-1 candidate is
#'   promoted. The other candidates of a promoted feature keep their order and
#'   their ties.
#' @noRd
.reorder_and_promote_consensus <- function(df_out, anc, has_ms2) {
  idx_part <- which(anc$in_part)
  if (length(idx_part) == 0L) {
    log_debug(
      "Cluster entity consensus skipped: no multi-feature anchor groups"
    )
    return(df_out)
  }

  col_rk <- as.integer(anc$rks)
  is_first <- !is.na(col_rk) & col_rk == 1L
  is_anchor <- anc$in_part & anc$has_anchor_ik
  # A rank-1 candidate with MS2 evidence is never displaced
  displaced <- which(
    is_first & !anc$fid_id %in% anc$fid_id[which(is_first & has_ms2)]
  )
  promoted <- which(
    is_anchor & !is_first & anc$fm_key %in% anc$fm_key[displaced]
  )

  if (length(promoted) > 0L) {
    moved <- which(anc$fid_id %in% anc$fid_id[promoted])
    fid <- anc$fid_id[moved]
    new_rk <- data.table::frankv(
      list(fid, !moved %in% promoted, col_rk[moved]),
      ties.method = "min"
    ) -
      data.table::frankv(fid, ties.method = "min") +
      1L
    new_rk[is.na(col_rk[moved])] <- NA_integer_
    col_rk[moved] <- new_rk
  }

  n <- nrow(df_out)
  col_applied <- rep.int(FALSE, n)
  col_applied[idx_part] <- TRUE
  col_grp_id <- as.character(df_out$cluster_consensus_group_id)
  col_anc_fid <- as.character(df_out$cluster_consensus_anchor_feature_id)
  col_anc_ik <- as.character(df_out$cluster_consensus_anchor_inchikey)
  col_note <- as.character(df_out$annotation_note)
  m_anc_p <- anc$m_anc[idx_part]
  col_anc_fid[idx_part] <- anc$anchor_fid[m_anc_p]
  col_anc_ik[idx_part] <- anc$anchor_ik[m_anc_p]
  na_grp_p <- is.na(col_grp_id[idx_part])
  col_grp_id[idx_part[na_grp_p]] <- anc$anchor_grp_id[m_anc_p[na_grp_p]]
  col_note[
    promoted
  ] <- "Promoted to rank 1: cluster entity consensus (same M across component)"

  log_info(
    "Enforced cluster entity consensus across %d multi-feature group(s): %d participating features (%d promoted to rank 1)",
    length(unique(col_grp_id[idx_part])),
    length(unique(anc$fid_id[idx_part])),
    length(unique(anc$fid_id[promoted]))
  )

  new_cols <- list(
    rank_final = col_rk,
    annotation_note = col_note,
    cluster_consensus_applied = col_applied,
    # Also TRUE when the feature already ranked the anchor InChIKey first
    cluster_consensus_promoted_from_anchor = is_anchor &
      !is.na(col_rk) &
      col_rk == 1L &
      anc$fids != anc$anchor_fid[anc$m_anc],
    cluster_consensus_group_id = col_grp_id,
    cluster_consensus_anchor_feature_id = col_anc_fid,
    cluster_consensus_anchor_inchikey = col_anc_ik
  )
  data.table::set(df_out, j = names(new_cols), value = new_cols)

  final_ord <- order(anc$fid_id, col_rk, na.last = TRUE, method = "radix")
  if (is.unsorted(final_ord)) {
    .reorder_tidytable_in_place(df_out, final_ord)
  } else {
    df_out
  }
}
