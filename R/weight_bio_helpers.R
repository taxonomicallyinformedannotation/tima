.weight_bio_na_if_empty_chr <- function(x) {
  x_chr <- as.character(x)
  if (length(x_chr) == 0L) {
    return(character(0L))
  }
  u <- unique(x_chr)
  if (!any(u == "", na.rm = TRUE)) {
    return(x_chr)
  }
  m <- match(x_chr, u)
  u[u == ""] <- NA_character_
  u[m]
}

.weight_bio_active_subranks <- function(
  structure_organism_pairs_table,
  annotation_table_taxed,
  subrank_scores
) {
  subrank_specs <- list(
    list(
      score = subrank_scores$infraorder,
      sop_col = "organism_taxonomy_05_1infraorder",
      cand_col = "candidate_organism_05_1_infraorder",
      samp_col = "sample_organism_05_1_infraorder"
    ),
    list(
      score = subrank_scores$subfamily,
      sop_col = "organism_taxonomy_06_1subfamily",
      cand_col = "candidate_organism_06_1_subfamily",
      samp_col = "sample_organism_06_1_subfamily"
    ),
    list(
      score = subrank_scores$subtribe,
      sop_col = "organism_taxonomy_07_1subtribe",
      cand_col = "candidate_organism_07_1_subtribe",
      samp_col = "sample_organism_07_1_subtribe"
    ),
    list(
      score = subrank_scores$subgenus,
      sop_col = "organism_taxonomy_08_1subgenus",
      cand_col = "candidate_organism_08_1_subgenus",
      samp_col = "sample_organism_08_1_subgenus"
    ),
    list(
      score = subrank_scores$subspecies,
      sop_col = "organism_taxonomy_09_1subspecies",
      cand_col = "candidate_organism_09_1_subspecies",
      samp_col = "sample_organism_09_1_subspecies"
    )
  )
  Filter(
    function(sp) {
      !is.null(sp$score) &&
        sp$sop_col %in% names(structure_organism_pairs_table) &&
        sp$samp_col %in% names(annotation_table_taxed)
    },
    subrank_specs
  )
}

.weight_bio_build_cand_tax <- function(
  structure_organism_pairs_table,
  sop_org_sub,
  first_org_idx,
  active_subranks
) {
  cand_tax_raw <- tidytable::tidytable(
    candidate_organism_name = sop_org_sub,
    candidate_organism_01_domain = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_01domain[first_org_idx]
    ),
    candidate_organism_02_kingdom = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_02kingdom[first_org_idx]
    ),
    candidate_organism_03_phylum = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_03phylum[first_org_idx]
    ),
    candidate_organism_04_class = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_04class[first_org_idx]
    ),
    candidate_organism_05_order = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_05order[first_org_idx]
    ),
    candidate_organism_06_family = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_06family[first_org_idx]
    ),
    candidate_organism_07_tribe = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_07tribe[first_org_idx]
    ),
    candidate_organism_08_genus = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_08genus[first_org_idx]
    ),
    candidate_organism_09_species = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_09species[first_org_idx]
    ),
    candidate_organism_10_varietas = .weight_bio_na_if_empty_chr(
      structure_organism_pairs_table$organism_taxonomy_10varietas[first_org_idx]
    )
  )
  if (length(active_subranks) > 0L) {
    data.table::set(
      cand_tax_raw,
      j = vapply(active_subranks, `[[`, character(1L), "cand_col"),
      value = lapply(
        active_subranks,
        function(sp) {
          .weight_bio_na_if_empty_chr(
            structure_organism_pairs_table[[sp$sop_col]][first_org_idx]
          )
        }
      )
    )
  }
  .fast_distinct_with_key_guard(cand_tax_raw, "candidate_organism_name")
}

.weight_bio_build_df2_multi <- function(
  ann_ik,
  ann_so,
  u_ann_so,
  sop_ik_org,
  sample_tax_distinct,
  cand_tax_distinct
) {
  u_ann_ik <- unique(ann_ik)
  aik_id <- match(ann_ik, u_ann_ik)
  aso_id <- match(ann_so, u_ann_so)
  n_aso <- max(1L, length(u_ann_so))
  as_key <- as.double(aik_id - 1L) * n_aso + aso_id
  keep_as <- !duplicated(as_key)

  ann_ik_u <- ann_ik[keep_as]
  ann_so_u <- ann_so[keep_as]
  valid_as <- which(!is.na(ann_ik_u) & !is.na(ann_so_u))
  ann_ik_u <- ann_ik_u[valid_as]
  ann_so_u <- ann_so_u[valid_as]

  df1 <- list(
    ann_ik_u = ann_ik_u,
    ann_so_u = ann_so_u,
    sop_ik_org = sop_ik_org
  )

  sop_ik_col <- sop_ik_org$candidate_structure_inchikey_connectivity_layer
  sop_co_col <- sop_ik_org$candidate_organism_name
  sop_valid <- which(!is.na(sop_ik_col) & !is.na(sop_co_col))
  if (length(sop_valid) == 0L || length(ann_ik_u) == 0L) {
    df2_keys <- tidytable::tidytable(
      sample_organism_name = character(0L),
      candidate_organism_name = character(0L)
    )
  } else {
    u_iks_used <- unique(ann_ik_u)
    sop_ik_id <- fastmatch::fmatch(sop_ik_col[sop_valid], u_iks_used)
    in_used <- which(!is.na(sop_ik_id))
    if (length(in_used) == 0L) {
      df2_keys <- tidytable::tidytable(
        sample_organism_name = character(0L),
        candidate_organism_name = character(0L)
      )
    } else {
      sv_idx <- sop_valid[in_used]
      sv_ik_id <- sop_ik_id[in_used]
      sv_co <- sop_co_col[sv_idx]
      u_co <- unique(sv_co)
      sv_co_id <- fastmatch::fmatch(sv_co, u_co)

      ord_sv <- order(sv_ik_id, method = "radix")
      sv_ik_s <- sv_ik_id[ord_sv]
      sv_co_s <- sv_co_id[ord_sv]
      n_u_ik <- length(u_iks_used)
      ik_cnt <- tabulate(sv_ik_s, nbins = n_u_ik)
      ik_end <- cumsum(ik_cnt)
      ik_start <- ik_end - ik_cnt + 1L

      ann_ik_id <- fastmatch::fmatch(ann_ik_u, u_iks_used)
      u_so_v <- unique(ann_so_u)
      so_id_v <- fastmatch::fmatch(ann_so_u, u_so_v)
      iks_by_so <- split(ann_ik_id, so_id_v)

      so_out <- vector("list", length(u_so_v))
      co_out <- vector("list", length(u_so_v))
      for (si in seq_along(u_so_v)) {
        s_iks <- iks_by_so[[si]]
        s_cnt <- ik_cnt[s_iks]
        has_s <- s_cnt > 0L
        if (any(has_s)) {
          hits <- sequence(s_cnt[has_s], from = ik_start[s_iks[has_s]])
          c_ids <- unique(sv_co_s[hits])
          so_out[[si]] <- rep.int(u_so_v[[si]], length(c_ids))
          co_out[[si]] <- u_co[c_ids]
        }
      }
      df2_keys <- tidytable::tidytable(
        sample_organism_name = unlist(so_out, use.names = FALSE) %||%
          character(0L),
        candidate_organism_name = unlist(co_out, use.names = FALSE) %||%
          character(0L)
      )
    }
  }

  m_s <- fastmatch::fmatch(
    df2_keys$sample_organism_name,
    sample_tax_distinct$sample_organism_name
  )
  m_c <- fastmatch::fmatch(
    df2_keys$candidate_organism_name,
    cand_tax_distinct$candidate_organism_name
  )
  keep_jc <- which(!is.na(m_s) & !is.na(m_c))
  df2_list <- c(
    lapply(as.list(sample_tax_distinct), `[`, m_s[keep_jc]),
    lapply(as.list(cand_tax_distinct), `[`, m_c[keep_jc])
  )
  list(df1 = df1, df2 = tidytable::as_tidytable(df2_list))
}

.weight_bio_prepare_taxonomy <- function(
  annotation_table_taxed,
  structure_organism_pairs_table,
  active_subranks
) {
  # Predicate pushdown optimization: filter structure-organism pairs to only
  # structures present in annotation_table_taxed before joining.
  needed_structures <- unique(
    annotation_table_taxed$candidate_structure_inchikey_connectivity_layer
  )
  needed_structures <- needed_structures[!is.na(needed_structures)]

  sop_ik <- structure_organism_pairs_table$structure_inchikey_connectivity_layer
  sop_ott <- structure_organism_pairs_table$organism_taxonomy_ottid
  keep_sop <- !is.na(sop_ik) & !is.na(sop_ott)
  if (length(needed_structures) > 0L) {
    keep_sop <- keep_sop & !is.na(fastmatch::fmatch(sop_ik, needed_structures))
  }
  keep_sop_idx <- which(keep_sop)

  sop_ik_sub <- .weight_bio_na_if_empty_chr(sop_ik[keep_sop_idx])
  sop_org_sub <- .weight_bio_na_if_empty_chr(
    structure_organism_pairs_table$organism_name[keep_sop_idx]
  )
  u_sop_ik <- unique(sop_ik_sub)
  u_sop_org <- unique(sop_org_sub)
  ik_id_s <- match(sop_ik_sub, u_sop_ik)
  org_id_s <- match(sop_org_sub, u_sop_org)
  n_u_org <- max(1L, length(u_sop_org))
  io_key <- as.double(ik_id_s - 1L) * n_u_org + org_id_s
  keep_io <- !duplicated(io_key)

  sop_ik_org <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = sop_ik_sub[keep_io],
    candidate_organism_name = sop_org_sub[keep_io]
  )
  log_debug("Filtered to %d structure-organism pairs", nrow(sop_ik_org))

  sop_ott_sub <- sop_ott[keep_sop_idx]
  u_ott <- unique(sop_ott_sub)
  ott_id_s <- match(sop_ott_sub, u_ott)
  n_u_ott <- max(1L, length(u_ott))
  oo_key <- as.double(org_id_s - 1L) * n_u_ott + ott_id_s
  keep_oo <- which(!duplicated(oo_key))
  first_org_idx <- keep_sop_idx[keep_oo]

  cand_tax_distinct <- .weight_bio_build_cand_tax(
    structure_organism_pairs_table = structure_organism_pairs_table,
    sop_org_sub = sop_org_sub[keep_oo],
    first_org_idx = first_org_idx,
    active_subranks = active_subranks
  )

  samp_cols <- c(
    "sample_organism_name",
    "sample_organism_01_domain",
    "sample_organism_02_kingdom",
    "sample_organism_03_phylum",
    "sample_organism_04_class",
    "sample_organism_05_order",
    "sample_organism_06_family",
    "sample_organism_07_tribe",
    "sample_organism_08_genus",
    "sample_organism_09_species",
    "sample_organism_10_varietas",
    vapply(active_subranks, `[[`, character(1L), "samp_col")
  )
  sample_tax_distinct <- if ("feature_id" %in% names(annotation_table_taxed)) {
    f_col <- annotation_table_taxed$feature_id
    u_f <- unique(f_col)
    f_id <- .fast_match(f_col, u_f)
    first_f <- which(!duplicated(f_id))
    .fast_distinct_with_key_guard(
      tidytable::as_tidytable(as.list(annotation_table_taxed)[samp_cols])[
        first_f,
      ],
      "sample_organism_name"
    )
  } else {
    .fast_distinct_with_key_guard(
      tidytable::as_tidytable(as.list(annotation_table_taxed)[samp_cols]),
      "sample_organism_name"
    )
  }

  ann_ik <- annotation_table_taxed$candidate_structure_inchikey_connectivity_layer
  ann_so <- annotation_table_taxed$sample_organism_name
  u_ann_so <- unique(ann_so)

  single_so_fast <- length(u_ann_so) == 1L &&
    !is.na(u_ann_so[1L]) &&
    nrow(sample_tax_distinct) == 1L

  if (single_so_fast) {
    valid_cand <- which(!is.na(cand_tax_distinct$candidate_organism_name))
    n_vc <- length(valid_cand)
    df2_list <- c(
      lapply(
        as.list(sample_tax_distinct)[samp_cols],
        function(v) rep.int(v[1L], n_vc)
      ),
      lapply(as.list(cand_tax_distinct), `[`, valid_cand)
    )
    return(list(
      single_so_fast = TRUE,
      df1 = sop_ik_org,
      df2 = tidytable::as_tidytable(df2_list)
    ))
  }

  built <- .weight_bio_build_df2_multi(
    ann_ik = ann_ik,
    ann_so = ann_so,
    u_ann_so = u_ann_so,
    sop_ik_org = sop_ik_org,
    sample_tax_distinct = sample_tax_distinct,
    cand_tax_distinct = cand_tax_distinct
  )
  list(single_so_fast = FALSE, df1 = built$df1, df2 = built$df2)
}

.weight_bio_extract_rank_counts <- function(
  structure_organism_pairs_table,
  active_subranks = list()
) {
  req_ranks <- c("class", "order", "family", "tribe", "genus", "species")
  if (length(active_subranks) > 0L) {
    sub_names <- sub(
      "^candidate_organism_[0-9_]+",
      "",
      vapply(active_subranks, `[[`, character(1L), "cand_col")
    )
    req_ranks <- c(req_ranks, sub_names)
  }
  cached <- attr(structure_organism_pairs_table, "sop_taxonomy_counts")
  if (is.list(cached) && all(req_ranks %in% names(cached))) {
    return(cached)
  }
  .count_sop_pairs_by_rank(sop_table = structure_organism_pairs_table)
}

.weight_bio_split_rank_tokens <- function(val) {
  if (is.null(val) || length(val) == 0L || is.na(val)) {
    return(character(0L))
  }
  s <- trimws(as.character(val[[1L]]))
  if (!nzchar(s)) {
    return(character(0L))
  }
  parts <- trimws(unlist(
    strsplit(s, "\\s*\\$\\s*|\\|"),
    use.names = FALSE
  ))
  parts
}

.weight_bio_token_count <- function(val, cnt_vec) {
  if (is.null(val) || is.na(val) || is.null(cnt_vec) || length(cnt_vec) == 0L) {
    return(0)
  }
  toks <- .weight_bio_split_rank_tokens(val)
  toks <- toks[nzchar(toks) & toks != "ND" & toks != "notClassified"]
  if (length(toks) == 0L) {
    return(0)
  }
  idx <- fastmatch::fmatch(toks, names(cnt_vec))
  hit <- !is.na(idx)
  if (!any(hit)) {
    return(0)
  }
  sum(as.numeric(cnt_vec[idx[hit]]))
}

.weight_bio_backoff_spec <- function(active_subranks) {
  base_specs <- list(
    list(
      name = "domain",
      ord = 1,
      samp_col = "sample_organism_01_domain",
      cand_col = "candidate_organism_01_domain"
    ),
    list(
      name = "kingdom",
      ord = 2,
      samp_col = "sample_organism_02_kingdom",
      cand_col = "candidate_organism_02_kingdom"
    ),
    list(
      name = "phylum",
      ord = 3,
      samp_col = "sample_organism_03_phylum",
      cand_col = "candidate_organism_03_phylum"
    ),
    list(
      name = "class",
      ord = 4,
      samp_col = "sample_organism_04_class",
      cand_col = "candidate_organism_04_class"
    ),
    list(
      name = "order",
      ord = 5,
      samp_col = "sample_organism_05_order",
      cand_col = "candidate_organism_05_order"
    ),
    list(
      name = "family",
      ord = 6,
      samp_col = "sample_organism_06_family",
      cand_col = "candidate_organism_06_family"
    ),
    list(
      name = "tribe",
      ord = 7,
      samp_col = "sample_organism_07_tribe",
      cand_col = "candidate_organism_07_tribe"
    ),
    list(
      name = "genus",
      ord = 8,
      samp_col = "sample_organism_08_genus",
      cand_col = "candidate_organism_08_genus"
    ),
    list(
      name = "species",
      ord = 9,
      samp_col = "sample_organism_09_species",
      cand_col = "candidate_organism_09_species"
    ),
    list(
      name = "variety",
      ord = 10,
      samp_col = "sample_organism_10_varietas",
      cand_col = "candidate_organism_10_varietas"
    )
  )
  if (length(active_subranks) > 0L) {
    sub_ord <- c(
      candidate_organism_05_1_infraorder = 5.5,
      candidate_organism_06_1_subfamily = 6.5,
      candidate_organism_07_1_subtribe = 7.5,
      candidate_organism_08_1_subgenus = 8.5,
      candidate_organism_09_1_subspecies = 9.5
    )
    sub_name <- c(
      candidate_organism_05_1_infraorder = "infraorder",
      candidate_organism_06_1_subfamily = "subfamily",
      candidate_organism_07_1_subtribe = "subtribe",
      candidate_organism_08_1_subgenus = "subgenus",
      candidate_organism_09_1_subspecies = "subspecies"
    )
    for (sp in active_subranks) {
      base_specs[[length(base_specs) + 1L]] <- list(
        name = unname(sub_name[[sp$cand_col]]),
        ord = unname(sub_ord[[sp$cand_col]]),
        samp_col = sp$samp_col,
        cand_col = sp$cand_col
      )
    }
  }
  base_specs[order(vapply(base_specs, `[[`, numeric(1L), "ord"))]
}

.compute_effective_bio_rank_scores <- function(
  member_lineage,
  rank_scores,
  active_subranks,
  rank_counts,
  pseudocount,
  min_rank = DEFAULT_SOP_COVERAGE_MIN_RANK,
  residual = DEFAULT_SOP_COVERAGE_RESIDUAL
) {
  specs <- .weight_bio_backoff_spec(active_subranks)
  n_specs <- length(specs)
  base_w <- vapply(
    specs,
    function(sp) {
      val <- rank_scores[[sp$name]]
      if (is.null(val)) NA_real_ else as.numeric(val)
    },
    numeric(1L)
  )
  names(base_w) <- vapply(specs, `[[`, character(1L), "name")
  eff_w <- base_w

  if (!is.finite(pseudocount) || pseudocount <= 0) {
    return(eff_w)
  }

  min_ord <- switch(
    min_rank,
    class = 4,
    order = 5,
    family = 6,
    tribe = 7,
    genus = 8,
    4
  )
  ords <- vapply(specs, `[[`, numeric(1L), "ord")
  eligible <- integer(0L)
  for (i in seq_len(n_specs)) {
    if (ords[[i]] < min_ord || ords[[i]] > 9 || is.na(base_w[[i]])) {
      next
    }
    nm <- specs[[i]]$name
    val <- member_lineage[[nm]]
    if (
      !is.null(val) &&
        !is.na(val) &&
        nzchar(trimws(as.character(val))) &&
        val != "ND" &&
        val != "notClassified"
    ) {
      eligible <- c(eligible, i)
    }
  }

  if (length(eligible) >= 2L) {
    eff_w[eligible[length(eligible)]] <- base_w[eligible[length(eligible)]]
    for (k in seq(from = length(eligible), to = 2L, by = -1L)) {
      i_hi <- eligible[[k]]
      i_lo <- eligible[[k - 1L]]
      nm_hi <- specs[[i_hi]]$name
      n_hi <- .weight_bio_token_count(
        member_lineage[[nm_hi]],
        rank_counts[[nm_hi]]
      )
      rho_hi <- n_hi / (n_hi + pseudocount)
      delta <- max(0, base_w[[i_hi]] - base_w[[i_lo]])
      eff_w[[i_lo]] <- eff_w[[i_hi]] -
        delta * (residual + (1 - residual) * rho_hi)
    }
  }
  eff_w
}

.weight_bio_split_member_lineages <- function(sample_row, specs) {
  rank_names <- vapply(specs, `[[`, character(1L), "name")
  toks_list <- stats::setNames(
    lapply(specs, function(sp) {
      .weight_bio_split_rank_tokens(sample_row[[sp$samp_col]])
    }),
    rank_names
  )
  org_toks <- .weight_bio_split_rank_tokens(sample_row[[
    "sample_organism_name"
  ]])
  lens <- lengths(toks_list)
  n_members <- max(1L, length(org_toks), max(lens))
  members <- vector("list", n_members)
  for (m in seq_len(n_members)) {
    lin <- stats::setNames(rep(NA_character_, length(rank_names)), rank_names)
    for (nm in rank_names) {
      tk <- toks_list[[nm]]
      ln <- length(tk)
      if (ln == 1L) {
        lin[[nm]] <- tk[[1L]]
      } else if (ln == n_members) {
        lin[[nm]] <- tk[[m]]
      } else if (ln > 1L) {
        raw_v <- sample_row[[specs[[which(rank_names == nm)]]$samp_col]]
        lin[[nm]] <- if (is.null(raw_v) || is.na(raw_v)) {
          NA_character_
        } else {
          as.character(raw_v[[1L]])
        }
      }
    }
    members[[m]] <- lin
  }
  members
}

.weight_bio_score_ranks_backoff <- function(
  df2,
  rank_scores,
  active_subranks,
  rank_counts,
  pseudocount,
  min_rank,
  residual
) {
  n_df2 <- nrow(df2)
  specs <- .weight_bio_backoff_spec(active_subranks)
  n_specs <- length(specs)
  rank_names <- vapply(specs, `[[`, character(1L), "name")
  cand_cols <- vapply(specs, `[[`, character(1L), "cand_col")
  samp_cols <- vapply(specs, `[[`, character(1L), "samp_col")

  valid_pair <- !is.na(df2$sample_organism_name) &
    df2$sample_organism_name != "ND" &
    !is.na(df2$candidate_organism_name) &
    df2$candidate_organism_name != "notClassified"
  is_biota <- valid_pair &
    !is.na(df2$candidate_organism_01_domain) &
    df2$candidate_organism_01_domain == "Biota"

  sc_bio <- rep(NA_real_, n_df2)
  occ <- rep(NA_character_, n_df2)

  # Precompute effective weights per unique sample_organism_name
  u_so <- unique(df2$sample_organism_name[valid_pair & !is_biota])
  base_min_w <- as.numeric(rank_scores[[min_rank]])
  for (so in u_so) {
    rows_so <- which(valid_pair & !is_biota & df2$sample_organism_name == so)
    if (length(rows_so) == 0L) {
      next
    }
    r1 <- rows_so[[1L]]
    s_row <- c(
      list(sample_organism_name = so),
      stats::setNames(
        lapply(samp_cols, function(cn) df2[[cn]][[r1]]),
        samp_cols
      )
    )
    members <- .weight_bio_split_member_lineages(s_row, specs)
    eff_list <- lapply(members, function(mem) {
      .compute_effective_bio_rank_scores(
        member_lineage = mem,
        rank_scores = rank_scores,
        active_subranks = active_subranks,
        rank_counts = rank_counts,
        pseudocount = pseudocount,
        min_rank = min_rank,
        residual = residual
      )
    })

    # Log notable backoff shifts once per sample organism
    max_min_w <- max(vapply(
      eff_list,
      function(ew) {
        v <- ew[[min_rank]]
        if (is.na(v)) -Inf else v
      },
      numeric(1L)
    ))
    if (
      is.finite(max_min_w) &&
        is.finite(base_min_w) &&
        (max_min_w - base_min_w) >= 0.05
    ) {
      best_m <- which.max(vapply(
        eff_list,
        function(ew) {
          v <- ew[[min_rank]]
          if (is.na(v)) -Inf else v
        },
        numeric(1L)
      ))
      ew_b <- eff_list[[best_m]]
      log_info(
        "[weight_bio] SOP-coverage backoff for %s (m=%g, min_rank=%s, eps=%g): class=%.3f, order=%.3f, family=%.3f, genus=%.3f, species=%.3f",
        so,
        pseudocount,
        min_rank,
        residual,
        ew_b[["class"]],
        ew_b[["order"]],
        ew_b[["family"]],
        ew_b[["genus"]],
        ew_b[["species"]]
      )
    }

    n_so <- length(rows_so)
    best_sc <- rep.int(0, n_so)
    best_occ <- rep.int(NA_character_, n_so)

    for (m in seq_along(members)) {
      mem <- members[[m]]
      ew <- eff_list[[m]]
      for (idx in seq_len(n_specs)) {
        nm <- rank_names[[idx]]
        w_val <- ew[[nm]]
        s_val <- mem[[nm]]
        if (
          is.na(w_val) ||
            w_val <= 0 ||
            is.na(s_val) ||
            !nzchar(s_val) ||
            s_val == "ND" ||
            s_val == "notClassified"
        ) {
          next
        }
        c_vec <- df2[[cand_cols[[idx]]]][rows_so]
        c_ok <- which(!is.na(c_vec) & c_vec != "notClassified")
        if (length(c_ok) == 0L) {
          next
        }
        hit_rel <- stri_detect_token(str = s_val, pattern = c_vec[c_ok])
        if (!any(hit_rel)) {
          next
        }
        hit_pos <- c_ok[hit_rel]
        # Upgrade strictly higher score, or tie at finer rank (specs sorted coarse -> fine)
        better <- w_val >= best_sc[hit_pos]
        if (any(better)) {
          upd <- hit_pos[better]
          best_sc[upd] <- w_val
          best_occ[upd] <- as.character(c_vec[upd])
        }
      }
    }
    sc_bio[rows_so] <- best_sc
    occ[rows_so] <- best_occ
  }

  sc_bio[is_biota] <- rank_scores$biota
  occ[is_biota] <- "Biota"

  keep_occ <- which(!is.na(occ))
  tidytable::tidytable(
    sample_organism_name = df2$sample_organism_name[keep_occ],
    candidate_organism_name = df2$candidate_organism_name[keep_occ],
    score_biological = sc_bio[keep_occ],
    candidate_structure_organism_occurrence_closest = occ[keep_occ]
  )
}

.weight_bio_score_ranks <- function(
  df2,
  rank_scores,
  active_subranks,
  rank_counts = NULL,
  sop_coverage_pseudocount = 0,
  sop_coverage_min_rank = DEFAULT_SOP_COVERAGE_MIN_RANK,
  sop_coverage_residual = DEFAULT_SOP_COVERAGE_RESIDUAL
) {
  n_df2 <- nrow(df2)
  if (n_df2 == 0L) {
    return(tidytable::tidytable(
      sample_organism_name = character(0L),
      candidate_organism_name = character(0L),
      score_biological = numeric(0L),
      candidate_structure_organism_occurrence_closest = character(0L)
    ))
  }

  if (
    is.finite(sop_coverage_pseudocount) &&
      sop_coverage_pseudocount > 0 &&
      !is.null(rank_counts)
  ) {
    return(.weight_bio_score_ranks_backoff(
      df2 = df2,
      rank_scores = rank_scores,
      active_subranks = active_subranks,
      rank_counts = rank_counts,
      pseudocount = sop_coverage_pseudocount,
      min_rank = sop_coverage_min_rank,
      residual = sop_coverage_residual
    ))
  }

  valid_pair <- !is.na(df2$sample_organism_name) &
    df2$sample_organism_name != "ND" &
    !is.na(df2$candidate_organism_name) &
    df2$candidate_organism_name != "notClassified"

  score_level <- function(cand_col, samp_col, w_val) {
    res <- rep(NA_real_, n_df2)
    res[valid_pair] <- 0
    mask <- which(
      valid_pair &
        !is.na(cand_col) &
        cand_col != "notClassified" &
        !is.na(samp_col) &
        samp_col != "notClassified"
    )
    if (length(mask) > 0L) {
      res[mask] <- as.integer(stri_detect_token(
        str = samp_col[mask],
        pattern = cand_col[mask]
      )) *
        w_val
    }
    res
  }

  core_specs <- list(
    list(
      cand_col = "candidate_organism_01_domain",
      samp_col = "sample_organism_01_domain",
      score = rank_scores$domain
    ),
    list(
      cand_col = "candidate_organism_02_kingdom",
      samp_col = "sample_organism_02_kingdom",
      score = rank_scores$kingdom
    ),
    list(
      cand_col = "candidate_organism_03_phylum",
      samp_col = "sample_organism_03_phylum",
      score = rank_scores$phylum
    ),
    list(
      cand_col = "candidate_organism_04_class",
      samp_col = "sample_organism_04_class",
      score = rank_scores$class
    ),
    list(
      cand_col = "candidate_organism_05_order",
      samp_col = "sample_organism_05_order",
      score = rank_scores$order
    ),
    list(
      cand_col = "candidate_organism_06_family",
      samp_col = "sample_organism_06_family",
      score = rank_scores$family
    ),
    list(
      cand_col = "candidate_organism_07_tribe",
      samp_col = "sample_organism_07_tribe",
      score = rank_scores$tribe
    ),
    list(
      cand_col = "candidate_organism_08_genus",
      samp_col = "sample_organism_08_genus",
      score = rank_scores$genus
    ),
    list(
      cand_col = "candidate_organism_09_species",
      samp_col = "sample_organism_09_species",
      score = rank_scores$species
    ),
    list(
      cand_col = "candidate_organism_10_varietas",
      samp_col = "sample_organism_10_varietas",
      score = rank_scores$variety
    )
  )

  core_scores <- lapply(core_specs, function(sp) {
    score_level(df2[[sp$cand_col]], df2[[sp$samp_col]], sp$score)
  })
  sr_scores <- lapply(active_subranks, function(sp) {
    score_level(df2[[sp$cand_col]], df2[[sp$samp_col]], sp$score)
  })
  sc_bio <- do.call(pmax, c(core_scores, sr_scores, list(na.rm = TRUE)))

  # Biota is taxonomic evidence only relative to a known sample organism
  is_biota <- valid_pair &
    !is.na(df2$candidate_organism_01_domain) &
    df2$candidate_organism_01_domain == "Biota"
  sc_bio[is_biota] <- rank_scores$biota

  occ <- rep(NA_character_, n_df2)
  subrank_order <- c(
    candidate_organism_05_1_infraorder = 5.5,
    candidate_organism_06_1_subfamily = 6.5,
    candidate_organism_07_1_subtribe = 7.5,
    candidate_organism_08_1_subgenus = 8.5,
    candidate_organism_09_1_subspecies = 9.5
  )
  all_specs <- c(core_specs, active_subranks)
  all_scores <- c(core_scores, sr_scores)
  rank_keys <- c(
    seq_along(core_specs),
    unname(subrank_order[vapply(
      active_subranks,
      `[[`,
      character(1L),
      "cand_col"
    )])
  )
  for (idx in order(rank_keys)) {
    sp <- all_specs[[idx]]
    s_i <- all_scores[[idx]]
    m_i <- !is.na(sc_bio) & !is.na(s_i) & s_i > 0 & s_i == sc_bio
    occ[m_i] <- as.character(df2[[sp$cand_col]][m_i])
  }
  occ[is_biota] <- "Biota"

  keep_occ <- which(!is.na(occ))
  tidytable::tidytable(
    sample_organism_name = df2$sample_organism_name[keep_occ],
    candidate_organism_name = df2$candidate_organism_name[keep_occ],
    score_biological = sc_bio[keep_occ],
    candidate_structure_organism_occurrence_closest = occ[keep_occ]
  )
}

.weight_bio_attach_single <- function(
  annot_table_wei_bio,
  annot_table_wei_bio_init,
  df1
) {
  n_ann <- nrow(annot_table_wei_bio)
  if (nrow(annot_table_wei_bio_init) == 0L || nrow(df1) == 0L || n_ann == 0L) {
    return(list(
      score_biological = rep.int(NA_real_, n_ann),
      occ_closest = rep.int(NA_character_, n_ann)
    ))
  }
  if (anyDuplicated(annot_table_wei_bio_init$candidate_organism_name) > 0L) {
    ord_init <- order(
      -annot_table_wei_bio_init$score_biological,
      na.last = TRUE,
      method = "radix"
    )
    annot_table_wei_bio_init <- annot_table_wei_bio_init[ord_init, ]
  }
  m_d1 <- fastmatch::fmatch(
    df1$candidate_organism_name,
    annot_table_wei_bio_init$candidate_organism_name
  )
  d1_sc <- annot_table_wei_bio_init$score_biological[m_d1]
  d1_occ <- annot_table_wei_bio_init$candidate_structure_organism_occurrence_closest[
    m_d1
  ]
  ord_d1 <- order(-d1_sc, na.last = TRUE, method = "radix")
  ik_d1_ord <- df1$candidate_structure_inchikey_connectivity_layer[ord_d1]
  u_ik_d1 <- unique(ik_d1_ord)
  ik_d1_id <- match(ik_d1_ord, u_ik_d1)
  keep_ik <- !duplicated(ik_d1_id)
  win_d1 <- ord_d1[keep_ik]
  win_ik <- ik_d1_ord[keep_ik]
  m_bio <- match(
    annot_table_wei_bio$candidate_structure_inchikey_connectivity_layer,
    win_ik
  )
  list(
    score_biological = d1_sc[win_d1][m_bio],
    occ_closest = d1_occ[win_d1][m_bio]
  )
}

.weight_bio_attach_multi <- function(
  annot_table_wei_bio,
  annot_table_wei_bio_init,
  df1
) {
  n_ann <- nrow(annot_table_wei_bio)
  ann_ik_u <- df1$ann_ik_u
  ann_so_u <- df1$ann_so_u
  sop_ik_org <- df1$sop_ik_org
  if (
    nrow(annot_table_wei_bio_init) == 0L ||
      length(ann_ik_u) == 0L ||
      nrow(sop_ik_org) == 0L ||
      n_ann == 0L
  ) {
    return(list(
      score_biological = rep(NA_real_, n_ann),
      occ_closest = rep(NA_character_, n_ann)
    ))
  }

  ord_init <- order(
    -annot_table_wei_bio_init$score_biological,
    na.last = TRUE,
    method = "radix"
  )
  init_s <- annot_table_wei_bio_init[ord_init, ]

  u_so_all <- unique(c(ann_so_u, init_s$sample_organism_name))
  u_co_all <- unique(c(
    sop_ik_org$candidate_organism_name,
    init_s$candidate_organism_name
  ))
  u_ik_all <- unique(ann_ik_u)

  so_i <- fastmatch::fmatch(init_s$sample_organism_name, u_so_all)
  co_i <- fastmatch::fmatch(init_s$candidate_organism_name, u_co_all)
  n_co_all <- max(1L, length(u_co_all))
  k_init <- as.double(so_i - 1L) * n_co_all + co_i
  keep_u_init <- !duplicated(k_init)
  so_iu <- so_i[keep_u_init]
  co_iu <- co_i[keep_u_init]
  sc_iu <- init_s$score_biological[keep_u_init]
  occ_iu <- init_s$candidate_structure_organism_occurrence_closest[keep_u_init]

  sop_ik_id <- fastmatch::fmatch(
    sop_ik_org$candidate_structure_inchikey_connectivity_layer,
    u_ik_all
  )
  sop_co_id <- fastmatch::fmatch(sop_ik_org$candidate_organism_name, u_co_all)
  sop_ok <- which(!is.na(sop_ik_id) & !is.na(sop_co_id))
  if (length(sop_ok) == 0L) {
    return(list(
      score_biological = rep(NA_real_, n_ann),
      occ_closest = rep(NA_character_, n_ann)
    ))
  }
  sv_ik <- sop_ik_id[sop_ok]
  sv_co <- sop_co_id[sop_ok]
  ord_sv <- order(sv_ik, method = "radix")
  sv_ik_s <- sv_ik[ord_sv]
  sv_co_s <- sv_co[ord_sv]
  n_ik_all <- length(u_ik_all)
  ik_cnt <- tabulate(sv_ik_s, nbins = n_ik_all)
  ik_end <- cumsum(ik_cnt)
  ik_start <- ik_end - ik_cnt + 1L

  ann_ik_id <- fastmatch::fmatch(ann_ik_u, u_ik_all)
  ann_so_id <- fastmatch::fmatch(ann_so_u, u_so_all)
  n_so_all <- max(1L, length(u_so_all))

  init_by_so <- split(
    seq_along(so_iu),
    factor(so_iu, levels = seq_len(n_so_all))
  )
  iks_by_so <- split(ann_ik_id, factor(ann_so_id, levels = seq_len(n_so_all)))

  win_keys <- list()
  win_scs <- list()
  win_occs <- list()
  for (s_idx in seq_len(n_so_all)) {
    s_iks <- iks_by_so[[s_idx]]
    i_rows <- init_by_so[[s_idx]]
    if (length(s_iks) == 0L || length(i_rows) == 0L) {
      next
    }
    s_cnt <- ik_cnt[s_iks]
    has_s <- s_cnt > 0L
    if (!any(has_s)) {
      next
    }
    co_sc <- rep.int(NA_real_, n_co_all)
    co_occ <- rep.int(NA_character_, n_co_all)
    co_sc[co_iu[i_rows]] <- sc_iu[i_rows]
    co_occ[co_iu[i_rows]] <- occ_iu[i_rows]

    hits <- sequence(s_cnt[has_s], from = ik_start[s_iks[has_s]])
    h_sc <- co_sc[sv_co_s[hits]]
    valid_h <- which(!is.na(h_sc))
    if (length(valid_h) == 0L) {
      next
    }
    h_use <- hits[valid_h]
    sc_use <- h_sc[valid_h]
    ord_h <- order(-sc_use, na.last = TRUE, method = "radix")
    h_ord <- h_use[ord_h]
    ik_ord <- sv_ik_s[h_ord]
    keep_ik <- !duplicated(ik_ord)
    w_hits <- h_ord[keep_ik]
    w_iks <- ik_ord[keep_ik]

    win_keys[[length(win_keys) + 1L]] <- as.double(w_iks - 1L) *
      n_so_all +
      s_idx
    win_scs[[length(win_scs) + 1L]] <- sc_use[ord_h][keep_ik]
    win_occs[[length(win_occs) + 1L]] <- co_occ[sv_co_s[w_hits]]
  }

  if (length(win_keys) == 0L) {
    return(list(
      score_biological = rep(NA_real_, n_ann),
      occ_closest = rep(NA_character_, n_ann)
    ))
  }

  k_ikso_u <- unlist(win_keys, use.names = FALSE)
  win_sc <- unlist(win_scs, use.names = FALSE)
  win_occ <- unlist(win_occs, use.names = FALSE)

  m_ik_ann <- fastmatch::fmatch(
    annot_table_wei_bio$candidate_structure_inchikey_connectivity_layer,
    u_ik_all
  )
  m_so_ann <- fastmatch::fmatch(
    annot_table_wei_bio$sample_organism_name,
    u_so_all
  )
  k_ann <- as.double(m_ik_ann - 1L) * n_so_all + m_so_ann
  m_bio <- fastmatch::fmatch(k_ann, k_ikso_u)
  list(score_biological = win_sc[m_bio], occ_closest = win_occ[m_bio])
}

.weight_bio_attach_scores <- function(
  annotation_table_taxed,
  annot_table_wei_bio_init,
  df1,
  single_so_fast
) {
  annot_table_wei_bio <- tidytable::as_tidytable(as.list(
    annotation_table_taxed
  ))
  attached <- if (single_so_fast) {
    .weight_bio_attach_single(
      annot_table_wei_bio,
      annot_table_wei_bio_init,
      df1
    )
  } else {
    .weight_bio_attach_multi(
      annot_table_wei_bio,
      annot_table_wei_bio_init,
      df1
    )
  }

  drop_org_cols <- grep(
    "^(candidate_organism|sample_organism)",
    names(annot_table_wei_bio),
    value = TRUE
  )
  if (length(drop_org_cols) > 0L) {
    data.table::set(annot_table_wei_bio, j = drop_org_cols, value = NULL)
  }
  data.table::set(
    annot_table_wei_bio,
    j = "score_biological",
    value = attached$score_biological
  )
  data.table::set(
    annot_table_wei_bio,
    j = "candidate_structure_organism_occurrence_closest",
    value = attached$occ_closest
  )
  annot_table_wei_bio
}

.weight_bio_combine_spectral <- function(
  annot_table_wei_bio,
  weight_biological,
  weight_spectral,
  spectral_fusion,
  use_zodiac
) {
  n_ann <- nrow(annot_table_wei_bio)
  if (!"candidate_score_sirius_confidence" %in% names(annot_table_wei_bio)) {
    data.table::set(
      annot_table_wei_bio,
      j = "candidate_score_sirius_confidence",
      value = rep(NA_real_, n_ann)
    )
  }

  csi_num <- .as_numeric_dedup(annot_table_wei_bio$candidate_score_sirius_csi)
  zodiac_num <- if (
    isTRUE(use_zodiac) &&
      "candidate_score_sirius_zodiac" %in% names(annot_table_wei_bio)
  ) {
    .as_numeric_dedup(annot_table_wei_bio$candidate_score_sirius_zodiac)
  } else {
    NULL
  }
  conf_num <- .as_numeric_dedup(
    annot_table_wei_bio$candidate_score_sirius_confidence
  )
  has_conf <- !is.na(conf_num)
  sirius_tmp <- if (any(has_conf)) {
    out_s <- transform_score_sirius_csi(csi_num, zodiac_score = zodiac_num)
    conf_idx <- which(has_conf)
    out_s[conf_idx] <- if (!is.null(zodiac_num)) {
      z_c <- zodiac_num[conf_idx]
      ok_zc <- !is.na(z_c) & is.finite(z_c)
      res_c <- conf_num[conf_idx]
      if (any(ok_zc)) {
        res_c[ok_zc] <- res_c[ok_zc] * pmin(pmax(z_c[ok_zc], 0), 1)
      }
      res_c
    } else {
      conf_num[conf_idx]
    }
    out_s
  } else {
    transform_score_sirius_csi(csi_num, zodiac_score = zodiac_num)
  }
  sim_num <- .as_numeric_dedup(annot_table_wei_bio$candidate_score_similarity)

  pseudo_init <- corroborate_spectral_scores(
    s_sim = sim_num,
    s_sir = sirius_tmp,
    method = spectral_fusion
  )
  data.table::set(
    annot_table_wei_bio,
    j = "candidate_score_pseudo_initial",
    value = pseudo_init
  )
  data.table::set(
    annot_table_wei_bio,
    j = "score_weighted_bio",
    value = compute_weighted_sum(
      annot_table_wei_bio$score_biological,
      pseudo_init,
      weights = c(weight_biological, weight_spectral)
    )
  )
  annot_table_wei_bio
}

#' @noRd
.log_weight_bio_sop_coverage <- function(
  annotation_table_taxed,
  structure_organism_pairs_table,
  low_coverage_min = DEFAULT_SOP_LOW_COVERAGE_MIN_PAIRS
) {
  counts <- attr(structure_organism_pairs_table, "sop_taxonomy_counts")
  if (is.null(counts)) {
    sp_v <- if (
      is.data.frame(structure_organism_pairs_table) &&
        "organism_taxonomy_09species" %in%
          names(structure_organism_pairs_table)
    ) {
      structure_organism_pairs_table$organism_taxonomy_09species
    } else {
      NULL
    }
    ge_v <- if (
      is.data.frame(structure_organism_pairs_table) &&
        "organism_taxonomy_08genus" %in%
          names(structure_organism_pairs_table)
    ) {
      structure_organism_pairs_table$organism_taxonomy_08genus
    } else {
      NULL
    }
    counts <- .count_sop_pairs_by_rank(species_vec = sp_v, genus_vec = ge_v)
  }

  .summarize_sop_taxon_coverage(
    sample_taxa_df = annotation_table_taxed,
    species_counts = counts$species,
    genus_counts = counts$genus,
    low_coverage_min = low_coverage_min,
    stage = "weight_bio"
  )
}
