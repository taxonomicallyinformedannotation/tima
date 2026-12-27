#' @include coerce_utils.R
#' @include columns_utils.R
#' @include logs_utils.R
NULL

.build_csr_index <- function(vec) {
  ok <- which(!is.na(vec))
  if (length(ok) == 0L) {
    return(list(
      u_val = character(0),
      starts = integer(0),
      ends = integer(0),
      rows = integer(0),
      is_unique = TRUE
    ))
  }
  v_ok <- vec[ok]
  if (anyDuplicated(v_ok) == 0L) {
    invisible(fastmatch::fmatch("", v_ok))
    return(list(
      u_val = v_ok,
      rows = ok,
      is_unique = TRUE
    ))
  }
  ord <- order(v_ok, method = "radix")
  v_s <- v_ok[ord]
  r_s <- ok[ord]
  n_s <- length(v_s)
  new_g <- c(TRUE, v_s[-1L] != v_s[-n_s])
  starts <- which(new_g)
  ends <- c(starts[-1L] - 1L, n_s)
  u_val <- v_s[starts]
  invisible(fastmatch::fmatch("", u_val))
  list(
    u_val = u_val,
    starts = starts,
    ends = ends,
    rows = r_s,
    is_unique = FALSE
  )
}

.query_csr_index <- function(csr, keys) {
  if (length(keys) == 0L || length(csr$u_val) == 0L) {
    return(integer(0))
  }
  m <- fastmatch::fmatch(keys, csr$u_val)
  m <- m[!is.na(m)]
  if (length(m) == 0L) {
    return(integer(0))
  }
  if (csr$is_unique) {
    return(csr$rows[m])
  }
  st <- csr$starts[m]
  en <- csr$ends[m]
  lens <- en - st + 1L
  if (all(lens == 1L)) {
    return(csr$rows[st])
  }
  csr$rows[sequence(lens, from = st)]
}

.extract_structure_keys <- function(df) {
  inchikey_cols <- c(
    "candidate_structure_inchikey_connectivity_layer",
    "structure_inchikey_connectivity_layer"
  )
  smiles_cols <- c(
    "candidate_structure_smiles_no_stereo",
    "structure_smiles_no_stereo"
  )

  present_inchikey_cols <- intersect(inchikey_cols, names(df))
  present_smiles_cols <- intersect(smiles_cols, names(df))

  inchikey <- unique(unlist(
    lapply(present_inchikey_cols, function(col) {
      u <- unique(df[[col]])
      u[!is.na(u)]
    }),
    use.names = FALSE
  )) %||%
    character()

  smiles <- unique(unlist(
    lapply(present_smiles_cols, function(col) {
      u <- unique(df[[col]])
      u[!is.na(u)]
    }),
    use.names = FALSE
  )) %||%
    character()

  list(inchikey = inchikey, smiles = smiles)
}

#' Resolve candidate structure identifiers against the stereo library
#'
#' @description Fills `candidate_structure_smiles_no_stereo`,
#'     `candidate_structure_inchikey_no_stereo` and
#'     `candidate_structure_inchikey_connectivity_layer` from the stereo
#'     library, most specific key first:
#'     1. exact `smiles_no_stereo`;
#'     2. `inchikey_no_stereo` (connectivity + protonation), for rows without
#'        a library SMILES match;
#'     3. connectivity layer, only for rows that have neither a SMILES nor a
#'        no-stereo InChIKey (e.g. SIRIUS annotations).
#'     A row that carries its own SMILES or no-stereo InChIKey is never
#'     replaced by another structure that only shares its connectivity layer,
#'     since that would change protonation state, formula and exact mass.
#'
#' @param df Annotation table.
#' @param stereo_i_conn Library rows keyed by connectivity layer.
#' @param stereo_s Library rows keyed by `smiles_no_stereo`.
#'
#' @return `df` with the three identifier columns resolved.
#' @keywords internal
.resolve_structure_identifiers <- function(df, stereo_i_conn, stereo_s) {
  .lookup <- function(keys, ref_keys, ref_vals) {
    ref_vals[fastmatch::fmatch(keys, ref_keys)]
  }
  .fill <- function(current, candidate, rows) {
    rows <- rows & !is.na(candidate)
    current[rows] <- candidate[rows]
    current
  }

  smiles <- df$candidate_structure_smiles_no_stereo
  no_stereo <- df$candidate_structure_inchikey_no_stereo
  conn <- df$candidate_structure_inchikey_connectivity_layer
  n <- nrow(df)
  if (is.null(smiles)) {
    smiles <- rep.int(NA_character_, n)
  }
  if (is.null(no_stereo)) {
    no_stereo <- rep.int(NA_character_, n)
  }
  if (is.null(conn)) {
    conn <- rep.int(NA_character_, n)
  }

  had_smiles <- !is.na(smiles)
  had_no_stereo <- !is.na(no_stereo)

  if (nrow(stereo_s) > 0L) {
    s_conn <- .lookup(
      smiles,
      stereo_s$candidate_structure_smiles_no_stereo,
      stereo_s$candidate_structure_inchikey_connectivity_layer_s
    )
    s_ns <- .lookup(
      smiles,
      stereo_s$candidate_structure_smiles_no_stereo,
      stereo_s$candidate_structure_inchikey_no_stereo_s
    )
    matched_s <- !is.na(s_ns) | !is.na(s_conn)
    conn <- .fill(conn, s_conn, matched_s)
    no_stereo <- .fill(no_stereo, s_ns, matched_s)

    ns_rows <- !matched_s & !is.na(no_stereo) & is.na(smiles)
    if (any(ns_rows)) {
      smiles <- .fill(
        smiles,
        .lookup(
          no_stereo,
          stereo_s$candidate_structure_inchikey_no_stereo_s,
          stereo_s$candidate_structure_smiles_no_stereo
        ),
        ns_rows
      )
    }
  }

  if (nrow(stereo_i_conn) > 0L) {
    ic_rows <- !had_smiles & !had_no_stereo & is.na(no_stereo)
    if (any(ic_rows)) {
      smiles <- .fill(
        smiles,
        .lookup(
          conn,
          stereo_i_conn$candidate_structure_inchikey_connectivity_layer,
          stereo_i_conn$candidate_structure_smiles_no_stereo_ic
        ),
        ic_rows & is.na(smiles)
      )
      no_stereo <- .fill(
        no_stereo,
        .lookup(
          conn,
          stereo_i_conn$candidate_structure_inchikey_connectivity_layer,
          stereo_i_conn$candidate_structure_inchikey_no_stereo_ic
        ),
        ic_rows
      )
    }
  }

  df$candidate_structure_smiles_no_stereo <- smiles
  df$candidate_structure_inchikey_no_stereo <- no_stereo
  df$candidate_structure_inchikey_connectivity_layer <- conn
  df
}

.build_structure_keys <- function(df) {
  if (nrow(df) == 0L) {
    return(tidytable::tidytable(
      candidate_structure_inchikey_no_stereo = character(0),
      candidate_structure_inchikey_connectivity_layer = character(0)
    ))
  }

  ns_col <- df$candidate_structure_inchikey_no_stereo
  cl_col <- df$candidate_structure_inchikey_connectivity_layer
  u_ns <- unique(ns_col)
  u_cl <- unique(cl_col)
  ns_id <- fastmatch::fmatch(ns_col, u_ns)
  cl_id <- fastmatch::fmatch(cl_col, u_cl)
  pair_code <- (as.double(ns_id) - 1) *
    as.double(max(1L, length(u_cl))) +
    as.double(cl_id)
  u_pair_code <- unique(pair_code)
  first_pos <- fastmatch::fmatch(u_pair_code, pair_code)
  row_to_sk <- fastmatch::fmatch(pair_code, u_pair_code)

  out <- tidytable::tidytable(
    candidate_structure_inchikey_no_stereo = ns_col[first_pos],
    candidate_structure_inchikey_connectivity_layer = cl_col[first_pos]
  )
  attr(out, "row_to_sk") <- row_to_sk
  out
}

.build_stereo_bridge <- function(stereo_k, tax_cla, tax_npc) {
  # Each key borrows the classes of one of its stereoisomers: the first one
  # that has some, as many libraries list structures without class
  prefer_classified <- function(key, value, classified) {
    ord <- order(!(value %in% classified))
    value[ord][match(unique(key[!is.na(key)]), key[ord])]
  }
  classified_keys <- function(tax, key) {
    classes <- as.data.frame(tax)[setdiff(names(tax), key)]
    has_class <- vapply(
      classes,
      function(x) !is.na(x) & !x %in% c("", "notClassified"),
      logical(nrow(tax))
    )
    tax[[key]][rowSums(matrix(has_class, nrow = nrow(tax))) > 0L]
  }
  keys_cla <- classified_keys(tax_cla, "candidate_structure_inchikey")
  keys_npc <- classified_keys(tax_npc, "candidate_structure_smiles")
  bridge <- function(key) {
    tidytable::tidytable(
      key = unique(key[!is.na(key)]),
      .bridge_inchikey = prefer_classified(
        key,
        stereo_k$structure_inchikey,
        keys_cla
      ),
      .bridge_smiles = prefer_classified(
        key,
        stereo_k$structure_smiles,
        keys_npc
      )
    )
  }
  list(
    by_no_stereo = bridge(stereo_k$structure_inchikey_no_stereo) |>
      tidytable::rename(candidate_structure_inchikey_no_stereo = key),
    by_connectivity = bridge(stereo_k$structure_inchikey_connectivity_layer) |>
      tidytable::rename(candidate_structure_inchikey_connectivity_layer = key)
  )
}

.make_structure_lookup_key <- function(no_stereo, connectivity_layer) {
  no_stereo <- as.character(no_stereo)
  connectivity_layer <- as.character(connectivity_layer)
  key_sep <- "\u001f"

  inv_ns <- is.na(no_stereo) |
    !nzchar(no_stereo) |
    no_stereo == "NA" |
    no_stereo == "null"
  inv_cl <- is.na(connectivity_layer) |
    !nzchar(connectivity_layer) |
    connectivity_layer == "NA" |
    connectivity_layer == "null"

  res <- paste0(no_stereo, key_sep, connectivity_layer)
  res[inv_ns | inv_cl] <- NA_character_
  res
}

.build_structure_key_lookup_fast <- function(
  structure_keys,
  met_lookup,
  nam_lookup,
  stereo_bridge,
  tax_cla,
  tax_npc,
  allowed_inchikey_no_stereo = NULL
) {
  if (nrow(structure_keys) == 0L) {
    return(tidytable::tidytable(
      candidate_structure_inchikey_no_stereo = character(0),
      candidate_structure_inchikey_connectivity_layer = character(0),
      .structure_key = character(0)
    ))
  }

  sk_inchikey_no_stereo <- structure_keys$candidate_structure_inchikey_no_stereo
  sk_connectivity <- structure_keys$candidate_structure_inchikey_connectivity_layer
  sk_ns_lookup <- if (!is.null(allowed_inchikey_no_stereo)) {
    in_allowed <- fastmatch::fmatch(
      sk_inchikey_no_stereo,
      allowed_inchikey_no_stereo,
      nomatch = 0L
    ) >
      0L
    ifelse(in_allowed, sk_inchikey_no_stereo, NA_character_)
  } else {
    sk_inchikey_no_stereo
  }

  lookup_tbl <- tidytable::tidytable(
    candidate_structure_inchikey_no_stereo = sk_inchikey_no_stereo,
    candidate_structure_inchikey_connectivity_layer = sk_connectivity,
    .structure_key = .make_structure_lookup_key(
      sk_inchikey_no_stereo,
      sk_connectivity
    )
  )

  .slice_lk_col <- function(col_vec, idx, n_out) {
    if (is.null(col_vec)) {
      res <- rep.int(NA_character_, n_out)
      attr(res, "normalized") <- TRUE
      return(res)
    }
    res <- col_vec[idx]
    if (isTRUE(attr(col_vec, "normalized"))) {
      attr(res, "normalized") <- TRUE
    }
    res
  }
  n_sk <- nrow(lookup_tbl)
  na_norm <- rep.int(NA_character_, n_sk)
  attr(na_norm, "normalized") <- TRUE

  # Metabolite lookup (formula + exact mass) - keyed by inchikey_no_stereo
  if (nrow(met_lookup) > 0L) {
    idx <- fastmatch::fmatch(
      sk_ns_lookup,
      met_lookup$candidate_structure_inchikey_no_stereo
    )
    lookup_tbl$.enr_candidate_structure_molecular_formula <- .slice_lk_col(
      met_lookup$.lk_molecular_formula,
      idx,
      n_sk
    )
    lookup_tbl$.enr_candidate_structure_exact_mass <- .slice_lk_col(
      met_lookup$.lk_exact_mass,
      idx,
      n_sk
    )
  } else {
    lookup_tbl$.enr_candidate_structure_molecular_formula <- na_norm
    lookup_tbl$.enr_candidate_structure_exact_mass <- na_norm
  }

  # Name/tag/xlogp lookup - keyed by inchikey_no_stereo
  if (nrow(nam_lookup) > 0L) {
    idx <- fastmatch::fmatch(
      sk_ns_lookup,
      nam_lookup$candidate_structure_inchikey_no_stereo
    )
    lookup_tbl$.enr_candidate_structure_name <- .slice_lk_col(
      nam_lookup$.lk_name,
      idx,
      n_sk
    )
    lookup_tbl$.enr_candidate_structure_tag <- .slice_lk_col(
      nam_lookup$.lk_tag,
      idx,
      n_sk
    )
    lookup_tbl$.enr_candidate_structure_xlogp <- .slice_lk_col(
      nam_lookup$.lk_xlogp,
      idx,
      n_sk
    )
  } else {
    lookup_tbl$.enr_candidate_structure_name <- na_norm
    lookup_tbl$.enr_candidate_structure_tag <- na_norm
    lookup_tbl$.enr_candidate_structure_xlogp <- na_norm
  }

  # Stereo bridge: no-stereo InChIKey first, connectivity layer only for
  # keys without a no-stereo match, so a protonation variant does not take
  # the classification of another structure with the same skeleton.
  bridge_ns <- stereo_bridge$by_no_stereo
  bridge_cl <- stereo_bridge$by_connectivity
  idx_ns <- fastmatch::fmatch(
    sk_inchikey_no_stereo,
    bridge_ns$candidate_structure_inchikey_no_stereo
  )
  idx_cl <- fastmatch::fmatch(
    sk_connectivity,
    bridge_cl$candidate_structure_inchikey_connectivity_layer
  )
  use_cl <- is.na(idx_ns) & is.na(sk_inchikey_no_stereo)
  lookup_tbl$.bridge_inchikey <- bridge_ns$.bridge_inchikey[idx_ns]
  lookup_tbl$.bridge_smiles <- bridge_ns$.bridge_smiles[idx_ns]
  lookup_tbl$.bridge_inchikey[use_cl] <- bridge_cl$.bridge_inchikey[
    idx_cl[use_cl]
  ]
  lookup_tbl$.bridge_smiles[use_cl] <- bridge_cl$.bridge_smiles[idx_cl[use_cl]]

  # ClassyFire taxonomy - keyed by full inchikey (via .bridge_inchikey)
  if (
    nrow(tax_cla) > 0L && "candidate_structure_inchikey" %in% names(tax_cla)
  ) {
    idx <- fastmatch::fmatch(
      lookup_tbl$.bridge_inchikey,
      tax_cla$candidate_structure_inchikey
    )
    lookup_tbl$.enr_candidate_structure_tax_cla_chemontid <- .slice_lk_col(
      tax_cla$candidate_structure_tax_cla_chemontid_i,
      idx,
      n_sk
    )
    lookup_tbl$.enr_candidate_structure_tax_cla_01kin <- .slice_lk_col(
      tax_cla$candidate_structure_tax_cla_01kin_i,
      idx,
      n_sk
    )
    lookup_tbl$.enr_candidate_structure_tax_cla_02sup <- .slice_lk_col(
      tax_cla$candidate_structure_tax_cla_02sup_i,
      idx,
      n_sk
    )
    lookup_tbl$.enr_candidate_structure_tax_cla_03cla <- .slice_lk_col(
      tax_cla$candidate_structure_tax_cla_03cla_i,
      idx,
      n_sk
    )
    lookup_tbl$.enr_candidate_structure_tax_cla_04dirpar <- .slice_lk_col(
      tax_cla$candidate_structure_tax_cla_04dirpar_i,
      idx,
      n_sk
    )
  } else {
    lookup_tbl$.enr_candidate_structure_tax_cla_chemontid <- na_norm
    lookup_tbl$.enr_candidate_structure_tax_cla_01kin <- na_norm
    lookup_tbl$.enr_candidate_structure_tax_cla_02sup <- na_norm
    lookup_tbl$.enr_candidate_structure_tax_cla_03cla <- na_norm
    lookup_tbl$.enr_candidate_structure_tax_cla_04dirpar <- na_norm
  }

  # NPClassifier taxonomy - keyed by smiles (via .bridge_smiles)
  if (nrow(tax_npc) > 0L && "candidate_structure_smiles" %in% names(tax_npc)) {
    idx <- fastmatch::fmatch(
      lookup_tbl$.bridge_smiles,
      tax_npc$candidate_structure_smiles
    )
    lookup_tbl$.enr_candidate_structure_tax_npc_01pat <- .slice_lk_col(
      tax_npc$candidate_structure_tax_npc_01pat_s,
      idx,
      n_sk
    )
    lookup_tbl$.enr_candidate_structure_tax_npc_02sup <- .slice_lk_col(
      tax_npc$candidate_structure_tax_npc_02sup_s,
      idx,
      n_sk
    )
    lookup_tbl$.enr_candidate_structure_tax_npc_03cla <- .slice_lk_col(
      tax_npc$candidate_structure_tax_npc_03cla_s,
      idx,
      n_sk
    )
  } else {
    lookup_tbl$.enr_candidate_structure_tax_npc_01pat <- na_norm
    lookup_tbl$.enr_candidate_structure_tax_npc_02sup <- na_norm
    lookup_tbl$.enr_candidate_structure_tax_npc_03cla <- na_norm
  }

  lookup_tbl
}


.trim_non_empty_fast <- function(x) {
  res <- as.character(x)
  if (length(res) == 0L) {
    return(res)
  }
  u_x <- unique(res)
  u_t <- trimws(u_x)
  u_t[is.na(u_t) | !nzchar(u_t)] <- NA_character_
  if (identical(u_t, u_x)) {
    return(res)
  }
  u_t[fastmatch::fmatch(res, u_x)]
}

.collapse_delimited_lookup <- function(
  grp_id,
  n_grp,
  vals,
  ignore_case = FALSE,
  sep = " $ ",
  na_default = NA_character_
) {
  out <- rep(na_default, n_grp)
  ok <- which(!is.na(vals))
  if (length(ok) == 0L) {
    return(out)
  }
  v_ok <- as.character(vals[ok])
  u_v <- unique(v_ok)
  u_trim <- trimws(u_v)
  v_trim <- if (identical(u_trim, u_v)) {
    v_ok
  } else {
    u_trim[fastmatch::fmatch(v_ok, u_v)]
  }
  nz <- nzchar(v_trim)
  if (!any(nz)) {
    return(out)
  }
  g_ok <- grp_id[ok[nz]]
  v_trim <- v_trim[nz]

  dedup_val <- if (ignore_case) {
    u_t <- unique(v_trim)
    u_low <- tolower(u_t)
    u_low[fastmatch::fmatch(v_trim, u_t)]
  } else {
    v_trim
  }
  u_dv <- unique(dedup_val)
  dv_id <- fastmatch::fmatch(dedup_val, u_dv)
  n_dv <- length(u_dv)
  gv_key <- as.double(g_ok - 1L) * n_dv + dv_id
  keep <- !duplicated(gv_key)
  g_ok <- g_ok[keep]
  v_trim <- v_trim[keep]

  if (!is.unsorted(g_ok)) {
    g_ord <- g_ok
    v_ord <- v_trim
  } else {
    ord <- order(g_ok, method = "radix")
    g_ord <- g_ok[ord]
    v_ord <- v_trim[ord]
  }

  n_m <- length(g_ord)
  new_g <- if (n_m > 1L) c(TRUE, g_ord[-1L] != g_ord[-n_m]) else TRUE
  r_m <- seq_len(n_m) - cummax(ifelse(new_g, seq_len(n_m), 0L)) + 1L
  max_r <- max(r_m)

  idx1 <- which(r_m == 1L)
  u_g <- g_ord[idx1]
  acc <- v_ord[idx1]
  if (max_r > 1L) {
    acc <- Reduce(
      function(cur_acc, k) {
        idx_k <- which(r_m == k)
        pos_k <- fastmatch::fmatch(g_ord[idx_k], u_g)
        cur_acc[pos_k] <- paste(cur_acc[pos_k], v_ord[idx_k], sep = sep)
        cur_acc
      },
      2L:max_r,
      init = acc
    )
  }
  out[u_g] <- acc
  out
}

.resolve_numeric_lookup <- function(grp_id, n_grp, vals, tolerance = 1e-8) {
  out <- rep(NA_character_, n_grp)
  ok_str <- which(!is.na(vals))
  if (length(ok_str) == 0L) {
    return(out)
  }
  v_chr <- as.character(vals[ok_str])
  nums <- .parse_numeric_vector(v_chr)
  fin <- which(!is.na(nums) & is.finite(nums))
  if (length(fin) == 0L) {
    return(out)
  }
  g_ok <- grp_id[ok_str[fin]]
  v_ok <- nums[fin]

  first_pos <- which(!duplicated(g_ok))
  first_g <- g_ok[first_pos]
  first_v <- v_ok[first_pos]
  ref_v <- rep(NA_real_, n_grp)
  ref_v[first_g] <- first_v

  diff_mask <- v_ok != ref_v[g_ok]
  if (any(diff_mask)) {
    conf_grps <- unique(g_ok[diff_mask])
    in_conf <- !is.na(fastmatch::fmatch(g_ok, conf_grps))
    g_c <- g_ok[in_conf]
    v_c <- v_ok[in_conf]
    ord <- order(g_c, v_c, method = "radix")
    g_s <- g_c[ord]
    v_s <- v_c[ord]
    n_s <- length(g_s)
    starts <- which(c(TRUE, g_s[-1L] != g_s[-n_s]))
    ends <- c(starts[-1L] - 1L, n_s)
    bad_g <- g_s[starts[(v_s[ends] - v_s[starts]) > tolerance]]
    if (length(bad_g) > 0L) {
      keep_first <- is.na(fastmatch::fmatch(first_g, bad_g))
      first_g <- first_g[keep_first]
      first_v <- first_v[keep_first]
    }
  }
  if (length(first_g) > 0L) {
    u_fv <- unique(first_v)
    u_fv_chr <- as.character(u_fv)
    out[first_g] <- u_fv_chr[fastmatch::fmatch(first_v, u_fv)]
  }
  out
}

.build_name_lookup_from_stereo <- function(stereo) {
  valid <- !is.na(stereo$structure_inchikey_no_stereo)
  if (!any(valid)) {
    return(tidytable::tidytable(
      candidate_structure_inchikey_no_stereo = character(0),
      .lk_name = character(0),
      .lk_tag = character(0),
      .lk_xlogp = character(0)
    ))
  }

  keys <- stereo$structure_inchikey_no_stereo[valid]
  names_vec <- stereo$structure_name[valid]
  tags_vec <- stereo$structure_tag[valid]
  xlogp_vec <- stereo$structure_xlogp[valid]

  dup_keys <- unique(keys[duplicated(keys)])
  is_multi <- if (length(dup_keys) > 0L) {
    fastmatch::fmatch(keys, dup_keys, nomatch = 0L) > 0L
  } else {
    logical(length(keys))
  }

  s_idx <- !is_multi
  s_name <- .trim_non_empty_fast(names_vec[s_idx])
  s_tag <- .trim_non_empty_fast(tags_vec[s_idx])
  s_xlogp <- .trim_non_empty_fast(xlogp_vec[s_idx])

  singletons_nam <- tidytable::tidytable(
    candidate_structure_inchikey_no_stereo = keys[s_idx],
    .lk_name = s_name,
    .lk_tag = s_tag,
    .lk_xlogp = s_xlogp
  )

  if (any(is_multi)) {
    m_keys <- keys[is_multi]
    u_m_keys <- unique(m_keys)
    n_m <- length(u_m_keys)
    grp_id <- fastmatch::fmatch(m_keys, u_m_keys)

    multi_nam <- tidytable::tidytable(
      candidate_structure_inchikey_no_stereo = u_m_keys,
      .lk_name = .collapse_delimited_lookup(
        grp_id = grp_id,
        n_grp = n_m,
        vals = names_vec[is_multi],
        ignore_case = TRUE
      ),
      .lk_tag = .collapse_delimited_lookup(
        grp_id = grp_id,
        n_grp = n_m,
        vals = tags_vec[is_multi],
        ignore_case = FALSE
      ),
      .lk_xlogp = .resolve_numeric_lookup(
        grp_id = grp_id,
        n_grp = n_m,
        vals = xlogp_vec[is_multi]
      )
    )
    tidytable::bind_rows(singletons_nam, multi_nam)
  } else {
    singletons_nam
  }
}

.normalize_enrichment_text <- function(x) {
  if (isTRUE(attr(x, "normalized"))) {
    return(x)
  }
  n <- length(x)
  if (n == 0L) {
    return(character(0))
  }
  if (n > 1024L) {
    ux <- unique(x)
    if (length(ux) * 2L < n) {
      unorm <- .normalize_enrichment_text(ux)
      if (is.character(x) && identical(unorm, ux)) {
        return(x)
      }
      return(unorm[fastmatch::fmatch(x, ux)])
    }
  }
  vals <- as.character(x)
  na_or_empty <- is.na(vals) | !nzchar(vals)
  c1 <- substr(vals, 1L, 1L)
  cand <- which(
    !na_or_empty &
      (c1 == " " |
        c1 == "\t" |
        c1 == "\r" |
        c1 == "\n" |
        c1 == "n" |
        c1 == "N" |
        c1 == "e" |
        c1 == "E")
  )
  if (any(na_or_empty)) {
    vals[na_or_empty] <- NA_character_
  }
  if (length(cand) > 0L) {
    trimmed <- trimws(vals[cand])
    low <- tolower(trimmed)
    inv_cand <- !nzchar(trimmed) |
      low %in% c("na", "n/a", "null", "notclassified", "empty")
    if (any(inv_cand)) {
      vals[cand[inv_cand]] <- NA_character_
    }
  }
  vals
}
