#' Convert numeric vector to character via unique values
#' @noRd
.fast_num_to_char <- function(x) {
  if (!is.numeric(x) || length(x) == 0L) {
    return(as.character(x))
  }
  u <- unique(x)
  u_chr <- as.character(u)
  m <- .fast_match(x, u)
  u_chr[m]
}

#' Decorate annotation rows with structural / taxonomic metadata
#' @keywords internal
enrich_with_structure_metadata <- function(combined, structure_table) {
  if (nrow(combined) == 0L) {
    return(
      tidytable::tidytable(
        feature_id = character(),
        candidate_structure_error_mz = numeric(),
        candidate_structure_name = character(),
        candidate_structure_inchikey_connectivity_layer = character(),
        candidate_structure_smiles_no_stereo = character(),
        candidate_library = character(),
        candidate_adduct = character()
      )
    )
  }
  struct_cols <- c(
    "structure_name",
    "structure_inchikey_connectivity_layer",
    "structure_inchikey_no_stereo",
    "structure_smiles_no_stereo",
    "structure_molecular_formula",
    "structure_exact_mass",
    "structure_xlogp"
  )
  tax_cols <- c(
    "structure_inchikey_connectivity_layer",
    "structure_smiles_no_stereo",
    "structure_tax_npc_01pat",
    "structure_tax_npc_02sup",
    "structure_tax_npc_03cla",
    "structure_tax_cla_chemontid",
    "structure_tax_cla_01kin",
    "structure_tax_cla_02sup",
    "structure_tax_cla_03cla",
    "structure_tax_cla_04dirpar"
  )

  comb_em_chr <- if ("structure_exact_mass" %in% colnames(combined)) {
    .fast_num_to_char(combined$structure_exact_mass)
  } else {
    NULL
  }

  # Pre-filter structure_table to exact masses present in combined when
  # structure_exact_mass is the sole join key from combined
  shared_struct_tax <- intersect(
    colnames(combined),
    intersect(c(struct_cols, tax_cols), colnames(structure_table))
  )
  if (
    identical(shared_struct_tax, "structure_exact_mass") &&
      nrow(structure_table) > 0L
  ) {
    u_comb_em <- unique(comb_em_chr[!is.na(comb_em_chr)])
    st_em_chr <- .fast_num_to_char(structure_table$structure_exact_mass)
    keep_st <- !is.na(fastmatch::fmatch(st_em_chr, u_comb_em))
    structure_table <- structure_table[which(keep_st), , drop = FALSE]
    if (nrow(structure_table) > 0L) {
      structure_table$structure_exact_mass <- st_em_chr[keep_st]
    } else {
      structure_table$structure_exact_mass <- character(0L)
    }
  }

  has_tax_cols <- any(tax_cols %in% colnames(structure_table))
  avail_struct_cols <- intersect(struct_cols, colnames(structure_table))
  avail_tax_cols <- intersect(tax_cols, colnames(structure_table))
  tax_keys_early <- intersect(avail_struct_cols, avail_tax_cols)
  tax_keys_in_comb <- intersect(colnames(combined), avail_tax_cols)
  can_join_tax_early <- has_tax_cols &&
    length(tax_keys_early) > 0L &&
    length(setdiff(tax_keys_in_comb, avail_struct_cols)) == 0L

  # Fast path when each (inchikey, smiles) in filtered structure_table is unique:
  # include tax_cols directly when deduplicating struct_unique instead of
  # splitting and re-joining taxonomy_table.
  if (
    can_join_tax_early &&
      nrow(structure_table) > 0L &&
      anyDuplicated(
        tidytable::as_tidytable(as.list(structure_table)[tax_keys_early])
      ) ==
        0L
  ) {
    all_st_cols <- union(avail_struct_cols, avail_tax_cols)
    struct_unique <- tidytable::as_tidytable(
      as.list(structure_table)[all_st_cols]
    ) |>
      tidytable::distinct(
        tidyselect::any_of(c(
          "structure_inchikey_connectivity_layer",
          "structure_molecular_formula",
          "structure_exact_mass"
        )),
        .keep_all = TRUE
      )
    num_st_cols <- avail_struct_cols[vapply(
      as.list(struct_unique)[avail_struct_cols],
      is.numeric,
      logical(1L)
    )]
    data.table::set(
      struct_unique,
      j = num_st_cols,
      value = lapply(as.list(struct_unique)[num_st_cols], .fast_num_to_char)
    )
    taxonomy_table <- NULL
    tax_joined_early <- TRUE
  } else {
    struct_unique <- structure_table |>
      tidytable::distinct(tidyselect::any_of(struct_cols)) |>
      tidytable::distinct(
        tidyselect::any_of(c(
          "structure_inchikey_connectivity_layer",
          "structure_molecular_formula",
          "structure_exact_mass"
        )),
        .keep_all = TRUE
      )
    num_st_cols <- colnames(struct_unique)[vapply(
      as.list(struct_unique),
      is.numeric,
      logical(1L)
    )]
    data.table::set(
      struct_unique,
      j = num_st_cols,
      value = lapply(as.list(struct_unique)[num_st_cols], .fast_num_to_char)
    )

    taxonomy_table <- if (has_tax_cols) {
      structure_table |>
        tidytable::distinct(tidyselect::any_of(tax_cols))
    } else {
      NULL
    }

    tax_joined_early <- FALSE
  }

  enriched <- tidytable::as_tidytable(combined)
  if (!is.null(comb_em_chr)) {
    enriched$structure_exact_mass <- comb_em_chr
  }
  enriched$candidate_library <- rep("TIMA MS1", nrow(enriched))
  enriched$candidate_structure_error_mz <- as.numeric(enriched$error_mz)
  enriched <- enriched |> tidytable::distinct()

  join_keys <- intersect(colnames(enriched), colnames(struct_unique))
  if (length(join_keys) > 0L) {
    enriched <- enriched |>
      tidytable::left_join(struct_unique, by = join_keys)
  }

  if (!is.null(taxonomy_table) && !tax_joined_early) {
    tax_keys <- intersect(colnames(enriched), colnames(taxonomy_table))
    if (length(tax_keys) > 0L) {
      enriched <- enriched |>
        tidytable::left_join(taxonomy_table, by = tax_keys)
    }
  }

  enriched <- enriched |>
    tidytable::rename(
      candidate_structure_name = tidyselect::any_of("structure_name"),
      candidate_structure_inchikey_connectivity_layer = tidyselect::any_of(
        "structure_inchikey_connectivity_layer"
      ),
      candidate_structure_inchikey_no_stereo = tidyselect::any_of(
        "structure_inchikey_no_stereo"
      ),
      candidate_structure_smiles_no_stereo = tidyselect::any_of(
        "structure_smiles_no_stereo"
      ),
      candidate_structure_molecular_formula = tidyselect::any_of(
        "structure_molecular_formula"
      ),
      candidate_structure_xlogp = tidyselect::any_of("structure_xlogp"),
      candidate_structure_tax_npc_01pat = tidyselect::any_of(
        "structure_tax_npc_01pat"
      ),
      candidate_structure_tax_npc_02sup = tidyselect::any_of(
        "structure_tax_npc_02sup"
      ),
      candidate_structure_tax_npc_03cla = tidyselect::any_of(
        "structure_tax_npc_03cla"
      ),
      candidate_structure_tax_cla_chemontid = tidyselect::any_of(
        "structure_tax_cla_chemontid"
      ),
      candidate_structure_tax_cla_01kin = tidyselect::any_of(
        "structure_tax_cla_01kin"
      ),
      candidate_structure_tax_cla_02sup = tidyselect::any_of(
        "structure_tax_cla_02sup"
      ),
      candidate_structure_tax_cla_03cla = tidyselect::any_of(
        "structure_tax_cla_03cla"
      ),
      candidate_structure_tax_cla_04dirpar = tidyselect::any_of(
        "structure_tax_cla_04dirpar"
      )
    )
  if (!tax_joined_early) {
    enriched <- enriched |> tidytable::distinct()
  }
  enriched
}

#' Extract per-element atom requirements implied by a loss formula token
#'
#' Parses loss tokens (e.g. `H2O`, `2C6H10O5`, `C6H10O5 (hexose)`) and returns
#' a named integer vector with required atom counts.
#' @keywords internal
loss_term_atom_requirements <- function(loss_term) {
  if (is.null(loss_term) || is.na(loss_term) || !nzchar(loss_term)) {
    return(integer())
  }
  loss_term <- gsub("\n", " ", as.character(loss_term))
  loss_term <- trimws(sub(" .*", "", loss_term))
  coef_match <- regmatches(
    loss_term,
    regexpr("^[0-9]+", loss_term, perl = TRUE)
  )
  coef <- if (length(coef_match) == 0L || !nzchar(coef_match)) {
    1L
  } else {
    as.integer(coef_match)
  }
  formula <- sub("^[0-9]+", "", loss_term, perl = TRUE)
  parsed <- tryCatch(
    parse_atomic_formula(formula),
    error = function(.err) {
      invisible(.err)
      NULL
    }
  )
  if (is.null(parsed) || length(parsed) == 0L) {
    return(integer())
  }
  stats::setNames(as.integer(parsed * coef), names(parsed))
}

#' Backwards-compatible alias for older tests / callers
#' @keywords internal
adduct_loss_atom_requirements <- function(adduct) {
  .adduct_atoms(adduct, sign = "-")
}

#' Atoms that an adduct removes (`-`) or adds (`+`)
#' @noRd
.adduct_atoms <- function(adduct, sign) {
  if (is.null(adduct) || is.na(adduct) || !nzchar(adduct)) {
    return(integer())
  }
  adduct_norm <- tryCatch(
    normalize_adduct_string(adduct),
    error = function(.err) {
      invisible(.err)
      as.character(adduct)
    }
  )
  inner <- sub("^\\[(.*)\\][0-9]*[+-]+$", "\\1", adduct_norm, perl = TRUE)
  if (!nzchar(inner) || identical(inner, adduct_norm)) {
    return(loss_term_atom_requirements(adduct_norm))
  }
  toks <- regmatches(
    inner,
    gregexpr("[+-][0-9]*[A-Za-z][A-Za-z0-9]*", inner, perl = TRUE)
  )[[1L]]
  toks <- toks[nzchar(toks)]
  if (length(toks) == 0L) {
    return(integer())
  }
  sign_toks <- substring(toks[startsWith(toks, sign)], 2L)
  all_reqs <- unlist(lapply(sign_toks, loss_term_atom_requirements))
  if (length(all_reqs) == 0L) {
    return(integer())
  }
  els <- names(all_reqs)
  u_els <- unique(els)
  vapply(
    split(unname(all_reqs), factor(els, levels = u_els)),
    sum,
    integer(1L)
  )
}

#' Atoms a structure needs for the loss that its ion shows
#'
#' An ion with a loss needs the atoms of that loss, which are in its adduct. The
#' ion it comes from needs those that its adduct does not bring: `[M+H4N]+`
#' losing `H5ON` needs `HO`. The molecules of a multimer share the loss:
#' `[2M-2H2O+H]+` needs one `H2O` in each.
#' @noRd
.ion_loss_requirements <- function(adduct, loss_term) {
  own <- adduct_loss_atom_requirements(adduct)
  lost <- loss_term_atom_requirements(loss_term)
  if (length(lost) == 0L || any(names(own) != "H")) {
    n_mer <- max(1, parse_adduct(adduct)[["n_mer"]])
    return(ceiling(own / n_mer))
  }
  carrier <- .adduct_atoms(adduct, sign = "+")
  els <- names(lost)
  needed <- lost +
    ifelse(els %in% names(own), own[els], 0L) -
    ifelse(els %in% names(carrier), carrier[els], 0L)
  needed[needed > 0L]
}

#' Which formulas contain the atoms that their adduct removes
#' @noRd
.formulas_allow_adducts <- function(formulas, adducts) {
  pairs <- unique(data.frame(formula = formulas, adduct = adducts))
  allowed <- vapply(
    seq_len(nrow(pairs)),
    function(i) {
      !isFALSE(formula_satisfies_loss_requirements(
        formula = pairs$formula[[i]],
        loss_requirements = .ion_loss_requirements(
          pairs$adduct[[i]],
          NA_character_
        )
      ))
    },
    logical(1L)
  )
  allowed[match(
    paste(formulas, adducts, sep = "\r"),
    paste(pairs$formula, pairs$adduct, sep = "\r")
  )]
}

#' Check whether formula contains all atoms required by adduct losses
#' @keywords internal
formula_satisfies_loss_requirements <- function(formula, loss_requirements) {
  if (length(loss_requirements) == 0L) {
    return(TRUE)
  }
  if (is.null(formula) || is.na(formula) || !nzchar(formula)) {
    return(NA)
  }
  parsed <- tryCatch(
    parse_atomic_formula(formula),
    error = function(.err) {
      invisible(.err)
      NULL
    }
  )
  if (is.null(parsed) || length(parsed) == 0L) {
    return(NA)
  }
  m_el <- match(names(loss_requirements), names(parsed), nomatch = 0L)
  !any(m_el == 0L) && all(parsed[m_el] >= loss_requirements)
}

#' Demote structural matches whose adduct-loss atoms are absent from formula
#'
#' Rows that fail this check keep the adduct hypothesis but lose structure-level
#' fields (treated as unmatched).
#' @keywords internal
enforce_loss_formula_compatibility <- function(annotations) {
  if (nrow(annotations) == 0L) {
    return(annotations)
  }
  required_cols <- c(
    "adduct",
    "candidate_structure_molecular_formula",
    "candidate_structure_error_mz"
  )
  if (!all(required_cols %in% colnames(annotations))) {
    return(annotations)
  }

  idx_check <- which(
    !is.na(annotations$candidate_structure_error_mz) &
      !is.na(annotations$adduct)
  )
  if (length(idx_check) == 0L) {
    return(annotations)
  }

  # Requirements of the unique ions (<1000 combinations)
  ions <- list(
    adduct = annotations$adduct[idx_check],
    loss_term = if ("loss_term" %in% colnames(annotations)) {
      annotations$loss_term[idx_check]
    } else {
      rep.int(NA_character_, length(idx_check))
    }
  )
  ion_key <- paste(ions$adduct, ions$loss_term, sep = "\r")
  u_ion <- which(!duplicated(ion_key))
  req_pool <- mapply(
    .ion_loss_requirements,
    ions$adduct[u_ion],
    ions$loss_term[u_ion],
    SIMPLIFY = FALSE,
    USE.NAMES = FALSE
  )
  req_id <- match(ion_key, ion_key[u_ion])

  # Filter idx_check to rows whose requirement is actually non-empty
  active_mask <- lengths(req_pool)[req_id] > 0L
  if (!any(active_mask)) {
    return(annotations)
  }
  idx_check <- idx_check[active_mask]
  req_id <- req_id[active_mask]

  formulas_check <- annotations$candidate_structure_molecular_formula[idx_check]
  u_fm <- unique(formulas_check)
  n_fm <- max(1L, length(u_fm))
  fm_id <- if (anyNA(u_fm)) {
    match(formulas_check, u_fm)
  } else {
    fastmatch::fmatch(formulas_check, u_fm)
  }

  pair_code <- as.double(req_id - 1L) * n_fm + fm_id
  u_pair_idx <- which(!duplicated(pair_code))
  u_pair_codes <- pair_code[u_pair_idx]
  u_keep <- vapply(
    X = u_pair_idx,
    FUN = function(j) {
      req <- req_pool[[req_id[[j]]]]
      fs <- formula_satisfies_loss_requirements(
        formula = formulas_check[[j]],
        loss_requirements = req
      )
      if (is.na(fs)) TRUE else fs
    },
    FUN.VALUE = logical(1L)
  )
  keep_struct <- u_keep[fastmatch::fmatch(pair_code, u_pair_codes)]
  idx_drop <- idx_check[!keep_struct]
  if (length(idx_drop) == 0L) {
    return(annotations)
  }

  out <- .demote_structural_matches(annotations, idx_drop)

  log_info(
    paste0(
      "Loss/formula filter demoted %d structural match row(s) where the lost ",
      "atoms were not contained in the candidate formula."
    ),
    length(idx_drop)
  )
  out
}

#' Turn annotation rows into unmatched adduct hypotheses
#' @keywords internal
.demote_structural_matches <- function(annotations, idx_drop) {
  struct_cols <- unique(c(
    grep("^candidate_structure_", colnames(annotations), value = TRUE),
    intersect(
      colnames(annotations),
      c("candidate_library", "structure_exact_mass", "error_mz")
    )
  ))
  out_list <- as.list(annotations)
  out_list[struct_cols] <- lapply(
    out_list[struct_cols],
    function(v) {
      v[idx_drop] <- NA
      v
    }
  )
  tidytable::distinct(tidytable::as_tidytable(out_list))
}

#' Demote structural matches whose adduct contradicts the structure's charge
#'
#' A permanently charged structure (choline) is its own ion: it is observed as
#' `[M]+`, with or without neutral clusters and losses, while `[M+H]+` would
#' carry two charges. Conversely, a neutral structure is not proposed as `[M]+`
#' from its mass alone.
#' @keywords internal
enforce_structure_charge_compatibility <- function(annotations) {
  required_cols <- c(
    "adduct",
    "source",
    "candidate_structure_molecular_formula",
    "candidate_structure_error_mz"
  )
  if (
    nrow(annotations) == 0L || !all(required_cols %in% colnames(annotations))
  ) {
    return(annotations)
  }
  structure_charge <- formula_charge(
    annotations$candidate_structure_molecular_formula
  )
  idx_drop <- which(
    !is.na(annotations$candidate_structure_error_mz) &
      .contradicts_charge(
        adduct = annotations$adduct,
        mass_alone = .rests_on_mass_alone(annotations),
        structure_charge = structure_charge
      )
  )
  if (length(idx_drop) == 0L) {
    return(annotations)
  }
  log_info(
    "Charge filter demoted %d structural match row(s)",
    length(idx_drop)
  )
  .demote_structural_matches(annotations, idx_drop)
}

#' Drop matches to masses whose structures all contradict the adduct by charge
#'
#' The rows left compete for the ion of a feature, so an impossible one must not
#' replace a possible one.
#' @noRd
.drop_charge_contradictions <- function(matched, structure_table) {
  if (
    nrow(matched) == 0L ||
      !"structure_molecular_formula" %in% colnames(structure_table)
  ) {
    return(matched)
  }
  matched_mass <- .fast_num_to_char(matched$structure_exact_mass)
  mass <- .fast_num_to_char(structure_table$structure_exact_mass)
  in_use <- mass %in% matched_mass
  charges <- unique(data.frame(
    mass = mass[in_use],
    charge = formula_charge(structure_table$structure_molecular_formula[in_use])
  ))
  ambiguous <- charges$mass[duplicated(charges$mass)]
  charges <- charges[!charges$mass %in% ambiguous, ]
  contradicts <- .contradicts_charge(
    adduct = matched$adduct,
    mass_alone = .rests_on_mass_alone(matched),
    structure_charge = charges$charge[match(matched_mass, charges$mass)]
  )
  matched[!contradicts %in% TRUE, ]
}

#' Whether the adduct is a baseline ion, or a loss or cluster of one
#' @noRd
.rests_on_mass_alone <- function(annotations) {
  origin <- annotations$source
  if ("candidate_adduct_origin" %in% colnames(annotations)) {
    from_baseline <- annotations$candidate_adduct_origin %in% "baseline"
    origin[from_baseline] <- "baseline"
  }
  origin %in% "baseline"
}

#' @noRd
.contradicts_charge <- function(adduct, mass_alone, structure_charge) {
  u_add <- unique(adduct)
  carried <- vapply(u_add, adduct_charge_from_structure, integer(1L))
  carried <- carried[match(adduct, u_add)]
  ifelse(
    structure_charge == 0L,
    carried != 0L & mass_alone,
    carried != structure_charge
  )
}

#' Charge an ion takes from M itself rather than from a charge carrier
#'
#' 1 for `[M]+` and `[M-H2O]+`, 0 for `[M+H]+` and `[M+Na]+`. A charge carrier
#' changes the number of odd-valence atoms of an even-electron ion by an odd
#' number, a neutral molecule by an even one.
#' @keywords internal
adduct_charge_from_structure <- function(adduct) {
  parsed <- parse_adduct(adduct)
  if (parsed[["n_mer"]] != 1L || parsed[["n_charges"]] == 0L) {
    return(0L)
  }
  terms <- regmatches(
    adduct,
    gregexpr("(?<=[+-])[0-9]*[A-Z][A-Za-z0-9]*", adduct, perl = TRUE)
  )[[1L]]
  if (length(terms) > 0L && parsed[["n_charges"]] > 1L) {
    return(0L)
  }
  n_odd <- vapply(
    terms,
    function(term) {
      atoms <- parse_atomic_formula(sub("^[0-9]+", "", term))
      count <- suppressWarnings(as.integer(sub("[A-Z].*$", "", term)))
      odd <- names(atoms) %in%
        c("H", "D", "N", "P", "F", "Cl", "Br", "I", "Li", "Na", "K", "Cu")
      sum(atoms[odd]) * (if (is.na(count)) 1L else count)
    },
    numeric(1L)
  )
  if (sum(n_odd) %% 2 != 0) {
    return(0L)
  }
  as.integer(parsed[["n_charges"]] * parsed[["charge"]])
}

#' Keep only annotation adducts that agree with edge evidence
#'
#' Agreement is evaluated per feature. For pair-derived adducts,
#' `(feature_id, adduct)` must be present in the adduct-edge endpoint set.
#' Loss/cluster-derived hypotheses are considered edge-backed by construction
#' (their `source` originates from those edge tables). Explicit user-guided
#' hypotheses are also preserved (`baseline`, `preassigned`,
#' `preassigned_propagated`).
#' @keywords internal
enforce_annotation_edge_adduct_agreement <- function(
  annotations,
  adduct_edges,
  baseline_adduct = NULL
) {
  n_in <- nrow(annotations)
  if (n_in == 0L) {
    return(annotations)
  }
  required <- c("feature_id", "adduct")
  if (!all(required %in% colnames(annotations))) {
    return(annotations)
  }

  adduct_key_map <- build_adduct_state_key_map(unique(c(
    annotations$adduct,
    adduct_edges$adduct,
    adduct_edges$adduct_dest
  )))
  sm_add <- as.character(adduct_key_map$adduct)
  sm_key <- as.character(adduct_key_map$state_key)

  edge_supported_vec <- logical(n_in)
  feature_has_edge_support <- logical(n_in)

  if (nrow(adduct_edges) > 0L) {
    e_f <- c(adduct_edges$feature_id, adduct_edges$feature_id_dest)
    e_a <- c(adduct_edges$adduct, adduct_edges$adduct_dest)
    e_k <- sm_key[fastmatch::fmatch(e_a, sm_add)]
    valid_e <- !is.na(e_k)
    if (any(valid_e)) {
      e_f <- e_f[valid_e]
      e_k <- e_k[valid_e]
      supp_feats <- unique(e_f)
      feature_has_edge_support <- !is.na(fastmatch::fmatch(
        annotations$feature_id,
        supp_feats
      ))
      if (any(feature_has_edge_support)) {
        idx_ef <- which(feature_has_edge_support)
        row_sk_ef <- sm_key[fastmatch::fmatch(
          annotations$adduct[idx_ef],
          sm_add
        )]
        u_sk <- unique(c(e_k, row_sk_ef[!is.na(row_sk_ef)]))
        n_sk <- max(1L, length(u_sk))
        ef_id <- fastmatch::fmatch(e_f, supp_feats)
        ek_id <- fastmatch::fmatch(e_k, u_sk)
        e_pair_int <- unique(as.double(ef_id - 1L) * n_sk + ek_id)

        rf_id <- fastmatch::fmatch(annotations$feature_id[idx_ef], supp_feats)
        rk_id <- fastmatch::fmatch(row_sk_ef, u_sk)
        r_pair_int <- as.double(rf_id - 1L) * n_sk + rk_id
        edge_supported_vec[idx_ef] <- !is.na(rk_id) &
          !is.na(fastmatch::fmatch(r_pair_int, e_pair_int))
        # Recompute feature_has_edge_support strictly from rows that matched edge_supported
        # in case a feature in supp_feats had zero matching annotation rows
        supp_feats_in_ann <- unique(annotations$feature_id[edge_supported_vec])
        feature_has_edge_support <- !is.na(fastmatch::fmatch(
          annotations$feature_id,
          supp_feats_in_ann
        ))
      }
    }
  }

  has_source <- "source" %in% colnames(annotations)
  src_col <- if (has_source) as.character(annotations$source) else NULL
  has_is_preassigned <- "is_preassigned" %in% colnames(annotations)
  has_origin <- "candidate_adduct_origin" %in% colnames(annotations)
  preassigned_safe <- if (has_is_preassigned) {
    p_tmp <- as.logical(annotations$is_preassigned)
    p_tmp[is.na(p_tmp)] <- FALSE
    p_tmp
  } else {
    logical(n_in)
  }
  origin_safe <- if (has_origin) {
    !is.na(annotations$candidate_adduct_origin) &
      annotations$candidate_adduct_origin %in% c("enforced", "preassigned")
  } else {
    logical(n_in)
  }
  baseline_safe <- if (!is.null(baseline_adduct)) {
    !is.na(annotations$adduct) & annotations$adduct == baseline_adduct
  } else {
    logical(n_in)
  }

  is_multi_src <- if (has_source) {
    !is.na(src_col) & src_col == "multi"
  } else {
    logical(n_in)
  }
  is_loss_cluster_src <- if (has_source) {
    !is.na(src_col) & src_col %in% c("loss", "cluster")
  } else {
    logical(n_in)
  }
  is_guided_src <- if (has_source) {
    !is.na(src_col) &
      src_col %in% c("baseline", "preassigned", "preassigned_propagated")
  } else {
    logical(n_in)
  }

  keep <- edge_supported_vec |
    (!feature_has_edge_support & !is_multi_src) |
    is_loss_cluster_src |
    preassigned_safe |
    origin_safe |
    baseline_safe |
    is_guided_src

  if (!all(keep)) {
    drop_idx <- which(!keep)
    f_dr <- annotations$feature_id[drop_idx]
    a_dr <- annotations$adduct[drop_idx]
    u_fd <- unique(f_dr)
    u_ad <- unique(a_dr)
    n_ad <- max(1L, length(u_ad))
    f_i <- match(f_dr, u_fd)
    a_i <- match(a_dr, u_ad)
    dropped_n <- sum(!duplicated(as.double(f_i - 1L) * n_ad + a_i))
    log_info(
      paste0(
        "Annotation/edge adduct agreement removed %d unsupported ",
        "(feature, adduct) assignment(s)."
      ),
      dropped_n
    )
    keep_idx <- which(keep)
    return(tidytable::as_tidytable(lapply(
      as.list(annotations),
      `[`,
      keep_idx
    )))
  }

  tidytable::as_tidytable(annotations)
}

#' Build the output edges table from the three edge sets
#' @keywords internal
build_output_edges <- function(
  adduct_edges,
  loss_edges,
  cluster_edges,
  covariance_edges = NULL,
  features_table,
  name_source,
  name_target
) {
  project_edges <- function(
    df,
    src_col = "feature_id",
    dst_col = "feature_id_dest"
  ) {
    df |>
      tidytable::select(
        !!as.name(name_source) := !!as.name(src_col),
        !!as.name(name_target) := !!as.name(dst_col),
        label,
        correlation,
        p_value
      ) |>
      tidytable::distinct()
  }

  parts <- list()
  if (nrow(adduct_edges) > 0L) {
    parts[[length(parts) + 1L]] <- adduct_edges |>
      tidytable::mutate(
        label = paste0(adduct, " _ ", adduct_dest),
        correlation = NA_real_,
        p_value = NA_real_
      ) |>
      project_edges()
  }
  if (
    nrow(loss_edges) > 0L &&
      nrow(adduct_edges) > 0L &&
      all(c("adduct", "adduct_dest") %in% colnames(adduct_edges))
  ) {
    ae_pairs <- paste(
      adduct_edges$feature_id,
      adduct_edges$feature_id_dest,
      sep = "\r"
    )
    le_pairs <- paste(
      loss_edges$feature_id,
      loss_edges$feature_id_dest,
      sep = "\r"
    )
    hit_le <- which(!is.na(fastmatch::fmatch(le_pairs, ae_pairs)))
    if (length(hit_le) > 0L) {
      ae_by_pair <- split(seq_len(nrow(adduct_edges)), ae_pairs)
      sub_sp <- ae_by_pair[le_pairs[hit_le]]
      i_exp <- rep.int(hit_le, lengths(sub_sp))
      j_exp <- unlist(sub_sp, use.names = FALSE)
      loss_exp <- loss_edges$loss[i_exp]
      src_add_exp <- adduct_edges$adduct[j_exp]
      dst_add_exp <- adduct_edges$adduct_dest[j_exp]

      all_add <- c(src_add_exp, dst_add_exp)
      all_lf <- c(loss_exp, loss_exp)
      pair_k <- paste(all_add, all_lf, sep = "\r")
      u_idx <- which(!duplicated(pair_k))
      u_has <- mapply(
        adduct_has_explicit_loss,
        all_add[u_idx],
        all_lf[u_idx],
        USE.NAMES = FALSE
      )
      has_all <- u_has[fastmatch::fmatch(pair_k, pair_k[u_idx])]
      n_exp <- length(i_exp)
      both_ok <- has_all[seq_len(n_exp)] & has_all[n_exp + seq_len(n_exp)]
      if (any(both_ok)) {
        drop_redundant <- logical(nrow(loss_edges))
        drop_redundant[unique(i_exp[both_ok])] <- TRUE
        loss_edges <- loss_edges[!drop_redundant, ]
      }
    }
  }
  if (nrow(loss_edges) > 0L) {
    parts[[length(parts) + 1L]] <- loss_edges |>
      tidytable::mutate(
        label = paste0(loss, " loss"),
        correlation = NA_real_,
        p_value = NA_real_
      ) |>
      # NL convention: precursor (higher mz, feature_id_dest) -> product
      project_edges(src_col = "feature_id_dest", dst_col = "feature_id")
  }
  if (nrow(cluster_edges) > 0L) {
    parts[[length(parts) + 1L]] <- cluster_edges |>
      tidytable::mutate(
        label = paste0("+", cluster, " cluster"),
        correlation = NA_real_,
        p_value = NA_real_
      ) |>
      # cluster: lower mz -> higher mz (which carries the cluster)
      project_edges()
  }

  if (!is.null(covariance_edges) && nrow(covariance_edges) > 0L) {
    parts[[length(parts) + 1L]] <- covariance_edges |>
      tidytable::mutate(label = "covariance") |>
      project_edges()
  }

  edges <- if (length(parts) > 0L) {
    tidytable::bind_rows(parts)
  } else {
    tidytable::tidytable(
      !!as.name(name_source) := character(),
      !!as.name(name_target) := character(),
      label = character(),
      correlation = numeric(),
      p_value = numeric()
    )
  }

  # Self-loops for isolated features so downstream graph processing keeps them
  isolated <- features_table |>
    tidytable::filter(
      !feature_id %in% edges[[name_source]] &
        !feature_id %in% edges[[name_target]]
    ) |>
    tidytable::mutate(!!as.name(name_target) := feature_id) |>
    tidytable::rename(!!as.name(name_source) := feature_id) |>
    tidytable::distinct(!!as.name(name_source), !!as.name(name_target))

  tidytable::bind_rows(edges, isolated)
}
