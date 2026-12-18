#' @include adducts_utils.R
#' @include harmonize_adducts.R
#' @include parse_adduct.R
NULL

#' Whether an adduct is a plain monomer ion: one charge-carrier term and a
#' single charge (`[M+H]+`, `[M+Na]+`, `[M-H]-`), not a multimer, a multiply
#' charged ion or an ion with a cluster or loss
#' @keywords internal
is_plain_monomer_ion <- function(adduct) {
  grepl("^\\[M[+-][A-Z][A-Za-z0-9]*\\][+-]$", as.character(adduct))
}

.ADDUCT_MODIFIER_CARRIERS <- c(
  "H",
  "H2",
  "H3",
  "H4N",
  "Na",
  "K",
  "Li",
  "Mg",
  "Ca",
  "Fe",
  "Cu",
  "Zn",
  "Mn",
  "Al"
)

.gcd2_int <- function(a, b) {
  while (b != 0L) {
    t <- b
    b <- a %% b
    a <- t
  }
  abs(a)
}

.gcd_vec_int <- function(x) {
  Reduce(.gcd2_int, as.integer(abs(x)))
}

.hill_formula_from_counts <- function(counts) {
  counts <- Filter(function(x) x > 0L, counts)
  els <- names(counts)
  ord <- order(
    ifelse(els == "C", 0L, ifelse(els == "H", 1L, 2L)),
    els
  )
  paste0(
    vapply(
      els[ord],
      function(el) {
        n <- as.integer(counts[[el]])
        paste0(el, if (n > 1L) as.character(n) else "")
      },
      character(1L)
    ),
    collapse = ""
  )
}

#' Simplify adduct strings produced by cluster/loss expansion while preserving
#' the conceptual split between charge carriers and modifiers.
#'
#' Carrier terms (H/H2/H3/H4N and metal carriers) are kept as explicit tokens.
#' Non-carrier modifiers are aggregated atomically (Hill order) per sign.
#'
#' Example: \[M-H2+CH2O2+Na\]- remains carrier-distinct as \[M-H2+CH2O2+Na\]-.
#' Example: \[M-H2O+H\]+ remains \[M-H2O+H\]+ (and not \[M-HO\]+).
#'
#' Returns the original string unchanged if parsing fails.
#' @keywords internal
.simplify_adduct_after_modifier <- function(adduct_strings) {
  n_in <- length(adduct_strings)
  if (n_in == 0L) {
    return(character(0L))
  }
  valid_mask <- !is.na(adduct_strings) & nzchar(adduct_strings)
  if (!any(valid_mask)) {
    return(adduct_strings)
  }
  u_adducts <- unique(adduct_strings[valid_mask])
  u_simplified <- u_adducts

  cand <- .simplify_adduct_split_candidates(u_adducts)
  if (!is.null(cand)) {
    tok_mats <- regmatches(
      cand$mods,
      gregexec(.SIMPLIFY_ADDUCT_TOKEN_RE, cand$mods, perl = TRUE)
    )
    nc <- .simplify_adduct_non_carrier_table(tok_mats)
    for (k in seq_along(cand$idx)) {
      new_mods <- .simplify_adduct_rebuild_mods(tok_mats[[k]], nc)
      if (is.null(new_mods)) {
        next
      }
      u_simplified[[cand$idx[[k]]]] <- paste0(
        "[",
        cand$cores[[k]],
        new_mods,
        "]",
        cand$suffixes[[k]]
      )
    }
  }

  out <- adduct_strings
  out[valid_mask] <- u_simplified[fastmatch::fmatch(
    adduct_strings[valid_mask],
    u_adducts
  )]
  out
}

.SIMPLIFY_ADDUCT_TOKEN_RE <- "([+-])(\\d*)([A-Za-z][A-Za-z0-9]*)"

#' Split bracketed adducts into core, modifier tail and charge suffix
#' @description Keeps only adducts of the form `[core<tokens>]z` whose modifier
#'   tail is made entirely of `+/-` signed formula tokens. Returns `NULL` when
#'   none qualifies, else a list of `idx` (positions in `u_adducts`), `cores`,
#'   `mods` and `suffixes`.
#' @noRd
.simplify_adduct_split_candidates <- function(u_adducts) {
  m_outer <- stri_match_first_regex(u_adducts, "^\\[(.*)\\](\\d*[+-])$")
  outer_idx <- which(!is.na(m_outer[, 1L]))
  if (length(outer_idx) == 0L) {
    return(NULL)
  }
  inners <- m_outer[outer_idx, 2L]
  suffixes <- m_outer[outer_idx, 3L]
  mod_starts <- regexpr("[+-]\\d*[A-Za-z]", inners, perl = TRUE)
  has_mod <- mod_starts > 0L
  if (!any(has_mod)) {
    return(NULL)
  }
  cand_idx <- outer_idx[has_mod]
  cand_inners <- inners[has_mod]
  cand_starts <- mod_starts[has_mod]
  cand_suffixes <- suffixes[has_mod]
  cores <- substr(cand_inners, 1L, cand_starts - 1L)
  mods <- substr(cand_inners, cand_starts, nchar(cand_inners))
  valid_mods <- gsub(.SIMPLIFY_ADDUCT_TOKEN_RE, "", mods, perl = TRUE) == ""
  if (!any(valid_mods)) {
    return(NULL)
  }
  list(
    idx = cand_idx[valid_mods],
    cores = cores[valid_mods],
    mods = mods[valid_mods],
    suffixes = cand_suffixes[valid_mods]
  )
}

#' Precompute empirical decompositions of the non-carrier modifier formulas
#' @description For every unique non-carrier formula across `tok_mats` (plus
#'   `H3N` when present), returns `forms`, whether it parsed (`valid`), its
#'   gcd multiplier (`gs`), its empirical atom counts (`emp_atoms`) and its
#'   empirical Hill formula (`emp_fs`).
#' @noRd
.simplify_adduct_non_carrier_table <- function(tok_mats) {
  all_forms <- unlist(
    lapply(tok_mats, function(tm) tm[4L, ]),
    use.names = FALSE
  )
  u_non_carrier <- unique(
    all_forms[
      !(all_forms %in% .ADDUCT_MODIFIER_CARRIERS) &
        all_forms != "H3N"
    ]
  )
  # Also include H3N when not treated as a carrier
  if ("H3N" %in% all_forms) {
    u_non_carrier <- unique(c(u_non_carrier, "H3N"))
  }
  nc_parsed <- lapply(u_non_carrier, parse_atomic_formula)
  nc_valid <- lengths(nc_parsed) > 0L
  nc_gs <- rep.int(1L, length(u_non_carrier))
  nc_emp_atoms <- vector("list", length(u_non_carrier))
  nc_emp_fs <- rep.int(NA_character_, length(u_non_carrier))
  if (any(nc_valid)) {
    vp <- nc_parsed[nc_valid]
    gs_v <- vapply(vp, .gcd_vec_int, integer(1L))
    emp_v <- Map(
      function(a, g) lapply(a, function(v) as.integer(v) %/% g),
      vp,
      gs_v
    )
    nc_gs[nc_valid] <- gs_v
    nc_emp_atoms[nc_valid] <- emp_v
    nc_emp_fs[nc_valid] <- vapply(
      emp_v,
      .hill_formula_from_counts,
      character(1L)
    )
  }
  list(
    forms = u_non_carrier,
    valid = nc_valid,
    gs = nc_gs,
    emp_atoms = nc_emp_atoms,
    emp_fs = nc_emp_fs
  )
}

#' Rebuild the modifier tail of one adduct from its token matrix
#' @description `tg_mat` is one `gregexec()` match matrix (rows: token, sign,
#'   multiplier, formula). Returns the simplified tail string, or `NULL` when
#'   a non-carrier formula cannot be parsed (adduct left unchanged).
#' @noRd
.simplify_adduct_rebuild_mods <- function(tg_mat, nc) {
  tokens <- tg_mat[1L, ]
  signs <- ifelse(tg_mat[2L, ] == "+", 1L, -1L)
  mults <- ifelse(nzchar(tg_mat[3L, ]), as.integer(tg_mat[3L, ]), 1L)
  formulas <- tg_mat[4L, ]

  has_pos_h4n <- any(grepl("^\\+[0-9]*H4N$", tokens, perl = TRUE))
  has_pos_h <- any(grepl("^\\+[0-9]*H$", tokens, perl = TRUE))
  is_carrier <- formulas %in%
    .ADDUCT_MODIFIER_CARRIERS |
    ((has_pos_h4n || has_pos_h) & formulas == "H3N")

  carrier_net <- .simplify_adduct_carrier_net(
    signs[is_carrier] * mults[is_carrier],
    formulas[is_carrier]
  )

  mod_pos <- which(!is_carrier)
  atoms <- list(neg = list(), pos = list())
  if (length(mod_pos) > 0L) {
    atoms <- .simplify_adduct_modifier_atoms(
      signs[mod_pos] * mults[mod_pos],
      formulas[mod_pos],
      nc
    )
    if (is.null(atoms)) {
      return(NULL)
    }
  }

  carrier_net <- .simplify_adduct_merge_h_carriers(carrier_net)
  paste0(
    .simplify_adduct_format_mods(atoms$neg, carrier_net, atoms$pos),
    collapse = ""
  )
}

#' Net signed count per carrier formula
#' @description Returns a named list of integer nets in first-seen order
#'   (empty list when there is no carrier term).
#' @noRd
.simplify_adduct_carrier_net <- function(signed_mults, formulas) {
  if (length(formulas) == 0L) {
    return(list())
  }
  rs_c <- rowsum.default(signed_mults, formulas, reorder = FALSE)
  as.list(stats::setNames(
    as.integer(rs_c[, 1L]),
    rownames(rs_c)
  ))
}

#' Net non-carrier modifiers into atomic loss and addition counts
#' @description Non-carrier formulas are reduced to their empirical formula
#'   (via `nc`), netted per empirical formula, then expanded to atom counts
#'   separately for net losses (`neg`) and net additions (`pos`). Returns
#'   `NULL` if any formula failed to parse.
#' @noRd
.simplify_adduct_modifier_atoms <- function(signed_mults, formulas, nc) {
  nc_idx <- fastmatch::fmatch(formulas, nc$forms)
  if (!all(nc$valid[nc_idx])) {
    return(NULL)
  }
  rs_m <- rowsum.default(
    signed_mults * nc$gs[nc_idx],
    nc$emp_fs[nc_idx],
    reorder = FALSE
  )
  emp_atoms_list <- nc$emp_atoms[nc_idx]
  emp_nets <- as.integer(rs_m[, 1L])
  emp_first <- match(rownames(rs_m), nc$emp_fs[nc_idx])
  neg_e <- which(emp_nets < 0L)
  pos_e <- which(emp_nets > 0L)
  list(
    neg = .simplify_adduct_sum_atoms(
      emp_atoms_list[emp_first[neg_e]],
      abs(emp_nets[neg_e])
    ),
    pos = .simplify_adduct_sum_atoms(
      emp_atoms_list[emp_first[pos_e]],
      emp_nets[pos_e]
    )
  )
}

#' Sum atom counts of empirical formulas weighted by their net multiplicity
#' @description Returns a named list of integer counts per element in
#'   first-seen order (empty list for no formula).
#' @noRd
.simplify_adduct_sum_atoms <- function(atoms_list, weights) {
  if (length(atoms_list) == 0L) {
    return(list())
  }
  els <- unlist(lapply(atoms_list, names), use.names = FALSE)
  cnts <- unlist(atoms_list, use.names = FALSE) *
    rep.int(weights, lengths(atoms_list))
  rs <- rowsum.default(cnts, els, reorder = FALSE)
  as.list(stats::setNames(
    as.integer(rs[, 1L]),
    rownames(rs)
  ))
}

#' Merge opposite-signed H/H2/H3 carriers into one net H carrier
#' @description Only applies when the H-type carriers carry both signs; the
#'   net H count replaces them (dropped when it is zero).
#' @noRd
.simplify_adduct_merge_h_carriers <- function(carrier_net) {
  h_keys <- intersect(names(carrier_net), c("H", "H2", "H3"))
  if (length(h_keys) > 0L) {
    h_vals <- unlist(carrier_net[h_keys], use.names = FALSE)
    if (any(h_vals > 0L) && any(h_vals < 0L)) {
      h_mults <- c(H = 1L, H2 = 2L, H3 = 3L)[h_keys]
      total_h <- sum(as.integer(h_vals) * as.integer(h_mults))
      carrier_net[h_keys] <- NULL
      if (total_h != 0L) {
        carrier_net[["H"]] <- total_h
      }
    }
  }
  carrier_net
}

#' Format the simplified modifier terms in canonical order
#' @description Order: atomic loss, carrier losses (sorted), atomic addition,
#'   carrier additions (sorted). Returns a character vector of signed terms.
#' @noRd
.simplify_adduct_format_mods <- function(neg_atoms, carrier_net, pos_atoms) {
  c(
    .simplify_adduct_format_atoms(neg_atoms, "-"),
    .simplify_adduct_format_carriers(
      Filter(function(x) x < 0L, carrier_net),
      "-"
    ),
    .simplify_adduct_format_atoms(pos_atoms, "+"),
    .simplify_adduct_format_carriers(
      Filter(function(x) x > 0L, carrier_net),
      "+"
    )
  )
}

#' Format an atom-count list as one signed Hill-formula term
#' @noRd
.simplify_adduct_format_atoms <- function(atoms, sign) {
  if (length(atoms) == 0L) {
    return(character())
  }
  f <- .hill_formula_from_counts(atoms)
  if (nzchar(f)) paste0(sign, f) else character()
}

#' Format same-signed carrier nets as signed terms sorted by carrier name
#' @noRd
.simplify_adduct_format_carriers <- function(carriers, sign) {
  if (length(carriers) == 0L) {
    return(character())
  }
  nms <- sort(names(carriers))
  ns <- abs(unlist(carriers[nms], use.names = FALSE))
  paste0(sign, ifelse(ns > 1L, as.character(ns), ""), nms)
}

.apply_modifier_column_fast <- function(adducts, mods, mod_sign) {
  n <- length(adducts)
  if (n == 0L) {
    return(character(0L))
  }
  u_a <- unique(adducts)
  u_m <- unique(mods)
  a_id <- match(adducts, u_a)
  m_id <- match(mods, u_m)
  n_m <- max(1L, length(u_m))
  pair_code <- as.double(a_id - 1L) * n_m + m_id
  u_code <- unique(pair_code)
  first_pos <- fastmatch::fmatch(u_code, pair_code)

  u_a_sub <- adducts[first_pos]
  u_m_sub <- mods[first_pos]
  base_part <- sub("M(?![a-z]).*", "M", u_a_sub, perl = TRUE)
  char_part <- sub(".*M(?![a-z])", "", u_a_sub, perl = TRUE)
  u_simp <- .simplify_adduct_after_modifier(
    paste0(base_part, mod_sign, u_m_sub, char_part)
  )
  u_simp[fastmatch::fmatch(pair_code, u_code)]
}

#' Shared modifier propagation over edges (forward src->dest or reverse dest->src)
#' @noRd
.propagate_modifier <- function(
  base_hyps,
  edges,
  mod_col,
  mod_sign,
  strip_label = FALSE,
  source_label = NULL,
  reverse = FALSE
) {
  if (nrow(edges) == 0L || nrow(base_hyps) == 0L) {
    return(base_hyps[0L, ])
  }

  if (is.null(source_label)) {
    source_label <- if (mod_sign == "+") "cluster" else "loss"
  }

  edge_map <- edges |>
    tidytable::distinct(
      feature_id,
      feature_id_dest,
      !!as.name(mod_col)
    )
  target_col <- "feature_id_dest"
  if (reverse) {
    edge_map <- edge_map |>
      tidytable::rename(
        feature_id_src = feature_id,
        feature_id = feature_id_dest
      )
    target_col <- "feature_id_src"
  }

  if (strip_label && nrow(edge_map) > 0L) {
    mod_vals <- edge_map[[mod_col]]
    u_mv <- unique(mod_vals)
    u_clean <- sub(" .*", "", u_mv)
    edge_map[[mod_col]] <- u_clean[fastmatch::fmatch(mod_vals, u_mv)]
  }

  joined <- base_hyps |>
    tidytable::inner_join(edge_map, by = "feature_id")

  explicit_fn <- if (
    !reverse && identical(mod_col, "loss") && identical(mod_sign, "+")
  ) {
    adduct_has_explicit_loss
  } else if (
    reverse && identical(mod_col, "cluster") && identical(mod_sign, "-")
  ) {
    adduct_has_explicit_cluster
  }
  if (nrow(joined) > 0L && !is.null(explicit_fn)) {
    pair_key <- paste(joined$adduct, joined[[mod_col]], sep = "\r")
    u_idx <- which(!duplicated(pair_key))
    u_keep <- mapply(
      explicit_fn,
      joined$adduct[u_idx],
      joined[[mod_col]][u_idx],
      USE.NAMES = FALSE
    )
    keep_rows <- u_keep[fastmatch::fmatch(pair_key, pair_key[u_idx])]
    joined <- joined[which(keep_rows), , drop = FALSE]
  }
  if (nrow(joined) == 0L) {
    return(base_hyps[0L, ])
  }

  joined <- data.table::copy(joined)
  data.table::set(joined, j = "feature_id", value = joined[[target_col]])
  data.table::set(
    joined,
    j = "adduct",
    value = .apply_modifier_column_fast(
      joined$adduct,
      joined[[mod_col]],
      mod_sign
    )
  )
  data.table::set(joined, j = "source", value = source_label)
  data.table::set(joined, j = target_col, value = NULL)
  if (identical(mod_col, "loss")) {
    data.table::set(
      joined,
      j = "loss_term",
      value = as.character(joined[[mod_col]])
    )
  }
  data.table::set(joined, j = mod_col, value = NULL)

  harmonize_adducts(joined, adducts_translations = adducts_translations)
}

#' Propagate a modifier from the SOURCE feature's hypothesis to the DESTINATION
#' feature, creating a new hypothesis for the destination.
#'
#' Unlike appending the modifier to the destination feature's EXISTING hypothesis,
#' this function takes the SOURCE feature's hypothesis, appends the modifier,
#' and assigns the result to the DESTINATION.
#'
#' This handles multi-hop cases such as:
#'   source \[M-H2+Na\]-  + cluster CH2O2  →  destination gets \[M+CO2+Na\]-
#'
#' @keywords internal
propagate_modifier_src_to_dest <- function(
  base_hyps,
  edges,
  mod_col,
  mod_sign,
  strip_label = FALSE,
  source_label = NULL
) {
  .propagate_modifier(
    base_hyps = base_hyps,
    edges = edges,
    mod_col = mod_col,
    mod_sign = mod_sign,
    strip_label = strip_label,
    source_label = source_label,
    reverse = FALSE
  )
}

#' Propagate a modifier from the DESTINATION feature's hypothesis back to the
#' SOURCE feature.
#'
#' This is the natural complement of `propagate_modifier_src_to_dest()` for
#' edge types whose chemically informative endpoint sits in `feature_id_dest`,
#' such as neutral-loss edges where the precursor is the higher-m/z node.
#' @keywords internal
propagate_modifier_dest_to_src <- function(
  base_hyps,
  edges,
  mod_col,
  mod_sign,
  strip_label = FALSE,
  source_label = NULL
) {
  .propagate_modifier(
    base_hyps = base_hyps,
    edges = edges,
    mod_col = mod_col,
    mod_sign = mod_sign,
    strip_label = strip_label,
    source_label = source_label,
    reverse = TRUE
  )
}
