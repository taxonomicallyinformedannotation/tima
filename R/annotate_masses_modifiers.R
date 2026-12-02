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

  carriers <- c(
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

  hill_formula <- function(counts) {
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

  u_simplified <- vapply(
    u_adducts,
    function(adduct) {
      m <- regexec("^\\[(.*)\\](\\d*[+-])$", adduct, perl = TRUE)
      g <- regmatches(adduct, m)[[1L]]
      if (length(g) == 0L) {
        return(adduct)
      }

      inner <- g[[2L]]
      suffix <- g[[3L]]

      mod_start <- regexpr("[+-]\\d*[A-Za-z]", inner, perl = TRUE)
      if (mod_start[[1L]] == -1L) {
        return(adduct)
      }

      core <- substr(inner, 1L, mod_start[[1L]] - 1L)
      mods <- substr(inner, mod_start[[1L]], nchar(inner))

      tok_re <- "([+-])(\\d*)([A-Za-z][A-Za-z0-9]*)"
      tokens <- regmatches(mods, gregexpr(tok_re, mods, perl = TRUE))[[1L]]

      remainder <- gsub(tok_re, "", mods, perl = TRUE)
      if (!identical(remainder, "")) {
        return(adduct)
      }

      has_pos_h4n <- any(grepl("^\\+[0-9]*H4N$", tokens, perl = TRUE))
      has_pos_h <- any(grepl("^\\+[0-9]*H$", tokens, perl = TRUE))

      gcd2 <- function(a, b) {
        while (b != 0L) {
          t <- b
          b <- a %% b
          a <- t
        }
        abs(a)
      }
      gcd_vec <- function(x) {
        Reduce(gcd2, as.integer(abs(x)))
      }

      tg_mat <- stri_match_first_regex(tokens, paste0("^", tok_re, "$"))
      signs <- ifelse(tg_mat[, 2L] == "+", 1L, -1L)
      mults <- ifelse(nzchar(tg_mat[, 3L]), as.integer(tg_mat[, 3L]), 1L)
      formulas <- tg_mat[, 4L]

      is_carrier <- formulas %in%
        carriers |
        ((has_pos_h4n || has_pos_h) & formulas == "H3N")

      carrier_net <- list()
      if (any(is_carrier)) {
        rs_c <- rowsum.default(
          signs[is_carrier] * mults[is_carrier],
          formulas[is_carrier],
          reorder = FALSE
        )
        carrier_net <- as.list(stats::setNames(
          as.integer(rs_c[, 1L]),
          rownames(rs_c)
        ))
      }

      mod_idx <- which(!is_carrier)
      neg_atoms <- list()
      pos_atoms <- list()
      if (length(mod_idx) > 0L) {
        mod_forms <- formulas[mod_idx]
        atoms_list <- lapply(mod_forms, parse_atomic_formula)
        if (any(lengths(atoms_list) == 0L)) {
          return(adduct)
        }
        gs <- vapply(atoms_list, gcd_vec, integer(1L))
        emp_atoms_list <- Map(
          function(a, g) lapply(a, function(v) as.integer(v) %/% g),
          atoms_list,
          gs
        )
        emp_fs <- vapply(emp_atoms_list, hill_formula, character(1L))
        rs_m <- rowsum.default(
          signs[mod_idx] * mults[mod_idx] * gs,
          emp_fs,
          reorder = FALSE
        )
        emp_names <- rownames(rs_m)
        emp_nets <- as.integer(rs_m[, 1L])
        emp_first <- match(emp_names, emp_fs)

        neg_e <- which(emp_nets < 0L)
        if (length(neg_e) > 0L) {
          neg_ea <- emp_atoms_list[emp_first[neg_e]]
          neg_els <- unlist(lapply(neg_ea, names), use.names = FALSE)
          neg_cnts <- unlist(neg_ea, use.names = FALSE) *
            rep.int(abs(emp_nets[neg_e]), lengths(neg_ea))
          rs_neg <- rowsum.default(neg_cnts, neg_els, reorder = FALSE)
          neg_atoms <- as.list(stats::setNames(
            as.integer(rs_neg[, 1L]),
            rownames(rs_neg)
          ))
        }

        pos_e <- which(emp_nets > 0L)
        if (length(pos_e) > 0L) {
          pos_ea <- emp_atoms_list[emp_first[pos_e]]
          pos_els <- unlist(lapply(pos_ea, names), use.names = FALSE)
          pos_cnts <- unlist(pos_ea, use.names = FALSE) *
            rep.int(emp_nets[pos_e], lengths(pos_ea))
          rs_pos <- rowsum.default(pos_cnts, pos_els, reorder = FALSE)
          pos_atoms <- as.list(stats::setNames(
            as.integer(rs_pos[, 1L]),
            rownames(rs_pos)
          ))
        }
      }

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

      new_mods <- character()

      # Negative atomic term (loss)
      if (length(neg_atoms) > 0L) {
        f <- hill_formula(neg_atoms)
        if (nzchar(f)) new_mods <- c(new_mods, paste0("-", f))
      }

      # Negative carrier terms
      neg_carriers <- Filter(function(x) x < 0L, carrier_net)
      if (length(neg_carriers) > 0L) {
        nms_neg <- sort(names(neg_carriers))
        ns_neg <- abs(unlist(neg_carriers[nms_neg], use.names = FALSE))
        new_mods <- c(
          new_mods,
          paste0("-", ifelse(ns_neg > 1L, as.character(ns_neg), ""), nms_neg)
        )
      }

      # Positive atomic term (addition)
      if (length(pos_atoms) > 0L) {
        f <- hill_formula(pos_atoms)
        if (nzchar(f)) new_mods <- c(new_mods, paste0("+", f))
      }

      # Positive carrier terms
      pos_carriers <- Filter(function(x) x > 0L, carrier_net)
      if (length(pos_carriers) > 0L) {
        nms_pos <- sort(names(pos_carriers))
        ns_pos <- unlist(pos_carriers[nms_pos], use.names = FALSE)
        new_mods <- c(
          new_mods,
          paste0("+", ifelse(ns_pos > 1L, as.character(ns_pos), ""), nms_pos)
        )
      }

      paste0("[", core, paste0(new_mods, collapse = ""), "]", suffix)
    },
    character(1L),
    USE.NAMES = FALSE
  )

  out <- adduct_strings
  out[valid_mask] <- u_simplified[fastmatch::fmatch(
    adduct_strings[valid_mask],
    u_adducts
  )]
  out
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

  if (strip_label) {
    edge_map <- edge_map |>
      tidytable::mutate(
        !!as.name(mod_col) := gsub(" .*", "", !!as.name(mod_col))
      )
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

  target_sym <- as.name(target_col)
  out <- joined |>
    tidytable::mutate(
      feature_id = !!target_sym,
      adduct = .apply_modifier_column_fast(
        adduct,
        !!as.name(mod_col),
        mod_sign
      ),
      source = source_label,
      !!target_sym := NULL
    )

  if (identical(mod_col, "loss")) {
    out <- out |>
      tidytable::mutate(loss_term = as.character(!!as.name(mod_col)))
  }

  out |>
    tidytable::select(-tidyselect::all_of(mod_col)) |>
    harmonize_adducts(adducts_translations = adducts_translations)
}

#' Propagate a modifier from the SOURCE feature's hypothesis to the DESTINATION
#' feature, creating a new hypothesis for the destination.
#'
#' Unlike `expand_with_modifier` (which appends the modifier to the destination
#' feature's EXISTING hypothesis), this function takes the SOURCE feature's
#' hypothesis, appends the modifier, and assigns the result to the DESTINATION.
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

#' Add +mod or -mod suffix to existing adduct strings on selected features
#' @keywords internal
expand_with_modifier <- function(
  base_hyps,
  edges,
  edge_feature_col,
  mod_col,
  mod_sign,
  strip_label = FALSE
) {
  if (nrow(edges) == 0L || nrow(base_hyps) == 0L) {
    return(base_hyps[0L, ])
  }

  targets <- edges |>
    tidytable::distinct(
      feature_id = !!as.name(edge_feature_col),
      !!as.name(mod_col)
    )

  if (strip_label) {
    targets <- targets |>
      tidytable::mutate(
        !!as.name(mod_col) := gsub(" .*", "", !!as.name(mod_col))
      )
  }

  out <- base_hyps |>
    tidytable::inner_join(targets, by = "feature_id") |>
    tidytable::mutate(
      adduct = .apply_modifier_column_fast(
        adduct,
        !!as.name(mod_col),
        mod_sign
      ),
      source = if (mod_sign == "+") "cluster" else "loss"
    )

  if (identical(mod_col, "loss")) {
    out <- out |>
      tidytable::mutate(loss_term = as.character(!!as.name(mod_col)))
  }

  out |>
    tidytable::select(-tidyselect::all_of(mod_col)) |>
    harmonize_adducts(adducts_translations = adducts_translations)
}
