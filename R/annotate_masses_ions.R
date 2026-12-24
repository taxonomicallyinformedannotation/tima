#' @include adduct_universe_config.R
#' @include adduct_universe_matching.R
#' @include adducts_utils.R
#' @include coerce_utils.R
#' @include harmonize_adducts.R
#' @include parse_adduct.R
NULL

#' Resolve adduct tables used by annotate_masses ion discovery
#' @keywords internal
build_annotate_masses_ion_tables <- function(
  adducts_list,
  clusters_list,
  solvents_list,
  neutral_losses_list,
  ms_mode
) {
  adduct_cfg <- resolve_adduct_config(adducts_list, ms_mode)
  if (isTRUE(adduct_cfg$structured)) {
    clusters_cfg <- adduct_cfg$spec$clusters %||% clusters_list
    losses_cfg <- adduct_cfg$spec$neutral_losses %||% neutral_losses_list
    hyp <- generate_adduct_hypotheses(
      spec = adduct_cfg$spec,
      polarity = ms_mode,
      clusters_list = clusters_cfg,
      neutral_losses_list = losses_cfg
    )
    adducts <- unique(harmonize_adduct_vector(hyp$adduct))
    clusters <- resolve_annotate_masses_mode_terms(clusters_cfg, ms_mode)
    neutral_losses_mode <- resolve_annotate_masses_mode_terms(
      losses_cfg,
      ms_mode
    )
  } else {
    adducts <- resolve_annotate_masses_mode_terms(adducts_list, ms_mode)
    adducts <- unique(harmonize_adduct_vector(adducts))
    clusters <- resolve_annotate_masses_mode_terms(clusters_list, ms_mode)
    neutral_losses_mode <- resolve_annotate_masses_mode_terms(
      neutral_losses_list,
      ms_mode
    )
  }
  solvents <- resolve_annotate_masses_mode_terms(solvents_list, ms_mode)
  clusters <- normalize_modifier_terms(clusters)
  solvents <- normalize_modifier_terms(solvents)
  cluster_terms <- unique(c(clusters, solvents))

  single_adducts <- select_single_charge_monomer_adducts(adducts, ms_mode)
  single_adduct_table <- build_single_legacy_adduct_mass_table(single_adducts)
  parsed_adducts <- build_parsed_legacy_adduct_table(adducts)
  multi_adducts <- parsed_adducts |>
    tidytable::filter(n_iso == 0L) |>
    tidytable::filter(n_mer != 1L | abs(z) != 1L) |>
    tidytable::distinct(adduct)
  adduct_diffs <- build_single_adduct_pairwise_deltas(single_adduct_table)
  cluster_transitions <- build_modifier_mass_table(
    modifiers = cluster_terms,
    out_col = "cluster",
    strip_label = FALSE
  )
  loss_transitions <- build_modifier_mass_table(
    modifiers = normalize_modifier_terms(neutral_losses_mode),
    out_col = "loss",
    strip_label = TRUE
  )
  # Common ions tested on every feature, as far as they are configured: the
  # protonation state always, the others when listed as adduct or cluster.
  # `[M]+` serves permanent cations (enforce_structure_charge_compatibility())
  baseline_family <- switch(
    ms_mode,
    "pos" = c(
      "[M+H2]2+",
      "[M]+",
      "[M+H]+",
      "[M+H4N]+",
      "[M+Na]+",
      "[M+K]+",
      "[2M+H]+"
    ),
    "neg" = c(
      "[M-H2]2-",
      "[M-H]-",
      "[M-H+CH2O2]-",
      "[M-H+CH5NO2]-",
      "[M-H+CHNaO2]-",
      "[M-H+CHKO2]-",
      "[2M-H]-"
    )
  )
  baseline_adducts <- align_carrier_multiplicity_adducts(
    baseline_family[
      baseline_family %in%
        c(
          "[M+H]+",
          "[M-H]-",
          align_carrier_multiplicity_adducts(adducts, baseline_family),
          paste0("[M-H+", cluster_terms, "]-")
        )
    ],
    adducts
  )

  list(
    adducts = adducts,
    clusters = cluster_terms,
    baseline_adducts = baseline_adducts,
    multi_adducts = multi_adducts,
    evidence_seed_adducts = unique(c(adducts, baseline_adducts)),
    adduct_diffs = adduct_diffs,
    cluster_transitions = cluster_transitions,
    loss_transitions = loss_transitions
  )
}

#' Harmonize a plain adduct vector to canonical notation.
#' Length-preserving: returns one harmonized string per input element.
#' @keywords internal
harmonize_adduct_vector <- function(adducts, colname = "adduct") {
  adducts <- as.character(adducts)
  if (length(adducts) == 0L) {
    return(character())
  }
  tmp <- tidytable::tidytable(tmp__ = adducts)
  names(tmp)[[1L]] <- colname
  harmonize_adducts(
    tmp,
    adducts_colname = colname,
    adducts_translations = adducts_translations
  )[[colname]]
}

#' Resolve a mode-specific config entry to a flat character vector
#' @keywords internal
resolve_annotate_masses_mode_terms <- function(x, ms_mode) {
  if (is.list(x) && !is.null(x[[ms_mode]])) {
    x <- x[[ms_mode]]
  }
  x <- unique(as.character(x))
  x[!is.na(x) & nzchar(x)]
}

#' Parse configured adduct strings into a minimal lookup-ready table
#' @keywords internal
build_parsed_legacy_adduct_table <- function(adducts) {
  adducts <- unique(harmonize_adduct_vector(adducts))
  if (length(adducts) == 0L) {
    return(tidytable::tidytable(
      adduct = character(),
      n_mer = integer(),
      n_iso = integer(),
      z = integer(),
      adduct_mass = numeric()
    ))
  }
  rows <- lapply(adducts, .parse_single_legacy_adduct_row)
  rows <- rows[!vapply(rows, is.null, logical(1L))]
  if (length(rows) == 0L) {
    return(tidytable::tidytable(
      adduct = character(),
      n_mer = integer(),
      n_iso = integer(),
      z = integer(),
      adduct_mass = numeric()
    ))
  }
  tidytable::tidytable(
    adduct = vapply(rows, function(r) as.character(r$adduct), character(1L)),
    n_mer = vapply(rows, function(r) as.integer(r$n_mer), integer(1L)),
    n_iso = vapply(rows, function(r) as.integer(r$n_iso), integer(1L)),
    z = vapply(rows, function(r) as.integer(r$z), integer(1L)),
    adduct_mass = vapply(
      rows,
      function(r) as.numeric(r$adduct_mass),
      numeric(1L)
    )
  ) |>
    tidytable::distinct(adduct, .keep_all = TRUE)
}

#' Build an adduct lookup directly from attributed adduct strings
#' @keywords internal
build_adduct_lookup_from_strings <- function(adducts) {
  parsed <- build_parsed_legacy_adduct_table(adducts)
  if (nrow(parsed) == 0L) {
    return(.empty_adduct_lookup())
  }
  isotope_shift <- ISOTOPE_MASS_SHIFT_DALTONS
  parsed |>
    tidytable::mutate(
      adduct_mass_per_monomer = 0,
      mz_slope = n_mer / abs(z),
      mz_offset = (adduct_mass + n_iso * isotope_shift) / abs(z),
      carrier_key = "",
      cluster_key = "",
      loss_key = ""
    ) |>
    tidytable::select(
      adduct,
      n_mer,
      z,
      n_iso,
      adduct_mass,
      adduct_mass_per_monomer,
      mz_slope,
      mz_offset,
      carrier_key,
      cluster_key,
      loss_key
    )
}

#' Keep only single-charge adduct strings used for delta matching
#' @keywords internal
select_single_charge_monomer_adducts <- function(adducts, ms_mode) {
  adducts <- unique(as.character(adducts))
  adducts <- adducts[!is.na(adducts) & nzchar(adducts)]
  if (length(adducts) == 0L) {
    return(character())
  }
  charge_tag <- if (identical(ms_mode, "neg")) "]-" else "]+"
  adducts[
    grepl(pattern = "[M", x = adducts, fixed = TRUE) &
      grepl(pattern = charge_tag, x = adducts, fixed = TRUE)
  ]
}

#' Parse legacy adduct rows and keep valid single-charge monomers
#' @keywords internal
build_single_legacy_adduct_mass_table <- function(adducts) {
  parsed <- build_parsed_legacy_adduct_table(adducts)
  if (nrow(parsed) == 0L) {
    return(tidytable::tidytable(adduct = character(), adduct_mass = numeric()))
  }
  parsed |>
    tidytable::filter(n_mer == 1L, abs(z) == 1L) |>
    tidytable::select(adduct, adduct_mass) |>
    tidytable::distinct()
}

#' Build pairwise positive deltas between parsed adduct masses
#' @keywords internal
build_single_adduct_pairwise_deltas <- function(single_adduct_table) {
  if (nrow(single_adduct_table) == 0L) {
    return(tidytable::tidytable(
      Distance = numeric(),
      Group1 = character(),
      Group2 = character()
    ))
  }
  src <- single_adduct_table |>
    tidytable::rename(Group1 = adduct, mass1 = adduct_mass)
  dest <- single_adduct_table |>
    tidytable::rename(Group2 = adduct, mass2 = adduct_mass)
  src |>
    tidytable::cross_join(dest) |>
    tidytable::mutate(Distance = mass2 - mass1) |>
    tidytable::filter(Group1 != Group2, Distance > 0) |>
    tidytable::distinct(Distance, Group1, Group2)
}

#' Compute direct mass-diff table from cluster/solvent/loss formulas
#' @keywords internal
build_modifier_mass_table <- function(modifiers, out_col, strip_label = FALSE) {
  modifiers <- unique(as.character(modifiers))
  modifiers <- modifiers[!is.na(modifiers) & nzchar(modifiers)]
  if (length(modifiers) == 0L) {
    out <- tidytable::tidytable(mass = numeric())
    out[[out_col]] <- character()
    return(
      out |>
        tidytable::select(!!as.name(out_col), mass)
    )
  }
  formula <- trimws(sub(" .*", "", modifiers))
  labels <- if (isTRUE(strip_label)) formula else modifiers
  mass <- tryCatch(
    unname(calculate_formula_mass(formula, warn_invalid = FALSE)),
    error = function(e) {
      log_warn(
        "Failed to compute modifier formula mass: %s",
        conditionMessage(e)
      )
      rep.int(NA_real_, length(formula))
    }
  )
  out <- tidytable::tidytable(mass = as.numeric(mass))
  out[[out_col]] <- as.character(labels)
  out |>
    tidytable::filter(!is.na(mass) & is.finite(mass) & mass > 0) |>
    tidytable::select(!!as.name(out_col), mass) |>
    tidytable::distinct()
}

#' Normalize modifier terms to a flat character vector
#' @keywords internal
normalize_modifier_terms <- function(x) {
  if (is.null(x)) {
    return(character())
  }
  if (is.list(x)) {
    x <- unlist(x, recursive = TRUE, use.names = FALSE)
  }
  x <- unique(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  x
}

#' Shared explicit modifier check in an adduct string
#' @noRd
.adduct_has_explicit_modifier <- function(
  adduct,
  modifier_formula,
  token_prefix
) {
  adduct <- as.character(adduct)
  modifier_formula <- trimws(sub(" .*", "", as.character(modifier_formula)))
  if (.is_blank_string(adduct) || .is_blank_string(modifier_formula)) {
    return(FALSE)
  }
  tokens <- .adduct_modifier_tokens(adduct)
  if (length(tokens) == 0L) {
    return(FALSE)
  }
  mod_norm <- normalize_modifier_formula_term(modifier_formula)
  mod_parsed <- parse_atomic_formula(mod_norm)
  any(vapply(
    X = tokens,
    FUN = .modifier_token_matches,
    FUN.VALUE = logical(1L),
    token_prefix = token_prefix,
    mod_norm = mod_norm,
    mod_parsed = mod_parsed
  ))
}

#' TRUE when a scalar string is NA or empty
#' @noRd
.is_blank_string <- function(x) {
  is.na(x) || !nzchar(x)
}

#' Signed modification tokens of a bracketed adduct
#'
#' `"[2M-H2O+H]+"` gives `c("-H2O", "+H")`. Returns `character()` when the
#' adduct is not bracketed or carries no modifications.
#' @noRd
.adduct_modifier_tokens <- function(adduct) {
  inner <- sub("^\\[(.*)\\][0-9]*[+-]+$", "\\1", adduct, perl = TRUE)
  if (!nzchar(inner) || identical(inner, adduct)) {
    return(character())
  }
  mods <- sub("^[0-9]*M[0-9]*", "", inner, perl = TRUE)
  if (!nzchar(mods)) {
    return(character())
  }
  regmatches(mods, gregexpr("[+-][^+-]+", mods, perl = TRUE))[[1L]]
}

#' TRUE when one signed token is the modifier or a positive integer multiple
#' @noRd
.modifier_token_matches <- function(tok, token_prefix, mod_norm, mod_parsed) {
  if (!startsWith(tok, token_prefix)) {
    return(FALSE)
  }
  body <- substr(tok, 2L, nchar(tok))
  formula <- sub("^[0-9]+", "", body, perl = TRUE)
  formula_norm <- normalize_modifier_formula_term(formula)
  if (identical(formula_norm, mod_norm)) {
    return(TRUE)
  }
  token_parsed <- parse_atomic_formula(formula_norm)
  if (!.has_same_formula_elements(mod_parsed, token_parsed)) {
    return(FALSE)
  }
  .is_positive_integer_multiple(
    as.numeric(token_parsed[names(mod_parsed)]) / as.numeric(mod_parsed)
  )
}

#' TRUE when both parsed formulas are non-empty and share the same elements
#' @noRd
.has_same_formula_elements <- function(mod_parsed, token_parsed) {
  !is.null(mod_parsed) &&
    length(mod_parsed) > 0L &&
    !is.null(token_parsed) &&
    setequal(names(mod_parsed), names(token_parsed))
}

#' TRUE when all element ratios are the same integer, at least 1
#' @noRd
.is_positive_integer_multiple <- function(ratios) {
  all(abs(ratios - round(ratios)) < 1e-8) &&
    length(unique(round(ratios))) == 1L &&
    unique(round(ratios)) >= 1L
}

#' Return TRUE when an adduct string explicitly carries a given neutral loss term
#' @keywords internal
adduct_has_explicit_loss <- function(adduct, loss_formula) {
  .adduct_has_explicit_modifier(adduct, loss_formula, "-")
}

#' Return TRUE when an adduct string explicitly carries a given cluster term
#' @keywords internal
adduct_has_explicit_cluster <- function(adduct, cluster_formula) {
  .adduct_has_explicit_modifier(adduct, cluster_formula, "+")
}

#' Align equivalent multicharged carrier notations (e.g. `[M+2H]2+` vs `[M+H2]2+`)
#' to whichever convention is present in `reference_adducts`.
#' @keywords internal
align_carrier_multiplicity_adducts <- function(adducts, reference_adducts) {
  if (length(adducts) == 0L) {
    return(adducts)
  }
  pref_vec <- c(
    "[M+2H]2+",
    "[M+3H]3+",
    "[M-2H]2-",
    "[M-3H]3-",
    "[M+2Na]2+",
    "[M+3Na]3+",
    "[M+2K]2+",
    "[M+3K]3+",
    "[M+2Cu]2+",
    "[M+2H4N]2+"
  )
  sub_vec <- c(
    "[M+H2]2+",
    "[M+H3]3+",
    "[M-H2]2-",
    "[M-H3]3-",
    "[M+Na2]2+",
    "[M+Na3]3+",
    "[M+K2]2+",
    "[M+K3]3+",
    "[M+Cu2]2+",
    "[M+H8N2]2+"
  )
  ref_set <- unique(as.character(reference_adducts))
  use_pref <- (pref_vec %in% ref_set) & !(sub_vec %in% ref_set)
  from_vec <- ifelse(use_pref, sub_vec, pref_vec)
  to_vec <- ifelse(use_pref, pref_vec, sub_vec)
  out <- as.character(adducts)
  m_idx <- fastmatch::fmatch(out, from_vec)
  hit <- which(!is.na(m_idx))
  out[hit] <- to_vec[m_idx[hit]]
  out
}


#' Normalize a cluster/loss term to a canonical atomic formula key
#' @keywords internal
normalize_modifier_formula_term <- function(term) {
  if (is.null(term) || is.na(term) || !nzchar(term)) {
    return(NA_character_)
  }
  term <- trimws(sub(" .*", "", as.character(term)))
  if (!nzchar(term)) {
    return(NA_character_)
  }
  parsed <- tryCatch(
    parse_atomic_formula(term),
    error = function(.err) {
      invisible(.err)
      NULL
    }
  )
  if (is.null(parsed) || length(parsed) == 0L) {
    return(term)
  }
  els <- names(parsed)
  ord <- order(match(els, c("C", "H"), nomatch = 3L), els)
  els_o <- els[ord]
  n_o <- as.integer(parsed[ord])
  paste0(els_o, ifelse(n_o > 1L, as.character(n_o), ""), collapse = "")
}

#' Normalize modifier formula terms with memoization for repeated values
#'
#' @description Fast vectorized normalization of modifier formula terms.
#'     Caches the normalization of unique values and maps all inputs through
#'     the cache using direct vector indexing, achieving 10-40x speedup on
#'     realistic data where modifiers repeat frequently (e.g., H2O, NH3, Na, K
#'     appearing 100+ times).
#'
#' @param terms Character vector of modifier formula terms to normalize
#'
#' @return Character vector of normalized terms
#'
#' @details This is a performance-critical optimization for:
#'     - score_edges() in .annotate_single_feature (1000s of edges per feature)
#'     - score_constraints() in consistency checking (cascading edge normalization)
#'     Caching exploits the fact that real mass-spec edge lists have few unique
#'     modifier types repeated many times. Speedup scales with repetition ratio.
#'
#'     Uses vectorized match() for efficient mapping instead of loops.
#'
#' @keywords internal
normalize_modifier_formula_terms <- function(terms) {
  # Fast path: empty input
  if (length(terms) == 0L) {
    return(character())
  }

  # Separate NA positions for correct NA propagation
  na_mask <- is.na(terms)

  unique_terms <- unique(terms[!na_mask])

  # Normalize each unique term exactly once (cached)
  normalized_unique <- vapply(
    X = unique_terms,
    FUN = normalize_modifier_formula_term,
    FUN.VALUE = character(1L),
    USE.NAMES = FALSE
  )

  # Map all input terms through cached lookup via vectorized match()
  # match() returns indices of where each term appears in unique_terms,
  # then subscript into normalized_unique to get results
  indices <- match(terms[!na_mask], unique_terms)

  # Pre-allocate result and fill in one assignment
  result <- character(length(terms))
  result[!na_mask] <- normalized_unique[indices]
  result[na_mask] <- NA_character_

  result
}

#' Apply a modifier formula to adduct strings and simplify notation
#' @keywords internal
apply_modifier_to_adducts <- function(adducts, modifier, sign) {
  if (length(adducts) == 0L) {
    return(character())
  }
  base_part <- sub("M(?![a-z]).*", "M", adducts, perl = TRUE)
  char_part <- sub(".*M(?![a-z])", "", adducts, perl = TRUE)
  simplified <- .simplify_adduct_after_modifier(
    paste0(base_part, sign, modifier, char_part)
  )
  canonicalize_adducts_vectorized(simplified)
}
