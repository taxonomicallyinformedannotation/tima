#' @title Evidence-based ion species discovery
#'
#' @description
#' Scalable discovery of supported ion species from a feature table and a
#' typed adduct universe. Each (feature, adduct) hypothesis implies a neutral
#' mass `M`; hypotheses agreeing on `M` (within ppm tolerance) and RT window
#' constitute mutual **evidence** for all such hypotheses.
#'
#' **Evidence model**: `evidence_count` is NOT a quality score. It is the count
#' of independent features that mutually support this (feature, adduct) hypothesis
#' via mass/RT consistency. A count of 1 means the hypothesis is self-consistent
#' with library masses. A count of 2+ means peer features agree on the same
#' neutral mass under different (or same) adduct assumptions. Higher counts
#' provide additional confidence but do not invalidate count=1 hypotheses.
#'
#' Discovers uniformly:
#'   * adduct switches    (`[M+H]+` vs `[M+Na]+`)
#'   * multimers          (`[M+H]+` vs `[2M+H]+`)
#'   * multicharged       (`[M+H]+` vs `[M+2H]2+`)
#'   * neutral losses     (`[M+H]+` vs `[M-H2O+H]+`)
#'   * isotopologues      (`[M+H]+` vs `[M1+H]+`)
#'
#' Memory/time scaling: NO feature×universe Cartesian materialization. For
#' each adduct row we compute implied neutral mass vectorially over all
#' features at once, then prefilter against the supplied library exact masses
#' (sorted + `findInterval`, O(log m)). A hard per-feature cap further
#' protects against pathological universes. With 50k features and a typical
#' library this stays in low GB and runs in seconds.
#'
#' @include adduct_universe.R
#' @include parse_adduct.R
#' @keywords internal
#' @name mass_evidence
NULL

#' Compute implied neutral mass for a (feature mz, adduct row) pair, taking
#' isotopologue shifts, per-monomer cluster/loss attachment (the "inside-
#' multimer" variants such as `[2(M-H2O)+H]+`), and signed charge into account.
#'
#' Formula:
#'   M = (|z| * mz - iso_shift - adduct_mass) / n_mer - adduct_mass_per_monomer
#'
#' For the historical outside-only universe rows `adduct_mass_per_monomer == 0`
#' which reduces to the legacy formula.
#'
#' @keywords internal
implied_neutral_mass <- function(
  mz,
  n_mer,
  z,
  adduct_mass,
  n_iso = 0L,
  adduct_mass_per_monomer = 0
) {
  iso_shift <- as.integer(n_iso) * ISOTOPE_MASS_SHIFT_DALTONS
  (abs(as.integer(z)) * as.numeric(mz) - iso_shift - adduct_mass) /
    as.integer(n_mer) -
    adduct_mass_per_monomer
}

#' Test whether each query mass has at least one library mass within the given
#' combined tolerance (ppm OR dalton, whichever is less restrictive at that mass).
#' Uses two `findInterval()` calls per mass. Returns a logical vector.
#' @keywords internal
.has_library_match_within_tolerance <- function(
  masses,
  exact_masses_sorted,
  tolerance_ppm,
  tolerance_dalton = NULL
) {
  n <- length(masses)
  L <- length(exact_masses_sorted)
  if (n == 0L || L == 0L) {
    return(rep(FALSE, n))
  }
  # Per-mass combined absolute tolerance: max(dalton, ppm * mass * 1e-6)
  tol <- if (is.null(tolerance_dalton)) {
    tolerance_ppm * 1e-6 * masses
  } else {
    pmax.int(tolerance_dalton, tolerance_ppm * 1e-6 * masses)
  }
  lo <- masses - tol
  hi <- masses + tol
  fi_lo <- findInterval(lo, exact_masses_sorted, left.open = TRUE)
  next_idx <- fi_lo + 1L
  in_bounds <- !is.na(fi_lo) & next_idx <= L & masses > 0
  next_idx[!in_bounds] <- 1L
  in_bounds & (exact_masses_sorted[next_idx] <= hi)
}

#' Number of 13C in the isotopologue that each peak is
#'
#' @description A peak is the isotopologue of a co-eluting lighter one when
#'   their spacing agrees with 13C and is closer to it than to one hydrogen:
#'   within the mass tolerance, the 13C peak of `[M-H]-` could also be `[M]-`.
#'   Both can be most intense in different samples, so samples are ignored.
#'
#' @return Integer vector, `0` for monoisotopic peaks
#' @noRd
.count_isotopes <- function(
  mzs,
  rts,
  tolerance_ppm,
  tolerance_dalton,
  tolerance_rt
) {
  n_isotopes <- integer(length(mzs))
  by_mz <- order(mzs, na.last = NA)
  sorted_mzs <- mzs[by_mz]
  tolerance <- pmax(tolerance_dalton %||% 0, tolerance_ppm * 1e-6 * sorted_mzs)
  halfway <- (ISOTOPE_MASS_SHIFT_DALTONS + ATOMIC_MONOISOTOPIC_MASS[["H"]]) / 2
  upper <- pmin(halfway, ISOTOPE_MASS_SHIFT_DALTONS + tolerance)
  below <- findInterval(sorted_mzs - upper, sorted_mzs)
  n_light <- pmax(
    0L,
    findInterval(
      sorted_mzs - ISOTOPE_MASS_SHIFT_DALTONS + tolerance,
      sorted_mzs
    ) -
      below
  )
  heavy <- by_mz[rep.int(seq_along(n_light), n_light)]
  light <- by_mz[sequence(n_light, from = below + 1L)]
  coeluting <- which(
    abs(rts[heavy] - rts[light]) <= tolerance_rt & mzs[light] < mzs[heavy]
  )
  heavy <- heavy[coeluting]
  light <- light[coeluting]
  repeat {
    counted <- n_isotopes
    n_heavy <- n_isotopes[light] + 1L
    ascending <- order(n_heavy)
    n_isotopes[heavy[ascending]] <- n_heavy[ascending]
    if (identical(n_isotopes, counted)) {
      return(n_isotopes)
    }
  }
}

#' Cluster the implied masses of co-eluting ions
#'
#' Ions are cut at gaps wider than the tolerances, in mass and in retention time
#' in turn. This never separates two ions that agree in both, whatever else
#' elutes. Missing values are clustered apart.
#'
#' @return Integer mass cluster of each ion
#' @noRd
.cluster_coeluting_masses <- function(
  m_vec,
  rt_vec,
  s_id_vec,
  tolerance_ppm,
  tolerance_dalton,
  tolerance_rt
) {
  if (length(m_vec) == 0L) {
    return(integer(0L))
  }
  cut_at_gaps <- function(groups, values, tolerances) {
    ord <- order(groups, values, method = "radix")
    gap <- diff(values[ord])
    is_cut <- diff(groups[ord]) != 0L | is.na(gap) | gap > tolerances[ord][-1L]
    groups[ord] <- cumsum(c(TRUE, is_cut))
    groups
  }
  tolerances_m <- pmax(tolerance_dalton %||% 0, tolerance_ppm * 1e-6 * m_vec)
  tolerances_rt <- rep(tolerance_rt, length(rt_vec))
  groups <- s_id_vec
  n_groups <- 0L
  repeat {
    groups <- groups |>
      cut_at_gaps(m_vec, tolerances_m) |>
      cut_at_gaps(rt_vec, tolerances_rt)
    if (max(groups) == n_groups) {
      break
    }
    n_groups <- max(groups)
  }
  groups
}

#' Add chemically informed plausibility metadata to the typed universe.
#'
#' The evidence engine uses these tiers to prefer common/core ion species and
#' to require stronger support for exotic combinations (metals, uncommon
#' neutral losses, solvent clusters, etc.).
#' @keywords internal
annotate_adduct_universe_metadata <- function(universe, polarity) {
  common_carriers <- switch(
    polarity,
    pos = c("H", "Na", "K", "H4N", "Mg", "Ca"),
    neg = c("H", "F", "Cl", "Br"),
    character()
  )
  common_losses <- c(
    "H2O",
    "H4O2",
    "H8O4",
    "H3N",
    "CO",
    "CO2",
    "SO2",
    "SO3",
    "HF",
    "CF2",
    "CF2O",
    "CF3",
    "CHF2",
    "C2F2",
    "C2F4",
    "C3F6"
  )
  common_clusters <- c(
    "C2H3N",
    "C2H7N",
    "NaCl",
    "C2H6OS"
  )

  out <- tidytable::as_tidytable(
    as.data.frame(universe, stringsAsFactors = FALSE)
  )
  carrier_names <- lapply(out$carriers, names)
  loss_names <- lapply(out$losses, names)
  cluster_names <- lapply(out$clusters, names)

  .all_in_set <- function(lst, allowed) {
    n_l <- length(lst)
    out_ok <- rep.int(TRUE, n_l)
    lens <- lengths(lst)
    flat <- unlist(lst, use.names = FALSE)
    bad <- !(flat %in% allowed)
    if (any(bad)) {
      grp <- rep.int(seq_len(n_l), lens)
      out_ok[unique(grp[bad])] <- FALSE
    }
    out_ok
  }

  has_only_common_carriers <- .all_in_set(carrier_names, common_carriers)
  has_only_common_losses <- .all_in_set(loss_names, common_losses)
  has_only_common_clusters <- .all_in_set(cluster_names, common_clusters)

  baseline_name <- switch(
    polarity,
    pos = "[M+H]+",
    neg = "[M-H]-",
    NA_character_
  )
  out <- out |>
    tidytable::mutate(
      n_carrier_terms = lengths(carrier_names),
      n_loss_terms = lengths(loss_names),
      n_cluster_terms = lengths(cluster_names),
      has_cluster = n_cluster_terms > 0L,
      has_loss = n_loss_terms > 0L,
      has_only_common_carriers = has_only_common_carriers,
      has_only_common_losses = has_only_common_losses,
      has_only_common_clusters = has_only_common_clusters,
      has_exotic_carrier = !has_only_common_carriers,
      is_baseline = adduct == baseline_name,
      adduct_tier = as.integer(tidytable::case_when(
        is.na(is_baseline) ~ NA_integer_,
        is_baseline ~ 0L,
        !has_loss &
          !has_cluster &
          has_only_common_carriers &
          abs(z) == 1L &
          n_mer <= 2L ~ 1L,
        !has_cluster &
          has_only_common_carriers &
          has_only_common_losses &
          n_loss_terms <= 1L &
          abs(z) <= 2L &
          n_mer <= 2L ~ 2L,
        !has_exotic_carrier &
          n_loss_terms <= 2L &
          n_cluster_terms <= 1L &
          abs(z) <= 2L &
          n_mer <= 3L ~ 3L,
        TRUE ~ 4L
      )),
      requires_core_support = adduct_tier >= 2L,
      min_cluster_support = as.integer(tidytable::case_when(
        is.na(adduct_tier) ~ NA_integer_,
        adduct_tier <= 1L ~ 1L,
        adduct_tier == 2L ~ 2L,
        adduct_tier == 3L ~ 3L,
        TRUE ~ 4L
      )),
      is_core_adduct = adduct_tier <= 1L
    )

  out
}
