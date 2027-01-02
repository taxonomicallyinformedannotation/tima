#' Return an empty adduct lookup table with the standard 11-column schema
#' @noRd
.empty_adduct_lookup <- function() {
  tidytable::tidytable(
    adduct = character(),
    n_mer = integer(),
    z = integer(),
    n_iso = integer(),
    adduct_mass = numeric(),
    adduct_mass_per_monomer = numeric(),
    mz_slope = numeric(),
    mz_offset = numeric(),
    carrier_key = character(),
    cluster_key = character(),
    loss_key = character()
  )
}

#' Calculate neutral masses using typed-universe lookup when available
#' @keywords internal
calculate_neutral_mass_from_lookup <- function(
  mzs,
  adducts,
  adduct_lookup = NULL,
  fallback = TRUE
) {
  adducts <- as.character(adducts)
  mzs <- as.numeric(mzs)
  out <- rep(NA_real_, length(adducts))

  if (!is.null(adduct_lookup) && nrow(adduct_lookup) > 0L) {
    idx <- fastmatch::fmatch(adducts, adduct_lookup$adduct)
    matched <- !is.na(idx)
    if (any(matched)) {
      m_idx <- idx[matched]
      am_pm_col <- adduct_lookup$adduct_mass_per_monomer %||%
        rep(0, nrow(adduct_lookup))
      out[matched] <- implied_neutral_mass(
        mz = mzs[matched],
        n_mer = adduct_lookup$n_mer[m_idx],
        z = adduct_lookup$z[m_idx],
        adduct_mass = adduct_lookup$adduct_mass[m_idx],
        n_iso = adduct_lookup$n_iso[m_idx],
        adduct_mass_per_monomer = am_pm_col[m_idx]
      )
    }
    if (!fallback || all(matched)) {
      return(out)
    }
    unmatched <- !matched & !is.na(adducts)
    if (any(unmatched)) {
      out[unmatched] <- calculate_mass_of_m_batch(
        adducts = adducts[unmatched],
        mzs = mzs[unmatched]
      )
    }
    return(out)
  }

  calculate_mass_of_m_batch(adducts = adducts, mzs = mzs)
}

#' Calculate expected m/z using typed-universe lookup when available
#' @keywords internal
calculate_mz_from_lookup <- function(
  neutral_mass,
  adducts,
  adduct_lookup = NULL,
  fallback = TRUE
) {
  adducts <- as.character(adducts)
  neutral_mass <- as.numeric(neutral_mass)
  if (length(neutral_mass) == 1L) {
    neutral_mass <- rep(neutral_mass, length(adducts))
  }
  out <- rep(NA_real_, length(adducts))

  if (!is.null(adduct_lookup) && nrow(adduct_lookup) > 0L) {
    isotope_shift <- ISOTOPE_MASS_SHIFT_DALTONS
    idx <- fastmatch::fmatch(adducts, adduct_lookup$adduct)
    matched <- !is.na(idx)
    if (any(matched)) {
      m_idx <- idx[matched]
      am_pm_col <- adduct_lookup$adduct_mass_per_monomer %||%
        rep(0, nrow(adduct_lookup))
      out[matched] <- calculate_mz_from_neutral_mass(
        neutral_mass = neutral_mass[matched],
        n_mer = adduct_lookup$n_mer[m_idx],
        z = adduct_lookup$z[m_idx],
        adduct_mass = adduct_lookup$adduct_mass[m_idx],
        adduct_mass_per_monomer = am_pm_col[m_idx]
      ) +
        (adduct_lookup$n_iso[m_idx] * isotope_shift) /
          abs(adduct_lookup$z[m_idx])
    }
    if (!fallback || all(matched)) {
      return(out)
    }
    unmatched <- !matched & !is.na(adducts)
    if (any(unmatched)) {
      out[unmatched] <- calculate_mz_from_mass_batch(
        neutral_masses = neutral_mass[unmatched],
        adducts = adducts[unmatched]
      )
    }
    return(out)
  }

  calculate_mz_from_mass_batch(
    neutral_masses = neutral_mass,
    adducts = adducts
  )
}
