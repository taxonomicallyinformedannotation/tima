# Test-only lookup builder for typed adduct universes

# Build a distinct adduct lookup table from the typed universe
build_adduct_lookup <- function(universe) {
  if (nrow(universe) == 0L) {
    return(.empty_adduct_lookup())
  }

  isotope_shift <- ISOTOPE_MASS_SHIFT_DALTONS

  u_add <- universe$adduct
  ord <- order(u_add, method = "radix")
  keep <- ord[!duplicated(u_add[ord])]

  out <- universe[keep, , drop = FALSE]
  am_pm <- if ("adduct_mass_per_monomer" %in% colnames(out)) {
    tidytable::coalesce(as.numeric(out$adduct_mass_per_monomer), 0)
  } else {
    rep(0, nrow(out))
  }
  abs_z <- abs(out$z)
  out$adduct_mass_per_monomer <- am_pm
  out$mz_slope <- out$n_mer / abs_z
  out$mz_offset <- (out$n_mer *
    am_pm +
    out$adduct_mass +
    out$n_iso * isotope_shift) /
    abs_z
  out$carrier_key <- ""
  out$cluster_key <- ""
  out$loss_key <- ""

  tidytable::as_tidytable(out)
}
