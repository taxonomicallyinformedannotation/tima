# Test-only adduct universe matching helpers moved out of R/adduct_universe_matching.R

# Canonical key for a named integer component vector
component_count_key <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return("")
  }
  x_vals <- as.integer(unname(x))
  names(x_vals) <- names(x)
  x <- x_vals
  keep <- !is.na(x) & x != 0L & !is.na(names(x)) & nzchar(names(x))
  x <- x[keep]
  if (length(x) == 0L) {
    return("")
  }
  x <- x[order(names(x))]
  paste0(names(x), ":", x, collapse = "|")
}

# Return the single component added when `to` differs from `from` by +1 term
single_component_increment <- function(from, to) {
  if (is.null(from) || length(from) == 0L) {
    from <- integer()
  } else {
    from_vals <- as.integer(unname(from))
    names(from_vals) <- names(from)
    from <- from_vals
  }
  if (is.null(to) || length(to) == 0L) {
    to <- integer()
  } else {
    to_vals <- as.integer(unname(to))
    names(to_vals) <- names(to)
    to <- to_vals
  }

  all_names <- sort(unique(c(names(from), names(to))))
  if (length(all_names) == 0L) {
    return(NA_character_)
  }

  from_full <- stats::setNames(integer(length(all_names)), all_names)
  to_full <- stats::setNames(integer(length(all_names)), all_names)
  if (length(from) > 0L) {
    from_full[names(from)] <- from
  }
  if (length(to) > 0L) {
    to_full[names(to)] <- to
  }

  delta <- to_full - from_full
  if (sum(delta == 1L) == 1L && all(delta %in% c(0L, 1L)) && sum(delta) == 1L) {
    return(names(delta)[delta == 1L][[1L]])
  }
  NA_character_
}

# Vectorized canonical keys for a list of named integer component vectors
.fast_component_count_keys <- function(comp_list) {
  n <- length(comp_list)
  if (n == 0L) {
    return(character(0L))
  }
  lens <- lengths(comp_list)
  out <- character(n)
  non_empty <- which(lens > 0L)
  if (length(non_empty) == 0L) {
    return(out)
  }
  single_idx <- non_empty[lens[non_empty] == 1L]
  if (length(single_idx) > 0L) {
    unlisted_s <- unlist(comp_list[single_idx], recursive = FALSE)
    vals <- as.integer(unname(unlisted_s))
    nms <- names(unlisted_s) %||% rep.int("", length(vals))
    valid_s <- !is.na(vals) & vals != 0L & !is.na(nms) & nzchar(nms)
    if (any(valid_s)) {
      s_ok <- single_idx[valid_s]
      out[s_ok] <- paste0(nms[valid_s], ":", vals[valid_s])
    }
  }
  multi_idx <- non_empty[lens[non_empty] > 1L]
  if (length(multi_idx) > 0L) {
    out[multi_idx] <- vapply(
      comp_list[multi_idx],
      component_count_key,
      character(1L)
    )
  }
  out
}

# Vectorized single-component increment labels across index pairs
.fast_single_component_increments <- function(comp_list, from_idx, to_idx) {
  n_pairs <- length(from_idx)
  if (n_pairs == 0L) {
    return(character(0L))
  }
  lens <- lengths(comp_list)
  tots <- vapply(
    comp_list,
    function(x) {
      if (length(x) == 0L) {
        return(0L)
      }
      vals <- as.integer(unname(x))
      nms <- names(x)
      keep <- !is.na(vals) & vals != 0L & !is.na(nms) & nzchar(nms)
      if (!any(keep)) {
        return(0L)
      }
      if (any(vals[keep] < 0L)) {
        return(NA_integer_)
      }
      sum(vals[keep])
    },
    integer(1L)
  )
  t_from <- tots[from_idx]
  t_to <- tots[to_idx]
  l_from <- lens[from_idx]
  l_to <- lens[to_idx]
  out <- rep(NA_character_, n_pairs)

  simple_01 <- which(l_from == 0L & l_to == 1L & !is.na(t_to) & t_to == 1L)
  if (length(simple_01) > 0L) {
    unlisted_01 <- unlist(comp_list[to_idx[simple_01]], recursive = FALSE)
    nms <- names(unlisted_01) %||% rep.int(NA_character_, length(simple_01))
    nms[!nzchar(nms)] <- NA_character_
    out[simple_01] <- nms
  }

  cand_other <- which(
    !(l_from == 0L & l_to == 1L & !is.na(t_to) & t_to == 1L) &
      (is.na(t_from) | is.na(t_to) | (t_to - t_from == 1L))
  )
  if (length(cand_other) > 0L) {
    out[cand_other] <- vapply(
      cand_other,
      function(k) {
        single_component_increment(
          from = comp_list[[from_idx[[k]]]],
          to = comp_list[[to_idx[[k]]]]
        )
      },
      character(1L)
    )
  }
  out
}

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
  out$carrier_key <- .fast_component_count_keys(out$carriers)
  out$cluster_key <- .fast_component_count_keys(out$clusters)
  out$loss_key <- .fast_component_count_keys(out$losses)

  tidytable::as_tidytable(out)
}
