#' @title Harmonize spectra metadata
#'
#' @description Harmonizes spectra header fields by mapping library-specific
#'     column names to standardized field names. Handles different naming
#'     conventions across spectral libraries.
#'
#' @include coerce_utils.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include process_smiles.R
#' @include predicates_utils.R
#' @include validations_params.R
#'
#' @param spectra Data frame containing spectra to harmonize
#' @param metad Metadata identifying the library source
#' @param mode MS ionization mode (must contain 'pos' or 'neg')
#' @param cols Column spec built by `.spectra_column_spec()`: a named list
#'     mapping each standard field to its source column name (or `NULL`, for
#'     the column with the name of the field, if any)
#'
#' @return Data frame with harmonized column names and standardized fields
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' harmonized <- harmonize_spectra(
#'   spectra = raw_spectra,
#'   metad = "GNPS",
#'   mode = "positive",
#'   cols = .spectra_column_spec(
#'     col_na = "Compound_Name",
#'     col_po = "IONMODE",
#'     col_sm = "SMILES",
#'     col_ik = "InChIKey"
#'   )
#' )
#' }
harmonize_spectra <- function(spectra, metad, mode, cols) {
  ctx <- log_operation(
    "harmonize_spectra",
    n_spectra = nrow(spectra),
    mode = mode
  )

  validate_dataframe(spectra, param_name = "spectra")

  # Validate mode contains 'pos' or 'neg'
  if (!grepl("pos|neg", mode, ignore.case = TRUE)) {
    .abort_text(
      c(
        "mode must contain 'pos' or 'neg'",
        "x" = as.character(mode)
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  cols <- .resolve_spectra_columns(cols, names(spectra))
  polarities <- if (!is.null(cols$polarity)) spectra[[cols$polarity]]
  if (nrow(spectra) > 0L && all(is.na(polarities))) {
    log_warn(
      "No spectrum of the library states its polarity (field '%s'); none is used",
      cols$polarity %||% "polarity"
    )
  }
  keep_idx <- .harmonize_polarity_rows(polarities, mode)
  out_cols <- .harmonize_header_columns(
    spectra = spectra,
    cols = cols,
    keep_idx = keep_idx,
    mode = mode,
    metad = metad
  )
  spectra_harmonized <- .harmonize_join_smiles(
    tidytable::as_tidytable(out_cols)
  )

  log_complete(ctx, n_harmonized = nrow(spectra_harmonized))

  spectra_harmonized
}

#' Standard header fields of a spectral library, keyed by `col_*` argument
#'
#' @noRd
.spectra_column_fields <- c(
  col_ad = "adduct",
  col_ce = "collision_energy",
  col_ci = "compound_id",
  col_in = "inchi",
  col_io = "inchi_no_stereo",
  col_ik = "inchikey",
  col_il = "inchikey_connectivity_layer",
  col_na = "name",
  col_po = "polarity",
  col_sm = "smiles",
  col_sn = "smiles_no_stereo",
  col_si = "spectrum_id",
  col_sp = "splash",
  col_sy = "synonyms"
)

#' Build and validate the column spec of a spectral library
#'
#' @description Collects the 14 `col_*` source column names into one named
#'     list keyed by standard field name (`adduct`, `collision_energy`, ...,
#'     `polarity`, ..., `synonyms`). `NULL` entries are kept, so the list
#'     always has all 14 fields. Aborts with a `tima_validation_error` when a
#'     name is neither `NULL` nor a single string.
#' @noRd
.spectra_column_spec <- function(
  col_ad = NULL,
  col_ce = NULL,
  col_ci = NULL,
  col_in = NULL,
  col_io = NULL,
  col_ik = NULL,
  col_il = NULL,
  col_na = NULL,
  col_po = NULL,
  col_sm = NULL,
  col_sn = NULL,
  col_si = NULL,
  col_sp = NULL,
  col_sy = NULL
) {
  cols <- list(
    col_ad = col_ad,
    col_ce = col_ce,
    col_ci = col_ci,
    col_in = col_in,
    col_io = col_io,
    col_ik = col_ik,
    col_il = col_il,
    col_na = col_na,
    col_po = col_po,
    col_sm = col_sm,
    col_sn = col_sn,
    col_si = col_si,
    col_sp = col_sp,
    col_sy = col_sy
  )
  validate_all_with_predicate(
    x_list = cols,
    predicate_fn = is_null_or_single_string,
    error_prefix = "Column name parameter(s)"
  )
  names(cols) <- unname(.spectra_column_fields[names(cols)])
  cols
}

#' Resolve source columns that are absent under their configured name
#'
#' @description The reader of MSP files renames some fields (`SMILES` to
#'     `smiles`, `IONMODE` to `polarity`) and keeps others (`Precursor_type`).
#'     A column that is absent or not configured is replaced by the one with
#'     the standard field name or, for MSP, by its field, whatever the case.
#' @noRd
.resolve_spectra_columns <- function(cols, spec_names) {
  msp_fields <- list(
    adduct = c("precursor_type", "precursortype"),
    polarity = c("ion_mode", "ionmode")
  )
  for (field in names(cols)) {
    if (isTRUE(cols[[field]] %in% spec_names)) {
      next
    }
    present <- match(c(field, msp_fields[[field]]), tolower(spec_names))
    present <- present[!is.na(present)]
    if (length(present) > 0L) {
      cols[[field]] <- spec_names[[present[[1L]]]]
    }
  }
  cols
}

#' Indices of the spectra whose polarity matches the mode
#'
#' @description A polarity value matches when it contains `mode`
#'     (case-insensitive), is `P` or `N` (NIST) or parses to `1` (positive) or to `0` or `-1`
#'     (negative; `0` is the code MSP and mzML readers give).
#'     Matching is done once per unique value.
#' @noRd
.harmonize_polarity_rows <- function(po_vec, mode) {
  is_pos <- grepl("pos", mode, ignore.case = TRUE)
  target_num_po <- if (is_pos) 1 else c(0, -1)
  u_po <- unique(po_vec)
  u_keep <- grepl(pattern = mode, x = u_po, ignore.case = TRUE) |
    toupper(u_po) %in% (if (is_pos) "P" else "N") |
    (.parse_numeric_vector(u_po) %in% target_num_po)
  m_po <- fastmatch::fmatch(po_vec, u_po)
  which(u_keep[m_po])
}

#' Build the harmonized header columns of the kept spectra
#'
#' @description Renames the mapped source columns to standard names, fills
#'     unmapped or absent fields with `NA`, defaults missing precursor charges
#'     from the mode, and fills missing spectrum and compound ids.
#' @return A named list of columns in the harmonized output order.
#' @noRd
.harmonize_header_columns <- function(spectra, cols, keep_idx, mode, metad) {
  columns <- c(
    "adduct",
    "collision_energy",
    "compound_id",
    "inchi",
    "inchi_no_stereo",
    "inchikey",
    "inchikey_connectivity_layer",
    "name",
    "smiles",
    "smiles_no_stereo",
    "spectrum_id",
    "splash",
    "synonyms"
  )
  # Map provided column names to standard names (NULL entries drop out)
  columns_full <- unlist(cols[columns])
  columns_full <- columns_full[!is.na(columns_full)]
  columns_missing <- columns[!columns %in% names(columns_full)]

  spec_names <- names(spectra)
  n_keep <- length(keep_idx)
  target_order <- c(
    columns[1:8],
    "precursorMz",
    "precursorCharge",
    columns[9:13],
    if ("rtime" %in% spec_names) "rtime",
    "mz",
    "intensity",
    "library"
  )
  out_cols <- vector("list", length(target_order))
  names(out_cols) <- target_order

  out_cols[names(columns_full)] <- lapply(
    columns_full,
    function(src_nm) {
      if (src_nm %in% spec_names) {
        spectra[[src_nm]][keep_idx]
      } else {
        rep(NA_character_, n_keep)
      }
    }
  )
  if (length(columns_missing) > 0L) {
    out_cols[columns_missing] <- rep(
      list(rep(NA_character_, n_keep)),
      length(columns_missing)
    )
  }

  out_cols[["precursorMz"]] <- spectra[["precursorMz"]][keep_idx]
  out_cols[["precursorCharge"]] <- .harmonize_precursor_charge(
    spectra = spectra,
    keep_idx = keep_idx,
    default_charge = if (grepl("pos", mode, ignore.case = TRUE)) 1L else -1L
  )
  if ("rtime" %in% spec_names) {
    out_cols[["rtime"]] <- spectra[["rtime"]][keep_idx]
  }
  out_cols[["mz"]] <- as.list(spectra[["mz"]][keep_idx])
  out_cols[["intensity"]] <- as.list(spectra[["intensity"]][keep_idx])
  out_cols[["library"]] <- rep(metad, n_keep)

  out_cols[["spectrum_id"]] <- .fill_na_ids(
    ids = out_cols[["spectrum_id"]],
    fallback = as.character(seq_len(n_keep))
  )
  out_cols[["compound_id"]] <- .fill_na_ids(
    ids = out_cols[["compound_id"]],
    fallback = as.character(out_cols[["name"]])
  )
  out_cols
}

#' Precursor charges of the kept spectra, defaulting missing ones
#'
#' @noRd
.harmonize_precursor_charge <- function(spectra, keep_idx, default_charge) {
  if (!"precursorCharge" %in% names(spectra)) {
    return(rep(default_charge, length(keep_idx)))
  }
  pc <- spectra[["precursorCharge"]][keep_idx]
  na_pc <- is.na(pc)
  if (any(na_pc)) {
    pc[na_pc] <- default_charge
  }
  pc
}

#' Fill missing ids from a fallback vector of the same length
#'
#' @description When every id is missing the fallback is returned as is;
#'     otherwise ids are coerced to character and only the missing positions
#'     take the fallback value.
#' @noRd
.fill_na_ids <- function(ids, fallback) {
  if (all(is.na(ids))) {
    return(fallback)
  }
  ids_chr <- as.character(ids)
  na_ids <- is.na(ids_chr)
  if (any(na_ids)) {
    ids_chr[na_ids] <- fallback[na_ids]
  }
  ids_chr
}

#' Replace raw SMILES by their processed forms
#'
#' @description Runs [process_smiles()] on the unique SMILES, drops spectra
#'     whose SMILES could not be matched back, orders rows by processed SMILES
#'     and replaces the raw SMILES columns by the processed ones.
#' @noRd
.harmonize_join_smiles <- function(spectra_harmonized) {
  has_smiles <- !is.na(spectra_harmonized$smiles)
  if (!all(has_smiles)) {
    log_warn(
      "Dropping %d spectra without SMILES from the library",
      sum(!has_smiles)
    )
    spectra_harmonized <- spectra_harmonized[has_smiles, ]
  }
  smiles_harmonized <- spectra_harmonized |>
    process_smiles(smiles_colname = "smiles")
  colnames(smiles_harmonized) <- c(
    "smiles_old",
    colnames(smiles_harmonized)[-1L] |>
      gsub(pattern = "structure_", replacement = "", fixed = TRUE)
  )
  smiles_harmonized <- smiles_harmonized |>
    tidytable::rename(smiles = smiles_old, smiles_new = smiles)

  sm_vec <- spectra_harmonized$smiles
  u_sm <- smiles_harmonized$smiles
  m_sm <- if (anyNA(u_sm) || anyNA(sm_vec)) {
    match(sm_vec, u_sm)
  } else {
    fastmatch::fmatch(sm_vec, u_sm)
  }
  valid_m <- which(!is.na(m_sm))
  ord <- order(m_sm[valid_m], method = "radix")
  row_idx <- valid_m[ord]
  sm_idx <- m_sm[row_idx]

  drop_cols <- c(colnames(smiles_harmonized)[-1L], "smiles")
  keep_base_cols <- setdiff(names(spectra_harmonized), drop_cols)
  base_list <- lapply(
    as.list(spectra_harmonized)[keep_base_cols],
    `[`,
    row_idx
  )
  sm_cols <- setdiff(colnames(smiles_harmonized), "smiles")
  sm_list <- lapply(as.list(smiles_harmonized)[sm_cols], `[`, sm_idx)
  names(sm_list)[names(sm_list) == "smiles_new"] <- "smiles"
  tidytable::as_tidytable(c(base_list, sm_list))
}
