#' @title Complement structural metadata
#'
#' @description Complements structural metadata by joining stereochemistry,
#'     metadata, and chemical taxonomy from reference libraries.
#'     Enriches annotation results with reference structure metadata and chemical taxonomy.
#'
#' @include coerce_utils.R
#' @include columns_utils.R
#' @include complement_metadata_index.R
#' @include validations_utils.R
#' @include safe_fread.R
#' @include logs_utils.R
#' @include adduct_universe.R
#' @include validations_params.R
#'
#' @param df Data frame with structural metadata to complement
#' @param str_stereo Path to structure stereochemistry file (includes name, tag,
#'     xlogp)
#' @param str_met Path to structure metadata file (formula, mass)
#' @param str_tax_cla Path to ClassyFire taxonomy file (keyed by inchikey)
#' @param str_tax_npc Path to NPClassifier taxonomy file (keyed by smiles with
#'     stereo)
#'
#' @return Data frame with enriched structural metadata
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' enriched <- complement_metadata_structures(
#'   df = annotations,
#'   str_stereo = "data/str_stereo.tsv",
#'   str_met = "data/str_metadata.tsv",
#'   str_tax_cla = "data/str_tax_classyfire.tsv",
#'   str_tax_npc = "data/str_tax_npclassifier.tsv"
#' )
#' }
# Process-level cache: keyed on (str_stereo, str_met, str_tax_cla, str_tax_npc).
# Avoids re-reading the large reference tables on every annotator call.
complement_metadata_structures <- function(
  df,
  str_stereo,
  str_met,
  str_tax_cla,
  str_tax_npc
) {
  ctx <- log_operation("complement_metadata", n_input = nrow(df))

  validate_dataframe(df, param_name = "df")

  if (nrow(df) == 0L) {
    log_warn("Empty data frame provided")
    return(df)
  }

  validate_file_existence(list(
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  ))

  log_debug("Complementing metadata for %d rows", nrow(df))

  keys <- .extract_structure_keys(df)
  if (length(keys$inchikey) == 0L && length(keys$smiles) == 0L) {
    log_debug("No structure keys found in input; returning input unchanged")
    return(.ensure_structure_placeholders(df))
  }

  # Load (or retrieve from cache) all four reference tables once per session.
  refs <- .complement_metadata_ref_cache$load_refs(
    str_stereo,
    str_met,
    str_tax_cla,
    str_tax_npc
  )

  # Filter stereo to keys present in this annotation batch.
  sf <- refs$stereo_full
  rows_cl <- .query_csr_index(refs$cl_csr, keys$inchikey)
  rows_sm <- .query_csr_index(refs$sm_csr, keys$smiles)
  idx_keep <- sort(unique(c(rows_cl, rows_sm)))
  log_debug("Stereo loaded: %d rows after filtering", length(idx_keep))

  ik_keep <- sf$structure_inchikey[idx_keep]
  sm_keep <- sf$structure_smiles[idx_keep]
  cl_keep <- sf$structure_inchikey_connectivity_layer[idx_keep]
  ns_keep <- sf$structure_inchikey_no_stereo[idx_keep]
  sm_ns_keep <- sf$structure_smiles_no_stereo[idx_keep]

  k_sel <- !is.na(ik_keep) & !duplicated(ik_keep)
  stereo_k <- tidytable::tidytable(
    structure_inchikey = ik_keep[k_sel],
    structure_smiles = sm_keep[k_sel],
    structure_inchikey_connectivity_layer = cl_keep[k_sel],
    structure_inchikey_no_stereo = ns_keep[k_sel],
    structure_smiles_no_stereo = sm_ns_keep[k_sel]
  )

  u_ns_keep <- unique(ns_keep)
  keys$inchikey_no_stereo <- u_ns_keep[!is.na(u_ns_keep)]

  s_sel <- !is.na(sm_ns_keep) & !duplicated(sm_ns_keep)
  stereo_s <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer_s = cl_keep[s_sel],
    candidate_structure_inchikey_no_stereo_s = ns_keep[s_sel],
    candidate_structure_smiles_no_stereo = sm_ns_keep[s_sel]
  )

  # Last-resort lookup for rows without SMILES or no-stereo InChIKey
  # (e.g. SIRIUS annotations), keyed by connectivity layer only.
  ic_sel <- !is.na(cl_keep) & !duplicated(cl_keep)
  stereo_i_conn <- tidytable::tidytable(
    candidate_structure_inchikey_connectivity_layer = cl_keep[ic_sel],
    candidate_structure_smiles_no_stereo_ic = sm_ns_keep[ic_sel],
    candidate_structure_inchikey_no_stereo_ic = ns_keep[ic_sel]
  )
  rm(
    idx_keep,
    ik_keep,
    sm_keep,
    cl_keep,
    ns_keep,
    sm_ns_keep,
    k_sel,
    s_sel,
    ic_sel
  )

  # Load metadata (formula + mass only, keyed by inchikey_no_stereo)
  if (!"structure_inchikey_no_stereo" %in% refs$met_selected_cols) {
    log_warn(
      paste(
        "structure metadata has no structure keys;",
        "skipping key-based metadata enrichment"
      )
    )
  }

  met_lookup <- refs$met_lookup_full
  nam_lookup <- refs$nam_lookup_full
  tax_cla <- refs$tax_cla_lookup_full
  tax_npc <- refs$tax_npc_lookup_full
  log_debug("Names/tag/xlogp lookup: %d unique keys", nrow(nam_lookup))
  log_debug("ClassyFire taxonomy: %d rows", nrow(tax_cla))
  log_debug("NPClassifier taxonomy: %d rows", nrow(tax_npc))
  log_debug("Metadata lookup: %d unique keys", nrow(met_lookup))

  # Track original input columns so we only scan existing values for columns
  # actually supplied by the caller.
  orig_cols <- names(df)
  df <- tidytable::as_tidytable(as.list(df))
  missing_id_cols <- setdiff(
    c(
      "candidate_structure_inchikey_connectivity_layer",
      "candidate_structure_inchikey_no_stereo",
      "candidate_structure_smiles_no_stereo"
    ),
    names(df)
  )
  if (length(missing_id_cols) > 0L) {
    data.table::set(
      df,
      j = missing_id_cols,
      value = rep.int(NA_character_, nrow(df))
    )
  }
  log_debug("Starting key resolution joins on %d rows", nrow(df))

  df <- .resolve_structure_identifiers(
    df = df,
    stereo_i_conn = stereo_i_conn,
    stereo_s = stereo_s
  )

  # Build the bridge from annotations (which have inchikey_no_stereo or
  # connectivity_layer) to the full inchikey needed for tax_cla and
  # the stereo smiles needed for tax_npc.
  # stereo_k provides: inchikey ->
  #   (smiles, connectivity_layer, inchikey_no_stereo,
  #    smiles_no_stereo)

  # Build unique key combinations for enrichment lookup.
  # Use only (inchikey_no_stereo, connectivity_layer) — NOT smiles_no_stereo.
  # Including smiles_no_stereo would fragment the lookup when tautomers
  # produce different SMILES for the same InChIKey (e.g., RWQNBRDOKXIBIV
  # glutamine amide vs enol form), leading to missed enrichments.
  structure_keys <- .build_structure_keys(df)
  row_to_sk <- attr(structure_keys, "row_to_sk")
  log_debug("Structure keys: %d unique combinations", nrow(structure_keys))

  stereo_bridge <- .build_stereo_bridge(stereo_k, tax_cla, tax_npc)

  key_lookup <- .build_structure_key_lookup_fast(
    structure_keys = structure_keys,
    met_lookup = met_lookup,
    nam_lookup = nam_lookup,
    stereo_bridge = stereo_bridge,
    tax_cla = tax_cla,
    tax_npc = tax_npc,
    allowed_inchikey_no_stereo = keys$inchikey_no_stereo
  )

  log_debug("Key lookup: %d rows; starting final join", nrow(key_lookup))
  table_final <- .apply_structure_enrichment_fast(
    df = df,
    key_lookup = key_lookup,
    row_to_sk = row_to_sk,
    orig_cols = orig_cols
  )
  table_final <- .ensure_structure_placeholders(table_final)
  rm(
    structure_keys,
    met_lookup,
    nam_lookup,
    key_lookup,
    stereo_k,
    stereo_i_conn,
    stereo_s,
    stereo_bridge,
    tax_cla,
    tax_npc
  )

  log_complete(ctx, n_enriched = nrow(table_final))

  table_final
}

.complement_metadata_ref_cache <- local({
  .cache <- new.env(parent = emptyenv())

  load_refs <- function(str_stereo, str_met, str_tax_cla, str_tax_npc) {
    cache_key <- .complement_refs_cache_key(
      str_stereo,
      str_met,
      str_tax_cla,
      str_tax_npc
    )
    cached <- .cache[[cache_key]]
    if (!is.null(cached)) {
      return(cached)
    }
    result <- .load_complement_refs(
      str_stereo = str_stereo,
      str_met = str_met,
      str_tax_cla = str_tax_cla,
      str_tax_npc = str_tax_npc
    )
    .cache[[cache_key]] <- result
    result
  }

  list(load_refs = load_refs)
})

#' Build the cache key of the complement reference files
#'
#' @description Joins the four reference paths with their modification times,
#'     so the cache invalidates when any reference file is replaced.
#' @noRd
.complement_refs_cache_key <- function(
  str_stereo,
  str_met,
  str_tax_cla,
  str_tax_npc
) {
  mtime_key <- paste(
    vapply(
      c(
        str_stereo[[1L]],
        str_met[[1L]],
        str_tax_cla[[1L]],
        str_tax_npc[[1L]]
      ),
      function(f) {
        mt <- tryCatch(
          as.character(file.info(f)$mtime),
          error = function(.e) "?"
        )
        mt %||% "?"
      },
      character(1L)
    ),
    collapse = "|"
  )
  paste(
    str_stereo,
    str_met,
    str_tax_cla,
    str_tax_npc,
    mtime_key,
    sep = "|"
  )
}

#' Load and index the complement reference tables
#'
#' @description Reads the stereochemistry, metadata and taxonomy references
#'     and precomputes the lookup tables and CSR indexes used by
#'     [complement_metadata_structures()]. Has no cache of its own: the
#'     caching lives in `.complement_metadata_ref_cache`.
#' @noRd
.load_complement_refs <- function(
  str_stereo,
  str_met,
  str_tax_cla,
  str_tax_npc
) {
  stereo_full <- .read_complement_stereo(str_stereo)
  met <- .read_complement_metadata_lookup(str_met)
  tax_cla_lookup_full <- .read_complement_classyfire_lookup(str_tax_cla)
  tax_npc_lookup_full <- .read_complement_npc_lookup(str_tax_npc)
  .validate_complement_stereo(stereo_full)

  nam_lookup_full <- .build_name_lookup_from_stereo(stereo_full)
  stereo_full <- tidytable::tidytable(
    structure_inchikey = stereo_full$structure_inchikey,
    structure_smiles = stereo_full$structure_smiles,
    structure_inchikey_connectivity_layer = stereo_full$structure_inchikey_connectivity_layer,
    structure_inchikey_no_stereo = stereo_full$structure_inchikey_no_stereo,
    structure_smiles_no_stereo = stereo_full$structure_smiles_no_stereo
  )
  cl_csr <- .build_csr_index(
    stereo_full$structure_inchikey_connectivity_layer
  )
  sm_csr <- .build_csr_index(stereo_full$structure_smiles_no_stereo)

  # Pre-normalize all lookup columns once so repeated batches skip text normalization
  .normalize_lookup_cols(
    met$lookup,
    c(".lk_molecular_formula", ".lk_exact_mass")
  )
  .normalize_lookup_cols(nam_lookup_full, c(".lk_name", ".lk_tag", ".lk_xlogp"))
  .normalize_lookup_cols(
    tax_cla_lookup_full,
    setdiff(names(tax_cla_lookup_full), "candidate_structure_inchikey")
  )
  .normalize_lookup_cols(
    tax_npc_lookup_full,
    setdiff(names(tax_npc_lookup_full), "candidate_structure_smiles")
  )

  # Pre-warm fastmatch hash tables in the cached lookup tables
  .prewarm_fmatch(met$lookup$candidate_structure_inchikey_no_stereo)
  .prewarm_fmatch(nam_lookup_full$candidate_structure_inchikey_no_stereo)
  .prewarm_fmatch(tax_cla_lookup_full$candidate_structure_inchikey)
  .prewarm_fmatch(tax_npc_lookup_full$candidate_structure_smiles)

  list(
    stereo_full = stereo_full,
    cl_csr = cl_csr,
    sm_csr = sm_csr,
    met_selected_cols = met$selected_cols,
    met_lookup_full = met$lookup,
    nam_lookup_full = nam_lookup_full,
    tax_cla_lookup_full = tax_cla_lookup_full,
    tax_npc_lookup_full = tax_npc_lookup_full
  )
}

#' Read the stereochemistry reference and fill missing no-stereo keys
#'
#' @description When `structure_inchikey_no_stereo` is entirely missing, it is
#'     derived from the first 14 characters and the last character of each
#'     full InChIKey (27 characters or more).
#' @noRd
.read_complement_stereo <- function(str_stereo) {
  stereo_cols <- .schema_stereo_cols()
  stereo_full <- .safe_fread_selected(
    file = str_stereo,
    file_type = "stereochemistry data",
    selected_cols = stereo_cols
  ) |>
    .ensure_columns(cols = stereo_cols)

  if (
    all(is.na(stereo_full$structure_inchikey_no_stereo)) &&
      nrow(stereo_full) > 0L
  ) {
    stereo_full <- stereo_full |>
      tidytable::mutate(
        structure_inchikey_no_stereo = tidytable::if_else(
          !is.na(structure_inchikey) & nchar(structure_inchikey) >= 27L,
          paste0(
            stri_sub(str = structure_inchikey, from = 1L, to = 14L),
            "-",
            stri_sub(str = structure_inchikey, from = -1L, to = -1L)
          ),
          NA_character_
        )
      )
  }
  stereo_full
}

#' Read the structure metadata reference into a formula and mass lookup
#'
#' @description Keeps the first row per no-stereo InChIKey.
#' @return A list with `lookup` (the lookup table) and `selected_cols` (the
#'     columns that were present in the file).
#' @noRd
.read_complement_metadata_lookup <- function(str_met) {
  met_cols <- .schema_metadata_cols()
  met_full <- .safe_fread_selected(
    file = str_met,
    file_type = "structure metadata",
    selected_cols = met_cols
  )
  met_selected_cols <- attr(met_full, "selected_cols")
  met_full <- .ensure_columns(met_full, cols = met_cols)

  keep_met <- which(
    !is.na(met_full$structure_inchikey_no_stereo) &
      !duplicated(met_full$structure_inchikey_no_stereo)
  )
  list(
    lookup = tidytable::tidytable(
      candidate_structure_inchikey_no_stereo = met_full$structure_inchikey_no_stereo[
        keep_met
      ],
      .lk_molecular_formula = met_full$structure_molecular_formula[keep_met],
      .lk_exact_mass = met_full$structure_exact_mass[keep_met]
    ),
    selected_cols = met_selected_cols
  )
}

#' Read the ClassyFire taxonomy reference into a lookup by InChIKey
#'
#' @description Keeps the first row per InChIKey and normalizes ChemOnt ids.
#' @noRd
.read_complement_classyfire_lookup <- function(str_tax_cla) {
  tax_cla_full <- safe_fread(
    file = str_tax_cla,
    file_type = "ClassyFire taxonomy",
    na.strings = c("", "NA"),
    colClasses = "character",
    select = .schema_classyfire_cols()
  ) |>
    .ensure_columns(cols = .schema_classyfire_cols())

  keep_cla <- which(!duplicated(tax_cla_full$structure_inchikey))
  tidytable::tidytable(
    candidate_structure_inchikey = tax_cla_full$structure_inchikey[keep_cla],
    candidate_structure_tax_cla_chemontid_i = normalize_chemontid(
      tax_cla_full$structure_tax_cla_chemontid[keep_cla]
    ),
    candidate_structure_tax_cla_01kin_i = tax_cla_full$structure_tax_cla_01kin[
      keep_cla
    ],
    candidate_structure_tax_cla_02sup_i = tax_cla_full$structure_tax_cla_02sup[
      keep_cla
    ],
    candidate_structure_tax_cla_03cla_i = tax_cla_full$structure_tax_cla_03cla[
      keep_cla
    ],
    candidate_structure_tax_cla_04dirpar_i = tax_cla_full$structure_tax_cla_04dirpar[
      keep_cla
    ]
  )
}

#' Read the NPClassifier taxonomy reference into a lookup by SMILES
#'
#' @description Keeps the first row per SMILES.
#' @noRd
.read_complement_npc_lookup <- function(str_tax_npc) {
  tax_npc_full <- safe_fread(
    file = str_tax_npc,
    file_type = "NPClassifier taxonomy",
    na.strings = c("", "NA"),
    colClasses = "character",
    select = .schema_npc_cols()
  ) |>
    .ensure_columns(cols = .schema_npc_cols())

  keep_npc <- which(!duplicated(tax_npc_full$structure_smiles))
  tidytable::tidytable(
    candidate_structure_smiles = tax_npc_full$structure_smiles[keep_npc],
    candidate_structure_tax_npc_01pat_s = tax_npc_full$structure_tax_npc_01pat[
      keep_npc
    ],
    candidate_structure_tax_npc_02sup_s = tax_npc_full$structure_tax_npc_02sup[
      keep_npc
    ],
    candidate_structure_tax_npc_03cla_s = tax_npc_full$structure_tax_npc_03cla[
      keep_npc
    ]
  )
}

#' Abort when a non-empty stereochemistry reference lacks no-stereo SMILES
#'
#' @noRd
.validate_complement_stereo <- function(stereo_full) {
  if (
    nrow(stereo_full) > 0L &&
      (!"structure_smiles_no_stereo" %in% colnames(stereo_full) ||
        all(is.na(stereo_full$structure_smiles_no_stereo)))
  ) {
    .abort_text(
      paste(
        "stereochemistry data must contain",
        "structure_inchikey_connectivity_layer and structure_smiles_no_stereo"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  invisible(stereo_full)
}

#' Normalize lookup columns in place and mark them as normalized
#'
#' @description Columns not present in `tbl` are ignored. Modifies `tbl` by
#'     reference with [data.table::set()].
#' @noRd
.normalize_lookup_cols <- function(tbl, cols) {
  cols <- intersect(cols, names(tbl))
  data.table::set(
    tbl,
    j = cols,
    value = lapply(cols, function(col) {
      v <- .normalize_enrichment_text(tbl[[col]])
      attr(v, "normalized") <- TRUE
      v
    })
  )
}

#' Pre-warm the fastmatch hash table of a non-empty key vector
#'
#' @noRd
.prewarm_fmatch <- function(keys) {
  if (length(keys) > 0L) {
    invisible(fastmatch::fmatch("", keys))
  }
  invisible(NULL)
}


.apply_structure_enrichment_fast <- function(
  df,
  key_lookup,
  row_to_sk = NULL,
  orig_cols = NULL
) {
  if (nrow(df) == 0L) {
    return(df)
  }

  if (
    !is.null(row_to_sk) &&
      length(row_to_sk) == nrow(df) &&
      nrow(key_lookup) > 0L
  ) {
    # Structures without key are not the same one
    sk_canon <- match(key_lookup$.structure_key, key_lookup$.structure_key)
    no_key <- which(is.na(key_lookup$.structure_key))
    sk_canon[no_key] <- no_key
    idx <- if (identical(sk_canon, seq_len(nrow(key_lookup)))) {
      row_to_sk
    } else {
      sk_canon[row_to_sk]
    }
  } else {
    row_keys <- .make_structure_lookup_key(
      df$candidate_structure_inchikey_no_stereo,
      df$candidate_structure_inchikey_connectivity_layer
    )
    idx <- match(row_keys, key_lookup$.structure_key, incomparables = NA)
  }

  out <- if (data.table::is.data.table(df)) {
    df
  } else {
    tidytable::as_tidytable(df)
  }
  enrichment_map <- list(
    candidate_structure_molecular_formula = c(
      ".enr_candidate_structure_molecular_formula",
      "candidate_structure_molecular_formula"
    ),
    candidate_structure_exact_mass = c(
      ".enr_candidate_structure_exact_mass",
      "candidate_structure_exact_mass"
    ),
    candidate_structure_xlogp = c(
      ".enr_candidate_structure_xlogp",
      "candidate_structure_xlogp"
    ),
    candidate_structure_tag = c(
      ".enr_candidate_structure_tag",
      "candidate_structure_tag"
    ),
    candidate_structure_name = c(
      ".enr_candidate_structure_name",
      "candidate_structure_name"
    ),
    candidate_structure_tax_npc_01pat = c(
      ".enr_candidate_structure_tax_npc_01pat",
      "candidate_structure_tax_npc_01pat"
    ),
    candidate_structure_tax_npc_02sup = c(
      ".enr_candidate_structure_tax_npc_02sup",
      "candidate_structure_tax_npc_02sup"
    ),
    candidate_structure_tax_npc_03cla = c(
      ".enr_candidate_structure_tax_npc_03cla",
      "candidate_structure_tax_npc_03cla"
    ),
    candidate_structure_tax_cla_chemontid = c(
      ".enr_candidate_structure_tax_cla_chemontid",
      "candidate_structure_tax_cla_chemontid"
    ),
    candidate_structure_tax_cla_01kin = c(
      ".enr_candidate_structure_tax_cla_01kin",
      "candidate_structure_tax_cla_01kin"
    ),
    candidate_structure_tax_cla_02sup = c(
      ".enr_candidate_structure_tax_cla_02sup",
      "candidate_structure_tax_cla_02sup"
    ),
    candidate_structure_tax_cla_03cla = c(
      ".enr_candidate_structure_tax_cla_03cla",
      "candidate_structure_tax_cla_03cla"
    ),
    candidate_structure_tax_cla_04dirpar = c(
      ".enr_candidate_structure_tax_cla_04dirpar",
      "candidate_structure_tax_cla_04dirpar"
    )
  )

  target_cols <- names(enrichment_map)
  data.table::set(
    out,
    j = target_cols,
    value = lapply(target_cols, function(target_col) {
      enrich_col <- enrichment_map[[target_col]][[1L]]
      existing_col <- enrichment_map[[target_col]][[2L]]
      enr_norm <- .normalize_enrichment_text(key_lookup[[enrich_col]])
      res <- enr_norm[idx]
      if (is.null(orig_cols) || existing_col %in% orig_cols) {
        existing_vec <- out[[existing_col]]
        if (!is.null(existing_vec)) {
          na_pos <- which(is.na(res) & !is.na(existing_vec))
          if (length(na_pos) > 0L) {
            res[na_pos] <- .normalize_enrichment_text(existing_vec[na_pos])
          }
        }
      }
      res
    })
  )

  out
}

.ensure_structure_placeholders <- function(df) {
  common_structure_cols <- c(
    "structure_molecular_formula",
    "structure_exact_mass",
    "structure_xlogp",
    "structure_tag",
    "structure_name",
    "structure_inchikey_connectivity_layer",
    "structure_smiles_no_stereo"
  )
  placeholder_cols <- c(
    paste0("candidate_", common_structure_cols),
    "candidate_structure_inchikey_no_stereo",
    "candidate_structure_tax_npc_01pat",
    "candidate_structure_tax_npc_02sup",
    "candidate_structure_tax_npc_03cla",
    "candidate_structure_tax_cla_chemontid",
    "candidate_structure_tax_cla_01kin",
    "candidate_structure_tax_cla_02sup",
    "candidate_structure_tax_cla_03cla",
    "candidate_structure_tax_cla_04dirpar",
    common_structure_cols
  )

  needed <- setdiff(placeholder_cols, names(df))
  if (length(needed) == 0L) {
    return(df)
  }

  if (!data.table::is.data.table(df)) {
    df <- tidytable::as_tidytable(df)
  }
  data.table::set(df, j = needed, value = rep.int(NA_character_, nrow(df)))
  df
}

.schema_stereo_cols <- function() {
  c(
    "structure_inchikey",
    "structure_smiles",
    "structure_inchikey_connectivity_layer",
    "structure_inchikey_no_stereo",
    "structure_smiles_no_stereo",
    "structure_xlogp",
    "structure_name",
    "structure_tag"
  )
}

.schema_metadata_cols <- function() {
  c(
    "structure_inchikey_no_stereo",
    "structure_exact_mass",
    "structure_molecular_formula"
  )
}

.schema_classyfire_cols <- function() {
  c(
    "structure_inchikey",
    "structure_tax_cla_chemontid",
    "structure_tax_cla_01kin",
    "structure_tax_cla_02sup",
    "structure_tax_cla_03cla",
    "structure_tax_cla_04dirpar"
  )
}

.schema_npc_cols <- function() {
  c(
    "structure_smiles",
    "structure_tax_npc_01pat",
    "structure_tax_npc_02sup",
    "structure_tax_npc_03cla"
  )
}


.safe_fread_selected <- function(file, file_type, selected_cols) {
  header <- names(safe_fread(
    file = file,
    file_type = file_type,
    nrows = 0L,
    showProgress = FALSE
  ))
  selected <- intersect(selected_cols, header)

  if (length(selected) == 0L) {
    out <- tidytable::tidytable()
    attr(out, "selected_cols") <- character()
    return(out)
  }

  out <- safe_fread(
    file = file,
    file_type = file_type,
    na.strings = c("", "NA"),
    colClasses = "character",
    select = selected
  )
  attr(out, "selected_cols") <- selected
  out
}

.ensure_columns <- function(df, cols) {
  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) == 0L) {
    return(df)
  }

  df |>
    tidytable::mutate(
      !!!stats::setNames(
        rep(list(NA_character_), length(missing_cols)),
        missing_cols
      )
    )
}
