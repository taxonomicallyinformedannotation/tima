#' @title Split structure-organism pairs table
#'
#' @description Splits a concatenated structure-organism pairs (SOP) table into
#'     separate normalized tables for structures, organisms, and their
#'     relationships. Processes SMILES strings and creates standardized
#'     reference tables.
#'
#' @include columns_utils.R
#' @include process_smiles.R
#' @include logs_utils.R
#' @include validations_utils.R
#' @include validations_params.R
#'
#' @param table [data.frame] Data frame containing combined structure-organism
#'     pair data with
#'     columns for structures (SMILES, InChI, names), organisms, and references
#' @param cache [character] Path to cache file for previously processed SMILES,
#'     or NULL to
#'     skip caching
#'
#' @return List of normalized data frames:
#'   \item{key}{Structure-organism pairs with reference DOIs}
#'   \item{org_tax_ott}{Organism taxonomy information}
#'   \item{str_can}{Canonicalization mapping (smiles_initial -> smiles)}
#'   \item{str_stereo}{Structure stereochemistry with name, tag, xlogp}
#'   \item{str_met}{Stereo-invariant physical properties (formula, mass)}
#'   \item{str_tax_cla}{ClassyFire taxonomy keyed by inchikey}
#'   \item{str_tax_npc}{NPClassifier taxonomy keyed by smiles (with stereo)}
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Split concatenated library
#' result <- split_tables_sop(
#'   table = combined_sop_data,
#'   cache = "data/processed_smiles.tsv"
#' )
#'
#' # Access individual tables
#' structures <- result$str_stereo
#' organisms <- result$org_tax_ott
#' }
split_tables_sop <- function(table, cache) {
  validate_dataframe(table, param_name = "table")

  if (nrow(table) == 0L) {
    log_warn("Empty table provided")
    return(create_empty_sop_tables())
  }

  log_info("Splitting SOP library into standardized components")
  log_debug("Input: %d rows", nrow(table))

  smi_init <- table$structure_smiles
  na_smi <- is.na(smi_init)
  if (any(na_smi) && "structure_smiles_no_stereo" %in% names(table)) {
    smi_init[na_smi] <- table$structure_smiles_no_stereo[na_smi]
  }
  table <- tidytable::as_tidytable(as.list(table))
  data.table::set(table, j = "structure_smiles_initial", value = smi_init)
  rm(smi_init, na_smi)

  org_cols <- grep("organism", names(table), fixed = TRUE, value = TRUE)
  keep_org <- which(!is.na(table$organism_name))
  table_organisms <- tidytable::distinct(
    tidytable::as_tidytable(as.list(table)[org_cols])[keep_org, ]
  )
  rm(org_cols, keep_org)

  std_res <- .split_sop_standardize_structures(table = table, cache = cache)
  table_structural <- std_res$table_structural
  table_keys <- .split_sop_build_keys(
    table = table,
    table_structural_standardized = std_res$table_structural_standardized
  )
  rm(table, std_res)

  table_structures_canonical <- .split_sop_build_canonical(table_structural)
  table_structures_stereo <- .split_sop_build_stereo(table_structural)
  table_structures_metadata <- .split_sop_build_metadata(table_structural)

  npc_cols <- c(
    "structure_tax_npc_01pat",
    "structure_tax_npc_02sup",
    "structure_tax_npc_03cla"
  )
  table_structures_taxonomy_npc <- .split_sop_collapse_taxonomy(
    table_structural = table_structural,
    key_col = "structure_smiles",
    tax_cols = npc_cols,
    require_all_non_na = FALSE
  )

  cla_cols <- c(
    "structure_tax_cla_chemontid",
    "structure_tax_cla_01kin",
    "structure_tax_cla_02sup",
    "structure_tax_cla_03cla",
    "structure_tax_cla_04dirpar"
  )
  table_structures_taxonomy_cla <- .split_sop_collapse_taxonomy(
    table_structural = table_structural,
    key_col = "structure_inchikey",
    tax_cols = cla_cols,
    require_all_non_na = TRUE
  )
  rm(table_structural)

  table_org_tax_ott <- .split_sop_build_organisms(table_organisms)
  rm(table_organisms)

  list(
    "key" = table_keys,
    "org_tax_ott" = table_org_tax_ott,
    "str_can" = table_structures_canonical,
    "str_stereo" = table_structures_stereo,
    "str_met" = table_structures_metadata,
    "str_tax_cla" = table_structures_taxonomy_cla,
    "str_tax_npc" = table_structures_taxonomy_npc
  )
}

#' @noRd
.split_sop_standardize_structures <- function(table, cache) {
  log_debug("Joining structural data with computed properties")
  struct_all_cols <- grep("structure", names(table), fixed = TRUE, value = TRUE)
  keep_struct_cols <- unique(c(
    "structure_smiles_initial",
    intersect("structure_name", struct_all_cols),
    grep("_tag|_tax", struct_all_cols, value = TRUE)
  ))
  table_structural_initial <- tidytable::distinct(
    tidytable::as_tidytable(as.list(table)[struct_all_cols])
  )
  table_structural_standardized <- table_structural_initial |>
    process_smiles(cache = cache) |>
    tidytable::distinct(structure_smiles_initial, .keep_all = TRUE)
  table_structural <- tidytable::distinct(
    tidytable::as_tidytable(as.list(table_structural_initial)[keep_struct_cols])
  )

  if ("structure_inchikey" %in% names(table_structural_standardized)) {
    # Sources draw tautomers of one InChIKey differently: one drawing per
    # InChIKey, as SMILES are join keys downstream
    first_row <- match(
      table_structural_standardized$structure_inchikey,
      table_structural_standardized$structure_inchikey
    )
    has_ik <- !is.na(table_structural_standardized$structure_inchikey)
    if (!all(has_ik)) {
      log_warn(
        "Left out %d structure(s) without InChIKey, such as those with R-groups",
        sum(!has_ik)
      )
    }
    for (col in intersect(
      c("structure_smiles", "structure_smiles_no_stereo"),
      names(table_structural_standardized)
    )) {
      table_structural_standardized[[col]][has_ik] <-
        table_structural_standardized[[col]][first_row[has_ik]]
    }
    ik_std <- table_structural_standardized$structure_inchikey
    valid_ik_std <- !is.na(ik_std) & nchar(ik_std) >= 27L
    ik_ns_std <- .inchikey_no_stereo(
      ik_std,
      table_structural_standardized$structure_smiles
    )
    ik_ns_std[!valid_ik_std] <- NA_character_
    table_structural_standardized$structure_inchikey_no_stereo <- ik_ns_std
  }

  std_cols <- setdiff(
    names(table_structural_standardized),
    "structure_smiles_initial"
  )
  if (length(std_cols) > 0L) {
    s_idx <- fastmatch::fmatch(
      table_structural$structure_smiles_initial,
      table_structural_standardized$structure_smiles_initial
    )
    data.table::set(
      table_structural,
      j = std_cols,
      value = lapply(
        as.list(table_structural_standardized)[std_cols],
        `[`,
        s_idx
      )
    )
  }
  table_structural <- tidytable::distinct(table_structural)
  log_debug(
    "table_structural: %s rows x %d cols",
    format_count(nrow(table_structural)),
    ncol(table_structural)
  )

  list(
    table_structural = table_structural,
    table_structural_standardized = table_structural_standardized
  )
}

#' @noRd
.split_sop_build_keys <- function(table, table_structural_standardized) {
  log_debug("Building structure-organism-reference table")
  t_idx <- fastmatch::fmatch(
    table$structure_smiles_initial,
    table_structural_standardized$structure_smiles_initial
  )
  ik_vec <- table_structural_standardized$structure_inchikey[t_idx]
  sm2d_vec <- table_structural_standardized$structure_smiles_no_stereo[t_idx]

  org_vec <- table$organism_name %||% rep(NA_character_, nrow(table))
  doi_vec <- table$reference_doi %||% rep(NA_character_, nrow(table))

  keep_key <- !is.na(ik_vec) & !is.na(sm2d_vec) & !is.na(org_vec)
  table_keys <- tidytable::tidytable(
    structure_inchikey = ik_vec[keep_key],
    structure_smiles_no_stereo = sm2d_vec[keep_key],
    organism_name = org_vec[keep_key],
    reference_doi = doi_vec[keep_key]
  ) |>
    tidytable::distinct()

  na_doi <- is.na(table_keys$reference_doi)
  if (any(na_doi) && nrow(table_keys) > 1L) {
    u_ik_k <- unique(table_keys$structure_inchikey)
    u_org_k <- unique(table_keys$organism_name)
    ik_id_k <- fastmatch::fmatch(table_keys$structure_inchikey, u_ik_k)
    org_id_k <- fastmatch::fmatch(table_keys$organism_name, u_org_k)
    n_org_k <- length(u_org_k)
    io_key <- as.double(ik_id_k - 1L) * n_org_k + org_id_k
    drop_na <- na_doi & io_key %in% io_key[!na_doi]
    if (any(drop_na)) {
      table_keys <- table_keys[!drop_na, ]
    }
  }
  log_with_count("Referenced structure-organism pairs", n = nrow(table_keys))
  table_keys
}

#' @noRd
.split_sop_build_canonical <- function(table_structural) {
  keep_can <- which(
    !is.na(table_structural$structure_smiles_initial) &
      !is.na(table_structural$structure_smiles)
  )
  u_can <- keep_can[
    !duplicated(table_structural$structure_smiles_initial[keep_can])
  ]
  tidytable::tidytable(
    structure_smiles_initial = table_structural$structure_smiles_initial[u_can],
    structure_smiles = table_structural$structure_smiles[u_can]
  )
}

#' @noRd
.split_sop_build_stereo <- function(table_structural) {
  keep_st <- which(
    !is.na(table_structural$structure_inchikey) &
      (!is.na(table_structural$structure_smiles) |
        !is.na(table_structural$structure_smiles_no_stereo)) &
      !is.na(table_structural$structure_inchikey_connectivity_layer)
  )
  table_structures_stereo <- table_structural[keep_st, ]

  u_ik <- unique(table_structures_stereo$structure_inchikey)
  n_no_stereo <- sum(grepl(INCHI_NO_STEREO_PATTERN, u_ik, fixed = TRUE))
  n_stereoisomers <- length(u_ik) - n_no_stereo
  n_constitutional <- length(unique(
    table_structures_stereo$structure_inchikey_connectivity_layer
  ))

  log_info(
    "Structures: %s stereoisomers, %s without stereochemistry, %s constitutional isomers",
    format_count(n_stereoisomers),
    format_count(n_no_stereo),
    format_count(n_constitutional)
  )

  if (!"structure_xlogp" %in% names(table_structures_stereo)) {
    table_structures_stereo$structure_xlogp <- NA_character_
  }
  # Keep one type so the per-group collapse below never mixes double and
  # character results.
  table_structures_stereo$structure_xlogp <- as.character(
    table_structures_stereo$structure_xlogp
  )
  if (!"structure_tag" %in% names(table_structures_stereo)) {
    table_structures_stereo$structure_tag <- NA_character_
  }
  if (!"structure_name" %in% names(table_structures_stereo)) {
    table_structures_stereo$structure_name <- NA_character_
  }
  stereo_cols <- c(
    "structure_inchikey",
    "structure_smiles",
    "structure_inchikey_connectivity_layer",
    "structure_inchikey_no_stereo",
    "structure_smiles_no_stereo",
    "structure_xlogp",
    "structure_name",
    "structure_tag"
  )
  table_structures_stereo <- tidytable::distinct(
    tidytable::as_tidytable(as.list(table_structures_stereo)[stereo_cols])
  )

  ik_st <- table_structures_stereo$structure_inchikey
  dup_ik_st <- unique(ik_st[duplicated(ik_st)])
  if (length(dup_ik_st) == 0L) {
    return(table_structures_stereo)
  }

  is_multi_st <- !is.na(fastmatch::fmatch(ik_st, dup_ik_st))
  singletons <- table_structures_stereo[!is_multi_st, ]
  multi <- table_structures_stereo[is_multi_st, ]
  log_debug(
    "Collapsing names/tags for %d multi-source inchikeys (%d rows)",
    length(dup_ik_st),
    nrow(multi)
  )
  u_ik_m <- unique(multi$structure_inchikey)
  n_grp_m <- length(u_ik_m)
  grp_id_m <- fastmatch::fmatch(multi$structure_inchikey, u_ik_m)
  first_idx_m <- which(!duplicated(grp_id_m))

  ok_xl <- which(!is.na(multi$structure_xlogp))
  first_xl <- ok_xl[!duplicated(grp_id_m[ok_xl])]
  xl_out <- rep(NA_character_, n_grp_m)
  xl_out[grp_id_m[first_xl]] <- multi$structure_xlogp[first_xl]

  multi <- tidytable::tidytable(
    structure_inchikey = u_ik_m,
    structure_smiles = multi$structure_smiles[first_idx_m],
    structure_inchikey_connectivity_layer = multi$structure_inchikey_connectivity_layer[
      first_idx_m
    ],
    structure_inchikey_no_stereo = multi$structure_inchikey_no_stereo[
      first_idx_m
    ],
    structure_smiles_no_stereo = multi$structure_smiles_no_stereo[
      first_idx_m
    ],
    structure_xlogp = xl_out,
    structure_name = .collapse_delimited_lookup(
      grp_id_m,
      n_grp_m,
      multi$structure_name,
      ignore_case = TRUE,
      na_default = NA_character_
    ),
    structure_tag = .collapse_delimited_lookup(
      grp_id_m,
      n_grp_m,
      multi$structure_tag,
      ignore_case = FALSE,
      na_default = NA_character_
    )
  )
  tidytable::bind_rows(singletons, multi)
}

#' @noRd
.split_sop_build_metadata <- function(table_structural) {
  keep_met <- which(
    !is.na(table_structural$structure_inchikey) &
      !is.na(table_structural$structure_molecular_formula) &
      !is.na(table_structural$structure_exact_mass)
  )
  u_met <- keep_met[
    !duplicated(table_structural$structure_inchikey_no_stereo[keep_met])
  ]
  tidytable::tidytable(
    structure_inchikey_no_stereo = table_structural$structure_inchikey_no_stereo[
      u_met
    ],
    structure_molecular_formula = table_structural$structure_molecular_formula[
      u_met
    ],
    structure_exact_mass = table_structural$structure_exact_mass[u_met]
  )
}

#' @noRd
.split_sop_collapse_taxonomy <- function(
  table_structural,
  key_col,
  tax_cols,
  require_all_non_na = FALSE
) {
  key_vals <- table_structural[[key_col]]
  if (require_all_non_na) {
    keep_rows <- which(
      !is.na(key_vals) & !is.na(table_structural[[tax_cols[[1L]]]])
    )
  } else {
    has_any_tax <- Reduce(
      `|`,
      lapply(tax_cols, function(col) !is.na(table_structural[[col]]))
    )
    keep_rows <- which(!is.na(key_vals) & has_any_tax)
  }

  tax_sub <- tidytable::as_tidytable(
    as.list(table_structural)[c(key_col, tax_cols)]
  )[keep_rows, ]
  if ("structure_tax_cla_chemontid" %in% tax_cols) {
    data.table::set(
      tax_sub,
      j = "structure_tax_cla_chemontid",
      value = normalize_chemontid(tax_sub$structure_tax_cla_chemontid)
    )
  }
  tax_tbl <- tidytable::distinct(tax_sub)

  keys <- tax_tbl[[key_col]]
  dup_keys <- unique(keys[duplicated(keys)])
  if (length(dup_keys) > 0L) {
    is_multi <- !is.na(fastmatch::fmatch(keys, dup_keys))
    tax_single <- tax_tbl[!is_multi, ]
    tax_multi <- tax_tbl[is_multi, ]
  } else {
    tax_single <- tax_tbl
    tax_multi <- tax_tbl[0L, ]
  }

  fill_na_not_classified <- function(x) {
    v_col <- as.character(x)
    v_col[is.na(v_col)] <- "notClassified"
    v_col
  }
  data.table::set(
    tax_single,
    j = tax_cols,
    value = lapply(as.list(tax_single)[tax_cols], fill_na_not_classified)
  )
  if (nrow(tax_multi) == 0L) {
    return(tax_single)
  }

  u_keys <- unique(tax_multi[[key_col]])
  n_grp <- length(u_keys)
  grp_id <- fastmatch::fmatch(tax_multi[[key_col]], u_keys)
  multi_list <- c(
    stats::setNames(list(u_keys), key_col),
    lapply(
      stats::setNames(tax_cols, tax_cols),
      function(col) {
        .collapse_delimited_lookup(
          grp_id,
          n_grp,
          tax_multi[[col]],
          ignore_case = FALSE,
          na_default = "notClassified"
        )
      }
    )
  )
  tidytable::bind_rows(tax_single, tidytable::as_tidytable(multi_list))
}

#' Organisms and their taxonomy
#' @description Some names have a second identifier without any rank. It is
#'   only kept when the name has no other.
#' @noRd
.split_sop_build_organisms <- function(table_organisms) {
  log_with_count(
    "Unique organisms",
    n = length(unique(table_organisms$organism_name))
  )
  ranks <- as.list(table_organisms)[intersect(
    .OTT_RANK_COL_MAP,
    names(table_organisms)
  )]
  ranked <- Reduce(`|`, lapply(ranks, Negate(is.na)), FALSE)
  organism <- table_organisms$organism_name
  keep_ott <- which(
    !is.na(table_organisms$organism_taxonomy_ottid) &
      (ranked | !organism %in% organism[ranked])
  )
  tidytable::as_tidytable(
    lapply(
      as.list(table_organisms[keep_ott, ]),
      function(v_col) {
        if (is.character(v_col) && anyNA(v_col)) {
          v_col[is.na(v_col)] <- "notClassified"
        }
        v_col
      }
    )
  )
}


#' Create empty SOP tables structure
#' @keywords internal
create_empty_sop_tables <- function() {
  list(
    "key" = tidytable::tidytable(),
    "org_tax_ott" = tidytable::tidytable(),
    "str_can" = tidytable::tidytable(),
    "str_stereo" = tidytable::tidytable(),
    "str_met" = tidytable::tidytable(),
    "str_tax_cla" = tidytable::tidytable(),
    "str_tax_npc" = tidytable::tidytable()
  )
}
