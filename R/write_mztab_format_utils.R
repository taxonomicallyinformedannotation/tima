#' Normalize mzTab scalar strings (NA / empty -> "null")
#' @noRd
.mztab_norm_scalar <- function(x) {
  x <- if (is.character(x)) x else as.character(x)
  bad <- is.na(x) | !nzchar(x)
  if (any(bad)) {
    x[bad] <- "null"
  }
  x
}

#' Format numeric vector as plain xs:decimal strings (no scientific notation, no Inf)
#' @noRd
.mztab_format_decimal <- function(x, digits = 6L) {
  n <- length(x)
  if (n == 0L) {
    return(character(0))
  }
  num <- if (is.numeric(x)) as.double(x) else .parse_numeric_vector(x)
  out <- rep.int("null", n)
  fin <- which(is.finite(num))
  if (length(fin) == 0L) {
    return(out)
  }
  vals <- round(num[fin], digits)
  vals[vals == 0] <- 0
  u <- unique(vals)
  u_str <- formatC(u, format = "f", digits = digits)
  if (digits > 0L) {
    u_str <- sub("0+$", "", u_str, perl = TRUE)
    u_str <- sub("\\.$", "", u_str, perl = TRUE)
  }
  u_str[u_str == "-0"] <- "0"
  out[fin] <- u_str[fastmatch::fmatch(vals, u)]
  out
}

#' Normalize adduct notation to mzTab-M pattern `^\\[\\d*M([+-][\\w\\d]+)*\\]\\d*[+-]$`
#' @noRd
.mztab_normalize_adduct <- function(adduct) {
  x <- .mztab_norm_scalar(adduct)
  n <- length(x)
  if (n == 0L) {
    return(character(0))
  }
  u <- unique(x)
  u_out <- vapply(
    u,
    function(a) {
      if (
        is.na(a) || !nzchar(a) || a %in% c("null", "NA", "NULL", "[?]-", "[?]+")
      ) {
        return("null")
      }
      a <- trimws(a)
      m <- regexec("^(\\[[^\\]]+\\])([0-9]*)([+-])$", a, perl = TRUE)
      reg <- regmatches(a, m)[[1L]]
      if (length(reg) < 4L) {
        return("null")
      }
      body <- reg[[2L]]
      mag <- if (nzchar(reg[[3L]])) reg[[3L]] else "1"
      sgn <- reg[[4L]]
      cand <- paste0(body, mag, sgn)
      if (
        !grepl("^\\[\\d*M([+-][A-Za-z0-9_]+)*\\]\\d*[+-]$", cand, perl = TRUE)
      ) {
        return("null")
      }
      cand
    },
    FUN.VALUE = character(1L),
    USE.NAMES = FALSE
  )
  u_out[fastmatch::fmatch(x, u)]
}

#' Ensure database_identifier carries a prefix (defaulting bare InChIKeys to `IK:`)
#' @noRd
.mztab_prefix_db_id <- function(x, default_prefix = "IK") {
  x <- .mztab_norm_scalar(x)
  n <- length(x)
  if (n == 0L) {
    return(character(0))
  }
  valid <- x != "null" & !is.na(x) & nzchar(x)
  if (!any(valid)) {
    return(x)
  }
  has_prefix <- grepl("^[A-Za-z0-9._-]+:", x[valid], perl = TRUE)
  if (!all(has_prefix)) {
    need <- which(valid)[!has_prefix]
    x[need] <- paste0(default_prefix, ":", x[need])
  }
  x
}

#' Write names as mzTab user parameters
#' @noRd
.mztab_user_param <- function(name) {
  comma <- grepl(",", name, fixed = TRUE)
  name[comma] <- paste0('"', name[comma], '"')
  paste0("[, , ", name, ", ]")
}

#' Names that mark a library of predicted spectra
#' @noRd
.MZTAB_IN_SILICO <- "in[ -]?silico|isdb|lipidblast|cfm-?id"

#' Map a TIMA candidate_library string to an mzTab-M Param for identification_method.
#'
#' The mzTab-M spec requires `identification_method` to be a CV Param
#' `[cv_label, accession, name, value]`.  TIMA evidence items originate from
#' different upstream sources; this function maps known patterns to the most
#' appropriate Param.
#'
#' @include logs_utils.R
#' @include safe_fread.R
#' @include create_dir.R
#' @param lib Character vector of `candidate_library` values.
#' @return Character vector of mzTab Param strings.
#' @keywords internal
.mztab_library_to_identification_method <- function(lib) {
  lib_chr <- as.character(lib)
  if (length(lib_chr) == 0L) {
    return(character(0))
  }
  u_lib <- unique(lib_chr)
  u_trimmed <- trimws(u_lib)
  u_out <- ifelse(
    grepl("^\\[.*,.*,.*,.*\\]$", u_trimmed),
    u_trimmed,
    tidytable::case_when(
      grepl("sirius spectral.*analog", u_lib, ignore.case = TRUE) ~
        "[, , SIRIUS spectral library matching (analog), ]",
      grepl("sirius spectral", u_lib, ignore.case = TRUE) ~
        "[, , SIRIUS spectral library matching, ]",
      grepl("sirius", u_lib, ignore.case = TRUE) ~
        "[, , SIRIUS in-silico structure elucidation, ]",
      grepl(.MZTAB_IN_SILICO, u_lib, ignore.case = TRUE) ~ .mztab_user_param(
        u_trimmed
      ),
      grepl("gnps", u_lib, ignore.case = TRUE) ~
        "[, , GNPS spectral library matching, ]",
      grepl("mzmine|mztab", u_lib, ignore.case = TRUE) ~
        "[, , spectral library matching, ]",
      grepl("spectral|library|ms2|msms", u_lib, ignore.case = TRUE) ~
        "[, , spectral library matching, ]",
      grepl("ms1|exact.mass", u_lib, ignore.case = TRUE) ~
        "[, , exact mass database search, ]",
      is.na(u_lib) | u_lib %in% c("", "null", "NULL", "NA") ~
        "[, , unknown identification method, ]",
      TRUE ~ .mztab_user_param(u_trimmed)
    )
  )
  u_out[fastmatch::fmatch(lib_chr, u_lib)]
}

#' Escape characters that would break mzTab tab-delimited row/column structure
#'
#' Replaces TAB, carriage-return and newline characters with a single space so
#' that free-text values (metadata, chemical names, URIs, ...) never corrupt the
#' tab-delimited layout of the mzTab file, as required by the mzTab specification.
#' @keywords internal
.mztab_escape <- function(x) {
  x <- as.character(x)
  bad <- grep("[\t\r\n]", x, perl = TRUE)
  if (length(bad) > 0L) {
    x[bad] <- gsub("[\t\r\n]+", " ", x[bad], perl = TRUE)
  }
  non_na <- which(!is.na(x))
  if (length(non_na) > 0L) {
    x[non_na] <- trimws(x[non_na])
  }
  x
}

#' Sanitize chemical formula to Hill notation (no trailing charge signs)
#' @noRd
.mztab_sanitize_formula <- function(formula) {
  x <- .mztab_norm_scalar(formula)
  if (length(x) == 0L) {
    return(character(0))
  }
  u <- unique(x)
  u_out <- vapply(
    u,
    function(f) {
      if (is.na(f) || !nzchar(f) || f %in% c("null", "NA", "NULL")) {
        return("null")
      }
      f <- trimws(f)
      f <- sub("[+-]+$", "", f, perl = TRUE)
      if (!grepl("^([A-Z][a-z]?[0-9]*)+$", f, perl = TRUE)) {
        return("null")
      }
      f
    },
    FUN.VALUE = character(1L),
    USE.NAMES = FALSE
  )
  u_out[fastmatch::fmatch(x, u)]
}

#' Derive charge values from adduct notation
#' @keywords internal
.mztab_charge_from_adduct <- function(adduct) {
  adduct_chr <- as.character(adduct)
  if (length(adduct_chr) == 0L) {
    return(character(0))
  }
  u_add <- unique(adduct_chr)
  u_out <- vapply(
    X = u_add,
    FUN = function(a) {
      if (is.na(a) || !nzchar(a) || a == "null") {
        return("null")
      }
      m <- regexec("([0-9]*)([+-])$", a, perl = TRUE)
      reg <- regmatches(a, m)[[1L]]
      if (length(reg) < 3L) {
        return("null")
      }
      if (nzchar(reg[[2L]])) reg[[2L]] else "1"
    },
    FUN.VALUE = character(1L),
    USE.NAMES = FALSE
  )
  out <- u_out[fastmatch::fmatch(adduct_chr, u_add)]
  if (!is.null(names(adduct))) {
    names(out) <- names(adduct)
  } else {
    names(out) <- adduct_chr
  }
  out
}

#' Compound identification confidence level (MS:1002896) of an annotation
#'
#' The level follows the kind of evidence, not the score. TIMA never measures
#' a reference standard, so levels 0 and 1 are not assigned:
#' * 2 - match to a spectral library
#' * 3 - most likely structure: exact mass search or in-silico prediction
#'   (SIRIUS, or a library whose name marks it as in silico)
#' * 4 - no structure
#' @keywords internal
.mztab_method_to_reliability <- function(method, identifier) {
  predicted <- grepl(
    paste0(
      "exact mass|analog|unknown identification method|",
      .MZTAB_IN_SILICO
    ),
    method,
    ignore.case = TRUE
  )
  out <- ifelse(is.na(method) | method == "null" | predicted, 3L, 2L)
  out[is.na(identifier) | identifier == "null"] <- 4L
  out
}

.MZTAB_XREF_PRIORITY_PREFIXES <- c(
  "wikidata",
  "chebi",
  "pubchem.compound",
  "hmdb",
  "chembl.compound",
  "drugbank",
  "chemspider",
  "surechembl",
  "kegg",
  "cas",
  "lipidmaps",
  "knapsack"
)

.XREF_KNOWN_PREFIXES <- list(
  wikidata = list(
    name = "Wikidata",
    uri = "https://www.wikidata.org/wiki/",
    prefix = "wd"
  ),
  chebi = list(
    name = "Chemical Entities of Biological Interest (ChEBI)",
    uri = "https://www.ebi.ac.uk/chebi/searchId.do?chebiId=CHEBI:",
    prefix = "CHEBI"
  ),
  "pubchem.compound" = list(
    name = "PubChem Compound",
    uri = "https://pubchem.ncbi.nlm.nih.gov/compound/",
    prefix = "CID"
  ),
  hmdb = list(
    name = "Human Metabolome Database (HMDB)",
    uri = "https://hmdb.ca/metabolites/",
    prefix = "HMDB"
  ),
  "chembl.compound" = list(
    name = "ChEMBL",
    uri = "https://www.ebi.ac.uk/chembl/compound_report_card/",
    prefix = "CHEMBL"
  ),
  kegg = list(
    name = "KEGG Compound",
    uri = "https://www.genome.jp/entry/",
    prefix = "C"
  ),
  cas = list(
    name = "CAS Registry",
    uri = "https://commonchemistry.cas.org/detail?cas_rn=",
    prefix = "CAS"
  ),
  lipidmaps = list(
    name = "LIPID MAPS",
    uri = "https://www.lipidmaps.org/databases/lmsd/",
    prefix = "LM"
  ),
  knapsack = list(
    name = "KNApSAcK",
    uri = "https://www.knapsackfamily.com/knapsack_core/information.php?word=",
    prefix = "KNApSAcK"
  ),
  drugbank = list(
    name = "DrugBank",
    uri = "https://go.drugbank.com/drugs/",
    prefix = "DB"
  ),
  chemspider = list(
    name = "ChemSpider",
    uri = "https://www.chemspider.com/Chemical-Structure-",
    prefix = "CSID"
  ),
  surechembl = list(
    name = "SureChEMBL",
    uri = "https://www.surechembl.org/compound/",
    prefix = "SCHEMBL"
  )
)

#' Normalize an xref prefix into the canonical internal form used by mzTab export.
#' @keywords internal
.mztab_normalize_xref_prefix <- function(prefix) {
  x <- as.character(prefix)
  x[is.na(x)] <- ""
  x <- trimws(tolower(x))
  x <- sub("^pubchem$", "pubchem.compound", x)
  x <- sub("^chembl$", "chembl.compound", x)
  x <- sub("^pubchem\\.compound$", "pubchem.compound", x)
  sub("^chembl\\.compound$", "chembl.compound", x)
}

#' Collapse a character vector by contiguous sorted group via length buckets
#'
#' @description For groups already arranged contiguously at `idx1` with lengths
#'   `grp_len`, builds pipe-separated strings bucketed by group length so each
#'   distinct length requires a single vectorized `paste()` call.
#' @noRd
.collapse_pipe_by_group <- function(v, idx1, grp_len, len_buckets = NULL) {
  n_grp <- length(idx1)
  if (n_grp == 0L) {
    return(character(0L))
  }
  u_v <- unique(v)
  if (length(u_v) == 1L) {
    val1 <- u_v[[1L]]
    return(paste0(strrep(paste0(val1, "|"), grp_len - 1L), val1))
  }
  if (is.null(len_buckets)) {
    u_lens <- sort(unique(grp_len))
    len_buckets <- lapply(u_lens, function(L) {
      f_pos <- which(grp_len == L)
      list(
        L = L,
        f_pos = f_pos,
        row_offsets = lapply(0L:(L - 1L), function(off) idx1[f_pos] + off)
      )
    })
  }
  out_v <- character(n_grp)
  Reduce(
    function(cur_v, b) {
      cols_b <- lapply(b$row_offsets, function(idx) v[idx])
      cur_v[b$f_pos] <- do.call(paste, c(cols_b, list(sep = "|")))
      cur_v
    },
    len_buckets,
    init = out_v
  )
}

#' Build a named list (InChIKey -> data.frame) for fast xrefs look-up.
#' @description Candidates have no stereochemistry, so a database with entries
#'   for several stereoisomers of a candidate has no identifier for it.
#' @keywords internal
.mztab_build_xrefs_index <- function(xrefs_file) {
  if (
    is.null(xrefs_file) ||
      !nzchar(xrefs_file) ||
      xrefs_file == "null" ||
      !file.exists(xrefs_file)
  ) {
    return(NULL)
  }

  xrefs <- tryCatch(
    safe_fread(xrefs_file),
    error = function(e) {
      log_warn(
        "Failed to load xrefs file '%s': %s",
        basename(xrefs_file),
        conditionMessage(e)
      )
      NULL
    }
  )

  if (is.null(xrefs) || nrow(xrefs) == 0L) {
    return(NULL)
  }

  required_cols <- c("inchikey", "prefix", "id")
  if (!all(required_cols %in% colnames(xrefs))) {
    log_warn(
      "xrefs file missing required columns (%s); skipping xref enrichment",
      paste(setdiff(required_cols, colnames(xrefs)), collapse = ", ")
    )
    return(NULL)
  }

  xrefs_df <- as.data.frame(
    xrefs,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  xrefs_df$inchikey <- as.character(xrefs_df$inchikey)
  xrefs_df$prefix <- .mztab_normalize_xref_prefix(xrefs_df$prefix)
  xrefs_df$id <- as.character(xrefs_df$id)

  xrefs_df <- xrefs_df[
    !is.na(xrefs_df$inchikey) & nzchar(xrefs_df$inchikey),
    ,
    drop = FALSE
  ]
  if (nrow(xrefs_df) == 0L) {
    return(NULL)
  }
  xrefs_df$ik14 <- .mztab_connectivity_layer_key(xrefs_df$inchikey)
  xrefs_df <- xrefs_df[
    !duplicated(paste(xrefs_df$ik14, xrefs_df$prefix, xrefs_df$id, sep = "\r")),
    ,
    drop = FALSE
  ]
  database <- paste(xrefs_df$ik14, xrefs_df$prefix, sep = "\r")
  first <- fastmatch::fmatch(database, database)
  stereoisomers <- database[xrefs_df$inchikey != xrefs_df$inchikey[first]]
  xrefs_df <- xrefs_df[!database %in% stereoisomers, , drop = FALSE]
  if (nrow(xrefs_df) == 0L) {
    return(NULL)
  }

  known_names <- names(.XREF_KNOWN_PREFIXES)
  uri_prio <- intersect(.MZTAB_XREF_PRIORITY_PREFIXES, known_names)
  db_prio <- c(setdiff(uri_prio, "wikidata"), "wikidata")
  uri_bases <- vapply(
    uri_prio,
    function(p) .XREF_KNOWN_PREFIXES[[p]]$uri,
    character(1L)
  )
  db_pfxs <- vapply(
    db_prio,
    function(p) .XREF_KNOWN_PREFIXES[[p]]$prefix,
    character(1L)
  )

  u_ik14 <- sort(unique(xrefs_df$ik14), method = "radix")
  n_ik <- length(u_ik14)
  ik_id <- fastmatch::fmatch(xrefs_df$ik14, u_ik14)
  uri_rank <- match(xrefs_df$prefix, uri_prio, nomatch = length(uri_prio) + 1L)
  db_rank <- match(xrefs_df$prefix, db_prio, nomatch = length(db_prio) + 1L)
  ok_id <- !is.na(xrefs_df$id) & nzchar(xrefs_df$id)

  best_uri <- rep.int("null", n_ik)
  u_ok <- which(uri_rank <= length(uri_prio))
  if (length(u_ok) > 0L) {
    ord_u <- u_ok[order(ik_id[u_ok], uri_rank[u_ok], method = "radix")]
    win_u <- ord_u[!duplicated(ik_id[ord_u])]
    best_uri[ik_id[win_u]] <- paste0(
      uri_bases[uri_rank[win_u]],
      xrefs_df$id[win_u]
    )
  }

  best_db <- rep.int("null", n_ik)
  d_ok <- which(ok_id & db_rank <= length(db_prio))
  if (length(d_ok) > 0L) {
    ord_d <- d_ok[order(ik_id[d_ok], db_rank[d_ok], method = "radix")]
    win_d <- ord_d[!duplicated(ik_id[ord_d])]
    best_db[ik_id[win_d]] <- paste0(
      db_pfxs[db_rank[win_d]],
      ":",
      xrefs_df$id[win_d]
    )
  }

  structure(
    list(
      keys = u_ik14,
      uri = best_uri,
      db_id = best_db,
      prefixes = unique(xrefs_df$prefix)
    ),
    class = "tima_xrefs_index"
  )
}

#' Resolve xref-derived URI and database identifier values for a vector of InChIKeys.
#' @description InChIKeys without a cross-reference keep their `fallback`
#'   identifier.
#' @keywords internal
.mztab_resolve_xref_fields <- function(
  inchikeys,
  xrefs_index,
  fallback = NULL
) {
  inchikeys <- as.character(inchikeys)
  n <- length(inchikeys)
  if (n == 0L) {
    return(list(uri = character(0), database_identifier = character(0)))
  }

  fallback <- as.character(fallback %||% inchikeys)
  if (length(fallback) != n) {
    fallback <- rep(fallback, length.out = n)
  }

  uri_out <- rep("null", n)
  db_out <- rep("null", n)
  if (is.null(xrefs_index) || length(xrefs_index) == 0L) {
    return(list(uri = uri_out, database_identifier = db_out))
  }

  valid_idx <- !is.na(inchikeys) & nzchar(inchikeys) & inchikeys != "null"
  if (!any(valid_idx)) {
    return(list(uri = uri_out, database_identifier = db_out))
  }

  keys <- .mztab_connectivity_layer_key(inchikeys)
  unique_keys <- unique(keys[valid_idx])

  if (inherits(xrefs_index, "tima_xrefs_index")) {
    idx_match <- fastmatch::fmatch(unique_keys, xrefs_index$keys)
    hit_i <- which(!is.na(idx_match))
    uri_lookup <- rep("null", length(unique_keys))
    db_lookup <- rep("null", length(unique_keys))
    if (length(hit_i) > 0L) {
      uri_lookup[hit_i] <- xrefs_index$uri[idx_match[hit_i]]
      db_lookup[hit_i] <- xrefs_index$db_id[idx_match[hit_i]]
    }
  } else {
    first_key_idx <- fastmatch::fmatch(unique_keys, keys)
    idx_match <- fastmatch::fmatch(unique_keys, names(xrefs_index))
    uri_lookup <- rep("null", length(unique_keys))
    db_lookup <- rep("null", length(unique_keys))

    hit_i <- which(!is.na(idx_match))
    if (length(hit_i) > 0L) {
      rows_list <- xrefs_index[idx_match[hit_i]]
      non_empty <- vapply(
        rows_list,
        function(r) !is.null(r) && nrow(r) > 0L,
        logical(1L)
      )
      ok_i <- hit_i[non_empty]
      if (length(ok_i) > 0L) {
        ok_rows <- rows_list[non_empty]
        row_idx <- first_key_idx[ok_i]
        fb_vals <- ifelse(!is.na(row_idx), fallback[row_idx], "null")
        uri_lookup[ok_i] <- vapply(ok_rows, .mztab_pick_best_uri, character(1L))
        db_lookup[ok_i] <- mapply(
          .mztab_pick_best_database_identifier,
          ok_rows,
          fb_vals,
          SIMPLIFY = TRUE,
          USE.NAMES = FALSE
        )
      }
    }
  }

  key_match <- fastmatch::fmatch(keys[valid_idx], unique_keys)
  uri_out[valid_idx] <- uri_lookup[key_match]
  db_out[valid_idx] <- db_lookup[key_match]
  unmatched <- valid_idx & db_out == "null" & !is.na(fallback)
  db_out[unmatched] <- fallback[unmatched]
  list(uri = uri_out, database_identifier = db_out)
}

#' Select the "best" URI from a set of xref rows for a single compound.
#' @keywords internal
.mztab_pick_best_uri <- function(rows) {
  priority_prefixes <- intersect(
    .MZTAB_XREF_PRIORITY_PREFIXES,
    names(.XREF_KNOWN_PREFIXES)
  )
  m <- match(priority_prefixes, rows$prefix, nomatch = 0L)
  m <- m[m > 0L]
  if (length(m) > 0L) {
    row_idx <- m[[1L]]
    info <- .XREF_KNOWN_PREFIXES[[rows$prefix[[row_idx]]]]
    return(paste0(info$uri, as.character(rows$id[[row_idx]])))
  }
  "null"
}

#' Select the best database_identifier value as prefix:id.
#' @keywords internal
.mztab_pick_best_database_identifier <- function(rows, fallback = "null") {
  if (!is.null(rows) && nrow(rows) > 0L) {
    priority_prefixes <- c(
      setdiff(.MZTAB_XREF_PRIORITY_PREFIXES, "wikidata"),
      "wikidata"
    )
    ids <- as.character(rows$id)
    ok <- !is.na(ids) &
      nzchar(ids) &
      rows$prefix %in% names(.XREF_KNOWN_PREFIXES)
    if (any(ok)) {
      m <- match(priority_prefixes, rows$prefix[ok], nomatch = 0L)
      m <- m[m > 0L]
      if (length(m) > 0L) {
        idx <- which(ok)[[m[[1L]]]]
        info <- .XREF_KNOWN_PREFIXES[[rows$prefix[[idx]]]]
        return(paste0(info$prefix, ":", ids[[idx]]))
      }
    }
  }
  fb <- as.character(fallback)[[1L]]
  if (is.na(fb) || !nzchar(fb)) "null" else fb
}

#' Derive additional database[n] metadata blocks from xrefs index.
#' @keywords internal
.mztab_xref_database_blocks <- function(xrefs_index) {
  if (is.null(xrefs_index) || length(xrefs_index) == 0L) {
    return(list())
  }
  all_prefixes <- if (inherits(xrefs_index, "tima_xrefs_index")) {
    xrefs_index$prefixes
  } else {
    unique(unlist(lapply(xrefs_index, function(df) {
      as.character(df$prefix)
    })))
  }
  selected <- intersect(.MZTAB_XREF_PRIORITY_PREFIXES, all_prefixes)
  lapply(selected, function(pfx) {
    info <- .XREF_KNOWN_PREFIXES[[pfx]]
    list(
      name = info$name,
      prefix = info$prefix,
      uri = gsub("/$", "", sub(":[^/]*$", "", info$uri))
    )
  })
}

#' Normalize an InChIKey value to its connectivity-layer fragment.
#' @keywords internal
.mztab_connectivity_layer_key <- function(x) {
  x <- as.character(x)
  x[is.na(x) | !nzchar(x)] <- NA_character_
  substr(x, 1L, 14L)
}
