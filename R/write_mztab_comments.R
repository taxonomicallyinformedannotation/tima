#' Build COM provenance lines for non-classical TIMA columns
#' @include write_mztab_format_utils.R
#' @keywords internal
.mztab_build_export_comments <- function(results, chunk_size = 16L) {
  if (!is.data.frame(results) || ncol(results) == 0L) {
    return(character(0))
  }

  src_cols <- colnames(results)
  canonical_src <- c(
    "feature_id",
    "feature_mz",
    "feature_rt",
    "candidate_structure_inchikey_connectivity_layer",
    "candidate_structure_molecular_formula",
    "candidate_structure_smiles_no_stereo",
    "candidate_structure_inchi",
    "candidate_structure_name",
    "candidate_structure_uri",
    "candidate_adduct",
    "candidate_structure_exact_mass",
    "candidate_spectrum_id",
    "candidate_library",
    "rank_final",
    "score_weighted_chemo",
    "score_final",
    "score_biological",
    "score_chemical",
    "candidate_score_similarity"
  )

  non_classical <- setdiff(src_cols, canonical_src)
  if (length(non_classical) == 0L) {
    return(character(0))
  }

  chunks <- split(
    non_classical,
    ceiling(seq_along(non_classical) / max(1L, as.integer(chunk_size)))
  )

  c(
    "COM\tTIMA export: non-classical input columns are preserved as opt_global_* fields in SMF/SME",
    vapply(
      seq_along(chunks),
      function(i) {
        paste0(
          "COM\tTIMA opt columns[",
          i,
          "]\t",
          paste(chunks[[i]], collapse = "|")
        )
      },
      FUN.VALUE = character(1L)
    )
  )
}

#' Build COM lines summarizing the number of candidates per feature
#'
#' @description Candidates are the rows of the SME section. The second line names
#'   the SML columns whose `|`-separated values correspond to one another.
#' @keywords internal
.mztab_build_ambiguity_comments <- function(results) {
  feature_ids <- setdiff(as.character(results$feature_id), c(NA, "", "null"))
  if (length(feature_ids) == 0L) {
    return(character(0))
  }

  candidates <- .mztab_sme_annotated_rows(as.data.frame(results))
  counts <- tabulate(
    fastmatch::fmatch(as.character(candidates$feature_id), feature_ids),
    nbins = length(feature_ids)
  )
  c(
    sprintf(
      paste0(
        "COM\tTIMA ambiguity\tfeatures=%d; candidate_rows=%d; 1-candidate=%d; ",
        "2-candidate=%d; 3+-candidate=%d; max-candidate=%d"
      ),
      length(counts),
      sum(counts),
      sum(counts == 1L),
      sum(counts == 2L),
      sum(counts >= 3L),
      max(counts)
    ),
    paste0(
      "COM\tTIMA ambiguity\taligned_fields=database_identifier|",
      "chemical_formula|smiles|inchi|chemical_name|uri|theoretical_neutral_mass"
    )
  )
}

#' Build COM lines embedding edges into mzTab text exports
#' @keywords internal
.mztab_build_edges_comments <- function(edges_file, chunk_size = 500L) {
  if (is.null(edges_file) || !is.character(edges_file) || !nzchar(edges_file)) {
    return(character(0))
  }

  edges <- safe_fread(
    file = edges_file,
    file_type = "edge table",
    na.strings = c("", "NA", "null", "NULL"),
    colClasses = "character"
  )
  if (nrow(edges) == 0L) {
    return(c("COM\tTIMA edges\tedges_file present but empty"))
  }

  df <- as.data.frame(edges, stringsAsFactors = FALSE, check.names = FALSE)
  cols <- colnames(df)
  n_rows <- nrow(df)

  header <- paste0(
    "COM\tTIMA edges\trows=",
    n_rows,
    "; cols=",
    paste(cols, collapse = "|")
  )

  encode_json_col <- function(col_name, vec) {
    key_prefix <- paste0(
      as.character(jsonlite::toJSON(col_name, auto_unbox = TRUE)),
      ":"
    )
    out <- rep(paste0(key_prefix, "null"), length(vec))
    valid <- which(!is.na(vec))
    if (length(valid) > 0L) {
      v_sub <- vec[valid]
      u <- unique(v_sub)
      special <- grepl('["\\\\\\x00-\\x1f]', u, perl = TRUE)
      u_enc <- paste0('"', u, '"')
      if (any(special)) {
        u_enc[special] <- vapply(
          u[special],
          function(s) as.character(jsonlite::toJSON(s, auto_unbox = TRUE)),
          character(1L)
        )
      }
      u_full <- paste0(key_prefix, u_enc)
      out[valid] <- u_full[fastmatch::fmatch(v_sub, u)]
    }
    out
  }

  col_pieces <- lapply(seq_along(cols), function(j) {
    encode_json_col(cols[[j]], df[[j]])
  })
  row_lines <- paste0(
    "COM\tTIMA edge\t{",
    do.call(paste, c(col_pieces, list(sep = ","))),
    "}"
  )

  if (length(row_lines) > as.integer(chunk_size)) {
    log_warn(
      "Embedding %s edges into mzTab COM lines from %s",
      n_rows,
      basename(edges_file)
    )
  }

  rm(edges, df, cols, n_rows, col_pieces, chunk_size)

  c(header, row_lines)
}

#' Stream COM lines embedding edges into mzTab text exports in chunks
#' @keywords internal
.mztab_write_edges_comments <- function(
  con,
  edges_file,
  passthrough_lines = character(0),
  chunk_size = 50000L
) {
  if (is.null(edges_file) || !is.character(edges_file) || !nzchar(edges_file)) {
    return(invisible(NULL))
  }

  edges <- safe_fread(
    file = edges_file,
    file_type = "edge table",
    na.strings = c("", "NA", "null", "NULL"),
    colClasses = "character"
  )
  if (nrow(edges) == 0L) {
    empty_line <- "COM\tTIMA edges\tedges_file present but empty"
    if (!empty_line %in% passthrough_lines) {
      .mztab_write_lines(empty_line, con)
      .mztab_write_lines("", con)
    }
    return(invisible(NULL))
  }

  df <- as.data.frame(edges, stringsAsFactors = FALSE, check.names = FALSE)
  rm(edges)
  cols <- colnames(df)
  n_rows <- nrow(df)

  header <- paste0(
    "COM\tTIMA edges\trows=",
    n_rows,
    "; cols=",
    paste(cols, collapse = "|")
  )
  if (header %in% passthrough_lines) {
    edge_comments <- .mztab_build_edges_comments(edges_file)
    if (
      !is.null(edge_comments) &&
        length(edge_comments) > 0L &&
        !all(edge_comments %in% passthrough_lines)
    ) {
      .mztab_write_lines(edge_comments, con)
      .mztab_write_lines("", con)
    }
    return(invisible(NULL))
  }

  if (n_rows > 500L) {
    log_warn(
      "Embedding %s edges into mzTab COM lines from %s",
      n_rows,
      basename(edges_file)
    )
  }

  .mztab_write_lines(header, con)
  encode_json_col <- function(col_name, vec) {
    key_prefix <- paste0(
      as.character(jsonlite::toJSON(col_name, auto_unbox = TRUE)),
      ":"
    )
    out <- rep(paste0(key_prefix, "null"), length(vec))
    valid <- which(!is.na(vec))
    if (length(valid) > 0L) {
      v_sub <- vec[valid]
      u <- unique(v_sub)
      special <- grepl('["\\\\\\x00-\\x1f]', u, perl = TRUE)
      u_enc <- paste0('"', u, '"')
      if (any(special)) {
        u_enc[special] <- vapply(
          u[special],
          function(s) as.character(jsonlite::toJSON(s, auto_unbox = TRUE)),
          character(1L)
        )
      }
      u_full <- paste0(key_prefix, u_enc)
      out[valid] <- u_full[fastmatch::fmatch(v_sub, u)]
    }
    out
  }

  step <- max(1L, as.integer(chunk_size))
  for (start_i in seq.int(1L, n_rows, by = step)) {
    end_i <- min(start_i + step - 1L, n_rows)
    idx <- start_i:end_i
    col_pieces <- lapply(seq_along(cols), function(j) {
      encode_json_col(cols[[j]], df[[j]][idx])
    })
    row_lines <- paste0(
      "COM\tTIMA edge\t{",
      do.call(paste, c(col_pieces, list(sep = ","))),
      "}"
    )
    .mztab_write_lines(row_lines, con)
  }
  .mztab_write_lines("", con)
  invisible(NULL)
}

#' @keywords internal
.mztab_is_json_path <- function(path) {
  is.character(path) &&
    length(path) == 1L &&
    grepl("\\.json$", path, ignore.case = TRUE)
}

#' @keywords internal
.mztab_json_cell <- function(x) {
  x <- as.character(x)
  if (length(x) == 0L || is.na(x) || !nzchar(x) || identical(x, "null")) {
    return(NA_character_)
  }
  x
}

#' @keywords internal
.mztab_metadata_to_json <- function(meta) {
  if (nrow(meta) == 0L) {
    return(list())
  }

  keys <- as.character(meta$key)
  vals <- lapply(meta$value, .mztab_json_cell)
  stats::setNames(vals, keys)
}

#' @keywords internal
.mztab_table_to_json_rows <- function(tbl, drop_feature_id = FALSE) {
  if (nrow(tbl) == 0L) {
    return(list())
  }

  df <- as.data.frame(tbl, stringsAsFactors = FALSE, check.names = FALSE)
  if (drop_feature_id && "feature_id" %in% colnames(df)) {
    df <- df[, setdiff(colnames(df), "feature_id"), drop = FALSE]
  }
  if (ncol(df) == 0L) {
    return(replicate(
      nrow(df),
      stats::setNames(list(), character(0)),
      simplify = FALSE
    ))
  }

  cols_clean <- lapply(df, function(col) {
    x <- as.character(col)
    x[is.na(x) | !nzchar(x) | x == "null"] <- NA_character_
    x
  })
  result <- .mapply(list, cols_clean, NULL)
  result
}

#' @keywords internal
.mztab_write_json <- function(
  file,
  metadata,
  sml_table,
  smf_table,
  sme_table,
  edges_file = NULL
) {
  sml_rows <- .mztab_table_to_json_rows(sml_table)
  smf_rows <- .mztab_table_to_json_rows(smf_table, drop_feature_id = TRUE)
  sme_rows <- .mztab_table_to_json_rows(sme_table, drop_feature_id = TRUE)
  edges_rows <- .mztab_edges_json_rows(edges_file)

  payload <- list(
    metadata = .mztab_metadata_to_json(metadata),
    # Keep snake_case keys for TIMA parser compatibility.
    small_molecule_summary = sml_rows,
    small_molecule_feature = smf_rows,
    small_molecule_evidence = sme_rows,
    # Add camelCase aliases used by rmzTabM JSON examples.
    smallMoleculeSummary = sml_rows,
    smallMoleculeFeature = smf_rows,
    smallMoleculeEvidence = sme_rows
  )

  if (length(edges_rows) > 0L) {
    payload$tima_edges <- edges_rows
  }

  ensure_directory_exists(dirname(file))
  jsonlite::write_json(
    x = payload,
    path = file,
    pretty = TRUE,
    auto_unbox = TRUE,
    na = "null",
    null = "null"
  )

  invisible(file)
}

#' Build JSON edge rows for mzTab JSON export
#' @keywords internal
.mztab_edges_json_rows <- function(edges_file) {
  if (is.null(edges_file) || !is.character(edges_file) || !nzchar(edges_file)) {
    return(list())
  }

  edges <- safe_fread(
    file = edges_file,
    file_type = "edge table",
    na.strings = c("", "NA", "null", "NULL"),
    colClasses = "character"
  )
  if (nrow(edges) == 0L) {
    return(list())
  }

  .mztab_table_to_json_rows(edges)
}
