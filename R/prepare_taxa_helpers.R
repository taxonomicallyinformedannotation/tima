.prepare_taxa_make_nd_table <- function(feature_ids) {
  feature_ids <- unique(as.character(feature_ids))
  nd_cols <- stats::setNames(
    rep(
      list(rep.int("ND", length(feature_ids))),
      length(.SAMPLE_FROM_OTT_COLS)
    ),
    names(.SAMPLE_FROM_OTT_COLS)
  )
  tidytable::as_tidytable(c(
    list(
      feature_id = feature_ids,
      sample_organism_name = rep.int("ND", length(feature_ids))
    ),
    nd_cols
  ))
}

.prepare_taxa_validate_inputs <- function(
  input,
  org_tax_ott,
  output,
  extension,
  taxon,
  metadata
) {
  validate_character(input, param_name = "input", allow_empty = FALSE)
  validate_file_exists(
    path = input,
    file_type = "features file",
    param_name = "input"
  )

  validate_character(
    org_tax_ott,
    param_name = "org_tax_ott",
    allow_empty = FALSE
  )
  validate_file_exists(
    path = org_tax_ott,
    file_type = "OTT taxonomy file",
    param_name = "org_tax_ott"
  )

  .assert_single_char(output, "output")

  if (!is.logical(extension) || length(extension) != 1L) {
    cli::cli_abort(
      "extension must be a single logical value (TRUE/FALSE)",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (!is.null(taxon) && !is.na(taxon)) {
    log_debug("Assigning all features to single organism: %s", taxon)
  } else {
    validate_character(metadata, param_name = "metadata", allow_empty = FALSE)
    validate_file_exists(
      path = metadata,
      file_type = "metadata file",
      param_name = "metadata"
    )
  }

  if (!is.null(taxon) && taxon == "") {
    taxon <- NULL
  }
  if (is.null(taxon)) {
    log_debug("Using metadata for organism assignments")
  }
  taxon
}

.prepare_taxa_read_inputs <- function(input, metadata, colname, taxon) {
  hdr_feat <- tryCatch(
    names(.safe_fread_read(file = input, nrows = 0L, showProgress = FALSE)),
    error = function(e) character(0L)
  )
  wanted_feat_cols <- if (!is.null(taxon)) {
    intersect("feature_id", hdr_feat)
  } else {
    intersect(c("feature_id", "sample", "intensity"), hdr_feat)
  }

  feature_table_0 <- if (length(wanted_feat_cols) > 0L) {
    safe_fread(
      file = input,
      file_type = "features table",
      na.strings = c("", "NA"),
      colClasses = "character",
      select = wanted_feat_cols
    )
  } else {
    safe_fread(
      file = input,
      file_type = "features table",
      na.strings = c("", "NA"),
      colClasses = "character"
    )
  }

  if (!is.null(taxon)) {
    metadata_table <- data.frame(taxon)
    colnames(metadata_table) <- colname
    return(list(
      feature_table_0 = feature_table_0,
      metadata_table = metadata_table,
      colname = colname,
      nd_early = NULL
    ))
  }

  metadata_table <- safe_fread(
    file = metadata,
    file_type = "metadata table",
    na.strings = c("", "NA"),
    colClasses = "character"
  )

  if (!colname %in% names(metadata_table)) {
    requested_colname <- colname
    fallback_taxon <- setdiff(c("ATTRIBUTE_species", "organism"), colname)
    fallback_taxon <- fallback_taxon[fallback_taxon %in% names(metadata_table)]
    if (length(fallback_taxon) == 0L) {
      log_warn(
        "No organism column found in metadata; exporting ND taxonomy for all features"
      )
      return(list(
        feature_table_0 = feature_table_0,
        metadata_table = metadata_table,
        colname = colname,
        nd_early = .prepare_taxa_make_nd_table(feature_table_0$feature_id)
      ))
    }
    colname <- fallback_taxon[[1L]]
    log_warn(
      "Metadata column '%s' not found; using '%s' instead",
      requested_colname,
      colname
    )
  }

  has_organism <- any(
    !is.na(metadata_table[[colname]]) &
      nzchar(trimws(metadata_table[[colname]]))
  )
  if (!has_organism) {
    log_warn(
      "Metadata column '%s' has no organism values; exporting ND taxonomy for all features",
      colname
    )
    return(list(
      feature_table_0 = feature_table_0,
      metadata_table = metadata_table,
      colname = colname,
      nd_early = .prepare_taxa_make_nd_table(feature_table_0$feature_id)
    ))
  }

  list(
    feature_table_0 = feature_table_0,
    metadata_table = metadata_table,
    colname = colname,
    nd_early = NULL
  )
}

.prepare_taxa_resolve_ott <- function(
  metadata_table,
  colname,
  org_tax_ott,
  return_ott_lookup = FALSE
) {
  raw_org_col <- as.character(metadata_table[[colname]])
  u_org_raw <- unique(raw_org_col[!is.na(raw_org_col)])
  if (length(u_org_raw) > 0L && any(grepl("|", u_org_raw, fixed = TRUE))) {
    u_org_raw <- unlist(
      strsplit(u_org_raw, "|", fixed = TRUE),
      use.names = FALSE
    )
  }
  organism_table <- tidytable::tidytable(organism = trimws(u_org_raw))

  ott_table <- safe_fread(
    file = org_tax_ott,
    file_type = "organism taxonomy (OTT)",
    na.strings = c("", "NA"),
    colClasses = "character"
  )

  required_ott_cols <- c(
    "organism_name",
    "organism_taxonomy_ottid",
    "organism_taxonomy_01domain",
    "organism_taxonomy_02kingdom",
    "organism_taxonomy_03phylum",
    "organism_taxonomy_04class",
    "organism_taxonomy_05order",
    "organism_taxonomy_06family",
    "organism_taxonomy_07tribe",
    "organism_taxonomy_08genus",
    "organism_taxonomy_09species",
    "organism_taxonomy_10varietas"
  )
  missing_cols <- setdiff(required_ott_cols, names(ott_table))
  if (length(missing_cols) > 0L) {
    .abort_text(
      c(
        "OTT (Open Tree of Life) taxonomy file is missing required columns",
        "x" = sprintf(
          "Missing columns: %s",
          paste(missing_cols, collapse = ", ")
        ),
        "i" = sprintf(
          "File has columns: %s",
          paste(names(ott_table), collapse = ", ")
        ),
        "!" = "Please ensure your OTT file has the standard TIMA taxonomy columns"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  ott_table <- .ensure_ott_subrank_cols(ott_table)
  ott_lookup <- if (isTRUE(return_ott_lookup)) {
    tidytable::as_tidytable(as.list(ott_table)[c(
      "organism_name",
      "organism_taxonomy_08genus",
      "organism_taxonomy_09species"
    )])
  } else {
    NULL
  }

  ott_match_mask <- fastmatch::fmatch(
    ott_table$organism_name,
    organism_table$organism,
    nomatch = 0L
  ) >
    0L
  ott_table <- ott_table[which(ott_match_mask), ]

  organism_table_filled <- organism_table |>
    tidytable::left_join(y = ott_table, by = c("organism" = "organism_name"))
  organism_table_missing <- organism_table_filled |>
    tidytable::filter(is.na(organism_taxonomy_ottid))

  if (nrow(organism_table_missing) != 0) {
    biological_metadata_1 <- organism_table_missing |>
      get_organism_taxonomy_ott()
    biological_metadata <- organism_table_filled |>
      tidytable::filter(!is.na(organism_taxonomy_ottid)) |>
      tidytable::rename(organism_name = organism) |>
      tidytable::bind_rows(biological_metadata_1)
  } else {
    biological_metadata <- organism_table_filled |>
      tidytable::filter(!is.na(organism_taxonomy_ottid)) |>
      tidytable::rename(organism_name = organism)
  }
  bio_meta <- .ensure_ott_subrank_cols(biological_metadata) |>
    .fill_missing_ranks(
      organism = "organism_taxonomy_ottid",
      ranks = unname(.OTT_RANK_COL_MAP),
      value = "notClassified"
    )
  if (isTRUE(return_ott_lookup)) {
    return(list(biological_metadata = bio_meta, ott_lookup = ott_lookup))
  }
  bio_meta
}

#' Fill the missing ranks of organisms, unless a rank is missing for all
#'
#' @description Collapsing drops missing values, after which the rank of one
#'     organism of a sample would read as shared by all of them.
#' @noRd
.fill_missing_ranks <- function(df, organism, ranks, value) {
  known <- !is.na(df[[organism]])
  for (rank in ranks) {
    gaps <- is.na(df[[rank]])
    if (any(gaps) && !all(gaps)) {
      df[[rank]][gaps & known] <- value
    }
  }
  df
}

.prepare_taxa_single_taxon_table <- function(
  feature_table_0,
  biological_metadata,
  collapse_cols
) {
  u_fid <- as.vector(unique(as.character(feature_table_0$feature_id)))
  ott_cols <- c("organism_name", unname(.OTT_RANK_COL_MAP))
  one_row <- biological_metadata |>
    tidytable::select(tidyselect::all_of(ott_cols)) |>
    tidytable::distinct() |>
    tidytable::mutate(feature_id = "1") |>
    tidytable::select(
      feature_id,
      sample_organism_name = organism_name,
      tidyselect::all_of(.SAMPLE_FROM_OTT_COLS)
    ) |>
    tidytable::mutate(tidytable::across(
      .cols = tidyselect::everything(),
      .fns = as.character
    )) |>
    tidytable::group_by(feature_id) |>
    clean_collapse(cols = collapse_cols) |>
    tidytable::mutate(tidytable::across(
      .cols = tidyselect::where(fn = is.character),
      .fns = ~ tidytable::replace_na(.x = .x, replace = "ND")
    ))

  n_fid <- length(u_fid)
  out_list <- c(
    list(feature_id = u_fid),
    lapply(
      as.list(one_row)[collapse_cols],
      function(col_v) rep(col_v[[1L]], n_fid)
    )
  )
  tidytable::as_tidytable(out_list)
}

.prepare_taxa_filter_intensity <- function(
  metadata_table_joined,
  min_rel_intensity
) {
  if (
    nrow(metadata_table_joined) == 0L ||
      !".int_w" %in% names(metadata_table_joined)
  ) {
    return(metadata_table_joined)
  }
  valid_org <- !is.na(metadata_table_joined$organismOriginal)
  if (any(valid_org)) {
    fo_keys <- paste(
      metadata_table_joined$feature_id[valid_org],
      metadata_table_joined$organismOriginal[valid_org],
      sep = "\r"
    )
    u_fo <- unique(fo_keys)
    fo_idx <- fastmatch::fmatch(fo_keys, u_fo)
    org_int <- as.numeric(
      rowsum(
        metadata_table_joined$.int_w[valid_org],
        fo_idx,
        reorder = FALSE,
        na.rm = TRUE
      )
    )
    u_feat <- sub("\r.*$", "", u_fo)
    feat_tot <- stats::ave(org_int, u_feat, FUN = sum)
    feat_max <- stats::ave(org_int, u_feat, FUN = max)
    keep_fo <- u_fo[
      feat_tot <= 0 |
        org_int >= feat_max |
        (org_int / feat_tot) >= min_rel_intensity
    ]
    row_keys <- paste(
      metadata_table_joined$feature_id,
      metadata_table_joined$organismOriginal,
      sep = "\r"
    )
    keep_mask <- !valid_org | !is.na(fastmatch::fmatch(row_keys, keep_fo))
    metadata_table_joined <- metadata_table_joined[which(keep_mask), ]
  }
  data.table::set(metadata_table_joined, j = ".int_w", value = NULL)
  metadata_table_joined
}

.prepare_taxa_join_metadata <- function(
  feature_table_0,
  metadata_table,
  name_filename,
  colname,
  min_rel_intensity
) {
  if (!"sample" %in% names(feature_table_0)) {
    .abort_text(
      c(
        "Features file does not contain the 'sample' column",
        "i" = sprintf(
          "Found columns: %s",
          paste(names(feature_table_0), collapse = ", ")
        ),
        "x" = "Features file must have a 'sample' column for metadata mapping"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (!name_filename %in% names(metadata_table)) {
    .abort_text(
      c(
        "Metadata file does not contain the filename column",
        "i" = sprintf(
          "Expected column '%s' as specified in 'names$filename' parameter",
          name_filename
        ),
        "x" = sprintf(
          "Found columns: %s",
          paste(names(metadata_table), collapse = ", ")
        ),
        "!" = "Please ensure the 'names$filename' parameter matches a column in your metadata file"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  has_int_col <- "intensity" %in%
    names(feature_table_0) &&
    !is.null(min_rel_intensity) &&
    is.numeric(min_rel_intensity) &&
    length(min_rel_intensity) == 1L &&
    !is.na(min_rel_intensity) &&
    min_rel_intensity > 0
  int_vals <- if (has_int_col) {
    .parse_numeric_vector(feature_table_0$intensity)
  } else {
    NULL
  }
  use_int_filter <- has_int_col &&
    any(!is.na(int_vals) & is.finite(int_vals) & int_vals > 0)

  feat_cols_keep <- intersect(c("feature_id", "sample"), names(feature_table_0))
  meta_cols_keep <- unique(c(name_filename, colname))
  meta_selected <- .fast_distinct_with_key_guard(
    tidytable::as_tidytable(as.list(metadata_table)[meta_cols_keep]),
    meta_cols_keep
  ) |>
    tidytable::select(
      organismOriginal = tidyselect::all_of(x = colname),
      tidyselect::everything()
    )
  meta_expanded <- if (
    any(grepl("|", meta_selected$organismOriginal, fixed = TRUE))
  ) {
    meta_selected |> tidytable::separate_rows(organismOriginal, sep = "\\|")
  } else {
    meta_selected
  }

  if (use_int_filter) {
    w_raw <- ifelse(
      !is.na(int_vals) & is.finite(int_vals) & int_vals > 0,
      int_vals,
      0
    )
    fs_dt <- data.table::data.table(
      feature_id = as.character(feature_table_0$feature_id),
      sample = as.character(feature_table_0$sample),
      intensity = w_raw
    )[, list(intensity = sum(intensity)), by = c("feature_id", "sample")]
    feat_distinct <- tidytable::as_tidytable(fs_dt[, c("feature_id", "sample")])
    fs_int <- fs_dt$intensity
  } else {
    feat_distinct <- .fast_distinct_with_key_guard(
      tidytable::as_tidytable(as.list(feature_table_0)[feat_cols_keep]),
      feat_cols_keep
    )
    fs_int <- NULL
  }

  if (
    name_filename %in%
      names(meta_expanded) &&
      anyDuplicated(meta_expanded[[name_filename]]) == 0L
  ) {
    m_meta <- match(feat_distinct$sample, meta_expanded[[name_filename]])
    metadata_table_joined <- tidytable::as_tidytable(as.list(feat_distinct))
    data.table::set(
      metadata_table_joined,
      j = "organismOriginal",
      value = meta_expanded$organismOriginal[m_meta]
    )
    if (use_int_filter) {
      data.table::set(metadata_table_joined, j = ".int_w", value = fs_int)
    }
    col_ord_j <- intersect(
      c("feature_id", "organismOriginal", "sample", ".int_w"),
      names(metadata_table_joined)
    )
    if (!identical(names(metadata_table_joined), col_ord_j)) {
      data.table::setcolorder(metadata_table_joined, col_ord_j)
    }
  } else {
    if (use_int_filter) {
      data.table::set(feat_distinct, j = ".int_w", value = fs_int)
    }
    metadata_table_joined <- tidytable::left_join(
      x = feat_distinct,
      y = meta_expanded,
      by = c("sample" = name_filename)
    ) |>
      tidytable::select(
        tidyselect::any_of("feature_id"),
        organismOriginal,
        tidyselect::everything()
      )
  }

  if (use_int_filter) {
    metadata_table_joined <- .prepare_taxa_filter_intensity(
      metadata_table_joined,
      min_rel_intensity
    )
  }
  metadata_table_joined
}

.prepare_taxa_join_and_collapse <- function(
  dt,
  biological_metadata,
  collapse_cols
) {
  dt |>
    tidytable::left_join(
      y = biological_metadata,
      by = c("organismOriginal" = "organism_name")
    ) |>
    tidytable::distinct() |>
    tidytable::select(
      feature_id,
      sample_organism_name = organismOriginal,
      tidyselect::all_of(.SAMPLE_FROM_OTT_COLS)
    ) |>
    tidytable::mutate(tidytable::across(
      .cols = tidyselect::everything(),
      .fns = as.character
    )) |>
    .fill_missing_ranks(
      organism = "sample_organism_name",
      ranks = names(.SAMPLE_FROM_OTT_COLS),
      value = "ND"
    ) |>
    tidytable::group_by(feature_id) |>
    clean_collapse(cols = collapse_cols) |>
    tidytable::mutate(tidytable::across(
      .cols = tidyselect::where(fn = is.character),
      .fns = ~ tidytable::replace_na(.x = .x, replace = "ND")
    ))
}

.prepare_taxa_collapse_unique <- function(
  metadata_table_joined,
  biological_metadata,
  collapse_cols
) {
  if (
    nrow(metadata_table_joined) <= 256L ||
      !"feature_id" %in% names(metadata_table_joined)
  ) {
    return(
      metadata_table_joined |>
        tidytable::mutate(organismOriginal = trimws(organismOriginal)) |>
        .prepare_taxa_join_and_collapse(biological_metadata, collapse_cols)
    )
  }

  org_raw <- as.character(metadata_table_joined$organismOriginal)
  u_org_raw <- unique(org_raw)
  u_org_trim <- trimws(u_org_raw)
  org_trimmed <- if (identical(u_org_trim, u_org_raw)) {
    org_raw
  } else {
    u_org_trim[match(org_raw, u_org_raw)]
  }
  feat_org <- tidytable::tidytable(
    feature_id = metadata_table_joined$feature_id,
    organismOriginal = org_trimmed
  ) |>
    .fast_distinct_with_key_guard(c("feature_id", "organismOriginal"))

  f_vec <- as.character(feat_org$feature_id)
  o_vec <- as.character(feat_org$organismOriginal)
  o_key <- o_vec
  na_o <- is.na(o_key)
  if (any(na_o)) {
    o_key[na_o] <- "<NA>"
  }
  u_f <- as.vector(unique(f_vec))
  n_uf <- length(u_f)

  if (n_uf == length(f_vec)) {
    u_combos <- as.vector(unique(o_key))
    combo_id_per_f <- as.vector(fastmatch::fmatch(o_key, u_combos))
    first_f_for_combo <- match(seq_along(u_combos), combo_id_per_f)
    rep_dt <- tidytable::tidytable(
      feature_id = as.character(seq_along(u_combos)),
      organismOriginal = o_vec[first_f_for_combo]
    )
  } else {
    f_id <- as.vector(fastmatch::fmatch(f_vec, u_f))
    attr(u_f, ".match.hash") <- NULL
    if (is.unsorted(f_id)) {
      ord <- order(f_id, method = "radix")
      f_id <- f_id[ord]
      o_key <- o_key[ord]
      o_vec <- o_vec[ord]
    }
    counts <- tabulate(f_id, nbins = n_uf)
    starts <- cumsum(counts) - counts + 1L
    combo_sig <- character(n_uf)
    idx1 <- which(counts == 1L)
    if (length(idx1) > 0L) {
      combo_sig[idx1] <- o_key[starts[idx1]]
    }
    u_lens <- sort(unique(counts[counts > 1L]))
    combo_sig <- Reduce(
      function(cur_sig, L) {
        idx_L <- which(counts == L)
        s_L <- starts[idx_L]
        cols <- lapply(0L:(L - 1L), function(k) o_key[s_L + k])
        cur_sig[idx_L] <- do.call(paste, c(cols, list(sep = "\r")))
        cur_sig
      },
      u_lens,
      init = combo_sig
    )
    u_combos <- as.vector(unique(combo_sig))
    combo_id_per_f <- as.vector(fastmatch::fmatch(combo_sig, u_combos))
    first_f_for_combo <- match(seq_along(u_combos), combo_id_per_f)
    rep_lens <- counts[first_f_for_combo]
    rep_idx <- sequence(rep_lens, from = starts[first_f_for_combo])
    rep_dt <- tidytable::tidytable(
      feature_id = as.character(rep.int(seq_along(u_combos), rep_lens)),
      organismOriginal = o_vec[rep_idx]
    )
  }

  joined_rep <- .prepare_taxa_join_and_collapse(
    rep_dt,
    biological_metadata,
    collapse_cols
  )
  m_rep <- as.vector(fastmatch::fmatch(
    as.character(combo_id_per_f),
    joined_rep$feature_id
  ))
  taxed_features_table <- joined_rep[m_rep, ]
  data.table::set(taxed_features_table, j = "feature_id", value = u_f)
  taxed_features_table
}

#' @noRd
.split_pipe_taxa <- function(x) {
  if (length(x) == 0L) {
    return(character(0L))
  }
  x_chr <- as.character(x)
  ok <- !is.na(x_chr) & nzchar(trimws(x_chr))
  if (!any(ok)) {
    return(character(0L))
  }
  parts <- trimws(unlist(
    strsplit(x_chr[ok], "[|$]"),
    use.names = FALSE
  ))
  parts[!is.na(parts) & nzchar(parts) & parts != "ND"]
}

#' @noRd
.fast_rank_freq <- function(vals, weights = NULL) {
  if (is.null(vals) || length(vals) == 0L) {
    return(stats::setNames(integer(0L), character(0L)))
  }
  vals_chr <- trimws(as.character(vals))
  ok <- !is.na(vals_chr) & nzchar(vals_chr) & vals_chr != "ND"
  if (!any(ok)) {
    return(stats::setNames(integer(0L), character(0L)))
  }
  v_ok <- vals_chr[ok]
  if (is.null(weights)) {
    u_v <- unique(v_ok)
    cnt <- tabulate(fastmatch::fmatch(v_ok, u_v), nbins = length(u_v))
    return(stats::setNames(as.integer(cnt), u_v))
  }
  w_ok <- as.numeric(weights[ok])
  keep_w <- is.finite(w_ok) & w_ok > 0
  if (!any(keep_w)) {
    return(stats::setNames(integer(0L), character(0L)))
  }
  rs <- rowsum(w_ok[keep_w], group = v_ok[keep_w], reorder = FALSE)
  stats::setNames(as.integer(rs[, 1L]), rownames(rs))
}

#' @noRd
.SOP_RANK_COL_MAP <- {
  specs <- Filter(
    function(sp) sp$ord >= 4 && sp$ord <= 9.5,
    .BIO_TAXONOMY_RANK_SPECS
  )
  stats::setNames(
    vapply(specs, `[[`, character(1L), "sop_col"),
    vapply(specs, `[[`, character(1L), "name")
  )
}

#' @noRd
.count_sop_pairs_by_rank <- function(
  sop_org_names = NULL,
  ott_table = NULL,
  species_vec = NULL,
  genus_vec = NULL,
  sop_table = NULL
) {
  empty_int <- stats::setNames(integer(0L), character(0L))
  empty_counts <- list(
    species = empty_int,
    genus = empty_int
  )
  if (is.data.frame(sop_table) && nrow(sop_table) > 0L) {
    out <- list()
    for (rk in names(.SOP_RANK_COL_MAP)) {
      col_nm <- .SOP_RANK_COL_MAP[[rk]]
      if (col_nm %in% names(sop_table)) {
        out[[rk]] <- .fast_rank_freq(sop_table[[col_nm]])
      }
    }
    if (!"species" %in% names(out)) {
      out$species <- empty_int
    }
    if (!"genus" %in% names(out)) {
      out$genus <- empty_int
    }
    return(out)
  }
  if (!is.null(species_vec) || !is.null(genus_vec)) {
    return(list(
      species = .fast_rank_freq(species_vec),
      genus = .fast_rank_freq(genus_vec)
    ))
  }
  if (
    is.null(sop_org_names) || length(sop_org_names) == 0L || is.null(ott_table)
  ) {
    return(empty_counts)
  }
  if (!is.data.frame(ott_table) || nrow(ott_table) == 0L) {
    return(empty_counts)
  }

  org_chr <- trimws(as.character(sop_org_names))
  ok <- !is.na(org_chr) & nzchar(org_chr) & org_chr != "ND"
  if (!any(ok)) {
    return(empty_counts)
  }
  org_ok <- org_chr[ok]
  u_org <- unique(org_ok)
  org_freq <- tabulate(fastmatch::fmatch(org_ok, u_org), nbins = length(u_org))

  if (any(grepl("|", u_org, fixed = TRUE))) {
    split_u <- strsplit(u_org, "|", fixed = TRUE)
    lens <- lengths(split_u)
    u_org <- trimws(unlist(split_u, use.names = FALSE))
    org_freq <- rep.int(org_freq, lens)
    valid_s <- !is.na(u_org) & nzchar(u_org) & u_org != "ND"
    u_org <- u_org[valid_s]
    org_freq <- org_freq[valid_s]
  }

  m_ott <- fastmatch::fmatch(u_org, as.character(ott_table$organism_name))
  hit <- !is.na(m_ott)
  if (!any(hit)) {
    return(empty_counts)
  }
  hit_idx <- m_ott[hit]
  w_hit <- org_freq[hit]

  out <- list()
  for (rk in names(.SOP_RANK_COL_MAP)) {
    col_nm <- .SOP_RANK_COL_MAP[[rk]]
    if (col_nm %in% names(ott_table)) {
      out[[rk]] <- .fast_rank_freq(
        as.character(ott_table[[col_nm]])[hit_idx],
        w_hit
      )
    }
  }
  if (!"species" %in% names(out)) {
    out$species <- empty_int
  }
  if (!"genus" %in% names(out)) {
    out$genus <- empty_int
  }
  out
}

#' @noRd
.extract_sample_species_genus_pairs <- function(sample_taxa_df) {
  empty_pairs <- data.frame(
    species = character(0L),
    genus = character(0L),
    stringsAsFactors = FALSE
  )
  if (!is.data.frame(sample_taxa_df) || nrow(sample_taxa_df) == 0L) {
    return(empty_pairs)
  }
  nms <- names(sample_taxa_df)
  sp_col_name <- intersect(
    c("sample_organism_09_species", "organism_taxonomy_09species"),
    nms
  )[1L]
  ge_col_name <- intersect(
    c("sample_organism_08_genus", "organism_taxonomy_08genus"),
    nms
  )[1L]
  org_col_name <- intersect(
    c("sample_organism_name", "organism_name"),
    nms
  )[1L]

  n <- nrow(sample_taxa_df)
  sp_raw <- if (!is.na(sp_col_name)) {
    as.character(sample_taxa_df[[sp_col_name]])
  } else {
    rep.int(NA_character_, n)
  }
  ge_raw <- if (!is.na(ge_col_name)) {
    as.character(sample_taxa_df[[ge_col_name]])
  } else {
    rep.int(NA_character_, n)
  }
  org_raw <- if (!is.na(org_col_name)) {
    as.character(sample_taxa_df[[org_col_name]])
  } else {
    rep.int(NA_character_, n)
  }

  raw_df <- unique(data.frame(
    sp = sp_raw,
    ge = ge_raw,
    org = org_raw,
    stringsAsFactors = FALSE
  ))

  out_sp <- character(0L)
  out_ge <- character(0L)
  for (i in seq_len(nrow(raw_df))) {
    sp_p <- .split_pipe_taxa(raw_df$sp[i])
    ge_p <- .split_pipe_taxa(raw_df$ge[i])
    org_p <- .split_pipe_taxa(raw_df$org[i])
    if (length(sp_p) == 0L && length(org_p) > 0L) {
      sp_p <- org_p
    }
    if (length(sp_p) > 0L) {
      ge_aligned <- if (length(ge_p) == length(sp_p)) {
        ge_p
      } else if (length(ge_p) == 1L) {
        rep.int(ge_p, length(sp_p))
      } else {
        sub("^([^ ]+).*$", "\\1", sp_p)
      }
      out_sp <- c(out_sp, sp_p)
      out_ge <- c(out_ge, ge_aligned)
    } else if (length(ge_p) > 0L) {
      out_sp <- c(out_sp, ge_p)
      out_ge <- c(out_ge, ge_p)
    }
  }

  if (length(out_sp) == 0L) {
    return(empty_pairs)
  }
  pairs <- unique(data.frame(
    species = out_sp,
    genus = out_ge,
    stringsAsFactors = FALSE
  ))
  rownames(pairs) <- NULL
  pairs
}

#' @noRd
.summarize_sop_taxon_coverage <- function(
  sample_taxa_df,
  species_counts,
  genus_counts,
  low_coverage_min = DEFAULT_SOP_LOW_COVERAGE_MIN_PAIRS,
  stage = "prepare_taxa"
) {
  pairs <- .extract_sample_species_genus_pairs(sample_taxa_df)
  if (nrow(pairs) == 0L) {
    return(invisible(data.frame(
      species = character(0L),
      genus = character(0L),
      species_sop_pairs = integer(0L),
      genus_sop_pairs = integer(0L),
      low_coverage = logical(0L),
      stringsAsFactors = FALSE
    )))
  }

  sp_lookup <- function(vals, cnt_vec) {
    res <- integer(length(vals))
    if (length(cnt_vec) == 0L) {
      return(res)
    }
    idx <- fastmatch::fmatch(vals, names(cnt_vec))
    hit <- !is.na(idx)
    if (any(hit)) {
      res[hit] <- as.integer(cnt_vec[idx[hit]])
    }
    res
  }

  sp_n <- sp_lookup(pairs$species, species_counts)
  ge_n <- sp_lookup(pairs$genus, genus_counts)
  low_flag <- sp_n < low_coverage_min

  cov_df <- data.frame(
    species = pairs$species,
    genus = pairs$genus,
    species_sop_pairs = sp_n,
    genus_sop_pairs = ge_n,
    low_coverage = low_flag,
    stringsAsFactors = FALSE
  )

  max_log <- min(nrow(cov_df), 25L)
  for (i in seq_len(max_log)) {
    log_info(
      "[%s] SOP coverage for %s (genus %s): %d species pair(s), %d genus pair(s)",
      stage,
      cov_df$species[i],
      cov_df$genus[i],
      cov_df$species_sop_pairs[i],
      cov_df$genus_sop_pairs[i]
    )
  }
  if (nrow(cov_df) > max_log) {
    log_info(
      "[%s] Logged SOP coverage for top %d of %d configured sample taxa",
      stage,
      max_log,
      nrow(cov_df)
    )
  }

  if (any(low_flag)) {
    low_df <- cov_df[low_flag, , drop = FALSE]
    n_zero <- sum(cov_df$species_sop_pairs == 0L)
    ex_df <- utils::head(low_df, 10L)
    ex_txt <- paste(
      sprintf(
        "%s (%d sp / %d gen)",
        ex_df$species,
        ex_df$species_sop_pairs,
        ex_df$genus_sop_pairs
      ),
      collapse = ", "
    )
    log_warn(
      paste0(
        "[%s] Low SOP taxonomy coverage for %d/%d configured taxon(a) ",
        "(%d with 0 species pairs, %d below %d species pairs; e.g., %s): ",
        "biological scores may cap at Family/Order/Class level (0.4 at Class)"
      ),
      stage,
      nrow(low_df),
      nrow(cov_df),
      n_zero,
      nrow(low_df),
      low_coverage_min,
      ex_txt
    )
  }

  invisible(cov_df)
}

#' @noRd
.prepare_taxa_log_sop_coverage <- function(
  biological_metadata,
  ott_lookup,
  sop_library,
  low_coverage_min = DEFAULT_SOP_LOW_COVERAGE_MIN_PAIRS
) {
  if (
    is.null(sop_library) ||
      !is.character(sop_library) ||
      length(sop_library) != 1L ||
      is.na(sop_library) ||
      !nzchar(sop_library) ||
      !file.exists(sop_library)
  ) {
    return(invisible(NULL))
  }
  if (!is.data.frame(biological_metadata) || nrow(biological_metadata) == 0L) {
    return(invisible(NULL))
  }

  hdr <- safe_fread(
    file = sop_library,
    file_type = "SOP library header",
    na.strings = c("", "NA"),
    colClasses = "character",
    nrows = 0L
  )
  want_cols <- intersect(
    c(
      "organism_name",
      "organism_taxonomy_08genus",
      "organism_taxonomy_09species"
    ),
    names(hdr)
  )
  if (length(want_cols) == 0L) {
    return(invisible(NULL))
  }

  sop_tbl <- safe_fread(
    file = sop_library,
    file_type = "SOP library taxonomy coverage",
    na.strings = c("", "NA"),
    colClasses = "character",
    select = want_cols
  )

  counts <- if (
    "organism_taxonomy_09species" %in%
      names(sop_tbl) &&
      "organism_taxonomy_08genus" %in% names(sop_tbl)
  ) {
    .count_sop_pairs_by_rank(
      species_vec = sop_tbl$organism_taxonomy_09species,
      genus_vec = sop_tbl$organism_taxonomy_08genus
    )
  } else {
    .count_sop_pairs_by_rank(
      sop_org_names = sop_tbl$organism_name,
      ott_table = ott_lookup
    )
  }

  .summarize_sop_taxon_coverage(
    sample_taxa_df = biological_metadata,
    species_counts = counts$species,
    genus_counts = counts$genus,
    low_coverage_min = low_coverage_min,
    stage = "prepare_taxa"
  )
}
