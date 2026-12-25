#' @title Prepare taxa
#'
#' @description This function prepares taxonomic information for features by
#'     matching organism names to Open Tree of Life taxonomy. Can attribute
#'     all features to a single organism or distribute them across multiple
#'     organisms based on relative intensities in samples.
#'
#' @details Depending on whether features are aligned between samples from
#'     various organisms, this function either:
#'     - Attributes all features to a single organism (if taxon specified), or
#'     - Attributes features to multiple organisms based on their relative
#'       intensities across samples (using metadata)
#'
#' @include coerce_utils.R
#' @include columns_utils.R
#' @include get_params.R
#' @include get_organism_taxonomy_ott.R
#' @include safe_fread.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include export_params.R
#' @include export_output.R
#' @include validations_params.R
#' @include prepare_taxa_helpers.R
#'
#' @param input [character] Path to features file with
#'     intensities
#' @param extension [logical] Whether column names contain file
#'     extensions
#' @param name_filename [character] Name of filename column in
#'     metadata
#' @param colname [character] Name of column with biological
#'     source info
#' @param metadata [character] Path to metadata file with
#'     organism info
#' @param org_tax_ott [character] Path to Open Tree of Life
#'     taxonomy file
#' @param output [character] Path for output file
#' @param taxon [character] Organism name to enforce for all
#'     features
#'     (e.g., "Homo sapiens"). If provided, overrides metadata-based assignment.
#' @param min_rel_intensity [numeric] Minimum relative intensity fraction
#'     (default 0.01) to retain an organism attribution in aligned samples.
#' @param sop_library [character] Optional path to merged SOP key library used
#'     to log species/genus SOP coverage diagnostics (default: `NULL`).
#'
#' @return Character string path to the prepared taxa file
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' github <- "https://raw.githubusercontent.com/"
#' repo <- "taxonomicallyinformedannotation/tima-example-files/main/"
#' dir <- paste0(github, repo)
#' org_tax_ott <- paste0(
#'   "data/interim/libraries/",
#'   "sop/merged/organisms/taxonomies/ott.tsv"
#' )
#' get_file(url = paste0(dir, org_tax_ott), export = org_tax_ott)
#' get_file(
#'   url = paste0(dir, "data/interim/features/example_features.tsv"),
#'   export = get_params(step = "prepare_taxa")$files$features$prepared
#' )
#' prepare_taxa(
#'   taxon = "Homo sapiens",
#'   org_tax_ott = org_tax_ott
#' )
#' unlink("data", recursive = TRUE)
#' }
prepare_taxa <- function(
  input = NULL,
  extension = NULL,
  name_filename = NULL,
  colname = NULL,
  metadata = NULL,
  org_tax_ott = NULL,
  output = NULL,
  taxon = NULL,
  min_rel_intensity = 0.01,
  sop_library = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_taxa",
    paths = list(
      input = c("files", "features", "prepared"),
      extension = c("names", "extension"),
      name_filename = c("names", "filename"),
      colname = c("names", "taxon"),
      metadata = c("files", "metadata", "raw"),
      org_tax_ott = c(
        "files",
        "libraries",
        "sop",
        "merged",
        "organisms",
        "taxonomies",
        "ott"
      ),
      output = c("files", "metadata", "prepared"),
      taxon = c("organisms", "taxon")
    )
  )
  ctx <- log_operation("prepare_taxa", taxon = taxon)

  export_and_return <- function(taxed_tbl) {
    log_complete(ctx, n_features = nrow(taxed_tbl))
    export_params(
      parameters = step_params,
      step = "prepare_taxa"
    )
    export_output(x = taxed_tbl, file = output)
    output
  }

  taxon <- .prepare_taxa_validate_inputs(
    input = input,
    org_tax_ott = org_tax_ott,
    output = output,
    extension = extension,
    taxon = taxon,
    metadata = metadata
  )

  inputs <- .prepare_taxa_read_inputs(
    input = input,
    metadata = metadata,
    colname = colname,
    taxon = taxon
  )
  if (!is.null(inputs$nd_early)) {
    return(export_and_return(inputs$nd_early))
  }
  feature_table_0 <- inputs$feature_table_0
  metadata_table <- inputs$metadata_table
  colname <- inputs$colname
  rm(inputs)

  want_cov <- !is.null(sop_library) &&
    is.character(sop_library) &&
    length(sop_library) == 1L &&
    !is.na(sop_library) &&
    nzchar(sop_library) &&
    file.exists(sop_library)
  ott_res <- .prepare_taxa_resolve_ott(
    metadata_table = metadata_table,
    colname = colname,
    org_tax_ott = org_tax_ott,
    return_ott_lookup = want_cov
  )
  if (isTRUE(want_cov)) {
    biological_metadata <- ott_res$biological_metadata
    .prepare_taxa_log_sop_coverage(
      biological_metadata = biological_metadata,
      ott_lookup = ott_res$ott_lookup,
      sop_library = sop_library
    )
    rm(ott_res)
  } else {
    biological_metadata <- ott_res
    rm(ott_res)
  }

  # Requested organisms unknown to OTT are kept, without ranks
  if (!is.null(taxon)) {
    requested <- unique(trimws(strsplit(taxon, "|", fixed = TRUE)[[1L]]))
    biological_metadata <- biological_metadata |>
      tidytable::filter(organism_name %in% requested)
    biological_metadata <- biological_metadata |>
      tidytable::bind_rows(tidytable::tidytable(
        organism_name = setdiff(requested, biological_metadata$organism_name)
      ))
  }

  if (
    is.null(taxon) &&
      !extension &&
      name_filename %in% names(metadata_table)
  ) {
    metadata_table[[name_filename]] <- .strip_spectra_extension(
      metadata_table[[name_filename]]
    )
  }
  collapse_cols <- c("sample_organism_name", names(.SAMPLE_FROM_OTT_COLS))
  expected_cols <- c(
    "feature_id",
    "organismOriginal",
    unname(.OTT_RANK_COL_MAP)
  )

  if (
    !is.null(taxon) &&
      "feature_id" %in% names(feature_table_0) &&
      nrow(feature_table_0) > 0L &&
      nrow(biological_metadata) > 0L &&
      all(
        setdiff(expected_cols, c("feature_id", "organismOriginal")) %in%
          names(biological_metadata)
      )
  ) {
    taxed_features_table <- .prepare_taxa_single_taxon_table(
      feature_table_0 = feature_table_0,
      biological_metadata = biological_metadata,
      collapse_cols = collapse_cols
    )
    return(export_and_return(taxed_features_table))
  }

  if (!is.null(taxon)) {
    metadata_table_joined <- tidytable::inner_join(
      x = feature_table_0 |> tidytable::mutate(join = "x"),
      y = biological_metadata |>
        tidytable::select(organismOriginal = organism_name) |>
        tidytable::mutate(join = "x")
    ) |>
      tidytable::select(-join)
  } else {
    metadata_table_joined <- .prepare_taxa_join_metadata(
      feature_table_0 = feature_table_0,
      metadata_table = metadata_table,
      name_filename = name_filename,
      colname = colname,
      min_rel_intensity = min_rel_intensity
    )
    if (!any(feature_table_0$sample %in% metadata_table[[name_filename]])) {
      log_warn(
        "No metadata rows matched features by sample name (samples: %s, ...; metadata: %s, ...); exporting ND taxonomy for all features. `names$extension` tells if samples keep their file extension",
        feature_table_0$sample[1L],
        metadata_table[[name_filename]][1L]
      )
      return(export_and_return(.prepare_taxa_make_nd_table(
        feature_table_0$feature_id
      )))
    }
  }
  rm(feature_table_0, metadata_table)

  avail_cols <- unique(c(
    names(metadata_table_joined),
    setdiff(names(biological_metadata), "organism_name")
  ))
  missing_select_cols <- setdiff(expected_cols, avail_cols)
  if (length(missing_select_cols) > 0L) {
    cli::cli_abort(
      c(
        "Failed to prepare taxa: missing expected columns after joining with OTT taxonomy",
        "x" = sprintf(
          "Missing columns: %s",
          paste(missing_select_cols, collapse = ", ")
        ),
        "i" = sprintf(
          "Available columns: %s",
          paste(avail_cols, collapse = ", ")
        ),
        "!" = "This may indicate: (1) empty organism list, (2) mismatched organism names, or (3) corrupted OTT file"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  taxed_features_table <- .prepare_taxa_collapse_unique(
    metadata_table_joined = metadata_table_joined,
    biological_metadata = biological_metadata,
    collapse_cols = collapse_cols
  )

  export_and_return(taxed_features_table)
}
