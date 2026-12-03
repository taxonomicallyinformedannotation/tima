#' @title Add taxonomy to benchmark spectra
#'
#' @description Adds taxonomic information to benchmark features by linking
#'     them to structure-organism pairs and organism taxonomy data. For
#'     features with multiple organism associations, one is randomly selected.
#'
#' @details Benchmark data often lacks clean taxonomic assignments. This
#'     function performs a controlled joining process with random sampling
#'     for ambiguous cases.
#'
#' @include columns_utils.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include safe_fread.R
#' @include export_output.R
#' @include validations_params.R
#'
#' @param input Path to the initial features file
#' @param keys Path to the structure-organism pair (SOP) keys file
#' @param org_tax_ott Path to the organism taxonomy (OTT) file
#' @param output Path for the taxed benchmark output file
#'
#' @return Path to the taxed benchmark file
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Add taxonomy to benchmark data
#' taxed_file <- benchmark_taxize_spectra(
#'   input = "data/benchmark/features.tsv",
#'   keys = "data/sop/keys.tsv",
#'   org_tax_ott = "data/taxonomy/org_tax_ott.tsv",
#'   output = "data/benchmark/features_taxed.tsv"
#' )
#' }
benchmark_taxize_spectra <- function(input, keys, org_tax_ott, output) {
  validate_file_existence(list(
    input = input,
    keys = keys,
    org_tax_ott = org_tax_ott
  ))

  log_info("Loading benchmark features from: %s", input)
  features <- safe_fread(
    file = input,
    file_type = "benchmark features",
    na.strings = c("", "NA"),
    colClasses = "character"
  )

  log_debug("Loading structure-organism pairs from: %s", keys)
  sop <- safe_fread(
    file = keys,
    file_type = "structure-organism pairs",
    na.strings = c("", "NA"),
    colClasses = "character"
  ) |>
    tidytable::mutate(
      # Extract 2D InChIKey (connectivity layer)
      inchikey_connectivity_layer = stri_sub(
        str = structure_inchikey,
        from = 1L,
        to = 14L
      )
    )

  log_debug("Loading organism taxonomy from: %s", org_tax_ott)
  taxo <- safe_fread(
    file = org_tax_ott,
    file_type = "organism taxonomy",
    na.strings = c("", "NA"),
    colClasses = "character"
  )

  # Join features with organism names from SOP
  features_with_organisms <- features |>
    tidytable::left_join(
      y = sop |>
        tidytable::distinct(organism_name, inchikey_connectivity_layer)
    )

  log_debug("Sampling features with multiple organism associations")
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_seed <- if (had_seed) {
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  } else {
    NULL
  }
  on.exit(
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    },
    add = TRUE
  )
  set.seed(42L) # Reproducible sampling

  # For features with organism data: randomly select one per feature
  # For features without organism data: keep as-is
  features_sampled <- features_with_organisms |>
    tidytable::filter(!is.na(organism_name)) |>
    tidytable::slice_sample(n = 1L, .by = feature_id) |>
    tidytable::bind_rows(
      features_with_organisms |>
        tidytable::filter(is.na(organism_name))
    )

  log_debug("Adding full taxonomic hierarchy")
  taxo <- .ensure_ott_subrank_cols(taxo)
  features_taxed <- features_sampled |>
    tidytable::left_join(
      y = taxo |>
        tidytable::distinct(organism_name, .keep_all = TRUE)
    ) |>
    tidytable::select(
      feature_id,
      sample_organism_name = organism_name,
      tidyselect::all_of(.SAMPLE_FROM_OTT_COLS)
    )

  log_info(
    "Added taxonomy to %d benchmark features",
    nrow(features_taxed)
  )

  export_output(x = features_taxed, file = output)
  output
}
