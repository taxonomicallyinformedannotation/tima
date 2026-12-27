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

#' @title Hold out the benchmark structure-organism pairs
#'
#' @description Removes from the structure-organism pairs every pair that
#'     links the true structure of a benchmark feature to the species sampled
#'     as its biological origin. Weighting the benchmark with the remaining
#'     pairs keeps the answer out of the biological evidence: a true candidate
#'     can only be supported by occurrences in other taxa.
#'
#' @include safe_fread.R
#' @include export_output.R
#'
#' @param input [character] Path to the benchmark features file
#'     (`feature_id`, `inchikey_connectivity_layer`)
#' @param taxed [character] Path to the output of
#'     [benchmark_taxize_spectra()]
#' @param keys [character] Path to the structure-organism pairs
#' @param org_tax_ott [character] Path to the organism taxonomy
#' @param output [character] Path of the held-out pairs file
#'
#' @return Character string path to the held-out pairs file
#'
#' @family benchmarking
#' @keywords internal
benchmark_hold_out_pairs <- function(input, taxed, keys, org_tax_ott, output) {
  validate_file_existence(list(
    input = input,
    taxed = taxed,
    keys = keys,
    org_tax_ott = org_tax_ott
  ))
  read <- function(file, file_type) {
    safe_fread(
      file = file,
      file_type = file_type,
      na.strings = c("", "NA"),
      colClasses = "character"
    )
  }
  features <- read(input, "benchmark features")
  origins <- read(taxed, "benchmark taxa")
  sop <- read(keys, "structure-organism pairs")
  taxo <- read(org_tax_ott, "organism taxonomy")

  # A species holds out all its names; an organism without species only itself
  species_or_name <- function(species, name) {
    ifelse(species %in% c(NA, "notClassified"), name, species)
  }
  origin <- match(features$feature_id, origins$feature_id)
  held_out <- paste(
    features$inchikey_connectivity_layer,
    species_or_name(
      origins$sample_organism_09_species[origin],
      origins$sample_organism_name[origin]
    )
  )
  sop_species <- taxo$organism_taxonomy_09species[
    match(sop$organism_name, taxo$organism_name)
  ]
  pairs <- paste(
    stri_sub(str = sop$structure_inchikey, from = 1L, to = 14L),
    species_or_name(sop_species, sop$organism_name)
  )
  keep <- !pairs %in% held_out
  log_info(
    "Held out %d of %d structure-organism pairs",
    sum(!keep),
    length(keep)
  )

  export_output(x = sop[keep, ], file = output)
  output
}

#' @title Fingerprint spectra by their most intense peaks
#'
#' @description Summarizes each spectrum by the m/z (0.01) and relative
#'     intensity (1 %) of its most intense peaks. Two copies of the same
#'     acquisition share a fingerprint whatever their intensity scale or
#'     noise filtering; independent acquisitions of the same compound do not,
#'     because their relative intensities differ.
#'
#' @param peaks [list] Peak matrices (m/z, intensity)
#' @param n [integer] Number of most intense peaks used
#'
#' @return Character vector of fingerprints, one per spectrum
#'
#' @family benchmarking
#' @keywords internal
benchmark_fingerprint_spectra <- function(peaks, n = 5L) {
  vapply(
    peaks,
    function(spectrum) {
      top <- utils::head(order(-spectrum[, 2L], spectrum[, 1L]), n)
      base_peak <- spectrum[top[1L], 2L]
      top <- top[order(spectrum[top, 1L])]
      paste(
        round(spectrum[top, 1L], 2L),
        round(100 * spectrum[top, 2L] / base_peak),
        collapse = " "
      )
    },
    character(1L)
  )
}
