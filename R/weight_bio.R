#' Combine spectral library similarity and SIRIUS scores
#' @noRd
corroborate_spectral_scores <- function(
  s_sim,
  s_sir,
  method = c("mean", "corroborated", "noisy_or")
) {
  method <- match.arg(method)
  n <- max(length(s_sim), length(s_sir))
  if (n == 0L) {
    return(numeric(0L))
  }
  s1 <- rep_len(as.double(s_sim), n)
  s2 <- rep_len(as.double(s_sir), n)
  has1 <- !is.na(s1)
  has2 <- !is.na(s2)
  out <- rep(NA_real_, n)
  only1 <- which(has1 & !has2)
  if (length(only1) > 0L) {
    out[only1] <- s1[only1]
  }
  only2 <- which(!has1 & has2)
  if (length(only2) > 0L) {
    out[only2] <- s2[only2]
  }
  both <- which(has1 & has2)
  if (length(both) > 0L) {
    a <- s1[both]
    b <- s2[both]
    out[both] <- switch(
      method,
      mean = (a + b) / 2,
      corroborated = {
        hi <- pmax(a, b)
        lo <- pmin(a, b)
        hi + 0.5 * lo * pmax(0, 1 - hi)
      },
      noisy_or = {
        a_c <- pmin(pmax(a, 0), 1)
        b_c <- pmin(pmax(b, 0), 1)
        1 - (1 - a_c) * (1 - b_c)
      }
    )
  }
  out
}

#' @title Weight annotations by biological source
#'
#' @description Weights MS annotations according to their biological source by
#'     comparing the taxonomic hierarchy of candidate structures' reported
#'     organisms with the sample's organism taxonomy. Higher taxonomic
#'     similarity results in higher biological scores.
#'
#'     **Special case: Biota domain** - Candidates from the "Biota" domain
#'     (organism_taxonomy_01domain == "Biota") represent core metabolism shared
#'     across all life forms. They receive `score_biological_biota` whenever
#'     the sample organism is known; without sample taxonomy no candidate,
#'     Biota included, receives a biological score.
#'
#'     Internal helper for weight_annotations().
#'
#' @details The weights are automatically normalized by dividing by their sum,
#'     so they do NOT need to sum to 1. For example, weights of (1, 1) produce
#'     the same result as (0.5, 0.5).
#'
#' @include transform_score_sirius_csi.R
#' @include validations_utils.R
#' @include weights_utils.R
#' @include logs_utils.R
#' @include columns_utils.R
#' @include predicates_utils.R
#' @include validations_params.R
#' @include weight_bio_helpers.R
#'
#' @param annotation_table_taxed [data.frame] Data frame with initial
#'     annotations and sample taxonomy
#' @param structure_organism_pairs_table [data.frame] Data frame with
#'     structure-organism pairs and taxonomies
#' @param weight_spectral [numeric] Weight for spectral similarity score (any
#'     positive number)
#' @param weight_biological [numeric] Weight for biological source score (any
#'     positive number)
#' @param score_biological_domain [numeric] Score for domain-level taxonomic
#'     match (0-1)
#' @param score_biological_kingdom [numeric] Score for kingdom-level match (0-1)
#' @param score_biological_phylum [numeric] Score for phylum-level match (0-1)
#' @param score_biological_class [numeric] Score for class-level match (0-1)
#' @param score_biological_order [numeric] Score for order-level match (0-1)
#' @param score_biological_family [numeric] Score for family-level match (0-1)
#' @param score_biological_tribe [numeric] Score for tribe-level match (0-1)
#' @param score_biological_genus [numeric] Score for genus-level match (0-1)
#' @param score_biological_species [numeric] Score for species-level match (0-1)
#' @param score_biological_variety [numeric] Score for variety-level match (0-1,
#'     highest)
#' @param score_biological_biota [numeric] Score for Biota-level match (0-1,
#'     special)
#' @param score_biological_infraorder [numeric] Optional score for
#'     infraorder-level match (0-1)
#' @param score_biological_subfamily [numeric] Optional score for
#'     subfamily-level match (0-1)
#' @param score_biological_subtribe [numeric] Optional score for
#'     subtribe-level match (0-1)
#' @param score_biological_subgenus [numeric] Optional score for
#'     subgenus-level match (0-1)
#' @param score_biological_subspecies [numeric] Optional score for
#'     subspecies-level match (0-1)
#' @param spectral_fusion [character] Method to combine library MS2 similarity
#'     and SIRIUS scores when both are present: `"mean"` (default),
#'     `"corroborated"` (synergistic monotone fusion), or `"noisy_or"`.
#' @param use_zodiac [logical] If `TRUE` and `candidate_score_sirius_zodiac`
#'     is present, modulates transformed SIRIUS CSI scores by Zodiac confidence.
#'
#' @return Data frame with biologically weighted annotations including
#'     biological
#'     scores and combined weighted scores
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Internal use only - called by weight_annotations()
#' weighted <- weight_bio(
#'   annotation_table_taxed = annotations,
#'   structure_organism_pairs_table = sop_table,
#'   weight_spectral = 1, # Will be normalized to 0.5
#'   weight_biological = 1, # Will be normalized to 0.5
#'   score_biological_domain = 0.01,
#'   score_biological_kingdom = 0.02,
#'   score_biological_phylum = 0.05,
#'   score_biological_class = 0.1,
#'   score_biological_order = 0.2,
#'   score_biological_family = 0.3,
#'   score_biological_tribe = 0.5,
#'   score_biological_genus = 0.7,
#'   score_biological_species = 0.9,
#'   score_biological_variety = 1.0,
#'   score_biological_biota = 1.0
#' )
#' }
weight_bio <- function(
  annotation_table_taxed,
  structure_organism_pairs_table,
  weight_spectral,
  weight_biological,
  score_biological_domain,
  score_biological_kingdom,
  score_biological_phylum,
  score_biological_class,
  score_biological_order,
  score_biological_family,
  score_biological_tribe,
  score_biological_genus,
  score_biological_species,
  score_biological_variety,
  score_biological_biota,
  score_biological_infraorder = NULL,
  score_biological_subfamily = NULL,
  score_biological_subtribe = NULL,
  score_biological_subgenus = NULL,
  score_biological_subspecies = NULL,
  spectral_fusion = c("mean", "corroborated", "noisy_or"),
  use_zodiac = FALSE
) {
  spectral_fusion <- match.arg(spectral_fusion)
  ctx <- log_operation(
    "weight_bio",
    n_annotations = nrow(annotation_table_taxed),
    n_sop = nrow(structure_organism_pairs_table)
  )
  validate_dataframe(
    annotation_table_taxed,
    param_name = "annotation_table_taxed"
  )
  validate_dataframe(
    structure_organism_pairs_table,
    param_name = "structure_organism_pairs_table"
  )

  validate_weights(
    c(
      weight_spectral,
      weight_biological
    )
  )

  .validate_score_ranges(list(
    score_biological_domain = score_biological_domain,
    score_biological_kingdom = score_biological_kingdom,
    score_biological_phylum = score_biological_phylum,
    score_biological_class = score_biological_class,
    score_biological_order = score_biological_order,
    score_biological_family = score_biological_family,
    score_biological_tribe = score_biological_tribe,
    score_biological_genus = score_biological_genus,
    score_biological_species = score_biological_species,
    score_biological_variety = score_biological_variety,
    score_biological_biota = score_biological_biota
  ))

  annotation_table_taxed <- select_weight_annotations_working_columns(
    annotation_table_taxed
  )
  structure_organism_pairs_table <- select_structure_organism_pair_columns(
    structure_organism_pairs_table
  )

  n_annotations <- nrow(annotation_table_taxed)
  if (n_annotations == 0L) {
    log_warn(
      "Empty annotation table provided, skipping biological weighting"
    )
    return(annotation_table_taxed)
  }

  .validate_score_ranges(
    list(
      score_biological_infraorder = score_biological_infraorder,
      score_biological_subfamily = score_biological_subfamily,
      score_biological_subtribe = score_biological_subtribe,
      score_biological_subgenus = score_biological_subgenus,
      score_biological_subspecies = score_biological_subspecies
    ),
    allow_null = TRUE
  )

  log_info("Weighting %d annotations by biological source", n_annotations)
  log_debug(
    "Weights - Spectral: %.2f, Biological: %.2f",
    weight_spectral,
    weight_biological
  )

  active_subranks <- .weight_bio_active_subranks(
    structure_organism_pairs_table = structure_organism_pairs_table,
    annotation_table_taxed = annotation_table_taxed,
    subrank_scores = list(
      infraorder = score_biological_infraorder,
      subfamily = score_biological_subfamily,
      subtribe = score_biological_subtribe,
      subgenus = score_biological_subgenus,
      subspecies = score_biological_subspecies
    )
  )

  prep <- .weight_bio_prepare_taxonomy(
    annotation_table_taxed = annotation_table_taxed,
    structure_organism_pairs_table = structure_organism_pairs_table,
    active_subranks = active_subranks
  )
  rm(structure_organism_pairs_table)

  annot_table_wei_bio_init <- .weight_bio_score_ranks(
    df2 = prep$df2,
    rank_scores = list(
      domain = score_biological_domain,
      kingdom = score_biological_kingdom,
      phylum = score_biological_phylum,
      class = score_biological_class,
      order = score_biological_order,
      family = score_biological_family,
      tribe = score_biological_tribe,
      genus = score_biological_genus,
      species = score_biological_species,
      variety = score_biological_variety,
      biota = score_biological_biota
    ),
    active_subranks = active_subranks
  )
  df1 <- prep$df1
  single_so_fast <- prep$single_so_fast
  rm(prep)

  annot_table_wei_bio <- .weight_bio_attach_scores(
    annotation_table_taxed = annotation_table_taxed,
    annot_table_wei_bio_init = annot_table_wei_bio_init,
    df1 = df1,
    single_so_fast = single_so_fast
  )
  rm(annotation_table_taxed, annot_table_wei_bio_init, df1)

  annot_table_wei_bio <- .weight_bio_combine_spectral(
    annot_table_wei_bio = annot_table_wei_bio,
    weight_biological = weight_biological,
    weight_spectral = weight_spectral,
    spectral_fusion = spectral_fusion,
    use_zodiac = use_zodiac
  )

  log_complete(ctx, n_weighted = nrow(annot_table_wei_bio))

  annot_table_wei_bio
}
