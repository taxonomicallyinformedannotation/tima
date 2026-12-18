#' @title Weight annotations
#'
#' @description This function weights annotations.
#'
#' @include clean_bio.R
#' @include clean_chemo.R
#' @include columns_utils.R
#' @include decorate_bio.R
#' @include decorate_chemo.R
#' @include get_default_paths.R
#' @include get_params.R
#' @include weight_bio.R
#' @include weight_chemo.R
#' @include logs_utils.R
#' @include safe_fread.R
#' @include extract_chemo_scores.R
#' @include score_combination.R
#' @include weight_annotations_io.R
#' @include weight_annotations_params.R
#' @include weight_annotations_utils.R
#'
#' @param params A `"tima_weight_params"` parameter object created by
#'   [weight_annotations_params()], a raw YAML parameter list as returned by
#'   `get_params(step = "weight_annotations")`, or `NULL` (default) to load
#'   active step defaults once via `get_params(step = "weight_annotations")`.
#' @param ... `r lifecycle::badge("deprecated")` Backward-compatible named
#'   legacy arguments (such as `library`, `annotations`, `weight_spectral`,
#'   `score_biological_species`, `ms1_only`, etc.). Supplying legacy arguments
#'   emits a deprecation warning; construct a parameter object with
#'   [weight_annotations_params()] and pass it to `params` instead.
#'
#' @return The path to the weighted annotations
#'
#' @family annotation
#' @concept EDAM:operation_3803 Natural product identification
#' @concept EDAM:operation_3460 Taxonomic classification
#'
#' @export
#'
#' @seealso weight_annotations_params annotate_masses weight_bio weight_chemo
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' github <- "https://raw.githubusercontent.com/"
#' repo <- "taxonomicallyinformedannotation/tima-example-files/main/"
#' dir <- paste0(github, repo)
#' library <- get_params(
#'   step = "weight_annotations"
#' )$files$libraries$sop$merged$keys |>
#'   gsub(
#'     pattern = ".gz",
#'     replacement = "",
#'     fixed = TRUE
#'   )
#' org_tax_ott <- paste0(
#'   "data/interim/libraries/",
#'   "sop/merged/organisms/taxonomies/ott.tsv"
#' )
#' str_stereo <- paste0(
#'   "data/interim/libraries/",
#'   "sop/merged/structures/stereo.tsv"
#' )
#' annotations <- paste0(
#'   "data/interim/annotations/",
#'   "example_annotationsFiltered.tsv"
#' )
#' canopus <- paste0(
#'   "data/interim/annotations/",
#'   "example_canopusPrepared.tsv"
#' )
#' formula <- paste0(
#'   "data/interim/annotations/",
#'   "example_formulaPrepared.tsv"
#' )
#' components <- paste0(
#'   "data/interim/features/",
#'   "example_componentsPrepared.tsv"
#' )
#' edges <- paste0(
#'   "data/interim/features/",
#'   "example_edges.tsv"
#' )
#' taxa <- paste0(
#'   "data/interim/taxa/",
#'   "example_taxed.tsv"
#' )
#' get_file(url = paste0(dir, library), export = library)
#' get_file(url = paste0(dir, org_tax_ott), export = org_tax_ott)
#' get_file(url = paste0(dir, str_stereo), export = str_stereo)
#' get_file(url = paste0(dir, annotations), export = annotations)
#' get_file(url = paste0(dir, canopus), export = canopus)
#' get_file(url = paste0(dir, formula), export = formula)
#' get_file(url = paste0(dir, components), export = components)
#' get_file(url = paste0(dir, edges), export = edges)
#' get_file(url = paste0(dir, taxa), export = taxa)
#' params <- weight_annotations_params(
#'   files = list(
#'     library = library,
#'     org_tax_ott = org_tax_ott,
#'     str_stereo = str_stereo,
#'     annotations = annotations,
#'     canopus = canopus,
#'     formula = formula,
#'     components = components,
#'     edges = edges,
#'     taxa = taxa
#'   )
#' )
#' weight_annotations(params = params)
#' unlink("data", recursive = TRUE)
#' }
weight_annotations <- function(params = NULL, ...) {
  params <- .resolve_weight_annotations_call_params(
    params,
    list(...),
    user_env = parent.frame()
  )

  files <- params$files
  weights <- params$weights
  bio_scores <- params$bio_scores
  candidates <- params$candidates
  thresholds <- params$thresholds
  options <- params$options

  validate_weight_annotations_inputs(
    library = files$library,
    components = files$components,
    edges = files$edges,
    taxa = files$taxa,
    annotations = files$annotations,
    str_stereo = files$str_stereo,
    org_tax_ott = files$org_tax_ott,
    canopus = files$canopus,
    formula = files$formula,
    minimal_ms1_condition = thresholds$minimal_ms1_condition,
    weight_spectral = weights$spectral,
    weight_chemical = weights$chemical,
    weight_biological = weights$biological,
    minimal_consistency = thresholds$minimal_consistency,
    minimal_ms1_bio = thresholds$minimal_ms1_bio,
    minimal_ms1_chemo = thresholds$minimal_ms1_chemo,
    ms1_only = options$ms1_only,
    compounds_names = options$compounds_names,
    high_evidence = options$high_evidence,
    remove_ties = options$remove_ties,
    summarize = options$summarize,
    force = options$force,
    candidates_neighbors = candidates$neighbors,
    candidates_final = candidates$final
  )

  log_info("Starting annotation weighting and scoring")
  log_debug(
    "Weights - Spectral: %s, Chemical: %s, Biological: %s",
    weights$spectral,
    weights$chemical,
    weights$biological
  )
  log_debug(
    "Candidates - Neighbors: %d, Final: %d, Best percentile: %s",
    candidates$neighbors,
    candidates$final,
    candidates$best_percentile
  )
  log_debug(
    "MS1-only mode: %s, High evidence: %s",
    options$ms1_only,
    options$high_evidence
  )

  ctx <- log_operation(
    "weight_annotations",
    n_candidates_neighbors = candidates$neighbors,
    n_candidates_final = candidates$final
  )

  log_debug("Loading input data tables")
  inputs <- .weight_annotations_load_and_merge(params = params)
  components_table <- inputs$components_table
  edges_table <- inputs$edges_table
  features_table <- inputs$features_table
  annotation_table <- inputs$annotation_table
  rm(inputs)

  log_debug("Adding taxonomic metadata and computing biological scores")
  annotation_table_taxed <- .weight_annotations_attach_taxa(
    annotation_table = annotation_table,
    taxa = files$taxa
  )
  rm(annotation_table)

  needed_structures <- unique(
    annotation_table_taxed$candidate_structure_inchikey_connectivity_layer
  )
  structure_organism_pairs_table <- load_structure_organism_pairs(
    files$library,
    files$str_stereo,
    files$org_tax_ott,
    needed_structures = needed_structures
  )
  rm(needed_structures)
  log_debug(
    "Loaded %d structure-organism pairs",
    nrow(structure_organism_pairs_table)
  )

  wa_state <- new.env(parent = emptyenv())
  wa_state$annot_table_wei_bio <- weight_bio(
    annotation_table_taxed = annotation_table_taxed,
    structure_organism_pairs_table = structure_organism_pairs_table,
    weight_spectral = weights$spectral,
    weight_biological = weights$biological,
    score_biological_domain = bio_scores$domain,
    score_biological_kingdom = bio_scores$kingdom,
    score_biological_phylum = bio_scores$phylum,
    score_biological_class = bio_scores$class,
    score_biological_order = bio_scores$order,
    score_biological_family = bio_scores$family,
    score_biological_tribe = bio_scores$tribe,
    score_biological_genus = bio_scores$genus,
    score_biological_species = bio_scores$species,
    score_biological_variety = bio_scores$variety,
    score_biological_biota = bio_scores$biota,
    score_biological_infraorder = bio_scores$infraorder,
    score_biological_subfamily = bio_scores$subfamily,
    score_biological_subtribe = bio_scores$subtribe,
    score_biological_subgenus = bio_scores$subgenus,
    score_biological_subspecies = bio_scores$subspecies,
    spectral_fusion = options$spectral_fusion,
    use_zodiac = options$use_zodiac
  )
  rm(annotation_table_taxed)
  log_debug(
    "Biological scoring complete: %d candidates",
    nrow(wa_state$annot_table_wei_bio)
  )
  wa_state$edges_table <- edges_table
  rm(edges_table)

  results_list <- .weight_annotations_score_chemo_and_clean(
    wa_state = wa_state,
    components_table = components_table,
    features_table = features_table,
    structure_organism_pairs_table = structure_organism_pairs_table,
    params = params
  )
  rm(
    wa_state,
    structure_organism_pairs_table,
    components_table,
    features_table
  )

  log_complete(ctx, n_annotations = nrow(results_list$taxa))
  log_debug("Exporting results to disk")

  output_paths <- export_results(results_list, files$output, files$pattern)
  rm(results_list)

  log_info("Results exported: %s", basename(output_paths["full"]))
  output_paths
}

.weight_annotations_load_and_merge <- function(params) {
  files <- params$files
  components_table <- safe_fread(
    file = files$components,
    file_type = "components table",
    na.strings = c("", "NA"),
    colClasses = "character"
  ) |>
    tidytable::select(tidyselect::any_of(c("feature_id", "component_id"))) |>
    .drop_empty_feature_ids()

  edges_table <- load_edges_table(files$edges, params$candidates$neighbors)
  canopus_table <- safe_fread(
    file = files$canopus,
    file_type = "CANOPUS classifications",
    na.strings = c("", "NA"),
    colClasses = "character"
  ) |>
    .drop_empty_feature_ids()
  formula_table <- safe_fread(
    file = files$formula,
    file_type = "molecular formulas",
    na.strings = c("", "NA"),
    colClasses = "character"
  ) |>
    .drop_empty_feature_ids()

  annotation_table <- load_annotation_tables(
    files$annotations,
    params$options$ms1_only
  )
  log_annotation_stats(annotation_table)

  feat_cols <- intersect(c("feature_id", "rt", "mz"), names(annotation_table))
  features_table <- .fast_distinct_with_key_guard(
    tidytable::as_tidytable(as.list(annotation_table)[feat_cols]),
    "feature_id"
  )
  log_debug("Extracted %d unique features", nrow(features_table))
  log_debug("Merging annotation sources (spectra, SIRIUS, CANOPUS, formula)")

  annotation_table <- rearrange_annotations(
    annotation_table,
    formula_table,
    canopus_table,
    edges_table,
    consume_input = TRUE
  )
  annotation_table <- select_weight_annotations_working_columns(
    annotation_table
  )
  log_debug("Merged annotation table: %d rows", nrow(annotation_table))

  list(
    components_table = components_table,
    edges_table = edges_table,
    features_table = features_table,
    annotation_table = annotation_table
  )
}

.weight_annotations_attach_taxa <- function(annotation_table, taxa) {
  taxa_table <- safe_fread(
    file = taxa,
    file_type = "features taxed",
    na.strings = c("", "NA"),
    colClasses = "character"
  ) |>
    .drop_empty_feature_ids()
  taxa_new_cols <- setdiff(names(taxa_table), names(annotation_table))
  if (
    "feature_id" %in%
      names(taxa_table) &&
      "feature_id" %in% names(annotation_table) &&
      !anyDuplicated(taxa_table$feature_id)
  ) {
    annotation_table_taxed <- annotation_table
    m_tax <- .fast_match(
      annotation_table_taxed$feature_id,
      taxa_table$feature_id
    )
    data.table::set(
      annotation_table_taxed,
      j = taxa_new_cols,
      value = lapply(as.list(taxa_table)[taxa_new_cols], `[`, m_tax)
    )
  } else {
    annotation_table_taxed <- annotation_table |>
      tidytable::left_join(y = taxa_table, by = "feature_id")
  }
  select_weight_annotations_working_columns(annotation_table_taxed)
}

.weight_annotations_prepare_for_clean <- function(wa_state, params) {
  weights <- params$weights
  bio_scores <- params$bio_scores
  chemo_scores <- params$chemo_scores

  annot_table_wei_bio <- wa_state$annot_table_wei_bio
  edges_table <- wa_state$edges_table
  wa_state$annot_table_wei_bio <- NULL
  wa_state$edges_table <- NULL

  bio_dec_cols <- intersect(
    c(
      "score_biological",
      "candidate_structure_inchikey_connectivity_layer"
    ),
    names(annot_table_wei_bio)
  )
  decorate_bio(
    annot_table_wei_bio = tidytable::as_tidytable(
      as.list(annot_table_wei_bio)[bio_dec_cols]
    ),
    score_biological_kingdom = bio_scores$kingdom,
    score_biological_phylum = bio_scores$phylum,
    score_biological_class = bio_scores$class,
    score_biological_order = bio_scores$order,
    score_biological_family = bio_scores$family,
    score_biological_tribe = bio_scores$tribe,
    score_biological_genus = bio_scores$genus,
    score_biological_species = bio_scores$species,
    score_biological_variety = bio_scores$variety,
    score_biological_biota = bio_scores$biota,
    score_biological_domain = bio_scores$domain,
    score_biological_infraorder = bio_scores$infraorder,
    score_biological_subfamily = bio_scores$subfamily,
    score_biological_subtribe = bio_scores$subtribe,
    score_biological_subgenus = bio_scores$subgenus,
    score_biological_subspecies = bio_scores$subspecies
  )

  annot_table_wei_bio_clean <- annot_table_wei_bio |>
    clean_bio(
      edges_table = edges_table,
      minimal_consistency = params$thresholds$minimal_consistency
    )
  annot_table_wei_bio_kept <- select_clean_chemo_working_columns(
    annot_table_wei_bio
  )
  rm(annot_table_wei_bio, edges_table)
  log_debug(
    "Biological cleaning complete: %d candidates",
    nrow(annot_table_wei_bio_clean)
  )

  annot_table_bio_narrow <- extract_bio_scores(annot_table_wei_bio_clean)
  log_debug(
    "Narrowed biological scores: %d rows (removed metadata columns)",
    nrow(annot_table_bio_narrow)
  )

  log_debug("Computing chemical taxonomy scores")
  annot_table_wei_chemo <- annot_table_wei_bio_clean |>
    weight_chemo(
      weight_spectral = weights$spectral,
      weight_biological = weights$biological,
      weight_chemical = weights$chemical,
      score_chemical_cla_kingdom = chemo_scores$cla_kingdom,
      score_chemical_cla_superclass = chemo_scores$cla_superclass,
      score_chemical_cla_class = chemo_scores$cla_class,
      score_chemical_cla_parent = chemo_scores$cla_parent,
      score_chemical_npc_pathway = chemo_scores$npc_pathway,
      score_chemical_npc_superclass = chemo_scores$npc_superclass,
      score_chemical_npc_class = chemo_scores$npc_class
    )
  rm(annot_table_wei_bio_clean)
  log_debug(
    "Chemical scoring complete: %d candidates",
    nrow(annot_table_wei_chemo)
  )

  annot_table_chemo_narrow <- extract_chemo_scores(annot_table_wei_chemo)
  log_debug(
    "Narrowed chemical scores: %d rows (removed metadata columns)",
    nrow(annot_table_chemo_narrow)
  )

  annot_table_scores_combined <- combine_weighted_scores(
    score_bio_table = annot_table_bio_narrow,
    score_chemo_table = annot_table_chemo_narrow,
    weight_biological = weights$biological,
    weight_chemical = weights$chemical,
    weight_spectral = weights$spectral
  )
  rm(annot_table_bio_narrow, annot_table_chemo_narrow)
  log_debug(
    "Combined weighted scores: %d rows (tiny join prevents cartesian product)",
    nrow(annot_table_scores_combined)
  )

  chemo_dec_cols <- intersect(
    c(
      "score_chemical",
      "candidate_structure_inchikey_connectivity_layer",
      "feature_pred_tax_cla_01kin_val",
      "feature_pred_tax_cla_02sup_val",
      "feature_pred_tax_cla_03cla_val",
      "feature_pred_tax_cla_04dirpar_val",
      "feature_pred_tax_npc_01pat_val",
      "feature_pred_tax_npc_02sup_val",
      "feature_pred_tax_npc_03cla_val"
    ),
    names(annot_table_wei_chemo)
  )
  decorate_chemo(
    annot_table_wei_chemo = tidytable::as_tidytable(
      as.list(annot_table_wei_chemo)[chemo_dec_cols]
    ),
    score_chemical_cla_kingdom = chemo_scores$cla_kingdom,
    score_chemical_cla_superclass = chemo_scores$cla_superclass,
    score_chemical_cla_class = chemo_scores$cla_class,
    score_chemical_cla_parent = chemo_scores$cla_parent,
    score_chemical_npc_pathway = chemo_scores$npc_pathway,
    score_chemical_npc_superclass = chemo_scores$npc_superclass,
    score_chemical_npc_class = chemo_scores$npc_class
  )

  log_debug("Finalizing results (filtering, ranking, deduplication)")
  annot_table_for_clean <- expand_combined_scores_for_filtering(
    combined_scores = annot_table_scores_combined,
    wide_bio_table = select_clean_chemo_working_columns(
      annot_table_wei_bio_kept
    ),
    wide_chemo_table = select_clean_chemo_working_columns(
      annot_table_wei_chemo
    )
  )
  rm(
    annot_table_wei_bio_kept,
    annot_table_wei_chemo,
    annot_table_scores_combined
  )
  log_debug(
    "Expanded combined scores with metadata: %d rows",
    nrow(annot_table_for_clean)
  )
  annot_table_for_clean
}

.weight_annotations_score_chemo_and_clean <- function(
  wa_state,
  components_table,
  features_table,
  structure_organism_pairs_table,
  params
) {
  xrefs_file <- params$files$xrefs_file
  xrefs_table <- if (!is.null(xrefs_file) && file.exists(xrefs_file)) {
    safe_fread(
      file = xrefs_file,
      file_type = "compound xrefs",
      na.strings = c("", "NA"),
      colClasses = "character"
    )
  } else {
    NULL
  }

  chemo_scores <- params$chemo_scores
  candidates <- params$candidates
  thresholds <- params$thresholds
  options <- params$options

  clean_chemo(
    annot_table_wei_chemo = .weight_annotations_prepare_for_clean(
      wa_state = wa_state,
      params = params
    ),
    components_table = components_table,
    features_table = features_table,
    structure_organism_pairs_table = structure_organism_pairs_table,
    candidates_final = candidates$final,
    best_percentile = candidates$best_percentile,
    minimal_ms1_bio = thresholds$minimal_ms1_bio,
    minimal_ms1_chemo = thresholds$minimal_ms1_chemo,
    minimal_ms1_condition = thresholds$minimal_ms1_condition,
    compounds_names = options$compounds_names,
    high_evidence = options$high_evidence,
    remove_ties = options$remove_ties,
    summarize = options$summarize,
    score_chemical_cla_kingdom = chemo_scores$cla_kingdom,
    score_chemical_cla_superclass = chemo_scores$cla_superclass,
    score_chemical_cla_class = chemo_scores$cla_class,
    score_chemical_cla_parent = chemo_scores$cla_parent,
    score_chemical_npc_pathway = chemo_scores$npc_pathway,
    score_chemical_npc_superclass = chemo_scores$npc_superclass,
    score_chemical_npc_class = chemo_scores$npc_class,
    max_per_score = 7L,
    xrefs_table = xrefs_table
  )
}
