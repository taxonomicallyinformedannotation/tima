#' @title Annotate masses
#'
#' @description Mass-based MS1 annotation:
#'
#'     1. **Pairs in RT windows.** Group co-eluting features within
#'        `tolerance_rt` and orient every pair from the higher `m/z` peak
#'        (`feature_source`) to the lower `m/z` peak (`feature_target`) so mass
#'        differences (`delta_mz >= 0`) have a fixed direction.
#'
#'     2. **Adduct, cluster, and neutral-loss edges.** Match `delta_mz` against
#'        mode-specific adduct differences, solvent/salt clusters, and in-source
#'        neutral losses. Because pairs are oriented from heavier to lighter
#'        ions, a `-18.01 Da` difference below an `[M+H]+` parent attributes
#'        `[M-H2O+H]+` to the lighter product ion, whereas solvent clusters
#'        (`[M+H2O+H]+`) are only tested when enabled in `clusters_list`.
#'
#'     3. **Intensity co-variance edges.** Pairs Detected together across `>= 3`
#'        samples are tested for positive Pearson correlation (BH-adjusted
#'        `p < correlation_p_threshold`), reinforcing adduct support.
#'
#'     4. **Node hypotheses & library matching.** Combine graph-supported
#'        adducts, upstream pre-assigned adducts, and the baseline ion
#'        (`[M+H]+` or `[M-H]-`), then match implied neutral masses `M` against
#'        the structure library within `max(tolerance_ppm, tolerance_dalton)`.
#'
#'     5. **Formula & network consistency.** Drop neutral-loss structure matches
#'        whose molecular formula lacks the lost atoms (e.g. `[M-H3N+H]+` on a
#'        nitrogen-free structure), prune unsupported adduct hypotheses when a
#'        graph-supported alternative exists, and keep unmatched adduct
#'        hypotheses for downstream inspection.
#'
#' @include adducts_utils.R
#' @include adduct_universe.R
#' @include annotate_masses_covariance.R
#' @include calculate_mass_of_m.R
#' @include coerce_utils.R
#' @include decorate_masses.R
#' @include get_params.R
#' @include harmonize_adducts.R
#' @include mass_evidence.R
#' @include round_reals.R
#' @include safe_fread.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include adduct_universe_formula.R
#' @include adduct_universe_matching.R
#' @include annotate_masses_consistency.R
#' @include annotate_masses_coverage.R
#' @include annotate_masses_enforcement.R
#' @include annotate_masses_features.R
#' @include annotate_masses_hypothesis.R
#' @include annotate_masses_ions.R
#' @include annotate_masses_edges.R
#' @include annotate_masses_modifiers.R
#' @include annotate_masses_library.R
#' @include select_annotations_columns.R
#' @include export_params.R
#' @include export_output.R
#' @include sanitize_data.R
#' @include validations_params.R
#'
#' @param features Table containing your previous annotation to complement
#' @param output_annotations Output for mass based structural annotations
#' @param output_edges Output for mass based edges
#' @param name_source Name of the source features column
#' @param name_target Name of the target features column
#' @param library Library containing the keys
#' @param str_stereo File containing structures stereo
#' @param str_met File containing structures metadata
#' @param str_nam Optional file containing structures names
#' @param str_tax_cla File containing Classyfire taxonomy
#' @param str_tax_npc File containing NPClassifier taxonomy
#' @param adducts_list List of adducts to be used
#' @param clusters_list List of clusters to be used
#' @param solvents_list List of solvents to be used
#' @param neutral_losses_list List of neutral losses to be used
#' @param ms_mode Ionization mode. Must be 'pos' or 'neg'
#' @param tolerance_ppm Relative mass tolerance (ppm) to perform annotation,
#'   applied to the neutral mass and not to the m/z of the ion. Should be
#'   <= 20 ppm. A match within either `tolerance_ppm` or
#'   `tolerance_dalton` is accepted, so the effective window is the larger of
#'   the two.
#' @param tolerance_dalton Absolute mass tolerance (Da) to perform annotation.
#'   Acts as a floor for low masses: the default (0.0025 Da) equals 10 ppm at
#'   m/z 250, so it only widens the window below that.
#' @param tolerance_rt Tolerance to group adducts. Should be <= 0.05 minutes
#' @param correlation_p_threshold False discovery rate threshold for the
#'   Pearson correlation of feature intensities across samples (needs >= 3
#'   samples where both features are detected). P-values of all pairs tested
#'   are Benjamini-Hochberg adjusted; positively correlated pairs with adjusted
#'   p < threshold are exported as covariance edges, and an adduct neighbor
#'   that co-varies counts twice in `adduct_support`. Pairs that fail the test
#'   are not rejected.
#'
#' @return Named character of paths to the annotations and edges files. In the
#'   annotations, `candidate_structure_error_mz` is the measured minus the
#'   theoretical `m/z` of the ion.
#'
#' @family annotation
#' @concept EDAM:operation_3629 Deisotoping
#' @concept EDAM:operation_3803 Natural product identification
#' @concept EDAM:operation_3766 Weighted correlation network analysis
#' @concept EDAM:data_2536 Mass spectrometry data
#'
#' @export
#'
#' @examples
#' \dontrun{
#' annotate_masses()
#' }
annotate_masses <- function(
  features = NULL,
  output_annotations = NULL,
  output_edges = NULL,
  name_source = NULL,
  name_target = NULL,
  library = NULL,
  str_stereo = NULL,
  str_met = NULL,
  str_nam = NULL,
  str_tax_cla = NULL,
  str_tax_npc = NULL,
  adducts_list = NULL,
  clusters_list = NULL,
  solvents_list = NULL,
  neutral_losses_list = NULL,
  ms_mode = NULL,
  tolerance_ppm = NULL,
  tolerance_dalton = NULL,
  tolerance_rt = NULL,
  correlation_p_threshold = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "annotate_masses",
    paths = .annotate_masses_param_paths()
  )
  ctx <- log_operation(
    "annotate_masses",
    ms_mode = ms_mode,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = tolerance_rt
  )
  log_info("Starting mass-based annotation (streaming network-first path)")

  inputs <- .annotate_masses_load_inputs(
    features = features,
    ms_mode = ms_mode,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = tolerance_rt,
    adducts_list = adducts_list,
    clusters_list = clusters_list,
    solvents_list = solvents_list,
    library = library,
    str_stereo = str_stereo,
    str_met = str_met,
    str_nam = str_nam,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  )
  if (is.null(inputs)) {
    return(write_empty_annotate_masses_outputs(
      output_annotations = output_annotations,
      output_edges = output_edges
    ))
  }

  network <- .annotate_masses_build_network(
    inputs = inputs,
    adducts_list = adducts_list,
    clusters_list = clusters_list,
    solvents_list = solvents_list,
    neutral_losses_list = neutral_losses_list,
    ms_mode = ms_mode,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = tolerance_rt,
    correlation_p_threshold = correlation_p_threshold
  )
  result <- .annotate_masses_annotate(
    network = network,
    inputs = inputs,
    neutral_losses_list = neutral_losses_list,
    ms_mode = ms_mode,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  )
  rm(network)

  .annotate_masses_finish(
    result = result,
    inputs = inputs,
    ctx = ctx,
    name_source = name_source,
    name_target = name_target,
    output_annotations = output_annotations,
    output_edges = output_edges,
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc,
    step_params = step_params
  )
}

#' Parameter paths used to resolve the annotate_masses defaults
#'
#' @description Maps each `annotate_masses()` argument to its path in the
#'   step parameters, for `.resolve_step_defaults()`. `str_nam` has no default.
#'
#' @return Named list of character paths.
#' @noRd
.annotate_masses_param_paths <- function() {
  list(
    features = c("files", "features", "prepared"),
    output_annotations = c(
      "files",
      "annotations",
      "prepared",
      "structural",
      "ms1"
    ),
    output_edges = c("files", "networks", "spectral", "edges", "raw", "ms1"),
    name_source = c("names", "source"),
    name_target = c("names", "target"),
    library = c("files", "libraries", "sop", "merged", "keys"),
    str_stereo = c(
      "files",
      "libraries",
      "sop",
      "merged",
      "structures",
      "stereo"
    ),
    str_met = c(
      "files",
      "libraries",
      "sop",
      "merged",
      "structures",
      "metadata"
    ),
    str_tax_cla = c(
      "files",
      "libraries",
      "sop",
      "merged",
      "structures",
      "taxonomies",
      "cla"
    ),
    str_tax_npc = c(
      "files",
      "libraries",
      "sop",
      "merged",
      "structures",
      "taxonomies",
      "npc"
    ),
    adducts_list = c("ms", "adducts"),
    clusters_list = c("ms", "clusters"),
    solvents_list = c("ms", "solvents"),
    neutral_losses_list = c("ms", "neutral_losses"),
    ms_mode = c("ms", "polarity"),
    tolerance_ppm = c("ms", "tolerances", "mass", "ppm", "ms1"),
    tolerance_dalton = c("ms", "tolerances", "mass", "dalton", "ms1"),
    tolerance_rt = c("ms", "tolerances", "rt", "adducts"),
    correlation_p_threshold = c("ms", "tolerances", "correlation", "p_value")
  )
}

#' Validate the annotate_masses inputs and load the features and library
#'
#' @description Validates the arguments, reads the features table and, when it
#'   has rows, loads the runtime inputs (features, pre-assigned adducts and
#'   library). Returns `NULL` after logging when the features table is empty.
#'
#' @return `NULL`, or a list with `features_table`, `already_assigned`, `lib`
#'   and `baseline_adduct`.
#' @noRd
.annotate_masses_load_inputs <- function(
  features,
  ms_mode,
  tolerance_ppm,
  tolerance_dalton,
  tolerance_rt,
  adducts_list,
  clusters_list,
  solvents_list,
  library,
  str_stereo,
  str_met,
  str_nam,
  str_tax_cla,
  str_tax_npc
) {
  .validate_annotate_masses_inputs(
    features = features,
    ms_mode = ms_mode,
    tolerance_ppm = tolerance_ppm,
    tolerance_rt = tolerance_rt,
    adducts_list = adducts_list,
    clusters_list = clusters_list,
    solvents_list = solvents_list,
    library = library,
    str_stereo = str_stereo,
    str_met = str_met,
    str_nam = str_nam,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  )

  baseline_adduct <- switch(ms_mode, "pos" = "[M+H]+", "neg" = "[M-H]-")

  features_table <- safe_fread(
    file = features,
    file_type = "features table",
    required_cols = "feature_id",
    na.strings = c("", "NA"),
    colClasses = "character"
  )
  if (nrow(features_table) == 0L) {
    log_info("Empty features table provided - no annotations to perform")
    return(NULL)
  }
  log_info("Processing %d features for annotation", nrow(features_table))

  loaded_inputs <- load_annotate_masses_runtime_inputs(
    features_table = features_table,
    tolerance_rt = tolerance_rt,
    baseline_adduct = baseline_adduct,
    library = library,
    str_stereo = str_stereo,
    str_met = str_met,
    str_nam = str_nam,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  )
  list(
    features_table = loaded_inputs$features_table,
    already_assigned = loaded_inputs$already_assigned,
    lib = loaded_inputs$lib,
    baseline_adduct = baseline_adduct
  )
}

#' Build the RT-window pairs and the annotate_masses ion tables
#'
#' @description Pairs co-eluting features, builds the adduct, cluster and
#'   neutral-loss tables, and aligns the carrier multiplicity of the
#'   pre-assigned adducts to those tables.
#'
#' @return List with `pairs`, `ion_tables` and the aligned `already_assigned`.
#' @noRd
.annotate_masses_build_ions <- function(
  features_table,
  already_assigned,
  adducts_list,
  clusters_list,
  solvents_list,
  neutral_losses_list,
  ms_mode,
  tolerance_ppm,
  tolerance_dalton,
  tolerance_rt
) {
  # An isotopologue is only paired with ions of the same number of 13C
  n_isotopes <- .count_isotopes(
    mzs = as.numeric(features_table$mz),
    rts = as.numeric(features_table$rt),
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = tolerance_rt
  )
  comparable <- tidytable::mutate(
    features_table,
    sample = ifelse(is.na(sample), NA, paste(sample, n_isotopes))
  )
  pairs <- build_feature_pairs_within_rt(
    df_rt_tol = comparable,
    df_fea_min = comparable,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  )
  log_info("Built %d RT-window pair(s)", nrow(pairs))
  .log_top_pair_deltas(pairs)

  ion_tables <- build_annotate_masses_ion_tables(
    adducts_list = adducts_list,
    clusters_list = clusters_list,
    solvents_list = solvents_list,
    neutral_losses_list = neutral_losses_list,
    ms_mode = ms_mode
  )
  if (nrow(already_assigned) > 0L && "adduct" %in% colnames(already_assigned)) {
    already_assigned$adduct <- align_carrier_multiplicity_adducts(
      already_assigned$adduct,
      c(ion_tables$adducts, ion_tables$baseline_adducts)
    )
  }
  log_debug(
    paste0(
      "Adduct delta tables ready: %d adduct deltas, %d modifier deltas, ",
      "%d neutral-loss deltas"
    ),
    nrow(ion_tables$adduct_diffs),
    nrow(ion_tables$cluster_transitions),
    nrow(ion_tables$loss_transitions)
  )
  list(
    pairs = pairs,
    ion_tables = ion_tables,
    already_assigned = already_assigned
  )
}

#' Collect every adduct the annotate_masses lookup must resolve
#'
#' @description Gathers the baseline, multi-charge, pre-assigned, edge and
#'   evidence adducts, drops `NA` and keeps the first occurrence of each.
#'
#' @return Character vector of unique adduct strings.
#' @noRd
.annotate_masses_lookup_adducts <- function(
  baseline_adducts,
  multi_adducts,
  already_assigned,
  adduct_edges_combined,
  evidence_signal
) {
  unique(stats::na.omit(c(
    baseline_adducts,
    multi_adducts$adduct,
    already_assigned$adduct,
    adduct_edges_combined$adduct,
    adduct_edges_combined$adduct_dest,
    evidence_signal$hypotheses$adduct,
    evidence_signal$edges$adduct,
    evidence_signal$edges$adduct_dest
  )))
}

#' Discover the annotate_masses edges and build the adduct lookup
#'
#' @description Builds the pairs and ion tables, classifies the pairs into
#'   adduct, cluster, loss and covariance edges, builds the adduct lookup and
#'   logs the edge counts.
#'
#' @return List with the edge tables, `evidence_signal`, `adduct_lookup`,
#'   `already_assigned`, `baseline_adducts`, `multi_adducts` and `clusters`.
#' @noRd
.annotate_masses_build_network <- function(
  inputs,
  adducts_list,
  clusters_list,
  solvents_list,
  neutral_losses_list,
  ms_mode,
  tolerance_ppm,
  tolerance_dalton,
  tolerance_rt,
  correlation_p_threshold
) {
  ions <- .annotate_masses_build_ions(
    features_table = inputs$features_table,
    already_assigned = inputs$already_assigned,
    adducts_list = adducts_list,
    clusters_list = clusters_list,
    solvents_list = solvents_list,
    neutral_losses_list = neutral_losses_list,
    ms_mode = ms_mode,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    tolerance_rt = tolerance_rt
  )
  ion_tables <- ions$ion_tables

  start_time_edges <- Sys.time()
  edge_sets <- discover_annotate_masses_edge_sets(
    pairs = ions$pairs,
    features_table = inputs$features_table,
    transition_tables = list(
      adduct_diffs = ion_tables$adduct_diffs,
      cluster_transitions = ion_tables$cluster_transitions,
      loss_transitions = ion_tables$loss_transitions
    ),
    adducts = ion_tables$adducts,
    evidence_seed_adducts = ion_tables$evidence_seed_adducts,
    clusters = ion_tables$clusters,
    neutral_losses_list = neutral_losses_list,
    ms_mode = ms_mode,
    tolerance_ppm = tolerance_ppm,
    tolerance_rt = tolerance_rt,
    tolerance_dalton = tolerance_dalton,
    exact_masses = inputs$lib$em_windows$exact_mass,
    correlation_p_threshold = correlation_p_threshold
  )
  elapsed_edges <- difftime(Sys.time(), start_time_edges, units = "secs")
  adduct_edges_combined <- edge_sets$adduct_edges_combined

  adduct_lookup <- build_adduct_lookup_from_strings(
    .annotate_masses_lookup_adducts(
      baseline_adducts = ion_tables$baseline_adducts,
      multi_adducts = ion_tables$multi_adducts,
      already_assigned = ions$already_assigned,
      adduct_edges_combined = adduct_edges_combined,
      evidence_signal = edge_sets$evidence_signal
    )
  )

  n_adduct_only <- nrow(
    adduct_edges_combined |>
      tidytable::filter(!is.na(adduct) & !is.na(adduct_dest))
  )
  log_info(
    "Edge classification complete in %.2f seconds: %d adduct edges, %d covariance edges, %d cluster edges, %d loss edges",
    as.numeric(elapsed_edges),
    n_adduct_only,
    nrow(edge_sets$covariance_edges),
    nrow(edge_sets$cluster_edges),
    nrow(edge_sets$loss_edges)
  )

  list(
    adduct_edges_combined = adduct_edges_combined,
    cluster_edges = edge_sets$cluster_edges,
    loss_edges = edge_sets$loss_edges,
    evidence_signal = edge_sets$evidence_signal,
    covariance_edges = edge_sets$covariance_edges,
    adduct_lookup = adduct_lookup,
    already_assigned = ions$already_assigned,
    baseline_adducts = ion_tables$baseline_adducts,
    multi_adducts = ion_tables$multi_adducts,
    clusters = ion_tables$clusters
  )
}

#' Refine the annotate_masses hypotheses and match them to the library
#'
#' @description Builds the node hypotheses, matches them against the
#'   structure library, ranks the annotations, keeps only the supported
#'   single-M edges and logs the summary.
#'
#' @return List with `annotations`, `adduct_edges_combined`, `cluster_edges`,
#'   `loss_edges` and `covariance_edges`.
#' @noRd
.annotate_masses_annotate <- function(
  network,
  inputs,
  neutral_losses_list,
  ms_mode,
  tolerance_ppm,
  tolerance_dalton
) {
  # Edges of another mass than the one kept for their ions support nothing
  consistency_result <- solve_consistent_adduct_assignments(
    adduct_edges = network$adduct_edges_combined,
    features_table = inputs$features_table,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    adduct_lookup = network$adduct_lookup,
    preassigned = network$already_assigned
  )
  adduct_edges <- consistency_result$consistent_edges

  hyp_res <- .refine_annotate_masses_hypotheses(
    adduct_edges_combined = adduct_edges,
    cluster_edges = network$cluster_edges,
    loss_edges = network$loss_edges,
    evidence_hypotheses = network$evidence_signal$hypotheses,
    already_assigned = network$already_assigned,
    baseline_adducts = network$baseline_adducts,
    features_table = inputs$features_table,
    multi_adducts = network$multi_adducts,
    adduct_lookup = network$adduct_lookup,
    neutral_losses_list = neutral_losses_list,
    clusters = network$clusters,
    ms_mode = ms_mode,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    covariance_edges = network$covariance_edges,
    consistency_result = consistency_result
  )
  node_hypotheses <- hyp_res$node_hypotheses

  start_time_lib <- Sys.time()
  annotations <- build_annotate_masses_annotations(
    node_hypotheses = node_hypotheses,
    library_em = inputs$lib$em_windows,
    structure_table = inputs$lib$structures,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    adduct_edges = adduct_edges,
    baseline_adduct = inputs$baseline_adduct
  )
  coverage_audit <- attr(annotations, "coverage_audit")
  elapsed_lib <- difftime(Sys.time(), start_time_lib, units = "secs")
  log_info(
    "Library matching complete in %.2f seconds: %d annotations",
    as.numeric(elapsed_lib),
    nrow(annotations)
  )

  annotations <- derive_primary_secondary_annotations(
    annotations = annotations,
    baseline_adducts = network$baseline_adducts
  )

  supported_graph <- retain_supported_single_m_edges(
    adduct_edges = adduct_edges,
    cluster_edges = hyp_res$cluster_edges,
    loss_edges = hyp_res$loss_edges,
    annotations = annotations,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  )

  annotations <- demote_neutral_difference_evidence(
    annotations = supported_graph$annotations,
    adduct_edges = supported_graph$adduct_edges
  ) |>
    demote_uncertain_mass_evidence(
      adduct_edges = supported_graph$adduct_edges,
      modifier_edges = tidytable::bind_rows(
        supported_graph$cluster_edges,
        supported_graph$loss_edges
      ),
      candidate_edges = network$adduct_edges_combined,
      features_table = inputs$features_table,
      adduct_lookup = network$adduct_lookup,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton
    )
  .log_annotate_masses_summary(annotations, coverage_audit)

  list(
    annotations = annotations,
    adduct_edges_combined = supported_graph$adduct_edges,
    cluster_edges = supported_graph$cluster_edges,
    loss_edges = supported_graph$loss_edges,
    covariance_edges = network$covariance_edges
  )
}

#' Export the annotate_masses outputs and log the step completion
#'
#' @return Named character of paths to the annotations and edges files.
#' @noRd
.annotate_masses_finish <- function(
  result,
  inputs,
  ctx,
  name_source,
  name_target,
  output_annotations,
  output_edges,
  str_stereo,
  str_met,
  str_tax_cla,
  str_tax_npc,
  step_params
) {
  counts <- .export_annotate_masses_outputs(
    annotations = result$annotations,
    adduct_edges_combined = result$adduct_edges_combined,
    cluster_edges = result$cluster_edges,
    covariance_edges = result$covariance_edges,
    loss_edges = result$loss_edges,
    features_table = inputs$features_table,
    name_source = name_source,
    name_target = name_target,
    output_annotations = output_annotations,
    output_edges = output_edges,
    baseline_adduct = inputs$baseline_adduct,
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc,
    step_params = step_params
  )

  log_complete(
    ctx,
    n_annotations = counts$n_annotations,
    n_edges = counts$n_edges
  )

  c(
    "annotations" = output_annotations[[1L]],
    "edges" = output_edges[[1L]]
  )
}

#' @noRd
.validate_annotate_masses_inputs <- function(
  features,
  ms_mode,
  tolerance_ppm,
  tolerance_rt,
  adducts_list,
  clusters_list,
  solvents_list,
  library,
  str_stereo,
  str_met,
  str_nam,
  str_tax_cla,
  str_tax_npc
) {
  sanitize_all_inputs(features_file = features)
  validate_ms_mode(ms_mode)
  validate_tolerances(
    tolerance_ppm = tolerance_ppm,
    tolerance_rt = tolerance_rt,
    max_ppm = 20,
    max_rt = 0.05,
    context = "mass annotation"
  )
  validate_adduct_list(adducts_list, ms_mode, "adducts_list")
  validate_list_or_vector(clusters_list, param_name = "clusters_list")
  validate_list_or_vector(solvents_list, param_name = "solvents_list")
  files_to_check <- list(
    features = features,
    library = library,
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  )
  if (!is.null(str_nam) && length(str_nam) > 0L && nzchar(str_nam[[1L]])) {
    files_to_check$str_nam <- str_nam
  }
  validate_file_existence(files_to_check)
}

#' @noRd
.refine_annotate_masses_hypotheses <- function(
  adduct_edges_combined,
  cluster_edges,
  loss_edges,
  evidence_hypotheses,
  already_assigned,
  baseline_adducts,
  features_table,
  multi_adducts,
  adduct_lookup,
  neutral_losses_list,
  clusters,
  ms_mode,
  tolerance_ppm,
  tolerance_dalton,
  covariance_edges,
  consistency_result = NULL
) {
  node_hypotheses <- build_annotate_masses_candidate_hypotheses(
    adduct_edges = adduct_edges_combined,
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    evidence_hypotheses = evidence_hypotheses,
    preassigned = already_assigned,
    baseline_adducts = baseline_adducts,
    features_table = features_table,
    multi_adducts = multi_adducts,
    adduct_lookup = adduct_lookup,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    covariance_edges = covariance_edges,
    consistency_result = consistency_result
  )

  node_hypotheses <- append_component_weak_hypotheses(
    node_hypotheses = node_hypotheses,
    features_table = features_table,
    neutral_losses_list = neutral_losses_list,
    clusters = clusters,
    baseline_adducts = baseline_adducts,
    adduct_lookup = adduct_lookup,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  )

  modifier_resolution <- resolve_competing_cluster_loss_edges_by_hypotheses(
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    node_hypotheses = node_hypotheses,
    ms_mode = ms_mode
  )
  cluster_edges <- modifier_resolution$cluster_edges
  loss_edges <- modifier_resolution$loss_edges
  n_cluster_dropped <- modifier_resolution$n_cluster_dropped
  n_loss_dropped <- modifier_resolution$n_loss_dropped

  if (n_cluster_dropped > 0L || n_loss_dropped > 0L) {
    start_time_refine <- Sys.time()
    node_hypotheses <- build_annotate_masses_candidate_hypotheses(
      adduct_edges = adduct_edges_combined,
      cluster_edges = cluster_edges,
      loss_edges = loss_edges,
      evidence_hypotheses = evidence_hypotheses,
      preassigned = already_assigned,
      baseline_adducts = baseline_adducts,
      features_table = features_table,
      multi_adducts = multi_adducts,
      adduct_lookup = adduct_lookup,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton,
      covariance_edges = covariance_edges,
      consistency_result = consistency_result
    )
    node_hypotheses <- append_component_weak_hypotheses(
      node_hypotheses = node_hypotheses,
      features_table = features_table,
      neutral_losses_list = neutral_losses_list,
      clusters = clusters,
      baseline_adducts = baseline_adducts,
      adduct_lookup = adduct_lookup,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton
    )
    log_info(
      paste0(
        "Refined node hypotheses after resolving %d ambiguous cluster edge(s) ",
        "and %d ambiguous loss edge(s) in %.2f seconds"
      ),
      n_cluster_dropped,
      n_loss_dropped,
      as.numeric(difftime(Sys.time(), start_time_refine, units = "secs"))
    )
  }

  list(
    node_hypotheses = node_hypotheses,
    cluster_edges = cluster_edges,
    loss_edges = loss_edges
  )
}

#' @noRd
.log_annotate_masses_summary <- function(annotations, coverage_audit) {
  if (is.list(coverage_audit)) {
    log_info(
      paste0(
        "Coverage audit: kept %d/%d annotation rows across %d/%d features; ",
        "%d annotation rows were pruned from %d feature(s)."
      ),
      coverage_audit$n_kept,
      coverage_audit$n_input,
      coverage_audit$n_kept_features,
      coverage_audit$n_input_features,
      coverage_audit$n_dropped,
      coverage_audit$n_dropped_features
    )
  }
  decorate_masses(annotations)
  log_adduct_breakdown(annotations)
}

#' @noRd
.export_annotate_masses_outputs <- function(
  annotations,
  adduct_edges_combined,
  cluster_edges,
  covariance_edges,
  loss_edges,
  features_table,
  name_source,
  name_target,
  output_annotations,
  output_edges,
  baseline_adduct,
  str_stereo,
  str_met,
  str_tax_cla,
  str_tax_npc,
  step_params
) {
  start_time_export <- Sys.time()
  edges_out <- build_output_edges(
    adduct_edges = adduct_edges_combined,
    loss_edges = loss_edges,
    cluster_edges = cluster_edges,
    covariance_edges = covariance_edges,
    features_table = features_table,
    name_source = name_source,
    name_target = name_target
  )
  log_debug("Built edges output with %d edges", nrow(edges_out))

  export_params(
    parameters = step_params,
    step = "annotate_masses"
  )
  nrows_edges_out <- nrow(edges_out)
  export_output(x = edges_out, file = output_edges[[1L]])
  log_file_op("Exported edges", output_edges[[1L]], n_rows = nrows_edges_out)
  rm(edges_out)

  coverage_report <- build_annotate_masses_coverage_report(
    annotations = annotations,
    baseline_adduct = baseline_adduct
  )
  coverage_file <- derive_annotate_masses_coverage_path(output_annotations[[
    1L
  ]])

  export_output(
    x = annotations |>
      # Rename 'adduct' to the canonical output column name expected by
      # downstream tools (select_annotations_columns, weight_annotations, etc.)
      tidytable::rename(
        candidate_adduct = adduct,
        candidate_annotation_level = annotation_level,
        candidate_evidence_tier = evidence_tier
      ) |>
      select_annotations_columns(
        str_stereo = str_stereo,
        str_met = str_met,
        str_tax_cla = str_tax_cla,
        str_tax_npc = str_tax_npc
      ),
    file = output_annotations[[1L]]
  )
  nrows_annotations <- nrow(annotations)
  log_file_op(
    "Exported annotations",
    output_annotations[[1L]],
    n_rows = nrows_annotations
  )

  export_output(x = coverage_report, file = coverage_file)
  log_file_op("Exported coverage report", coverage_file)
  elapsed_export <- difftime(Sys.time(), start_time_export, units = "secs")
  log_info("All outputs exported in %.2f seconds", as.numeric(elapsed_export))

  list(n_annotations = nrows_annotations, n_edges = nrows_edges_out)
}

.log_top_pair_deltas <- function(pairs) {
  if (nrow(pairs) == 0L) {
    return(invisible(NULL))
  }
  x <- pairs$delta
  x <- x[is.finite(x)]
  if (length(x) == 0L) {
    return(invisible(NULL))
  }
  nb <- 100000L
  rx <- range(x)
  dx <- rx[2L] - rx[1L]
  if (dx == 0) {
    dx <- abs(rx[1L])
    breaks <- seq.int(
      rx[1L] - if (dx == 0) 0.001 else dx / 1000,
      rx[2L] + if (dx == 0) 0.001 else dx / 1000,
      length.out = nb + 1L
    )
  } else {
    breaks <- seq.int(rx[1L], rx[2L], length.out = nb + 1L)
    breaks[c(1L, nb + 1L)] <- c(rx[1L] - dx * 0.001, rx[2L] + dx * 0.001)
  }
  codes <- .bincode(x, breaks = breaks, right = TRUE, include.lowest = FALSE)
  counts <- tabulate(codes, nbins = nb)
  nz <- which(counts > 0L)
  cand <- if (length(nz) > 16L) {
    thresh <- sort(counts[nz], partial = length(nz) - 15L)[length(nz) - 15L]
    which(counts >= thresh)
  } else {
    nz
  }
  first_pos <- match(cand, codes)
  ord <- cand[order(-counts[cand], first_pos)]
  top_idx <- ord[seq_len(min(16L, length(ord)))]

  step <- (breaks[nb] - breaks[2L]) / (nb - 2L)
  p10 <- 10^(floor(log10(max(step, abs(rx[1L])))):ceiling(log10(max(
    step,
    abs(rx[2L])
  ))))
  idx_lo <- as.integer(ceiling((p10 - rx[1L]) / step)) + 1L
  idx_hi <- as.integer(floor((p10 - rx[1L]) / step))
  probe_lo <- unique(c(
    1L,
    2L,
    nb - 1L,
    nb,
    as.integer(seq.int(1L, nb, length.out = 64L)),
    idx_lo[idx_lo >= 1L & idx_lo <= nb],
    idx_hi[idx_hi >= 1L & idx_hi <= nb],
    top_idx
  ))
  dig_candidates <- 3L:12L
  dig_ok <- vapply(
    dig_candidates,
    function(d) {
      ch_lo_p <- formatC(0 + breaks[probe_lo], digits = d, width = 1L)
      ch_hi_p <- formatC(0 + breaks[probe_lo + 1L], digits = d, width = 1L)
      all(ch_lo_p != ch_hi_p)
    },
    logical(1L)
  )
  dig <- if (any(dig_ok)) dig_candidates[which(dig_ok)[1L]] else 12L
  nt <- length(top_idx)
  ch_top <- formatC(
    0 + breaks[c(top_idx, top_idx + 1L)],
    digits = dig,
    width = 1L
  )
  top_labels <- paste0(
    "(",
    ch_top[seq_len(nt)],
    ",",
    ch_top[nt + seq_len(nt)],
    "]"
  )
  bins <- tidytable::tidytable(
    bin = top_labels,
    N = counts[top_idx]
  )
  bins <- add_percentage_column(bins, count_col = "N", out_col = "Pct")
  log_info(
    "Here are the top 16 observed m/z differences inside the RT windows:"
  )
  log_info(
    "\n%s",
    paste(
      utils::capture.output(print.data.frame(bins, row.names = FALSE)),
      collapse = "\n"
    )
  )
  invisible(NULL)
}


#' Load prepared features and structural library for annotate_masses
#' @keywords internal
load_annotate_masses_runtime_inputs <- function(
  features_table,
  tolerance_rt,
  baseline_adduct,
  library,
  str_stereo,
  str_met,
  str_nam,
  str_tax_cla,
  str_tax_npc,
  tolerance_ppm,
  tolerance_dalton
) {
  features_table <- prepare_features_table(features_table, tolerance_rt)
  already_assigned <- extract_preassigned_adducts(features_table)
  log_info(
    paste0(
      "Pre-assigned adducts kept as hypotheses alongside the %s baseline: %d"
    ),
    baseline_adduct,
    nrow(already_assigned)
  )
  lib <- load_structural_library(
    library = library,
    str_stereo = str_stereo,
    str_met = str_met,
    str_nam = str_nam,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  )
  list(
    features_table = features_table,
    already_assigned = already_assigned,
    lib = lib
  )
}


#' Build and expand node-level candidate hypotheses for annotate_masses
#' @keywords internal
build_annotate_masses_candidate_hypotheses <- function(
  adduct_edges,
  cluster_edges,
  loss_edges,
  evidence_hypotheses,
  preassigned,
  baseline_adducts,
  features_table,
  multi_adducts,
  adduct_lookup,
  tolerance_ppm,
  tolerance_dalton,
  covariance_edges = NULL,
  consistency_result = NULL
) {
  node_hypotheses <- collect_node_adduct_hypotheses(
    adduct_edges = adduct_edges,
    cluster_edges = cluster_edges,
    loss_edges = loss_edges,
    evidence_hypotheses = evidence_hypotheses,
    preassigned = preassigned,
    baseline_adducts = baseline_adducts,
    features_table = features_table,
    adduct_lookup = adduct_lookup,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton,
    covariance_edges = covariance_edges,
    consistency_result = consistency_result
  )

  # Save attributes before chaining (tidytable operations drop custom attrs)
  feature_m_map <- attr(node_hypotheses, "feature_m_map")
  component_membership <- attr(node_hypotheses, "component_membership")

  node_hypotheses <- node_hypotheses |>
    tidytable::mutate(
      mass = calculate_neutral_mass_from_lookup(
        mzs = as.numeric(mz),
        adducts = adduct,
        adduct_lookup = adduct_lookup
      )
    )

  bad_mass <- node_hypotheses |>
    tidytable::filter(is.na(mass) | !is.finite(mass) | mass <= 0)
  if (nrow(bad_mass) > 0L) {
    log_warn(
      paste0(
        "%d candidate adduct hypotheses produced an invalid neutral mass ",
        "(NA/non-finite/<=0) and will be dropped. Consider extending ",
        "adducts_translations if you see unexpected adduct strings."
      ),
      nrow(bad_mass)
    )
  }
  node_hypotheses <- node_hypotheses |>
    tidytable::filter(!is.na(mass) & is.finite(mass) & mass > 0)

  # Enforce M-consistency: for features with a consensus M from adduct-edge
  # evidence, discard any hypothesis whose implied neutral mass does not agree
  # with that consensus within the configured tolerance. Cluster and loss
  # expansion can produce adducts that map to a different M than the one the
  # network has determined; removing these prevents inflated candidate counts.
  if (!is.null(feature_m_map) && nrow(feature_m_map) > 0L) {
    .tol_ppm <- .parse_numeric_vector(tolerance_ppm)
    .tol_da <- .parse_numeric_vector(tolerance_dalton %||% 0)

    if (!is.finite(.tol_ppm) || !is.finite(.tol_da)) {
      log_warn(
        paste0(
          "Invalid M-consistency tolerances (ppm=%s, dalton=%s). ",
          "Skipping consensus-mass filtering for this batch."
        ),
        as.character(tolerance_ppm),
        as.character(tolerance_dalton)
      )
    } else {
      node_hypotheses <- node_hypotheses |>
        tidytable::left_join(
          feature_m_map |>
            tidytable::select(feature_id, .consensus_m = neutral_mass),
          by = "feature_id"
        ) |>
        tidytable::mutate(
          .consensus_m = .parse_numeric_vector(.consensus_m)
        ) |>
        tidytable::filter(
          is.na(.consensus_m) |
            abs(mass - .consensus_m) <=
              pmax(.tol_ppm * 1e-6 * .consensus_m, .tol_da)
        ) |>
        tidytable::select(-tidyselect::any_of(".consensus_m"))
    }
  }

  # Restore custom attributes lost through tidytable operations
  attr(node_hypotheses, "feature_m_map") <- feature_m_map
  attr(node_hypotheses, "component_membership") <- component_membership

  if (nrow(multi_adducts) > 0L && nrow(node_hypotheses) > 0L) {
    multi_seed <- node_hypotheses |>
      tidytable::filter(candidate_adduct_origin == "supported")
    multi_hypotheses <- generate_multi_hypotheses_from_node_masses(
      node_hypotheses = multi_seed,
      multi_adducts = multi_adducts,
      adduct_lookup = adduct_lookup,
      tolerance_ppm = tolerance_ppm,
      tolerance_dalton = tolerance_dalton
    )
    if (nrow(multi_hypotheses) > 0L) {
      multi_hypotheses <- multi_hypotheses |>
        tidytable::mutate(candidate_adduct_origin = "supported")
      node_hypotheses <- tidytable::bind_rows(
        node_hypotheses,
        multi_hypotheses
      ) |>
        dedupe_node_hypotheses()
      # Restore attributes that bind_rows/dedupe may have dropped
      attr(node_hypotheses, "feature_m_map") <- feature_m_map
      attr(node_hypotheses, "component_membership") <- component_membership
      log_info(
        "Constrained multi-adduct expansion kept %d hypothesis row(s)",
        nrow(multi_hypotheses)
      )
    }
  }

  node_hypotheses
}

#' Match, enrich, and prune annotate_masses annotations
#' @keywords internal
build_annotate_masses_annotations <- function(
  node_hypotheses,
  library_em,
  structure_table,
  tolerance_ppm,
  tolerance_dalton,
  adduct_edges,
  baseline_adduct,
  coverage_mode = "best_supported_conflict_free"
) {
  matched <- match_candidates_to_library(
    candidates = node_hypotheses,
    library_em = library_em,
    tolerance_ppm = tolerance_ppm,
    tolerance_dalton = tolerance_dalton
  ) |>
    .drop_charge_contradictions(structure_table = structure_table) |>
    prune_candidates_by_network_consensus(
      adduct_edges = adduct_edges,
      baseline_adduct = baseline_adduct
    )

  unmatched <- if (nrow(matched) == 0L) {
    unm <- tidytable::as_tidytable(node_hypotheses)
    unm$structure_exact_mass <- rep(NA_real_, nrow(unm))
    unm$error_mz <- rep(NA_real_, nrow(unm))
    unm
  } else {
    u_f <- unique(c(node_hypotheses$feature_id, matched$feature_id))
    u_a <- unique(c(node_hypotheses$adduct, matched$adduct))
    n_a <- max(1L, length(u_a))
    f_h <- match(node_hypotheses$feature_id, u_f)
    a_h <- match(node_hypotheses$adduct, u_a)
    f_m <- match(matched$feature_id, u_f)
    a_m <- match(matched$adduct, u_a)
    key_h <- as.double(f_h - 1L) * n_a + a_h
    key_m <- unique(as.double(f_m - 1L) * n_a + a_m)
    unm_idx <- which(is.na(fastmatch::fmatch(key_h, key_m)))
    unm <- tidytable::as_tidytable(
      lapply(as.list(node_hypotheses), `[`, unm_idx)
    )
    unm$structure_exact_mass <- rep(NA_real_, length(unm_idx))
    unm$error_mz <- rep(NA_real_, length(unm_idx))
    unm
  }

  annotations <- tidytable::bind_rows(matched, unmatched) |>
    enrich_with_structure_metadata(structure_table = structure_table)

  # Structural matches are kept only when atoms removed in the adduct (e.g.
  # -H2O, -C6H10O5) are actually available in candidate molecular formula.
  # Incompatible rows are demoted to unmatched adduct hypotheses.
  annotations <- enforce_loss_formula_compatibility(annotations) |>
    enforce_structure_charge_compatibility()

  annotations <- enforce_annotation_edge_adduct_agreement(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = baseline_adduct
  )

  enforce_non_conflicting_annotation_states(
    annotations = annotations,
    adduct_edges = adduct_edges,
    baseline_adduct = baseline_adduct,
    coverage_mode = coverage_mode
  )
}

#' Adduct edges whose two ions are among the annotations
#' @noRd
.edges_between_annotated_states <- function(adduct_edges, annotations) {
  if (nrow(adduct_edges) == 0L || nrow(annotations) == 0L) {
    return(adduct_edges)
  }
  states <- build_adduct_state_key_map(unique(c(
    annotations$adduct,
    adduct_edges$adduct,
    adduct_edges$adduct_dest
  )))
  u_f <- unique(c(
    annotations$feature_id,
    adduct_edges$feature_id,
    adduct_edges$feature_id_dest
  ))
  u_s <- unique(c(
    states$state_key,
    annotations$adduct,
    adduct_edges$adduct,
    adduct_edges$adduct_dest
  ))
  dims_fs <- c(max(1L, length(u_f)), max(1L, length(u_s)))
  ion_key <- function(feature_id, adduct) {
    key <- states$state_key[fastmatch::fmatch(adduct, states$adduct)]
    key <- tidytable::coalesce(key, adduct)
    .make_composite_key(
      fastmatch::fmatch(feature_id, u_f),
      fastmatch::fmatch(key, u_s),
      dims = dims_fs
    )
  }
  annotated <- unique(ion_key(annotations$feature_id, annotations$adduct))
  src_ok <- !is.na(fastmatch::fmatch(
    ion_key(adduct_edges$feature_id, adduct_edges$adduct),
    annotated
  ))
  dst_ok <- !is.na(fastmatch::fmatch(
    ion_key(adduct_edges$feature_id_dest, adduct_edges$adduct_dest),
    annotated
  ))
  adduct_edges[which(src_ok & dst_ok), , drop = FALSE]
}

#' Enforce globally non-conflicting annotation states where graph evidence exists
#'
#' Strategy:
#'   1) Build a graph-consistent subset of adduct edges (single state per node)
#'      via [enforce_graph_adduct_consistency()].
#'   2) For features represented in that constrained graph, keep only annotation
#'      rows whose adduct state key matches the assigned graph-consistent state.
#'   3) For features with no constraining edge evidence, either keep broad rows
#'      (`broad_conflict_free`) or keep only best-supported rows
#'      (`best_supported_conflict_free`).
#' @keywords internal
enforce_non_conflicting_annotation_states <- function(
  annotations,
  adduct_edges,
  baseline_adduct = NULL,
  coverage_mode = "best_supported_conflict_free"
) {
  n_in <- nrow(annotations)
  if (n_in == 0L) {
    return(annotations)
  }
  required_cols <- c("feature_id", "adduct")
  if (!all(required_cols %in% colnames(annotations))) {
    return(annotations)
  }

  # Only between the states left in the annotations: the graph would otherwise
  # settle on a state that the feature does not have, and remove all of its rows
  consistent_edges <- .edges_between_annotated_states(
    adduct_edges = adduct_edges,
    annotations = annotations
  ) |>
    enforce_graph_adduct_consistency()

  assigned_states <- tidytable::bind_rows(
    consistent_edges |>
      tidytable::transmute(feature_id, adduct),
    consistent_edges |>
      tidytable::transmute(feature_id = feature_id_dest, adduct = adduct_dest)
  ) |>
    tidytable::distinct()

  u_add_all <- unique(c(annotations$adduct, assigned_states$adduct))
  state_map <- build_adduct_state_key_map(u_add_all)
  sm_adduct <- as.character(state_map$adduct)
  sm_key <- as.character(state_map$state_key)
  sm_key[is.na(sm_key)] <- sm_adduct[is.na(sm_key)]

  ass_m <- fastmatch::fmatch(assigned_states$adduct, sm_adduct)
  ass_key <- ifelse(is.na(ass_m), assigned_states$adduct, sm_key[ass_m])
  assigned_states <- tidytable::tidytable(
    feature_id = assigned_states$feature_id,
    assigned_state_key = ass_key
  ) |>
    tidytable::distinct()

  row_m_add <- fastmatch::fmatch(annotations$adduct, sm_adduct)
  row_state_key <- ifelse(
    is.na(row_m_add),
    as.character(annotations$adduct),
    sm_key[row_m_add]
  )

  m_feat <- fastmatch::fmatch(
    annotations$feature_id,
    assigned_states$feature_id
  )
  ass_row_key <- assigned_states$assigned_state_key[m_feat]
  keep <- is.na(ass_row_key) |
    (!is.na(row_state_key) & row_state_key == ass_row_key)
  feat_is_unconstrained <- is.na(ass_row_key)

  f_col <- annotations$feature_id
  u_f <- unique(f_col)
  n_u_f <- length(u_f)
  f_id <- match(f_col, u_f)

  coverage_mode <- resolve_annotate_masses_coverage_mode(coverage_mode)
  if (coverage_mode == "best_supported_conflict_free") {
    src_col <- if ("source" %in% colnames(annotations)) {
      as.character(annotations$source)
    } else {
      rep(NA_character_, n_in)
    }
    has_err <- if ("candidate_structure_error_mz" %in% colnames(annotations)) {
      !is.na(annotations$candidate_structure_error_mz)
    } else {
      logical(n_in)
    }
    supp_strength <- if ("adduct_support" %in% colnames(annotations)) {
      s_tmp <- as.integer(annotations$adduct_support)
      s_tmp[is.na(s_tmp)] <- 0L
      s_tmp
    } else {
      integer(n_in)
    }

    baseline_on <- !is.null(baseline_adduct) &&
      length(baseline_adduct) >= 1L &&
      !is.na(baseline_adduct[[1L]]) &&
      nzchar(baseline_adduct[[1L]])
    baseline_label <- if (baseline_on) baseline_adduct[[1L]] else NA_character_

    supp_class_rank <- rep(7L, n_in)
    if (baseline_on) {
      # `[M]+` is to a permanent cation what `[M+H]+` is to a neutral structure
      supp_class_rank[
        annotations$adduct %in%
          baseline_label |
          (has_err & annotations$adduct %in% c("[M]+", "[M]-"))
      ] <- 6L
    }
    supp_class_rank[!is.na(src_col) & src_col == "evidence"] <- 5L
    supp_class_rank[!is.na(src_col) & src_col %in% c("cluster", "loss")] <- 4L
    # A loss or cluster passed on from a baseline ion (no adduct-graph support,
    # `collect_node_adduct_hypotheses()`) is only as strong as the primary
    # baseline ion: it ties with it instead of evicting it.
    if ("candidate_adduct_origin" %in% colnames(annotations)) {
      supp_class_rank[
        !is.na(src_col) &
          src_col %in% c("loss", "cluster") &
          !is.na(annotations$candidate_adduct_origin) &
          annotations$candidate_adduct_origin == "baseline"
      ] <- 6L
    }
    supp_class_rank[!is.na(src_col) & src_col == "multi"] <- 3L
    supp_class_rank[
      !is.na(src_col) &
        src_col %in% c("pair", "preassigned", "preassigned_propagated")
    ] <- 2L
    supp_class_rank[!has_err] <- supp_class_rank[!has_err] + 10L

    # Unconstrained features have keep == TRUE for all their rows; pick best
    # (min supp_class_rank, max supp_strength) per unconstrained feature.
    unc_idx <- which(feat_is_unconstrained)
    if (length(unc_idx) > 0L) {
      f_unc <- f_id[unc_idx]
      r_unc <- supp_class_rank[unc_idx]
      s_unc <- supp_strength[unc_idx]
      max_s <- max(s_unc, 0L) + 2L
      score_unc <- r_unc * max_s - s_unc

      # Collapse consecutive identical (f_unc, score_unc)
      n_u <- length(unc_idx)
      diff_prev <- if (n_u > 1L) {
        c(TRUE, f_unc[-1L] != f_unc[-n_u] | score_unc[-1L] != score_unc[-n_u])
      } else {
        TRUE
      }
      f_sub <- f_unc[diff_prev]
      sc_sub <- score_unc[diff_prev]

      ord_sc <- order(sc_sub, method = "radix")
      win_sc <- ord_sc[!duplicated(f_sub[ord_sc])]
      best_sc_lut <- integer(n_u_f)
      best_sc_lut[f_sub[win_sc]] <- sc_sub[win_sc]

      keep[unc_idx] <- keep[unc_idx] & (score_unc == best_sc_lut[f_unc])
    }
  }

  n_dropped_rows <- sum(!keep)
  n_kept_features <- sum(tabulate(f_id[keep], nbins = n_u_f) > 0L)
  n_dropped_features <- if (n_dropped_rows > 0L) {
    sum(tabulate(f_id[!keep], nbins = n_u_f) > 0L)
  } else {
    0L
  }

  if (n_dropped_rows > 0L) {
    drop_idx <- which(!keep)
    add_drop <- annotations$adduct[drop_idx]
    u_add_drop <- unique(add_drop)
    add_drop_id <- match(add_drop, u_add_drop)
    n_u_add_drop <- length(u_add_drop)
    pair_key <- as.double(f_id[drop_idx] - 1L) * n_u_add_drop + add_drop_id
    dropped_n <- length(unique(pair_key))
    dropped_all_features <- max(0L, n_u_f - n_kept_features)
    log_info(
      paste0(
        "Conflict-resolution filter removed %d annotation row(s) with states ",
        "incompatible with graph-consistent evidence."
      ),
      dropped_n
    )
    log_info(
      "Conflict-resolution pruning touched %d feature(s) and removed all annotations from %d feature(s).",
      n_dropped_features,
      dropped_all_features
    )
  }

  out <- if (n_dropped_rows > 0L) {
    keep_idx <- which(keep)
    tidytable::as_tidytable(lapply(as.list(annotations), `[`, keep_idx))
  } else {
    tidytable::as_tidytable(annotations)
  }

  attr(out, "coverage_audit") <- list(
    n_input = n_in,
    n_kept = nrow(out),
    n_dropped = n_dropped_rows,
    n_input_features = n_u_f,
    n_kept_features = n_kept_features,
    n_dropped_features = n_dropped_features
  )
  out
}
