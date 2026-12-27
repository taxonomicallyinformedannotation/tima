.CLI_TYPE_CONVERTERS <- list(
  character = as.character,
  integer = as.integer,
  numeric = as.numeric,
  logical = as.logical,
  csv = function(x) {
    unique(trimws(unlist(strsplit(as.character(x), ",", fixed = TRUE))))
  }
)

.CLI_PARAM_SPECS <- c(
  ann_can_bes = "annotations.candidates.best_percentile:numeric",
  ann_can_fin = "annotations.candidates.final:integer",
  ann_can_nei = "annotations.candidates.neighbors:integer",
  ann_can_sam = "annotations.candidates.samples:integer",
  ann_ms1only = "annotations.ms1only:logical",
  ann_ms2_app = "annotations.ms2approx:logical",
  ann_thr_con = "annotations.thresholds.consistency:numeric",
  ann_thr_he_bio = "annotations.thresholds.high_evidence.biological:numeric",
  ann_thr_he_ini = "annotations.thresholds.high_evidence.initial:numeric",
  ann_thr_he_fin = "annotations.thresholds.high_evidence.final:numeric",
  ann_thr_he_rt = "annotations.thresholds.high_evidence.rt_error_max:numeric",
  ann_thr_he_rt_cor = "annotations.thresholds.high_evidence.rt_offset_correction:logical",
  ann_thr_he_sir = "annotations.thresholds.high_evidence.sirius:numeric",
  ann_thr_he_spe = "annotations.thresholds.high_evidence.spectral:numeric",
  ann_thr_he_dir = "annotations.thresholds.high_evidence.directional:numeric",
  ann_thr_he_pks = "annotations.thresholds.high_evidence.matched_peaks:integer",
  ann_thr_he_ent = "annotations.thresholds.high_evidence.spectral_entropy:numeric",
  ann_thr_he_ms1 = "annotations.thresholds.high_evidence.allow_ms1_only:logical",
  ann_thr_ms1_bio = "annotations.thresholds.ms1.biological:numeric",
  ann_thr_ms1_che = "annotations.thresholds.ms1.chemical:numeric",
  ann_thr_ms1_con = "annotations.thresholds.ms1.condition:character",
  fil_pat = "files.pattern:character",
  fil_ann_raw_spe = "files.annotations.raw.spectral.spectral:character",
  fil_ann_raw_spe_gnp = "files.annotations.raw.spectral.gnps:csv",
  fil_ann_raw_spe_mzm = "files.annotations.raw.spectral.mzmine:csv",
  fil_ann_raw_spe_spe = "files.annotations.raw.spectral.spectral:csv",
  fil_ann_raw_sir = "files.annotations.raw.sirius:character",
  fil_ann_fil = "files.annotations.filtered:character",
  fil_ann_pre_can = "files.annotations.prepared.canopus:character",
  fil_ann_pre_for = "files.annotations.prepared.formula:character",
  fil_ann_pre_str = "files.annotations.prepared.structural:csv",
  fil_ann_pro = "files.annotations.processed:character",
  fil_fea_raw = "files.features.raw:character",
  fil_fea_pre = "files.features.prepared:character",
  fil_lib_sop_raw_clo = "files.libraries.sop.raw.closed:character",
  fil_lib_sop_raw_ecm = "files.libraries.sop.raw.ecmdb:character",
  fil_lib_sop_raw_hmd = "files.libraries.sop.raw.hmdb:character",
  fil_lib_sop_raw_lot = "files.libraries.sop.raw.lotus:character",
  fil_lib_sop_pre = "files.libraries.sop.prepared:csv",
  fil_lib_spe_neg = "files.libraries.spectral.neg:csv",
  fil_lib_spe_pos = "files.libraries.spectral.pos:csv",
  fil_lib_spe_raw = "files.libraries.spectral.raw:csv",
  fil_lib_tem_exp_csv = "files.libraries.temporal.exp.csv:csv",
  fil_lib_tem_exp_mgf_neg = "files.libraries.temporal.exp.mgf.neg:csv",
  fil_lib_tem_exp_mgf_pos = "files.libraries.temporal.exp.mgf.pos:csv",
  fil_lib_tem_is_csv = "files.libraries.temporal.is.csv:csv",
  fil_lib_tem_is_mgf_neg = "files.libraries.temporal.is.mgf.neg:csv",
  fil_lib_tem_is_mgf_pos = "files.libraries.temporal.is.mgf.pos:csv",
  fil_lib_tem_pre = "files.libraries.temporal.prepared:csv",
  fil_net_spe_edg_raw = "files.networks.spectral.edges.raw.spectral:character",
  fil_net_spe_edg_pre = "files.networks.spectral.edges.prepared:character",
  fil_net_spe_com_raw = "files.networks.spectral.components.raw:character",
  fil_net_spe_com_pre = "files.networks.spectral.components.prepared:character",
  fil_met_raw = "files.metadata.raw:character",
  fil_met_pre = "files.metadata.prepared:character",
  fil_spe_raw = "files.spectral.raw:character",
  gnps_id = "gnps.id:character",
  gnps_workflow = "gnps.workflow:character",
  ms_add_neg = "ms.adducts.neg:csv",
  ms_add_pos = "ms.adducts.pos:csv",
  ms_clu = "ms.clusters:csv",
  ms_sol = "ms.solvents:csv",
  ms_neu = "ms.neutral_losses:csv",
  ms_pol = "ms.polarity:character",
  ms_thr_ms2_int = "ms.thresholds.ms2.intensity:numeric",
  ms_thr_ms2_rel_int = "ms.thresholds.ms2.relative_intensity:numeric",
  ms_thr_ms2_ada_noi = "ms.thresholds.ms2.adaptive_noise:logical",
  ms_thr_ms2_min_fragments = "ms.thresholds.ms2.min_fragments:integer",
  ms_thr_ms2_art_pre = "ms.thresholds.ms2.artifact_min_prevalence:numeric",
  ms_thr_ms2_mas_art = "ms.thresholds.ms2.mask_recurring_artifacts:logical",
  ms_tol_mas_ppm_ms1 = "ms.tolerances.mass.ppm.ms1:numeric",
  ms_tol_mas_ppm_ms2 = "ms.tolerances.mass.ppm.ms2:numeric",
  ms_tol_mas_dal_ms1 = "ms.tolerances.mass.dalton.ms1:numeric",
  ms_tol_mas_dal_ms2 = "ms.tolerances.mass.dalton.ms2:numeric",
  ms_tol_rt_add = "ms.tolerances.rt.adducts:numeric",
  ms_tol_rt_lib = "ms.tolerances.rt.library:numeric",
  names_adduct = "names.adduct:character",
  names_compound_name = "names.compound_name:character",
  names_extension = "names.extension:logical",
  names_features = "names.features:character",
  names_filename = "names.filename:character",
  names_inchikey = "names.inchikey:character",
  names_lib = "names.libraries:character",
  names_mgf_ad = "names.mgf.adduct:character",
  names_mgf_ce = "names.mgf.collision_energy:character",
  names_mgf_ci = "names.mgf.compound_id:character",
  names_mgf_in = "names.mgf.inchi:character",
  names_mgf_io = "names.mgf.inchi_no_stereo:character",
  names_mgf_ik = "names.mgf.inchikey:character",
  names_mgf_il = "names.mgf.inchikey_connectivity_layer:character",
  names_mgf_na = "names.mgf.name:character",
  names_mgf_po = "names.mgf.polarity:character",
  names_mgf_rt = "names.mgf.retention_time:character",
  names_mgf_sm = "names.mgf.smiles:character",
  names_mgf_sn = "names.mgf.smiles_no_stereo:character",
  names_mgf_si = "names.mgf.spectrum_id:character",
  names_mgf_sp = "names.mgf.splash:character",
  names_mgf_sy = "names.mgf.synonyms:character",
  names_precursor = "names.precursor:character",
  names_rt_fea = "names.rt.features:character",
  names_rt_lib = "names.rt.library:character",
  names_smiles = "names.smiles:character",
  names_source = "names.source:character",
  names_target = "names.target:character",
  names_taxon = "names.taxon:character",
  org_fil_mod = "organisms.filter.mode:logical",
  org_fil_lev = "organisms.filter.level:character",
  org_fil_val = "organisms.filter.value:character",
  org_tax = "organisms.taxon:character",
  sim_met_ann = "similarities.methods.annotations:character",
  sim_met_edg = "similarities.methods.edges:character",
  sim_thr_ann = "similarities.thresholds.annotations:numeric",
  sim_thr_edg = "similarities.thresholds.edges:numeric",
  sim_thr_mat = "similarities.thresholds.matched_peaks:integer",
  too_met = "tools.metadata:character",
  too_net_spe_com = "tools.networks.spectral.components:character",
  too_net_spe_edg = "tools.networks.spectral.edges:character",
  too_sir_ver = "tools.sirius.version:integer",
  too_sir_max_analog_abs_mz_error = "tools.sirius.max_analog_abs_mz_error:numeric",
  too_tax_bio = "tools.taxonomies.biological:character",
  too_tax_che = "tools.taxonomies.chemical:character",
  units_rt = "units.rt:character",
  wei_glo_bio = "weights.global.biological:numeric",
  wei_glo_che = "weights.global.chemical:numeric",
  wei_glo_spe = "weights.global.spectral:numeric",
  wei_bio_01 = "weights.biological.domain:numeric",
  wei_bio_02 = "weights.biological.kingdom:numeric",
  wei_bio_03 = "weights.biological.phylum:numeric",
  wei_bio_04 = "weights.biological.class:numeric",
  wei_bio_05 = "weights.biological.order:numeric",
  wei_bio_06 = "weights.biological.infraorder:numeric",
  wei_bio_07 = "weights.biological.family:numeric",
  wei_bio_08 = "weights.biological.subfamily:numeric",
  wei_bio_09 = "weights.biological.tribe:numeric",
  wei_bio_10 = "weights.biological.subtribe:numeric",
  wei_bio_11 = "weights.biological.genus:numeric",
  wei_bio_12 = "weights.biological.subgenus:numeric",
  wei_bio_13 = "weights.biological.species:numeric",
  wei_bio_14 = "weights.biological.subspecies:numeric",
  wei_bio_15 = "weights.biological.variety:numeric",
  wei_bio_16 = "weights.biological.biota:numeric",
  sop_coverage_pseudocount = "weights.biological.sop_coverage_pseudocount:numeric",
  sop_coverage_min_rank = "weights.biological.sop_coverage_min_rank:character",
  sop_coverage_residual = "weights.biological.sop_coverage_residual:numeric",
  wei_che11 = "weights.chemical.cla.kingdom:numeric",
  wei_che_11 = "weights.chemical.cla.kingdom:numeric",
  wei_che12 = "weights.chemical.cla.superclass:numeric",
  wei_che_12 = "weights.chemical.cla.superclass:numeric",
  wei_che13 = "weights.chemical.cla.class:numeric",
  wei_che_13 = "weights.chemical.cla.class:numeric",
  wei_che14 = "weights.chemical.cla.parent:numeric",
  wei_che_14 = "weights.chemical.cla.parent:numeric",
  wei_che21 = "weights.chemical.npc.pathway:numeric",
  wei_che_21 = "weights.chemical.npc.pathway:numeric",
  wei_che22 = "weights.chemical.npc.superclass:numeric",
  wei_che_22 = "weights.chemical.npc.superclass:numeric",
  wei_che23 = "weights.chemical.npc.class:numeric",
  wei_che_23 = "weights.chemical.npc.class:numeric",
  compounds_names = "options.compounds_names:logical",
  force = "options.force:logical",
  high_evidence = "options.high_evidence:logical",
  remove_ties = "options.remove_ties:logical",
  rt_unit = "options.rt_unit:character",
  spectral_fusion = "options.spectral_fusion:character",
  summarize = "options.summarize:logical",
  use_zodiac = "options.use_zodiac:logical"
)

.modify_nested <- function(x, path, value) {
  if (length(path) == 1L) {
    # The file of a step is named after its source (`structural$gnps`)
    old <- x[[path]]
    if (is.list(old) && length(old) == 1L && !is.null(names(old))) {
      value <- stats::setNames(list(value), names(old))
    }
    x[[path]] <- value
    return(x)
  }
  elt <- x[[path[[1L]]]]
  x[[path[[1L]]]] <- .modify_nested(
    if (is.list(elt)) elt else list(),
    path[-1L],
    value
  )
  x
}

#' @title Parse command-line interface parameters
#'
#' @description Parses command-line interface (CLI) arguments and merges them
#'     into the parameter configuration structure. Uses a mapping system to
#'     translate CLI argument names to their corresponding nested paths in the
#'     parameters list, applying appropriate type conversions.
#'
#' @include validations_utils.R
#' @include validations_params.R
#'
#' @param arguments [list] Named list of CLI arguments from docopt or similar
#'     parser
#' @param parameters [list] Nested list of default parameters to be updated with
#'     CLI values
#'
#' @return Updated parameters list with CLI arguments merged in, maintaining
#'     the nested structure and applying type conversions
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Parse CLI arguments into parameters
#' library(docopt)
#' cli_args <- docopt(doc)
#' default_params <- load_yaml_files()$yamls_params
#'
#' # Merge CLI arguments with defaults
#' final_params <- parse_cli_params(
#'   arguments = cli_args,
#'   parameters = default_params
#' )
#' }
parse_cli_params <- function(arguments, parameters) {
  validate_list_or_vector(arguments, param_name = "arguments", min_length = 0)
  validate_list_or_vector(parameters, param_name = "parameters", min_length = 0)

  present <- intersect(names(.CLI_PARAM_SPECS), names(arguments))
  Reduce(
    function(cur_params, arg_name) {
      val <- arguments[[arg_name]]
      if (is.null(val)) {
        return(cur_params)
      }
      parts <- strsplit(.CLI_PARAM_SPECS[[arg_name]], ":", fixed = TRUE)[[1L]]
      path <- strsplit(parts[[1L]], ".", fixed = TRUE)[[1L]]
      converter <- .CLI_TYPE_CONVERTERS[[parts[[2L]]]]
      .modify_nested(cur_params, path, converter(val))
    },
    present,
    init = parameters
  )
}

#' Refuse the flags of a pipeline step script
#'
#' The step scripts run the `targets` pipeline, whose steps read their
#' parameters from the YAML files in a separate process and never see the
#' command line.
#' @noRd
.refuse_cli_flags <- function(args = commandArgs(trailingOnly = TRUE)) {
  if (length(args) > 0L) {
    cli::cli_abort(
      c(
        "Command line flags are not applied by this script",
        "x" = "Got: {.val {args}}",
        "i" = "Set the parameters in the YAML files of the cache instead"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  invisible(NULL)
}
