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

  # Each mapping specifies: path (nested list location) and type (conversion
  # function)
  mappings <- list(
    ann_can_bes = list(
      path = c("annotations", "candidates", "best_percentile"),
      type = as.numeric
    ),
    ann_can_fin = list(
      path = c("annotations", "candidates", "final"),
      type = as.integer
    ),
    ann_can_nei = list(
      path = c("annotations", "candidates", "neighbors"),
      type = as.integer
    ),
    ann_can_sam = list(
      path = c("annotations", "candidates", "samples"),
      type = as.integer
    ),
    ann_ms1only = list(path = c("annotations", "ms1only"), type = as.logical),
    ann_ms2_app = list(
      path = c("annotations", "ms2approx"),
      type = as.logical
    ),
    ann_thr_con = list(
      path = c("annotations", "thresholds", "consistency"),
      type = as.numeric
    ),
    ann_thr_ms1_bio = list(
      path = c("annotations", "thresholds", "ms1", "biological"),
      type = as.numeric
    ),
    ann_thr_ms1_che = list(
      path = c("annotations", "thresholds", "ms1", "chemical"),
      type = as.numeric
    ),
    ann_thr_ms1_con = list(
      path = c("annotations", "thresholds", "ms1", "condition"),
      type = as.character
    ),
    fil_pat = list(path = c("files", "pattern"), type = as.character),
    fil_ann_raw_spe = list(
      path = c("files", "annotations", "raw", "spectral", "spectral"),
      type = as.character
    ),
    fil_ann_raw_spe_gnp = list(
      path = c("files", "annotations", "raw", "spectral", "gnps"),
      type = as.character
    ),
    fil_ann_raw_spe_mzm = list(
      path = c("files", "annotations", "raw", "spectral", "mzmine"),
      type = as.character
    ),
    fil_ann_raw_spe_spe = list(
      path = c("files", "annotations", "raw", "spectral", "spectral"),
      type = as.character
    ),
    fil_ann_raw_sir = list(
      path = c("files", "annotations", "raw", "sirius"),
      type = as.character
    ),
    fil_ann_fil = list(
      path = c("files", "annotations", "filtered"),
      type = as.character
    ),
    fil_ann_pre_can = list(
      path = c("files", "annotations", "prepared", "canopus"),
      type = as.character
    ),
    fil_ann_pre_for = list(
      path = c("files", "annotations", "prepared", "formula"),
      type = as.character
    ),
    fil_ann_pre_str = list(
      path = c("files", "annotations", "prepared", "structural"),
      type = as.character
    ),
    fil_ann_pro = list(
      path = c("files", "annotations", "processed"),
      type = as.character
    ),
    fil_fea_raw = list(
      path = c("files", "features", "raw"),
      type = as.character
    ),
    fil_fea_pre = list(
      path = c("files", "features", "prepared"),
      type = as.character
    ),
    fil_lib_sop_raw_clo = list(
      path = c("files", "libraries", "sop", "raw", "closed"),
      type = as.character
    ),
    fil_lib_sop_raw_ecm = list(
      path = c("files", "libraries", "sop", "raw", "ecmdb"),
      type = as.character
    ),
    fil_lib_sop_raw_hmd = list(
      path = c("files", "libraries", "sop", "raw", "hmdb"),
      type = as.character
    ),
    fil_lib_sop_raw_lot = list(
      path = c("files", "libraries", "sop", "raw", "lotus"),
      type = as.character
    ),
    fil_lib_sop_pre = list(
      path = c("files", "libraries", "sop", "prepared"),
      type = as.character
    ),
    fil_lib_spe_neg = list(
      path = c("files", "libraries", "spectral", "neg"),
      type = as.character
    ),
    fil_lib_spe_pos = list(
      path = c("files", "libraries", "spectral", "pos"),
      type = as.character
    ),
    fil_lib_spe_raw = list(
      path = c("files", "libraries", "spectral", "raw"),
      type = as.character
    ),
    fil_lib_tem_exp_csv = list(
      path = c("files", "libraries", "temporal", "exp", "csv"),
      type = as.character
    ),
    fil_lib_tem_exp_mgf_neg = list(
      path = c("files", "libraries", "temporal", "exp", "mgf", "neg"),
      type = as.character
    ),
    fil_lib_tem_exp_mgf_pos = list(
      path = c("files", "libraries", "temporal", "exp", "mgf", "pos"),
      type = as.character
    ),
    fil_lib_tem_is_csv = list(
      path = c("files", "libraries", "temporal", "is", "csv"),
      type = as.character
    ),
    fil_lib_tem_is_mgf_neg = list(
      path = c("files", "libraries", "temporal", "is", "mgf", "neg"),
      type = as.character
    ),
    fil_lib_tem_is_mgf_pos = list(
      path = c("files", "libraries", "temporal", "is", "mgf", "pos"),
      type = as.character
    ),
    fil_lib_tem_pre = list(
      path = c("files", "libraries", "temporal", "prepared"),
      type = as.character
    ),
    fil_net_spe_edg_raw = list(
      path = c("files", "networks", "spectral", "edges", "raw"),
      type = as.character
    ),
    fil_net_spe_edg_pre = list(
      path = c("files", "networks", "spectral", "edges", "prepared"),
      type = as.character
    ),
    fil_net_spe_com_raw = list(
      path = c("files", "networks", "spectral", "components", "raw"),
      type = as.character
    ),
    fil_net_spe_com_pre = list(
      path = c("files", "networks", "spectral", "components", "prepared"),
      type = as.character
    ),
    fil_met_raw = list(
      path = c("files", "metadata", "raw"),
      type = as.character
    ),
    fil_met_pre = list(
      path = c("files", "metadata", "prepared"),
      type = as.character
    ),
    fil_spe_raw = list(
      path = c("files", "spectral", "raw"),
      type = as.character
    ),
    gnps_id = list(path = c("gnps", "id"), type = as.character),
    gnps_workflow = list(path = c("gnps", "workflow"), type = as.character),
    ms_add_neg = list(path = c("ms", "adducts", "neg"), type = as.character),
    ms_add_pos = list(path = c("ms", "adducts", "pos"), type = as.character),
    ms_clu = list(
      path = c("ms", "clusters"),
      type = function(x) {
        unique(trimws(unlist(strsplit(as.character(x), ",", fixed = TRUE))))
      }
    ),
    ms_sol = list(
      path = c("ms", "solvents"),
      type = function(x) {
        unique(trimws(unlist(strsplit(as.character(x), ",", fixed = TRUE))))
      }
    ),
    ms_neu = list(path = c("ms", "neutral_losses"), type = as.character),
    ms_pol = list(path = c("ms", "polarity"), type = as.character),
    ms_thr_ms2_int = list(
      path = c("ms", "thresholds", "ms2", "intensity"),
      type = as.numeric
    ),
    ms_thr_ms2_min_fragments = list(
      path = c("ms", "thresholds", "ms2", "min_fragments"),
      type = as.integer
    ),
    ms_tol_mas_ppm_ms1 = list(
      path = c("ms", "tolerances", "mass", "ppm", "ms1"),
      type = as.numeric
    ),
    ms_tol_mas_ppm_ms2 = list(
      path = c("ms", "tolerances", "mass", "ppm", "ms2"),
      type = as.numeric
    ),
    ms_tol_mas_dal_ms1 = list(
      path = c("ms", "tolerances", "mass", "dalton", "ms1"),
      type = as.numeric
    ),
    ms_tol_mas_dal_ms2 = list(
      path = c("ms", "tolerances", "mass", "dalton", "ms2"),
      type = as.numeric
    ),
    ms_tol_rt_add = list(
      path = c("ms", "tolerances", "rt", "adducts"),
      type = as.numeric
    ),
    ms_tol_rt_lib = list(
      path = c("ms", "tolerances", "rt", "library"),
      type = as.numeric
    ),
    names_adduct = list(path = c("names", "adduct"), type = as.character),
    names_compound_name = list(
      path = c("names", "compound_name"),
      type = as.character
    ),
    names_extension = list(path = c("names", "extension"), type = as.character),
    names_features = list(path = c("names", "features"), type = as.character),
    names_filename = list(path = c("names", "filename"), type = as.character),
    names_inchikey = list(path = c("names", "inchikey"), type = as.character),
    names_lib = list(path = c("names", "libraries"), type = as.character),
    names_mgf_ad = list(
      path = c("names", "mgf", "adduct"),
      type = as.character
    ),
    names_mgf_ce = list(
      path = c("names", "mgf", "collision_energy"),
      type = as.character
    ),
    names_mgf_ci = list(
      path = c("names", "mgf", "compound_id"),
      type = as.character
    ),
    names_mgf_in = list(path = c("names", "mgf", "inchi"), type = as.character),
    names_mgf_io = list(
      path = c("names", "mgf", "inchi_no_stereo"),
      type = as.character
    ),
    names_mgf_ik = list(
      path = c("names", "mgf", "inchikey"),
      type = as.character
    ),
    names_mgf_il = list(
      path = c("names", "mgf", "inchikey_connectivity_layer"),
      type = as.character
    ),
    names_mgf_na = list(path = c("names", "mgf", "name"), type = as.character),
    names_mgf_po = list(
      path = c("names", "mgf", "polarity"),
      type = as.character
    ),
    names_mgf_rt = list(
      path = c("names", "mgf", "retention_time"),
      type = as.character
    ),
    names_mgf_sm = list(
      path = c("names", "mgf", "smiles"),
      type = as.character
    ),
    names_mgf_sn = list(
      path = c("names", "mgf", "smiles_no_stereo"),
      type = as.character
    ),
    names_mgf_si = list(
      path = c("names", "mgf", "spectrum_id"),
      type = as.character
    ),
    names_mgf_sp = list(
      path = c("names", "mgf", "splash"),
      type = as.character
    ),
    names_mgf_sy = list(
      path = c("names", "mgf", "synonyms"),
      type = as.character
    ),
    names_precursor = list(path = c("names", "precursor"), type = as.character),
    names_rt_fea = list(
      path = c("names", "rt", "features"),
      type = as.character
    ),
    names_rt_lib = list(
      path = c("names", "rt", "library"),
      type = as.character
    ),
    names_smiles = list(path = c("names", "smiles"), type = as.character),
    names_source = list(path = c("names", "source"), type = as.character),
    names_target = list(path = c("names", "target"), type = as.character),
    names_taxon = list(path = c("names", "taxon"), type = as.character),
    org_fil_mod = list(
      path = c("organisms", "filter", "mode"),
      type = as.logical
    ),
    org_fil_lev = list(
      path = c("organisms", "filter", "level"),
      type = as.character
    ),
    org_fil_val = list(
      path = c("organisms", "filter", "value"),
      type = as.character
    ),
    org_tax = list(path = c("organisms", "taxon"), type = as.character),
    sim_met_ann = list(
      path = c("similarities", "methods", "annotations"),
      type = as.character
    ),
    sim_met_edg = list(
      path = c("similarities", "methods", "edges"),
      type = as.character
    ),
    sim_thr_ann = list(
      path = c("similarities", "thresholds", "annotations"),
      type = as.numeric
    ),
    sim_thr_edg = list(
      path = c("similarities", "thresholds", "edges"),
      type = as.numeric
    ),
    sim_thr_mat = list(
      path = c("similarities", "thresholds", "matched_peaks"),
      type = as.integer
    ),
    too_met = list(path = c("tools", "metadata"), type = as.character),
    too_net_spe_com = list(
      path = c("tools", "networks", "spectral", "components"),
      type = as.character
    ),
    too_net_spe_edg = list(
      path = c("tools", "networks", "spectral", "edges"),
      type = as.character
    ),
    too_sir_ver = list(
      path = c("tools", "sirius", "version"),
      type = as.integer
    ),
    too_sir_max_analog_abs_mz_error = list(
      path = c("tools", "sirius", "max_analog_abs_mz_error"),
      type = as.numeric
    ),
    too_tax_bio = list(
      path = c("tools", "taxonomies", "biological"),
      type = as.character
    ),
    too_tax_che = list(
      path = c("tools", "taxonomies", "chemical"),
      type = as.character
    ),
    units_rt = list(path = c("units", "rt"), type = as.character),
    wei_glo_bio = list(
      path = c("weights", "global", "biological"),
      type = as.numeric
    ),
    wei_glo_che = list(
      path = c("weights", "global", "chemical"),
      type = as.numeric
    ),
    wei_glo_spe = list(
      path = c("weights", "global", "spectral"),
      type = as.numeric
    ),
    wei_bio_01 = list(
      path = c("weights", "biological", "domain"),
      type = as.numeric
    ),
    wei_bio_02 = list(
      path = c("weights", "biological", "kingdom"),
      type = as.numeric
    ),
    wei_bio_03 = list(
      path = c("weights", "biological", "phylum"),
      type = as.numeric
    ),
    wei_bio_04 = list(
      path = c("weights", "biological", "class"),
      type = as.numeric
    ),
    wei_bio_05 = list(
      path = c("weights", "biological", "order"),
      type = as.numeric
    ),
    wei_bio_06 = list(
      path = c("weights", "biological", "infraorder"),
      type = as.numeric
    ),
    wei_bio_07 = list(
      path = c("weights", "biological", "family"),
      type = as.numeric
    ),
    wei_bio_08 = list(
      path = c("weights", "biological", "subfamily"),
      type = as.numeric
    ),
    wei_bio_09 = list(
      path = c("weights", "biological", "tribe"),
      type = as.numeric
    ),
    wei_bio_10 = list(
      path = c("weights", "biological", "subtribe"),
      type = as.numeric
    ),
    wei_bio_11 = list(
      path = c("weights", "biological", "genus"),
      type = as.numeric
    ),
    wei_bio_12 = list(
      path = c("weights", "biological", "subgenus"),
      type = as.numeric
    ),
    wei_bio_13 = list(
      path = c("weights", "biological", "species"),
      type = as.numeric
    ),
    wei_bio_14 = list(
      path = c("weights", "biological", "subspecies"),
      type = as.numeric
    ),
    wei_bio_15 = list(
      path = c("weights", "biological", "variety"),
      type = as.numeric
    ),
    wei_bio_16 = list(
      path = c("weights", "biological", "biota"),
      type = as.numeric
    ),
    wei_che11 = list(
      path = c("weights", "chemical", "cla", "kingdom"),
      type = as.numeric
    ),
    wei_che_11 = list(
      path = c("weights", "chemical", "cla", "kingdom"),
      type = as.numeric
    ),
    wei_che12 = list(
      path = c("weights", "chemical", "cla", "superclass"),
      type = as.numeric
    ),
    wei_che_12 = list(
      path = c("weights", "chemical", "cla", "superclass"),
      type = as.numeric
    ),
    wei_che13 = list(
      path = c("weights", "chemical", "cla", "class"),
      type = as.numeric
    ),
    wei_che_13 = list(
      path = c("weights", "chemical", "cla", "class"),
      type = as.numeric
    ),
    wei_che14 = list(
      path = c("weights", "chemical", "cla", "parent"),
      type = as.numeric
    ),
    wei_che_14 = list(
      path = c("weights", "chemical", "cla", "parent"),
      type = as.numeric
    ),
    wei_che21 = list(
      path = c("weights", "chemical", "npc", "pathway"),
      type = as.numeric
    ),
    wei_che_21 = list(
      path = c("weights", "chemical", "npc", "pathway"),
      type = as.numeric
    ),
    wei_che22 = list(
      path = c("weights", "chemical", "npc", "superclass"),
      type = as.numeric
    ),
    wei_che_22 = list(
      path = c("weights", "chemical", "npc", "superclass"),
      type = as.numeric
    ),
    wei_che23 = list(
      path = c("weights", "chemical", "npc", "class"),
      type = as.numeric
    ),
    wei_che_23 = list(
      path = c("weights", "chemical", "npc", "class"),
      type = as.numeric
    ),
    compounds_names = list(
      path = c("options", "compounds_names"),
      type = as.logical
    ),
    force = list(path = c("options", "force"), type = as.logical),
    high_evidence = list(
      path = c("options", "high_evidence"),
      type = as.logical
    ),
    remove_ties = list(path = c("options", "remove_ties"), type = as.logical),
    spectral_fusion = list(
      path = c("options", "spectral_fusion"),
      type = as.character
    ),
    summarize = list(path = c("options", "summarize"), type = as.logical),
    use_zodiac = list(path = c("options", "use_zodiac"), type = as.logical)
  )

  # Helper: recursively set a value in a nested list
  .modify_nested <- function(x, path, value) {
    if (length(path) == 1L) {
      x[[path]] <- value
    } else {
      elt <- x[[path[1L]]]
      x[[path[1L]]] <- .modify_nested(
        if (is.list(elt)) elt else list(),
        path[-1L],
        value
      )
    }
    x
  }

  Reduce(
    function(cur_params, arg_name) {
      if (!is.null(arguments[[arg_name]])) {
        .modify_nested(
          cur_params,
          mappings[[arg_name]]$path,
          mappings[[arg_name]]$type(arguments[[arg_name]])
        )
      } else {
        cur_params
      }
    },
    names(mappings),
    init = parameters
  )
}
