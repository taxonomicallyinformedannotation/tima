#' @title Prepare workflow parameters
#'
#' @description Prepares and validates main parameters for the TIMA workflow.
#'     Loads YAML configuration files, extracts all parameters, and sets up
#'     the parameter structure for downstream analysis steps.
#'
#' @family preparation
#'
#' @export
#'
#' @include create_dir.R
#' @include export_params.R
#' @include get_params.R
#' @include load_yaml_files.R
#' @include prepare_params_helpers.R
#' @include validations_utils.R
#' @include validations_params.R
#'
#' @param params_small [list] List of basic parameters for the workflow
#' @param params_advanced [list] List of advanced parameters for the workflow
#' @param step [character] Workflow step identifier (default: NA)
#'
#' @return Character vector of paths to YAML files containing prepared
#'     parameters
#'
#' @examples
#' \dontrun{
#' # Prepare parameters for TIMA workflow
#' param_files <- prepare_params(
#'   params_small = get_params(step = "prepare_params"),
#'   params_advanced = get_params(step = "prepare_params_advanced")
#' )
#'
#' # Parameters are exported to timestamped files
#' # and can be loaded later for reproducibility
#' }
prepare_params <- function(
  params_small = NULL,
  params_advanced = NULL,
  step = NA
) {
  if (missing(params_small)) {
    params_small <- get_params(step = "prepare_params")
  }
  if (missing(params_advanced)) {
    params_advanced <- get_params(step = "prepare_params_advanced")
  }
  validate_list_or_vector(
    params_small,
    param_name = "params_small",
    min_length = 1
  )
  validate_list_or_vector(
    params_advanced,
    param_name = "params_advanced",
    min_length = 1
  )

  yaml_data <- load_yaml_files()
  cfg <- .prepare_params_extract_inputs(params_small, params_advanced)
  yamls_params <- yaml_data$yamls_params |>
    .prepare_params_apply_step_overrides(cfg = cfg) |>
    .prepare_params_resolve_ids(
      params_small = cfg$small,
      params_advanced = cfg$adv
    )

  .prepare_params_export_yamls(yamls_params, yaml_data, step)
}
