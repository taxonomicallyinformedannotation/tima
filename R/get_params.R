#' @title Get parameters
#'
#' @description This function retrieves and merges parameters for a workflow
#'     step,
#'     combining default parameters, user-specified YAML configurations, and
#' command-line arguments. It handles both regular and advanced parameter sets.
#'
#' @include get_default_paths.R
#' @include get_path.R
#' @include pkg_system_file.R
#' @include parse_cli_params.R
#' @include parse_yaml_params.R
#' @include logs_utils.R
#'
#' @param step Character string name of the workflow step (e.g.,
#'     "prepare_params",
#'     "annotate_masses"). Must match an available step in the package.
#'
#' @return Named list containing the merged parameters for the specified step
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' params <- get_params("prepare_params")
#' }
get_params <- function(step) {
  if (missing(step) || is.null(step)) {
    cli::cli_abort(
      "step name must be provided and non-empty",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (!is.character(step) || length(step) != 1L) {
    cli::cli_abort(
      "step must be a single character string, got {.val {class(step)}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (is.na(step) || !nzchar(step)) {
    cli::cli_abort(
      "step name must be provided and non-empty",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  paths <- get_default_paths()

  # Steps are defined by a default YAML; a docopt file exists only for
  # steps that also have a CLI script.
  available_steps <- c(
    "prepare_params",
    sub(
      pattern = "\\.yaml$",
      replacement = "",
      x = list.files(
        path = file.path(
          pkg_system_file(),
          get_path(paths$params$default$path)
        ),
        pattern = "\\.yaml$"
      )
    )
  )

  # Normalize step name (remove _advanced suffix for validation)
  step_normalized <- gsub(
    pattern = "_advanced",
    replacement = "",
    x = step,
    fixed = TRUE
  )

  if (!step_normalized %in% available_steps) {
    cli::cli_abort(
      c(
        "step does not exist",
        "x" = as.character(step),
        "i" = paste(utils::head(x = available_steps, n = 10L), collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  # Determine default parameter file path based on step type
  default_param_path <- if (step == "prepare_params") {
    file.path(
      pkg_system_file(),
      get_path(file.path(paths$params$prepare_params))
    )
  } else if (step == "prepare_params_advanced") {
    file.path(
      pkg_system_file(),
      get_path(file.path(paths$params$prepare_params_advanced))
    )
  } else {
    file.path(
      pkg_system_file(),
      get_path(file.path(paths$params$default$path, paste0(step, ".yaml")))
    )
  }

  if (!file.exists(default_param_path)) {
    cli::cli_abort(
      c(
        "default parameter file not found",
        "x" = as.character(step),
        "i" = default_param_path
      ),
      class = c("tima_runtime_error", "tima_error"),
      call = NULL
    )
  }

  docopt_path <- file.path(
    pkg_system_file("scripts/docopt"),
    paste0(step_normalized, ".txt")
  )

  docopt_text <- if (file.exists(docopt_path)) {
    tryCatch(
      readChar(
        con = docopt_path,
        nchars = file.info(docopt_path)$size
      ),
      error = function(e) {
        cli::cli_abort(
          c(
            "failed to read docopt file",
            "x" = conditionMessage(e)
          ),
          class = c("tima_runtime_error", "tima_error"),
          call = NULL
        )
      }
    )
  } else {
    NULL
  }

  # Check for user-specified parameters
  user_param_path <- file.path(
    get_path(paths$params$user$path),
    paste0(step_normalized, ".yaml")
  )

  # Adjust path for prepare_params steps
  if (step == "prepare_params" || step == "prepare_params_advanced") {
    user_param_path <- gsub(
      user_param_path,
      pattern = "user/",
      replacement = "",
      fixed = TRUE
    )
  }

  # Load and merge YAML parameters
  params <- if (file.exists(user_param_path)) {
    parse_yaml_params(def = default_param_path, usr = user_param_path)
  } else {
    parse_yaml_params(def = default_param_path, usr = default_param_path)
  }

  if (!is.list(params) || length(params) == 0L) {
    cli::cli_abort(
      c(
        "failed to load parameters for step",
        "x" = as.character(step)
      ),
      class = c("tima_runtime_error", "tima_error"),
      call = NULL
    )
  }

  if (is.null(docopt_text)) {
    return(params)
  }

  # Parse CLI arguments with error handling
  cli_args <- tryCatch(
    docopt::docopt(doc = docopt_text, version = paths$version),
    error = function(e) {
      if (length(commandArgs(trailingOnly = TRUE)) > 0L) {
        log_warn(
          "CLI argument parsing failed (%s); falling back to YAML defaults",
          e$message
        )
      } else {
        log_debug(
          "No CLI arguments provided or parsing failed, using defaults: %s",
          e$message
        )
      }
      list()
    }
  )

  params <- parse_cli_params(arguments = cli_args, parameters = params)

  params
}
