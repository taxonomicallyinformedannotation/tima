#' @title Get parameters
#'
#' @description This function retrieves and merges parameters for a workflow
#'     step,
#'     combining default parameters, user-specified YAML configurations, and
#' command-line arguments. It handles both regular and advanced parameter sets.
#'
#' @include get_default_paths.R
#' @include get_path.R
#' @include create_dir.R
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
    paste0(step, ".yaml")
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
    docopt::docopt(
      doc = docopt_text,
      version = paths$version %||% as.character(utils::packageVersion("tima"))
    ),
    error = function(e) {
      cli::cli_abort(
        c(
          "CLI argument parsing failed for step {.val {step}}",
          "x" = "{conditionMessage(e)}"
        ),
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
  )

  params <- parse_cli_params(arguments = cli_args, parameters = params)

  params
}

#' Pluck a nested value from a list by character key path
#'
#' @param x A nested list (or `NULL`).
#' @param path Character vector of keys to traverse sequentially.
#'
#' @return The nested value, or `NULL` if any intermediate element is missing
#'   or not a list.
#' @noRd
.pluck_path <- function(x, path) {
  cur <- x
  for (key in path) {
    if (is.null(cur) || !is.list(cur)) {
      return(NULL)
    }
    cur <- cur[[key]]
  }
  cur
}

#' Resolve missing formal arguments from a single `get_params()` read
#'
#' Checks which named arguments in `paths` were omitted by the caller in `env`.
#' If none were omitted, returns `NULL` without calling `get_params()`.
#' Otherwise calls `get_params(step = step)` once, assigns each omitted argument
#' in `env`, and returns the loaded parameter list for optional reuse (for
#' example by `export_params()`). Explicitly passed `NULL` values are preserved.
#'
#' @param step Character scalar workflow step name passed to `get_params()`.
#' @param paths Named list mapping argument names to character key paths inside
#'   the step parameter list.
#' @param env Calling function evaluation frame (default: `parent.frame()`).
#'
#' @return The loaded parameter list if at least one argument was missing, or
#'   `NULL` if all arguments were supplied by the caller.
#' @noRd
.resolve_step_defaults <- function(step, paths, env = parent.frame()) {
  arg_names <- names(paths)
  is_missing <- vapply(
    arg_names,
    function(nm) eval(call("missing", as.symbol(nm)), envir = env),
    logical(1L)
  )
  if (!any(is_missing)) {
    return(NULL)
  }
  params <- get_params(step = step)
  for (nm in arg_names[is_missing]) {
    assign(nm, .pluck_path(params, paths[[nm]]), envir = env)
  }
  params
}
