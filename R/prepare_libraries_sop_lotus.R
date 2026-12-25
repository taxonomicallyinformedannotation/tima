#' @title Prepare libraries of structure organism pairs LOTUS
#'
#' @description This function prepares the LOTUS.
#'     It standardizes columns, extracts 2D InChIKeys, rounds numeric values,
#'     and removes duplicates.
#'
#' @include columns_utils.R
#' @include export_params.R
#' @include get_params.R
#' @include round_reals.R
#' @include safe_fread.R
#' @include select_sop_columns.R
#' @include logs_utils.R
#' @include export_output.R
#'
#' @param input [character] Path to the raw LOTUS data file
#' @param output [character] Path for the prepared output file
#'
#' @return Character string path to the prepared structure-organism pairs
#'     library file
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' prepare_libraries_sop_lotus()
#' unlink("data", recursive = TRUE)
#' }
prepare_libraries_sop_lotus <- function(
  input = NULL,
  output = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_libraries_sop_lotus",
    paths = list(
      input = c("files", "libraries", "sop", "raw", "lotus"),
      output = c("files", "libraries", "sop", "prepared", "lotus")
    )
  )
  export_params(parameters = step_params, step = "prepare_libraries_sop_lotus")
  ctx <- log_operation("prepare_libraries_sop_lotus", input = input)

  if (file.exists(input)) {
    file_size <- file.info(input)$size
    log_debug(
      "Loading LOTUS database: %s (%s)",
      basename(input),
      format_bytes(file_size)
    )

    lotus_raw <- safe_fread(
      file = input,
      file_type = "LOTUS structure-organism pairs",
      na.strings = c("", "NA"),
      colClasses = "character"
    )
    lotus_prepared <- .standardize_sop_table(lotus_raw)
    rm(lotus_raw)

    log_complete(ctx, n_pairs = nrow(lotus_prepared))
  } else {
    log_warn(
      "LOTUS database not found at: %s",
      input
    )
    log_warn("Returning empty placeholder file")
    lotus_prepared <- fake_sop_columns()
  }

  export_output(x = lotus_prepared, file = output)

  output
}
