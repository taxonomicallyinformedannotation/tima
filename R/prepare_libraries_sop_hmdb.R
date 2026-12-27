#' @title Prepare libraries of structure organism pairs HMDB
#'
#' @description This function prepares HMDB (Human Metabolome Database)
#'     structure-organism pairs by parsing SDF files, extracting metadata,
#'     and formatting for TIMA annotation workflows.
#'
#' @include columns_utils.R
#' @include export_params.R
#' @include get_params.R
#' @include round_reals.R
#' @include select_sop_columns.R
#' @include prepare_libraries_sop_hmdb_like.R
#'
#' @param input [character] Path to HMDB SDF zip file
#' @param output [character] Path for prepared HMDB library
#'     output
#'
#' @return Character string path to prepared HMDB structure-organism pairs
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' prepare_libraries_sop_hmdb()
#' unlink("data", recursive = TRUE)
#' }
prepare_libraries_sop_hmdb <- function(
  input = NULL,
  output = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_libraries_sop_hmdb",
    paths = list(
      input = c("files", "libraries", "sop", "raw", "hmdb"),
      output = c("files", "libraries", "sop", "prepared", "hmdb")
    )
  )
  export_params(parameters = step_params, step = "prepare_libraries_sop_hmdb")
  prepare_libraries_sop_hmdb_like(
    input = input,
    output = output,
    source_name = "HMDB"
  )
}
