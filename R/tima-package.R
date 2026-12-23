#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:topic_0154 Small molecules
#' @concept EDAM:topic_2258 Cheminformatics
#' @concept EDAM:topic_0637 Taxonomy
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:topic_0769 Workflows
#' @concept EDAM:operation_3803 Natural product identification
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @useDynLib tima, .registration = TRUE
#' @importFrom lifecycle deprecated
## usethis namespace: end
NULL

.datatable.aware <- TRUE

.onLoad <- function(libname, pkgname) {
  # Logging and Python/RDKit are initialized on first use, not at load.
  invisible()
}

.onAttach <- function(libname, pkgname) {
  packageStartupMessage(
    sprintf("Welcome to %s v%s", pkgname, utils::packageVersion(pkgname))
  )
}
