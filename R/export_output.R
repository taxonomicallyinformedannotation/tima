#' @title Export data frame to file
#'
#' @description Exports a data frame to a tab-delimited file with automatic
#'     directory creation and optional gzip compression. Provides progress
#'     logging for large datasets. The file gets its name only once it is
#'     complete: several steps reuse the outputs they find.
#'
#' @include create_dir.R
#' @include logs_utils.R
#' @include validations_utils.R
#' @include validations_params.R
#'
#' @param x [data.frame] Data frame or tibble to export
#' @param file [character] Path to the output file. File
#'     extension
#'     determines compression (.gz for gzip compression).
#'
#' @return Character string path to the exported file (invisibly)
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' df <- data.frame(id = 1:100, value = rnorm(100))
#' export_output(df, "output/data.tsv")
#' export_output(df, "output/data.tsv.gz") # Compressed
#' unlink("output", recursive = TRUE)
#' }
export_output <- function(x, file) {
  validate_character(file, param_name = "file", allow_empty = FALSE)
  validate_dataframe(x, param_name = "x")

  ensure_directory_exists(dirname(file))
  part <- paste0(file, ".part")
  on.exit(unlink(part, force = TRUE), add = TRUE)

  nrows <- nrow(x)
  ncols <- ncol(x)

  log_debug(
    "Exporting %s rows x %d columns to: %s",
    format_count(nrows),
    ncols,
    basename(file)
  )

  compress_method <- if (grepl("\\.gz$", file, ignore.case = TRUE)) {
    "gzip"
  } else {
    "none"
  }

  ctx <- log_operation("export_output", file = file, n_rows = nrows)

  tryCatch(
    {
      tidytable::fwrite(
        x = x,
        file = part,
        sep = "\t",
        na = "",
        compress = compress_method,
        showProgress = FALSE
      )
      move_file(part, file)

      file_size <- file.info(file)$size
      log_complete(ctx, size_bytes = file_size)
    },
    error = function(e) {
      log_error("Export failed: %s", conditionMessage(e))
      .abort_text(
        c(
          "failed to export data",
          "x" = file,
          "i" = conditionMessage(e)
        ),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )

  invisible(file)
}

#' Whether output files exist and are at least as recent as their inputs
#'
#' Inputs that do not exist are ignored.
#' @noRd
.is_up_to_date <- function(output, input) {
  input <- input[file.exists(input %||% character(0L))]
  all(file.exists(output)) &&
    (length(input) == 0L ||
      min(file.mtime(output)) >= max(file.mtime(input)))
}
