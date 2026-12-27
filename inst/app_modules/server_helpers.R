# Shiny server helpers and internal package bindings

.get_default_paths <- getFromNamespace("get_default_paths", "tima")
.create_dir <- getFromNamespace("create_dir", "tima")
.load_yaml_files <- getFromNamespace("load_yaml_files", "tima")
.get_params <- getFromNamespace("get_params", "tima")
.plan_mztab_app_outputs <- getFromNamespace("plan_mztab_app_outputs", "tima")
.log_trace <- getFromNamespace("log_trace", "tima")
.log_warn <- getFromNamespace("log_warn", "tima")
.replace_gnps_table_id <- getFromNamespace("replace_gnps_table_id", "tima")
.replace_id <- getFromNamespace("replace_id", "tima")

.RESULT_AND_STATUS_IDS <- c(
  "thankyou_msg",
  "error",
  "job_end",
  "results_mini",
  "results_filtered",
  "results_full",
  "results_mztab",
  "close"
)

.empty_to_null <- function(x) {
  if (is.null(x) || identical(x, "")) NULL else x
}

.has_upload <- function(upload) {
  !is.null(upload) && length(upload[[1L]]) > 0L && nzchar(upload[[1L]])
}

.hide_ids <- function(ids) {
  for (id in ids) {
    shinyjs::hide(id)
  }
}

.make_url_download <- function(filename_url, content_url = filename_url) {
  force(filename_url)
  force(content_url)
  shiny::downloadHandler(
    filename = basename(filename_url),
    content = function(file) {
      writeLines(readLines(content_url), file)
    }
  )
}

.register_result_download <- function(output, output_id, src_path) {
  force(src_path)
  output[[output_id]] <- shiny::downloadHandler(
    filename = basename(src_path),
    content = function(file) {
      ok <- file.copy(src_path, file, overwrite = TRUE)
      if (!ok) {
        cli::cli_abort(
          "failed to copy result file {.file {src_path}}",
          class = c("tima_runtime_error", "tima_error"),
          call = NULL
        )
      }
    }
  )
  shinyjs::show(output_id)
}

.stage_single_upload <- function(upload_df, dest_dir) {
  if (is.null(upload_df)) {
    return(NULL)
  }
  dest <- file.path(dest_dir, upload_df[[1L]])
  .create_dir(dest_dir)
  file.copy(from = upload_df[[4L]], to = dest, overwrite = TRUE)
  dest
}

.stage_multi_upload <- function(upload_df, dest_dir, default = NULL) {
  if (is.null(upload_df) || length(upload_df[[1L]]) == 0L) {
    return(default)
  }
  dest_paths <- file.path(dest_dir, basename(upload_df[[1L]]))
  .create_dir(dest_dir)
  file.copy(from = upload_df[[4L]], to = dest_paths, overwrite = TRUE)
  dest_paths
}

# Newest result table of each tier, named "full", "filtered" and "mini"
.latest_result_files <- function(dir) {
  files <- list.files(
    path = dir,
    pattern = "[.]tsv$",
    full.names = TRUE,
    recursive = TRUE
  )
  files <- files[order(file.mtime(files), decreasing = TRUE)]
  names(files) <- ifelse(
    grepl("_(filtered|mini)[.]tsv$", files),
    sub("^.*_(filtered|mini)[.]tsv$", "\\1", files),
    "full"
  )
  files[!duplicated(names(files))]
}
