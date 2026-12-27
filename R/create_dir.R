#' @title Create directory
#'
#' @description This function creates a directory at the specified path
#'     if it does not already exist. Handles both directory paths and
#'     file paths (extracting the directory component). Includes validation
#'     for write permissions.
#'
#' @include validations_utils.R
#' @include logs_utils.R
#' @include validations_params.R
#'
#' @param export Character string path to the directory or file path
#'     from which to extract and create the directory
#'
#' @return NULL (invisibly). Creates directory as a side effect.
#'
#' @noRd
create_dir <- function(export) {
  validate_character(
    value = export,
    param_name = "export",
    allow_null = FALSE,
    allow_empty = FALSE
  )

  # Path length sanity check
  if (nchar(export) > MAX_PATH_LENGTH) {
    log_warn(
      "Path length (%d) exceeds typical OS maximum (%d). This may cause issues on some systems.",
      nchar(export),
      MAX_PATH_LENGTH
    )
  }

  dirname_path <- extract_directory_path(export)

  ensure_directory_exists(dirname_path)

  verify_directory_writable(dirname_path)

  invisible(NULL)
}

#' Extract directory path from file or directory path
#' @noRd
extract_directory_path <- function(path) {
  # Determine if this is a file path or directory path
  # Check for file extension (contains dot in basename)
  basename_part <- basename(path)
  has_extension <- grepl("\\.[^.]+$", basename_part) && !endsWith(path, "/")

  if (has_extension) {
    dirname(path)
  } else {
    path
  }
}

#' Ensure directory exists, creating it if necessary
#' @noRd
ensure_directory_exists <- function(dir_path) {
  if (dir.exists(dir_path)) {
    return(invisible(TRUE))
  }

  created <- tryCatch(
    {
      ok <- dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
      if (isTRUE(ok) || dir.exists(dir_path)) {
        log_debug("Created directory: %s", dir_path)
        TRUE
      } else {
        log_error("Failed to create directory: %s", dir_path)
        FALSE
      }
    },
    error = function(e) {
      log_error("Failed to create directory: %s", dir_path)
      log_debug("Error: %s", conditionMessage(e))
      FALSE
    }
  )

  if (!created) {
    .abort_text(
      c(
        "could not create directory",
        "x" = dir_path,
        "i" = "please check permissions and ensure parent path exists"
      ),
      class = c("tima_runtime_error", "tima_error"),
      call = NULL
    )
  }

  invisible(TRUE)
}

#' Rename a file, replacing an existing one
#' @noRd
move_file <- function(from, to) {
  if (!suppressWarnings(file.rename(from, to))) {
    .abort_text(
      c("could not write file", "x" = to),
      class = c("tima_runtime_error", "tima_error"),
      call = NULL
    )
  }
  invisible(to)
}

#' Verify that a directory is writable
#' @noRd
verify_directory_writable <- function(dir_path) {
  if (!dir.exists(dir_path)) {
    log_warn(
      "Directory does not exist for write verification: %s",
      dir_path
    )
    return(invisible(FALSE))
  }

  # Test write permission by trying to create a temp file
  test_file <- file.path(
    dir_path,
    paste0(TEMP_FILE_PREFIX, Sys.getpid())
  )

  if (!file.create(test_file, showWarnings = FALSE)) {
    log_warn(
      "Directory exists but may not be writable: %s. This may cause failures in Docker/restricted environments.",
      dir_path
    )
    return(invisible(FALSE))
  }

  write_ok <- tryCatch(
    {
      writeLines("test", test_file)
      unlink(test_file, force = TRUE)
      TRUE
    },
    error = function(e) {
      unlink(test_file, force = TRUE)
      log_warn(
        "Directory exists but may not be writable: %s. This may cause failures in Docker/restricted environments.",
        dir_path
      )
      log_debug("Write test error: %s", conditionMessage(e))
      FALSE
    }
  )

  invisible(write_ok)
}

#' Resolve package file paths via system.file()
#' @noRd
pkg_system_file <- function(..., package = "tima") {
  system.file(..., package = package)
}

.move_file_rename <- function(from, to) {
  file.rename(from, to)
}

.move_file_copy <- function(from, to, overwrite = TRUE) {
  file.copy(from = from, to = to, overwrite = overwrite)
}

#' Move file safely across filesystems
#' @noRd
move_file_safely <- function(from, to) {
  if (!file.exists(from)) {
    return(FALSE)
  }

  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)

  renamed <- .move_file_rename(from, to)
  if (isTRUE(renamed)) {
    return(TRUE)
  }

  copied <- .move_file_copy(from = from, to = to, overwrite = TRUE)
  if (!isTRUE(copied) || !file.exists(to)) {
    return(FALSE)
  }

  unlink(from)
  TRUE
}
