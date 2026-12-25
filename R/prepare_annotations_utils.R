#' Shared internal helpers for annotation preparation steps
#'
#' @include coerce_utils.R
#' @include export_output.R
#' @include export_params.R
#' @include get_params.R
#' @include safe_fread.R
#' @include validations_params.R
#' @include validations_utils.R
#'
#' @name prepare_annotations_utils
#' @keywords internal
NULL

#' Validate the four standard structure-library paths
#' @keywords internal
.validate_structure_files <- function(
  str_stereo,
  str_met,
  str_tax_cla,
  str_tax_npc,
  missing_header = NULL
) {
  str_files <- list(
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  )
  if (!is.null(missing_header)) {
    validate_all_single_strings(str_files, "Structure file parameter(s)")
    str_vec <- unlist(str_files)
    missing <- str_vec[!file.exists(str_vec)]
    if (length(missing) > 0L) {
      .abort_text(
        c(missing_header, "x" = paste(missing, collapse = ", ")),
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
    return(invisible(TRUE))
  }
  validate_file_existence(file_list = str_files, allow_null = FALSE)
}

#' Check whether annotation input resolves to one or more existing file paths
#' @keywords internal
.has_existing_input_files <- function(input) {
  if (is.null(input) || length(input) == 0L) {
    return(FALSE)
  }
  paths <- unlist(input, use.names = FALSE)
  if (!is.character(paths) || length(paths) == 0L) {
    return(FALSE)
  }
  if (anyNA(paths) || !all(nzchar(paths))) {
    return(FALSE)
  }
  missing <- paths[!file.exists(paths)]
  if (length(missing) > 0L && length(missing) < length(paths)) {
    log_warn(
      "Annotation file(s) not found, the others are not used either: %s",
      paste(missing, collapse = ", ")
    )
  }
  length(missing) == 0L
}

#' Read one or more tabular annotation files as character columns and bind rows
#' @keywords internal
.read_annotation_tables <- function(input, file_label) {
  tables <- Map(
    function(path, idx) {
      safe_fread(
        file = path,
        file_type = paste0(file_label, " ", idx),
        na.strings = c("", "NA"),
        colClasses = "character"
      )
    },
    input,
    seq_along(input)
  )
  tidytable::bind_rows(tables)
}

#' Pick the first matching column from a data frame as character
#' @keywords internal
.pick_first_col <- function(df, candidates, default = NA_character_) {
  hit <- candidates[candidates %in% names(df)]
  if (length(hit) == 0L) {
    return(rep.int(default, nrow(df)))
  }
  as.character(df[[hit[[1L]]]])
}

#' Extract connectivity and no-stereo layers from InChIKey-formatted strings
#' @keywords internal
.extract_inchikey_parts <- function(x) {
  n <- length(x)
  clean <- trimws(as.character(x))
  full_mask <- !is.na(clean) &
    grepl("^[A-Z]{14}-[A-Z]{10}-[A-Z]$", clean, perl = TRUE)
  conn_mask <- full_mask |
    (!is.na(clean) & grepl("^[A-Z]{14}$", clean, perl = TRUE))

  connectivity <- rep.int(NA_character_, n)
  no_stereo <- rep.int(NA_character_, n)
  if (any(conn_mask)) {
    connectivity[conn_mask] <- substr(clean[conn_mask], 1L, 14L)
  }
  if (any(full_mask)) {
    no_stereo[full_mask] <- paste0(
      connectivity[full_mask],
      "-",
      substr(clean[full_mask], 27L, 27L)
    )
  }
  list(connectivity = connectivity, no_stereo = no_stereo)
}

#' Persist step parameters and write prepared annotations
#' @keywords internal
.export_prepared_annotations <- function(table, output, step, params) {
  export_params(
    parameters = params,
    step = step
  )
  export_output(x = table, file = output[[1L]])
  output[[1L]]
}
