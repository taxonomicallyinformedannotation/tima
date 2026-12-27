#' @title Prepare annotations SIRIUS
#'
#' @description Prepares SIRIUS annotation results (structure predictions,
#'     CANOPUS chemical classifications, and formula predictions) by harmonizing
#'     formats across SIRIUS versions (v5/v6), standardizing column names, and
#'     integrating with structure metadata.
#'
#' @details
#' This function:
#' \itemize{
#'   \item Validates inputs (version, paths, file existence).
#' \item Loads SIRIUS output files (CANOPUS, formulas, structures, denovo,
#'     spectral matches).
#'   \item Harmonizes column names across SIRIUS v5 and v6.
#'   \item Joins with structure metadata (stereochemistry, names, taxonomy).
#' \item Splits results into three output files: annotations, CANOPUS, formulas.
#'   \item Exports parameters and results.
#' }
#'
#' If the input directory does not exist, returns an empty template with
#'     expected
#' columns to ensure downstream compatibility.
#'
#' @include columns_utils.R
#' @include get_params.R
#' @include harmonize_names_sirius.R
#' @include harmonize_names_sirius.R
#' @include predicates_utils.R
#' @include read_from_sirius_zip.R
#' @include select_annotations_columns.R
#' @include select_sirius_columns.R
#' @include logs_utils.R
#' @include export_params.R
#' @include export_output.R
#' @include prepare_annotations_sirius_utils.R
#'
#' @param input_directory [character] Path to directory or zip file
#'     containing
#'     SIRIUS results.
#' @param output_ann [character] Path for prepared structure
#'     annotation output.
#' @param output_can [character] Path for prepared CANOPUS output.
#' @param output_for [character] Path for prepared formula output.
#' @param sirius_version [character] SIRIUS version ("5" or "6").
#' @param str_stereo [character] Path to structure stereochemistry
#'     file.
#' @param str_met [character] Path to structure metadata file.
#' @param str_tax_cla [character] Path to ClassyFire taxonomy file.
#' @param str_tax_npc [character] Path to NPClassifier taxonomy file.
#' @param max_analog_abs_mz_error [numeric] Maximum allowed absolute m/z
#'     deviation (Da) for keeping SIRIUS spectral analog hits.
#'
#' @return Character path to the prepared SIRIUS annotations file (invisible).
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' prepare_annotations_sirius()
#' unlink("data", recursive = TRUE)
#' }
prepare_annotations_sirius <-
  function(
    input_directory = NULL,
    output_ann = NULL,
    output_can = NULL,
    output_for = NULL,
    sirius_version = NULL,
    str_stereo = NULL,
    str_met = NULL,
    str_tax_cla = NULL,
    str_tax_npc = NULL,
    max_analog_abs_mz_error = NULL
  ) {
    step_params <- .resolve_step_defaults(
      step = "prepare_annotations_sirius",
      paths = list(
        input_directory = c("files", "annotations", "raw", "sirius"),
        output_ann = c(
          "files",
          "annotations",
          "prepared",
          "structural",
          "sirius"
        ),
        output_can = c("files", "annotations", "prepared", "canopus"),
        output_for = c("files", "annotations", "prepared", "formula"),
        sirius_version = c("tools", "sirius", "version"),
        str_stereo = c(
          "files",
          "libraries",
          "sop",
          "merged",
          "structures",
          "stereo"
        ),
        str_met = c(
          "files",
          "libraries",
          "sop",
          "merged",
          "structures",
          "metadata"
        ),
        str_tax_cla = c(
          "files",
          "libraries",
          "sop",
          "merged",
          "structures",
          "taxonomies",
          "cla"
        ),
        str_tax_npc = c(
          "files",
          "libraries",
          "sop",
          "merged",
          "structures",
          "taxonomies",
          "npc"
        ),
        max_analog_abs_mz_error = c(
          "tools",
          "sirius",
          "max_analog_abs_mz_error"
        )
      )
    )
    ctx <- log_operation("prepare_annotations_sirius", version = sirius_version)

    sirius_version <- as.character(sirius_version)
    validate_sirius_inputs(
      sirius_version = sirius_version,
      output_ann = output_ann,
      output_can = output_can,
      output_for = output_for,
      str_stereo = str_stereo,
      str_met = str_met,
      str_tax_cla = str_tax_cla,
      str_tax_npc = str_tax_npc,
      max_analog_abs_mz_error = max_analog_abs_mz_error
    )

    log_debug("SIRIUS version: %s", sirius_version)
    input_directory <- .normalize_sirius_input_directory(input_directory)
    log_debug("SIRIUS directory: %s", input_directory)
    if (!file.exists(input_directory)) {
      log_warn(
        "SIRIUS input directory does not exist; returning empty template"
      )
      splits <- split_sirius_results(create_empty_sirius_annotations())
    } else {
      splits <- .prepare_sirius_annotations_table(
        input_directory = input_directory,
        sirius_version = sirius_version,
        max_analog_abs_mz_error = max_analog_abs_mz_error,
        str_stereo = str_stereo,
        str_met = str_met,
        str_tax_cla = str_tax_cla,
        str_tax_npc = str_tax_npc
      )
    }

    log_complete(
      ctx,
      n_canopus = nrow(splits$canopus),
      n_formulas = nrow(splits$formula),
      n_structures = nrow(splits$structures)
    )

    .export_sirius_outputs(
      splits = splits,
      output_can = output_can,
      output_for = output_for,
      output_ann = output_ann,
      step_params = step_params
    )

    invisible(c(
      "canopus" = output_can,
      "formula" = output_for,
      "structural" = output_ann[[1L]]
    ))
  }

.normalize_sirius_input_directory <- function(input_directory) {
  if (
    is.null(input_directory) ||
      length(input_directory) == 0L ||
      !is.character(input_directory) ||
      is.na(input_directory[[1L]]) ||
      !nzchar(input_directory[[1L]])
  ) {
    return("Th1sd1rw0nt3x1st")
  }
  input_directory[[1L]]
}

.prepare_sirius_annotations_table <- function(
  input_directory,
  sirius_version,
  max_analog_abs_mz_error,
  str_stereo,
  str_met,
  str_tax_cla,
  str_tax_npc
) {
  tables <- load_sirius_tables(input_directory, version = sirius_version)
  summaries <- load_sirius_summaries(input_directory)

  log_debug(
    "Preparing CANOPUS, formulas, structures for version %s",
    sirius_version
  )

  prepared <- .prepare_sirius_table_components(
    tables = tables,
    summaries = summaries,
    sirius_version = sirius_version
  )

  log_debug("Joining SIRIUS results")
  structures_enriched <- join_sirius_annotation_tables(
    structures_prepared = prepared$structures,
    formulas_prepared = prepared$formulas,
    canopus_prepared = prepared$canopus,
    denovo_prepared = prepared$denovo
  )

  merged_structures <- merge_sirius_structures_with_spectral(
    structures_enriched,
    prepared$spectral,
    max_analog_abs_mz_error = max_analog_abs_mz_error
  )

  table <- tidytable::as_tidytable(merged_structures)
  rm(merged_structures)
  n_m <- nrow(table)
  data.table::set(
    table,
    j = "candidate_structure_tax_cla_chemontid",
    value = rep.int(NA_character_, n_m)
  )
  data.table::set(
    table,
    j = "candidate_structure_tax_cla_01kin",
    value = rep.int(NA_character_, n_m)
  )

  log_debug("Selecting annotation columns and integrating metadata")
  sirius_formulas <- table$candidate_structure_molecular_formula
  table <- select_annotations_columns(
    table,
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  )

  log_debug("Splitting results into CANOPUS, formula, and structure tables")
  split_sirius_results(
    table,
    canopus = prepared$canopus,
    formula = .add_formulas_of_charged_structures(
      formulas = prepared$formulas,
      structures = table,
      sirius_formulas = sirius_formulas
    )
  )
}

#' Repeat the formula scores under the formula of charged structures
#'
#' @description SIRIUS scores the neutral formula it makes of a charged
#'     structure, while the structure keeps its own (`C20H18NO4+`).
#'
#' @param formulas Formula table of SIRIUS.
#' @param structures Structure table.
#' @param sirius_formulas [character] Formulas SIRIUS gave to `structures`.
#'
#' @return `formulas`, with the rows added.
#' @noRd
.add_formulas_of_charged_structures <- function(
  formulas,
  structures,
  sirius_formulas
) {
  own <- structures$candidate_structure_molecular_formula
  charged <- which(formula_charge(own) != 0L & own != sirius_formulas)
  scored <- match(
    paste(structures$feature_id, sirius_formulas)[charged],
    paste(formulas$feature_id, formulas$candidate_structure_molecular_formula)
  )
  added <- formulas[scored[!is.na(scored)], ]
  added$candidate_structure_molecular_formula <- own[charged][!is.na(scored)]
  tidytable::bind_rows(formulas, added)
}

.prepare_sirius_table_components <- function(
  tables,
  summaries,
  sirius_version
) {
  canopus_prepared <- tables$canopus |>
    select_sirius_columns_canopus(sirius_version = sirius_version)

  formulas_prepared <- tables$formulas |>
    select_sirius_columns_formulas(sirius_version = sirius_version)

  structures_prepared_summary <- summaries |>
    select_sirius_columns_structures(sirius_version = sirius_version)

  main_df <- tidytable::as_tidytable(as.list(tables$structures))
  if (
    nrow(main_df) > 0L || any(c("id", "mappingFeatureId") %in% names(main_df))
  ) {
    fid_main <- switch(
      sirius_version,
      "5" = harmonize_names_sirius(main_df[["id"]]),
      "6" = main_df[["mappingFeatureId"]]
    )
    if (!is.null(fid_main)) {
      data.table::set(main_df, j = "feature_id", value = fid_main)
    }
  }
  structures_prepared_main <- select_sirius_columns_structures(
    main_df,
    sirius_version = sirius_version
  )
  rm(main_df)

  structures_prepared <- tidytable::bind_rows(
    structures_prepared_summary,
    structures_prepared_main
  ) |>
    .fast_distinct_with_key_guard(c(
      "feature_id",
      "candidate_structure_inchikey_no_stereo",
      "candidate_formula"
    ))

  denovo_df <- tidytable::as_tidytable(as.list(tables$denovo))
  if ("mappingFeatureId" %in% names(denovo_df)) {
    data.table::set(
      denovo_df,
      j = "feature_id",
      value = denovo_df[["mappingFeatureId"]]
    )
  }
  denovo_prepared <- select_sirius_columns_structures(
    denovo_df,
    sirius_version = sirius_version
  )
  rm(denovo_df)

  spectral_prepared <- tables$spectral |>
    select_sirius_columns_spectral(sirius_version = sirius_version)

  list(
    canopus = canopus_prepared,
    formulas = formulas_prepared,
    structures = structures_prepared,
    denovo = denovo_prepared,
    spectral = spectral_prepared
  )
}

.export_sirius_outputs <- function(
  splits,
  output_can,
  output_for,
  output_ann,
  step_params
) {
  export_params(
    parameters = step_params,
    step = "prepare_annotations_sirius"
  )
  export_output(x = splits$canopus, file = output_can)
  export_output(x = splits$formula, file = output_for)
  export_output(x = splits$structures, file = output_ann[[1L]])
  rm(splits)
}

.read_sirius_tabular <- function(con) {
  if (is.character(con) && length(con) == 1L && file.exists(con)) {
    info <- file.info(con)
    if (is.na(info$size) || info$size == 0) {
      stop("first five rows are empty", call. = FALSE)
    }
    dt <- data.table::fread(
      file = con,
      sep = "\t",
      quote = "",
      na.strings = c("", "NA"),
      colClasses = "character",
      encoding = "UTF-8",
      data.table = TRUE,
      showProgress = FALSE
    )
    data.table::setnames(dt, make.names(names(dt), unique = TRUE))
    return(tidytable::as_tidytable(dt))
  }
  if (inherits(con, "connection")) {
    on.exit(try(close(con), silent = TRUE), add = TRUE)
  }
  lines <- readLines(con, warn = FALSE)
  non_empty <- lines[nzchar(lines)]
  if (length(non_empty) == 0L) {
    stop("first five rows are empty", call. = FALSE)
  }
  if (length(lines) == 1L) {
    hdr <- strsplit(lines[[1L]], "\t", fixed = TRUE)[[1L]]
    hdr <- make.names(hdr, unique = TRUE)
    out <- stats::setNames(
      replicate(length(hdr), character(0L), simplify = FALSE),
      hdr
    )
    return(tidytable::as_tidytable(out))
  }
  dt <- data.table::fread(
    text = lines,
    sep = "\t",
    quote = "",
    na.strings = c("", "NA"),
    colClasses = "character",
    encoding = "UTF-8",
    data.table = TRUE,
    showProgress = FALSE
  )
  if (ncol(dt) > 0L) {
    data.table::setnames(dt, make.names(names(dt), unique = TRUE))
  }
  tidytable::as_tidytable(dt)
}

read_sirius_internal_file <- function(input_directory, internal_file) {
  if (!dir.exists(input_directory)) {
    from_zip <- tryCatch(
      {
        con <- unz(description = input_directory, filename = internal_file)
        .read_sirius_tabular(con)
      },
      error = function(e) {
        log_debug(
          "Could not read '%s' from archive '%s': %s",
          internal_file,
          input_directory,
          conditionMessage(e)
        )
        NULL
      }
    )

    if (!is.null(from_zip)) {
      return(from_zip)
    }
  }

  path <- file.path(input_directory, internal_file)
  if (!file.exists(path)) {
    return(tidytable::tidytable())
  }

  .read_sirius_tabular(path)
}
