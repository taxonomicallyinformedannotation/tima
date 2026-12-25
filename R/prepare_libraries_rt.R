#' @title Prepare libraries of retention times
#'
#' @description This function prepares retention time libraries by combining
#' experimental and in silico predicted retention times from multiple sources
#'     (MGF files, CSV files). It standardizes retention time units, validates
#'     structures, and creates both RT libraries and pseudo structure-organism
#'     pairs for RT-based annotation.
#'
#' @include coerce_utils.R
#' @include get_params.R
#' @include read_mgf_opti.R
#' @include process_smiles.R
#' @include safe_fread.R
#' @include logs_utils.R
#' @include export_params.R
#' @include export_output.R
#' @include rts_utils.R
#'
#' @param mgf_exp [character] Vector of paths to MGF files with
#'     experimental RT
#' @param mgf_is [character] Vector of paths to MGF files with in
#'     silico predicted RT
#' @param temp_exp [character] Vector of paths to CSV files with
#'     experimental RT
#' @param temp_is [character] Vector of paths to CSV files with in
#'     silico predicted RT
#' @param output_rt [character] Path for prepared RT library
#'     output
#' @param output_sop [character] Path for pseudo SOP output
#' @param col_ik [character] Name of InChIKey column in MGF
#' @param col_na [character] Name of compound name column in
#'     MGF
#' @param col_rt [character] Name of retention time column in
#'     MGF
#' @param col_sm [character] Name of SMILES column in MGF. Entries without
#'     SMILES are ignored
#' @param name_inchikey [character] Name of InChIKey column in
#'     CSV
#' @param name_name [character] Name of compound name column in
#'     CSV
#' @param name_rt [character] Name of retention time column in
#'     CSV
#' @param name_smiles [character] Name of SMILES column in CSV. Entries without
#'     SMILES are ignored
#' @param unit_rt [character] RT unit: "seconds" or "minutes"
#'
#' @return Character string path to the prepared retention time library
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' prepare_libraries_rt()
#' unlink("data", recursive = TRUE)
#' }
prepare_libraries_rt <- function(
  mgf_exp = NULL,
  mgf_is = NULL,
  temp_exp = NULL,
  temp_is = NULL,
  output_rt = NULL,
  output_sop = NULL,
  col_ik = NULL,
  col_na = NULL,
  col_rt = NULL,
  col_sm = NULL,
  name_inchikey = NULL,
  name_name = NULL,
  name_rt = NULL,
  name_smiles = NULL,
  unit_rt = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_libraries_rt",
    paths = list(
      mgf_exp = c("files", "libraries", "temporal", "exp", "mgf"),
      mgf_is = c("files", "libraries", "temporal", "is", "mgf"),
      temp_exp = c("files", "libraries", "temporal", "exp", "csv"),
      temp_is = c("files", "libraries", "temporal", "is", "csv"),
      output_rt = c("files", "libraries", "temporal", "prepared"),
      output_sop = c("files", "libraries", "sop", "prepared", "rt"),
      col_ik = c("names", "mgf", "inchikey"),
      col_na = c("names", "mgf", "name"),
      col_rt = c("names", "mgf", "retention_time"),
      col_sm = c("names", "mgf", "smiles"),
      name_inchikey = c("names", "inchikey"),
      name_name = c("names", "compound_name"),
      name_rt = c("names", "rt", "library"),
      name_smiles = c("names", "smiles"),
      unit_rt = c("units", "rt")
    )
  )
  .validate_prepare_rt_inputs(
    unit_rt = unit_rt,
    output_rt = output_rt,
    output_sop = output_sop
  )

  log_info("Preparing retention time libraries")
  log_debug("RT unit: %s", unit_rt)

  to_mgf_key <- function(x) {
    if (is.null(x) || is.na(x)) {
      return(NULL)
    }
    switch(x, rtime = "RTINSECONDS", smiles = "SMILES", toupper(x))
  }
  col_rt <- to_mgf_key(col_rt)
  col_ik <- to_mgf_key(col_ik)
  col_na <- to_mgf_key(col_na)
  col_sm <- to_mgf_key(col_sm)
  unit_rt_mgf <- if (identical(col_rt, "RTINSECONDS")) "seconds" else unit_rt

  mgf_exp <- .normalize_rt_input_vec(mgf_exp)
  mgf_is <- .normalize_rt_input_vec(mgf_is)
  temp_exp <- .normalize_rt_input_vec(temp_exp)
  temp_is <- .normalize_rt_input_vec(temp_is)

  empty_df <- tidytable::tidytable(
    rt = NA_real_,
    structure_smiles = NA_character_,
    structure_inchikey = NA_character_,
    structure_name = NA_character_,
    type = NA_character_
  )

  mgf_cols <- c(
    rt = col_rt,
    inchikey = col_ik,
    smiles = col_sm,
    structure_name = col_na
  )
  tab_cols <- c(
    rt = name_rt,
    inchikey = name_inchikey,
    smiles = name_smiles,
    structure_name = name_name
  )

  rts_exp_1 <- .process_rt_source(
    paths = mgf_exp,
    reader = .read_rts_from_mgf,
    col_map = mgf_cols,
    type = "experimental",
    unit = unit_rt_mgf,
    empty_df = empty_df
  )
  rts_is_1 <- .process_rt_source(
    paths = mgf_is,
    reader = .read_rts_from_mgf,
    col_map = mgf_cols,
    type = "predicted",
    unit = unit_rt_mgf,
    empty_df = empty_df
  )
  rts_exp_2 <- .process_rt_source(
    paths = temp_exp,
    reader = .read_rts_from_tab,
    col_map = tab_cols,
    type = "experimental",
    unit = unit_rt,
    empty_df = empty_df
  )
  rts_is_2 <- .process_rt_source(
    paths = temp_is,
    reader = .read_rts_from_tab,
    col_map = tab_cols,
    type = "predicted",
    unit = unit_rt,
    empty_df = empty_df
  )

  df_rts <- tidytable::bind_rows(rts_exp_1, rts_exp_2, rts_is_1, rts_is_2)
  rm(rts_exp_1, rts_exp_2, rts_is_1, rts_is_2)

  keep_rts <- !is.na(df_rts$rt) & !is.na(df_rts$structure_inchikey)
  if (!all(keep_rts)) {
    df_rts <- df_rts[keep_rts, ]
  }
  rm(keep_rts)

  .build_and_export_rt_tables(
    df_rts = df_rts,
    output_rt = output_rt,
    output_sop = output_sop,
    step_params = step_params
  )
}

#' @noRd
.validate_prepare_rt_inputs <- function(unit_rt, output_rt, output_sop) {
  if (!unit_rt %in% c("seconds", "minutes")) {
    cli::cli_abort(
      "{.arg unit_rt} must be 'seconds' or 'minutes', got {.val {unit_rt}}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (!is.character(output_rt) || length(output_rt) != 1L) {
    cli::cli_abort(
      "{.arg output_rt} must be a single character string",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  dir.create(dirname(output_rt), showWarnings = FALSE, recursive = TRUE)
  if (!is.character(output_sop) || length(output_sop) != 1L) {
    cli::cli_abort(
      "{.arg output_sop} must be a single character string",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  dir.create(dirname(output_sop), showWarnings = FALSE, recursive = TRUE)
}

#' @noRd
.normalize_rt_input_vec <- function(x) {
  if (is.null(x) || (is.list(x) && length(x) == 0L)) {
    return(NULL)
  }
  if (is.list(x)) {
    x <- unlist(x, use.names = FALSE)
  }
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(trimws(x))]
  if (length(x) == 0L) NULL else x
}

#' @noRd
.read_rts_from_mgf <- function(mgf, col_map) {
  lapply(mgf, read_mgf_metadata) |>
    tidytable::bind_rows() |>
    tidytable::select(tidyselect::any_of(x = col_map))
}

#' @noRd
.read_rts_from_tab <- function(tab, col_map) {
  Map(
    function(x, y) {
      safe_fread(file = x, file_type = paste0("RT library ", y))
    },
    tab,
    seq_along(tab)
  ) |>
    tidytable::bind_rows() |>
    tidytable::select(tidyselect::any_of(x = col_map))
}

#' @noRd
.polish_rt_library_df <- function(df, type, unit) {
  df_tmp <- tidytable::as_tidytable(df)
  miss_chr <- setdiff(
    c("inchikey", "smiles", "structure_name"),
    colnames(df_tmp)
  )
  if (length(miss_chr) > 0L) {
    data.table::set(
      df_tmp,
      j = miss_chr,
      value = rep(list(NA_character_), length(miss_chr))
    )
  }
  if (!"rt" %in% colnames(df_tmp)) {
    data.table::set(df_tmp, j = "rt", value = NA_real_)
  }

  rt_num <- .parse_numeric_vector(df_tmp$rt)
  data.table::set(df_tmp, j = "rt", value = rt_num)
  data.table::set(df_tmp, j = "type", value = type)

  keep <- !is.na(rt_num) & !is.na(df_tmp$smiles)
  if (!all(keep)) {
    log_warn(
      "%d of %d %s retention time entries have no retention time or no SMILES and are ignored",
      sum(!keep),
      length(keep),
      type
    )
  }
  df_tmp <- if (all(keep)) df_tmp else df_tmp[keep, ]
  df_tmp <- tidytable::distinct(df_tmp)

  if (nrow(df_tmp) > 0L) {
    data.table::set(
      df_tmp,
      j = "rt",
      value = normalize_rt_to_minutes(df_tmp$rt, unit = unit, quiet = TRUE)
    )
  }
  df_tmp
}

#' @noRd
.complete_rt_library_inchikeys <- function(df) {
  if (nrow(df) == 0L) {
    return(tidytable::tidytable(
      rt = numeric(0),
      structure_smiles = character(0),
      structure_inchikey = character(0),
      structure_name = character(0),
      type = character(0)
    ))
  }

  ik_col <- df$inchikey
  has_ik <- !is.na(ik_col) & nzchar(ik_col)
  df_full <- df[has_ik, ]
  df_missing <- df[!has_ik, ]
  missing_n <- nrow(df_missing)

  if (missing_n > 0L) {
    msg <- sprintf(
      paste(
        "There are %d entries without InChIKey.",
        "We would recommend adding them; querying them on the fly."
      ),
      missing_n
    )
    log_warn(msg)
    warning(msg, call. = FALSE)

    processed <- process_smiles(
      tidytable::tidytable(
        structure_smiles_initial = unique(df_missing$smiles)
      ),
      cache = NULL
    )
    m_idx <- fastmatch::fmatch(
      df_missing$smiles,
      processed$structure_smiles_initial
    )
    data.table::set(
      df_missing,
      j = "inchikey",
      value = as.character(processed$structure_inchikey)[m_idx]
    )
    df_completed <- tidytable::bind_rows(df_full, df_missing)
  } else {
    df_completed <- df_full
  }

  char_cols <- intersect(
    c("smiles", "inchikey", "structure_name", "type"),
    names(df_completed)
  )
  data.table::set(
    df_completed,
    j = char_cols,
    value = lapply(as.list(df_completed)[char_cols], function(v) {
      v[!is.na(v) & v == "NA"] <- NA_character_
      v
    })
  )

  df_completed <- tidytable::tidytable(
    rt = df_completed$rt,
    structure_smiles = df_completed$smiles,
    structure_inchikey = df_completed$inchikey,
    structure_name = df_completed$structure_name,
    type = df_completed$type
  ) |>
    tidytable::distinct()

  missing_n2 <- sum(is.na(df_completed$structure_inchikey))
  if (missing_n2 > 0L) {
    msg2 <- sprintf(
      "There were still %d entries for which no InChIKey could be found.",
      missing_n2
    )
    log_warn(msg2)
    warning(msg2, call. = FALSE)
  }
  df_completed
}

#' @noRd
.process_rt_source <- function(paths, reader, col_map, type, unit, empty_df) {
  if (is.null(paths)) {
    return(empty_df)
  }
  paths |>
    reader(col_map = col_map) |>
    .polish_rt_library_df(type = type, unit = unit) |>
    .complete_rt_library_inchikeys()
}

#' @noRd
.build_and_export_rt_tables <- function(
  df_rts,
  output_rt,
  output_sop,
  step_params = NULL
) {
  sop <- tidytable::tidytable(
    structure_smiles = df_rts$structure_smiles,
    structure_inchikey = df_rts$structure_inchikey,
    structure_name = df_rts$structure_name
  ) |>
    tidytable::distinct()

  ik_sop <- sop$structure_inchikey
  u_ik_sop <- unique(ik_sop)
  u_ik14_sop <- substr(u_ik_sop, 1L, 14L)
  m_sop <- fastmatch::fmatch(ik_sop, u_ik_sop)
  data.table::set(
    sop,
    j = "structure_inchikey_connectivity_layer",
    value = u_ik14_sop[m_sop]
  )
  data.table::set(
    sop,
    j = "organism_name",
    value = rep.int(NA_character_, nrow(sop))
  )

  m_all <- fastmatch::fmatch(df_rts$structure_inchikey, u_ik_sop)
  rts <- tidytable::tidytable(
    rt = df_rts$rt,
    candidate_structure_inchikey_connectivity_layer = u_ik14_sop[m_all],
    type = df_rts$type
  ) |>
    tidytable::distinct()

  if (nrow(rts) == 0L) {
    log_warn(
      "No usable retention time entry, returning empty retention time and sop tables."
    )
    sop <- tidytable::tidytable(
      structure_name = NA_character_,
      structure_smiles = NA_character_,
      structure_inchikey = NA_character_,
      structure_inchikey_connectivity_layer = NA_character_,
      organism_name = NA_character_
    )
    rts <- tidytable::tidytable(
      rt = NA_real_,
      candidate_structure_inchikey_connectivity_layer = NA_character_,
      type = NA_character_
    )
  }

  export_params(
    parameters = step_params %||% get_params(step = "prepare_libraries_rt"),
    step = "prepare_libraries_rt"
  )
  export_output(x = rts, file = output_rt)
  sop_to_write <- tidytable::as_tidytable(as.list(sop))
  org_col <- sop_to_write$organism_name
  org_col[is.na(org_col)] <- "NA"
  data.table::set(sop_to_write, j = "organism_name", value = org_col)
  export_output(x = sop_to_write, file = output_sop)
  c("rt" = output_rt, "sop" = output_sop)
}
