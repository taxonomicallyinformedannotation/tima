#' @title Prepare annotations GNPS
#'
#' @description This function prepares GNPS spectral library matching results
#'     by standardizing column names, integrating structure metadata, and
#'     formatting for downstream TIMA annotation workflows.
#'
#' @include coerce_utils.R
#' @include columns_utils.R
#' @include get_params.R
#' @include prepare_annotations_utils.R
#' @include select_annotations_columns.R
#' @include logs_utils.R
#' @include safe_fread.R
#' @include export_params.R
#' @include export_output.R
#' @include validations_params.R
#'
#' @param input [character] String or vector of paths to GNPS
#'     annotation files
#' @param output [character] Path for prepared GNPS annotations
#'     output
#' @param str_stereo [character] Path to structures
#'     stereochemistry file
#' @param str_met [character] Path to structures metadata file
#' @param str_tax_cla [character] Path to ClassyFire taxonomy
#'     file
#' @param str_tax_npc [character] Path to NPClassifier taxonomy
#'     file
#'
#' @return Character string path to prepared GNPS annotations
#'
#' @family preparation
#'
#' @export
#'
#' @examples
#' \dontrun{
#' copy_backbone()
#' go_to_cache()
#' prepare_annotations_gnps()
#' unlink("data", recursive = TRUE)
#' }
prepare_annotations_gnps <- function(
  input = NULL,
  output = NULL,
  str_stereo = NULL,
  str_met = NULL,
  str_tax_cla = NULL,
  str_tax_npc = NULL
) {
  step_params <- .resolve_step_defaults(
    step = "prepare_annotations_gnps",
    paths = list(
      input = c("files", "annotations", "raw", "spectral", "gnps"),
      output = c("files", "annotations", "prepared", "structural", "gnps"),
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
      )
    )
  )
  .assert_single_char(output, "output")

  .validate_structure_files(
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  )

  ctx <- log_operation("prepare_annotations_gnps", n_files = length(input))

  if (.has_existing_input_files(input)) {
    ## See https://github.com/CCMS-UCSD/GNPS_Workflows/issues/747
    table <- .read_annotation_tables(input, "GNPS results file") |>
      .add_gnps_error_mz() |>
      tidytable::select(
        tidyselect::any_of(
          x = c(
            "feature_id" = "#Scan#",
            "candidate_adduct" = "Adduct",
            "candidate_structure_error_mz" = "candidate_structure_error_mz",
            "candidate_library" = "LibraryName",
            "candidate_structure_name" = "Compound_Name",
            "candidate_score_similarity" = "MQScore",
            "candidate_count_similarity_peaks_matched" = "SharedPeaks",
            ## All structural identifiers (InChIKey, formula, mass,
            ## xlogp) are strictly recomputed from SMILES via
            ## process_smiles() downstream.  Only the SMILES is kept
            ## as single source of truth for structure identity.
            "candidate_structure_smiles_no_stereo" = "Smiles",
            "candidate_structure_tax_npc_01pat" = "npclassifier_pathway",
            "candidate_structure_tax_npc_02sup" = "npclassifier_superclass",
            "candidate_structure_tax_npc_03cla" = "npclassifier_class",
            ## Only partially present. GNPS "subclass" has no TIMA column
            ## (level 4 is the ClassyFire direct parent).
            "candidate_structure_tax_cla_02sup" = "superclass",
            "candidate_structure_tax_cla_03cla" = "class"
          )
        )
      ) |>
      tidytable::mutate(
        ## Only partially present
        candidate_structure_tax_cla_chemontid = NA,
        candidate_structure_tax_cla_01kin = NA
      ) |>
      ## GNPS joins several classes of one level with "|"
      tidytable::mutate(tidytable::across(
        .cols = tidyselect::starts_with("candidate_structure_tax_npc_"),
        .fns = ~ gsub("|", " $ ", .x, fixed = TRUE)
      )) |>
      .bracket_gnps_adducts() |>
      select_annotations_columns(
        str_stereo = str_stereo,
        str_met = str_met,
        str_tax_cla = str_tax_cla,
        str_tax_npc = str_tax_npc
      )
  } else {
    log_warn(
      "No GNPS annotations found, returning an empty file instead"
    )
    table <- fake_annotations_columns()
  }

  log_complete(ctx, n_annotations = nrow(table))

  .export_prepared_annotations(
    table = table,
    output = output,
    step = "prepare_annotations_gnps",
    params = step_params
  )
}

#' Compute the GNPS precursor m/z error in Da
#'
#' @description `MZErrorPPM * 1e-6 * Precursor_MZ`, in Da, measured minus
#'     theoretical: with `SpecMZ` (query) and `LibMZ` (library), the sign is that
#'     of their difference. GNPS `MassDiff` is not used: it is the unsigned
#'     query - library precursor difference and includes adduct differences. `NA`
#'     when `MZErrorPPM` or `Precursor_MZ` is absent.
#'
#' @param df GNPS library-hit table read as character columns.
#'
#' @return `df` with `candidate_structure_error_mz`.
#' @keywords internal
.add_gnps_error_mz <- function(df) {
  if (!all(c("MZErrorPPM", "Precursor_MZ") %in% names(df))) {
    df$candidate_structure_error_mz <- rep.int(NA_real_, nrow(df))
    return(df)
  }
  error_mz <- .parse_numeric_vector(df$MZErrorPPM) *
    1E-6 *
    .parse_numeric_vector(df$Precursor_MZ)
  if (all(c("SpecMZ", "LibMZ") %in% names(df))) {
    direction <- sign(
      .parse_numeric_vector(df$SpecMZ) - .parse_numeric_vector(df$LibMZ)
    )
    error_mz <- tidytable::coalesce(direction * abs(error_mz), error_mz)
  }
  df$candidate_structure_error_mz <- error_mz
  df
}

#' Write GNPS adducts without brackets (`M+H`) in the usual notation (`[M+H]+`)
#'
#' The charge follows from the terms. Adducts for which it does not are unknown.
#' @noRd
.bracket_gnps_adducts <- function(table) {
  if (!"candidate_adduct" %in% names(table)) {
    return(table)
  }
  adducts <- gsub("\\s+", "", table$candidate_adduct)
  bare <- unique(adducts[grepl("^[0-9]*M([+-][A-Za-z0-9+-]+)?$", adducts)])
  carriers <- c(H = 1L, Na = 1L, K = 1L, Li = 1L, NH4 = 1L)
  charges <- c(
    carriers,
    c(Cl = -1L, Br = -1L, FA = -1L, HCOO = -1L, CH3COO = -1L),
    c(H2O = 0L, NH3 = 0L, ACN = 0L, MeOH = 0L, CO2 = 0L)
  )
  term <- "([+-])([0-9]*)([A-Za-z][A-Za-z0-9]*)"
  bracketed <- vapply(
    bare,
    function(adduct) {
      terms <- regmatches(adduct, gregexec(term, adduct))[[1L]]
      if (length(terms) == 0L) {
        return(NA_character_)
      }
      count <- as.integer(ifelse(nzchar(terms[3L, ]), terms[3L, ], "1"))
      sign <- ifelse(terms[2L, ] == "+", 1L, -1L)
      charge <- charges[terms[4L, ]]
      if (any(terms[4L, ] %in% names(carriers))) {
        # Formic acid next to a charge carrier, formate alone
        charge[terms[4L, ] == "FA"] <- 0L
      }
      z <- sum(sign * count * charge)
      if (is.na(z) || z == 0L) {
        return(NA_character_)
      }
      paste0(
        "[",
        adduct,
        "]",
        if (abs(z) > 1L) abs(z),
        if (z > 0L) "+" else "-"
      )
    },
    character(1L)
  )
  is_bare <- adducts %in% bare
  adducts[is_bare] <- bracketed[match(adducts[is_bare], bare)]
  tidytable::mutate(table, candidate_adduct = adducts)
}
