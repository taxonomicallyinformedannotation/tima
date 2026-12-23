#' @title Prepare annotations from mzTab-M
#'
#' @description Extracts structural annotations from mzTab-M tables and
#'   standardizes them for TIMA weighting and filtering steps.
#'
#' @details Annotation source priority:
#' \enumerate{
#'   \item SME (evidence) rows — highest specificity; mapped back to SML IDs
#'     via `evidence_input_id` and `SML$SMF_ID_REFS` (or legacy
#'     `SML$SME_ID_REFS`) when an SML section is present.
#'   \item SML (small molecule summary) rows — used when no SME section exists.
#'   \item SMF (feature) rows — fallback for feature-only files.
#' }
#' When no `input` is provided (or the file does not exist) an empty annotation
#' table is written and the function returns silently.
#'
#' @include coerce_utils.R
#' @include get_params.R
#' @include prepare_annotations_utils.R
#' @include read_mztab.R
#' @include export_output.R
#' @include select_annotations_columns.R
#' @include validations_utils.R
#' @include logs_utils.R
#' @include columns_utils.R
#' @include assert_utils.R
#' @include mztab_parser.R
#' @include mztab_validate.R
#' @include validations_params.R
#'
#' @param input `character(1)` Path to an mzTab-M file (`.mztab` or `.json`).
#' @param output `character(1)` Output path for the prepared annotation table.
#' @param str_stereo `character(1)` Path to the structure stereo lookup table.
#' @param str_met `character(1)` Path to the structure metadata lookup table.
#' @param str_tax_cla `character(1)` Path to the ClassyFire taxonomy table.
#' @param str_tax_npc `character(1)` Path to the NPClassifier taxonomy table.
#' @param strict `logical(1)` If `TRUE`, apply strict SME required-column
#'   validation during parsing.
#'
#' @return Character path to the prepared annotation file (invisibly when the
#'   empty-annotation fallback is used).
#'
#' @family preparation
#' @export
#'
#' @examples
#' \dontrun{
#' # Prepare annotations from an mzTab-M file
#' prepare_annotations_mztab(
#'   input = "annotations.mztab",
#'   output = "prepared_annotations.tsv"
#' )
#' }
prepare_annotations_mztab <- function(
  input = NULL,
  output = NULL,
  str_stereo = NULL,
  str_met = NULL,
  str_tax_cla = NULL,
  str_tax_npc = NULL,
  strict = FALSE
) {
  .resolve_step_defaults(
    step = "prepare_annotations_mztab",
    paths = list(
      input = c("files", "mztab", "raw"),
      output = c("files", "annotations", "prepared", "structural", "mztab"),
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
  validate_character(output, param_name = "output")
  assert_flag(strict, "strict")

  .validate_structure_files(
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  )

  if (
    is.null(input) ||
      length(input) != 1L ||
      !is.character(input) ||
      is.na(input) ||
      !nzchar(input) ||
      !file.exists(input)
  ) {
    log_warn(
      "No mzTab input provided for prepare_annotations_mztab, exporting empty annotations"
    )
    export_output(
      x = fake_annotations_columns(),
      file = output
    )
    return(output)
  }

  tabs <- read_mztab_tables(input)
  validate_mztab_tables(tabs, strict = strict)

  src <- .prepare_annotations_mztab_source(tabs)
  mapped <- .prepare_annotations_mztab_feature_ids(tabs = tabs, src = src)
  ann <- .prepare_annotations_mztab_candidates(src = src, mapped = mapped)

  ann <- select_annotations_columns(
    df = ann,
    str_stereo = str_stereo,
    str_met = str_met,
    str_tax_cla = str_tax_cla,
    str_tax_npc = str_tax_npc
  )

  export_output(
    x = ann,
    file = output
  )
  output
}

#' Pick the mzTab annotation source table
#'
#' @description Returns the SME table when it has rows, else the SML table
#'     when it has rows, else the SMF table.
#'
#' @param tabs List of mzTab tables from `read_mztab_tables()`.
#'
#' @return The source table.
#' @noRd
.prepare_annotations_mztab_source <- function(tabs) {
  if (nrow(tabs$sme) > 0L) {
    tabs$sme
  } else if (nrow(tabs$sml) > 0L) {
    tabs$sml
  } else {
    tabs$smf
  }
}

#' Resolve the feature identifier of each mzTab source row
#'
#' @description Uses `SML_ID`, else `evidence_input_id`, else `SMF_ID`. SME
#'     evidence rows are mapped back to SML IDs through `SML$SME_ID_REFS`
#'     (matched on `SME_ID`) or `SML$SMF_ID_REFS` (matched on
#'     `evidence_input_id`) when an SML section is present.
#'
#' @param tabs List of mzTab tables from `read_mztab_tables()`.
#' @param src Source table from `.prepare_annotations_mztab_source()`.
#'
#' @return Character vector of feature identifiers, one per row of `src`.
#' @noRd
.prepare_annotations_mztab_feature_ids <- function(tabs, src) {
  id_col <- if ("SML_ID" %in% names(src)) {
    "SML_ID"
  } else if ("evidence_input_id" %in% names(src)) {
    "evidence_input_id"
  } else {
    "SMF_ID"
  }

  if (identical(id_col, "SML_ID")) {
    return(.mztab_original_feature_ids(tabs, src$SML_ID))
  }
  if (!identical(id_col, "evidence_input_id") || nrow(tabs$sml) == 0L) {
    return(as.character(src[[id_col]]))
  }
  if ("SME_ID_REFS" %in% names(tabs$sml) && "SME_ID" %in% names(src)) {
    refs <- tabs$sml$SME_ID_REFS
    query <- src$SME_ID
  } else if ("SMF_ID_REFS" %in% names(tabs$sml)) {
    refs <- tabs$sml$SMF_ID_REFS
    query <- src$evidence_input_id
  } else {
    return(as.character(src[[id_col]]))
  }
  .mztab_original_feature_ids(
    tabs,
    .prepare_annotations_mztab_map_refs(
      refs = as.character(refs),
      sml_ids = as.character(tabs$sml$SML_ID),
      query = as.character(query),
      fallback = as.character(src[[id_col]])
    )
  )
}

#' Map evidence references back to SML identifiers
#'
#' @description Splits pipe-separated `refs` (one entry per SML row), drops
#'     missing, empty and `"null"` references, keeps the first SML ID per
#'     reference and looks `query` up in it. Unmapped rows take their
#'     `fallback` value, with `""`, `"null"` and `"NA"` turned into `NA`.
#'
#' @param refs Character vector of reference lists, one per SML row.
#' @param sml_ids Character vector of SML identifiers, parallel to `refs`.
#' @param query Character vector of references to look up.
#' @param fallback Character vector of fallback identifiers, parallel to
#'     `query`.
#'
#' @return Character vector of identifiers, parallel to `query`.
#' @noRd
.prepare_annotations_mztab_map_refs <- function(
  refs,
  sml_ids,
  query,
  fallback
) {
  has_pipe <- !is.na(refs) & grepl("|", refs, fixed = TRUE)
  if (!any(has_pipe)) {
    refs_flat <- refs
    sml_flat <- sml_ids
  } else {
    refs_split <- strsplit(refs, "|", fixed = TRUE)
    refs_flat <- unlist(refs_split, use.names = FALSE)
    sml_flat <- rep.int(sml_ids, lengths(refs_split))
  }

  keep <- !is.na(refs_flat) & nzchar(refs_flat) & refs_flat != "null"
  refs_flat <- refs_flat[keep]
  sml_flat <- sml_flat[keep]

  if (length(refs_flat) > 0L) {
    first_ref <- !duplicated(refs_flat)
    keys <- refs_flat[first_ref]
    sml_vals <- sml_flat[first_ref]
    mapped <- sml_vals[fastmatch::fmatch(query, keys)]
  } else {
    mapped <- rep.int(NA_character_, length(query))
  }

  if (anyNA(mapped)) {
    na_m <- is.na(mapped)
    fb <- fallback[na_m]
    bad_fb <- fastmatch::fmatch(fb, c("", "null", "NA"), nomatch = 0L) > 0L
    if (any(bad_fb)) {
      fb[bad_fb] <- NA_character_
    }
    mapped[na_m] <- fb
  }
  mapped
}

#' Parse the spectral similarity of mzTab source rows
#'
#' @description Spectral similarity is only meaningful for MS2 /
#'     spectral-library evidence.
#'
#' @details TIMA writes its spectral similarity to `id_confidence_measure[4]`
#'     (present only for spectral evidence); standard mzTab exposes it via
#'     best_id_confidence_value. MS1 evidence (exact-mass database search)
#'     carries no spectral match, so the similarity is left NA — this also
#'     keeps the downstream ms1_only weighting filter correct. The combined
#'     confidence (`id_confidence_measure[1]` / best_id_evidence_value /
#'     reliability) is NOT a spectral similarity and must not masquerade as
#'     one.
#'
#' @param src Source table.
#' @param lib_col Character vector of identification methods, one per row.
#'
#' @return Numeric vector of similarities (`NA` when missing, non-finite or
#'     MS1 evidence).
#' @noRd
.prepare_annotations_mztab_similarity <- function(src, lib_col) {
  spectral_sources <- c(
    "id_confidence_measure[4]",
    "candidate_score_similarity",
    "best_id_confidence_value",
    "best_id_evidence_value",
    "best_id_score"
  )
  spectral_raw <- .mztab_pick_col(src, spectral_sources)
  candidate_score_similarity <- .parse_numeric_vector(spectral_raw)
  candidate_score_similarity[!is.finite(candidate_score_similarity)] <-
    NA_real_

  u_lib <- unique(lib_col)
  u_ms1 <- !is.na(u_lib) &
    grepl("exact mass database search", u_lib, ignore.case = TRUE)
  if (any(u_ms1)) {
    ms1_libs <- u_lib[u_ms1]
    is_ms1 <- fastmatch::fmatch(lib_col, ms1_libs, nomatch = 0L) > 0L
    candidate_score_similarity[is_ms1] <- NA_real_
  }
  candidate_score_similarity
}

#' Map mzTab source columns onto the TIMA candidate columns
#'
#' @param src Source table.
#' @param mapped Character vector of feature identifiers, one per row.
#'
#' @return Annotation table with the TIMA candidate columns.
#' @noRd
.prepare_annotations_mztab_candidates <- function(src, mapped) {
  lib_col <- .mztab_pick_col(
    src,
    c("identification_method", "candidate_library")
  )
  candidate_score_similarity <- .prepare_annotations_mztab_similarity(
    src = src,
    lib_col = lib_col
  )

  cand_lib <- lib_col
  bad_lib <- is.na(cand_lib) | !nzchar(cand_lib)
  if (any(bad_lib)) {
    cand_lib[bad_lib] <- "mztab"
  }

  n_r <- nrow(src)
  na_chr <- rep.int(NA_character_, n_r)
  tidytable::tidytable(
    feature_id = mapped,
    candidate_library = cand_lib,
    candidate_structure_name = .mztab_pick_col(
      src,
      c("chemical_name", "description")
    ),
    candidate_structure_smiles_no_stereo = .mztab_pick_col(
      src,
      c("smiles", "SMILES")
    ),
    candidate_structure_inchi = .mztab_pick_col(src, c("inchi", "InChI")),
    candidate_structure_inchikey_connectivity_layer = .mztab_inchikey_connectivity(
      .mztab_pick_col(src, c("database_identifier", "database_id"))
    ),
    candidate_structure_molecular_formula = .mztab_pick_col(
      src,
      c("chemical_formula", "formula")
    ),
    # Neutral mass only: an ion m/z is not an exact mass.
    candidate_structure_exact_mass = .parse_numeric_vector(
      .mztab_pick_col(src, "theoretical_neutral_mass")
    ),
    candidate_adduct = .mztab_pick_col(
      src,
      c("adduct_ion", "adduct_ions", "adduct")
    ),
    candidate_score_similarity = candidate_score_similarity,
    candidate_structure_error_mz = rep.int(NA_real_, n_r),
    candidate_structure_error_rt = rep.int(NA_real_, n_r),
    candidate_count_similarity_peaks_matched = rep.int(NA_integer_, n_r),
    rank_final = .mztab_pick_col(src, c("rank")),
    candidate_structure_tax_npc_01pat = na_chr,
    candidate_structure_tax_npc_02sup = na_chr,
    candidate_structure_tax_npc_03cla = na_chr,
    candidate_structure_tax_cla_chemontid = na_chr,
    candidate_structure_tax_cla_01kin = na_chr,
    candidate_structure_tax_cla_02sup = na_chr,
    candidate_structure_tax_cla_03cla = na_chr,
    candidate_structure_tax_cla_04dirpar = na_chr
  )
}

#' Extract an InChIKey connectivity layer from mzTab database identifiers
#'
#' @description Returns the first 14 characters of values that are an InChIKey
#'     or its connectivity layer, and `NA` for other identifiers
#'     (e.g. `chebi:15377`), which do not denote a connectivity layer.
#'
#' @param x Character vector of `database_identifier` values.
#'
#' @return Character vector of connectivity layers or `NA`.
#' @keywords internal
.mztab_inchikey_connectivity <- function(x) {
  .extract_inchikey_parts(sub("^IK:", "", x))$connectivity
}

#' @keywords internal
.mztab_pick_col <- function(df, candidates) {
  .pick_first_col(df = df, candidates = candidates)
}
