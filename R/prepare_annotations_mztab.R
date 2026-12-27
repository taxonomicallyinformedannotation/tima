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
#'     A row with several candidates (values separated by `|` that correspond
#'     across columns) gives one annotation per candidate, without the best
#'     score of the row, which does not tell to which candidate it belongs.
#'   \item SMF (feature) rows — fallback for feature-only files.
#' }
#' When no `input` is provided (or the file does not exist) an empty annotation
#' table is written and the function returns silently.
#'
#' @include coerce_utils.R
#' @include export_params.R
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
  step_params <- .resolve_step_defaults(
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
  export_params(parameters = step_params, step = "prepare_annotations_mztab")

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
  if (nrow(tabs$sme) == 0L) {
    tabs$sml <- .prepare_annotations_mztab_split_summary(tabs$sml)
  }

  src <- .prepare_annotations_mztab_source(tabs)
  mapped <- .prepare_annotations_mztab_feature_ids(tabs = tabs, src = src)
  ann <- .prepare_annotations_mztab_candidates(
    src = src[mapped$row, ],
    mapped = mapped$feature_id,
    metadata = tabs$metadata
  )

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

#' Split the summary rows with several candidates into one row per candidate
#'
#' @description The identifying columns of a row are split when all those with
#'     data hold the same number of `|`-separated values, as the mzTab-M
#'     specification requires. The best confidence of the row is then unknown
#'     for each candidate. Several `adduct_ions` do not tell the adduct of a
#'     feature and are removed.
#'
#' @param sml SML table.
#'
#' @return SML table, in the same order.
#' @noRd
.prepare_annotations_mztab_split_summary <- function(sml) {
  if ("adduct_ions" %in% names(sml)) {
    several <- grepl("|", sml$adduct_ions, fixed = TRUE)
    sml$adduct_ions[several] <- NA_character_
  }
  cols <- intersect(
    c(
      "database_identifier",
      "chemical_formula",
      "smiles",
      "inchi",
      "chemical_name",
      "uri",
      "theoretical_neutral_mass"
    ),
    names(sml)
  )
  parts <- lapply(stats::setNames(nm = cols), function(col) {
    # strsplit() drops an empty last value
    out <- strsplit(paste0(sml[[col]], "|"), "|", fixed = TRUE)
    out[is.na(sml[[col]])] <- list(NA_character_)
    out
  })
  n_candidates <- vapply(
    seq_len(nrow(sml)),
    function(i) {
      values <- lapply(parts, `[[`, i)
      n <- unique(lengths(values[!vapply(values, anyNA, logical(1L))]))
      if (length(n) == 1L) n else 1L
    },
    integer(1L)
  )
  if (all(n_candidates == 1L)) {
    return(sml)
  }

  split <- n_candidates > 1L
  rows <- rep.int(seq_len(nrow(sml)), n_candidates)
  out <- sml[rows, ]
  for (col in cols) {
    values <- as.list(sml[[col]])
    values[split] <- Map(rep_len, parts[[col]][split], n_candidates[split])
    out[[col]] <- unlist(values)
  }
  best <- intersect(
    c("best_id_confidence_value", "best_id_evidence_value"),
    names(sml)
  )
  out[split[rows], best] <- NA
  out
}

#' Resolve the features of each mzTab source row
#'
#' @description Features are SMF rows, named as by `read_mztab()`. Evidence
#'     belongs to the features that refer to it (`SMF$SME_ID_REFS`), else to
#'     those of the summary row that refers to it (`SML$SME_ID_REFS`, legacy),
#'     else to that named by `evidence_input_id`, or to the summary row that
#'     refers to it in a file without features. A summary row belongs to all
#'     its features. Rows left without feature keep their own identifier.
#'
#' @param tabs List of mzTab tables from `read_mztab_tables()`.
#' @param src Source table from `.prepare_annotations_mztab_source()`.
#'
#' @return Data frame with the `row` of `src` and its `feature_id`, one row per
#'     pair, in the order of `src`.
#' @noRd
.prepare_annotations_mztab_feature_ids <- function(tabs, src) {
  n <- nrow(src)
  smf <- tabs$smf
  smf_ids <- as.character(smf$SMF_ID)
  feature_ids <- .mztab_smf_feature_ids(smf)
  invert <- function(refs, value) {
    if (is.null(refs)) {
      return(list())
    }
    refs <- lapply(as.character(refs), .mztab_split_ref_ids)
    split(rep.int(value, lengths(refs)), as.character(unlist(refs)))
  }
  sml_features <- function(rows) {
    lapply(rows, function(i) {
      hit <- feature_ids[match(
        unlist(lapply(
          as.character(tabs$sml$SMF_ID_REFS)[i],
          .mztab_split_ref_ids
        )),
        smf_ids
      )]
      hit <- hit[!is.na(hit)]
      if (length(hit) == 0L) as.character(tabs$sml$SML_ID)[i] else hit
    })
  }

  if ("SME_ID" %in% names(src)) {
    sme_ids <- as.character(src$SME_ID)
    input_ids <- as.character(src$evidence_input_id %||% rep(NA_character_, n))
    out <- unname(invert(smf$SME_ID_REFS, feature_ids)[sme_ids])
    fill <- function(out, value) {
      empty <- lengths(out) == 0L
      out[empty] <- value[empty]
      out
    }
    by_sml <- invert(tabs$sml$SME_ID_REFS, seq_len(nrow(tabs$sml)))[sme_ids]
    out <- fill(out, unname(sml_features(by_sml)))
    by_input <- as.list(feature_ids[match(input_ids, smf_ids)])
    by_input[is.na(by_input)] <- list(character(0))
    out <- fill(out, by_input)
    by_sml <- invert(tabs$sml$SMF_ID_REFS, seq_len(nrow(tabs$sml)))[input_ids]
    out <- fill(out, unname(sml_features(by_sml)))
    unmapped <- lengths(out) == 0L
    if (any(unmapped)) {
      log_warn("%d mzTab evidence rows refer to no feature", sum(unmapped))
      input_ids[input_ids %in% c("", "null", "NA")] <- NA_character_
      out <- fill(out, as.list(input_ids))
    }
  } else if ("SML_ID" %in% names(src)) {
    out <- sml_features(seq_len(n))
  } else {
    out <- as.list(feature_ids)
  }
  data.frame(
    row = rep.int(seq_len(n), lengths(out)),
    feature_id = as.character(unlist(out))
  )
}

#' Parse the spectral similarity of mzTab source rows
#'
#' @description Takes the confidence measure that the metadata declares as a
#'     spectral similarity. Any other one (combined score, mass error, search
#'     engine score) must not pass for it.
#'
#' @param src Source table.
#' @param metadata Metadata table with `key` and `value` columns.
#'
#' @return Numeric vector of similarities, `NA` when missing or outside 0-1.
#' @noRd
.prepare_annotations_mztab_similarity <- function(src, metadata) {
  is_similarity <- function(param) {
    grepl("similarity|cosine|dot[ -]?product", param, ignore.case = TRUE) &
      !grepl("retention|isotop|mass error", param, ignore.case = TRUE)
  }
  declared <- metadata$key[
    grepl("^id_confidence_measure\\[[0-9]+\\]$", metadata$key) &
      is_similarity(metadata$value)
  ]
  similarity <- .parse_numeric_vector(.pick_first_col(
    src,
    c("candidate_score_similarity", declared)
  ))
  if ("best_id_confidence_measure" %in% names(src)) {
    best <- .parse_numeric_vector(.pick_first_col(
      src,
      c("best_id_confidence_value", "best_id_evidence_value")
    ))
    best[!is_similarity(src$best_id_confidence_measure)] <- NA_real_
    similarity <- tidytable::coalesce(similarity, best)
  }
  similarity[
    !is.na(similarity) & (similarity < 0 | similarity > 1)
  ] <- NA_real_
  similarity
}

#' Map mzTab source columns onto the TIMA candidate columns
#'
#' @param src Source table.
#' @param mapped Character vector of feature identifiers, one per row.
#' @param metadata Metadata table with `key` and `value` columns.
#'
#' @return Annotation table with the TIMA candidate columns.
#' @noRd
.prepare_annotations_mztab_candidates <- function(src, mapped, metadata) {
  lib_col <- .pick_first_col(
    src,
    c("identification_method", "candidate_library")
  )
  candidate_score_similarity <- .prepare_annotations_mztab_similarity(
    src = src,
    metadata = metadata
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
    candidate_structure_name = .pick_first_col(
      src,
      c("chemical_name", "description")
    ),
    candidate_structure_smiles_no_stereo = .pick_first_col(
      src,
      c("smiles", "SMILES")
    ),
    candidate_structure_inchi = .pick_first_col(src, c("inchi", "InChI")),
    candidate_structure_inchikey_connectivity_layer = .mztab_inchikey_connectivity(
      .pick_first_col(src, c("database_identifier", "database_id"))
    ),
    candidate_structure_molecular_formula = .pick_first_col(
      src,
      c("chemical_formula", "formula")
    ),
    # Neutral mass only: an ion m/z is not an exact mass.
    candidate_structure_exact_mass = .parse_numeric_vector(
      .pick_first_col(src, "theoretical_neutral_mass")
    ),
    candidate_adduct = .pick_first_col(
      src,
      c("adduct_ion", "adduct_ions", "adduct")
    ),
    candidate_score_similarity = candidate_score_similarity,
    candidate_structure_error_mz = rep.int(NA_real_, n_r),
    candidate_structure_error_rt = rep.int(NA_real_, n_r),
    candidate_count_similarity_peaks_matched = rep.int(NA_integer_, n_r),
    rank_final = .pick_first_col(src, c("rank")),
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
