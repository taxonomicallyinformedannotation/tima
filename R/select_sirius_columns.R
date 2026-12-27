.fast_strip_whitespace <- function(x) {
  n <- length(x)
  if (n == 0L) {
    return(x)
  }
  if (n > 256L) {
    ux <- unique(x)
    if (length(ux) * 2L < n) {
      u_clean <- gsub("\\s+", "", ux, perl = TRUE)
      return(u_clean[fastmatch::fmatch(x, ux)])
    }
  }
  gsub("\\s+", "", x, perl = TRUE)
}

#' @title Select SIRIUS CANOPUS columns
#'
#' @description Standardize CANOPUS chemical classification columns.
#'
#' @include validations_utils.R
#' @include logs_utils.R
#' @include harmonize_names_sirius.R
#' @include validations_params.R
#'
#' @param df [data.frame] Data frame of SIRIUS CANOPUS results.
#' @param sirius_version [character] SIRIUS version ("5" or "6").
#'
#' @return Data frame with standardized CANOPUS columns.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Internal use only - called by prepare_annotations_sirius()
#' standardized <- select_sirius_columns_canopus(
#'   df = canopus_results,
#'   sirius_version = "6"
#' )
#' }
select_sirius_columns_canopus <- function(df, sirius_version) {
  validate_dataframe(df, param_name = "df")

  if (nrow(df) == 0L) {
    log_warn("Empty CANOPUS data frame")
    return(df)
  }

  if (!sirius_version %in% c("5", "6", 5, 6)) {
    cli::cli_abort(
      "sirius_version must be '5' or '6'",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  df <- .normalize_sirius_aliases(df)

  fid_val <- switch(
    as.character(sirius_version),
    "5" = harmonize_names_sirius(df[["id"]]),
    "6" = df[["mappingFeatureId"]]
  )
  col_map <- c(
    "candidate_adduct" = "adduct",
    "candidate_structure_molecular_formula" = "molecularFormula",
    "feature_pred_tax_npc_01pat_val" = "NPC.pathway",
    "feature_pred_tax_npc_01pat_score" = "NPC.pathway.Probability",
    "feature_pred_tax_npc_02sup_val" = "NPC.superclass",
    "feature_pred_tax_npc_02sup_score" = "NPC.superclass.Probability",
    "feature_pred_tax_npc_03cla_val" = "NPC.class",
    "feature_pred_tax_npc_03cla_score" = "NPC.class.Probability",
    "feature_pred_tax_cla_02sup_val" = "ClassyFire.superclass",
    "feature_pred_tax_cla_02sup_score" = "ClassyFire.superclass.probability",
    "feature_pred_tax_cla_03cla_val" = "ClassyFire.class",
    "feature_pred_tax_cla_03cla_score" = "ClassyFire.class.Probability",
    "feature_pred_tax_cla_04dirpar_val" = "ClassyFire.most.specific.class",
    "feature_pred_tax_cla_04dirpar_score" = "ClassyFire.most.specific.class.Probability"
  )
  nms <- names(df)
  keep_map <- col_map[unname(col_map) %in% nms]
  out_list <- c(list(feature_id = fid_val), as.list(df)[unname(keep_map)])
  names(out_list) <- c("feature_id", names(keep_map))
  df <- .fast_distinct_with_key_guard(
    tidytable::as_tidytable(out_list),
    names(out_list)
  )
  # Normalize SIRIUS adduct spacing (e.g., "[M + H]+" -> "[M+H]+")
  if ("candidate_adduct" %in% names(df)) {
    data.table::set(
      df,
      j = "candidate_adduct",
      value = .fast_strip_whitespace(df[["candidate_adduct"]])
    )
  }
  df
}

#' Mass of the neutral losses of adducts, deprotonation excluded
#'
#' @param adducts [character] Adducts, without whitespace.
#'
#' @return Numeric vector, 0 without loss.
#' @noRd
.mass_of_adduct_losses <- function(adducts) {
  u_adducts <- unique(adducts)
  losses <- regmatches(
    u_adducts,
    gregexpr("(?<=-)[0-9]*(?!H[]+-])[A-Z][A-Za-z0-9]*", u_adducts, perl = TRUE)
  )
  charges <- vapply(
    u_adducts,
    function(ad) {
      if (is.na(ad) || !nzchar(ad)) {
        return(1)
      }
      m <- regmatches(ad, regexpr("\\]([0-9]+)[+-]|[+-]([0-9]+)$", ad))
      z <- if (length(m) == 1L && nzchar(m)) {
        as.integer(gsub("[^0-9]", "", m))
      } else {
        1L
      }
      if (is.na(z) || z < 1L) 1 else as.numeric(z)
    },
    numeric(1L)
  )
  masses <- vapply(
    X = seq_along(losses),
    FUN = function(i) {
      terms <- losses[[i]]
      count <- as.integer(sub("^$", "1", sub("[A-Z].*$", "", terms)))
      sum(count * calculate_formula_mass(sub("^[0-9]+", "", terms))) /
        charges[[i]]
    },
    FUN.VALUE = numeric(1L)
  )
  masses[match(adducts, u_adducts)]
}

#' @title Select SIRIUS formula columns
#'
#' @description Standardize SIRIUS formula-level columns. The m/z error is the
#'     one of the ion, also for adducts with an in-source loss.
#'
#' @param df [data.frame] Data frame of SIRIUS formula results.
#' @param sirius_version [character] SIRIUS version ("5" or "6").
#'
#' @return Data frame with standardized formula columns.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Internal use only - called by prepare_annotations_sirius()
#' formulas <- select_sirius_columns_formulas(
#'   df = sirius_formulas,
#'   sirius_version = "6"
#' )
#' }
select_sirius_columns_formulas <- function(df, sirius_version) {
  df <- .normalize_sirius_aliases(df)

  mass_error_ppm <- if ("massErrorPrecursor.ppm." %in% names(df)) {
    as.numeric(df[["massErrorPrecursor.ppm."]])
  } else {
    rep(NA_real_, nrow(df))
  }
  fid_val <- switch(
    as.character(sirius_version),
    "5" = harmonize_names_sirius(df[["id"]]),
    "6" = df[["mappingFeatureId"]]
  )
  ## exact_mass is recomputed from SMILES via process_smiles() downstream.
  ## Keep only mass error for scoring.
  err_mz <- as.numeric(df[["ionMass"]]) * mass_error_ppm * 1E-6

  nms <- names(df)
  out_list <- list(feature_id = fid_val)
  if ("adduct" %in% nms) {
    out_list[["candidate_adduct"]] <- .fast_strip_whitespace(df[["adduct"]])
    # SIRIUS 6 compares the ion to its formula before the in-source loss
    err_ion <- err_mz + .mass_of_adduct_losses(out_list[["candidate_adduct"]])
    err_mz <- ifelse(abs(err_ion) < abs(err_mz), err_ion, err_mz)
  }
  if ("molecularFormula" %in% nms) {
    out_list[["candidate_structure_molecular_formula"]] <- df[[
      "molecularFormula"
    ]]
  }
  out_list[["candidate_structure_error_mz"]] <- err_mz
  tail_map <- c(
    "candidate_score_sirius_zodiac" = "ZodiacScore",
    "candidate_score_sirius_sirius" = "SiriusScore",
    "candidate_score_sirius_tree" = "TreeScore",
    "candidate_score_sirius_isotope" = "IsotopeScore",
    "candidate_score_sirius_intensity" = "explainedIntensity",
    "candidate_count_sirius_peaks_explained" = "numExplainedPeaks"
  )
  keep_tail <- tail_map[unname(tail_map) %in% nms]
  if (length(keep_tail) > 0L) {
    tail_list <- as.list(df)[unname(keep_tail)]
    names(tail_list) <- names(keep_tail)
    out_list <- c(out_list, tail_list)
  }
  tidytable::as_tidytable(out_list)
}

#' @title Select SIRIUS structure columns
#'
#' @description Standardize SIRIUS structure-level columns.
#'
#' @param df [data.frame] Data frame of SIRIUS structure results.
#' @param sirius_version [character] SIRIUS version ("5" or "6").
#'
#' @return Data frame with standardized structure columns.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' # Internal use only - called by prepare_annotations_sirius()
#' structures <- select_sirius_columns_structures(
#'   df = sirius_structures,
#'   sirius_version = "6"
#' )
#' }
select_sirius_columns_structures <- function(df, sirius_version) {
  conf_col <- switch(
    as.character(sirius_version),
    "5" = "ConfidenceScore",
    "6" = "ConfidenceScoreApproximate"
  )
  col_map <- c(
    "feature_id" = "feature_id",
    "candidate_adduct" = "adduct",
    "candidate_structure_name" = "name",
    ## SMILES is the single source of truth for structure
    ## identity.  All structural identifiers (InChIKey, formula,
    ## mass, xlogp) are strictly recomputed from SMILES via
    ## process_smiles() downstream.
    "candidate_structure_smiles_no_stereo" = "smiles",
    ## molecularFormula is kept as a SIRIUS join key (to connect
    ## structure candidates with formula-level scores and CANOPUS).
    ## It will be overwritten by the RDKit-derived formula in
    ## recompute_structure_fields_from_smiles() downstream.
    "candidate_structure_molecular_formula" = "molecularFormula",
    # ISSUE see #147
    "candidate_score_sirius_confidence" = conf_col,
    "candidate_score_sirius_csi" = "CSI.FingerIDScore",
    "candidate_score_sirius_msnovelist" = "ModelScore"
  )
  nms <- names(df)
  keep_map <- col_map[unname(col_map) %in% nms]
  out_list <- as.list(df)[unname(keep_map)]
  names(out_list) <- names(keep_map)
  df <- .fast_distinct_with_key_guard(
    tidytable::as_tidytable(out_list),
    c("feature_id", "candidate_structure_smiles_no_stereo", "candidate_adduct")
  )
  n_rows <- nrow(df)
  data.table::set(
    df,
    j = "candidate_library",
    value = rep.int("SIRIUS", n_rows)
  )
  na_chr <- rep.int(NA_character_, n_rows)
  sirius_tax_cols <- c(
    "candidate_structure_tax_npc_01pat",
    "candidate_structure_tax_npc_02sup",
    "candidate_structure_tax_npc_03cla",
    "candidate_structure_tax_cla_chemontid",
    "candidate_structure_tax_cla_01kin",
    "candidate_structure_tax_cla_02sup",
    "candidate_structure_tax_cla_03cla",
    "candidate_structure_tax_cla_04dirpar"
  )
  data.table::set(
    df,
    j = sirius_tax_cols,
    value = rep(list(na_chr), length(sirius_tax_cols))
  )
  # Normalize SIRIUS adduct spacing (e.g., "[M + H]+" -> "[M+H]+")
  if ("candidate_adduct" %in% names(df)) {
    data.table::set(
      df,
      j = "candidate_adduct",
      value = .fast_strip_whitespace(df[["candidate_adduct"]])
    )
  }
  df
}

# Normalize common SIRIUS column aliases across versions/export formats.
.normalize_sirius_aliases <- function(df) {
  alias_map <- list(
    "NPC.pathway" = "NPC#pathway",
    "NPC.pathway.Probability" = "NPC#pathway Probability",
    "NPC.superclass" = "NPC#superclass",
    "NPC.superclass.Probability" = "NPC#superclass Probability",
    "NPC.class" = "NPC#class",
    "NPC.class.Probability" = "NPC#class Probability",
    "ClassyFire.superclass" = "ClassyFire#superclass",
    "ClassyFire.superclass.probability" = "ClassyFire#superclass probability",
    "ClassyFire.class" = "ClassyFire#class",
    "ClassyFire.class.Probability" = "ClassyFire#class Probability",
    "ClassyFire.most.specific.class" = "ClassyFire#most specific class",
    "ClassyFire.most.specific.class.Probability" = "ClassyFire#most specific class Probability",
    "massErrorPrecursor.ppm." = "massErrorPrecursor(ppm)"
  )

  existing_cols <- names(df)
  targets_needed <- setdiff(names(alias_map), existing_cols)
  first_srcs <- vapply(
    targets_needed,
    function(target) {
      src <- intersect(alias_map[[target]], existing_cols)
      if (length(src) > 0L) src[[1L]] else NA_character_
    },
    character(1L)
  )
  valid <- !is.na(first_srcs)
  if (any(valid)) {
    m <- match(first_srcs[valid], existing_cols)
    existing_cols[m] <- targets_needed[valid]
    names(df) <- existing_cols
  }

  df
}

.get_col_or_na <- function(df, col) {
  if (col %in% names(df)) {
    return(as.character(df[[col]]))
  }
  rep(NA_character_, nrow(df))
}

#' @title Select SIRIUS spectral match columns
#'
#' @description Standardize SIRIUS spectral-match columns (including analog
#'     hits)
#'     into the common annotation model.
#'
#' @param df [data.frame] Data frame of SIRIUS spectral match results.
#' @param sirius_version [character] SIRIUS version ("5" or "6").
#'
#' @return Data frame with standardized spectral-match columns.
#' @keywords internal
select_sirius_columns_spectral <- function(df, sirius_version) {
  validate_dataframe(df, param_name = "df")

  if (nrow(df) == 0L) {
    return(tidytable::tidytable())
  }

  feature_id <- switch(
    as.character(sirius_version),
    "5" = harmonize_names_sirius(.get_col_or_na(df, "id")),
    "6" = tidytable::coalesce(
      .get_col_or_na(df, "mappingFeatureId"),
      .get_col_or_na(df, "providedFeatureId")
    )
  )

  analog_vals <- .get_col_or_na(df, "analogHit")
  analog_logical <- analog_vals %in% c("true", "TRUE", "True", "t", "T", "1")
  other_analog <- which(
    !analog_logical &
      !is.na(analog_vals) &
      !analog_vals %in% c("false", "FALSE", "False", "f", "F", "0")
  )
  if (length(other_analog) > 0L) {
    analog_logical[other_analog] <- tolower(trimws(analog_vals[
      other_analog
    ])) %in%
      c("true", "t", "1")
  }

  # Mass deviation: feature precursor (ionMass) minus library reference
  # precursor
  # (referencePrecursorMz), both provided directly by SIRIUS spectral_matches.
  # For direct hits this is the instrument mass error (should be small).
  # For analog hits this is the structural delta-mass (e.g. +14 Da methylation).
  ion_mz <- as.numeric(.get_col_or_na(df, "ionMass"))
  ref_mz <- as.numeric(.get_col_or_na(
    df,
    "referencePrecursorMz"
  ))
  raw_mz_dev <- ion_mz - ref_mz

  result <- tidytable::tidytable(
    feature_id = feature_id,
    candidate_library = ifelse(
      analog_logical,
      "SIRIUS spectral (analog)",
      "SIRIUS spectral"
    ),
    candidate_adduct = .fast_strip_whitespace(.get_col_or_na(
      df,
      "referenceAdduct"
    )),
    candidate_structure_error_mz = raw_mz_dev,
    candidate_spectrum_id = .get_col_or_na(df, "referenceSplash"),
    candidate_structure_name = .get_col_or_na(df, "referenceName"),
    ## SMILES is the single source of truth for structure identity.
    ## All structural identifiers (InChIKey, formula, mass, xlogp)
    ## are strictly recomputed from SMILES via process_smiles()
    ## downstream.
    candidate_structure_smiles_no_stereo = .get_col_or_na(
      df,
      "referenceSmiles"
    ),
    candidate_score_similarity = as.numeric(.get_col_or_na(
      df,
      "similarity"
    )),
    candidate_count_similarity_peaks_matched = as.integer(.get_col_or_na(
      df,
      "sharedPeaks"
    )),
    candidate_structure_tax_npc_01pat = NA_character_,
    candidate_structure_tax_npc_02sup = NA_character_,
    candidate_structure_tax_npc_03cla = NA_character_,
    candidate_structure_tax_cla_chemontid = NA_character_,
    candidate_structure_tax_cla_01kin = NA_character_,
    candidate_structure_tax_cla_02sup = NA_character_,
    candidate_structure_tax_cla_03cla = NA_character_,
    candidate_structure_tax_cla_04dirpar = NA_character_
  )
  if (anyNA(result$feature_id)) {
    result <- result[which(!is.na(result$feature_id)), ]
  }
  result <- .fast_distinct_with_key_guard(
    result,
    c(
      "feature_id",
      "candidate_structure_smiles_no_stereo",
      "candidate_spectrum_id",
      "candidate_adduct"
    )
  )

  result
}
