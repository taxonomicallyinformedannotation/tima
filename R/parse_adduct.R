.PARSE_ADDUCT_CACHE <- new.env(hash = TRUE, parent = emptyenv())
.PARSE_ADDUCT_STATE <- new.env(parent = emptyenv())
.PARSE_ADDUCT_STATE$quiet <- FALSE

#' Execute an expression with adduct-parse validation warnings suppressed
#' @keywords internal
.with_quiet_adduct_parse <- function(expr) {
  old <- .PARSE_ADDUCT_STATE$quiet
  .PARSE_ADDUCT_STATE$quiet <- TRUE
  on.exit(assign("quiet", old, envir = .PARSE_ADDUCT_STATE), add = TRUE)
  force(expr)
}

#' @title Parse adduct
#'
#' @description This function parses mass spectrometry adduct notation strings
#'     into their components: multimer count, isotope shift, modifications,
#'     charge state, and charge sign. It handles complex adducts with multiple
#'     additions/losses.
#'
#' @include adducts_utils.R
#' @include coerce_utils.R
#' @include constants.R
#' @include validations_utils.R
#' @include logs_utils.R
#'
#' @param adduct_string [character] The adduct in
#'     standard
#'     notation (e.g., "\[M+H\]+", "\[2M+Na\]+", "\[M-H2O+H\]+")
#' @param regex [character] Regular expression pattern for
#'     parsing
#'     (default: uses ADDUCT_REGEX_PATTERN from constants)
#'
#' @return Named numeric vector containing:
#'   \item{n_mer}{Integer number of monomers (e.g., 2 for dimer, 1 for monomer)}
#' \item{n_iso}{Integer isotope shift (e.g., 1 for M+1 isotopologue, 0 for
#'     monoisotopic)}
#' \item{los_add_clu}{Numeric total mass change in Daltons from all
#'     modifications}
#'   \item{n_charges}{Integer absolute number of charges (always positive)}
#' \item{charge}{Integer charge polarity (+1 for positive mode, -1 for negative
#'     mode)}
#'   Returns all zeros if parsing fails.
#'
#' @family mass-spectrometry
#'
#' @export
#'
#' @examples
#' # Simple adducts
#' parse_adduct("[M+H]+") # Protonated molecule
#' parse_adduct("[M-H]-") # Deprotonated molecule
#' parse_adduct("[M+Na]+") # Sodium adduct
#'
#' # Complex adducts
#' parse_adduct("[2M+Na]+") # Dimer with sodium
#' parse_adduct("[M-H2O+H]+") # Protonated with water loss
#'
#' \dontrun{
#' # Advanced cases
#' parse_adduct("[M1+H]+") # M+1 isotopologue
#' parse_adduct("[2M1-C6H12O6 (hexose)+NaCl+H]2+") # Complex modification
#' }
parse_adduct <- function(
  adduct_string,
  regex = ADDUCT_REGEX_PATTERN
) {
  if (missing(adduct_string)) {
    return(create_failed_parse_result())
  }
  use_cache <- .is_nonempty_scalar_string(adduct_string) &&
    identical(regex, ADDUCT_REGEX_PATTERN)
  if (use_cache) {
    cached <- .PARSE_ADDUCT_CACHE[[adduct_string]]
    if (!is.null(cached)) {
      return(cached)
    }
  }

  parsed <- .parse_adduct_uncached(adduct_string, regex)
  if (use_cache) {
    .store_parsed_adduct(adduct_string, parsed)
  }
  parsed
}

#' Parse an adduct string without touching the cache
#' @noRd
.parse_adduct_uncached <- function(adduct_string, regex) {
  failed_parse <- create_failed_parse_result()
  if (.parse_adduct_input_failed(adduct_string)) {
    return(failed_parse)
  }

  # Strip parenthetical notes first so '/' inside e.g. "(methylpentose/desoxyhexose)"
  # is not mistaken for an alternative-adduct separator.
  adduct_no_comments <- remove_comments(adduct_string)
  if (grepl("[/|]", adduct_no_comments)) {
    return(.parse_adduct_alternatives(
      adduct_no_comments,
      adduct_string = adduct_string,
      regex = regex,
      failed_parse = failed_parse
    ))
  }
  parse_single_adduct(adduct_string, regex, failed_parse)
}

#' TRUE for a single, non-missing, non-empty character string
#' @noRd
.is_nonempty_scalar_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

#' TRUE when the parse_adduct() input cannot be parsed at all
#'
#' Emits the validation warning through .warn_invalid_adduct_input().
#' @noRd
.parse_adduct_input_failed <- function(adduct_string) {
  if (is.null(adduct_string) || length(adduct_string) == 0L) {
    return(TRUE)
  }
  if (length(adduct_string) == 1L && is.na(adduct_string)) {
    return(TRUE)
  }
  validation_result <- validate_adduct_string(adduct_string)
  if (validation_result$valid) {
    return(FALSE)
  }
  .warn_invalid_adduct_input(adduct_string, validation_result$message)
  TRUE
}

#' Warn about an invalid adduct unless quiet, missing, empty, or not scalar
#' @noRd
.warn_invalid_adduct_input <- function(adduct_string, message) {
  if (
    !isTRUE(.PARSE_ADDUCT_STATE$quiet) &&
      length(adduct_string) == 1L &&
      !is.na(adduct_string) &&
      nchar(adduct_string) > 0L
  ) {
    warning(message, call. = FALSE)
    log_warn(message)
  }
  invisible(NULL)
}

#' Parse the first parseable alternative of a composite ("/" or "|") adduct
#' @noRd
.parse_adduct_alternatives <- function(
  adduct_no_comments,
  adduct_string,
  regex,
  failed_parse
) {
  alternatives <- trimws(strsplit(adduct_no_comments, "[/|]")[[1L]])
  alternatives <- alternatives[nchar(alternatives) > 0L]

  result <- Find(
    f = function(alt) {
      .is_parseable_adduct(
        alt,
        regex = regex,
        failed_parse = failed_parse,
        adduct_string = adduct_string
      )
    },
    x = alternatives
  )
  if (!is.null(result)) {
    return(parse_single_adduct(result, regex, failed_parse))
  }

  log_debug(
    "Could not parse any alternative from: %s",
    adduct_string
  )
  failed_parse
}

#' Cache a successful parse result (failed parses are never cached)
#' @noRd
.store_parsed_adduct <- function(adduct_string, parsed) {
  if (!all(parsed == 0)) {
    .PARSE_ADDUCT_CACHE[[adduct_string]] <- parsed
  }
  invisible(parsed)
}

#' Parse a single adduct (internal helper)
#' @keywords internal
parse_single_adduct <- function(adduct_string, regex, failed_parse) {
  parse_result <- match_adduct_regex(adduct_string, regex)
  if (!parse_result$valid) {
    log_debug(
      "Invalid adduct format: %s. Expected format: [nM<isotope><modifications>]charge (e.g., [M+H]+)",
      adduct_string
    )
    return(failed_parse)
  }

  matches <- parse_result$matches
  n_mer <- extract_multimer_count(matches[2L])
  n_iso <- extract_isotope_shift(matches[3L])
  charge_info <- extract_charge_info(matches[5L], matches[6L])

  modifications <- process_modifications(matches[4L])
  if (!modifications$valid) {
    log_debug(
      "Failed to process modifications in: %s. %s",
      adduct_string,
      modifications$message
    )
    return(failed_parse)
  }

  if (
    anyNA(c(
      n_mer,
      n_iso,
      modifications$total_mass,
      charge_info$n_charges,
      charge_info$charge_sign
    ))
  ) {
    log_debug(
      "Unexpected NA values during adduct parsing for: %s",
      adduct_string
    )
    return(failed_parse)
  }

  c(
    n_mer = n_mer,
    n_iso = n_iso,
    los_add_clu = modifications$total_mass,
    n_charges = charge_info$n_charges,
    charge = charge_info$charge_sign
  )
}

#' Create failed parse result
#' @keywords internal
create_failed_parse_result <- function() {
  c(
    n_mer = 0L,
    n_iso = 0L,
    los_add_clu = 0,
    n_charges = 0L,
    charge = 0L
  )
}

#' Validate adduct string format
#' @keywords internal
validate_adduct_string <- function(adduct_string) {
  if (!is.character(adduct_string)) {
    return(list(
      valid = FALSE,
      message = paste0(
        "Adduct string must be character type, got: ",
        class(adduct_string)[1L]
      )
    ))
  }

  if (length(adduct_string) != 1L) {
    return(list(
      valid = FALSE,
      message = paste0(
        "Adduct string must be a single value, got length: ",
        length(adduct_string)
      )
    ))
  }

  if (nchar(adduct_string) == 0L) {
    return(list(
      valid = FALSE,
      message = "Adduct string cannot be empty"
    ))
  }

  list(valid = TRUE, message = "")
}

#' Match adduct string against regex pattern
#' @keywords internal
match_adduct_regex <- function(adduct_string, regex) {
  # Apply all pre-parse normalizations (whitespace, comments, aliases,
  # radical markers, trailing charge reordering) in one place.
  adduct_string <- normalize_adduct_string(adduct_string)

  matches <- tryCatch(
    {
      stri_match_first_regex(str = adduct_string, pattern = regex)
    },
    error = function(e) {
      log_error(
        "Regex matching failed: %s",
        conditionMessage(e)
      )
      NULL
    }
  )

  if (is.null(matches)) {
    return(list(valid = FALSE, matches = NULL))
  }

  if (is.na(matches[1L, 1L])) {
    return(list(valid = FALSE, matches = NULL))
  }

  list(valid = TRUE, matches = matches)
}

# Pre-computed substring aliases for solvents / common groups. Built from
# `adducts_translations` at package load time: we keep entries whose name is
# a pure `+Alias` or `-Alias` fragment (not a whole adduct like `[M+H]+`).
# Sorted by decreasing pattern length so longer aliases win over shorter
# ones (e.g. "+IsoProp" before "+H").
.SOLVENT_ALIAS_TABLES <- local({
  tab <- adducts_translations
  keys <- names(tab)
  mask <- grepl("^[+-][A-Za-z]", keys) & !grepl("\\[|\\]", keys)
  if (!any(mask)) {
    list(patterns = character(0L), replacements = character(0L))
  } else {
    patterns <- keys[mask]
    replacements <- unname(tab[mask])
    ord <- order(nchar(patterns), decreasing = TRUE)
    patterns <- patterns[ord]
    replacements <- replacements[ord]
    # Build regex patterns that preserve an optional multiplicity prefix,
    # e.g. "+2ACN" -> "+2C2H3N" instead of "+ACN" -> "+C2H3N" only.
    # Pattern:       ([+-])(\d*)<alias_body>
    # Replacement:   \1\2<formula_body> (base R backref syntax)
    patterns_re <- vapply(
      patterns,
      function(p) {
        sign_char <- substr(p, 1L, 1L)
        body <- substring(p, 2L)
        paste0("(\\", sign_char, ")(\\d*)\\Q", body, "\\E")
      },
      character(1L)
    )
    repl <- vapply(
      replacements,
      function(r) paste0("\\1\\2", substring(r, 2L)),
      character(1L)
    )
    list(patterns = unname(patterns_re), replacements = unname(repl))
  }
})

#' Normalize an adduct string before regex parsing
#'
#' @description Applies whitespace/comment cleanup plus a suite of
#'     source-specific notation fixes so that adduct strings emitted by
#'     databases (GNPS, MassBank, mzmine, cliqueMS, MoNA, ...) can be parsed
#'     by a single canonical regex:
#'     \itemize{
#'       \item comments in parens are removed;
#'       \item internal whitespace is stripped;
#'       \item trailing radical marker `*` (e.g. `[M]+*`) is removed;
#'       \item non-standard trailing charge `]+2` is rewritten to `]2+`;
#'       \item solvent aliases (`+ACN`, `+IsoProp`, `+MeOH`, `+DMSO`, `+FA`,
#'         `+HAc`, `+CH3COO`, `+NH4` → `+H4N`, ...) are expanded to element formulas
#'         via \code{adducts_translations}.
#'     }
#'
#' @param adduct_string Scalar character adduct notation
#'
#' @return Normalized adduct string (scalar character)
#' @keywords internal
normalize_adduct_string <- function(adduct_string) {
  if (is.null(adduct_string) || is.na(adduct_string)) {
    return(adduct_string)
  }

  # Remove parenthetical comments (rely on space before parens to detect).
  adduct_string <- remove_comments(adduct_string)
  # Strip all remaining whitespace (internal spaces cause mismatches like
  # "[M + K]+" vs "[M+K]+").
  adduct_string <- gsub("\\s+", "", adduct_string)

  # Strip trailing radical/odd-electron markers such as `*` or `.`, which
  # appear in MassBank / NIST notation e.g. "[M]+*", "[M+Li]+*".
  adduct_string <- sub(
    pattern = "([+-])[*.]+$",
    replacement = "\\1",
    x = adduct_string
  )

  # Normalize non-standard trailing charge notation: "]+2" / "]-2" produced
  # by some databases -> canonical "]2+" / "]2-".
  adduct_string <- sub(
    pattern = "\\]([+-])(\\d+)$",
    replacement = "]\\2\\1",
    x = adduct_string
  )

  # An acid is its anion when it carries the charge itself ("[M+FA]-") and the
  # whole acid next to another charge carrier ("[M+FA+H]+", "[M+FA-2H]2-").
  adduct_string <- .expand_acid_aliases(adduct_string)

  # Expand solvent / common-group aliases (+ACN, +IsoProp, +MeOH, +DMSO, ...).
  if (length(.SOLVENT_ALIAS_TABLES$patterns) > 0L) {
    adduct_string <- stri_replace_all_regex(
      str = adduct_string,
      pattern = .SOLVENT_ALIAS_TABLES$patterns,
      replacement = .SOLVENT_ALIAS_TABLES$replacements,
      vectorize_all = FALSE
    )
  }

  adduct_string
}

#' Write the aliases of acids as acid or anion, whichever the charge asks for
#' @keywords internal
.expand_acid_aliases <- function(adduct_string) {
  carrier <- paste0(
    "[+-]\\d*(H\\d*|Na\\d*|K\\d*|Li\\d*|NH4|H4N|F|Cl|Br|I)",
    "(?=[+\\]-])"
  )
  if (grepl(carrier, adduct_string, perl = TRUE)) {
    return(
      gsub("([+]\\d*)FA(?=[+\\]-])", "\\1CH2O2", adduct_string, perl = TRUE)
    )
  }
  if (!endsWith(adduct_string, "]-")) {
    return(adduct_string)
  }
  stri_replace_all_regex(
    str = adduct_string,
    pattern = c(
      "\\+H?FA(?=[+\\]-])",
      "\\+H[Aa]c(?=[+\\]-])",
      "\\+TFA(?=[+\\]-])"
    ),
    replacement = c("+CHO2", "+C2H3O2", "+C2F3O2"),
    vectorize_all = FALSE
  )
}

#' Extract multimer count from regex match
#' @keywords internal
extract_multimer_count <- function(match_value) {
  if (is.na(match_value) || match_value == "") {
    return(1L)
  }
  as.integer(match_value)
}

#' Extract isotope shift from regex match
#'
#' @description Returns the signed nominal isotope shift `n_iso` of the
#'     notation `[M+n...]` / `[M-n...]` (e.g. `+1` for M+1, `-2` for M-2).
#'     An unsigned number (`[M1+H]+`) is read as positive.
#' @keywords internal
extract_isotope_shift <- function(match_value) {
  if (is.na(match_value) || match_value == "") {
    return(0L)
  }
  isotope_num <- .parse_integer_vector(match_value)
  if (is.na(isotope_num)) {
    return(0L)
  }
  isotope_num
}

#' Extract charge information from regex matches
#' @keywords internal
extract_charge_info <- function(charge_count_match, charge_sign_match) {
  n_charges <- if (is.na(charge_count_match) || charge_count_match == "") {
    1L
  } else {
    as.integer(charge_count_match)
  }

  charge_sign <- if (is.na(charge_sign_match) || charge_sign_match == "+") {
    1L
  } else {
    -1L
  }

  list(
    n_charges = n_charges,
    charge_sign = charge_sign
  )
}

#' Process adduct modifications and calculate total mass change
#' @keywords internal
process_modifications <- function(modifications_raw) {
  if (is.na(modifications_raw) || modifications_raw == "") {
    return(list(
      valid = TRUE,
      total_mass = 0,
      message = ""
    ))
  }

  # Clean up modifications string (remove comments in parentheses)
  modifications_clean <- remove_comments(modifications_raw)

  mod_components <- parse_modification_components(modifications_clean)
  if (!mod_components$valid) {
    return(list(
      valid = FALSE,
      total_mass = 0,
      message = mod_components$message
    ))
  }

  mass_result <- calculate_modification_masses(
    mod_components$elements,
    mod_components$signs,
    mod_components$multiplicities
  )

  if (!mass_result$valid) {
    return(list(
      valid = FALSE,
      total_mass = 0,
      message = mass_result$message
    ))
  }

  list(
    valid = TRUE,
    total_mass = mass_result$total_mass,
    message = ""
  )
}

#' Remove comments from modification string
#' @keywords internal
remove_comments <- function(modification_string) {
  gsub(
    pattern = " \\(.*?\\)",
    replacement = "",
    x = modification_string,
    fixed = FALSE
  )
}

#' Parse modification components (elements, signs, multiplicities)
#' @keywords internal
parse_modification_components <- function(modifications_clean) {
  if (
    !is.character(modifications_clean) ||
      length(modifications_clean) != 1L ||
      is.na(modifications_clean) ||
      !nzchar(modifications_clean)
  ) {
    return(list(
      valid = FALSE,
      message = "Could not extract modification elements"
    ))
  }

  # Pattern for individual modifications
  mod_pattern <- "[+-](\\d*)"

  # Extract modification elements (e.g., "H", "H2O", "Na")
  mod_split <- tryCatch(
    list(
      ok = TRUE,
      elements = stri_split_regex(
        str = gsub(pattern = " .*", replacement = "", x = modifications_clean),
        pattern = mod_pattern
      )[[1L]][-1L]
    ),
    error = function(e) {
      log_warn(
        "Failed to split modification components: %s",
        conditionMessage(e)
      )
      list(ok = FALSE, message = conditionMessage(e))
    }
  )

  if (!isTRUE(mod_split$ok)) {
    return(list(valid = FALSE, message = mod_split$message))
  }
  mod_elements <- mod_split$elements

  if (length(mod_elements) == 0L) {
    return(list(
      valid = FALSE,
      message = "Could not extract modification elements"
    ))
  }

  # Extract modification signs (+1 for addition, -1 for loss)
  mod_signs_raw <- stri_extract_all_regex(
    str = modifications_clean,
    pattern = mod_pattern
  )[[1L]]

  if (length(mod_elements) != length(mod_signs_raw)) {
    if (length(mod_elements) < length(mod_signs_raw)) {
      mod_elements <- c(
        mod_elements,
        rep("", length(mod_signs_raw) - length(mod_elements))
      )
    } else {
      mod_elements <- mod_elements[seq_along(mod_signs_raw)]
    }
  }

  mod_signs <- ifelse(
    test = gsub(pattern = "\\d*", replacement = "", x = mod_signs_raw) == "+",
    yes = 1L,
    no = -1L
  )

  # Extract modification multiplicities (e.g., 2 in +2H)
  mod_multiplicities_raw <- gsub(
    pattern = "[+-]",
    replacement = "",
    x = mod_signs_raw
  )

  mod_multiplicities <- ifelse(
    test = mod_multiplicities_raw != "",
    yes = as.integer(mod_multiplicities_raw),
    no = 1L
  )

  # A leading number >= 10 that forms a known isotope with the following
  # element symbol (13C, 15N, 18O, 34S, ...) is a mass number, not a count:
  # "+13C2" is two 13C atoms, "+10H" is ten protons. Numbers < 10 are always
  # counts, so "+2H" stays two hydrogen atoms rather than deuterium. The main
  # isotope is the element itself ("+35Cl" is "+Cl").
  lead_symbol <- sub("^([A-Z][a-z]?).*$", "\\1", mod_elements, perl = TRUE)
  iso_mask <- mod_multiplicities >= 10L &
    paste0(mod_multiplicities, lead_symbol) %in%
      names(ISOTOPE_MONOISOTOPIC_MASS)
  mod_elements[iso_mask] <- paste0(
    mod_multiplicities[iso_mask],
    mod_elements[iso_mask]
  )
  main_mass_number <- round(unname(ISOTOPE_MONOISOTOPIC_MASS[lead_symbol]))
  main_mask <- mod_multiplicities >= 10L &
    !is.na(main_mass_number) &
    mod_multiplicities == main_mass_number
  mod_multiplicities[iso_mask | main_mask] <- 1L

  list(
    valid = TRUE,
    elements = mod_elements,
    signs = mod_signs,
    multiplicities = mod_multiplicities,
    message = ""
  )
}

#' Calculate total mass change from modifications
#' @keywords internal
calculate_modification_masses <- function(elements, signs, multiplicities) {
  mod_masses <- tryCatch(
    {
      calculate_formula_mass(x = elements)
    },
    error = function(e) {
      log_debug(
        "Failed to calculate modification masses: %s",
        conditionMessage(e)
      )
      NULL
    }
  )

  if (is.null(mod_masses)) {
    return(list(
      valid = FALSE,
      total_mass = 0,
      message = "Mass calculation failed for modification elements"
    ))
  }

  total_mass_change <- sum(mod_masses * multiplicities * signs)

  list(
    valid = TRUE,
    total_mass = total_mass_change,
    message = ""
  )
}

#' Check if an alternative adduct string is parseable
#' @noRd
.is_parseable_adduct <- function(
  alt_adduct,
  regex,
  failed_parse,
  adduct_string
) {
  parsed <- parse_single_adduct(alt_adduct, regex, failed_parse)
  if (!all(parsed == 0)) {
    log_debug(
      "Successfully parsed alternative %s from composite adduct %s",
      alt_adduct,
      adduct_string
    )
    return(TRUE)
  }
  FALSE
}
