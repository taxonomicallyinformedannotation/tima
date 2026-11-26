#' Electron mass in Daltons (CODATA 2018 recommended value)
#' @keywords internal
ELECTRON_MASS_DALTONS <- 0.000548579909065

#' Isotope mass shift in Daltons
#' @description Represents the average mass difference between isotopes,
#'     primarily the 13C - 12C difference (1.0033548 Da). This is used for
#'     calculating masses of isotopically labelled compounds (M+1, M+2, etc.).
#'     The value is very close to the neutron-proton mass difference.
#' @keywords internal
ISOTOPE_MASS_SHIFT_DALTONS <- 1.0033548378


#' Default log level
#' @description Default logging level if TIMA_LOG_LEVEL environment variable
#' is not set. Valid values: "TRACE", "DEBUG", "INFO", "WARN", "ERROR", "FATAL"
#' @keywords internal
DEFAULT_LOG_LEVEL <- "INFO"


#' Maximum allowed mass tolerance in ppm
#' Tolerances above this value may produce excessive false positives
#' @keywords internal
MAX_TOLERANCE_PPM <- 20

#' Maximum allowed retention time tolerance for adduct grouping (minutes)
#' @keywords internal
MAX_TOLERANCE_RT_ADDUCTS <- 0.05

#' Retention time window (minutes) within which features are treated as
#'     co-eluting ions of one chromatographic peak when resolving duplicate
#'     rank-1 structures across retention times
#'     (`resolve_cross_rt_duplicate_candidates()`): a 1D complete-linkage
#'     cluster has diameter <= this value.
#' @keywords internal
COELUTION_RT_TOLERANCE_MIN <- 0.05

#' Minimum mass value (Da) - used for validation
#' @keywords internal
MIN_MASS_DALTONS <- 0

#' Maximum practical mass value (Da) for small molecules
#' Used for sanity checking, not hard limit
#' @keywords internal
MAX_MASS_DALTONS <- 5000

#' Number of decimals to use when grouping neutral masses for cross-adduct
#' candidate propagation.
#' @description 4 decimals corresponds to 0.1 mDa resolution, which is
#'     sufficient to distinguish distinct monoisotopic neutral masses of small
#'     molecules while tolerating floating-point drift introduced by adduct
#'     inversion.
#' @keywords internal
NEUTRAL_MASS_GROUP_DECIMALS <- 4L

#' Absolute tolerance (Da) for matching neutral masses across features when
#' propagating anchor InChIKeys.
#' @description 5 mDa ~ 10-15 ppm at typical small-molecule masses, which
#'     comfortably absorbs the accumulated error of inverting multiple
#'     adduct formulas (e.g. `[M+NH4]+` vs `[2M+Na]+`) while remaining
#'     tight enough to keep distinct monoisotopic neutral masses in
#'     separate groups.
#' @keywords internal
NEUTRAL_MASS_MATCH_TOLERANCE_DA <- 5E-3


#' Regular expression pattern for parsing adduct notation
#'
#' @details Pattern breakdown:
#' \describe{
#'   \item{\code{\\[}}{Opening bracket (literal)}
#' \item{\code{(\\d*)}}{Group 1: Optional multimer count (e.g., "2" in
#'     \[2M+H\]+)}
#'   \item{\code{M}}{Required literal "M" for molecule}
#'   \item{\code{(?![a-z])}}{Negative lookahead: prevent matching element symbols
#'     like "Mg"}
#' \item{\code{((?:[+-]?\\d+(?!\\d*[A-Za-z]))?)}}{Group 2: Optional isotope
#'     shift with optional sign (e.g., "+1" in \[M+1+H\]+ for M+1). The
#'     lookahead (no digits followed by a letter) prevents matching digits
#'     that are part of element labels like "13C" in \[M+13C+H\]+. Per IUPAC
#'     and PSI-OBO conventions, such labels are adduct modifications, not
#'     nominal isotope shifts.}
#' \item{\code{([+-][\\w\\d].*)?}}{Group 3: Optional modifications (e.g., "+H",
#'     "-H2O+Na")}
#'   \item{\code{.*\\]}}{Any characters until closing bracket}
#' \item{\code{(\\d*)}}{Group 4: Optional charge count (e.g., "2" in \[M+H\]2+)}
#'   \item{\code{([+-])?}}{Group 5: Optional charge sign (+ or -)}
#' }
#'
#' @examples
#' # Matches: [M+H]+, [2M+Na]+, [M-H2O+H]+, [2M1+H]2+, [M+1+H]+, [M-2+H]+
#' @keywords internal
ADDUCT_REGEX_PATTERN <- "^\\[(\\d*)M(?![a-z])((?:[+-]?\\d+(?!\\d*[A-Za-z]))?)([+-][\\w\\d].*)?.*\\](\\d*)([+-])?$"


#' Temporary file prefix for write tests
#' @keywords internal
TEMP_FILE_PREFIX <- ".tima_write_test_"

#' Maximum path length (OS-dependent, conservative estimate)
#' @keywords internal
MAX_PATH_LENGTH <- 260L


#' Tolerance for floating point weight sum comparisons
#' Used when validating that weights sum to 1.0
#' @keywords internal
WEIGHT_SUM_TOLERANCE <- 0.01


#' Valid ionization mode values
#' @keywords internal
VALID_MS_MODES <- c("pos", "neg")


#' Valid similarity method values
#' @keywords internal
VALID_SIMILARITY_METHODS <- c("entropy", "cosine", "gnps")


#' Default minimum biological score threshold for high-evidence filter
#' @keywords internal
DEFAULT_HE_SCORE_BIO_MIN <- 0.8

#' Default minimum initial (pseudo) score threshold for high-evidence filter
#' @keywords internal
DEFAULT_HE_SCORE_INITIAL_MIN <- 0.9

#' Default minimum final (weighted chemical) score threshold for high-evidence
#'     filter
#' @keywords internal
DEFAULT_HE_SCORE_FINAL_MIN <- 0.75

#' Default minimum SIRIUS confidence score threshold for high-evidence filter
#' @keywords internal
DEFAULT_HE_SCORE_SIRIUS_MIN <- 0.4

#' Default minimum spectral similarity score threshold for high-evidence
#'     filter
#' @keywords internal
DEFAULT_HE_SCORE_SPECTRAL_MIN <- 0.4

#' Default minimum number of matched peaks for high-evidence filter
#' @keywords internal
DEFAULT_HE_SCORE_MIN_PEAKS <- 2L

#' Default maximum allowed retention time error (minutes) for high-evidence
#'     filter
#' @keywords internal
DEFAULT_HE_MAX_RT_ERROR_MIN <- 0.15


#' InChI stereochemistry layer pattern indicating no stereochemistry
#' Structures with "-UHFFFAOYSA-" in their InChIKey have no defined
#'     stereochemistry
#' @keywords internal
INCHI_NO_STEREO_PATTERN <- "-UHFFFAOYSA-"
