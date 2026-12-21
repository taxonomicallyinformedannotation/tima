#' Electron mass in Daltons (CODATA 2022 recommended value,
#'     <https://physics.nist.gov/cgi-bin/cuu/Value?meu>)
#' @noRd
ELECTRON_MASS_DALTONS <- 0.000548579909441

#' Nominal isotope shift in Daltons
#' @description Mass difference 13C - 12C, used for every nominal isotope
#'     shift `n_iso` in adduct notation (`[M+1+H]+` is M + 1.00335 Da).
#'     Value from the AME2020 atomic mass evaluation (13C = 13.00335483507 u;
#'     Wang et al. 2021, \doi{10.1088/1674-1137/abddaf}). Heavier isotopes of
#'     other elements (37Cl, 34S) differ by up to ~10 mDa at M+2.
#' @noRd
ISOTOPE_MASS_SHIFT_DALTONS <- 1.00335483507


#' Default log level
#' @description Default logging level if TIMA_LOG_LEVEL environment variable
#' is not set. Valid values: "TRACE", "DEBUG", "INFO", "WARN", "ERROR", "FATAL"
#' @noRd
DEFAULT_LOG_LEVEL <- "INFO"


#' Maximum allowed mass tolerance in ppm
#' Tolerances above this value may produce excessive false positives
#' @noRd
MAX_TOLERANCE_PPM <- 20

#' Maximum allowed retention time tolerance for adduct grouping (minutes)
#' @noRd
MAX_TOLERANCE_RT_ADDUCTS <- 0.05

#' Retention time window (minutes) within which features are treated as
#'     co-eluting ions of one chromatographic peak when resolving duplicate
#'     rank-1 structures across retention times
#'     (`resolve_cross_rt_duplicate_candidates()`): a 1D complete-linkage
#'     cluster has diameter <= this value.
#' @noRd
COELUTION_RT_TOLERANCE_MIN <- 0.05

#' Minimum mass value (Da) - used for validation
#' @noRd
MIN_MASS_DALTONS <- 0

#' Maximum practical mass value (Da) for small molecules
#' Used for sanity checking, not hard limit
#' @noRd
MAX_MASS_DALTONS <- 5000

#' Number of decimals to use when grouping neutral masses for cross-adduct
#' candidate propagation.
#' @description 4 decimals corresponds to 0.1 mDa resolution, which is
#'     sufficient to distinguish distinct monoisotopic neutral masses of small
#'     molecules while tolerating floating-point drift introduced by adduct
#'     inversion.
#' @noRd
NEUTRAL_MASS_GROUP_DECIMALS <- 4L

#' Absolute tolerance (Da) for matching neutral masses across features when
#' propagating anchor InChIKeys.
#' @description 5 mDa ~ 10-15 ppm at typical small-molecule masses, which
#'     comfortably absorbs the accumulated error of inverting multiple
#'     adduct formulas (e.g. `[M+NH4]+` vs `[2M+Na]+`) while remaining
#'     tight enough to keep distinct monoisotopic neutral masses in
#'     separate groups.
#' @noRd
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
#' \item{\code{((?:[+-][A-Za-z0-9]+)*)}}{Group 3: Optional modifications
#'     (e.g., "+H", "-H2O+Na")}
#'   \item{\code{\\]}}{Closing bracket (literal)}
#' \item{\code{(\\d*)}}{Group 4: Optional charge count (e.g., "2" in \[M+H\]2+)}
#'   \item{\code{([+-])}}{Group 5: Required charge sign (+ or -)}
#' }
#'
#' @examples
#' # Matches: [M+H]+, [2M+Na]+, [M-H2O+H]+, [2M1+H]2+, [M+1+H]+, [M-2+H]+
#' @noRd
ADDUCT_REGEX_PATTERN <- "^\\[(\\d*)M(?![a-z])((?:[+-]?\\d+(?!\\d*[A-Za-z]))?)((?:[+-][A-Za-z0-9]+)*)\\](\\d*)([+-])$"


#' Temporary file prefix for write tests
#' @noRd
TEMP_FILE_PREFIX <- ".tima_write_test_"

#' Maximum path length (OS-dependent, conservative estimate)
#' @noRd
MAX_PATH_LENGTH <- 260L


#' Tolerance for floating point weight sum comparisons
#' Used when validating that weights sum to 1.0
#' @noRd
WEIGHT_SUM_TOLERANCE <- 0.01


#' Valid ionization mode values
#' @noRd
VALID_MS_MODES <- c("pos", "neg")


#' Valid similarity method values
#' @noRd
VALID_SIMILARITY_METHODS <- c("entropy", "cosine", "gnps")


#' Default minimum biological score threshold for high-evidence filter
#' @noRd
DEFAULT_HE_SCORE_BIO_MIN <- 0.8

#' Default minimum initial (pseudo) score threshold for high-evidence filter
#' @noRd
DEFAULT_HE_SCORE_INITIAL_MIN <- 0.7

#' Default minimum final (weighted chemical) score threshold for high-evidence
#'     filter
#' @noRd
DEFAULT_HE_SCORE_FINAL_MIN <- 0.75

#' Default minimum SIRIUS confidence score threshold for high-evidence filter
#' @noRd
DEFAULT_HE_SCORE_SIRIUS_MIN <- 0.4

#' Default minimum spectral similarity score threshold for high-evidence
#'     filter
#' @noRd
DEFAULT_HE_SCORE_SPECTRAL_MIN <- 0.4

#' Default minimum directional (forward or reverse) spectral similarity score
#'     for analytical MS2 qualification in high-evidence filter
#' @noRd
DEFAULT_HE_SCORE_DIRECTIONAL_MIN <- 0.8

#' Default minimum number of matched peaks for high-evidence filter
#' @noRd
DEFAULT_HE_SCORE_MIN_PEAKS <- 2L

#' Default minimum normalized query spectral entropy for high-evidence filter
#' @noRd
DEFAULT_HE_SPECTRAL_ENTROPY_MIN <- 0.1

#' Default maximum allowed retention time error (minutes) for high-evidence
#'     filter
#' @noRd
DEFAULT_HE_MAX_RT_ERROR_MIN <- 0.5

#' Default flag controlling whether MS1-only hits without MS2 or SIRIUS
#'     evidence may pass the high-evidence filter via biological prior alone
#' @noRd
DEFAULT_HE_ALLOW_MS1_ONLY <- FALSE

#' Default flag controlling opt-in median MS2 RT offset correction in
#'     high-evidence filtering
#' @noRd
DEFAULT_HE_RT_OFFSET_CORRECTION <- FALSE

#' Default relative base-peak intensity cutoff for MS2 spectrum sanitization
#' @noRd
DEFAULT_MS2_RELATIVE_INTENSITY <- 0.0001

#' Default flag enabling adaptive m/z-aware MS2 noise-floor denoising during
#'     sanitization
#' @noRd
DEFAULT_MS2_ADAPTIVE_NOISE <- TRUE

#' Default minimum precursor prevalence threshold for flagging recurring
#'     electronic-artifact MS2 peaks
#' @noRd
DEFAULT_MS2_ARTIFACT_MIN_PREVALENCE <- 0.25

#' Default minimum spectrum corpus size before checking recurring MS2 artifacts
#' @noRd
DEFAULT_MS2_ARTIFACT_MIN_SPECTRA <- 20L

#' Default maximum relative MAD of raw intensity for flagging recurring
#'     flat-intensity MS2 artifacts
#' @noRd
DEFAULT_MS2_ARTIFACT_MAX_REL_MAD <- 0.5

#' Default minimum precursor m/z span (Da) across spectra sharing a candidate
#'     recurring artifact ion
#' @noRd
DEFAULT_MS2_ARTIFACT_MIN_PRECURSOR_SPAN <- 20

#' Default flag controlling whether flagged recurring MS2 artifact peaks are
#'     removed during sanitization
#' @noRd
DEFAULT_MS2_MASK_RECURRING_ARTIFACTS <- FALSE

#' Default minimum species/genus SOP pair count below which TIMA emits a low
#'     taxonomic coverage warning
#' @noRd
DEFAULT_SOP_LOW_COVERAGE_MIN_PAIRS <- 200L

#' Default YAML Empirical-Bayes pseudocount for SOP-coverage taxonomic backoff
#'     (direct `weight_bio()` calls default to `0` to disable backoff unless
#'     configured explicitly)
#' @noRd
DEFAULT_SOP_COVERAGE_PSEUDOCOUNT <- 1000

#' Default coarsest rank eligible for SOP-coverage taxonomic backoff
#' @noRd
DEFAULT_SOP_COVERAGE_MIN_RANK <- "class"

#' Default residual step-penalty fraction preserving strict rank monotonicity
#'     under SOP-coverage taxonomic backoff
#' @noRd
DEFAULT_SOP_COVERAGE_RESIDUAL <- 0.10

#' Allowed values for `sop_coverage_min_rank`
#' @noRd
.SOP_BACKOFF_ALLOWED_MIN_RANKS <- c(
  "class",
  "order",
  "family",
  "tribe",
  "genus"
)


#' InChI stereochemistry layer pattern indicating no stereochemistry
#' Structures with "-UHFFFAOYSA-" in their InChIKey have no defined
#'     stereochemistry
#' @noRd
INCHI_NO_STEREO_PATTERN <- "-UHFFFAOYSA-"
