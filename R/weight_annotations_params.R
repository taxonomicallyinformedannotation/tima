#' @title Parameters for `weight_annotations()`
#'
#' @description Constructs, coerces, validates, and prints a structured
#'   parameter object (S3 class `"tima_weight_params"`) for
#'   [weight_annotations()]. Parameters are organized into seven two-level
#'   sections (`files`, `weights`, `bio_scores`, `chemo_scores`, `candidates`,
#'   `thresholds`, `options`).
#'
#' @details
#' When `defaults` is `NULL`, `weight_annotations_params()` reads the active
#' step configuration once via `get_params(step = "weight_annotations")`. When
#' `defaults` is an existing `tima_weight_params` object or a raw YAML parameter
#' list (such as `par_wei_ann`), no YAML file is read from disk.
#'
#' Section overrides (`files`, `weights`, `bio_scores`, `chemo_scores`,
#' `candidates`, `thresholds`, `options`) are merged by name onto `defaults`.
#' Explicit `NULL` entries inside a section override (for example
#' `files = list(str_stereo = NULL)` or `bio_scores = list(infraorder = NULL)`)
#' are preserved. Unknown or unnamed field names raise a
#' `tima_validation_error`.
#'
#' Value, type, range, and weight-sum constraints are checked at construction
#' time without requiring files to exist on disk. Filesystem existence is
#' checked when [weight_annotations()] executes.
#'
#' @include assert_utils.R
#' @include constants.R
#' @include get_params.R
#' @include validations_params.R
#' @include validations_utils.R
#'
#' @param files Optional named list of file and output settings. Allowed keys:
#'   `library`, `org_tax_ott`, `str_stereo`, `annotations`, `canopus`,
#'   `formula`, `components`, `edges`, `taxa`, `output`, `pattern`,
#'   `xrefs_file`.
#' @param weights Optional named list or named numeric vector of global scoring
#'   weights (`spectral`, `chemical`, `biological`). Must be non-negative and
#'   sum to 1 within `WEIGHT_SUM_TOLERANCE`.
#' @param bio_scores Optional named list or named numeric vector of biological
#'   taxonomic match scores in `[0, 1]`. Allowed keys: `domain`, `kingdom`,
#'   `phylum`, `class`, `order`, `infraorder`, `family`, `subfamily`, `tribe`,
#'   `subtribe`, `genus`, `subgenus`, `species`, `subspecies`, `variety`,
#'   `biota`. The five sub-ranks (`infraorder`, `subfamily`, `subtribe`,
#'   `subgenus`, `subspecies`) may be `NULL`.
#' @param chemo_scores Optional named list or named numeric vector of chemical
#'   taxonomy match scores in `[0, 1]`. Allowed keys: `cla_kingdom`,
#'   `cla_superclass`, `cla_class`, `cla_parent`, `npc_pathway`,
#'   `npc_superclass`, `npc_class`.
#' @param candidates Optional named list of candidate retention limits. Allowed
#'   keys: `neighbors` (integer >= 1), `final` (integer >= 1),
#'   `best_percentile` (numeric in `[0, 1]`), `per_score` (integer >= 1, number
#'   of candidates kept among those tied at one score of a feature, default
#'   `7`).
#' @param thresholds Optional named list of filtering thresholds. Allowed keys:
#'   `minimal_consistency`, `minimal_ms1_bio`, `minimal_ms1_chemo` (numeric in
#'   `[0, 1]`), `minimal_ms1_condition` (`"OR"` or `"AND"`), and
#'   `high_evidence_thresholds` (optional named list of high-evidence gate
#'   thresholds, or `NULL`).
#' @param options Optional named list of behavior flags and fusion settings.
#'   Allowed keys: `ms1_only`, `compounds_names`, `high_evidence`,
#'   `remove_ties`, `summarize`, `force`, `use_zodiac`, `cluster_consensus`
#'   (logical flags; `cluster_consensus = FALSE` ranks every feature on its own,
#'   for spectra that do not come from one chromatographic run),
#'   `spectral_fusion` (`"mean"`, `"corroborated"`, or `"noisy_or"`),
#'   `sop_coverage_pseudocount` (numeric `>= 0`; `0` disables Empirical-Bayes
#'   SOP-coverage taxonomic backoff; YAML templates default to `1000`),
#'   `sop_coverage_min_rank` (one of
#'   `"class"`, `"order"`, `"family"`, `"tribe"`, `"genus"`), and
#'   `sop_coverage_residual` (numeric in `(0, 1]`).
#' @param defaults Optional base defaults: `NULL` (load once via
#'   `get_params("weight_annotations")`), an existing `tima_weight_params`
#'   object, or a raw YAML parameter list as returned by
#'   `get_params("weight_annotations")`.
#'
#' @return
#' - `weight_annotations_params()` and `as_weight_annotations_params()` return
#'   a validated object of S3 class `"tima_weight_params"`.
#' - `is_weight_annotations_params()` returns a logical scalar (`TRUE` or
#'   `FALSE`).
#' - `print.tima_weight_params()` returns `x` invisibly.
#'
#' @family annotation
#' @seealso [weight_annotations()]
#' @rdname weight_annotations_params
#' @export
#'
#' @examples
#' params <- weight_annotations_params(
#'   weights = c(spectral = 0.5, chemical = 0.2, biological = 0.3),
#'   candidates = list(final = 3L),
#'   options = list(high_evidence = TRUE)
#' )
#' is_weight_annotations_params(params)
#' print(params)
weight_annotations_params <- function(
  files = NULL,
  weights = NULL,
  bio_scores = NULL,
  chemo_scores = NULL,
  candidates = NULL,
  thresholds = NULL,
  options = NULL,
  defaults = NULL
) {
  base <- .resolve_weight_params_base(defaults)

  params <- structure(
    list(
      files = .merge_param_section(
        base = base$files,
        overrides = files,
        section_name = "files",
        allowed_keys = .WEIGHT_FILES_KEYS
      ),
      weights = .merge_param_section(
        base = base$weights,
        overrides = weights,
        section_name = "weights",
        allowed_keys = .WEIGHT_GLOBAL_KEYS,
        accept_atomic = TRUE
      ),
      bio_scores = .merge_param_section(
        base = base$bio_scores,
        overrides = bio_scores,
        section_name = "bio_scores",
        allowed_keys = .WEIGHT_BIO_KEYS,
        accept_atomic = TRUE
      ),
      chemo_scores = .merge_param_section(
        base = base$chemo_scores,
        overrides = chemo_scores,
        section_name = "chemo_scores",
        allowed_keys = .WEIGHT_CHEMO_KEYS,
        accept_atomic = TRUE
      ),
      candidates = .merge_param_section(
        base = base$candidates,
        overrides = candidates,
        section_name = "candidates",
        allowed_keys = .WEIGHT_CANDIDATES_KEYS
      ),
      thresholds = .merge_param_section(
        base = base$thresholds,
        overrides = thresholds,
        section_name = "thresholds",
        allowed_keys = .WEIGHT_THRESHOLDS_KEYS
      ),
      options = .merge_param_section(
        base = base$options,
        overrides = options,
        section_name = "options",
        allowed_keys = .WEIGHT_OPTIONS_KEYS
      )
    ),
    class = "tima_weight_params"
  )

  .validate_weight_params_values(params)
  params
}

#' @param x Object to coerce, test, or print.
#' @param ... Additional arguments (unused).
#' @rdname weight_annotations_params
#' @export
as_weight_annotations_params <- function(x, ...) {
  if (is.null(x)) {
    return(weight_annotations_params())
  }
  if (is_weight_annotations_params(x)) {
    .validate_weight_params_values(x)
    return(x)
  }
  if (!is.list(x) || is.data.frame(x)) {
    cli::cli_abort(
      c(
        "`params` must be a `weight_annotations_params()` object or YAML parameter list",
        "x" = "Got object of class {.cls {class(x)}}."
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  params <- structure(
    .weight_params_from_yaml(x),
    class = "tima_weight_params"
  )
  .validate_weight_params_values(params)
  params
}

#' @rdname weight_annotations_params
#' @export
is_weight_annotations_params <- function(x) {
  inherits(x, "tima_weight_params")
}

#' @rdname weight_annotations_params
#' @export
print.tima_weight_params <- function(x, ...) {
  cat("<tima_weight_params>\n")
  cat(sprintf(
    "  Weights:    spectral=%s, chemical=%s, biological=%s\n",
    format(x$weights$spectral),
    format(x$weights$chemical),
    format(x$weights$biological)
  ))
  cat(sprintf(
    "  Candidates: neighbors=%s, final=%s, best_percentile=%s\n",
    format(x$candidates$neighbors),
    format(x$candidates$final),
    format(x$candidates$best_percentile)
  ))
  cat(sprintf(
    "  Thresholds: consistency=%s, ms1_bio=%s, ms1_chemo=%s (%s)\n",
    format(x$thresholds$minimal_consistency),
    format(x$thresholds$minimal_ms1_bio),
    format(x$thresholds$minimal_ms1_chemo),
    format(x$thresholds$minimal_ms1_condition)
  ))
  cat(sprintf(
    "  Options:    ms1_only=%s, high_evidence=%s, summarize=%s, fusion=%s, use_zodiac=%s\n",
    format(x$options$ms1_only),
    format(x$options$high_evidence),
    format(x$options$summarize),
    format(x$options$spectral_fusion),
    format(x$options$use_zodiac)
  ))
  cat(sprintf(
    "  Backoff:    pseudocount=%s, min_rank=%s, residual=%s\n",
    format(x$options$sop_coverage_pseudocount),
    format(x$options$sop_coverage_min_rank),
    format(x$options$sop_coverage_residual)
  ))
  cat(sprintf(
    "  Files:      pattern=%s, output=%s (%d annotation file(s))\n",
    format(x$files$pattern),
    format(x$files$output),
    length(x$files$annotations)
  ))
  invisible(x)
}

.WEIGHT_PARAM_SECTIONS <- c(
  "files",
  "weights",
  "bio_scores",
  "chemo_scores",
  "candidates",
  "thresholds",
  "options"
)

.WEIGHT_FILES_KEYS <- c(
  "library",
  "org_tax_ott",
  "str_stereo",
  "annotations",
  "canopus",
  "formula",
  "components",
  "edges",
  "taxa",
  "output",
  "pattern",
  "xrefs_file"
)

.WEIGHT_FILES_REQUIRED_SCALAR <- c(
  "library",
  "components",
  "edges",
  "taxa",
  "output",
  "pattern"
)

.WEIGHT_FILES_OPTIONAL_SCALAR <- c(
  "org_tax_ott",
  "str_stereo",
  "canopus",
  "formula",
  "xrefs_file"
)

.WEIGHT_GLOBAL_KEYS <- c("spectral", "chemical", "biological")

.WEIGHT_BIO_CORE_RANKS <- c(
  "domain",
  "kingdom",
  "phylum",
  "class",
  "order",
  "family",
  "tribe",
  "genus",
  "species",
  "variety",
  "biota"
)

.WEIGHT_BIO_SUBRANKS <- c(
  "infraorder",
  "subfamily",
  "subtribe",
  "subgenus",
  "subspecies"
)

.WEIGHT_BIO_KEYS <- c(
  "domain",
  "kingdom",
  "phylum",
  "class",
  "order",
  "infraorder",
  "family",
  "subfamily",
  "tribe",
  "subtribe",
  "genus",
  "subgenus",
  "species",
  "subspecies",
  "variety",
  "biota"
)

.WEIGHT_CHEMO_KEYS <- c(
  "cla_kingdom",
  "cla_superclass",
  "cla_class",
  "cla_parent",
  "npc_pathway",
  "npc_superclass",
  "npc_class"
)

.WEIGHT_CANDIDATES_KEYS <- c(
  "neighbors",
  "final",
  "best_percentile",
  "per_score"
)

.DEFAULT_CANDIDATES_PER_SCORE <- 7L

.WEIGHT_THRESHOLDS_KEYS <- c(
  "minimal_consistency",
  "minimal_ms1_bio",
  "minimal_ms1_chemo",
  "minimal_ms1_condition",
  "high_evidence_thresholds"
)

.WEIGHT_OPTIONS_KEYS <- c(
  "ms1_only",
  "compounds_names",
  "high_evidence",
  "remove_ties",
  "summarize",
  "force",
  "cluster_consensus",
  "spectral_fusion",
  "use_zodiac",
  "sop_coverage_pseudocount",
  "sop_coverage_min_rank",
  "sop_coverage_residual"
)

.WEIGHT_LEGACY_ARG_MAP <- list(
  library = c("files", "library"),
  org_tax_ott = c("files", "org_tax_ott"),
  str_stereo = c("files", "str_stereo"),
  annotations = c("files", "annotations"),
  canopus = c("files", "canopus"),
  formula = c("files", "formula"),
  components = c("files", "components"),
  edges = c("files", "edges"),
  taxa = c("files", "taxa"),
  output = c("files", "output"),
  pattern = c("files", "pattern"),
  xrefs_file = c("files", "xrefs_file"),
  candidates_neighbors = c("candidates", "neighbors"),
  candidates_final = c("candidates", "final"),
  best_percentile = c("candidates", "best_percentile"),
  weight_spectral = c("weights", "spectral"),
  weight_chemical = c("weights", "chemical"),
  weight_biological = c("weights", "biological"),
  score_biological_domain = c("bio_scores", "domain"),
  score_biological_kingdom = c("bio_scores", "kingdom"),
  score_biological_phylum = c("bio_scores", "phylum"),
  score_biological_class = c("bio_scores", "class"),
  score_biological_order = c("bio_scores", "order"),
  score_biological_infraorder = c("bio_scores", "infraorder"),
  score_biological_family = c("bio_scores", "family"),
  score_biological_subfamily = c("bio_scores", "subfamily"),
  score_biological_tribe = c("bio_scores", "tribe"),
  score_biological_subtribe = c("bio_scores", "subtribe"),
  score_biological_genus = c("bio_scores", "genus"),
  score_biological_subgenus = c("bio_scores", "subgenus"),
  score_biological_species = c("bio_scores", "species"),
  score_biological_subspecies = c("bio_scores", "subspecies"),
  score_biological_variety = c("bio_scores", "variety"),
  score_biological_biota = c("bio_scores", "biota"),
  score_chemical_cla_kingdom = c("chemo_scores", "cla_kingdom"),
  score_chemical_cla_superclass = c("chemo_scores", "cla_superclass"),
  score_chemical_cla_class = c("chemo_scores", "cla_class"),
  score_chemical_cla_parent = c("chemo_scores", "cla_parent"),
  score_chemical_npc_pathway = c("chemo_scores", "npc_pathway"),
  score_chemical_npc_superclass = c("chemo_scores", "npc_superclass"),
  score_chemical_npc_class = c("chemo_scores", "npc_class"),
  minimal_consistency = c("thresholds", "minimal_consistency"),
  minimal_ms1_bio = c("thresholds", "minimal_ms1_bio"),
  minimal_ms1_chemo = c("thresholds", "minimal_ms1_chemo"),
  minimal_ms1_condition = c("thresholds", "minimal_ms1_condition"),
  high_evidence_thresholds = c("thresholds", "high_evidence_thresholds"),
  ms1_only = c("options", "ms1_only"),
  compounds_names = c("options", "compounds_names"),
  high_evidence = c("options", "high_evidence"),
  remove_ties = c("options", "remove_ties"),
  summarize = c("options", "summarize"),
  force = c("options", "force"),
  spectral_fusion = c("options", "spectral_fusion"),
  use_zodiac = c("options", "use_zodiac"),
  sop_coverage_pseudocount = c("options", "sop_coverage_pseudocount"),
  sop_coverage_min_rank = c("options", "sop_coverage_min_rank"),
  sop_coverage_residual = c("options", "sop_coverage_residual")
)

.WEIGHT_LEGACY_YAML_ARGS <- setdiff(
  names(.WEIGHT_LEGACY_ARG_MAP),
  c(
    "xrefs_file",
    "high_evidence_thresholds",
    "sop_coverage_pseudocount",
    "sop_coverage_min_rank",
    "sop_coverage_residual"
  )
)

.weight_params_empty_template <- function() {
  list(
    files = stats::setNames(
      vector("list", length(.WEIGHT_FILES_KEYS)),
      .WEIGHT_FILES_KEYS
    ),
    weights = stats::setNames(
      vector("list", length(.WEIGHT_GLOBAL_KEYS)),
      .WEIGHT_GLOBAL_KEYS
    ),
    bio_scores = stats::setNames(
      vector("list", length(.WEIGHT_BIO_KEYS)),
      .WEIGHT_BIO_KEYS
    ),
    chemo_scores = stats::setNames(
      vector("list", length(.WEIGHT_CHEMO_KEYS)),
      .WEIGHT_CHEMO_KEYS
    ),
    candidates = list(
      neighbors = NULL,
      final = NULL,
      best_percentile = NULL,
      per_score = .DEFAULT_CANDIDATES_PER_SCORE
    ),
    thresholds = stats::setNames(
      vector("list", length(.WEIGHT_THRESHOLDS_KEYS)),
      .WEIGHT_THRESHOLDS_KEYS
    ),
    options = list(
      ms1_only = NULL,
      compounds_names = NULL,
      high_evidence = NULL,
      remove_ties = NULL,
      summarize = NULL,
      force = NULL,
      cluster_consensus = TRUE,
      spectral_fusion = "mean",
      use_zodiac = FALSE,
      sop_coverage_pseudocount = 0,
      sop_coverage_min_rank = DEFAULT_SOP_COVERAGE_MIN_RANK,
      sop_coverage_residual = DEFAULT_SOP_COVERAGE_RESIDUAL
    )
  )
}

.weight_params_from_yaml <- function(yaml_params) {
  list(
    files = list(
      library = .pluck_path(
        yaml_params,
        c("files", "libraries", "sop", "merged", "keys")
      ),
      org_tax_ott = .pluck_path(
        yaml_params,
        c(
          "files",
          "libraries",
          "sop",
          "merged",
          "organisms",
          "taxonomies",
          "ott"
        )
      ),
      str_stereo = .pluck_path(
        yaml_params,
        c("files", "libraries", "sop", "merged", "structures", "stereo")
      ),
      annotations = .pluck_path(
        yaml_params,
        c("files", "annotations", "filtered")
      ),
      canopus = .pluck_path(
        yaml_params,
        c("files", "annotations", "prepared", "canopus")
      ),
      formula = .pluck_path(
        yaml_params,
        c("files", "annotations", "prepared", "formula")
      ),
      components = .pluck_path(
        yaml_params,
        c("files", "networks", "spectral", "components", "prepared")
      ),
      edges = .pluck_path(
        yaml_params,
        c("files", "networks", "spectral", "edges", "prepared")
      ),
      taxa = .pluck_path(yaml_params, c("files", "metadata", "prepared")),
      output = .pluck_path(yaml_params, c("files", "annotations", "processed")),
      pattern = .pluck_path(yaml_params, c("files", "pattern")),
      xrefs_file = NULL
    ),
    weights = list(
      spectral = .pluck_path(yaml_params, c("weights", "global", "spectral")),
      chemical = .pluck_path(yaml_params, c("weights", "global", "chemical")),
      biological = .pluck_path(
        yaml_params,
        c("weights", "global", "biological")
      )
    ),
    bio_scores = stats::setNames(
      lapply(
        .WEIGHT_BIO_KEYS,
        function(k) .pluck_path(yaml_params, c("weights", "biological", k))
      ),
      .WEIGHT_BIO_KEYS
    ),
    chemo_scores = list(
      cla_kingdom = .pluck_path(
        yaml_params,
        c("weights", "chemical", "cla", "kingdom")
      ),
      cla_superclass = .pluck_path(
        yaml_params,
        c("weights", "chemical", "cla", "superclass")
      ),
      cla_class = .pluck_path(
        yaml_params,
        c("weights", "chemical", "cla", "class")
      ),
      cla_parent = .pluck_path(
        yaml_params,
        c("weights", "chemical", "cla", "parent")
      ),
      npc_pathway = .pluck_path(
        yaml_params,
        c("weights", "chemical", "npc", "pathway")
      ),
      npc_superclass = .pluck_path(
        yaml_params,
        c("weights", "chemical", "npc", "superclass")
      ),
      npc_class = .pluck_path(
        yaml_params,
        c("weights", "chemical", "npc", "class")
      )
    ),
    candidates = list(
      neighbors = .pluck_path(
        yaml_params,
        c("annotations", "candidates", "neighbors")
      ),
      final = .pluck_path(yaml_params, c("annotations", "candidates", "final")),
      best_percentile = .pluck_path(
        yaml_params,
        c("annotations", "candidates", "best_percentile")
      ),
      per_score = .DEFAULT_CANDIDATES_PER_SCORE
    ),
    thresholds = list(
      minimal_consistency = .pluck_path(
        yaml_params,
        c("annotations", "thresholds", "consistency")
      ),
      minimal_ms1_bio = .pluck_path(
        yaml_params,
        c("annotations", "thresholds", "ms1", "biological")
      ),
      minimal_ms1_chemo = .pluck_path(
        yaml_params,
        c("annotations", "thresholds", "ms1", "chemical")
      ),
      minimal_ms1_condition = .pluck_path(
        yaml_params,
        c("annotations", "thresholds", "ms1", "condition")
      ),
      high_evidence_thresholds = .pluck_path(
        yaml_params,
        c("annotations", "thresholds", "high_evidence")
      )
    ),
    options = list(
      ms1_only = .pluck_path(yaml_params, c("annotations", "ms1only")),
      compounds_names = .pluck_path(
        yaml_params,
        c("options", "compounds_names")
      ),
      high_evidence = .pluck_path(yaml_params, c("options", "high_evidence")),
      remove_ties = .pluck_path(yaml_params, c("options", "remove_ties")),
      summarize = .pluck_path(yaml_params, c("options", "summarize")),
      force = .pluck_path(yaml_params, c("options", "force")),
      cluster_consensus = TRUE,
      spectral_fusion = .pluck_path(
        yaml_params,
        c("options", "spectral_fusion")
      ) %||%
        "mean",
      use_zodiac = .pluck_path(yaml_params, c("options", "use_zodiac")) %||%
        FALSE,
      sop_coverage_pseudocount = .pluck_path(
        yaml_params,
        c("weights", "biological", "sop_coverage_pseudocount")
      ) %||%
        0,
      sop_coverage_min_rank = .pluck_path(
        yaml_params,
        c("weights", "biological", "sop_coverage_min_rank")
      ) %||%
        DEFAULT_SOP_COVERAGE_MIN_RANK,
      sop_coverage_residual = .pluck_path(
        yaml_params,
        c("weights", "biological", "sop_coverage_residual")
      ) %||%
        DEFAULT_SOP_COVERAGE_RESIDUAL
    )
  )
}

.resolve_weight_params_base <- function(defaults) {
  if (is.null(defaults)) {
    return(.weight_params_from_yaml(get_params(step = "weight_annotations")))
  }
  if (is_weight_annotations_params(defaults)) {
    return(unclass(defaults))
  }
  if (is.list(defaults) && !is.data.frame(defaults)) {
    return(.weight_params_from_yaml(defaults))
  }
  cli::cli_abort(
    c(
      "`defaults` must be `NULL`, a `tima_weight_params` object, or a YAML parameter list",
      "x" = "Got object of class {.cls {class(defaults)}}."
    ),
    class = c("tima_validation_error", "tima_error"),
    call = NULL
  )
}

.merge_param_section <- function(
  base,
  overrides,
  section_name,
  allowed_keys,
  accept_atomic = FALSE
) {
  if (is.null(overrides)) {
    return(base)
  }
  if (accept_atomic && is.atomic(overrides) && !is.null(names(overrides))) {
    overrides <- as.list(overrides)
  }
  if (!is.list(overrides) || is.data.frame(overrides)) {
    cli::cli_abort(
      "`{section_name}` must be a named list",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (length(overrides) == 0L) {
    return(base)
  }
  nms <- names(overrides)
  if (is.null(nms) || anyNA(nms) || !all(nzchar(nms))) {
    cli::cli_abort(
      "All elements of `{section_name}` must be named",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (anyDuplicated(nms) > 0L) {
    dup_keys <- unique(nms[duplicated(nms)])
    cli::cli_abort(
      c(
        "Duplicate field(s) in `{section_name}`",
        "x" = paste(dup_keys, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  unknown <- setdiff(nms, allowed_keys)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "Unknown field(s) in `{section_name}`: {paste(unknown, collapse = ', ')}",
        "i" = "Allowed fields: {paste(allowed_keys, collapse = ', ')}"
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  for (nm in nms) {
    base[nm] <- list(overrides[[nm]])
  }
  base
}

.validate_weight_core_values <- function(
  minimal_ms1_condition,
  weight_spectral,
  weight_chemical,
  weight_biological,
  minimal_consistency,
  minimal_ms1_bio,
  minimal_ms1_chemo,
  ms1_only,
  compounds_names,
  high_evidence,
  remove_ties,
  summarize,
  force,
  candidates_neighbors,
  candidates_final
) {
  .validate_param_specs(list(
    list(
      name = "minimal_ms1_condition",
      value = minimal_ms1_condition,
      rule = "choice",
      choices = c("OR", "AND")
    ),
    list(
      name = "minimal_consistency",
      value = minimal_consistency,
      rule = "numeric_range",
      min = 0,
      max = 1
    ),
    list(
      name = "minimal_ms1_bio",
      value = minimal_ms1_bio,
      rule = "numeric_range",
      min = 0,
      max = 1
    ),
    list(
      name = "minimal_ms1_chemo",
      value = minimal_ms1_chemo,
      rule = "numeric_range",
      min = 0,
      max = 1
    ),
    list(name = "ms1_only", value = ms1_only, rule = "flag"),
    list(name = "compounds_names", value = compounds_names, rule = "flag"),
    list(name = "high_evidence", value = high_evidence, rule = "flag"),
    list(name = "remove_ties", value = remove_ties, rule = "flag"),
    list(name = "summarize", value = summarize, rule = "flag"),
    list(name = "force", value = force, rule = "flag"),
    list(
      name = "candidates_neighbors",
      value = candidates_neighbors,
      rule = "positive_integer"
    ),
    list(
      name = "candidates_final",
      value = candidates_final,
      rule = "positive_integer"
    )
  ))

  weights <- c(
    spectral = weight_spectral,
    chemical = weight_chemical,
    biological = weight_biological
  )
  if (!is.numeric(weights) || length(weights) != 3L || anyNA(weights)) {
    cli::cli_abort(
      "All weights (spectral, chemical, biological) must be numeric and non-NA",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  if (any(weights < 0)) {
    cli::cli_abort(
      c(
        "All weights must be non-negative",
        "x" = paste(names(weights), "=", weights, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  weight_sum <- sum(weights)
  if (abs(weight_sum - 1) > WEIGHT_SUM_TOLERANCE) {
    cli::cli_abort(
      c(
        "Weights must sum to 1",
        "x" = paste0(
          "tolerance=",
          WEIGHT_SUM_TOLERANCE,
          "; sum=",
          signif(weight_sum, 6),
          " (",
          paste(names(weights), weights, sep = "=", collapse = ", "),
          ")"
        )
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  invisible(TRUE)
}

.validate_weight_files_types <- function(files) {
  for (nm in .WEIGHT_FILES_REQUIRED_SCALAR) {
    val <- files[[nm]]
    if (!is.character(val) || length(val) != 1L || is.na(val)) {
      cli::cli_abort(
        "files${nm} must be a single character string",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
  }
  ann <- files$annotations
  if (!is.character(ann) || length(ann) == 0L || anyNA(ann)) {
    cli::cli_abort(
      "files$annotations must be a non-empty character vector without NA",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  for (nm in .WEIGHT_FILES_OPTIONAL_SCALAR) {
    val <- files[[nm]]
    if (
      !is.null(val) &&
        (!is.character(val) || length(val) != 1L || is.na(val))
    ) {
      cli::cli_abort(
        "files${nm} must be NULL or a single character string",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
  }
  invisible(TRUE)
}

.validate_weight_params_values <- function(params) {
  if (!is.list(params) || !all(.WEIGHT_PARAM_SECTIONS %in% names(params))) {
    cli::cli_abort(
      "Parameter object must contain all 7 sections: {paste(.WEIGHT_PARAM_SECTIONS, collapse = ', ')}",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  for (sec in .WEIGHT_PARAM_SECTIONS) {
    if (!is.list(params[[sec]])) {
      cli::cli_abort(
        "Parameter section `{sec}` must be a list",
        class = c("tima_validation_error", "tima_error"),
        call = NULL
      )
    }
  }

  .validate_weight_files_types(params$files)

  .validate_weight_core_values(
    minimal_ms1_condition = params$thresholds$minimal_ms1_condition,
    weight_spectral = params$weights$spectral,
    weight_chemical = params$weights$chemical,
    weight_biological = params$weights$biological,
    minimal_consistency = params$thresholds$minimal_consistency,
    minimal_ms1_bio = params$thresholds$minimal_ms1_bio,
    minimal_ms1_chemo = params$thresholds$minimal_ms1_chemo,
    ms1_only = params$options$ms1_only,
    compounds_names = params$options$compounds_names,
    high_evidence = params$options$high_evidence,
    remove_ties = params$options$remove_ties,
    summarize = params$options$summarize,
    force = params$options$force,
    candidates_neighbors = params$candidates$neighbors,
    candidates_final = params$candidates$final
  )

  assert_scalar_numeric(
    params$candidates$best_percentile,
    "best_percentile",
    min = 0,
    max = 1
  )

  assert_positive_integer(params$candidates$per_score, "per_score")
  validate_logical(
    params$options$cluster_consensus,
    param_name = "cluster_consensus"
  )

  assert_choice(
    params$options$spectral_fusion,
    c("mean", "corroborated", "noisy_or"),
    "spectral_fusion"
  )
  validate_logical(params$options$use_zodiac, param_name = "use_zodiac")
  assert_scalar_numeric(
    params$options$sop_coverage_pseudocount,
    "sop_coverage_pseudocount",
    min = 0
  )
  assert_choice(
    params$options$sop_coverage_min_rank,
    .SOP_BACKOFF_ALLOWED_MIN_RANKS,
    "sop_coverage_min_rank"
  )
  res_v <- params$options$sop_coverage_residual
  if (
    !is.numeric(res_v) ||
      length(res_v) != 1L ||
      !is.finite(res_v) ||
      res_v <= 0 ||
      res_v > 1
  ) {
    cli::cli_abort(
      "options$sop_coverage_residual must be a finite numeric scalar in (0, 1]",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  he_thr <- params$thresholds$high_evidence_thresholds
  if (!is.null(he_thr) && (!is.list(he_thr) || is.data.frame(he_thr))) {
    cli::cli_abort(
      "thresholds$high_evidence_thresholds must be NULL or a named list",
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  .validate_score_ranges(
    params$bio_scores[.WEIGHT_BIO_CORE_RANKS],
    allow_null = FALSE
  )
  .validate_score_ranges(
    params$bio_scores[.WEIGHT_BIO_SUBRANKS],
    allow_null = TRUE
  )
  .validate_score_ranges(
    params$chemo_scores[.WEIGHT_CHEMO_KEYS],
    allow_null = FALSE
  )

  invisible(TRUE)
}

.resolve_weight_annotations_call_params <- function(
  params,
  dots,
  user_env = parent.frame()
) {
  if (length(dots) == 0L) {
    return(as_weight_annotations_params(params))
  }

  dot_names <- names(dots)
  if (is.null(dot_names) || anyNA(dot_names) || !all(nzchar(dot_names))) {
    cli::cli_abort(
      c(
        "Unnamed arguments passed to `weight_annotations()`",
        "i" = "Pass a `weight_annotations_params()` object to `params` (or use named legacy arguments)."
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  if (anyDuplicated(dot_names) > 0L) {
    dup_args <- unique(dot_names[duplicated(dot_names)])
    cli::cli_abort(
      c(
        "Duplicate argument(s) passed to `weight_annotations()`",
        "x" = paste(dup_args, collapse = ", ")
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  unknown <- setdiff(dot_names, names(.WEIGHT_LEGACY_ARG_MAP))
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "Unknown argument(s) passed to `weight_annotations()`: {paste(unknown, collapse = ', ')}",
        "i" = "Pass a `weight_annotations_params()` object to `params`."
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }

  lifecycle::deprecate_warn(
    when = "2.14.0",
    what = "tima::weight_annotations(...)",
    with = "tima::weight_annotations(params)",
    details = "Pass a `weight_annotations_params()` object to `params` instead of individual arguments.",
    user_env = user_env
  )

  base <- if (!is.null(params)) {
    unclass(as_weight_annotations_params(params))
  } else if (all(.WEIGHT_LEGACY_YAML_ARGS %in% dot_names)) {
    .weight_params_empty_template()
  } else {
    .weight_params_from_yaml(get_params(step = "weight_annotations"))
  }

  for (nm in dot_names) {
    loc <- .WEIGHT_LEGACY_ARG_MAP[[nm]]
    base[[loc[[1L]]]][loc[[2L]]] <- list(dots[[nm]])
  }

  if (is.null(base$options$spectral_fusion)) {
    base$options$spectral_fusion <- "mean"
  }
  if (is.null(base$options$use_zodiac)) {
    base$options$use_zodiac <- FALSE
  }
  if (is.null(base$options$sop_coverage_pseudocount)) {
    base$options$sop_coverage_pseudocount <- 0
  }
  if (is.null(base$options$sop_coverage_min_rank)) {
    base$options$sop_coverage_min_rank <- DEFAULT_SOP_COVERAGE_MIN_RANK
  }
  if (is.null(base$options$sop_coverage_residual)) {
    base$options$sop_coverage_residual <- DEFAULT_SOP_COVERAGE_RESIDUAL
  }

  resolved <- structure(base, class = "tima_weight_params")
  .validate_weight_params_values(resolved)
  resolved
}
