#' @title Safe vectorized numeric and integer parsing utilities
#'
#' @description Deterministic, warning-free string-to-numeric and
#'     string-to-integer coercion helpers that validate tokens before calling
#'     base R coercion functions instead of masking warnings.
#'
#' @include predicates_utils.R
#'
#' @name coerce_utils
#' @keywords internal
NULL

.NUMERIC_TOKEN_REGEX <- paste0(
  "^(?:[+-]?(?:\\d+(?:\\.\\d*)?|\\.\\d+)(?:[eE][+-]?\\d+)?",
  "|[+-]?Inf|NaN)$"
)

.INTEGER_TOKEN_REGEX <- "^[+-]?\\d+$"

#' Default fallback for NULL or zero-length values
#' @noRd
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

#' Fast match with NA and factor fallback
#' @noRd
.fast_match <- function(x, table) {
  if (is.factor(x) || is.factor(table) || anyNA(table)) {
    match(x, table)
  } else {
    fastmatch::fmatch(x, table)
  }
}

#' Parse a vector to double without emitting coercion warnings
#'
#' @param x Vector to parse (`numeric`, `integer`, `logical`, or `character`).
#' @param na_tokens Character tokens treated as missing (`NA_real_`).
#' @param warn_invalid Logical; when `TRUE`, emit a single warning summarizing
#'     non-empty non-sentinel tokens that could not be parsed.
#' @param context Optional character context label for warning messages.
#'
#' @return Double vector of the same length as `x`.
#' @keywords internal
.parse_numeric_vector <- function(
  x,
  na_tokens = c("", "NA", "null", "NULL", "ND", "N/A"),
  warn_invalid = FALSE,
  context = NULL
) {
  n <- length(x)
  if (n == 0L) {
    return(numeric(0))
  }
  if (is.numeric(x) || is.logical(x)) {
    return(as.double(x))
  }

  x_chr <- as.character(x)
  u <- unique(x_chr)
  u_trim <- trimws(u)

  is_sentinel <- is.na(u_trim) |
    fastmatch::fmatch(u_trim, na_tokens, nomatch = 0L) > 0L
  valid_num <- !is_sentinel & grepl(.NUMERIC_TOKEN_REGEX, u_trim, perl = TRUE)

  out_u <- rep.int(NA_real_, length(u))
  if (any(valid_num)) {
    out_u[valid_num] <- as.double(u_trim[valid_num])
  }

  if (isTRUE(warn_invalid)) {
    invalid <- !is_sentinel & !valid_num
    if (any(invalid)) {
      bad_sample <- paste(utils::head(u[invalid], 5L), collapse = ", ")
      ctx_label <- if (is.character(context) && nzchar(context[1L])) {
        paste0(" in ", context[1L])
      } else {
        ""
      }
      warning(
        sprintf("Invalid numeric value(s)%s: %s", ctx_label, bad_sample),
        call. = FALSE
      )
    }
  }

  if (length(u) == n) {
    return(out_u)
  }
  out_u[fastmatch::fmatch(x_chr, u)]
}

#' Parse a vector to integer without emitting coercion warnings
#'
#' @param x Vector to parse (`integer`, `numeric`, `logical`, or `character`).
#' @param na_tokens Character tokens treated as missing (`NA_integer_`).
#' @param warn_invalid Logical; when `TRUE`, emit a single warning summarizing
#'     tokens that could not be parsed as 32-bit integers.
#' @param context Optional character context label for warning messages.
#'
#' @return Integer vector of the same length as `x`.
#' @keywords internal
.parse_integer_vector <- function(
  x,
  na_tokens = c("", "NA", "null", "NULL", "ND", "N/A"),
  warn_invalid = FALSE,
  context = NULL
) {
  n <- length(x)
  if (n == 0L) {
    return(integer(0))
  }
  if (is.integer(x)) {
    return(x)
  }
  if (is.logical(x)) {
    return(as.integer(x))
  }

  max_int <- as.double(.Machine$integer.max)
  if (is.numeric(x)) {
    x_dbl <- as.double(x)
    valid <- !is.na(x_dbl) &
      is.finite(x_dbl) &
      abs(x_dbl) <= max_int &
      x_dbl == trunc(x_dbl)
    out <- rep.int(NA_integer_, n)
    if (any(valid)) {
      out[valid] <- as.integer(x_dbl[valid])
    }
    if (isTRUE(warn_invalid)) {
      invalid <- !is.na(x_dbl) & !valid
      if (any(invalid)) {
        bad_sample <- paste(
          utils::head(as.character(x_dbl[invalid]), 5L),
          collapse = ", "
        )
        ctx_label <- if (is.character(context) && nzchar(context[1L])) {
          paste0(" in ", context[1L])
        } else {
          ""
        }
        warning(
          sprintf("Invalid integer value(s)%s: %s", ctx_label, bad_sample),
          call. = FALSE
        )
      }
    }
    return(out)
  }

  x_chr <- as.character(x)
  u <- unique(x_chr)
  u_trim <- trimws(u)

  is_sentinel <- is.na(u_trim) |
    fastmatch::fmatch(u_trim, na_tokens, nomatch = 0L) > 0L
  cand_int <- !is_sentinel & grepl(.INTEGER_TOKEN_REGEX, u_trim, perl = TRUE)

  out_u <- rep.int(NA_integer_, length(u))
  valid_int <- rep.int(FALSE, length(u))
  if (any(cand_int)) {
    dbl_vals <- as.double(u_trim[cand_int])
    in_range <- is.finite(dbl_vals) & abs(dbl_vals) <= max_int
    cand_idx <- which(cand_int)
    if (any(in_range)) {
      ok_idx <- cand_idx[in_range]
      out_u[ok_idx] <- as.integer(dbl_vals[in_range])
      valid_int[ok_idx] <- TRUE
    }
  }

  if (isTRUE(warn_invalid)) {
    invalid <- !is_sentinel & !valid_int
    if (any(invalid)) {
      bad_sample <- paste(utils::head(u[invalid], 5L), collapse = ", ")
      ctx_label <- if (is.character(context) && nzchar(context[1L])) {
        paste0(" in ", context[1L])
      } else {
        ""
      }
      warning(
        sprintf("Invalid integer value(s)%s: %s", ctx_label, bad_sample),
        call. = FALSE
      )
    }
  }

  if (length(u) == n) {
    return(out_u)
  }
  out_u[fastmatch::fmatch(x_chr, u)]
}

#' Identify pure intensity-covariance edges in edge tables
#' @noRd
.is_intensity_covariance_edge <- function(edges) {
  if (!is.data.frame(edges) || nrow(edges) == 0L) {
    return(logical(0L))
  }
  n <- nrow(edges)
  nms <- names(edges)

  has_spec_sim <- rep.int(FALSE, n)
  for (sim_col in intersect(c("candidate_score_similarity", "score"), nms)) {
    s_val <- .parse_numeric_vector(edges[[sim_col]])
    has_spec_sim <- has_spec_sim | (is.finite(s_val) & s_val > 0)
  }

  has_edge_type <- if ("edge_type" %in% nms) {
    et <- tolower(trimws(as.character(edges$edge_type)))
    !is.na(et) & nzchar(et)
  } else {
    rep.int(FALSE, n)
  }

  is_cov <- rep.int(FALSE, n)
  if ("edge_type" %in% nms) {
    et <- tolower(trimws(as.character(edges$edge_type)))
    is_cov <- is_cov | (has_edge_type & et == "intensity_covariance")
  }
  fallback_mask <- !has_edge_type
  if (any(fallback_mask) && "label" %in% nms) {
    lbl <- tolower(trimws(as.character(edges$label)))
    is_cov <- is_cov |
      (fallback_mask &
        !is.na(lbl) &
        lbl %in% c("covariance", "intensity_covariance"))
  }
  if (any(fallback_mask) && "source" %in% nms) {
    src_v <- tolower(trimws(as.character(edges$source)))
    is_cov <- is_cov |
      (fallback_mask & !is.na(src_v) & src_v == "intensity_covariance")
  }

  is_cov & !has_spec_sim
}
