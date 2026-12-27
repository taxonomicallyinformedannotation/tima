#' @title Process SMILES strings
#'
#' @description Processes SMILES using RDKit (via Python) to standardize
#'     structures, generate InChIKeys, calculate molecular properties,
#'     and extract 2D representations. Results are cached to avoid reprocessing.
#'
#' @include validations_utils.R
#' @include logs_utils.R
#' @include safe_fread.R
#' @include validations_params.R
#'
#' @param df [data.frame] Data frame containing SMILES strings
#' @param smiles_colname [character] Column name containing SMILES
#'     (default: "structure_smiles_initial")
#' @param cache [character] Path to cached processed SMILES file, or NULL to
#'     skip caching
#'
#' @return Data frame with processed SMILES including InChIKey, molecular
#'     formula
#' (with isotopes shown), exact mass (with isotope contributions), 2D SMILES,
#'     xLogP, and connectivity layer
#'
#' @family chemical-classification
#' @concept EDAM:topic_2258 Cheminformatics
#' @concept EDAM:data_2301 SMILES string
#' @concept EDAM:format_1196 SMILES
#' @concept EDAM:format_1199 InChIKey
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Natural compound
#' df <- data.frame(
#'   structure_smiles_initial = "OC[C@H]1OC(O)[C@H](O)[C@@H](O)[C@@H]1O"
#' )
#' result <- process_smiles(df)
#' # Formula: C6H12O6, Mass: 180.063 Da
#'
#' # Isotope-labeled compound (4× 13C)
#' df_labeled <- data.frame(
#'   structure_smiles_initial = "OC[13C@H]1OC(O)[13C@H](O)[13C@@H](O)[13C@@H]1O"
#' )
#' result_labeled <- process_smiles(df_labeled)
#' # Formula: C2[13C]4H12O6 (isotopes shown separately)
#' # Mass: 184.077 Da (difference of ~4.013 Da from natural)
#' # SMILES preserves [13C] notation
#' # InChIKey differs from natural glucose
#' }
process_smiles <- function(
  df,
  smiles_colname = "structure_smiles_initial",
  cache = NULL
) {
  ctx <- log_operation("process_smiles", n_structures = nrow(df))

  .process_smiles_validate(df, smiles_colname)

  log_info("Processing SMILES with RDKit")

  table_smiles <- extract_unique_smiles(df, smiles_colname)

  if (nrow(table_smiles) == 0L) {
    log_warn("No valid SMILES to process")
    return(df)
  }

  log_debug("Processing %d unique SMILES", nrow(table_smiles))

  matched <- .process_smiles_match_cache(
    table_smiles,
    load_smiles_cache(cache, smiles_colname),
    smiles_colname
  )
  table_processed_1 <- matched$cached
  extra_parts <- matched$extra_parts
  table_smiles_to_process <- matched$to_process

  if (nrow(table_smiles_to_process) == 0L) {
    log_info("All SMILES already in cache, no processing needed")
    out_cached <- .process_smiles_assemble_cached(
      table_processed_1,
      extra_parts,
      table_smiles,
      smiles_colname
    )
    log_complete(ctx, n_processed = nrow(out_cached))
    return(out_cached)
  }

  if (length(extra_parts) > 0L) {
    table_processed_1 <- tidytable::bind_rows(c(
      list(table_processed_1),
      extra_parts
    ))
  }

  table_processed_2 <- .process_smiles_run_rdkit(
    table_smiles_to_process,
    smiles_colname
  )

  combined_processed <- tidytable::bind_rows(
    table_processed_1,
    table_processed_2
  )
  cp_sc <- combined_processed[[smiles_colname]]
  keep_cp <- which(!is.na(cp_sc) & !duplicated(cp_sc))
  combined_processed <- combined_processed[keep_cp, ]

  .process_smiles_write_cache(combined_processed, cache, smiles_colname)

  keep_final <- which(
    !is.na(fastmatch::fmatch(
      combined_processed[[smiles_colname]],
      table_smiles[[smiles_colname]]
    ))
  )
  table_final <- .process_smiles_add_inchikey_layers(
    combined_processed[keep_final, ]
  )

  log_complete(ctx, n_processed = nrow(table_final))

  table_final
}

#' Validate the inputs of process_smiles
#' @description Checks that `df` is a data frame, that `smiles_colname` is a
#'     non-empty string and that the column exists in `df`.
#' @noRd
.process_smiles_validate <- function(df, smiles_colname) {
  validate_dataframe(df, param_name = "df")
  validate_character(
    smiles_colname,
    param_name = "smiles_colname",
    allow_empty = FALSE
  )

  if (!smiles_colname %in% names(df)) {
    .abort_text(
      c(
        "column not found in data frame",
        "x" = smiles_colname
      ),
      class = c("tima_validation_error", "tima_error"),
      call = NULL
    )
  }
  invisible(NULL)
}

#' Split unique SMILES into cache hits and SMILES still to process
#' @description Returns a list with `cached` (the cache table, with fastmatch
#'     hashes dropped), `extra_parts` (cache rows reused through a canonical
#'     or 2D SMILES match, relabelled to the input SMILES) and `to_process`
#'     (a one-column table of SMILES that need RDKit).
#' @noRd
.process_smiles_match_cache <- function(
  table_smiles,
  table_processed_1,
  smiles_colname
) {
  # Reuse cached entries when the input SMILES is already a canonical stereo
  # or 2D (no-stereo) SMILES present in the cache.
  if (
    nrow(table_processed_1) > 0L &&
      all(
        c(
          "structure_smiles",
          "structure_inchikey",
          "structure_molecular_formula",
          "structure_exact_mass",
          "structure_smiles_no_stereo",
          "structure_xlogp"
        ) %in%
          names(table_processed_1)
      )
  ) {
    return(.process_smiles_reuse_cached(
      table_smiles,
      table_processed_1,
      smiles_colname
    ))
  }
  # Identify SMILES not yet in cache
  in_cache <- !is.na(fastmatch::fmatch(
    table_smiles[[smiles_colname]],
    table_processed_1[[smiles_colname]]
  ))
  attr(table_processed_1[[smiles_colname]], ".match.hash") <- NULL
  list(
    cached = table_processed_1,
    extra_parts = list(),
    to_process = table_smiles[!in_cache, ]
  )
}

#' Match unique SMILES against a complete SMILES cache
#' @description Looks up each SMILES as an initial SMILES, then as a
#'     canonical stereo SMILES, then as a 2D (no-stereo) SMILES. 2D hits get
#'     the 2D SMILES and a stereo-free InChIKey. Same list as
#'     `.process_smiles_match_cache()`.
#' @noRd
.process_smiles_reuse_cached <- function(
  table_smiles,
  table_processed_1,
  smiles_colname
) {
  extra_parts <- list()
  unmatched <- table_smiles[[smiles_colname]][
    is.na(fastmatch::fmatch(
      table_smiles[[smiles_colname]],
      table_processed_1[[smiles_colname]]
    ))
  ]
  attr(table_processed_1[[smiles_colname]], ".match.hash") <- NULL
  if (length(unmatched) > 0L) {
    # 1. Exact match against canonical stereo SMILES
    m_can <- fastmatch::fmatch(
      unmatched,
      table_processed_1$structure_smiles
    )
    attr(table_processed_1$structure_smiles, ".match.hash") <- NULL
    hit_can <- !is.na(m_can)
    if (any(hit_can)) {
      extra_can <- table_processed_1[m_can[hit_can], ]
      extra_can[[smiles_colname]] <- unmatched[hit_can]
      extra_parts[[length(extra_parts) + 1L]] <- extra_can
      unmatched <- unmatched[!hit_can]
    }
  }
  if (length(unmatched) > 0L) {
    # 2. Exact match against standardized 2D (no-stereo) SMILES
    m_2d <- fastmatch::fmatch(
      unmatched,
      table_processed_1$structure_smiles_no_stereo
    )
    attr(table_processed_1$structure_smiles_no_stereo, ".match.hash") <- NULL
    # An isotope label is, like stereo, in the second InChIKey block: a
    # labelled structure cannot take the key of its cached 2D entry
    hit_2d <- !is.na(m_2d) & !grepl("\\[[0-9]", unmatched)
    if (any(hit_2d)) {
      extra_2d <- table_processed_1[m_2d[hit_2d], ]
      extra_2d[[smiles_colname]] <- unmatched[hit_2d]
      extra_2d$structure_smiles <- extra_2d$structure_smiles_no_stereo
      extra_2d$structure_inchikey <- .process_smiles_inchikey_2d(
        extra_2d$structure_inchikey
      )
      extra_parts[[length(extra_parts) + 1L]] <- extra_2d
      unmatched <- unmatched[!hit_2d]
    }
  }
  to_process <- if (length(unmatched) == 0L) {
    table_smiles[0L, ]
  } else {
    out_unm <- tidytable::tidytable(tmp__ = unmatched)
    names(out_unm) <- smiles_colname
    out_unm
  }
  list(
    cached = table_processed_1,
    extra_parts = extra_parts,
    to_process = to_process
  )
}

#' Replace the stereo layer of full InChIKeys with UHFFFAOYSA
#' @description InChIKeys that are NA or shorter than 27 characters are
#'     returned unchanged.
#' @noRd
.process_smiles_inchikey_2d <- function(ik) {
  valid_ik <- !is.na(ik) & nchar(ik) >= 27L
  if (any(valid_ik)) {
    ik[valid_ik] <- paste0(
      stri_sub(str = ik[valid_ik], from = 1L, to = 14L),
      "-UHFFFAOYSA-",
      stri_sub(str = ik[valid_ik], from = -1L, to = -1L)
    )
  }
  ik
}

#' Add InChIKey connectivity layer and no-stereo columns
#' @description Adds `structure_inchikey_connectivity_layer` (first 14
#'     characters) and `structure_inchikey_no_stereo` (connectivity layer,
#'     dash, protonation character; NA when the InChIKey is NA), and refers
#'     `structure_exact_mass` to the uncharged composition. Structures with
#'     undefined atoms (`*`) have an empty InChIKey, read as missing.
#' @noRd
.process_smiles_add_inchikey_layers <- function(tbl) {
  tbl$structure_inchikey <- tidytable::na_if(
    as.character(tbl$structure_inchikey),
    ""
  )
  ik <- tbl$structure_inchikey
  cl <- stri_sub(str = ik, from = 1L, to = 14L)
  tbl$structure_inchikey_connectivity_layer <- cl
  tbl$structure_inchikey_no_stereo <- .inchikey_no_stereo(
    ik,
    tbl$structure_smiles
  )
  # RDKit gives the mass of the charged species, while adduct masses are
  # relative to M with all its electrons ("[M]+" removes one)
  tbl$structure_exact_mass <- tbl$structure_exact_mass +
    formula_charge(tbl$structure_molecular_formula) * ELECTRON_MASS_DALTONS
  tbl
}

#' InChIKey without its stereochemistry
#'
#' The second InChIKey block holds stereochemistry and isotopes together: a
#' labelled structure keeps it, as its formula and mass are its own.
#' @noRd
.inchikey_no_stereo <- function(inchikey, smiles) {
  labelled <- !is.na(smiles) & grepl("\\[[0-9]+[A-Za-z]", smiles)
  out <- paste0(
    stri_sub(str = inchikey, from = 1L, to = 14L),
    "-",
    stri_sub(str = inchikey, from = -1L, to = -1L)
  )
  out[labelled] <- inchikey[labelled]
  out[is.na(inchikey)] <- NA_character_
  out
}

#' Net charge written at the end of a molecular formula
#'
#' `"C5H14NO+"` gives 1, `"Ca+2"` 2, `"C2H3O2-"` -1 and `"C6H12O6"` 0.
#' @keywords internal
formula_charge <- function(formula) {
  formula <- as.character(formula)
  charge <- integer(length(formula))
  hit <- grep("[+-][0-9]*$", formula)
  count <- sub("^.*[+-]", "", formula[hit])
  count[!nzchar(count)] <- "1"
  negative <- grepl("-[0-9]*$", formula[hit])
  charge[hit] <- ifelse(negative, -1L, 1L) * as.integer(count)
  charge
}

#' Assemble the result when every SMILES was found in the cache
#' @description Keeps the cache rows whose SMILES was requested, appends the
#'     reused canonical/2D rows, drops duplicate SMILES and adds the InChIKey
#'     layer columns.
#' @noRd
.process_smiles_assemble_cached <- function(
  table_processed_1,
  extra_parts,
  table_smiles,
  smiles_colname
) {
  keep_1 <- which(
    !is.na(fastmatch::fmatch(
      table_processed_1[[smiles_colname]],
      table_smiles[[smiles_colname]]
    ))
  )
  out_cached <- if (length(extra_parts) > 0L) {
    tidytable::bind_rows(c(list(table_processed_1[keep_1, ]), extra_parts))
  } else {
    table_processed_1[keep_1, ]
  }
  sc_vec <- out_cached[[smiles_colname]]
  if (anyDuplicated(sc_vec) > 0L) {
    out_cached <- out_cached[!duplicated(sc_vec), ]
  }
  .process_smiles_add_inchikey_layers(out_cached)
}

#' Run the RDKit SMILES processor on SMILES missing from the cache
#' @description Loads the Python processor, writes the SMILES to a temporary
#'     file, runs RDKit and reads the results back with the initial SMILES
#'     column renamed to `smiles_colname`.
#' @noRd
.process_smiles_run_rdkit <- function(table_smiles_to_process, smiles_colname) {
  # Load Python Processor only when new SMILES actually require RDKit.
  # This avoids repeated expensive Python startup for cached-only calls.
  load_python_smiles_processor()

  # Create temporary files for Python processing
  input_smi_file <- tempfile(fileext = ".smi")
  output_csv_file <- tempfile(fileext = ".csv.gz")
  on.exit(unlink(c(input_smi_file, output_csv_file)), add = TRUE)

  log_info(
    "Processing %d new SMILES with RDKit",
    nrow(table_smiles_to_process)
  )

  tidytable::fwrite(
    x = table_smiles_to_process,
    file = input_smi_file
  )

  tryCatch(
    {
      run_python_smiles_processor(input_smi_file, output_csv_file)
    },
    error = function(e) {
      .abort_text(
        c(
          "rdkit smiles processing failed",
          "x" = conditionMessage(e)
        ),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )

  table_processed_2 <- safe_fread(
    file = output_csv_file,
    file_type = "RDKit processed SMILES"
  ) |>
    tidytable::rename(
      !!as.name(smiles_colname) := "structure_smiles_initial"
    )

  log_info(
    "Successfully processed %d SMILES",
    nrow(table_processed_2)
  )

  table_processed_2
}

#' Persist the updated SMILES cache
#' @description Writes `combined_processed` to `cache` (gzip when the path
#'     ends in .gz) when `cache` is a single non-empty path in an existing
#'     directory, and invalidates the in-memory cache. Write failures are
#'     logged as warnings, not raised.
#' @noRd
.process_smiles_write_cache <- function(
  combined_processed,
  cache,
  smiles_colname = "structure_smiles_initial"
) {
  # Persist updated SMILES cache to disk when a valid cache path is provided
  if (
    !is.null(cache) &&
      is.character(cache) &&
      length(cache) == 1L &&
      nzchar(cache) &&
      dir.exists(dirname(cache))
  ) {
    tryCatch(
      {
        to_write <- combined_processed
        if (
          !identical(smiles_colname, "structure_smiles_initial") &&
            smiles_colname %in% names(to_write) &&
            !"structure_smiles_initial" %in% names(to_write)
        ) {
          to_write <- data.table::copy(to_write)
          names(to_write)[names(to_write) == smiles_colname] <-
            "structure_smiles_initial"
        }
        compress_method <- if (grepl("\\.gz$", cache, ignore.case = TRUE)) {
          "gzip"
        } else {
          "none"
        }
        tidytable::fwrite(
          x = to_write,
          file = cache,
          compress = compress_method,
          showProgress = FALSE
        )
        .smiles_cache_store$invalidate()
      },
      error = function(e) {
        log_warn("Could not update SMILES cache %s: %s", cache, e$message)
      }
    )
  }
  invisible(NULL)
}


#' Load Python SMILES processor
#' @keywords internal
load_python_smiles_processor <- function() {
  tryCatch(
    {
      if (is_windows_arm64()) {
        resolve_win_arm64_python()
      } else {
        reticulate::py_require(
          packages = c("rdkit", "chembl_structure_pipeline")
        )
        py_script <- system.file("python/process_smiles.py", package = "tima")
        reticulate::source_python(file = py_script)
      }
    },
    error = function(e) {
      log_error(
        "Failed to load Python processor: %s",
        conditionMessage(e)
      )
      .abort_text(
        c(
          "cannot load python smiles processor",
          "x" = conditionMessage(e)
        ),
        class = c("tima_runtime_error", "tima_error"),
        call = NULL
      )
    }
  )
}

#' @noRd
is_windows_arm64 <- function() {
  identical(.Platform$OS.type, "windows") &&
    grepl("aarch64|arm64", R.version$arch, ignore.case = TRUE)
}

#' @noRd
.system2 <- function(command, args = character(), ...) {
  base::system2(command, args = args, ...)
}

#' @noRd
maybe_sh_quote <- function(x) {
  needs_quote <- !grepl("^[[:alnum:]/._-]+$", x)
  if (any(needs_quote)) {
    x[needs_quote] <- shQuote(x[needs_quote])
  }
  x
}

#' @noRd
with_temp_envvar <- function(vars, code) {
  if (length(vars) == 0L) {
    return(force(code))
  }
  old <- Sys.getenv(names(vars), unset = NA_character_, names = TRUE)
  on.exit(
    {
      set_old <- !is.na(old)
      if (any(set_old)) {
        do.call(Sys.setenv, as.list(old[set_old]))
      }
      if (!all(set_old)) {
        Sys.unsetenv(names(old)[!set_old])
      }
    },
    add = TRUE
  )
  to_set <- !is.na(vars)
  if (!all(to_set)) {
    Sys.unsetenv(names(vars)[!to_set])
  }
  if (any(to_set)) {
    do.call(Sys.setenv, as.list(vars[to_set]))
  }
  force(code)
}

.win_arm64_python_store <- local({
  .env <- new.env(parent = emptyenv())
  list(
    get = function() {
      if (exists("exe", envir = .env, inherits = FALSE)) {
        exe <- .env$exe
        if (is.character(exe) && length(exe) == 1L && file.exists(exe)) {
          return(exe)
        }
      }
      NULL
    },
    set = function(exe) {
      .env$exe <- exe
      invisible(exe)
    },
    clear = function() {
      if (exists("exe", envir = .env, inherits = FALSE)) {
        rm("exe", envir = .env)
      }
      invisible(NULL)
    }
  )
})

#' @noRd
.resolve_existing_uv <- function(candidate) {
  if (!is.character(candidate) || length(candidate) != 1L) {
    return(NULL)
  }
  if (!nzchar(candidate) || identical(candidate, "managed")) {
    return(NULL)
  }
  if (file.exists(candidate)) {
    return(candidate)
  }
  found <- unname(Sys.which(candidate))
  if (nzchar(found) && file.exists(found)) {
    return(found)
  }
  NULL
}

#' @noRd
.resolve_first_uv_file <- function(candidates) {
  for (cand in candidates) {
    if (
      is.character(cand) &&
        length(cand) == 1L &&
        nzchar(cand) &&
        file.exists(cand)
    ) {
      return(cand)
    }
  }
  NULL
}

#' @noRd
resolve_uv_binary <- function(os_type = .Platform$OS.type) {
  configured_uv <- Sys.getenv("RETICULATE_UV", unset = NA_character_)
  if (!is.na(configured_uv)) {
    resolved <- .resolve_existing_uv(configured_uv)
    if (!is.null(resolved)) {
      return(resolved)
    }
  }

  cached_uv <- getOption("reticulate.uv_binary")
  if (is.na(configured_uv) && !identical(cached_uv, "managed")) {
    resolved <- .resolve_first_uv_file(list(cached_uv))
    if (!is.null(resolved)) {
      return(resolved)
    }
  }

  force_managed <- identical(configured_uv, "managed") ||
    identical(cached_uv, "managed")
  if (!force_managed) {
    home_dirs <- unique(Filter(
      nzchar,
      c(
        Sys.getenv("HOME", unset = ""),
        Sys.getenv("USERPROFILE", unset = ""),
        path.expand("~")
      )
    ))
    resolved <- .resolve_first_uv_file(c(
      unname(Sys.which("uv")),
      file.path(home_dirs, ".local", "bin", "uv"),
      file.path(home_dirs, ".local", "bin", "uv.exe")
    ))
    if (!is.null(resolved)) {
      return(resolved)
    }
  }

  uv_bin <- if (identical(os_type, "windows")) "uv.exe" else "uv"
  managed_uv <- normalizePath(
    file.path(tools::R_user_dir("reticulate", "cache"), "uv", "bin", uv_bin),
    mustWork = FALSE
  )
  if (!file.exists(managed_uv)) {
    tryCatch(
      reticulate::uv_run_tool(
        "python",
        "--version",
        stdout = FALSE,
        stderr = FALSE
      ),
      error = function(e) {
        log_debug("uv_run_tool probe failed: %s", conditionMessage(e))
        NULL
      }
    )
  }
  if (file.exists(managed_uv)) {
    attr(managed_uv, "reticulate-managed") <- TRUE
    return(managed_uv)
  }

  boot_uv <- getOption("reticulate.uv_binary")
  if (!identical(boot_uv, "managed")) {
    resolved <- .resolve_first_uv_file(list(boot_uv))
    if (!is.null(resolved)) {
      return(resolved)
    }
  }

  stop("uv executable not found.", call. = FALSE)
}

#' @noRd
resolve_win_arm64_python <- function() {
  cached_exe <- .win_arm64_python_store$get()
  if (!is.null(cached_exe)) {
    return(invisible(cached_exe))
  }

  uv <- resolve_uv_binary()
  out_file <- tempfile()
  on.exit(unlink(out_file), add = TRUE)

  uv_env <- c(VIRTUAL_ENV = NA_character_, PYTHONUTF8 = "1")
  if (isTRUE(attr(uv, "reticulate-managed", exact = TRUE))) {
    reticulate_cache <- tools::R_user_dir("reticulate", "cache")
    uv_env <- c(
      uv_env,
      UV_CACHE_DIR = normalizePath(
        file.path(reticulate_cache, "uv", "cache"),
        mustWork = FALSE
      ),
      UV_PYTHON_INSTALL_DIR = normalizePath(
        file.path(reticulate_cache, "uv", "python"),
        mustWork = FALSE
      )
    )
  }

  uv_args <- c(
    "tool",
    "run",
    "--isolated",
    "--python",
    "cpython-3.13-windows-x86_64-none",
    "--with",
    "rdkit",
    "--with",
    "chembl_structure_pipeline",
    "--",
    "python",
    "-c",
    "import pathlib, sys; pathlib.Path(sys.argv[1]).write_text(sys.executable)",
    out_file
  )

  res <- suppressWarnings(
    with_temp_envvar(
      uv_env,
      .system2(
        uv,
        args = maybe_sh_quote(uv_args),
        stdout = TRUE,
        stderr = TRUE
      )
    )
  )
  status <- attr(res, "status")
  if (!is.null(status) && !identical(as.integer(status), 0L)) {
    detail <- paste(res, collapse = "\n")
    stop(
      sprintf("uv failed with exit code %d: %s", as.integer(status), detail),
      call. = FALSE
    )
  }

  exe <- if (file.exists(out_file)) {
    trimws(paste(readLines(out_file, warn = FALSE), collapse = ""))
  } else {
    ""
  }
  if (!nzchar(exe) || !file.exists(exe)) {
    stop(
      "uv did not produce a valid Windows x86_64 Python executable.",
      call. = FALSE
    )
  }

  .win_arm64_python_store$set(exe)
  invisible(exe)
}

#' @noRd
run_python_smiles_processor <- function(input_smi_file, output_csv_file) {
  if (!is_windows_arm64()) {
    reticulate::py$process_smiles(input_smi_file, output_csv_file)
    return(invisible(NULL))
  }

  exe <- resolve_win_arm64_python()
  py_script <- system.file("python/process_smiles.py", package = "tima")
  res <- suppressWarnings(
    with_temp_envvar(
      c(VIRTUAL_ENV = NA_character_, PYTHONUTF8 = "1"),
      .system2(
        exe,
        args = maybe_sh_quote(c(py_script, input_smi_file, output_csv_file)),
        stdout = TRUE,
        stderr = TRUE
      )
    )
  )
  status <- attr(res, "status")
  if (!is.null(status) && !identical(as.integer(status), 0L)) {
    detail <- paste(res, collapse = "\n")
    stop(
      sprintf(
        "process_smiles.py failed with exit code %d: %s",
        as.integer(status),
        detail
      ),
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Extract unique SMILES from dataframe
#' @keywords internal
extract_unique_smiles <- function(df, smiles_colname) {
  col_vec <- df[[smiles_colname]]
  u_sm <- unique(col_vec)
  u_sm <- u_sm[!is.na(u_sm)]
  out <- tidytable::tidytable(tmp__ = u_sm)
  names(out) <- smiles_colname
  out
}

.smiles_cache_store <- local({
  .env <- new.env(parent = emptyenv())
  list(
    get = function(key) {
      if (exists(key, envir = .env, inherits = FALSE)) {
        .env[[key]]
      } else {
        NULL
      }
    },
    set = function(key, val) {
      rm(list = ls(envir = .env, all.names = TRUE), envir = .env)
      .env[[key]] <- val
      invisible(val)
    },
    invalidate = function() {
      rm(list = ls(envir = .env, all.names = TRUE), envir = .env)
      invisible(NULL)
    }
  )
})

#' Load SMILES cache or create empty template
#' @keywords internal
load_smiles_cache <- function(cache, smiles_colname) {
  if (is.null(cache)) {
    return(create_empty_smiles_template(smiles_colname))
  }

  cache_key <- NULL
  if (is.character(cache) && length(cache) == 1L && file.exists(cache)) {
    fi <- file.info(cache)
    cache_key <- paste(
      normalizePath(cache, mustWork = FALSE),
      as.character(fi$mtime),
      as.character(fi$size),
      smiles_colname,
      sep = "|"
    )
    hit <- .smiles_cache_store$get(cache_key)
    if (!is.null(hit)) {
      log_debug("Loaded %d cached SMILES (in-memory)", nrow(hit))
      return(hit)
    }
  }

  tryCatch(
    {
      cached <- safe_fread(
        file = cache,
        file_type = "SMILES cache"
      )
      if (
        !identical(smiles_colname, "structure_smiles_initial") &&
          "structure_smiles_initial" %in% names(cached) &&
          !smiles_colname %in% names(cached)
      ) {
        cached <- data.table::copy(cached)
        names(cached)[names(cached) == "structure_smiles_initial"] <-
          smiles_colname
      }
      log_debug("Loaded %d cached SMILES", nrow(cached))
      if (!is.null(cache_key)) {
        .smiles_cache_store$set(cache_key, cached)
      }
      cached
    },
    error = function(e) {
      log_warn("Cache load failed: %s", conditionMessage(e))
      create_empty_smiles_template(smiles_colname)
    }
  )
}

#' Create empty SMILES result template
#' @keywords internal
create_empty_smiles_template <- function(smiles_colname) {
  tidytable::tidytable(
    !!as.name(smiles_colname) := NA_character_,
    structure_smiles = NA_character_,
    structure_inchikey = NA_character_,
    structure_molecular_formula = NA_character_,
    structure_exact_mass = NA_real_,
    structure_smiles_no_stereo = NA_character_,
    structure_xlogp = NA_real_
  )
}
