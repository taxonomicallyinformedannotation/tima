# Test Suite: repo_integrity ----

library(testthat)

.repo_root <- function() {
  normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
}

test_that("human surfaces contain no agent-file references", {
  root <- .repo_root()
  skip_if_not(
    file.exists(file.path(root, "DESCRIPTION")) &&
      file.exists(file.path(root, "README.qmd")) &&
      dir.exists(file.path(root, ".github"))
  )

  candidates <- c(
    "README.qmd",
    "README.md",
    "TESTING.md",
    list.files(
      file.path(root, "vignettes"),
      pattern = "\\.qmd$",
      recursive = TRUE,
      full.names = FALSE
    ) |>
      (\(x) file.path("vignettes", x))(),
    list.files(
      file.path(root, ".github"),
      pattern = "\\.(md|ya?ml)$",
      recursive = TRUE,
      full.names = FALSE
    ) |>
      (\(x) file.path(".github", x))(),
    list.files(
      file.path(root, "R"),
      pattern = "\\.[rR]$",
      recursive = TRUE,
      full.names = FALSE
    ) |>
      (\(x) file.path("R", x))(),
    list.files(
      file.path(root, "inst"),
      pattern = "\\.(R|r|txt|ya?ml|py|qmd|md)$",
      recursive = TRUE,
      full.names = FALSE
    ) |>
      (\(x) file.path("inst", x))()
  )

  agent_pat <- paste0(
    "(AGENTS\\.md|CLAUDE\\.md|GEMINI\\.md|\\.agents\\b|",
    "\\.agent-work|\\.claudeignore|\\.agentignore|\\.mcp\\.json)"
  )
  hits <- character(0)
  for (rel in candidates) {
    fp <- file.path(root, rel)
    if (!file.exists(fp)) {
      next
    }
    lines <- readLines(fp, warn = FALSE, encoding = "UTF-8")
    matched <- grep(agent_pat, lines, perl = TRUE)
    if (length(matched) > 0L) {
      hits <- c(hits, sprintf("%s:%d", rel, matched))
    }
  }

  expect_identical(hits, character(0))
})

test_that("human documentation contains no decorative emojis", {
  root <- .repo_root()
  skip_if_not(
    file.exists(file.path(root, "README.qmd")) &&
      dir.exists(file.path(root, ".github"))
  )

  candidates <- c(
    "README.qmd",
    "README.md",
    "TESTING.md",
    file.path(
      "vignettes",
      list.files(
        file.path(root, "vignettes"),
        pattern = "\\.qmd$",
        recursive = TRUE
      )
    ),
    file.path(
      ".github",
      list.files(
        file.path(root, ".github"),
        recursive = TRUE,
        pattern = "\\.(md|ya?ml)$"
      )
    )
  )

  emoji_pat <- "[\U0001F300-\U0001FAFF\u26A0\u2620\u2705\u274C\u2728]"
  hits <- character(0)
  for (rel in candidates) {
    fp <- file.path(root, rel)
    if (!file.exists(fp)) {
      next
    }
    lines <- readLines(fp, warn = FALSE, encoding = "UTF-8")
    matched <- grep(emoji_pat, lines, perl = TRUE)
    if (length(matched) > 0L) {
      hits <- c(hits, sprintf("%s:%d", rel, matched))
    }
  }

  expect_identical(hits, character(0))
})

test_that("human documentation and R comments contain no AI filler words", {
  root <- .repo_root()
  skip_if_not(
    file.exists(file.path(root, "README.qmd")) &&
      dir.exists(file.path(root, ".github"))
  )

  filler_pat <- "\\b(robust\\w*|seamless\\w*|comprehensive\\w*|powerful\\w*)\\b"
  doc_files <- c(
    "README.qmd",
    "README.md",
    "TESTING.md",
    file.path(
      "vignettes",
      list.files(
        file.path(root, "vignettes"),
        pattern = "\\.qmd$",
        recursive = TRUE
      )
    ),
    file.path(
      ".github",
      list.files(
        file.path(root, ".github"),
        pattern = "\\.md$",
        recursive = TRUE
      )
    )
  )

  hits <- character(0)
  for (rel in doc_files) {
    fp <- file.path(root, rel)
    if (!file.exists(fp)) {
      next
    }
    lines <- readLines(fp, warn = FALSE, encoding = "UTF-8")
    if (identical(rel, "README.md")) {
      refs_idx <- grep("^<div id=\"refs\"", lines)
      if (length(refs_idx) > 0L) {
        lines <- lines[seq_len(refs_idx[[1L]] - 1L)]
      }
    }
    matched <- grep(filler_pat, lines, ignore.case = TRUE, perl = TRUE)
    if (length(matched) > 0L) {
      hits <- c(hits, sprintf("%s:%d", rel, matched))
    }
  }

  r_files <- list.files(
    file.path(root, "R"),
    pattern = "\\.[rR]$",
    full.names = FALSE
  )
  for (rf in r_files) {
    lines <- readLines(
      file.path(root, "R", rf),
      warn = FALSE,
      encoding = "UTF-8"
    )
    comment_idx <- grep("^\\s*#", lines)
    if (length(comment_idx) > 0L) {
      bad <- comment_idx[grepl(
        filler_pat,
        lines[comment_idx],
        ignore.case = TRUE,
        perl = TRUE
      )]
      if (length(bad) > 0L) {
        hits <- c(hits, sprintf("R/%s:%d", rf, bad))
      }
    }
  }

  expect_identical(hits, character(0))
})

test_that(".Rbuildignore is sorted, deduplicated, and ignores agent artifacts", {
  root <- .repo_root()
  rbi <- file.path(root, ".Rbuildignore")
  skip_if_not(file.exists(rbi))

  lines <- readLines(rbi, warn = FALSE, encoding = "UTF-8")
  expect_true(all(nzchar(lines)))
  expect_false(anyDuplicated(lines) > 0L)
  expect_identical(lines, withr::with_collate("C", sort(lines)))
  expect_true("^AGENTS[.]md$" %in% lines)
  expect_true("^\\.agents$" %in% lines)
  expect_true("^[.]agent-work$" %in% lines)
})

test_that("README.md is at least as recent as README.qmd", {
  root <- .repo_root()
  qmd <- file.path(root, "README.qmd")
  md <- file.path(root, "README.md")
  skip_if_not(file.exists(qmd) && file.exists(md))

  expect_true(as.numeric(file.mtime(md)) + 1 >= as.numeric(file.mtime(qmd)))
})

test_that("every docopt spec maps to an executable script and parses empty args", {
  root <- .repo_root()
  doc_dir <- file.path(root, "inst", "scripts", "docopt")
  scripts_dir <- file.path(root, "inst", "scripts")
  skip_if_not(dir.exists(doc_dir) && dir.exists(scripts_dir))

  txts <- sort(list.files(doc_dir, pattern = "\\.txt$", full.names = TRUE))
  expect_true(length(txts) > 0L)

  for (tf in txts) {
    stem <- sub("\\.txt$", "", basename(tf))
    expect_true(
      file.exists(file.path(scripts_dir, paste0(stem, ".R"))),
      info = stem
    )
    doc <- paste(
      readLines(tf, warn = FALSE, encoding = "UTF-8"),
      collapse = "\n"
    )
    expect_type(docopt::docopt(doc, args = character(0)), "list")
  }
})

test_that("codetools::checkUsagePackage reports no issues", {
  root <- .repo_root()
  skip_if_not(
    file.exists(file.path(root, "DESCRIPTION")) &&
      dir.exists(file.path(root, "R")) &&
      isNamespaceLoaded("tima")
  )
  skip_if_not_installed("codetools")

  rec <- new.env(parent = emptyenv())
  rec$issues <- character(0)
  codetools::checkUsagePackage(
    "tima",
    report = function(s) {
      rec$issues <- c(rec$issues, s)
    },
    skipWith = TRUE,
    suppressLocal = FALSE,
    suppressUndefined = utils::globalVariables(package = "tima")
  )
  expect_identical(rec$issues, character(0))
})

test_that("tests/testthat.R runs test_check rather than test_package", {
  root <- .repo_root()
  runner <- file.path(root, "tests", "testthat.R")
  skip_if_not(file.exists(runner))

  txt <- paste(
    readLines(runner, warn = FALSE, encoding = "UTF-8"),
    collapse = "\n"
  )
  expect_match(txt, "test_check\\s*\\(", perl = TRUE)
  expect_no_match(txt, "test_package\\s*\\(", perl = TRUE)
})

test_that("tests only use declared or base package namespaces", {
  root <- .repo_root()
  desc_path <- file.path(root, "DESCRIPTION")
  tests_dir <- file.path(root, "tests")
  skip_if_not(file.exists(desc_path) && dir.exists(tests_dir))

  desc <- read.dcf(desc_path)
  cols <- intersect(
    c("Depends", "Imports", "Suggests", "Enhances"),
    colnames(desc)
  )
  raw_deps <- unlist(strsplit(paste(desc[, cols], collapse = ","), ","))
  declared <- trimws(sub("\\(.*", "", raw_deps))
  declared <- declared[nzchar(declared) & declared != "R"]
  base_pkgs <- rownames(installed.packages(priority = "base"))
  allowed <- unique(c("tima", base_pkgs, declared))

  test_files <- list.files(
    tests_dir,
    pattern = "\\.[Rr]$",
    recursive = TRUE,
    full.names = TRUE
  )
  used <- sort(unique(unlist(lapply(test_files, function(f) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE))
    pd$text[pd$token == "SYMBOL_PACKAGE"]
  }))))
  expect_identical(setdiff(used, allowed), character(0))
})

test_that("vignettes using tar_visnetwork declare visNetwork in DESCRIPTION", {
  root <- .repo_root()
  desc_path <- file.path(root, "DESCRIPTION")
  vignettes_dir <- file.path(root, "vignettes")
  skip_if_not(file.exists(desc_path) && dir.exists(vignettes_dir))

  desc <- read.dcf(desc_path)
  cols <- intersect(
    c("Depends", "Imports", "Suggests", "Enhances"),
    colnames(desc)
  )
  raw_deps <- unlist(strsplit(paste(desc[, cols], collapse = ","), ","))
  declared <- trimws(sub("\\(.*", "", raw_deps))
  declared <- declared[nzchar(declared) & declared != "R"]

  qmds <- list.files(
    vignettes_dir,
    pattern = "\\.qmd$",
    recursive = TRUE,
    full.names = TRUE
  )
  uses_vis <- any(vapply(
    qmds,
    function(f) {
      any(grepl(
        "tar_visnetwork\\s*\\(",
        readLines(f, warn = FALSE, encoding = "UTF-8"),
        perl = TRUE
      ))
    },
    logical(1L)
  ))
  if (uses_vis) {
    expect_true("visNetwork" %in% declared)
  }
})

test_that("every docopt flag is mapped in parse_cli_params or consumed by its script", {
  root <- .repo_root()
  doc_dir <- file.path(root, "inst", "scripts", "docopt")
  scripts_dir <- file.path(root, "inst", "scripts")
  params_dir <- file.path(root, "inst", "params")
  skip_if_not(
    dir.exists(doc_dir) && dir.exists(scripts_dir) && dir.exists(params_dir)
  )

  has_path <- function(lst, path) {
    cur <- lst
    for (k in path) {
      if (!is.list(cur) || !(k %in% names(cur))) {
        return(FALSE)
      }
      cur <- cur[[k]]
    }
    TRUE
  }

  find_leaf_path <- function(x) {
    if (!is.list(x) || length(x) == 0L) {
      return(character(0))
    }
    c(names(x)[[1L]], find_leaf_path(x[[1L]]))
  }

  txts <- sort(list.files(doc_dir, pattern = "\\.txt$", full.names = TRUE))
  issues <- character(0)
  for (tf in txts) {
    stem <- sub("\\.txt$", "", basename(tf))
    doc <- paste(
      readLines(tf, warn = FALSE, encoding = "UTF-8"),
      collapse = "\n"
    )
    parsed <- docopt::docopt(doc, args = character(0))
    long_flags <- setdiff(
      grep("^--", names(parsed), value = TRUE),
      c("--help", "--version")
    )
    script_txt <- paste(
      readLines(
        file.path(scripts_dir, paste0(stem, ".R")),
        warn = FALSE,
        encoding = "UTF-8"
      ),
      collapse = "\n"
    )
    yaml_trees <- if (identical(stem, "prepare_params")) {
      list(
        yaml::read_yaml(file.path(params_dir, "prepare_params.yaml")),
        yaml::read_yaml(file.path(params_dir, "prepare_params_advanced.yaml"))
      )
    } else {
      list(
        yaml::read_yaml(file.path(params_dir, "default", paste0(stem, ".yaml")))
      )
    }

    for (fl in long_flags) {
      nm_dash <- sub("^--", "", fl)
      nm <- gsub("-", "_", nm_dash, fixed = TRUE)
      value <- if (isTRUE(endsWith(.CLI_PARAM_SPECS[nm], ":logical"))) {
        "TRUE"
      } else {
        "1"
      }
      mapped <- parse_cli_params(stats::setNames(list(value), nm), list())
      if (length(mapped) > 0L) {
        p <- find_leaf_path(mapped)
        if (!any(vapply(yaml_trees, has_path, logical(1L), path = p))) {
          issues <- c(
            issues,
            sprintf(
              "%s: %s -> %s missing in YAML",
              stem,
              fl,
              paste(p, collapse = "$")
            )
          )
        }
      } else {
        pat <- paste0(
          "(?<![a-zA-Z0-9_-])(",
          nm_dash,
          "|",
          nm,
          ")(?![a-zA-Z0-9_-])"
        )
        if (!grepl(pat, script_txt, perl = TRUE)) {
          issues <- c(issues, sprintf("%s: %s unconsumed", stem, fl))
        }
      }
    }
  }

  expect_identical(issues, character(0))
})
