# TIMA Agent Guidelines

`tima` is an R package (R >= 4.4.0) with a C spectral-scoring extension
(`src/`), a `targets` pipeline (`inst/targets/`), a Shiny app (`inst/app*.R`),
CLI scripts (`inst/scripts/`), and Python helpers (`inst/python/`). Its outputs
are used in publications: a wrong result that looks right is the worst failure.

## Commands

Run R as `Rscript --vanilla -e '...'` with nothing after the expression:
`get_params()` parses trailing arguments with `docopt`.

```sh
# Tests, offline. load_all() is required: an installed tima shadows the source.
TIMA_TESTS_OFFLINE=true Rscript --vanilla -e 'pkgload::load_all(".", export_all = TRUE, helpers = FALSE, quiet = TRUE); testthat::test_local(".", reporter = "summary", stop_on_failure = TRUE)'
TIMA_TESTS_OFFLINE=true Rscript --vanilla -e 'pkgload::load_all(".", export_all = TRUE, quiet = TRUE); testthat::test_file("tests/testthat/test-NAME.R", stop_on_failure = TRUE)'

# Format, lint, usage
air format .
jarl check .
ruff check inst/python
Rscript --vanilla -e 'stopifnot(length(lintr::lint_dir("R")) == 0L)'
Rscript --vanilla -e 'pkgload::load_all(".", quiet = TRUE); env <- new.env(parent = emptyenv()); env$out <- character(); codetools::checkUsagePackage("tima", report = function(s) env$out <- c(env$out, s), skipWith = TRUE, suppressLocal = FALSE, suppressUndefined = utils::globalVariables(package = "tima")); stopifnot(length(env$out) == 0L)'

# Docs, spelling, hooks
Rscript --vanilla -e 'roxygen2::roxygenise(".")'
Rscript --vanilla -e 'stopifnot(nrow(spelling::spell_check_package(".")) == 0L)'
prek run --all-files

# Build and check (the two inst/doc warnings are expected)
R CMD build . --no-build-vignettes
TIMA_TESTS_OFFLINE=true _R_CHECK_FORCE_SUGGESTS_=false _R_CHECK_CRAN_INCOMING_=false R CMD check tima_*.tar.gz --no-manual --no-build-vignettes --no-vignettes
```

`load_all()` and `roxygenise()` leave `src/*.o` and `src/*.so`: delete them.

## Invariants

- Human docs (`README.qmd`, `README.md`, `TESTING.md`, `NEWS.md`, `vignettes/`,
  `.github/`, roxygen, `man/`) never mention `AGENTS.md`, `.agents/`,
  `.claudeignore`, `.agentignore`, `.mcp.json`, or `.agent-work/`, and contain
  no emojis or filler adjectives. `tests/testthat/test-repo_integrity.R`
  enforces this and the points below.
- `.Call()` wrappers live only in `R/c_wrappers.R`; C entry points are
  registered in `src/init.c` and declared in `src/tima.h`.
- A CLI flag or step changes in three places together:
  `inst/scripts/docopt/*.txt`, `inst/scripts/*.R`, `R/parse_cli_params.R`.
- `.Rbuildignore` stays sorted (`LC_ALL=C sort -u`) without blank lines.
- `README.md` is rendered from `README.qmd` and must not be older than it.
- A behavior change comes with a test that fails without it and a `NEWS.md`
  entry saying what changes for users. CI requires 99% line coverage.

## Done

Format, lints, usage check, roxygen (no unexpected diff), spelling, and the
offline test suite pass; the working tree holds no build artifacts.

## More

- [architecture.md](.agents/architecture.md): entry points, C preconditions,
  taxonomy schema.
- [pitfalls.md](.agents/pitfalls.md): traps in tests, linters, and hooks.
