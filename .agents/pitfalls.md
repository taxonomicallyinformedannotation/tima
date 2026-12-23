# Pitfalls

## Tests

- `tests/testthat.R` must call `test_check("tima")`. `test_package("tima")`
  resolves to `inst/tests/testthat/` (the `shinytest2` tests) and skips the unit
  tests.
- Tests that touch `~/.tima` or user config use `local_test_home()`
  (`tests/testthat/helper-home.R`).
- Tests that need the network call `skip_if_no_network()`
  (`tests/testthat/helper-network.R`) first, so `TIMA_TESTS_OFFLINE=true` skips
  them.
- `pkg_system_file()` (`R/create_dir.R`) wraps `system.file()` so tests can mock
  package resource lookups.

## Linters and hooks

- `jarl` rejects `<<-` (use an environment for mutable state) and `any(!x)`
  (write `!all(x)`).
- `.lintr` leaves formatting to `air` and usage to `codetools`; it enforces
  commented-code, nested `ifelse`, unnecessary nesting, and a cyclomatic
  complexity limit of 55 on `R/`.
- `prek.toml` hooks fail on `browser()`, `debug()`, or `debugonce()` in `R/` or
  `inst/`, on an unsorted `.Rbuildignore`, and on a `README.md` older than
  `README.qmd`.

## Environment

- `inst/python/process_smiles.py` imports `chembl_structure_pipeline`, which
  exists only in the configured `reticulate` environment. `ruff` passes without
  it; running the script does not.
- The full benchmark needs more than 15 GB of memory in positive mode and
  network access to the metabolome database hosts.
