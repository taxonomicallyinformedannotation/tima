# Architecture

## Entry points

- `run_tima()` (`R/run_tima.R`) moves to the cache (`~/.tima`) and runs
  `targets::tar_make()` on `inst/_targets.R`, which sources
  `inst/targets/00_*.R` to `30_*.R` in order. `go_to_cache()` alone does not
  create `params/`; `copy_backbone()` does.
- `run_app()` (`R/run_app.R`) launches `inst/app.R` with `inst/app_ui.R`,
  `inst/app_server.R`, and `inst/app_modules/`.
- Each CLI step in `inst/scripts/` has a docopt spec in `inst/scripts/docopt/`.
  `get_params()` and `parse_cli_params()` merge defaults from `inst/params/`
  and `inst/paths.yaml` with CLI arguments.
- The benchmark is the `benchmark_*` targets in
  `inst/targets/30_targets_benchmark*.R`, evaluated by
  `benchmarks/evaluate_benchmark.R`.

## C extension

- The matching kernels (`src/gnps.c`) assume each spectrum has finite, strictly
  positive intensities, ascending m/z, peaks further apart than the tolerance,
  and double storage. A violation gives a wrong score, not an error. Spectra
  that bypass `sanitize_spectra()` or `import_spectra()` go through
  `sanitize_spectrum_matrix()` (`R/sanitize_spectrum_matrix.R`).
- `src/gnps_portable.h` lets `gnps.c` build outside R;
  `inst/python/gnps_portable_demo.py` exercises it.

## Taxonomy

`R/columns_utils.R` defines the rank columns. Adding or renaming a rank also
touches `R/prepare_params.R`, `R/parse_cli_params.R`, `R/decorate_bio.R`,
`R/weight_bio.R`, `R/weight_annotations.R`, and `R/globals.R`.
