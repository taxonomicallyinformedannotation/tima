# Scientific Consistency Audit

Audit of `tima` at `c94e6ae1` (branch `audit/scientific-consistency`).

## 0. Specification

Sources: `README.qmd`, `vignettes/articles/*.qmd`, `NEWS.md`, roxygen, and
`inst/params/default/*.yaml`. The method paper is Rutz et al. 2019
(doi:10.3389/fpls.2019.01329).

### Equations

  | Quantity                    | Definition                                                                                 | Location                                                     |
  | ----                        | ----                                                                                       | ----                                                         |
  | Neutral mass from ion       | `M = (abs(z) * mz - n_iso * d13C - mods + z * m_e) / n_mer`                                | `R/calculate_mass_of_m.R`                                    |
  | Ion from neutral mass       | `mz = (n_mer * M + mods + n_iso * d13C - z * m_e) / abs(z)`                                | `R/calculate_mass_of_m.R`                                    |
  | Mass match                  | accept if `abs(dm) <= tolerance_ppm * 1e-6 * mz` or `abs(dm) <= tolerance_dalton`          | `R/annotate_masses*.R`                                       |
  | GNPS modified cosine        | sqrt-intensity, unit-norm, one-to-one direct + shifted (`pdiff = prec_y - prec_x`) matches | `src/gnps.c` (Wang et al. 2016, doi:10.1038/nbt.3597)        |
  | Spectral entropy similarity | `1 - (2 S_AB - S_A - S_B) / ln 4`                                                          | `msentropy` (Li et al. 2021, doi:10.1038/s41592-021-01331-z) |
  | SIRIUS CSI transform        | `1 / (1 + exp(-(score + K) / scale))`, `K = 100`, `scale = 20`                             | `R/transform_score_sirius_csi.R`                             |
  | Biological score            | weight of deepest shared rank among 15 ranks, `[0, 1]`                                     | `R/weight_bio.R`                                             |
  | Final score                 | weighted mean of spectral, biological, chemical scores, weights sum to 1                   | `R/score_combination.R`                                      |

### Glossary

  | Term                        | Meaning in this repository                                                                                   |
  | ----                        | ----                                                                                                         |
  | m/z                         | Mass-to-charge ratio of an observed ion, Da per elementary charge.                                           |
  | neutral mass (M)            | Monoisotopic mass of the uncharged molecule, Da.                                                             |
  | exact mass                  | Library monoisotopic neutral mass of a structure, Da.                                                        |
  | adduct                      | Ion species notation `[nM+iso+mods]z`, parsed into `n_mer`, `n_iso`, carriers, clusters, losses, `z`.        |
  | ppm                         | Relative tolerance `1e-6 * mz` on the observed m/z.                                                          |
  | dalton                      | Absolute tolerance, Da.                                                                                      |
  | RT                          | Retention time, minutes after normalization.                                                                 |
  | feature                     | One LC-MS peak (m/z, RT, intensities).                                                                       |
  | candidate                   | One (feature, structure) annotation hypothesis.                                                              |
  | InChIKey connectivity layer | First 14 characters of an InChIKey (2D skeleton); the structure identity used for ranking and deduplication. |
  | score                       | Value in `[0, 1]`; not a probability unless stated.                                                          |
  | taxon / rank                | OTT taxonomy, 15 ranks from `domain` to `variety`.                                                           |
  | Biota                       | Candidate reported across all domains of life (core metabolite).                                             |
  | component                   | Connected group of features in the spectral network.                                                         |

### Module map

- Inputs: `prepare_features_tables`, `import_spectra`, `read_mgf_opti`,
  `prepare_annotations_*` (GNPS, mzmine, mzTab, SIRIUS, spectra).
- Libraries: `prepare_libraries_sop_*`, `split_tables_sop`, `process_smiles`
  (Python), `prepare_libraries_spectra`, `prepare_libraries_rt`.
- MS1: `annotate_masses*`, `adduct_universe*`, `mass_evidence*`,
  `calculate_mass_of_m`, `parse_adduct`, `harmonize_adducts`.
- MS2: `annotate_spectra`, `calculate_entropy_and_similarity`,
  `calculate_similarity`, `src/gnps.c` via `R/c_wrappers.R`.
- Network: `create_edges_spectra`, `create_edges`, `create_components`.
- Taxonomy: `prepare_taxa`, `get_organism_taxonomy_ott`, `columns_utils`.
- Scoring: `weight_annotations` -> `weight_bio` -> `clean_bio` -> `weight_chemo`
  -> `clean_chemo` -> `rank_candidates`, `filter_high_evidence_only`,
  `summarize_results`.
- Export: `write_mztab*`, `export_output`.
- Orchestration: `inst/_targets.R`, `inst/targets/*.R`, `inst/scripts/*.R`,
  `R/run_tima.R`, Shiny app `inst/app*.R`.

### Baseline

Recorded before any edit, in the sandboxed environment (`LC_CTYPE = C`,
`UV_CACHE_DIR` redirected to `$TMPDIR`).

  | Check                    | Result                                                                   |
  | ----                     | ----                                                                     |
  | `air format . --check`   | pass                                                                     |
  | `jarl check .`           | pass                                                                     |
  | `ruff check inst/python` | pass                                                                     |
  | `lintr::lint_dir("R")`   | 0 lints                                                                  |
  | offline `test_local()`   | 158 files, 2505 tests, 7943 passing expectations, 30 skipped, 34 failing |

Final state (`HEAD`, run outside the sandbox so Python is available): 157 files,
2487 tests, 7960 passing expectations, 30 skipped, 0 failures, 0 errors.

Of the 34 baseline failures, 32 require Python (`reticulate` cannot reach the uv
cache inside the sandbox) and pass when run outside it. The remaining two
(`test-mztab_parser.R:181`, `test-read_mztab.R:758`) fail under `LC_CTYPE = C`
and are finding F-IO-01.

## 1. Coverage ledger

Every tracked file at `HEAD`. "partial" files were scanned for scientific logic
and contain none (I/O, paths, logging, app wiring); generated `man/` pages are
covered through their roxygen sources. Files deleted during the audit are listed
in section 7.

  | File                                                         | Reviewed  | Findings | Note                                                                                |
  | ----                                                         | ----      | ----     | ----                                                                                |
  | `.Rbuildignore`                                              | N/A       | 0        | build config                                                                        |
  | `.agentignore`                                               | N/A       | 0        | agent tooling (maintained)                                                          |
  | `.agents/architecture.md`                                    | N/A       | 0        | agent doc (maintained)                                                              |
  | `.agents/pitfalls.md`                                        | N/A       | 0        | agent doc (maintained)                                                              |
  | `.air.toml`                                                  | N/A       | 0        | empty formatter config                                                              |
  | `.claudeignore`                                              | N/A       | 0        | agent tooling (maintained)                                                          |
  | `.dockerignore`                                              | N/A       | 0        | build config                                                                        |
  | `.gitattributes`                                             | N/A       | 0        | git config                                                                          |
  | `.github/.gitignore`                                         | N/A       | 0        | git config                                                                          |
  | `.github/CODEOWNERS`                                         | y         | 0        |                                                                                     |
  | `.github/CODE_OF_CONDUCT.md`                                 | y         | 0        |                                                                                     |
  | `.github/CONTRIBUTING.md`                                    | y         | 0        |                                                                                     |
  | `.github/ISSUE_TEMPLATE/bug_report.md`                       | y         | 0        |                                                                                     |
  | `.github/ISSUE_TEMPLATE/feature_request.md`                  | y         | 0        |                                                                                     |
  | `.github/PULL_REQUEST_TEMPLATE/pull_request_template.md`     | y         | 0        |                                                                                     |
  | `.github/SECURITY.md`                                        | y         | 0        |                                                                                     |
  | `.github/SUPPORT.md`                                         | y         | 0        |                                                                                     |
  | `.github/dependabot.yml`                                     | y         | 0        |                                                                                     |
  | `.github/linters/.mega-linter.yml`                           | y         | 0        |                                                                                     |
  | `.github/renovate.json`                                      | y         | 0        |                                                                                     |
  | `.github/workflows/R-CMD-check.yaml`                         | y         | 0        |                                                                                     |
  | `.github/workflows/altdoc.yaml`                              | y         | 0        |                                                                                     |
  | `.github/workflows/archive-github-pages.yml`                 | y         | 0        |                                                                                     |
  | `.github/workflows/clear-cache.yml`                          | y         | 0        |                                                                                     |
  | `.github/workflows/docker.yml`                               | y         | 0        |                                                                                     |
  | `.github/workflows/external-use.yaml`                        | y         | 0        |                                                                                     |
  | `.github/workflows/format-check.yaml`                        | y         | 0        |                                                                                     |
  | `.github/workflows/mega-linter.yml`                          | y         | 0        |                                                                                     |
  | `.github/workflows/pr-commands.yaml`                         | y         | 0        |                                                                                     |
  | `.github/workflows/r-license-report.yml`                     | y         | 0        |                                                                                     |
  | `.github/workflows/remove-old-artifacts.yml`                 | y         | 0        |                                                                                     |
  | `.github/workflows/test-coverage.yaml`                       | y         | 0        |                                                                                     |
  | `.github/workflows/update-citation-cff.yaml`                 | y         | 0        |                                                                                     |
  | `.gitignore`                                                 | N/A       | 0        | git config                                                                          |
  | `.lintr`                                                     | N/A       | 0        | lint config                                                                         |
  | `AGENTS.md`                                                  | N/A       | 0        | agent doc (maintained)                                                              |
  | `CITATION.cff`                                               | y         | 0        |                                                                                     |
  | `DESCRIPTION`                                                | y         | 0        |                                                                                     |
  | `LICENSE.md`                                                 | N/A       | 0        | license text                                                                        |
  | `NAMESPACE`                                                  | y         | 0        |                                                                                     |
  | `NEWS.md`                                                    | y         | 3        |                                                                                     |
  | `R/add_xrefs_to_annotations.R`                               | y         | 1        |                                                                                     |
  | `R/adduct_universe.R`                                        | y         | 2        |                                                                                     |
  | `R/adduct_universe_config.R`                                 | y         | 0        |                                                                                     |
  | `R/adduct_universe_formula.R`                                | y         | 2        |                                                                                     |
  | `R/adduct_universe_matching.R`                               | y         | 0        |                                                                                     |
  | `R/adducts_utils.R`                                          | y         | 1        |                                                                                     |
  | `R/annotate_masses.R`                                        | y         | 1        |                                                                                     |
  | `R/annotate_masses_consistency.R`                            | y         | 1        |                                                                                     |
  | `R/annotate_masses_covariance.R`                             | y         | 0        |                                                                                     |
  | `R/annotate_masses_coverage.R`                               | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/annotate_masses_enforcement.R`                            | y         | 0        |                                                                                     |
  | `R/annotate_masses_features.R`                               | y         | 0        |                                                                                     |
  | `R/annotate_masses_hypothesis.R`                             | y         | 1        |                                                                                     |
  | `R/annotate_spectra.R`                                       | y         | 1        |                                                                                     |
  | `R/assert_utils.R`                                           | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/benchmark_metrics_utils.R`                                | y         | 1        |                                                                                     |
  | `R/benchmark_taxize_spectra.R`                               | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/c_wrappers.R`                                             | y         | 0        |                                                                                     |
  | `R/calculate_entropy_and_similarity.R`                       | y         | 0        |                                                                                     |
  | `R/calculate_mass_of_m.R`                                    | y         | 2        |                                                                                     |
  | `R/calculate_similarity.R`                                   | y         | 2        |                                                                                     |
  | `R/change_params_small.R`                                    | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/clean_bio.R`                                              | y         | 3        |                                                                                     |
  | `R/clean_chemo.R`                                            | y         | 2        |                                                                                     |
  | `R/clean_chemo_candidates.R`                                 | y         | 1        |                                                                                     |
  | `R/clean_chemo_preprocessing.R`                              | y         | 1        |                                                                                     |
  | `R/columns_utils.R`                                          | y         | 0        |                                                                                     |
  | `R/complement_metadata_structures.R`                         | y         | 2        |                                                                                     |
  | `R/constants.R`                                              | y         | 4        |                                                                                     |
  | `R/copy_backbone.R`                                          | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/create_components.R`                                      | y         | 2        |                                                                                     |
  | `R/create_dir.R`                                             | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/create_edges.R`                                           | y         | 1        |                                                                                     |
  | `R/create_edges_spectra.R`                                   | y         | 1        |                                                                                     |
  | `R/decorate_bio.R`                                           | y         | 1        |                                                                                     |
  | `R/decorate_chemo.R`                                         | y         | 0        |                                                                                     |
  | `R/decorate_masses.R`                                        | y         | 0        |                                                                                     |
  | `R/errors_utils.R`                                           | y         | 0        |                                                                                     |
  | `R/export_output.R`                                          | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/export_params.R`                                          | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/export_spectra_rds.R`                                     | y         | 0        |                                                                                     |
  | `R/extract_chemo_scores.R`                                   | y         | 0        |                                                                                     |
  | `R/extract_spectra.R`                                        | y         | 1        |                                                                                     |
  | `R/fake_ecmdb.R`                                             | y         | 0        |                                                                                     |
  | `R/fake_hmdb.R`                                              | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/fake_lotus.R`                                             | y         | 0        |                                                                                     |
  | `R/fake_pubchemlite.R`                                       | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/filter_annotations.R`                                     | y         | 0        |                                                                                     |
  | `R/filter_high_evidence_only.R`                              | y         | 2        |                                                                                     |
  | `R/get_compounds_xrefs.R`                                    | y         | 0        |                                                                                     |
  | `R/get_default_paths.R`                                      | y         | 0        |                                                                                     |
  | `R/get_example_files.R`                                      | y         | 0        |                                                                                     |
  | `R/get_example_sirius.R`                                     | y         | 0        |                                                                                     |
  | `R/get_file.R`                                               | y         | 0        |                                                                                     |
  | `R/get_gnps_tables.R`                                        | y         | 0        |                                                                                     |
  | `R/get_last_version_from_zenodo.R`                           | y         | 0        |                                                                                     |
  | `R/get_organism_taxonomy_ott.R`                              | y         | 2        |                                                                                     |
  | `R/get_params.R`                                             | y         | 2        |                                                                                     |
  | `R/get_path.R`                                               | y         | 0        |                                                                                     |
  | `R/get_spectra_ids.R`                                        | y         | 0        |                                                                                     |
  | `R/globals.R`                                                | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/go_to_cache.R`                                            | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/harmonize_adducts.R`                                      | y         | 1        |                                                                                     |
  | `R/harmonize_names_sirius.R`                                 | y         | 0        |                                                                                     |
  | `R/harmonize_spectra.R`                                      | y         | 0        |                                                                                     |
  | `R/import_spectra.R`                                         | y         | 1        |                                                                                     |
  | `R/install.R`                                                | y         | 0        |                                                                                     |
  | `R/load_yaml_files.R`                                        | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/logs_utils.R`                                             | y         | 1        |                                                                                     |
  | `R/mass_evidence.R`                                          | y         | 0        |                                                                                     |
  | `R/mass_evidence_hypothesis.R`                               | y         | 1        |                                                                                     |
  | `R/mass_evidence_utils.R`                                    | y         | 2        |                                                                                     |
  | `R/move_file_safely.R`                                       | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/mztab_app_utils.R`                                        | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/mztab_parser.R`                                           | y         | 1        |                                                                                     |
  | `R/mztab_schema_utils.R`                                     | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/mztab_validate.R`                                         | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/parse_adduct.R`                                           | y         | 4        |                                                                                     |
  | `R/parse_cli_params.R`                                       | y         | 1        |                                                                                     |
  | `R/parse_yaml_params.R`                                      | y         | 0        |                                                                                     |
  | `R/pkg_system_file.R`                                        | y         | 0        |                                                                                     |
  | `R/pre_harmonize_names_sirius.R`                             | y         | 0        |                                                                                     |
  | `R/predicates_utils.R`                                       | y         | 2        |                                                                                     |
  | `R/prepare_annotations_gnps.R`                               | y         | 2        |                                                                                     |
  | `R/prepare_annotations_mzmine.R`                             | y         | 0        |                                                                                     |
  | `R/prepare_annotations_mztab.R`                              | y         | 2        |                                                                                     |
  | `R/prepare_annotations_sirius.R`                             | y         | 1        |                                                                                     |
  | `R/prepare_annotations_sirius_utils.R`                       | y         | 1        |                                                                                     |
  | `R/prepare_annotations_spectra.R`                            | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/prepare_features_components.R`                            | y         | 0        |                                                                                     |
  | `R/prepare_features_edges.R`                                 | y         | 0        |                                                                                     |
  | `R/prepare_features_tables.R`                                | y         | 1        |                                                                                     |
  | `R/prepare_libraries_rt.R`                                   | y         | 0        |                                                                                     |
  | `R/prepare_libraries_sop_bigg.R`                             | y         | 1        |                                                                                     |
  | `R/prepare_libraries_sop_closed.R`                           | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/prepare_libraries_sop_ecmdb.R`                            | y         | 1        |                                                                                     |
  | `R/prepare_libraries_sop_hmdb.R`                             | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/prepare_libraries_sop_hmdb_like.R`                        | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/prepare_libraries_sop_lotus.R`                            | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/prepare_libraries_sop_merged.R`                           | y         | 0        |                                                                                     |
  | `R/prepare_libraries_sop_merged_utils.R`                     | y         | 1        |                                                                                     |
  | `R/prepare_libraries_sop_pubchemlite.R`                      | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/prepare_libraries_spectra.R`                              | y         | 0        |                                                                                     |
  | `R/prepare_params.R`                                         | y         | 1        |                                                                                     |
  | `R/prepare_taxa.R`                                           | y         | 1        |                                                                                     |
  | `R/process_smiles.R`                                         | y         | 0        |                                                                                     |
  | `R/rank_candidates.R`                                        | y         | 1        |                                                                                     |
  | `R/read_from_sirius_zip.R`                                   | y         | 1        |                                                                                     |
  | `R/read_mgf_opti.R`                                          | y         | 1        |                                                                                     |
  | `R/read_mztab.R`                                             | y         | 1        |                                                                                     |
  | `R/replace_id.R`                                             | y         | 0        |                                                                                     |
  | `R/retry_utils.R`                                            | y         | 0        |                                                                                     |
  | `R/round_reals.R`                                            | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/rts_utils.R`                                              | y         | 1        |                                                                                     |
  | `R/run_app.R`                                                | y         | 0        |                                                                                     |
  | `R/run_tima.R`                                               | y         | 1        |                                                                                     |
  | `R/safe_fread.R`                                             | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/sanitize_data.R`                                          | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/sanitize_data_utils.R`                                    | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/sanitize_spectra.R`                                       | y         | 2        |                                                                                     |
  | `R/sanitize_spectrum_matrix.R`                               | y         | 0        |                                                                                     |
  | `R/score_combination.R`                                      | y         | 0        |                                                                                     |
  | `R/select_annotations_columns.R`                             | y         | 1        |                                                                                     |
  | `R/select_sirius_columns.R`                                  | y         | 1        |                                                                                     |
  | `R/select_sop_columns.R`                                     | y         | 0        |                                                                                     |
  | `R/split_tables_sop.R`                                       | y         | 0        |                                                                                     |
  | `R/string_utils.R`                                           | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/summarize_results.R`                                      | y         | 0        |                                                                                     |
  | `R/tima-package.R`                                           | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/transform_score_sirius_csi.R`                             | y         | 0        |                                                                                     |
  | `R/validate_inputs.R`                                        | y         | 0        |                                                                                     |
  | `R/validations_params.R`                                     | y         | 0        |                                                                                     |
  | `R/validations_utils.R`                                      | y         | 0        |                                                                                     |
  | `R/weight_annotations.R`                                     | y         | 1        |                                                                                     |
  | `R/weight_annotations_utils.R`                               | y         | 0        |                                                                                     |
  | `R/weight_bio.R`                                             | y         | 4        |                                                                                     |
  | `R/weight_chemo.R`                                           | y         | 0        |                                                                                     |
  | `R/weights_utils.R`                                          | y         | 1        |                                                                                     |
  | `R/write_mztab.R`                                            | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/write_mztab_comments.R`                                   | partial   | 0        | scanned; no scientific logic                                                        |
  | `R/write_mztab_merge.R`                                      | y         | 1        |                                                                                     |
  | `R/write_mztab_metadata.R`                                   | y         | 1        |                                                                                     |
  | `R/write_mztab_tables.R`                                     | partial   | 0        | scanned; no scientific logic                                                        |
  | `README.md`                                                  | y         | 0        |                                                                                     |
  | `README.qmd`                                                 | y         | 0        |                                                                                     |
  | `TESTING.md`                                                 | y         | 0        |                                                                                     |
  | `altdoc/quarto_website.yml`                                  | y         | 0        |                                                                                     |
  | `codecov.yml`                                                | y         | 0        |                                                                                     |
  | `codemeta.json`                                              | N/A       | 0        | generated metadata                                                                  |
  | `cran-comments.md`                                           | y         | 0        |                                                                                     |
  | `grateful-refs.bib`                                          | N/A       | 0        | generated bibliography                                                              |
  | `inst/.gitignore`                                            | N/A       | 0        | git config                                                                          |
  | `inst/CITATION`                                              | y         | 1        |                                                                                     |
  | `inst/Dockerfile`                                            | y         | 0        |                                                                                     |
  | `inst/WORDLIST`                                              | N/A       | 0        | spelling list                                                                       |
  | `inst/_targets.R`                                            | y         | 0        |                                                                                     |
  | `inst/app.R`                                                 | partial   | 0        | scanned; no scientific logic                                                        |
  | `inst/app_server.R`                                          | partial   | 0        | scanned; no scientific logic                                                        |
  | `inst/app_ui.R`                                              | y         | 1        |                                                                                     |
  | `inst/biotools.json`                                         | y         | 0        |                                                                                     |
  | `inst/contracts/mzTab_m_openapi.yml`                         | y         | 0        |                                                                                     |
  | `inst/contracts/mztab_terms.yml`                             | y         | 0        |                                                                                     |
  | `inst/params/.gitignore`                                     | N/A       | 0        | git config                                                                          |
  | `inst/params/default/annotate_masses.yaml`                   | y         | 1        |                                                                                     |
  | `inst/params/default/annotate_spectra.yaml`                  | y         | 0        |                                                                                     |
  | `inst/params/default/create_components.yaml`                 | y         | 0        |                                                                                     |
  | `inst/params/default/create_edges_spectra.yaml`              | y         | 0        |                                                                                     |
  | `inst/params/default/filter_annotations.yaml`                | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_annotations_gnps.yaml`          | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_annotations_mzmine.yaml`        | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_annotations_mztab.yaml`         | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_annotations_sirius.yaml`        | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_annotations_spectra.yaml`       | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_features_components.yaml`       | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_features_edges.yaml`            | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_features_tables.yaml`           | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_libraries_rt.yaml`              | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_libraries_sop_bigg.yaml`        | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_libraries_sop_closed.yaml`      | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_libraries_sop_ecmdb.yaml`       | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_libraries_sop_hmdb.yaml`        | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_libraries_sop_lotus.yaml`       | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_libraries_sop_merged.yaml`      | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_libraries_sop_pubchemlite.yaml` | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_libraries_spectra.yaml`         | y         | 0        |                                                                                     |
  | `inst/params/default/prepare_taxa.yaml`                      | y         | 0        |                                                                                     |
  | `inst/params/default/weight_annotations.yaml`                | y         | 1        |                                                                                     |
  | `inst/params/default/write_mztab.yaml`                       | y         | 0        |                                                                                     |
  | `inst/params/prepare_params.yaml`                            | y         | 0        |                                                                                     |
  | `inst/params/prepare_params_advanced.yaml`                   | y         | 4        |                                                                                     |
  | `inst/paths.yaml`                                            | y         | 0        |                                                                                     |
  | `inst/python/README_gnps_portable.md`                        | y         | 0        |                                                                                     |
  | `inst/python/gnps_portable_demo.py`                          | y         | 0        |                                                                                     |
  | `inst/python/process_smiles.py`                              | partial   | 0        | scanned; no scientific logic                                                        |
  | `inst/scripts/annotate_masses.R`                             | y         | 0        |                                                                                     |
  | `inst/scripts/annotate_spectra.R`                            | y         | 0        |                                                                                     |
  | `inst/scripts/create_components.R`                           | y         | 0        |                                                                                     |
  | `inst/scripts/create_edges_spectra.R`                        | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/annotate_masses.txt`                    | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/annotate_spectra.txt`                   | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/create_components.txt`                  | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/create_edges_spectra.txt`               | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/filter_annotations.txt`                 | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_annotations_gnps.txt`           | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_annotations_mzmine.txt`         | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_annotations_sirius.txt`         | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_annotations_spectra.txt`        | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_features_components.txt`        | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_features_edges.txt`             | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_features_tables.txt`            | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_libraries_rt.txt`               | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_libraries_sop_bigg.txt`         | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_libraries_sop_closed.txt`       | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_libraries_sop_ecmdb.txt`        | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_libraries_sop_hmdb.txt`         | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_libraries_sop_lotus.txt`        | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_libraries_sop_merged.txt`       | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_libraries_spectra.txt`          | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_params.txt`                     | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/prepare_taxa.txt`                       | y         | 0        |                                                                                     |
  | `inst/scripts/docopt/weight_annotations.txt`                 | y         | 0        |                                                                                     |
  | `inst/scripts/filter_annotations.R`                          | y         | 0        |                                                                                     |
  | `inst/scripts/get_benchmark.R`                               | y         | 1        |                                                                                     |
  | `inst/scripts/get_ecmdb.R`                                   | y         | 0        |                                                                                     |
  | `inst/scripts/get_example_features.R`                        | y         | 0        |                                                                                     |
  | `inst/scripts/get_example_metadata.R`                        | y         | 0        |                                                                                     |
  | `inst/scripts/get_example_sirius.R`                          | y         | 0        |                                                                                     |
  | `inst/scripts/get_example_spectra.R`                         | y         | 0        |                                                                                     |
  | `inst/scripts/get_gnps_tables.R`                             | y         | 0        |                                                                                     |
  | `inst/scripts/get_hmdb.R`                                    | y         | 0        |                                                                                     |
  | `inst/scripts/get_isdb_hmdb.R`                               | y         | 0        |                                                                                     |
  | `inst/scripts/get_isdb_wikidata.R`                           | y         | 0        |                                                                                     |
  | `inst/scripts/get_lotus.R`                                   | y         | 0        |                                                                                     |
  | `inst/scripts/get_massbank_spectra.R`                        | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_annotations_gnps.R`                    | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_annotations_mzmine.R`                  | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_annotations_sirius.R`                  | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_annotations_spectra.R`                 | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_features_components.R`                 | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_features_edges.R`                      | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_features_tables.R`                     | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_libraries_rt.R`                        | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_libraries_sop_bigg.R`                  | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_libraries_sop_closed.R`                | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_libraries_sop_ecmdb.R`                 | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_libraries_sop_hmdb.R`                  | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_libraries_sop_lotus.R`                 | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_libraries_sop_merged.R`                | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_libraries_spectra.R`                   | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_params.R`                              | y         | 0        |                                                                                     |
  | `inst/scripts/prepare_taxa.R`                                | y         | 0        |                                                                                     |
  | `inst/scripts/run_tima.R`                                    | y         | 0        |                                                                                     |
  | `inst/scripts/weight_annotations.R`                          | y         | 0        |                                                                                     |
  | `inst/targets/00_targets_setup.R`                            | y         | 0        |                                                                                     |
  | `inst/targets/01_targets_architecture.R`                     | y         | 0        |                                                                                     |
  | `inst/targets/02_targets_parameters.R`                       | y         | 0        |                                                                                     |
  | `inst/targets/10_targets_inputs.R`                           | y         | 0        |                                                                                     |
  | `inst/targets/11_targets_libraries.R`                        | y         | 0        |                                                                                     |
  | `inst/targets/12_targets_xrefs.R`                            | y         | 0        |                                                                                     |
  | `inst/targets/13_targets_annotations.R`                      | y         | 1        |                                                                                     |
  | `inst/targets/14_targets_features.R`                         | y         | 0        |                                                                                     |
  | `inst/targets/15_targets_taxa.R`                             | y         | 0        |                                                                                     |
  | `inst/targets/16_targets_filtering.R`                        | y         | 0        |                                                                                     |
  | `inst/targets/17_targets_weighting.R`                        | y         | 0        |                                                                                     |
  | `inst/targets/20_targets_export_mztab.R`                     | y         | 0        |                                                                                     |
  | `inst/targets/30_targets_benchmark.R`                        | y         | 0        |                                                                                     |
  | `inst/tests/ (5 files)`                                      | y (group) | 0        | shinytest2 app tests and snapshot; snapshot value for wei_bio_16 corrected          |
  | `man/ (516 files)`                                           | y (group) | 0        | Generated by roxygen2 from R/ (reviewed via R/ sources; regenerated)                |
  | `prek.toml`                                                  | y         | 0        |                                                                                     |
  | `src/.gitignore`                                             | N/A       | 0        | git config                                                                          |
  | `src/gnps.c`                                                 | y         | 2        |                                                                                     |
  | `src/gnps_portable.h`                                        | y         | 0        |                                                                                     |
  | `src/init.c`                                                 | y         | 0        |                                                                                     |
  | `src/tima.h`                                                 | y         | 0        |                                                                                     |
  | `tests/spelling.R`                                           | y         | 0        |                                                                                     |
  | `tests/testthat.R`                                           | y         | 0        |                                                                                     |
  | `tests/testthat/fixtures/ (74 files)`                        | y (group) | 0        | Test data; 14 unreferenced files removed (see slop table), rest referenced by tests |
  | `tests/testthat/helper-benchmark_taxize_spectra.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/helper-fixtures.R`                           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/helper-home.R`                               | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/helper-network.R`                            | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/helper-timing.R`                             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/setup.R`                                     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/teardown.R`                                  | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-add_xrefs_to_annotations.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-adduct_universe.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-adduct_universe_matching.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-adducts_utils.R`                        | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_adducts_sodium_tfa.R`   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_baseline_losses.R`      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_co2na.R`                | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_consistency.R`          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_covariance.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_coverage.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_enforcement.R`          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_features.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_hypothesis.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_network_single_state.R` | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_masses_universe_matching.R`    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-annotate_spectra.R`                     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-assert_utils.R`                         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-benchmark_metrics_utils.R`              | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-benchmark_taxize_spectra.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-c_wrappers.R`                           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-calculate_entropy_and_similarity.R`     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-calculate_mass_of_m.R`                  | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-calculate_similarity.R`                 | y         | 1        |                                                                                     |
  | `tests/testthat/test-change_params_small.R`                  | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-clean_bio.R`                            | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-clean_chemo.R`                          | y         | 1        |                                                                                     |
  | `tests/testthat/test-clean_chemo_candidates.R`               | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-clean_chemo_preprocessing.R`            | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-clean_collapse.R`                       | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-clique_based_m_consistency.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-columns_utils.R`                        | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-complement_metadata_structures.R`       | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-constants.R`                            | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-copy_backbone.R`                        | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-create_components.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-create_dir.R`                           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-create_dir_helpers.R`                   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-create_edges.R`                         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-create_edges_spectra.R`                 | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-decorate_bio.R`                         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-decorate_chemo.R`                       | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-decorate_masses.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-error_messages.R`                       | y         | 1        |                                                                                     |
  | `tests/testthat/test-errors_utils.R`                         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-evidence_count_semantics.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-export_output.R`                        | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-export_params.R`                        | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-export_spectra_rds.R`                   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-extract_chemo_scores.R`                 | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-extract_spectra.R`                      | y         | 1        |                                                                                     |
  | `tests/testthat/test-fake_ecmdb.R`                           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-fake_hmdb.R`                            | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-fake_lotus.R`                           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-filter_annotations.R`                   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-filter_high_evidence_only.R`            | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-get_compounds_xrefs.R`                  | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-get_default_paths.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-get_example_files.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-get_example_sirius.R`                   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-get_file.R`                             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-get_gnps_tables.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-get_last_version_from_zenodo.R`         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-get_organism_taxonomy_ott.R`            | y         | 1        |                                                                                     |
  | `tests/testthat/test-get_params.R`                           | y         | 1        |                                                                                     |
  | `tests/testthat/test-get_path.R`                             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-get_spectra_ids.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-gnps_c_reference.R`                     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-go_to_cache.R`                          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-harmonize_adducts.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-harmonize_names_sirius.R`               | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-harmonize_spectra.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-helper_fixtures_extended.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-import_spectra.R`                       | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-install.R`                              | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-load_yaml_files.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-logs_utils.R`                           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-mass_evidence.R`                        | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-mass_evidence_utils.R`                  | y         | 1        |                                                                                     |
  | `tests/testthat/test-mass_pair_edges.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-move_file_safely.R`                     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-ms1_only_mgf.R`                         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-multimer_compositions.R`                | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-mztab_app_utils.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-mztab_parser.R`                         | y         | 1        |                                                                                     |
  | `tests/testthat/test-mztab_schema_utils.R`                   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-mztab_validate.R`                       | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-parse_adduct.R`                         | y         | 1        |                                                                                     |
  | `tests/testthat/test-parse_cli_params.R`                     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-parse_hmdb_like_sdf_lines.R`            | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-parse_yaml_params.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-pkg_system_file.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-pre_harmonize_names_sirius.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-predicates_utils.R`                     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_annotations_gnps.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_annotations_mzmine.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_annotations_mztab.R`            | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_annotations_sirius.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_annotations_sirius_utils.R`     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_annotations_spectra.R`          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_features_components.R`          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_features_edges.R`               | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_features_tables.R`              | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_rt.R`                 | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_sop_bigg.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_sop_closed.R`         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_sop_ecmdb.R`          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_sop_hmdb.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_sop_hmdb_like.R`      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_sop_lotus.R`          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_sop_merged.R`         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_sop_merged_utils.R`   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_sop_pubchemlite.R`    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_libraries_spectra.R`            | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_params.R`                       | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-prepare_taxa.R`                         | y         | 1        |                                                                                     |
  | `tests/testthat/test-process_smiles.R`                       | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-rank_candidates.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-read_from_sirius_zip.R`                 | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-read_mgf_opti.R`                        | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-read_mztab.R`                           | y         | 1        |                                                                                     |
  | `tests/testthat/test-replace_id.R`                           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-repo_integrity.R`                       | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-retry_utils.R`                          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-round_reals.R`                          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-rts_utils.R`                            | y         | 1        |                                                                                     |
  | `tests/testthat/test-run_app.R`                              | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-run_tima.R`                             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-safe_fread.R`                           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-sanitize_data.R`                        | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-sanitize_data_utils.R`                  | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-sanitize_spectra.R`                     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-sanitize_spectrum_matrix.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-score_combination.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-select_annotations_columns.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-select_sirius_columns.R`                | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-select_sirius_columns_structures.R`     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-select_sop_columns.R`                   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-split_tables_sop.R`                     | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-string_utils.R`                         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-summarize_results.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-tima-package.R`                         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-tima_full_deprecated.R`                 | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-transform_score_sirius_csi.R`           | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-validate_inputs.R`                      | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-validations_params.R`                   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-validations_utils.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-weight_annotations.R`                   | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-weight_annotations_utils.R`             | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-weight_bio.R`                           | y         | 1        |                                                                                     |
  | `tests/testthat/test-weight_chemo.R`                         | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-weights_utils.R`                        | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-write_mztab.R`                          | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-write_mztab_comments.R`                 | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-write_mztab_merge.R`                    | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-write_mztab_metadata.R`                 | y         | 0        | scanned with its module                                                             |
  | `tests/testthat/test-write_mztab_tables.R`                   | y         | 0        | scanned with its module                                                             |
  | `vignettes/.gitignore`                                       | N/A       | 0        | git config                                                                          |
  | `vignettes/articles/0-validating.qmd`                        | y         | 0        |                                                                                     |
  | `vignettes/articles/I-gathering.qmd`                         | y         | 1        |                                                                                     |
  | `vignettes/articles/II-preparing.qmd`                        | y         | 1        |                                                                                     |
  | `vignettes/articles/III-processing.qmd`                      | y         | 3        |                                                                                     |
  | `vignettes/articles/IV-benchmarking.qmd`                     | y         | 1        |                                                                                     |
  | `vignettes/articles/benchmark_ (6 files)`                    | y (group) | 0        | Benchmark figures (binary); no generating script in repo (OQ-19)                    |
  | `vignettes/articles/figures/ (3 files)`                      | y (group) | 0        | Screenshots (binary), N/A                                                           |
  | `vignettes/tima.qmd`                                         | y         | 0        |                                                                                     |

## 2. Findings

Severity: CRITICAL = wrong results; MAJOR = wrong in edge cases or misleading;
MINOR = naming or docs. Evidence is the regression test added in the fix commit
(red before, green after) or the stated calculation.

### 2.1 Fixed

  | ID        | Sev.     | Cat.     | Location                                                      | Description                                                                                                                                                                             | Evidence                                                                            | Commit     |
  | ----      | ----     | ----     | ----                                                          | ----                                                                                                                                                                                    | ----                                                                                | ----       |
  | F-RT-01   | CRITICAL | impl     | `R/rts_utils.R`                                               | `unit = "auto"` read minutes as seconds when min > 2, q95 > 45 or max > 180; roxygen stated > 120 / q95 > 180                                                                           | `c(2.5, 5.1, 12.3, 18.7)` -> `0.042 0.085 0.205 0.312`; `test-rts_utils.R`          | `c8934ac5` |
  | F-STR-01  | CRITICAL | semantic | `R/complement_metadata_structures.R`                          | candidate SMILES / no-stereo InChIKey replaced by the first library row with the same connectivity layer; protonation, formula, mass, name and classes then came from another structure | amine -> quaternary cation `C5H14NO+`; `test-complement_metadata_structures.R`      | `6231ea96` |
  | F-IO-01   | MAJOR    | impl     | `R/mztab_parser.R`, `R/read_mztab.R`, `R/write_mztab_merge.R` | BOM stripping used `"﻿"` patterns, which fail under `LC_CTYPE = C`; `mzTab-version` line dropped                                                                                         | baseline failures `test-mztab_parser.R:181`, `test-read_mztab.R:758`                | `693c92cf` |
  | F-BIO-01  | MAJOR    | math     | `R/decorate_bio.R`, `R/weight_bio.R`, `inst/app_ui.R`         | Biota score bounded at 1.007277, unvalidated in `weight_bio()`, app default 1.007276; `score_final` > 1                                                                                 | weights 0.2/0.4/0.4: `score_final` 1.0029; `test-weight_bio.R`                      | `97dc6017` |
  | F-CLI-01  | MAJOR    | impl     | `R/parse_cli_params.R`                                        | `--wei-bio-16` wrote `weights$biological$Biota`; readers use `biota`                                                                                                                    | `test-parse_cli_params.R`                                                           | `97dc6017` |
  | F-PAR-01  | MAJOR    | impl     | `R/get_params.R`                                              | steps with a default YAML but no docopt aborted (`write_mztab`, `prepare_annotations_mztab`, `prepare_libraries_sop_pubchemlite`)                                                       | `test-get_params.R`                                                                 | `0c592a36` |
  | F-ADD-01  | MAJOR    | math     | `R/adduct_universe.R`                                         | legacy adduct charge sign read from the raw string, default "+"                                                                                                                         | `[M-2H]-2`: adduct_mass -2.016747 vs -2.014553; `test-adduct_universe.R`            | `47b29137` |
  | F-EVI-01  | MAJOR    | math     | `R/mass_evidence_hypothesis.R`                                | `tolerance_dalton = NULL` made the ppm gate `logical(0)`, so 1600-2000 ppm matches became "supported"                                                                                   | `test-mass_evidence.R`                                                              | `21b62c82` |
  | F-ADD-02  | MAJOR    | math     | `R/parse_adduct.R`                                            | negative nominal isotope shift flipped to positive                                                                                                                                      | `[M-1+H]+` read as M+1; `test-parse_adduct.R`                                       | `f47aec34` |
  | F-ADD-03  | MAJOR    | impl     | `R/harmonize_adducts.R`                                       | whitespace removed before comment removal; commented adducts became unparseable and dropped                                                                                             | `"[M-H]- (deprot)"`; `test-harmonize_adducts.R`                                     | `f47aec34` |
  | F-ADD-04  | MAJOR    | impl     | `R/parse_adduct.R`                                            | `+13C2` parsed as 13 x C2; `[M+10H]10+` rejected                                                                                                                                        | los_add_clu 313.0078 vs 27.0145; `test-parse_adduct.R`                              | `e73c793f` |
  | F-SPC-01  | MAJOR    | impl     | `R/extract_spectra.R`                                         | `spectrum_id` coerced to integer; accessions became NA, then row positions                                                                                                              | `"CCMSLIB00000001"` -> NA; `test-extract_spectra.R`                                 | `e3e6d642` |
  | F-MGF-01  | MAJOR    | impl     | `R/read_mgf_opti.R`                                           | BEGIN/END IONS paired by index; one missing END merged blocks                                                                                                                           | `test-read_mgf_opti.R`                                                              | `4fe00ad6` |
  | F-SPC-02  | MAJOR    | semantic | `R/import_spectra.R`                                          | polarity filter dropped spectra with no CHARGE line and abs(z) >= 4, at debug level                                                                                                     | MGF without CHARGE: 0 spectra; `test-import_spectra.R`                              | `9f5169f3` |
  | F-NET-01  | MAJOR    | impl     | `R/create_edges_spectra.R`, `R/create_components.R`           | Leiden unseeded in the pipeline; partitions and pruned edges varied per run                                                                                                             | 9, 8, 9, 10 communities on one graph; `test-create_components.R`                    | `93e03f45` |
  | F-SIM-01  | MAJOR    | impl     | `R/calculate_similarity.R`                                    | entropy similarity returned no match count; default `matched_peaks = 1` removed every entropy edge                                                                                      | `test-create_edges.R`                                                               | `135ef722` |
  | F-BIO-02  | MAJOR    | impl     | `R/clean_bio.R`                                               | edges with similarity <= 0 got weight 1                                                                                                                                                 | `test-clean_bio.R`                                                                  | `152a5405` |
  | F-CRT-01  | MAJOR    | semantic | `R/clean_chemo_candidates.R`, `R/constants.R`                 | co-elution window 0.15 min (high-evidence RT constant) vs documented 0.05 min                                                                                                           | peaks 0.1 min apart kept the same rank-1 structure; `test-clean_chemo_candidates.R` | `3a011242` |
  | F-SOP-01  | MAJOR    | semantic | `R/prepare_libraries_sop_merged_utils.R`                      | taxonomic filter value used as unanchored regex                                                                                                                                         | "Homo" kept "Homonota"; `test-prepare_libraries_sop_merged_utils.R`                 | `415008e8` |
  | F-TAX-01  | MAJOR    | impl     | `R/prepare_taxa.R`                                            | `.mzxML` typo and hard-coded `filename` column                                                                                                                                          | `.mzXML` samples "ND"; custom column aborted; `test-prepare_taxa.R`                 | `c4a868a8` |
  | F-OTT-01  | MAJOR    | semantic | `R/get_organism_taxonomy_ott.R`                               | hybrid marker stripped from the returned name; callers join on the input name                                                                                                           | "Mentha x piperita" genus "ND"; `test-get_organism_taxonomy_ott.R`                  | `5fbaac59` |
  | F-GNPS-01 | MAJOR    | semantic | `R/prepare_annotations_gnps.R`                                | `MassDiff` (adduct-sized, unsigned) renamed onto `candidate_structure_error_mz`; ppm-derived error discarded                                                                            | 1.007 instead of 0.001 Da; `test-prepare_annotations_gnps.R`                        | `a2bf8d10` |
  | F-MZT-01  | MAJOR    | units    | `R/prepare_annotations_mztab.R`                               | exact mass fell back to ion m/z; any `database_identifier` used as InChIKey layer                                                                                                       | `test-prepare_annotations_mztab.R`                                                  | `730beb57` |
  | F-ADD-05  | MINOR    | impl     | `R/adduct_universe.R`                                         | configured cluster/loss formulas with unsupported elements dropped silently                                                                                                             | `test-adduct_universe.R`                                                            | `870f78f8` |
  | F-MASS-01 | MINOR    | docs     | `R/calculate_mass_of_m.R`                                     | documented NA for negative masses but returned them; roxygen formula applied iso shift inside the abs(z) product                                                                        | `calculate_mass_of_m(10, "[M+K]+")` = -28.96; `test-calculate_mass_of_m.R`          | `4932d387` |
  | F-GNPS-02 | MINOR    | semantic | `R/prepare_annotations_gnps.R`                                | GNPS `subclass` mapped to ClassyFire direct parent                                                                                                                                      | code                                                                                | `a2bf8d10` |
  | F-PAR-02  | MINOR    | impl     | `R/prepare_features_tables.R`                                 | default read `$canidates$samples` (always NULL)                                                                                                                                         | `test-prepare_features_tables.R`                                                    | `8a46db53` |
  | F-NET-02  | MINOR    | docs     | `R/create_components.R`                                       | `resolution` documented as "higher -> more communities"; grid search picks by modularity at 1                                                                                           | code                                                                                | `93e03f45` |
  | F-DOC-01  | MINOR    | docs     | YAML params                                                   | 13 cluster/loss mass comments wrong (TFA 78.014 vs 113.993; acyl-hexoses +15.995)                                                                                                       | `calculate_formula_mass()`                                                          | `97e2157a` |
  | F-DOC-02  | MINOR    | docs     | `inst/CITATION`                                               | PMID 1708947                                                                                                                                                                            | Europe PMC: doi 10.3389/fpls.2019.01329 -> 31708947                                 | `97e2157a` |
  | F-DOC-03  | MAJOR    | docs     | `NEWS.md`, III-processing vignette                            | coverage-gated HE filter, Zodiac, fusion modes, shrinkage, RT/m/z penalty described as active; never passed by `weight_annotations()`                                                   | `git grep`                                                                          | `97e2157a` |
  | F-DOC-04  | MINOR    | docs     | `NEWS.md`                                                     | lists `C2F3O` (in no default), omits C4F8/C5F10/C6F12                                                                                                                                   | `git grep C2F3O`                                                                    | `97e2157a` |
  | F-DOC-05  | MINOR    | docs     | `R/filter_high_evidence_only.R`, `R/clean_chemo.R`, YAML      | `error_rt_max` documented 0.05 (is 0.15); `best_percentile` documented "0.9 = top 10%" (is 0, a fraction of max)                                                                        | code                                                                                | `97e2157a` |
  | F-CON-01  | MINOR    | math     | `R/constants.R` and others                                    | aliases `ELECTRON_MASS_DA`, `EVIDENCE_ISOTOPE_SHIFT_DA` (via `get0` fallback); 13C shift AME2003; electron mass CODATA 2018; doc claimed shift ~ neutron-proton difference              | AME2020, CODATA 2022 (NIST)                                                         | `f37b7a4d` |

### 2.2 Not fixed (logged as open questions in section 5)

  | ID                             | Sev.  | Cat.     | Location                                                                         | Description                                                                                                   |
  | ----                           | ----  | ----     | ----                                                                             | ----                                                                                                          |
  | N-01 (resolved: partly, F2-01) | MAJOR | semantic | `R/clean_chemo.R` `.slice_top_n_by_feature`                                      | ties at `candidates_final` cut by row order (OQ-01)                                                           |
  | N-02 (resolved: F2-03)         | MAJOR | semantic | `R/weight_bio.R`                                                                 | Biota score applied when the sample has no taxonomy; ties a variety match (OQ-02)                             |
  | N-03                           | MAJOR | math     | `src/gnps.c`, `R/calculate_similarity.R`, `R/calculate_entropy_and_similarity.R` | three MS2 tolerance rules: C `tol + ppm`, R `max(tol, ppm)`, msentropy ppm only when ppm > 0 (OQ-03)          |
  | N-04 (resolved: F2-06)         | MAJOR | impl     | `R/create_components.R`                                                          | resolution grid always selects by modularity at resolution 1 (OQ-04)                                          |
  | N-05                           | MAJOR | semantic | `R/weight_bio.R`, `R/select_sirius_columns.R`                                    | SIRIUS confidence and sigmoid(CSI) on one scale per feature; v6 maps `ConfidenceScoreApproximate` (OQ-05)     |
  | N-06                           | MAJOR | semantic | `R/weights_utils.R`                                                              | default `"mean"` fusion ranks library+SIRIUS agreement below library-only (OQ-06)                             |
  | N-07                           | MAJOR | math     | `R/clean_bio.R`                                                                  | consensus class = consistency x the feature's own best bio score (double counting) (OQ-07)                    |
  | N-08                           | MAJOR | semantic | `R/filter_high_evidence_only.R`                                                  | thresholds OR-ed; biological score alone qualifies (OQ-08)                                                    |
  | N-09                           | MAJOR | math     | `R/parse_adduct.R`                                                               | adduct without charge sign assumed positive (OQ-09)                                                           |
  | N-10                           | MAJOR | units    | `R/annotate_masses*.R`                                                           | `tolerance_dalton` applied to M in some stages, to m/z in others (OQ-10)                                      |
  | N-11 (resolved: docs, F2-06)   | MAJOR | math     | `src/gnps.c`                                                                     | direct matching is closest-match (as MsCoreUtils), not the optimal assignment the header claims (OQ-11)       |
  | N-12 (resolved: F2-05)         | MAJOR | impl     | `R/select_annotations_columns.R`                                                 | formula/mass/xlogp set to NA when SMILES missing or rejected, while identifiers are coalesced (OQ-12)         |
  | N-13                           | MAJOR | semantic | `R/prepare_annotations_sirius*.R`, `R/read_from_sirius_zip.R`                    | formula key dropped batch-wide; summary + main table duplicates; zip file precedence (OQ-13)                  |
  | N-14                           | MAJOR | semantic | `R/add_xrefs_to_annotations.R`, `R/get_compounds_xrefs.R`                        | xrefs keyed on connectivity layer merge stereoisomers (OQ-14)                                                 |
  | N-15 (resolved: F2-08)         | MAJOR | semantic | `R/prepare_libraries_sop_ecmdb.R`, `R/prepare_libraries_sop_bigg.R`              | hard-coded taxonomy templates incomplete (OQ-15)                                                              |
  | N-16 (resolved: F2-02)         | MAJOR | impl     | `R/prepare_params.R`, `inst/targets/13_targets_annotations.R`                    | `ms.tolerances.correlation.p_value` never propagated; several advanced-YAML keys and CLI flags unused (OQ-17) |
  | N-17                           | MAJOR | semantic | `R/mass_evidence_utils.R`, `R/adduct_universe.R`                                 | legacy universe has empty carriers/losses, so tiering marks exotic or loss adducts as core (OQ-18)            |
  | N-18                           | MAJOR | test     | `R/benchmark_metrics_utils.R`, IV-benchmarking vignette                          | recall ignores truth without predictions; figures and counts have no generating script (OQ-19)                |

### 2.3 Fixed in the second pass

  | ID    | Sev.  | Cat.     | Location                                                                        | Description                                                                                                                                                | Evidence                                                                                    | Commit     |
  | ----  | ----  | ----     | ----                                                                            | ----                                                                                                                                                       | ----                                                                                        | ----       |
  | F2-01 | MAJOR | impl     | `R/clean_chemo.R`                                                               | candidates tied across the `candidates_final` cut were chosen by input row order                                                                           | `test-clean_chemo.R` (row permutations)                                                     | `bab21ef5` |
  | F2-02 | MAJOR | impl     | `R/prepare_params.R`, `inst/targets/13_targets_annotations.R`                   | correlation p-value never propagated (dead `intensity$adducts` key copied instead); target passed neither `correlation_p_threshold` nor `tolerance_dalton` | `test-prepare_params.R`                                                                     | `ddf2ea0e` |
  | F2-03 | MAJOR | semantic | `R/weight_bio.R`                                                                | Biota score given without sample taxonomy                                                                                                                  | `test-weight_bio.R`                                                                         | `fb2cb906` |
  | F2-04 | MINOR | impl     | `R/sanitize_spectra.R`, `R/create_edges.R`                                      | zero-intensity peaks kept for cutoff 0 or dynamic threshold 0; histogram labels `(a,b]` for `[a,b)` bins                                                   | `test-sanitize_spectra.R`                                                                   | `5cf93131` |
  | F2-05 | MAJOR | impl     | `R/select_annotations_columns.R`                                                | supplied formula, mass and xlogp lost when SMILES missing or rejected                                                                                      | `test-select_annotations_columns.R`                                                         | `2fc81f02` |
  | F2-06 | MAJOR | impl     | `R/create_components.R`, `src/gnps.c`, `R/c_wrappers.R`                         | resolution ignored by grid search; matching documented as optimal assignment                                                                               | `test-create_components.R` (two 5-cliques: 1, 2, > 2 communities at resolution 0.01, 1, 10) | `027c7681` |
  | F2-07 | MINOR | semantic | `R/annotate_masses_consistency.R`                                               | adduct state key ignored the charge sign (`[M]+` = `[M]-`)                                                                                                 | `test-annotate_masses_consistency.R`                                                        | `8108ea6b` |
  | F2-08 | MAJOR | semantic | `R/prepare_libraries_sop_ecmdb.R`, `R/prepare_libraries_sop_bigg.R`             | E. coli genus and S. cerevisiae order missing                                                                                                              | `test-prepare_libraries_sop_bigg.R`, `test-prepare_libraries_sop_ecmdb.R`                   | `dddde8df` |
  | F2-09 | MAJOR | impl     | YAML, `R/prepare_params.R`, `R/create_edges_spectra.R`, `inst/app_*.R`, targets | app sliders and CLI flags for edge score / matched peaks had no effect                                                                                     | `test-create_edges_spectra.R`, `test-prepare_params.R`                                      | `9282a87f` |
  | F2-10 | MINOR | docs     | `README.qmd`, `README.md`                                                       | MERLIN cited at a different Zenodo version than downloaded                                                                                                 | DataCite: both versions of concept 10.5281/zenodo.11163380                                  | `6848aa25` |

## 3. Behavior changes

  | Change                 | Input                                                           | Before                                | After                               | Commit     |
  | ----                   | ----                                                            | ----                                  | ----                                | ----       |
  | RT auto-detection      | RT `c(2.5, 5.1, 12.3, 18.7)`                                    | `0.042 0.085 0.205 0.312`             | unchanged (minutes)                 | `c8934ac5` |
  | Structure identity     | candidate `CN(C)CCO` with a same-skeleton cation in the library | `C[N+](C)(C)CCO`, `C5H14NO+`, 104.107 | candidate's own structure           | `6231ea96` |
  | Biota score            | app default                                                     | 1.007276                              | 1                                   | `97dc6017` |
  | Legacy adduct mass     | `[M-2H]-2`                                                      | adduct_mass -2.016747, z = +2         | -2.014553, z = -2                   | `47b29137` |
  | Evidence clusters      | M 1600 ppm from library, `tolerance_dalton = NULL`              | "supported", count 1                  | not supported, count 0              | `21b62c82` |
  | Isotope shift sign     | `[M-1+H]+`                                                      | n_iso = +1                            | n_iso = -1 (M +2.0067 Da)           | `f47aec34` |
  | 13C label              | `[M+13C2+H]+` los_add_clu                                       | 313.0078                              | 27.0145                             | `e73c793f` |
  | Negative mass          | `calculate_mass_of_m(10, "[M+K]+")`                             | -28.96316                             | NA                                  | `4932d387` |
  | Spectrum IDs           | `"CCMSLIB00000001"`                                             | NA, then row index                    | kept                                | `e3e6d642` |
  | Polarity filter        | spectra with CHARGE NA or 4                                     | dropped                               | kept                                | `9f5169f3` |
  | Leiden partitions      | default call                                                    | RNG-dependent                         | seed 42                             | `93e03f45` |
  | Entropy edges          | 3 identical spectra, `matched_peaks = 1`                        | 0 edges                               | 3 edges                             | `135ef722` |
  | Edge weight            | similarity 0                                                    | weight 1                              | edge removed                        | `152a5405` |
  | Cross-RT window        | peaks 0.1 min apart                                             | one peak                              | two peaks                           | `3a011242` |
  | Taxonomic filter       | genus "Homo"                                                    | also "Homonota"                       | "Homo" only                         | `415008e8` |
  | GNPS m/z error         | MassDiff 1.007, MZErrorPPM 10 at m/z 100                        | 1.007                                 | 0.001                               | `a2bf8d10` |
  | mzTab exact mass       | only `exp_mass_to_charge` present                               | ion m/z                               | NA                                  | `730beb57` |
  | 13C shift              | constant                                                        | 1.0033548378                          | 1.00335483507 (-2.7e-9 Da)          | `f37b7a4d` |
  | Electron mass          | constant                                                        | 5.48579909065e-4                      | 5.48579909441e-4 (+3.8e-13 Da)      | `f37b7a4d` |
  | Tie cut                | 3 candidates at rank 1, `candidates_final = 2`                  | first two input rows                  | two smallest InChIKeys              | `bab21ef5` |
  | Correlation FDR        | advanced YAML `p_value` 0.01                                    | 0.05 used                             | 0.01 used                           | `ddf2ea0e` |
  | Biota without taxonomy | sample "ND"                                                     | Biota candidates 1, others NA         | all NA                              | `fb2cb906` |
  | Zero-intensity peaks   | `cutoff = 0`                                                    | kept                                  | removed                             | `5cf93131` |
  | Structure fields       | supplied formula, no SMILES                                     | NA                                    | supplied value                      | `2fc81f02` |
  | Leiden                 | `resolution = 0.1` (old default)                                | partition selected at 1               | default 1; 0.1 honoured when passed | `027c7681` |
  | Adduct state key       | `[M]+` vs `[M]-`                                                | same key                              | different keys                      | `8108ea6b` |
  | E. coli lineage        | ECMDB/BiGG rows                                                 | genus NA                              | Escherichia                         | `dddde8df` |
  | Edge thresholds        | app sliders 0.7 / 6                                             | ignored (0.1 / 1)                     | applied; defaults 0.1 / 1           | `9282a87f` |

## 4. Renames

  | Old                                           | New                          | Scope                                                               |
  | ----                                          | ----                         | ----                                                                |
  | `ELECTRON_MASS_DA`                            | `ELECTRON_MASS_DALTONS`      | internal constant, R/ and tests                                     |
  | `EVIDENCE_ISOTOPE_SHIFT_DA`                   | `ISOTOPE_MASS_SHIFT_DALTONS` | internal constant, R/ and tests                                     |
  | `DEFAULT_HE_MAX_RT_ERROR_MIN` (cross-RT uses) | `COELUTION_RT_TOLERANCE_MIN` | cross-RT defaults only; the high-evidence filter keeps its constant |

No exported API was renamed.

## 5. Open questions

  | ID    | Question                                                                                                                                                                        | Interpretations                                                                                                                                                                                                                                                                                                                                                                                                                                                            | Recommendation                                                                          |
  | ----  | ----                                                                                                                                                                            | ----                                                                                                                                                                                                                                                                                                                                                                                                                                                                       | ----                                                                                    |
  | OQ-01 | Ties at `candidates_final` Resolved as (a) with a deterministic InChIKey tie-break (F2-01).                                                                                     | (a) cap rows at `candidates_final`, as `test-clean_chemo.R` "filtered tier caps tied candidates" requires; (b) keep all candidates tied at the cutoff, as the III-processing vignette states                                                                                                                                                                                                                                                                               | (b), or (a) with a deterministic tie-break (e.g. InChIKey); row order today decides     |
  | OQ-02 | Biota score semantics Resolved as (b) (F2-03); (c) still open.                                                                                                                  | (a) apply whenever the candidate is Biota; (b) only when the sample has a taxonomy; (c) below species, since "found in all life" is weak taxonomic evidence                                                                                                                                                                                                                                                                                                                | (b) and (c)                                                                             |
  | OQ-03 | MS2 tolerance rule                                                                                                                                                              | `tol + ppm` (C), `max(tol, ppm)` (R helpers; test name in `test-gnps_c_reference.R`), ppm only (msentropy)                                                                                                                                                                                                                                                                                                                                                                 | one rule, `max`, passed to msentropy as the Da tolerance with `ppm = -1` below m/z 1000 |
  | OQ-04 | Leiden resolution Resolved: resolution honoured, default 1 (F2-06).                                                                                                             | honour `resolution`; or auto-select (then drop the parameter)                                                                                                                                                                                                                                                                                                                                                                                                              | honour it; modularity values across resolutions are not comparable                      |
  | OQ-05 | SIRIUS score scale                                                                                                                                                              | confidence when present else sigmoid(CSI); sigmoid(CSI) for ranking and confidence as a gate; exact vs approximate confidence in v6                                                                                                                                                                                                                                                                                                                                        | sigmoid(CSI) for ranking; map `ConfidenceScoreExact`, add an approximate column         |
  | OQ-06 | Unwired helpers (`spectral_fusion`, `use_zodiac`, `na_prior`, `compute_rt_mz_penalty`, coverage)                                                                                | wire into YAML/CLI/app; or delete                                                                                                                                                                                                                                                                                                                                                                                                                                          | decide per helper; default fusion `"corroborated"` if wired                             |
  | OQ-07 | Network consensus                                                                                                                                                               | consistency x own score (current); consistency alone with own score as tie-break                                                                                                                                                                                                                                                                                                                                                                                           | consistency alone                                                                       |
  | OQ-08 | High-evidence logic                                                                                                                                                             | OR of bio, initial, final (current); require spectral or final with bio                                                                                                                                                                                                                                                                                                                                                                                                    | require spectral or final evidence                                                      |
  | OQ-09 | Missing charge sign                                                                                                                                                             | assume + (current); reject; infer from carriers                                                                                                                                                                                                                                                                                                                                                                                                                            | reject with a message                                                                   |
  | OQ-10 | `tolerance_dalton` space                                                                                                                                                        | m/z (YAML text) vs neutral M                                                                                                                                                                                                                                                                                                                                                                                                                                               | m/z; scale by abs(z)/n_mer when applied to M                                            |
  | OQ-11 | GNPS direct matching Resolved: header and roxygen corrected (F2-06).                                                                                                            | keep MsCoreUtils-compatible closest match and fix the header; or optimal assignment                                                                                                                                                                                                                                                                                                                                                                                        | keep, fix the header and roxygen                                                        |
  | OQ-12 | Structure fields without SMILES Resolved: supplied values kept (F2-05).                                                                                                         | NA (current test) vs keep supplied values                                                                                                                                                                                                                                                                                                                                                                                                                                  | keep supplied values, as for identifiers                                                |
  | OQ-13 | SIRIUS joins                                                                                                                                                                    | redesign keys (feature + adduct + formula), explicit file precedence                                                                                                                                                                                                                                                                                                                                                                                                       | needs real SIRIUS 5/6 fixtures                                                          |
  | OQ-14 | xref key level                                                                                                                                                                  | connectivity (current) vs no-stereo InChIKey                                                                                                                                                                                                                                                                                                                                                                                                                               | no-stereo, or label columns as connectivity-level                                       |
  | OQ-15 | ECMDB/BiGG templates Resolved: genus and order filled (F2-08).                                                                                                                  | complete them vs let OTT supply lineages                                                                                                                                                                                                                                                                                                                                                                                                                                   | let OTT supply them                                                                     |
  | OQ-16 | `get_params()` CLI parse failures                                                                                                                                               | ignored with a debug log (current) vs abort                                                                                                                                                                                                                                                                                                                                                                                                                                | abort when a docopt file exists and parsing fails                                       |
  | OQ-17 | Configuration surface Partly resolved: `p_value` propagated (F2-02); edge thresholds wired (F2-09).                                                                             | wire or delete: `correlation.p_value`, unused advanced-YAML library keys, dead CLI flags (`--sim-thr-*`, `--gnps-*`, `--too-met`, ...), `paths.yaml` per-step params, unused Suggests (`visNetwork`, `shinyvalidate`, `shinyhelper`, `MsBackendMsp`, `BiocVersion`, `BiocManager`), `cran-comments.md`                                                                                                                                                                     | propagate `p_value`; delete the rest                                                    |
  | OQ-18 | Legacy adduct universe                                                                                                                                                          | derive carriers/losses from parsed tokens vs retire the string path                                                                                                                                                                                                                                                                                                                                                                                                        | derive them                                                                             |
  | OQ-19 | Benchmark                                                                                                                                                                       | count unpredicted truth as false negatives; add the script behind IV-benchmarking figures and NEWS percentages                                                                                                                                                                                                                                                                                                                                                             | both                                                                                    |
  | OQ-20 | Remaining test-only code                                                                                                                                                        | `add_xrefs_to_annotations()` (wraps live `.add_xrefs_to_df()`), `gnps_wrapper`/`join_gnps_wrapper` (reference oracle for chain-DP tests), `calculate_neutral_mass()` (ignores `n_iso`, used as oracle), `build_adduct_pair_differences`, `join_multi_with_addlossed`, `build_universe_transition_tables`, `expand_with_modifier`, `log_consistency_audit`, `stri_split_fixed`, `.mztab_split_pipe_values`, `.benchmark_split_multivalue`, `benchmark_evaluate_predictions` | keep the C reference oracle; delete the rest with their tests                           |

## 6. Residual risk

- Python-dependent tests (`process_smiles`) cannot run inside the sandbox (uv
  cache); they were run outside it for every change touching them.
- Not reviewed in depth: `R/annotate_masses.R` lines 1-660 and 1000-1330,
  `R/annotate_masses_hypothesis.R` lines 417-1400 and 1887-2258,
  `R/annotate_masses_coverage.R`, `R/benchmark_taxize_spectra.R`,
  `R/prepare_annotations_spectra.R`, `inst/python/process_smiles.py` (salt
  stripping: `standardize_mol` without `get_parent_mol`), Shiny server.
- No live network tests: OTT, Zenodo, GNPS and SIRIUS downloads run offline
  only.
- Spectral-similarity edge semantics (S3 to S8 of the spectral audit:
  neutral-mass `precursorMz` column, `xmalloc(0)`, ppm on x vs y, empty library
  placeholder) were not reproduced end to end.
- `set.seed()` inside community detection changes the session RNG state.

## 7. Slop removal

### Deleted files

  | Path                                                                                                     | Proof of non-use                                                                    |
  | ----                                                                                                     | ----                                                                                |
  | `tests/testthat/fixtures/mztab/` 12 files (LDA, manual_null x2, masster_0.5.25, msdial x4, xcms+MsIO x3) | file name and stem absent from R/, inst/, tests/; no test lists fixture directories |
  | `tests/testthat/fixtures/spectra_library.mgf`, `spectra_query.mgf`                                       | as above                                                                            |
  | `pkgdown/favicon/` (9 files) and `.Rbuildignore` entries                                                 | site built with altdoc; favicon is `man/figures/logo.svg`                           |
  | `R/dists_utils.R`, `tests/testthat/test-dists_utils.R`                                                   | `dist_get`, `dist_groups`: no caller in R/ or inst/                                 |

### Removed symbols

`get_constant`, `validate_against_constant`, `MODIFICATION_REGEX_PATTERN`,
`DEFAULT_BATCH_SIZE`, `DEFAULT_PROGRESS_INTERVAL`, `count_if`,
`is_null_or_proportion`, `is_numeric_in_range`, `.has_library_match_within_ppm`,
`.nearest_exact_mass_index`, `.nearest_exact_mass_ppm`,
`accumulate_similarity_bins`, `with_logging`, `.has_nan_values`, `.mtd`,
`ELECTRON_MASS_DA`, `EVIDENCE_ISOTOPE_SHIFT_DA`, and the `get0()` fallbacks
around the latter. Proof: `git grep -w` over R/ and inst/ finds only the
definition; `codetools::checkUsagePackage()` clean.

### Rewritten docs

NEWS (unwired features, PFAS list, "Enhanced"), III-processing vignette (scoring
section), I/II vignettes and roxygen filler ("simply", "easily", "in order to",
"SOLID principles"), YAML mass comments, `best_percentile`, `error_rt_max`,
`calculate_mass_of_m` formula, `ISOTOPE_MASS_SHIFT_DALTONS`, Leiden
`resolution`, `calculate_similarity` return value.

### Vocabulary sweep

`git grep -inE` over the banned list returns only: `prepare_params_advanced` /
`params_advanced` identifiers (config file name, public), third-party titles in
`CITATION.cff`, `grateful-refs.bib`, `README.md` package table, `LICENSE.md`,
`codemeta.json`, and the regex in `test-repo_integrity.R`.

### References checked

PMID 31708947 (Europe PMC), AME2020 doi:10.1088/1674-1137/abddaf (Crossref),
CODATA 2022 electron mass (NIST). README DOIs were checked by inspection only;
the MCDB DOI `10.1021/acs.jafc.9b00204` is unverified.
