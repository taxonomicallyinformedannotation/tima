# tima 2.13.0.9000 (unreleased)

## Breaking changes

- `change_params_small()` and `get_example_files()` now restore the caller's
  working directory when they return (also on error) instead of leaving the R
  session in the cache. `go_to_cache()` is the one exported function meant to
  move the session, and `run_tima()` and `run_app()` still move into the cache
  because the pipeline runs from it. Scripts that used relative cache paths
  right after `get_example_files()` or `change_params_small()` should call
  `go_to_cache()` first, as the updated vignettes do

## New features

- Added Empirical-Bayes SOP-coverage taxonomic backoff in `weight_bio()` and
  `weight_annotations_params()` (`sop_coverage_pseudocount`, defaulting to
  `1000` in YAML templates and `0` in direct `weight_bio()` calls;
  `sop_coverage_min_rank = "class"`; `sop_coverage_residual = 0.10`), using full
  pre-filter SOP pair counts across `class`..`species`, isolating consortium
  members independently, and splitting `inst/Dockerfile` dependency installation
  into a cached layer (`dependencies = TRUE`)
- Cross-RT duplicate final candidate disambiguation
  (`resolve_cross_rt_duplicate_candidates()`,
  `drop_cross_rt_duplicate_final_candidates()`): peaks eluting at distinct
  retention times (`> 0.05` min apart) no longer keep the same planar structure
  (`candidate_structure_inchikey_connectivity_layer`) at `rank_final = 1`. TIMA
  solves the global maximum-weight assignment (Hungarian algorithm) across RT
  clusters, preserves exact ties without random tie-breaking, and records
  promotions in `annotation_note` (`full`/`filtered`) and `note` (`mini`)
- Expanded MS1 neutral-loss defaults with PFAS-relevant losses (`HF`, `CF2`,
  `CF2O`, `CF3`, `CHF2`, `C2F2`, `C2F4`, `C3F6`, `C4F8`, `C5F10`, `C6F12`) and
  `SO2` / `SO3`
- MS1 neutral losses no longer need adduct-graph support on the precursor: a
  loss edge to a precursor that only has baseline ions now gives the product ion
  the loss from the precursor's plain baseline ions (single charge, monomer, no
  modifier), so a lone `[M-H]-` and its co-eluting water loss give `[M-H-H2O]-`.
  These hypotheses keep the `baseline` origin and tie with the primary baseline
  ion in conflict resolution, so a chance loss partner never evicts it.
  Previously such losses were detected as edges and then dropped
- MS1 clusters no longer need adduct-graph support on the base ion either: a
  cluster edge from a base ion that only has baseline ions now gives the cluster
  ion the cluster from the base ion's plain baseline ions, at baseline strength
  (e.g. a lone `[M-H]-` and its co-eluting acetate cluster give
  `[M-H+C2H4O2]-`). On the same labelled benchmark, acetate-cluster features had
  their compound among the candidates 56 % of the time instead of 16 %
- The acetic-acid cluster (`C2H4O2`) is on by default (YAML params and Shiny
  app)
- Added PubChem Lite as an exposomics library flagged as `xenobiotic`
  (`Q409205`)
- Flattened `annotate_masses` modifier defaults so `clusters` and `solvents` are
  single lists (no polarity split) across YAML params, CLI, Shiny app, and
  targets
- `create_edges_spectra()` now builds community-aware edge graphs via weighted
  Leiden modularity clustering and retains isolated features; exposed
  `build_components_from_edges()` as a helper

## New libraries

- Added Enveda180 spectral library
- Added MultiMS2 spectral library
- Updated the `targets` benchmark pipeline (`30_targets_benchmark*.R`) to
  include Enveda180 and MultiMS2 alongside existing non-GNPS libraries, decouple
  MS1 benchmark parameters from user YAML overrides, sync `weight_annotations()`
  defaults, add `benchmarks/evaluate_benchmark.R`, and regenerate the benchmark
  vignette metrics and SVG figures

## Bug fixes

- Mini-tier taxonomy retains predicted classes when the reported structure table
  is empty and has no chemical score column.
- `process_smiles()` runs RDKit in a separate process because embedded Python
  can return identical InChIKeys for distinct isotope labels. Rebuild affected
  SMILES caches to recompute stored keys.
- Adduct generation rejects fractional molecular multiplicities, charges,
  carrier counts, cluster additions and neutral losses.
- Spectrum counts and Shiny ports reject fractional or out-of-range integers.
  Malformed numeric and logical CLI values raise a validation error. A numeric
  high-evidence threshold in the configuration retains its full precision.
- A SMILES cache replaced with a file of the same size and timestamp now
  supplies the new records on the next read.
- The Python SMILES processor keeps each input record paired with its
  descriptors even when comments or blank lines precede the header. It rejects
  an output path that would overwrite the input.
- **Scientific consistency audit** (changed numeric outputs):
  - Automatic RT unit detection reads a 95th percentile above 240 as seconds and
    up to 60 as minutes, and aborts in between, where a long run in minutes and
    a short run in seconds cannot be told apart: set `rt_unit` explicitly
  - A COSMIC confidence scores only the best CSI:FingerID hit of its feature in
    the structure database; the CSI scores of the other candidates are scaled
    around it in the same order (every candidate from the database used to take
    the confidence as score). Only that hit has a
    `candidate_score_sirius_confidence` and counts as confident in the
    high-evidence filter and in the assignment across retention times
  - The high-evidence filter compares the spectral threshold with the library
    similarity only. A transformed CSI score reached it too, so that candidates
    without library match nor sufficient COSMIC confidence, de novo structures
    among them, entered the `filtered` and `mini` tables and the mzTab-M export.
    Set the `sirius` threshold to `null` to accept them. Library matches no
    longer fail the directional threshold for a low CSI score
  - mzTab-M `reliability` follows the kind of evidence, not the score: 2 for a
    spectral library match, 3 for exact mass and in-silico candidates, 4 without
    structure. Level 1 (reference standard) is never assigned
  - mzTab-M `charge` is a positive integer in negative mode, as specified
  - `read_mztab()` takes the m/z of an annotated feature from its measured
    feature row, or from the annotated ion, never from the neutral mass, and
    InChIKeys written with the `IK:` prefix are read back
  - `FA` is formic acid (`CH2O2`) next to any charge carrier (`[M+FA-H]-`,
    `[M+FA+H]+`, `[M+FA-2H]2-`) and formate (`CHO2`) only when it carries the
    charge itself (`[M+FA]-`). Likewise, `[M+HAc]-` and `[M+TFA]-` hold the
    anion of the acid, no longer the whole acid, a hydrogen too heavy
  - The 13C peak of an ion is no longer read as another ion one hydrogen heavier
    (`[M]-` next to `[M-H]-`, `[M+H]+` next to `[M]+`), nor used as evidence for
    adducts, clusters or losses of monoisotopic ions, when the spacing of both
    peaks is closer to 13C, also if they are most intense in different samples.
    The 10 ppm default covers both above m/z 447
  - An ion of a dimer needs the atoms of its losses in two molecules, not in one
    (`[2M-2H2O+H]+` was refused to structures with one oxygen), and a library
    spectrum of another adduct is no longer matched to an ion whose losses its
    structure cannot provide
  - `candidate_adduct_match_mode` is `unconstrained`, not `incompatible`, for
    kept candidates without readable adduct
  - `[M+Na2]2+`, `[M+K2]2+`, `[M+Cu2]2+` and `[M+H8N2]2+`, which are among the
    default adducts, are annotated next to another ion of the compound. They
    were always discarded and their peaks read as `[M+H]+` of half the mass
  - Network edges are listed from both their features when loaded, so the
    `neighbors` cap and the chemical consistency vote apply to every feature
    (both only served the feature written as edge source and changed with
    feature numbering); `notClassified` no longer votes as a class
  - Co-eluting adduct hypotheses count as evidence for each other only when
    their implied neutral masses agree, not when they match library masses that
    merely lie close to one another
  - Only ions listed in `adducts` or `clusters` are tested on every feature (Na,
    K, NH4, dimer and formic acid adducts were always tested); results with the
    default lists do not change
  - Library matches keep the adduct of their own library spectrum. When all
    spectra of a library matched, as with small libraries or `ms2approx`, they
    could get that of another spectrum of the library
  - Spectral and SIRIUS candidates that contradict a strong MS1 adduct are also
    removed when the structure with that adduct is itself among the spectral or
    SIRIUS candidates. They stayed and could rank first
  - A candidate that moves up to rank 1, as its feature lost the first one to
    another retention time, is no longer the first one of a third peak
  - Adducts written with the mass number of the main isotope (`[M+35Cl]-`,
    `[M+79Br]-`) hold one such atom. They were read as 35 and 79 atoms
  - `write_mztab()` with a `base_mztab` keeps the identifiers of the features
    without new annotation (they became row numbers), warns when both files use
    the same ones for different features, and replaces the predicted classes and
    candidate counts of a previous TIMA run
  - `write_mztab()` stops on the `mini` results. It wrote a file without m/z,
    retention times and annotations
  - The log counts the library matches removed for their adduct whatever the
    name of the library
  - The class predicted from the network neighbors is the most supported one
    also when no candidate of the feature has a score, as in samples without
    organism. It was the first one in alphabetical order
  - Features without structure keep their `component_id` in the results and in
    the mzTab-M export
  - Structures of an mzTab-M file whose SMILES cannot be read keep their own
    chemical classes. All of them had those of the first one, or of any
    structure when RDKit was missing
  - `write_mztab()` keeps feature identifiers in `opt_global_feature_id` and
    `read_mztab()` restores them, together with features without annotation
  - Isotope-labelled SMILES no longer take the InChIKey of the natural compound
    from a cached 2D entry
  - MSP libraries keep their negative spectra (polarity `0`)
  - `remove_ties` keeps the same candidate whatever the input row order
  - Benchmark: top-k counts place the true structure last among its ties; the
    structure-organism pair of each query and its sampled species is held out;
    queries carry no retention time; queries duplicated in the experimental
    reference libraries are dropped; the recorded adduct is no longer given to
    the pipeline. Published numbers predate these changes
  - Candidate structure identifiers resolve by exact SMILES, then no-stereo
    InChIKey, and only then by connectivity layer (a candidate no longer takes
    the formula and mass of a same-skeleton library entry)
  - Biota score bounded to `[0, 1]` (app default was `1.007276`) and applied
    only when the sample organism is known; `--wei-bio-16` writes the `biota`
    key
  - Adducts: legacy charge sign from the parser (`[M-2H]-2`), signed isotope
    shifts (`[M-1+H]+`), isotope labels with counts (`[M+13C2+H]+`),
    `[M+10H]10+`, trailing comments, and charge sign in adduct state keys
  - Library prefilter keeps its ppm gate when `tolerance_dalton` is `NULL`
  - Spectra: no polarity filtering of spectra without a charge, character
    `spectrum_id`, strictly positive peaks, unbalanced MGF blocks abort
  - `parse_cli_params()` parses `names.extension` as logical
  - `prepare_libraries_sop_merged()` accepts character lists for `files`
  - `process_smiles()` keeps the on-disk cache keyed by
    `structure_smiles_initial` when called with a custom `smiles_colname`
  - `prepare_params_advanced()` propagates `names.adduct` to
    `prepare_features_tables`
  - Benchmark mass-precision filter preserves fractional parts with leading
    zeros (such as `300.05` or `300.005`)
  - `get_file()` and the default URLs in `inst/paths.yaml` now target
    `raw.githubusercontent.com` and `media.githubusercontent.com/media` directly
    instead of `github.com/.../raw/...` redirects (fixing HTTP 503 failures on
    GitHub Actions), retry transient failures up to 8 times with exponential
    backoff capped at 30 seconds (`with_retry(..., max_backoff = 30)`), include
    the failing URL in error messages, enforce per-attempt timeouts with
    `httr2::req_timeout()`, and write via `.part` temporary files
  - `import_and_clean_library_collection()` sanitizes raw `.mgf`/`.msp`
    libraries without intensity filtering before spectral scoring
  - Networks: entropy edges report matched peaks, Leiden is seeded and honors
    `resolution` (default `1`), edges with similarity `<= 0` are ignored, and
    edge score / matched-peak thresholds are configurable
  - Cross-RT duplicate resolution uses the documented `0.05` min co-elution
    window; ties at `candidates_final` are broken by InChIKey, not row order
  - Imports: GNPS m/z error from `MZErrorPPM`, mzTab exact mass only from
    `theoretical_neutral_mass`, hybrid organism names and `.mzXML` samples
    receive taxonomy, taxonomic filters match whole names
  - Permanently charged structures (choline) match as `[M]+`, now tested on
    every feature when listed in `adducts`, and no longer as `[M+H]+` or
    `[M+Na]+`; neutral structures are not proposed as `[M]+` from mass alone.
    They stay beside a neutral structure of the same ion mass, and their
    in-source fragments are matched as `[M-C6H10O5]+`. The exact mass of a
    charged structure counts all its electrons
  - MS1 hypotheses keep intensity covariance as evidence after a cluster or loss
    was found, and modifier support uses the tolerances of the run instead of 5
    ppm / 0.0025 Da
  - A spectral library is matched to a polarity by its file name, not by its
    directory (`repository/a_neg.rds` counted as positive)
  - `filter_high_evidence_only()`: a feature that follows its cluster anchor
    into the table reports the scores of its own spectrum, not the anchor's
  - Structure-organism pairs are no longer lost when sources draw tautomers of
    one InChIKey differently or repeat a pair without reference
  - Isotope-labelled structures keep their own formula and mass instead of
    sharing those of the natural compound, whichever came first
  - Structure classes are borrowed from a stereoisomer that has some, not from
    the first one listed
  - A `#N/A` SMILES no longer shifts the results of all following structures by
    one row
  - A predicted retention time no longer hides the deviation from a measured one
    of the same structure
  - Genus names shared between kingdoms (`Aotus`) no longer place an organism,
    and ambiguous species names are reported; `taxon` values unknown to OTT are
    kept without ranks instead of being dropped
  - Libraries prepared again are rebuilt. The spectral ones ignored changed
    field names or `min_fragments`; HMDB and its family, ECMDB and PubChem Lite
    kept the library of the previous file when another, older file was given.
    When the configured spectral library is missing, one prepared from a file
    with another name is no longer searched in its place: a job without own
    library used the one of an earlier job
  - The taxonomy of the samples and the compound cross-references are asked
    again at the next run when their service was unavailable. The results stayed
    without biological scores or identifiers until the inputs changed
  - `run_tima()` starts again after a run that stopped before the taxonomy, for
    example because of a failed download, or that only made some targets
  - `prepare_params()` writes the parameters it is given, also from the command
    line, to `params/prepare_params.yaml`. The next `run_tima()` used the former
    polarity, pattern, and taxon
  - The parameters saved with the results keep the inputs that were left empty.
    Used again with `prepare_params()`, the example files took their place
  - `annotate_spectra()` called without libraries searches your own prepared one
    too, as the pipeline does, and `prepare_libraries_sop_merged()` works
    without arguments
  - The app no longer closes when a taxon is entered while Open Tree of Life is
    unavailable
  - A BiGG preparation in which PubChem refused a batch is discarded, not saved
    incomplete; the closed library keeps its references; HMDB-like imports
    ignore average masses
  - Benchmark: queries no longer take their answer from another query of the
    same neutral mass, all candidates tied at a score are kept, and the chemical
    regimes are documented as upper bounds
  - `rank_initial` leaves a gap after ties, as `rank_final` does (1, 1, 3)
  - SIRIUS: formulas and CANOPUS classes of features without structure candidate
    are kept, a candidate no longer takes the m/z error of another formula,
    results are read from a directory as well as from a zip, and with
    `use_zodiac` a formula without ZODIAC score no longer outranks the best one
  - GNPS adducts written without brackets (`M+H`) are read, and candidates whose
    adduct cannot be read are no longer removed for contradicting MS1
  - mzmine m/z errors in ppm are used for each row without an absolute error
  - Shiny app: an upload replaces a previous one of the same name, clearing all
    adducts or neutral losses no longer restores the defaults, and the `full`,
    `filtered` and `mini` downloads hold the table they name
  - Step scripts in `inst/scripts` stop when given flags, which they ignored
  - Shiny app: it starts from the parameters shipped with the package. Its
    weights, MS1 and retention time tolerances, adducts, neutral losses, MGF
    names and `high_evidence` option differed, so runs with untouched settings
    change
  - `annotate_spectra()` stops when the similarity calculation fails or when the
    query spectra have no feature identifier (`FEATURE_ID=`). Both gave an empty
    result, as if nothing had matched
  - A finite library retention time tolerance (`ms$tolerances$rt$library`) now
    removes the candidates beyond it. It was ignored; the default (`.inf`) still
    removes none. Parameters saved by the app held `0.1`: set `.inf` to keep all
  - Raw library paths set under `files$libraries$sop$raw` are used by the
    pipeline, which stops if the file is missing. Only `closed` was, and it
    still gives a warning and an empty library: its default path is an example
  - mzTab-M export: the database of the identifiers is declared as InChIKey, not
    as LOTUS, since candidates come from any library
  - The spectral libraries listed under `files$libraries$spectral$pos` and `neg`
    are the ones searched, next to your own. The list was ignored
  - A structure-organism library that cannot be downloaded is replaced by an
    empty one for this run only, and downloaded again at the next. The HMDB
    placeholder held `1-methylhistidine`, reported as found in humans by HMDB
    and 13 related databases. Delete files smaller than 1000 bytes under
    `data/source/libraries/sop` left by earlier runs
  - Taxonomy caches of the merged library are skipped when their path is empty
  - Structure classes are no longer borrowed from a stereoisomer whose entry
    holds no class
  - Retention time entries without SMILES are still ignored, but reported; the
    retention times of a spectral library uploaded in the app are used
  - `names$adduct` and `names$mgf$name` reach the steps that need them, and an
    emptied list of adducts or neutral losses no longer restores the defaults
  - `change_params_small()` copies SIRIUS directories, and stops when a file
    cannot be copied
  - SIRIUS structure candidates take the feature of the folder that holds them:
    with a renamed archive or a directory, all features got the candidates of
    one. SIRIUS 6 formulas of every rank keep their scores and m/z errors (only
    the first one did), and `max_analog_abs_mz_error` also applies when SIRIUS
    returns no structure
  - `validate_inputs()` expects the SIRIUS files that TIMA reads: complete
    SIRIUS 5 exports were refused, and files that TIMA ignores accepted
  - Only the spectral library matches of a mzmine annotation export are
    imported: the scores of compound database and lipid annotations were read as
    spectral similarities
  - The GNPS m/z error has the sign of `SpecMZ - LibMZ`, measured minus
    theoretical like the other sources
  - `prepare_features_tables()` no longer takes numeric mzTab annotations
    (`reliability`, `best_id_confidence_value`, `opt_*`) for samples, and reads
    `retention_time_in_seconds` in seconds, whatever the gradient
  - `prepare_annotations_mztab()` imports each candidate of an ambiguous summary
    row, without the adduct or score when the row does not tell to which feature
    or candidate they belong
  - `write_mztab()` writes the InChIKey of candidates without cross-reference
    (`null` before, with `reliability` 4), keeps the summary aligned when a name
    contains `|` (written ` / ` there), counts the candidates in the ambiguity
    comment, and qualifies `publication[1]` (`doi:`, `pubmed:`, `uri:`).
    `uri[1]`, the address of the source data, is no longer that of TIMA. A
    candidate gets no identifier of a database that lists several of its
    stereoisomers: one sugar could carry the ChEBI identifier of another
  - Merging into an existing mzTab updates the summary row of the same features
    when a compound has several, and writes the columns of all the assays, study
    variables and confidence measures that the file declares
  - The app reads the features, spectra and metadata of each uploaded mzTab: it
    reused those of an earlier upload with the same name, and stopped when a
    feature table was uploaded along
  - `prepare_features_tables()` stops when no feature has an intensity. It wrote
    an empty table, and the run ended without annotations
  - Cluster consensus moves only the candidate it promotes to rank 1. The other
    candidates of the feature keep their order and ties, features without
    promotion keep their ranks, and `annotation_note` reports a promotion only
    when the rank changed (ranks used to contradict the scores, and low-evidence
    candidates carrying such a note entered the `filtered` table). A candidate
    that cross-RT disambiguation moves down again loses the note. Candidates
    that tie are sampled as such again, so the `full` table can be shorter
  - `rank_final` leaves a gap after ties (1, 1, 3) after cross-RT disambiguation
    too, and features without duplicate keep the ranks of the `full` table in
    the `filtered` one
  - Cross-RT disambiguation no longer gives a peak a structure that another peak
    ranks first without comparing both. A structure assigned to another peak is
    always ranked after the remaining candidates. A peak without any other
    candidate loses the structure in the `filtered` and `mini` tables, while the
    `full` table still lists it at rank 1
  - Two compounds that co-elute within 0.05 min each keep their structure when a
    peak at another retention time ranks both first. Only one of them did, so
    the match of the other could go to a peak with MS1 evidence only
  - The class labels of the `mini` table are no longer those of a better scored
    candidate that is left out. They are the classes of the reported structure
    or, when their score is higher or no structure is reported, those predicted
    from CANOPUS or the network, which were blank when they agreed with the
    candidates left out
  - Several retention time standards for one structure no longer remove
    annotations: every annotation stays, with the error to the closest standard
    (each feature kept a single spectrum per structure and library, not
    necessarily the best one)
  - The `feature_pred_tax_*` columns show the CANOPUS classes used by the
    chemical score instead of the network consensus
  - `ms1only` keeps the MS1 annotations of structures that also have a spectral
    match. `filter_annotations()` marks them in the new column
    `candidate_superseded` instead of removing them, so filter again before
    using it
  - `summarize = TRUE` picks the same candidate among ties whatever the row
    order
  - `candidates_evaluated` and `candidates_best` count the candidates before the
    sampling of ties
  - An output name without `.tsv` no longer makes the `full` table overwrite the
    `filtered` and `mini` ones
  - `candidate_structure_error_mz` is the measured minus the theoretical `m/z`
    of the ion in `annotate_masses()`, and the measured minus the library one in
    `annotate_spectra()` (it was the opposite, and a neutral mass difference for
    multimers and multicharged ions). For SIRIUS 6 annotations with an in-source
    loss, such as `[M-H2O+H]+`, it no longer includes the mass of the loss,
    which also gave their structure to other peaks in ties
  - `method = "entropy"` matches peaks within `dalton` plus `ppm`, as the other
    methods (`dalton` was ignored), and its matched peaks are counted one to one
  - Without any adduct edge in the data, each feature keeps its best adduct
    instead of all baseline ions with an arbitrary primary one
  - The formula of a structure must hold the atoms of a loss for every loss
    adduct, also when the adduct comes from upstream or from co-eluting
    evidence, or when the structure has elements such as Se, As, or Co
  - Features whose upstream adduct cannot be read (`[M+?]+`, `unknown`) are
    annotated from the baseline ions instead of not at all
  - `[M+H]1+` and `[M+H]+1` are read as `[M+H]+`, and repeated losses get one
    name (`[M+H-H2O-H2O]+` and `[M-2H2O+H]+` are `[M-H4O2+H]+`)
  - Split peaks no longer add rows without structure next to their annotation
  - Features written only as edge target keep their spectral entropy and number
    of peaks, and their chemical consistency vote
  - Edge weights use the smaller of both peak counts, whichever spectrum comes
    first
  - `create_edges_spectra()` stops when spectra carry no feature identifier (it
    numbered the spectra left after filtering)
  - Spectral libraries without any SMILES in a polarity give an empty library
    (they gave copies of their first spectrum)
  - With `approx = TRUE`, a match in neutral-mass space requires equal neutral
    masses
  - Raw spectral libraries (`.mgf`, `.msp`) given to `annotate_spectra()` are
    sanitized like the queries
  - `candidate_spectrum_entropy` is the entropy of the library spectrum when the
    similarity is zero (it was `0`)
  - The labels of the neutral losses `C20H34O` (`eicosatrienoyl`), `C22H34O`
    (`DPA acyl`) and `C22H36O` (`docosatetraenoyl`) name the right acyl groups
  - Fragments above the precursor `m/z` are kept in the spectra of multiply
    charged precursors. They were removed as noise
  - A match to a library spectrum without adduct takes the adduct of the feature
    only if the mass of the structure agrees. A 478.40 Da structure at `m/z`
    443.39 was reported as `[M-C12H20O10]+`; the adduct is now missing. It is
    also missing when the library does not give the mass (`EXACTMASS` in raw
    `.mgf` files)
  - MS2 denoising (`adaptive_noise`) keeps every peak from 1% of the base peak.
    It took the weaker fragments of clean spectra for noise, up to 44% of the
    base peak: 5 of the 279 positive spectra of the example library were lost,
    and 10 to 15 no longer found their own structure. Prepare spectral libraries
    again
  - Repeated losses that start like water (`[M-2H2O2+H]+`, `[M-2H2O4S-H]-`) keep
    their mass. They were read as `[M-H4O22+H]+` and `[M-H4O24S-H]-`, and the
    feature lost its annotation
  - The YAML files saved by the steps hold the values the step was called with.
    They held those of the configuration, whatever the arguments. Every step
    saves one, `weight_annotations()` next to its results
  - `weight_annotations()` works with command line arguments. It stopped when
    saving its results
  - Structures in several chemical classes (`A $ B`, a tenth of LOTUS) match a
    prediction of any of them and support each of them in the network. They
    matched none, and lost their chemical score
  - mzTab-M export: `id_confidence_measure[1]` and the best confidence value
    hold the combined score (`score_weighted_chemo`). They were `null` in every
    row
  - The pipeline searches the spectral libraries of the configured polarity
    only. It searched both, so spectra without a charge got matches of the other
    one
  - `filter_annotations()` works with MS1 annotations only
  - `run_tima()` runs every step again after an update of `tima`. It kept the
    results of the version before; `install_tima()` was meant to discard them
    but looked for them in the working directory. Prepared libraries in
    `~/.tima/data/interim/libraries` are still kept: delete them to rebuild them
  - Imported candidates that are permanently charged (choline) keep the adduct
    of the ion: SIRIUS and others describe them as `[M+H]+` of a neutral
    formula, which became `[M+H]+` of the charged one, a proton too heavy. They
    are now `[M]+`, and SIRIUS candidates keep their formula scores
  - Losses and clusters are only proposed between singly charged ions. A doubly
    charged ion that lost two waters was taken for the loss of one, and got the
    dehydrated structure as supported by the network
  - A structure ranked first by two peaks goes to one of them also when both
    have a weak MS2 match of something else below it, or when a co-eluting ion
    holds the structure assigned to the peak. It stayed first on both peaks. A
    structure held by a co-eluting ion counts as available
  - `get_gnps_tables()` without a job identifier keeps your features, metadata
    and spectra. It replaced them with empty files
  - `prepare_taxa()` warns when no sample of the features is in the metadata,
    and `validate_inputs()` compares their names as `prepare_taxa()` does. All
    organisms were `ND` after `[OK] All pre-flight checks passed!`. `quant_` is
    only removed from the start of a column name, not from within a sample name
  - Chemical classes with Greek letters (`Apocarotenoids (β-)`) support the
    candidates of neighboring features also for structures in several classes.
    Those votes were lost, which changed scores and first ranks
  - The class labels are never `notConsistent` when a `consistency` threshold is
    set
  - The BiGG library is downloaded again when it failed before, and the
    configured paths of all prepared structure-organism pairs libraries are used
  - The app checks every organism of a list (`Gentiana lutea|Arnica montana`),
    not only a single one
  - `annotate_masses()` keeps annotations of every feature, and its edges have
    the adducts of its annotations. When several adducts could explain a
    feature, two steps could choose differently and remove all of its
    annotations (496 of the 5328 features of the example)
  - `annotate_masses()` no longer reads the `[M+H]+` and `[M+Na]+` ions of a
    compound as `[2M+H]+` and `[2M+Na]+` when the libraries contain a structure
    of half its mass, nor its `[M-H]-` and `[2M-H]-` ions as those of a compound
    of twice its mass. The wrong adduct was `supported_strong`, so correct
    spectral matches were removed. The mass that explains the most co-eluting
    ions is now kept, then the one that agrees with the adducts of the input,
    then the one with the simplest adducts
  - The `[M+H2]2+` and `[M+H]+` ions of a compound, which have the same `m/z` as
    `[M+H]+` and `[2M+H]+` of half its mass, are `supported_weak` when the
    libraries contain structures of both masses and the input states no adduct.
    Read as the latter, they removed the correct spectral matches of large
    compounds. So are ions whose adduct no other ion supports any more, as the
    other ones belong to another mass
  - `[M-H+C2HF3O2]-` ions keep their compound next to a formate adduct. Both
    adducts differ by the mass of sodium formate, so the ion was read as one of
    another, heavier compound, although the ions had been assigned to one mass.
    It was `supported_strong`, so its correct spectral matches were removed
  - Whether two co-eluting ions support each other's adduct no longer depends on
    the ions that elute elsewhere, which separated 435 of the 3385 agreeing
    pairs of the example
  - Spectral matches of a compound that loses ammonia (tryptophan) or HCl in the
    source are kept. The pair was read as `[M+H]+` and `[M+H4N]+` (or `[M-H]-`
    and `[M+Cl]-`) of a lighter compound, which has the same mass difference,
    and matches with another adduct were removed. The evidence of such a pair
    alone is now `supported_weak`
  - In-source fragments keep their structure next to an ammonium adduct: the
    nitrogen of `[M+H4N]+` was asked from the structure
  - A cation and a neutral structure with the same skeleton, both candidates for
    a feature, keep their own scores. One could be ranked with the chemical
    score of the other
  - The number of library spectra left out because they have neither a compound
    identifier nor a name is logged
  - Names keep their quotes (`6"-O-`). Each file on the way to the results
    doubled them, up to 64 quotes instead of one
  - ClassyFire classes of a library without their `CHEMONTID` are kept, as the
    NPClassifier ones are. They were left out without a message
  - The genus of a plant and of an animal with the same name (`Pieris`) no
    longer counts as shared in the biological score, and the references of the
    closest organism no longer include those of the other one
  - Command line flags for prepared libraries, prepared annotations and raw
    edges (`--fil-lib-sop-pre`, `--fil-ann-pre-str`, `--fil-net-spe-edg-raw`) no
    longer stop their function. Flags for lists, such as `--ms-add-pos`,
    `--ms-neu` or `--fil-lib-spe-pos`, take several values separated by commas:
    these were read as a single value
  - The help of `summarize` says what it does: only the best candidate of each
    feature is kept
  - A pair of features has a single row in the edges file, whichever feature the
    MS1 and the spectral edges list first. Most pairs with both kinds of
    evidence had two rows, neither of `edge_type` `ms1_structural;spectral` (163
    of 263 in the example)
  - `candidates_evaluated` counts structures. It was 1 for features without any
  - A `filtered` table without any row has the column names of the others
    (`feature_rt`, `feature_mz`)
  - Replacing an input file under the same name runs the steps that use it
    again. Only the feature table and the spectra were checked: after a
    correction of the metadata, or a new SIRIUS, GNPS, mzmine or mzTab file, the
    previous results were returned as if they were new. Your own spectral,
    retention time and closed structure-organism pairs libraries are checked too
  - `prepare_libraries_sop_merged()` called without files includes BiGG, like
    the pipeline
  - `change_params_small()` accepts a file that is already in the cache
  - An interrupted download or export no longer leaves a truncated file that
    later runs take for the complete library: a file gets its name once it is
    complete. Delete a library in `~/.tima/data` whose download was interrupted
  - `get_file()` explains errors such as 404 at once instead of retrying them
  - Error messages print braces in names of files and columns as they are (they
    were run as R code, so a column name of a table could run code)
  - A results file with another extension than `.tsv` or `.csv` is no longer
    overwritten by the mzTab-M export, and one without extension is written
  - Without a SIRIUS threshold, the high-evidence filter still accepts
    candidates by their forward or reverse similarity
  - `create_edges_spectra()` takes one file, as it always did: a list passed its
    checks and then failed
  - A spectral library whose file name holds neither `pos` nor `neg` is
    searched; it was left out without a message as soon as there were several
    libraries
  - MSP libraries (MS-DIAL and NIST fields) are prepared with the default column
    names; their SMILES were not found and the prepared library was empty
  - The `limit` of `get_file()` is the timeout of the download
  - mzTab-M: evidence of a library spectrum without adduct has the precursor m/z
    of that spectrum as theoretical m/z, and blank column headers of a file you
    merge into are renamed when there are several
  - Library, GNPS, mzmine, mzTab-M and SIRIUS annotations without a usable
    structure (a name alone, a SMILES that cannot be read) no longer take a
    rank: such a candidate at rank 1 left its feature without any annotation in
    all results tables
  - Samples with several organisms: a taxonomic rank missing for an organism
    looked up in Open Tree of Life, or unknown there, is no longer taken from
    another organism of the sample, which changed `score_biological`
  - `read_mztab()` writes all species of a sample to the metadata, not only the
    first one
  - `prepare_taxa()` no longer stops when a sample has several metadata rows and
    any row holds several organisms (`A|B`)
  - `read_mztab()` keeps the intensities, sample names and adducts of
    MetaboScape mzTab-M JSON files, which could not be processed further, and
    the intensities of JSON files from `write_mztab()`
  - Samples of several organisms: a candidate keeps its `score_biological` when
    its organism has several Open Tree of Life identifiers and the first has no
    or another lineage (*Phomopsis* in LOTUS)
  - An ion has one notation in all annotation sources: `[M+H]1+` (mzTab-M) and
    `[M+NH4]+` were other adducts than `[M+H]+` and `[M+H4N]+`, which changed
    ranks
  - Structures with undefined atoms (R-groups, `*`) are left out of the
    libraries with a warning. They were merged into one structure with a mass
    that no compound has, and one of them in first position removed the last
    letter of all InChIKeys without stereochemistry
  - The high-evidence filter keeps or drops an adduct with the main ion of its
    own peak. For isomers of one network component at different retention times,
    it followed the main ion of the other peak
  - Peaks at different retention times with equal candidate scores are separated
    by their `m/z` errors, as documented. Differences below about 0.003 Da were
    ignored, and the peaks reported as tied
  - The mzTab-M export of the pipeline and the app states the scan polarity
  - `change_params_small()` replaces a SIRIUS directory of the same name. The
    files of the earlier one stayed, and its annotations were imported as those
    of the new data. Files already in the cache are used where they are
  - Spectral libraries: a field without configured name is read under its
    standard name, as it was with the settings saved by the app. With the
    default `null`, the adducts of your own MGF and MSP libraries were lost, and
    with them the matches that need them. The log now says so when no spectrum
    of a library states its polarity
  - Shiny app: the retention times of an mzTab-M file are read in minutes, as
    they are derived, whatever unit is chosen for the features. With `seconds`
    they were divided by 60 twice, and long gradients stopped with `auto`
  - The neutral loss `C6H14O7` is labelled `hexose+H2O`, not `hexose-H2O`
  - Shiny app: SIRIUS, mzmine and metadata files that you did not give are saved
    as `null`. `prepare_params()` run afterwards used those of the example
  - `read_mztab()` finds the species of mzTab-M files without sample and assay
    names. It wrote all metadata, contacts and file paths included, as organisms
    for `prepare_taxa()` to look up in Open Tree of Life
  - NPClassifier classes that GNPS joins with `|` count as several classes, not
    as one unknown class
  - When one of several GNPS, mzmine or spectral library files is missing, none
    is used, as before. The log now names the missing file, instead of only
    saying that there are no annotations
  - The benchmark queries carry the identifier of their library spectrum in
    `ccmslib`, not a row number
  - `prepare_params()` leaves the path of your own GNPS results alone. It
    renamed the file after the job, did not find it and went on without GNPS
    annotations. Output paths without a prefix (`results.tsv`) are kept, and a
    job name with an underscore is no longer repeated in them
  - `prepare_annotations_mztab()` splits pipe-separated `SML` summary rows only
    when no `SME` section is present, preventing duplicated `SME`-to-`SMF`
    mappings
  - `.score_query_pairwise()` evaluates entropy similarity before counting
    matched peaks so below-threshold candidate pairs skip peak-matching work
  - `.weight_bio_combine_spectral()` guards `best_csi == 1` against division by
    zero (`NaN`) for tied de novo candidates
  - `.weight_bio_blank_homonyms()` ignores missing sample genera instead of
    matching `NA`-genus rows or failing on logical `NA`
  - `enforce_global_m_consistency()` drops edges with `NA` neutral masses before
    graph clustering
  - `.count_isotopes()` caps the upper window at the run mass tolerance and
    requires strictly lighter precursor peaks so wide tolerances terminate
  - `.mass_of_adduct_losses()` divides neutral-loss masses by charge magnitude
    for multiply charged ions
  - `write_mztab()` and `.best_result_rows()` prefer `score_weighted_chemo` and
    fall back to legacy `score_final` when absent
  - mzTab-M import: every feature (SMF row) is read with its own m/z, adduct and
    abundances and is named by `SMF_ID`, or by the identifier it had before
    export; it was named by `SML_ID`, and all features of a summary row but the
    first were lost. Features files made from external mzTab-M files before
    should be read again
  - mzTab-M import: evidence goes to the features that refer to it, and only a
    measure declared as a spectral similarity is used as one
  - mzTab-M import: assays of one sample keep separate columns
  - mzTab-M merge: annotations are attached to the feature they were computed
    for (same identifier, m/z and retention time); isomers could be swapped
  - mzTab-M merge: evidence links, confidence measures and named annotations of
    the base file are kept, and scores of a previous TIMA run are replaced
  - mzTab-M export: `spectra_ref` is `ms_run[1]`. It showed the identifier of
    the library spectrum, now in `opt_global_candidate_spectrum_id`, as a
    spectrum of the run
  - mzTab-M export: a `|` in a name no longer makes two candidates, every
    candidate has its own neutral mass, KNApSAcK has its own prefix (it shared
    `C` with KEGG), JSON files keep the feature identifiers, libraries of
    predicted spectra have reliability 3 and SIRIUS spectral matches 2
  - Constants: 13C shift from AME2020, electron mass from CODATA 2022
- **Adduct harmonization and MS1 attribution**:
  - Folded neutral ammonia + proton notations (`[M+NH3+H]+`, `[M+H3N+H]+`,
    `[nM+H3N+H]+`) into canonical `[M+H4N]+` (`[nM+H4N]+`) and aligned carrier
    multiplicities (`[M+2H]2+` vs `[M+H2]2+`) with the configured adduct list
  - Unified canonical modifier order across `adduct_to_string()` and
    `canonicalize_adduct_notation()`: losses/deprotonations first, then neutral
    clusters, then positive charge carriers (e.g. `[M-H2O+H]+`, `[M+H2O+H]+`),
    with ammonium/loss reduction (`[M-H5NO+H4N]+ -> [M-H2O+H]+`)
  - Loss-based MS1 structure matches now require the candidate's molecular
    formula to contain the lost atoms (e.g. `[M-H3N+H]+` is rejected on
    nitrogen-free formulas)
  - `annotate_masses()` accepts a library match within either `tolerance_ppm` or
    `tolerance_dalton` (default `0.0025` Da = 10 ppm at `m/z` 250)
  - Intensity co-variance edges (`p < correlation_p_threshold` after
    Benjamini-Hochberg adjustment) reinforce `adduct_support` without dropping
    untested single-sample pairs
  - `build_universe_transition_tables()` always orients pairs from lighter to
    heavier adduct and supports single-adduct universes
  - `adduct_support` no longer counts a feature as its own neighbor
  - Applied exact `1 / |z|` isotope shift (`n_iso * 1.003355 / |z|`) in
    `calculate_mass_of_m()` and `calculate_mz_from_mass()`, enumerated mixed
    multivalent charge carriers (`+2`, `+3`) via integer charge balance, used
    tolerance-bounded consensus mode for component neutral mass `M`, replaced
    grid-quantized mass/RT bins in `mass_evidence` with bounded-diameter 1D
    clustering, and evaluated co-variance edges with one-sided Pearson
    correlation on `log10(intensity)`
  - Required explicit modifier presence in
    `score_modifier_relation_from_hypotheses()` so cluster and neutral-loss
    interpretations are not scored identically after algebraic cancellation
- **Ranking and filtering**:
  - The filtered tier keeps the `candidates_final` best-ranked candidates
  - Ranks are computed after deduplicating structures
  - User-defined spectral weight is respected when combining scores (was
    hardcoded to `0.3`)
  - Similarity and entropy columns are compared numerically rather than as
    strings
  - Taxon and chemical class names are matched as exact tokens rather than
    substrings (`Ara` no longer matches `Arabidopsis`)
  - High-evidence filtering uses anchor scores for cluster-promoted rows;
    `high_evidence` only toggles the `full` table (`filtered` and `mini` always
    filter to high evidence)
  - Default Biota biological score is capped at `1.0` (was `1.007276`)
  - Added helpers for per-row evidence `coverage`
    (`present_weight / weight_sum`, `compute_weighted_components()`), `na_prior`
    shrinkage, `"corroborated"` and `"noisy_or"` spectral score fusion, and
    SIRIUS Zodiac modulation; `spectral_fusion` (`"mean"`, `"corroborated"`,
    `"noisy_or"`) and `use_zodiac` are now wired through `weight_annotations()`,
    `prepare_params()`, CLI (`parse_cli_params()`), YAML defaults, and targets,
    and dead `weights_utils` branches were removed. Scored all 15 taxonomic
    ranks (including `infraorder`, `subfamily`, `subtribe`, `subgenus`,
    `subspecies`), weighted neighbor consistency in `clean_bio()` by edge
    similarity, used complete-linkage 1D RT clustering in
    `resolve_cross_rt_duplicate_candidates()`, and filtered trace sample
    attributions in `prepare_taxa()` via `min_rel_intensity`
- **Reliability, RNG, and error handling**:
  - Preserved the caller's `.Random.seed` in `create_components()` and
    `benchmark_taxize_spectra()`
  - Replaced silent `tryCatch()` fallback handlers in `get_params()`,
    `mztab_parser`, `process_smiles()`, and `sanitize_data_utils` with
    structured `tima_*_error` conditions
  - Hardened `src/gnps.c` against zero-byte allocations, degenerate peak inputs,
    and `longjmp`-with-live-`malloc` hazards (via `NULL`-returning allocation
    helpers and `R_ExecWithCleanup()`), added `check_mz_sorted_finite()`,
    `R_CheckUserInterrupt()`, `R_unload_tima()` scratch cleanup, and on-the-fly
    C-level `symmetric` all-pairs scoring, and hardened Python helpers
    (`inst/python/process_smiles.py`, `inst/python/gnps_portable_demo.py`) with
    `pytest` coverage
  - Fixed `C_parse_mgf_peaks()` so spectra starting with `NA` m/z values are
    correctly detected as unsorted before sorting
  - Fixed `complement_metadata_index()` to size newly added missing identifier
    columns from `nrow(df)` instead of `length(conn)`
  - Fixed `calculate_mass_of_m()` scalar fast-path guards for `NA` or
    non-character adduct inputs, and indexed parsed adduct components by
    position for lower allocation overhead
  - Aligned `is_spectrum_sanitized()` duplicate-peak boundary (`<=`) with
    `sanitize_spectrum_matrix()` and avoided redundant sorting/checking on
    already clean spectra
  - Hardened `src/gnps.c` tolerance/precursor finite checks, allocation-size
    arithmetic, and R function-pointer registration casts (`src/init.c`)
- **Masses and spectra**:
  - Applied signed electron-mass correction (`z * m_e`, CODATA 2022
    `ELECTRON_MASS_DALTONS`) consistently across `calculate_mass_of_m()`,
    `calculate_mz_from_mass()`, and spectral neutral-mass calculations
  - Separated `"cosine"` (unshifted direct cosine) from `"gnps"`
    (precursor-shifted modified cosine), passed actual precursor `m/z` for the
    GNPS neutral-loss shift during neutral-mass window matching in
    `annotate_spectra()`, and used adaptive per-community edge pruning and
    symmetric `min(N_source, N_target)` peak scaling in `create_components()`
  - `annotate_spectra()` and `create_edges_spectra()` warn once and return valid
    empty outputs instead of aborting when an MGF has no MS2 spectra; hardened
    `get_spectra_ids()` on 0-row `Spectra`
- **Inputs, parameters, and xrefs**:
  - Restored `feature_mz` and `feature_rt` in the final results tables
  - Updated `get_compounds_xrefs()` for the Bioregistry `wikidata.property` key
    rename
    ([bioregistry#2121](https://github.com/biopragmatics/bioregistry/pull/2121))
    with fallback to `wikidata`
  - MGF retention-time libraries read metadata directly so entries without
    fragment peaks or `PEPMASS` are kept, and `RTINSECONDS` is always converted
    from seconds
  - Fixed polarity filtering so `-1` and `10` are not matched as positive
  - `import_spectra()` only filters on `Spectrum_type` when that column exists
  - `prepare_params()` propagates the small-YAML mzMine path, BiGG path, and
    Biota weight; CLI `--ann-can-nei` and `--ann-can-sam` set
    `annotations.candidates.*`; step YAML files fall back per-step from
    `params/user` to `params/default`; quoted NPClassifier cache key `n:`
  - `get_organism_taxonomy_ott()` retains genus-level retry matches, avoids
    empty retries on shared OTT IDs, and returns a standard empty table when
    nothing matches
  - HMDB download warnings no longer overwrite the library with a placeholder;
    existing LOTUS files are kept when offline; `export_spectra_rds()` always
    writes its output; `summarize_results()` works without
    `annot_table_wei_chemo`; deterministic tie-breaking in C `qsort`

## Internal / performance

- Split the mass and adduct parsing core (`calculate_mass_of_m()`,
  `parse_adduct()`, and the explicit loss and cluster checks) into small helpers
  with no change in results, warnings, or log messages, and lowered the code
  complexity limit from 70 to 55
- Lifted the reference loader of `complement_metadata_structures()` out of its
  cache closure into a top-level function made of small readers, so it can be
  tested directly; the cache keeps only the key and the lookup
- Replaced the 14 `col_*` arguments of the internal spectra harmonizers with one
  validated column spec built once per library; `prepare_libraries_spectra()`
  keeps its arguments, and `harmonize_spectra()` is split into small stage
  helpers
- Split the long input and preparation steps (`create_edges()`,
  `prepare_annotations_mztab()`, `prepare_features_edges()`, `import_spectra()`,
  `process_smiles()`, `sanitize_metadata()`, and the top-intensity sample
  filter) into focused stage helpers with direct tests, with no change in
  results, written files, warnings, or log messages
- Split the long annotation and cleaning functions (`annotate_masses()`,
  `enforce_graph_adduct_consistency()`, the adduct simplification after
  modifiers, `weight_chemo()`, `resolve_cross_rt_duplicate_candidates()`, and
  `drop_cross_rt_duplicate_final_candidates()`) into stage helpers with direct
  tests, with no change in results
- Split the mzTab writer, reader, and validator: `write_mztab()` delegates to
  parameter, table and writer helpers, the metadata blocks are built from
  declarative key/value specs and lookup tables, the SME and SML table builders
  and the features reader use per-section helpers, and reference checks run one
  checker per reference kind; written files are byte-identical
- Eliminated cartesian join explosions and intermediate table copies in
  `clean_chemo()`, `summarize_results()`, and `annotate_masses()`, reducing peak
  memory ~9x on large feature tables
- Keyed `complement_metadata_structures()` reference cache on both file path and
  modification time
- Raised minimum CRAN dependency versions (`data.table`, `igraph`, `reticulate`,
  `targets`, and several suggested packages); Bioconductor minimums stay at the
  3.22 release so R oldrel keeps working
- Docker image now builds on Bioconductor 3.24 (R 4.6.2) and installs that
  release's packages instead of the previous one

# tima 2.13.0

## Breaking changes

- `sanitize_spectra()`: `cutoff` parameter now defaults to `NULL` (dynamic)
  instead of `0`
- `annotate_spectra()` / `create_edges_spectra()`: the misspelled `qutoff`
  parameter is deprecated; use `cutoff` instead
- `install()` is deprecated in favor of `install_tima()`
- `validate_install_inputs()` no longer accepts a `test` parameter
- `show_system_messages()` no longer accepts a `test` parameter
- `R.utils` moved from Imports to Suggests

## New features

- Added full mzTab-M support across import, preparation, and export:
  - `read_mztab()` imports mzTab-M into TIMA feature/spectra/metadata files
  - `prepare_annotations_mztab()` maps mzTab structural annotations to TIMA
    schema
  - `write_mztab()` exports TIMA weighted annotations to mzTab-M (including
    merge mode)

- Added mzTab-M validation hardening with schema-backed required columns and
  strict SME checks

- `annotate_spectra()` now reports forward and reverse dot product scores
  (`candidate_score_similarity_forward`, `candidate_score_similarity_reverse`)
  alongside the main similarity score. Forward considers only query peaks
  (normalized by all query and matched library intensities); reverse considers
  only library peaks (normalized by matched query and all library intensities).
  Both are computed in C for consistency with the GNPS scoring engine.

- Added support for additional NPClassifier and ClassyFire taxonomy caches in
  `prepare_libraries_sop_merged()`, allowing structures missing taxonomy in the
  merged libraries to be enriched from external cache files. Caches grow over
  time as library entries are written back.

- Added a new validation helper, see
  <https://taxonomicallyinformedannotation.github.io/tima/vignettes/articles/0-validating.html>

- Added [BiGG](https://bigg.ucsd.edu/) as SOP library

- Added basic isotopologues handling

- Added external identifiers to the final results (#142)

- Added NORMAN SUSPECT LIST DATA in silico spectral libraries

- Added multiple new sub-libraries and a new `tag` column

- Added mzmine annotation support

- Added Sirius spectral results support

- Added special "Biota" superdomain handling for shared core metabolism

- `annotate_masses()` now enforces graph-level adduct consistency across
  connected edge hypotheses (removing globally impossible combinations while
  preserving consistent exotic states) and canonicalizes adduct states by
  parsed/net summed modifications so reordered loss/cluster text forms are
  treated as equivalent

- `sanitize_spectra()` gained adaptive noise filtering:
  - Dynamic intensity thresholds (MAD-based, now default when `cutoff = NULL`)
  - Low noise removal targets repetitive instrumental artifacts

## Internal / performance

- Improved log and error messages
- More in-depth molecular sanitization
- Standardized error handling to use `cli::cli_abort()` in exported functions
- Replaced nested `ifelse()` in `format_bytes()` with `findInterval()`
- Fixed `1:n` patterns to use `seq_len()` for safety
- Updated the C implementation of the spectral similarity

## Bug fixes

- Fixed adduct annotation bug and harmonization
- Fixed recognition of uncommon negative charges
- Fixed `split_tables_sop()` collapsing numerically identical exact masses into
  `"mass1 $ mass2"` strings due to `clean_collapse()` treating them as different
  character values; now uses `resolve_numeric_or_na()` with floating-point
  tolerance
- Removed xlogp from the structure metadata (`str_met`) table: xlogp is
  stereo-sensitive (Crippen atom-typing can differ between stereoisomers), so it
  is no longer collapsed by `inchikey_no_stereo`; the per-SMILES value computed
  by `process_smiles()` in the annotation pipeline is used instead

## Documentation

- Startup message now uses `cli::cli_inform()`

## Data updates

- Updated to Massbank version `2025.10`
- Updated to MSnLib `v7`

# tima 2.12.0

## Breaking changes

- `.RDS` spectra are now stored more efficiently. To avoid errors, delete any
  `.RDS` files created before version `2.12.0`
- `tima_full()` has been deprecated in favor of `run_tima()`
- Updated minimal R version to `4.4.0` (and related Bioconductor dependencies)

## New features

- Added automatic retention time conversion (in minutes)
- Added a minimal output
- Added a parameter to limit the numbers of neighbors used for chemical
  consistency calculation (#193)
- Added MERLIN spectral libraries (#190)
- Added optional compound name from RT libraries
- Added `RDKit`-based structures processing through `reticulate` (#19)
- Introduced similarity method argument (entropy and GNPS for now)

## Bug fixes

- Fixed memory crashes in case of large number of ties, limiting to 7 with note
  (#216)

## Internal / performance

- Externalized spectral libraries preparation to
  [SpectRalLibRaRies](https://github.com/Adafede/SpectRalLibRaRies)
- Implemented GNPS similarity method in C
- Improved high confidence filtering
- Improved logs using `logger` (#189)
- Keep (only) the best molecular formula and canopus annotations from SIRIUS
- Reduced dependencies and moved some to `Suggests`
- Refactored adducts parsing to read adducts like `[M+H]+/[M]+`
- Refactored MS1 annotation step to work per sample (#194)
- Refactored tests
- Renamed some functions/utils for consistency
- Replaced `logger` with `lgr` for `covr` compatibility

## Documentation

- Switched documentation from `pkgdown` to `altdoc`

## Data updates

- New ISDB version with 1 million compounds (see
  <https://doi.org/10.5281/zenodo.14887271>)
- Updated to Massbank version `2025.05.1`

# tima 2.11.1 (unreleased)

- Added `SIRIUS` feature tables support (#185)
- Added `.rar` compression support for `SIRIUS` workspaces (#186)

# tima 2.11.0

- Added convenience function to change small parameters (#177)
- Added demo files download to the app
- Better packaging
- Improved documentation
- Fixed all CRAN warnings
- Fixed some edge cases in spectra import
- Reduced dependencies
- Reduced exports
- Removed `CompoundDb` dependency as it was causing too many issues
- Removed `pak` install and switched to `r-universe`
- Replaced internal functions by `Spectra` equivalents (#166)
- Shinylive version available at
  <https://taxonomicallyinformedannotation.github.io/tima-shinylive/>
- Simplified install and vignettes
- Switched from `base::lapply` to `purrr::map`

# tima 2.10.0

- Added alt text to vignettes
- Added the possibility to add internal libraries through the GUI (#159)
- Added the possibility to filter confident annotations only (#140)
- Added number of peaks in spectrum
- Brought back some older dependencies to be compatible with `oldrel`
- Changed package name, `usethis` update
- Clearer handling of SIRIUS scores (#146, #147)
- Exposed more parameters to the GUI (#159)
- Facilitated install, no need to clone the directory anymore
- Finally made it to the [r-universe](https://r-universe.dev/builds/)
- Fixed adducts and removed nitrogen rule
- Fixed number of matched peaks
- Improved imports
- Reduced warnings
- Updated benchmarking steps

# tima 2.9.6

- Added light-switch thanks to `pkgdown 2.1.0`.
- Attempt to simplify installation
- Fixed library/adducts confusion (#123)
- Fixed some incorrect adduct differences annotations
- Refactored adducts / neutral losses / dimers annotation to allow for more
  flexibility (#141, #144)

# tima 2.9.5

- Do not re-package if already the latest version
- SIRIUS 6 default and compatible (keeping SIRIUS 5 backward compatibility)
- Updated to Massbank version `2024.06`

# tima 2.9.4

- Automated update
- Added an option to remove ties (#134)
- Added some details for SIRIUS, added manual workspace addition (#132)
- Additional preprocessing (reduction) of noisy spectra
- Dependencies update
- Docker updates (#131)
- Handle cases when same (feature_id, mslevel) pairs are present within an MGF
  (#133)
- Improved documentation
- New working directory at `$HOME/.tima`
- Updated R and Bioconductor versions

# tima 2.9.3

- Allowed for SIRIUS jobs containing only summaries
- Allowed for underscores in job pattern
- Changed some default values (less stringent)
- Dependencies update
- Migrated app testing to `shinytest2`
- Removed further some inconsistent MS1 annotations
- Removed tests dependencies by default

# tima 2.9.2

- Added Nitrogen rule to filter out some annotations
- Better handling of partial downloads (#118)
- Dependencies update (mainly `targets 1.5.1`, will invalidate previous targets)
- Fixed some port issues in Shiny (#122)
- Removed completely empty columns from final output to avoid confusion (#120)

# tima 2.9.1

- Added [Waystation](https://software.library.caltech.edu/waystation/) action
- Added structures from spectral libraries to SOP library (#113)
- Exposed all parameters (#107, #108)
- Fixed for Zenodo API
- HMDB structures support
- Optimized grep/gsub by adding `perl=TRUE` or `fixed=TRUE`
- Updated to Massbank version `2023.11`
- Updated SIRIUS preparation (#74, #115)

# tima 2.9.0

- Added compounds names as parameter
- Added MassBank spectral library (#77)
- Allowed files outside `data/source` (#89)
- Added RT library as annotation library (#86)
- Better handling of download errors
- Fixed Docker mount path
- Improved naming (#91)
- Internal variables refactoring
- Multiple Shiny fixes and tests addition (#60)
- Multiple fixes (#71, #81, #82)
- New adducts (#79, #80)
- Refactored adducts, clusters and neutral losses
- Refactored biological and chemical score
- Refactored RT matching (#76)
- Refactored Sirius scores (#92)
- Removed GNPS dependency by default

# tima 2.8.2

- Added spectral entropy
- Added MS1 only possibility
- Added Fluorine adduct
- Changed from pbmclapply to pblapply
- Documentation improvement
- Fixed empty chemical classes
- Fixed not classified taxa
- GitHub Actions improvement
- [renv](https://rstudio.github.io/renv/index.html) removal
- Performance improvement by replacing the [tidyverse](https://tidyverse.org/)
  by the [fastverse](https://fastverse.org/) (in progress)
- Reduced warnings (CRAN and jscpd)

# tima 2.8.1

- Adapted tests
- Added `retry` parameter to `get_organism_taxonomy_ott`
- Dependencies update
- Minor fixes
- Moved `/params` and `paths.yaml` to `/inst` as more standard. (see
  <https://r-pkgs.org/misc.html#other-directories>)
- Performance improvement by replacing the [tidyverse](https://tidyverse.org/)
  by the [fastverse](https://fastverse.org/) (in progress)
- Replaced `extdata` loading

# tima 2.8.0

- Added GUI prototype
- Started using [renv](https://rstudio.github.io/renv/index.html)

# tima 2.7.4

- Clearer vocabulary
- ECMDB support
- Edges (mass and spectra-based) and components are generated if not present.
- Fixed case when no GNPS job ID
- Further [Targets](https://books.ropensci.org/targets/) improvements
- Lot of fixes
- Parameters refactoring
- Re-introduced Classyfire support.
- Retention time matching additionally to MS2 if RT present in library
- Steps refactoring

# tima 2.7.3

- Improved calculations over redundant formulas
- Minor fixes
- Parameters refactoring
- Spectral matching update (see
  <https://github.com/rformassspectrometry/MetaboAnnotation/issues/93>)
- [Targets](https://books.ropensci.org/targets/) implementation

# tima 2.7.2

- Benchmark update (including negative mode)
- Improved parameters documentation
- Minor fixes
- Spectral comparison + intensity filtering update
- Switched r-base Docker image to bioconductor with ARM support

# tima 2.7.1

- Added MONA helpers
- Added parallelization on process_spectra
- Added sqlite storing for spectra
- Improved code documentation
- Improved testing time
- Minor fixes

# tima 2.7.0

- Added HMDB helpers for both taxo and ISDB
- Added MS2 annotation capability (kudos @jorainer for the awesome *Spectra*
  suite)
- Minor fixes

# tima 2.6.0

- Added Docker container
- Changed data architecture
- Minor fixes

# tima 2.5.6

- Dependencies removal (e.g. metabo-store)
- Minor fixes
- Partial functions cleanup

# tima 2.5.5

- Automation and parameters improvement
- Minor fixes

# tima 2.5.4

- Minor fixes
- Metadata completion improvement
- Molecular formula and adducts formalism improvement

# tima 2.5.3

- Imports improvements
- LOTUS update

# tima 2.5.2

- Packaging improvements

# tima 2.5.1

- Improved support for SIRIUS (with new summaries)

# tima 2.5.0

- LOTUS update
- Minor fixes

# tima 2.4.0

- Added chemical names and xlogp to output (#33)
- Added support for case when no consensus is found (#30)
- Improved output (#34)
- Minor fixes

# tima 2.3.0

- Added support for annotation without MN (#28)
- Added support for multi tool annotations (#27)
- Added support for classical MN GNPS jobs (#25)
- Added support for new version of LOTUS
- General improvements for manual inputs
- Improved tests code coverage
- Minor fixes
- Updated adducts

# tima 2.2.2

- Additional benchmark figure ([Candidates
  distribution](https://taxonomicallyinformedannotation.github.io/tima/vignettes/articles/IV-benchmarking.html#candidates-distribution))
- Minor fixes

# tima 2.2.1

- Minor version name fixes

# tima 2.2.0

- Added benchmark
  ([here](https://taxonomicallyinformedannotation.github.io/tima/vignettes/articles/IV-benchmarking.html))
- Various fixes

# tima 2.1.0

- Fixes, deletion of binary dependencies.

# tima 2.0.0

- Initial version.
