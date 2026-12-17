# Shiny UI parameter tabs (Annotations, MS, Organisms, Names, Weights, Options)

.ui_tab_annotations <- function() {
  shiny::tabPanel(
    title = "Annotations",
    shiny::h3("Annotations-related parameters"),
    shiny::sliderInput(
      inputId = "ann_can_bes",
      label = "Best percentile threshold for candidates",
      min = 0.0,
      max = 1.0,
      value = 0.0,
      step = 0.05,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Percentile threshold for selecting top candidates within each feature.",
        "Keeps candidates with scores >= percentile * max_score.",
        "0.9 keeps candidates with scores >= 90% of the maximum score (top 10%).",
        "This ensures mini and filtered outputs have the same row counts.",
        "Lower values (e.g., 0.8) = more candidates, higher values (e.g., 0.95) = fewer candidates."
      )),
    shiny::sliderInput(
      inputId = "ann_can_fin",
      label = "Number of final candidates",
      min = 1L,
      max = 500L,
      value = 1L,
      step = 1L,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Number of final candidates to consider.",
        "For 12 candidates, with 10, only the first 10 will be kept.",
        "This can end to more than n candidates, if some are ex aequo."
      )),
    shiny::sliderInput(
      inputId = "ann_can_nei",
      label = "Number of neighbors to keep per feature",
      min = 1L,
      max = 100L,
      value = 16L,
      step = 1L,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Number of neighbors to keep per feature.",
        "This affects chemical consistency calculation.",
        "In case you have many edges, helps reducing the memory load."
      )),
    shiny::sliderInput(
      inputId = "ann_can_sam",
      label = "Number of samples to keep per feature",
      min = 1L,
      max = 5L,
      value = 1L,
      step = 1L,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Only has impact if you provided a metadata file in the `Files` panel.",
        "In this case, it will take the intensity matrix of your features",
        "and attribute the n samples where the highest intensity",
        "was observed as source to your features.",
        "Useful when your experiment contains different biological sources.",
        "As the samples where the measured intensity is the highest are also the ones",
        "with higher likelihood of the corresponding compounds being isolated,",
        "the number of samples can be kept low."
      )),
    shiny::checkboxInput(
      inputId = "ann_ms1only",
      label = "Erase MS2 results and keep MS1 only",
      value = FALSE
    ) |>
      .with_help(c(
        "Option to erase MS2 results.",
        "Usually not needed, for benchmarking mainly."
      )),
    shiny::sliderInput(
      inputId = "ann_thr_con",
      label = "Minimal consistency score (chemical) to consider a class",
      min = 0,
      max = 1,
      value = 0.0,
      step = 0.05,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Minimal consistency score (chemical) to consider a class.",
        "Everything below will be considered as not consistent."
      )),
    shiny::sliderInput(
      inputId = "ann_thr_ms1_bio",
      label = "Minimal biological score to keep MS1 only annotation",
      min = 0,
      max = 1,
      value = 0.0,
      step = 0.05,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Minimal biological score to keep an MS1 candidate.",
        "Everything below will be discarded (see below).",
        "Check the sub-scores and weights in the `weights` panel."
      )),
    shiny::sliderInput(
      inputId = "ann_thr_ms1_che",
      label = "Minimal chemical score to keep MS1 only annotation",
      min = 0,
      max = 1,
      value = 0.0,
      step = 0.1,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Minimal chemical score to keep an MS1 candidate.",
        "Everything below will be discarded (see below).",
        "Check the sub-scores and weights in the `weights` panel."
      )),
    shiny::selectInput(
      inputId = "ann_thr_ms1_con",
      label = "Condition to be used to retain candidates",
      choices = c("AND", "OR"),
      selected = "OR"
    ) |>
      .with_help(c(
        "If an MS1 candidate has a bio score of 1, a chem score of 0.25",
        "the above thresholds set at 0.3 and 0.3 respectively",
        "keeps it if the condition is `OR` but discard it if `AND`."
      )),
    shiny::checkboxInput(
      inputId = "ann_ms2_app",
      label = "Perform matching without precursor? (can be very long)",
      value = FALSE
    ) |>
      .with_help(c(
        "Corresponds to variable dereplication.",
        "Then, precursors masses are disregarded during matching.",
        "Allows to find (incorrect) analogs.",
        "Takes a lot of time."
      )),
    shiny::selectInput(
      inputId = "sim_met_ann",
      label = "Similarity method (annotation)",
      choices = c("entropy", "gnps"),
      selected = "gnps"
    ) |>
      .with_help(c(
        "Similarity method to be used.",
        "Entropy is faster."
      )),
    shiny::sliderInput(
      inputId = "sim_thr_ann",
      label = "Minimal similarity score (annotation)",
      min = 0,
      max = 1,
      step = 0.05,
      value = 0.0,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Minimum similarity score between spectra.",
        "To keep MS2 annotation."
      )),
    shiny::selectInput(
      inputId = "sim_met_edg",
      label = "Similarity method (edges)",
      choices = c("entropy", "gnps"),
      selected = "gnps"
    ) |>
      .with_help(c(
        "Similarity method to be used.",
        "Entropy is faster."
      )),
    shiny::sliderInput(
      inputId = "sim_thr_edg",
      label = "Minimal similarity score (edges)",
      min = 0,
      max = 1,
      step = 0.05,
      value = 0.1,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Minimum similarity score between spectra.",
        "To keep MS2 similarity edge."
      )),
    shiny::sliderInput(
      inputId = "sim_thr_mat",
      label = "Minimal matched peaks (edges)",
      min = 0,
      max = 100,
      step = 1,
      value = 1,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Minimum number of matched peaks between spectra.",
        "To keep MS2 similarity edge."
      ))
  )
}

.ui_tab_ms <- function() {
  shiny::tabPanel(
    title = "MS",
    shiny::h3("MS-related parameters"),
    shiny::selectInput(
      inputId = "ms_pol",
      label = "Polarity used",
      choices = c("pos", "neg"),
      selected = "pos"
    ) |>
      .with_help("Polarity of the MS experiment."),
    shiny::sliderInput(
      inputId = "ms_thr_ms2_int",
      label = "Intensity threshold for MS2",
      min = 0,
      max = 1E4,
      value = 0,
      ticks = FALSE
    ) |>
      .with_help(c(
        "MS2 intensity threshold.",
        "Fragments below this threshold will be removed from spectra."
      )),
    shiny::numericInput(
      inputId = "ms_thr_ms2_min_fragments",
      label = "Minimum number of fragments",
      min = 1,
      max = 10,
      value = 2,
      step = 1
    ) |>
      .with_help(c(
        "Minimum number of fragment peaks a spectrum must have",
        "after cleaning to be retained.",
        "Spectra with fewer peaks are discarded."
      )),
    shiny::sliderInput(
      inputId = "ms_tol_mas_ppm_ms1",
      label = "Relative mass tolerance for MS1 in ppm",
      min = 0.1,
      max = 20,
      value = 10,
      ticks = FALSE
    ) |>
      .with_help("Mass tolerance (in ppm) used for MS1 annotation."),
    shiny::sliderInput(
      inputId = "ms_tol_mas_dal_ms1",
      label = "Absolute mass tolerance for MS1 in Dalton",
      min = 0.005,
      max = 0.02,
      value = 0.01,
      ticks = FALSE
    ) |>
      .with_help("Mass tolerance (in Da) used for MS1 annotation."),
    shiny::sliderInput(
      inputId = "ms_tol_mas_ppm_ms2",
      label = "Relative mass tolerance for MS2 in ppm",
      min = 0.1,
      max = 20,
      value = 10,
      ticks = FALSE
    ) |>
      .with_help("Mass tolerance (in ppm) used for MS2 annotation."),
    shiny::sliderInput(
      inputId = "ms_tol_mas_dal_ms2",
      label = "Absolute mass tolerance for MS2 in Dalton",
      min = 0.005,
      max = 0.02,
      value = 0.01,
      ticks = FALSE
    ) |>
      .with_help("Mass tolerance (in Da) used for MS2 annotation."),
    shiny::sliderInput(
      inputId = "ms_tol_rt_add",
      label = "Retention time tolerance for adducts annotation in minutes",
      min = 0.005,
      max = 0.1,
      value = 0.05,
      ticks = FALSE
    ) |>
      .with_help(
        "Retention time tolerance (minutes) used for adducts annotation."
      ),
    shiny::sliderInput(
      inputId = "ms_tol_rt_lib",
      label = "Retention time tolerance for library annotation in minutes",
      min = 0.005,
      max = 0.2,
      value = 0.1,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Retention time tolerance (minutes) used for library annotation.",
        "If no experimental library is given, does not impact results."
      )),
    shiny::checkboxGroupInput(
      inputId = "ms_add_pos",
      label = "List of adducts to be used in positive",
      choices = c(
        "[M+H3]3+",
        "[M+Fe]3+",
        "[M+H2]2+",
        "[M+H8N2]2+",
        "[M+Na2]2+",
        "[M+K2]2+",
        "[M+Cu2]2+",
        "[M+Mg]2+",
        "[M+Ca]2+",
        "[M+Fe]2+",
        "[M]+",
        "[M+H]+",
        "[M+H4N]+",
        "[M+Na]+",
        "[M+K]+",
        "[M+Cu]+",
        "[2M+Mg]2+",
        "[2M+Ca]2+",
        "[2M+Fe]2+",
        "[2M+H]+",
        "[2M+H4N]+",
        "[2M+Na]+",
        "[2M+K]+",
        "[2M+Cu]+"
      ),
      selected = c(
        "[M+H2]2+",
        "[M+H]+",
        "[M+H4N]+",
        "[M+Na]+",
        "[M+K]+",
        "[2M+H]+"
      )
    ) |>
      .with_help(.issue_helper("adduct")),
    shiny::checkboxGroupInput(
      inputId = "ms_add_neg",
      label = "List of adducts to be used in negative",
      choices = c(
        "[M-H3]3-",
        "[M-H2]2-",
        "[M]-",
        "[M-H]-",
        "[M+F]-",
        "[M+Cl]-",
        "[M+Br]-",
        "[2M-H]-",
        "[3M-H]-"
      ),
      selected = c("[M-H2]2-", "[M-H]-", "[2M-H]-")
    ) |>
      .with_help(.issue_helper("adduct")),
    shiny::checkboxGroupInput(
      inputId = "ms_clu",
      label = "List of clusters to be used",
      choices = .CLUSTER_CHOICES,
      selected = setdiff(
        .CLUSTER_CHOICES,
        c("C2H7NO2", "C2H3NaO2", "C2H3KO2", "H2PO4")
      )
    ) |>
      .with_help(.issue_helper("cluster")),
    shiny::checkboxGroupInput(
      inputId = "ms_sol",
      label = "List of solvents to be used",
      choices = c("H2O", "CH4O", "C2H3N", "C2H6O", "C3H8O", "C2H6OS"),
      selected = c("C2H3N")
    ) |>
      .with_help(c(
        "Solvent modifiers are configured separately from cluster modifiers.",
        "Keep this list aligned with the annotate_masses YAML defaults."
      )),
    shiny::checkboxGroupInput(
      inputId = "ms_neu",
      label = "List of neutral losses to be used",
      choices = .NEUTRAL_LOSS_CHOICES,
      selected = setdiff(.NEUTRAL_LOSS_CHOICES, .UNSELECTED_NEUTRAL_LOSSES)
    ) |>
      .with_help(.issue_helper("neutral loss"))
  )
}

.ui_tab_organisms <- function() {
  shiny::tabPanel(
    title = "Organisms",
    shiny::h3("Organisms-related parameters"),
    shiny::textInput(
      inputId = "org_tax",
      label = "OPTIONAL. Force all features to be attributed to a taxon\n          (e.g. Gentiana lutea)",
      value = NULL
    ) |>
      .with_help(c(
        "You have to input the scientific name of your taxon.",
        "Will be used for the weighting of your annotations",
        "Example: Gentiana lutea",
        "Example for multiple ones: Gentiana lutea|Swertia chirayta",
        "All features will be attributed to this source.",
        "For finer attribution,\n              you need to provide a metadata file in the `Files` panel."
      )),
    shiny::checkboxInput(
      inputId = "org_fil_mod",
      label = "Filter library to restrict it to a\n          portion of organisms only",
      value = FALSE
    ) |>
      .with_help(c(
        "If you want, you can restrict your\n              structure-organism pairs library",
        "to given taxa only.",
        "We do not advise doing so, but you are free to."
      )),
    shiny::selectInput(
      inputId = "org_fil_lev",
      label = "Level at which the library will be filtered",
      choices = c(
        "domain",
        "phylum",
        "class",
        "order",
        "family",
        "tribe",
        "genus",
        "species",
        "varietas"
      ),
      selected = "phylum"
    ),
    shiny::textInput(
      inputId = "org_fil_val",
      label = "Value to be applied for filtering",
      value = "Streptophyta"
    ) |>
      .with_help(c(
        "You can also provide multiple values.",
        "Example, if you want to get a bitter library:",
        "`Simaroubaceae|Gentianaceae`"
      ))
  )
}

.ui_tab_names <- function() {
  shiny::tabPanel(
    title = "Names",
    shiny::h3("Variable names parameters"),
    shiny::textInput(
      inputId = "names_adduct",
      label = "Name of `adduct` variable in the input",
      value = "best ion"
    ) |>
      .with_help(c(
        "Name of the `adduct` column in your features file.",
        "The default corresponds to the default in mzmine.",
        "If using SLAW, please input 'annotation'"
      )),
    shiny::textInput(
      inputId = "names_features",
      label = "Name of `feature IDs` variable in the input",
      value = "row ID"
    ) |>
      .with_help(c(
        "Name of the `feature id` column in your features file.",
        "The default corresponds to the default in mzmine.",
        "If using SLAW, please input 'slaw_id'"
      )),
    shiny::textInput(
      inputId = "names_filename",
      label = "Name of `filename` variable in the input",
      value = "filename"
    ) |>
      .with_help(c(
        "Name of the `file name` column in your metadata file.",
        "The default is filename.",
        "If using Sequencer, please input 'Sample Name'"
      )),
    shiny::checkboxInput(
      inputId = "names_extension",
      label = "The file(s) extension is present in the sample name",
      value = TRUE
    ) |>
      .with_help(c(
        "Uncheck the box if you removed the files extensions",
        "of your file in the features file",
        "The default corresponds to the default in mzmine."
      )),
    shiny::textInput(
      inputId = "names_compound_name",
      label = "Name of `compound name` variable in the input",
      value = NULL
    ) |>
      .with_help("Name of the `inchikey` column in your file."),
    shiny::textInput(
      inputId = "names_inchikey",
      label = "Name of `inchikey` variable in the input",
      value = "inchikey"
    ) |>
      .with_help("Name of the `inchikey` column in your file."),
    shiny::textInput(
      inputId = "names_precursor",
      label = "Name of `precursor m/z` variable in the input",
      value = "row m/z"
    ) |>
      .with_help(c(
        "Name of the `precursor m/z` column in your features file.",
        "The default corresponds to the default in mzmine.",
        "If using SLAW, please input 'mz'"
      )),
    shiny::textInput(
      inputId = "names_rt",
      label = "Name of `retention time` variable in the feature table",
      value = "row retention time"
    ) |>
      .with_help(c(
        "Name of the `retention time` column in your features file.",
        "The default corresponds to the default in mzmine.",
        "If using SLAW, please input 'rt'",
        "Assumed to be in minutes."
      )),
    shiny::textInput(
      inputId = "names_rt_2",
      label = "Name of `retention time` variable in the rt library",
      value = "rt"
    ) |>
      .with_help(
        "Name of the `retention time` column in your rt library file."
      ),
    shiny::textInput(
      inputId = "names_smiles",
      label = "Name of `SMILES` variable in the input",
      value = "smiles"
    ) |>
      .with_help("Name of the `SMILES` column in your file."),
    shiny::textInput(
      inputId = "names_source",
      label = "Name of `source IDs` variable in the input",
      value = "CLUSTERID1"
    ) |>
      .with_help(c(
        "Name of the `source id` column in your edges file.",
        "The default corresponds to the default in GNPS."
      )),
    shiny::textInput(
      inputId = "names_target",
      label = "Name of `target IDs` variable in the input",
      value = "CLUSTERID2"
    ) |>
      .with_help(c(
        "Name of the `target id` column in your edges file.",
        "The default corresponds to the default in GNPS."
      )),
    shiny::textInput(
      inputId = "names_taxon",
      label = "Name of `taxon name` variable in the input",
      value = "ATTRIBUTE_species"
    ) |>
      .with_help(c(
        "Name of the `taxon name` column in your edges file.",
        "The default corresponds to the default in GNPS."
      )),
    shiny::h3("MGF names parameters"),
    .mgf_name_inputs()
  )
}

.ui_tab_weights <- function() {
  shiny::tabPanel(
    title = "Weights",
    shiny::h3("Weights-related parameters"),
    shiny::sliderInput(
      inputId = "wei_glo_bio",
      label = "Weight for the biological part",
      min = 0,
      max = 1,
      value = 0.500,
      step = 0.001,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Weight attributed to the biological score.",
        "Depends on the organism you are studying, and how specialized its metabolome is.",
        "Also depends if you favor novelty over previous knowledge.",
        "We advise this value to be high."
      )),
    shiny::sliderInput(
      inputId = "wei_glo_che",
      label = "Weight for the chemical part",
      min = 0,
      max = 1,
      value = 0.166,
      step = 0.001,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Weight attributed to the chemical score.",
        "We advise this value to be low.",
        "Current chemical taxonomies do not perform well."
      )),
    shiny::sliderInput(
      inputId = "wei_glo_spe",
      label = "Weight for the spectral part",
      min = 0,
      max = 1,
      value = 0.333,
      step = 0.001,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Weight attributed to the spectral score.",
        "Depends on the quality of your spectra.",
        "We advise this value to be medium to high."
      )),
    .bio_weight_sliders(),
    shiny::sliderInput(
      inputId = "wei_bio_16",
      label = "Score for a biological Biota match",
      min = 0,
      max = 1,
      value = 1,
      step = 0.001,
      ticks = FALSE
    ) |>
      .with_help(c(
        "Score for a `Biota` match.",
        "This is a special value."
      )),
    .chemo_weight_sliders()
  )
}

.ui_tab_options <- function() {
  shiny::tabPanel(
    title = "Options",
    shiny::h3("Options parameters"),
    shiny::checkboxInput(
      inputId = "compounds_names",
      label = "Compound names",
      value = FALSE
    ) |>
      .with_help(c(
        "If ticked, compounds names will be reported.",
        "This will require much more memory, as they are the longest strings."
      )),
    shiny::checkboxInput(
      inputId = "high_evidence",
      label = "High evidence only",
      value = TRUE
    ) |>
      .with_help(c(
        "The filtered and mini tables always report high-evidence compounds only.",
        "If ticked, the full table is restricted to them too. Untick it for more coverage in the full table."
      )),
    shiny::checkboxInput(
      inputId = "remove_ties",
      label = "Remove ties",
      value = FALSE
    ) |>
      .with_help(c(
        "If checked, only one of the candidates with the exact same score will be kept randomly.",
        "Not advised, but here for convenience."
      )),
    shiny::selectInput(
      inputId = "rt_unit",
      label = "Features retention time unit",
      choices = c("auto", "minutes", "seconds"),
      selected = "auto"
    ) |>
      .with_help(c(
        "Unit of the retention time column in the raw features table.",
        "Use `auto` to detect automatically, or set `minutes` or `seconds` explicitly for short runs."
      )),
    shiny::checkboxInput(
      inputId = "summarize",
      label = "summarize results to one row per feature",
      value = FALSE
    ) |>
      .with_help(c(
        "If checked, the output will be a Cytoscape-ready table,",
        "with multiple candidates per line, separated by pipes (|).",
        "If unchecked, will output multiple lines per features (one per candidate)."
      )),
    shiny::checkboxInput(
      inputId = "force",
      label = "Do not use it!",
      value = FALSE
    ) |>
      .with_help(c(
        "Really, do not use it.",
        "Corresponds to a `--force` parameter, allowing for crazy things that can crash.",
        "Really, do not use it."
      ))
  )
}
