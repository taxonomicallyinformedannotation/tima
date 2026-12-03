# Shiny UI header and input/library/GNPS tabs

.ui_header <- function() {
  shiny::div(
    id = "header",
    shiny::h1("Taxonomically Informed Metabolite Annotation"),
    shiny::h4(
      "This app helps performing TIMA as described in the",
      shiny::a(
        href = "https://taxonomicallyinformedannotation.github.io/tima",
        "following documentation"
      )
    ),
    shiny::strong(
      shiny::span("Created by "),
      shiny::a("Adriano Rutz", href = "https://adafede.github.io/"),
      shiny::HTML("&bull;"),
      shiny::a(
        "Main publication",
        href = "https://doi.org/10.3389/fpls.2019.01329"
      ),
      shiny::HTML("&bull;"),
      shiny::span("Code"),
      shiny::a(
        "on GitHub",
        href = "https://github.com/taxonomicallyinformedannotation/tima"
      )
    )
  )
}

.ui_tab_files <- function() {
  shiny::tabPanel(
    title = "Files",
    shiny::h3("Required files"),
    shiny::div(
      shiny::fileInput(
        inputId = "fil_spe_raw",
        label = "MGF file (optional if mzTab is provided)",
        accept = ".mgf"
      ),
      shiny::downloadButton(
        outputId = "demo_spe",
        "Download example spectra"
      )
    ) |>
      .with_help(c(
        "The MGF file containing your spectra.",
        "Should be located in `data/source`.",
        "Reason therefore is to find it in the future."
      )),
    shiny::div(
      shiny::fileInput(
        inputId = "fil_fea_raw",
        label = "Features table (optional if mzTab is provided)",
        accept = .TABULAR_ACCEPT
      ),
      shiny::downloadButton(
        outputId = "demo_fea",
        "Download example features"
      )
    ) |>
      .with_help(c(
        "The csv or tsv file containing your features",
        "Should be located in `data/source`.",
        "Reason therefore is to find it in the future."
      )),
    shiny::div(
      shiny::fileInput(
        inputId = "fil_met_raw",
        label = "Metadata table (mandatory if no taxon name)",
        accept = .TABULAR_ACCEPT
      ),
      shiny::downloadButton(
        outputId = "demo_met",
        "Download example metadata"
      )
    ) |>
      .with_help(c(
        "The csv or tsv file containing the metadata of your experiment.",
        "Should be located in `data/source`.",
        "Reason therefore is to find it in the future.",
        "Do not forget to change the `name` in the corresponding tab."
      )),
    shiny::fileInput(
      inputId = "fil_ann_raw_mzm",
      label = "mzmine annotations (optional)",
      accept = ".csv"
    ) |>
      .with_help(c(
        "Optional mzmine annotation file",
        "Should be located in `data/interim`.",
        "Reason therefore is to find it in the future."
      )),
    shiny::fileInput(
      inputId = "fil_ann_raw_sir",
      label = "SIRIUS project space (optional)",
      accept = ".zip"
    ) |>
      .with_help(c(
        "The compressed directory containing the SIRIUS project space.",
        "Should be located in `data/interim`.",
        "Reason therefore is to find it in the future."
      )),
    shiny::fileInput(
      inputId = "fil_mzt_raw",
      label = "mzTab-M file (optional - replaces features, spectra, and metadata)",
      accept = c(".mztab", ".json")
    ) |>
      .with_help(c(
        "An mzTab-M (v2.0.0) file with quantification and/or annotation data.",
        "Accepted formats: plain-text .mztab and JSON (.json for rmzTabM,",
        "Progenesis QI, and MetaboScape exports).",
        "When provided, the feature table, spectra, and metadata are",
        "automatically derived from this file.",
        "Additional files uploaded above override the corresponding",
        "mzTab-M-derived output (e.g. a custom MGF overrides proxy spectra).",
        "Should be placed in `data/source` for reproducibility."
      )),
    shiny::selectInput(
      inputId = "too_sir_ver",
      label = "SIRIUS version",
      choices = c(5, 6),
      selected = 6
    ) |>
      .with_help(c(
        "The SIRIUS version used.",
        "We highly recommend 6, the default."
      )),
    shiny::numericInput(
      inputId = "too_sir_max_analog_abs_mz_error",
      label = "Max abs m/z error for SIRIUS analog hits (Da)",
      value = 0.01,
      min = 0,
      step = 0.001
    ) |>
      .with_help(c(
        "Filters SIRIUS spectral analog candidates by absolute precursor m/z deviation.",
        "Only analogs with |mz_error| <= this threshold are kept.",
        "Set a larger value to keep more analog candidates."
      )),
    shiny::textInput(
      inputId = "fil_pat",
      label = .label_mandatory("Pattern to identify your job locally"),
      value = "example"
    ) |>
      .with_help(c(
        "Name of your job.",
        "All intermediate steps will use this pattern.",
        "For example, the corresponding SIRIUS results will be named:",
        "`yourPattern_sirius`."
      ))
  )
}

.ui_tab_libraries <- function() {
  shiny::tabPanel(
    title = "Libraries (optional)",
    shiny::h3("Additional personal libraries"),
    shiny::h4("Temporal (retention time)"),
    shiny::fileInput(
      inputId = "lib_tmp_exp_csv",
      label = "Experimental (CSV)",
      accept = .TABULAR_ACCEPT,
      multiple = TRUE
    ) |>
      .with_help(c(
        "A TSV of retention times.",
        "The default column names are `rt`, `smiles`, `inchikey`.",
        "Do not forget to adapt the names parameters if needed.",
        "Do not forget to fill down seconds or minutes below."
      )),
    shiny::fileInput(
      inputId = "lib_tmp_is_csv",
      label = "In silico (CSV)",
      accept = .TABULAR_ACCEPT,
      multiple = TRUE
    ) |>
      .with_help(c(
        "A TSV of retention times.",
        "The default column names are `rt`, `smiles`, `inchikey`.",
        "Do not forget to adapt the names parameters if needed.",
        "Do not forget to fill down seconds or minutes below."
      )),
    shiny::h4("Spectral"),
    shiny::fileInput(
      inputId = "lib_spe_mgf",
      label = "MGF",
      accept = ".mgf",
      multiple = TRUE
    ) |>
      .with_help(c(
        "An MGF containing reference spectra.",
        "If it contains retention times, they will also be used.",
        "Do not forget to fill down seconds or minutes below."
      )),
    shiny::textInput(
      inputId = "names_libraries",
      label = "Name of the library",
      value = "internal"
    ) |>
      .with_help(
        "Name of the library. Related content will be identified with this name."
      ),
    shiny::selectInput(
      inputId = "uni_rt",
      label = "Retention time unit",
      choices = c("seconds", "minutes"),
      selected = "seconds"
    ) |>
      .with_help(c(
        "Unit of the retention time.",
        "Must be `seconds` or `minutes`."
      ))
  )
}

.ui_tab_gnps <- function() {
  shiny::tabPanel(
    title = "GNPS (optional)",
    shiny::h3("GNPS parameters"),
    shiny::textInput(
      inputId = "gnps_id",
      label = "GNPS job ID",
      value = NULL
    ) |>
      .with_help(c(
        "Your GNPS job ID.",
        "If you provide one, all files will be taken from there.",
        "You still need to provide a path for
              where we will store the files,",
        "in case your GNPS job gets deleted for you to find them back.",
        "Annotations will also be downloaded."
      )),
    shiny::selectInput(
      inputId = "gnps_workflow",
      label = "Workflow used within GNPS",
      choices = c("classical", "fbmn"),
      selected = "fbmn"
    ) |>
      .with_help("We advise `fbmn`, but we also support `classical` jobs.")
  )
}
