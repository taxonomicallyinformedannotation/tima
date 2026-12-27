# Shiny UI helpers and option tables

.label_mandatory <- function(label) {
  shiny::tagList(label, shiny::span("*", class = "mandatory_star"))
}

.with_help <- function(elem, content) {
  shinyhelper::helper(elem, type = "inline", content = content)
}

.TABULAR_ACCEPT <- c(
  ".csv",
  ".tsv",
  ".csv.gz",
  ".tsv.gz",
  ".csv.zip",
  ".tsv.zip"
)

.issue_helper <- function(kind) {
  c(
    "Choose wisely.",
    sprintf("If a very important %s everyone should have is missing,", kind),
    "please open an issue at:",
    as.character(
      shiny::tags$a(
        "https://github.com/taxonomicallyinformedannotation/tima/issues",
        href = "https://github.com/taxonomicallyinformedannotation/tima/issues"
      )
    )
  )
}

.ADDUCT_CHOICES_POS <- c(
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
)

.ADDUCT_CHOICES_NEG <- c(
  "[M-H3]3-",
  "[M-H2]2-",
  "[M]-",
  "[M-H]-",
  "[M+F]-",
  "[M+Cl]-",
  "[M+Br]-",
  "[2M-H]-",
  "[3M-H]-"
)

.CLUSTER_CHOICES <- c(
  "H4ClN",
  "NaCl",
  "ClK",
  "CH2O2",
  "CH5NO2",
  "CHNaO2",
  "CHKO2",
  "C2H4O2",
  "C2H7NO2",
  "C2H3NaO2",
  "C2H3KO2",
  "H2PO4",
  "C2HF3O2"
)

.NEUTRAL_LOSS_CHOICES <- c(
  "H2 (dihydrogen)",
  "CH2 (methylene)",
  "O",
  "H3N (ammonia)",
  "H2O (water)",
  "HF (hydrogen fluoride)",
  "CO",
  "C2H4 (ethene)",
  "C2H5 (ethyl radical)",
  "NO (nitric oxide)",
  "CH2O (formaldehyde)",
  "H5ON (H2O-H3N)",
  "H4O2 (2xH2O)",
  "C2H2O (ethenone)",
  "CO2",
  "C2H4O (acetaldehyde)",
  "CHO2",
  "H6O3 (3xH2O)",
  "C2O2 (2xCO)",
  "C3H4O (acrolein)",
  "SO2 (sulfur dioxide)",
  "CF2O (carbonyl difluoride)",
  "CH6O3 (combination)",
  "C4H4O (furan)",
  "H8O4 (4xH2O)",
  "C3H5O2 (glycerol backbone)",
  "SO3 (sulfur trioxide)",
  "HPO3 (metaphosphoric)",
  "C3H6O3 (sugar)",
  "C3H8O3 (glycerol)",
  "H2O4S (sulfuric)",
  "H3O4P (phosphoric)",
  "C4H8O4 (sugar)",
  "C6H6O3 (HRF)",
  "C5H8O4 (pentose-H2O)",
  "C8H8O2 (RDA-1)",
  "C6H8O4 (HRF)",
  "C6H10O4 (methylpentose/desoxyhexose-H2O)",
  "C8H8O3 (RDA-2)",
  "C6H10O5 (hexose-H2O)",
  "C8H8O4 (RDA-3)",
  "C8H10O4 (RDA-2-H2O)",
  "C6H8O6 (glucuronic-H2O)",
  "C6H12O6 (hexose)",
  "C5H14NO4P (phosphocholine-head)",
  "C11H10O4 (sinapoyl)",
  "C14H28O (myristoyl)",
  "C16H30O (palmitoyl)",
  "C16H32O (palmitoyl-sat)",
  "C18H32O (linoleoyl)",
  "C18H34O (oleoyl)",
  "C18H36O (stearoyl)",
  "C20H32O (arachidonyl)",
  "C20H34O (eicosatrienoyl)",
  "C12H20O8 (2xmethylpentose/desoxyhexose-H2O)",
  "C22H32O (DHA acyl)",
  "C22H34O (DPA acyl)",
  "C22H36O (docosatetraenoyl)",
  "C12H20O10 (2xhexose-H2O)",
  "C18H30O15 (3xhexose-H2O)",
  "CH3N (methanimine)",
  "H2S (dihydrosulphur)",
  "H2O2",
  "C3H6 (propene)",
  "CHON",
  "CHN",
  "HN",
  "C3H6O2 (propionic)",
  "C2H2O3 (CH2O-CO2)",
  "H2O3S (sulfate)",
  "C3O3 (3xCO)",
  "C4H9NO",
  "C2O4 (2xCO2)",
  "C3H4O3 (pyruvic)",
  "C4H8O2 (butyric)",
  "C3H7NO2 (alanine)",
  "C5H10O2 (valeric)",
  "C3H4O4 (malonic)",
  "C2H2O5 (CO2-CO2-H2O)",
  "C3H8O4 (combination)",
  "C5H9NO2 (proline)",
  "C4O4H6 (CO2-CO2-CH3-CH3)",
  "C2H4O6 (CO2-CO2-H2O-H2O)",
  "C9H6O2 (coumaroyl)",
  "C9H8O2 (cinnamoyl)",
  "C7H4O4 (galloyl)",
  "C9H6O3 (caffeoyl)",
  "C10H8O3 (feruloyl)",
  "C6H13NO5 (hexose-H2N)",
  "C7H12O6 (quinoyl)",
  "C6H15NO6 (hexose-H2N-H2O)",
  "C6H14O7 (hexose+H2O)",
  "C8H12O6 (acetylhexose-H2O)",
  "C9H12O8 (malonylhexose)",
  "C13H14O6 (benzoylhexose)",
  "C15H16O7 (coumaroylhexose)",
  "C13H14O9 (galloylhexose)",
  "C15H16O8 (caffeoylhexose)",
  "C16H18O8 (feruloylhexose)",
  "C17H20O9 (sinapoylhexose)",
  "SO2F (sulfonyl fluoride)",
  "CF2 (perfluoroalkyl)",
  "CHF2 (difluoromethyl)",
  "C2F2 (fluorocarbon)",
  "CF3 (trifluoromethyl)",
  "C2F4 (perfluoroalkyl)",
  "C3F6 (perfluoroalkyl)",
  "C4F8 (perfluoroalkyl)",
  "C5F10 (perfluoroalkyl)",
  "C6F12 (perfluoroalkyl)",
  "C5H12N (choline)",
  "C3H8O4P (glycerophosphate)",
  "C2H5NO (sphingosine)",
  "C8H14O (cholesterol side chain)",
  "C9H16O (cholesterol side chain + CH2)"
)

.UNSELECTED_NEUTRAL_LOSSES <- c(
  "H2 (dihydrogen)",
  "H3N (ammonia)"
)

.mgf_name_inputs <- function() {
  specs <- list(
    list("names_mgf_ad", "adduct", NULL),
    list("names_mgf_ce", "collision energy", NULL),
    list("names_mgf_ci", "compound id", "FILENAME"),
    list("names_mgf_in", "InChI", "INCHI"),
    list("names_mgf_io", "InChI no stereo", NULL),
    list("names_mgf_ik", "InChIKey", NULL),
    list("names_mgf_il", "InChIKey connectivity layer", NULL),
    list("names_mgf_na", "name", "NAME"),
    list("names_mgf_po", "polarity", "IONMODE"),
    list("names_mgf_rt", "retention time", "RTINSECONDS"),
    list("names_mgf_sm", "SMILES", "SMILES"),
    list("names_mgf_sn", "SMILES no stereo", NULL),
    list("names_mgf_si", "spectrum ID", "SPECTRUMID"),
    list("names_mgf_sp", "SPLASH", NULL),
    list("names_mgf_sy", "synonyms", NULL)
  )
  shiny::tagList(lapply(specs, function(s) {
    shiny::textInput(
      inputId = s[[1L]],
      label = sprintf("Name of `%s` variable in the MGF", s[[2L]]),
      value = s[[3L]]
    ) |>
      .with_help(sprintf("Name of the `%s` column in your MGF file.", s[[2L]]))
  }))
}

.bio_weight_sliders <- function() {
  specs <- list(
    list("wei_bio_01", "domain", 0.100, NULL),
    list("wei_bio_02", "kingdom", 0.200, "domain"),
    list("wei_bio_03", "phylum", 0.300, "kingdom"),
    list("wei_bio_04", "class", 0.400, "phylum"),
    list("wei_bio_05", "order", 0.500, "class"),
    list("wei_bio_06", "infraorder", 0.550, "order"),
    list("wei_bio_07", "family", 0.600, "infraorder"),
    list("wei_bio_08", "subfamily", 0.650, "family"),
    list("wei_bio_09", "tribe", 0.700, "subfamily"),
    list("wei_bio_10", "subtribe", 0.750, "tribe"),
    list("wei_bio_11", "genus", 0.800, "subtribe"),
    list("wei_bio_12", "subgenus", 0.850, "genus"),
    list("wei_bio_13", "species", 0.900, "subgenus"),
    list("wei_bio_14", "subspecies", 0.950, "species"),
    list("wei_bio_15", "variety", 1.000, "subspecies")
  )
  shiny::tagList(lapply(specs, function(s) {
    advise <- if (is.null(s[[4L]])) {
      "We advise this value to be the lowest."
    } else {
      sprintf(
        "We advise this value to be higher than the one of `%s`.",
        s[[4L]]
      )
    }
    shiny::sliderInput(
      inputId = s[[1L]],
      label = sprintf("Score for a biological %s match", s[[2L]]),
      min = 0,
      max = 1,
      value = s[[3L]],
      step = 0.001,
      ticks = FALSE
    ) |>
      .with_help(c(sprintf("Score for a `%s` match.", s[[2L]]), advise))
  }))
}

.chemo_weight_sliders <- function() {
  specs <- list(
    list("wei_che_11", "classyfire", "classyfire", "kingdom", 0.250, NULL),
    list(
      "wei_che_12",
      "classyfire",
      "classyfire",
      "superclass",
      0.500,
      "kingdom (classyfire)"
    ),
    list(
      "wei_che_13",
      "classyfire",
      "classyfire",
      "class",
      0.750,
      "superclass (classyfire)"
    ),
    list(
      "wei_che_14",
      "classyfire",
      "classyfire",
      "parent",
      1.000,
      "class (classyfire)"
    ),
    list("wei_che_21", "NPC", "npclassifier", "pathway", 0.333, NULL),
    list(
      "wei_che_22",
      "NPC",
      "npclassifier",
      "superclass",
      0.666,
      "pathway (npclassifier)"
    ),
    list(
      "wei_che_23",
      "NPC",
      "npclassifier",
      "class",
      1.000,
      "superclass (npclassifier)"
    )
  )
  shiny::tagList(lapply(specs, function(s) {
    advise <- if (is.null(s[[6L]])) {
      "We advise this value to be the lowest."
    } else {
      sprintf(
        "We advise this value to be higher\n              than the one of `%s`.",
        s[[6L]]
      )
    }
    shiny::sliderInput(
      inputId = s[[1L]],
      label = sprintf("Score for a (%s) chemical %s match", s[[2L]], s[[4L]]),
      min = 0,
      max = 1,
      value = s[[5L]],
      step = 0.001,
      ticks = FALSE
    ) |>
      .with_help(c(
        sprintf("Score for a `%s (%s)` match.", s[[4L]], s[[3L]]),
        advise
      ))
  }))
}

app_css <-
  ".mandatory_star { color: red; }
     .shiny-input-container { margin-top: 25px; }
     #error { color: red; }
     body { background: #fcfcfc; }
     #header { margin: -20px -15px 0; padding: 15px 15px 10px; }
    "
