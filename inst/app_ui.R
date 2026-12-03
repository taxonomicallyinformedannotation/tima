# TIMA Shiny UI definition composed from inst/app_modules/

.tima_app_ui_dir <- local({
  ofiles <- Filter(Negate(is.null), lapply(sys.frames(), `[[`, "ofile"))
  dirs <- vapply(
    rev(ofiles),
    function(f) dirname(normalizePath(f, mustWork = FALSE)),
    character(1L)
  )
  hit <- dirs[dir.exists(file.path(dirs, "app_modules"))]
  if (length(hit) > 0L) {
    hit[[1L]]
  } else {
    pkg <- system.file(package = "tima")
    if (nzchar(pkg) && dir.exists(file.path(pkg, "app_modules"))) {
      pkg
    } else {
      "inst"
    }
  }
})

for (mod_file in c(
  "ui_helpers.R",
  "ui_inputs.R",
  "ui_params.R",
  "ui_results.R"
)) {
  source(file.path(.tima_app_ui_dir, "app_modules", mod_file), local = TRUE)
}

ui <- shiny::fluidPage(
  shinyjs::useShinyjs(),
  shinyjs::inlineCSS(rules = app_css),
  title = "Taxonomically Informed Metabolite Annotation",
  .ui_header(),
  shiny::fluidPage(
    shiny::div(
      id = "params",
      shiny::navlistPanel(
        widths = c(4, 5),
        "Parameters",
        .ui_tab_files(),
        .ui_tab_annotations(),
        .ui_tab_ms(),
        .ui_tab_organisms(),
        .ui_tab_names(),
        .ui_tab_weights(),
        .ui_tab_options(),
        .ui_tab_libraries(),
        .ui_tab_gnps()
      )
    )
  ),
  .ui_form_and_results()
)
