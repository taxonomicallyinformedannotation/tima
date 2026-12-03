# TIMA Shiny server definition composed from inst/app_modules/

.tima_app_server_dir <- local({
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

for (mod_file in c("server_helpers.R", "server_save.R", "server_run.R")) {
  source(file.path(.tima_app_server_dir, "app_modules", mod_file), local = TRUE)
}

server <- function(input, output) {
  shinyhelper::observe_helpers()
  .register_demo_downloads(output)
  .register_input_observers(input)
  .register_taxon_validator()
  shiny::observeEvent(eventExpr = input$close, handlerExpr = {
    shiny::stopApp()
  })
  .register_save_handler(input)
  .register_launch_handler(input, output)
}
