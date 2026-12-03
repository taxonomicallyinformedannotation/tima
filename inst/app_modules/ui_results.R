# Shiny UI action controls and download/results panel

.ui_form_and_results <- function() {
  shiny::fluidPage(
    shiny::div(
      id = "form",
      shiny::actionButton(
        inputId = "save",
        label = "Save parameters",
        class = "btn-primary"
      ),
      shinyjs::hidden(
        shiny::span(id = "save_msg", "Saving parameters"),
        shiny::div(
          id = "error",
          shiny::div(
            shiny::br(),
            shiny::tags$b("Error: "),
            shiny::span(id = "error_msg")
          )
        )
      ),
      shiny::actionButton(
        inputId = "launch",
        label = "Launch job",
        class = "btn-primary"
      )
    ),
    shinyjs::hidden(
      shiny::div(
        id = "thankyou_msg",
        shiny::h3("Thanks, your parameters were saved successfully!")
      ),
      shiny::downloadButton(
        outputId = "results_mini",
        "Download mini results"
      ),
      shiny::downloadButton(
        outputId = "results_filtered",
        "Download filtered results"
      ),
      shiny::downloadButton(
        outputId = "results_full",
        "Download full results"
      ),
      shiny::downloadButton(
        outputId = "results_mztab",
        "Download mzTab"
      ),
      shiny::actionButton(inputId = "close", label = "Close"),
      shiny::div(id = "job_msg", shiny::h3("Job is running!")),
      shiny::div(id = "job_end", shiny::h3("Job finished!"))
    )
  )
}
