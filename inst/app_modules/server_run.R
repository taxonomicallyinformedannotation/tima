# Shiny server observers, validation, and run/download handlers

.register_demo_downloads <- function(output) {
  example_urls <- .get_default_paths()$urls$examples
  output$demo_spe <- .make_url_download(
    example_urls$spectra,
    example_urls$spectra_mini
  )
  output$demo_fea <- .make_url_download(example_urls$features)
  output$demo_met <- .make_url_download(example_urls$metadata)
}

.register_input_observers <- function(input) {
  shiny::observe(x = {
    has_mztab <- .has_upload(input[["fil_mzt_raw"]])
    has_features <- .has_upload(input[["fil_fea_raw"]])
    has_spectra <- .has_upload(input[["fil_spe_raw"]])
    has_metadata <- .has_upload(input[["fil_met_raw"]])
    has_taxon <- !is.null(input[["org_tax"]]) &&
      nzchar(trimws(input[["org_tax"]]))
    has_pattern <- !is.null(input[["fil_pat"]]) &&
      nzchar(trimws(input[["fil_pat"]]))

    classic_ready <- has_features && has_spectra && (has_metadata || has_taxon)
    all_conditions <- has_pattern && (has_mztab || classic_ready)

    shinyjs::toggleState(id = "save", condition = all_conditions)
    shinyjs::toggleState(id = "launch", condition = input$save >= 1)
  })
}

.register_taxon_validator <- function() {
  iv <- shinyvalidate::InputValidator$new()
  iv$add_rule("org_tax", function(taxon) {
    if (is.null(taxon) || !nzchar(trimws(taxon))) {
      return(NULL)
    }
    if (!grepl(pattern = "^[[:upper:]]", x = taxon, perl = TRUE)) {
      "Please provide your taxon name with capital letter"
    }
  })
  iv$add_rule("org_tax", function(taxon) {
    if (is.null(taxon) || !nzchar(trimws(taxon))) {
      return(NULL)
    }
    if (
      anyNA(
        lapply(
          X = strsplit(x = taxon, split = "|", fixed = TRUE),
          FUN = function(t_nm) {
            rotl::tnrs_match_names(
              names = t_nm,
              do_approximate_matching = FALSE
            )$ott_id
          }
        )
      )
    ) {
      "Taxon not found in Open Tree of Life"
    }
  })
  iv$enable()
}

.register_save_handler <- function(input) {
  shiny::observeEvent(eventExpr = input$save, handlerExpr = {
    shinyjs::show("save_msg")
    shinyjs::disable("save")
    shinyjs::disable("launch")
    .hide_ids(c("job_msg", .RESULT_AND_STATUS_IDS))

    saved_ok <- FALSE
    tryCatch(
      expr = {
        .save_input(input = input)
        saved_ok <- TRUE
        shinyjs::show("thankyou_msg")
      },
      error = function(err) {
        shinyjs::html("error_msg", err$message)
        shinyjs::show(id = "error", anim = TRUE, animType = "fade")
      },
      finally = {
        shinyjs::enable("save")
        shinyjs::hide("save_msg")
        if (saved_ok) {
          shinyjs::enable("launch")
        }
      }
    )
  })
}

.register_launch_handler <- function(input, output) {
  shiny::observeEvent(eventExpr = input$launch, handlerExpr = {
    shinyjs::show("job_msg")
    .hide_ids(c("params", "form", .RESULT_AND_STATUS_IDS))
    if (R.Version()$os != "emscripten") {
      targets::tar_make(names = tidyselect::matches("^(ann_wei|exp_mzt)$"))
    } else {
      targets::tar_make(
        names = tidyselect::matches("^(ann_wei|exp_mzt)$"),
        callr_function = NULL
      )
    }

    result_files <- utils::tail(
      list.files(
        path = "data/processed",
        pattern = "[.]tsv$",
        full.names = TRUE,
        recursive = TRUE
      ),
      n = 3L
    )
    result_slots <- c("filtered", "mini", "full")
    results <- stats::setNames(
      result_files,
      result_slots[seq_along(result_files)]
    )
    results_mztab <- targets::tar_read(exp_mzt)
    shinyjs::hide("job_msg")
    shinyjs::show("job_end")
    for (name in names(results)) {
      .register_result_download(
        output = output,
        output_id = paste0("results_", name),
        src_path = results[[name]]
      )
    }
    if (
      is.character(results_mztab) &&
        length(results_mztab) == 1L &&
        file.exists(results_mztab)
    ) {
      .register_result_download(
        output = output,
        output_id = "results_mztab",
        src_path = results_mztab
      )
    }
    shinyjs::show("close")
  })
}
