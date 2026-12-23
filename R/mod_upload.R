#' Upload Module UI
#'
#' @param id Module namespace ID.
#' @param language Language code ("en" or "fr").
#'
#' @return A Shiny UI element.
#'
#' @keywords internal
mod_upload_ui <- function(id, language = "en") {
  ns <- shiny::NS(id)

  # One column with a large drop area until a test is open. The server then
  # adds the "has-test" class, which narrows this column and places the
  # reading of the file beside it.
  shiny::div(
    id = ns("start"),
    class = "start",
    shiny::div(
      class = "start-file",
      i18n_text("start_title", language, shiny::h1, class = "start-title"),
      i18n_text("start_intro", language, shiny::p, class = "start-intro"),
      shiny::div(
        class = "dropzone",
        shiny::fileInput(
          ns("file"),
          label = i18n_text("upload_prompt", language),
          accept = c(".xlsx", ".xls", ".csv", ".tsv", ".txt"),
          buttonLabel = i18n_text("browse", language),
          placeholder = "",
          width = "100%"
        ),
        i18n_text("upload_hint", language, shiny::p, class = "dropzone-hint")
      ),
      shiny::uiOutput(ns("import_error")),
      shiny::p(
        class = "start-example",
        i18n_text("example_prompt", language),
        shiny::actionLink(ns("load_example"), i18n_text("example_link", language))
      )
    ),
    shiny::div(
      class = "start-reading",
      shiny::uiOutput(ns("validation_display")),
      # How the file was read. Collapsed by default: it only matters when
      # something looks wrong, but then it is the first place to look.
      shiny::uiOutput(ns("import_report_display"))
    )
  )
}

#' Upload Module Server
#'
#' @param id Module namespace ID.
#' @param language Reactive language value.
#'
#' @return A list with reactive values:
#'   - `cpet_data`: Reactive CpetData object (or NULL).
#'   - `validation`: Reactive ValidationReport object (or NULL).
#'
#' @keywords internal
mod_upload_server <- function(id, language) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reactive values to store results
    cpet_data <- shiny::reactiveVal(NULL)
    validation <- shiny::reactiveVal(NULL)
    import_error <- shiny::reactiveVal(NULL)
    file_name <- shiny::reactiveVal(NULL)

    # Re-run validation so the messages of an open file switch language along
    # with the interface.
    shiny::observeEvent(language(), {
      if (!is.null(cpet_data())) {
        validation(validate(cpet_data(), language = language()))
      }
    })

    # Read one file. A file that cannot be read closes the previous test, so
    # its results are never mistaken for those of the new file.
    load_file <- function(path, name) {
      file_name(name)
      tryCatch({
        data <- read_cpet(path)
        val <- validate(data, language = language())
        import_error(NULL)
        cpet_data(data)
        validation(val)
      }, error = function(e) {
        cpet_data(NULL)
        validation(NULL)
        import_error(cli::ansi_strip(conditionMessage(e)))
      })
    }

    shiny::observeEvent(input$file, {
      shiny::req(input$file)
      load_file(input$file$datapath, input$file$name)
    })

    shiny::observeEvent(input$load_example, {
      path <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
      load_file(path, basename(path))
    })

    shiny::observe({
      session$sendCustomMessage("toggle_class", list(
        id = ns("start"), class = "has-test", on = !is.null(cpet_data())
      ))
    })

    # Stays on screen until another file is chosen.
    output$import_error <- shiny::renderUI({
      message <- import_error()
      if (is.null(message)) return(NULL)
      lang <- language()
      notice(
        "alert", role = "alert",
        title = sprintf(tr("import_failed", lang), file_name()),
        shiny::p(tr("import_failed_help", lang)),
        shiny::tags$details(
          shiny::tags$summary(tr("import_failed_detail", lang)),
          shiny::tags$pre(message)
        )
      )
    })

    # Render the import report
    output$import_report_display <- shiny::renderUI({
      report <- cpet_import_report(cpet_data())
      if (is.null(report)) {
        return(NULL)
      }
      import_report_panel(report, language())
    })

    # Render validation display
    output$validation_display <- shiny::renderUI({
      val <- validation()
      data <- cpet_data()
      lang <- language()
      if (is.null(val) || is.null(data)) return(NULL)

      n_warnings <- length(val@warnings)
      status <- if (!val@is_valid) "alert" else if (n_warnings > 0) "caution" else "ok"
      headline <- switch(status,
        alert = tr("reading_errors", lang),
        caution = if (n_warnings == 1L) {
          tr("reading_warning_one", lang)
        } else {
          sprintf(tr("reading_warnings", lang), n_warnings)
        },
        tr("reading_ok", lang)
      )
      points <- c(val@errors, val@warnings)

      fact <- function(key, value) {
        shiny::tagList(shiny::tags$dt(tr_ui(key, lang)), shiny::tags$dd(value))
      }

      shiny::div(
        class = "panel",
        shiny::div(
          class = "reading-head",
          shiny::h2(data@participant@name),
          shiny::span(class = "reading-file", file_name())
        ),
        shiny::tags$dl(
          class = "facts",
          fact("test_date", format(data@metadata@test_date, "%Y-%m-%d")),
          fact("device", data@metadata@device),
          fact("breaths_label", nrow(data@breaths))
        ),
        notice(
          status, title = headline,
          role = if (val@is_valid) "status" else "alert",
          if (length(points) > 0) shiny::tags$ul(lapply(points, shiny::tags$li))
        ),
        if (length(val@info) > 0) {
          shiny::div(
            class = "reading-info",
            shiny::h3(tr("info_label", lang)),
            shiny::tags$ul(lapply(val@info, shiny::tags$li))
          )
        },
        shiny::div(
          class = "panel-actions",
          goto_button("results", tr("see_results", lang), class = "btn btn-primary"),
          goto_button("configure", tr("check_settings", lang),
                      class = "btn btn-outline-secondary")
        )
      )
    })

    # Return reactive values
    list(
      cpet_data = cpet_data,
      validation = validation,
      set_cpet_data = function(data) {
        cpet_data(data)
        if (is.null(data)) {
          validation(NULL)
        } else {
          validation(validate(data, language = language()))
        }
      }
    )
  })
}


#' Build the "how this file was read" panel
#'
#' Kept out of the server function so it can be tested on its own, and so the
#' server stays readable.
#'
#' @param report A [CpetImportReport].
#' @param language Language code.
#'
#' @return A collapsed bslib accordion, or `NULL` when there is no report.
#'
#' @keywords internal
import_report_panel <- function(report, language = "en") {
  if (is.null(report)) {
    return(NULL)
  }

  mapped <- report@columns[report@columns$status == "mapped", , drop = FALSE]
  converted <- mapped[!is.na(mapped$factor) & mapped$factor != 1, , drop = FALSE]

  header_line <- function(label, value) {
    shiny::tags$div(
      class = "d-flex gap-2",
      shiny::tags$span(class = "text-muted", label),
      shiny::tags$span(value)
    )
  }

  summary_block <- shiny::tagList(
    header_line(tr("import_format", language), report@dialect_label),
    if (!is.na(report@sheet)) {
      header_line(tr("import_sheet", language), report@sheet)
    },
    header_line(
      tr("import_layout", language),
      sprintf(tr("import_layout_detail", language),
              report@layout$header_row, report@layout$data_row)
    ),
    shiny::tags$p(
      class = "mt-2 mb-1 fw-semibold",
      sprintf(tr("import_columns_recognised", language), nrow(mapped))
    )
  )

  columns_table <- shiny::tags$table(
    class = "table table-sm table-clean mb-3",
    shiny::tags$thead(shiny::tags$tr(
      shiny::tags$th(tr("import_col_source", language)),
      shiny::tags$th(tr("import_col_canonical", language)),
      shiny::tags$th(tr("import_col_unit", language))
    )),
    shiny::tags$tbody(lapply(seq_len(nrow(mapped)), function(i) {
      row <- mapped[i, ]
      unit <- if (!is.na(row$factor) && row$factor != 1) {
        paste(row$unit_from, "\u2192", row$unit_to)
      } else {
        row$unit_to %||% ""
      }
      shiny::tags$tr(
        shiny::tags$td(shiny::tags$code(row$source)),
        shiny::tags$td(row$canonical),
        shiny::tags$td(class = "text-muted", if (is.na(unit)) "" else unit)
      )
    }))
  )

  converted_block <- if (nrow(converted) > 0) {
    shiny::tagList(
      shiny::tags$p(class = "fw-semibold mb-1",
                    tr("import_units_converted", language)),
      shiny::tags$ul(lapply(seq_len(nrow(converted)), function(i) {
        row <- converted[i, ]
        shiny::tags$li(sprintf(
          "%s: %s \u2192 %s (\u00d7 %s)",
          row$source, row$unit_from, row$unit_to, signif(row$factor, 6)
        ))
      }))
    )
  }

  vocab_block <- if (!is.null(report@vocab) && nrow(report@vocab) > 0) {
    shiny::tagList(
      shiny::tags$p(class = "fw-semibold mb-1",
                    tr("import_phase_labels", language)),
      shiny::tags$ul(lapply(seq_len(nrow(report@vocab)), function(i) {
        row <- report@vocab[i, ]
        target <- if (is.na(row$canonical)) {
          tr("import_unmapped_phase", language)
        } else {
          row$canonical
        }
        unit <- if (row$n == 1L) {
          tr("import_phase_row", language)
        } else {
          tr("import_phase_rows", language)
        }
        shiny::tags$li(sprintf("%s \u2192 %s (%d %s)", row$raw, target,
                               row$n, unit))
      }))
    )
  }

  unknown_block <- shiny::tagList(
    shiny::tags$p(class = "fw-semibold mb-1", tr("import_unrecognised", language)),
    if (length(report@unknown) == 0) {
      shiny::tags$p(class = "text-muted",
                    tr("import_unrecognised_none", language))
    } else {
      shiny::tags$ul(lapply(report@unknown, function(name) {
        hint <- report@suggestions[[name]]
        shiny::tags$li(
          shiny::tags$code(name),
          if (!is.null(hint)) {
            shiny::tags$span(class = "text-muted",
                             sprintf(" %s %s?", tr("import_suggestion", language),
                                     paste(hint, collapse = ", ")))
          }
        )
      }))
    },
    if (length(report@ignored) > 0) {
      shiny::tags$p(
        class = "text-muted small",
        sprintf(tr("import_ignored", language), length(report@ignored))
      )
    }
  )

  warnings_block <- if (length(report@warnings) > 0) {
    shiny::tagList(
      shiny::tags$p(class = "fw-semibold mb-1", tr("import_warnings", language)),
      shiny::tags$ul(lapply(report@warnings, shiny::tags$li))
    )
  }

  bslib::accordion(
    open = FALSE,
    class = "mt-3",
    bslib::accordion_panel(
      title = tr("import_report_title", language),
      summary_block,
      columns_table,
      converted_block,
      vocab_block,
      unknown_block,
      warnings_block
    )
  )
}
