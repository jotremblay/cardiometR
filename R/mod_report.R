#' Report Module UI
#'
#' @param id Module namespace ID.
#' @param language Language code ("en" or "fr").
#' @param sections Section checklist, from [mod_settings_sections_ui()].
#'
#' @return A Shiny UI element.
#'
#' @keywords internal
mod_report_ui <- function(id, language = "en", sections = NULL) {
  ns <- shiny::NS(id)
  label <- function(key) i18n_text(key, language)

  bslib::layout_columns(
    col_widths = bslib::breakpoints(sm = 12, lg = c(4, 8)),
    fill = FALSE,
    class = "align-items-start",

    shiny::div(
      class = "panel report-form",
      i18n_text("report_config", language, shiny::h2, class = "panel-title"),

      shiny::selectInput(
        ns("report_template"),
        label = label("report_template"),
        choices = report_template_choices(language),
        selected = "standard",
        width = "100%"
      ),
      shiny::textInput(ns("technician"), label = label("technician"), width = "100%"),
      shiny::dateInput(
        ns("signature_date"),
        label = label("signature_date"),
        value = Sys.Date(),
        language = if (language == "fr") "fr" else "en",
        width = "100%"
      ),
      shiny::textAreaInput(
        ns("clinical_notes"),
        label = label("clinical_notes"),
        rows = 4,
        width = "100%"
      ),
      sections,

      bslib::accordion(
        id = ns("header_accordion"),
        open = FALSE,
        bslib::accordion_panel(
          title = label("report_header"),
          value = "header",
          shiny::textInput(
            ns("institution"),
            label = label("institution"),
            value = paste0(
              "Universit\u00e9 de Montr\u00e9al \u2014 Centre \u00c9PIC, ",
              "Institut de Cardiologie de Montr\u00e9al"
            ),
            width = "100%"
          ),
          shiny::textInput(
            ns("lab_name"),
            label = label("lab_name"),
            value = "Laboratoire de physiologie de l'exercice et de bio\u00e9nerg\u00e9tique appliqu\u00e9e (LPEBA)",
            width = "100%"
          ),
          shiny::textInput(
            ns("lab_url"),
            label = label("lab_url"),
            value = "https://bioenergeticslab.ca/",
            width = "100%"
          ),
          # The PDF header always carries the EPIC and LPEBA logos. Only the
          # first one can be replaced.
          shiny::selectInput(
            ns("logo_choice"),
            label = label("logo"),
            choices = report_logo_choices(language),
            selected = "udem",
            width = "100%"
          ),
          shiny::conditionalPanel(
            condition = "input.logo_choice == 'custom'",
            ns = ns,
            shiny::fileInput(
              ns("logo_custom"),
              label = label("logo_upload"),
              buttonLabel = label("browse"),
              placeholder = "",
              accept = c(".png", ".jpg", ".jpeg"),
              width = "100%"
            )
          )
        )
      )
    ),

    shiny::div(
      class = "stack",
      # Beside the title of the preview, so the action is in view as soon as
      # the tab opens.
      shiny::div(
        class = "report-preview-head",
        i18n_text("nav_preview", language, shiny::h2, class = "panel-title"),
        shiny::uiOutput(ns("generate_report_btn"), class = "report-generate")
      ),
      shiny::uiOutput(ns("preview_omitted")),
      shiny::uiOutput(ns("preview_content"))
    )
  )
}

report_template_choices <- function(language) {
  stats::setNames(
    c("standard", "udem_plain"),
    c(tr("template_standard", language), tr("template_udem_plain", language))
  )
}

report_logo_choices <- function(language) {
  stats::setNames(
    c("udem", "custom"),
    c(tr("logo_udem", language), tr("logo_custom", language))
  )
}

#' Report Module Server
#'
#' @param id Module namespace ID.
#' @param language Reactive language value.
#' @param analysis Reactive CpetAnalysis object from results module.
#' @param settings Reactive settings list from the settings module.
#' @param rpe,lactate Reactives with the effort rating and the blood lactate
#'   entered on the Quality tab, or `NULL`.
#' @param test Reactive that changes when another test is opened.
#'
#' @keywords internal
mod_report_server <- function(id, language, analysis, settings = shiny::reactive(list()),
                              rpe = shiny::reactive(NULL),
                              lactate = shiny::reactive(NULL),
                              test = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # The notes are about one person and must not reach the next report.
    shiny::observeEvent(test(), {
      shiny::updateTextAreaInput(session, "clinical_notes", value = "")
    })

    asset <- function(file) system.file("assets", file, package = "cardiometR")

    # A file is accepted as a logo when its first bytes are those of a PNG or
    # a JPEG, whatever its extension.
    custom_logo <- shiny::reactive({
      info <- input$logo_custom
      if (is.null(info)) return(NULL)
      bytes <- readBin(info$datapath, "raw", n = 8)
      mime <- if (identical(bytes[1:4], as.raw(c(0x89, 0x50, 0x4E, 0x47)))) {
        "image/png"
      } else if (identical(bytes[1:2], as.raw(c(0xFF, 0xD8)))) {
        "image/jpeg"
      }
      if (is.null(mime)) return(NULL)
      list(path = info$datapath, mime = mime)
    })

    shiny::observeEvent(input$logo_custom, {
      if (is.null(custom_logo())) {
        shiny::showNotification(tr("logo_invalid", language()),
                                type = "warning", duration = 8)
      }
    })

    # The logo that takes the first place in the header.
    logo_path <- shiny::reactive({
      if (identical(input$logo_choice, "custom") && !is.null(custom_logo())) {
        custom_logo()$path
      } else {
        asset("Ec-_kinesiologie_-act_-phy_officiel-RVB.png")
      }
    })

    # Browser sources of the three logos, in printing order.
    logo_sources <- shiny::reactive({
      first <- if (identical(input$logo_choice, "custom") && !is.null(custom_logo())) {
        path <- custom_logo()$path
        paste0("data:", custom_logo()$mime, ";base64,",
               jsonlite::base64_enc(readBin(path, "raw", file.info(path)$size)))
      } else {
        "cardiometR/Ec-_kinesiologie_-act_-phy_officiel-RVB.png"
      }
      c(first, "cardiometR/Centre_EPIC_ICM.jpg", "cardiometR/lpeba_logo.svg")
    })

    is_plain_template <- shiny::reactive({
      identical(input$report_template %||% "standard", "udem_plain")
    })

    # Sections the PDF will contain.
    included <- function(section) section %in% settings()$report_sections

    output$generate_report_btn <- shiny::renderUI({
      lang <- language()
      if (is_typst_available()) {
        return(shiny::downloadButton(
          ns("generate_report"),
          label = tr("generate_report", lang),
          class = "btn-primary",
          icon = NULL
        ))
      }
      shiny::tagList(
        shiny::tags$button(
          type = "button",
          class = "btn btn-primary",
          disabled = "disabled",
          tr("generate_report", lang)
        ),
        notice("caution", tr("report_pdf_unavailable", lang),
               shiny::p(tr("report_pdf_fix", lang)))
      )
    })

    # Static labels follow the language in the browser; choices need the server.
    shiny::observeEvent(language(), {
      lang <- language()
      shiny::updateSelectInput(
        session, "logo_choice",
        choices = report_logo_choices(lang),
        selected = input$logo_choice %||% "udem"
      )
      shiny::updateSelectInput(
        session, "report_template",
        choices = report_template_choices(lang),
        selected = input$report_template %||% "standard"
      )
    }, ignoreInit = TRUE)

    # Build ReportConfig from inputs
    report_config <- shiny::reactive({
      ReportConfig(
        language = language(),
        institution = if (nchar(input$institution %||% "") > 0) input$institution else NULL,
        lab_name = if (nchar(input$lab_name %||% "") > 0) input$lab_name else NULL,
        lab_url = if (nchar(input$lab_url %||% "") > 0) input$lab_url else NULL,
        logo_path = logo_path(),
        technician = if (nchar(input$technician %||% "") > 0) input$technician else NULL,
        expected_vo2_equation = settings()$expected_equation,
        expected_efficiency = (settings()$gross_efficiency %||% default_gross_efficiency_pct) / 100
      )
    })

    # What the PDF leaves out, stated before it is generated.
    output$preview_omitted <- shiny::renderUI({
      shiny::req(analysis())
      lang <- language()
      if (is_plain_template()) {
        return(notice("neutral", tr("template_plain_note", lang)))
      }
      a <- analysis()
      sections <- settings()$report_sections
      # The PDF omits the longitudinal section when there is nothing to compare.
      no_prior <- if ("longitudinal" %in% sections &&
                      is.null(longitudinal_prior(a@data@participant@id,
                                                 a@data@metadata@test_date))) {
        shiny::p(tr("report_no_prior", lang))
      }
      left_out <- setdiff(names(report_section_keys), sections)
      if (length(left_out) == 0) {
        return(if (!is.null(no_prior)) notice("neutral", no_prior))
      }
      # The number of omitted sections is not a fault; missing results are.
      status <- if (any(c("graphs", "thresholds") %in% left_out)) "caution" else "neutral"
      names <- vapply(report_section_keys[left_out], tr_ui, character(1), language = lang)
      notice(status, tr("report_omitted", lang),
             shiny::p(paste0(paste(names, collapse = ", "), ".")),
             no_prior)
    })

    # Preview content
    output$preview_content <- shiny::renderUI({
      a <- analysis()
      shiny::req(a)
      # The plain-language template exists in French only.
      lang <- if (is_plain_template()) "fr" else language()

      p <- a@data@participant
      m <- a@data@metadata
      peaks <- a@peaks
      th <- a@thresholds

      kv <- function(key, value) {
        shiny::div(
          class = "preview-kv",
          shiny::tags$dt(tr_ui(key, lang)),
          shiny::tags$dd(value)
        )
      }
      section <- function(title, ...) {
        shiny::div(class = "preview-section",
                   shiny::h3(class = "preview-section-title", title), ...)
      }
      number <- function(x) {
        if (!has_value(x)) "\u2013" else as.character(round(x))
      }
      threshold_row <- function(id) {
        read <- function(field) S7::prop(th, paste0(id, "_", field))
        vo2 <- read("vo2")
        if (!has_value(vo2)) return(NULL)
        shiny::tags$tr(
          shiny::tags$th(scope = "row", tr(paste0(id, "_short"), lang)),
          shiny::tags$td(paste(number(vo2), "mL/min")),
          shiny::tags$td(paste(number(read("hr")), tr("unit_bpm", lang))),
          shiny::tags$td(paste(number(read("power")), tr("unit_watts", lang)))
        )
      }
      # Only what the PDF will print: the longitudinal section needs an
      # earlier test.
      other_sections <- setdiff(
        intersect(names(report_section_keys), settings()$report_sections),
        c("graphs", "thresholds",
          if (is.null(longitudinal_prior(p@id, m@test_date))) "longitudinal")
      )
      on_treadmill <- identical(settings()$modality, "treadmill") &&
        !is.null(peaks) && has_value(peaks@speed_peak)

      shiny::div(
        class = "report-preview-paper",
        lang = lang,
        shiny::div(
          class = "preview-header",
          shiny::div(
            class = "preview-header-logos",
            lapply(logo_sources(), function(src) {
              shiny::img(src = src, alt = "", class = "preview-header-logo")
            })
          ),
          shiny::div(
            class = "preview-header-text",
            shiny::div(class = "preview-institution", input$institution),
            shiny::div(input$lab_name)
          )
        ),

        shiny::h2(class = "preview-title", tr("title", lang)),

        shiny::div(
          class = "preview-columns",
          section(
            tr("section_patient", lang),
            shiny::tags$dl(
              kv("participant_name", p@name),
              kv("participant_age", paste(format_age(p@age), tr("unit_years", lang))),
              kv("participant_sex",
                 switch(p@sex,
                        "M" = tr("male", lang),
                        "F" = tr("female", lang),
                        tr("other", lang))),
              kv("participant_weight", paste(p@weight_kg, "kg"))
            )
          ),
          section(
            tr("section_test", lang),
            shiny::tags$dl(
              kv("test_date", format(m@test_date, "%Y-%m-%d")),
              kv("protocol", m@protocol),
              kv("device", m@device),
              kv("modality_label",
                 tr(paste0("modality_", settings()$modality %||% "cycling"), lang))
            )
          )
        ),

        section(
          tr("peak_values", lang),
          if (is.null(peaks)) {
            shiny::p(tr("message_no_data", lang))
          } else {
            shiny::div(
              class = "preview-metric-row",
              metric_cell("VO\u2082", fmt_number(peaks@vo2_kg_peak, 1),
                          tr("unit_ml_kg_min", lang)),
              metric_cell(tr("hr", lang), number(peaks@hr_peak), tr("unit_bpm", lang)),
              if (on_treadmill) {
                metric_cell(tr("peak_speed", lang), fmt_number(peaks@speed_peak, 1),
                            tr("unit_kmh", lang))
              } else {
                metric_cell(tr("power", lang), number(peaks@power_peak),
                            tr("unit_watts", lang))
              },
              metric_cell(tr("rer", lang), fmt_number(peaks@rer_peak, 2))
            )
          }
        ),

        if (is_plain_template()) {
          section(
            tr("definitions_section", lang),
            shiny::p(tr("preview_definitions", lang))
          )
        } else {
          shiny::tagList(
            if (included("thresholds") && !is.null(th)) {
              section(
                tr("threshold_results", lang),
                shiny::tags$table(
                  class = "table table-clean",
                  shiny::tags$tbody(threshold_row("vt1"), threshold_row("vt2"))
                ),
                if (!is.null(describe_threshold_methods(th, lang))) {
                  shiny::p(
                    class = "field-help",
                    with_colon(tr("method_label", lang), lang),
                    describe_threshold_methods(th, lang)
                  )
                }
              )
            },
            if (included("graphs")) {
              shiny::div(
                class = "preview-plot-row",
                section(tr("plot_vslope", lang),
                        shiny::plotOutput(ns("preview_plot_vslope"), height = "250px")),
                section(tr_ui("plot_predicted", lang),
                        shiny::plotOutput(ns("preview_plot_predicted"), height = "250px"))
              )
            },
            if (length(other_sections) > 0) {
              section(
                tr("report_also_includes", lang),
                shiny::tags$ul(
                  class = "preview-sections",
                  lapply(report_section_keys[other_sections], function(key) {
                    shiny::tags$li(tr_ui(key, lang))
                  })
                )
              )
            }
          )
        },

        if (nzchar(trimws(input$clinical_notes %||% ""))) {
          section(tr("clinical_notes", lang),
                  shiny::p(class = "preview-notes", input$clinical_notes))
        },

        shiny::div(
          class = "preview-signature",
          shiny::div(if (nzchar(input$technician %||% "")) input$technician else tr("technician", lang)),
          shiny::div(format(input$signature_date %||% Sys.Date(), "%Y-%m-%d"))
        )
      )
    })

    # The preview figures. They use the same functions the PDF uses, so
    # what the operator sees is what gets printed.
    output$preview_plot_vslope <- shiny::renderPlot({
      a <- analysis()
      shiny::req(a)
      plot_v_slope(a, language = language(), dark = FALSE)
    }, res = 96, alt = shiny::reactive(tr("alt_vslope", language())))

    output$preview_plot_predicted <- shiny::renderPlot({
      a <- analysis()
      shiny::req(a)
      s <- settings()
      sport_val <- s$athlete_sport
      sport <- if (!is.null(sport_val) && nchar(sport_val) > 0 && sport_val != "general") {
        sport_val
      } else NULL
      plot_predicted_comparison(
        a,
        sport = sport,
        level = s$athlete_level %||% "recreational",
        language = language(),
        show_citation = FALSE,
        dark = FALSE
      )
    }, res = 96, alt = shiny::reactive(tr("plot_predicted", language())))

    # Download handler for PDF generation
    output$generate_report <- shiny::downloadHandler(
      filename = function() {
        a <- analysis()
        if (is.null(a)) {
          return("cpet_report.pdf")
        }
        sprintf(
          "cpet_report_%s_%s.pdf",
          gsub("[^a-zA-Z0-9]", "_", a@data@participant@name),
          format(Sys.Date(), "%Y%m%d")
        )
      },
      contentType = "application/pdf",
      content = function(file) {
        a <- analysis()
        shiny::req(a)
        if (!is_typst_available()) {
          shiny::showNotification(
            tr("report_error", language()),
            type = "error",
            duration = 6
          )
          stop("Typst/typr not available to render PDF")
        }

        shiny::withProgress(
          message = tr("generating_report", language()),
          value = 0.3,
          {
            shiny::incProgress(0.2, detail = tr("generating_graphs", language()))

            tryCatch({
              s <- settings()
              cfg <- report_config()
              if (identical(input$report_template %||% "standard", "udem_plain")) {
                tpl_udem <- build_udem_plain_template(
                  a,
                  athlete_sport = s$athlete_sport,
                  athlete_level = s$athlete_level %||% "recreational"
                )
                on.exit(unlink(tpl_udem), add = TRUE)
                cfg <- ReportConfig(
                  language = "fr",
                  institution = cfg@institution,
                  lab_name = cfg@lab_name,
                  lab_url = cfg@lab_url,
                  logo_path = cfg@logo_path,
                  technician = cfg@technician,
                  expected_vo2_equation = cfg@expected_vo2_equation,
                  expected_efficiency = cfg@expected_efficiency,
                  template = tpl_udem
                )
              }
              generate_report(
                analysis = a,
                output_file = file,
                config = cfg,
                include_graphs = TRUE,
                athlete_sport = s$athlete_sport,
                athlete_level = s$athlete_level %||% "recreational",
                clinical_notes = input$clinical_notes,
                report_sections = s$report_sections,
                signature_date = input$signature_date,
                rpe = rpe(),
                lactate = lactate()
              )
            }, error = function(e) {
              err_msg <- conditionMessage(e)
              shiny::showNotification(
                shiny::tags$div(
                  shiny::tags$strong(tr("report_error", language())),
                  shiny::tags$pre(
                    style = "white-space: pre-wrap; font-size: 0.85em; max-height: 200px; overflow-y: auto;",
                    err_msg
                  )
                ),
                type = "error",
                duration = 10
              )
              stop(e)
            })

            shiny::incProgress(0.5, detail = tr("report_generated", language()))
          }
        )
      }
    )
  })
}

is_typst_available <- function() {
  tryCatch({
    if (requireNamespace("typr", quietly = TRUE)) {
      return(typr::typr_has_typst())
    }
    nzchar(Sys.which("typst"))
  }, error = function(e) FALSE)
}
