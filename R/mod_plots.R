#' Default gross mechanical efficiency for cycling (percent).
#'
#' Single source of truth for the cycling gross-efficiency fallback used by
#' the Shiny settings module and the plots module.
#' @keywords internal
default_gross_efficiency_pct <- 20L

#' Named choices for the plot-type select input.
#'
#' @param language Language code ("en" or "fr").
#' @return Named character vector suitable for `selectInput(choices = ...)`.
#' @keywords internal
plot_type_choices <- function(language) {
  stats::setNames(
    c("panel", "threshold_panel", "vent_indices", "outliers", "percentile",
      "vslope", "vent_eq", "gas", "hr", "power", "predicted"),
    c(
      tr("plot_panel", language),
      tr("plot_threshold_panel", language),
      tr("plot_vent_indices", language),
      tr("plot_outliers", language),
      tr("plot_percentile", language),
      tr("plot_vslope", language),
      tr("plot_vent_eq", language),
      tr("plot_gas", language),
      tr("plot_hr", language),
      tr("plot_power", language),
      tr("plot_predicted", language)
    )
  )
}

#' Plots Module UI
#'
#' @param id Module namespace ID.
#' @param language Language code ("en" or "fr").
#'
#' @return A Shiny UI element.
#'
#' @keywords internal
mod_plots_ui <- function(id, language = "en", secondary_id = NULL,
                         thresholds_id = NULL) {
  ns <- shiny::NS(id)

  static_cond <- paste(
    "['panel', 'threshold_panel', 'vent_indices', 'outliers', 'percentile'].indexOf(input.plot_type) !== -1"
  )
  plotly_cond <- paste(
    "['panel', 'threshold_panel', 'vent_indices', 'outliers', 'percentile'].indexOf(input.plot_type) === -1"
  )

  plots_card <- bslib::card(
    fill = TRUE,
    bslib::card_header(
      class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
      shiny::span(
        shiny::icon("chart-line"),
        shiny::span(id = ns("plots_header"), tr("section_graphs", language))
      ),
      shiny::div(
        class = "plot-toolbar",
        shiny::selectInput(
          ns("plot_type"),
          label = NULL,
          choices = plot_type_choices(language),
          selected = "panel",
          width = "215px"
        ),
        shiny::selectInput(
          ns("download_format"),
          label = NULL,
          choices = c("PNG" = "png", "SVG" = "svg"),
          width = "95px"
        ),
        shiny::downloadButton(
          ns("download_plot"),
          label = NULL,
          icon = shiny::icon("download"),
          class = "btn-outline-secondary",
          title = tr("export", language),
          `aria-label` = tr("export", language)
        )
      )
    ),
    bslib::card_body(
      class = "p-0",
      shiny::conditionalPanel(
        condition = "input.plot_type == 'panel'",
        ns = ns,
        shiny::div(
          class = "plot-panel-controls",
          shiny::checkboxInput(ns("include_phases"), tr("show_phases_toggle", language), value = FALSE),
          shiny::checkboxInput(ns("show_rf_isolines"), tr("show_rf_toggle", language), value = FALSE),
          shiny::div(
            style = "width: 130px;",
            htmltools::tagQuery(
              shiny::numericInput(
                ns("mvv_input"),
                label = NULL,
                value = NA_real_,
                min = 20,
                max = 350,
                step = 5
              )
            )$find("input")$addAttrs(
              placeholder = tr("mvv_input_placeholder", language),
              `aria-label` = tr("mvv_input_placeholder", language)
            )$allTags()
          )
        )
      ),
      shiny::div(
        class = "p-2",
        shiny::conditionalPanel(
          condition = static_cond,
          ns = ns,
          shiny::div(
            id = ns("static_plot_wrap"),
            class = "plot-container",
            shiny::plotOutput(ns("static_plot"), height = "auto")
          )
        ),
        shiny::conditionalPanel(
          condition = plotly_cond,
          ns = ns,
          shiny::div(
            class = "plot-container",
            plotly::plotlyOutput(ns("interactive_plot"), height = "550px")
          )
        )
      )
    )
  )

  shiny::tagList(
    plots_card,
    if (!is.null(thresholds_id)) mod_thresholds_ui(thresholds_id, language),
    if (!is.null(secondary_id)) mod_results_secondary_ui(secondary_id)
  )
}

#' Plots Module Server
#'
#' @param id Module namespace ID.
#' @param language Reactive language value.
#' @param analysis Reactive CpetAnalysis object from results module.
#' @param settings Reactive settings list from settings module (optional).
#'
#' @keywords internal
mod_plots_server <- function(id, language, analysis, settings = NULL,
                             dark_mode = shiny::reactive(FALSE)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    static_types <- c("panel", "threshold_panel", "vent_indices", "outliers", "percentile")

    # Read settings lazily inside per-plot branches so that changes to
    # settings-only inputs (averaging window, modality, dark mode) do not
    # invalidate the reactive for plot types that ignore them.
    read_settings <- function() {
      if (is.null(settings)) list() else settings()
    }

    current_plot <- shiny::reactive({
      a <- analysis()
      shiny::req(a)
      lang <- language()
      is_dark <- isTRUE(dark_mode())

      switch(input$plot_type,
        panel = {
          s <- read_settings()
          mvv_val <- if (!is.null(input$mvv_input) && is.finite(input$mvv_input) && input$mvv_input > 0) {
            input$mvv_input
          } else NULL
          plot_cpet_panel(
            a,
            language = lang,
            averaging_window = s$averaging_window %||% 30,
            expected_efficiency = (s$gross_efficiency %||% default_gross_efficiency_pct) / 100,
            modality = s$modality %||% NULL,
            dark = is_dark,
            include_phases = isTRUE(input$include_phases),
            mvv = mvv_val,
            show_rf_isolines = isTRUE(input$show_rf_isolines)
          )
        },
        threshold_panel = plot_threshold_panel(a, language = lang, dark = is_dark),
        vent_indices = plot_ventilatory_indices(a, language = lang, dark = is_dark),
        outliers = plot_outliers(a, language = lang, dark = is_dark),
        percentile = {
          s <- read_settings()
          sport_val <- s$athlete_sport
          sport <- if (!is.null(sport_val) && nchar(sport_val) > 0 && sport_val != "general") {
            sport_val
          } else NULL
          plot_percentile_gauge(a, sport = sport, level = s$athlete_level %||% "recreational",
                                language = lang, dark = is_dark)
        },
        vslope = plot_v_slope(a, language = lang, dark = is_dark),
        vent_eq = plot_ventilatory_equivalents(a, language = lang, dark = is_dark),
        gas = plot_gas_exchange(a, language = lang, dark = is_dark),
        hr = plot_heart_rate(a, language = lang, dark = is_dark),
        power = {
          s <- read_settings()
          plot_power(
            a,
            language = lang,
            expected_efficiency = (s$gross_efficiency %||% default_gross_efficiency_pct) / 100,
            dark = is_dark
          )
        },
        predicted = {
          s <- read_settings()
          sport_val <- s$athlete_sport
          sport <- if (!is.null(sport_val) && nchar(sport_val) > 0 && sport_val != "general") {
            sport_val
          } else {
            NULL
          }
          plot_predicted_comparison(
            a,
            sport = sport,
            level = s$athlete_level %||% "recreational",
            language = lang,
            dark = is_dark
          )
        },
        plot_cpet_panel(a, language = lang, dark = is_dark)
      )
    })

    shiny::observeEvent(input$plot_type, {
      session$sendCustomMessage("toggle_plot_narrow", list(
        id = ns("static_plot_wrap"),
        narrow = identical(input$plot_type, "threshold_panel")
      ))
    }, ignoreNULL = FALSE)

    output$static_plot <- shiny::renderPlot(
      {
        shiny::req(input$plot_type %in% static_types)
        p <- current_plot()
        shiny::req(p)
        p
      },
      res = 96,
      bg = "transparent",
      width = function() {
        cw <- session$clientData[[paste0("output_", ns("static_plot"), "_width")]] %||% 740
        cap <- switch(input$plot_type %||% "panel",
          threshold_panel = 440,
          panel = 740,
          percentile = 680,
          cw
        )
        max(260, min(cw, cap))
      },
      height = function() {
        switch(input$plot_type %||% "panel",
          panel = 680,
          threshold_panel = 660,
          vent_indices = 360,
          outliers = 420,
          percentile = 240,
          520
        )
      }
    )

    output$interactive_plot <- plotly::renderPlotly({
      shiny::req(!input$plot_type %in% static_types)
      p <- current_plot()
      shiny::req(p)
      plotly::ggplotly(p, tooltip = c("x", "y")) |>
        plotly::config(displayModeBar = TRUE, displaylogo = FALSE)
    })

    shiny::observeEvent(language(), {
      lang <- language()
      shiny::updateSelectInput(
        session, "plot_type",
        choices = plot_type_choices(lang),
        selected = input$plot_type %||% "panel"
      )
      shiny::updateCheckboxInput(session, "include_phases", label = tr("show_phases_toggle", lang))
      shiny::updateCheckboxInput(session, "show_rf_isolines", label = tr("show_rf_toggle", lang))
      session$sendCustomMessage("update_text", as.list(stats::setNames(
        tr("section_graphs", lang),
        ns("plots_header")
      )))
    })

    output$download_plot <- shiny::downloadHandler(
      filename = function() {
        fmt <- input$download_format %||% "png"
        paste0("cpet_", input$plot_type, "_", format(Sys.Date(), "%Y%m%d"), ".", fmt)
      },
      content = function(file) {
        p <- current_plot()
        fmt <- input$download_format %||% "png"

        dims <- switch(input$plot_type %||% "panel",
          panel = c(10, 9.5),
          threshold_panel = c(5.8, 9.2),
          vent_indices = c(10, 4.2),
          outliers = c(8.5, 4.5),
          percentile = c(8, 2.8),
          vslope = c(6, 6),
          c(7.5, 5.0)
        )

        ggplot2::ggsave(
          file,
          plot = p,
          device = fmt,
          width = dims[1L],
          height = dims[2L],
          dpi = 300
        )
      }
    )
  })
}
