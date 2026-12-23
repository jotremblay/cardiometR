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
mod_plots_ui <- function(id, language = "en") {
  ns <- shiny::NS(id)

  static_types <- "['panel', 'threshold_panel', 'vent_indices', 'outliers', 'percentile']"

  shiny::div(
    class = "panel",
    shiny::div(
      class = "panel-head plot-toolbar",
      shiny::div(
        class = "plot-choice",
        shiny::selectInput(
          ns("plot_type"),
          label = i18n_text("plot_choice", language, class = "visually-hidden"),
          choices = plot_type_choices(language),
          selected = "panel",
          width = "260px"
        )
      ),
      shiny::div(
        class = "plot-export",
        shiny::selectInput(
          ns("download_format"),
          label = i18n_text("download_format", language, class = "visually-hidden"),
          choices = c("PNG" = "png", "SVG" = "svg"),
          width = "90px"
        ),
        shiny::downloadButton(
          ns("download_plot"),
          label = i18n_text("export", language),
          icon = NULL,
          class = "btn-outline-secondary"
        )
      )
    ),
    shiny::conditionalPanel(
      condition = "input.plot_type == 'panel'",
      ns = ns,
      shiny::div(
        class = "plot-options",
        shiny::checkboxInput(ns("include_phases"),
                             i18n_text("show_phases_toggle", language), value = FALSE),
        shiny::checkboxInput(ns("show_rf_isolines"),
                             i18n_text("show_rf_toggle", language), value = FALSE),
        shiny::numericInput(
          ns("mvv_input"),
          label = i18n_text("mvv_input_label", language),
          value = NA_real_, min = 20, max = 350, step = 5, width = "auto"
        )
      )
    ),
    shiny::conditionalPanel(
      condition = paste0(static_types, ".indexOf(input.plot_type) !== -1"),
      ns = ns,
      shiny::div(
        class = "plot-container",
        shiny::plotOutput(ns("static_plot"), height = "auto")
      )
    ),
    shiny::conditionalPanel(
      condition = paste0(static_types, ".indexOf(input.plot_type) === -1"),
      ns = ns,
      shiny::div(
        class = "plot-container",
        plotly::plotlyOutput(ns("interactive_plot"), height = "550px")
      )
    )
  )
}

#' Plots Module Server
#'
#' @param id Module namespace ID.
#' @param language Reactive language value.
#' @param analysis Reactive CpetAnalysis object from results module.
#' @param settings Reactive settings list from settings module (optional).
#' @param dark_mode Reactive flag, `TRUE` when plots are drawn on a dark surface.
#' @param test Reactive that changes when another test is opened.
#'
#' @keywords internal
mod_plots_server <- function(id, language, analysis, settings = NULL,
                             dark_mode = shiny::reactive(FALSE),
                             test = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # The maximal voluntary ventilation belongs to one person.
    shiny::observeEvent(test(), {
      shiny::updateNumericInput(session, "mvv_input", value = NA)
    })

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
            expected_equation = s$expected_equation,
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
            # This figure is always VO2 against power.
            expected_equation = if (identical(s$modality, "cycling")) s$expected_equation,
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
          threshold_panel = 520,
          panel = 940,
          percentile = 680,
          cw
        )
        # Below these widths the text overlaps or is cut; the container then
        # scrolls.
        floor <- switch(input$plot_type %||% "panel",
          panel = 700,
          vent_indices = 640,
          outliers = 520,
          percentile = {
            p <- tryCatch(current_plot(), error = function(e) NULL)
            if (is_placeholder(p)) 260 else 480
          },
          260
        )
        max(floor, min(cw, cap))
      },
      height = function() {
        switch(input$plot_type %||% "panel",
          panel = 740,
          threshold_panel = 720,
          vent_indices = 360,
          outliers = 420,
          percentile = 240,
          520
        )
      },
      alt = shiny::reactive({
        type <- input$plot_type %||% "panel"
        choices <- plot_type_choices(language())
        names(choices)[match(type, choices)]
      })
    )

    # Only the crossing of the limit redraws the plot, not every resize.
    narrow_plot <- shiny::reactive({
      width <- session$clientData[[paste0("output_", ns("interactive_plot"), "_width")]]
      has_value(width) && width < 480
    })

    output$interactive_plot <- plotly::renderPlotly({
      shiny::req(!input$plot_type %in% static_types)
      p <- current_plot()
      shiny::req(p)
      plotly::ggplotly(p, tooltip = c("x", "y")) |>
        # Below this width the toolbar covers the title.
        plotly::config(
          displayModeBar = if (narrow_plot()) FALSE else "hover",
          displaylogo = FALSE
        )
    })

    shiny::observeEvent(language(), {
      lang <- language()
      shiny::updateSelectInput(
        session, "plot_type",
        choices = plot_type_choices(lang),
        selected = input$plot_type %||% "panel"
      )
    }, ignoreInit = TRUE)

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
