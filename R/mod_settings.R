# Stage duration used when the file does not show one, in seconds.
default_stage_duration_s <- 180

# The laboratory defaults. The form starts on them, "Reset" returns to them,
# and a setting that differs from them is marked in its header.
settings_defaults <- function() {
  list(
    averaging_method = "rolling",
    averaging_window = 30,
    protocol = "auto",
    threshold_methods = c("v_slope", "ve_vo2", "end_tidal"),
    athlete_sport = "",
    athlete_level = "recreational",
    expected_cycling = "acsm",
    expected_treadmill = "leger",
    gross_efficiency = default_gross_efficiency_pct,
    report_sections = c("protocol_details", "stage_table", "athlete_profile",
                        "population_norms", "estimates_caveats")
  )
}

# Report sections the operator can include, with their label keys. Clinical
# notes are absent: they are printed whenever the operator has typed some.
# The economy and pre-test sections are absent too: the app has no field that
# supplies their data, so generate_report() could never print them.
report_section_keys <- c(
  thresholds = "section_thresholds_toggle",
  graphs = "section_graphs_toggle",
  stage_table = "section_stage_table_toggle",
  athlete_profile = "report_section_athlete_profile",
  population_norms = "section_population_norms",
  longitudinal = "report_section_longitudinal",
  protocol_details = "section_protocol_toggle",
  estimates_caveats = "report_section_estimates_caveats"
)

#' Settings Module UI
#'
#' @param id Module namespace ID.
#' @param language Language code ("en" or "fr").
#'
#' @return A Shiny UI element.
#'
#' @keywords internal
mod_settings_ui <- function(id, language = "en") {
  ns <- shiny::NS(id)
  defaults <- settings_defaults()
  label <- function(key) i18n_text(key, language)

  # An accordion header carries its own title plus a one-line summary of
  # what is set inside it, so the operator can read the whole
  # configuration without opening the panels.
  panel_title <- function(key, summary_id) {
    shiny::tagList(
      i18n_text(key, language),
      shiny::uiOutput(ns(summary_id), inline = TRUE, class = "accordion-hint")
    )
  }

  shiny::div(
    class = "panel",
    i18n_text("settings_title", language, shiny::h2, class = "panel-title"),
    i18n_text("settings_intro", language, shiny::p, class = "panel-intro"),

    bslib::accordion(
      id = ns("settings_accordion"),
      open = "averaging",

      # Averaging settings
      bslib::accordion_panel(
        title = panel_title("averaging_section", "avg_summary"),
        value = "averaging",
        shiny::div(
          class = "field-grid",
          shiny::selectInput(
            ns("avg_method"),
            label = label("averaging_method"),
            choices = stats::setNames(
              c("time", "breath", "rolling"),
              c(tr("method_time", language),
                tr("method_breath", language),
                tr("method_rolling", language))
            ),
            selected = defaults$averaging_method,
            width = "100%"
          ),
          shiny::sliderInput(
            ns("avg_window"),
            label = label("averaging_window"),
            min = 5,
            max = 60,
            value = defaults$averaging_window,
            step = 5,
            ticks = FALSE,
            post = " s",
            width = "100%"
          )
        )
      ),

      # Protocol settings
      bslib::accordion_panel(
        title = panel_title("protocol_section", "protocol_summary"),
        value = "protocol",
        shiny::div(
          class = "segmented-control",
          shiny::radioButtons(
            ns("protocol_type"),
            label = label("protocol"),
            choiceNames = list(label("protocol_auto"), label("protocol_step"),
                               label("protocol_ramp")),
            choiceValues = c("auto", "step", "ramp"),
            selected = defaults$protocol,
            inline = TRUE
          )
        ),
        shiny::div(
          class = "field-grid",
          shiny::selectInput(
            ns("modality"),
            label = label("modality_label"),
            choices = stats::setNames(
              c("cycling", "treadmill", "other"),
              c(tr("modality_cycling", language),
                tr("modality_treadmill", language),
                tr("modality_other", language))
            ),
            selected = "cycling",
            width = "100%"
          ),
          shiny::numericInput(
            ns("stage_duration"),
            label = label("stage_duration"),
            value = default_stage_duration_s,
            min = 30,
            max = 600,
            step = 30,
            width = "100%"
          ),
          shiny::numericInput(
            ns("starting_intensity"),
            label = tr("starting_intensity", language),
            value = NA,
            min = 0,
            max = 500,
            step = 5,
            width = "100%"
          ),
          shiny::numericInput(
            ns("increment_size"),
            label = tr("intensity_increment", language),
            value = NA,
            min = 0,
            max = 100,
            step = 5,
            width = "100%"
          ),
          shiny::conditionalPanel(
            condition = "input.modality == 'cycling'",
            ns = ns,
            class = "field-wide",
            shiny::selectInput(
              ns("expected_cycling"),
              label = label("expected_vo2_equation"),
              choices = expected_cycling_choices(language),
              selected = defaults$expected_cycling,
              width = "100%"
            )
          ),
          shiny::conditionalPanel(
            condition = "input.modality == 'treadmill'",
            ns = ns,
            class = "field-wide",
            shiny::selectInput(
              ns("expected_treadmill"),
              label = label("expected_vo2_equation"),
              choices = expected_treadmill_choices(language),
              selected = defaults$expected_treadmill,
              width = "100%"
            )
          ),
          shiny::conditionalPanel(
            condition = "input.modality == 'cycling' && input.expected_cycling == 'ge_custom'",
            ns = ns,
            shiny::numericInput(
              ns("gross_efficiency"),
              label = label("gross_efficiency_setting"),
              value = defaults$gross_efficiency,
              min = 10,
              max = 35,
              step = 1,
              width = "100%"
            )
          )
        )
      ),

      # Threshold detection settings
      bslib::accordion_panel(
        title = panel_title("threshold_section", "threshold_summary"),
        value = "thresholds",
        shiny::checkboxGroupInput(
          ns("threshold_methods"),
          label = label("threshold_methods"),
          choices = c(
            "V-slope" = "v_slope",
            "VE/VO\u2082" = "ve_vo2",
            "PetO\u2082 / PetCO\u2082" = "end_tidal",
            "VE/VCO\u2082" = "ve_vco2"
          ),
          selected = defaults$threshold_methods
        )
      ),

      # Athlete comparison settings
      bslib::accordion_panel(
        title = panel_title("athlete_comparison", "athlete_summary"),
        value = "athlete",
        shiny::div(
          class = "field-grid",
          shiny::selectInput(
            ns("athlete_sport"),
            label = label("athlete_sport"),
            choices = athlete_sport_choices(language),
            selected = defaults$athlete_sport,
            width = "100%"
          ),
          shiny::selectInput(
            ns("athlete_level"),
            label = label("athlete_level"),
            choices = stats::setNames(
              c("recreational", "competitive", "elite", "sedentary"),
              c(tr("recreational", language), tr("competitive", language),
                tr("elite", language), tr("sedentary", language))
            ),
            selected = defaults$athlete_level,
            width = "100%"
          )
        )
      )
    ),
    shiny::div(
      class = "panel-actions",
      goto_button("results", i18n_text("see_results", language),
                  class = "btn btn-primary"),
      shiny::actionButton(
        ns("reset_settings"),
        label = label("reset_defaults"),
        class = "btn-outline-secondary"
      )
    )
  )
}

#' Report Sections Checklist
#'
#' Belongs to the settings module, which stores the choice, but is displayed
#' on the Report tab, where the operator decides what to print.
#'
#' @param id Namespace id of the settings module.
#' @param language Language code.
#' @return A Shiny tag.
#' @keywords internal
mod_settings_sections_ui <- function(id, language = "en") {
  ns <- shiny::NS(id)
  shiny::checkboxGroupInput(
    ns("report_sections"),
    label = i18n_text("report_sections_label", language),
    choiceNames = unname(lapply(report_section_keys, i18n_text, language = language)),
    choiceValues = names(report_section_keys),
    selected = settings_defaults()$report_sections,
    width = "100%"
  )
}

# The empty choice is the stratum the analysis falls back on, not the absence
# of a comparison.
athlete_sport_choices <- function(language) {
  stats::setNames(
    c("", "cycling", "running", "triathlon", "general"),
    c(tr("athlete_none", language), tr("cycling", language), tr("running", language),
      tr("triathlon", language), tr("general", language))
  )
}

# The gross efficiency of each population is part of the choice, so the value in
# use is visible without another field.
expected_cycling_choices <- function(language) {
  levels <- c("sedentary", "recreational", "competitive", "elite")
  efficiency <- vapply(levels, expected_gross_efficiency, numeric(1))
  stats::setNames(
    c("acsm", paste0("ge_", levels), "ge_custom"),
    c("ACSM",
      sprintf(tr("expected_choice_ge", language),
              tolower(vapply(levels, tr, character(1), language = language)),
              vapply(efficiency, fmt_pct, character(1), language = language)),
      tr("expected_choice_ge_custom", language))
  )
}

expected_treadmill_choices <- function(language) {
  stats::setNames(
    c("leger", "leger_simplified", "acsm"),
    c(tr("expected_choice_leger", language),
      tr("expected_choice_leger_simplified", language),
      "ACSM")
  )
}

# The equation and gross efficiency (%) that the two dropdowns select.
expected_vo2_setting <- function(modality, cycling, treadmill, custom_efficiency) {
  efficiency <- default_gross_efficiency_pct
  equation <- switch(modality, cycling = cycling, treadmill = treadmill)
  if (identical(modality, "cycling") && startsWith(cycling, "ge_")) {
    equation <- "gross_efficiency"
    efficiency <- if (cycling != "ge_custom") {
      expected_gross_efficiency(sub("^ge_", "", cycling))
    } else if (is_valid_gross_efficiency(custom_efficiency)) {
      custom_efficiency
    } else {
      default_gross_efficiency_pct
    }
  }
  list(equation = equation, efficiency = efficiency)
}

#' Settings Module Server
#'
#' @param id Module namespace ID.
#' @param language Reactive language value.
#'
#' @param session_restore Optional reactive that yields a settings list to restore.
#'
#' @return A list with reactive values:
#'   - `settings`: Reactive list of analysis parameters.
#'
#' @keywords internal
mod_settings_server <- function(id, language, cpet_data = shiny::reactive(NULL),
                                session_restore = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    defaults <- settings_defaults()

    # Protocol values the form starts on for the open test.
    protocol_start <- shiny::reactiveVal(list(
      starting_intensity = NA, increment_size = NA,
      stage_duration = default_stage_duration_s
    ))
    # The numbers are in the unit of the detected modality, so both are
    # restored together.
    detected_modality <- shiny::reactiveVal("cycling")
    fill_protocol <- function() {
      shiny::updateSelectInput(session, "modality", selected = detected_modality())
      start <- protocol_start()
      for (field in names(start)) {
        shiny::updateNumericInput(session, field, value = start[[field]])
      }
    }

    # Auto-detect protocol when data changes
    shiny::observeEvent(cpet_data(), {
      data <- cpet_data()
      if (is.null(data)) return()

      config <- tryCatch(
        detect_protocol_config(data),
        error = function(e) NULL
      )
      if (is.null(config)) return()

      detected_modality(config@modality)

      # A field that was not detected returns to its default, so nothing
      # stays from the previous test.
      detected <- function(x, default) if (has_value(x)) x else default
      protocol_start(list(
        starting_intensity = detected(config@starting_intensity, NA),
        increment_size = detected(config@increment_size, NA),
        stage_duration = detected(config@stage_duration_s, default_stage_duration_s)
      ))
      fill_protocol()
    })

    # These two labels depend on the modality as well as on the language.
    shiny::observeEvent(list(input$modality, language()), {
      lang <- language()
      mod <- input$modality %||% "cycling"
      shiny::updateNumericInput(session, "starting_intensity",
        label = modality_label(mod, "start", lang)
      )
      shiny::updateNumericInput(session, "increment_size",
        label = modality_label(mod, "increment", lang)
      )
    })

    # Reactive settings list
    settings <- shiny::reactive({
      expected <- expected_vo2_setting(
        input$modality %||% "cycling",
        input$expected_cycling %||% defaults$expected_cycling,
        input$expected_treadmill %||% defaults$expected_treadmill,
        input$gross_efficiency
      )
      list(
        averaging_method = input$avg_method %||% "rolling",
        averaging_window = input$avg_window %||% 30,
        threshold_methods = input$threshold_methods %||% c("v_slope"),
        protocol = input$protocol_type %||% "auto",
        stage_duration = if (has_value(input$stage_duration)) {
          input$stage_duration
        } else {
          default_stage_duration_s
        },
        modality = input$modality %||% "cycling",
        starting_intensity = input$starting_intensity,
        increment_size = input$increment_size,
        athlete_sport = if (is.null(input$athlete_sport) || input$athlete_sport == "") {
          NULL
        } else {
          input$athlete_sport
        },
        athlete_level = input$athlete_level %||% "recreational",
        # An empty checklist is NULL here, and NULL means "every section" to
        # generate_report(), so it is passed on as an empty vector.
        report_sections = input$report_sections %||% character(),
        expected_equation = expected$equation,
        gross_efficiency = expected$efficiency
      )
    })

    # One-line summaries on the accordion headers. A value that differs from
    # the laboratory defaults is marked.
    setting_summary <- function(text, changed) {
      shiny::tagList(
        shiny::span(text),
        if (isTRUE(changed)) {
          shiny::span(class = "setting-changed", tr("setting_changed", language()))
        }
      )
    }

    output$avg_summary <- shiny::renderUI({
      s <- settings()
      lang <- language()
      method_label <- switch(s$averaging_method,
        time = tr("method_time", lang),
        breath = tr("method_breath", lang),
        tr("method_rolling", lang)
      )
      setting_summary(
        paste0(method_label, ", ", s$averaging_window, " s"),
        !identical(s$averaging_method, defaults$averaging_method) ||
          s$averaging_window != defaults$averaging_window
      )
    })

    output$protocol_summary <- shiny::renderUI({
      s <- settings()
      lang <- language()
      protocol_label <- switch(s$protocol,
        step = tr("protocol_step", lang),
        ramp = tr("protocol_ramp", lang),
        tr("protocol_auto", lang)
      )
      modality_text <- switch(s$modality,
        treadmill = tr("modality_treadmill", lang),
        other = tr("modality_other", lang),
        tr("modality_cycling", lang)
      )
      default_equation <- switch(s$modality,
        cycling = defaults$expected_cycling,
        treadmill = defaults$expected_treadmill
      )
      setting_summary(
        paste(protocol_label, tolower(modality_text), sep = ", "),
        !identical(s$protocol, defaults$protocol) ||
          !identical(s$expected_equation, default_equation)
      )
    })

    output$threshold_summary <- shiny::renderUI({
      methods <- settings()$threshold_methods
      lang <- language()
      n <- length(methods)
      setting_summary(
        if (n == 1L) tr("threshold_method_one", lang) else {
          sprintf(tr("threshold_method_count", lang), n)
        },
        !setequal(methods, defaults$threshold_methods)
      )
    })

    output$athlete_summary <- shiny::renderUI({
      s <- settings()
      lang <- language()
      sport_label <- if (is.null(s$athlete_sport)) {
        tr("athlete_none", lang)
      } else {
        tr(s$athlete_sport, lang)
      }
      setting_summary(
        paste(sport_label, tolower(tr(s$athlete_level, lang)), sep = ", "),
        !is.null(s$athlete_sport) ||
          !identical(s$athlete_level, defaults$athlete_level)
      )
    })

    # Put the laboratory defaults back. The report sections are left alone:
    # they are chosen on another tab.
    shiny::observeEvent(input$reset_settings, {
      shiny::updateSelectInput(session, "avg_method", selected = defaults$averaging_method)
      shiny::updateSliderInput(session, "avg_window", value = defaults$averaging_window)
      shiny::updateCheckboxGroupInput(session, "threshold_methods",
                                      selected = defaults$threshold_methods)
      shiny::updateRadioButtons(session, "protocol_type", selected = defaults$protocol)
      shiny::updateSelectInput(session, "athlete_sport", selected = defaults$athlete_sport)
      shiny::updateSelectInput(session, "athlete_level", selected = defaults$athlete_level)
      shiny::updateSelectInput(session, "expected_cycling",
                               selected = defaults$expected_cycling)
      shiny::updateSelectInput(session, "expected_treadmill",
                               selected = defaults$expected_treadmill)
      shiny::updateNumericInput(session, "gross_efficiency", value = defaults$gross_efficiency)
      fill_protocol()
    })

    # Dropdown choices for the new language. Passing `choices` without
    # `selected` makes Shiny fall back to the first choice, so re-labelling a
    # dropdown would silently discard what the user had picked.
    shiny::observeEvent(language(), {
      lang <- language()

      shiny::updateSelectInput(session, "avg_method",
        choices = stats::setNames(
          c("time", "breath", "rolling"),
          c(tr("method_time", lang), tr("method_breath", lang),
            tr("method_rolling", lang))
        ),
        selected = input$avg_method
      )

      shiny::updateSelectInput(session, "modality",
        choices = stats::setNames(
          c("cycling", "treadmill", "other"),
          c(tr("modality_cycling", lang), tr("modality_treadmill", lang),
            tr("modality_other", lang))
        ),
        selected = input$modality
      )

      shiny::updateSelectInput(session, "expected_cycling",
        choices = expected_cycling_choices(lang),
        selected = input$expected_cycling
      )
      shiny::updateSelectInput(session, "expected_treadmill",
        choices = expected_treadmill_choices(lang),
        selected = input$expected_treadmill
      )

      shiny::updateSelectInput(session, "athlete_sport",
        choices = athlete_sport_choices(lang),
        selected = input$athlete_sport
      )

      # The order has to match the one declared in the UI: it used to start
      # with "elite" here, so the reset above landed on elite and every
      # participant was silently compared against elite norms.
      shiny::updateSelectInput(session, "athlete_level",
        choices = stats::setNames(
          c("recreational", "competitive", "elite", "sedentary"),
          c(tr("recreational", lang), tr("competitive", lang),
            tr("elite", lang), tr("sedentary", lang))
        ),
        selected = input$athlete_level
      )
    }, ignoreInit = TRUE)

    # Optional restore of settings from a saved session (UI currently hidden).
    shiny::observeEvent(session_restore(), {
      rest <- session_restore()
      if (is.null(rest) || !is.list(rest)) return()
      s <- rest
      if (!is.null(s$averaging_method)) {
        shiny::updateSelectInput(session, "avg_method", selected = s$averaging_method)
      }
      if (!is.null(s$averaging_window)) {
        shiny::updateSliderInput(session, "avg_window", value = s$averaging_window)
      }
      if (!is.null(s$protocol)) {
        shiny::updateRadioButtons(session, "protocol_type", selected = s$protocol)
      }
      if (!is.null(s$modality)) {
        shiny::updateRadioButtons(session, "modality", selected = s$modality)
      }
      if (!is.null(s$athlete_sport)) {
        shiny::updateSelectInput(session, "athlete_sport", selected = s$athlete_sport)
      }
      if (!is.null(s$athlete_level)) {
        shiny::updateSelectInput(session, "athlete_level", selected = s$athlete_level)
      }
      if (!is.null(s$threshold_methods)) {
        shiny::updateCheckboxGroupInput(
          session, "threshold_methods",
          selected = s$threshold_methods
        )
      }
    }, ignoreNULL = TRUE)

    # Return settings
    list(
      settings = settings
    )
  })
}

# Modality-aware label for starting intensity / increment
modality_label <- function(modality, type = c("start", "increment"), language) {
  type <- match.arg(type)
  if (type == "start") {
    switch(modality,
      treadmill = tr("starting_speed", language),
      cycling = tr("starting_power", language),
      tr("starting_intensity", language)
    )
  } else {
    switch(modality,
      treadmill = tr("speed_increment", language),
      cycling = tr("power_increment", language),
      tr("intensity_increment", language)
    )
  }
}
