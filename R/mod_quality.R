#' Quality Assessment Module UI
#'
#' @description
#' Displays comprehensive data quality assessment including ACSM maximal
#' exercise criteria, protocol quality, and data quality metrics.
#'
#' @param id Module namespace ID.
#' @param language Language code ("en" or "fr").
#'
#' @return A Shiny UI element.
#'
#' @keywords internal
mod_quality_ui <- function(id, language = "en") {
  ns <- shiny::NS(id)
  title <- function(key) i18n_text(key, language, shiny::h2, class = "panel-title")

  shiny::div(
    class = "stack",

    shiny::uiOutput(ns("overall_summary"), class = "panel headline"),
    shiny::uiOutput(ns("recommendations")),

    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(6, 6)),
      fill = FALSE,
      class = "align-items-start",

      # Effort: the criteria, and the two that only the operator can supply.
      shiny::div(
        class = "panel",
        title("maximal_criteria"),
        shiny::uiOutput(ns("criteria_checklist")),
        shiny::div(
          class = "panel-section",
          i18n_text("optional_criteria", language, shiny::p, class = "panel-intro"),
          shiny::div(
            class = "field-grid",
            shiny::numericInput(
              ns("rpe_input"), i18n_text("rpe_label", language),
              value = NA, min = 6, max = 20, step = 1, width = "100%"
            ),
            shiny::numericInput(
              ns("lactate_input"), i18n_text("lactate_label", language),
              value = NA, min = 0, max = 30, step = 0.1, width = "100%"
            )
          )
        )
      ),

      shiny::div(
        class = "stack",
        shiny::div(class = "panel", title("protocol_quality"),
                   shiny::uiOutput(ns("protocol_metrics"))),
        shiny::div(class = "panel", title("data_quality"),
                   shiny::uiOutput(ns("data_metrics")))
      )
    ),

    bslib::accordion(
      id = ns("stage_accordion"),
      open = FALSE,
      bslib::accordion_panel(
        title = shiny::tagList(
          i18n_text("stage_details", language),
          shiny::span(class = "accordion-hint",
                      shiny::textOutput(ns("stage_count"), inline = TRUE))
        ),
        value = "stage_details",
        DT::dataTableOutput(ns("stage_table")),
        shiny::uiOutput(ns("stage_equation"))
      ),
      bslib::accordion_panel(
        title = i18n_text("outlier_cleaning_title", language),
        value = "outlier_cleaning",
        i18n_text("outlier_help", language, shiny::p),
        shiny::plotOutput(
          ns("outlier_plot"),
          height = "260px",
          brush = shiny::brushOpts(id = ns("outlier_brush"), resetOnNew = TRUE)
        ),
        shiny::div(
          class = "panel-actions",
          shiny::actionButton(
            ns("exclude_brushed"),
            i18n_text("exclude_brushed_points", language),
            class = "btn-outline-secondary btn-sm"
          ),
          shiny::actionButton(
            ns("reset_exclusions"),
            i18n_text("reset_exclusions", language),
            class = "btn-link btn-sm"
          )
        ),
        shiny::uiOutput(ns("cleaner_code"))
      )
    )
  )
}


#' Quality Assessment Module Server
#'
#' @param id Module namespace ID.
#' @param language Reactive language value.
#' @param cpet_data Reactive CpetData object from upload module.
#' @param analysis Reactive CpetAnalysis object from results module.
#' @param dark_mode Reactive flag, `TRUE` when plots are drawn on a dark surface.
#' @param participant Reactive participant as corrected by the operator, or `NULL`.
#' @param settings Reactive settings list from the settings module.
#'
#' @return A list with reactive values:
#'   - `quality`: Reactive QualityAssessment object.
#'   - `rpe`, `lactate`: The two optional criteria, or `NULL`.
#'
#' @keywords internal
mod_quality_server <- function(id, language, cpet_data, analysis,
                               dark_mode = shiny::reactive(FALSE),
                               participant = shiny::reactive(NULL),
                               settings = shiny::reactive(list())) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Manual breath outlier exclusions
    manual_excluded <- shiny::reactiveVal(integer())
    shiny::observeEvent(cpet_data(), {
      manual_excluded(integer())
    })

    cleaned_preview <- shiny::reactive({
      data <- cpet_data()
      shiny::req(data)
      clean_breaths(
        data,
        method = "local",
        remove = FALSE,
        excluded_rows = manual_excluded()
      )
    })

    shiny::observeEvent(input$exclude_brushed, {
      cp <- cleaned_preview()
      shiny::req(cp, input$outlier_brush)
      df_plot <- cp@breaths
      df_plot$time_min <- df_plot$time_s / 60
      df_plot$.row_idx <- seq_len(nrow(df_plot))
      brushed <- shiny::brushedPoints(df_plot, input$outlier_brush, xvar = "time_min", yvar = "vo2_ml")
      if (nrow(brushed) > 0L) {
        manual_excluded(sort(unique(c(manual_excluded(), brushed$.row_idx))))
      }
    })

    shiny::observeEvent(input$reset_exclusions, {
      manual_excluded(integer())
    })

    output$outlier_plot <- shiny::renderPlot({
      cp <- cleaned_preview()
      shiny::req(cp)
      plot_outliers(cp, language = language(), dark = isTRUE(dark_mode()))
    }, res = 96, bg = "transparent",
    alt = shiny::reactive(tr("alt_outliers", language())))

    # The exclusions are not applied to the analysis in the app, so the code
    # that applies them is given instead.
    output$cleaner_code <- shiny::renderUI({
      rows <- manual_excluded()
      if (length(rows) == 0L) return(NULL)
      shiny::div(
        class = "mt-3",
        shiny::p(sprintf(tr("outlier_code_intro", language()), length(rows))),
        shiny::tags$pre(
          sprintf("set_outliers(data, rows = c(%s))", paste(rows, collapse = ", "))
        )
      )
    })

    # Effort rating and lactate count as soon as they are typed. The delay
    # avoids assessing "1" on the way to "18", and a value outside the scale
    # is ignored.
    optional_value <- function(input_id, low, high) {
      shiny::debounce(shiny::reactive({
        x <- input[[input_id]]
        if (is.null(x) || !is.finite(x) || x < low || x > high) NULL else x
      }), 600)
    }
    rpe_value <- optional_value("rpe_input", 6, 20)
    lactate_value <- optional_value("lactate_input", 0, 30)

    # Both belong to one test.
    shiny::observeEvent(cpet_data(), {
      shiny::updateNumericInput(session, "rpe_input", value = NA)
      shiny::updateNumericInput(session, "lactate_input", value = NA)
    })

    expected <- shiny::reactive({
      s <- settings()
      list(
        modality = s$modality %||% "auto",
        equation = s$expected_equation,
        efficiency = (s$gross_efficiency %||% default_gross_efficiency_pct) / 100
      )
    })

    # Compute quality assessment
    quality <- shiny::reactive({
      data <- cpet_data()
      shiny::req(data)

      # The predicted maximal heart rate depends on the age.
      corrected <- participant()
      if (!is.null(corrected)) data@participant <- corrected

      # The effort criteria use the averaged data, as in the report, so the
      # two always give the same verdict.
      a <- tryCatch(analysis(), error = function(e) NULL)
      assess_quality(data, rpe = rpe_value(), lactate = lactate_value(),
                     language = language(),
                     criteria_data = if (!is.null(a)) a@data,
                     modality = expected()$modality,
                     expected_equation = expected()$equation,
                     expected_efficiency = expected()$efficiency)
    })

    # Render overall summary
    output$overall_summary <- shiny::renderUI({
      q <- quality()
      lang <- language()
      ec <- q@exercise_criteria

      shiny::div(
        class = "headline-metrics",
        metric_cell(
          tr("effort_level", lang),
          tr(paste0("determination_", ec@determination), lang),
          class = "metric-primary metric-word",
          note = status_text(
            effort_status(ec@determination),
            sprintf(tr("criteria_count_long", lang), ec@criteria_met, ec@criteria_available)
          )
        ),
        shiny::div(
          class = "headline-secondary",
          metric_cell(tr("overall_grade", lang), q@overall_grade,
                      note = sprintf("%.0f/100", q@overall_score)),
          metric_cell(
            tr("data_quality", lang),
            sprintf("%.0f", q@data_quality@overall_score), "/100",
            note = status_text(rating_status(q@data_quality@overall_rating),
                               tr(paste0("rating_", q@data_quality@overall_rating), lang))
          ),
          metric_cell(
            tr("protocol_quality", lang),
            sprintf("%.0f", q@protocol_quality@overall_score), "/100",
            note = status_text(rating_status(q@protocol_quality@overall_rating),
                               tr(paste0("rating_", q@protocol_quality@overall_rating), lang))
          )
        )
      )
    })

    # Render criteria checklist
    output$criteria_checklist <- shiny::renderUI({
      q <- quality()
      lang <- language()

      if (is.null(q)) return(NULL)

      ec <- q@exercise_criteria

      # Build checklist items
      items <- list()

      # RER criterion
      items[[length(items) + 1]] <- criterion_item(
        met = ec@rer_met,
        label = sprintf("%s \u2265 1.10", tr("rer", lang)),
        value = sprintf("%.2f", ec@peak_rer),
        lang = lang
      )

      # HR criterion
      if (!is.null(ec@hr_met)) {
        items[[length(items) + 1]] <- criterion_item(
          met = ec@hr_met,
          label = paste(tr("hr", lang), "\u2265", fmt_pct(85, 0, lang), tr("of_predicted", lang)),
          value = sprintf("%.0f %s (%s)",
                          ec@peak_hr, tr("unit_bpm", lang),
                          fmt_pct(ec@hr_pct_predicted, 0, lang)),
          lang = lang
        )
      }

      # Plateau criterion
      items[[length(items) + 1]] <- criterion_item(
        met = ec@plateau_met,
        label = tr_ui("vo2_plateau", lang),
        value = if (ec@vo2_plateau_detected) {
          sprintf("%s = %.0f %s", "\u0394VO\u2082", ec@vo2_plateau_delta, tr("unit_ml_min", lang))
        } else {
          tr("not_detected", lang)
        },
        lang = lang
      )

      # RPE criterion (optional)
      if (!is.null(ec@rpe_met)) {
        items[[length(items) + 1]] <- criterion_item(
          met = ec@rpe_met,
          label = sprintf("%s \u2265 17", tr("rpe", lang)),
          value = sprintf("%.0f", ec@rpe_reported),
          lang = lang
        )
      } else {
        items[[length(items) + 1]] <- criterion_item(
          met = NULL,
          label = sprintf("%s \u2265 17", tr("rpe", lang)),
          value = tr("not_recorded", lang),
          lang = lang
        )
      }

      # Lactate criterion (optional)
      if (!is.null(ec@lactate_met)) {
        items[[length(items) + 1]] <- criterion_item(
          met = ec@lactate_met,
          label = sprintf("%s \u2265 8.0 mmol/L", tr("lactate", lang)),
          value = sprintf("%.1f mmol/L", ec@lactate_mmol),
          lang = lang
        )
      } else {
        items[[length(items) + 1]] <- criterion_item(
          met = NULL,
          label = sprintf("%s \u2265 8.0 mmol/L", tr("lactate", lang)),
          value = tr("not_recorded", lang),
          lang = lang
        )
      }

      shiny::div(class = "check-list", items)
    })

    # Render protocol metrics
    output$protocol_metrics <- shiny::renderUI({
      q <- quality()
      lang <- language()

      if (is.null(q)) return(NULL)

      pq <- q@protocol_quality

      items <- list()

      # VO2/W slope
      if (!is.null(pq@actual_vo2_slope)) {
        items[[length(items) + 1]] <- metric_row(
          label = tr_ui("vo2_slope", lang),
          value = sprintf("%.1f %s", pq@actual_vo2_slope, tr("unit_ml_min_w", lang)),
          status = if (!is.null(pq@slope_acceptable) && pq@slope_acceptable) "ok" else "caution",
          lang = lang
        )

        if (!is.null(pq@expected_vo2_slope)) {
          items[[length(items) + 1]] <- metric_row(
            label = tr("expected_slope", lang),
            value = sprintf("%.1f %s", pq@expected_vo2_slope, tr("unit_ml_min_w", lang)),
            status = "neutral",
            lang = lang
          )
        }

        if (!is.null(pq@slope_deviation_pct)) {
          items[[length(items) + 1]] <- metric_row(
            label = tr("deviation", lang),
            value = fmt_pct(pq@slope_deviation_pct, 1, lang, signed = TRUE),
            status = if (abs(pq@slope_deviation_pct) <= 15) "ok" else "caution",
            lang = lang
          )
        }
      }

      # R-squared
      if (!is.null(pq@r_squared)) {
        items[[length(items) + 1]] <- metric_row(
          label = "R\u00B2",
          value = sprintf("%.3f", pq@r_squared),
          status = if (pq@r_squared >= 0.90) "ok" else "caution",
          lang = lang
        )
      }

      # Exercise duration
      if (!is.null(pq@exercise_duration_s)) {
        duration_min <- pq@exercise_duration_s / 60
        items[[length(items) + 1]] <- metric_row(
          label = tr("exercise_duration", lang),
          value = sprintf("%.1f %s", duration_min, tr("unit_minutes", lang)),
          status = if (!is.null(pq@duration_optimal) && pq@duration_optimal) "ok" else "caution",
          lang = lang
        )
      }

      shiny::div(class = "check-list", items)
    })

    # Render data metrics
    output$data_metrics <- shiny::renderUI({
      q <- quality()
      lang <- language()

      if (is.null(q)) return(NULL)

      dq <- q@data_quality

      items <- list()

      # Aberrant breaths
      items[[length(items) + 1]] <- metric_row(
        label = tr("aberrant_breaths", lang),
        value = sprintf("%s (n = %d)", fmt_pct(dq@pct_aberrant, 1, lang), dq@n_aberrant),
        status = if (dq@aberrant_acceptable) "ok" else "caution",
        lang = lang
      )

      # Missing HR
      if (!is.null(dq@pct_missing_hr)) {
        items[[length(items) + 1]] <- metric_row(
          label = tr("missing_hr", lang),
          value = fmt_pct(dq@pct_missing_hr, 1, lang),
          status = if (!is.null(dq@hr_acceptable) && dq@hr_acceptable) "ok" else "caution",
          lang = lang
        )
      }

      # Baseline CV
      if (!is.null(dq@baseline_vo2_cv)) {
        items[[length(items) + 1]] <- metric_row(
          label = tr("baseline_cv", lang),
          value = fmt_pct(dq@baseline_vo2_cv, 1, lang),
          status = if (!is.null(dq@baseline_stable) && dq@baseline_stable) "ok" else "caution",
          lang = lang
        )
      }

      # Calibration drift
      items[[length(items) + 1]] <- metric_row(
        label = tr("calibration_drift", lang),
        value = if (dq@calibration_drift_detected) tr("detected", lang) else tr("not_detected", lang),
        status = if (dq@calibration_drift_detected) "caution" else "ok",
        lang = lang
      )

      # Signal quality
      items[[length(items) + 1]] <- metric_row(
        label = tr("signal_quality", lang),
        value = tr(paste0("rating_", dq@signal_quality_rating), lang),
        status = rating_status(dq@signal_quality_rating),
        lang = lang
      )

      shiny::div(class = "check-list", items)
    })

    # Counts shown on the accordion headers, so the operator sees how much
    # is inside without opening the panel.
    output$stage_count <- shiny::renderText({
      q <- quality()
      stages <- if (is.null(q)) NULL else q@protocol_quality@stage_details
      if (is.null(stages) || nrow(stages) == 0) return("")
      sprintf(tr("stage_count", language()), nrow(stages))
    })

    # Render stage table
    output$stage_table <- DT::renderDataTable({
      q <- quality()
      lang <- language()

      if (is.null(q) || is.null(q@protocol_quality@stage_details)) {
        return(NULL)
      }

      with_unit <- function(key, unit) sprintf("%s (%s)", tr_ui(key, lang), unit)
      columns <- c(
        power_w = with_unit("power", tr("unit_watts", lang)),
        speed_kmh = with_unit("speed", tr("unit_kmh", lang)),
        n_breaths = tr("breaths_label", lang),
        actual_vo2 = with_unit("actual_vo2", tr("unit_ml_min", lang)),
        expected_vo2 = with_unit("expected_vo2", tr("unit_ml_min", lang)),
        deviation_pct = with_unit("deviation", "%")
      )
      df <- as.data.frame(q@protocol_quality@stage_details)
      df <- df[, intersect(names(columns), names(df)), drop = FALSE]
      digits <- ifelse(names(df) %in% c("speed_kmh", "deviation_pct"), 1, 0)
      deviation <- match("deviation_pct", names(df))
      names(df) <- unname(columns[names(df)])

      dt <- DT::datatable(
        df,
        options = list(paging = FALSE, dom = "t", ordering = FALSE),
        rownames = FALSE,
        class = "table table-clean",
        selection = "none",
        style = "bootstrap5"
      )
      for (i in seq_along(df)) dt <- DT::formatRound(dt, i, digits[[i]], mark = "")
      if (!is.na(deviation)) {
        # Same limit as the protocol slope: 15 % from the expected value.
        dt <- DT::formatStyle(
          dt, deviation,
          backgroundColor = DT::styleInterval(
            c(-15, 15), c("var(--caution-bg)", "transparent", "var(--caution-bg)")
          )
        )
      }
      dt
    })

    # The equation behind the expected values, and where it applies.
    output$stage_equation <- shiny::renderUI({
      pq <- quality()@protocol_quality
      lang <- language()
      if (is.null(pq@stage_details)) return(NULL)
      shiny::p(
        class = "field-help mt-2",
        subscript_gases(describe_expected_vo2(
          pq@modality, pq@expected_vo2_equation, expected()$efficiency, lang
        )),
        tr("expected_change_setting", lang)
      )
    })

    # Recommendations are actions, so they are shown when there are some and
    # take no space otherwise.
    output$recommendations <- shiny::renderUI({
      q <- quality()
      lang <- language()
      recs <- setdiff(unlist(q@data_quality@recommendations), tr("rec_none", lang))
      if (length(recs) == 0) return(NULL)
      notice(
        "caution", tr("recommendations", lang),
        shiny::tags$ul(lapply(subscript_gases(recs), shiny::tags$li))
      )
    })

    # Return quality assessment
    list(
      quality = quality,
      rpe = rpe_value,
      lactate = lactate_value,
      excluded_rows = manual_excluded
    )
  })
}


#' Create Criterion Item
#'
#' @param met Logical or NULL indicating if criterion was met
#' @param label Criterion label
#' @param value Achieved value
#' @param lang Language code
#' @return Shiny tag
#' @keywords internal
criterion_item <- function(met, label, value, lang) {
  status <- if (is.null(met)) "neutral" else if (met) "ok" else "alert"
  spoken <- if (is.null(met)) NULL else tr(if (met) "criterion_met" else "criterion_not_met", lang)
  shiny::div(
    class = paste0("check-row check-", status),
    if (is.null(met)) {
      decorative_icon("circle", class = "status-icon status-neutral")
    } else {
      status_icon(status)
    },
    shiny::span(class = "check-label", label,
                if (!is.null(spoken)) shiny::span(class = "visually-hidden", paste0(" (", spoken, ")"))),
    shiny::span(class = "check-value", value)
  )
}


#' Create Metric Row
#'
#' @param label Metric label
#' @param value Metric value
#' @param status One of "ok", "caution", "alert" or "neutral"
#' @param lang Language code
#' @return Shiny tag
#' @keywords internal
metric_row <- function(label, value, status = "neutral", lang = "en") {
  spoken <- switch(status,
    ok = tr("status_within_limits", lang),
    caution = ,
    alert = tr("status_outside_limits", lang)
  )
  shiny::div(
    class = paste0("check-row check-", status),
    if (identical(status, "neutral")) {
      shiny::span(class = "status-icon")
    } else {
      status_icon(status)
    },
    shiny::span(
      class = "check-label", label,
      if (!is.null(spoken)) shiny::span(class = "visually-hidden", paste0(" (", spoken, ")"))
    ),
    shiny::span(class = "check-value", value)
  )
}
