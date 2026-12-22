# Threshold review: the operator inspects the automatic detection, corrects
# it by hand, or compares the detection methods side by side.

#' Threshold Review Module UI
#'
#' @param id Module namespace ID.
#' @param language Language code ("en" or "fr").
#'
#' @return A Shiny UI element.
#'
#' @keywords internal
mod_thresholds_ui <- function(id, language = "en") {
  ns <- shiny::NS(id)
  label <- function(key) i18n_text(key, language)

  shiny::div(
    class = "panel",
    shiny::div(
      class = "panel-head",
      i18n_text("threshold_review", language, shiny::h2, class = "panel-title"),
      shiny::div(
        class = "segmented-control",
        shiny::radioButtons(
          ns("mode"),
          label = i18n_text("threshold_review", language, class = "visually-hidden"),
          choiceNames = list(label("threshold_mode_auto"), label("threshold_mode_adjust"),
                             label("threshold_mode_compare")),
          choiceValues = c("auto", "adjust", "compare"),
          selected = "auto",
          inline = TRUE
        )
      )
    ),
    bslib::layout_columns(
      col_widths = bslib::breakpoints(sm = 12, lg = c(7, 5)),
      fill = FALSE,
      class = "align-items-start",
      shiny::div(
        shiny::div(
          class = "segmented-control",
          shiny::radioButtons(
            ns("plot_view"),
            label = i18n_text("plot_choice", language, class = "visually-hidden"),
            choiceNames = list("V-slope", label("threshold_panel_view")),
            choiceValues = c("vslope", "panel"),
            selected = "vslope",
            inline = TRUE
          )
        ),
        shiny::div(
          class = "plot-container",
          shiny::plotOutput(ns("vslope_plot"), height = "auto")
        )
      ),
      shiny::div(
        class = "stack",
        shiny::uiOutput(ns("mode_banner")),
        shiny::conditionalPanel(
          condition = "input.mode == 'compare'",
          ns = ns,
          shiny::uiOutput(ns("method_cards"))
        ),
        shiny::conditionalPanel(
          condition = "input.mode == 'adjust'",
          ns = ns,
          shiny::sliderInput(
            ns("vt1_vo2"),
            label = shiny::tagList(label("vt1_short"), " (mL/min)"),
            min = 0, max = 1, value = 0, step = threshold_step, ticks = FALSE, sep = "", width = "100%"
          ),
          shiny::sliderInput(
            ns("vt2_vo2"),
            label = shiny::tagList(label("vt2_short"), " (mL/min)"),
            min = 0, max = 1, value = 1, step = threshold_step, ticks = FALSE, sep = "", width = "100%"
          )
        ),
        i18n_text("threshold_audit_note", language, shiny::p, class = "field-help")
      )
    )
  )
}

# Slider step, in mL/min.
threshold_step <- 10


#' Threshold Review Module Server
#'
#' @param id Module namespace ID.
#' @param language Reactive language value.
#' @param averaged_data Reactive averaged `CpetData`, or NULL.
#' @param settings Reactive settings list from the settings module.
#' @param override A `reactiveVal` the module writes the manual correction
#'   into. `NULL` means the automatic detection stands. Otherwise a list with
#'   `vt1_vo2`, `vt2_vo2`, the origin of each (`vt1_source`, `vt2_source`:
#'   `"auto"`, `"manual"` or a method key) and an overall `source`.
#' @param dark_mode Reactive flag, `TRUE` when plots are drawn on a dark surface.
#' @param test Reactive that changes when another test is opened.
#'
#' @keywords internal
mod_thresholds_server <- function(id, language, averaged_data, settings,
                                  override, dark_mode = shiny::reactive(FALSE),
                                  test = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # The automatic detection, recomputed whenever the data or the chosen
    # methods change. This is the proposal the operator reviews.
    auto_thresholds <- shiny::reactive({
      data <- averaged_data()
      if (is.null(data)) return(NULL)
      methods <- settings()$threshold_methods
      if (length(methods) == 0) return(NULL)
      tryCatch(
        detect_thresholds(data, methods = methods,
                          window_s = settings()$averaging_window %||% 30),
        error = function(e) NULL
      )
    })

    # Detection per method, for the comparison view.
    method_thresholds <- shiny::reactive({
      data <- averaged_data()
      if (is.null(data)) return(list())
      methods <- settings()$threshold_methods
      if (length(methods) == 0) return(list())
      stats::setNames(
        lapply(methods, function(m) {
          tryCatch(
            detect_thresholds(data, methods = m,
                              window_s = settings()$averaging_window %||% 30),
            error = function(e) NULL
          )
        }),
        methods
      )
    })

    vo2_range <- shiny::reactive({
      data <- averaged_data()
      if (is.null(data)) return(NULL)
      vo2 <- exercise_breaths(data)$vo2_ml
      vo2 <- vo2[is.finite(vo2)]
      if (length(vo2) < 2) return(NULL)
      range(vo2)
    })

    # The slider grid is anchored on the value it shows. Otherwise the step
    # would round the detected value, and an untouched slider would look like
    # a manual correction.
    set_slider <- function(id, value) {
      rng <- vo2_range()
      value <- round(value)
      low <- value - threshold_step * floor((value - rng[1]) / threshold_step)
      shiny::updateSliderInput(session, id, min = low, max = round(rng[2]),
                               value = value)
    }

    placeholder <- shiny::reactiveValues(vt1 = NULL, vt2 = NULL)

    # Another test always starts without a correction.
    detected_on <- NULL
    shiny::observeEvent(test(), {
      detected_on <<- NULL
      override(NULL)
    }, priority = 10)

    # New data or new methods: the previous correction no longer applies, and
    # the sliders start on the automatic proposal, so "adjust" means nudging
    # the detection rather than starting from nothing. The settings also hold
    # choices that have no effect on the detection, such as the report
    # sections; those must not remove a correction.
    shiny::observeEvent(list(auto_thresholds(), vo2_range()), {
      data <- averaged_data()
      basis <- list(
        if (!is.null(data)) rlang::hash(data@breaths),
        settings()$threshold_methods,
        settings()$averaging_window
      )
      if (identical(basis, detected_on)) return()
      if (!is.null(detected_on) && !is.null(override())) {
        shiny::showNotification(tr("threshold_correction_removed", language()),
                                type = "warning", duration = 10)
      }
      detected_on <<- basis
      override(NULL)
      rng <- vo2_range()
      th <- auto_thresholds()
      if (is.null(rng) || is.null(th)) return()

      start <- c(vt1 = 0.4, vt2 = 0.75)
      for (id in names(start)) {
        detected <- S7::prop(th, paste0(id, "_vo2"))
        # A slider needs a position even when nothing was detected. That
        # position is remembered, so it is never taken for a threshold.
        placeholder[[id]] <- if (!has_value(detected)) round(rng[1] + diff(rng) * start[[id]])
        set_slider(paste0(id, "_vo2"), if (has_value(detected)) detected else placeholder[[id]])
      }
    })

    # Value and origin of one threshold as it stands now.
    in_force <- function(id) {
      field <- paste0(id, "_vo2")
      ov <- override()
      if (!is.null(ov)) {
        return(list(vo2 = ov[[field]], source = ov[[paste0(id, "_source")]]))
      }
      th <- auto_thresholds()
      list(vo2 = if (!is.null(th)) S7::prop(th, field), source = "auto")
    }

    # Store the pair, or clear the override when both are the detected values.
    store <- function(vt1, vt2) {
      sources <- c(vt1$source, vt2$source)
      if (all(sources == "auto")) {
        override(NULL)
        return()
      }
      override(list(
        vt1_vo2 = vt1$vo2, vt2_vo2 = vt2$vo2,
        vt1_source = vt1$source, vt2_source = vt2$source,
        source = if ("manual" %in% sources) "manual" else setdiff(sources, "auto")[[1L]]
      ))
    }

    # A slider that still shows the value in force keeps its origin; one that
    # was moved is a manual correction.
    from_slider <- function(id, value) {
      same <- function(x) has_value(x) && abs(x - value) < 1
      current_point <- in_force(id)
      untouched <- !has_value(current_point$vo2) && same(placeholder[[id]])
      if (untouched || same(current_point$vo2)) return(current_point)
      th <- auto_thresholds()
      detected <- if (!is.null(th)) S7::prop(th, paste0(id, "_vo2"))
      if (same(detected)) return(list(vo2 = detected, source = "auto"))
      list(vo2 = value, source = "manual")
    }

    # Nothing is overridden until the operator leaves automatic mode.
    shiny::observeEvent(list(input$mode, input$vt1_vo2, input$vt2_vo2), {
      mode <- input$mode %||% "auto"
      if (identical(mode, "auto")) {
        override(NULL)
        th <- auto_thresholds()
        if (!is.null(th) && !is.null(vo2_range())) {
          for (id in c("vt1", "vt2")) {
            detected <- S7::prop(th, paste0(id, "_vo2"))
            if (has_value(detected)) {
              set_slider(paste0(id, "_vo2"), detected)
            }
          }
        }
        return()
      }
      if (identical(mode, "adjust")) {
        shiny::req(input$vt1_vo2, input$vt2_vo2)
        store(from_slider("vt1", input$vt1_vo2), from_slider("vt2", input$vt2_vo2))
      }
    })

    # "Use" on a method card adopts what that method detected. Most methods
    # find only one threshold; the other one then stays as it was.
    shiny::observeEvent(input$keep_method, {
      chosen <- input$keep_method
      th <- method_thresholds()[[chosen]]
      if (is.null(th)) return()
      points <- lapply(c(vt1 = "vt1", vt2 = "vt2"), function(id) {
        value <- S7::prop(th, paste0(id, "_vo2"))
        if (!has_value(value)) return(in_force(id))
        set_slider(paste0(id, "_vo2"), value)
        list(vo2 = value, source = chosen)
      })
      store(points$vt1, points$vt2)
    })

    # The thresholds currently in force: the override when there is one,
    # the automatic detection otherwise.
    current <- shiny::reactive({
      ov <- override()
      th <- auto_thresholds()
      if (is.null(ov)) return(th)
      list(vt1_vo2 = ov$vt1_vo2, vt2_vo2 = ov$vt2_vo2)
    })

    output$mode_banner <- shiny::renderUI({
      lang <- language()
      mode <- input$mode %||% "auto"
      th <- auto_thresholds()
      if (is.null(th)) {
        return(notice("caution", tr("message_no_thresholds", lang)))
      }
      if (!identical(mode, "auto")) {
        return(shiny::p(tr(paste0("threshold_blurb_", mode), lang)))
      }

      confidence <- th@confidence %||% "low"
      notice(
        switch(confidence, high = "ok", moderate = "neutral", "caution"),
        paste(with_colon(tr("threshold_confidence", lang), lang),
              tolower(tr(paste0("confidence_", confidence), lang))),
        shiny::p(tr("threshold_blurb_auto", lang))
      )
    })

    output$method_cards <- shiny::renderUI({
      lang <- language()
      ths <- method_thresholds()
      if (length(ths) == 0) return(NULL)
      ov <- override()

      row <- function(m) {
        th <- ths[[m]]
        found <- fmt_vo2(th, "vt1") != "\u2013" || fmt_vo2(th, "vt2") != "\u2013"
        kept <- m %in% c(ov$vt1_source, ov$vt2_source)
        shiny::tags$tr(
          shiny::tags$th(scope = "row", threshold_method_label(m, lang)),
          shiny::tags$td(fmt_vo2(th, "vt1")),
          shiny::tags$td(fmt_vo2(th, "vt2")),
          shiny::tags$td(
            if (kept) {
              shiny::span(`data-kept` = m, tabindex = "-1",
                          status_text("ok", tr("threshold_kept", lang)))
            } else if (found) {
              shiny::tags$button(
                type = "button",
                class = "btn btn-outline-secondary btn-sm method-keep",
                `aria-label` = paste(tr("threshold_keep", lang),
                                     threshold_method_label(m, lang)),
                `data-keep` = m,
                onclick = sprintf(
                  "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                  ns("keep_method"), m
                ),
                tr("threshold_keep", lang)
              )
            }
          )
        )
      }

      shiny::div(
        class = "table-responsive",
        shiny::tags$table(
          class = "table table-clean",
          shiny::tags$thead(shiny::tags$tr(
            shiny::tags$th(scope = "col", tr("method_label", lang)),
            shiny::tags$th(scope = "col", tr("vt1_short", lang)),
            shiny::tags$th(scope = "col", tr("vt2_short", lang)),
            shiny::tags$th("")
          )),
          shiny::tags$tbody(lapply(names(ths), row))
        )
      )
    })

    plot_width <- function() {
      cw <- session$clientData[[paste0("output_", ns("vslope_plot"), "_width")]] %||% 520
      max(260, min(cw, 520))
    }

    output$vslope_plot <- shiny::renderPlot({
      data <- averaged_data()
      shiny::req(data)
      cur <- current()
      th <- if (is.null(cur)) {
        NULL
      } else if (inherits(cur, "cardiometR::Thresholds")) {
        cur
      } else {
        Thresholds(vt1_vo2 = cur$vt1_vo2, vt2_vo2 = cur$vt2_vo2)
      }
      if (identical(input$plot_view %||% "vslope", "panel")) {
        plot_threshold_panel(data, thresholds = th, language = language(), dark = isTRUE(dark_mode()))
      } else {
        plot_v_slope(data, thresholds = th, language = language(), dark = isTRUE(dark_mode()))
      }
    }, res = 96, bg = "transparent",
    width = function() plot_width(),
    height = function() {
      # The V-slope axes share one scale, so the plot is about square.
      if (identical(input$plot_view %||% "vslope", "panel")) 720 else plot_width() - 20
    },
    alt = shiny::reactive(tr(
      if (identical(input$plot_view, "panel")) "alt_threshold_panel" else "alt_vslope",
      language()
    )))

    list(override = override)
  })
}


#' Label for One Threshold Detection Method
#'
#' @param method Method key, e.g. `"v_slope"`.
#' @param language Language code.
#' @return A character label.
#'
#' @keywords internal
threshold_method_label <- function(method, language = "en") {
  switch(method,
    v_slope = "V-slope",
    ve_vo2 = "VE/VO\u2082",
    ve_vco2 = "VE/VCO\u2082",
    end_tidal = "PetO\u2082 / PetCO\u2082",
    peto2 = "PetO\u2082",
    petco2 = "PetCO\u2082",
    method
  )
}


#' Detection Method of Each Threshold, in Words
#'
#' One text when both thresholds have the same origin, and one per threshold
#' otherwise, so a report never attributes a corrected value to a method.
#'
#' @param thresholds A [Thresholds] object, or `NULL`.
#' @param language Language code.
#' @return A character string, or `NULL` when no threshold is available.
#'
#' @keywords internal
describe_threshold_methods <- function(thresholds, language = "en") {
  if (is.null(thresholds)) return(NULL)
  describe <- function(id) {
    if (!has_value(S7::prop(thresholds, paste0(id, "_vo2")))) return(NULL)
    method <- S7::prop(thresholds, paste0(id, "_method"))
    if (is.null(method) || length(method) == 0L) return("V-slope")
    if (identical(method, "manual")) return(tr("threshold_method_manual", language))
    keys <- trimws(strsplit(method[[1L]], ",", fixed = TRUE)[[1L]])
    paste(vapply(keys, threshold_method_label, character(1), language = language),
          collapse = ", ")
  }
  text <- list(vt1 = describe("vt1"), vt2 = describe("vt2"))
  text <- text[!vapply(text, is.null, logical(1))]
  if (length(text) == 0L) return(NULL)
  if (length(unique(text)) == 1L) return(text[[1L]])
  paste(
    vapply(names(text), function(id) {
      sprintf("%s (%s)", text[[id]], tr(paste0(id, "_short"), language))
    }, character(1)),
    collapse = "; "
  )
}


# Breaths of the exercise phase, or all breaths when no phase is identified.
exercise_breaths <- function(data) {
  breaths <- filter_exercise_data(data@breaths)
  if (nrow(breaths) == 0L) data@breaths else breaths
}


# VO2 at one threshold, formatted for a comparison card.
fmt_vo2 <- function(thresholds, which = c("vt1", "vt2")) {
  which <- match.arg(which)
  if (is.null(thresholds)) return("\u2013")
  value <- if (identical(which, "vt1")) thresholds@vt1_vo2 else thresholds@vt2_vo2
  if (!has_value(value)) return("\u2013")
  paste(round(value), "mL/min")
}


#' Apply a Manual Threshold Correction
#'
#' @description
#' Replaces the detected VT1 and VT2 oxygen uptakes with the operator's
#' values, then reads the heart rate and power at those points from the
#' breath data so every derived number stays consistent.
#'
#' @param thresholds The detected [Thresholds], or `NULL`.
#' @param override A list with `vt1_vo2`, `vt2_vo2` and `source`. When
#'   `vt1_source` or `vt2_source` is given it takes precedence for that
#'   threshold; `"auto"` keeps the detected one, with its method.
#' @param data The averaged [CpetData] the correction was made on.
#'
#' @return A [Thresholds] object.
#'
#' @keywords internal
apply_threshold_override <- function(thresholds, override, data) {
  # During recovery VO2 passes through the same values at 0 W, so only the
  # exercise breaths can give the heart rate and power of a threshold.
  breaths <- exercise_breaths(data)

  # Value of one column at the breath whose VO2 is closest to a target.
  at_vo2 <- function(target, column) {
    if (is.null(target) || !is.finite(target)) return(NULL)
    if (!column %in% names(breaths)) return(NULL)
    idx <- which.min(abs(breaths$vo2_ml - target))
    if (length(idx) == 0) return(NULL)
    value <- breaths[[column]][idx]
    if (!is.finite(value)) NULL else value
  }

  method <- override$source %||% "manual"

  # One threshold: the detected one when it was left alone, the operator's
  # value otherwise.
  point <- function(id) {
    field <- function(name) paste0(id, "_", name)
    source <- override[[field("source")]] %||% method
    if (identical(source, "auto") && !is.null(thresholds)) {
      names <- c("vo2", "hr", "power", "method")
      return(stats::setNames(
        lapply(names, function(n) S7::prop(thresholds, field(n))), names
      ))
    }
    vo2 <- override[[field("vo2")]]
    list(vo2 = vo2, hr = at_vo2(vo2, "hr_bpm"), power = at_vo2(vo2, "power_w"),
         method = source)
  }
  vt1 <- point("vt1")
  vt2 <- point("vt2")
  all_manual <- identical(vt1$method, "manual") && identical(vt2$method, "manual")

  Thresholds(
    vt1_vo2 = vt1$vo2,
    vt1_hr = vt1$hr,
    vt1_power = vt1$power,
    vt1_method = vt1$method,
    vt2_vo2 = vt2$vo2,
    vt2_hr = vt2$hr,
    vt2_power = vt2$power,
    vt2_method = vt2$method,
    # One corrected threshold says nothing about the detection of the other.
    confidence = if (all_manual) {
      "high"
    } else if (!is.null(thresholds)) {
      thresholds@confidence
    } else {
      "moderate"
    }
  )
}
