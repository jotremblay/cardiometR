#' Results Module UI
#'
#' @description
#' The peak values and the threshold scale stay at the top. The rest is
#' divided into four views, so each question (what happened, where the
#' thresholds are, how the result compares, what each stage gave) has its
#' own short page.
#'
#' @param id Module namespace ID.
#' @param language Language code ("en" or "fr").
#' @param plots UI of the plots module, shown in the overview.
#' @param thresholds UI of the threshold review module.
#'
#' @return A Shiny UI element.
#'
#' @keywords internal
mod_results_ui <- function(id, language = "en", plots = NULL, thresholds = NULL) {
  ns <- shiny::NS(id)
  view <- function(key, value, ...) {
    bslib::nav_panel(title = i18n_text(key, language), value = value, ...)
  }

  shiny::tagList(
    shiny::uiOutput(ns("headline"), class = "panel headline"),

    bslib::navset_underline(
      id = ns("view"),

      view(
        "view_overview", "overview",
        bslib::layout_columns(
          col_widths = bslib::breakpoints(sm = 12, xl = c(8, 4)),
          fill = FALSE,
          class = "align-items-start",
          plots,
          shiny::div(
            class = "stack",
            shiny::uiOutput(ns("ventilatory_indices_display")),
            shiny::uiOutput(ns("resting_display"))
          )
        )
      ),

      view(
        "view_thresholds", "thresholds",
        shiny::div(
          class = "stack",
          thresholds,
          shiny::div(
            class = "panel",
            i18n_text("threshold_values", language, shiny::h2, class = "panel-title"),
            shiny::uiOutput(ns("threshold_display"))
          )
        )
      ),

      view(
        "view_comparison", "comparison",
        shiny::div(
          class = "stack",
          shiny::div(
            class = "panel",
            i18n_text("normative_comparison", language, shiny::h2, class = "panel-title"),
            shiny::uiOutput(ns("norms_info")),
            shiny::div(class = "plot-medium plot-container",
                       shiny::plotOutput(ns("zscore_strip_plot"), height = "240px"))
          ),
          shiny::uiOutput(ns("longitudinal_panel"))
        )
      ),

      view(
        "view_stages", "stages",
        shiny::div(
          class = "stack",
          shiny::div(
            class = "panel",
            shiny::div(
              class = "panel-head",
              i18n_text("stage_results", language, shiny::h2, class = "panel-title"),
              shiny::downloadButton(
                ns("download_data"),
                label = i18n_text("export_csv", language),
                icon = NULL,
                class = "btn-outline-secondary btn-sm"
              )
            ),
            DT::dataTableOutput(ns("stage_table"))
          ),
          shiny::div(
            class = "panel",
            i18n_text("vo2_power_slope_heading", language, shiny::h2, class = "panel-title"),
            shiny::div(class = "plot-medium",
                       shiny::plotOutput(ns("vo2_power_slope_plot"), height = "380px"))
          ),
          shiny::uiOutput(ns("estimates_accordion"))
        )
      )
    )
  )
}

#' Results Module Server
#'
#' @param id Module namespace ID.
#' @param language Reactive language value.
#' @param cpet_data Reactive CpetData object from upload module.
#' @param participant Reactive Participant object from participant module.
#' @param settings Reactive settings list from settings module.
#' @param prediction_source Reactive prediction equation source ("jones" or "prefaut").
#' @param dark_mode Reactive flag, `TRUE` when plots are drawn on a dark surface.
#' @param threshold_override Reactive manual threshold correction, or `NULL`.
#'
#' @return A list with reactive values:
#'   - `analysis`: Reactive CpetAnalysis object.
#'
#' @keywords internal
mod_results_server <- function(id, language, cpet_data, participant, settings,
                               prediction_source = shiny::reactive("jones"),
                               dark_mode = shiny::reactive(FALSE),
                               threshold_override = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    averaged_data <- shiny::reactive({
      data <- cpet_data()
      shiny::req(data)

      if (isTRUE(data@is_averaged)) {
        return(data)
      }

      s <- settings()
      # The data do not depend on the language of the interface.
      lang <- shiny::isolate(language())
      method <- s$averaging_method %||% "rolling"
      window <- s$averaging_window %||% 30

      tryCatch({
        average(data, method = method, window = window)
      }, error = function(e) {
        shiny::showNotification(
          tr("warning_averaging_failed", lang),
          type = "warning",
          duration = 5
        )
        data
      })
    })

    # The last analysis and what it was computed from. The settings also hold
    # the report sections, which do not change any result.
    computed <- list(key = NULL, value = NULL)

    analysis <- shiny::eventReactive(
      list(cpet_data(), settings(), participant(), threshold_override()),
      {
        data <- cpet_data()
        shiny::req(data)

        lang <- language()
        key <- rlang::hash(list(
          data, participant(), threshold_override(),
          settings()[setdiff(names(settings()), c("report_sections", "expected_equation",
                                                  "gross_efficiency"))]
        ))
        if (identical(key, computed$key)) return(computed$value)

        result <- shiny::withProgress(message = tr("analyzing_data", lang), value = 0, {
          s <- settings()
          p <- participant()
          data_avg <- averaged_data()

          shiny::incProgress(0.2, detail = tr("step_averaging", lang))

          if (!is.null(p)) {
            data@participant <- p
            data_avg@participant <- p
          }

          shiny::incProgress(0.2, detail = tr("step_peaks", lang))
          peaks <- tryCatch({
            find_peaks(
              data_avg,
              averaging = s$averaging_window %||% 30
            )
          }, error = function(e) {
            shiny::showNotification(
              paste(tr("warning_peaks_failed", lang), e$message),
              type = "error",
              duration = 8
            )
            NULL
          })
          shiny::req(peaks)

          shiny::incProgress(0.2, detail = tr("step_thresholds", lang))
          thresholds <- NULL
          if (length(s$threshold_methods) > 0) {
            tryCatch({
              thresholds <- detect_thresholds(
                data_avg,
                methods = s$threshold_methods,
                window_s = s$averaging_window
              )
            }, error = function(e) {
              shiny::showNotification(
                paste(tr("warning_thresholds_failed", lang), e$message),
                type = "warning",
                duration = 5
              )
              NULL
            })
          }

          # A manual correction replaces the detected VO2 values. The
          # heart rate and power at the new point are read off the data,
          # so every derived number stays consistent.
          ov <- threshold_override()
          if (!is.null(ov)) {
            thresholds <- apply_threshold_override(thresholds, ov, data_avg)
          }

          shiny::incProgress(0.2, detail = tr("step_stages", lang))
          stage_summary <- NULL
          stages_tbl <- NULL
          tryCatch({
            data_with_stages <- extract_stages(data_avg, protocol = s$protocol,
                                               stage_duration = s$stage_duration,
                                               increment = s$increment_size)
            stage_summary <- summarize_stages(data_with_stages, window_s = s$averaging_window %||% 30)
            stages_tbl <- tryCatch(data_with_stages@stages, error = function(e) NULL)
            data_avg@stages <- stages_tbl
            data_avg@breaths <- data_with_stages@breaths
          }, error = function(e) {
            shiny::showNotification(
              tr("warning_stages_failed", lang),
              type = "warning",
              duration = 5
            )
            NULL
          })

          shiny::incProgress(0.2, detail = tr("step_complete", lang))

          protocol_config <- tryCatch({
            ProtocolConfig(
              modality = s$modality %||% "cycling",
              starting_intensity = s$starting_intensity,
              increment_size = s$increment_size,
              stage_duration_s = s$stage_duration
            )
          }, error = function(e) NULL)

          analysis_obj <- CpetAnalysis(
            data = data_avg,
            peaks = peaks,
            thresholds = thresholds,
            stage_summary = stage_summary,
            protocol_config = protocol_config
          )

          analysis_obj <- populate_phase1_metrics(
            analysis_obj,
            stage_summary = stage_summary,
            breath_df = data_avg@breaths,
            participant = p,
            settings = s,
            stages = stages_tbl
          )

          if (is.null(analysis_obj@z_scores)) {
            shiny::showNotification(
              tr("warning_metrics_partial", lang),
              type = "warning",
              duration = 5
            )
          }

          analysis_obj
        })
        computed <<- list(key = key, value = result)
        result
      }
    )

    # -- Helpers ---------------------------------------------------------

    # Position of a value in its reference group. The source of the standard
    # deviation is always stated, because an estimated one makes the
    # percentile approximate.
    z_note <- function(z_entry, lang) {
      if (is.null(z_entry) || !is.finite(z_entry$z %||% NA_real_) ||
          !is.finite(z_entry$percentile %||% NA_real_)) {
        return(NULL)
      }
      source_note <- switch(z_entry$sd_source %||% "",
        estimated = paste0(" (", tr("norms_sd_estimated_short", lang), ")"),
        tabulated = paste0(" (", tr("norms_sd_tabulated_short", lang), ")"),
        ""
      )
      sprintf("%s %s, Z = %.2f%s", tr("percentile_label", lang),
              fmt_percentile(z_entry$percentile), z_entry$z, source_note)
    }

    # -- Peak values and threshold scale ---------------------------------

    output$headline <- shiny::renderUI({
      a <- analysis()
      lang <- language()
      shiny::req(a)

      peaks <- a@peaks
      zs <- a@z_scores %||% list()
      wt <- a@data@participant@weight_kg
      vo2_kg <- peaks@vo2_kg_peak %||%
        (if (has_value(wt) && wt > 0) peaks@vo2_peak / wt else NA_real_)
      ppo <- a@ppo_watts %||% NA_real_
      map_kg <- a@map_per_kg %||% NA_real_
      is_treadmill <- !is.null(peaks@speed_peak) ||
        (!is.null(a@protocol_config) && a@protocol_config@modality == "treadmill") ||
        has_signal(a@data@breaths, "speed_kmh")

      info <- function(key) info_popover(tr_ui(key, lang), tr("how_computed", lang))

      workload <- if (is_treadmill && !has_value(ppo)) {
        list(metric_cell(tr("peak_speed", lang), fmt_number(peaks@speed_peak, 1),
                         tr("unit_kmh", lang)))
      } else {
        list(
          metric_cell(
            tr("peak_power_short", lang), fmt_number(ppo, 0), tr("unit_watts", lang),
            info = info("howto_ppo"),
            note = if (has_value(peaks@power_peak)) {
              sprintf(tr("highest_power", lang), peaks@power_peak)
            }
          ),
          metric_cell(
            tr("aerobic_power", lang), fmt_number(map_kg, 2), "W/kg",
            info = info("howto_map"), note = z_note(zs$map_per_kg_z, lang)
          )
        )
      }

      th <- a@thresholds
      scale <- threshold_scale(th, peaks@vo2_peak, lang)
      ov <- threshold_override()
      kept <- names(which(c(vt1 = identical(ov$vt1_source, "auto"),
                            vt2 = identical(ov$vt2_source, "auto"))))
      origin <- if (!is.null(ov) && length(kept) == 1L) {
        # Name the threshold that was changed when the other one was not.
        sprintf(tr("threshold_origin_one", lang),
                tr(paste0(setdiff(c("vt1", "vt2"), kept), "_short"), lang))
      } else if (!is.null(ov)) {
        tr("threshold_origin_operator", lang)
      } else if (!is.null(th)) {
        sprintf(
          tr("threshold_origin_auto", lang),
          tolower(tr(paste0("confidence_", th@confidence %||% "low"), lang))
        )
      }

      shiny::tagList(
        shiny::div(
          class = "headline-metrics",
          metric_cell(
            tr_ui("vo2_peak_short", lang), fmt_number(vo2_kg, 1),
            tr("unit_ml_kg_min", lang),
            class = "metric-primary",
            info = info("howto_vo2"),
            note = shiny::tagList(
              shiny::div(paste(fmt_number(peaks@vo2_peak / 1000, 2),
                               tr("unit_l_min", lang))),
              shiny::div(z_note(zs$vo2_peak_z, lang))
            )
          ),
          shiny::div(
            class = "headline-secondary",
            workload,
            metric_cell(tr("peak_hr", lang), fmt_number(peaks@hr_peak, 0),
                        tr("unit_bpm", lang)),
            metric_cell(tr("peak_ve", lang), fmt_number(peaks@ve_peak, 0),
                        tr("unit_l_min", lang)),
            metric_cell(tr("peak_rer", lang), fmt_number(peaks@rer_peak, 2))
          )
        ),
        shiny::div(
          class = "headline-thresholds",
          shiny::div(
            class = "headline-thresholds-title",
            shiny::h2(tr("threshold_results", lang)),
            shiny::span(class = "headline-thresholds-origin", origin),
            goto_button("results:thresholds", tr("threshold_open_review", lang),
                        class = "btn btn-link btn-sm")
          ),
          scale %||% shiny::p(class = "field-help", tr("message_no_thresholds", lang))
        )
      )
    })

    # -- Resting values (leading on-bike rest block) ---------------------

    output$resting_display <- shiny::renderUI({
      a <- analysis()
      lang <- language()
      if (is.null(a) || !has_resting(a)) return(NULL)

      r <- a@resting
      caption <- sprintf(
        tr(if (!is.null(a@protocol_config) &&
               identical(a@protocol_config@modality, "treadmill")) {
          "resting_values_caption_treadmill"
        } else {
          "resting_values_caption_cycling"
        }, lang),
        as.integer(round(r$window_s %||% NA_real_)),
        as.integer(r$n_breaths %||% 0L)
      )

      shiny::div(
        class = "panel",
        shiny::h2(class = "panel-title", tr("resting_values_title", lang)),
        value_list(
          list(tr_ui("vo2", lang), fmt_number(r$vo2_rest, 0), tr("unit_ml_min", lang)),
          list(tr_ui("vo2_kg", lang), fmt_number(r$vo2_kg_rest, 1), tr("unit_ml_kg_min", lang)),
          list(tr("hr", lang), fmt_number(r$hr_rest, 0), tr("unit_bpm", lang)),
          list(tr("ve", lang), fmt_number(r$ve_rest, 1), tr("unit_l_min", lang)),
          list(tr("rer", lang), fmt_number(r$rer_rest, 2), "")
        ),
        shiny::p(class = "field-help", caption)
      )
    })

    # -- Ventilatory efficiency & recovery indices ----------------------

    output$ventilatory_indices_display <- shiny::renderUI({
      a <- analysis()
      lang <- language()
      if (is.null(a) || is.null(a@ventilatory_indices)) return(NULL)
      vi <- a@ventilatory_indices
      has <- function(x) !is.null(x) && is.finite(x)

      slope_note <- if (has(vi@ve_vco2_slope) && has(vi@ve_vco2_uln)) {
        above <- vi@ve_vco2_slope > vi@ve_vco2_uln
        status_text(
          if (above) "caution" else "ok",
          sprintf("%s (%.1f)", tr(if (above) "above_uln" else "within_uln", lang),
                  vi@ve_vco2_uln)
        )
      }

      rows <- list(
        list(tr_ui("ve_vco2_slope_short", lang), fmt_number(vi@ve_vco2_slope, 1), "",
             slope_note),
        list(tr_ui("ve_vco2_nadir_short", lang), fmt_number(vi@ve_vco2_nadir, 1), ""),
        list(tr("oues_short", lang), fmt_number(vi@oues, 0), "",
             if (has(vi@oues_90)) sprintf(tr("oues_90_note", lang), vi@oues_90))
      )
      if (has(vi@hrr1_bpm)) {
        rows <- c(rows, list(
          list(tr("hrr1_short", lang), fmt_number(vi@hrr1_bpm, 0), tr("unit_bpm", lang))
        ))
      }

      shiny::div(
        class = "panel",
        shiny::h2(class = "panel-title", tr("vent_indices_title", lang)),
        do.call(value_list, rows)
      )
    })

    # -- Normative comparison block --------------------------------------

    output$norms_info <- shiny::renderUI({
      a <- analysis()
      s <- settings()
      lang <- language()
      if (is.null(a)) return(NULL)

      # The same fallback as the analysis, so the group named here is the one
      # the z-scores were computed against.
      sport <- s$athlete_sport
      if (is.null(sport) || !nzchar(sport) || sport == "general") {
        sport <- default_sport_for_modality(s$modality %||% "cycling")
      }
      participant_obj <- a@data@participant
      norms <- tryCatch(
        get_normative_data(sport, s$athlete_level %||% "recreational",
                           participant_obj@sex, participant_obj@age),
        error = function(e) NULL
      )
      sd_sources <- vapply(a@z_scores %||% list(), function(z) {
        if (is.list(z) && !is.null(z$sd_source)) as.character(z$sd_source) else NA_character_
      }, character(1))
      sd_note <- if ("estimated" %in% sd_sources) {
        tr("norms_sd_estimated", lang)
      } else if ("tabulated" %in% sd_sources) {
        tr("norms_sd_tabulated", lang)
      }

      shiny::div(
        class = "panel-intro",
        if (!is.null(norms)) {
          shiny::p(
            paste0(with_colon(tr("reference_group", lang), lang), " "),
            shiny::strong(paste0(tr(sport, lang), ", ",
                                 tolower(tr(s$athlete_level %||% "recreational", lang)))),
            sprintf(" (%s). ", norms$citation_short),
            goto_button("configure", tr("change_group", lang),
                        class = "btn btn-link btn-sm btn-inline")
          )
        },
        if (!is.null(sd_note)) shiny::p(sd_note)
      )
    })

    is_treadmill_reactive <- shiny::reactive({
      a <- analysis()
      if (is.null(a)) return(FALSE)
      tryCatch(!is.null(a@protocol_config) &&
                 a@protocol_config@modality == "treadmill",
               error = function(e) FALSE)
    })

    zscore_plot <- shiny::reactive({
      a <- analysis()
      shiny::req(a)
      tryCatch(
        plot_zscore_strip(a,
                          metrics = c("vo2_peak", "map_per_kg", "ppo"),
                          language = language(),
                          dark = isTRUE(dark_mode())),
        error = function(e) {
          ggplot2::ggplot() +
            ggplot2::annotate("text", x = 0.5, y = 0.5,
                              label = tr("insufficient_stratum_data", language()),
                              color = "gray50") +
            theme_cardiometr(dark = isTRUE(dark_mode()))
        }
      )
    })

    output$zscore_strip_plot <- shiny::renderPlot(zscore_plot(),
    res = 100, bg = "transparent",
    # The values are printed at the right of the plot. Below this width they
    # would be cut, so the container scrolls instead.
    width = function() {
      available <- session$clientData[[paste0("output_", ns("zscore_strip_plot"), "_width")]] %||% 480
      p <- tryCatch(zscore_plot(), error = function(e) NULL)
      if (is_placeholder(p)) available else max(480, available)
    },
    alt = shiny::reactive(tr("alt_zscore", language())))

    output$vo2_power_slope_plot <- shiny::renderPlot({
      a <- analysis()
      shiny::req(a)
      # Hide VO2-Power slope for treadmill (no power_w); plot fn also returns
      # a placeholder in that case — belt and suspenders.
      if (isTRUE(is_treadmill_reactive())) {
        return(
          ggplot2::ggplot() +
            ggplot2::annotate("text", x = 0.5, y = 0.5,
                              label = tr("insufficient_stratum_data", language()),
                              color = "gray50") +
            theme_cardiometr(dark = isTRUE(dark_mode())) +
            ggplot2::theme(axis.text = ggplot2::element_blank(),
                           axis.ticks = ggplot2::element_blank())
        )
      }
      tryCatch(
        plot_vo2_power_slope(a, language = language(),
                             dark = isTRUE(dark_mode())),
        error = function(e) {
          ggplot2::ggplot() +
            ggplot2::annotate("text", x = 0.5, y = 0.5,
                              label = tr("insufficient_stratum_data", language()),
                              color = "gray50") +
            theme_cardiometr(dark = isTRUE(dark_mode()))
        }
      )
    }, res = 100, bg = "transparent",
    alt = shiny::reactive(tr("alt_power_slope", language())))

    # -- Thresholds table (legacy) ---------------------------------------

    output$threshold_display <- shiny::renderUI({
      a <- analysis()
      lang <- language()

      if (is.null(a) || is.null(a@thresholds)) {
        return(shiny::div(class = "text-muted small",
                          tr("message_no_thresholds", lang)))
      }

      th <- a@thresholds
      peak_vo2 <- if (!is.null(a@peaks)) a@peaks@vo2_peak else NULL
      pct_peak <- function(vo2) {
        if (is.null(peak_vo2) || !is.finite(peak_vo2) || peak_vo2 <= 0) return("\u2013")
        paste0(round(vo2 / peak_vo2 * 100), " %")
      }

      row <- function(id) {
        vo2 <- S7::prop(th, paste0(id, "_vo2"))
        if (is.null(vo2) || is.na(vo2)) return(NULL)
        shiny::tags$tr(
          shiny::tags$th(scope = "row", tr(id, lang)),
          shiny::tags$td(fmt_number(vo2, 0)),
          shiny::tags$td(pct_peak(vo2)),
          shiny::tags$td(fmt_number(S7::prop(th, paste0(id, "_hr")), 0)),
          shiny::tags$td(fmt_number(S7::prop(th, paste0(id, "_power")), 0))
        )
      }
      unit <- function(text, unit) {
        shiny::tagList(text, shiny::span(class = "metric-unit", unit))
      }

      shiny::tagList(
        shiny::div(
          class = "table-responsive",
          shiny::tags$table(
            class = "table table-clean",
            shiny::tags$thead(
              shiny::tags$tr(
                shiny::tags$th(""),
                shiny::tags$th(scope = "col", unit(tr_ui("vo2", lang), tr("unit_ml_min", lang))),
                shiny::tags$th(scope = "col", tr_ui("pct_of_vo2_peak", lang)),
                shiny::tags$th(scope = "col", unit(tr("hr", lang), tr("unit_bpm", lang))),
                shiny::tags$th(scope = "col", unit(tr("power", lang), tr("unit_watts", lang)))
              )
            ),
            shiny::tags$tbody(row("vt1"), row("vt2"))
          )
        ),
        shiny::p(class = "field-help", tr_ui("threshold_values_note", lang))
      )
    })

    # -- Estimates & caveats accordion ----------------------------------

    output$estimates_accordion <- shiny::renderUI({
      a <- analysis()
      lang <- language()
      if (is.null(a)) return(NULL)

      # 1. VT ranges (enriched with method/smoothing per endpoint)
      vt1_r <- a@vt1_range
      vt2_r <- a@vt2_range
      vt_details <- tryCatch(
        detect_threshold_range(a@data@breaths),
        error = function(e) NULL
      )
      endpoint_label <- function(values_df, end = c("low", "high")) {
        end <- match.arg(end)
        if (is.null(values_df) || !nrow(values_df)) return("\u2013")
        v <- values_df$vo2
        idx <- if (end == "low") which.min(v) else which.max(v)
        if (!length(idx)) return("\u2013")
        seconds <- c(narrow = 10, default = 30, wide = 60)[[values_df$smoothing[idx]]]
        sprintf("%s, %d s", threshold_method_label(values_df$method[idx], lang), as.integer(seconds))
      }
      vt1_low_lbl  <- endpoint_label(vt_details$vt1_values, "low")
      vt1_high_lbl <- endpoint_label(vt_details$vt1_values, "high")
      vt2_low_lbl  <- endpoint_label(vt_details$vt2_values, "low")
      vt2_high_lbl <- endpoint_label(vt_details$vt2_values, "high")
      vt_table <- shiny::tags$table(
        class = "table table-clean",
        shiny::tags$thead(shiny::tags$tr(
          shiny::tags$th(""),
          shiny::tags$th(tr("low", lang)),
          shiny::tags$th(tr("vt_method_low", lang)),
          shiny::tags$th(tr("high", lang)),
          shiny::tags$th(tr("vt_method_high", lang)),
          shiny::tags$th(tr("point", lang))
        )),
        shiny::tags$tbody(
          shiny::tags$tr(
            shiny::tags$td(shiny::strong(tr("vt1", lang))),
            shiny::tags$td(if (length(vt1_r) >= 1 && is.finite(vt1_r[1])) round(vt1_r[1]) else "\u2013"),
            shiny::tags$td(shiny::tags$small(class = "text-muted", vt1_low_lbl)),
            shiny::tags$td(if (length(vt1_r) >= 2 && is.finite(vt1_r[2])) round(vt1_r[2]) else "\u2013"),
            shiny::tags$td(shiny::tags$small(class = "text-muted", vt1_high_lbl)),
            shiny::tags$td(if (!is.null(a@thresholds) && has_value(a@thresholds@vt1_vo2)) round(a@thresholds@vt1_vo2) else "\u2013")
          ),
          shiny::tags$tr(
            shiny::tags$td(shiny::strong(tr("vt2", lang))),
            shiny::tags$td(if (length(vt2_r) >= 1 && is.finite(vt2_r[1])) round(vt2_r[1]) else "\u2013"),
            shiny::tags$td(shiny::tags$small(class = "text-muted", vt2_low_lbl)),
            shiny::tags$td(if (length(vt2_r) >= 2 && is.finite(vt2_r[2])) round(vt2_r[2]) else "\u2013"),
            shiny::tags$td(shiny::tags$small(class = "text-muted", vt2_high_lbl)),
            shiny::tags$td(if (!is.null(a@thresholds) && has_value(a@thresholds@vt2_vo2)) round(a@thresholds@vt2_vo2) else "\u2013")
          )
        )
      )
      vt_panel <- bslib::accordion_panel(
        title = tr("vt_range", lang),
        shiny::div(class = "table-responsive", vt_table),
        shiny::tags$small(class = "text-muted", tr("vt_caveat", lang))
      )

      # 2. FTP range
      ftp_low <- if (has_value(a@map_watts)) 0.72 * a@map_watts else NA_real_
      ftp_high <- if (has_value(a@map_watts)) 0.77 * a@map_watts else NA_real_
      ftp_panel <- bslib::accordion_panel(
        title = tr("ftp_range", lang),
        if (is.finite(ftp_low) && is.finite(ftp_high)) {
          shiny::p(sprintf("FTP \u2248 %.0f\u2013%.0f W (%s)",
                           ftp_low, ftp_high, tr("ftp_factor", lang)))
        } else {
          shiny::p(class = "field-help", tr("message_no_data", lang))
        },
        shiny::p(class = "field-help", tr("ftp_caveat", lang))
      )

      # 3. CP explainer
      cp_panel <- bslib::accordion_panel(
        title = tr("cp_explainer_title", lang),
        shiny::tags$p(tr("cp_explainer", lang))
      )

      # 4. Substrate oxidation
      ss <- a@steady_state_stages
      has_steady <- !is.null(ss) && is.data.frame(ss) &&
        "steady_state_ok" %in% names(ss) && any(isTRUE(ss$steady_state_ok) |
                                                 ss$steady_state_ok %in% TRUE)
      substrate_body <- if (has_steady) {
        qualifying <- ss |> dplyr::filter(.data$steady_state_ok %in% TRUE)
        # Péronnet-Massicotte 1991: fractional fat energy from RER
        compute_fat_pct <- function(rer) {
          rer <- pmin(pmax(rer, 0.70), 1.00)
          pmax(0, pmin(100, (1.00 - rer) / (1.00 - 0.70) * 100))
        }
        if ("rer" %in% names(qualifying)) {
          qualifying <- qualifying |>
            dplyr::mutate(
              fat_pct = compute_fat_pct(.data$rer),
              cho_pct = 100 - .data$fat_pct
            )
          tbl_rows <- purrr::pmap(
            list(qualifying$stage %||% seq_len(nrow(qualifying)),
                 qualifying$rer,
                 qualifying$fat_pct,
                 qualifying$cho_pct),
            function(stg, rer, fat, cho) {
              shiny::tags$tr(
                shiny::tags$td(stg),
                shiny::tags$td(sprintf("%.2f", rer)),
                shiny::tags$td(fmt_pct(fat, 0, lang)),
                shiny::tags$td(fmt_pct(cho, 0, lang))
              )
            }
          )
          shiny::tags$table(
            class = "table table-clean",
            shiny::tags$thead(shiny::tags$tr(
              shiny::tags$th(tr("stage", lang)),
              shiny::tags$th(tr("rer", lang)),
              shiny::tags$th(tr("fat_oxidation", lang)),
              shiny::tags$th(tr("cho_oxidation", lang))
            )),
            shiny::tags$tbody(tbl_rows)
          )
        } else {
          shiny::tags$small(class = "text-muted", tr("substrate_explainer", lang))
        }
      } else {
        shiny::tags$small(class = "text-muted", tr("substrate_explainer", lang))
      }
      substrate_panel <- bslib::accordion_panel(
        title = tr("substrate_explainer_title", lang),
        shiny::div(class = "table-responsive", substrate_body)
      )

      shiny::div(
        class = "panel",
        shiny::h2(class = "panel-title", tr("estimates_and_caveats", lang)),
        bslib::accordion(
          open = FALSE,
          vt_panel, ftp_panel, cp_panel, substrate_panel
        )
      )
    })

    # -- Stage summary table ---------------------------------------------

    output$stage_table <- DT::renderDataTable({
      a <- analysis()
      lang <- language()

      if (is.null(a) || is.null(a@stage_summary)) return(NULL)

      is_treadmill <- (!is.null(a@protocol_config) && a@protocol_config@modality == "treadmill") ||
        has_signal(a@data@breaths, "speed_kmh") ||
        (!is.null(a@peaks) && !is.null(a@peaks@speed_peak))

      df <- if (is_treadmill && "speed_kmh" %in% names(a@stage_summary)) {
        a@stage_summary |>
          dplyr::select(
            dplyr::any_of(c("stage", "speed_kmh", "vo2_ml", "hr_bpm", "ve_l", "rer"))
          )
      } else {
        a@stage_summary |>
          dplyr::select(
            dplyr::any_of(c("stage", "power_w", "vo2_ml", "hr_bpm", "ve_l", "rer"))
          )
      }

      with_unit <- function(key, unit_key) {
        sprintf("%s (%s)", tr_ui(key, lang), tr(unit_key, lang))
      }
      rer_col <- tr("col_rer", lang)
      digits <- c(stage = 0, speed_kmh = 1, power_w = 0, vo2_ml = 0,
                  hr_bpm = 0, ve_l = 1, rer = 2)
      col_map <- c(
        stage = tr("stage", lang),
        speed_kmh = with_unit("speed", "unit_kmh"),
        power_w = with_unit("power", "unit_watts"),
        vo2_ml = with_unit("col_vo2", "unit_ml_min"),
        hr_bpm = with_unit("col_hr", "unit_bpm"),
        ve_l = with_unit("col_ve", "unit_l_min"),
        rer = rer_col
      )
      digits <- digits[names(df)]
      names(df) <- unname(col_map[names(df)])

      # Every stage is listed: without a pager, a page length would hide the
      # stages beyond it.
      dt <- DT::datatable(
        as.data.frame(df),
        options = list(paging = FALSE, dom = "t", ordering = FALSE),
        rownames = FALSE,
        class = "table table-clean",
        selection = "none",
        style = "bootstrap5"
      )
      for (i in seq_along(df)) {
        if (is.numeric(df[[i]])) dt <- DT::formatRound(dt, i, digits[[i]], mark = "")
      }

      if (rer_col %in% names(df)) {
        dt <- dt |>
          DT::formatStyle(rer_col,
            backgroundColor = DT::styleInterval(
              1.10, c("transparent", "var(--caution-bg)")
            )
          )
      }
      dt
    })

    output$download_data <- shiny::downloadHandler(
      filename = function() {
        paste0("cpet_data_", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        a <- analysis()
        shiny::req(a)
        utils::write.csv(a@data@breaths, file, row.names = FALSE)
      }
    )

    # -- Longitudinal panel ----------------------------------------------

    # The last summary written, so a second click does not store the same
    # test twice.
    last_saved <- shiny::reactiveVal(NULL)

    prior_tests <- function(a) {
      tryCatch(
        longitudinal_prior(a@data@participant@id, a@data@metadata@test_date),
        error = function(e) NULL
      )
    }

    output$longitudinal_panel <- shiny::renderUI({
      a <- analysis()
      lang <- language()
      if (is.null(a)) return(NULL)

      is_saved <- identical(longitudinal_row(a), last_saved())
      has_prior <- !is.null(prior_tests(a))

      shiny::div(
        class = "panel",
        shiny::div(
          class = "panel-head",
          shiny::h2(class = "panel-title", tr("longitudinal_title", lang)),
          shiny::actionButton(
            ns("save_longitudinal"), tr("save_longitudinal", lang),
            class = "btn-outline-secondary btn-sm"
          )
        ),
        if (has_prior) {
          shiny::plotOutput(ns("longitudinal_plot"), height = "280px")
        } else {
          shiny::p(class = "field-help",
                   tr(if (is_saved) "only_this_test_saved" else "no_prior_tests", lang))
        }
      )
    })

    shiny::observeEvent(input$save_longitudinal, {
      a <- analysis()
      shiny::req(a)
      lang <- language()
      p <- a@data@participant
      if (length(p@id) != 1L || is.na(p@id) || !nzchar(p@id)) {
        shiny::showNotification(tr("longitudinal_no_id", lang), type = "warning")
        return()
      }
      row <- longitudinal_row(a)
      if (!identical(row, last_saved())) {
        stored <- tryCatch({
          longitudinal_cache_write(
            p@id,
            c(list(timestamp = format(Sys.time(), "%Y-%m-%dT%H:%M:%S")),
              row[names(row) != "id"])
          )
          TRUE
        }, error = function(e) {
          cli::cli_warn("Longitudinal save failed: {e$message}")
          FALSE
        })
        if (!stored) {
          shiny::showNotification(tr("longitudinal_failed", lang), type = "error")
          return()
        }
        last_saved(row)
      }
      shiny::showNotification(tr("longitudinal_saved", lang), type = "message")
    }, ignoreInit = TRUE)

    output$longitudinal_plot <- shiny::renderPlot({
      a <- analysis()
      shiny::req(a)
      prior <- prior_tests(a)
      shiny::req(prior)
      plot_longitudinal_delta(a, longitudinal_prior_analysis(a, prior),
                              language = language(),
                              dark = isTRUE(dark_mode()))
    }, bg = "transparent",
    alt = shiny::reactive(tr("alt_longitudinal", language())))

    list(
      analysis = analysis,
      averaged_data = averaged_data
    )
  })
}


#' Summary of One Test for the Longitudinal Cache
#'
#' @param a A CpetAnalysis object.
#'
#' @return A named list. `id` identifies the participant within the session
#'   and is not written to the cache.
#'
#' @keywords internal
longitudinal_row <- function(a) {
  p <- a@data@participant
  list(
    id = p@id,
    test_date = format(a@data@metadata@test_date),
    vo2_peak = a@peaks@vo2_kg_peak %||% NA_real_,
    map_per_kg = a@map_per_kg %||% NA_real_,
    ppo = a@ppo_watts %||% NA_real_,
    weight_kg = p@weight_kg,
    age = as.numeric(p@age),
    sex = as.character(p@sex)
  )
}
