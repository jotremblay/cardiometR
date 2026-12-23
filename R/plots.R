# Visualization Functions for cardiometR
# CPET-specific plots based on clinical guidelines

#' Calculate expected VO2 for treadmill exercise
#'
#' @description
#' Calculates expected VO2 from treadmill speed using the equation from
#' Leger & Mercier (1984): VO2 (mL/kg/min) = 2.209 + 3.163 * speed (km/h).
#' Returns absolute VO2 in mL/min.
#'
#' @param speed_kmh Treadmill speed in km/h (numeric vector)
#' @param weight_kg Body weight in kilograms
#'
#' @return Numeric vector of expected VO2 values in mL/min
#'
#' @references
#' Leger, L., & Mercier, D. (1984). Gross energy cost of horizontal treadmill
#' and track running. Sports Medicine, 1(4), 270-277.
#'
#' @export
calculate_expected_vo2_treadmill <- function(speed_kmh, weight_kg) {
  vo2_rel <- 2.209 + 3.163 * speed_kmh
  vo2_rel * weight_kg
}

#' Calculate expected VO2 for cycling exercise
#'
#' @description
#' Calculates the expected metabolic cost (VO2, mL/min) of upright cycle
#' ergometry from the externally measured power output. Uses the ACSM
#' metabolic equation for leg cycling (ACSM Guidelines, 10th ed., Chap. 6):
#' `VO2 (mL/min) = 10.8 * power_w + 7 * body_mass_kg`. The first term
#' captures the near-linear slope of measured VO2 versus work rate
#' (~ 10-11 mL.W-1.min-1 across the 18-25 % gross-efficiency range), and
#' the second term approximates unloaded pedaling plus resting metabolism
#' (~ 3.5 mL.kg-1.min-1 x body mass).
#'
#' @param power_w Power output in watts (numeric vector).
#' @param weight_kg Body mass in kilograms; used for the resting/unloaded
#'   component.
#' @param slope_ml_per_w Slope of the VO2-Power relation, in mL.O2.W-1.min-1.
#'   Defaults to the ACSM value of `10.8` (range 8-12 across elite to
#'   low-efficiency riders).
#' @return Numeric vector of expected VO2 values in mL/min.
#' @export
calculate_expected_vo2_cycling <- function(power_w, weight_kg,
                                           slope_ml_per_w = 10.8) {
  slope_ml_per_w * power_w + 7 * (weight_kg %||% 75)
}

#' Calculate stage averages for CPET data
#'
#' @description
#' Calculates rolling 30-second averages at the end of each power stage.
#' Uses power levels to identify stages and averages the last 30 seconds of each.
#'
#' @param breaths Data frame with breath-by-breath data
#' @param window_seconds Averaging window in seconds (default 30)
#' @param protocol_config Optional ProtocolConfig S7 object. When provided with
#'   an `increment_size` property, uses that instead of auto-detecting the power
#'   increment from noisy BxB data.
#'
#' @return Data frame with one row per stage containing averaged values
#'
#' @keywords internal
calculate_stage_averages <- function(breaths, window_seconds = 30, protocol_config = NULL) {
  if (nrow(breaths) == 0 || !"time_s" %in% names(breaths)) {
    return(tibble::tibble())
  }

  breaths <- filter_exercise_data(breaths)
  if (nrow(breaths) == 0) return(tibble::tibble())

  breaths <- breaths |>
    dplyr::arrange(time_s)

  group_col <- NULL

  # Prefer explicit stage annotations if present
  if ("stage" %in% names(breaths) && any(!is.na(breaths$stage))) {
    breaths <- breaths |>
      dplyr::mutate(.stage_group = stage)
    group_col <- ".stage_group"
  } else if ("power_w" %in% names(breaths) && any(!is.na(breaths$power_w))) {
    # Use rounded power stages when repeated levels exist
    power_increment <- if (!is.null(protocol_config) && !is.null(protocol_config@increment_size)) {
      protocol_config@increment_size
    } else {
      detect_power_increment(breaths$power_w[!is.na(breaths$power_w)])
    }
    breaths <- breaths |>
      dplyr::mutate(
        .stage_power = ifelse(is.na(power_w), NA_real_,
                              round(power_w / power_increment) * power_increment)
      )

    unique_stage_power <- sort(unique(breaths$.stage_power[!is.na(breaths$.stage_power)]))
    avg_breaths_per_stage <- if (length(unique_stage_power) > 0) {
      nrow(breaths) / length(unique_stage_power)
    } else {
      0
    }

    if (length(unique_stage_power) <= 20 || avg_breaths_per_stage >= 5) {
      breaths <- breaths |>
        dplyr::mutate(.stage_group = .stage_power)
      group_col <- ".stage_group"
    }
  }

  # Fallback to time-based bins for ramp/no-power data
  if (is.null(group_col)) {
    breaths <- breaths |>
      dplyr::mutate(
        .stage_group = floor(time_s / window_seconds)
      )
    group_col <- ".stage_group"
  }

  # Summarize each group using the last window_seconds
  stage_avg <- breaths |>
    dplyr::group_by(.data[[group_col]]) |>
    dplyr::group_modify(function(df, ...) {
      max_time <- max(df$time_s, na.rm = TRUE)
      min_time_window <- max_time - window_seconds
      stage_end <- df |>
        dplyr::filter(time_s >= min_time_window)
      if (nrow(stage_end) == 0) stage_end <- df

      numeric_cols <- names(stage_end)[sapply(stage_end, is.numeric)]
      numeric_cols <- setdiff(numeric_cols, c(".stage_group", ".stage_power", "stage"))

      stage_end |>
        dplyr::summarise(
          dplyr::across(dplyr::all_of(numeric_cols), ~ mean(.x, na.rm = TRUE)),
          n_breaths = nrow(stage_end),
          .groups = "drop"
        )
    }) |>
    dplyr::ungroup()

  stage_avg |>
    dplyr::filter(!is.na(vo2_ml))
}

#' Build VT shaded-band layers for a given x-axis unit
#'
#' Returns a list of ggplot2 layers that draw shaded vertical bands for
#' VT1 and VT2 ranges. `x_unit` controls which slot is used:
#' - `"vo2"`: expects `analysis@vt1_range` / `@vt2_range` as length-2 VO2 (mL/min)
#' - `"time_s"` or `"time_min"`: skipped (time-axis VT bands not implemented)
#' - `"power_w"`: skipped unless an explicit range is provided.
#'
#' Falls back to `geom_vline` at a legacy single value when only
#' `thresholds@vt1_vo2` / `vt2_vo2` are present (and x_unit is `"vo2"`).
#' @keywords internal
vt_band_layers <- function(analysis, thresholds = NULL, x_unit = "vo2", dark = FALSE) {
  col <- cpet_clinical_colors(dark)
  layers <- list()
  if (x_unit != "vo2") return(layers)

  vt1_r <- tryCatch(analysis@vt1_range, error = function(e) NULL)
  vt2_r <- tryCatch(analysis@vt2_range, error = function(e) NULL)

  add_band <- function(rng, color) {
    if (is.numeric(rng) && length(rng) == 2 && all(is.finite(rng))) {
      list(ggplot2::annotate("rect", xmin = rng[1], xmax = rng[2],
                             ymin = -Inf, ymax = Inf,
                             fill = color, alpha = 0.12))
    } else NULL
  }
  add_line <- function(val, color, linetype = "dashed") {
    if (is.numeric(val) && length(val) == 1 && is.finite(val)) {
      list(ggplot2::geom_vline(xintercept = val, color = color,
                               linetype = linetype, linewidth = 0.65))
    } else NULL
  }

  b1 <- add_band(vt1_r, col$vt1)
  b2 <- add_band(vt2_r, col$vt2)
  if (is.null(b1) && !is.null(thresholds)) {
    v1 <- tryCatch(thresholds@vt1_vo2, error = function(e) NULL)
    b1 <- add_line(v1, col$vt1, linetype = "dashed")
  }
  if (is.null(b2) && !is.null(thresholds)) {
    v2 <- tryCatch(thresholds@vt2_vo2, error = function(e) NULL)
    b2 <- add_line(v2, col$vt2, linetype = "dotdash")
  }
  c(b1, b2)
}

is_cpet_analysis <- function(x) {
  inherits(x, "CpetAnalysis") || grepl("CpetAnalysis$", class(x)[1])
}

resolve_plot_data <- function(x, prefer_stage_summary = FALSE) {
  if (is_cpet_analysis(x)) {
    stage_summary <- x@stage_summary
    use_stage <- isTRUE(prefer_stage_summary) &&
      !is.null(stage_summary) &&
      nrow(stage_summary) > 0

    list(
      data = if (use_stage) stage_summary else x@data@breaths,
      breaths = x@data@breaths,
      stage_summary = stage_summary,
      participant = x@data@participant,
      thresholds = x@thresholds,
      using_stage_summary = use_stage
    )
  } else {
    list(
      data = x@breaths,
      breaths = x@breaths,
      stage_summary = NULL,
      participant = x@participant,
      thresholds = NULL,
      using_stage_summary = FALSE
    )
  }
}

#' Plot CPET 9-Panel Display
#'
#' @description
#' Creates the standard 9-panel CPET visualization used in clinical practice.
#' Panels include gas exchange, ventilatory, and cardiovascular responses.
#' Data points represent 30-second rolling averages at the end of each stage.
#' Linear relationships include regression lines with 95% confidence intervals.
#'
#' @param x A CpetData or CpetAnalysis object
#' @param thresholds Optional Thresholds object to overlay VT1/VT2 markers
#' @param show_peaks Logical; show peak value annotations (default TRUE)
#' @param time_axis Time axis: "seconds", "minutes", or "auto" (default)
#' @param language Language for labels: "en" or "fr" (default "en")
#' @param averaging_window Seconds to average at end of each stage (default 30)
#' @param expected_efficiency Gross mechanical efficiency for expected VO2 line
#'   (default 0.20). Set to NULL to hide expected line.
#' @param modality Exercise modality: "cycling", "treadmill", or NULL for
#'   auto-detection from data columns (default NULL)
#' @param dark Logical; use the dark `theme_cardiometr_dark()` theme
#'   (default FALSE).
#' @param include_phases Logical; when `TRUE`, include pre-exercise rest/warmup
#'   and post-exercise recovery segments on Panel 9 (`VE vs Time`) with vertical
#'   exercise start/end markers (default `FALSE`).
#' @param mvv Optional maximal voluntary ventilation in L/min; when provided,
#'   draws an 85 percent MVV reference line on Panel 9 (`VE vs Time`).
#' @param show_rf_isolines Logical; when `TRUE` and tidal volume (`vt_l`) is
#'   present, draws reference lines corresponding to breathing frequencies of
#'   20 and 50 breaths/min at median exercise tidal volume on Panel 9.
#'
#' @return A ggplot2 patchwork object with 9 panels
#'
#' @examples
#' \dontrun{
#' data <- read_cosmed("cpet_file.xlsx")
#' plot_cpet_panel(data)
#' }
#'
#' @export
plot_cpet_panel <- function(x,
                            thresholds = NULL,
                            show_peaks = TRUE,
                            time_axis = "auto",
                            language = "en",
                            averaging_window = 30,
                            expected_efficiency = 0.20,
                            modality = NULL,
                            dark = FALSE,
                            include_phases = FALSE,
                            mvv = NULL,
                            show_rf_isolines = FALSE) {
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    cli::cli_abort(c(
      "The {.pkg patchwork} package is required for the 9-panel plot",
      "i" = "Install it with {.code install.packages('patchwork')}"
    ))
  }
  # Extract data and config from CpetAnalysis if needed
  protocol_config <- NULL
  if (inherits(x, "CpetAnalysis") || grepl("CpetAnalysis$", class(x)[1])) {
    data <- x@data
    protocol_config <- x@protocol_config
    if (is.null(thresholds) && !is.null(x@thresholds)) {
      thresholds <- x@thresholds
    }
  } else {
    data <- x
  }

  breaths <- data@breaths
  if (!"stage" %in% names(breaths)) {
    stages_join <- tryCatch(data@stages, error = function(e) NULL)
    if (is.data.frame(stages_join) && all(c("time_s", "stage") %in% names(stages_join))) {
      breaths <- dplyr::left_join(breaths, stages_join[, c("time_s", "stage")],
                                   by = "time_s")
    }
  }
  breaths_all <- breaths
  breaths <- filter_exercise_data(breaths)
  ex_bounds <- if (nrow(breaths) > 0L) range(breaths$time_s, na.rm = TRUE) else c(NA_real_, NA_real_)
  weight_kg <- data@participant@weight_kg

  # Auto-detect modality if not specified
  if (is.null(modality)) {
    if (has_signal(breaths, "speed_kmh")) {
      modality <- "treadmill"
    } else if (has_signal(breaths, "power_w")) {
      modality <- "cycling"
    }
  }

  # Use pre-computed stage summary if available, otherwise calculate
  if (inherits(x, "CpetAnalysis") &&
      !is.null(x@stage_summary) && nrow(x@stage_summary) > 0) {
    stage_avg <- x@stage_summary
  } else {
    stage_avg <- calculate_stage_averages(breaths, window_seconds = averaging_window,
                                          protocol_config = protocol_config)
  }

  # Determine time unit
  max_time <- max(breaths$time_s, na.rm = TRUE)
  if (time_axis == "auto") {
    time_axis <- if (max_time > 300) "minutes" else "seconds"
  }

  if (time_axis == "minutes") {
    stage_avg <- stage_avg |>
      dplyr::mutate(time_plot = time_s / 60)
    time_label <- if (language == "fr") "Temps (min)" else "Time (min)"
  } else {
    stage_avg <- stage_avg |>
      dplyr::mutate(time_plot = time_s)
    time_label <- if (language == "fr") "Temps (s)" else "Time (s)"
  }

  peak_point <- NULL
  if (show_peaks) {
    peaks <- NULL
    if (inherits(x, "CpetAnalysis") || grepl("CpetAnalysis$", class(x)[1])) {
      peaks <- x@peaks
    }
    if (is.null(peaks)) {
      peaks <- tryCatch(find_peaks(data), error = function(e) NULL)
    }

    if (!is.null(peaks) && length(peaks@vo2_peak) > 0 && !anyNA(peaks@vo2_peak)) {
      peak_idx <- which.min(abs(breaths$vo2_ml - peaks@vo2_peak))
      peak_time_s <- breaths$time_s[peak_idx]
      peak_power <- if ("power_w" %in% names(breaths)) breaths$power_w[peak_idx] else NA_real_
      peak_hr <- if (!is.null(peaks@hr_peak)) peaks@hr_peak else NA_real_

      peak_point <- list(
        time_s = peak_time_s,
        time_plot = if (time_axis == "minutes") peak_time_s / 60 else peak_time_s,
        power_w = peak_power,
        vo2_peak = peaks@vo2_peak,
        hr_peak = peak_hr
      )
    }
  }

  # Common clinical publication theme - unified semantic colors
  col <- cpet_clinical_colors(dark)
  theme_cpet <- theme_cardiometr(base_size = 9, dark = dark, style = "publication") +
    ggplot2::theme(
      axis.title = ggplot2::element_text(size = 8, face = "bold"),
      axis.text = ggplot2::element_text(size = 7),
      plot.title = ggplot2::element_text(size = 9, face = "bold", hjust = 0.5),
      legend.text = ggplot2::element_text(size = 7),
      legend.key.size = ggplot2::unit(0.4, "lines"),
      legend.margin = ggplot2::margin(0, 0, 0, 0),
      plot.margin = ggplot2::margin(4, 6, 4, 4)
    )

  # Resolve CpetAnalysis for VT band overlays (may be NULL when x is CpetData)
  analysis_for_bands <- if (inherits(x, "CpetAnalysis") ||
                            grepl("CpetAnalysis$", class(x)[1])) x else NULL
  vt_bands_vo2 <- if (!is.null(analysis_for_bands)) {
    vt_band_layers(analysis_for_bands, thresholds, x_unit = "vo2", dark = dark)
  } else list()

  # Panel 1: O2 Pulse vs Power - KEY RELATIONSHIP (stroke volume response)
  if ("power_w" %in% names(stage_avg) && !all(is.na(stage_avg$power_w)) &&
      any(stage_avg$power_w > 0, na.rm = TRUE) &&
      "hr_bpm" %in% names(stage_avg) && !all(is.na(stage_avg$hr_bpm))) {
    stage_ex <- stage_avg |>
      dplyr::filter(power_w > 0) |>
      dplyr::mutate(o2_pulse = vo2_ml / hr_bpm)
    p1 <- ggplot2::ggplot(stage_ex, ggplot2::aes(x = power_w, y = o2_pulse)) +
      ggplot2::geom_line(color = col$vo2, linewidth = 0.7, alpha = 0.55) +
      geom_cpet_points(color = col$vo2, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
      ggplot2::labs(
        title = if (language == "fr") "Pouls O\u2082 vs Puissance" else "O\u2082 Pulse vs Power",
        x = if (language == "fr") "Puissance (W)" else "Power (W)",
        y = gas_label("o2_pulse", language = language)
      ) +
      theme_cpet
  } else if ("hr_bpm" %in% names(stage_avg) && !all(is.na(stage_avg$hr_bpm))) {
    stage_o2p <- stage_avg |>
      dplyr::mutate(o2_pulse = vo2_ml / hr_bpm)
    p1 <- ggplot2::ggplot(stage_o2p, ggplot2::aes(x = time_plot, y = o2_pulse)) +
      ggplot2::geom_line(color = col$vo2, linewidth = 0.7, alpha = 0.55) +
      geom_cpet_points(color = col$vo2, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
      ggplot2::labs(
        title = if (language == "fr") "Pouls O\u2082" else "O\u2082 Pulse",
        x = time_label,
        y = gas_label("o2_pulse", language = language)
      ) +
      theme_cpet
  } else {
    p1 <- ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0.5, y = 0.5, color = col$muted,
                        label = if (language == "fr") "Donn\u00e9es non disponibles" else "Data not available") +
      ggplot2::theme_void()
  }

  # Panel 2: VO2 vs Power - AEROBIC EFFICIENCY RELATIONSHIP
  if ("power_w" %in% names(stage_avg) && !all(is.na(stage_avg$power_w)) &&
      any(stage_avg$power_w > 0, na.rm = TRUE)) {
    stage_ex <- stage_avg |> dplyr::filter(power_w > 0)
    p2 <- ggplot2::ggplot(stage_ex, ggplot2::aes(x = power_w, y = vo2_ml)) +
      ggplot2::geom_line(color = col$vo2, linewidth = 0.7, alpha = 0.55) +
      geom_cpet_points(color = col$vo2, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.16))) +
      ggplot2::labs(
        title = if (language == "fr") "V\u0307O\u2082 vs Puissance" else "V\u0307O\u2082 vs Power",
        x = if (language == "fr") "Puissance (W)" else "Power (W)",
        y = gas_label("vo2", language = language)
      ) +
      theme_cpet

    if (!is.null(expected_efficiency) && modality == "cycling") {
      power_seq <- seq(min(stage_ex$power_w, na.rm = TRUE),
                       max(stage_ex$power_w, na.rm = TRUE),
                       length.out = 50)
      expected_df <- tibble::tibble(
        power_w = power_seq,
        vo2_expected = calculate_expected_vo2_cycling(power_seq, weight_kg)
      )
      expected_label <- if (language == "fr") "Attendu" else "Expected"
      p2 <- p2 +
        ggplot2::geom_line(data = expected_df,
                           ggplot2::aes(x = power_w, y = vo2_expected),
                           linetype = "dashed", color = col$ref_line, linewidth = 0.7,
                           inherit.aes = FALSE) +
        ggplot2::annotate("text",
                          x = max(expected_df$power_w),
                          y = max(expected_df$vo2_expected),
                          label = expected_label,
                          hjust = 1.05, vjust = 1.3, size = 2.4, color = col$muted)
    } else if (!is.null(expected_efficiency) && modality == "treadmill" &&
               "speed_kmh" %in% names(stage_avg)) {
      stage_ex_speed <- stage_ex |> dplyr::filter(!is.na(speed_kmh))
      if (nrow(stage_ex_speed) > 0) {
        speed_seq <- seq(min(stage_ex_speed$speed_kmh, na.rm = TRUE),
                         max(stage_ex_speed$speed_kmh, na.rm = TRUE),
                         length.out = 50)
        expected_df <- tibble::tibble(
          speed_kmh = speed_seq,
          vo2_expected = calculate_expected_vo2_treadmill(speed_seq, weight_kg)
        )
        speed_power_fit <- stats::lm(power_w ~ speed_kmh, data = stage_ex_speed)
        expected_df$power_w <- stats::predict(speed_power_fit, newdata = expected_df)
        expected_label <- if (language == "fr") "Attendu" else "Expected"
        p2 <- p2 +
          ggplot2::geom_line(data = expected_df,
                             ggplot2::aes(x = power_w, y = vo2_expected),
                             linetype = "dashed", color = col$ref_line, linewidth = 0.7,
                             inherit.aes = FALSE) +
          ggplot2::annotate("text",
                            x = max(expected_df$power_w),
                            y = max(expected_df$vo2_expected),
                            label = expected_label,
                            hjust = 1.05, vjust = 1.3, size = 2.4, color = col$muted)
      }
    }

    if (!is.null(peak_point) && length(peak_point$power_w) > 0 &&
        !anyNA(peak_point$power_w)) {
      p2 <- p2 +
        ggplot2::annotate("point", x = peak_point$power_w, y = peak_point$vo2_peak,
                          color = col$vt2, size = 2.6) +
        ggplot2::annotate("text", x = peak_point$power_w, y = peak_point$vo2_peak,
                          label = if (language == "fr") "VO2 pic" else "VO2 peak",
                          hjust = 1.05, vjust = -0.5, size = 2.6, fontface = "bold",
                          color = col$vt2)
    }
  } else {
    p2 <- ggplot2::ggplot(stage_avg, ggplot2::aes(x = time_plot, y = vo2_ml)) +
      ggplot2::geom_line(color = col$vo2, linewidth = 0.7, alpha = 0.55) +
      geom_cpet_points(color = col$vo2, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.16))) +
      ggplot2::labs(
        title = "V\u0307O\u2082",
        x = time_label,
        y = gas_label("vo2", language = language)
      ) +
      theme_cpet
    if (!is.null(peak_point) && length(peak_point$time_plot) > 0 &&
        !anyNA(peak_point$time_plot)) {
      p2 <- p2 +
        ggplot2::annotate("point", x = peak_point$time_plot, y = peak_point$vo2_peak,
                          color = col$vt2, size = 2.6) +
        ggplot2::annotate("text", x = peak_point$time_plot, y = peak_point$vo2_peak,
                          label = if (language == "fr") "VO2 pic" else "VO2 peak",
                          hjust = 1.05, vjust = -0.5, size = 2.6, fontface = "bold",
                          color = col$vt2)
    }
  }

  # Panel 3: VE vs VCO2 - VENTILATORY EFFICIENCY SLOPE
  p3 <- ggplot2::ggplot(stage_avg, ggplot2::aes(x = vco2_ml, y = ve_l)) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                         color = col$ve, linewidth = 0.75, alpha = 0.85) +
    geom_cpet_points(color = col$ve, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
    ggplot2::labs(
      title = "V\u0307E vs V\u0307CO\u2082",
      x = gas_label("vco2", language = language),
      y = gas_label("ve", language = language)
    ) +
    theme_cpet

  # Panel 4: V-Slope (VCO2 vs VO2) - Equal 1:1 clinical scaling, no global LM cloud
  v_vals <- c(stage_avg$vo2_ml, stage_avg$vco2_ml)
  v_vals <- v_vals[is.finite(v_vals)]
  v_lim <- if (length(v_vals) > 0L) {
    vr <- range(v_vals)
    pad <- max(diff(vr) * 0.05, 100)
    c(max(0, vr[1L] - pad), vr[2L] + pad)
  } else NULL

  p4 <- ggplot2::ggplot(stage_avg, ggplot2::aes(x = vo2_ml, y = vco2_ml)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                         color = col$ref_line, linewidth = 0.6) +
    geom_cpet_points(color = col$vo2, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
    ggplot2::labs(
      title = "V-Slope",
      x = gas_label("vo2", language = language),
      y = gas_label("vco2", language = language)
    ) +
    theme_cpet
  if (!is.null(v_lim)) {
    p4 <- p4 + ggplot2::coord_fixed(ratio = 1, xlim = v_lim, ylim = v_lim)
  }

  # Overlay VT bands on V-slope (panel 4, x = VO2)
  if (length(vt_bands_vo2) > 0) p4 <- Reduce(`+`, vt_bands_vo2, init = p4)

  # Panel 5: VE/VO2 and VE/VCO2 vs VO2 (color + shape redundant encoding)
  stage_ve <- stage_avg |>
    dplyr::mutate(
      ve_vo2 = ve_l * 1000 / vo2_ml,
      ve_vco2 = ve_l * 1000 / vco2_ml
    )

  stage_ve_long <- stage_ve |>
    tidyr::pivot_longer(
      cols = c(ve_vo2, ve_vco2),
      names_to = "variable",
      values_to = "value"
    ) |>
    dplyr::mutate(
      variable = factor(variable,
                        levels = c("ve_vo2", "ve_vco2"),
                        labels = c("VE/VO2", "VE/VCO2"))
    )

  p5 <- ggplot2::ggplot(
      stage_ve_long,
      ggplot2::aes(x = vo2_ml, y = value, color = variable, shape = variable)
    ) +
    ggplot2::geom_line(linewidth = 0.65, alpha = 0.55) +
    ggplot2::geom_point(size = 2.0, alpha = 0.95) +
    ggplot2::scale_color_manual(
      values = c("VE/VO2" = col$vo2, "VE/VCO2" = col$vco2),
      labels = c("V\u0307E/V\u0307O\u2082", "V\u0307E/V\u0307CO\u2082"),
      name = NULL
    ) +
    ggplot2::scale_shape_manual(
      values = c("VE/VO2" = 16, "VE/VCO2" = 17),
      labels = c("V\u0307E/V\u0307O\u2082", "V\u0307E/V\u0307CO\u2082"),
      name = NULL
    ) +
    ggplot2::labs(
      title = if (language == "fr") "\u00c9quivalents ventilatoires" else "Ventilatory Equivalents",
      x = gas_label("vo2", language = language),
      y = NULL,
      color = NULL,
      shape = NULL
    ) +
    theme_cpet +
    ggplot2::theme(legend.position = "bottom")

  # Overlay VT bands on ventilatory equivalents (panel 5, x = VO2)
  if (length(vt_bands_vo2) > 0) p5 <- Reduce(`+`, vt_bands_vo2, init = p5)

  # Panel 6: RER vs VO2 (reference lines at RER = 1.00 and maximal 1.10)
  p6 <- ggplot2::ggplot(stage_avg, ggplot2::aes(x = vo2_ml, y = rer)) +
    ggplot2::geom_hline(yintercept = 1.0, linetype = "dashed", color = col$ref_line, linewidth = 0.6) +
    ggplot2::geom_hline(yintercept = 1.10, linetype = "dotted", color = col$ref_line, linewidth = 0.5) +
    ggplot2::geom_line(color = col$rer, linewidth = 0.65, alpha = 0.55) +
    geom_cpet_points(color = col$rer, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
    ggplot2::annotate("text", x = max(stage_avg$vo2_ml, na.rm = TRUE), y = 1.10,
                      label = "1.10", hjust = 1, vjust = -0.35, size = 2.2, color = col$muted) +
    ggplot2::labs(
      title = if (language == "fr") "QR vs V\u0307O\u2082" else "RER vs V\u0307O\u2082",
      x = gas_label("vo2", language = language),
      y = gas_label("rer", language = language)
    ) +
    theme_cpet

  # Overlay VT bands on RER vs VO2 (panel 6, x = VO2)
  if (length(vt_bands_vo2) > 0) p6 <- Reduce(`+`, vt_bands_vo2, init = p6)

  # Panel 7: PETO2 and PETCO2 vs VO2 (color + shape redundant encoding)
  if ("peto2_mmhg" %in% names(stage_avg) && "petco2_mmhg" %in% names(stage_avg) &&
      !all(is.na(stage_avg$peto2_mmhg))) {
    stage_pet <- stage_avg |>
      tidyr::pivot_longer(
        cols = c(peto2_mmhg, petco2_mmhg),
        names_to = "variable",
        values_to = "value"
      ) |>
      dplyr::mutate(
        variable = factor(variable,
                          levels = c("peto2_mmhg", "petco2_mmhg"),
                          labels = c("PETO2", "PETCO2"))
      )

    p7 <- ggplot2::ggplot(
        stage_pet,
        ggplot2::aes(x = vo2_ml, y = value, color = variable, shape = variable)
      ) +
      ggplot2::geom_line(linewidth = 0.65, alpha = 0.55) +
      ggplot2::geom_point(size = 2.0, alpha = 0.95) +
      ggplot2::scale_color_manual(
        values = c("PETO2" = col$vo2, "PETCO2" = col$vco2),
        labels = c("P\u2091\u209cO\u2082", "P\u2091\u209cCO\u2082"),
        name = NULL
      ) +
      ggplot2::scale_shape_manual(
        values = c("PETO2" = 16, "PETCO2" = 17),
        labels = c("P\u2091\u209cO\u2082", "P\u2091\u209cCO\u2082"),
        name = NULL
      ) +
      ggplot2::labs(
        title = "P\u2091\u209cO\u2082 / P\u2091\u209cCO\u2082",
        x = gas_label("vo2", language = language),
        y = "mmHg",
        color = NULL,
        shape = NULL
      ) +
      theme_cpet +
      ggplot2::theme(legend.position = "bottom")
  } else {
    if ("hr_bpm" %in% names(stage_avg) && !all(is.na(stage_avg$hr_bpm))) {
      stage_o2p <- stage_avg |>
        dplyr::mutate(o2_pulse = vo2_ml / hr_bpm)

      p7 <- ggplot2::ggplot(stage_o2p, ggplot2::aes(x = vo2_ml, y = o2_pulse)) +
        ggplot2::geom_line(color = col$vo2, linewidth = 0.7, alpha = 0.55) +
        geom_cpet_points(color = col$vo2, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
        ggplot2::labs(
          title = if (language == "fr") "Pouls O\u2082" else "O\u2082 Pulse",
          x = gas_label("vo2", language = language),
          y = gas_label("o2_pulse", language = language)
        ) +
        theme_cpet
    } else {
      p7 <- ggplot2::ggplot() +
        ggplot2::annotate("text", x = 0.5, y = 0.5, color = col$muted,
                          label = if (language == "fr") "Donn\u00e9es non disponibles" else "Data not available") +
        ggplot2::theme_void()
    }
  }

  # Overlay VT bands on panel 7 when its x-axis is VO2 (both variants use VO2)
  if (length(vt_bands_vo2) > 0) p7 <- Reduce(`+`, vt_bands_vo2, init = p7)

  # Panel 8: HR vs Power - CARDIOVASCULAR RESPONSE
  if ("hr_bpm" %in% names(stage_avg) && !all(is.na(stage_avg$hr_bpm)) &&
      "power_w" %in% names(stage_avg) && any(stage_avg$power_w > 0, na.rm = TRUE)) {
    stage_ex <- stage_avg |> dplyr::filter(power_w > 0)

    p8 <- ggplot2::ggplot(stage_ex, ggplot2::aes(x = power_w, y = hr_bpm)) +
      ggplot2::geom_line(color = col$hr, linewidth = 0.7, alpha = 0.55) +
      geom_cpet_points(color = col$hr, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.16))) +
      ggplot2::labs(
        title = if (language == "fr") "FC vs Puissance" else "HR vs Power",
        x = if (language == "fr") "Puissance (W)" else "Power (W)",
        y = gas_label("hr", language = language)
      ) +
      theme_cpet
    if (!is.null(peak_point) && length(peak_point$power_w) > 0 &&
        !anyNA(peak_point$power_w) && length(peak_point$hr_peak) > 0 &&
        !anyNA(peak_point$hr_peak)) {
      p8 <- p8 +
        ggplot2::annotate("point", x = peak_point$power_w, y = peak_point$hr_peak,
                          color = col$hr, size = 2.6) +
        ggplot2::annotate("text", x = peak_point$power_w, y = peak_point$hr_peak,
                          label = if (language == "fr") "FC pic" else "HR peak",
                          hjust = 1.05, vjust = -0.5, size = 2.6, fontface = "bold",
                          color = col$hr)
    }
  } else if ("hr_bpm" %in% names(stage_avg) && !all(is.na(stage_avg$hr_bpm))) {
    p8 <- ggplot2::ggplot(stage_avg, ggplot2::aes(x = time_plot, y = hr_bpm)) +
      ggplot2::geom_line(color = col$hr, linewidth = 0.7, alpha = 0.55) +
      geom_cpet_points(color = col$hr, fill = col$pt_fill, size = 2.0, stroke = 0.7) +
      ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.16))) +
      ggplot2::labs(
        title = if (language == "fr") "Fr\u00e9quence cardiaque" else "Heart Rate",
        x = time_label,
        y = gas_label("hr", language = language)
      ) +
      theme_cpet
    if (!is.null(peak_point) && length(peak_point$hr_peak) > 0 &&
        !anyNA(peak_point$hr_peak) && length(peak_point$time_plot) > 0 &&
        !anyNA(peak_point$time_plot)) {
      p8 <- p8 +
        ggplot2::annotate("point", x = peak_point$time_plot, y = peak_point$hr_peak,
                          color = col$hr, size = 2.6) +
        ggplot2::annotate("text", x = peak_point$time_plot, y = peak_point$hr_peak,
                          label = if (language == "fr") "FC pic" else "HR peak",
                          hjust = 1.05, vjust = -0.5, size = 2.6, fontface = "bold",
                          color = col$hr)
    }
  } else {
    p8 <- ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0.5, y = 0.5, color = col$muted,
                        label = if (language == "fr") "Donn\u00e9es non disponibles" else "Data not available") +
      ggplot2::theme_void()
  }

  # Panel 9: VE vs Time - VENTILATORY RESPONSE PATTERN
  ve_df <- if (isTRUE(include_phases) && nrow(breaths_all) > 0L) {
    breaths_all |>
      dplyr::mutate(
        time_plot = if (time_axis == "minutes") .data$time_s / 60 else .data$time_s
      )
  } else {
    stage_avg
  }

  p9 <- ggplot2::ggplot(ve_df, ggplot2::aes(x = time_plot, y = ve_l)) +
    ggplot2::geom_line(color = col$ve, linewidth = 0.7, alpha = 0.55) +
    geom_cpet_points(color = col$ve, fill = col$pt_fill,
                     size = if (isTRUE(include_phases)) 1.3 else 2.0,
                     stroke = if (isTRUE(include_phases)) 0.5 else 0.7) +
    ggplot2::labs(
      title = if (language == "fr") "Ventilation vs Temps" else "Ventilation vs Time",
      x = time_label,
      y = gas_label("ve", language = language)
    ) +
    theme_cpet

  if (isTRUE(include_phases) && all(is.finite(ex_bounds))) {
    b_plot <- if (time_axis == "minutes") ex_bounds / 60 else ex_bounds
    p9 <- p9 +
      ggplot2::geom_vline(xintercept = b_plot[1L], linetype = "dashed", color = col$ref_line, linewidth = 0.5) +
      ggplot2::geom_vline(xintercept = b_plot[2L], linetype = "dashed", color = col$ref_line, linewidth = 0.5)
  }
  if (!is.null(mvv) && is.finite(mvv) && mvv > 0) {
    mvv_85 <- 0.85 * mvv
    p9 <- p9 +
      ggplot2::geom_hline(yintercept = mvv_85, linetype = "dashed", color = col$vt2, linewidth = 0.6) +
      ggplot2::annotate("text", x = min(ve_df$time_plot, na.rm = TRUE), y = mvv_85,
                        label = if (language == "fr") "85% VMM" else "85% MVV",
                        hjust = 0, vjust = -0.4, size = 2.4, color = col$vt2)
  }
  if (isTRUE(show_rf_isolines) && "vt_l" %in% names(breaths) && any(is.finite(breaths$vt_l))) {
    med_vt <- stats::median(breaths$vt_l[is.finite(breaths$vt_l) & breaths$vt_l > 0])
    if (is.finite(med_vt) && med_vt > 0) {
      for (rf_val in c(20, 50)) {
        y_rf <- rf_val * med_vt
        p9 <- p9 +
          ggplot2::geom_hline(yintercept = y_rf, linetype = "dotted", color = col$ref_line, linewidth = 0.45) +
          ggplot2::annotate("text", x = max(ve_df$time_plot, na.rm = TRUE), y = y_rf,
                            label = paste0("Rf=", rf_val), hjust = 1, vjust = -0.3, size = 2.3, color = col$muted)
      }
    }
  }


  # Combine using patchwork::wrap_plots
  combined <- patchwork::wrap_plots(
    p1, p2, p3,
    p4, p5, p6,
    p7, p8, p9,
    ncol = 3,
    nrow = 3
  )

  combined +
    patchwork::plot_annotation(
      title = sprintf("%s - %s",
                      data@participant@name,
                      as.character(data@metadata@test_date)),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(size = 11, face = "bold",
                                           hjust = 0.5, color = col$fg),
        plot.background = ggplot2::element_rect(fill = col$bg, color = NA),
        panel.background = ggplot2::element_rect(fill = col$bg, color = NA)
      )
    )
}


#' Plot V-Slope for Threshold Detection
#'
#' @description
#' Creates a V-slope plot (VCO2 vs VO2) with optional threshold markers.
#' Used for visual verification of ventilatory threshold detection.
#'
#' @param x A CpetData object
#' @param thresholds Optional Thresholds object
#' @param show_identity Show identity line (slope = 1)
#' @param language Language for labels
#' @param dark Logical; apply dark theme (default `FALSE`)
#'
#' @return A ggplot2 object
#'
#' @examples
#' \dontrun{
#' file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
#' data <- read_cpet(file)
#' plot_v_slope(data)
#' }
#'
#' @export
plot_v_slope <- function(x,
                         thresholds = NULL,
                         show_identity = TRUE,
                         language = "en",
                         dark = FALSE) {
  plot_data <- resolve_plot_data(x, prefer_stage_summary = TRUE)
  breaths <- filter_exercise_data(plot_data$data)
  if (is.null(thresholds)) thresholds <- plot_data$thresholds

  col <- cpet_clinical_colors(dark)
  point_size <- if (plot_data$using_stage_summary) 2.5 else 1.5
  point_alpha <- if (plot_data$using_stage_summary) 0.9 else 0.65

  v_vals <- c(breaths$vo2_ml, breaths$vco2_ml)
  v_vals <- v_vals[is.finite(v_vals)]
  v_lim <- if (length(v_vals) > 0L) {
    vr <- range(v_vals)
    pad <- max(diff(vr) * 0.05, 100)
    c(max(0, vr[1L] - pad), vr[2L] + pad)
  } else NULL

  p <- ggplot2::ggplot(breaths, ggplot2::aes(x = vo2_ml, y = vco2_ml)) +
    ggplot2::geom_point(size = point_size, alpha = point_alpha, color = col$vo2) +
    ggplot2::labs(
      title = if (language == "fr") "V-Slope (VCO\u2082 vs VO\u2082)" else "V-Slope (VCO\u2082 vs VO\u2082)",
      x = "VO\u2082 (mL/min)",
      y = "VCO\u2082 (mL/min)"
    ) +
    theme_cardiometr(base_size = 11, dark = dark, style = "publication")

  if (!is.null(v_lim)) {
    p <- p + ggplot2::coord_fixed(ratio = 1, xlim = v_lim, ylim = v_lim)
  }

  if (show_identity) {
    p <- p + ggplot2::geom_abline(
      slope = 1, intercept = 0,
      linetype = "dashed", color = col$ref_line, linewidth = 0.6
    )
  }

  y_top <- if (!is.null(v_lim)) v_lim[2L] - 0.03 * diff(v_lim) else max(breaths$vco2_ml, na.rm = TRUE)

  if (!is.null(thresholds) && length(thresholds@vt1_vo2) > 0 && !is.na(thresholds@vt1_vo2)) {
    p <- p +
      ggplot2::geom_vline(xintercept = thresholds@vt1_vo2, color = col$vt1,
                          linetype = "dashed", linewidth = 0.7) +
      ggplot2::annotate("text", x = thresholds@vt1_vo2, y = y_top,
                        label = tr("vt1_short", language), color = col$vt1,
                        hjust = 1.15, vjust = 1, fontface = "bold", size = 3.5)
  }

  if (!is.null(thresholds) && length(thresholds@vt2_vo2) > 0 && !is.na(thresholds@vt2_vo2)) {
    p <- p +
      ggplot2::geom_vline(xintercept = thresholds@vt2_vo2, color = col$vt2,
                          linetype = "dotdash", linewidth = 0.7) +
      ggplot2::annotate("text", x = thresholds@vt2_vo2, y = y_top,
                        label = tr("vt2_short", language), color = col$vt2,
                        hjust = -0.15, vjust = 1, fontface = "bold", size = 3.5)
  }

  p
}


#' Plot Ventilatory Equivalents
#'
#' @description
#' Plots VE/VO2 and VE/VCO2 against time or VO2 for threshold detection.
#'
#' @param x A CpetData object
#' @param x_axis X-axis variable: "time" or "vo2"
#' @param thresholds Optional Thresholds object
#' @param language Language for labels
#' @param dark Logical; apply dark theme (default `FALSE`)
#'
#' @return A ggplot2 object
#'
#' @examples
#' \dontrun{
#' file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
#' plot_ventilatory_equivalents(read_cpet(file))
#' }
#'
#' @export
plot_ventilatory_equivalents <- function(x,
                                          x_axis = "time",
                                          thresholds = NULL,
                                          language = "en",
                                          dark = FALSE) {
  plot_data <- resolve_plot_data(x, prefer_stage_summary = TRUE)
  breaths <- filter_exercise_data(plot_data$data)
  if (is.null(thresholds)) thresholds <- plot_data$thresholds

  col <- cpet_clinical_colors(dark)
  point_size <- if (plot_data$using_stage_summary) 2.5 else 1.3
  point_alpha <- if (plot_data$using_stage_summary) 0.95 else 0.65

  breaths <- breaths |>
    dplyr::mutate(
      ve_vo2 = ve_l * 1000 / vo2_ml,
      ve_vco2 = ve_l * 1000 / vco2_ml,
      time_min = time_s / 60
    )

  breaths_long <- breaths |>
    tidyr::pivot_longer(
      cols = c(ve_vo2, ve_vco2),
      names_to = "variable",
      values_to = "value"
    ) |>
    dplyr::mutate(
      variable = factor(variable,
                        levels = c("ve_vo2", "ve_vco2"),
                        labels = c("VE/VO2", "VE/VCO2"))
    )

  if (x_axis == "vo2") {
    x_var <- "vo2_ml"
    x_label <- "VO\u2082 (mL/min)"
  } else {
    x_var <- "time_min"
    x_label <- if (language == "fr") "Temps (min)" else "Time (min)"
  }

  p <- ggplot2::ggplot(
      breaths_long,
      ggplot2::aes(x = .data[[x_var]], y = value, color = variable, shape = variable)
    ) +
    ggplot2::geom_point(size = point_size, alpha = point_alpha)
  if (isTRUE(plot_data$using_stage_summary)) {
    p <- p + ggplot2::geom_line(linewidth = 0.7, alpha = 0.55)
  }
  p <- p +
    ggplot2::scale_color_manual(
      values = c("VE/VO2" = col$vo2, "VE/VCO2" = col$vco2),
      name = NULL,
      labels = c("VE/VO\u2082", "VE/VCO\u2082")
    ) +
    ggplot2::scale_shape_manual(
      values = c("VE/VO2" = 16, "VE/VCO2" = 17),
      name = NULL,
      labels = c("VE/VO\u2082", "VE/VCO\u2082")
    ) +
    ggplot2::labs(
      title = if (language == "fr") "\u00c9quivalents ventilatoires" else "Ventilatory Equivalents",
      x = x_label,
      y = if (language == "fr") "\u00c9quivalent ventilatoire" else "Ventilatory Equivalent",
      color = NULL,
      shape = NULL
    ) +
    theme_cardiometr(base_size = 11, dark = dark, style = "publication")

  if (!is.null(thresholds) && x_axis == "vo2") {
    if (length(thresholds@vt1_vo2) > 0 && !is.na(thresholds@vt1_vo2)) {
      p <- p + ggplot2::geom_vline(xintercept = thresholds@vt1_vo2,
                                   color = col$vt1, linetype = "dashed", linewidth = 0.65)
    }
    if (length(thresholds@vt2_vo2) > 0 && !is.na(thresholds@vt2_vo2)) {
      p <- p + ggplot2::geom_vline(xintercept = thresholds@vt2_vo2,
                                   color = col$vt2, linetype = "dotdash", linewidth = 0.65)
    }
  }

  p
}


#' Plot Gas Exchange Time Series
#'
#' @description
#' Plots VO2, VCO2, and RER against time with optional smoothing.
#'
#' @param x A CpetData object
#' @param variables Variables to plot: any of "vo2", "vco2", "rer", "ve"
#' @param smooth Apply LOESS smoothing
#' @param normalize Normalize to body weight (show mL/kg/min for VO2)
#' @param language Language for labels
#' @param dark Logical; apply dark theme (default `FALSE`)
#'
#' @return A ggplot2 object
#'
#' @examples
#' \dontrun{
#' file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
#' plot_gas_exchange(read_cpet(file))
#' }
#'
#' @export
plot_gas_exchange <- function(x,
                               variables = c("vo2", "vco2", "rer"),
                               smooth = FALSE,
                               normalize = FALSE,
                               language = "en",
                               dark = FALSE) {
  plot_source <- resolve_plot_data(x, prefer_stage_summary = TRUE)
  breaths <- filter_exercise_data(plot_source$data)
  weight_kg <- plot_source$participant@weight_kg

  breaths <- breaths |>
    dplyr::mutate(time_min = time_s / 60)

  if (normalize && "vo2" %in% variables) {
    breaths <- breaths |>
      dplyr::mutate(vo2_ml = vo2_ml / weight_kg)
  }

  # Build plot data
  gas_data <- breaths |>
    dplyr::select(time_min, dplyr::any_of(c(
      vo2 = "vo2_ml",
      vco2 = "vco2_ml",
      rer = "rer",
      ve = "ve_l"
    ))) |>
    dplyr::rename_with(~ gsub("_ml|_l", "", .x))

  # Filter to requested variables
  vars_present <- intersect(variables, names(gas_data))

  if (length(vars_present) == 0) {
    cli::cli_abort("None of the requested variables found in data")
  }

  # The column is not called "variable": plotly adds one with that name.
  plot_long <- gas_data |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(vars_present),
      names_to = "signal",
      values_to = "value"
    ) |>
    dplyr::mutate(
      signal = toupper(signal),
      signal = factor(signal, levels = toupper(variables))
    )

  # Semantic color palette and descriptive facet labels
  col <- cpet_clinical_colors(dark)
  colors <- c(
    "VO2" = col$vo2,
    "VCO2" = col$vco2,
    "RER" = col$rer,
    "VE" = col$ve
  )
  facet_labels <- c(
    "VO2" = if (normalize) "VO\u2082 (mL/kg/min)" else "VO\u2082 (mL/min)",
    "VCO2" = "VCO\u2082 (mL/min)",
    "RER" = if (language == "fr") "QR (VCO\u2082/VO\u2082)" else "RER (VCO\u2082/VO\u2082)",
    "VE" = "VE (L/min)"
  )

  point_size <- if (plot_source$using_stage_summary) 2.3 else 1.1
  point_alpha <- if (plot_source$using_stage_summary) 0.95 else 0.55

  p <- ggplot2::ggplot(plot_long, ggplot2::aes(x = time_min, y = value, color = signal))
  if ("RER" %in% toupper(vars_present)) {
    rer_ref <- data.frame(
      signal = factor("RER", levels = levels(plot_long$signal)),
      yintercept = 1.0
    )
    p <- p + ggplot2::geom_hline(
      data = rer_ref,
      ggplot2::aes(yintercept = yintercept),
      linetype = "dashed", color = col$ref_line, linewidth = 0.5, inherit.aes = FALSE
    )
  }
  p <- p +
    ggplot2::geom_point(size = point_size, alpha = point_alpha)
  if (isTRUE(plot_source$using_stage_summary)) {
    p <- p + ggplot2::geom_line(linewidth = 0.7, alpha = 0.55)
  }
  p <- p +
    ggplot2::scale_color_manual(values = colors, name = NULL) +
    ggplot2::facet_wrap(
      ~ signal, scales = "free_y", ncol = 1,
      labeller = ggplot2::as_labeller(facet_labels)
    ) +
    ggplot2::labs(
      title = if (language == "fr") "\u00c9changes gazeux" else "Gas Exchange",
      x = if (language == "fr") "Temps (min)" else "Time (min)",
      y = NULL
    ) +
    theme_cardiometr(base_size = 11, dark = dark, style = "publication") +
    ggplot2::theme(legend.position = "none")

  if (smooth) {
    p <- p + ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 1)
  }

  p
}


#' Plot Heart Rate Response
#'
#' @description
#' Plots heart rate against time or VO2 with optional target zones.
#'
#' @param x A CpetData object
#' @param x_axis X-axis variable: "time" or "vo2"
#' @param show_zones Show training zones based on peak HR
#' @param language Language for labels
#' @param dark Logical; apply dark theme (default `FALSE`)
#'
#' @return A ggplot2 object
#'
#' @examples
#' \dontrun{
#' file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
#' plot_heart_rate(read_cpet(file), show_zones = TRUE)
#' }
#'
#' @export
plot_heart_rate <- function(x,
                            x_axis = "time",
                            show_zones = FALSE,
                            language = "en",
                            dark = FALSE) {
  plot_data <- resolve_plot_data(x, prefer_stage_summary = TRUE)
  breaths <- filter_exercise_data(plot_data$data)
  age <- plot_data$participant@age

  if (!"hr_bpm" %in% names(breaths) || all(is.na(breaths$hr_bpm))) {
    cli::cli_abort("Heart rate data not available")
  }

  breaths <- breaths |>
    dplyr::mutate(time_min = time_s / 60)

  # Set x-axis
  if (x_axis == "vo2") {
    x_var <- "vo2_ml"
    x_label <- "VO\u2082 (mL/min)"
  } else {
    x_var <- "time_min"
    x_label <- if (language == "fr") "Temps (min)" else "Time (min)"
  }

  col <- cpet_clinical_colors(dark)
  point_size <- if (plot_data$using_stage_summary) 2.5 else 1.3
  point_alpha <- if (plot_data$using_stage_summary) 0.95 else 0.65

  p <- ggplot2::ggplot(breaths, ggplot2::aes(x = .data[[x_var]], y = hr_bpm)) +
    ggplot2::geom_point(size = point_size, alpha = point_alpha, color = col$hr)
  if (isTRUE(plot_data$using_stage_summary)) {
    p <- p + ggplot2::geom_line(color = col$hr, linewidth = 0.7, alpha = 0.55)
  }
  p <- p +
    ggplot2::labs(
      title = if (language == "fr") "Fr\u00e9quence cardiaque" else "Heart Rate",
      x = x_label,
      y = if (language == "fr") "FC (bpm)" else "HR (bpm)"
    ) +
    theme_cardiometr(base_size = 11, dark = dark, style = "publication")

  if (show_zones) {
    hr_max <- 220 - age
    peak_hr <- max(breaths$hr_bpm, na.rm = TRUE)
    hr_ref <- max(hr_max, peak_hr)
    pct_seq <- c(0.5, 0.6, 0.7, 0.8, 0.9, 1.0)
    zone_breaks <- pct_seq * hr_ref
    x_right <- max(breaths[[x_var]], na.rm = TRUE)

    p <- p +
      ggplot2::geom_hline(yintercept = zone_breaks, linetype = "dotted",
                          color = col$ref_line, alpha = 0.7) +
      ggplot2::annotate("text", x = x_right, y = zone_breaks,
                        label = sprintf("%d%%", round(pct_seq * 100)),
                        hjust = 1, vjust = -0.3, size = 2.8, color = col$muted)
  }

  p
}


#' Plot Power Output Response
#'
#' @description
#' Plots power output against time with VO2 overlay option.
#' When show_vo2 is TRUE and expected_efficiency is provided, overlays
#' an expected VO2 dashed line based on mechanical efficiency.
#'
#' @param x A CpetData object
#' @param show_vo2 Overlay VO2 on secondary axis
#' @param expected_efficiency Gross mechanical efficiency for expected VO2 line
#'   (default 0.20). Set to NULL to hide expected line.
#' @param language Language for labels
#' @param dark Logical; apply dark theme (default `FALSE`)
#'
#' @return A ggplot2 object
#'
#' @examples
#' \dontrun{
#' file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
#' plot_power(read_cpet(file))
#' }
#'
#' @export
plot_power <- function(x,
                       show_vo2 = TRUE,
                       expected_efficiency = 0.20,
                       language = "en",
                       dark = FALSE) {
  plot_data <- resolve_plot_data(x, prefer_stage_summary = TRUE)
  breaths <- filter_exercise_data(plot_data$data)
  weight_kg <- plot_data$participant@weight_kg

  if (!"power_w" %in% names(breaths) || all(is.na(breaths$power_w))) {
    cli::cli_abort("Power data not available")
  }

  breaths <- breaths |>
    dplyr::mutate(time_min = time_s / 60)

  col <- cpet_clinical_colors(dark)
  point_size_primary <- if (plot_data$using_stage_summary) 2.5 else 1.3
  point_alpha_primary <- if (plot_data$using_stage_summary) 0.95 else 0.65

  if (show_vo2) {
    power_range <- range(breaths$power_w, na.rm = TRUE)
    resting <- 7 * (weight_kg %||% 75)
    slopes <- c(8, 9, 10, 11, 12)
    pw_grid <- seq(max(0, power_range[1]), power_range[2], length.out = 80)
    iso_df <- purrr::map_dfr(slopes, function(s) {
      tibble::tibble(
        power_w = pw_grid,
        vo2_ml  = s * pw_grid + resting,
        slope   = s,
        is_std  = (s == 10)
      )
    })
    iso_ends <- iso_df |>
      dplyr::filter(power_w == max(power_w)) |>
      dplyr::mutate(slope_lbl = paste0(slope, " mL/W"))

    ex_pw <- breaths |> dplyr::filter(!is.na(power_w), power_w >= 0)
    p <- ggplot2::ggplot(ex_pw, ggplot2::aes(x = power_w, y = vo2_ml)) +
      ggplot2::geom_line(
        data = iso_df |> dplyr::filter(!is_std),
        ggplot2::aes(x = power_w, y = vo2_ml, group = slope),
        color = col$ref_line, linetype = "dotted",
        linewidth = 0.55, alpha = 0.65, inherit.aes = FALSE
      ) +
      ggplot2::geom_line(
        data = iso_df |> dplyr::filter(is_std),
        ggplot2::aes(x = power_w, y = vo2_ml, group = slope),
        color = col$ref_line, linetype = "dashed",
        linewidth = 0.75, alpha = 0.9, inherit.aes = FALSE
      ) +
      ggplot2::geom_text(
        data = iso_ends,
        ggplot2::aes(x = power_w, y = vo2_ml, label = slope_lbl),
        hjust = -0.1, size = 2.8, color = col$muted, inherit.aes = FALSE
      ) +
      ggplot2::geom_line(color = col$vo2, linewidth = 0.75, alpha = 0.6) +
      ggplot2::geom_point(
        size = point_size_primary,
        alpha = point_alpha_primary,
        color = col$vo2
      ) +
      ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.04, 0.16))) +
      ggplot2::labs(
        title = if (language == "fr") "VO\u2082 vs Puissance" else "VO\u2082 vs Power",
        x = if (language == "fr") "Puissance (W)" else "Power (W)",
        y = "VO\u2082 (mL/min)"
      ) +
      theme_cardiometr(base_size = 11, dark = dark, style = "publication") +
      ggplot2::theme(legend.position = "none")
  } else {
    p <- ggplot2::ggplot(breaths, ggplot2::aes(x = time_min, y = power_w)) +
      ggplot2::geom_line(color = col$ve, linewidth = 0.7, alpha = 0.55) +
      ggplot2::geom_point(
        size = point_size_primary,
        alpha = point_alpha_primary,
        color = col$ve
      ) +
      ggplot2::labs(
        title = if (language == "fr") "Puissance" else "Power",
        x = if (language == "fr") "Temps (min)" else "Time (min)",
        y = if (language == "fr") "Puissance (W)" else "Power (W)"
      ) +
      theme_cardiometr(base_size = 11, dark = dark, style = "publication")
  }

  p
}


#' Plot Measured vs Predicted/Normative Values Comparison
#'
#' @description
#' Creates a bar chart comparing measured peak values against age/sex predicted
#' values and optionally against sport-specific normative data.
#' Shows VO2max (mL/kg/min) and for athletes: cycling efficiency (GE%) or
#' running economy (mL O2/kg/km). Includes citations for reference data.
#'
#' @param x A CpetAnalysis object with peaks data
#' @param sport Sport for normative comparison: "cycling", "running", "triathlon",
#'   or NULL for general population only (default NULL)
#' @param level Competitive level: "elite", "competitive", "recreational" (default "recreational")
#' @param language Language for labels: "en" or "fr" (default "en")
#' @param show_citation Logical; show citation below plot (default TRUE)
#' @param prediction_source Prediction equation source: `"jones"` (default)
#'   or `"prefaut"`.
#' @param dark Logical; apply dark theme (default `FALSE`)
#'
#' @return A ggplot2 object with citation attributes for bibliography
#'
#' @examples
#' \dontrun{
#' # Compare against predicted only
#' plot_predicted_comparison(analysis)
#'
#' # Compare against elite cyclist norms (includes gross efficiency)
#' plot_predicted_comparison(analysis, sport = "cycling", level = "elite")
#'
#' # Compare against recreational runner norms in French (includes running economy)
#' plot_predicted_comparison(analysis, sport = "running", level = "recreational", language = "fr")
#' }
#'
#' @export
plot_predicted_comparison <- function(x,
                                      sport = NULL,
                                      level = "recreational",
                                      language = "en",
                                      show_citation = TRUE,
                                      prediction_source = "jones",
                                      dark = FALSE) {

  if (!inherits(x, "CpetAnalysis") && !grepl("CpetAnalysis$", class(x)[1])) {
    cli::cli_abort("x must be a CpetAnalysis object")
  }

  peaks <- x@peaks
  participant <- x@data@participant

  if (is.null(peaks) || length(peaks@vo2_peak) == 0) {
    cli::cli_abort("No peak values available in analysis")
  }

  # Calculate predicted values
  predicted <- calculate_predicted_values(participant, prediction_source = prediction_source)

  # Get normative data if sport specified
  norms <- NULL
  citations <- list()
  if (!is.null(sport)) {
    norms <- get_normative_data(sport, level, participant@sex, participant@age)
    citations$vo2max <- norms$citation
    citations$vo2max_short <- norms$citation_short
  }

  # Always add predicted citation
  citations$predicted <- predicted$citation
  citations$predicted_short <- predicted$citation_short

  # Use VO2 in mL/kg/min for athlete comparisons (more meaningful)
  vo2_measured <- peaks@vo2_kg_peak
  vo2_predicted <- predicted$vo2_max_rel

  # Calculate efficiency/economy based on sport
  efficiency_measured <- NULL
  efficiency_norm <- NULL
  efficiency_label <- NULL

  if (!is.null(sport) && sport == "cycling" && !is.null(peaks@power_peak)) {
    # Calculate gross efficiency for cycling
    efficiency_measured <- calculate_gross_efficiency(
      vo2_ml = peaks@vo2_peak,
      power_w = peaks@power_peak,
      rer = peaks@rer_peak
    )
    efficiency_norm <- norms$efficiency_typical
    efficiency_label <- if (language == "fr") {
      "Efficacit\u00e9\n(%)"
    } else {
      "Efficiency\n(GE%)"
    }
    citations$efficiency <- norms$efficiency_citation
    citations$efficiency_short <- norms$efficiency_citation_short
  } else if (!is.null(sport) && sport == "running") {
    # Running economy not directly measured in CPET - use normative reference only
    efficiency_norm <- norms$economy_typical
    efficiency_label <- if (language == "fr") {
      "\u00c9conomie\n(mL/kg/km)"
    } else {
      "Economy\n(mL/kg/km)"
    }
    citations$economy <- norms$economy_citation
    citations$economy_short <- norms$economy_citation_short
  }

  # Build comparison data - VO2max only for main comparison
  labels_en <- "V\u0307O\u2082max
(mL/kg/min)"
  labels_fr <- "V\u0307O\u2082max
(mL/kg/min)"

  # Create data frame for VO2max plot
  plot_data <- tibble::tibble(
    parameter = factor(if (language == "fr") labels_fr else labels_en),
    measured = vo2_measured,
    predicted = vo2_predicted
  )

  # Add normative range if available
  if (!is.null(norms)) {
    plot_data$norm_typical <- norms$vo2max_typical
  }

  plot_data <- plot_data |>
    dplyr::mutate(
      pct_predicted = round(100 * measured / predicted, 0),
      pct_label = paste0(pct_predicted, "%")
    )

  col <- cpet_clinical_colors(dark)

  # Reshape for grouped bar chart
  if (!is.null(norms)) {
    plot_long <- plot_data |>
      dplyr::select(parameter, measured, predicted, norm_typical) |>
      tidyr::pivot_longer(
        cols = c(measured, predicted, norm_typical),
        names_to = "type",
        values_to = "value"
      ) |>
      dplyr::filter(!is.na(value)) |>
      dplyr::mutate(
        type = factor(type,
                      levels = c("predicted", "norm_typical", "measured"),
                      labels = if (language == "fr") {
                        c("Pr\u00e9dit\n(population)", "Norme\nathl\u00e8tes", "Mesur\u00e9")
                      } else {
                        c("Predicted\n(population)", "Athlete\nnorm", "Measured")
                      })
      )

    fill_values <- c(
      "Predicted\n(population)" = col$predicted,
      "Athlete\nnorm" = col$athlete_norm,
      "Measured" = col$measured,
      "Pr\u00e9dit\n(population)" = col$predicted,
      "Norme\nathl\u00e8tes" = col$athlete_norm,
      "Mesur\u00e9" = col$measured
    )
  } else {
    plot_long <- plot_data |>
      dplyr::select(parameter, measured, predicted) |>
      tidyr::pivot_longer(
        cols = c(measured, predicted),
        names_to = "type",
        values_to = "value"
      ) |>
      dplyr::mutate(
        type = factor(type,
                      levels = c("predicted", "measured"),
                      labels = if (language == "fr") c("Pr\u00e9dit", "Mesur\u00e9") else c("Predicted", "Measured"))
      )

    fill_values <- c(
      "Predicted" = col$predicted, "Measured" = col$measured,
      "Pr\u00e9dit" = col$predicted, "Mesur\u00e9" = col$measured
    )
  }

  # Add efficiency panel if available (cycling only for now)
  if (!is.null(efficiency_measured) && !is.null(efficiency_norm)) {
    eff_data <- tibble::tibble(
      parameter = factor(efficiency_label),
      measured = efficiency_measured,
      predicted = NA_real_,
      norm_typical = efficiency_norm
    ) |>
      dplyr::mutate(
        pct_predicted = NA_real_,
        pct_label = sprintf("%.1f%%", measured)
      )

    eff_long <- eff_data |>
      dplyr::select(parameter, measured, norm_typical) |>
      tidyr::pivot_longer(
        cols = c(measured, norm_typical),
        names_to = "type",
        values_to = "value"
      ) |>
      dplyr::filter(!is.na(value)) |>
      dplyr::mutate(
        type = factor(type,
                      levels = c("norm_typical", "measured"),
                      labels = if (language == "fr") {
                        c("Norme\nathl\u00e8tes", "Mesur\u00e9")
                      } else {
                        c("Athlete\nnorm", "Measured")
                      })
      )

    plot_long <- dplyr::bind_rows(plot_long, eff_long)
    plot_data <- dplyr::bind_rows(plot_data, eff_data)
  }

  # Build subtitle
  if (!is.null(norms)) {
    subtitle_text <- if (language == "fr") {
      sprintf("Comparaison: %s, %d ans | Norme: %s",
              if (participant@sex == "M") "homme" else "femme",
              as.integer(round(participant@age)),
              norms$description)
    } else {
      sprintf("Comparison: %s, age %d | Norm: %s",
              if (participant@sex == "M") "male" else "female",
              as.integer(round(participant@age)),
              norms$description)
    }
  } else {
    subtitle_text <- if (language == "fr") {
      sprintf("Valeurs pr\u00e9dites pour %s, %d ans (%s)",
              if (participant@sex == "M") "homme" else "femme",
              as.integer(round(participant@age)),
              predicted$citation_short)
    } else {
      sprintf("Predicted values for %s, age %d (%s)",
              if (participant@sex == "M") "male" else "female",
              as.integer(round(participant@age)),
              predicted$citation_short)
    }
  }

  # Build caption with citations
  caption_parts <- c()
  if (!is.null(norms)) {
    caption_parts <- c(caption_parts, paste0("VO2max: ", norms$citation_short))
    if (!is.null(citations$efficiency_short)) {
      caption_parts <- c(caption_parts, paste0("GE: ", citations$efficiency_short))
    }
    if (!is.null(citations$economy_short)) {
      caption_parts <- c(caption_parts, paste0("RE: ", citations$economy_short))
    }
  }
  caption_parts <- c(caption_parts, paste0("Pred: ", predicted$citation_short))
  caption_text <- if (show_citation) paste(caption_parts, collapse = " | ") else NULL

  # Direct numeric value annotations
  pct_lookup <- plot_data |>
    dplyr::select(parameter, pct_predicted)
  plot_long <- plot_long |>
    dplyr::left_join(pct_lookup, by = "parameter") |>
    dplyr::mutate(
      bar_label = dplyr::if_else(
        grepl("Measured|Mesur", as.character(.data$type)) &
          !is.na(.data$pct_predicted) &
          grepl("VO", as.character(.data$parameter)),
        sprintf("%.1f\n(%d%%)", .data$value, as.integer(.data$pct_predicted)),
        sprintf("%.1f", .data$value)
      )
    )

  subtitle_text <- paste(strwrap(subtitle_text, width = 46), collapse = "\n")

  # Create the plot
  p <- ggplot2::ggplot(plot_long, ggplot2::aes(x = type, y = value, fill = type)) +
    ggplot2::geom_col(width = 0.56) +
    ggplot2::geom_text(
      ggplot2::aes(label = .data$bar_label),
      vjust = -0.3, size = 3.1, fontface = "bold", color = col$fg
    ) +
    ggplot2::facet_wrap(~ parameter, scales = "free", nrow = 1) +
    ggplot2::scale_fill_manual(values = fill_values, name = "") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.22))) +
    ggplot2::labs(
      title = if (language == "fr") "Valeurs mesur\u00e9es vs r\u00e9f\u00e9rences" else "Measured vs Reference Values",
      subtitle = subtitle_text,
      x = "",
      y = if (language == "fr") "Valeur" else "Value",
      caption = caption_text
    ) +
    theme_cardiometr(base_size = 11, dark = dark, style = "publication") +
    ggplot2::theme(
      legend.position = "none",
      plot.subtitle = ggplot2::element_text(size = 9),
      plot.caption = ggplot2::element_text(size = 8, hjust = 0, face = "italic"),
      axis.text.x = ggplot2::element_text(size = 9)
    )

  # Store all citations as attributes for bibliography generation
  attr(p, "citations") <- citations
  if (!is.null(norms)) {
    attr(p, "citation") <- norms$citation
    attr(p, "citation_short") <- norms$citation_short
  }

  p
}


# ---------------------------------------------------------------------------
# Phase 4 additive plots: VO2-Power slope, Z-score strip, Longitudinal delta
# ---------------------------------------------------------------------------

#' Plot VO2-Power Submax Slope
#'
#' @description
#' Scatter of VO2 vs Power over the submax portion of the test with a linear
#' fit and 95% confidence ribbon. Submax cutoff is VT2 (from
#' `analysis@vt2_range[1]`) when available, else 85% of `analysis@ppo_watts`.
#' The slope +/- 95% CI (mL.min^-1.W^-1) is shown as a caption.
#'
#' @param analysis A CpetAnalysis S7 object.
#' @param language Language code (`"en"` or `"fr"`).
#' @param dark Logical; use the dark `theme_cardiometr_dark()` theme.
#' @return A ggplot2 object.
#' @examples
#' \dontrun{
#' plot_vo2_power_slope(analysis, language = "en")
#' }
#' @export
plot_vo2_power_slope <- function(analysis, language = "en", dark = FALSE) {
  col <- cpet_clinical_colors(dark)
  placeholder <- function(msg = tr("insufficient_stratum_data", language)) {
    ggplot2::ggplot() +
      ggplot2::annotate("text", x = 0.5, y = 0.5, label = msg,
                        color = col$muted, size = 3.8) +
      ggplot2::scale_x_continuous(limits = c(0, 1), breaks = NULL) +
      ggplot2::scale_y_continuous(limits = c(0, 1), breaks = NULL) +
      ggplot2::labs(title = tr("vo2_power_slope_title", language),
                    x = NULL, y = NULL) +
      theme_cardiometr(base_size = 11, dark = dark, style = "publication") +
      ggplot2::theme(axis.line = ggplot2::element_blank(),
                     axis.ticks = ggplot2::element_blank())
  }
  breaths <- tryCatch(analysis@data@breaths, error = function(e) NULL)
  # Bail out for tests without power_w (e.g. treadmill): return placeholder gg
  if (is.null(breaths) || !"power_w" %in% names(breaths) ||
      !any(is.finite(breaths$power_w))) {
    return(placeholder())
  }
  stage_summary <- tryCatch(analysis@stage_summary, error = function(e) NULL)
  stages_df <- tryCatch(analysis@data@stages, error = function(e) NULL)

  vt2_power <- tryCatch({
    vt2r <- analysis@vt2_range
    if (is.numeric(vt2r) && length(vt2r) == 2) vt2r[1] else NULL
  }, error = function(e) NULL)

  cutoff <- vt2_power
  if (is.null(cutoff) || !is.finite(cutoff)) {
    ppo <- tryCatch(analysis@ppo_watts, error = function(e) NA_real_)
    cutoff <- if (is.numeric(ppo) && is.finite(ppo)) 0.85 * ppo else NA_real_
  }

  df <- if (!is.null(breaths) &&
            all(c("vo2_ml", "power_w") %in% names(breaths))) {
    d <- breaths |>
      dplyr::select(dplyr::any_of(c("time_s", "vo2_ml", "power_w"))) |>
      dplyr::filter(!is.na(.data$vo2_ml), !is.na(.data$power_w),
                    .data$power_w > 20)
    if (!is.null(stages_df) && is.data.frame(stages_df) &&
        all(c("time_s", "stage") %in% names(stages_df)) &&
        "time_s" %in% names(d)) {
      ex_rows <- stages_df |> dplyr::filter(!is.na(.data$stage), .data$stage > 0)
      if (nrow(ex_rows) > 0) {
        ex_start <- min(ex_rows$time_s, na.rm = TRUE)
        d <- d |> dplyr::filter(.data$time_s >= ex_start)
      }
    }
    if (is.finite(cutoff)) dplyr::filter(d, .data$power_w <= cutoff) else d
  } else NULL

  fit <- tryCatch(analysis@vo2_power_slope, error = function(e) NULL)
  if (is.null(fit) || !is.finite(fit$slope %||% NA_real_)) {
    fit <- tryCatch(
      fit_vo2_power_slope(breaths, stage_summary, vt2_power = cutoff,
                          stages = stages_df),
      error = function(e) NULL
    )
  }

  p <- ggplot2::ggplot()
  if (!is.null(df) && nrow(df) >= 2) {
    mid_x <- mean(df$power_w, na.rm = TRUE)
    mid_y <- mean(df$vo2_ml, na.rm = TRUE)
    pw_rng <- range(df$power_w, na.rm = TRUE)
    ref_df <- tibble::tibble(
      power_w = pw_rng,
      ref_y = mid_y + 10.0 * (pw_rng - mid_x)
    )
    p <- p +
      ggplot2::geom_line(data = ref_df,
                         ggplot2::aes(x = .data$power_w, y = .data$ref_y),
                         linetype = "dashed", color = col$ref_line,
                         linewidth = 0.6, alpha = 0.85) +
      ggplot2::annotate("text", x = max(ref_df$power_w), y = max(ref_df$ref_y),
                        label = "10 mL/min/W", hjust = 1, vjust = -0.5,
                        size = 2.8, color = col$muted) +
      geom_cpet_points(data = df,
                       ggplot2::aes(x = .data$power_w, y = .data$vo2_ml),
                       color = col$vo2, fill = col$pt_fill, size = 2.0,
                       stroke = 0.65, alpha = 0.8) +
      ggplot2::geom_smooth(data = df,
                           ggplot2::aes(x = .data$power_w, y = .data$vo2_ml),
                           method = "lm", formula = y ~ x, se = TRUE,
                           color = col$vo2, fill = col$ref_band,
                           alpha = 0.22, linewidth = 0.9)
  } else {
    p <- p + ggplot2::annotate("text", x = 0.5, y = 0.5,
                               label = tr("insufficient_stratum_data", language),
                               color = col$muted)
  }

  caption <- NULL
  if (!is.null(fit) && is.finite(fit$slope %||% NA_real_)) {
    slope_s <- sprintf("%.2f", fit$slope)
    ci_s <- sprintf("[%.2f, %.2f]",
                    fit$slope_ci_low %||% NA_real_,
                    fit$slope_ci_high %||% NA_real_)
    cap_tpl <- tr("vo2_power_slope_caption", language)
    caption <- gsub("\\{slope\\}", slope_s,
                    gsub("\\{ci\\}", ci_s, cap_tpl))
  }

  p +
    ggplot2::labs(
      title = tr("vo2_power_slope_title", language),
      x = if (language == "fr") "Puissance (W)" else "Power (W)",
      y = gas_label("vo2", language = language),
      caption = caption
    ) +
    theme_cardiometr(base_size = 11, dark = dark, style = "publication")
}


#' Plot Z-Score Strip for Key Metrics
#'
#' @description
#' Horizontal strip plot: one row per metric. Shows a grey u+/-1 SD band
#' (in z-units), dashed LLN/ULN at +/-1.645, the patient's z as a coloured dot,
#' and a right-aligned annotation with z and percentile. Metrics without a
#' valid z-score are rendered with a subdued placeholder label.
#'
#' @param analysis A CpetAnalysis S7 object (uses `@z_scores`).
#' @param metrics Character vector of metric keys drawn from
#'   `analysis@z_scores` (strip the `_z` suffix -- e.g. `"vo2_peak"`
#'   maps to `vo2_peak_z`).
#' @param language Language code.
#' @param dark Logical; use the dark `theme_cardiometr_dark()` theme.
#' @return A ggplot2 object.
#' @examples
#' \dontrun{
#' plot_zscore_strip(analysis)
#' }
#' @export
plot_zscore_strip <- function(analysis,
                              metrics = c("vo2_peak", "map_per_kg", "ppo"),
                              language = "en",
                              dark = FALSE) {
  col <- cpet_clinical_colors(dark)
  zs <- tryCatch(analysis@z_scores, error = function(e) NULL)
  has_any_z <- is.list(zs) && length(zs) > 0 && any(vapply(zs, function(e) {
    z <- if (is.list(e)) e$z else e
    is.numeric(z) && length(z) >= 1 && is.finite(z[1])
  }, logical(1)))
  if (!has_any_z) {
    return(
      mark_placeholder(ggplot2::ggplot() +
        ggplot2::annotate("text", x = 0.5, y = 0.5,
                          label = tr("insufficient_stratum_data", language),
                          color = col$muted, size = 3.8) +
        ggplot2::scale_x_continuous(limits = c(0, 1), breaks = NULL) +
        ggplot2::scale_y_continuous(limits = c(0, 1), breaks = NULL) +
        ggplot2::labs(x = NULL, y = NULL) +
        theme_cardiometr(base_size = 11, dark = dark, style = "publication") +
        ggplot2::theme(axis.line = ggplot2::element_blank(),
                       axis.ticks = ggplot2::element_blank()))
    )
  }

  label_for <- function(m) {
    switch(m,
      vo2_peak   = if (language == "fr") "VO2pic" else "VO2peak",
      map_per_kg = if (language == "fr") "PMA/kg" else "MAP/kg",
      ppo        = "PPO",
      m)
  }

  rows <- purrr::map_dfr(metrics, function(m) {
    key <- paste0(m, "_z")
    entry <- if (is.list(zs)) zs[[key]] else NULL
    z <- if (is.list(entry)) entry$z else entry
    z <- suppressWarnings(as.numeric(z))
    if (!is.numeric(z) || !is.finite(z)) z <- NA_real_
    tibble::tibble(metric = label_for(m), z = z)
  })
  rows$metric <- factor(rows$metric, levels = rev(rows$metric))

  x_range <- c(-3, 3)
  finite_z <- rows$z[is.finite(rows$z)]
  if (length(finite_z) > 0) {
    x_range <- range(c(x_range, finite_z), na.rm = TRUE)
  }
  x_annot <- x_range[2] + 0.45
  x_annot_end <- x_annot + 2.8
  axis_breaks <- seq(floor(x_range[1]), ceiling(x_range[2]), by = 1)

  annot <- rows |>
    dplyr::mutate(
      label = dplyr::if_else(
        is.finite(.data$z),
        sprintf("z = %+.2f (%s %s)",
                .data$z,
                if (language == "fr") "perc." else "pct",
                vapply(percentile_from_z(.data$z), fmt_percentile, character(1))),
        tr("insufficient_stratum_data", language)
      )
    )

  valid_rows <- dplyr::filter(rows, is.finite(.data$z))

  ggplot2::ggplot(rows, ggplot2::aes(x = .data$z, y = .data$metric)) +
    ggplot2::annotate("rect", xmin = -1, xmax = 1,
                      ymin = -Inf, ymax = Inf,
                      fill = col$ref_band, alpha = 0.18) +
    ggplot2::geom_vline(xintercept = c(-1.645, 1.645),
                        color = col$ref_line,
                        linetype = "dashed", linewidth = 0.55) +
    ggplot2::geom_vline(xintercept = 0, color = col$ref_line, linewidth = 0.45) +
    ggplot2::geom_segment(
      data = valid_rows,
      ggplot2::aes(x = 0, xend = .data$z, y = .data$metric, yend = .data$metric),
      color = col$vo2, linewidth = 1.0, alpha = 0.75
    ) +
    ggplot2::geom_point(
      data = valid_rows,
      shape = 21, size = 3.8, stroke = 1.0,
      color = col$vo2, fill = col$pt_fill
    ) +
    ggplot2::geom_text(
      data = annot,
      ggplot2::aes(x = x_annot, label = .data$label),
      hjust = 0, vjust = 0.5, size = 3.0,
      color = ifelse(is.finite(annot$z), col$fg, col$muted)
    ) +
    ggplot2::scale_x_continuous(
      limits = c(x_range[1], x_annot_end),
      breaks = axis_breaks
    ) +
    ggplot2::labs(
      x = tr("z_score_axis", language),
      y = NULL,
      title = NULL
    ) +
    theme_cardiometr(base_size = 10, dark = dark, style = "publication") +
    ggplot2::theme(axis.line.y = ggplot2::element_blank(),
                   axis.ticks.y = ggplot2::element_blank())
}


#' Plot Longitudinal Delta Between Two CPET Tests
#'
#' @description
#' Dumbbell comparator across VO2peak, MAP/kg, PPO, and optionally ventilatory
#' thresholds (VT1, VT2) for a current vs prior test. By default (`use_metric_cv
#' = TRUE`), applies metric-specific minimal detectable change bands
#' (`z * sqrt(2) * CV`: 2.5 percent for VO2peak, 1.7 percent for MAP/PPO,
#' 6.8 percent for VT1, 5.7 percent for VT2); set `use_metric_cv = FALSE` for
#' a uniform +/-3 percent band. Returns `NULL` when `prior_analysis` is NULL.
#'
#' @param current_analysis A CpetAnalysis S7 object (required).
#' @param prior_analysis A CpetAnalysis S7 object, or NULL.
#' @param language Language code.
#' @param dark Logical; use the dark `theme_cardiometr_dark()` theme.
#' @param metrics Character vector of metric keys to display.
#' @param use_metric_cv Logical; use metric-specific CVs via
#'   [compare_cpet_analyses()] (default `TRUE`).
#' @param cv Optional named numeric vector of CV overrides.
#' @param z Normal quantile multiplier for MDC band (default 1.96).
#' @param include_thresholds Logical; append `vt1_vo2` and `vt2_vo2` to
#'   `metrics` when `TRUE` (default `FALSE`).
#' @return A ggplot2 object, or NULL when no prior test is supplied.
#' @examples
#' \dontrun{
#' plot_longitudinal_delta(current, prior)
#' }
#' @export
plot_longitudinal_delta <- function(current_analysis,
                                    prior_analysis,
                                    language = "en",
                                    dark = FALSE,
                                    metrics = c("vo2_peak", "map_per_kg", "ppo"),
                                    use_metric_cv = TRUE,
                                    cv = NULL,
                                    z = 1.96,
                                    include_thresholds = FALSE) {
  if (is.null(prior_analysis)) return(NULL)
  col <- cpet_clinical_colors(dark)

  if (isTRUE(include_thresholds)) {
    metrics <- unique(c(metrics, "vt1_vo2", "vt2_vo2"))
  }

  metric_label <- function(m) switch(m,
    vo2_peak   = if (language == "fr") "VO2pic (mL/kg/min)" else "VO2peak (mL/kg/min)",
    vo2_kg_peak = if (language == "fr") "VO2pic (mL/kg/min)" else "VO2peak (mL/kg/min)",
    map_per_kg = if (language == "fr") "PMA/kg (W/kg)" else "MAP/kg (W/kg)",
    map_watts  = if (language == "fr") "PMA (W)" else "MAP (W)",
    ppo        = "PPO (W)",
    ppo_watts  = "PPO (W)",
    vt1_vo2    = if (language == "fr") "SV1 VO2 (mL/min)" else "VT1 VO2 (mL/min)",
    vt2_vo2    = if (language == "fr") "SV2 VO2 (mL/min)" else "VT2 VO2 (mL/min)",
    m)

  compare_keys <- vapply(metrics, function(m) {
    switch(m, vo2_peak = "vo2_kg_peak", ppo = "ppo_watts", m)
  }, character(1))

  if (isTRUE(use_metric_cv)) {
    cmp <- compare_cpet_analyses(
      current_analysis = current_analysis,
      prior_analysis = prior_analysis,
      metrics = compare_keys,
      cv = cv,
      z = z
    )
    df <- tibble::tibble(
      metric = vapply(metrics, metric_label, character(1)),
      prior = cmp$prior,
      current = cmp$current,
      te_low = cmp$te_low,
      te_high = cmp$te_high,
      beyond = cmp$beyond_noise
    )
    caption_txt <- tr("metric_specific_cv_caption", language)
  } else {
    get_metric <- function(a, key) {
      tryCatch({
        val <- switch(key,
          vo2_peak   = a@peaks@vo2_kg_peak,
          vo2_kg_peak = a@peaks@vo2_kg_peak,
          map_per_kg = a@map_per_kg,
          ppo        = a@ppo_watts,
          ppo_watts  = a@ppo_watts,
          vt1_vo2    = a@thresholds@vt1_vo2,
          vt2_vo2    = a@thresholds@vt2_vo2,
          NA_real_)
        if (is.numeric(val) && length(val) >= 1) as.numeric(val[1]) else NA_real_
      }, error = function(e) NA_real_)
    }
    typical_error <- 0.03
    df <- purrr::map_dfr(metrics, function(m) {
      prior <- get_metric(prior_analysis, m)
      curr <- get_metric(current_analysis, m)
      tibble::tibble(
        metric = metric_label(m),
        prior = prior,
        current = curr,
        te_low = prior * (1 - typical_error),
        te_high = prior * (1 + typical_error),
        beyond = is.finite(prior) && is.finite(curr) &&
                 (curr < prior * (1 - typical_error) ||
                  curr > prior * (1 + typical_error))
      )
    })
    caption_txt <- tr("typical_error_band", language)
  }

  df$metric <- factor(df$metric, levels = rev(df$metric))
  df$color_key <- ifelse(df$beyond,
                         tr("beyond_typical_error", language),
                         tr("within_noise", language))

  beyond_lbl <- tr("beyond_typical_error", language)
  within_lbl <- tr("within_noise", language)

  ggplot2::ggplot(df) +
    ggplot2::geom_errorbar(
      ggplot2::aes(y = .data$metric,
                   xmin = .data$te_low, xmax = .data$te_high),
      orientation = "y",
      color = col$ref_band, width = 0.25, linewidth = 2.6, alpha = 0.4
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(y = .data$metric, yend = .data$metric,
                   x = .data$prior, xend = .data$current),
      color = col$ref_line, linewidth = 0.7
    ) +
    ggplot2::geom_point(ggplot2::aes(y = .data$metric, x = .data$prior),
                        shape = 21, color = col$muted, fill = col$pt_fill, size = 3.0) +
    ggplot2::geom_point(
      ggplot2::aes(y = .data$metric, x = .data$current,
                   color = .data$color_key, shape = .data$color_key),
      size = 3.8
    ) +
    ggplot2::scale_color_manual(
      values = stats::setNames(c(col$vt2, col$vt1), c(beyond_lbl, within_lbl)),
      name = NULL
    ) +
    ggplot2::scale_shape_manual(
      values = stats::setNames(c(18, 16), c(beyond_lbl, within_lbl)),
      name = NULL
    ) +
    ggplot2::labs(
      title = tr("longitudinal_title", language),
      x = NULL, y = NULL,
      caption = caption_txt
    ) +
    theme_cardiometr(base_size = 11, dark = dark, style = "publication") +
    ggplot2::theme(axis.line.y = ggplot2::element_blank(),
                   axis.ticks.y = ggplot2::element_blank())
}


#' Format Plotmath Gas-Exchange Axis Labels
#'
#' @description
#' Returns a plotmath expression with proper over-dot ventilation/gas symbols
#' and subscripts for ggplot2 axis titles.
#'
#' @param var Canonical variable identifier: `"vo2"`, `"vo2_kg"`, `"vco2"`,
#'   `"ve"`, `"ve_vo2"`, `"ve_vco2"`, `"peto2"`, `"petco2"`, `"rer"`,
#'   `"o2_pulse"`, `"hr"`, `"power"`, `"bf"`, or `"vt"`.
#' @param unit Optional unit string overriding the default unit.
#' @param language Language code (`"en"` or `"fr"`).
#'
#' @return A `language` / `expression` object suitable for `ggplot2::labs()`.
#'
#' @export
gas_label <- function(var, unit = NULL, language = "en") {
  var <- tolower(as.character(var)[1L])
  switch(var,
    vo2 = substitute(dot(V)*O[2] ~ (u), list(u = unit %||% "mL/min")),
    vo2_kg = substitute(dot(V)*O[2] ~ (u), list(u = unit %||% "mL/kg/min")),
    vco2 = substitute(dot(V)*CO[2] ~ (u), list(u = unit %||% "mL/min")),
    ve = substitute(dot(V)[E] ~ (u), list(u = unit %||% "L/min")),
    ve_vo2 = expression(dot(V)[E] / dot(V)*O[2]),
    ve_vco2 = expression(dot(V)[E] / dot(V)*CO[2]),
    peto2 = substitute(P[ET]*O[2] ~ (u), list(u = unit %||% "mmHg")),
    petco2 = substitute(P[ET]*CO[2] ~ (u), list(u = unit %||% "mmHg")),
    rer = if (language == "fr") "QR" else "RER",
    o2_pulse = if (language == "fr") {
      substitute(dot(V)*O[2] / FC ~ (u), list(u = unit %||% "mL/batt"))
    } else {
      substitute(dot(V)*O[2] / HR ~ (u), list(u = unit %||% "mL/beat"))
    },
    hr = if (language == "fr") {
      paste0("FC (", unit %||% "bpm", ")")
    } else {
      paste0("HR (", unit %||% "bpm", ")")
    },
    power = if (language == "fr") {
      paste0("Puissance (", unit %||% "W", ")")
    } else {
      paste0("Power (", unit %||% "W", ")")
    },
    bf = if (language == "fr") {
      paste0("FR (", unit %||% "resp/min", ")")
    } else {
      paste0("BF (", unit %||% "breaths/min", ")")
    },
    vt = substitute(V[T] ~ (u), list(u = unit %||% "L")),
    var
  )
}


#' Plot Breath-by-Breath Outlier Diagnostics
#'
#' @description
#' Visualizes raw VO2 breaths against the prediction band (`vo2_lower` to
#' `vo2_upper`) and highlights flagged outliers. If `x` has not yet been
#' annotated with outlier bands, [clean_breaths()] is run with `remove = FALSE`.
#'
#' @param x A [CpetData] or [CpetAnalysis] object.
#' @param method Outlier detection method passed to [clean_breaths()] when
#'   bands are absent: `"local"` or `"model"`.
#' @param sd_threshold SD multiplier for prediction bands (default 3).
#' @param language Language code (`"en"` or `"fr"`).
#' @param dark Logical; apply dark theme.
#' @param ... Additional arguments passed to [clean_breaths()].
#'
#' @return A ggplot2 object.
#'
#' @export
plot_outliers <- function(x,
                          method = c("local", "model"),
                          sd_threshold = 3,
                          language = "en",
                          dark = FALSE,
                          ...) {
  method <- match.arg(method)
  data_obj <- if (S7::S7_inherits(x, CpetAnalysis)) x@data else x
  if (!S7::S7_inherits(data_obj, CpetData)) {
    cli::cli_abort("{.arg x} must be a {.cls CpetData} or {.cls CpetAnalysis} object.")
  }

  breaths <- data_obj@breaths
  if (!all(c("outlier", "vo2_lower", "vo2_upper", "vo2_expected") %in% names(breaths))) {
    data_obj <- clean_breaths(
      data_obj,
      method = method,
      sd_threshold = sd_threshold,
      remove = FALSE,
      ...
    )
    breaths <- data_obj@breaths
  }

  df <- breaths |>
    dplyr::mutate(
      time_min = .data$time_s / 60,
      status_lbl = ifelse(
        !is.na(.data$outlier) & .data$outlier,
        tr("outlier_flagged_label", language),
        tr("outlier_kept_label", language)
      )
    )

  col <- cpet_clinical_colors(dark)
  kept_lbl <- tr("outlier_kept_label", language)
  flag_lbl <- tr("outlier_flagged_label", language)

  ggplot2::ggplot(df, ggplot2::aes(x = .data$time_min)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = .data$vo2_lower, ymax = .data$vo2_upper),
      fill = col$ref_band, alpha = 0.22, na.rm = TRUE
    ) +
    ggplot2::geom_line(
      ggplot2::aes(y = .data$vo2_expected),
      color = col$ref_line, linetype = "dashed", linewidth = 0.7, na.rm = TRUE
    ) +
    ggplot2::geom_point(
      ggplot2::aes(y = .data$vo2_ml, color = .data$status_lbl, shape = .data$status_lbl),
      size = 2.0, alpha = 0.85, na.rm = TRUE
    ) +
    ggplot2::scale_color_manual(
      values = stats::setNames(c(col$vo2, col$vt2), c(kept_lbl, flag_lbl)),
      name = NULL
    ) +
    ggplot2::scale_shape_manual(
      values = stats::setNames(c(1, 17), c(kept_lbl, flag_lbl)),
      name = NULL
    ) +
    ggplot2::labs(
      title = tr("outlier_plot_title", language),
      x = if (language == "fr") "Temps (min)" else "Time (min)",
      y = gas_label("vo2", language = language)
    ) +
    theme_cardiometr(base_size = 11, dark = dark, style = "publication")
}


#' Plot Stacked Multi-Signal Threshold Inspection Panel
#'
#' @description
#' Displays stacked physiological responses against VO2 (mL/min) with
#' synchronized VT1 and VT2 markers across panels: V-slope (`VCO2`),
#' ventilatory equivalents (`VE/VO2` and `VE/VCO2`), end-tidal gases (`PetO2`
#' and `PetCO2`, when available), `VE`, and `RER`.
#'
#' @param x A [CpetData] or [CpetAnalysis] object.
#' @param thresholds Optional [Thresholds] object overriding `x@thresholds`.
#' @param language Language code (`"en"` or `"fr"`).
#' @param dark Logical; apply dark theme.
#' @param show_smooth Logical; overlay LOESS trend lines (default `TRUE`).
#'
#' @return A patchwork object stacking the inspection panels.
#'
#' @export
plot_threshold_panel <- function(x,
                                 thresholds = NULL,
                                 language = "en",
                                 dark = FALSE,
                                 show_smooth = TRUE) {
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    cli::cli_abort("The {.pkg patchwork} package is required for {.fn plot_threshold_panel}.")
  }

  analysis_obj <- if (S7::S7_inherits(x, CpetAnalysis)) x else NULL
  data_obj <- if (!is.null(analysis_obj)) analysis_obj@data else x
  if (!S7::S7_inherits(data_obj, CpetData)) {
    cli::cli_abort("{.arg x} must be a {.cls CpetData} or {.cls CpetAnalysis} object.")
  }

  if (is.null(thresholds) && !is.null(analysis_obj)) {
    thresholds <- analysis_obj@thresholds
  }

  ex <- filter_exercise_data(data_obj@breaths)
  if (nrow(ex) < 3L) {
    ex <- data_obj@breaths
  }
  ex <- ex[is.finite(ex$vo2_ml), , drop = FALSE]

  col <- cpet_clinical_colors(dark)
  th_theme <- theme_cardiometr(base_size = 10, dark = dark, style = "publication") +
    ggplot2::theme(
      plot.margin = ggplot2::margin(2, 8, 2, 8),
      legend.position = "top",
      legend.direction = "horizontal",
      legend.margin = ggplot2::margin(0, 0, -2, 0),
      legend.box.margin = ggplot2::margin(0, 0, 0, 0)
    )
  th_upper <- th_theme + ggplot2::theme(axis.text.x = ggplot2::element_blank())
  x_lim <- range(ex$vo2_ml, na.rm = TRUE)

  vt_layers <- if (!is.null(analysis_obj)) {
    vt_band_layers(analysis_obj, thresholds, x_unit = "vo2", dark = dark)
  } else {
    layers <- list()
    if (!is.null(thresholds) && S7::S7_inherits(thresholds, Thresholds)) {
      if (!is.null(thresholds@vt1_vo2) && is.finite(thresholds@vt1_vo2)) {
        layers <- c(layers, list(ggplot2::geom_vline(
          xintercept = thresholds@vt1_vo2, linetype = "dashed",
          color = col$vt1, linewidth = 0.7
        )))
      }
      if (!is.null(thresholds@vt2_vo2) && is.finite(thresholds@vt2_vo2)) {
        layers <- c(layers, list(ggplot2::geom_vline(
          xintercept = thresholds@vt2_vo2, linetype = "dotdash",
          color = col$vt2, linewidth = 0.7
        )))
      }
    }
    layers
  }

  add_vt <- function(p) {
    if (length(vt_layers) > 0L) Reduce(`+`, vt_layers, init = p) else p
  }

  # Panel A: V-slope (VCO2 vs VO2)
  p_vslope <- ggplot2::ggplot(ex, ggplot2::aes(x = .data$vo2_ml, y = .data$vco2_ml)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dotted", color = col$ref_line) +
    ggplot2::geom_point(size = 1.4, alpha = 0.75, color = col$vo2) +
    ggplot2::coord_cartesian(xlim = x_lim) +
    ggplot2::labs(x = NULL, y = gas_label("vco2", language = language)) +
    th_upper
  if (isTRUE(show_smooth) && nrow(ex) >= 10L) {
    p_vslope <- p_vslope + ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = col$vo2, linewidth = 0.7)
  }
  p_vslope <- add_vt(p_vslope)

  # Panel B: Ventilatory equivalents (VE/VO2 & VE/VCO2)
  eq_df <- ex |>
    dplyr::mutate(
      ve_vo2 = if ("ve_vo2" %in% names(ex)) .data$ve_vo2 else .data$ve_l * 1000 / .data$vo2_ml,
      ve_vco2 = if ("ve_vco2" %in% names(ex)) .data$ve_vco2 else .data$ve_l * 1000 / .data$vco2_ml
    ) |>
    tidyr::pivot_longer(cols = c("ve_vo2", "ve_vco2"), names_to = "series", values_to = "y_val") |>
    dplyr::filter(is.finite(.data$y_val))

  p_eq <- ggplot2::ggplot(
      eq_df,
      ggplot2::aes(x = .data$vo2_ml, y = .data$y_val, color = .data$series, shape = .data$series)
    ) +
    ggplot2::geom_point(size = 1.3, alpha = 0.75) +
    ggplot2::coord_cartesian(xlim = x_lim) +
    ggplot2::scale_color_manual(
      values = c(ve_vo2 = col$vo2, ve_vco2 = col$vco2),
      labels = c(ve_vo2 = "VE/VO2", ve_vco2 = "VE/VCO2"),
      name = NULL
    ) +
    ggplot2::scale_shape_manual(
      values = c(ve_vo2 = 16, ve_vco2 = 17),
      labels = c(ve_vo2 = "VE/VO2", ve_vco2 = "VE/VCO2"),
      name = NULL
    ) +
    ggplot2::labs(x = NULL, y = if (language == "fr") "\u00c9quivalents" else "Eq.") +
    th_upper
  if (isTRUE(show_smooth) && nrow(ex) >= 10L) {
    p_eq <- p_eq + ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 0.7)
  }
  p_eq <- add_vt(p_eq)

  panels <- list(p_vslope, p_eq)

  # Panel C: End-tidal gases (if present)
  if (all(c("peto2_mmhg", "petco2_mmhg") %in% names(ex)) &&
      any(is.finite(ex$peto2_mmhg)) && any(is.finite(ex$petco2_mmhg))) {
    et_df <- ex |>
      tidyr::pivot_longer(cols = c("peto2_mmhg", "petco2_mmhg"), names_to = "series", values_to = "y_val") |>
      dplyr::filter(is.finite(.data$y_val))
    p_et <- ggplot2::ggplot(
        et_df,
        ggplot2::aes(x = .data$vo2_ml, y = .data$y_val, color = .data$series, shape = .data$series)
      ) +
      ggplot2::geom_point(size = 1.3, alpha = 0.75) +
      ggplot2::coord_cartesian(xlim = x_lim) +
      ggplot2::scale_color_manual(
        values = c(peto2_mmhg = col$vo2, petco2_mmhg = col$vco2),
        labels = c(peto2_mmhg = "PetO2", petco2_mmhg = "PetCO2"),
        name = NULL
      ) +
      ggplot2::scale_shape_manual(
        values = c(peto2_mmhg = 16, petco2_mmhg = 17),
        labels = c(peto2_mmhg = "PetO2", petco2_mmhg = "PetCO2"),
        name = NULL
      ) +
      ggplot2::labs(x = NULL, y = "mmHg") +
      th_upper
    if (isTRUE(show_smooth) && nrow(ex) >= 10L) {
      p_et <- p_et + ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, linewidth = 0.7)
    }
    panels <- c(panels, list(add_vt(p_et)))
  }

  # Panel D: VE
  p_ve <- ggplot2::ggplot(ex, ggplot2::aes(x = .data$vo2_ml, y = .data$ve_l)) +
    ggplot2::geom_point(size = 1.3, alpha = 0.75, color = col$ve) +
    ggplot2::coord_cartesian(xlim = x_lim) +
    ggplot2::labs(x = NULL, y = gas_label("ve", language = language)) +
    th_upper
  if (isTRUE(show_smooth) && nrow(ex) >= 10L) {
    p_ve <- p_ve + ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, color = col$ve, linewidth = 0.7)
  }
  panels <- c(panels, list(add_vt(p_ve)))

  # Panel E: RER
  p_rer <- ggplot2::ggplot(ex, ggplot2::aes(x = .data$vo2_ml, y = .data$rer)) +
    ggplot2::geom_hline(yintercept = 1.0, linetype = "dashed", color = col$ref_line) +
    ggplot2::geom_point(size = 1.3, alpha = 0.75, color = col$rer) +
    ggplot2::coord_cartesian(xlim = x_lim) +
    ggplot2::labs(x = gas_label("vo2", language = language), y = gas_label("rer", language = language)) +
    th_theme
  panels <- c(panels, list(add_vt(p_rer)))

  patchwork::wrap_plots(panels, ncol = 1) +
    patchwork::plot_annotation(
      title = tr("threshold_panel_title", language),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(size = 12, face = "bold", color = col$fg),
        plot.background = ggplot2::element_rect(fill = col$bg, color = NA),
        panel.background = ggplot2::element_rect(fill = col$bg, color = NA)
      )
    )
}


#' Plot VO2 Kinetics Fit and Residual Diagnostics
#'
#' @description
#' Visualizes a [KineticsResult] object: observed breaths, ensemble-binned
#' points, fitted exponential curve, phase markers (`t = 0`, Phase I end,
#' `TD`, `TD + tau`, `TD + 4*tau`), and breath-level residual diagnostics.
#'
#' @param x A [KineticsResult] S7 object.
#' @param type Plot type: `"diagnostics"` (stacked fit + residuals), `"fit"`,
#'   or `"residuals"`.
#' @param language Language code (`"en"` or `"fr"`).
#' @param dark Logical; apply dark theme.
#'
#' @return A `ggplot2` or `patchwork` object.
#'
#' @export
plot_kinetics <- function(x,
                          type = c("diagnostics", "fit", "residuals"),
                          language = "en",
                          dark = FALSE) {
  type <- match.arg(type)
  if (!S7::S7_inherits(x, KineticsResult)) {
    cli::cli_abort("{.arg x} must be a {.cls KineticsResult} object.")
  }

  pal <- palette_cardiometr()
  fd <- x@fitted_data
  breath_df <- fd[fd$source == "breath", , drop = FALSE]
  binned_df <- fd[fd$source == "binned", , drop = FALSE]

  sub_txt <- sprintf(
    "%s | tau = %.1f s | TD = %.1f s | Amp = %.0f mL/min | MRT = %.1f s | R2 = %.3f",
    x@model, x@tau, x@td, x@amplitude, x@mrt %||% (x@td + x@tau), x@r_squared %||% NA_real_
  )

  p_fit <- ggplot2::ggplot() +
    ggplot2::geom_point(
      data = breath_df,
      ggplot2::aes(x = .data$time_s, y = .data$vo2_ml),
      color = "gray65", size = 1.0, alpha = 0.45
    ) +
    ggplot2::geom_point(
      data = binned_df,
      ggplot2::aes(x = .data$time_s, y = .data$vo2_ml),
      color = pal[["patient"]], size = 2.0, alpha = 0.9
    ) +
    ggplot2::geom_line(
      data = binned_df,
      ggplot2::aes(x = .data$time_s, y = .data$fitted),
      color = pal[["vermillion"]], linewidth = 1.0
    ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "gray45") +
    ggplot2::geom_vline(xintercept = x@td + x@tau, linetype = "dotted", color = pal[["bluish_green"]]) +
    ggplot2::labs(
      title = tr("kinetics_plot_title", language),
      subtitle = sub_txt,
      x = if (language == "fr") "Temps relatif (s)" else "Relative Time (s)",
      y = gas_label("vo2", language = language)
    ) +
    theme_cardiometr(dark = dark)

  if (identical(type, "fit")) {
    return(p_fit)
  }

  fit_start <- if (identical(x@model, "tri")) 0 else x@phase1_length_s
  res_df <- breath_df[breath_df$time_s >= fit_start, , drop = FALSE]
  res_sd <- stats::sd(res_df$residual, na.rm = TRUE)
  if (!is.finite(res_sd)) res_sd <- 0

  p_res <- ggplot2::ggplot(res_df, ggplot2::aes(x = .data$time_s, y = .data$residual)) +
    ggplot2::geom_hline(yintercept = 0, color = "gray40") +
    ggplot2::geom_hline(yintercept = c(-2 * res_sd, 2 * res_sd), linetype = "dashed", color = pal[["sky_blue"]]) +
    ggplot2::geom_point(size = 1.2, alpha = 0.65, color = pal[["patient"]]) +
    ggplot2::labs(
      title = tr("kinetics_residuals_title", language),
      x = if (language == "fr") "Temps relatif (s)" else "Relative Time (s)",
      y = if (language == "fr") "R\u00e9sidus (mL/min)" else "Residuals (mL/min)"
    ) +
    theme_cardiometr(dark = dark)

  if (identical(type, "residuals")) {
    return(p_res)
  }

  if (!requireNamespace("patchwork", quietly = TRUE)) {
    return(p_fit)
  }
  bg_fill <- if (isTRUE(dark)) "#212529" else "white"
  patchwork::wrap_plots(p_fit, p_res, ncol = 1, heights = c(2, 1)) +
    patchwork::plot_annotation(
      theme = ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = bg_fill, color = NA),
        panel.background = ggplot2::element_rect(fill = bg_fill, color = NA)
      )
    )
}


#' Plot Clinical and Ventilatory Indices
#'
#' @description
#' Renders a publication-styled multi-panel summary of ventilatory efficiency
#' and recovery metrics: Oxygen Uptake Efficiency Slope (OUES, `VO2` vs
#' `log10(VE)`), `VE/VCO2` slope with Sun et al. (2002) ULN reference, and
#' 1-minute heart rate recovery (`HRR1`) when recovery breaths are present.
#'
#' @param x A [CpetAnalysis] or [CpetData] object.
#' @param language Language code (`"en"` or `"fr"`).
#' @param dark Logical; apply dark theme.
#' @param style Theme style passed to [theme_cardiometr()] (`"publication"` by
#'   default).
#'
#' @return A `patchwork` object.
#'
#' @export
plot_ventilatory_indices <- function(x,
                                     language = "en",
                                     dark = FALSE,
                                     style = "publication") {
  if (!requireNamespace("patchwork", quietly = TRUE)) {
    cli::cli_abort("The {.pkg patchwork} package is required for {.fn plot_ventilatory_indices}.")
  }

  analysis_obj <- if (S7::S7_inherits(x, CpetAnalysis)) x else NULL
  data_obj <- if (!is.null(analysis_obj)) analysis_obj@data else x
  if (!S7::S7_inherits(data_obj, CpetData)) {
    cli::cli_abort("{.arg x} must be a {.cls CpetData} or {.cls CpetAnalysis} object.")
  }

  vi <- if (!is.null(analysis_obj) && !is.null(analysis_obj@ventilatory_indices)) {
    analysis_obj@ventilatory_indices
  } else {
    compute_ventilatory_indices(x)
  }

  col <- cpet_clinical_colors(dark)
  th <- theme_cardiometr(base_size = 11, dark = dark, style = style)
  pt_fill <- col$pt_fill

  ex <- filter_exercise_data(data_obj@breaths)
  if (nrow(ex) < 5L) ex <- data_obj@breaths

  # Panel 1: OUES (VO2 vs log10(VE))
  oues_df <- ex |>
    dplyr::filter(is.finite(.data$vo2_ml), is.finite(.data$ve_l),
                  .data$vo2_ml > 0, .data$ve_l > 0) |>
    dplyr::mutate(log10_ve = log10(.data$ve_l))

  oues_sub <- if (!is.null(vi@oues) && is.finite(vi@oues)) {
    sprintf("OUES 100%% = %.0f (R\u00b2 = %.2f)%s",
            vi@oues, vi@oues_r2 %||% NA_real_,
            if (!is.null(vi@oues_90) && is.finite(vi@oues_90)) {
              sprintf(" | 90%% = %.0f", vi@oues_90)
            } else "")
  } else NULL

  p_oues <- ggplot2::ggplot(oues_df, ggplot2::aes(x = .data$log10_ve, y = .data$vo2_ml)) +
    geom_cpet_points(color = col$vo2, fill = pt_fill, size = 1.9, alpha = 0.8) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = col$vo2,
                         fill = col$ref_band, alpha = 0.20, linewidth = 0.9) +
    ggplot2::labs(
      title = "OUES",
      subtitle = oues_sub,
      x = expression(log[10](dot(V)[E] ~ (L/min))),
      y = gas_label("vo2", language = language)
    ) +
    th

  # Panel 2: VE vs VCO2 slope
  ve_df <- ex |>
    dplyr::filter(is.finite(.data$ve_l), is.finite(.data$vco2_ml),
                  .data$ve_l > 0, .data$vco2_ml > 0) |>
    dplyr::mutate(vco2_l = .data$vco2_ml / 1000)

  ve_sub <- if (!is.null(vi@ve_vco2_slope) && is.finite(vi@ve_vco2_slope)) {
    uln_txt <- if (!is.null(vi@ve_vco2_uln) && is.finite(vi@ve_vco2_uln)) {
      sprintf(" | %s = %.1f", tr("uln_short", language), vi@ve_vco2_uln)
    } else ""
    sprintf("%s = %.1f | Nadir = %.1f%s",
            if (language == "fr") "Pente" else "Slope",
            vi@ve_vco2_slope, vi@ve_vco2_nadir %||% NA_real_, uln_txt)
  } else NULL

  p_ve <- ggplot2::ggplot(ve_df, ggplot2::aes(x = .data$vco2_l, y = .data$ve_l)) +
    geom_cpet_points(color = col$ve, fill = pt_fill, size = 1.9, alpha = 0.8) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = col$ve,
                         fill = col$ref_band, alpha = 0.20, linewidth = 0.9) +
    ggplot2::labs(
      title = expression(dot(V)[E] / dot(V)*CO[2]),
      subtitle = ve_sub,
      x = gas_label("vco2", unit = "L/min", language = language),
      y = gas_label("ve", language = language)
    ) +
    th

  if (!is.null(vi@ve_vco2_uln) && is.finite(vi@ve_vco2_uln) && nrow(ve_df) >= 2L) {
    intercept_uln <- vi@ve_vco2_intercept %||% 0
    p_ve <- p_ve + ggplot2::geom_abline(
      slope = vi@ve_vco2_uln,
      intercept = intercept_uln,
      linetype = "dashed",
      color = col$vt2,
      linewidth = 0.7
    )
  }

  panels <- list(p_oues, p_ve)

  # Optional Panel 3: Recovery HR when HRR1 is available
  breaths_all <- data_obj@breaths
  if (!is.null(vi@hrr1_bpm) && is.finite(vi@hrr1_bpm) &&
      "phase" %in% names(breaths_all) && "hr_bpm" %in% names(breaths_all)) {
    rec <- breaths_all[!is.na(breaths_all$phase) & breaths_all$phase == "recovery" &
                         is.finite(breaths_all$hr_bpm), , drop = FALSE]
    if (nrow(rec) >= 3L) {
      rec$rec_s <- rec$time_s - min(rec$time_s)
      p_hrr <- ggplot2::ggplot(rec, ggplot2::aes(x = .data$rec_s, y = .data$hr_bpm)) +
        ggplot2::geom_line(color = col$hr, linewidth = 0.8) +
        geom_cpet_points(color = col$hr, fill = pt_fill, size = 1.9, alpha = 0.9) +
        ggplot2::geom_vline(xintercept = 60, linetype = "dashed", color = col$ref_line, linewidth = 0.65) +
        ggplot2::labs(
          title = sprintf("HRR1 = %.0f bpm", vi@hrr1_bpm),
          x = if (language == "fr") "R\u00e9cup\u00e9ration (s)" else "Recovery (s)",
          y = gas_label("hr", language = language)
        ) +
        th
      panels <- c(panels, list(p_hrr))
    }
  }

  patchwork::wrap_plots(panels, ncol = length(panels)) +
    patchwork::plot_annotation(
      title = tr("vent_indices_plot_title", language),
      theme = ggplot2::theme(
        plot.title = ggplot2::element_text(size = 12, face = "bold", color = col$fg),
        plot.background = ggplot2::element_rect(fill = col$bg, color = NA),
        panel.background = ggplot2::element_rect(fill = col$bg, color = NA)
      )
    )
}


#' Plot Normative VO2peak Percentile Gauge
#'
#' @description
#' Displays the participant's measured peak oxygen uptake (`mL/kg/min`) against
#' population or athlete normative percentile bands (`<20th`, `20-40th`,
#' `40-60th`, `60-80th`, `80-95th`, `>95th`).
#'
#' @param x A [CpetAnalysis] object.
#' @param sport Sport stratum for [get_normative_data()] (`"cycling"`,
#'   `"running"`, `"triathlon"`, `"general"`, or `NULL` to auto-select from
#'   modality).
#' @param level Competitive level (`"elite"`, `"competitive"`,
#'   `"recreational"`, `"sedentary"`).
#' @param language Language code (`"en"` or `"fr"`).
#' @param dark Logical; apply dark theme.
#'
#' @return A `ggplot2` object.
#'
#' @export
plot_percentile_gauge <- function(x,
                                  sport = NULL,
                                  level = "recreational",
                                  language = "en",
                                  dark = FALSE) {
  if (!S7::S7_inherits(x, CpetAnalysis)) {
    cli::cli_abort("{.arg x} must be a {.cls CpetAnalysis} object.")
  }

  p <- x@data@participant
  vo2_kg <- tryCatch(x@peaks@vo2_kg_peak, error = function(e) NA_real_)

  mod_in <- tryCatch(x@protocol_config@modality, error = function(e) "cycling")
  sport_use <- if (is.null(sport) || !nzchar(sport) || identical(sport, "general")) {
    default_sport_for_modality(mod_in %||% "cycling")
  } else {
    sport
  }

  stratum <- tryCatch(
    get_normative_data(sport = sport_use, level = level, sex = p@sex, age = p@age),
    error = function(e) NULL
  )
  z_res <- if (!is.null(stratum) && is.finite(vo2_kg)) {
    z_score(vo2_kg, stratum, metric = "vo2max")
  } else NULL

  if (is.null(stratum) || is.null(z_res) || !is.finite(z_res$mean) || !is.finite(z_res$sd)) {
    return(
      mark_placeholder(ggplot2::ggplot() +
        ggplot2::annotate("text", x = 0.5, y = 0.5,
                          label = tr("insufficient_stratum_data", language),
                          color = "gray50") +
        ggplot2::scale_x_continuous(breaks = NULL) +
        ggplot2::scale_y_continuous(breaks = NULL) +
        ggplot2::labs(x = NULL, y = NULL) +
        theme_cardiometr(dark = dark, style = "publication") +
        ggplot2::theme(axis.line = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank()))
    )
  }

  mu <- z_res$mean
  s_val <- z_res$sd
  cuts <- mu + stats::qnorm(c(0.01, 0.20, 0.40, 0.60, 0.80, 0.95, 0.99)) * s_val
  cuts <- pmax(5, cuts)
  if (is.finite(vo2_kg)) {
    cuts[1L] <- min(cuts[1L], vo2_kg - 3)
    cuts[7L] <- max(cuts[7L], vo2_kg + 3)
  }

  col <- cpet_clinical_colors(dark)
  band_labels <- c("<20%", "20\u201340%", "40\u201360%", "60\u201380%", "80\u201395%", ">95%")
  band_df <- tibble::tibble(
    xmin = cuts[1:6],
    xmax = cuts[2:7],
    xmid = (cuts[1:6] + cuts[2:7]) / 2,
    band = factor(band_labels, levels = band_labels)
  )

  seq_cols <- if (isTRUE(dark)) {
    c("#334155", "#3B526B", "#3F6586", "#427AA3", "#4991C2", "#56B4E9")
  } else {
    c("#CBD5E1", "#B6C9DC", "#9BBAD6", "#7AA8CE", "#4F91C4", "#1F74B3")
  }
  band_fills <- stats::setNames(seq_cols, band_labels)

  pct_prefix <- if (identical(z_res$sd_source, "estimated")) "~p" else "p"
  pt_lbl <- sprintf("%.1f mL/kg/min (%s%.0f, z = %.2f)", vo2_kg, pct_prefix, z_res$percentile, z_res$z)

  ggplot2::ggplot(band_df) +
    ggplot2::geom_rect(
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = 0.28, ymax = 0.68, fill = .data$band),
      alpha = 0.65, color = col$bg, linewidth = 0.6
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = .data$xmid, y = 0.14, label = .data$band),
      size = 2.8, color = col$muted
    ) +
    ggplot2::geom_vline(xintercept = vo2_kg, color = col$fg, linewidth = 1.1) +
    ggplot2::annotate(
      "point", x = vo2_kg, y = 0.48, shape = 21, size = 4.4,
      stroke = 1.2, color = col$fg, fill = col$pt_fill
    ) +
    ggplot2::annotate(
      "text", x = vo2_kg, y = 0.86, label = pt_lbl,
      fontface = "bold", size = 3.5, color = col$fg, hjust = 0.5
    ) +
    ggplot2::scale_fill_manual(values = band_fills, name = NULL) +
    ggplot2::scale_y_continuous(limits = c(0.02, 1.02), breaks = NULL) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = tr("percentile_gauge_title", language),
      subtitle = sprintf("%s (%s)", stratum$description, stratum$citation_short),
      x = gas_label("vo2_kg", language = language),
      y = NULL
    ) +
    theme_cardiometr(base_size = 11, dark = dark, style = "publication") +
    ggplot2::theme(
      legend.position = "none",
      axis.line.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank()
    )
}


# A plot that holds only a message needs no minimum width.
mark_placeholder <- function(plot) {
  attr(plot, "cardiometr_placeholder") <- TRUE
  plot
}

is_placeholder <- function(plot) isTRUE(attr(plot, "cardiometr_placeholder"))
