# S7 Methods for Peak Value Determination

#' @name find_peaks
#' @rdname find_peaks
#' @export
#' @usage NULL
method(find_peaks, CpetData) <- function(x, averaging = 30, ...) {
  breaths <- filter_exercise_data(x@breaths)
  weight_kg <- x@participant@weight_kg

  # Apply rolling average for peak determination
  if (nrow(breaths) < 3) {
    cli::cli_abort("Insufficient exercise data for peak determination")
  }

  # Calculate window size in number of breaths
  avg_interval <- mean(diff(breaths$time_s), na.rm = TRUE)
  k <- max(3, round(averaging / avg_interval))
  k <- min(k, nrow(breaths)) # Can't exceed data length

  # Apply rolling average to key variables
  vo2_smooth <- zoo::rollmean(
    breaths$vo2_ml,
    k = k,
    fill = NA,
    align = "center"
  )
  vco2_smooth <- zoo::rollmean(
    breaths$vco2_ml,
    k = k,
    fill = NA,
    align = "center"
  )
  ve_smooth <- zoo::rollmean(breaths$ve_l, k = k, fill = NA, align = "center")
  rer_smooth <- zoo::rollmean(breaths$rer, k = k, fill = NA, align = "center")

  # Find peak values
  vo2_peak <- max(vo2_smooth, na.rm = TRUE)
  vo2_kg_peak <- vo2_peak / weight_kg
  ve_peak <- max(ve_smooth, na.rm = TRUE)
  rer_peak <- max(rer_smooth, na.rm = TRUE)

  # Optional HR peak
  hr_peak <- NULL
  if ("hr_bpm" %in% names(breaths) && !all(is.na(breaths$hr_bpm))) {
    hr_smooth <- zoo::rollmean(
      breaths$hr_bpm,
      k = k,
      fill = NA,
      align = "center"
    )
    hr_peak <- max(hr_smooth, na.rm = TRUE)
  }

  # Optional power peak
  power_peak <- NULL
  if ("power_w" %in% names(breaths) && !all(is.na(breaths$power_w))) {
    # Power is typically already stable, but smooth anyway
    power_smooth <- zoo::rollmean(
      breaths$power_w,
      k = k,
      fill = NA,
      align = "center"
    )
    power_peak <- max(power_smooth, na.rm = TRUE)
  }

  # Optional speed peak (treadmill tests). A cycle test still carries a speed
  # column, filled with zeros, so presence alone is not enough.
  speed_peak <- NULL
  if (has_signal(breaths, "speed_kmh")) {
    speed_smooth <- zoo::rollmean(
      breaths$speed_kmh,
      k = k,
      fill = NA,
      align = "center"
    )
    speed_peak <- max(speed_smooth, na.rm = TRUE)
  }

  PeakValues(
    vo2_peak = vo2_peak,
    vo2_kg_peak = vo2_kg_peak,
    ve_peak = ve_peak,
    rer_peak = rer_peak,
    averaging_s = averaging,
    hr_peak = hr_peak,
    power_peak = power_peak,
    speed_peak = speed_peak
  )
}


#' Find Time to Peak VO2
#'
#' Determines the time point at which peak VO2 occurred.
#'
#' @param x A CpetData object
#' @param averaging Averaging window in seconds
#'
#' @return Numeric time in seconds at peak VO2
#'
#' @examples
#' file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
#' data <- read_cpet(file, quiet = TRUE)
#' find_time_to_peak(data)
#'
#' @export
find_time_to_peak <- function(x, averaging = 30) {
  breaths <- filter_exercise_data(x@breaths)
  if (nrow(breaths) < 3) {
    cli::cli_abort("Insufficient exercise data for time-to-peak")
  }

  # Calculate rolling average
  avg_interval <- mean(diff(breaths$time_s), na.rm = TRUE)
  k <- max(3, round(averaging / avg_interval))
  k <- min(k, nrow(breaths))

  vo2_smooth <- zoo::rollmean(
    breaths$vo2_ml,
    k = k,
    fill = NA,
    align = "center"
  )

  # Find index of peak
  peak_idx <- which.max(vo2_smooth)

  breaths$time_s[peak_idx]
}


#' Calculate VO2 Plateau
#'
#' @description
#' Checks whether a VO2 plateau was achieved at maximal exercise. Supports:
#' - `"step"`: discrete-stage criterion (< `threshold` mL/min increase between
#'   final two stages despite rising workload).
#' - `"ramp_slope"`: Niemeyer et al. (2020) / Bruggisser et al. (2024) ramp
#'   slope-ratio criterion comparing the terminal VO2-power slope (final
#'   `terminal_watts` W) against `< slope_ratio_threshold` (default 50 percent)
#'   of the submaximal VO2-power slope.
#' - `"auto"`: uses `"ramp_slope"` when the protocol is labeled as a ramp or
#'   when no discrete stage table is present with continuous power data;
#'   otherwise uses `"step"`.
#'
#' @param x A [CpetData] object.
#' @param threshold Maximum VO2 increase in mL/min to consider a step plateau
#'   (default 150 mL/min).
#' @param method Plateau assessment method: `"auto"`, `"step"`, or
#'   `"ramp_slope"`.
#' @param submax_slope Optional pre-computed submaximal VO2/power slope in
#'   mL/min/W for `"ramp_slope"`. Computed over 20-75 percent of peak power when
#'   `NULL`.
#' @param terminal_watts Terminal power span in watts for `"ramp_slope"`
#'   (default 50 W).
#' @param slope_ratio_threshold Maximum ratio of terminal to submaximal slope to
#'   classify a ramp plateau (default 0.50).
#'
#' @return A list with `plateau`, `method`, and supporting metrics/message.
#'
#' @examples
#' file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
#' data <- extract_stages(read_cpet(file, quiet = TRUE))
#' check_vo2_plateau(data)
#'
#' @export
check_vo2_plateau <- function(
  x,
  threshold = 150,
  method = c("auto", "step", "ramp_slope"),
  submax_slope = NULL,
  terminal_watts = 50,
  slope_ratio_threshold = 0.50
) {
  method <- match.arg(method)

  if (identical(method, "auto")) {
    proto <- tryCatch(tolower(x@metadata@protocol %||% ""), error = function(e) "")
    ex_chk <- tryCatch(filter_exercise_data(x@breaths), error = function(e) x@breaths)
    has_cont_power <- "power_w" %in% names(ex_chk) &&
      length(unique(round(ex_chk$power_w[is.finite(ex_chk$power_w) & ex_chk$power_w > 0]))) >= 6L
    if (grepl("ramp", proto) && has_cont_power) {
      method <- "ramp_slope"
    } else if ((is.null(x@stages) || nrow(x@stages) < 2L) && has_cont_power) {
      method <- "ramp_slope"
    } else {
      method <- "step"
    }
  }

  if (identical(method, "ramp_slope")) {
    return(check_vo2_plateau_ramp(
      x = x,
      submax_slope = submax_slope,
      terminal_watts = terminal_watts,
      slope_ratio_threshold = slope_ratio_threshold
    ))
  }

  if (is.null(x@stages) || nrow(x@stages) < 2) {
    return(list(
      plateau = NA,
      method = "step",
      message = "Insufficient stage data to assess plateau"
    ))
  }

  breaths <- x@breaths
  stages <- x@stages

  # Attach stage info robustly
  if (!"stage" %in% names(breaths)) {
    if (!is.null(stages) && "stage" %in% names(stages)) {
      if (nrow(stages) == nrow(breaths)) {
        breaths$stage <- stages$stage
      } else if ("time_s" %in% names(stages)) {
        stage_times <- stages$time_s
        stage_order <- order(stage_times)
        stage_times <- stage_times[stage_order]
        stage_values <- stages$stage[stage_order]
        idx <- findInterval(breaths$time_s, stage_times)
        idx[idx == 0] <- 1
        idx[idx > length(stage_times)] <- length(stage_times)
        breaths$stage <- stage_values[idx]
      }
    }
  }

  if (!"stage" %in% names(breaths)) {
    return(list(
      plateau = NA,
      method = "step",
      message = "Insufficient stage data to assess plateau"
    ))
  }

  # Get last two stages
  stage_summary <- breaths |>
    dplyr::group_by(stage) |>
    dplyr::summarise(
      mean_vo2 = mean(vo2_ml, na.rm = TRUE),
      mean_power = mean(power_w, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(!is.na(stage)) |>
    dplyr::arrange(stage)

  if (nrow(stage_summary) < 2) {
    return(list(
      plateau = NA,
      method = "step",
      message = "Insufficient complete stages"
    ))
  }

  # Compare last two stages
  n <- nrow(stage_summary)
  vo2_diff <- stage_summary$mean_vo2[n] - stage_summary$mean_vo2[n - 1]
  power_diff <- stage_summary$mean_power[n] - stage_summary$mean_power[n - 1]

  plateau_achieved <- vo2_diff < threshold && power_diff > 0

  list(
    plateau = plateau_achieved,
    method = "step",
    vo2_increase = vo2_diff,
    power_increase = power_diff,
    message = if (plateau_achieved) {
      sprintf(
        "VO2 plateau achieved (increase of %.0f mL/min < %.0f threshold)",
        vo2_diff,
        threshold
      )
    } else {
      sprintf("No plateau (VO2 increased by %.0f mL/min)", vo2_diff)
    }
  )
}


#' @keywords internal
check_vo2_plateau_ramp <- function(x,
                                   submax_slope = NULL,
                                   terminal_watts = 50,
                                   slope_ratio_threshold = 0.50) {
  ex <- filter_exercise_data(x@breaths)
  if (!"power_w" %in% names(ex) || all(!is.finite(ex$power_w))) {
    return(list(
      plateau = NA,
      method = "ramp_slope",
      message = "Power data required for ramp slope-ratio plateau check"
    ))
  }

  df <- ex[is.finite(ex$vo2_ml) & is.finite(ex$power_w) & ex$power_w > 0, , drop = FALSE]
  if (nrow(df) < 10L) {
    return(list(
      plateau = NA,
      method = "ramp_slope",
      message = "Insufficient ramp breaths to assess plateau"
    ))
  }

  p_max <- max(df$power_w, na.rm = TRUE)
  if (is.null(submax_slope) || !is.finite(submax_slope)) {
    sub_df <- df[df$power_w >= 0.20 * p_max & df$power_w <= 0.75 * p_max, , drop = FALSE]
    if (nrow(sub_df) < 5L) {
      sub_df <- df[df$power_w < p_max - terminal_watts, , drop = FALSE]
    }
    if (nrow(sub_df) < 5L || stats::sd(sub_df$power_w) == 0) {
      return(list(
        plateau = NA,
        method = "ramp_slope",
        message = "Insufficient submaximal range for ramp slope calculation"
      ))
    }
    submax_slope <- unname(stats::coef(stats::lm(vo2_ml ~ power_w, data = sub_df))[["power_w"]])
  }

  term_df <- df[df$power_w >= p_max - terminal_watts, , drop = FALSE]
  if (nrow(term_df) < 5L) {
    t_end <- max(df$time_s, na.rm = TRUE)
    term_df <- df[df$time_s >= t_end - 60, , drop = FALSE]
  }
  if (nrow(term_df) < 5L || stats::sd(term_df$power_w) == 0) {
    return(list(
      plateau = NA,
      method = "ramp_slope",
      message = "Insufficient terminal breaths for ramp slope calculation"
    ))
  }

  terminal_slope <- unname(stats::coef(stats::lm(vo2_ml ~ power_w, data = term_df))[["power_w"]])
  slope_ratio <- if (is.finite(submax_slope) && submax_slope > 0) {
    terminal_slope / submax_slope
  } else {
    NA_real_
  }

  plateau_achieved <- is.finite(slope_ratio) && slope_ratio < slope_ratio_threshold
  vo2_inc <- utils::tail(term_df$vo2_ml, 1L) - term_df$vo2_ml[1L]
  power_inc <- max(term_df$power_w) - min(term_df$power_w)

  list(
    plateau = plateau_achieved,
    method = "ramp_slope",
    terminal_slope = terminal_slope,
    submax_slope = submax_slope,
    slope_ratio = slope_ratio,
    vo2_increase = vo2_inc,
    power_increase = power_inc,
    message = if (isTRUE(plateau_achieved)) {
      sprintf(
        "VO2 ramp plateau achieved (terminal/submax slope ratio %.2f < %.2f)",
        slope_ratio, slope_ratio_threshold
      )
    } else {
      sprintf(
        "No ramp plateau (terminal/submax slope ratio %.2f >= %.2f)",
        slope_ratio, slope_ratio_threshold
      )
    }
  )
}


#' Verify Peak VO2 Using a Supramaximal Verification Bout
#'
#' @description
#' Compares peak oxygen uptake measured during a constant-load verification bout
#' against the incremental CPET peak VO2 using the same rolling averaging
#' window and a relative tolerance threshold (default 3 percent).
#'
#' @param incremental Incremental CPET result as a [CpetData], [CpetAnalysis], or
#'   [PeakValues] object.
#' @param verification Constant-load verification bout as a [CpetData],
#'   [CpetAnalysis], or [PeakValues] object.
#' @param averaging Rolling averaging window in seconds applied identically to
#'   both bouts when breath data are provided (default 30).
#' @param tolerance_pct Maximum positive percentage difference by which
#'   verification VO2peak may exceed incremental VO2peak while still confirming
#'   the incremental peak (default 3 percent).
#'
#' @return A list with `confirmed`, `incremental_vo2_peak`,
#'   `verification_vo2_peak`, `diff_ml`, `diff_pct`, `tolerance_pct`,
#'   `averaging_s`, `best_vo2_peak`, and `message`.
#'
#' @references
#' Poole DC, Jones AM. Measurement of the maximum oxygen uptake VO2max: VO2peak
#' is no longer acceptable. J Appl Physiol. 2017;122(4):997-1002.
#'
#' @export
verify_vo2_peak <- function(
  incremental,
  verification,
  averaging = 30,
  tolerance_pct = 3
) {
  extract_peak_vo2 <- function(obj, arg_name) {
    if (S7::S7_inherits(obj, PeakValues)) {
      return(obj@vo2_peak)
    }
    if (S7::S7_inherits(obj, CpetAnalysis)) {
      if (!is.null(obj@peaks) && identical(as.numeric(obj@peaks@averaging_s), as.numeric(averaging))) {
        return(obj@peaks@vo2_peak)
      }
      return(find_peaks(obj@data, averaging = averaging)@vo2_peak)
    }
    if (S7::S7_inherits(obj, CpetData)) {
      return(find_peaks(obj, averaging = averaging)@vo2_peak)
    }
    cli::cli_abort("{.arg {arg_name}} must be a {.cls CpetData}, {.cls CpetAnalysis}, or {.cls PeakValues} object.")
  }

  inc_vo2 <- extract_peak_vo2(incremental, "incremental")
  ver_vo2 <- extract_peak_vo2(verification, "verification")

  diff_ml <- ver_vo2 - inc_vo2
  diff_pct <- if (is.finite(inc_vo2) && inc_vo2 > 0) 100 * diff_ml / inc_vo2 else NA_real_
  confirmed <- is.finite(diff_pct) && diff_pct <= tolerance_pct
  best_vo2 <- max(c(inc_vo2, ver_vo2), na.rm = TRUE)

  list(
    confirmed = confirmed,
    incremental_vo2_peak = inc_vo2,
    verification_vo2_peak = ver_vo2,
    diff_ml = diff_ml,
    diff_pct = diff_pct,
    tolerance_pct = tolerance_pct,
    averaging_s = averaging,
    best_vo2_peak = best_vo2,
    message = if (isTRUE(confirmed)) {
      sprintf(
        "Incremental VO2peak confirmed by verification bout (diff %+.1f%% <= %.1f%%).",
        diff_pct, tolerance_pct
      )
    } else {
      sprintf(
        "Verification bout exceeded incremental VO2peak by %+.1f%% (> %.1f%% tolerance).",
        diff_pct, tolerance_pct
      )
    }
  )
}
