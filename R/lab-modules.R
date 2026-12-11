# Standalone Laboratory Modules: RMR, EPOC, and MAOD

#' Analyze Resting Metabolic Rate (RMR)
#'
#' @description
#' Computes resting energy expenditure from indirect calorimetry using an
#' initial acclimatization discard followed by a sliding-window steady-state
#' selection minimizing the coefficient of variation (CV) of VO2 and VCO2, and
#' compares against the Mifflin-St Jeor (1990) predicted RMR.
#'
#' @param x A [CpetData] object from a resting metabolic rate protocol.
#' @param discard_initial_s Initial stabilization duration to discard in
#'   seconds (default 300). Automatically capped with a warning if the recording
#'   is too short.
#' @param window_s Target steady-state averaging window in seconds (default
#'   300).
#' @param cv_threshold Maximum CV (percent) for both VO2 and VCO2 to classify
#'   steady state as achieved (default 10 percent).
#' @param equation Caloric equation: `"weir"` (Weir 1949) or `"peronnet"`
#'   (Péronnet & Massicotte 1991).
#'
#' @return A list with `rmr_kcal_day`, `predicted_rmr_kcal_day`,
#'   `pct_predicted`, `window_start_s`, `window_end_s`, `mean_vo2_ml`,
#'   `mean_vco2_ml`, `mean_rer`, `cv_vo2_pct`, `cv_vco2_pct`,
#'   `steady_state_met`, `equation`, and `n_breaths`.
#'
#' @export
analyze_rmr <- function(
  x,
  discard_initial_s = 300,
  window_s = 300,
  cv_threshold = 10,
  equation = c("weir", "peronnet")
) {
  equation <- match.arg(equation)
  if (!S7::S7_inherits(x, CpetData)) {
    cli::cli_abort("{.arg x} must be a {.cls CpetData} object.")
  }

  df <- x@breaths
  if ("phase" %in% names(df) && any(!is.na(df$phase) & df$phase == "rest")) {
    df <- df[!is.na(df$phase) & df$phase == "rest", , drop = FALSE]
  }
  df <- df[is.finite(df$time_s) & is.finite(df$vo2_ml) & is.finite(df$vco2_ml), , drop = FALSE]
  df <- df[order(df$time_s), , drop = FALSE]

  if (nrow(df) < 10L) {
    cli::cli_abort("Insufficient breaths ({nrow(df)}) for RMR analysis.")
  }

  t0 <- min(df$time_s)
  t_max <- max(df$time_s)
  total_dur <- t_max - t0

  eff_discard <- discard_initial_s
  eff_window <- window_s
  if (total_dur < eff_discard + eff_window) {
    cli::cli_warn("Recording duration ({round(total_dur)} s) is shorter than discard + window; adjusting window.")
    eff_discard <- min(eff_discard, total_dur * 0.25)
    eff_window <- max(60, min(eff_window, (total_dur - eff_discard) * 0.8))
  }

  cand <- df[df$time_s >= t0 + eff_discard, , drop = FALSE]
  if (nrow(cand) < 5L) cand <- df

  best_cv <- Inf
  best_win <- cand

  n_cand <- nrow(cand)
  for (i in seq_len(n_cand)) {
    w_start <- cand$time_s[i]
    w_end <- w_start + eff_window
    if (w_end > max(cand$time_s) + 1e-6) break
    sub <- cand[cand$time_s >= w_start & cand$time_s <= w_end, , drop = FALSE]
    if (nrow(sub) < 5L) next
    cv_o2 <- 100 * stats::sd(sub$vo2_ml) / mean(sub$vo2_ml)
    cv_co2 <- 100 * stats::sd(sub$vco2_ml) / mean(sub$vco2_ml)
    score <- max(cv_o2, cv_co2)
    if (is.finite(score) && score < best_cv) {
      best_cv <- score
      best_win <- sub
    }
  }

  mean_vo2 <- mean(best_win$vo2_ml)
  mean_vco2 <- mean(best_win$vco2_ml)
  mean_rer <- mean_vco2 / mean_vo2
  cv_vo2 <- 100 * stats::sd(best_win$vo2_ml) / mean_vo2
  cv_vco2 <- 100 * stats::sd(best_win$vco2_ml) / mean_vco2

  vo2_l <- mean_vo2 / 1000
  vco2_l <- mean_vco2 / 1000
  rmr_kcal_day <- if (identical(equation, "weir")) {
    (3.941 * vo2_l + 1.106 * vco2_l) * 1440
  } else {
    # Péronnet & Massicotte (1991): 16.89*VO2 + 4.84*VCO2 kJ/min -> kcal/day (/4.184)
    ((16.89 * vo2_l + 4.84 * vco2_l) / 4.184) * 1440
  }

  p <- x@participant
  sex_adj <- if (identical(p@sex, "F")) -161 else 5
  pred_rmr <- 10 * p@weight_kg + 6.25 * p@height_cm - 5 * p@age + sex_adj
  pct_pred <- if (is.finite(pred_rmr) && pred_rmr > 0) 100 * rmr_kcal_day / pred_rmr else NA_real_

  list(
    rmr_kcal_day = rmr_kcal_day,
    predicted_rmr_kcal_day = pred_rmr,
    pct_predicted = pct_pred,
    window_start_s = min(best_win$time_s),
    window_end_s = max(best_win$time_s),
    mean_vo2_ml = mean_vo2,
    mean_vco2_ml = mean_vco2,
    mean_rer = mean_rer,
    cv_vo2_pct = cv_vo2,
    cv_vco2_pct = cv_vco2,
    steady_state_met = is.finite(cv_vo2) && is.finite(cv_vco2) &&
      cv_vo2 <= cv_threshold && cv_vco2 <= cv_threshold,
    equation = equation,
    n_breaths = nrow(best_win)
  )
}


#' Analyze Excess Post-Exercise Oxygen Consumption (EPOC)
#'
#' @description
#' Integrates post-exercise recovery oxygen uptake above resting baseline using
#' the trapezoidal rule, partitioned into fast (`<= 180` s) and slow (`> 180` s)
#' recovery components, and estimates recovery half-time (`t_half_s`).
#'
#' @param x A [CpetData] object containing post-exercise recovery data.
#' @param recovery_start_s Optional start time of recovery in seconds; inferred
#'   from `phase == "recovery"` when `NULL`.
#' @param baseline_vo2 Optional resting baseline VO2 in mL/min; falls back to
#'   [compute_resting_values()] or `3.5 * weight_kg`.
#' @param duration_s Optional maximum recovery duration to integrate (seconds).
#'
#' @return A list with `epoc_ml`, `epoc_l`, `epoc_kcal`, `fast_epoc_l`,
#'   `slow_epoc_l`, `baseline_vo2_ml`, `recovery_duration_s`, and `t_half_s`.
#'
#' @export
analyze_epoc <- function(
  x,
  recovery_start_s = NULL,
  baseline_vo2 = NULL,
  duration_s = NULL
) {
  if (!S7::S7_inherits(x, CpetData)) {
    cli::cli_abort("{.arg x} must be a {.cls CpetData} object.")
  }

  breaths <- x@breaths
  if (is.null(baseline_vo2)) {
    rest_res <- tryCatch(compute_resting_values(x), error = function(e) NULL)
    if (!is.null(rest_res) && is.finite(rest_res$vo2_rest)) {
      baseline_vo2 <- rest_res$vo2_rest
    } else if ("phase" %in% names(breaths) && any(!is.na(breaths$phase) & breaths$phase == "rest")) {
      baseline_vo2 <- mean(breaths$vo2_ml[!is.na(breaths$phase) & breaths$phase == "rest"], na.rm = TRUE)
    } else {
      baseline_vo2 <- 3.5 * x@participant@weight_kg
    }
  }

  rec <- if (!is.null(recovery_start_s)) {
    breaths[breaths$time_s >= recovery_start_s, , drop = FALSE]
  } else if ("phase" %in% names(breaths) && any(!is.na(breaths$phase) & breaths$phase == "recovery")) {
    breaths[!is.na(breaths$phase) & breaths$phase == "recovery", , drop = FALSE]
  } else {
    breaths
  }

  rec <- rec[is.finite(rec$time_s) & is.finite(rec$vo2_ml), , drop = FALSE]
  rec <- rec[order(rec$time_s), , drop = FALSE]
  if (nrow(rec) < 3L) {
    cli::cli_abort("Insufficient recovery breaths ({nrow(rec)}) for EPOC analysis.")
  }

  t_rel <- rec$time_s - min(rec$time_s)
  if (!is.null(duration_s) && is.finite(duration_s)) {
    keep <- t_rel <= duration_s
    rec <- rec[keep, , drop = FALSE]
    t_rel <- t_rel[keep]
  }

  excess <- pmax(0, rec$vo2_ml - baseline_vo2)
  trapz_ml <- function(t_sec, y_ml_min) {
    if (length(t_sec) < 2L) return(0)
    sum(0.5 * (y_ml_min[-1L] + y_ml_min[-length(y_ml_min)]) * diff(t_sec) / 60)
  }

  epoc_ml <- trapz_ml(t_rel, excess)
  fast_mask <- t_rel <= 180
  fast_epoc_ml <- if (sum(fast_mask) >= 2L) trapz_ml(t_rel[fast_mask], excess[fast_mask]) else epoc_ml
  slow_epoc_ml <- max(0, epoc_ml - fast_epoc_ml)

  # Half-time: first point falling below 50 percent of initial recovery excess
  init_excess <- mean(utils::head(excess, min(3L, length(excess))), na.rm = TRUE)
  half_idx <- which(excess <= 0.5 * init_excess)
  t_half_s <- if (length(half_idx) > 0L) t_rel[half_idx[1L]] else NA_real_

  epoc_l <- epoc_ml / 1000
  list(
    epoc_ml = epoc_ml,
    epoc_l = epoc_l,
    epoc_kcal = epoc_l * 5.0,
    fast_epoc_l = fast_epoc_ml / 1000,
    slow_epoc_l = slow_epoc_ml / 1000,
    baseline_vo2_ml = baseline_vo2,
    recovery_duration_s = max(t_rel),
    t_half_s = t_half_s
  )
}


#' Calculate Maximal Accumulated Oxygen Deficit (MAOD)
#'
#' @description
#' Estimates anaerobic capacity during a supramaximal constant-load bout by
#' comparing the extrapolated oxygen demand (from a submaximal VO2-power
#' linear relationship) against accumulated measured oxygen uptake.
#'
#' @param supramax_data A [CpetData] object from the supramaximal bout.
#' @param submax_slope Submaximal VO2-power slope in mL/min/W (optional when
#'   `submax_analysis` is provided).
#' @param submax_intercept Submaximal VO2-power y-intercept in mL/min (optional
#'   when `submax_analysis` is provided).
#' @param work_rate Constant supramaximal power output in watts; inferred from
#'   median exercise `power_w` when `NULL`.
#' @param submax_analysis Optional [CpetAnalysis] whose `@vo2_power_slope` slot
#'   supplies `submax_slope` and `submax_intercept`.
#' @param exercise_start_s Optional start time in seconds.
#' @param exercise_end_s Optional end time in seconds.
#'
#' @return A list with `maod_ml`, `maod_l`, `maod_ml_kg`, `o2_demand_ml`,
#'   `o2_uptake_ml`, `o2_demand_ml_min`, `anaerobic_pct`, `work_rate`, and
#'   `duration_s`.
#'
#' @export
calculate_maod <- function(
  supramax_data,
  submax_slope = NULL,
  submax_intercept = NULL,
  work_rate = NULL,
  submax_analysis = NULL,
  exercise_start_s = NULL,
  exercise_end_s = NULL
) {
  if (!S7::S7_inherits(supramax_data, CpetData)) {
    cli::cli_abort("{.arg supramax_data} must be a {.cls CpetData} object.")
  }

  if (!is.null(submax_analysis)) {
    if (!S7::S7_inherits(submax_analysis, CpetAnalysis) ||
        is.null(submax_analysis@vo2_power_slope)) {
      cli::cli_abort("{.arg submax_analysis} must be a {.cls CpetAnalysis} with {.field vo2_power_slope}.")
    }
    submax_slope <- submax_slope %||% submax_analysis@vo2_power_slope$slope
    submax_intercept <- submax_intercept %||% submax_analysis@vo2_power_slope$intercept
  }

  if (is.null(submax_slope) || !is.finite(submax_slope) ||
      is.null(submax_intercept) || !is.finite(submax_intercept)) {
    cli::cli_abort("Both {.arg submax_slope} and {.arg submax_intercept} (or {.arg submax_analysis}) are required.")
  }

  ex <- if (!is.null(exercise_start_s) || !is.null(exercise_end_s)) {
    df <- supramax_data@breaths
    s_t <- exercise_start_s %||% -Inf
    e_t <- exercise_end_s %||% Inf
    df[df$time_s >= s_t & df$time_s <= e_t, , drop = FALSE]
  } else {
    filter_exercise_data(supramax_data@breaths)
  }

  ex <- ex[is.finite(ex$time_s) & is.finite(ex$vo2_ml), , drop = FALSE]
  ex <- ex[order(ex$time_s), , drop = FALSE]
  if (nrow(ex) < 3L) {
    cli::cli_abort("Insufficient exercise breaths ({nrow(ex)}) for MAOD calculation.")
  }

  if (is.null(work_rate)) {
    if ("power_w" %in% names(ex) && any(is.finite(ex$power_w) & ex$power_w > 0)) {
      work_rate <- stats::median(ex$power_w[is.finite(ex$power_w) & ex$power_w > 0])
    } else {
      cli::cli_abort("{.arg work_rate} could not be inferred from {.arg supramax_data}.")
    }
  }

  dur_s <- max(ex$time_s) - min(ex$time_s)
  if (!is.finite(dur_s) || dur_s <= 0) {
    cli::cli_abort("Exercise bout duration must be positive.")
  }

  o2_demand_rate <- submax_slope * work_rate + submax_intercept
  o2_demand_ml <- o2_demand_rate * (dur_s / 60)
  o2_uptake_ml <- sum(0.5 * (ex$vo2_ml[-1L] + ex$vo2_ml[-nrow(ex)]) * diff(ex$time_s) / 60)
  maod_ml <- o2_demand_ml - o2_uptake_ml
  wt <- supramax_data@participant@weight_kg

  list(
    maod_ml = maod_ml,
    maod_l = maod_ml / 1000,
    maod_ml_kg = maod_ml / wt,
    o2_demand_ml = o2_demand_ml,
    o2_uptake_ml = o2_uptake_ml,
    o2_demand_ml_min = o2_demand_rate,
    anaerobic_pct = if (o2_demand_ml > 0) 100 * maod_ml / o2_demand_ml else NA_real_,
    work_rate = work_rate,
    duration_s = dur_s
  )
}
