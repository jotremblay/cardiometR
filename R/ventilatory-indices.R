# Clinical and Ventilatory Indices (OUES, VE/VCO2 slope, Breathing Reserve, HRR1)

#' @name compute_ventilatory_indices
#' @rdname compute_ventilatory_indices
#' @export
#' @usage NULL
method(compute_ventilatory_indices, CpetData) <- function(
  x,
  thresholds = NULL,
  mvv = NULL,
  fev1 = NULL,
  fev1_multiplier = 35,
  averaging_s = 30,
  ...
) {
  breaths <- x@breaths
  ex <- filter_exercise_data(breaths)
  if (nrow(ex) < 5L) {
    return(VentilatoryIndices(n_points = as.integer(nrow(ex))))
  }

  # 1. Oxygen Uptake Efficiency Slope (OUES): VO2 = a * log10(VE) + b
  oues_df <- ex |>
    dplyr::filter(
      is.finite(.data$vo2_ml), is.finite(.data$ve_l),
      .data$vo2_ml > 0, .data$ve_l > 0
    )

  oues <- NULL
  oues_r2 <- NULL
  oues_90 <- NULL
  oues_90_r2 <- NULL

  if (nrow(oues_df) >= 5L) {
    fit_100 <- stats::lm(vo2_ml ~ log10(ve_l), data = oues_df)
    oues <- unname(stats::coef(fit_100)[2L])
    oues_r2 <- summary(fit_100)$r.squared

    t_min <- min(oues_df$time_s, na.rm = TRUE)
    t_max <- max(oues_df$time_s, na.rm = TRUE)
    t_90 <- t_min + 0.90 * (t_max - t_min)
    df_90 <- oues_df |> dplyr::filter(.data$time_s <= t_90)
    if (nrow(df_90) >= 5L) {
      fit_90 <- stats::lm(vo2_ml ~ log10(ve_l), data = df_90)
      oues_90 <- unname(stats::coef(fit_90)[2L])
      oues_90_r2 <- summary(fit_90)$r.squared
    }
  }

  # 2. VE/VCO2 slope (whole test and pre-VT2) & nadir
  ve_df <- ex |>
    dplyr::filter(
      is.finite(.data$ve_l), is.finite(.data$vco2_ml),
      .data$ve_l > 0, .data$vco2_ml > 0
    ) |>
    dplyr::mutate(vco2_l = .data$vco2_ml / 1000)

  ve_vco2_slope <- NULL
  ve_vco2_intercept <- NULL
  ve_vco2_slope_vt2 <- NULL
  ve_vco2_nadir <- NULL
  ve_vco2_at_vt1 <- NULL

  if (nrow(ve_df) >= 5L) {
    fit_ve <- stats::lm(ve_l ~ vco2_l, data = ve_df)
    ve_vco2_slope <- unname(stats::coef(fit_ve)[2L])
    ve_vco2_intercept <- unname(stats::coef(fit_ve)[1L])

    vt2_vo2 <- if (!is.null(thresholds) && S7::S7_inherits(thresholds, Thresholds)) {
      thresholds@vt2_vo2
    } else NULL
    if (!is.null(vt2_vo2) && is.finite(vt2_vo2)) {
      df_vt2 <- ve_df |> dplyr::filter(.data$vo2_ml <= vt2_vo2)
      if (nrow(df_vt2) >= 5L) {
        fit_vt2 <- stats::lm(ve_l ~ vco2_l, data = df_vt2)
        ve_vco2_slope_vt2 <- unname(stats::coef(fit_vt2)[2L])
      }
    }

    # 30-s rolling VE/VCO2 nadir
    eq_co2 <- ve_df$ve_l * 1000 / ve_df$vco2_ml
    dt <- mean(diff(ve_df$time_s), na.rm = TRUE)
    if (!is.finite(dt) || dt <= 0) dt <- 2
    k <- min(nrow(ve_df), max(3L, as.integer(round(averaging_s / dt))))
    eq_smooth <- zoo::rollmean(eq_co2, k = k, fill = NA, align = "center")
    if (any(is.finite(eq_smooth))) {
      ve_vco2_nadir <- min(eq_smooth, na.rm = TRUE)
    } else {
      ve_vco2_nadir <- min(eq_co2, na.rm = TRUE)
    }

    vt1_vo2 <- if (!is.null(thresholds) && S7::S7_inherits(thresholds, Thresholds)) {
      thresholds@vt1_vo2
    } else NULL
    if (!is.null(vt1_vo2) && is.finite(vt1_vo2) && any(is.finite(ve_df$vo2_ml))) {
      idx_vt1 <- which.min(abs(ve_df$vo2_ml - vt1_vo2))
      val <- if (is.finite(eq_smooth[idx_vt1])) eq_smooth[idx_vt1] else eq_co2[idx_vt1]
      if (is.finite(val)) ve_vco2_at_vt1 <- val
    }
  }

  # Sun et al. (2002) predicted VE/VCO2 slope & ULN
  age <- tryCatch(as.numeric(x@participant@age), error = function(e) NA_real_)
  sex <- tryCatch(as.character(x@participant@sex), error = function(e) "M")
  ve_vco2_predicted <- NULL
  ve_vco2_uln <- NULL
  if (length(age) == 1L && is.finite(age)) {
    ve_vco2_predicted <- if (identical(sex, "F")) 22.2 + 0.12 * age else 21.0 + 0.12 * age
    ve_vco2_uln <- ve_vco2_predicted + 1.645 * 2.8
  }

  # 3. Breathing Reserve (MVV - VEpeak)
  mvv_val <- mvv %||% if (!is.null(fev1) && is.finite(fev1) && fev1 > 0) {
    fev1 * fev1_multiplier
  } else NULL
  breathing_reserve_pct <- NULL
  breathing_reserve_l <- NULL

  if (!is.null(mvv_val) && is.finite(mvv_val) && mvv_val > 0 && nrow(ex) >= 3L) {
    dt_ex <- mean(diff(ex$time_s), na.rm = TRUE)
    if (!is.finite(dt_ex) || dt_ex <= 0) dt_ex <- 2
    k_ve <- min(nrow(ex), max(3L, as.integer(round(averaging_s / dt_ex))))
    ve_smooth <- zoo::rollmean(ex$ve_l, k = k_ve, fill = NA, align = "center")
    ve_peak_val <- if (any(is.finite(ve_smooth))) {
      max(ve_smooth, na.rm = TRUE)
    } else {
      max(ex$ve_l, na.rm = TRUE)
    }
    breathing_reserve_l <- mvv_val - ve_peak_val
    breathing_reserve_pct <- (1 - ve_peak_val / mvv_val) * 100
  } else {
    mvv_val <- NULL
  }

  # 4. 1-minute Heart Rate Recovery (HRR1)
  hrr1_bpm <- NULL
  if ("hr_bpm" %in% names(breaths) && "phase" %in% names(breaths) &&
      any(is.finite(breaths$hr_bpm))) {
    rec_rows <- breaths[!is.na(breaths$phase) & breaths$phase == "recovery" &
                          is.finite(breaths$hr_bpm), , drop = FALSE]
    ex_hr <- ex[is.finite(ex$hr_bpm), , drop = FALSE]
    if (nrow(rec_rows) >= 3L && nrow(ex_hr) >= 3L) {
      t_rec_start <- min(rec_rows$time_s, na.rm = TRUE)
      rec_span <- max(rec_rows$time_s, na.rm = TRUE) - t_rec_start
      if (is.finite(rec_span) && rec_span >= 50) {
        t_ex_end <- max(ex_hr$time_s, na.rm = TRUE)
        end_win <- ex_hr[ex_hr$time_s >= t_ex_end - 10, , drop = FALSE]
        hr_end <- max(mean(end_win$hr_bpm, na.rm = TRUE), max(end_win$hr_bpm, na.rm = TRUE))

        target_t <- t_rec_start + 60
        win_60 <- rec_rows[abs(rec_rows$time_s - target_t) <= 5, , drop = FALSE]
        hr_60 <- if (nrow(win_60) > 0L) {
          mean(win_60$hr_bpm, na.rm = TRUE)
        } else {
          nearest <- which.min(abs(rec_rows$time_s - target_t))
          if (abs(rec_rows$time_s[nearest] - target_t) <= 10) rec_rows$hr_bpm[nearest] else NA_real_
        }
        if (is.finite(hr_end) && is.finite(hr_60)) {
          hrr1_bpm <- hr_end - hr_60
        }
      }
    }
  }

  # 5. Peak breathing frequency
  peak_bf <- NULL
  if ("bf" %in% names(ex) && any(is.finite(ex$bf))) {
    dt_ex <- mean(diff(ex$time_s), na.rm = TRUE)
    if (!is.finite(dt_ex) || dt_ex <= 0) dt_ex <- 2
    k_bf <- min(nrow(ex), max(3L, as.integer(round(averaging_s / dt_ex))))
    bf_smooth <- zoo::rollmean(ex$bf, k = k_bf, fill = NA, align = "center")
    peak_bf <- if (any(is.finite(bf_smooth))) {
      max(bf_smooth, na.rm = TRUE)
    } else {
      max(ex$bf, na.rm = TRUE)
    }
  }

  VentilatoryIndices(
    oues = oues,
    oues_90 = oues_90,
    oues_r2 = oues_r2,
    oues_90_r2 = oues_90_r2,
    ve_vco2_slope = ve_vco2_slope,
    ve_vco2_slope_vt2 = ve_vco2_slope_vt2,
    ve_vco2_intercept = ve_vco2_intercept,
    ve_vco2_nadir = ve_vco2_nadir,
    ve_vco2_at_vt1 = ve_vco2_at_vt1,
    ve_vco2_predicted = ve_vco2_predicted,
    ve_vco2_uln = ve_vco2_uln,
    mvv_l_min = mvv_val,
    breathing_reserve_pct = breathing_reserve_pct,
    breathing_reserve_l = breathing_reserve_l,
    hrr1_bpm = hrr1_bpm,
    peak_bf = peak_bf,
    n_points = as.integer(nrow(ex))
  )
}


#' @name compute_ventilatory_indices
#' @rdname compute_ventilatory_indices
#' @export
#' @usage NULL
method(compute_ventilatory_indices, CpetAnalysis) <- function(
  x,
  thresholds = NULL,
  mvv = NULL,
  fev1 = NULL,
  fev1_multiplier = 35,
  averaging_s = 30,
  ...
) {
  compute_ventilatory_indices(
    x@data,
    thresholds = thresholds %||% x@thresholds,
    mvv = mvv,
    fev1 = fev1,
    fev1_multiplier = fev1_multiplier,
    averaging_s = averaging_s,
    ...
  )
}
