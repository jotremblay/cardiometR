# VO2 Kinetics Modeling, Multi-Transition Ensemble Averaging, and Diagnostics

#' Estimate Number of Transitions Required for VO2 Kinetics Precision
#'
#' @description
#' Implements the Lamarra et al. (1987) signal-to-noise sample size relation
#' to estimate how many identical square-wave transitions must be
#' ensemble-averaged to achieve a target confidence interval width for the
#' primary time constant (`tau`).
#'
#' @param ci_width Target confidence interval width for `tau` in seconds
#'   (default 5).
#' @param noise_sd Breath-by-breath VO2 noise SD in mL/min (default 100).
#' @param amplitude Primary VO2 response amplitude in mL/min (default 1000).
#' @param tau Expected primary time constant in seconds (default 30; used for
#'   metadata/validation).
#' @param level Confidence level (default 0.95).
#'
#' @return Integer number of transitions required (`>= 1L`).
#'
#' @references
#' Lamarra N, Whipp BJ, Ward SA, Wasserman K. Effect of interbreath
#' fluctuations on characterizing exercise gas exchange kinetics. J Appl
#' Physiol. 1987;62(5):2003-2012.
#'
#' @examples
#' transitions_needed(ci_width = 4, noise_sd = 150, amplitude = 800)
#'
#' @export
transitions_needed <- function(
  ci_width = 5,
  noise_sd = 100,
  amplitude = 1000,
  tau = 30,
  level = 0.95
) {
  if (!is.numeric(ci_width) || ci_width <= 0) {
    cli::cli_abort("{.arg ci_width} must be positive.")
  }
  if (!is.numeric(noise_sd) || noise_sd < 0) {
    cli::cli_abort("{.arg noise_sd} must be non-negative.")
  }
  if (!is.numeric(amplitude) || amplitude <= 0) {
    cli::cli_abort("{.arg amplitude} must be positive.")
  }
  if (!is.numeric(level) || level <= 0 || level >= 1) {
    cli::cli_abort("{.arg level} must be strictly between 0 and 1.")
  }

  z <- stats::qnorm(1 - (1 - level) / 2)
  half_ci <- ci_width / 2
  # K ~ 4.5 s^(-1/2) scaled for standard 2-s breath sampling over ~4 min
  n <- ceiling((z * 4.5 * noise_sd / (amplitude * half_ci))^2)
  as.integer(max(1L, n))
}


#' @name analyze_kinetics
#' @rdname analyze_kinetics
#' @export
#' @usage NULL
method(analyze_kinetics, CpetData) <- function(
  x,
  onset_s = NULL,
  domain = c("moderate", "heavy", "severe"),
  transient = c("on", "off"),
  model = c("mono", "bi", "tri"),
  baseline_length_s = 120,
  phase1_length_s = 20,
  fit_window_s = NULL,
  bin_s = 5,
  clean = TRUE,
  sd_threshold = 3,
  delta_work_rate = NULL,
  ...
) {
  analyze_kinetics(
    list(x),
    onset_s = onset_s,
    domain = domain,
    transient = transient,
    model = model,
    baseline_length_s = baseline_length_s,
    phase1_length_s = phase1_length_s,
    fit_window_s = fit_window_s,
    bin_s = bin_s,
    clean = clean,
    sd_threshold = sd_threshold,
    delta_work_rate = delta_work_rate,
    ...
  )
}


#' @name analyze_kinetics
#' @rdname analyze_kinetics
#' @export
#' @usage NULL
method(analyze_kinetics, S7::class_list) <- function(
  x,
  onset_s = NULL,
  domain = c("moderate", "heavy", "severe"),
  transient = c("on", "off"),
  model = c("mono", "bi", "tri"),
  baseline_length_s = 120,
  phase1_length_s = 20,
  fit_window_s = NULL,
  bin_s = 5,
  clean = TRUE,
  sd_threshold = 3,
  delta_work_rate = NULL,
  ...
) {
  domain <- match.arg(domain)
  transient <- match.arg(transient)
  model <- match.arg(model)

  if (length(x) == 0L || !all(vapply(x, function(el) S7::S7_inherits(el, CpetData), logical(1)))) {
    cli::cli_abort("{.arg x} must be a {.cls CpetData} object or a non-empty list of {.cls CpetData} objects.")
  }

  n_tr <- length(x)
  onsets <- if (is.null(onset_s)) {
    vapply(x, function(tr_obj) detect_kinetics_onset(tr_obj@breaths, transient = transient), numeric(1))
  } else if (length(onset_s) == 1L) {
    rep(as.numeric(onset_s), n_tr)
  } else if (length(onset_s) == n_tr) {
    as.numeric(onset_s)
  } else {
    cli::cli_abort("{.arg onset_s} must be NULL, length 1, or match {.code length(x)}.")
  }

  aligned_transitions <- lapply(seq_len(n_tr), function(i) {
    tr_obj <- x[[i]]
    if (isTRUE(clean)) {
      tr_obj <- tryCatch(
        clean_breaths(
          tr_obj,
          method = "model",
          sd_threshold = sd_threshold,
          keep_early_s = phase1_length_s,
          onset_s = onsets[[i]],
          remove = TRUE
        ),
        error = function(e) tr_obj
      )
    }
    df <- tr_obj@breaths
    df$t_rel <- df$time_s - onsets[[i]]
    df$transition_id <- i
    df <- df[is.finite(df$t_rel) & is.finite(df$vo2_ml), , drop = FALSE]
    if (!is.null(fit_window_s) && is.finite(fit_window_s)) {
      df <- df[df$t_rel <= fit_window_s, , drop = FALSE]
    }
    df[df$t_rel >= -baseline_length_s, , drop = FALSE]
  })

  pooled_breaths <- dplyr::bind_rows(aligned_transitions) |>
    dplyr::arrange(.data$t_rel)

  base_rows <- pooled_breaths[pooled_breaths$t_rel >= -baseline_length_s & pooled_breaths$t_rel < 0, , drop = FALSE]
  baseline_vo2 <- if (nrow(base_rows) >= 3L) {
    mean(base_rows$vo2_ml, na.rm = TRUE)
  } else {
    early_rows <- pooled_breaths[pooled_breaths$t_rel >= 0, , drop = FALSE]
    if (identical(transient, "on")) {
      stats::median(utils::head(early_rows$vo2_ml, 5L), na.rm = TRUE)
    } else {
      stats::median(utils::tail(early_rows$vo2_ml, 5L), na.rm = TRUE)
    }
  }

  fit_start <- if (identical(model, "tri")) 0 else phase1_length_s
  fit_df <- pooled_breaths[pooled_breaths$t_rel >= fit_start, , drop = FALSE]
  if (nrow(fit_df) < 8L) {
    cli::cli_abort("Insufficient post-onset breaths ({nrow(fit_df)}) for VO2 kinetics modeling.")
  }

  sign_dir <- if (identical(transient, "on")) 1 else -1
  fit_res <- fit_vo2_kinetics_model(
    t = fit_df$t_rel,
    vo2 = fit_df$vo2_ml,
    baseline_vo2 = baseline_vo2,
    model = model,
    sign_dir = sign_dir,
    phase1_length_s = phase1_length_s
  )

  # Build ensemble-binned curve (1-s interpolation averaged across transitions -> bin_s)
  binned_df <- build_ensemble_bins(aligned_transitions, bin_s = bin_s, baseline_length_s = baseline_length_s)
  binned_df$fitted <- eval_kinetics_curve(
    t = binned_df$time_s,
    baseline_vo2 = baseline_vo2,
    params = fit_res$estimates,
    model = model,
    sign_dir = sign_dir
  )
  binned_df$residual <- binned_df$vo2_ml - binned_df$fitted
  binned_df$source <- "binned"

  breath_fitted <- eval_kinetics_curve(
    t = pooled_breaths$t_rel,
    baseline_vo2 = baseline_vo2,
    params = fit_res$estimates,
    model = model,
    sign_dir = sign_dir
  )
  breath_tbl <- tibble::tibble(
    time_s = pooled_breaths$t_rel,
    vo2_ml = pooled_breaths$vo2_ml,
    fitted = breath_fitted,
    residual = pooled_breaths$vo2_ml - breath_fitted,
    source = "breath",
    transition_id = pooled_breaths$transition_id
  )
  binned_tbl <- binned_df |>
    dplyr::mutate(transition_id = NA_integer_) |>
    dplyr::select("time_s", "vo2_ml", "fitted", "residual", "source", "transition_id")
  fitted_data <- dplyr::bind_rows(breath_tbl, binned_tbl)

  est <- fit_res$estimates
  mrt <- est[["td"]] + est[["tau"]]
  time_to_ss <- est[["td"]] + 4 * est[["tau"]]
  o2_deficit <- est[["amplitude"]] * mrt / 60
  gain <- if (!is.null(delta_work_rate) && is.finite(delta_work_rate) && delta_work_rate > 0) {
    est[["amplitude"]] / delta_work_rate
  } else {
    NULL
  }
  slow_component <- if (model %in% c("bi", "tri") && is.finite(est[["amplitude_slow"]] %||% NA_real_)) {
    t_end <- max(fit_df$t_rel, na.rm = TRUE)
    est[["amplitude_slow"]] * (1 - exp(-pmax(0, t_end - est[["td_slow"]]) / est[["tau_slow"]]))
  } else {
    NULL
  }

  # Fit quality metrics on fitting-window breaths
  obs_fit <- fit_df$vo2_ml
  pred_fit <- eval_kinetics_curve(fit_df$t_rel, baseline_vo2, est, model, sign_dir)
  res_fit <- obs_fit - pred_fit
  ss_res <- sum(res_fit^2, na.rm = TRUE)
  ss_tot <- sum((obs_fit - mean(obs_fit, na.rm = TRUE))^2, na.rm = TRUE)
  r_squared <- if (ss_tot > 0) 1 - ss_res / ss_tot else NA_real_
  rmse <- sqrt(mean(res_fit^2, na.rm = TRUE))

  # Optional nested F-test when model == "bi"
  f_test <- NULL
  if (identical(model, "bi")) {
    mono_fit <- tryCatch(
      fit_vo2_kinetics_model(fit_df$t_rel, fit_df$vo2_ml, baseline_vo2, "mono", sign_dir, phase1_length_s),
      error = function(e) NULL
    )
    if (!is.null(mono_fit)) {
      pred_mono <- eval_kinetics_curve(fit_df$t_rel, baseline_vo2, mono_fit$estimates, "mono", sign_dir)
      rss_mono <- sum((obs_fit - pred_mono)^2, na.rm = TRUE)
      rss_bi <- ss_res
      df_mono <- length(obs_fit) - 3L
      df_bi <- length(obs_fit) - 6L
      if (df_bi > 0L && df_mono > df_bi && rss_bi > 0) {
        f_stat <- ((rss_mono - rss_bi) / (df_mono - df_bi)) / (rss_bi / df_bi)
        p_val <- if (is.finite(f_stat) && f_stat >= 0) {
          stats::pf(f_stat, df_mono - df_bi, df_bi, lower.tail = FALSE)
        } else {
          1
        }
        f_test <- list(
          f_statistic = f_stat,
          df1 = df_mono - df_bi,
          df2 = df_bi,
          p_value = p_val,
          prefer_bi = is.finite(p_val) && p_val < 0.05
        )
      }
    }
  }

  # Per-transition summary (leave-one-out tau)
  transition_summary <- if (n_tr >= 2L) {
    compute_transition_summary(
      aligned_transitions = aligned_transitions,
      baseline_length_s = baseline_length_s,
      phase1_length_s = phase1_length_s,
      model = model,
      sign_dir = sign_dir,
      full_tau = est[["tau"]]
    )
  } else {
    NULL
  }

  res_obj <- KineticsResult(
    model = model,
    domain = domain,
    transient = transient,
    baseline_vo2 = baseline_vo2,
    amplitude = est[["amplitude"]],
    td = est[["td"]],
    tau = est[["tau"]],
    amplitude_slow = if (model %in% c("bi", "tri")) unname(est[["amplitude_slow"]]) else NULL,
    td_slow = if (model %in% c("bi", "tri")) unname(est[["td_slow"]]) else NULL,
    tau_slow = if (model %in% c("bi", "tri")) unname(est[["tau_slow"]]) else NULL,
    mrt = mrt,
    time_to_steady_state = time_to_ss,
    o2_deficit = o2_deficit,
    gain = gain,
    slow_component = slow_component,
    r_squared = r_squared,
    rmse = rmse,
    parameters = fit_res$table,
    fitted_data = fitted_data,
    n_transitions = as.integer(n_tr),
    phase1_length_s = phase1_length_s,
    diagnostics = NULL
  )

  diag <- assess_kinetics_quality(
    res_obj,
    baseline_duration_s = if (nrow(base_rows) > 1L) max(base_rows$t_rel) - min(base_rows$t_rel) else 0,
    f_test = f_test,
    transition_summary = transition_summary
  )
  res_obj@diagnostics <- diag
  res_obj
}


#' Assess VO2 Kinetics Fit Quality and Diagnostics
#'
#' @description
#' Runs 8 quality-control checks on a [KineticsResult] object covering baseline
#' duration, cardiodynamic phase I handling, coefficient of determination,
#' `tau` confidence interval width, residual randomness (runs test), residual
#' normality (Shapiro-Wilk), physiological bounds, and model parsimony.
#'
#' @param result A [KineticsResult] S7 object.
#' @param baseline_duration_s Observed pre-transition baseline duration in
#'   seconds; inferred from `result@fitted_data` when `NULL`.
#' @param f_test Optional nested F-test list from `analyze_kinetics()`.
#' @param transition_summary Optional per-transition summary data frame.
#'
#' @return A [KineticsDiagnostics] S7 object.
#'
#' @export
assess_kinetics_quality <- function(
  result,
  baseline_duration_s = NULL,
  f_test = NULL,
  transition_summary = NULL
) {
  if (!S7::S7_inherits(result, KineticsResult)) {
    cli::cli_abort("{.arg result} must be a {.cls KineticsResult} object.")
  }

  fd <- result@fitted_data
  breath_fit <- fd[fd$source == "breath" & fd$time_s >= if (result@model == "tri") 0 else result@phase1_length_s, , drop = FALSE]
  res_vec <- breath_fit$residual[is.finite(breath_fit$residual)]
  res_sd <- if (length(res_vec) >= 2L) stats::sd(res_vec) else NA_real_

  if (is.null(baseline_duration_s)) {
    base_rows <- fd[fd$source == "breath" & fd$time_s < 0, , drop = FALSE]
    baseline_duration_s <- if (nrow(base_rows) >= 2L) {
      max(base_rows$time_s) - min(base_rows$time_s)
    } else 0
  }

  # 1. Baseline duration
  c1_status <- if (baseline_duration_s >= 60) "pass" else if (baseline_duration_s >= 30) "warn" else "fail"
  # 2. Phase I handling
  c2_status <- if (result@phase1_length_s >= 15 || identical(result@model, "tri")) "pass" else "warn"
  # 3. R-squared
  r2 <- result@r_squared %||% NA_real_
  c3_status <- if (!is.finite(r2)) "fail" else if (r2 >= 0.85) "pass" else if (r2 >= 0.70) "warn" else "fail"
  # 4. Tau CI width
  tau_row <- result@parameters[result@parameters$parameter == "tau", , drop = FALSE]
  tau_ci_w <- if (nrow(tau_row) == 1L && is.finite(tau_row$ci_high) && is.finite(tau_row$ci_low)) {
    tau_row$ci_high - tau_row$ci_low
  } else NA_real_
  c4_status <- if (!is.finite(tau_ci_w)) "warn" else if (tau_ci_w <= 10) "pass" else if (tau_ci_w <= 20) "warn" else "fail"
  # 5. Runs test for residual randomness
  runs_p <- wald_wolfowitz_runs_p(res_vec)
  c5_status <- if (!is.finite(runs_p)) "warn" else if (runs_p >= 0.05) "pass" else "warn"
  # 6. Shapiro-Wilk normality on up to 5000 residuals
  shapiro_p <- if (length(res_vec) >= 3L) {
    sample_res <- if (length(res_vec) > 5000L) res_vec[seq(1L, length(res_vec), length.out = 5000L)] else res_vec
    tryCatch(stats::shapiro.test(sample_res)$p.value, error = function(e) NA_real_)
  } else NA_real_
  c6_status <- if (!is.finite(shapiro_p)) "warn" else if (shapiro_p >= 0.05) "pass" else "warn"
  # 7. Physiological bounds
  bounds_ok <- is.finite(result@tau) && result@tau >= 5 && result@tau <= 120 &&
    is.finite(result@td) && result@td >= 0 && result@td <= 40
  c7_status <- if (bounds_ok) "pass" else "warn"
  # 8. Model parsimony
  c8_status <- if (identical(result@model, "bi") && !is.null(f_test)) {
    if (isTRUE(f_test$prefer_bi)) "pass" else "warn"
  } else {
    "pass"
  }

  checks <- tibble::tibble(
    check = c(
      "baseline_duration",
      "phase1_handling",
      "r_squared",
      "tau_ci_width",
      "residuals_randomness",
      "residuals_normality",
      "physiological_bounds",
      "model_parsimony"
    ),
    status = c(c1_status, c2_status, c3_status, c4_status, c5_status, c6_status, c7_status, c8_status),
    value = c(
      baseline_duration_s,
      result@phase1_length_s,
      r2,
      tau_ci_w,
      runs_p,
      shapiro_p,
      result@tau,
      if (!is.null(f_test)) f_test$p_value else NA_real_
    ),
    threshold = c(
      ">= 60 s",
      ">= 15 s or tri",
      ">= 0.85",
      "<= 10 s",
      "p >= 0.05",
      "p >= 0.05",
      "tau in [5, 120] s",
      if (identical(result@model, "bi")) "F-test p < 0.05" else "mono/tri"
    ),
    detail = c(
      sprintf("Baseline = %.0f s", baseline_duration_s),
      sprintf("Phase I = %.0f s (%s)", result@phase1_length_s, result@model),
      sprintf("R2 = %.3f", r2),
      if (is.finite(tau_ci_w)) sprintf("Tau 95%% CI width = %.1f s", tau_ci_w) else "Tau CI unavailable",
      if (is.finite(runs_p)) sprintf("Runs test p = %.3f", runs_p) else "Insufficient residuals",
      if (is.finite(shapiro_p)) sprintf("Shapiro-Wilk p = %.3f", shapiro_p) else "Insufficient residuals",
      sprintf("Tau = %.1f s, TD = %.1f s", result@tau, result@td),
      if (identical(result@model, "bi") && !is.null(f_test)) {
        sprintf("F(%d, %d) = %.2f, p = %.4f", f_test$df1, f_test$df2, f_test$f_statistic, f_test$p_value)
      } else {
        "Single primary component"
      }
    )
  )

  overall <- if (any(checks$status == "fail")) {
    "fail"
  } else if (any(checks$status == "warn")) {
    "warn"
  } else {
    "pass"
  }

  KineticsDiagnostics(
    checks = checks,
    residuals_sd = res_sd,
    runs_test_p = runs_p,
    shapiro_p = shapiro_p,
    f_test = f_test,
    transition_summary = transition_summary,
    overall_status = overall
  )
}


# Internal kinetics helpers --------------------------------------------------

detect_kinetics_onset <- function(breaths, transient = "on") {
  if ("phase" %in% names(breaths)) {
    target <- if (identical(transient, "on")) "exercise" else "recovery"
    idx <- which(!is.na(breaths$phase) & breaths$phase == target)
    if (length(idx) > 0L) {
      return(breaths$time_s[idx[1L]])
    }
  }
  infer_transition_onset(breaths)
}

eval_kinetics_curve <- function(t, baseline_vo2, params, model, sign_dir) {
  amp <- params[["amplitude"]]
  td <- params[["td"]]
  tau <- params[["tau"]]
  y <- baseline_vo2 + sign_dir * amp * (1 - exp(-pmax(0, t - td) / tau))
  if (model %in% c("bi", "tri")) {
    amp_s <- params[["amplitude_slow"]]
    td_s <- params[["td_slow"]]
    tau_s <- params[["tau_slow"]]
    y <- y + sign_dir * amp_s * (1 - exp(-pmax(0, t - td_s) / tau_s))
  }
  if (identical(model, "tri")) {
    amp1 <- params[["amplitude_phase1"]]
    tau1 <- params[["tau_phase1"]]
    y <- y + sign_dir * amp1 * (1 - exp(-pmax(0, t) / tau1))
  }
  y
}

fit_vo2_kinetics_model <- function(t, vo2, baseline_vo2, model, sign_dir, phase1_length_s) {
  tail_n <- max(3L, length(vo2) %/% 5L)
  end_val <- stats::median(utils::tail(vo2, tail_n), na.rm = TRUE)
  amp_guess <- max(50, abs(end_val - baseline_vo2))

  if (identical(model, "mono")) {
    starts <- expand.grid(
      amplitude = c(amp_guess * 0.8, amp_guess, amp_guess * 1.1),
      td = c(5, 15, 22),
      tau = c(20, 35, 60),
      KEEP.OUT.ATTRS = FALSE
    )
    lower <- c(amplitude = 10, td = 0, tau = 2)
    upper <- c(amplitude = 8000, td = 60, tau = 250)
    fn <- function(par) {
      baseline_vo2 + sign_dir * par[["amplitude"]] * (1 - exp(-pmax(0, t - par[["td"]]) / par[["tau"]]))
    }
    best_nls <- try_multistart_nls(
      formula = vo2 ~ baseline_vo2 + sign_dir * amplitude * (1 - exp(-pmax(0, t - td) / tau)),
      data = data.frame(t = t, vo2 = vo2, baseline_vo2 = baseline_vo2, sign_dir = sign_dir),
      starts = starts, lower = lower, upper = upper
    )
    return(extract_fit_result(best_nls, fn, starts, lower, upper, vo2, c("amplitude", "td", "tau")))
  }

  if (identical(model, "bi")) {
    t_max <- max(t, na.rm = TRUE)
    starts <- expand.grid(
      amplitude = amp_guess * c(0.65, 0.80),
      td = c(10, 18),
      tau = c(25, 40),
      amplitude_slow = amp_guess * c(0.20, 0.35),
      td_slow = c(min(t_max * 0.4, 90), min(t_max * 0.55, 150)),
      tau_slow = c(100, 180),
      KEEP.OUT.ATTRS = FALSE
    )
    lower <- c(amplitude = 10, td = 0, tau = 2, amplitude_slow = 0, td_slow = 30, tau_slow = 30)
    upper <- c(amplitude = 8000, td = 60, tau = 150, amplitude_slow = 5000, td_slow = max(120, t_max), tau_slow = 600)
    fn <- function(par) {
      baseline_vo2 +
        sign_dir * par[["amplitude"]] * (1 - exp(-pmax(0, t - par[["td"]]) / par[["tau"]])) +
        sign_dir * par[["amplitude_slow"]] * (1 - exp(-pmax(0, t - par[["td_slow"]]) / par[["tau_slow"]]))
    }
    best_nls <- try_multistart_nls(
      formula = vo2 ~ baseline_vo2 +
        sign_dir * amplitude * (1 - exp(-pmax(0, t - td) / tau)) +
        sign_dir * amplitude_slow * (1 - exp(-pmax(0, t - td_slow) / tau_slow)),
      data = data.frame(t = t, vo2 = vo2, baseline_vo2 = baseline_vo2, sign_dir = sign_dir),
      starts = starts, lower = lower, upper = upper
    )
    return(extract_fit_result(
      best_nls, fn, starts, lower, upper, vo2,
      c("amplitude", "td", "tau", "amplitude_slow", "td_slow", "tau_slow")
    ))
  }

  # model == "tri"
  t_max <- max(t, na.rm = TRUE)
  starts <- expand.grid(
    amplitude_phase1 = amp_guess * c(0.15, 0.25),
    tau_phase1 = c(6, 12),
    amplitude = amp_guess * c(0.65, 0.80),
    td = c(12, 20),
    tau = c(25, 40),
    amplitude_slow = amp_guess * c(0.05, 0.20),
    td_slow = c(min(t_max * 0.45, 120), min(t_max * 0.6, 160)),
    tau_slow = c(120, 200),
    KEEP.OUT.ATTRS = FALSE
  )
  lower <- c(
    amplitude_phase1 = 0, tau_phase1 = 1,
    amplitude = 10, td = 5, tau = 2,
    amplitude_slow = 0, td_slow = 40, tau_slow = 30
  )
  upper <- c(
    amplitude_phase1 = 3000, tau_phase1 = 35,
    amplitude = 8000, td = 60, tau = 150,
    amplitude_slow = 5000, td_slow = max(120, t_max), tau_slow = 600
  )
  fn <- function(par) {
    baseline_vo2 +
      sign_dir * par[["amplitude_phase1"]] * (1 - exp(-pmax(0, t) / par[["tau_phase1"]])) +
      sign_dir * par[["amplitude"]] * (1 - exp(-pmax(0, t - par[["td"]]) / par[["tau"]])) +
      sign_dir * par[["amplitude_slow"]] * (1 - exp(-pmax(0, t - par[["td_slow"]]) / par[["tau_slow"]]))
  }
  best_nls <- try_multistart_nls(
    formula = vo2 ~ baseline_vo2 +
      sign_dir * amplitude_phase1 * (1 - exp(-pmax(0, t) / tau_phase1)) +
      sign_dir * amplitude * (1 - exp(-pmax(0, t - td) / tau)) +
      sign_dir * amplitude_slow * (1 - exp(-pmax(0, t - td_slow) / tau_slow)),
    data = data.frame(t = t, vo2 = vo2, baseline_vo2 = baseline_vo2, sign_dir = sign_dir),
    starts = starts, lower = lower, upper = upper
  )
  extract_fit_result(
    best_nls, fn, starts, lower, upper, vo2,
    c("amplitude_phase1", "tau_phase1", "amplitude", "td", "tau", "amplitude_slow", "td_slow", "tau_slow")
  )
}

try_multistart_nls <- function(formula, data, starts, lower, upper) {
  best <- NULL
  best_rss <- Inf
  for (i in seq_len(nrow(starts))) {
    st <- as.list(starts[i, , drop = FALSE])
    fit <- tryCatch(
      stats::nls(
        formula,
        data = data,
        start = st,
        algorithm = "port",
        lower = lower,
        upper = upper,
        control = stats::nls.control(maxiter = 200, warnOnly = FALSE)
      ),
      error = function(e) NULL
    )
    if (!is.null(fit)) {
      rss <- sum(stats::residuals(fit)^2, na.rm = TRUE)
      if (is.finite(rss) && rss < best_rss) {
        best_rss <- rss
        best <- fit
      }
    }
  }
  best
}

extract_fit_result <- function(nls_fit, pred_fn, starts, lower, upper, vo2, param_names) {
  if (!is.null(nls_fit)) {
    sm <- tryCatch(summary(nls_fit)$coefficients, error = function(e) NULL)
    est <- stats::coef(nls_fit)[param_names]
    se <- if (!is.null(sm) && nrow(sm) >= length(param_names)) {
      sm[param_names, "Std. Error"]
    } else {
      rep(NA_real_, length(param_names))
    }
  } else {
    # Deterministic L-BFGS-B fallback
    best_opt <- NULL
    best_val <- Inf
    obj_fn <- function(p) {
      names(p) <- param_names
      sum((vo2 - pred_fn(p))^2, na.rm = TRUE)
    }
    for (i in seq_len(min(nrow(starts), 8L))) {
      st <- unlist(starts[i, param_names, drop = FALSE])
      st <- pmin(pmax(st, lower[param_names]), upper[param_names])
      opt <- tryCatch(
        stats::optim(st, obj_fn, method = "L-BFGS-B", lower = lower[param_names],
                     upper = upper[param_names], hessian = TRUE),
        error = function(e) NULL
      )
      if (!is.null(opt) && is.finite(opt$value) && opt$value < best_val) {
        best_val <- opt$value
        best_opt <- opt
      }
    }
    if (is.null(best_opt)) {
      cli::cli_abort("VO2 kinetics model fitting failed to converge.")
    }
    est <- best_opt$par
    names(est) <- param_names
    n_obs <- length(vo2)
    p_len <- length(param_names)
    sigma2 <- best_val / max(1L, n_obs - p_len)
    se <- tryCatch({
      cov_mat <- sigma2 * solve(best_opt$hessian / 2)
      sqrt(pmax(0, diag(cov_mat)))
    }, error = function(e) rep(NA_real_, p_len))
  }

  z <- stats::qnorm(0.975)
  tbl <- tibble::tibble(
    parameter = param_names,
    estimate = unname(as.numeric(est)),
    std_error = unname(as.numeric(se)),
    ci_low = unname(as.numeric(est - z * se)),
    ci_high = unname(as.numeric(est + z * se))
  )
  list(estimates = stats::setNames(unname(as.numeric(est)), param_names), table = tbl)
}

build_ensemble_bins <- function(aligned_transitions, bin_s = 5, baseline_length_s = 120) {
  interp_dfs <- lapply(aligned_transitions, function(df) {
    t_min <- max(-baseline_length_s, ceiling(min(df$t_rel, na.rm = TRUE)))
    t_max <- floor(max(df$t_rel, na.rm = TRUE))
    if (t_max <= t_min) return(NULL)
    grid <- seq(t_min, t_max, by = 1)
    if (any(duplicated(df$t_rel))) {
      df <- df |>
        dplyr::group_by(.data$t_rel) |>
        dplyr::summarise(vo2_ml = mean(.data$vo2_ml, na.rm = TRUE), .groups = "drop")
    }
    tibble::tibble(
      time_s = grid,
      vo2_ml = stats::approx(df$t_rel, df$vo2_ml, xout = grid, rule = 2)$y
    )
  })
  interp_dfs <- Filter(Negate(is.null), interp_dfs)
  combined <- dplyr::bind_rows(interp_dfs)
  combined |>
    dplyr::mutate(time_bin = floor(.data$time_s / bin_s) * bin_s + bin_s / 2) |>
    dplyr::group_by(.data$time_bin) |>
    dplyr::summarise(
      time_s = mean(.data$time_s, na.rm = TRUE),
      vo2_ml = mean(.data$vo2_ml, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$time_s)
}

compute_transition_summary <- function(aligned_transitions, baseline_length_s, phase1_length_s,
                                       model, sign_dir, full_tau) {
  n_tr <- length(aligned_transitions)
  rows <- lapply(seq_len(n_tr), function(i) {
    df_i <- aligned_transitions[[i]]
    base_i <- df_i[df_i$t_rel >= -baseline_length_s & df_i$t_rel < 0, , drop = FALSE]
    b0_i <- if (nrow(base_i) >= 2L) mean(base_i$vo2_ml, na.rm = TRUE) else NA_real_
    noise_i <- if (nrow(base_i) >= 3L) stats::sd(base_i$vo2_ml, na.rm = TRUE) else NA_real_

    # Leave-one-out mono fit across remaining transitions
    loo_df <- dplyr::bind_rows(aligned_transitions[-i])
    fit_start <- if (identical(model, "tri")) 0 else phase1_length_s
    loo_post <- loo_df[loo_df$t_rel >= fit_start, , drop = FALSE]
    loo_base <- loo_df[loo_df$t_rel >= -baseline_length_s & loo_df$t_rel < 0, , drop = FALSE]
    b0_loo <- if (nrow(loo_base) >= 2L) mean(loo_base$vo2_ml, na.rm = TRUE) else b0_i

    tau_loo <- tryCatch({
      res_loo <- fit_vo2_kinetics_model(
        t = loo_post$t_rel, vo2 = loo_post$vo2_ml,
        baseline_vo2 = b0_loo, model = "mono",
        sign_dir = sign_dir, phase1_length_s = phase1_length_s
      )
      unname(res_loo$estimates[["tau"]])
    }, error = function(e) NA_real_)

    tibble::tibble(
      transition = i,
      baseline_vo2 = b0_i,
      noise_sd = noise_i,
      tau_loo = tau_loo,
      delta_tau_pct = if (is.finite(tau_loo) && is.finite(full_tau) && full_tau > 0) {
        100 * (tau_loo - full_tau) / full_tau
      } else NA_real_,
      is_outlier = FALSE
    )
  })
  out <- dplyr::bind_rows(rows)
  if (nrow(out) >= 3L && any(is.finite(out$tau_loo))) {
    med_n <- stats::median(out$noise_sd, na.rm = TRUE)
    mad_n <- 1.4826 * stats::mad(out$noise_sd, na.rm = TRUE)
    out$is_outlier <- (is.finite(out$noise_sd) & is.finite(mad_n) & mad_n > 0 &
                         out$noise_sd > med_n + 3 * mad_n) |
      (is.finite(out$delta_tau_pct) & abs(out$delta_tau_pct) > 25)
  }
  out
}

wald_wolfowitz_runs_p <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) < 10L) return(NA_real_)
  signs <- ifelse(x >= 0, 1L, -1L)
  n1 <- sum(signs == 1L)
  n2 <- sum(signs == -1L)
  if (n1 < 2L || n2 < 2L) return(NA_real_)
  runs <- 1L + sum(diff(signs) != 0L)
  n <- n1 + n2
  mu <- 1 + (2 * n1 * n2) / n
  denom <- n^2 * (n - 1)
  var_r <- (2 * n1 * n2 * (2 * n1 * n2 - n)) / denom
  if (!is.finite(var_r) || var_r <= 0) return(NA_real_)
  z <- (runs - mu) / sqrt(var_r)
  2 * stats::pnorm(-abs(z))
}
