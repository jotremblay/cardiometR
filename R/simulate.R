#' Simulate Synthetic Breath-by-Breath CPET Data
#'
#' @description
#' Generates synthetic breath-by-breath cardiopulmonary exercise testing
#' (CPET) data with known physiological ground truth for unit testing,
#' method validation, and teaching. Supports incremental ramp, incremental
#' step, constant-load square-wave (for VO2 kinetics), resting metabolic rate
#' (RMR), and excess post-exercise oxygen consumption (EPOC) protocols.
#'
#' @param protocol Protocol type: `"ramp"`, `"step"`, `"constant"`, `"rmr"`,
#'   or `"epoc"`.
#' @param duration_s Duration of the primary exercise or measurement phase in
#'   seconds (default 720).
#' @param rest_s Duration of the pre-exercise resting baseline in seconds
#'   (default 120). Ignored for `"rmr"`.
#' @param recovery_s Duration of post-exercise recovery in seconds (default 120;
#'   set to 0 to omit recovery).
#' @param breath_interval_s Mean spacing between breaths in seconds (default 2).
#' @param vo2_rest Baseline resting VO2 in mL/min (default 320).
#' @param vo2_peak Peak exercise VO2 in mL/min for incremental protocols
#'   (default 3500).
#' @param max_power Peak external power in watts for incremental protocols, or
#'   constant-load power for `"constant"` (default 350).
#' @param stage_duration_s Stage duration in seconds for `"step"` protocols
#'   (default 180).
#' @param vt1_frac Fraction of VO2 reserve where VT1 occurs (default 0.55).
#' @param vt2_frac Fraction of VO2 reserve where VT2 occurs (default 0.80).
#' @param plateau Logical; when `TRUE`, flattens terminal VO2 over the final
#'   `plateau_duration_s` seconds of an incremental test despite rising power.
#' @param plateau_duration_s Duration of terminal VO2 plateau in seconds when
#'   `plateau = TRUE` (default 60).
#' @param noise_sd Breath-by-breath Gaussian noise SD on VO2 in mL/min
#'   (default 40).
#' @param n_outliers Number of synthetic outlier breaths to inject into `vo2_ml`
#'   (default `0L`).
#' @param outlier_sd Magnitude of injected outliers in multiples of `noise_sd`
#'   (default 5).
#' @param onset_s Exercise onset time in seconds for `"constant"` protocols;
#'   defaults to `rest_s` when `NULL`.
#' @param amplitude Primary-phase VO2 amplitude in mL/min for `"constant"`
#'   protocols (default 1200).
#' @param td Primary-phase time delay in seconds for `"constant"` protocols
#'   (default 15).
#' @param tau Primary-phase time constant in seconds for `"constant"`
#'   protocols (default 30).
#' @param amplitude_slow Slow-component VO2 amplitude in mL/min for `"constant"`
#'   protocols (`0` for mono-exponential, default 0).
#' @param td_slow Slow-component time delay in seconds (default 150).
#' @param tau_slow Slow-component time constant in seconds (default 180).
#' @param participant Optional [Participant] S7 object; creates a default
#'   adult male participant when `NULL`.
#' @param seed Optional integer random seed for reproducibility.
#'
#' @return A [CpetData] S7 object with ground-truth parameters attached as
#'   `attr(x, "truth")`.
#'
#' @examples
#' sim <- simulate_cpet_breaths("ramp", plateau = TRUE, n_outliers = 5L, seed = 123)
#' attr(sim, "truth")
#'
#' @export
simulate_cpet_breaths <- function(
  protocol = c("ramp", "step", "constant", "rmr", "epoc"),
  duration_s = 720,
  rest_s = 120,
  recovery_s = 120,
  breath_interval_s = 2,
  vo2_rest = 320,
  vo2_peak = 3500,
  max_power = 350,
  stage_duration_s = 180,
  vt1_frac = 0.55,
  vt2_frac = 0.80,
  plateau = FALSE,
  plateau_duration_s = 60,
  noise_sd = 40,
  n_outliers = 0L,
  outlier_sd = 5,
  onset_s = NULL,
  amplitude = 1200,
  td = 15,
  tau = 30,
  amplitude_slow = 0,
  td_slow = 150,
  tau_slow = 180,
  participant = NULL,
  seed = NULL
) {
  protocol <- match.arg(protocol)

  if (!is.null(seed)) {
    set.seed(seed)
  }

  if (is.null(participant)) {
    participant <- Participant(
      id = "SIM001",
      name = "Simulated Subject",
      age = 30,
      sex = "M",
      height_cm = 175,
      weight_kg = 70
    )
  }

  if (is.null(onset_s)) {
    onset_s <- if (protocol == "rmr") 0 else rest_s
  }

  dt <- breath_interval_s
  vo2_reserve <- max(100, vo2_peak - vo2_rest)
  vt1_vo2_true <- vo2_rest + vt1_frac * vo2_reserve
  vt2_vo2_true <- vo2_rest + vt2_frac * vo2_reserve

  # Helper to build breath rows from deterministic phase/power/VO2 vectors
  make_breaths_df <- function(time_s, phase, power_w, vo2_true, rer_true,
                              hr_true, ve_true, peto2_true, petco2_true) {
    n <- length(time_s)
    vo2_obs <- pmax(100, vo2_true + stats::rnorm(n, 0, noise_sd))
    vco2_obs <- pmax(80, vo2_true * rer_true + stats::rnorm(n, 0, noise_sd * 0.9))
    rer_obs <- vco2_obs / vo2_obs
    ve_obs <- pmax(3, ve_true + stats::rnorm(n, 0, pmax(0.4, ve_true * 0.025)))
    hr_obs <- pmin(220, pmax(40, hr_true + stats::rnorm(n, 0, 1.8)))
    bf_obs <- pmin(70, pmax(8, 12 + (ve_obs - 8) * 0.30 + stats::rnorm(n, 0, 1.0)))
    vt_obs <- ve_obs / bf_obs
    peto2_obs <- peto2_true + stats::rnorm(n, 0, 1.0)
    petco2_obs <- petco2_true + stats::rnorm(n, 0, 0.7)

    tibble::tibble(
      time_s = as.numeric(time_s),
      vo2_ml = vo2_obs,
      vco2_ml = vco2_obs,
      ve_l = ve_obs,
      rer = rer_obs,
      hr_bpm = hr_obs,
      power_w = as.numeric(power_w),
      bf = bf_obs,
      vt_l = vt_obs,
      peto2_mmhg = peto2_obs,
      petco2_mmhg = petco2_obs,
      ve_vo2 = ve_obs * 1000 / vo2_obs,
      ve_vco2 = ve_obs * 1000 / vco2_obs,
      phase = phase
    )
  }

  truth <- list(
    protocol = protocol,
    vo2_rest = vo2_rest,
    vo2_peak = vo2_peak,
    vt1_vo2 = NA_real_,
    vt2_vo2 = NA_real_,
    plateau = plateau,
    outlier_rows = integer(),
    onset_s = onset_s,
    baseline_vo2 = vo2_rest,
    amplitude = NA_real_,
    td = NA_real_,
    tau = NA_real_,
    amplitude_slow = NA_real_,
    td_slow = NA_real_,
    tau_slow = NA_real_,
    rmr_kcal_day = NA_real_,
    epoc_l = NA_real_
  )

  if (protocol == "ramp") {
    rest_t <- if (rest_s > 0) seq(0, rest_s - dt, by = dt) else numeric()
    ex_t <- seq(rest_s, rest_s + duration_s, by = dt)
    rec_t <- if (recovery_s > 0) {
      seq(rest_s + duration_s + dt, rest_s + duration_s + recovery_s, by = dt)
    } else {
      numeric()
    }
    time_s <- c(rest_t, ex_t, rec_t)
    phase <- c(
      rep("rest", length(rest_t)),
      rep("exercise", length(ex_t)),
      rep("recovery", length(rec_t))
    )

    ex_rel <- (ex_t - rest_s) / duration_s
    power_ex <- ex_rel * max_power
    if (isTRUE(plateau) && plateau_duration_s > 0 && plateau_duration_s < duration_s) {
      plat_frac <- (duration_s - plateau_duration_s) / duration_s
      vo2_ex <- vo2_rest + pmin(ex_rel / plat_frac, 1) * vo2_reserve
    } else {
      vo2_ex <- vo2_rest + ex_rel * vo2_reserve
    }
    vo2_rec <- if (length(rec_t) > 0) {
      end_vo2 <- utils::tail(vo2_ex, 1)
      vo2_rest + (end_vo2 - vo2_rest) * exp(-(rec_t - (rest_s + duration_s)) / 45)
    } else {
      numeric()
    }

    vo2_true <- c(rep(vo2_rest, length(rest_t)), vo2_ex, vo2_rec)
    power_w <- c(rep(0, length(rest_t)), power_ex, rep(0, length(rec_t)))

    # Smooth piecewise metabolic/ventilatory response across VT1 and VT2
    f_rel <- pmax(0, (vo2_true - vo2_rest) / vo2_reserve)
    vco2_rest_val <- vo2_rest * 0.82
    vco2_true <- vco2_rest_val +
      0.92 * pmax(0, vo2_true - vo2_rest) +
      0.30 * pmax(0, vo2_true - vt1_vo2_true) +
      0.28 * pmax(0, vo2_true - vt2_vo2_true)
    rer_true <- vco2_true / vo2_true

    # VE/VO2 ~ 24 at rest, ~22 nadir near VT1, rises above VT1 & sharply > VT2
    ve_vo2_true <- 24 - 2.5 * sin(pi * pmin(1, f_rel / vt1_frac) / 2) +
      10 * pmax(0, f_rel - vt1_frac)^1.35 +
      18 * pmax(0, f_rel - vt2_frac)^1.25
    ve_true <- vo2_true * ve_vo2_true / 1000
    hr_true <- 68 + 120 * f_rel
    peto2_true <- 102 - 4 * pmin(f_rel, vt1_frac) / vt1_frac +
      28 * pmax(0, f_rel - vt1_frac)
    petco2_true <- 38 + 4 * pmin(f_rel, vt2_frac) / vt2_frac -
      22 * pmax(0, f_rel - vt2_frac)

    truth$vt1_vo2 <- vt1_vo2_true
    truth$vt2_vo2 <- vt2_vo2_true
  } else if (protocol == "step") {
    n_stages <- max(3L, as.integer(floor(duration_s / stage_duration_s)))
    step_w <- max_power / n_stages
    rest_t <- if (rest_s > 0) seq(0, rest_s - dt, by = dt) else numeric()
    ex_t <- seq(rest_s, rest_s + n_stages * stage_duration_s - dt, by = dt)
    rec_t <- if (recovery_s > 0) {
      seq(rest_s + n_stages * stage_duration_s,
          rest_s + n_stages * stage_duration_s + recovery_s - dt, by = dt)
    } else {
      numeric()
    }
    time_s <- c(rest_t, ex_t, rec_t)
    phase <- c(
      rep("rest", length(rest_t)),
      rep("exercise", length(ex_t)),
      rep("recovery", length(rec_t))
    )

    stage_idx <- floor((ex_t - rest_s) / stage_duration_s) + 1L
    stage_t <- (ex_t - rest_s) %% stage_duration_s
    power_ex <- stage_idx * step_w

    # Steady state reached by ~90 s within each stage
    stage_target_vo2 <- vo2_rest + (power_ex / max_power) * vo2_reserve
    if (isTRUE(plateau)) {
      stage_target_vo2[stage_idx == n_stages] <-
        vo2_rest + ((n_stages - 1L) * step_w / max_power) * vo2_reserve + 40
    }
    prev_target <- dplyr::lag(stage_target_vo2, default = vo2_rest)
    # Within each stage, rise toward stage_target_vo2 with tau = 22 s
    stage_prev_vo2 <- vo2_rest + ((stage_idx - 1L) * step_w / max_power) * vo2_reserve
    vo2_ex <- stage_prev_vo2 + (stage_target_vo2 - stage_prev_vo2) * (1 - exp(-stage_t / 22))
    if (isTRUE(plateau)) {
      last_mask <- stage_idx == n_stages
      prev_ss <- vo2_rest + ((n_stages - 1L) * step_w / max_power) * vo2_reserve
      vo2_ex[last_mask] <- prev_ss + 40 * (1 - exp(-stage_t[last_mask] / 22))
    }

    vo2_rec <- if (length(rec_t) > 0) {
      end_vo2 <- utils::tail(vo2_ex, 1)
      vo2_rest + (end_vo2 - vo2_rest) * exp(-(rec_t - max(ex_t)) / 45)
    } else {
      numeric()
    }
    vo2_true <- c(rep(vo2_rest, length(rest_t)), vo2_ex, vo2_rec)
    power_w <- c(rep(0, length(rest_t)), power_ex, rep(0, length(rec_t)))

    f_rel <- pmax(0, (vo2_true - vo2_rest) / vo2_reserve)
    rer_true <- 0.78 + 0.34 * f_rel^1.8
    ve_true <- 9 + 0.028 * (vo2_true - vo2_rest) + 35 * pmax(0, f_rel - 0.65)^1.5
    hr_true <- 68 + 118 * f_rel
    peto2_true <- 102 + 16 * f_rel
    petco2_true <- 39 + 3 * pmin(f_rel, 0.75) - 18 * pmax(0, f_rel - 0.75)

    truth$vt1_vo2 <- vt1_vo2_true
    truth$vt2_vo2 <- vt2_vo2_true
  } else if (protocol == "constant") {
    rest_t <- if (rest_s > 0) seq(0, rest_s - dt, by = dt) else numeric()
    ex_t <- seq(rest_s, rest_s + duration_s, by = dt)
    rec_t <- if (recovery_s > 0) {
      seq(rest_s + duration_s + dt, rest_s + duration_s + recovery_s, by = dt)
    } else {
      numeric()
    }
    time_s <- c(rest_t, ex_t, rec_t)
    phase <- c(
      rep("rest", length(rest_t)),
      rep("exercise", length(ex_t)),
      rep("recovery", length(rec_t))
    )

    t_ex <- ex_t - onset_s
    vo2_ex <- vo2_rest +
      amplitude * (1 - exp(-pmax(0, t_ex - td) / tau))
    if (amplitude_slow > 0) {
      vo2_ex <- vo2_ex +
        amplitude_slow * (1 - exp(-pmax(0, t_ex - td_slow) / tau_slow))
    }
    vo2_rec <- if (length(rec_t) > 0) {
      end_vo2 <- utils::tail(vo2_ex, 1)
      t_off <- rec_t - (rest_s + duration_s)
      vo2_rest + (end_vo2 - vo2_rest) * exp(-pmax(0, t_off - td) / tau)
    } else {
      numeric()
    }
    vo2_true <- c(rep(vo2_rest, length(rest_t)), vo2_ex, vo2_rec)
    const_power <- if (max_power == 350) 120 else max_power
    power_w <- c(rep(0, length(rest_t)), rep(const_power, length(ex_t)), rep(0, length(rec_t)))

    f_rel <- pmax(0, (vo2_true - vo2_rest) / max(100, amplitude + amplitude_slow))
    rer_true <- 0.82 + 0.10 * pmin(1.5, f_rel)
    ve_true <- 9 + 0.026 * (vo2_true - vo2_rest)
    hr_true <- 68 + 55 * f_rel
    peto2_true <- 102 + 5 * f_rel
    petco2_true <- rep(39, length(time_s))

    truth$amplitude <- amplitude
    truth$td <- td
    truth$tau <- tau
    truth$amplitude_slow <- amplitude_slow
    truth$td_slow <- td_slow
    truth$tau_slow <- tau_slow
  } else if (protocol == "rmr") {
    time_s <- seq(0, duration_s, by = dt)
    phase <- rep("rest", length(time_s))
    power_w <- rep(0, length(time_s))
    # Initial 5-min acclimatization drift then steady resting state
    vo2_true <- vo2_rest * (1 + 0.14 * exp(-time_s / 120))
    rer_true <- rep(0.82, length(time_s))
    ve_true <- vo2_true * 26 / 1000
    hr_true <- rep(62, length(time_s))
    peto2_true <- rep(104, length(time_s))
    petco2_true <- rep(39, length(time_s))

    vco2_steady_l <- (vo2_rest * 0.82) / 1000
    vo2_steady_l <- vo2_rest / 1000
    truth$rmr_kcal_day <- (3.941 * vo2_steady_l + 1.106 * vco2_steady_l) * 1440
  } else {
    # protocol == "epoc"
    rec_dur <- if (recovery_s > 0) recovery_s else duration_s
    rest_t <- if (rest_s > 0) seq(0, rest_s - dt, by = dt) else numeric()
    rec_t <- seq(rest_s, rest_s + rec_dur, by = dt)
    time_s <- c(rest_t, rec_t)
    phase <- c(rep("rest", length(rest_t)), rep("recovery", length(rec_t)))
    power_w <- rep(0, length(time_s))

    t_rec <- rec_t - rest_s
    fast_amp <- (vo2_peak - vo2_rest) * 0.70
    slow_amp <- (vo2_peak - vo2_rest) * 0.30
    vo2_rec <- vo2_rest + fast_amp * exp(-t_rec / 40) + slow_amp * exp(-t_rec / 260)
    vo2_true <- c(rep(vo2_rest, length(rest_t)), vo2_rec)
    rer_true <- c(rep(0.82, length(rest_t)), 1.05 - 0.22 * (1 - exp(-t_rec / 240)))
    ve_true <- vo2_true * 28 / 1000
    hr_true <- c(rep(65, length(rest_t)), 65 + 110 * exp(-t_rec / 90))
    peto2_true <- rep(106, length(time_s))
    petco2_true <- rep(38, length(time_s))

    # Analytical integral over [0, rec_dur] in L O2
    truth$epoc_l <- (fast_amp * 40 * (1 - exp(-rec_dur / 40)) +
                       slow_amp * 260 * (1 - exp(-rec_dur / 260))) / 60000
  }

  breaths <- make_breaths_df(
    time_s = time_s, phase = phase, power_w = power_w,
    vo2_true = vo2_true, rer_true = rer_true, hr_true = hr_true,
    ve_true = ve_true, peto2_true = peto2_true, petco2_true = petco2_true
  )

  # Inject synthetic outliers if requested (avoiding sharp phase boundaries)
  if (n_outliers > 0L && nrow(breaths) > 10L) {
    n_out <- min(as.integer(n_outliers), nrow(breaths) - 6L)
    candidates <- seq(4L, nrow(breaths) - 3L)
    if ("phase" %in% names(breaths) && length(unique(breaths$phase)) > 1L) {
      bnd <- which(breaths$phase[-1L] != breaths$phase[-nrow(breaths)])
      avoid <- unique(unlist(lapply(bnd, function(b) seq(max(1L, b - 6L), min(nrow(breaths), b + 6L)))))
      interior <- setdiff(candidates, avoid)
      if (length(interior) >= n_out) {
        candidates <- interior
      }
    }
    if (length(candidates) >= n_out * 4L) {
      step_idx <- floor(seq(1, length(candidates), length.out = n_out))
      out_idx <- candidates[step_idx]
    } else {
      out_idx <- sort(sample(candidates, n_out))
    }
    signs <- rep(c(1, -1), length.out = length(out_idx))
    breaths$vo2_ml[out_idx] <- pmax(100, vo2_true[out_idx] + signs * outlier_sd * noise_sd)
    breaths$rer[out_idx] <- breaths$vco2_ml[out_idx] / breaths$vo2_ml[out_idx]
    breaths$ve_vo2[out_idx] <- breaths$ve_l[out_idx] * 1000 / breaths$vo2_ml[out_idx]
    truth$outlier_rows <- out_idx
  }

  metadata <- CpetMetadata(
    test_date = Sys.Date(),
    device = "Simulated CPET",
    protocol = paste("Simulated", protocol),
    modality = "cycling"
  )

  obj <- CpetData(
    participant = participant,
    metadata = metadata,
    breaths = breaths,
    is_averaged = FALSE
  )
  attr(obj, "truth") <- truth
  obj
}
