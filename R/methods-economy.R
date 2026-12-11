# Economy and Efficiency Calculation Methods for cardiometR
# Running economy, cycling gross efficiency, and related metrics

#' Calculate Running Economy
#'
#' @description
#' Calculates running economy as oxygen cost per kilometer.
#' Running economy represents the metabolic cost of running at a given speed,
#' with lower values indicating better economy (less oxygen required to cover
#' the same distance).
#'
#' @param vo2_kg VO2 in mL/kg/min at submaximal steady state
#' @param speed_kmh Running speed in km/h
#'
#' @return Running economy in mL O2/kg/km
#'
#' @details
#' Formula: Running Economy = VO2 (mL/kg/min) / Speed (km/h) * 60
#'
#' Typical values:
#' - Elite runners: 150-180 mL/kg/km
#' - Trained runners: 180-220 mL/kg/km
#' - Recreational runners: 220-280 mL/kg/km
#'
#' @references
#' Saunders PU, Pyne DB, Telford RD, Hawley JA. Factors affecting running economy
#' in trained distance runners. Sports Med. 2004;34(7):465-485.
#'
#' @examples
#' # At 12 km/h with VO2 of 40 mL/kg/min
#' calculate_running_economy(40, 12)  # Returns 200 mL/kg/km
#'
#' # Better economy at same VO2 but faster speed
#' calculate_running_economy(40, 14)  # Returns ~171 mL/kg/km
#'
#' @export
calculate_running_economy <- function(vo2_kg, speed_kmh) {
  if (missing(vo2_kg) || missing(speed_kmh)) {
    cli::cli_abort("Both vo2_kg and speed_kmh are required")
  }

  if (speed_kmh <= 0) {
    cli::cli_abort("speed_kmh must be positive")
  }

  if (vo2_kg < 0) {
    cli::cli_abort("vo2_kg cannot be negative")
  }

 # Convert VO2/min to VO2/km
  # VO2 (mL/kg/min) / speed (km/h) * 60 min/h = mL/kg/km
  economy <- vo2_kg / speed_kmh * 60

  round(economy, 1)
}


#' Calculate Gross Efficiency
#'
#' @description
#' Calculates cycling gross efficiency (GE%) from VO2 and power output.
#' Gross efficiency represents the ratio of mechanical work output to
#' metabolic energy expenditure.
#'
#' @param vo2_ml VO2 in mL/min
#' @param power_w Power output in watts
#' @param rer Respiratory exchange ratio (default 1.0 for high intensity)
#'
#' @return Gross efficiency as percentage
#'
#' @details
#' Formula: GE = (Power output / Energy expenditure) * 100
#'
#' The energy equivalent of oxygen varies with RER:
#' - RER 0.70: 4.69 kcal/L O2 (pure fat oxidation)
#' - RER 1.00: 5.05 kcal/L O2 (pure carbohydrate oxidation)
#'
#' Typical values:
#' - Elite cyclists: 22-25%
#' - Trained cyclists: 19-22%
#' - Recreational: 17-20%
#'
#' @references
#' Coyle EF, Sidossis LS, Horowitz JF, Beltz JD. Cycling efficiency is related
#' to the percentage of type I muscle fibers. Med Sci Sports Exerc. 1992;24(7):782-788.
#'
#' @examples
#' # At 3000 mL/min VO2, 250W, RER 1.0
#' calculate_gross_efficiency(3000, 250, 1.0)  # ~20.9%
#'
#' @export
calculate_gross_efficiency <- function(vo2_ml, power_w, rer = 1.0) {
  if (missing(vo2_ml) || missing(power_w)) {
    cli::cli_abort("Both vo2_ml and power_w are required")
  }

  if (power_w <= 0) {
    cli::cli_abort("power_w must be positive")
  }

  if (vo2_ml <= 0) {
    cli::cli_abort("vo2_ml must be positive")
  }

  # Constrain RER to valid range
  rer <- min(max(rer, 0.70), 1.10)

  # Energy equivalent of O2 depends on RER (kcal/L O2)
  # Linear interpolation between RER 0.70 and 1.00
  energy_eq <- 4.69 + (rer - 0.70) * (5.05 - 4.69) / 0.30

  # Convert VO2 from mL/min to L/min
  vo2_l <- vo2_ml / 1000

  # Energy expenditure in kcal/min
  energy_kcal <- vo2_l * energy_eq

  # Convert to watts: 1 kcal/min = 69.78 watts
  energy_watts <- energy_kcal * 69.78

  # Gross efficiency
  ge <- (power_w / energy_watts) * 100

  round(ge, 1)
}


#' Calculate Running Energy Cost
#'
#' @description
#' Calculates substrate-adjusted running caloric energy cost per kilogram per
#' kilometer (kcal/kg/km) using the oxygen caloric equivalent interpolated
#' from RER (4.69 to 5.05 kcal/L O2 across RER 0.70 to 1.00).
#'
#' @param vo2_kg Weight-relative VO2 in mL/kg/min at submaximal steady state.
#' @param speed_kmh Running speed in km/h.
#' @param rer Respiratory exchange ratio (clamped to `[0.70, 1.00]`, default
#'   0.85).
#'
#' @return Running energy cost in kcal/kg/km.
#'
#' @export
calculate_running_energy_cost <- function(vo2_kg, speed_kmh, rer = 0.85) {
  if (missing(vo2_kg) || missing(speed_kmh)) {
    cli::cli_abort("Both vo2_kg and speed_kmh are required")
  }
  if (speed_kmh <= 0) {
    cli::cli_abort("speed_kmh must be positive")
  }
  if (vo2_kg < 0) {
    cli::cli_abort("vo2_kg cannot be negative")
  }

  rer_clamped <- min(max(rer, 0.70), 1.00)
  energy_eq <- 4.69 + (rer_clamped - 0.70) * (5.05 - 4.69) / 0.30
  cost <- (vo2_kg / 1000) * energy_eq * (60 / speed_kmh)
  round(cost, 3)
}


#' Calculate Cycling Delta Efficiency Across Steady-State Stages
#'
#' @description
#' Computes cycling delta efficiency (the slope of external mechanical power
#' against metabolic energy expenditure rate across multiple submaximal
#' steady-state stages) alongside per-stage gross efficiency.
#'
#' @param stage_summary Stage summary tibble with `power_w`, `vo2_ml`, and
#'   optionally `stage` and `rer`.
#' @param steady_state Optional data frame from [check_steady_state()] with
#'   `stage` and `steady_state_ok` columns.
#' @param max_rer Maximum allowed stage RER (default 1.0).
#'
#' @return A list with `delta_efficiency` (percent, `NA` when fewer than 3
#'   eligible stages), `r_squared`, `n_stages`, and `by_stage` tibble.
#'
#' @export
calculate_delta_efficiency <- function(stage_summary,
                                       steady_state = NULL,
                                       max_rer = 1.0) {
  stopifnot(inherits(stage_summary, "data.frame"))

  df <- stage_summary
  if (!is.null(steady_state) && is.data.frame(steady_state) &&
      all(c("stage", "steady_state_ok") %in% names(steady_state)) &&
      "stage" %in% names(df)) {
    df <- df |>
      dplyr::left_join(
        steady_state[, c("stage", "steady_state_ok"), drop = FALSE],
        by = "stage"
      ) |>
      dplyr::filter(!is.na(.data$steady_state_ok) & .data$steady_state_ok)
  }

  if (!all(c("power_w", "vo2_ml") %in% names(df))) {
    return(list(
      delta_efficiency = NA_real_,
      r_squared = NA_real_,
      n_stages = 0L,
      by_stage = tibble::tibble()
    ))
  }

  df <- df |>
    dplyr::filter(is.finite(.data$power_w), .data$power_w > 0,
                  is.finite(.data$vo2_ml), .data$vo2_ml > 0)

  if ("rer" %in% names(df)) {
    df <- df |> dplyr::filter(is.na(.data$rer) | .data$rer <= max_rer)
  }

  if (nrow(df) == 0L) {
    return(list(
      delta_efficiency = NA_real_,
      r_squared = NA_real_,
      n_stages = 0L,
      by_stage = tibble::tibble()
    ))
  }

  rer_vals <- if ("rer" %in% names(df)) ifelse(is.finite(df$rer), df$rer, 0.90) else rep(0.90, nrow(df))
  rer_clamped <- pmin(pmax(rer_vals, 0.70), 1.10)
  energy_eq <- 4.69 + (rer_clamped - 0.70) * (5.05 - 4.69) / 0.30
  metabolic_w <- (df$vo2_ml / 1000) * energy_eq * 69.78
  ge <- (df$power_w / metabolic_w) * 100

  by_stage <- df |>
    dplyr::mutate(
      metabolic_power_w = round(metabolic_w, 1),
      gross_efficiency = round(ge, 1)
    )

  if (nrow(by_stage) < 3L || stats::sd(by_stage$metabolic_power_w) == 0) {
    return(list(
      delta_efficiency = NA_real_,
      r_squared = NA_real_,
      n_stages = nrow(by_stage),
      by_stage = by_stage
    ))
  }

  fit <- stats::lm(power_w ~ metabolic_power_w, data = by_stage)
  de_pct <- unname(stats::coef(fit)[["metabolic_power_w"]]) * 100

  list(
    delta_efficiency = round(de_pct, 1),
    r_squared = summary(fit)$r.squared,
    n_stages = nrow(by_stage),
    by_stage = by_stage
  )
}


#' Calculate Economy Metrics for Analysis
#'
#' @description
#' Wrapper function to calculate all economy/efficiency metrics for a CpetAnalysis
#' object at a user-specified reference stage, plus multi-stage gross efficiency,
#' cycling delta efficiency, and running energy cost when eligible stages are
#' available.
#'
#' @param analysis CpetAnalysis object with stage_summary populated
#' @param reference_stage Stage number to use for economy calculations. When
#'   `NULL`, selects the highest steady-state stage (or middle stage when
#'   `require_steady_state = FALSE`).
#' @param speed_kmh For treadmill tests, the speed at the reference stage in km/h.
#'   If NULL and stage_summary has a speed column, that will be used.
#' @param require_steady_state When TRUE (default), refuse economy metrics unless
#'   the reference stage passes `check_steady_state()`.
#'
#' @return An EconomyMetrics S7 object. Metrics are NULL when steady-state gating
#'   blocks the calculation.
#'
#' @details
#' For cycling tests: Calculates gross efficiency at `reference_stage`, per-stage
#' gross efficiency across all steady-state stages (`@by_stage`), and delta
#' efficiency (`@delta_efficiency`) when at least 3 eligible stages exist.
#'
#' For treadmill tests: Calculates running economy (mL O2/kg/km) and energy cost
#' (kcal/kg/km) at `reference_stage` and per stage (`@by_stage`).
#'
#' The modality is automatically detected from the analysis protocol metadata.
#'
#' @examples
#' \dontrun{
#' # Calculate efficiency at stage 4
#' economy <- calculate_economy_metrics(analysis, reference_stage = 4)
#'
#' # For treadmill with known speed
#' economy <- calculate_economy_metrics(analysis, reference_stage = 3, speed_kmh = 12)
#' }
#'
#' @export
calculate_economy_metrics <- function(analysis, reference_stage = NULL, speed_kmh = NULL,
                                      require_steady_state = TRUE) {
  if (!S7::S7_inherits(analysis, CpetAnalysis)) {
    cli::cli_abort("analysis must be a CpetAnalysis object")
  }

  if (is.null(analysis@stage_summary) || nrow(analysis@stage_summary) == 0) {
    cli::cli_abort("analysis must have stage_summary populated. Run summarize_stages() first.")
  }

  stage_summary <- analysis@stage_summary
  n_stages <- nrow(stage_summary)

  if (is.null(reference_stage)) {
    ss <- analysis@steady_state_stages
    if (isTRUE(require_steady_state) && !is.null(ss) && is.data.frame(ss) &&
        all(c("stage", "steady_state_ok") %in% names(ss)) &&
        any(ss$steady_state_ok %in% TRUE)) {
      ok_stages <- ss$stage[ss$steady_state_ok %in% TRUE]
      reference_stage <- as.integer(max(ok_stages, na.rm = TRUE))
    } else {
      reference_stage <- max(1L, ceiling(n_stages / 2))
    }
  }

  if (reference_stage < 1 || reference_stage > n_stages) {
    cli::cli_abort("reference_stage must be between 1 and {n_stages}")
  }

  # Get reference stage data
  ref_data <- stage_summary[reference_stage, ]

  # Detect modality from metadata protocol
  protocol_lower <- tolower(analysis@data@metadata@protocol)
  modality <- dplyr::case_when(
    grepl("treadmill|running|walk|bruce", protocol_lower) ~ "treadmill",
    grepl("cycle|bike|ergo|watt", protocol_lower) ~ "cycling",
    TRUE ~ "cycling"  # default
  )

  # Override with protocol_config if available
  if (!is.null(analysis@protocol_config)) {
    modality <- analysis@protocol_config@modality
  }

  empty_economy <- function() {
    EconomyMetrics(
      modality = modality,
      gross_efficiency = NULL,
      running_economy = NULL,
      reference_stage = reference_stage,
      reference_speed = NULL,
      reference_power = NULL,
      delta_efficiency = NULL,
      energy_cost_kcal_kg_km = NULL,
      by_stage = NULL
    )
  }

  if (isTRUE(require_steady_state)) {
    ss <- analysis@steady_state_stages
    stage_ok <- FALSE
    if (!is.null(ss) && is.data.frame(ss) && nrow(ss) > 0 &&
        "steady_state_ok" %in% names(ss)) {
      if ("stage" %in% names(ss)) {
        row <- ss[as.character(ss$stage) == as.character(reference_stage), , drop = FALSE]
        if (nrow(row) > 0) {
          stage_ok <- isTRUE(row$steady_state_ok[[1]])
        }
      } else if (reference_stage <= nrow(ss)) {
        stage_ok <- isTRUE(ss$steady_state_ok[[reference_stage]])
      }
    }
    if (!stage_ok) {
      cli::cli_warn(c(
        "Economy metrics blocked: stage {reference_stage} is not at steady state.",
        "i" = "Set require_steady_state = FALSE to override (not recommended for substrate claims)."
      ))
      return(empty_economy())
    }
  }

  # Initialize result
  result <- list(
    modality = modality,
    reference_stage = reference_stage,
    gross_efficiency = NULL,
    running_economy = NULL,
    reference_power = NULL,
    reference_speed = NULL,
    delta_efficiency = NULL,
    energy_cost_kcal_kg_km = NULL,
    by_stage = NULL
  )

  ss_for_stages <- if (isTRUE(require_steady_state)) analysis@steady_state_stages else NULL

  if (modality == "cycling") {
    # Calculate gross efficiency
    if (!is.null(ref_data$power_w) && !is.na(ref_data$power_w) && ref_data$power_w > 0) {
      vo2_ml <- ref_data$vo2_ml
      power_w <- ref_data$power_w
      rer <- ref_data$rer %||% 0.90

      result$gross_efficiency <- calculate_gross_efficiency(vo2_ml, power_w, rer)
      result$reference_power <- power_w
    } else {
      cli::cli_warn("No power data available at stage {reference_stage}. Cannot calculate gross efficiency.")
    }

    de_res <- calculate_delta_efficiency(stage_summary, steady_state = ss_for_stages)
    if (is.finite(de_res$delta_efficiency)) {
      result$delta_efficiency <- de_res$delta_efficiency
    }
    if (is.data.frame(de_res$by_stage) && nrow(de_res$by_stage) > 0L) {
      result$by_stage <- de_res$by_stage
    }
  } else if (modality == "treadmill") {
    # Calculate running economy
    # Need speed - check if provided or in stage_summary
    if (is.null(speed_kmh)) {
      if ("speed_kmh" %in% names(ref_data) && !is.na(ref_data$speed_kmh)) {
        speed_kmh <- ref_data$speed_kmh
      } else if (!is.null(analysis@protocol_config)) {
        # Calculate speed from protocol config
        pc <- analysis@protocol_config
        if (!is.null(pc@starting_intensity) && !is.null(pc@increment_size)) {
          speed_kmh <- pc@starting_intensity + (reference_stage - 1) * pc@increment_size
        }
      }
    }

    weight_kg <- analysis@data@participant@weight_kg
    if (!is.null(speed_kmh) && speed_kmh > 0) {
      vo2_kg <- ref_data$vo2_ml / weight_kg
      rer_ref <- ref_data$rer %||% 0.85

      result$running_economy <- calculate_running_economy(vo2_kg, speed_kmh)
      result$energy_cost_kcal_kg_km <- calculate_running_energy_cost(vo2_kg, speed_kmh, rer = rer_ref)
      result$reference_speed <- speed_kmh
    } else {
      cli::cli_warn("No speed data available. Cannot calculate running economy.")
    }

    if ("speed_kmh" %in% names(stage_summary)) {
      tm_df <- stage_summary
      if (!is.null(ss_for_stages) && is.data.frame(ss_for_stages) &&
          all(c("stage", "steady_state_ok") %in% names(ss_for_stages)) &&
          "stage" %in% names(tm_df)) {
        tm_df <- tm_df |>
          dplyr::left_join(ss_for_stages[, c("stage", "steady_state_ok"), drop = FALSE], by = "stage") |>
          dplyr::filter(!is.na(.data$steady_state_ok) & .data$steady_state_ok)
      }
      tm_df <- tm_df |>
        dplyr::filter(is.finite(.data$speed_kmh), .data$speed_kmh > 0,
                      is.finite(.data$vo2_ml), .data$vo2_ml > 0)
      if (nrow(tm_df) > 0L) {
        vo2_kg_vec <- tm_df$vo2_ml / weight_kg
        rer_vec <- if ("rer" %in% names(tm_df)) ifelse(is.finite(tm_df$rer), tm_df$rer, 0.85) else rep(0.85, nrow(tm_df))
        tm_df$running_economy <- vapply(
          seq_len(nrow(tm_df)),
          function(i) calculate_running_economy(vo2_kg_vec[i], tm_df$speed_kmh[i]),
          numeric(1)
        )
        tm_df$energy_cost_kcal_kg_km <- vapply(
          seq_len(nrow(tm_df)),
          function(i) calculate_running_energy_cost(vo2_kg_vec[i], tm_df$speed_kmh[i], rer = rer_vec[i]),
          numeric(1)
        )
        result$by_stage <- tm_df
      }
    }
  }

  # Create and return EconomyMetrics object
  EconomyMetrics(
    modality = result$modality,
    gross_efficiency = result$gross_efficiency,
    running_economy = result$running_economy,
    reference_stage = result$reference_stage,
    reference_speed = result$reference_speed,
    reference_power = result$reference_power,
    delta_efficiency = result$delta_efficiency,
    energy_cost_kcal_kg_km = result$energy_cost_kcal_kg_km,
    by_stage = result$by_stage
  )
}
