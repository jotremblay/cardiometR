# Expected VO2 at a given cycling power or treadmill speed.
#
# Every table and figure that shows an expected VO2 reads it from this file, so
# they always apply the same equation.

# Equations available for each modality. The first one is the default.
expected_vo2_equations <- list(
  cycling = c("acsm", "gross_efficiency"),
  treadmill = c("leger", "leger_simplified", "acsm")
)

# Slope of the ACSM leg cycling equation: 1.8 mL per kg.m, about 6 kg.m/min per W.
acsm_cycling_slope <- 10.8

# Energy equivalent of oxygen in J/mL, for a respiratory exchange ratio near 0.95.
o2_energy_equivalent <- 20.9

# Fastest speed of the ACSM walking equation, in km/h (100 m/min).
acsm_walking_limit_kmh <- 6


#' Expected Gross Efficiency by Population
#'
#' @description
#' Returns a representative gross efficiency in cycling for a population. The
#' value is used to calculate the expected VO2 at a given power; see
#' [calculate_expected_vo2_cycling()].
#'
#' @param level `"sedentary"`, `"recreational"`, `"competitive"` or `"elite"`.
#'
#' @return Gross efficiency as a percentage.
#'
#' @details
#' These values are rounded from the published group means below. They are not
#' the result of a meta-analysis.
#'
#' | Population | Value | Published means |
#' |---|---|---|
#' | Sedentary | 18% | 17.3 to 17.9% in untrained young men (Hopker et al., 2013); 18.2 to 18.8% in untrained men (Mogensen et al., 2006) |
#' | Recreational | 20% | 20.0% at 150 W in physically active adults (Matomaki et al., 2019); 18.6% at 165 W in cyclists with a VO2peak below 60 mL/kg/min (Moseley et al., 2004) |
#' | Competitive | 21% | 19.9 to 21.3% in trained young cyclists (Hopker et al., 2013); 19.4 to 20.6% during a season (Hopker et al., 2009) |
#' | Elite | 23% | 22.4 to 24.2% in professional cyclists (Lucia et al., 2004); 21.2 to 23.1% in one Tour de France champion (Coyle, 2005) |
#'
#' The difference between populations is debated. Moseley et al. (2004) found
#' no difference between recreational and world-class cyclists. Gross
#' efficiency also increases with power, because resting metabolism is a
#' smaller part of the energy expenditure at high power.
#'
#' @references
#' Coyle EF. Improved muscular efficiency displayed as Tour de France champion
#' matures. J Appl Physiol. 2005;98(6):2191-2196.
#'
#' Hopker J, Coleman D, Passfield L. Changes in cycling efficiency during a
#' competitive season. Med Sci Sports Exerc. 2009;41(4):912-919.
#'
#' Hopker JG, Coleman DA, Gregson HC, et al. The influence of training status,
#' age, and muscle fiber type on cycling efficiency and endurance performance.
#' J Appl Physiol. 2013;115(5):723-729.
#'
#' Lucia A, San Juan AF, Montilla M, et al. In professional road cyclists, low
#' pedaling cadences are less efficient. Med Sci Sports Exerc.
#' 2004;36(6):1048-1054.
#'
#' Matomaki P, Linnamo V, Kyrolainen H. A comparison of methodological
#' approaches to measuring cycling mechanical efficiency. Sports Med Open.
#' 2019;5:23.
#'
#' Mogensen M, Bagger M, Pedersen PK, Fernstrom M, Sahlin K. Cycling efficiency
#' in humans is related to low UCP3 content and to type I fibres but not to
#' mitochondrial efficiency. J Physiol. 2006;571(3):669-681.
#'
#' Moseley L, Achten J, Martin JC, Jeukendrup AE. No differences in cycling
#' efficiency between world-class and recreational cyclists. Int J Sports Med.
#' 2004;25(5):374-379.
#'
#' @examples
#' expected_gross_efficiency("recreational")
#'
#' @export
expected_gross_efficiency <- function(level = c("recreational", "sedentary",
                                                "competitive", "elite")) {
  level <- match.arg(level)
  switch(level, sedentary = 18, recreational = 20, competitive = 21, elite = 23)
}


#' Calculate expected VO2 for treadmill exercise
#'
#' @description
#' Calculates the expected steady-state VO2 (mL/min) from treadmill speed.
#'
#' @param speed_kmh Treadmill speed in km/h (numeric vector)
#' @param weight_kg Body weight in kilograms
#' @param equation Prediction equation:
#'   * `"leger"` (default): Leger and Mercier (1984) for treadmill running,
#'     VO2 (mL/kg/min) = 2.209 + 3.163 * speed (km/h).
#'   * `"leger_simplified"`: Leger and Mercier (1984),
#'     VO2 (mL/kg/min) = 3.5 * speed (km/h). The authors derived it for track
#'     running from 8 to 25 km/h, so it includes air resistance.
#'   * `"acsm"`: ACSM equations, with speed in m/min. Walking, up to 6 km/h:
#'     3.5 + 0.1 * speed + 1.8 * speed * grade. Running, above 6 km/h:
#'     3.5 + 0.2 * speed + 0.9 * speed * grade.
#' @param grade_pct Treadmill grade as a percentage (default 0). Only the ACSM
#'   equations include the grade.
#'
#' @return Numeric vector of expected VO2 values in mL/min
#'
#' @details
#' The ACSM walking equation is most accurate from 3 to 6 km/h, and the running
#' equation above 8 km/h. The running equation also applies between 5 and
#' 8 km/h if the participant is running.
#'
#' @references
#' Leger, L., & Mercier, D. (1984). Gross energy cost of horizontal treadmill
#' and track running. Sports Medicine, 1(4), 270-277.
#'
#' American College of Sports Medicine. ACSM's Guidelines for Exercise Testing
#' and Prescription. 10th ed. Wolters Kluwer; 2017. Table 6.3.
#'
#' @examples
#' calculate_expected_vo2_treadmill(12, 70)
#' calculate_expected_vo2_treadmill(12, 70, equation = "acsm", grade_pct = 1)
#'
#' @export
calculate_expected_vo2_treadmill <- function(speed_kmh, weight_kg,
                                             equation = c("leger", "leger_simplified", "acsm"),
                                             grade_pct = 0) {
  equation <- match.arg(equation)
  if (equation != "acsm" && any(grade_pct != 0, na.rm = TRUE)) {
    cli::cli_abort(c(
      "The Leger and Mercier equations apply to a horizontal treadmill.",
      "i" = "Use {.code equation = \"acsm\"} to include the grade."
    ))
  }

  vo2_rel <- switch(equation,
    leger = 2.209 + 3.163 * speed_kmh,
    leger_simplified = 3.5 * speed_kmh,
    acsm = {
      speed <- speed_kmh * 1000 / 60
      grade <- grade_pct / 100
      ifelse(speed_kmh <= acsm_walking_limit_kmh,
             3.5 + 0.1 * speed + 1.8 * speed * grade,
             3.5 + 0.2 * speed + 0.9 * speed * grade)
    }
  )
  vo2_rel * weight_kg
}


#' Calculate expected VO2 for cycling exercise
#'
#' @description
#' Calculates the expected steady-state VO2 (mL/min) from the power measured on
#' a cycle ergometer.
#'
#' @param power_w Power output in watts (numeric vector).
#' @param weight_kg Body mass in kilograms. Used by the ACSM equation only.
#' @param slope_ml_per_w Slope of the ACSM equation in mL/min/W (default
#'   `10.8`).
#' @param equation Prediction equation:
#'   * `"acsm"` (default): VO2 (mL/min) = 10.8 * power (W) + 7 * body mass (kg).
#'     The constant is the resting VO2 plus the VO2 of unloaded pedalling.
#'   * `"gross_efficiency"`: the metabolic power is the mechanical power divided
#'     by the gross efficiency. It is converted to VO2 with an energy equivalent
#'     of 20.9 kJ per litre of oxygen. Resting metabolism is already part of
#'     gross efficiency, so there is no constant.
#' @param gross_efficiency Gross efficiency as a percentage, from 10 to 35
#'   (default 20). See [expected_gross_efficiency()] for values by population.
#'
#' @return Numeric vector of expected VO2 values in mL/min.
#'
#' @details
#' The ACSM equation is most accurate from 50 to 200 W.
#'
#' Gross efficiency is lower at low power. A single value therefore
#' underestimates the VO2 of the first stages of an incremental test.
#'
#' @references
#' American College of Sports Medicine. ACSM's Guidelines for Exercise Testing
#' and Prescription. 10th ed. Wolters Kluwer; 2017. Table 6.3.
#'
#' @examples
#' calculate_expected_vo2_cycling(200, 70)
#' calculate_expected_vo2_cycling(200, equation = "gross_efficiency",
#'                                gross_efficiency = 22)
#'
#' @export
calculate_expected_vo2_cycling <- function(power_w, weight_kg = NULL,
                                           slope_ml_per_w = 10.8,
                                           equation = c("acsm", "gross_efficiency"),
                                           gross_efficiency = 20) {
  equation <- match.arg(equation)
  if (equation == "gross_efficiency") {
    return(gross_efficiency_slope(gross_efficiency) * power_w)
  }
  slope_ml_per_w * power_w + 7 * (weight_kg %||% 75)
}

# VO2 per watt (mL/min/W) at a constant gross efficiency.
gross_efficiency_slope <- function(gross_efficiency) {
  if (!is_valid_gross_efficiency(gross_efficiency)) {
    cli::cli_abort("{.arg gross_efficiency} must be a percentage between 10 and 35.")
  }
  60 / (gross_efficiency / 100 * o2_energy_equivalent)
}

is_valid_gross_efficiency <- function(x) {
  has_value(x) && x >= 10 && x <= 35
}

# The equation to apply for a modality: the default when none is requested, an
# error when the requested one belongs to the other modality, and NULL when the
# modality has no equation.
resolve_expected_equation <- function(equation, modality) {
  available <- expected_vo2_equations[[modality %||% "unknown"]]
  if (is.null(available)) return(NULL)
  if (is.null(equation) || length(equation) == 0) return(available[[1]])
  if (!equation %in% available) {
    cli::cli_abort(c(
      "The expected VO2 equation {.val {equation}} is not available for {modality}.",
      "i" = "Available: {.val {available}}."
    ))
  }
  equation
}

# Expected VO2 (mL/min) from the power or the speed, whichever the modality uses.
# `efficiency` is a fraction, as in the plot functions.
expected_vo2_at <- function(intensity, modality, weight_kg, equation = NULL,
                            efficiency = 0.20) {
  equation <- resolve_expected_equation(equation, modality)
  if (is.null(equation)) return(rep(NA_real_, length(intensity)))
  if (modality == "treadmill") {
    return(calculate_expected_vo2_treadmill(intensity, weight_kg, equation = equation))
  }
  calculate_expected_vo2_cycling(intensity, weight_kg, equation = equation,
                                 gross_efficiency = 100 * (efficiency %||% 0.20))
}

# The equation in words, with its limits. Tables and the PDF print it beside
# the values it produced.
describe_expected_vo2 <- function(modality, equation = NULL, efficiency = 0.20,
                                  language = "en", limits = TRUE) {
  equation <- resolve_expected_equation(equation, modality)
  if (is.null(equation)) return(NULL)
  key <- paste("expected_eq", modality, equation, sep = "_")
  text <- tr(key, language)
  if (equation == "gross_efficiency") {
    pct <- 100 * efficiency
    text <- sprintf(text, format(round(pct, 1)), gross_efficiency_slope(pct))
  }
  if (limits) text <- paste(text, tr(paste0(key, "_limits"), language))
  text
}

# Modality of an analysis: the one chosen for the protocol, or the one the
# recorded signals indicate.
analysis_modality <- function(analysis) {
  config <- analysis@protocol_config
  if (!is.null(config) && config@modality %in% names(expected_vo2_equations)) {
    return(config@modality)
  }
  signal_modality(analysis@data@breaths)
}

signal_modality <- function(breaths) {
  if (has_signal(breaths, "speed_kmh")) return("treadmill")
  if (has_signal(breaths, "power_w")) return("cycling")
  NULL
}
