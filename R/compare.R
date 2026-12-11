# Metric-Specific Test-to-Test Longitudinal Comparison

#' Default Typical-Error Coefficients of Variation for CPET Metrics
#'
#' @keywords internal
.default_cpet_cvs <- c(
  vo2_peak = 0.025,
  vo2_kg_peak = 0.025,
  map_watts = 0.017,
  map_per_kg = 0.017,
  ppo_watts = 0.017,
  vt1_vo2 = 0.068,
  vt2_vo2 = 0.057
)

#' Compare Two CPET Analyses Using Metric-Specific Typical-Error CVs
#'
#' @description
#' Evaluates longitudinal changes between a `current_analysis` and a
#' `prior_analysis` across maximal and submaximal threshold metrics using
#' metric-specific typical-error coefficients of variation (`cv`) and the
#' minimal detectable change (`MDC = z * sqrt(2) * CV`), plus optional
#' smallest worthwhile change (`swc`) thresholds.
#'
#' @param current_analysis A [CpetAnalysis] S7 object for the current test.
#' @param prior_analysis A [CpetAnalysis] S7 object for the prior test.
#' @param metrics Character vector of metric keys to compare. Supported keys:
#'   `"vo2_peak"`, `"vo2_kg_peak"`, `"map_watts"`, `"map_per_kg"`,
#'   `"ppo_watts"`, `"vt1_vo2"`, `"vt2_vo2"`.
#' @param cv Optional named numeric vector of typical-error CVs (as
#'   proportions, e.g. `0.025` for 2.5 percent) overriding defaults.
#' @param z Normal quantile multiplier for the minimal detectable change band
#'   (default `1.96` for 95 percent confidence).
#' @param swc Optional named numeric vector of smallest worthwhile changes in
#'   each metric's native units.
#'
#' @return A tibble of class `c("cpet_comparison", "tbl_df", "tbl", "data.frame")`
#'   with `metric`, `prior`, `current`, `delta`, `pct_change`, `cv_pct`,
#'   `mdc_pct`, `te_low`, `te_high`, `beyond_noise`, `exceeds_swc`, and
#'   `verdict`.
#'
#' @export
compare_cpet_analyses <- function(
  current_analysis,
  prior_analysis,
  metrics = c("vo2_peak", "vo2_kg_peak", "map_watts", "map_per_kg", "ppo_watts", "vt1_vo2", "vt2_vo2"),
  cv = NULL,
  z = 1.96,
  swc = NULL
) {
  if (!S7::S7_inherits(current_analysis, CpetAnalysis) ||
      !S7::S7_inherits(prior_analysis, CpetAnalysis)) {
    cli::cli_abort("Both {.arg current_analysis} and {.arg prior_analysis} must be {.cls CpetAnalysis} objects.")
  }

  cv_map <- .default_cpet_cvs
  if (!is.null(cv)) {
    if (is.null(names(cv)) || any(!nzchar(names(cv)))) {
      cli::cli_abort("{.arg cv} must be a named numeric vector.")
    }
    cv_map[names(cv)] <- as.numeric(cv)
  }

  get_val <- function(a, key) {
    val <- tryCatch(switch(key,
      vo2_peak = a@peaks@vo2_peak,
      vo2_kg_peak = a@peaks@vo2_kg_peak,
      map_watts = a@map_watts,
      map_per_kg = a@map_per_kg,
      ppo_watts = a@ppo_watts,
      ppo = a@ppo_watts,
      vt1_vo2 = a@thresholds@vt1_vo2,
      vt2_vo2 = a@thresholds@vt2_vo2,
      NA_real_
    ), error = function(e) NA_real_)
    if (is.numeric(val) && length(val) >= 1L && is.finite(val[1L])) {
      as.numeric(val[1L])
    } else {
      NA_real_
    }
  }

  rows <- lapply(metrics, function(m) {
    prior_v <- get_val(prior_analysis, m)
    curr_v <- get_val(current_analysis, m)
    cv_i <- if (m %in% names(cv_map)) unname(cv_map[[m]]) else 0.03

    delta <- if (is.finite(prior_v) && is.finite(curr_v)) curr_v - prior_v else NA_real_
    pct_change <- if (is.finite(delta) && is.finite(prior_v) && prior_v != 0) {
      100 * delta / prior_v
    } else NA_real_

    mdc_prop <- z * sqrt(2) * cv_i
    mdc_pct <- mdc_prop * 100
    te_low <- if (is.finite(prior_v)) prior_v * (1 - mdc_prop) else NA_real_
    te_high <- if (is.finite(prior_v)) prior_v * (1 + mdc_prop) else NA_real_
    beyond <- is.finite(pct_change) && abs(pct_change) > mdc_pct

    swc_v <- if (!is.null(swc) && m %in% names(swc)) unname(swc[[m]]) else NA_real_
    ex_swc <- if (is.finite(swc_v) && is.finite(delta)) abs(delta) >= swc_v else NA

    verdict <- if (!is.finite(pct_change)) {
      NA_character_
    } else if (!beyond) {
      "within_noise"
    } else if (delta > 0) {
      "improved_beyond_noise"
    } else {
      "declined_beyond_noise"
    }

    tibble::tibble(
      metric = m,
      prior = prior_v,
      current = curr_v,
      delta = delta,
      pct_change = pct_change,
      cv_pct = cv_i * 100,
      mdc_pct = mdc_pct,
      te_low = te_low,
      te_high = te_high,
      beyond_noise = beyond,
      exceeds_swc = ex_swc,
      verdict = verdict
    )
  })

  out <- dplyr::bind_rows(rows)
  class(out) <- c("cpet_comparison", class(out))
  out
}
