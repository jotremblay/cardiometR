test_that("calculate_running_energy_cost computes substrate-adjusted kcal/kg/km", {
  c_fat <- calculate_running_energy_cost(40, 12, rer = 0.70)
  c_cho <- calculate_running_energy_cost(40, 12, rer = 1.00)
  expect_true(c_cho > c_fat)
  expect_true(c_fat > 0.8 && c_cho < 1.2)
  expect_error(calculate_running_energy_cost(40, 0), "speed_kmh must be positive")
})

test_that("calculate_delta_efficiency and calculate_economy_metrics populate multi-stage metrics", {
  sim_step <- simulate_cpet_breaths("step", duration_s = 720, stage_duration_s = 180,
                                    max_power = 240, rest_s = 60, recovery_s = 0,
                                    noise_sd = 15, seed = 33)
  analysis <- analyze_cpet(sim_step, settings = list(
    protocol = "step",
    stage_duration = 180,
    increment_size = 60,
    averaging_method = "rolling",
    averaging_window = 30
  ))

  # Ensure at least 3 submaximal stages are flagged steady-state for delta efficiency check
  ss <- analysis@steady_state_stages
  if (is.null(ss) || sum(ss$steady_state_ok, na.rm = TRUE) < 3L) {
    analysis@steady_state_stages <- tibble::tibble(
      stage = analysis@stage_summary$stage,
      steady_state_ok = seq_len(nrow(analysis@stage_summary)) <= 3L
    )
  }

  econ <- calculate_economy_metrics(analysis)
  expect_true(is_s7_class(econ, "EconomyMetrics"))
  expect_true(!is.null(econ@gross_efficiency))
  expect_true(!is.null(econ@by_stage) && nrow(econ@by_stage) >= 3L)
  expect_true(!is.null(econ@delta_efficiency) && econ@delta_efficiency > 15 && econ@delta_efficiency < 40)
})
