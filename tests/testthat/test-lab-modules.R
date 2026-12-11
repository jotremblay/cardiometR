test_that("analyze_rmr identifies steady-state window and computes Weir/Peronnet RMR", {
  sim_rmr <- simulate_cpet_breaths("rmr", duration_s = 1500, vo2_rest = 240, noise_sd = 8, seed = 71)
  res_weir <- analyze_rmr(sim_rmr, equation = "weir")
  res_per <- analyze_rmr(sim_rmr, equation = "peronnet")

  expect_true(res_weir$steady_state_met)
  expect_true(res_weir$cv_vo2_pct <= 10)
  expect_true(abs(res_weir$rmr_kcal_day - attr(sim_rmr, "truth")$rmr_kcal_day) < 120)
  expect_true(is.finite(res_weir$predicted_rmr_kcal_day))
  expect_true(is.finite(res_per$rmr_kcal_day))
})

test_that("analyze_epoc integrates excess post-exercise VO2 into fast and slow components", {
  sim_epoc <- simulate_cpet_breaths("epoc", rest_s = 120, recovery_s = 600,
                                    vo2_rest = 320, vo2_peak = 3200, noise_sd = 20, seed = 72)
  res <- analyze_epoc(sim_epoc)
  truth_epoc <- attr(sim_epoc, "truth")$epoc_l

  expect_true(res$epoc_l > 0)
  expect_true(abs(res$epoc_l - truth_epoc) / truth_epoc < 0.15)
  expect_equal(res$fast_epoc_l + res$slow_epoc_l, res$epoc_l, tolerance = 1e-6)
  expect_true(is.finite(res$t_half_s) && res$t_half_s > 0)
})

test_that("calculate_maod estimates accumulated oxygen deficit from submax slope", {
  supramax <- simulate_cpet_breaths("constant", rest_s = 60, duration_s = 150, recovery_s = 0,
                                    vo2_rest = 320, max_power = 420, amplitude = 3000,
                                    td = 10, tau = 30, noise_sd = 30, seed = 73)
  res <- calculate_maod(supramax, submax_slope = 10.5, submax_intercept = 320, work_rate = 420)
  expect_true(res$o2_demand_ml > res$o2_uptake_ml)
  expect_true(res$maod_l > 0.5)
  expect_true(res$anaerobic_pct > 0 && res$anaerobic_pct < 100)
})
