test_that("check_vo2_plateau ramp_slope distinguishes plateau vs non-plateau ramps", {
  sim_plat <- simulate_cpet_breaths("ramp", duration_s = 600, plateau = TRUE, plateau_duration_s = 90, noise_sd = 20, seed = 10)
  sim_no_plat <- simulate_cpet_breaths("ramp", duration_s = 600, plateau = FALSE, noise_sd = 20, seed = 11)

  res_plat <- check_vo2_plateau(sim_plat, method = "ramp_slope")
  res_no_plat <- check_vo2_plateau(sim_no_plat, method = "ramp_slope")

  expect_identical(res_plat$method, "ramp_slope")
  expect_true(isTRUE(res_plat$plateau))
  expect_true(res_plat$slope_ratio < 0.50)

  expect_false(isTRUE(res_no_plat$plateau))
  expect_true(res_no_plat$slope_ratio > 0.50)
})

test_that("verify_vo2_peak confirms or rejects verification bout against tolerance", {
  inc <- simulate_cpet_breaths("ramp", duration_s = 480, vo2_peak = 3500, noise_sd = 20, seed = 1)
  ver_ok <- simulate_cpet_breaths("constant", duration_s = 180, rest_s = 30, recovery_s = 0,
                                  vo2_rest = 320, amplitude = 3180, td = 10, tau = 25, noise_sd = 20, seed = 2)
  ver_high <- simulate_cpet_breaths("constant", duration_s = 180, rest_s = 30, recovery_s = 0,
                                    vo2_rest = 320, amplitude = 3600, td = 10, tau = 25, noise_sd = 20, seed = 3)

  chk_ok <- verify_vo2_peak(inc, ver_ok, averaging = 30, tolerance_pct = 3)
  chk_high <- verify_vo2_peak(inc, ver_high, averaging = 30, tolerance_pct = 3)

  expect_true(chk_ok$confirmed)
  expect_false(chk_high$confirmed)
  expect_true(chk_high$diff_pct > 3)
})
