test_that("compute_ventilatory_indices calculates OUES, VE/VCO2 slope/nadir, BR, and HRR1", {
  sim <- simulate_cpet_breaths(
    protocol = "ramp",
    duration_s = 600,
    rest_s = 90,
    recovery_s = 90,
    vo2_peak = 3600,
    seed = 21
  )
  th <- detect_thresholds(average(sim, method = "rolling", window = 30))
  vi <- compute_ventilatory_indices(sim, thresholds = th, mvv = 160)

  expect_true(is_s7_class(vi, "VentilatoryIndices"))
  expect_true(is.finite(vi@oues) && vi@oues > 1000)
  expect_true(is.finite(vi@oues_90) && vi@oues_90 > 1000)
  expect_true(is.finite(vi@ve_vco2_slope) && vi@ve_vco2_slope > 15 && vi@ve_vco2_slope < 45)
  expect_true(is.finite(vi@ve_vco2_nadir) && vi@ve_vco2_nadir > 15 && vi@ve_vco2_nadir < 45)
  expect_true(is.finite(vi@ve_vco2_predicted))
  expect_true(is.finite(vi@ve_vco2_uln) && vi@ve_vco2_uln > vi@ve_vco2_predicted)
  expect_true(is.finite(vi@breathing_reserve_pct) && vi@breathing_reserve_pct > -20 && vi@breathing_reserve_pct < 80)
  expect_true(is.finite(vi@hrr1_bpm) && vi@hrr1_bpm > 10)
})

test_that("analyze_cpet populates ventilatory_indices slot automatically", {
  sim <- simulate_cpet_breaths("ramp", duration_s = 480, rest_s = 60, recovery_s = 90, seed = 22)
  analysis <- analyze_cpet(sim)
  expect_true(is_s7_class(analysis@ventilatory_indices, "VentilatoryIndices"))
  expect_no_error(print(analysis@ventilatory_indices))
  expect_invisible(print(analysis@ventilatory_indices))
})
