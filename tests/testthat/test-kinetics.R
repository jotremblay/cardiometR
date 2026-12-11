test_that("transitions_needed scales sensibly with noise, amplitude, and CI width", {
  n1 <- transitions_needed(ci_width = 5, noise_sd = 100, amplitude = 1000)
  n2 <- transitions_needed(ci_width = 5, noise_sd = 250, amplitude = 1000)
  n3 <- transitions_needed(ci_width = 3, noise_sd = 250, amplitude = 1000)
  n4 <- transitions_needed(ci_width = 5, noise_sd = 250, amplitude = 2000)

  expect_true(is.integer(n1) && n1 >= 1L)
  expect_true(n2 >= n1)
  expect_true(n3 >= n2)
  expect_true(n4 <= n2)
})

test_that("analyze_kinetics recovers mono-exponential parameters across ensemble transitions", {
  transitions <- lapply(1:3, function(i) {
    simulate_cpet_breaths(
      protocol = "constant",
      rest_s = 120,
      duration_s = 300,
      recovery_s = 0,
      vo2_rest = 350,
      amplitude = 1400,
      td = 15,
      tau = 32,
      noise_sd = 45,
      seed = 100 + i
    )
  })

  res <- analyze_kinetics(
    transitions,
    onset_s = 120,
    domain = "moderate",
    transient = "on",
    model = "mono",
    delta_work_rate = 140
  )

  expect_true(is_s7_class(res, "KineticsResult"))
  expect_equal(res@n_transitions, 3L)
  expect_true(abs(res@tau - 32) < 6)
  expect_true(abs(res@td - 15) < 5)
  expect_true(abs(res@amplitude - 1400) < 120)
  expect_true(res@r_squared > 0.85)
  expect_true(abs(res@gain - 10) < 1.5)
  expect_true(is_s7_class(res@diagnostics, "KineticsDiagnostics"))
  expect_equal(nrow(res@diagnostics@checks), 8L)
  expect_equal(nrow(res@diagnostics@transition_summary), 3L)
})

test_that("analyze_kinetics fits bi-exponential and tri-exponential models with F-test", {
  sim_bi <- simulate_cpet_breaths(
    protocol = "constant",
    rest_s = 120,
    duration_s = 420,
    recovery_s = 0,
    vo2_rest = 350,
    amplitude = 1300,
    td = 15,
    tau = 28,
    amplitude_slow = 400,
    td_slow = 140,
    tau_slow = 150,
    noise_sd = 30,
    seed = 55
  )

  res_bi <- analyze_kinetics(sim_bi, onset_s = 120, domain = "heavy", model = "bi")
  expect_true(is_s7_class(res_bi, "KineticsResult"))
  expect_true(!is.null(res_bi@slow_component) && res_bi@slow_component > 100)
  expect_true(!is.null(res_bi@diagnostics@f_test))
  expect_true(res_bi@diagnostics@f_test$prefer_bi)

  res_tri <- analyze_kinetics(sim_bi, onset_s = 120, domain = "heavy", model = "tri")
  expect_true(is_s7_class(res_tri, "KineticsResult"))
  expect_true(res_tri@r_squared > 0.85)
})
