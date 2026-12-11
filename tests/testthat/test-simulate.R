test_that("simulate_cpet_breaths generates valid CpetData across protocols", {
  for (proto in c("ramp", "step", "constant", "rmr", "epoc")) {
    sim <- simulate_cpet_breaths(protocol = proto, seed = 42)
    expect_true(is_s7_class(sim, "CpetData"))
    expect_true(nrow(sim@breaths) > 10L)
    expect_true(all(diff(sim@breaths$time_s) >= 0))
    truth <- attr(sim, "truth")
    expect_identical(truth$protocol, proto)
  }
})

test_that("simulate_cpet_breaths injects requested outliers and plateau ground truth", {
  sim <- simulate_cpet_breaths(
    protocol = "ramp",
    plateau = TRUE,
    n_outliers = 5L,
    outlier_sd = 6,
    seed = 99
  )
  truth <- attr(sim, "truth")
  expect_true(truth$plateau)
  expect_length(truth$outlier_rows, 5L)
  expect_true(all(truth$outlier_rows >= 4L & truth$outlier_rows <= nrow(sim@breaths) - 3L))
})
