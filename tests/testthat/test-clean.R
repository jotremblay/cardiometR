test_that("clean_breaths detects and removes local outliers", {
  sim <- simulate_cpet_breaths(
    protocol = "ramp",
    recovery_s = 0,
    noise_sd = 30,
    n_outliers = 4L,
    outlier_sd = 7,
    seed = 123
  )
  injected <- attr(sim, "truth")$outlier_rows

  flagged <- clean_breaths(sim, method = "local", sd_threshold = 3, remove = FALSE)
  expect_true(all(c("outlier", "vo2_expected", "vo2_lower", "vo2_upper") %in% names(flagged@breaths)))
  expect_true(all(flagged@breaths$outlier[injected]))

  cleaned <- clean_breaths(sim, method = "local", sd_threshold = 3, remove = TRUE)
  expect_true(nrow(cleaned@breaths) < nrow(sim@breaths))
  expect_true(all(injected %in% cleaned@excluded_rows))
  expect_false("outlier" %in% names(cleaned@breaths))
})

test_that("clean_breaths model method protects early Phase I breaths", {
  sim <- simulate_cpet_breaths(
    protocol = "constant",
    rest_s = 120,
    duration_s = 240,
    noise_sd = 25,
    amplitude = 1200,
    td = 15,
    tau = 30,
    seed = 42
  )
  # Inject an early spike inside Phase I (within 20 s of onset = 120 s)
  early_idx <- which(sim@breaths$time_s == 128)[1L]
  sim@breaths$vo2_ml[early_idx] <- sim@breaths$vo2_ml[early_idx] + 400

  flagged <- clean_breaths(sim, method = "model", onset_s = 120, keep_early_s = 20, remove = FALSE)
  expect_false(flagged@breaths$outlier[early_idx])
})

test_that("set_outliers and interpolate_breaths work reproducibly", {
  sim <- simulate_cpet_breaths("ramp", duration_s = 300, rest_s = 60, recovery_s = 0, seed = 7)
  n_orig <- nrow(sim@breaths)

  manual <- set_outliers(sim, rows = c(10L, 25L, 40L), remove = TRUE)
  expect_equal(nrow(manual@breaths), n_orig - 3L)
  expect_equal(manual@excluded_rows, c(10L, 25L, 40L))

  interp <- interpolate_breaths(manual, interval_s = 1)
  expect_true(all(diff(interp@breaths$time_s) == 1))
  expect_false(anyNA(interp@breaths$vo2_ml))

  expect_error(set_outliers(sim, rows = c(99999L)), "out of bounds")
})

test_that("average supports bin alignment and ensemble averaging", {
  sim <- simulate_cpet_breaths("ramp", duration_s = 240, rest_s = 60, recovery_s = 0, seed = 5)
  avg_floor <- average(sim, method = "time", window = 30, bin_align = "floor")
  avg_round <- average(sim, method = "time", window = 30, bin_align = "round")
  avg_ceil <- average(sim, method = "time", window = 30, bin_align = "ceiling")
  expect_true(is_s7_class(avg_floor, "CpetData"))
  expect_true(is_s7_class(avg_round, "CpetData"))
  expect_true(is_s7_class(avg_ceil, "CpetData"))

  t1 <- simulate_cpet_breaths("constant", duration_s = 240, rest_s = 90, recovery_s = 0, seed = 10)
  t2 <- simulate_cpet_breaths("constant", duration_s = 240, rest_s = 90, recovery_s = 0, seed = 11)
  ens <- average(list(t1, t2), method = "ensemble", onset_s = 90, interval_s = 1)
  expect_true(is_s7_class(ens, "CpetData"))
  expect_true(isTRUE(ens@is_averaged))
  expect_true("n_transitions" %in% names(ens@breaths))
  expect_true(all(ens@breaths$n_transitions == 2L))
})
