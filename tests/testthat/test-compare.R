test_that("compare_cpet_analyses applies metric-specific CVs and swc", {
  a1 <- create_mock_cpet_analysis(with_rest = TRUE)
  a2 <- a1
  # Boost VO2peak by 10% (beyond 2.5% CV MDC), nudge VT1 by 4% (within 6.8% CV MDC)
  p2 <- a2@peaks
  p2@vo2_peak <- a1@peaks@vo2_peak * 1.10
  p2@vo2_kg_peak <- a1@peaks@vo2_kg_peak * 1.10
  a2@peaks <- p2

  th2 <- a2@thresholds
  th2@vt1_vo2 <- a1@thresholds@vt1_vo2 * 1.04
  a2@thresholds <- th2

  cmp <- compare_cpet_analyses(a2, a1, swc = c(vo2_peak = 100))
  expect_s3_class(cmp, "cpet_comparison")

  vo2_row <- cmp[cmp$metric == "vo2_peak", ]
  vt1_row <- cmp[cmp$metric == "vt1_vo2", ]
  expect_true(vo2_row$beyond_noise)
  expect_true(vo2_row$exceeds_swc)
  expect_identical(vo2_row$verdict, "improved_beyond_noise")
  expect_false(vt1_row$beyond_noise)
  expect_identical(vt1_row$verdict, "within_noise")

  p <- plot_longitudinal_delta(a2, a1, include_thresholds = TRUE)
  expect_s3_class(p, "ggplot")
})
