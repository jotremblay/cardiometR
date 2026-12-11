test_that("gas_label returns plotmath expressions for gas-exchange variables", {
  lbl <- gas_label("vo2")
  expect_true(is.language(lbl) || is.expression(lbl))
  expect_true(is.expression(gas_label("ve_vo2")))
  expect_identical(gas_label("rer", language = "fr"), "QR")
})

test_that("plot_outliers, plot_threshold_panel, and plot_kinetics render cleanly", {
  sim <- simulate_cpet_breaths("ramp", duration_s = 360, rest_s = 60, n_outliers = 4L, outlier_sd = 6, seed = 88)
  p_out <- plot_outliers(sim, language = "en")
  expect_s3_class(p_out, "ggplot")

  analysis <- analyze_cpet(sim)
  p_th <- plot_threshold_panel(analysis, language = "fr")
  expect_s3_class(p_th, "patchwork")

  # Enhanced plot_cpet_panel with phases, MVV, and Rf iso-lines
  p_panel <- plot_cpet_panel(analysis, include_phases = TRUE, mvv = 150, show_rf_isolines = TRUE)
  expect_s3_class(p_panel, "patchwork")

  # Kinetics plots
  kin_sim <- simulate_cpet_breaths("constant", rest_s = 90, duration_s = 240, recovery_s = 0, seed = 89)
  kin_res <- analyze_kinetics(kin_sim, onset_s = 90, model = "mono")
  expect_s3_class(plot_kinetics(kin_res, type = "diagnostics"), "patchwork")
  expect_s3_class(plot_kinetics(kin_res, type = "fit"), "ggplot")
  expect_s3_class(plot_kinetics(kin_res, type = "residuals"), "ggplot")
})

test_that("publication theme, ventilatory indices plot, percentile gauge, and dark single-panel plots work", {
  sim <- simulate_cpet_breaths("ramp", duration_s = 480, rest_s = 60, recovery_s = 90, seed = 90)
  analysis <- analyze_cpet(sim)

  expect_s3_class(theme_cardiometr(style = "publication"), "theme")
  expect_s3_class(theme_cardiometr(style = "publication", dark = TRUE), "theme")

  p_vi_en <- plot_ventilatory_indices(analysis, language = "en", dark = FALSE)
  p_vi_fr <- plot_ventilatory_indices(analysis, language = "fr", dark = TRUE)
  expect_s3_class(p_vi_en, "patchwork")
  expect_s3_class(p_vi_fr, "patchwork")

  p_pct <- plot_percentile_gauge(analysis, language = "en", dark = FALSE)
  p_pct_dark <- plot_percentile_gauge(analysis, language = "fr", dark = TRUE)
  expect_s3_class(p_pct, "ggplot")
  expect_s3_class(p_pct_dark, "ggplot")

  expect_s3_class(plot_v_slope(analysis, dark = TRUE), "ggplot")
  expect_s3_class(plot_ventilatory_equivalents(analysis, dark = TRUE), "ggplot")
  expect_s3_class(plot_gas_exchange(analysis, dark = TRUE), "ggplot")
  expect_s3_class(plot_heart_rate(analysis, dark = TRUE), "ggplot")
  expect_s3_class(plot_power(analysis, dark = TRUE), "ggplot")
  expect_s3_class(plot_predicted_comparison(analysis, dark = TRUE), "ggplot")
})

test_that("clinical palette helper, 1:1 V-slope scaling, and report graph export work", {
  light_cols <- cpet_clinical_colors(dark = FALSE)
  dark_cols <- cpet_clinical_colors(dark = TRUE)
  expect_true(all(c("vo2", "vco2", "hr", "ve", "rer", "vt1", "vt2") %in% names(light_cols)))
  expect_true(all(c("vo2", "vco2", "hr", "ve", "rer", "vt1", "vt2") %in% names(dark_cols)))
  expect_false(identical(light_cols$vo2, dark_cols$vo2))

  sim <- simulate_cpet_breaths("ramp", duration_s = 480, rest_s = 60, seed = 91)
  analysis <- analyze_cpet(sim)

  p_v <- plot_v_slope(analysis)
  expect_equal(p_v$coordinates$ratio, 1)
  expect_equal(p_v$coordinates$limits$x, p_v$coordinates$limits$y)

  graphs <- generate_report_graphs(analysis, language = "en")
  expect_true(file.exists(graphs$graph_panel))
  expect_true(file.exists(graphs$graph_vslope))
  expect_true(file.exists(graphs$graph_predicted))
})
