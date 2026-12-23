# Expected VO2 from cycling power or treadmill speed

example_test <- function() {
  file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
  suppressWarnings(suppressMessages(read_cpet(file)))
}

treadmill_test <- function(speeds = c(5, 8, 10, 12), weight_kg = 70, vo2_kg = 35) {
  time_s <- seq(0, by = 5, length.out = length(speeds) * 30)
  CpetData(
    participant = Participant(id = "T", name = "T", age = 30, sex = "M",
                              height_cm = 175, weight_kg = weight_kg),
    metadata = CpetMetadata(test_date = as.Date("2025-01-01"), device = "Mock",
                            protocol = "Unknown"),
    breaths = tibble::tibble(
      time_s = time_s,
      vo2_ml = vo2_kg * weight_kg,
      vco2_ml = 0.9 * vo2_kg * weight_kg,
      ve_l = 60,
      rer = 0.9,
      speed_kmh = rep(speeds, each = 30)
    )
  )
}

test_that("the ACSM cycling equation has a power and a body mass term", {
  expect_equal(calculate_expected_vo2_cycling(200, 70), 10.8 * 200 + 7 * 70)
})

test_that("the gross efficiency equation is the inverse of calculate_gross_efficiency()", {
  for (ge in c(18, 20, 23)) {
    vo2 <- calculate_expected_vo2_cycling(200, equation = "gross_efficiency",
                                          gross_efficiency = ge)
    expect_equal(calculate_gross_efficiency(vo2, 200, rer = 0.95), ge, tolerance = 0.01)
  }
  # Body mass has no effect.
  expect_equal(
    calculate_expected_vo2_cycling(200, 60, equation = "gross_efficiency"),
    calculate_expected_vo2_cycling(200, 90, equation = "gross_efficiency")
  )
})

test_that("a gross efficiency outside 10 to 35% is an error", {
  for (ge in list(0.2, 0, 50, NA_real_, NULL)) {
    expect_error(
      calculate_expected_vo2_cycling(200, equation = "gross_efficiency", gross_efficiency = ge),
      "between 10 and 35"
    )
  }
})

test_that("gross efficiency increases from sedentary to elite", {
  values <- vapply(c("sedentary", "recreational", "competitive", "elite"),
                   expected_gross_efficiency, numeric(1))
  expect_true(all(diff(values) > 0))
  expect_error(expected_gross_efficiency("other"))
})

test_that("the treadmill equations match the published ones", {
  per_kg <- function(...) calculate_expected_vo2_treadmill(..., weight_kg = 1)
  expect_equal(per_kg(10), 2.209 + 31.63)
  expect_equal(per_kg(10, equation = "leger_simplified"), 35)
  # ACSM: 6 km/h = 100 m/min (walking), 12 km/h = 200 m/min (running).
  expect_equal(per_kg(c(6, 12), equation = "acsm"), c(13.5, 43.5))
  expect_equal(per_kg(c(6, 12), equation = "acsm", grade_pct = 5), c(22.5, 52.5))
  expect_error(per_kg(10, grade_pct = 5), "horizontal")
})

test_that("an equation of the other modality is an error", {
  expect_identical(resolve_expected_equation(NULL, "cycling"), "acsm")
  expect_identical(resolve_expected_equation(NULL, "treadmill"), "leger")
  expect_null(resolve_expected_equation("acsm", "unknown"))
  expect_error(resolve_expected_equation("leger", "cycling"), "not available")
  expect_error(assess_protocol_quality(example_test(), expected_equation = "leger"),
               "not available")
})

test_that("the stage table uses the measured power and the chosen equation", {
  data <- example_test()
  weight <- data@participant@weight_kg
  acsm <- assess_protocol_quality(data)
  stages <- acsm@stage_details

  expect_equal(stages$power_w, c(130, 200, 265, 290, 315))
  expect_equal(stages$expected_vo2, 10.8 * stages$power_w + 7 * weight)
  expect_equal(stages$deviation_pct,
               100 * (stages$actual_vo2 / stages$expected_vo2 - 1))
  expect_identical(acsm@expected_vo2_equation, "acsm")

  elite <- assess_protocol_quality(data, expected_equation = "gross_efficiency",
                                   expected_efficiency = 0.23)
  expect_equal(elite@stage_details$expected_vo2,
               stages$power_w * 60 / (0.23 * 20.9))
  # The slope comparison and the score do not depend on the choice.
  expect_equal(elite@expected_vo2_slope, 10.8)
  expect_equal(elite@slope_deviation_pct, acsm@slope_deviation_pct)
  expect_equal(elite@overall_score, acsm@overall_score)
})

test_that("a treadmill test has a stage table by speed", {
  result <- assess_protocol_quality(treadmill_test())
  expect_identical(result@modality, "treadmill")
  expect_identical(result@expected_vo2_equation, "leger")
  expect_equal(result@stage_details$speed_kmh, c(5, 8, 10, 12))
  expect_equal(result@stage_details$expected_vo2,
               (2.209 + 3.163 * c(5, 8, 10, 12)) * 70)
  # A treadmill test has no VO2/W slope.
  expect_true(length(result@expected_vo2_slope) == 0)
})

test_that("recovery breaths do not enter the stage table", {
  data <- treadmill_test(c(8, 10, 12, 8))
  data@breaths$phase <- rep(c("exercise", "recovery"), c(90, 30))
  data@breaths$vo2_ml[91:120] <- 9000
  stages <- assess_protocol_quality(data)@stage_details
  expect_equal(stages$n_breaths, rep(30, 3))
  expect_equal(max(stages$actual_vo2), 35 * 70)
})

test_that("a ramp is grouped in intervals of one increment", {
  ramp <- tibble::tibble(time_s = seq(0, 718, by = 2), power_w = seq(1, 300, length.out = 360))
  stages <- unique(group_by_intensity(ramp, "power_w")$.stage)
  expect_lte(length(stages), 13)
  # Small variations around a held power stay in one stage.
  steps <- tibble::tibble(time_s = seq(0, 358, by = 2),
                          power_w = rep(c(100, 115, 130), each = 60) + rep(c(-1, 0, 1), 60))
  expect_equal(unique(group_by_intensity(steps, "power_w")$.stage), c(100, 115, 130))
})

test_that("every equation is described in both languages", {
  for (modality in names(expected_vo2_equations)) {
    for (equation in expected_vo2_equations[[modality]]) {
      for (language in c("en", "fr")) {
        text <- describe_expected_vo2(modality, equation, 0.215, language)
        expect_match(text, "VO2")
        expect_no_match(text, "expected_eq|%s|%%|%\\.")
      }
    }
  }
  expect_match(describe_expected_vo2("cycling", "gross_efficiency", 0.215), "21.5%", fixed = TRUE)
  expect_null(describe_expected_vo2("unknown"))
})

# Values of the dashed expected line, whichever layer of the plot draws it.
expected_line <- function(plot) {
  dashed <- Filter(function(l) identical(l$aes_params$linetype, "dashed") &&
                     "vo2_expected" %in% names(l$data), plot$layers)
  expect_length(dashed, 1)
  dashed[[1]]$data
}

test_that("the plots draw the chosen equation", {
  skip_if_not_installed("patchwork")
  data <- example_test()
  weight <- data@participant@weight_kg

  line <- expected_line(plot_cpet_panel(data)[[2]])
  expect_equal(line$vo2_expected, 10.8 * line$intensity + 7 * weight)

  for (plot in list(
    plot_cpet_panel(data, expected_equation = "gross_efficiency", expected_efficiency = 0.18)[[2]],
    plot_power(data, expected_equation = "gross_efficiency", expected_efficiency = 0.18)
  )) {
    line <- expected_line(plot)
    expect_equal(line$vo2_expected, line$intensity * 60 / (0.18 * 20.9))
  }

  treadmill <- plot_cpet_panel(treadmill_test(), expected_equation = "leger_simplified")[[2]]
  line <- expected_line(treadmill)
  expect_equal(line$vo2_expected, 3.5 * 70 * line$intensity)
  expect_match(treadmill$labels$x, "km/h")
})

test_that("the PDF states the equation when it contains the figures", {
  analysis <- suppressWarnings(suppressMessages(analyze_cpet(example_test())))
  config <- ReportConfig(language = "en", expected_vo2_equation = "gross_efficiency",
                         expected_efficiency = 0.23)
  block <- function(figures) {
    build_analysis_params_block(analysis, config, get_report_labels("en"), "en",
                                figures = figures)$analysis_params_content
  }
  expect_match(block(TRUE), "Gross efficiency of 23")
  expect_no_match(block(FALSE), "Gross efficiency")

  expect_error(ReportConfig(expected_vo2_equation = "wasserman"), "expected_vo2_equation")
  expect_error(ReportConfig(expected_efficiency = 23), "between 0.10 and 0.35")
  expect_error(
    generate_report(analysis, withr::local_tempfile(fileext = ".pdf"),
                    ReportConfig(expected_vo2_equation = "leger")),
    "not available"
  )
})

test_that("the report figures are drawn again when the equation changes", {
  analysis <- suppressWarnings(suppressMessages(analyze_cpet(example_test())))
  key <- function(...) build_report_graph_cache_key(analysis, "en", NULL, "recreational", ...)
  expect_false(key() == key(expected_equation = "gross_efficiency"))
  expect_false(key(expected_equation = "gross_efficiency") ==
                 key(expected_equation = "gross_efficiency", expected_efficiency = 0.23))
})

test_that("analyze_cpet() reads the modality from the signals", {
  modality <- function(data, ...) {
    suppressWarnings(suppressMessages(analyze_cpet(data, ...)))@protocol_config@modality
  }
  expect_identical(modality(example_test()), "cycling")
  expect_identical(modality(treadmill_test()), "treadmill")
  expect_identical(modality(treadmill_test(), settings = list(modality = "other")), "other")
})
