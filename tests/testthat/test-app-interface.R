# Interface: shared components, translation of static text, threshold review,
# and the agreement between what the app shows and what it does.
#
# Tests that call shiny::testServer() are in test-shiny-modules.R: testServer()
# attaches shiny, and shiny::validate() then masks validate() in later files.

i18n_keys <- function(ui) {
  html <- as.character(ui)
  read <- function(pattern) {
    regmatches(html, gregexpr(pattern, html, perl = TRUE))[[1]]
  }
  attrs <- read('(?<=data-i18n-attr=")[^"]+')
  pairs <- unlist(strsplit(attrs, ";", fixed = TRUE))
  unique(c(read('(?<=data-i18n=")[^"]+'), sub("^[^:]+:", "", pairs)))
}

test_that("every static text of the app has a label in both languages", {
  keys <- i18n_keys(app_ui())
  expect_gt(length(keys), 60)
  for (lang in c("en", "fr")) {
    expect_equal(setdiff(keys, names(load_translations(lang))), character(),
                 info = lang)
  }
})

test_that("ui_labels sets gas symbols with a subscript", {
  labels <- ui_labels("en")
  expect_identical(labels$vo2, "VO\u2082")
  expect_setequal(names(labels), names(load_translations("en")))
})

test_that("missing and extreme numbers are formatted explicitly", {
  expect_identical(fmt_number(59.14, 1), "59.1")
  expect_identical(fmt_number(NA_real_), "\u2013")
  expect_identical(fmt_number(NULL), "\u2013")
  expect_identical(fmt_percentile(99.6), "> 99")
  expect_identical(fmt_percentile(0.2), "< 1")
  expect_identical(fmt_percentile(48.2), "48")
  expect_identical(fmt_pct(85, 0, "en"), "85%")
  expect_identical(fmt_pct(85, 0, "fr"), "85\u00a0%")
  expect_identical(fmt_pct(12.34, 1, "en", signed = TRUE), "+12.3%")
})

test_that("the threshold scale describes both thresholds in text", {
  th <- Thresholds(vt1_vo2 = 2000, vt1_hr = 140, vt1_power = 150,
                   vt2_vo2 = 3200, vt2_hr = 165, vt2_power = 250)
  html <- as.character(threshold_scale(th, 4000, "en"))
  expect_match(html, "VT1: 50% of VO\u2082peak, 140 bpm, 150 W", fixed = TRUE)
  expect_match(html, "VT2: 80% of VO\u2082peak, 165 bpm, 250 W", fixed = TRUE)
  expect_match(html, "zone-low")
  expect_match(html, "zone-high")
})

test_that("the threshold scale handles one threshold, none, or no peak", {
  one <- as.character(threshold_scale(Thresholds(vt2_vo2 = 3200), 4000, "en"))
  expect_match(one, "VT2: 80%", fixed = TRUE)
  expect_no_match(one, "VT1")
  expect_null(threshold_scale(Thresholds(), 4000, "en"))
  expect_null(threshold_scale(NULL, 4000, "en"))
  expect_null(threshold_scale(Thresholds(vt1_vo2 = 2000), NA_real_, "en"))
})

test_that("an override can keep one detected threshold with its method", {
  data <- read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  )
  auto <- Thresholds(vt1_vo2 = 1900, vt1_hr = 128, vt1_power = 155,
                     vt1_method = "ve_vo2", vt2_vo2 = 2900, vt2_hr = 158,
                     vt2_power = 235, vt2_method = "end_tidal")
  th <- apply_threshold_override(auto, data = data, override = list(
    vt1_vo2 = 4000, vt2_vo2 = 2900,
    vt1_source = "manual", vt2_source = "auto", source = "manual"
  ))
  expect_equal(th@vt1_vo2, 4000)
  expect_false(th@vt1_hr == 128)
  expect_identical(th@vt1_method, "manual")
  expect_equal(th@vt2_vo2, 2900)
  expect_equal(th@vt2_hr, 158)
  expect_identical(th@vt2_method, "end_tidal")
})

test_that("the settings form starts on the defaults that Reset restores", {
  defaults <- settings_defaults()
  expect_true(all(defaults$report_sections %in% names(report_section_keys)))
  sections <- as.character(mod_settings_sections_ui("s", "en"))
  checked <- regmatches(
    sections, gregexpr('value="[a-z_]+" checked', sections)
  )[[1]]
  expect_setequal(sub('value="([a-z_]+)" checked', "\\1", checked),
                  defaults$report_sections)
})

test_that("quality recommendations follow the language and default to English", {
  one <- function(...) {
    generate_data_quality_recommendations(20, 0, 0, 5, FALSE, ...)[[1]]
  }
  expect_match(one(), "aberrant breaths", fixed = TRUE)
  expect_match(one(language = "fr"), "aberrants", fixed = TRUE)
  expect_false(identical(one(), one(language = "fr")))
})

test_that("tabs that need a test offer the way to open one", {
  html <- as.character(requires_test("en", shiny::p("content")))
  expect_match(html, 'data-goto="upload"', fixed = TRUE)
  expect_match(html, "output.has_test === true", fixed = TRUE)
})

test_that("a saved test is compared only with earlier tests", {
  dir <- tempfile("cache")
  old <- Sys.getenv("R_USER_CACHE_DIR", unset = NA)
  Sys.setenv(R_USER_CACHE_DIR = dir)
  on.exit({
    if (is.na(old)) Sys.unsetenv("R_USER_CACHE_DIR") else Sys.setenv(R_USER_CACHE_DIR = old)
    unlink(dir, recursive = TRUE)
  })
  save_test <- function(date, vo2, stamp) {
    longitudinal_cache_write("999001", list(timestamp = stamp, test_date = date,
                                        vo2_peak = vo2, map_per_kg = 4, ppo = 300))
  }
  june <- as.Date("2025-06-15")
  expect_null(longitudinal_prior("999001", june))
  save_test("2025-06-15", 59, "2025-06-15T10:00:00")
  expect_null(longitudinal_prior("999001", june))
  save_test("2025-01-10", 55, "2025-06-15T11:00:00")
  save_test("2024-01-10", 50, "2025-06-15T12:00:00")
  save_test("2025-12-01", 61, "2025-12-01T10:00:00")
  prior <- longitudinal_prior("999001", june)
  expect_equal(prior$vo2_peak, c(50, 55))

  analysis <- analyze_cpet(read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  ))
  earlier <- longitudinal_prior_analysis(analysis, prior)
  expect_equal(earlier@peaks@vo2_kg_peak, 55)
  expect_s3_class(plot_longitudinal_delta(analysis, earlier), "ggplot")
  file <- longitudinal_graph(analysis, "en")$graph_longitudinal
  expect_true(file.exists(file))
  unlink(file)
  data <- build_phase7_template_data(analysis, "en", "longitudinal")
  expect_true(data$has_longitudinal)
  expect_true(nzchar(data$section_longitudinal))
})

test_that("summaries saved before the test date was stored are still compared", {
  rows <- tibble::tibble(timestamp = "2024-01-01T10:00:00", vo2_peak = 50)
  local_mocked_bindings(longitudinal_cache_read = function(...) rows)
  expect_equal(nrow(longitudinal_prior("P1", as.Date("2025-06-15"))), 1L)
  expect_equal(nrow(longitudinal_prior("P1", NULL)), 1L)
})

test_that("a corrected threshold never reads its values from recovery", {
  breaths <- tibble::tibble(
    time_s = seq(10, 160, 10),
    vo2_ml = c(seq(1000, 3000, length.out = 11), 2600, 2200, 2000, 1500, 1000),
    vco2_ml = vo2_ml, ve_l = 60, rer = 1,
    hr_bpm = c(seq(100, 180, length.out = 11), rep(170, 5)),
    power_w = c(seq(50, 300, length.out = 11), rep(0, 5)),
    phase = c(rep("exercise", 11), rep("recovery", 5))
  )
  data <- read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  )
  data@breaths <- breaths
  th <- apply_threshold_override(
    NULL, list(vt1_vo2 = 2000, vt2_vo2 = 2600, source = "manual"), data
  )
  expect_equal(th@vt1_power, 175)
  expect_equal(th@vt1_hr, 140)
  expect_equal(th@vt2_power, 250)
})

test_that("the origin of each threshold is stated when they differ", {
  auto <- Thresholds(vt1_vo2 = 2000, vt1_method = "v_slope, ve_vo2",
                     vt2_vo2 = 3000, vt2_method = "v_slope, ve_vo2")
  expect_identical(describe_threshold_methods(auto, "en"), "V-slope, VE/VO\u2082")
  auto@vt2_method <- "manual"
  expect_identical(describe_threshold_methods(auto, "en"),
                   "V-slope, VE/VO\u2082 (VT1); manual correction (VT2)")
  expect_match(describe_threshold_methods(auto, "fr"), "(SV2)", fixed = TRUE)
  auto@vt1_method <- "manual"
  expect_identical(describe_threshold_methods(auto, "en"), "manual correction")
  expect_null(describe_threshold_methods(NULL))
})

test_that("the report keeps a lone VT2 and counts the operator's criteria", {
  analysis <- analyze_cpet(read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  ))
  analysis@thresholds <- Thresholds(vt2_vo2 = 4699, vt2_hr = 151, vt2_power = 290,
                                    vt2_method = "end_tidal", confidence = "low")
  values <- function(...) {
    build_template_data(analysis, ReportConfig(language = "fr"),
                        get_report_labels("fr"), NULL, NULL,
                        report_sections = "thresholds", ...)
  }
  data <- values()
  expect_true(data$has_vt_table)
  expect_identical(data$vt1_vo2, "\u2014")
  expect_equal(data$vt2_vo2, 4699)
  expect_identical(data$threshold_confidence, tolower(tr("confidence_low", "fr")))
  expect_match(data$validity_title, "1/3", fixed = TRUE)
  expect_match(values(rpe = 18, lactate = 9)$validity_title, "3/5", fixed = TRUE)
})

test_that("every interactive plot can be converted by plotly", {
  skip_if_not_installed("plotly")
  analysis <- analyze_cpet(read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  ))
  for (f in list(plot_gas_exchange, plot_v_slope, plot_ventilatory_equivalents,
                 plot_heart_rate)) {
    expect_s3_class(suppressWarnings(plotly::ggplotly(f(analysis))), "plotly")
  }
})

test_that("a missing value has no z-score instead of an error", {
  expect_true(is.na(z_score(numeric(0), list(vo2max_typical = 40))$z))
})

test_that("status icons are left to the text beside them", {
  expect_no_match(as.character(status_icon("caution")), "aria-label")
  row <- as.character(metric_row("R\u00b2", "0.86", "caution", "fr"))
  expect_match(row, tr("status_outside_limits", "fr"), fixed = TRUE)
})

test_that("a report accepts thresholds without a stated confidence", {
  analysis <- analyze_cpet(read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  ))
  analysis@thresholds <- Thresholds(vt1_vo2 = 1500, vt2_vo2 = 2400)
  data <- build_template_data(analysis, ReportConfig(language = "en"),
                              get_report_labels("en"), NULL, NULL,
                              report_sections = "thresholds")
  expect_identical(data$threshold_confidence, tolower(tr("confidence_moderate", "en")))
})

test_that("the report gives the verdict of the app on a likely maximal effort", {
  analysis <- analyze_cpet(read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  ))
  # A higher RER adds one criterion without any optional measure.
  analysis@data@breaths$rer <- analysis@data@breaths$rer * 1.2
  for (lang in c("en", "fr")) {
    seen <- character()
    for (rpe in list(NULL, 18)) {
      for (lactate in list(NULL, 9)) {
        verdict <- assess_maximal_criteria(analysis@data, rpe = rpe,
                                           lactate = lactate)@determination
        block <- build_validity_block(analysis, get_report_labels(lang), lang,
                                      rpe = rpe, lactate = lactate)
        expect_identical(
          startsWith(block$validity_title, tr("validity_likely", lang)),
          identical(verdict, "likely_maximal")
        )
        seen <- c(seen, verdict)
      }
    }
    expect_true("likely_maximal" %in% seen)
  }
})

test_that("an impossible effort rating or lactate is an error", {
  expect_null(check_optional_criterion(NA, "rpe", 6, 20))
  expect_null(check_optional_criterion(NULL, "rpe", 6, 20))
  expect_identical(check_optional_criterion(18, "rpe", 6, 20), 18)
  expect_error(check_optional_criterion(25, "rpe", 6, 20), "between 6 and 20")
  expect_error(check_optional_criterion("18", "rpe", 6, 20), "between 6 and 20")
})

test_that("the plain report names a corrected VT2 when VT1 is absent", {
  analysis <- analyze_cpet(read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  ))
  analysis@thresholds <- Thresholds(vt2_vo2 = 4600, vt2_method = "manual")
  text <- paste(readLines(build_udem_plain_template(analysis), encoding = "UTF-8"),
                collapse = "\n")
  expect_match(text, "SV2 : correction manuelle", fixed = TRUE)
  analysis@thresholds <- NULL
  text <- paste(readLines(build_udem_plain_template(analysis), encoding = "UTF-8"),
                collapse = "\n")
  expect_no_match(text, "de d\u00e9tection du SV2", fixed = TRUE)
})

test_that("a plot that holds only a message is marked", {
  analysis <- analyze_cpet(read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  ))
  analysis@z_scores <- NULL
  expect_true(is_placeholder(plot_zscore_strip(analysis)))
  expect_false(is_placeholder(plot_v_slope(analysis)))
})

test_that("the smoothed plots print no formula message in the console", {
  analysis <- analyze_cpet(read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  ))
  file <- withr::local_tempfile(fileext = ".png")
  grDevices::png(file)
  withr::defer(grDevices::dev.off())
  plots <- list(
    plot_ventilatory_indices(analysis),
    plot_threshold_panel(analysis),
    plot_gas_exchange(analysis, smooth = TRUE)
  )
  for (p in plots) {
    said <- testthat::capture_messages(suppressWarnings(print(p)))
    expect_no_match(paste(said, collapse = " "), "geom_smooth", fixed = TRUE)
  }
})
