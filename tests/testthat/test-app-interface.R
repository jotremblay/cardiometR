# Interface: shared components, translation of static text, threshold review,
# and the agreement between what the app shows and what it does.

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
  th <- apply_threshold_override(auto, override = list(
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

test_that("using a method changes only the threshold that the method detected", {
  auto <- Thresholds(vt1_vo2 = 4299, vt1_method = "ve_vo2", vt2_vo2 = 4699,
                     vt2_method = "end_tidal", confidence = "high")
  data <- read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  )
  local_mocked_bindings(
    detect_thresholds = function(x, methods, ...) {
      if (length(methods) > 1) return(auto)
      if (methods == "v_slope") Thresholds(vt1_vo2 = 4121) else Thresholds()
    }
  )
  override <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_thresholds_server,
    args = list(
      language = shiny::reactiveVal("en"),
      averaged_data = shiny::reactive(data),
      settings = shiny::reactive(list(averaging_window = 30,
                                      threshold_methods = c("v_slope", "ve_vo2"))),
      override = override
    ),
    {
      session$setInputs(mode = "auto", vt1_vo2 = 4299, vt2_vo2 = 4699)
      expect_null(override())

      session$setInputs(mode = "compare", keep_method = "v_slope")
      expect_equal(override()$vt1_vo2, 4121)
      expect_identical(override()$vt1_source, "v_slope")
      expect_equal(override()$vt2_vo2, 4699)
      expect_identical(override()$vt2_source, "auto")

      # An untouched slider is not a manual correction.
      session$setInputs(mode = "adjust", vt1_vo2 = 4121, vt2_vo2 = 4699)
      expect_identical(override()$vt1_source, "v_slope")
      session$setInputs(vt2_vo2 = 4799)
      expect_identical(override()$vt2_source, "manual")
      expect_identical(override()$source, "manual")

      session$setInputs(mode = "auto")
      expect_null(override())
    }
  )
})

test_that("opening the sliders does not create an undetected threshold", {
  data <- read_cpet(
    system.file("extdata", "example_cosmed.xlsx", package = "cardiometR"),
    quiet = TRUE
  )
  local_mocked_bindings(detect_thresholds = function(x, ...) Thresholds(vt2_vo2 = 4699))
  override <- shiny::reactiveVal(NULL)
  shiny::testServer(
    mod_thresholds_server,
    args = list(
      language = shiny::reactiveVal("en"),
      averaged_data = shiny::reactive(data),
      settings = shiny::reactive(list(threshold_methods = "end_tidal")),
      override = override
    ),
    {
      session$flushReact()
      start <- placeholder$vt1
      expect_true(has_value(start))
      session$setInputs(mode = "adjust", vt1_vo2 = start, vt2_vo2 = 4699)
      expect_null(override())
      session$setInputs(vt1_vo2 = start + 200)
      expect_equal(override()$vt1_vo2, start + 200)
      expect_identical(override()$vt2_source, "auto")
    }
  )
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
