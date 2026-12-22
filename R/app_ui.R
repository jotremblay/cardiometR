#' Institutional Logos Shown at the Foot of Every Tab
#'
#' @param lang Language code.
#' @return A Shiny tag.
#'
#' @keywords internal
app_footer <- function(lang) {
  shiny::tags$footer(
    class = "app-footer",
    shiny::div(
      class = "app-footer-logos",
      shiny::img(
        src = "cardiometR/Ec-_kinesiologie_-act_-phy_officiel-RVB.png",
        alt = "Universit\u00e9 de Montr\u00e9al, \u00c9cole de kin\u00e9siologie et des sciences de l'activit\u00e9 physique"
      ),
      shiny::img(
        src = "cardiometR/Centre_EPIC_ICM.jpg",
        alt = "Centre \u00c9PIC, Institut de Cardiologie de Montr\u00e9al"
      )
    ),
    shiny::div(
      class = "app-footer-text",
      shiny::div("Laboratoire de physiologie de l'exercice et de bio\u00e9nerg\u00e9tique appliqu\u00e9e (LPEBA)"),
      shiny::div(
        paste0("cardiometR ", utils::packageVersion("cardiometR"), ". "),
        i18n_text("local_data_note", lang)
      )
    )
  )
}


#' Main Application UI
#'
#' @description
#' Builds the main Shiny UI using bslib page_navbar with five tabs:
#' Upload, Configure, Results, Quality, and Report. The last four show a
#' prompt to open a test until a file has been read.
#'
#' @return A Shiny UI definition.
#'
#' @keywords internal
app_ui <- function() {
  lang <- getOption("cardiometR.language", "fr")

  brand_path <- system.file("app/_brand.yml", package = "cardiometR")
  use_brand <- utils::packageVersion("bslib") >= "0.7.0" &&
    nzchar(brand_path) &&
    requireNamespace("brand.yml", quietly = TRUE)
  theme <- if (use_brand) {
    bslib::bs_theme(version = 5, brand = brand_path)
  } else {
    bslib::bs_theme(
      version = 5,
      fg = "#1f2d3d", bg = "#ffffff",
      primary = "#1F6F92", secondary = "#566573",
      success = "#1A7048", info = "#1F6F92",
      warning = "#8A5A00", danger = "#B3261E"
    )
  }

  www_dir <- system.file("app/www", package = "cardiometR")
  app_dep <- htmltools::htmlDependency(
    name = "cardiometr-app",
    version = as.character(utils::packageVersion("cardiometR")),
    src = c(file = www_dir),
    stylesheet = "app.css",
    script = "app.js"
  )

  tab <- function(value, ..., needs_test = TRUE) {
    content <- if (needs_test) requires_test(lang, ...) else shiny::tagList(...)
    bslib::nav_panel(
      title = i18n_text(paste0("nav_", value), lang),
      value = value,
      shiny::div(class = "app-page", content)
    )
  }

  bslib::page_navbar(
    id = "main_navbar",
    title = shiny::div(
      class = "app-brand",
      shiny::span(
        class = "app-brand-mark",
        shiny::img(src = "cardiometR/lpeba_logo.svg", alt = "LPEBA")
      ),
      shiny::span(class = "app-brand-title", "cardiometR")
    ),
    window_title = "cardiometR",
    lang = lang,
    theme = theme,
    fillable = FALSE,
    navbar_options = bslib::navbar_options(bg = "#1f2d3d", theme = "dark"),

    header = shiny::tagList(
      app_dep,
      shiny::tags$head(
        shiny::tags$link(rel = "shortcut icon", type = "image/png",
                         href = "cardiometr_www/favicon.png")
      ),
      # The first tab describes the file itself, so it does not repeat this.
      shiny::conditionalPanel(
        "output.has_test === true && input.main_navbar !== 'upload'",
        shiny::uiOutput("test_header")
      )
    ),
    footer = app_footer(lang),

    tab("upload", mod_upload_ui("upload", lang), needs_test = FALSE),

    tab(
      "configure",
      bslib::layout_columns(
        col_widths = bslib::breakpoints(sm = 12, lg = c(5, 7)),
        fill = FALSE,
        class = "align-items-start",
        mod_participant_ui("participant", lang),
        mod_settings_ui("settings", lang)
      )
    ),

    tab(
      "results",
      mod_results_ui(
        "results", lang,
        plots = mod_plots_ui("plots", lang),
        thresholds = mod_thresholds_ui("thresholds", lang)
      )
    ),

    tab("quality", mod_quality_ui("quality", lang)),

    tab(
      "report",
      mod_report_ui("report", lang,
                    sections = mod_settings_sections_ui("settings", lang))
    ),

    bslib::nav_spacer(),
    bslib::nav_item(
      shiny::div(
        class = "app-toolbar",
        bslib::input_dark_mode(
          id = "dark_mode", mode = "light",
          `data-label` = tr("dark_mode_label", lang),
          `data-i18n-attr` = "data-label:dark_mode_label"
        ),
        shiny::actionButton(
          "lang_switch",
          label = i18n_text("switch_language_short", lang),
          class = "btn-outline-light btn-sm",
          `aria-label` = tr("switch_language", lang),
          `data-i18n-attr` = "aria-label:switch_language"
        )
      )
    )
  )
}
