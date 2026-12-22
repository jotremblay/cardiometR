#' Participant Module UI
#'
#' @param id Module namespace ID.
#' @param language Language code ("en" or "fr").
#'
#' @return A Shiny UI element.
#'
#' @keywords internal
mod_participant_ui <- function(id, language = "en") {
  ns <- shiny::NS(id)
  label <- function(key, unit = NULL) {
    shiny::tagList(i18n_text(key, language), if (!is.null(unit)) sprintf(" (%s)", unit))
  }

  # The header fields are always editable: a correction here changes the
  # relative values and the normative z-scores, so it must be one click
  # away, not behind an edit mode.
  shiny::div(
    class = "panel",
    i18n_text("section_patient", language, shiny::h2, class = "panel-title"),
    i18n_text("participant_prefill_note", language, shiny::p, class = "panel-intro"),
    shiny::div(
      class = "field-grid",
      shiny::textInput(ns("name"), label("participant_name"), width = "100%"),
      shiny::textInput(ns("participant_id"), label("participant_id"), width = "100%"),
      shiny::numericInput(ns("age"), label("participant_age"),
                          value = 30, min = 1, max = 120, width = "100%"),
      shiny::selectInput(ns("sex"), label("participant_sex"),
                         choices = stats::setNames(
                           c("M", "F", "O"),
                           c(tr("male", language), tr("female", language), tr("other", language))
                         ), width = "100%"),
      shiny::numericInput(ns("height_cm"), label("participant_height", "cm"),
                          value = 170, min = 50, max = 250, width = "100%"),
      shiny::numericInput(ns("weight_kg"), label("participant_weight", "kg"),
                          value = 70, min = 10, max = 300, width = "100%"),
      shiny::textInput(ns("sport"), label("participant_sport"), width = "100%"),
      shiny::div(
        class = "derived-field",
        shiny::div(class = "control-label", label("bmi", "kg/m\u00b2")),
        shiny::uiOutput(ns("bmi_display"), class = "derived-value")
      )
    ),
    shiny::div(
      class = "panel-section",
      shiny::selectInput(ns("prediction_source"),
                         label = label("prediction_source"),
                         choices = c("Jones et al. (1997)" = "jones",
                                     "Pr\u00e9faut et al." = "prefaut"),
                         width = "100%"),
      i18n_text("prediction_source_help", language, shiny::p, class = "field-help")
    )
  )
}

#' Participant Module Server
#'
#' @param id Module namespace ID.
#' @param language Reactive language value.
#' @param cpet_data Reactive CpetData object from upload module.
#'
#' @return A list with reactive values:
#'   - `participant`: Reactive Participant object with user edits.
#'   - `prediction_source`: Reactive prediction equation source ("jones" or "prefaut").
#'
#' @keywords internal
mod_participant_server <- function(id, language, cpet_data) {
  shiny::moduleServer(id, function(input, output, session) {
    # Labels follow the language in the browser; choices need the server.
    shiny::observeEvent(language(), {
      lang <- language()
      shiny::updateSelectInput(session, "sex",
        choices = stats::setNames(
          c("M", "F", "O"),
          c(tr("male", lang), tr("female", lang), tr("other", lang))
        ),
        selected = input$sex
      )
    }, ignoreInit = TRUE)

    # Pre-fill the form from the COSMED header when a file loads.
    shiny::observeEvent(cpet_data(), {
      data <- cpet_data()
      if (is.null(data)) return()
      p <- data@participant
      shiny::updateTextInput(session, "participant_id", value = p@id)
      shiny::updateTextInput(session, "name", value = p@name)
      shiny::updateNumericInput(session, "age", value = p@age)
      shiny::updateSelectInput(session, "sex", selected = p@sex)
      shiny::updateNumericInput(session, "height_cm", value = p@height_cm)
      shiny::updateNumericInput(session, "weight_kg", value = p@weight_kg)
      shiny::updateTextInput(session, "sport", value = p@sport %||% "")
    })

    # BMI is derived, so it sits in the grid as a read-only cell.
    output$bmi_display <- shiny::renderUI({
      h <- input$height_cm
      w <- input$weight_kg
      if (is.null(h) || is.null(w) || !is.finite(h) || !is.finite(w) || h <= 0) {
        return("\u2013")
      }
      fmt_number(w / (h / 100)^2, 1)
    })

    # The participant object follows the form. A correction reaches the
    # relative values and the z-scores without a save step.
    participant <- shiny::reactive({
      data <- cpet_data()
      if (is.null(data)) return(NULL)
      base <- data@participant
      tryCatch(
        Participant(
          id = if (isTRUE(nzchar(input$participant_id))) input$participant_id else base@id,
          name = if (isTRUE(nzchar(input$name))) input$name else base@name,
          age = as.integer(input$age %||% base@age),
          sex = input$sex %||% base@sex,
          height_cm = input$height_cm %||% base@height_cm,
          weight_kg = input$weight_kg %||% base@weight_kg,
          sport = if (isTRUE(nzchar(input$sport))) input$sport else NULL
        ),
        error = function(e) base
      )
    })

    # Return the participant and prediction_source
    list(
      participant = participant,
      prediction_source = shiny::reactive({
        input$prediction_source %||% "jones"
      })
    )
  })
}
