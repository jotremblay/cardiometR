#' Main Application Server
#'
#' @description
#' Main server function that coordinates all modules and manages
#' the reactive language state.
#'
#' @param input Shiny input object.
#' @param output Shiny output object.
#' @param session Shiny session object.
#'
#' @keywords internal
app_server <- function(input, output, session) {

  # Reactive language state
  language <- shiny::reactiveVal(getOption("cardiometR.language", "fr"))

  # Static text is replaced in the browser (see app.js); modules only update
  # the content they render themselves and the choices of their dropdowns.
  shiny::observeEvent(input$lang_switch, {
    new_lang <- if (language() == "en") "fr" else "en"
    language(new_lang)
    session$sendCustomMessage("set_language", list(
      language = new_lang,
      labels = ui_labels(new_lang)
    ))
  })

  # ---- Module: Upload ----
  # Returns: list(cpet_data = reactive(), validation = reactive())
  upload_result <- mod_upload_server("upload", language)

  # Tabs other than the first stay on their prompt until this is TRUE.
  output$has_test <- shiny::reactive(!is.null(upload_result$cpet_data()))
  shiny::outputOptions(output, "has_test", suspendWhenHidden = FALSE)

  # ---- Module: Participant ----
  # Returns: list(participant = reactive())
  participant_result <- mod_participant_server(
    "participant",
    language,
    cpet_data = upload_result$cpet_data
  )

  # ---- Module: Settings ----
  # Returns: list(settings = reactive())
  settings_result <- mod_settings_server(
    "settings", language,
    cpet_data = upload_result$cpet_data
  )

  # Reactive: dark-mode flag for plots (TRUE when bslib input_dark_mode == "dark")
  dark_mode <- shiny::reactive({
    isTRUE(input$dark_mode == "dark")
  })

  # The operator's manual threshold correction. The review module writes
  # it, the results module reads it; keeping it here avoids a loop
  # between the two.
  threshold_override <- shiny::reactiveVal(NULL)

  # ---- Module: Results ----
  # Returns: list(analysis = reactive())
  results_result <- mod_results_server(
    "results",
    language,
    cpet_data = upload_result$cpet_data,
    participant = participant_result$participant,
    settings = settings_result$settings,
    prediction_source = participant_result$prediction_source,
    dark_mode = dark_mode,
    threshold_override = threshold_override
  )

  # ---- Module: Threshold review ----
  mod_thresholds_server(
    "thresholds",
    language,
    averaged_data = results_result$averaged_data,
    settings = settings_result$settings,
    override = threshold_override,
    dark_mode = dark_mode,
    test = upload_result$cpet_data
  )

  # ---- Module: Plots ----
  # Display only, no return value
  mod_plots_server(
    "plots",
    language,
    analysis = results_result$analysis,
    settings = settings_result$settings,
    dark_mode = dark_mode,
    test = upload_result$cpet_data
  )

  # ---- Module: Quality ----
  # Returns: list(quality = reactive())
  quality_result <- mod_quality_server(
    "quality",
    language,
    cpet_data = upload_result$cpet_data,
    analysis = results_result$analysis,
    dark_mode = dark_mode,
    participant = participant_result$participant,
    settings = settings_result$settings
  )

  # ---- Module: Report ----
  # Handles PDF generation
  mod_report_server(
    "report",
    language,
    analysis = results_result$analysis,
    settings = settings_result$settings,
    rpe = quality_result$rpe,
    lactate = quality_result$lactate,
    test = upload_result$cpet_data
  )

  # Whose test is open, and whether it can be read as maximal.
  output$test_header <- shiny::renderUI({
    data <- upload_result$cpet_data()
    shiny::req(data)
    test_header(
      participant = participant_result$participant() %||% data@participant,
      metadata = data@metadata,
      quality = tryCatch(quality_result$quality(), error = function(e) NULL),
      language = language()
    )
  })
}
