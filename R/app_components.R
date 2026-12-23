# Shared building blocks for the Shiny interface. Every tab uses these, so a
# number, a status or a notice looks the same wherever it appears.

#' Label Text for the Interface
#'
#' Same as [tr()], with the gas symbols set with a subscript (subscript 2 in VO2).
#' The translation files keep the plain form because the PDF template formats
#' its own symbols.
#'
#' @param key Translation key.
#' @param language Language code ("en" or "fr").
#' @return A character string.
#' @keywords internal
tr_ui <- function(key, language = "en") {
  subscript_gases(tr(key, language))
}

# "VO2" -> "VO\u2082", "PetCO2" -> "PetCO\u2082"
subscript_gases <- function(x) {
  gsub("O2(?![0-9])", "O\u2082", x, perl = TRUE)
}


#' Static Text That Follows the Language Toggle
#'
#' The element carries its translation key. When the language changes, the
#' `set_language` handler in `app.js` replaces the text of every such element,
#' so modules do not have to track the ids of their own labels.
#'
#' @param key Translation key.
#' @param language Language code used for the first render.
#' @param tag Tag function that wraps the text.
#' @param ... Additional attributes for the tag.
#' @return A Shiny tag.
#' @keywords internal
i18n_text <- function(key, language = "en", tag = shiny::span, ...) {
  tag(`data-i18n` = key, ..., tr_ui(key, language))
}


# Every interface label for one language, as sent to the browser.
ui_labels <- function(language) {
  lapply(load_translations(language), function(x) subscript_gases(as.character(x)))
}


# One usable number. Undetected thresholds are NULL, NA or numeric(0).
has_value <- function(x) {
  !is.null(x) && length(x) == 1L && is.finite(x)
}


# One number with a fixed count of decimals, or a dash when it is missing.
fmt_number <- function(x, digits = 1) {
  if (!has_value(x)) return("\u2013")
  sprintf(paste0("%.", digits, "f"), x)
}


# Label followed by a colon. French sets a non-breaking space before it.
with_colon <- function(label, language = "en") {
  paste0(label, if (identical(language, "fr")) "\u00a0:" else ":")
}


# A percentage. French sets a non-breaking space before the sign.
fmt_pct <- function(x, digits = 0, language = "en", signed = FALSE) {
  if (!has_value(x)) return("\u2013")
  paste0(sprintf(paste0("%", if (signed) "+", ".", digits, "f"), x),
         if (identical(language, "fr")) "\u00a0%" else "%")
}


# A percentile never reaches 0 or 100, so the ends are shown as bounds.
fmt_percentile <- function(p) {
  if (!has_value(p)) return("\u2013")
  if (p > 99) return("> 99")
  if (p < 1) return("< 1")
  sprintf("%.0f", p)
}


#' One Measured Value With Its Label
#'
#' @param label Label shown above the value.
#' @param value Formatted value.
#' @param unit Unit, or `NULL`.
#' @param note Optional line under the value.
#' @param info Optional tag placed after the label, such as [info_popover()].
#' @param class Additional classes.
#' @return A Shiny tag.
#' @keywords internal
metric_cell <- function(label, value, unit = NULL, note = NULL, info = NULL,
                        class = NULL) {
  shiny::div(
    class = paste(c("metric", class), collapse = " "),
    shiny::div(class = "metric-label", label, info),
    shiny::div(
      class = "metric-value",
      value,
      if (!is.null(unit) && nzchar(unit)) shiny::span(class = "metric-unit", unit)
    ),
    if (!is.null(note)) shiny::div(class = "metric-note", note)
  )
}


#' Compact List of Values
#'
#' One value per line: label on the left, value and unit on the right, and an
#' optional note under the label.
#'
#' @param ... Lists of `label`, `value`, `unit`, and optionally a note.
#' @return A Shiny tag.
#' @keywords internal
value_list <- function(...) {
  shiny::tags$dl(
    class = "value-list",
    lapply(list(...), function(item) {
      note <- if (length(item) > 3L) item[[4L]]
      shiny::div(
        class = "value-row",
        shiny::tags$dt(
          item[[1L]],
          if (!is.null(note)) shiny::div(class = "value-note", note)
        ),
        shiny::tags$dd(
          item[[2L]],
          if (nzchar(item[[3L]])) shiny::span(class = "metric-unit", item[[3L]])
        )
      )
    })
  )
}


#' Button That Opens an Explanation
#'
#' @param text Explanation.
#' @param title Popover title, also the accessible name of the button.
#' @return A Shiny tag.
#' @keywords internal
info_popover <- function(text, title) {
  bslib::popover(
    shiny::tags$button(
      type = "button", class = "info-button", `aria-label` = title,
      decorative_icon("circle-info")
    ),
    text,
    title = title,
    placement = "bottom"
  )
}


# An icon that a screen reader ignores. shiny::icon() gives it an English name
# ("circle-check icon"), and the text beside it already says the same.
decorative_icon <- function(name, class = NULL) {
  icon <- shiny::icon(name, class = class)
  icon$attribs[c("role", "aria-label")] <- NULL
  icon$attribs[["aria-hidden"]] <- "true"
  icon
}


# Icon for one status. The shape differs as well as the colour, so the status
# is readable without colour vision.
status_icon <- function(status) {
  name <- switch(status,
    ok = "circle-check",
    caution = "triangle-exclamation",
    alert = "circle-xmark",
    "circle-info"
  )
  decorative_icon(name, class = paste0("status-icon status-", status))
}


#' Text With a Status Icon
#'
#' @param status One of "ok", "caution", "alert" or "neutral".
#' @param ... Text or tags.
#' @return A Shiny tag.
#' @keywords internal
status_text <- function(status, ...) {
  shiny::span(
    class = "status-text",
    if (!identical(status, "neutral")) status_icon(status),
    shiny::span(...)
  )
}


#' Message Block
#'
#' @param status One of "ok", "caution", "alert" or "neutral".
#' @param title Main sentence.
#' @param ... Details shown under the title.
#' @param role ARIA role.
#' @return A Shiny tag.
#' @keywords internal
notice <- function(status, title, ..., role = "status") {
  shiny::div(
    class = paste0("notice notice-", status),
    role = role,
    status_icon(status),
    shiny::div(
      class = "notice-body",
      shiny::div(class = "notice-title", title),
      ...
    )
  )
}


#' Button That Opens a Tab
#'
#' Handled in the browser by `app.js`.
#'
#' @param target Tab value, or `"tab:view"` for a view inside a tab.
#' @param ... Button content.
#' @param class Button classes.
#' @return A Shiny tag.
#' @keywords internal
goto_button <- function(target, ..., class = "btn btn-link btn-sm") {
  shiny::tags$button(type = "button", class = class, `data-goto` = target, ...)
}


#' Show Content Only When a Test Is Open
#'
#' Before a file is read, a tab shows one sentence and the button that leads
#' to the file selection, instead of empty cards.
#'
#' @param language Language code.
#' @param ... Tab content.
#' @return A Shiny tag list.
#' @keywords internal
requires_test <- function(language, ...) {
  shiny::tagList(
    shiny::conditionalPanel(
      "output.has_test !== true",
      shiny::div(
        class = "empty-state",
        i18n_text("no_test_title", language, shiny::h1),
        i18n_text("no_test_body", language, shiny::p),
        goto_button("upload", i18n_text("open_test", language),
                    class = "btn btn-primary")
      )
    ),
    shiny::conditionalPanel("output.has_test === true", ...)
  )
}


#' Threshold Scale
#'
#' Places VT1 and VT2 on an axis that runs from 0 to the peak oxygen uptake,
#' and labels each with the heart rate and the power measured at that point.
#'
#' @param thresholds A [Thresholds] object, or `NULL`.
#' @param vo2_peak Peak oxygen uptake in mL/min.
#' @param language Language code.
#' @return A Shiny tag, or `NULL` when no threshold can be placed.
#' @keywords internal
threshold_scale <- function(thresholds, vo2_peak, language = "en") {
  if (is.null(thresholds) || !has_value(vo2_peak) || vo2_peak <= 0) {
    return(NULL)
  }

  read_point <- function(id) {
    vo2 <- S7::prop(thresholds, paste0(id, "_vo2"))
    if (!has_value(vo2)) return(NULL)
    pct <- 100 * vo2 / vo2_peak
    detail <- c(
      if (has_value(hr <- S7::prop(thresholds, paste0(id, "_hr")))) {
        paste(round(hr), tr("unit_bpm", language))
      },
      if (has_value(pw <- S7::prop(thresholds, paste0(id, "_power")))) {
        paste(round(pw), tr("unit_watts", language))
      }
    )
    list(
      id = id,
      name = tr(paste0(id, "_short"), language),
      pct = pct,
      at = min(100, max(0, pct)),
      detail = paste(detail, collapse = ", ")
    )
  }

  points <- Filter(Negate(is.null), lapply(c("vt1", "vt2"), read_point))
  if (length(points) == 0) return(NULL)

  description <- paste(
    vapply(points, function(p) {
      sprintf("%s: %s %s%s", p$name, fmt_pct(p$pct, 0, language),
              tr("of_vo2_peak", language),
              if (nzchar(p$detail)) paste0(", ", p$detail) else "")
    }, character(1)),
    collapse = "; "
  )

  # Zones: below VT1, between the thresholds, above VT2.
  ends <- c(vapply(points, `[[`, numeric(1), "at"), 100)
  starts <- c(0, ends[-length(ends)])
  zone_class <- if (length(points) == 2L) {
    c("low", "middle", "high")
  } else if (identical(points[[1]]$id, "vt1")) {
    c("low", "middle")
  } else {
    c("middle", "high")
  }

  # The labels share one flexible row: each takes the width of its zone. When
  # a zone is narrower than its label, the space between them gives way first,
  # so the labels never overlap.
  spacer <- function(width) {
    shiny::span(style = sprintf("flex: 0 1000 %.2f%%;", max(0, width)))
  }
  label <- function(p, width) {
    shiny::div(
      class = paste0("threshold-label threshold-label-", p$id),
      style = sprintf("flex: 0 1 %.2f%%;", width),
      shiny::div(
        class = "threshold-label-name",
        p$name,
        shiny::span(class = "threshold-label-pct", fmt_pct(p$pct, 0, language))
      ),
      if (nzchar(p$detail)) shiny::div(class = "threshold-label-detail", p$detail)
    )
  }
  by_id <- stats::setNames(points, vapply(points, `[[`, character(1), "id"))
  at <- function(id, default) if (is.null(by_id[[id]])) default else by_id[[id]]$at
  labels <- shiny::tagList(
    if (!is.null(by_id$vt1)) label(by_id$vt1, at("vt1", 0)),
    spacer(at("vt2", 100) - at("vt1", 0)),
    if (!is.null(by_id$vt2)) label(by_id$vt2, 100 - at("vt2", 100))
  )

  shiny::div(
    class = "threshold-scale",
    role = "img",
    `aria-label` = subscript_gases(description),
    shiny::div(class = "threshold-scale-labels", labels),
    shiny::div(
      class = "threshold-scale-axis",
      shiny::div(
        class = "threshold-scale-track",
        mapply(function(from, to, zone) {
          shiny::span(class = paste0("zone-", zone),
                      style = sprintf("width: %.2f%%;", max(0, to - from)))
        }, starts, ends, zone_class, SIMPLIFY = FALSE)
      ),
      lapply(points, function(p) {
        shiny::span(class = "threshold-mark", style = sprintf("left: %.2f%%;", p$at))
      })
    ),
    shiny::div(
      class = "threshold-scale-ends",
      shiny::span("0"),
      shiny::span(tr_ui("vo2_peak_short", language))
    )
  )
}


#' Header That Identifies the Open Test
#'
#' Shown on every tab except the first, so the operator always sees whose
#' test is open and whether the effort was maximal.
#'
#' @param participant A [Participant].
#' @param metadata A [CpetMetadata].
#' @param quality A [QualityAssessment], or `NULL`.
#' @param language Language code.
#' @return A Shiny tag.
#' @keywords internal
test_header <- function(participant, metadata, quality = NULL, language = "en") {
  sex <- switch(participant@sex,
    "M" = tr("male", language), "F" = tr("female", language), tr("other", language)
  )
  facts <- c(
    paste(format_age(participant@age), tr("unit_years", language)),
    tolower(sex),
    paste(format(participant@weight_kg), "kg")
  )

  quality_items <- if (!is.null(quality)) {
    ec <- quality@exercise_criteria
    shiny::tagList(
      goto_button(
        "quality", class = "test-header-status",
        shiny::span(class = "test-header-label", tr("effort_label", language)),
        status_text(effort_status(ec@determination), effort_summary(ec, language))
      ),
      goto_button(
        "quality", class = "test-header-status",
        shiny::span(class = "test-header-label", tr("data_label", language)),
        status_text(
          rating_status(quality@data_quality@overall_rating),
          sprintf("%.0f/100", quality@data_quality@overall_score)
        )
      )
    )
  }

  shiny::div(
    class = "test-header",
    shiny::div(
      class = "test-header-inner",
      shiny::div(
        class = "test-header-identity",
        shiny::h1(class = "test-header-name", participant@name),
        shiny::span(class = "test-header-facts", paste(facts, collapse = ", ")),
        shiny::span(
          class = "test-header-facts",
          sprintf(tr("test_of", language), format(metadata@test_date, "%Y-%m-%d"))
        )
      ),
      shiny::div(
        class = "test-header-side",
        quality_items,
        goto_button("upload", tr("change_test", language),
                    class = "btn btn-outline-secondary btn-sm")
      )
    )
  )
}


# Status for the effort determination.
effort_status <- function(determination) {
  switch(determination,
    maximal = "ok", likely_maximal = "ok", submaximal = "caution", "neutral"
  )
}

# "Submaximal, 1 of 3 criteria met"
effort_summary <- function(criteria, language) {
  paste0(
    tr(paste0("determination_", criteria@determination), language), ", ",
    sprintf(tr("criteria_count", language),
            criteria@criteria_met, criteria@criteria_available)
  )
}

# Status for a quality rating.
rating_status <- function(rating) {
  switch(rating,
    excellent = "ok", good = "ok", acceptable = "caution", poor = "alert", "neutral"
  )
}
