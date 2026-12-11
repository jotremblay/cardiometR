# Reading CPET data files.
#
# One engine serves every supported metabolic cart. What differs between carts
# lives in the YAML files under inst/dialects, not here. The engine finds the
# data block by looking at the content rather than at fixed positions, so a
# different export configuration of the same cart still reads correctly.
#
# The eight steps are: read the grid, choose a dialect, locate the data block,
# resolve the column names, resolve and convert the units, normalise the value
# vocabularies, read the header block by label, and build the object.


#' Read CPET data from a metabolic cart export
#'
#' Reads breath-by-breath or averaged data from a metabolic cart file and
#' returns a [CpetData] object. The file's layout, column names, and units are
#' worked out from its contents, so exports in different languages, and exports
#' configured with different columns, are all handled.
#'
#' @param file Path to the data file.
#' @param format Format name, such as `"cosmed"`. `NULL` detects it from the
#'   file. See [list_cpet_dialects()].
#' @param sheet Sheet name or number, for spreadsheets. `NULL` uses the sheet
#'   the format expects, falling back to the first one.
#' @param mapping Optional named character vector naming columns explicitly, as
#'   `c("Some Header" = "vo2_ml")`. Overrides the format's own vocabulary. Use
#'   [preview_cpet_columns()] to see the headers a file actually contains.
#' @param units Optional named character vector overriding units, as
#'   `c(vo2_ml = "L/min")`, keyed on the internal column names.
#' @param quiet Suppress the summary printed to the console. Defaults to `TRUE`
#'   outside an interactive session.
#' @param ... Reserved for format-specific arguments.
#'
#' @return A [CpetData] object.
#'
#' @details
#' Values are converted into the units the rest of the package expects: VO2 and
#' VCO2 in mL/min, VE in L/min, time in seconds, speed in km/h, power in watts.
#' Where a file states its units, those are used. Where it does not, the
#' magnitude of the data is used instead, and the choice is reported.
#'
#' Phase labels are translated to `rest`, `warmup`, `exercise` and `recovery`
#' whatever language the file is written in. A label that cannot be recognised
#' becomes `NA` and is reported, rather than being guessed at.
#'
#' @examples
#' file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
#' data <- read_cpet(file, quiet = TRUE)
#' data@participant@name
#'
#' @seealso [preview_cpet_columns()] to inspect a file without importing it,
#'   [list_cpet_dialects()] for the formats available.
#'
#' @export
read_cpet <- function(file,
                      format = NULL,
                      sheet = NULL,
                      mapping = NULL,
                      units = NULL,
                      quiet = !rlang::is_interactive(),
                      ...) {
  if (!file.exists(file)) {
    cli::cli_abort("File not found: {.file {file}}")
  }

  imported <- import_cpet_file(
    file = file, format = format, sheet = sheet,
    mapping = mapping, units = units
  )

  if (!quiet) {
    print(imported$report)
  }

  imported$data
}


#' Read a COSMED Omnia or Quark CPET export
#'
#' A convenience wrapper around [read_cpet()] for COSMED files.
#'
#' @inheritParams read_cpet
#' @param sheet Sheet name or number. `NULL` finds the data sheet whatever the
#'   export language calls it, so both `Data` and `Donnees` are handled.
#'
#' @return A [CpetData] object.
#'
#' @examples
#' file <- system.file("extdata", "example_cosmed.xlsx", package = "cardiometR")
#' read_cosmed(file)
#'
#' @export
read_cosmed <- function(file, sheet = NULL, ...) {
  read_cpet(file, format = "cosmed", sheet = sheet, ...)
}


#' Run the import pipeline
#'
#' @inheritParams read_cpet
#'
#' @return A list with `data` (a [CpetData]) and `report` (a list describing
#'   what the import did).
#'
#' @keywords internal
import_cpet_file <- function(file, format = NULL, sheet = NULL,
                             mapping = NULL, units = NULL) {
  detected <- detect_cpet_format(file, sheet = sheet, format = format)
  dialect <- detected$dialect
  raw <- detected$raw

  location <- locate_data_block(
    raw$grid, dialect$lookup, dialect$required,
    max_scan = dialect$layout$data$max_scan_rows %||% 30L
  )

  headers <- raw$grid[location$header_row, location$data_cols]
  resolved <- resolve_columns(headers, dialect$lookup,
                              ignore = dialect$ignore,
                              ignore_patterns = dialect$ignore_patterns,
                              user_mapping = mapping)

  declared <- if (is.na(location$units_row)) {
    rep(NA_character_, length(headers))
  } else {
    parse_unit(raw$grid[location$units_row, location$data_cols])
  }

  extracted <- extract_breaths(
    grid = raw$grid, location = location, resolved = resolved,
    declared_units = declared, dialect = dialect, user_units = units
  )

  vocab <- normalize_breath_vocabularies(extracted$breaths, dialect)
  breaths <- vocab$breaths

  header_block <- fill_from_positions(
    scan_label_block(raw$grid, raw$typed, dialect),
    raw$grid, raw$typed, dialect, location = location
  )
  header_block <- extract_env_medians(
    header_block = header_block,
    grid = raw$grid,
    location = location
  )

  events <- extract_events_table(
    breaths = breaths,
    grid = raw$grid,
    location = location
  )

  participant <- build_participant(header_block, dialect)
  metadata <- build_metadata(header_block, dialect, device_label = dialect$label)

  breath_type <- detect_data_type(breaths)

  report <- CpetImportReport(
    file = file,
    dialect = dialect$name,
    dialect_label = dialect$label,
    dialect_score = as.numeric(detected$score),
    dialect_why = detected$why,
    sheet = as.character(raw$sheet %||% NA_character_),
    layout = location,
    columns = extracted$columns,
    unknown = resolved$unknown,
    ignored = resolved$ignored,
    conflicts = resolved$conflicts,
    suggestions = resolved$suggestions,
    vocab = vocab$table,
    metadata = header_block$provenance,
    warnings = c(extracted$warnings, vocab$warnings,
                 participant$warnings, metadata$warnings)
  )

  data <- CpetData(
    participant = participant$value,
    metadata = metadata$value,
    breaths = breaths,
    stages = NULL,
    is_averaged = breath_type$is_averaged,
    averaging_window = breath_type$averaging_window,
    import_report = report,
    events = events
  )

  list(data = data, report = report)
}


#' Choose the dialect for a file
#'
#' Reads a preview of the file, scores every available dialect against it, and
#' returns the best match together with the grid it already read, so the file
#' is not opened twice.
#'
#' @inheritParams read_cpet
#'
#' @return A list with `dialect`, `raw`, `score` and `why`.
#'
#' @keywords internal
detect_cpet_format <- function(file, sheet = NULL, format = NULL) {
  sig <- detect_file_signature(file)
  extension <- tolower(tools::file_ext(file))
  eff_extension <- if (identical(sig, "delimited") && extension %in% c("xlsx", "xls")) {
    "csv"
  } else {
    extension
  }

  read_with <- function(dialect) {
    target <- sheet
    if (is.null(target) && sig %in% c("xlsx", "xls") &&
        length(dialect$sheet) > 0) {
      available <- readxl::excel_sheets(file)
      preferred <- unlist(dialect$sheet)
      hit <- preferred[norm_key(preferred) %in% norm_key(available)]
      if (length(hit) > 0) {
        target <- available[[which(norm_key(available) == norm_key(hit[[1L]]))[[1L]]]]
      }
    }
    read_raw_grid(file, sheet = target)
  }

  if (!is.null(format)) {
    dialect <- load_dialect(format)
    return(list(dialect = dialect, raw = read_with(dialect),
                score = NA_real_, why = "format given by the caller"))
  }

  names_available <- names(find_dialect_files())
  if (length(names_available) == 0) {
    cli::cli_abort("No import formats are installed.")
  }

  sheet_names <- if (sig %in% c("xlsx", "xls")) {
    tryCatch(readxl::excel_sheets(file), error = function(e) character())
  } else {
    character()
  }

  best <- NULL
  for (name in names_available) {
    dialect <- load_dialect(name)
    raw <- tryCatch(read_with(dialect), error = function(e) NULL)
    if (is.null(raw)) next

    header_candidates <- as.character(
      raw$grid[seq_len(min(25L, nrow(raw$grid))), , drop = FALSE]
    )
    scored <- score_dialect(dialect, list(
      extension = eff_extension,
      sheet_names = sheet_names,
      grid = raw$grid,
      header_candidates = header_candidates
    ))
    if (is.null(best) || scored$score > best$score) {
      best <- list(dialect = dialect, raw = raw,
                   score = scored$score, why = scored$why)
    }
  }

  if (is.null(best)) {
    cli::cli_abort(c(
      "Could not read {.file {basename(file)}} with any known format.",
      "i" = "Formats available: {.val {names_available}}."
    ))
  }
  if (length(best$why) == 0) {
    best$why <- "no format matched strongly; used the best available"
  }
  best$why <- paste(best$why, collapse = "; ")
  best
}


#' Pull the data block out of the grid and put it in canonical units
#'
#' @keywords internal
#' @noRd
extract_breaths <- function(grid, location, resolved, declared_units,
                            dialect, user_units = NULL) {
  rows <- seq.int(location$data_row, nrow(grid))
  block <- grid[rows, location$data_cols, drop = FALSE]

  canonical <- unname(resolved$mapping)
  inline <- unname(resolved$inline_units)
  source_names <- names(resolved$mapping)

  columns <- list()
  values <- list()
  warnings <- character()

  for (j in seq_along(canonical)) {
    target <- canonical[[j]]
    if (is.na(target)) {
      columns[[length(columns) + 1L]] <- data.frame(
        source = source_names[[j]], canonical = NA_character_,
        unit_from = NA_character_, unit_to = NA_character_,
        factor = NA_real_, unit_source = NA_character_,
        status = if (source_names[[j]] %in% resolved$ignored) "ignored" else "unrecognised",
        stringsAsFactors = FALSE
      )
      next
    }

    raw_values <- block[, j]

    if (target %in% dialect$text_columns) {
      values[[target]] <- trimws(as.character(raw_values))
      columns[[length(columns) + 1L]] <- data.frame(
        source = source_names[[j]], canonical = target,
        unit_from = NA_character_, unit_to = NA_character_,
        factor = NA_real_, unit_source = "text", status = "mapped",
        stringsAsFactors = FALSE
      )
      next
    }

    numeric_values <- if (identical(target, "time_s")) {
      as_seconds(raw_values)
    } else {
      as_numeric_loose(raw_values)
    }

    resolution <- resolve_unit(
      values = numeric_values, canonical = target,
      declared = declared_units[[j]], inline = inline[[j]],
      dialect = dialect, user_units = user_units
    )
    converted <- convert_unit(numeric_values, target,
                              from = resolution$unit, source = resolution$source)
    col_vals <- converted$values

    if (identical(target, "time_s")) {
      hmin_fix <- repair_excel_hmin_time(col_vals)
      col_vals <- hmin_fix$time_s
      if (!is.null(hmin_fix$warning)) {
        warnings <- c(warnings, hmin_fix$warning)
      }
      acc_fix <- accumulate_restarted_time(col_vals)
      col_vals <- acc_fix$time_s
      if (!is.null(acc_fix$warning)) {
        warnings <- c(warnings, acc_fix$warning)
      }
    }

    values[[target]] <- col_vals
    if (!is.na(resolution$note)) {
      warnings <- c(warnings, resolution$note)
    }
    columns[[length(columns) + 1L]] <- data.frame(
      source = source_names[[j]], canonical = target,
      unit_from = converted$from %||% NA_character_,
      unit_to = converted$to %||% NA_character_,
      factor = converted$factor, unit_source = converted$source,
      status = "mapped", stringsAsFactors = FALSE
    )
  }

  breaths <- tibble::as_tibble(values)

  missing_required <- setdiff(dialect$required, names(breaths))
  if (length(missing_required) > 0) {
    cli::cli_abort(c(
      "This file is missing data cardiometR needs: {.field {missing_required}}.",
      "i" = "Recognised: {.field {intersect(dialect$required, names(breaths))}}.",
      "i" = "Run {.fn preview_cpet_columns} to see the file's own column names, \\
             then pass {.arg mapping} to match them up."
    ), class = "cardiometr_missing_required")
  }

  present <- intersect(dialect$required, names(breaths))
  keep <- Reduce(`&`, lapply(present, function(col) !is.na(breaths[[col]])))
  breaths <- breaths[keep, , drop = FALSE]

  if (nrow(breaths) == 0) {
    cli::cli_abort(c(
      "Every data row was discarded because a required value was missing.",
      "i" = "Check the units row and the first data row of the file."
    ), class = "cardiometr_no_data")
  }

  # Required columns first, then the rest in a stable order. Anything not in
  # the units table, such as the text columns, keeps its place at the end
  # rather than being dropped.
  preferred <- c(dialect$required,
                 setdiff(names(.canonical_units), dialect$required))
  ordered <- c(intersect(preferred, names(breaths)),
               setdiff(names(breaths), preferred))
  breaths <- breaths[, ordered, drop = FALSE]

  # Phase is kept even when partly unrecognised, because it carries meaning
  # the analysis needs. An empty event-marker column carries none.
  breaths <- drop_empty_columns(breaths, protect = c(dialect$required, "phase"))

  list(
    breaths = breaths,
    columns = do.call(rbind, columns),
    warnings = warnings
  )
}


#' Decide which unit a column's values are in
#'
#' Priority, highest first: an explicit override, the file's units row, a unit
#' written into the header itself, the magnitude of the data, and finally
#' whatever the format declares.
#'
#' Time is the exception. COSMED labels its time column as seconds while
#' storing Excel day fractions, so for time the magnitude wins: a whole test
#' spanning less than two units cannot be seconds.
#'
#' @keywords internal
#' @noRd
resolve_unit <- function(values, canonical, declared, inline, dialect,
                         user_units = NULL) {
  none <- NA_character_
  note <- NA_character_

  if (!is.null(user_units) && canonical %in% names(user_units)) {
    return(list(unit = parse_unit(user_units[[canonical]]),
                source = "user", note = none))
  }

  inline_unit <- if (is.na(inline)) NA_character_ else parse_unit(inline)
  stated <- if (!is.na(declared)) declared else inline_unit
  stated_source <- if (!is.na(declared)) "declared" else "inline"

  guess <- infer_unit_from_magnitude(values, canonical)

  if (identical(canonical, "time_s") && identical(guess$unit, "day") &&
      (is.na(stated) || identical(stated, "s"))) {
    return(list(unit = "day", source = "heuristic", note = none))
  }

  if (!is.na(stated)) {
    if (identical(guess$confidence, "high") && !is.na(guess$unit) &&
        guess$unit != stated) {
      note <- sprintf(
        "%s: the file says %s but the values look like %s (%s). Kept %s.",
        canonical, stated, guess$unit, guess$note, stated
      )
    }
    return(list(unit = stated, source = stated_source, note = note))
  }

  if (!is.na(guess$unit) && guess$confidence %in% c("high", "low")) {
    if (identical(guess$confidence, "low")) {
      note <- sprintf("%s: no unit given; assumed %s (%s).",
                      canonical, guess$unit,
                      guess$note %||% "from the size of the values")
    }
    return(list(unit = guess$unit, source = "heuristic", note = note))
  }

  fallback <- if (canonical %in% names(dialect$declared_units)) {
    unname(dialect$declared_units[[canonical]])
  } else {
    NA_character_
  }
  list(unit = if (is.na(fallback)) none else parse_unit(fallback),
       source = "assumed", note = none)
}


#' Translate phase labels into the canonical vocabulary
#'
#' @keywords internal
#' @noRd
normalize_breath_vocabularies <- function(breaths, dialect) {
  table <- NULL
  warnings <- character()

  if ("phase" %in% names(breaths)) {
    mapped <- normalize_phase(breaths$phase, vocab = dialect$phase_vocab)
    breaths$phase <- mapped$values
    table <- mapped$table
    if (length(mapped$unmapped) > 0) {
      warnings <- c(warnings, sprintf(
        "Phase label%s %s could not be recognised, so those rows are unclassified.",
        if (length(mapped$unmapped) > 1) "s" else "",
        paste(sQuote(mapped$unmapped), collapse = ", ")
      ))
    }
  }

  list(breaths = breaths, table = table, warnings = warnings)
}


#' @keywords internal
#' @noRd
build_participant <- function(header_block, dialect) {
  found <- header_block$values
  warnings <- character()

  first_name <- as.character(found$first_name %||% "")
  last_name <- as.character(found$last_name %||% "")
  name <- trimws(paste(first_name, last_name))
  if (!nzchar(name)) {
    name <- "Unknown"
  }

  age <- as_measurement(found$age, range = c(0, 120))
  height <- as_measurement(found$height_cm, "height_cm", range = c(50, 250))
  weight <- as_measurement(found$weight_kg, "weight_kg", range = c(10, 300))

  if (is.na(age)) {
    warnings <- c(warnings, "Age was not found or is out of range; used 30.")
    age <- 30
  }
  if (is.na(height)) {
    warnings <- c(warnings, "Height was not found or is out of range; used 170 cm.")
    height <- 170
  }
  if (is.na(weight)) {
    warnings <- c(warnings, "Weight was not found or is out of range; used 70 kg.")
    weight <- 70
  }

  value <- Participant(
    id = as.character(found$participant_id %||% "Unknown"),
    name = name,
    age = age,
    sex = normalize_sex(found$sex, vocab = dialect$sex_vocab),
    height_cm = height,
    weight_kg = weight,
    sport = NULL,
    date_of_birth = as_test_date(found$date_of_birth)
  )
  list(value = value, warnings = warnings)
}


#' @keywords internal
#' @noRd
build_metadata <- function(header_block, dialect, device_label) {
  found <- header_block$values
  warnings <- character()

  test_date <- as_test_date(found$test_date)
  if (is.null(test_date)) {
    warnings <- c(warnings,
                  "The test date could not be read, so today's date was used.")
    test_date <- Sys.Date()
  }

  ergometer <- as.character(found$ergometer %||% "")
  protocol <- as.character(found$protocol %||% "Unknown")
  device <- if (nzchar(ergometer)) {
    paste(device_label, "-", ergometer)
  } else {
    device_label
  }

  modality <- detect_modality_from_text(
    c(protocol, ergometer), patterns = dialect$modality_patterns
  )

  value <- CpetMetadata(
    test_date = test_date,
    device = device,
    protocol = protocol,
    calibration_date = NULL,
    temperature_c = or_null(as_measurement(found$temperature_c, range = c(10, 40))),
    pressure_mmhg = or_null(as_measurement(found$pressure_mmhg, range = c(600, 900))),
    humidity_pct = or_null(as_measurement(found$humidity_pct, range = c(0, 100))),
    technician = NULL,
    modality = if (is.na(modality)) NULL else modality
  )
  list(value = value, warnings = warnings)
}


#' Print a summary of what an import did
#'
#' @param x A [CpetImportReport].
#' @param ... Unused.
#'
#' @return Invisibly, `x`.
#'
#' @name print.CpetImportReport
#' @usage NULL
#' @keywords internal
method(print, CpetImportReport) <- function(x, ...) {
  cli::cli_h1("CPET import")
  cli::cli_dl(c(
    "File" = basename(x@file),
    "Format" = x@dialect_label,
    "Sheet" = if (is.na(x@sheet)) "-" else x@sheet,
    "Layout" = "header row {x@layout$header_row}, data from row \\
                {x@layout$data_row}"
  ))

  mapped <- x@columns[x@columns$status == "mapped", , drop = FALSE]
  cli::cli_alert_success("{nrow(mapped)} column{?s} recognised")

  converted <- mapped[!is.na(mapped$factor) & mapped$factor != 1, , drop = FALSE]
  if (nrow(converted) > 0) {
    cli::cli_h3("Units converted")
    for (i in seq_len(nrow(converted))) {
      row <- converted[i, ]
      cli::cli_li("{.val {row$source}} to {.field {row$canonical}}: \\
                   {row$unit_from} to {row$unit_to}, \\
                   x{signif(row$factor, 6)}")
    }
  }

  if (!is.null(x@vocab) && nrow(x@vocab) > 0) {
    cli::cli_h3("Phase labels")
    for (i in seq_len(nrow(x@vocab))) {
      row <- x@vocab[i, ]
      cli::cli_li("{.val {row$raw}} to \\
                   {.val {row$canonical %||% 'unrecognised'}} \\
                   ({row$n} row{?s})")
    }
  }

  if (length(x@unknown) > 0) {
    cli::cli_h3("Not recognised, and left out")
    cli::cli_ul(x@unknown)
    for (name in names(x@suggestions)) {
      cli::cli_alert_info("{.val {name}}: did you mean \\
                           {.val {x@suggestions[[name]]}}?")
    }
  }

  if (nrow(x@conflicts) > 0) {
    for (i in seq_len(nrow(x@conflicts))) {
      row <- x@conflicts[i, ]
      cli::cli_alert_warning("{.field {row$canonical}}: kept {.val {row$kept}}, \\
                              left out {.val {row$dropped}}")
    }
  }

  for (warning in x@warnings) {
    cli::cli_alert_warning(warning)
  }

  invisible(x)
}


#' Detect whether data is breath-by-breath or already averaged
#'
#' @param breaths A data frame of breath data.
#'
#' @return A list with `is_averaged` and `averaging_window`.
#'
#' @keywords internal
detect_data_type <- function(breaths) {
  if (nrow(breaths) < 10 || !"time_s" %in% names(breaths)) {
    return(list(is_averaged = FALSE, averaging_window = NULL))
  }

  intervals <- diff(breaths$time_s)
  intervals <- intervals[intervals > 0 & intervals < 60]

  if (length(intervals) < 5) {
    return(list(is_averaged = FALSE, averaging_window = NULL))
  }

  median_interval <- stats::median(intervals)
  cv <- stats::sd(intervals) / mean(intervals)

  common_windows <- c(5, 10, 15, 20, 30)
  matched_window <- common_windows[which.min(abs(common_windows - median_interval))]

  if (cv < 0.05 && abs(median_interval - matched_window) < 1) {
    list(is_averaged = TRUE, averaging_window = matched_window)
  } else {
    list(is_averaged = FALSE, averaging_window = NULL)
  }
}


#' Extract Environmental Condition Medians From Breath Columns
#'
#' @keywords internal
extract_env_medians <- function(header_block, grid, location) {
  headers <- trimws(as.character(grid[location$header_row, location$data_cols]))
  keys <- norm_key(split_header(headers)$base)
  rows <- seq.int(location$data_row, nrow(grid))

  specs <- list(
    temperature_c = list(
      aliases = c("ambtemp", "tempamb", "ambienttemperature", "temperatureambiante"),
      range = c(10, 40)
    ),
    pressure_mmhg = list(
      aliases = c("pb", "analyzpress", "pressanalyseur", "pamb", "barometricpressure", "pressionbarometrique"),
      range = c(600, 900)
    ),
    humidity_pct = list(
      aliases = c("rhamb", "hramb", "ambientrelativehumidity", "humiditeambiante"),
      range = c(0, 100)
    )
  )

  for (field in names(specs)) {
    if (!is.null(header_block$values[[field]])) next
    hit <- which(keys %in% specs[[field]]$aliases)
    if (length(hit) == 0L) next
    col_idx <- location$data_cols[hit[1L]]
    vals <- as_numeric_loose(grid[rows, col_idx])
    vals <- vals[is.finite(vals)]
    if (length(vals) == 0L) next
    med <- stats::median(vals)
    if (identical(field, "pressure_mmhg")) {
      if (med > 900 && med <= 1200) med <- med * 0.7500617
      else if (med >= 80 && med <= 120) med <- med * 7.500617
    }
    rng <- specs[[field]]$range
    if (is.finite(med) && med >= rng[1L] && med <= rng[2L]) {
      header_block$values[[field]] <- med
      header_block$provenance <- rbind(
        header_block$provenance,
        data.frame(
          field = field,
          label = headers[hit[1L]],
          row = location$data_row,
          col = col_idx,
          source = "tabular_median",
          stringsAsFactors = FALSE
        )
      )
    }
  }
  header_block
}


#' Extract Inline and Post-Table Event Markers
#'
#' @keywords internal
extract_events_table <- function(breaths, grid, location) {
  ev_list <- list()

  if ("marker" %in% names(breaths) && "time_s" %in% names(breaths)) {
    m_txt <- trimws(as.character(breaths$marker))
    keep <- !is.na(m_txt) & nzchar(m_txt) & !m_txt %in% c("-", "--", "---") & is.finite(breaths$time_s)
    if (any(keep)) {
      ev_list[[length(ev_list) + 1L]] <- tibble::tibble(
        time_s = breaths$time_s[keep],
        label = m_txt[keep],
        source = "inline"
      )
    }
  }

  # Check rows after the main numeric data block for post-table event logs
  if (nrow(grid) > location$data_row) {
    tail_rows <- seq.int(location$data_row, nrow(grid))
    block <- grid[tail_rows, location$data_cols, drop = FALSE]
    non_empty_counts <- apply(block, 1L, function(r) sum(!is.na(r) & nzchar(trimws(r))))
    numeric_counts <- apply(block, 1L, function(r) {
      v <- trimws(r)
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v) == 0L) return(0L)
      sum(!is.na(suppressWarnings(as_numeric_loose(v))))
    })
    # Identify a trailing section where sparse rows carry timestamp + text event
    max_num <- max(numeric_counts, 0L)
    if (max_num >= 3L) {
      last_data_pos <- max(which(numeric_counts >= max(3L, floor(max_num * 0.5))))
      if (last_data_pos < length(tail_rows)) {
        post_idx <- seq.int(last_data_pos + 1L, length(tail_rows))
        for (idx in post_idx) {
          cells <- trimws(as.character(block[idx, ]))
          cells <- cells[!is.na(cells) & nzchar(cells)]
          if (length(cells) < 2L) next
          t_try <- suppressWarnings(as_seconds(cells[1L]))
          if (is.finite(t_try)) {
            ev_list[[length(ev_list) + 1L]] <- tibble::tibble(
              time_s = as.numeric(t_try),
              label = paste(cells[-1L], collapse = " | "),
              source = "post_table"
            )
          }
        }
      }
    }
  }

  if (length(ev_list) == 0L) {
    return(NULL)
  }
  dplyr::bind_rows(ev_list)
}
