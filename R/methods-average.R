# S7 Methods for Data Averaging

#' Get Numeric Column Names
#'
#' @param df Data frame to inspect
#' @param exclude Column names to exclude
#' @return Character vector of numeric column names
#' @keywords internal
get_numeric_cols <- function(df, exclude = NULL) {

  cols <- names(df)[vapply(df, is.numeric, logical(1))]
  if (!is.null(exclude)) setdiff(cols, exclude) else cols
}

#' @name average
#' @rdname average
#' @export
#' @usage NULL
method(average, CpetData) <- function(x,
                                       method = c("time", "breath", "rolling"),
                                       window = 30,
                                       bin_align = c("floor", "round", "ceiling"),
                                       exclude_outliers = TRUE,
                                       ...) {
  method <- match.arg(method)
  bin_align <- match.arg(bin_align)

  if (isTRUE(x@is_averaged)) {
    cli::cli_warn("Data is already averaged (window: {x@averaging_window}s). Re-averaging.")
  }

  breaths_in <- x@breaths
  if (isTRUE(exclude_outliers) && "outlier" %in% names(breaths_in)) {
    breaths_in <- breaths_in[is.na(breaths_in$outlier) | !breaths_in$outlier, , drop = FALSE]
  }

  averaged_breaths <- switch(method,
    time = average_by_time(breaths_in, window, bin_align = bin_align),
    breath = average_by_breath(breaths_in, window),
    rolling = average_rolling(breaths_in, window)
  )

  # Return new CpetData with averaged data
  CpetData(
    participant = x@participant,
    metadata = x@metadata,
    breaths = averaged_breaths,
    stages = x@stages,
    is_averaged = TRUE,
    averaging_window = window,
    import_report = x@import_report,
    excluded_rows = x@excluded_rows,
    events = x@events
  )
}


#' @name average
#' @rdname average
#' @export
#' @usage NULL
method(average, S7::class_list) <- function(x,
                                            method = c("ensemble"),
                                            onset_s = NULL,
                                            interval_s = 1,
                                            clean = FALSE,
                                            sd_threshold = 3,
                                            ...) {
  method <- match.arg(method)
  if (length(x) == 0L || !all(vapply(x, function(el) S7::S7_inherits(el, CpetData), logical(1)))) {
    cli::cli_abort("{.arg x} must be a non-empty list of {.cls CpetData} objects.")
  }

  n_tr <- length(x)
  onsets <- if (is.null(onset_s)) {
    vapply(x, function(tr_obj) infer_transition_onset(tr_obj@breaths), numeric(1))
  } else if (length(onset_s) == 1L) {
    rep(as.numeric(onset_s), n_tr)
  } else if (length(onset_s) == n_tr) {
    as.numeric(onset_s)
  } else {
    cli::cli_abort("{.arg onset_s} must be NULL, length 1, or match {.code length(x)}.")
  }

  interp_list <- lapply(seq_len(n_tr), function(i) {
    tr_obj <- x[[i]]
    if (isTRUE(clean)) {
      tr_obj <- clean_breaths(tr_obj, method = "model", sd_threshold = sd_threshold,
                              onset_s = onsets[[i]], remove = TRUE)
    }
    df <- tr_obj@breaths
    df$time_s <- df$time_s - onsets[[i]]
    # Ensure strictly non-decreasing time_s after alignment
    df <- df[order(df$time_s), , drop = FALSE]
    shifted <- CpetData(
      participant = tr_obj@participant,
      metadata = tr_obj@metadata,
      breaths = df,
      is_averaged = tr_obj@is_averaged,
      averaging_window = tr_obj@averaging_window
    )
    interpolate_breaths(shifted, interval_s = interval_s)@breaths
  })

  # Align over overlapping time grid across transitions
  min_t <- max(vapply(interp_list, function(d) min(d$time_s, na.rm = TRUE), numeric(1)))
  max_t <- min(vapply(interp_list, function(d) max(d$time_s, na.rm = TRUE), numeric(1)))

  combined <- dplyr::bind_rows(interp_list)
  if (is.finite(min_t) && is.finite(max_t) && max_t > min_t) {
    combined <- combined |> dplyr::filter(.data$time_s >= min_t, .data$time_s <= max_t)
  }

  num_cols <- get_numeric_cols(combined, "time_s")
  char_cols <- names(combined)[vapply(combined, is.character, logical(1))]

  ensemble_df <- combined |>
    dplyr::group_by(.data$time_s) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(num_cols), ~ mean(.x, na.rm = TRUE)),
      dplyr::across(dplyr::all_of(char_cols), ~ dplyr::first(stats::na.omit(.x))),
      n_transitions = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$time_s)

  first_obj <- x[[1L]]
  CpetData(
    participant = first_obj@participant,
    metadata = first_obj@metadata,
    breaths = ensemble_df,
    is_averaged = TRUE,
    averaging_window = interval_s
  )
}


#' Average Breaths by Time Windows
#'
#' Divides data into fixed time windows and calculates mean values.
#'
#' @param breaths Breath-by-breath data tibble
#' @param window Window size in seconds
#' @return Averaged tibble with one row per time window
#' @keywords internal
average_by_time <- function(breaths, window, bin_align = c("floor", "round", "ceiling")) {
  bin_align <- match.arg(bin_align)
  # Create time bins
  breaths <- breaths |>
    dplyr::mutate(
      time_bin = switch(bin_align,
        floor = floor(time_s / window) * window + window / 2,
        round = round(time_s / window) * window,
        ceiling = ceiling(time_s / window) * window
      )
    )

  numeric_cols <- get_numeric_cols(breaths, c("time_s", "time_bin"))

  # Group by time bin and calculate means
  breaths |>
    dplyr::group_by(time_bin) |>
    dplyr::summarise(
      time_s = mean(time_s, na.rm = TRUE),
      dplyr::across(
        dplyr::all_of(numeric_cols),
        ~ mean(.x, na.rm = TRUE)
      ),
      # Keep first non-NA value for character columns
      dplyr::across(
        dplyr::where(is.character),
        ~ dplyr::first(stats::na.omit(.x))
      ),
      n_breaths = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::select(-time_bin) |>
    dplyr::arrange(time_s)
}


#' Average Breaths by Fixed Number of Breaths
#'
#' Groups consecutive breaths and calculates mean values.
#'
#' @param breaths Breath-by-breath data tibble
#' @param window Number of breaths per average
#' @return Averaged tibble
#' @keywords internal
average_by_breath <- function(breaths, window) {
  n_rows <- nrow(breaths)
  n_groups <- ceiling(n_rows / window)

  # Create breath groups
  breaths <- breaths |>
    dplyr::mutate(
      breath_group = rep(1:n_groups, each = window, length.out = n_rows)
    )

  numeric_cols <- get_numeric_cols(breaths, "breath_group")

  # Group and average
  breaths |>
    dplyr::group_by(breath_group) |>
    dplyr::summarise(
      dplyr::across(
        dplyr::all_of(numeric_cols),
        ~ mean(.x, na.rm = TRUE)
      ),
      dplyr::across(
        dplyr::where(is.character),
        ~ dplyr::first(stats::na.omit(.x))
      ),
      n_breaths = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::select(-breath_group) |>
    dplyr::arrange(time_s)
}


#' Rolling/Moving Average
#'
#' Applies a rolling mean with specified window size.
#'
#' @param breaths Breath-by-breath data tibble
#' @param window Window size in seconds
#' @return Tibble with rolling averages
#' @keywords internal
average_rolling <- function(breaths, window) {
  # Calculate average time between breaths to determine k
  if (nrow(breaths) < 2) {
    return(breaths)
  }

  avg_interval <- mean(diff(breaths$time_s), na.rm = TRUE)
  k <- max(1, round(window / avg_interval))

  # Avoid smoothing time or stage identifiers
  numeric_cols <- get_numeric_cols(
    breaths,
    exclude = c("time_s", "stage", "stage_power", "power_rounded", "breath_group", "time_bin")
  )

  # Apply rolling mean to numeric columns
  breaths |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(numeric_cols),
        ~ zoo::rollmean(.x, k = k, fill = NA, align = "center")
      )
    ) |>
    # Remove rows with NA from rolling average edges
    dplyr::filter(!is.na(vo2_ml))
}
