# Breath-by-Breath Outlier Detection, Manual Cleaning, and Interpolation

#' @name clean_breaths
#' @rdname clean_breaths
#' @export
#' @usage NULL
method(clean_breaths, CpetData) <- function(
  x,
  method = c("local", "model"),
  sd_threshold = 3,
  window_breaths = 30L,
  keep_early_s = 20,
  onset_s = NULL,
  remove = TRUE,
  excluded_rows = NULL,
  ...
) {
  method <- match.arg(method)
  breaths <- x@breaths
  n <- nrow(breaths)

  if (n < 5L) {
    cli::cli_warn("Too few breaths ({n}) for outlier detection; returning unchanged.")
    return(x)
  }

  band <- if (method == "local") {
    compute_local_outlier_band(
      time_s = breaths$time_s,
      vo2_ml = breaths$vo2_ml,
      sd_threshold = sd_threshold,
      window_breaths = window_breaths
    )
  } else {
    detect_onset <- onset_s %||% infer_transition_onset(breaths)
    compute_model_outlier_band(
      time_s = breaths$time_s,
      vo2_ml = breaths$vo2_ml,
      onset_s = detect_onset,
      sd_threshold = sd_threshold,
      keep_early_s = keep_early_s,
      window_breaths = window_breaths
    )
  }

  outlier <- band$outlier
  if (!is.null(excluded_rows) && length(excluded_rows) > 0L) {
    valid_idx <- as.integer(excluded_rows[excluded_rows >= 1L & excluded_rows <= n])
    outlier[valid_idx] <- TRUE
  }

  flagged_idx <- which(outlier)

  if (isTRUE(remove)) {
    clean_df <- breaths[!outlier, , drop = FALSE]
    clean_df <- clean_df[, setdiff(names(clean_df), c("outlier", "vo2_expected", "vo2_lower", "vo2_upper")), drop = FALSE]
  } else {
    clean_df <- breaths
    clean_df$vo2_expected <- band$expected
    clean_df$vo2_lower <- band$lower
    clean_df$vo2_upper <- band$upper
    clean_df$outlier <- outlier
  }

  merged_excluded <- if (!is.null(x@excluded_rows)) {
    sort(unique(c(as.integer(x@excluded_rows), as.integer(flagged_idx))))
  } else {
    as.integer(flagged_idx)
  }

  CpetData(
    participant = x@participant,
    metadata = x@metadata,
    breaths = clean_df,
    stages = x@stages,
    is_averaged = x@is_averaged,
    averaging_window = x@averaging_window,
    import_report = x@import_report,
    excluded_rows = if (length(merged_excluded) > 0L) merged_excluded else integer(),
    events = x@events
  )
}


#' Reproducibly Mark or Remove Manual Outlier Rows
#'
#' @description
#' Applies a manual vector of 1-based row indices to flag or exclude aberrant
#' breaths from a [CpetData] object, mirroring the reproducible workflow
#' emitted by interactive cleaning.
#'
#' @param x A [CpetData] object.
#' @param rows Integer vector of 1-based row indices in `x@breaths` to mark as
#'   outliers.
#' @param remove Logical; if `TRUE` (default), remove those rows from
#'   `x@breaths`. If `FALSE`, set an `outlier` logical column.
#'
#' @return An updated [CpetData] object with `excluded_rows` recorded.
#'
#' @examples
#' sim <- simulate_cpet_breaths("ramp", n_outliers = 3L, seed = 1)
#' cleaned <- set_outliers(sim, rows = attr(sim, "truth")$outlier_rows)
#'
#' @export
set_outliers <- function(x, rows, remove = TRUE) {
  if (!S7::S7_inherits(x, CpetData)) {
    cli::cli_abort("{.arg x} must be a {.cls CpetData} object.")
  }

  breaths <- x@breaths
  n <- nrow(breaths)
  rows <- sort(unique(as.integer(rows[!is.na(rows)])))
  bad <- rows[rows < 1L | rows > n]
  if (length(bad) > 0L) {
    cli::cli_abort("Row indices out of bounds (1..{n}): {.val {bad}}")
  }

  if (length(rows) == 0L) {
    return(x)
  }

  if (isTRUE(remove)) {
    breaths <- breaths[-rows, , drop = FALSE]
  } else {
    if (!"outlier" %in% names(breaths)) {
      breaths$outlier <- FALSE
    }
    breaths$outlier[rows] <- TRUE
  }

  merged_excluded <- sort(unique(c(as.integer(x@excluded_rows %||% integer()), rows)))

  CpetData(
    participant = x@participant,
    metadata = x@metadata,
    breaths = breaths,
    stages = x@stages,
    is_averaged = x@is_averaged,
    averaging_window = x@averaging_window,
    import_report = x@import_report,
    excluded_rows = merged_excluded,
    events = x@events
  )
}


#' @name interpolate_breaths
#' @rdname interpolate_breaths
#' @export
#' @usage NULL
method(interpolate_breaths, CpetData) <- function(
  x,
  interval_s = 1,
  exclude_outliers = TRUE,
  ...
) {
  if (!is.numeric(interval_s) || length(interval_s) != 1L || !is.finite(interval_s) || interval_s <= 0) {
    cli::cli_abort("{.arg interval_s} must be a positive finite number.")
  }

  breaths <- x@breaths
  if (isTRUE(exclude_outliers) && "outlier" %in% names(breaths)) {
    breaths <- breaths[!isTRUE_vec(breaths$outlier), , drop = FALSE]
  }

  breaths <- breaths[, setdiff(names(breaths), c("outlier", "vo2_expected", "vo2_lower", "vo2_upper")), drop = FALSE]
  breaths <- breaths[is.finite(breaths$time_s), , drop = FALSE]

  if (nrow(breaths) < 2L) {
    cli::cli_abort("At least 2 breaths with finite {.field time_s} are required for interpolation.")
  }

  # Collapse duplicate timestamps by averaging numeric columns before approx()
  if (any(duplicated(breaths$time_s))) {
    num_cols <- setdiff(names(breaths)[vapply(breaths, is.numeric, logical(1))], "time_s")
    char_cols <- names(breaths)[vapply(breaths, is.character, logical(1))]
    breaths <- breaths |>
      dplyr::group_by(.data$time_s) |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(num_cols), ~ mean(.x, na.rm = TRUE)),
        dplyr::across(dplyr::all_of(char_cols), ~ dplyr::first(stats::na.omit(.x))),
        .groups = "drop"
      ) |>
      dplyr::arrange(.data$time_s)
  } else {
    breaths <- breaths[order(breaths$time_s), , drop = FALSE]
  }

  t_start <- ceiling(min(breaths$time_s))
  t_end <- floor(max(breaths$time_s))
  if (t_end <= t_start) {
    t_start <- min(breaths$time_s)
    t_end <- max(breaths$time_s)
  }
  grid <- seq(t_start, t_end, by = interval_s)
  if (length(grid) < 2L) {
    grid <- seq(min(breaths$time_s), max(breaths$time_s), by = interval_s)
  }

  out <- tibble::tibble(time_s = as.numeric(grid))
  num_cols <- setdiff(names(breaths)[vapply(breaths, is.numeric, logical(1))], "time_s")
  for (col in num_cols) {
    vals <- breaths[[col]]
    valid <- is.finite(vals)
    if (sum(valid) >= 2L) {
      out[[col]] <- stats::approx(
        x = breaths$time_s[valid],
        y = vals[valid],
        xout = grid,
        method = "linear",
        rule = 2
      )$y
    } else if (sum(valid) == 1L) {
      out[[col]] <- rep(vals[valid][1L], length(grid))
    } else {
      out[[col]] <- rep(NA_real_, length(grid))
    }
  }

  char_cols <- names(breaths)[vapply(breaths, is.character, logical(1))]
  if (length(char_cols) > 0L) {
    idx <- findInterval(grid, breaths$time_s)
    idx[idx == 0L] <- 1L
    idx[idx > nrow(breaths)] <- nrow(breaths)
    for (col in char_cols) {
      out[[col]] <- breaths[[col]][idx]
    }
  }

  # Recompute derived ratios consistently when core signals exist
  if (all(c("vo2_ml", "vco2_ml") %in% names(out))) {
    ok <- is.finite(out$vo2_ml) & out$vo2_ml > 0
    out$rer[ok] <- out$vco2_ml[ok] / out$vo2_ml[ok]
  }

  CpetData(
    participant = x@participant,
    metadata = x@metadata,
    breaths = out,
    stages = NULL,
    is_averaged = FALSE,
    averaging_window = NULL,
    import_report = x@import_report,
    excluded_rows = x@excluded_rows,
    events = x@events
  )
}


# Internal helpers -----------------------------------------------------------

isTRUE_vec <- function(x) {
  !is.na(x) & as.logical(x)
}

compute_local_outlier_band <- function(time_s, vo2_ml, sd_threshold = 3,
                                       window_breaths = 30L) {
  n <- length(vo2_ml)
  k <- min(as.integer(window_breaths), max(7L, as.integer(floor(n / 3))))
  if (k %% 2L == 0L) k <- k + 1L
  half_k <- (k - 1L) %/% 2L

  expected <- rep(NA_real_, n)
  local_sd <- rep(NA_real_, n)

  for (i in seq_len(n)) {
    lo <- max(1L, i - half_k)
    hi <- min(n, i + half_k)
    if ((hi - lo + 1L) < k) {
      if (lo == 1L) hi <- min(n, k) else lo <- max(1L, n - k + 1L)
    }
    win_idx <- setdiff(seq.int(lo, hi), i)
    win_idx <- win_idx[is.finite(time_s[win_idx]) & is.finite(vo2_ml[win_idx])]
    if (length(win_idx) < 4L || !is.finite(time_s[i]) || !is.finite(vo2_ml[i])) {
      next
    }
    fit <- stats::lm(vo2_ml[win_idx] ~ time_s[win_idx])
    coefs <- stats::coef(fit)
    pred_i <- unname(coefs[1L] + coefs[2L] * time_s[i])
    res_win <- stats::residuals(fit)
    # Robust MAD scale avoids a single window outlier inflating local SD
    mad_sd <- 1.4826 * stats::mad(res_win, center = 0, na.rm = TRUE)
    raw_sd <- stats::sd(res_win, na.rm = TRUE)
    s_i <- if (is.finite(mad_sd) && mad_sd > 0) mad_sd else raw_sd
    if (!is.finite(s_i) || s_i <= 0) s_i <- 1e-6

    expected[i] <- pred_i
    local_sd[i] <- s_i
  }

  lower <- expected - sd_threshold * local_sd
  upper <- expected + sd_threshold * local_sd
  outlier <- is.finite(vo2_ml) & is.finite(expected) &
    (abs(vo2_ml - expected) > sd_threshold * local_sd)

  list(expected = expected, lower = lower, upper = upper, outlier = outlier)
}

infer_transition_onset <- function(breaths) {
  if ("phase" %in% names(breaths)) {
    ex_idx <- which(!is.na(breaths$phase) & breaths$phase == "exercise")
    if (length(ex_idx) > 0L) {
      return(breaths$time_s[ex_idx[1L]])
    }
  }
  if ("power_w" %in% names(breaths) && any(is.finite(breaths$power_w))) {
    p0 <- stats::median(utils::head(breaths$power_w[is.finite(breaths$power_w)], 5L))
    jump <- which(is.finite(breaths$power_w) & breaths$power_w > p0 + 10)
    if (length(jump) > 0L) {
      return(breaths$time_s[jump[1L]])
    }
  }
  min(breaths$time_s, na.rm = TRUE)
}

compute_model_outlier_band <- function(time_s, vo2_ml, onset_s,
                                       sd_threshold = 3,
                                       keep_early_s = 20,
                                       window_breaths = 30L) {
  n <- length(vo2_ml)
  pre_mask <- is.finite(time_s) & is.finite(vo2_ml) & time_s < onset_s
  post_mask <- is.finite(time_s) & is.finite(vo2_ml) & time_s >= onset_s

  if (sum(post_mask) < 10L) {
    return(compute_local_outlier_band(time_s, vo2_ml, sd_threshold, window_breaths))
  }

  expected <- rep(NA_real_, n)
  lower <- rep(NA_real_, n)
  upper <- rep(NA_real_, n)

  # Baseline fit
  if (sum(pre_mask) >= 3L) {
    base_fit <- stats::lm(vo2_ml[pre_mask] ~ time_s[pre_mask])
    base_pred <- stats::predict(base_fit, newdata = data.frame(time_s = time_s[pre_mask]))
    base_res <- vo2_ml[pre_mask] - base_pred
    base_sd <- 1.4826 * stats::mad(base_res, center = 0, na.rm = TRUE)
    if (!is.finite(base_sd) || base_sd <= 0) base_sd <- stats::sd(base_res, na.rm = TRUE)
    if (!is.finite(base_sd) || base_sd <= 0) base_sd <- 1e-6
    expected[pre_mask] <- base_pred
    lower[pre_mask] <- base_pred - sd_threshold * base_sd
    upper[pre_mask] <- base_pred + sd_threshold * base_sd
    baseline_val <- stats::median(vo2_ml[pre_mask], na.rm = TRUE)
  } else {
    baseline_val <- stats::median(utils::head(vo2_ml[post_mask], 5L), na.rm = TRUE)
  }

  # Fit mono-exponential on transition with fixed baseline_val to avoid b0/td collinearity
  fit_mask <- post_mask & (time_s >= onset_s + min(keep_early_s, 20))
  if (sum(fit_mask) < 8L) fit_mask <- post_mask

  t_fit <- time_s[fit_mask] - onset_s
  y_fit <- vo2_ml[fit_mask]
  amp_init <- stats::median(utils::tail(y_fit, max(3L, length(y_fit) %/% 5L))) - baseline_val
  if (!is.finite(amp_init) || abs(amp_init) < 10) amp_init <- max(y_fit) - min(y_fit)

  fit_ok <- FALSE
  nls_fit <- tryCatch({
    stats::nls(
      y ~ b0 + amp * (1 - exp(-pmax(0, t - td) / tau)),
      data = data.frame(t = t_fit, y = y_fit, b0 = baseline_val),
      start = list(amp = amp_init, td = 12, tau = 30),
      algorithm = "port",
      lower = c(amp = -6000, td = 0, tau = 2),
      upper = c(amp = 6000, td = 60, tau = 200),
      control = stats::nls.control(maxiter = 200, warnOnly = FALSE)
    )
  }, error = function(e) NULL)

  if (!is.null(nls_fit)) {
    cf <- stats::coef(nls_fit)
    t_post <- time_s[post_mask] - onset_s
    post_pred <- unname(baseline_val + cf["amp"] * (1 - exp(-pmax(0, t_post - cf["td"]) / cf["tau"])))
    if (all(is.finite(post_pred))) {
      fit_ok <- TRUE
    }
  } else {
    # Bounded optim fallback before falling back to local regression
    obj_fn <- function(par) {
      pred <- baseline_val + par[1L] * (1 - exp(-pmax(0, t_fit - par[2L]) / par[3L]))
      sum((y_fit - pred)^2, na.rm = TRUE)
    }
    opt <- tryCatch(
      stats::optim(
        par = c(amp_init, 12, 30),
        fn = obj_fn,
        method = "L-BFGS-B",
        lower = c(-6000, 0, 2),
        upper = c(6000, 60, 200)
      ),
      error = function(e) NULL
    )
    if (!is.null(opt) && is.finite(opt$value)) {
      t_post <- time_s[post_mask] - onset_s
      post_pred <- baseline_val + opt$par[1L] * (1 - exp(-pmax(0, t_post - opt$par[2L]) / opt$par[3L]))
      if (all(is.finite(post_pred))) {
        fit_ok <- TRUE
      }
    }
  }

  if (isTRUE(fit_ok)) {
    post_res <- vo2_ml[post_mask] - post_pred
    sd_mask <- time_s[post_mask] >= onset_s + keep_early_s
    res_for_sd <- if (sum(sd_mask) >= 5L) post_res[sd_mask] else post_res
    post_sd <- 1.4826 * stats::mad(res_for_sd, center = 0, na.rm = TRUE)
    if (!is.finite(post_sd) || post_sd <= 0) post_sd <- stats::sd(res_for_sd, na.rm = TRUE)
    if (!is.finite(post_sd) || post_sd <= 0) post_sd <- 1e-6

    expected[post_mask] <- post_pred
    lower[post_mask] <- post_pred - sd_threshold * post_sd
    upper[post_mask] <- post_pred + sd_threshold * post_sd
  }

  if (!fit_ok) {
    cli::cli_warn("Model-based outlier fit failed to converge; falling back to local regression band.")
    fallback <- compute_local_outlier_band(time_s, vo2_ml, sd_threshold, window_breaths)
    fallback$outlier[post_mask & time_s <= onset_s + keep_early_s] <- FALSE
    return(fallback)
  }

  outlier <- is.finite(vo2_ml) & is.finite(expected) &
    (vo2_ml < lower | vo2_ml > upper)

  # Protect Phase I breaths immediately after exercise onset
  if (keep_early_s > 0) {
    early_mask <- is.finite(time_s) & time_s >= onset_s & time_s <= onset_s + keep_early_s
    outlier[early_mask] <- FALSE
  }

  list(expected = expected, lower = lower, upper = upper, outlier = outlier)
}
