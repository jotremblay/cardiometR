# cardiometR ggplot2 theme and palette helpers

#' Semantic Clinical CPET Colors
#'
#' @description
#' Maps physiological domains (oxygen uptake, CO2 output, heart rate, minute
#' ventilation, RER, ventilatory thresholds, and normative references) to a
#' unified Okabe-Ito colorblind-safe palette calibrated for light and dark UI
#' backgrounds.
#'
#' @param dark Logical; return dark-background-calibrated colors.
#' @return A named list of hex color strings.
#' @keywords internal
cpet_clinical_colors <- function(dark = FALSE) {
  if (isTRUE(dark)) {
    list(
      vo2 = "#56B4E9",
      vco2 = "#F08A4B",
      hr = "#E07AA3",
      ve = "#2EC4B6",
      rer = "#F4A236",
      vt1 = "#2EC4B6",
      vt2 = "#F08A4B",
      measured = "#56B4E9",
      predicted = "#6B7280",
      athlete_norm = "#F59E0B",
      ref_line = "#9CA3AF",
      ref_band = "#94A3B8",
      fg = "#E5E7EB",
      muted = "#9CA3AF",
      bg = "#212529",
      pt_fill = "#212529"
    )
  } else {
    list(
      vo2 = "#0072B2",
      vco2 = "#D55E00",
      hr = "#B8336A",
      ve = "#007A6E",
      rer = "#B76E00",
      vt1 = "#009E73",
      vt2 = "#D55E00",
      measured = "#0072B2",
      predicted = "#CBD5E1",
      athlete_norm = "#D97706",
      ref_line = "#6B7280",
      ref_band = "#94A3B8",
      fg = "#1F2D3D",
      muted = "#4B5563",
      bg = "white",
      pt_fill = "white"
    )
  }
}


#' Okabe-Ito Colorblind-Safe Palette for cardiometR
#'
#' @description
#' Returns a named vector of 8 Okabe-Ito colors suitable for colorblind
#' viewers. Includes a `patient` accent (blue, `#0072B2`) and a neutral
#' `stratum_band` (gray) meant for reference band shading.
#'
#' @return A named character vector of hex color codes.
#' @examples
#' pal <- palette_cardiometr()
#' pal["patient"]
#' @export
palette_cardiometr <- function() {
  c(
    patient       = "#0072B2",  # blue
    vermillion    = "#D55E00",
    bluish_green  = "#009E73",
    orange        = "#E69F00",
    sky_blue      = "#56B4E9",
    reddish_purple = "#CC79A7",
    yellow        = "#F0E442",
    stratum_band  = "#9AA0A6"   # neutral gray for reference bands
  )
}


#' cardiometR ggplot2 Theme
#'
#' @description
#' A minimalist ggplot2 theme built on [ggplot2::theme_minimal()] tuned for
#' cardiometR reports and the Shiny app. Uses an Inter/sans font stack,
#' strong axis titles, subtle panel grid, white background, and 0.8 lwd
#' axis lines. Designed to read well under light and dark UI surfaces.
#'
#' @param base_size Base font size (default 12).
#' @param dark If `TRUE`, emit a dark-mode variant (transparent panel
#'   backgrounds, light axis/text colours) so ggplot output reads on a
#'   dark Shiny shell. Default `FALSE` is identical to the original
#'   light-on-white theme used by Typst PDF reports.
#' @param style Visual theme preset: `"default"` (cardiometR standard) or
#'   `"publication"` (*Acta Physiologica* / `whippr`-inspired journal style
#'   with outward ticks, crisp axes, and horizontal-only subtle gridlines).
#' @return A ggplot2 theme object.
#' @examples
#' \dontrun{
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + theme_cardiometr()
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + theme_cardiometr(style = "publication")
#' }
#' @export
theme_cardiometr <- function(base_size = 12,
                             dark = FALSE,
                             style = c("default", "publication")) {
  style <- match.arg(style)
  if (isTRUE(dark)) {
    bg     <- "#212529"
    fg     <- "#E5E7EB"
    muted  <- "#9CA3AF"
    grid   <- "#3A4149"
    axis   <- "#9AA0A6"
  } else {
    bg     <- "white"
    fg     <- "#1f2d3d"
    muted  <- "#4B5563"
    grid   <- "#E5E7EB"
    axis   <- "#374151"
  }

  base <- ggplot2::theme_minimal(base_size = base_size, base_family = "") +
    ggplot2::theme(
      text = ggplot2::element_text(
        family = "Inter, Helvetica, Arial, sans-serif",
        color = fg
      ),
      plot.background = ggplot2::element_rect(fill = bg, color = NA),
      panel.background = ggplot2::element_rect(fill = bg, color = NA),
      panel.grid.major = ggplot2::element_line(color = grid, linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line = ggplot2::element_line(color = axis, linewidth = 0.8),
      axis.ticks = ggplot2::element_line(color = axis, linewidth = 0.6),
      axis.text = ggplot2::element_text(color = fg),
      axis.title = ggplot2::element_text(face = "bold", color = fg),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 6)),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 6)),
      plot.title = ggplot2::element_text(face = "bold", color = fg),
      plot.title.position = "plot",
      plot.subtitle = ggplot2::element_text(color = muted),
      plot.caption = ggplot2::element_text(color = muted),
      legend.position = "bottom",
      legend.background = ggplot2::element_rect(fill = "transparent", color = NA),
      legend.key = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(color = fg),
      legend.title = ggplot2::element_text(color = fg),
      strip.text = ggplot2::element_text(face = "bold", color = fg)
    )

  if (identical(style, "publication")) {
    base <- base +
      ggplot2::theme(
        panel.grid.major.x = ggplot2::element_blank(),
        panel.grid.major.y = ggplot2::element_line(color = grid, linewidth = 0.25),
        axis.line = ggplot2::element_line(color = fg, linewidth = 0.6),
        axis.ticks = ggplot2::element_line(color = fg, linewidth = 0.5),
        axis.ticks.length = grid::unit(3.5, "pt"),
        strip.background = ggplot2::element_blank(),
        legend.background = ggplot2::element_rect(fill = "transparent", color = NA),
        legend.key = ggplot2::element_blank(),
        plot.margin = ggplot2::margin(8, 10, 8, 8)
      )
  }

  base
}


#' Open-Circle CPET Point Layer
#'
#' @keywords internal
geom_cpet_points <- function(color = "#0072B2", fill = "white", size = 2.0,
                             stroke = 0.6, alpha = 0.85, ...) {
  ggplot2::geom_point(
    shape = 21,
    color = color,
    fill = fill,
    size = size,
    stroke = stroke,
    alpha = alpha,
    ...
  )
}


#' Stratum Reference Band Layer
#'
#' @description
#' Returns a list of ggplot2 layers (a shaded mean +/- SD rectangle and
#' LLN/ULN vertical outlines) that the caller can add to a plot with `+`.
#' Useful for normative strip plots where the patient value is compared
#' against a population stratum.
#'
#' @param mean Stratum mean.
#' @param sd Stratum standard deviation.
#' @param lln_z Lower-limit-of-normal in z-units (default -1.645, 5th pct).
#' @param uln_z Upper-limit-of-normal in z-units (default 1.645, 95th pct).
#' @return A list of ggplot2 layers.
#' @examples
#' library(ggplot2)
#' ggplot(data.frame(x = 50, y = 1), aes(x, y)) +
#'   stratum_band_layer(mean = 45, sd = 5) +
#'   geom_point(size = 4, color = palette_cardiometr()["patient"])
#' @export
stratum_band_layer <- function(mean, sd, lln_z = -1.645, uln_z = 1.645) {
  pal <- palette_cardiometr()
  list(
    ggplot2::geom_rect(
      ggplot2::aes(xmin = mean - sd, xmax = mean + sd,
                   ymin = -Inf, ymax = Inf),
      fill = pal[["stratum_band"]], alpha = 0.25,
      inherit.aes = FALSE
    ),
    ggplot2::geom_vline(xintercept = mean + lln_z * sd,
                        color = pal[["stratum_band"]],
                        linetype = "dashed", linewidth = 0.5),
    ggplot2::geom_vline(xintercept = mean + uln_z * sd,
                        color = pal[["stratum_band"]],
                        linetype = "dashed", linewidth = 0.5)
  )
}
