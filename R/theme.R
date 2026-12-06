#' Font family that is safe to use
#'
#' Returns the requested family only if it is installed (or registered with
#' systemfonts) and the open device can use it; otherwise the empty string,
#' which means the default family of the device. Never downloads, never warns.
#'
#' @param family Requested family name.
#'
#' @return A family name or `""`.
#' @noRd
resolve_font_family <- function(family) {
  if (!is.character(family) || length(family) != 1L || is.na(family) || !nzchar(family)) {
    return("")
  }
  if (family %in% c("sans", "serif", "mono")) {
    return(family)
  }
  # Base pdf() and postscript() know only their own Type 1 fonts
  device <- if (grDevices::dev.cur() > 1L) names(grDevices::dev.cur()) else ""
  if (device %in% c("pdf", "postscript")) {
    return("")
  }
  known <- tryCatch(
    c(systemfonts::system_fonts()$family, systemfonts::registry_fonts()$family),
    error = function(e) character(0)
  )
  if (!family %in% known) {
    return("")
  }
  # Windows GDI devices (windows(), png(type = "windows"), the RStudio and
  # Positron devices on some setups) look up families in the R font database
  # and warn about every string if the family is not registered there.
  if (
    .Platform$OS.type == "windows" &&
      !family %in% names(grDevices::windowsFonts())
  ) {
    registered <- tryCatch(
      {
        do.call(
          grDevices::windowsFonts,
          stats::setNames(list(grDevices::windowsFont(family)), family)
        )
        TRUE
      },
      error = function(e) FALSE
    )
    if (!registered) {
      return("")
    }
  }
  family
}

#' Custom ggplot2 theme for the peoplenotp project
#'
#' @description
#' A highly customized `ggplot2` theme tailored for publication-ready figures.
#' It removes distracting elements like facet background boxes, properly justifies
#' titles, and sets default palettes and geom colors natively.
#'
#' @param base_family Character. The font family to use. Default is `"Rubik"`.
#'   The family is used only if it is installed and the graphics device that is
#'   open when the theme is created can use it. Otherwise the theme silently
#'   falls back to the default family of the device. It never downloads fonts
#'   and never warns, so a missing font cannot break a document. Note that the
#'   base `pdf()` and `postscript()` devices cannot use installed fonts; use
#'   `cairo_pdf()`, `ragg`, or `svglite` for figures in a PDF.
#' @param base_size Numeric. The base font size in pt. Default is `11`.
#' @param palette_continuous Character vector of colors for continuous data.
#'   Default (`NULL`) is the `rcartocolor` "Geyser" palette, or a gray ramp when
#'   `options(peoplenotp.palette = "grayscale")`, see [peoplenotp_palettes].
#' @param palette_discrete Character vector of colors for discrete data.
#'   Default (`NULL`) is the custom "oasis" palette, or seven grays that differ
#'   in lightness when `options(peoplenotp.palette = "grayscale")`.
#' @param ink Character. The default foreground color for geoms (lines, points). Default is `"grey30"`.
#' @param ... Additional arguments passed to `ggplot2::theme_light()`.
#'
#' @return A `ggplot2::theme` object.
#' @family theme and palettes
#' @export
#'
#' @examples
#' # Without the 'Rubik' font, the default family of the device is used
#' ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, color = factor(cyl))) +
#'   ggplot2::geom_point() +
#'   theme_peoplenotp()
theme_peoplenotp <- function(
  base_family = "Rubik",
  base_size = 11,
  palette_continuous = NULL,
  palette_discrete = NULL,
  ink = "grey30",
  ...
) {
  family <- resolve_font_family(base_family)
  if (is.null(palette_continuous)) {
    palette_continuous <- if (is_grayscale()) {
      grayscale_colors("continuous")
    } else {
      rev(rcartocolor::carto_pal(100, "Geyser"))
    }
  }
  if (is.null(palette_discrete)) {
    palette_discrete <- if (is_grayscale()) {
      grayscale_colors("discrete")
    } else {
      peoplenotp::custom_palettes[["oasis"]]
    }
  }
  accent_color <- palette_discrete[[1]]

  ggplot2::theme_light(
    base_family = family,
    base_size = base_size,
    accent = accent_color,
    ...
  ) +
    ggplot2::theme(
      # Title tuning
      plot.title = ggplot2::element_text(
        face = "bold",
        size = ggplot2::rel(1.2)
      ),
      plot.title.position = "plot",

      # Axis title justification
      axis.title.x = ggplot2::element_text(hjust = 0),
      axis.title.y = ggplot2::element_text(hjust = 0),

      # Facet text
      strip.text = ggplot2::element_text(
        face = "bold",
        hjust = 0,
        colour = "grey10",
        size = ggplot2::rel(1.05)
      ),
      strip.background = ggplot2::element_blank(),

      # Guides
      legend.position = "bottom",
      legend.background = ggplot2::element_blank(),
      legend.box.background = ggplot2::element_blank(),

      # Default palettes
      palette.colour.discrete = unname(palette_discrete),
      palette.fill.discrete = unname(palette_discrete),
      palette.colour.continuous = palette_continuous,
      palette.fill.continuous = palette_continuous,

      geom = ggplot2::element_geom(
        ink = ink
      )
    )
}

#' Set the global theme to peoplenotp
#'
#' @description
#' A convenience function that sets `theme_peoplenotp()` as the global default
#' for all subsequent `ggplot2` plots in the current session. If the font
#' `"Rubik"` is not installed (or the device cannot use it), the theme falls back
#' to the default font of the device without a warning, see [theme_peoplenotp()].
#'
#' @return The previously active theme, invisibly. Pass it to
#'   [ggplot2::set_theme()] to restore it.
#'
#' @family theme and palettes
#' @export
#'
#' @examples
#' old_theme <- use_peoplenotp_theme()
#' ggplot2::set_theme(old_theme)
use_peoplenotp_theme <- function() {
  old_theme <- ggplot2::set_theme(theme_peoplenotp())
  invisible(old_theme)
}
