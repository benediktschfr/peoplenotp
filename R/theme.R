#' Valid `color_palette` names
#'
#' @return Named list with `carto`, `viridis`, and `custom` option vectors.
#' @noRd
color_palette_options <- function() {
  list(
    carto = rcartocolor::cartocolors$Name,
    viridis = c(
      "viridis", "magma", "inferno", "plasma", "cividis", "rocket", "mako",
      "turbo", "A", "B", "C", "D", "E", "F", "G", "H"
    ),
    custom = names(peoplenotp::custom_palettes)
  )
}

#' Colours of a palette ordered from the low to the high end of a scale
#'
#' Matches the orientation of the continuous scales used by the plot methods
#' (`{rcartocolor}` palettes are reversed so that the high end, e.g. 100%
#' improvement, takes the first palette colour).
#'
#' @param color_palette Palette name.
#' @param n Number of colours.
#'
#' @return Character vector of `n` colours.
#' @noRd
palette_ramp <- function(color_palette, n, call = rlang::caller_env()) {
  check_color_palette(color_palette, call = call)
  opts <- color_palette_options()

  if (color_palette %in% opts$carto) {
    cols <- tryCatch(
      rcartocolor::carto_pal(n, color_palette),
      error = function(e) {
        grDevices::colorRampPalette(rcartocolor::carto_pal(7, color_palette))(n)
      }
    )
    rev(cols)
  } else if (color_palette %in% opts$viridis) {
    scales::viridis_pal(option = color_palette)(n)
  } else {
    grDevices::colorRampPalette(
      unname(peoplenotp::custom_palettes[[color_palette]])
    )(n)
  }
}

#' Custom ggplot2 theme for the peoplenotp project
#'
#' @description
#' A highly customized `ggplot2` theme tailored for publication-ready figures.
#' It removes distracting elements like facet background boxes, properly justifies
#' titles, and sets default palettes and geom colors natively.
#'
#' @param base_family Character. The font family to use. Default is `"Rubik"`.
#' @param base_size Numeric. The base font size in pt. Default is `11`.
#' @param palette_continuous Character vector of hex codes. The palette used for continuous data. Default is the `rcartocolor` "Geyser" palette.
#' @param palette_discrete Character vector of hex codes. The palette used for discrete data. Default is the custom "oasis" palette.
#' @param ink Character. The default foreground color for geoms (lines, points). Default is `"grey30"`.
#' @param ... Additional arguments passed to `ggplot2::theme_light()`.
#'
#' @return A `ggplot2::theme` object.
#' @export
#'
#' @examples
#' \dontrun{
#' # Only run this example if the 'Rubik' font is installed on the system
#' if ("Rubik" %in% systemfonts::system_fonts()$family) {
#'   ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, color = factor(cyl))) +
#'     ggplot2::geom_point() +
#'     theme_peoplenotp()
#' }
#' }
theme_peoplenotp <- function(
  base_family = "Rubik",
  base_size = 11,
  palette_continuous = rev(rcartocolor::carto_pal(100, "Geyser")),
  palette_discrete = peoplenotp::custom_palettes[["oasis"]],
  ink = "grey30",
  ...
) {
  systemfonts::require_font(base_family, verbose = FALSE)
  accent_color <- palette_discrete[[1]]

  ggplot2::theme_light(
    base_family = base_family,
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
#' for all subsequent `ggplot2` plots in the current session.
#'
#' @return The previously active theme, invisibly. Pass it to
#'   [ggplot2::set_theme()] to restore it.
#'
#' @export
#'
#' @examples
#' old_theme <- use_peoplenotp_theme()
#' ggplot2::set_theme(old_theme)
use_peoplenotp_theme <- function() {
  old_theme <- ggplot2::set_theme(theme_peoplenotp())
  invisible(old_theme)
}
