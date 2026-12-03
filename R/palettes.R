#' Palettes of the peoplenotp plots
#'
#' @description
#' Every color used by the plot methods, [plot_trace()], [plot_ppc()] and
#' [theme_peoplenotp()] comes from one palette per use, listed below. The
#' default colors are designed for screens; a grayscale-safe alternative for
#' print and photocopies is switched on in one central place.
#'
#' @section Palette per use:
#'
#' | Use | Where | Default | Grayscale mode |
#' |:----|:------|:--------|:---------------|
#' | Sequential fill (0 to 100%) | heatmap tiles | `palette` (default `"Temps"`, high end first) | 7 grays from light to dark |
#' | Signed and probability gradient | `color_by` of the volcano and scatter plots | `palette`; the joint scatter plot always uses `"Temps"` | 7 grays, darker = more improvement |
#' | Evidence tiers (6, ordered) | `color_by = "makowski_tier"` | the first colors of the ramp, in order of the tiers present | 6 grays, fixed per tier |
#' | Direction | improvement and deterioration outlines of `include_summary = TRUE` | the two ends of the ramp | black (improvement), dark gray (ROPE), mid-gray (deterioration); outlines need more contrast than fills |
#' | Neutral | ROPE band, ROPS region, observed density of [plot_ppc()] | `"grey70"`, `"#a6d96a"`, `"#E76F51"` | `"grey75"`, `"grey15"`, black |
#' | Chains | [plot_trace()] | the discrete palette of the active theme | a gray scale |
#'
#' In the default mode the tier colors are assigned in the order of the tiers
#' that occur in a plot, not per tier. A plot without "Definite Deterioration"
#' therefore colors "Undecided" like "Definite Deterioration". In grayscale mode
#' every tier has a fixed color.
#'
#' @section Grayscale mode:
#' Set the option once, for example at the top of a document:
#'
#' ```r
#' options(peoplenotp.palette = "grayscale")
#' ```
#'
#' The only valid values are `"default"` (the default) and `"grayscale"`.
#' In grayscale mode, `palette` is ignored. The grays differ in
#' lightness (CIE L*) by at least 11 units between neighboring steps of a
#' gradient and by at least 13 units between the six tiers, so that every
#' level can be told apart without color. Direction is also readable through
#' position and labels: the x-axis of the volcano plot, the text next to the
#' dotted line at 0, and the order of the tiers.
#'
#' [theme_peoplenotp()] uses the same switch for its default discrete and
#' continuous palettes.
#'
#' @family theme and palettes
#' @seealso [custom_palettes], [theme_peoplenotp()]
#'
#' @examples
#' d <- tibble::tibble(
#'   id = rep(paste0("P", 1:6), each = 100),
#'   .draw = rep(1:100, times = 6),
#'   .epred = stats::rnorm(600, mean = rep(seq(-4, 2, length.out = 6), each = 100))
#' )
#' res <- individual_certainty(d, mid = 2, better_is = "lower")
#'
#' # Default colors
#' plot(res)
#'
#' # Grayscale-safe colors for print, switched on in one place
#' old <- options(peoplenotp.palette = "grayscale")
#' plot(res)
#' options(old)
#'
#' @name peoplenotp_palettes
#' @aliases peoplenotp.palette
NULL

#' Current palette mode
#'
#' Reads the option `peoplenotp.palette` (`"default"` or `"grayscale"`). This is
#' the single place where the mode is decided.
#'
#' @param call Environment reported as the error call.
#'
#' @return `"default"` or `"grayscale"`.
#' @noRd
palette_mode <- function(call = rlang::caller_env()) {
  mode <- getOption("peoplenotp.palette", "default")
  if (
    !is.character(mode) ||
      length(mode) != 1L ||
      is.na(mode) ||
      !mode %in% c("default", "grayscale")
  ) {
    cli::cli_abort(
      c(
        "x" = "Option {.code peoplenotp.palette} must be {.val default} or {.val grayscale}.",
        "i" = "Received {.val {mode}}."
      ),
      class = error_class("bad_palette_mode"),
      call = call
    )
  }
  mode
}

#' Is the grayscale mode active?
#' @noRd
is_grayscale <- function(call = rlang::caller_env()) {
  identical(palette_mode(call = call), "grayscale")
}

#' Grayscale colors, one set per use
#'
#' All sets are ordered from light to dark (or in the order of use for
#' `"discrete"`), with the lightness steps stated in [peoplenotp_palettes].
#'
#' @param use One of `"tiles"`, `"points"`, `"tiers"`, `"direction"`,
#'   `"discrete"`, `"continuous"`.
#'
#' @return Character vector of colors.
#' @noRd
grayscale_colors <- function(use) {
  switch(
    use,
    tiles = grDevices::gray(seq(0.92, 0.08, length.out = 7L)),
    points = grDevices::gray(seq(0.80, 0.08, length.out = 7L)),
    tiers = stats::setNames(
      grDevices::gray(c(0.82, 0.68, 0.54, 0.40, 0.26, 0.10)),
      makowski_tier_levels()
    ),
    direction = c(
      improvement = grDevices::gray(0.08),
      rope = grDevices::gray(0.32),
      deterioration = grDevices::gray(0.58)
    ),
    discrete = grDevices::gray(c(0.08, 0.72, 0.40, 0.86, 0.24, 0.56, 0.32)),
    continuous = grDevices::gray(seq(0.92, 0.08, length.out = 100L)),
    stop("Internal error: unknown grayscale use '", use, "'.", call. = FALSE)
  )
}

#' Fill of the ROPE band and the ROPS region
#'
#' Empty in the default mode, so that the defaults of [geom_rope()] and
#' [geom_rops()] apply unchanged.
#'
#' @param what `"rope"` or `"rops"`.
#' @param call Environment reported as the error call.
#'
#' @return A list of arguments for the geom: empty or `list(fill = <gray>)`.
#' @noRd
band_args <- function(what, call = rlang::caller_env()) {
  if (!is_grayscale(call = call)) {
    return(list())
  }
  list(fill = switch(what, rope = "grey75", rops = "grey15"))
}

#' Color scale of the volcano and scatter plots in grayscale mode
#'
#' @param color_col The column mapped to color.
#'
#' @return A ggplot2 color scale.
#' @noRd
grayscale_color_scale <- function(color_col) {
  if (color_col == "makowski_tier") {
    return(ggplot2::scale_color_manual(values = grayscale_colors("tiers")))
  }
  signed <- color_col == "signed_certainty"
  ggplot2::scale_color_gradientn(
    colours = grayscale_colors("points"),
    limits = if (signed) c(-1, 1) else c(0, 1),
    breaks = if (signed) seq(-1, 1, by = 1) else seq(0, 1, by = 0.25),
    labels = scales::label_percent()
  )
}

#' Fill scale of the sensitivity heatmap in grayscale mode
#' @noRd
grayscale_fill_scale <- function() {
  ggplot2::scale_fill_gradientn(
    colours = grayscale_colors("tiles"),
    limits = c(0, 1),
    breaks = seq(0, 1, by = 0.25),
    labels = scales::label_percent()
  )
}

#' Valid `palette` names
#'
#' @return Named list with `carto`, `viridis`, and `custom` option vectors.
#' @noRd
palette_options <- function() {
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
#' @param palette Palette name.
#' @param n Number of colours.
#' @param call Environment reported as the error call.
#'
#' @return Character vector of `n` colours.
#' @noRd
palette_ramp <- function(palette, n, call = rlang::caller_env()) {
  check_palette(palette, call = call)
  opts <- palette_options()

  if (palette %in% opts$carto) {
    cols <- tryCatch(
      rcartocolor::carto_pal(n, palette),
      error = function(e) {
        grDevices::colorRampPalette(rcartocolor::carto_pal(7, palette))(n)
      }
    )
    rev(cols)
  } else if (palette %in% opts$viridis) {
    scales::viridis_pal(option = palette)(n)
  } else {
    grDevices::colorRampPalette(
      unname(peoplenotp::custom_palettes[[palette]])
    )(n)
  }
}

#' Improvement and deterioration colors of the summary boxes
#'
#' @param palette Palette name (ignored in grayscale mode).
#' @param call Environment reported as the error call.
#'
#' @return Named character vector with `Improvement` and `Deterioration`.
#' @noRd
direction_colors <- function(palette, call = rlang::caller_env()) {
  if (is_grayscale(call = call)) {
    dir <- grayscale_colors("direction")
    return(c(Improvement = dir[["improvement"]], Deterioration = dir[["deterioration"]]))
  }
  # Low end of the palette is deterioration, high end is improvement
  ramp <- palette_ramp(palette, 3L, call = call)[c(1L, 2L, 3L)]
  c(Improvement = ramp[[3L]], Deterioration = ramp[[1L]])
}
