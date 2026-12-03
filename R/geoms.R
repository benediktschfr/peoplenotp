#' Add a ROPE (Region of Practical Equivalence) Rectangle to a Plot
#'
#' @description
#' Draws a ROPE in a `ggplot2` plot. Supports ROPEs on the x-axis
#' (vertical band), on the y-axis (horizontal band), or on both axes
#' simultaneously (2D rectangle, e.g., for joint analyses).
#'
#' @param x_range Numeric vector of length 2 (e.g., `c(-1, 1)`). Boundaries of the ROPE on the x-axis.
#' @param y_range Numeric vector of length 2. Boundaries of the ROPE on the y-axis.
#' @param alpha Numeric. Transparency of the fill color (0 to 1). Default is `0.2`.
#' @param fill Character. Fill color of the rectangle. Default is `"grey70"`.
#' @param ... Additional arguments passed to `ggplot2::annotate()` (e.g., `color = "black"`, `linetype = "dashed"`).
#'
#' @return A `ggplot2::annotate` layer that can be added to a plot via `+`.
#' @family plots
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Base plot
#' p <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
#'
#' # 1D ROPE on the x-axis
#' p + geom_rope(x_range = c(2.5, 3.5))
#'
#' # 1D ROPE on the y-axis
#' p + geom_rope(y_range = c(15, 20), fill = "blue", alpha = 0.1)
#'
#' # 2D ROPE (Joint ROPE Box) with dashed border
#' p + geom_rope(
#'   x_range = c(2.5, 3.5),
#'   y_range = c(15, 20),
#'   color = "black",
#'   linetype = "dashed"
#' )
geom_rope <- function(
  x_range = NULL,
  y_range = NULL,
  alpha = 0.2,
  fill = "grey70",
  ...
) {
  # 1. Error handling with cli for a clean console output
  if (is.null(x_range) && is.null(y_range)) {
    cli::cli_abort(
      c(
        "x" = "Neither {.arg x_range} nor {.arg y_range} was supplied.",
        "i" = "Please provide at least one of the two ranges to draw a ROPE."
      ),
      class = error_class("missing_range")
    )
  }

  # 2. Set default boundaries to "infinity"
  x_min <- -Inf
  x_max <- Inf
  y_min <- -Inf
  y_max <- Inf

  # 3. Overwrite boundaries if specific ranges were provided
  if (!is.null(x_range)) {
    x_min <- x_range[[1]]
    x_max <- x_range[[2]]
  }

  if (!is.null(y_range)) {
    y_min <- y_range[[1]]
    y_max <- y_range[[2]]
  }

  # 4. Return the complete ggplot annotation object
  ggplot2::annotate(
    "rect",
    xmin = x_min,
    xmax = x_max,
    ymin = y_min,
    ymax = y_max,
    fill = fill,
    alpha = alpha,
    ...
  )
}

#' Add a ROPS (Region of Practical Significance) Rectangle to a Plot
#'
#' @description
#' Draws a ROPS in a `ggplot2` plot. This region highlights the area where
#' an effect is considered practically significant, based on the boundaries of
#' a ROPE (Region of Practical Equivalence) and the desired direction of the effect.
#' Supports 1D (vertical/horizontal bands) and 2D (target quadrant) regions.
#'
#' @param x_range Numeric vector of length 2. Boundaries of the ROPE on the x-axis.
#' @param y_range Numeric vector of length 2. Boundaries of the ROPE on the y-axis.
#' @param better_is Required character vector giving the desired direction of the effect for the x and y axes (`"higher"` or `"lower"`). A single value is applied to the available axis.
#' @param alpha Numeric. Transparency of the fill color (0 to 1). Default is `0.2`.
#' @param fill Character. Fill color of the rectangle. Default is `"#a6d96a"` (light green).
#' @param ... Additional arguments passed to `ggplot2::annotate()` (e.g., `color = NA`).
#'
#' @return A `ggplot2::annotate` layer that can be added to a plot via `+`.
#' @family plots
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Base plot
#' p <- ggplot(mtcars, aes(wt, mpg)) + geom_point()
#'
#' # 1D ROPS on the x-axis (higher is better)
#' p + geom_rops(x_range = c(-1, 1), better_is = "higher")
#'
#' # 2D ROPS: x should be higher, y should be lower (Bottom-Right Quadrant)
#' p +
#'   geom_rope(x_range = c(-1, 1), y_range = c(-2, 2)) + # Add ROPE for context
#'   geom_rops(
#'     x_range = c(-1, 1),
#'     y_range = c(-2, 2),
#'     better_is = c("higher", "lower")
#'   )
geom_rops <- function(
  x_range = NULL,
  y_range = NULL,
  better_is,
  alpha = 0.2,
  fill = "#a6d96a",
  ...
) {
  # 1. Error handling for missing ranges
  if (is.null(x_range) && is.null(y_range)) {
    cli::cli_abort(
      c(
        "x" = "Neither {.arg x_range} nor {.arg y_range} was supplied.",
        "i" = "Please provide at least one of the two ranges to calculate the ROPS."
      ),
      class = error_class("missing_range")
    )
  }

  # 2. Error handling for better_is input
  if (missing(better_is)) {
    abort_missing_better_is("geom_rops")
  }
  if (
    !is.character(better_is) ||
      !length(better_is) %in% c(1L, 2L) ||
      anyNA(better_is) ||
      !all(better_is %in% c("higher", "lower"))
  ) {
    cli::cli_abort(
      c(
        "x" = "{.arg better_is} must be {.val higher} or {.val lower} (length 1, or length 2 for the x and y axes).",
        "i" = "Received {.val {better_is}}."
      ),
      class = error_class("bad_better_is")
    )
  }

  # 3. Set default boundaries to "infinity"
  x_min <- -Inf
  x_max <- Inf
  y_min <- -Inf
  y_max <- Inf

  # 4. Calculate X boundaries based on direction
  if (!is.null(x_range)) {
    if (better_is[1] == "higher") {
      x_min <- x_range[2] # Starts at upper ROPE bound, goes to Inf
    } else {
      x_max <- x_range[1] # Starts at -Inf, ends at lower ROPE bound
    }
  }

  # 5. Calculate Y boundaries based on direction
  if (!is.null(y_range)) {
    # Match the correct direction for y (fallback to index 1 if only a single value was passed)
    y_dir <- if (length(better_is) > 1) better_is[2] else better_is[1]

    if (y_dir == "higher") {
      y_min <- y_range[2] # Starts at upper ROPE bound, goes to Inf
    } else {
      y_max <- y_range[1] # Starts at -Inf, ends at lower ROPE bound
    }
  }

  # 6. Return the complete ggplot annotation object
  ggplot2::annotate(
    "rect",
    xmin = x_min,
    xmax = x_max,
    ymin = y_min,
    ymax = y_max,
    fill = fill,
    alpha = alpha,
    ...
  )
}

#' Marginal summary boxes for ROPE improvement and deterioration percentages
#'
#' Adds two thin box summaries to the right-hand edge of every panel: one for
#' the distribution of `improvement_prob` and one for `deterioration_prob`. Each
#' summary shows the interquartile range as a box, the median as a line crossing
#' the box, and (optionally) the outer quantiles (by default the 10th and 90th
#' percentiles) as plain lines. Because the layer is drawn per panel, it
#' respects faceting and appears next to every facet.
#'
#' The summarized direction is mapped to the `fill` aesthetic (levels
#' `"Improvement"` and `"Deterioration"`), so it has its own discrete scale and
#' legend and never interferes with a `colour` scale used by other layers. By
#' default only the outline, median, and outer lines are colored; set
#' `filled = TRUE` to additionally fill the boxes. Use any `scale_fill_*()` to
#' change the colors.
#'
#' The boxes are positioned outside the panel area, in absolute units (mm), and
#' share the panel's y scale. This requires `coord_cartesian(clip = "off")` and
#' sufficient `panel.spacing.x` / `plot.margin`; the plot method of
#' [individual_certainty()] sets this up automatically via
#' `include_summary = TRUE`.
#'
#' @param mapping Set of aesthetic mappings. The aesthetics `improvement` and
#'   `deterioration` default to `improvement_prob` and `deterioration_prob`.
#' @param data A data frame. If `NULL`, the plot data is used.
#' @param outer Logical flag (`TRUE` by default). If `TRUE`, the outer
#'   quantiles (`probs[1]` and `probs[5]`) are drawn as lines. If `FALSE`, only
#'   the box and median are drawn.
#' @param filled Logical flag (`FALSE` by default). If `TRUE`, boxes are filled
#'   (with opacity `alpha`); otherwise only colored outlines are drawn.
#' @param probs Numeric vector of five increasing probabilities in `(0, 1)`:
#'   lower outer, lower box edge, median, upper box edge, upper outer. Defaults
#'   to `c(0.1, 0.25, 0.5, 0.75, 0.9)`.
#' @param width Width of each box in mm (default `2.5`).
#' @param offset Distance between the panel edge and the first box in mm
#'   (default `2`).
#' @param gap Distance between the two boxes in mm (default `1`).
#' @param alpha Numeric in `[0, 1]`, opacity of the box fill when
#'   `filled = TRUE` (default `0.5`).
#' @param linewidth Line width of box outline, median, and outer quantile lines
#'   (default `0.4`).
#' @param na.rm Logical. Remove missing values silently?
#' @param show.legend Logical. `NA` (default) includes the layer in the legend
#'   like a regular geom.
#' @param ... Other arguments passed on to [ggplot2::layer()].
#'
#' @return A ggplot2 layer.
#' @noRd
#'
#' @examples
#' set.seed(1)
#' d <- data.frame(
#'   median = rnorm(60),
#'   directed_certainty = runif(60),
#'   improvement_prob = runif(60, 0, 0.8),
#'   deterioration_prob = runif(60, 0, 0.3),
#'   grp = rep(c("A", "B"), each = 30)
#' )
#' ggplot2::ggplot(d, ggplot2::aes(median, directed_certainty)) +
#'   ggplot2::geom_point() +
#'   geom_rope_summary(filled = TRUE) +
#'   ggplot2::scale_fill_manual(
#'     values = c(Improvement = "#009392", Deterioration = "#CF597E")
#'   ) +
#'   ggplot2::facet_wrap(~grp) +
#'   ggplot2::coord_cartesian(clip = "off") +
#'   ggplot2::theme(panel.spacing.x = ggplot2::unit(14, "mm"))
geom_rope_summary <- function(
  mapping = NULL,
  data = NULL,
  outer = TRUE,
  filled = FALSE,
  probs = c(0.1, 0.25, 0.5, 0.75, 0.9),
  width = 2.5,
  offset = 2,
  gap = 1,
  alpha = 0.5,
  linewidth = 0.4,
  na.rm = FALSE,
  show.legend = NA,
  ...
) {
  check_flag(outer, "outer")
  check_flag(filled, "filled")
  check_flag(na.rm, "na.rm")

  if (
    !is.numeric(probs) ||
      length(probs) != 5L ||
      anyNA(probs) ||
      any(probs <= 0 | probs >= 1) ||
      is.unsorted(probs, strictly = TRUE)
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg probs} must be five strictly increasing probabilities in (0, 1).",
        "i" = "Received {.val {probs}}."
      ),
      class = error_class("bad_probs")
    )
  }

  for (nm in c("width", "offset", "gap", "linewidth")) {
    val <- get(nm)
    if (!is.numeric(val) || length(val) != 1L || is.na(val) || val < 0) {
      cli::cli_abort(
        c(
          "x" = "Argument {.arg {nm}} must be a single non-negative number.",
          "i" = "Received {.val {val}}."
        ),
        class = error_class("bad_size")
      )
    }
  }

  check_alpha(alpha, "alpha")

  default_mapping <- ggplot2::aes(
    improvement = improvement_prob,
    deterioration = deterioration_prob
  )
  if (is.null(mapping)) {
    mapping <- default_mapping
  } else {
    missing_aes <- setdiff(names(default_mapping), names(mapping))
    mapping <- c(mapping, default_mapping[missing_aes])
  }

  ggplot2::layer(
    data = data,
    mapping = mapping,
    stat = StatRopeSummary,
    geom = GeomRopeSummary,
    position = "identity",
    show.legend = show.legend,
    inherit.aes = FALSE,
    params = list(
      outer = outer,
      filled = filled,
      probs = probs,
      width = width,
      offset = offset,
      gap = gap,
      alpha = alpha,
      linewidth = linewidth,
      na.rm = na.rm,
      ...
    )
  )
}

#' @noRd
StatRopeSummary <- ggplot2::ggproto(
  "StatRopeSummary",
  ggplot2::Stat,
  required_aes = c("improvement", "deterioration"),
  dropped_aes = c("improvement", "deterioration"),
  default_aes = ggplot2::aes(fill = ggplot2::after_stat(direction)),
  compute_panel = function(data, scales, probs = c(0.1, 0.25, 0.5, 0.75, 0.9)) {
    summarise_dir <- function(v, direction) {
      v <- v[is.finite(v)]
      if (length(v) == 0L) {
        return(NULL)
      }
      q <- unname(stats::quantile(v, probs = probs, type = 7))
      data.frame(
        direction = direction,
        ymin = q[1],
        lower = q[2],
        middle = q[3],
        upper = q[4],
        ymax = q[5]
      )
    }

    out <- rbind(
      summarise_dir(data$improvement, "Improvement"),
      summarise_dir(data$deterioration, "Deterioration")
    )
    if (is.null(out)) {
      return(data.frame())
    }
    out$direction <- factor(
      out$direction,
      levels = c("Improvement", "Deterioration")
    )
    out$group <- -1L
    out
  }
)

#' Legend key for `geom_rope_summary()`
#' @noRd
draw_key_rope_summary <- function(data, params, size) {
  col <- data$fill
  fill <- if (isTRUE(params$filled)) {
    scales::alpha(col, params$alpha %||% 0.5)
  } else {
    NA
  }
  grid::rectGrob(
    width = grid::unit(0.7, "npc"),
    height = grid::unit(0.9, "npc"),
    gp = grid::gpar(
      col = col,
      fill = fill,
      lwd = (params$linewidth %||% 0.4) * ggplot2::.pt * 1.5,
      linejoin = "mitre"
    )
  )
}

#' @noRd
GeomRopeSummary <- ggplot2::ggproto(
  "GeomRopeSummary",
  ggplot2::Geom,
  required_aes = c("ymin", "lower", "middle", "upper", "ymax", "direction"),
  default_aes = ggplot2::aes(fill = ggplot2::from_theme(ink)),
  extra_params = c("na.rm"),
  draw_key = draw_key_rope_summary,
  draw_panel = function(
    data,
    panel_params,
    coord,
    outer = TRUE,
    filled = FALSE,
    width = 2.5,
    offset = 2,
    gap = 1,
    alpha = 0.5,
    linewidth = 0.4
  ) {
    if (nrow(data) == 0L) {
      return(grid::nullGrob())
    }

    is_imp <- data$direction == "Improvement"
    # Improvement box sits next to the panel, deterioration right of it
    start <- ifelse(is_imp, offset, offset + width + gap)
    col <- data$fill
    fill <- if (isTRUE(filled)) scales::alpha(col, alpha) else NA

    y <- lapply(
      data[c("ymin", "lower", "middle", "upper", "ymax")],
      function(v) {
        coord$transform(
          data.frame(x = 0.5, y = v),
          panel_params
        )$y
      }
    )

    left <- grid::unit(1, "npc") + grid::unit(start, "mm")
    right <- left + grid::unit(width, "mm")
    center <- left + grid::unit(width / 2, "mm")
    lwd <- linewidth * ggplot2::.pt
    gp_line <- grid::gpar(col = col, lwd = lwd, lineend = "butt")

    grobs <- list(
      grid::rectGrob(
        x = left,
        y = grid::unit(y$lower, "npc"),
        width = grid::unit(width, "mm"),
        height = grid::unit(y$upper - y$lower, "npc"),
        just = c("left", "bottom"),
        gp = grid::gpar(
          col = col,
          fill = fill,
          lwd = lwd,
          linejoin = "mitre"
        )
      ),
      grid::segmentsGrob(
        x0 = left,
        x1 = right,
        y0 = grid::unit(y$middle, "npc"),
        y1 = grid::unit(y$middle, "npc"),
        gp = gp_line
      )
    )

    if (isTRUE(outer)) {
      grobs <- c(
        grobs,
        list(
          grid::segmentsGrob(
            x0 = center,
            x1 = center,
            y0 = grid::unit(y$ymin, "npc"),
            y1 = grid::unit(y$lower, "npc"),
            gp = gp_line
          ),
          grid::segmentsGrob(
            x0 = center,
            x1 = center,
            y0 = grid::unit(y$upper, "npc"),
            y1 = grid::unit(y$ymax, "npc"),
            gp = gp_line
          )
        )
      )
    }

    do.call(grid::grobTree, grobs)
  }
)
