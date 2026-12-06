#' Plot a Bayesian Clinical Volcano or Sensitivity Plot for `pnp_individual_certainty` objects
#'
#' @description
#' Visualizes the individual probabilities of meaningful change as either:
#' * **`type = "volcano"` (default):** Individual posterior medians and credible
#'   intervals on the x-axis against `directed_certainty` (0% to 100%) on the
#'   y-axis, with vertical ROPE shading via [geom_rope()] and automatic
#'   directional annotations derived from `x$meta$better_is`.
#' * **`type = "sensitivity"`:** A 2D certainty sensitivity heatmap
#'   (`geom_tile()`) across `mid` values on the x-axis and a fine sequence of
#'   probability `thresholds` on the y-axis, where tile fill represents the
#'   proportion of individuals whose probability of meaningful change reaches the threshold. By default
#'   (`direction = "both"`), renders a mirrored butterfly heatmap with
#'   improvement thresholds extending upward (`50%` to `100%`) and deterioration
#'   thresholds extending downward (`50%` to `100%`), or a single-sided heatmap
#'   when `direction = "improvement"` or `"deterioration"`.
#'
#' When `.by` grouping variables were supplied to [individual_certainty()], both
#' plot types are automatically faceted across those groups (unless
#' `facet = FALSE`).
#'
#' @param x An object of class `"pnp_individual_certainty"`.
#' @param type Character string selecting the visualization type: `"volcano"`
#'   (default) or `"sensitivity"`.
#' @param mid_select Optional selection of the `mid` threshold(s) to plot, by
#'   value (e.g., `2.5` or `c(-10, 5)`) or by the label shown in the output
#'   (e.g., `"[-10.0, 5.0]"`); never by position. For `type = "volcano"`, must
#'   be a single MID (defaults to the first). For `type = "sensitivity"`, can
#'   be several MIDs (defaults to all).
#' @param color_by Variable used to color both points and error bars when
#'   `type = "volcano"`. Can be supplied as a character string or unquoted name.
#'   Must be one of `"signed_certainty"` (default, ranging from `-1` for 100%
#'   deterioration to `+1` for 100% improvement), `"pd"`, `"makowski_tier"`,
#'   `"rope_prob"`, `"improvement_prob"`, `"deterioration_prob"`, or
#'   `"directed_certainty"`.
#' @param thresholds Numeric vector of probability thresholds in `(0, 1]` mapped
#'   to the y-axis when `type = "sensitivity"`. Defaults to
#'   `seq(0.50, 0.99, by = 0.01)`.
#' @param direction Character string specifying which clinical direction(s) to
#'   display when `type = "sensitivity"`: `"both"` (default, mirrored butterfly
#'   heatmap with improvement above the center line and deterioration below),
#'   `"improvement"`, or `"deterioration"`.
#' @param palette Character string specifying the palette used for the
#'   heatmap fill (`type = "sensitivity"`), and for the point colors and
#'   improvement/deterioration summary boxes (`type = "volcano"`). Defaults to
#'   `"Temps"` (via `{rcartocolor}`). Also
#'   supports any `{rcartocolor}` palette, any `{viridisLite}` option
#'   (`"viridis"`, `"magma"`, `"inferno"`, `"plasma"`, `"cividis"`, `"rocket"`,
#'   `"mako"`, `"turbo"`), or any palette name in [custom_palettes]. Ignored
#'   when `options(peoplenotp.palette = "grayscale")`, see
#'   [peoplenotp_palettes].
#' @param show_interval Logical flag (`TRUE` by default). For `type = "volcano"`,
#'   draws horizontal CrI error bars (`ci_low` to `ci_high`) when
#'   `TRUE`.
#' @param symmetric Logical flag (`FALSE` by default). For `type = "volcano"`,
#'   sets symmetric x-axis limits centered around `0` when `TRUE`.
#' @param point_size Numeric controlling point size in the volcano plot (default
#'   `2`).
#' @param alpha Numeric in `[0, 1]` controlling point/tile opacity
#'   (default `1`).
#' @param interval_alpha Numeric in `[0, 1]` controlling horizontal error bar
#'   opacity in the volcano plot (default `0.5`).
#' @param x_lab Optional string controlling the x-axis label. When `NULL`
#'   (default), uses `"Posterior Median (with 95% CrI)"` (the level follows the
#'   `ci` of [individual_certainty()]; `"Posterior Median"` when
#'   `show_interval = FALSE`) for `type = "volcano"`, and
#'   `"Minimal Important Difference (MID)"` for `type = "sensitivity"`. The
#'   volcano plot adds a line with arrow cues, drawn with the Unicode arrows
#'   U+2190 and U+2192 (Improvement / Deterioration, ordered by `better_is`),
#'   between the axis tick labels and the label.
#' @param y_lab Optional string controlling the y-axis label. When `NULL`
#'   (default), uses `"Directed Clinical Certainty"` for `type = "volcano"`, and
#'   `"Certainty Threshold"` for `type = "sensitivity"`.
#' @param facet Logical flag (`TRUE` by default). When `TRUE` and `x` contains
#'   `.by` grouping columns in `x$meta$group_cols`, facets the plot via
#'   [ggplot2::facet_wrap()].
#' @param include_summary Logical flag (`FALSE` by default). For
#'   `type = "volcano"`, adds thin marginal boxes at the right edge of each
#'   panel summarizing the distribution of `improvement_prob` and
#'   `deterioration_prob` across individuals
#'   (box = IQR, line = median, outer lines = 10th/90th percentiles).
#' @param summary_outer Logical flag (`TRUE` by default). When
#'   `include_summary = TRUE`, draws the outer quantile lines (10th and 90th
#'   percentiles). Set to `FALSE` to draw only the box and median.
#' @param summary_filled Logical flag (`FALSE` by default). When
#'   `include_summary = TRUE`, fills the summary boxes in addition to coloring
#'   their outlines. Improvement and deterioration are identified by a
#'   "Clinical change" legend.
#' @param ... Aesthetics passed to [ggplot2::geom_point()] (for
#'   `type = "volcano"`) or [ggplot2::geom_tile()] (for `type = "sensitivity"`),
#'   for example `colour` or `shape`. Only named aesthetics are accepted; any
#'   other name, including a former argument name, is an error, see the table
#'   below.
#'
#' @return A [ggplot2::ggplot()] object.
#'
#' @eval plot_arg_docs(plot.pnp_individual_certainty)
#'
#' @family plots
#' @seealso [peoplenotp_palettes] for the grayscale option and the colors of
#'   the plots.
#'
#' @examples
#' set.seed(2468)
#' draws_df <- tibble::tibble(
#'   id = rep(paste0("P", 1:8), each = 100),
#'   group = rep(rep(c("Waitlist", "Intervention"), each = 4), each = 100),
#'   .draw = rep(1:100, times = 8),
#'   .epred = stats::rnorm(
#'     800,
#'     mean = rep(seq(-8, 6, length.out = 8), each = 100),
#'     sd = 3
#'   )
#' )
#' res <- individual_certainty(
#'   draws_df,
#'   mid = c(3, 5),
#'   better_is = "lower",
#'   .by = group
#' )
#'
#' plot(res, mid_select = 5)
#' plot(res, mid_select = 5, color_by = "makowski_tier")
#' plot(res, type = "sensitivity", thresholds = c(0.6, 0.8, 0.95))
#' plot(res, type = "sensitivity", direction = "improvement")
#'
#' @export
plot.pnp_individual_certainty <- function(
  x,
  type = c("volcano", "sensitivity"),
  mid_select = NULL,
  color_by = c(
    "signed_certainty",
    "pd",
    "makowski_tier",
    "rope_prob",
    "improvement_prob",
    "deterioration_prob",
    "directed_certainty"
  ),
  thresholds = seq(0.50, 0.99, by = 0.01),
  direction = c("both", "improvement", "deterioration"),
  palette = "Temps",
  show_interval = TRUE,
  symmetric = FALSE,
  point_size = 2,
  alpha = 1,
  interval_alpha = 0.5,
  x_lab = NULL,
  y_lab = NULL,
  facet = TRUE,
  include_summary = FALSE,
  summary_outer = TRUE,
  summary_filled = FALSE,
  ...
) {
  if (identical(type, c("volcano", "sensitivity"))) {
    type <- "volcano"
  }

  if (
    !is.character(type) ||
      length(type) != 1L ||
      is.na(type) ||
      !type %in% c("volcano", "sensitivity")
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg type} must be either {.val volcano} or {.val sensitivity}.",
        "i" = "Received {.val {type}}."
      ),
      class = error_class("bad_type")
    )
  }

  check_alpha(alpha, "alpha")
  check_plot_dots(...names(), type)

  check_palette(palette)
  check_flag(include_summary, "include_summary")
  check_flag(summary_outer, "summary_outer")
  check_flag(summary_filled, "summary_filled")

  if (type == "sensitivity") {
    return(
      plot_individual_sensitivity(
        x = x,
        mid_select = mid_select,
        thresholds = thresholds,
        direction = direction,
        palette = palette,
        alpha = alpha,
        x_lab = x_lab,
        y_lab = y_lab,
        facet = facet,
        ...
      )
    )
  }

  allowed_colors <- c(
    "signed_certainty",
    "pd",
    "makowski_tier",
    "rope_prob",
    "improvement_prob",
    "deterioration_prob",
    "directed_certainty"
  )

  color_quo <- rlang::enquo(color_by)
  color_expr <- rlang::quo_get_expr(color_quo)

  if (missing(color_by)) {
    color_col <- "signed_certainty"
  } else if (is.symbol(color_expr)) {
    color_col <- rlang::as_string(color_expr)
  } else if (
    is.character(color_by) &&
      identical(color_by, allowed_colors)
  ) {
    color_col <- "signed_certainty"
  } else if (
    is.character(color_by) &&
      length(color_by) == 1L &&
      !is.na(color_by)
  ) {
    color_col <- color_by
  } else {
    color_col <- ""
  }

  if (!color_col %in% allowed_colors) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg color_by} must be one of {.or {.val {allowed_colors}}}.",
        "i" = "Received {.val {rlang::as_label(color_quo)}}."
      ),
      class = error_class("bad_color_by")
    )
  }

  check_flag(show_interval, "show_interval")

  check_flag(symmetric, "symmetric")

  check_alpha(interval_alpha, "interval_alpha")

  if (is.null(x_lab)) {
    x_lab <- if (isTRUE(show_interval)) {
      paste0("Posterior Median (with ", ci_label(x$meta$ci), ")")
    } else {
      "Posterior Median"
    }
  }

  if (is.null(y_lab)) {
    y_lab <- "Directed Clinical Certainty"
  }

  selected_mid <- resolve_print_mids(
    available_mids = x$meta$mid,
    mid_select = mid_select,
    mid_bounds = x$meta$mid_bounds,
    single = TRUE
  )

  plot_df <- dplyr::filter(x$individual_summary, mid == selected_mid)
  plot_df <- apply_group_levels(plot_df, x$meta)
  group_cols <- x$meta$group_cols %||% character(0)
  n_panels <- if (isTRUE(facet)) count_groups(plot_df, group_cols) else 1L
  step_idx <- match(selected_mid, x$meta$mid)
  if (!is.null(x$meta$mid_bounds) && !is.na(step_idx)) {
    r_low <- x$meta$mid_bounds$rope_low[[step_idx]]
    r_high <- x$meta$mid_bounds$rope_high[[step_idx]]
  } else if (all(c("rope_low", "rope_high") %in% names(plot_df))) {
    r_low <- plot_df$rope_low[[1]]
    r_high <- plot_df$rope_high[[1]]
  } else {
    r_low <- -selected_mid
    r_high <- selected_mid
  }

  if (x$meta$better_is == "lower") {
    left_label <- "\u2190 Improvement"
    right_label <- "Deterioration \u2192"
  } else {
    left_label <- "\u2190 Deterioration"
    right_label <- "Improvement \u2192"
  }
  # Cue line sits between the tick labels and the axis label
  cue_line <- paste(left_label, right_label, sep = strrep(" ", 12))

  color_labels <- c(
    signed_certainty = "Signed Certainty",
    pd = "PD",
    makowski_tier = "Evidence Tier",
    rope_prob = "% in ROPE",
    improvement_prob = "% Improvement",
    deterioration_prob = "% Deterioration",
    directed_certainty = "Directed Certainty"
  )

  color_scale <- if (is_grayscale()) {
    grayscale_color_scale(color_col)
  } else if (color_col == "makowski_tier") {
    ggplot2::scale_color_manual(values = palette_ramp(palette, 6L))
  } else if (color_col == "signed_certainty") {
    ggplot2::scale_color_gradientn(
      colours = palette_ramp(palette, 7L),
      limits = c(-1, 1),
      breaks = seq(-1, 1, by = 1),
      labels = scales::label_percent()
    )
  } else {
    ggplot2::scale_color_gradientn(
      colours = palette_ramp(palette, 7L),
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.25),
      labels = scales::label_percent()
    )
  }

  x_ref_low <- if (isTRUE(show_interval)) plot_df$ci_low else plot_df$median
  x_ref_high <- if (isTRUE(show_interval)) plot_df$ci_high else plot_df$median

  x_lim <- NULL
  if (isTRUE(symmetric)) {
    x_vals <- c(x_ref_low, x_ref_high, r_low, r_high)
    x_vals <- x_vals[is.finite(x_vals)]
    if (length(x_vals) > 0L) {
      x_max <- max(abs(x_vals))
      if (x_max > 0) {
        x_lim <- c(-x_max, x_max)
      }
    }
  }

  p <- ggplot2::ggplot(
    plot_df,
    ggplot2::aes(
      x = median,
      y = directed_certainty,
      color = .data[[color_col]]
    )
  ) +
    rlang::exec(geom_rope, x_range = c(r_low, r_high), !!!band_args("rope")) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dotted"
    )

  if (isTRUE(show_interval)) {
    p <- p +
      ggplot2::geom_errorbar(
        ggplot2::aes(xmin = ci_low, xmax = ci_high),
        orientation = "y",
        width = 0,
        alpha = interval_alpha
      )
  }

  p <- p +
    ggplot2::geom_point(
      size = point_size,
      alpha = alpha,
      ...
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::label_percent(),
      limits = c(0, 1),
      # Fewer ticks when the panels are stacked and therefore short
      breaks = if (facet_rows(n_panels) >= 2L) c(0, 0.5, 1) else seq(0, 1, by = 0.25),
      expand = ggplot2::expansion(mult = 0.06)
    ) +
    ggplot2::coord_cartesian(xlim = x_lim, clip = "off") +
    color_scale +
    ggplot2::labs(
      x = paste(cue_line, x_lab, sep = "\n"),
      y = y_lab,
      color = unname(color_labels[[color_col]])
    ) +
    colorbar_guide("colour", color_col != "makowski_tier")

  if (isTRUE(include_summary)) {
    p <- p +
      geom_rope_summary(outer = summary_outer, filled = summary_filled) +
      ggplot2::scale_fill_manual(
        name = "Clinical change",
        values = direction_colors(palette)
      ) +
      ggplot2::guides(
        fill = ggplot2::guide_legend(
          theme = ggplot2::theme(
            legend.key.width = ggplot2::unit(7, "mm"),
            legend.key.height = ggplot2::unit(7, "mm")
          )
        )
      ) +
      ggplot2::theme(
        panel.spacing.x = ggplot2::unit(12, "mm"),
        legend.title.position = "top",
        plot.margin = ggplot2::unit(c(5.5, 12, 5.5, 5.5), c("pt", "mm", "pt", "pt"))
      )
  }

  if (isTRUE(facet) && length(group_cols) > 0L) {
    p <- p + facet_by_group(group_cols, n_panels)
  }

  p
}

#' Build and plot the certainty sensitivity heatmap for `pnp_individual_certainty`
#'
#' @param x A `pnp_individual_certainty` object.
#' @param mid_select Optional subset of `x$meta$mid`.
#' @param thresholds Numeric vector of probability thresholds in `(0, 1]`.
#' @param direction `"both"`, `"improvement"`, or `"deterioration"`.
#' @param palette Fill palette name.
#' @param alpha Tile opacity in `[0, 1]`.
#' @param x_lab X-axis label.
#' @param y_lab Y-axis label.
#' @param facet Logical flag for `.by` group faceting.
#' @param ... Additional arguments passed to `geom_tile()`.
#'
#' @return A `ggplot` object.
#' @noRd
plot_individual_sensitivity <- function(
  x,
  mid_select = NULL,
  thresholds = seq(0.50, 0.99, by = 0.01),
  direction = c("both", "improvement", "deterioration"),
  palette = "Temps",
  alpha = 1,
  x_lab = NULL,
  y_lab = NULL,
  facet = TRUE,
  ...,
  call = rlang::caller_env()
) {
  direction <- check_direction(direction, call = call)
  check_thresholds(thresholds, call = call)

  selected_mids <- resolve_print_mids(
    available_mids = x$meta$mid,
    mid_select = mid_select,
    mid_bounds = x$meta$mid_bounds,
    single = FALSE,
    default_all = TRUE,
    call = call
  )

  build_sensitivity_plot(
    x = x,
    selected_mids = selected_mids,
    thresholds = thresholds,
    direction = direction,
    palette = palette,
    alpha = alpha,
    x_lab = x_lab %||% "Minimal Important Difference (MID)",
    y_lab = y_lab,
    facet = facet,
    label_prefix = "",
    ...,
    call = call
  )
}

#' Build and plot the joint certainty sensitivity heatmap
#'
#' @inheritParams plot_individual_sensitivity
#' @return A `ggplot` object.
#' @noRd
plot_joint_sensitivity <- function(
  x,
  mid_select = NULL,
  thresholds = seq(0.50, 0.99, by = 0.01),
  direction = c("both", "improvement", "deterioration"),
  palette = "Temps",
  alpha = 1,
  x_lab = NULL,
  y_lab = NULL,
  facet = TRUE,
  ...,
  call = rlang::caller_env()
) {
  direction <- check_direction(direction, call = call)
  check_thresholds(thresholds, call = call)

  selected_mids <- resolve_joint_mid_select(
    meta = x$meta,
    mid_select = mid_select,
    single = FALSE,
    default_all = TRUE,
    call = call
  )

  build_sensitivity_plot(
    x = x,
    selected_mids = selected_mids,
    thresholds = thresholds,
    direction = direction,
    palette = palette,
    alpha = alpha,
    x_lab = x_lab %||%
      paste0("Joint MID (", paste(x$meta$value_cols, collapse = " / "), ")"),
    y_lab = y_lab,
    facet = facet,
    label_prefix = "Joint ",
    ...,
    call = call
  )
}

#' Validate the `direction` argument of the sensitivity heatmap
#'
#' @param direction User-supplied `direction`.
#' @param call Environment reported as the error call.
#'
#' @return `"both"`, `"improvement"`, or `"deterioration"`.
#' @noRd
check_direction <- function(direction, call = rlang::caller_env()) {
  if (identical(direction, c("both", "improvement", "deterioration"))) {
    direction <- "both"
  }

  if (
    !is.character(direction) ||
      length(direction) != 1L ||
      is.na(direction) ||
      !direction %in% c("both", "improvement", "deterioration")
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg direction} must be one of {.val both}, {.val improvement}, or {.val deterioration}.",
        "i" = "Received {.val {direction}}."
      ),
      class = error_class("bad_direction"),
      call = call
    )
  }

  direction
}

#' Sensitivity heatmap shared by individual and joint certainty objects
#'
#' @param x A `pnp_individual_certainty` or `pnp_joint_certainty` object.
#' @param selected_mids MIDs to plot (resolved by the caller).
#' @param thresholds Probability thresholds in `(0, 1]`.
#' @param direction `"both"`, `"improvement"`, or `"deterioration"`.
#' @param palette Fill palette name.
#' @param alpha Tile opacity in `[0, 1]`.
#' @param x_lab X-axis label.
#' @param y_lab Y-axis label or `NULL` for the default.
#' @param facet Logical flag for `.by` group faceting.
#' @param label_prefix Prefix of the direction annotations (`"Joint "` for
#'   joint objects).
#' @param ... Additional arguments passed to `geom_tile()`.
#'
#' @return A `ggplot` object.
#' @noRd
build_sensitivity_plot <- function(
  x,
  selected_mids,
  thresholds,
  direction,
  palette,
  alpha,
  x_lab,
  y_lab,
  facet,
  label_prefix,
  ...,
  call = rlang::caller_env()
) {
  fill_scale <- resolve_sensitivity_fill_scale(
    palette = palette,
    direction = direction,
    call = call
  )

  if (is.null(y_lab)) {
    y_lab <- "Certainty Threshold"
  }

  group_cols <- x$meta$group_cols %||% character(0)
  thresh_vals <- sort(unique(thresholds))
  t_base <- min(thresh_vals)
  t_step <- if (length(thresh_vals) > 1L) min(diff(thresh_vals)) else 0.01
  t_span <- (max(thresh_vals) - t_base) + t_step

  grid_df <- build_sensitivity_grid(
    individual_summary = direction_summary(x),
    selected_mids = selected_mids,
    thresholds = thresh_vals,
    group_cols = group_cols,
    direction = direction,
    t_base = t_base,
    t_step = t_step
  )
  # Labelled MIDs (asymmetric or joint) are discrete x positions
  if (is.character(selected_mids)) {
    grid_df$mid <- factor(grid_df$mid, levels = selected_mids)
  }
  grid_df <- apply_group_levels(grid_df, x$meta)
  n_panels <- if (isTRUE(facet)) count_groups(grid_df, group_cols) else 1L

  if (direction == "both") {
    x_annot <- if (is.character(selected_mids)) {
      (length(selected_mids) + 1) / 2
    } else {
      mean(range(selected_mids))
    }
    y_annot <- t_span * 1.12
    y_lim <- t_span * 1.24
    y_breaks <- seq(-t_span, t_span, length.out = 5)

    p <- ggplot2::ggplot(
      grid_df,
      ggplot2::aes(
        x = mid,
        y = y_tile,
        fill = prop_certain
      )
    ) +
      ggplot2::geom_tile(
        ggplot2::aes(height = tile_height),
        alpha = alpha,
        ...
      ) +
      ggplot2::geom_hline(
        yintercept = 0,
        linetype = "dotted"
      ) +
      ggplot2::annotate(
        "label",
        x = x_annot,
        y = y_annot,
        label = paste0(label_prefix, "Improvement"),
        label.r = ggplot2::unit(0, "lines"),
        size = cue_text_size(n_panels)
      ) +
      ggplot2::annotate(
        "label",
        x = x_annot,
        y = -y_annot,
        label = paste0(label_prefix, "Deterioration"),
        label.r = ggplot2::unit(0, "lines"),
        size = cue_text_size(n_panels)
      ) +
      ggplot2::scale_y_continuous(
        labels = function(b) scales::label_percent()(t_base + abs(b)),
        limits = c(-y_lim, y_lim),
        breaks = y_breaks
      ) +
      ggplot2::coord_cartesian(clip = "off") +
      fill_scale +
      ggplot2::labs(
        x = x_lab,
        y = y_lab,
        fill = "Proportion Certain"
      ) +
      colorbar_guide("fill")
  } else {
    p <- ggplot2::ggplot(
      grid_df,
      ggplot2::aes(
        x = mid,
        y = y_tile,
        fill = prop_certain
      )
    ) +
      ggplot2::geom_tile(
        ggplot2::aes(height = tile_height),
        alpha = alpha,
        ...
      ) +
      ggplot2::scale_y_continuous(
        labels = scales::label_percent(),
        limits = c(t_base - t_step / 2, max(thresh_vals) + t_step / 2)
      ) +
      fill_scale +
      ggplot2::labs(
        x = x_lab,
        y = y_lab,
        fill = "Proportion Certain"
      ) +
      colorbar_guide("fill")
  }

  # Long labels of labelled MIDs (asymmetric or joint) go on several rows
  if (is.character(selected_mids)) {
    label_rows <- axis_label_rows(selected_mids, n_panels)
    if (label_rows > 1L) {
      p <- p +
        ggplot2::scale_x_discrete(guide = ggplot2::guide_axis(n.dodge = label_rows))
    }
  }

  if (isTRUE(facet) && length(group_cols) > 0L) {
    p <- p + facet_by_group(group_cols, n_panels)
  }

  p
}

#' Resolve continuous fill scale for sensitivity heatmap tiles
#'
#' @param palette Palette name.
#' @param direction `"both"`, `"improvement"`, or `"deterioration"`.
#'
#' @return A `ggplot2` continuous fill scale.
#' @noRd
resolve_sensitivity_fill_scale <- function(
  palette,
  direction = "both",
  call = rlang::caller_env()
) {
  check_palette(palette, call = call)
  if (is_grayscale(call = call)) {
    return(grayscale_fill_scale())
  }
  opts <- palette_options()
  carto_options <- opts$carto
  viridis_options <- opts$viridis

  scale_limits <- c(0, 1)
  scale_breaks <- seq(0, 1, by = 0.25)
  scale_labels <- scales::label_percent()

  if (palette %in% carto_options) {
    rcartocolor::scale_fill_carto_c(
      palette = palette,
      direction = -1,
      limits = scale_limits,
      breaks = scale_breaks,
      labels = scale_labels
    )
  } else if (palette %in% viridis_options) {
    ggplot2::scale_fill_viridis_c(
      option = palette,
      limits = scale_limits,
      breaks = scale_breaks,
      labels = scale_labels
    )
  } else {
    ggplot2::scale_fill_gradientn(
      colours = unname(peoplenotp::custom_palettes[[palette]]),
      limits = scale_limits,
      breaks = scale_breaks,
      labels = scale_labels
    )
  }
}

#' Plot a 2D Joint Scatter or Sensitivity Plot for `pnp_joint_certainty` objects
#'
#' @description
#' Visualizes the joint probabilities of meaningful change as either:
#' * **`type = "scatter"` (default):** A 2D joint clinical scatter plot displaying
#'   posterior medians and credible intervals for two outcomes on the x- and
#'   y-axes, overlaid with a 2D ROPE rectangle via [geom_rope()] and an optional
#'   2D Region of Practical Significance target quadrant via [geom_rops()].
#' * **`type = "sensitivity"`:** A 2D certainty sensitivity heatmap
#'   (`geom_tile()`) across joint `mid` steps on the x-axis and probability
#'   `thresholds` on the y-axis, where tile fill represents the proportion of
#'   individuals whose joint probability of meaningful change reaches the threshold.
#'
#' @param x An object of class `"pnp_joint_certainty"`.
#' @param type Character string selecting the visualization type: `"scatter"`
#'   (default) or `"sensitivity"`.
#' @param mid_select Optional selector choosing which joint `mid` step(s) from
#'   `x$meta$mid` to plot, by the label shown in the output (e.g.,
#'   `"5.0 / 2.0"`) or by one MID value per outcome (e.g., `c(5, 2)`); never by
#'   position. For `type = "scatter"`, must select a single step (defaults to
#'   the first step). For `type = "sensitivity"`, can select multiple labels
#'   (defaults to all steps).
#' @param outcomes_select Optional character or integer vector of length 2
#'   selecting which two outcomes from `x$meta$value_cols` to display on the x-
#'   and y-axes when `type = "scatter"` and more than two outcomes were analyzed.
#'   Defaults to the first two outcomes in `x$meta$value_cols`.
#' @param color_by Variable used to color points and error bars when
#'   `type = "scatter"`. Can be supplied as a character string or unquoted name.
#'   Must be one of `"signed_certainty"` (default), `"joint_pd"` (or `"pd"`),
#'   `"makowski_tier"`, `"joint_rope_prob"` (or `"rope_prob"`),
#'   `"joint_improvement_prob"` (or `"improvement_prob"`),
#'   `"joint_deterioration_prob"` (or `"deterioration_prob"`), or
#'   `"directed_certainty"`.
#' @param thresholds Numeric vector of probability thresholds in `(0, 1]` mapped
#'   to the y-axis when `type = "sensitivity"`. Defaults to
#'   `seq(0.50, 0.99, by = 0.01)`.
#' @param direction Character string specifying which clinical direction(s) to
#'   display when `type = "sensitivity"`: `"both"` (default, mirrored butterfly
#'   heatmap), `"improvement"`, or `"deterioration"`.
#' @param palette Character string specifying the fill palette when
#'   `type = "sensitivity"`. Defaults to `"Temps"`. The scatter plot always
#'   uses `"Temps"`. Ignored when `options(peoplenotp.palette = "grayscale")`,
#'   see [peoplenotp_palettes].
#' @param show_interval Logical flag (`TRUE` by default). For `type = "scatter"`, draws
#'   horizontal and vertical CrI error bars when `TRUE`.
#' @param show_rops Logical flag (`TRUE` by default). For `type = "scatter"`,
#'   highlights the 2D target quadrant of joint improvement via [geom_rops()].
#' @param point_size Numeric controlling point size in the joint plot (default
#'   `2`).
#' @param alpha Numeric in `[0, 1]` controlling point/tile opacity
#'   (default `1`).
#' @param interval_alpha Numeric in `[0, 1]` controlling error bar opacity in
#'   the joint plot (default `0.4`).
#' @param x_lab Optional string controlling the x-axis label. For
#'   `type = "scatter"` the default is the outcome name only (long titles are
#'   cut off); a caption states "Points: posterior medians. Bars: 95% CrI.",
#'   with the level of the `ci` of [joint_certainty()]. The caption is dropped
#'   when both `x_lab` and `y_lab` are given.
#' @param y_lab Optional string controlling the y-axis label.
#' @param facet Logical flag (`TRUE` by default). When `TRUE` and `x` contains
#'   `.by` grouping columns in `x$meta$group_cols`, facets the plot via
#'   [ggplot2::facet_wrap()].
#' @param ... Aesthetics passed to [ggplot2::geom_point()] (for
#'   `type = "scatter"`) or [ggplot2::geom_tile()] (for `type = "sensitivity"`),
#'   for example `colour` or `shape`. Only named aesthetics are accepted; any
#'   other name, including a former argument name, is an error, see the table
#'   below.
#'
#' @return A [ggplot2::ggplot()] object.
#'
#' @eval plot_arg_docs(plot.pnp_joint_certainty)
#'
#' @family plots
#' @seealso [peoplenotp_palettes] for the grayscale option and the colors of
#'   the plots.
#'
#' @examples
#' set.seed(1357)
#' draws_df <- tibble::tibble(
#'   id = rep(paste0("P", 1:8), each = 100),
#'   group = rep(rep(c("Waitlist", "Intervention"), each = 4), each = 100),
#'   .draw = rep(1:100, times = 8),
#'   strength = stats::rnorm(
#'     800,
#'     mean = rep(seq(-2, 8, length.out = 8), each = 100),
#'     sd = 2
#'   ),
#'   anxiety = stats::rnorm(
#'     800,
#'     mean = rep(seq(3, -5, length.out = 8), each = 100),
#'     sd = 1.5
#'   )
#' )
#' res <- joint_certainty(
#'   draws_df,
#'   values = c(strength, anxiety),
#'   mid = list(strength = c(3, 4), anxiety = c(1, 2)),
#'   better_is = c("higher", "lower"),
#'   .by = group
#' )
#'
#' plot(res)
#' plot(res, type = "sensitivity", thresholds = c(0.6, 0.8, 0.95))
#'
#' @export
plot.pnp_joint_certainty <- function(
  x,
  type = c("scatter", "sensitivity"),
  mid_select = NULL,
  outcomes_select = NULL,
  color_by = c(
    "signed_certainty",
    "joint_pd",
    "makowski_tier",
    "joint_rope_prob",
    "joint_improvement_prob",
    "joint_deterioration_prob",
    "directed_certainty"
  ),
  thresholds = seq(0.50, 0.99, by = 0.01),
  direction = c("both", "improvement", "deterioration"),
  palette = "Temps",
  show_interval = TRUE,
  show_rops = TRUE,
  point_size = 2,
  alpha = 1,
  interval_alpha = 0.4,
  x_lab = NULL,
  y_lab = NULL,
  facet = TRUE,
  ...
) {
  if (identical(type, c("scatter", "sensitivity"))) {
    type <- "scatter"
  }

  if (
    !is.character(type) ||
      length(type) != 1L ||
      is.na(type) ||
      !type %in% c("scatter", "sensitivity")
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg type} must be either {.val scatter} or {.val sensitivity}.",
        "i" = "Received {.val {type}}."
      ),
      class = error_class("bad_type")
    )
  }

  check_alpha(alpha, "alpha")
  # The former `outcome` partially matches `outcomes_select` and never reaches
  # `...`, so the names of the call are checked as well
  former_in_call <- intersect(names(sys.call()), names(plot_former_names))
  check_plot_dots(c(...names(), former_in_call), type)

  if (type == "sensitivity") {
    return(
      plot_joint_sensitivity(
        x = x,
        mid_select = mid_select,
        thresholds = thresholds,
        direction = direction,
        palette = palette,
        alpha = alpha,
        x_lab = x_lab,
        y_lab = y_lab,
        facet = facet,
        ...
      )
    )
  }

  allowed_colors <- c(
    "signed_certainty",
    "joint_pd",
    "pd",
    "makowski_tier",
    "joint_rope_prob",
    "rope_prob",
    "joint_improvement_prob",
    "improvement_prob",
    "joint_deterioration_prob",
    "deterioration_prob",
    "directed_certainty"
  )

  color_quo <- rlang::enquo(color_by)
  color_expr <- rlang::quo_get_expr(color_quo)

  if (missing(color_by)) {
    color_col <- "signed_certainty"
  } else if (is.symbol(color_expr)) {
    color_col <- rlang::as_string(color_expr)
  } else if (is.character(color_by) && length(color_by) > 1L) {
    color_col <- "signed_certainty"
  } else if (
    is.character(color_by) &&
      length(color_by) == 1L &&
      !is.na(color_by)
  ) {
    color_col <- color_by
  } else {
    color_col <- ""
  }

  if (!color_col %in% allowed_colors) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg color_by} must be one of {.or {.val {unique(allowed_colors)}}}.",
        "i" = "Received {.val {rlang::as_label(color_quo)}}."
      ),
      class = error_class("bad_color_by")
    )
  }

  alias_map <- c(
    pd = "joint_pd",
    rope_prob = "joint_rope_prob",
    improvement_prob = "joint_improvement_prob",
    deterioration_prob = "joint_deterioration_prob"
  )
  if (color_col %in% names(alias_map)) {
    color_col <- unname(alias_map[[color_col]])
  }

  check_flag(show_interval, "show_interval")

  check_flag(show_rops, "show_rops")

  check_alpha(interval_alpha, "interval_alpha")

  selected_mid <- resolve_joint_mid_select(
    meta = x$meta,
    mid_select = mid_select,
    single = TRUE,
    default_all = FALSE
  )

  pair_cols <- resolve_outcomes_select(x$meta$value_cols, outcomes_select)
  col_x <- pair_cols[[1]]
  col_y <- pair_cols[[2]]

  step_idx <- match(selected_mid, x$meta$mid)
  if (!is.null(x$meta$rope_low_grid) && !is.null(x$meta$rope_high_grid)) {
    low_x <- as.numeric(x$meta$rope_low_grid[step_idx, col_x])
    high_x <- as.numeric(x$meta$rope_high_grid[step_idx, col_x])
    low_y <- as.numeric(x$meta$rope_low_grid[step_idx, col_y])
    high_y <- as.numeric(x$meta$rope_high_grid[step_idx, col_y])
  } else {
    mid_x <- as.numeric(x$meta$mid_grid[step_idx, col_x])
    mid_y <- as.numeric(x$meta$mid_grid[step_idx, col_y])
    low_x <- -mid_x
    high_x <- mid_x
    low_y <- -mid_y
    high_y <- mid_y
  }
  dir_x <- unname(x$meta$better_is[[col_x]])
  dir_y <- unname(x$meta$better_is[[col_y]])

  plot_df <- dplyr::filter(x$individual_summary, mid == selected_mid)
  plot_df <- apply_group_levels(plot_df, x$meta)
  group_cols <- x$meta$group_cols %||% character(0)
  n_panels <- if (isTRUE(facet)) count_groups(plot_df, group_cols) else 1L

  med_x_col <- paste0("median_", col_x)
  low_x_col <- paste0("ci_low_", col_x)
  high_x_col <- paste0("ci_high_", col_x)

  med_y_col <- paste0("median_", col_y)
  low_y_col <- paste0("ci_low_", col_y)
  high_y_col <- paste0("ci_high_", col_y)

  # Outcome name only; long titles are cut off, so the interval wording goes
  # into a caption
  caption <- if (!is.null(x_lab) && !is.null(y_lab)) {
    NULL
  } else if (isTRUE(show_interval)) {
    paste0("Points: posterior medians. Bars: ", ci_label(x$meta$ci), ".")
  } else {
    "Points: posterior medians."
  }
  x_lab <- x_lab %||% col_x
  y_lab <- y_lab %||% col_y

  color_labels <- c(
    signed_certainty = "Signed Certainty",
    joint_pd = "Joint PD",
    makowski_tier = "Evidence Tier",
    joint_rope_prob = "Joint % in ROPE",
    joint_improvement_prob = "Joint % Improvement",
    joint_deterioration_prob = "Joint % Deterioration",
    directed_certainty = "Directed Certainty"
  )

  color_scale <- if (is_grayscale()) {
    grayscale_color_scale(color_col)
  } else if (color_col == "makowski_tier") {
    rcartocolor::scale_color_carto_d(palette = "Temps", direction = -1)
  } else if (color_col == "signed_certainty") {
    rcartocolor::scale_color_carto_c(
      palette = "Temps",
      direction = -1,
      limits = c(-1, 1),
      breaks = seq(-1, 1, by = 1),
      labels = scales::label_percent()
    )
  } else {
    rcartocolor::scale_color_carto_c(
      palette = "Temps",
      direction = -1,
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.25),
      labels = scales::label_percent()
    )
  }

  p <- ggplot2::ggplot(
    plot_df,
    ggplot2::aes(
      x = .data[[med_x_col]],
      y = .data[[med_y_col]],
      color = .data[[color_col]]
    )
  )

  if (isTRUE(show_rops)) {
    p <- p +
      rlang::exec(
        geom_rops,
        x_range = c(low_x, high_x),
        y_range = c(low_y, high_y),
        better_is = c(dir_x, dir_y),
        !!!band_args("rops")
      )
  }

  p <- p +
    rlang::exec(
      geom_rope,
      x_range = c(low_x, high_x),
      y_range = c(low_y, high_y),
      linetype = "dashed",
      !!!band_args("rope")
    ) +
    ggplot2::geom_vline(xintercept = 0, linetype = "dotted") +
    ggplot2::geom_hline(yintercept = 0, linetype = "dotted")

  if (isTRUE(show_interval)) {
    p <- p +
      ggplot2::geom_errorbar(
        ggplot2::aes(xmin = .data[[low_x_col]], xmax = .data[[high_x_col]]),
        orientation = "y",
        width = 0,
        alpha = interval_alpha
      ) +
      ggplot2::geom_errorbar(
        ggplot2::aes(ymin = .data[[low_y_col]], ymax = .data[[high_y_col]]),
        width = 0,
        alpha = interval_alpha
      )
  }

  p <- p +
    ggplot2::geom_point(
      size = point_size,
      alpha = alpha,
      ...
    ) +
    color_scale +
    ggplot2::labs(
      x = x_lab,
      y = y_lab,
      color = unname(color_labels[[color_col]]),
      caption = caption
    ) +
    colorbar_guide("colour", color_col != "makowski_tier")

  if (isTRUE(facet) && length(group_cols) > 0L) {
    p <- p + facet_by_group(group_cols, n_panels)
  }

  p
}
