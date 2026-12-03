# Helpers for the plot tests. The main safeguard is `plot_spec()`, which writes
# what a reader sees as text: labels, axis and legend labels, panel ranges, the
# colors used, and the text and position of every annotation. A few SVG
# snapshots (vdiffr, test-plots-svg.R) back it up locally.

with_palette <- function(mode, code) {
  old <- options(peoplenotp.palette = mode)
  on.exit(options(old))
  force(code)
}

# CIE L* (0 = black, 100 = white), base R only
lightness <- function(cols) {
  rgb <- t(grDevices::col2rgb(cols)) / 255
  unname(grDevices::convertColor(rgb, from = "sRGB", to = "Lab")[, "L"])
}

fmt_num <- function(x) formatC(x, digits = 3, format = "f")

plot_spec <- function(p) {
  b <- ggplot2::ggplot_build(p)
  labs <- ggplot2::get_labs(p)
  out <- character(0)

  for (nm in c("title", "subtitle", "caption", "x", "y", "colour", "fill")) {
    if (!is.null(labs[[nm]])) {
      out <- c(out, paste0("label ", nm, ": ", labs[[nm]]))
    }
  }

  facet <- class(p$facet)[[1]]
  if (inherits(p$facet, "FacetWrap")) {
    facet <- paste0(facet, " by ", paste(names(p$facet$params$facets), collapse = " + "))
  }
  out <- c(out, paste0("facet: ", facet))

  pp <- b$layout$panel_params[[1]]
  out <- c(
    out,
    paste0("x range: ", paste(fmt_num(pp$x.range), collapse = " to ")),
    paste0("y range: ", paste(fmt_num(pp$y.range), collapse = " to ")),
    paste0("x labels: ", paste(stats::na.omit(pp$x$get_labels()), collapse = " | ")),
    paste0("y labels: ", paste(stats::na.omit(pp$y$get_labels()), collapse = " | "))
  )

  x_scale <- p$scales$get_scales("x")
  if (!is.null(x_scale) && inherits(x_scale$guide, "GuideAxis")) {
    out <- c(out, paste0("x axis label rows: ", x_scale$guide$params$n.dodge %||% 1L))
  }

  for (sc in b$plot$scales$scales) {
    if (any(sc$aesthetics %in% c("x", "y"))) {
      next
    }
    labels <- tryCatch(as.character(sc$get_labels()), error = function(e) "?")
    out <- c(
      out,
      paste0(
        "scale ", paste(sc$aesthetics, collapse = "/"), " (", class(sc)[[1]], "): ",
        paste(labels, collapse = " | ")
      )
    )
  }

  for (i in seq_along(p$layers)) {
    d <- b$data[[i]]
    geom <- sub("^Geom", "", class(p$layers[[i]]$geom)[[1]])
    cols <- sort(unique(stats::na.omit(c(d$colour, d$fill))))
    line <- paste0("layer ", i, " ", geom, ": ", nrow(d), " rows")
    if (length(cols) > 0L) {
      line <- paste0(line, ", colors ", paste(cols, collapse = " "))
    }
    if ("alpha" %in% names(d) && length(stats::na.omit(unique(d$alpha))) > 0L) {
      line <- paste0(line, ", alpha ", paste(unique(stats::na.omit(d$alpha)), collapse = "/"))
    }
    if ("label" %in% names(d)) {
      line <- paste0(
        line, ", text '", paste(unique(d$label), collapse = "' '"),
        "' at x = ", paste(unique(d$x), collapse = "/"),
        ", hjust = ", paste(unique(d$hjust), collapse = "/"),
        ", size = ", paste(unique(d$size), collapse = "/")
      )
    }
    out <- c(out, line)
  }
  out
}

# Every piece of text a plot shows, except the facet labels (user data)
plot_text <- function(p) {
  b <- ggplot2::ggplot_build(p)
  labs <- ggplot2::get_labs(p)
  fixed <- unlist(
    labs[intersect(names(labs), c("title", "subtitle", "caption", "x", "y", "colour", "fill"))],
    use.names = FALSE
  )
  annotations <- unlist(lapply(b$data, function(d) {
    if ("label" %in% names(d)) as.character(d$label)
  }))
  pp <- b$layout$panel_params[[1]]
  axes <- stats::na.omit(c(pp$x$get_labels(), pp$y$get_labels()))
  legends <- unlist(lapply(b$plot$scales$scales, function(sc) {
    if (!any(sc$aesthetics %in% c("x", "y"))) {
      tryCatch(as.character(sc$get_labels()), error = function(e) character(0))
    }
  }))
  as.character(c(fixed, annotations, axes, legends))
}

build_plot_cases <- function() {
  d <- make_print_draws()
  d_long <- d
  d_long$group <- rep(
    c(
      "Waiting list control condition (usual care)",
      "Brief psychodynamic intervention",
      "Cognitive behavioural therapy, 12 weeks",
      "Mindfulness-based stress reduction"
    ),
    each = 3 * 300
  )
  ind <- individual_certainty(d, mid = c(10, 15, 20), .by = group, better_is = "lower")
  ind_high <- individual_certainty(d, mid = c(10, 15), better_is = "higher")
  ind_long <- individual_certainty(d_long, mid = 15, .by = group, better_is = "lower")
  ind_asym <- individual_certainty(
    d,
    mid = list(c(-15, 15), c(-20, 10), c(-12.5, 17.5)),
    better_is = "lower"
  )
  ind_many <- individual_certainty(
    d,
    mid = lapply(1:6, function(i) c(-5 * i, 5 * i)),
    better_is = "lower"
  )
  joint <- joint_certainty(
    d,
    values = c(.epred, y2),
    mid = list(c(10, 15, 20), c(3, 4, 5)),
    .by = group,
    better_is = c("lower", "higher")
  )
  thr <- c(0.5, 0.75, 0.9)

  list(
    volcano = plot(ind, mid_select = 15),
    volcano_no_interval = plot(ind_high, mid_select = 10, show_interval = FALSE, symmetric = TRUE),
    volcano_tiers = plot(ind, mid_select = 15, color_by = "makowski_tier"),
    volcano_probability = plot(ind, mid_select = 15, color_by = "improvement_prob"),
    volcano_summary = plot(ind, mid_select = 15, include_summary = TRUE, summary_filled = TRUE),
    volcano_long_labels = plot(ind_long, include_summary = TRUE),
    volcano_higher_is_better = plot(ind_high, mid_select = 10),
    sensitivity_both = plot(ind, type = "sensitivity", thresholds = thr),
    sensitivity_improvement = plot(ind, type = "sensitivity", thresholds = thr, direction = "improvement"),
    sensitivity_deterioration = plot(ind, type = "sensitivity", thresholds = thr, direction = "deterioration"),
    sensitivity_labelled_mids = plot(ind_asym, type = "sensitivity", thresholds = thr),
    sensitivity_many_labelled_mids = plot(ind_many, type = "sensitivity", thresholds = thr),
    scatter = plot(joint, mid_select = "10.0 / 3.0"),
    scatter_tiers = plot(joint, mid_select = "10.0 / 3.0", color_by = "makowski_tier", show_rops = FALSE),
    scatter_no_interval = plot(joint, mid_select = "10.0 / 3.0", show_interval = FALSE, facet = FALSE),
    joint_sensitivity_both = plot(joint, type = "sensitivity", thresholds = thr),
    joint_sensitivity_improvement = plot(joint, type = "sensitivity", thresholds = thr, direction = "improvement"),
    joint_sensitivity_deterioration = plot(joint, type = "sensitivity", thresholds = thr, direction = "deterioration")
  )
}

# Plots built under a palette mode, cached per mode
plot_cases <- local({
  cache <- list()
  function(mode = "default") {
    if (is.null(cache[[mode]])) {
      cache[[mode]] <<- with_palette(mode, build_plot_cases())
    }
    cache[[mode]]
  }
})

spec_text <- function(name, mode = "default") {
  c(paste0("== ", name, " (", mode, " palette) =="), plot_spec(plot_cases(mode)[[name]]))
}

# Smallest panel height (inches) of a plot drawn at `width` x `height` inches
panel_height_in <- function(p, width = 6.5, height = 4) {
  grDevices::pdf(NULL, width = width, height = height)
  on.exit(grDevices::dev.off())
  g <- ggplot2::ggplotGrob(p)
  grid::grid.newpage()
  grid::grid.draw(g)
  u <- g$heights
  type <- grid::unitType(u)
  fixed <- vapply(seq_along(u), function(i) {
    if (type[[i]] == "null") NA_real_ else grid::convertHeight(u[i], "in", valueOnly = TRUE)
  }, numeric(1))
  nul <- ifelse(is.na(fixed), as.numeric(u), 0)
  h <- ifelse(is.na(fixed), (height - sum(fixed, na.rm = TRUE)) * nul / sum(nul), fixed)
  min(h[g$layout$t[grepl("^panel", g$layout$name)]])
}
