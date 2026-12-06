# Plots: text specification snapshots for every plot type and direction,
# properties that must hold for all plots (ASCII text apart from the volcano
# arrows, CrI wording, no
# warnings), palettes, and the theme's font fallback.

# Specification snapshots ---------------------------------------------------

test_that("volcano plot specifications", {
  cat_spec <- function(name) cat(spec_text(name), sep = "\n")
  expect_snapshot(cat_spec("volcano"))
  expect_snapshot(cat_spec("volcano_no_interval"))
  expect_snapshot(cat_spec("volcano_tiers"))
  expect_snapshot(cat_spec("volcano_probability"))
  expect_snapshot(cat_spec("volcano_summary"))
  expect_snapshot(cat_spec("volcano_long_labels"))
  expect_snapshot(cat_spec("volcano_higher_is_better"))
})

test_that("individual sensitivity plot specifications, every direction", {
  cat_spec <- function(name) cat(spec_text(name), sep = "\n")
  expect_snapshot(cat_spec("sensitivity_both"))
  expect_snapshot(cat_spec("sensitivity_improvement"))
  expect_snapshot(cat_spec("sensitivity_deterioration"))
  expect_snapshot(cat_spec("sensitivity_labelled_mids"))
  expect_snapshot(cat_spec("sensitivity_many_labelled_mids"))
})

test_that("joint plot specifications, every direction", {
  cat_spec <- function(name) cat(spec_text(name), sep = "\n")
  expect_snapshot(cat_spec("scatter"))
  expect_snapshot(cat_spec("scatter_tiers"))
  expect_snapshot(cat_spec("scatter_no_interval"))
  expect_snapshot(cat_spec("joint_sensitivity_both"))
  expect_snapshot(cat_spec("joint_sensitivity_improvement"))
  expect_snapshot(cat_spec("joint_sensitivity_deterioration"))
})

test_that("grayscale plot specifications", {
  cat_spec <- function(name) cat(spec_text(name, "grayscale"), sep = "\n")
  expect_snapshot(cat_spec("volcano"))
  expect_snapshot(cat_spec("volcano_tiers"))
  expect_snapshot(cat_spec("volcano_summary"))
  expect_snapshot(cat_spec("sensitivity_both"))
  expect_snapshot(cat_spec("scatter"))
  expect_snapshot(cat_spec("scatter_tiers"))
  expect_snapshot(cat_spec("joint_sensitivity_improvement"))
})

# Properties of every plot ------------------------------------------------------

for (mode in c("default", "grayscale")) {
  local({
    mode <- mode

    test_that(paste("plot text is ASCII except direction arrows,", mode, "palette"), {
      for (nm in names(plot_cases(mode))) {
        text <- plot_text(plot_cases(mode)[[nm]])
        expect_gt(length(text), 3L)
        expect_false(any(grepl("[^ -~\n\u2190\u2192]", text)), label = nm)
      }
    })

    test_that(paste("plots never say CI or Credible Interval,", mode, "palette"), {
      for (nm in names(plot_cases(mode))) {
        text <- paste(plot_text(plot_cases(mode)[[nm]]), collapse = "\n")
        expect_false(grepl("\\bCI\\b", text), label = nm)
        expect_false(grepl("Credible Interval", text, ignore.case = TRUE), label = nm)
      }
    })

    test_that(paste("building and drawing never warns,", mode, "palette"), {
      for (nm in names(plot_cases(mode))) {
        p <- plot_cases(mode)[[nm]]
        expect_no_warning(ggplot2::ggplotGrob(p))
        expect_no_warning(ggplot2::ggplot_build(p))
      }
    })
  })
}

test_that("the interval label follows the ci of the result", {
  d <- make_print_draws()
  ind <- individual_certainty(d, mid = 15, better_is = "lower", ci = 0.9)
  expect_identical(
    ggplot2::get_labs(plot(ind))$x,
    "\u2190 Improvement            Deterioration \u2192\nPosterior Median (with 90% CrI)"
  )
  expect_identical(
    ggplot2::get_labs(plot(ind, show_interval = FALSE))$x,
    "\u2190 Improvement            Deterioration \u2192\nPosterior Median"
  )

  joint <- joint_certainty(
    d,
    values = c(.epred, y2),
    mid = list(15, 4),
    better_is = c("lower", "higher"),
    ci = 0.8
  )
  labs <- ggplot2::get_labs(plot(joint))
  expect_identical(labs$x, ".epred")
  expect_identical(labs$y, "y2")
  expect_identical(labs$caption, "Points: posterior medians. Bars: 80% CrI.")
  expect_identical(
    ggplot2::get_labs(plot(joint, show_interval = FALSE))$caption,
    "Points: posterior medians."
  )
  custom <- ggplot2::get_labs(plot(joint, x_lab = "A", y_lab = "B"))
  expect_null(custom$caption)

  ind975 <- individual_certainty(d, mid = 15, better_is = "lower", ci = 0.975)
  expect_match(ggplot2::get_labs(plot(ind975))$x, "97.5% CrI", fixed = TRUE)
})

# Layout ------------------------------------------------------------------------

test_that("direction cues are in the x-axis title, not boxes over the data", {
  p <- plot_cases()$volcano
  expect_identical(
    ggplot2::get_labs(p)$x,
    "\u2190 Improvement            Deterioration \u2192\nPosterior Median (with 95% CrI)"
  )
  expect_length(Filter(function(l) inherits(l$geom, "GeomLabel"), p$layers), 0L)
  expect_identical(
    ggplot2::get_labs(plot_cases()$volcano_higher_is_better)$x,
    "\u2190 Deterioration            Improvement \u2192\nPosterior Median (with 95% CrI)"
  )
})

test_that("the volcano plot has headroom above 100% and below 0%", {
  b <- ggplot2::ggplot_build(plot_cases()$volcano)
  y_range <- b$layout$panel_params[[1]]$y.range
  expect_lt(y_range[[1]], 0)
  expect_gt(y_range[[2]], 1)
  expect_lt(y_range[[2]], 1.1)
})

test_that("the joint scatter plot keeps its own interval opacity of 0.4", {
  expect_identical(formals(plot.pnp_joint_certainty)$interval_alpha, 0.4)
})

test_that("long .by labels are wrapped in the strips", {
  p <- plot_cases()$volcano_long_labels
  labeller <- p$facet$params$labeller
  labelled <- labeller(data.frame(
    group = "Cognitive behavioural therapy, 12 weeks",
    stringsAsFactors = FALSE
  ))
  expect_match(labelled[[1]], "\n", fixed = TRUE)
  expect_true(all(nchar(strsplit(labelled[[1]], "\n", fixed = TRUE)[[1]]) <= 27L))

  expect_identical(strip_wrap_width(1), 55L)
  expect_identical(strip_wrap_width(2), 27L)
  expect_identical(strip_wrap_width(4), 27L)
  expect_identical(strip_wrap_width(6), 18L)
  expect_identical(strip_wrap_width(12), 13L)
})

test_that("long labelled MIDs on the heatmap x axis go on several rows", {
  expect_identical(axis_label_rows(c("[-5.0, 5.0]", "[-10.0, 10.0]"), 1), 1L)
  many <- sprintf("[-%d.0, %d.0]", 10 * 1:8, 10 * 1:8)
  expect_gt(axis_label_rows(many, 1), 1L)
  expect_lte(axis_label_rows(rep("a very long label indeed, much too long", 12), 4), 3L)

  spec <- spec_text("sensitivity_many_labelled_mids")
  expect_true(any(grepl("^x axis label rows: 2", spec)))
  expect_false(any(grepl("^x axis label rows", spec_text("sensitivity_labelled_mids"))))
})

test_that("two legends of the volcano plot do not overflow: titles on top", {
  d <- make_print_draws()
  ind <- individual_certainty(d, mid = 15, .by = group, better_is = "lower")
  p <- plot(ind, include_summary = TRUE)
  expect_identical(p$theme$legend.title.position, "top")
  expect_null(plot(ind)$theme$legend.title.position)
})

# Palettes ----------------------------------------------------------------------

test_that("the default palette is unchanged", {
  p <- plot_cases()$volcano
  scale <- p$scales$get_scales("colour")
  ramp <- palette_ramp("Temps", 7L)
  expect_identical(toupper(scale$palette(c(0, 1))), toupper(ramp[c(1, 7)]))
  expect_identical(ramp[c(1, 7)], c("#CF597E", "#009392"))

  # Characterization: default tier colors follow the order of the tiers that
  # occur in the plot, not the tier (see ?peoplenotp_palettes)
  b <- ggplot2::ggplot_build(plot_cases()$volcano_tiers)
  points <- b$data[[which(vapply(plot_cases()$volcano_tiers$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))[[1]]]]
  tiers <- as.character(plot_cases()$volcano_tiers$data$makowski_tier)
  by_tier <- tapply(points$colour, tiers, function(x) unique(x))
  expect_identical(unname(by_tier[["Undecided"]]), "#CF597E")
})

test_that("grayscale palettes differ in lightness", {
  steps <- function(cols) abs(diff(lightness(unname(cols))))

  tiles <- grayscale_colors("tiles")
  points <- grayscale_colors("points")
  tiers <- grayscale_colors("tiers")
  direction <- grayscale_colors("direction")
  discrete <- grayscale_colors("discrete")

  # Gradients: strictly darker step by step
  expect_true(all(diff(lightness(tiles)) < 0))
  expect_true(all(diff(lightness(points)) < 0))
  expect_gte(min(steps(tiles)), 12)
  expect_gte(min(steps(points)), 11)

  # Tiers: six fixed colors, ordered from light (deterioration) to dark
  expect_identical(names(tiers), makowski_tier_levels())
  expect_true(all(diff(lightness(tiers)) < 0))
  expect_gte(min(stats::dist(lightness(tiers))), 13)
  # The two definite tiers differ most
  expect_gte(abs(diff(lightness(tiers[c(1, 6)]))), 60)

  # Direction: pairwise far apart, and dark enough to be visible as outlines
  expect_gte(min(stats::dist(lightness(direction))), 20)
  expect_lte(max(lightness(direction)), 65)

  # Discrete palette of the theme: seven distinguishable grays
  expect_length(discrete, 7L)
  expect_gte(min(stats::dist(lightness(discrete))), 8)

  # Bands: ROPE and ROPS fills differ clearly
  bands <- c(rope = "grey75", rops = "grey15")
  expect_gte(abs(diff(lightness(bands))), 50)

  # All gray: no hue
  all_colors <- unique(c(tiles, points, tiers, direction, discrete))
  rgb <- grDevices::col2rgb(all_colors)
  expect_true(all(rgb["red", ] == rgb["green", ] & rgb["green", ] == rgb["blue", ]))
})

test_that("grayscale mode is applied to every plot and ignores palette", {
  gray_only <- function(p) {
    b <- ggplot2::ggplot_build(p)
    cols <- unique(stats::na.omit(unlist(lapply(b$data, function(d) c(d$colour, d$fill)))))
    cols <- cols[grepl("^#", cols)]
    rgb <- grDevices::col2rgb(cols)
    all(rgb["red", ] == rgb["green", ] & rgb["green", ] == rgb["blue", ])
  }
  for (nm in names(plot_cases("grayscale"))) {
    expect_true(gray_only(plot_cases("grayscale")[[nm]]), label = nm)
  }
  # The default palette has hue
  expect_false(gray_only(plot_cases("default")$volcano))
  expect_false(gray_only(plot_cases("default")$sensitivity_both))

  d <- make_print_draws()
  ind <- individual_certainty(d, mid = 15, .by = group, better_is = "lower")
  p <- with_palette("grayscale", plot(ind, palette = "viridis"))
  expect_true(gray_only(p))
})

test_that("grayscale tiers keep their color whichever tiers occur", {
  d <- make_print_draws()
  all_ids <- with_palette(
    "grayscale",
    plot(individual_certainty(d, mid = 15, better_is = "lower"), color_by = "makowski_tier")
  )
  few_ids <- with_palette(
    "grayscale",
    plot(
      individual_certainty(d[d$id %in% sprintf("P%02d", 1:3), ], mid = 15, better_is = "lower"),
      color_by = "makowski_tier"
    )
  )
  point_colors <- function(p) {
    b <- ggplot2::ggplot_build(p)
    idx <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomPoint"), logical(1)))[[1]]
    tapply(b$data[[idx]]$colour, as.character(p$data$makowski_tier), function(x) unique(x))
  }
  a <- point_colors(all_ids)
  b <- point_colors(few_ids)
  expect_identical(a[["Undecided"]], b[["Undecided"]])
  expect_identical(unname(a[["Undecided"]]), unname(grayscale_colors("tiers")[["Undecided"]]))
})

test_that("an invalid palette option is an error that names the plot call", {
  d <- make_print_draws()
  ind <- individual_certainty(d, mid = 15, better_is = "lower")
  old <- options(peoplenotp.palette = "rainbow")
  on.exit(options(old))
  cnd <- rlang::catch_cnd(plot(ind), classes = "error")
  expect_s3_class(cnd, "peoplenotp_error_bad_palette_mode")
  expect_s3_class(cnd, "peoplenotp_error")
  expect_identical(rlang::call_name(cnd$call), "plot")
  expect_error(theme_peoplenotp(), class = "peoplenotp_error_bad_palette_mode")
  expect_snapshot(plot(ind), error = TRUE)
})

test_that("the theme follows the palette mode", {
  default <- theme_peoplenotp(base_family = "")
  expect_identical(
    unname(default$palette.colour.discrete),
    unname(peoplenotp::custom_palettes[["oasis"]])
  )
  gray <- with_palette("grayscale", theme_peoplenotp(base_family = ""))
  expect_identical(unname(gray$palette.colour.discrete), unname(grayscale_colors("discrete")))
  expect_length(gray$palette.colour.continuous, 100L)
  expect_true(all(diff(lightness(gray$palette.colour.continuous)) < 0))

  # Explicit palettes always win
  custom <- with_palette("grayscale", theme_peoplenotp(base_family = "", palette_discrete = c("red", "blue")))
  expect_identical(unname(custom$palette.colour.discrete), c("red", "blue"))
})

# Font fallback -------------------------------------------------------------------

test_that("a missing font never errors or warns", {
  expect_no_error(expect_no_warning(th <- theme_peoplenotp(base_family = "NoSuchFontXYZ")))
  expect_s3_class(th, "theme")
  expect_identical(th$text$family, "")
  expect_identical(resolve_font_family("NoSuchFontXYZ"), "")

  for (bad in list(NULL, NA_character_, "", c("a", "b"), 3)) {
    expect_identical(resolve_font_family(bad), "")
  }
  expect_identical(resolve_font_family("sans"), "sans")

  # Drawing with the fallback theme works on a device that knows no fonts
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() + th
  pdf_file <- tempfile(fileext = ".pdf")
  grDevices::pdf(pdf_file)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_warning(print(p))
})

test_that("an installed font is used unless the open device cannot use it", {
  local_mocked_bindings(
    system_fonts = function(...) data.frame(family = c("Rubik", "Arial")),
    registry_fonts = function(...) data.frame(family = "Registered"),
    .package = "systemfonts"
  )
  grDevices::graphics.off()
  expect_identical(resolve_font_family("Rubik"), "Rubik")
  expect_identical(resolve_font_family("Registered"), "Registered")
  expect_identical(resolve_font_family("Comic Sans"), "")
  expect_identical(theme_peoplenotp()$text$family, "Rubik")

  # The base pdf() and postscript() devices only know their own fonts
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_identical(resolve_font_family("Rubik"), "")
  expect_identical(theme_peoplenotp()$text$family, "")
})

test_that("facets in two rows keep usable panel heights at 6.5 x 4 inches", {
  cases <- plot_cases()
  expect_gte(panel_height_in(cases$volcano_long_labels), 0.75)
  expect_gte(panel_height_in(cases$volcano_summary), 1.5)
  # With the summary boxes, the legends and 2-line strips take more room
  expect_gte(
    panel_height_in(
      plot(
        individual_certainty(
          make_print_draws(), mid = 15, .by = group, better_is = "lower"
        ),
        include_summary = TRUE
      )
    ),
    0.75
  )
})

test_that("stacked volcano panels show fewer y ticks", {
  labels <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()
  expect_identical(labels(plot_cases()$volcano), c("0%", "25%", "50%", "75%", "100%"))
  expect_identical(labels(plot_cases()$volcano_long_labels), c("0%", "50%", "100%"))
})

test_that("continuous colorbars and the summary key have their own spacing", {
  cases <- plot_cases()
  for (nm in c("volcano", "scatter", "sensitivity_both", "joint_sensitivity_both")) {
    guides <- cases[[nm]]$guides$guides
    expect_true(
      any(vapply(guides, function(g) inherits(g, "GuideColourbar"), logical(1))),
      info = nm
    )
  }
  # Discrete tiers keep a legend
  expect_false(
    any(vapply(
      plot_cases()$volcano_tiers$guides$guides,
      function(g) inherits(g, "GuideColourbar"),
      logical(1)
    ))
  )
})
