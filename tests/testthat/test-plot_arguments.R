# Named arguments of the plot() methods are checked: removed or misspelled
# names are errors, not silently ignored ggplot parameters.

make_arg_objects <- function() {
  d <- make_print_draws()
  list(
    ind = individual_certainty(d, mid = c(10, 15), better_is = "lower"),
    joint = joint_certainty(
      d,
      values = c(.epred, y2),
      mid = list(c(10, 15), c(3, 4)),
      better_is = c("lower", "higher")
    )
  )
}

test_that("a former argument name is an error that names the new one", {
  o <- make_arg_objects()
  err <- expect_error(
    plot(o$ind, type = "sensitivity", outcome = "improvement"),
    class = "peoplenotp_error_bad_plot_argument"
  )
  expect_match(conditionMessage(err), "outcome", fixed = TRUE)
  expect_match(conditionMessage(err), "direction", fixed = TRUE)
  expect_s3_class(err, "peoplenotp_error")

  for (nm in names(plot_former_names)) {
    args <- stats::setNames(list("x"), nm)
    err <- expect_error(
      do.call(plot, c(list(o$ind), args)),
      class = "peoplenotp_error_bad_plot_argument"
    )
    expect_match(conditionMessage(err), plot_former_names[[nm]], fixed = TRUE)
    expect_error(
      do.call(plot, c(list(o$joint), args)),
      class = "peoplenotp_error_bad_plot_argument"
    )
  }
})

test_that("unknown, reserved, and unnamed arguments are errors", {
  o <- make_arg_objects()
  err <- expect_error(
    plot(o$ind, pointsize = 3),
    class = "peoplenotp_error_bad_plot_argument"
  )
  expect_match(conditionMessage(err), "pointsize", fixed = TRUE)
  expect_error(
    plot(o$joint, type = "sensitivity", colur = "red"),
    class = "peoplenotp_error_bad_plot_argument"
  )
  err <- expect_error(
    plot(o$ind, size = 3),
    class = "peoplenotp_error_bad_plot_argument"
  )
  expect_match(conditionMessage(err), "point_size", fixed = TRUE)
  expect_error(
    plot(o$ind, type = "sensitivity", fill = "red"),
    class = "peoplenotp_error_bad_plot_argument"
  )
  expect_error(
    check_plot_dots(c("shape", ""), "volcano"),
    class = "peoplenotp_error_bad_plot_argument"
  )
})

test_that("genuine aesthetics still pass through", {
  o <- make_arg_objects()
  expect_no_warning(ggplot2::ggplot_build(plot(o$ind, shape = 17)))
  expect_no_warning(ggplot2::ggplot_build(plot(o$joint, shape = 17)))
  expect_no_warning(
    ggplot2::ggplot_build(plot(o$ind, type = "sensitivity", colour = "white"))
  )
  expect_no_warning(
    ggplot2::ggplot_build(
      plot(o$joint, type = "sensitivity", linewidth = 0.2)
    )
  )
  expect_s3_class(plot(o$ind, direction = "improvement"), "ggplot")
})

test_that("the argument table follows the formals and the former names", {
  for (fun in list(plot.pnp_individual_certainty, plot.pnp_joint_certainty)) {
    tab <- plot_arg_table(fun)
    expect_setequal(
      tab$argument,
      setdiff(names(formals(fun)), c("x", "..."))
    )
    expect_identical(
      tab$former[tab$argument == "direction"],
      "`outcome`"
    )
    expect_identical(
      tab$former[tab$argument == "alpha"],
      "`point_alpha`"
    )
  }
  expect_true(all(plot_former_names %in% names(formals(plot.pnp_joint_certainty))))
  expect_true(
    all(plot_former_names %in% names(formals(plot.pnp_individual_certainty)))
  )
  docs <- plot_arg_docs(plot.pnp_individual_certainty)
  expect_true(any(grepl("`show_interval` | `TRUE` | `show_ci`", docs, fixed = TRUE)))
})

# Joint scatter axis titles ------------------------------------------------

test_that("long outcome names are not part of a cut-off axis title", {
  d <- make_print_draws()
  names(d)[names(d) == ".epred"] <- "difference_anxiety_inventory_total"
  joint <- joint_certainty(
    d,
    values = c(difference_anxiety_inventory_total, y2),
    mid = list(10, 3),
    better_is = c("lower", "higher")
  )
  labs <- ggplot2::get_labs(plot(joint))
  expect_identical(labs$x, "difference_anxiety_inventory_total")
  expect_false(grepl("Posterior", labs$y))
  expect_match(labs$caption, "95% CrI", fixed = TRUE)
})

# Fonts ----------------------------------------------------------------------

test_that("an unknown font family falls back silently in every device", {
  expect_identical(resolve_font_family("NoSuchFontFamily123"), "")
  expect_no_warning(thm <- theme_peoplenotp(base_family = "NoSuchFontFamily123"))
  expect_no_warning(use <- use_peoplenotp_theme())
  ggplot2::set_theme(use)

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::labs(title = "Title") +
    thm
  f <- tempfile(fileext = ".png")
  for (type in c("cairo", if (.Platform$OS.type == "windows") "windows")) {
    grDevices::png(f, type = type)
    expect_no_warning(print(p))
    grDevices::dev.off()
  }
})

test_that("an installed family is registered with Windows devices", {
  skip_if_not(.Platform$OS.type == "windows")
  fam <- systemfonts::system_fonts()$family[[1]]
  f <- tempfile(fileext = ".png")
  # The lookup depends on the open device (base pdf() cannot use fonts)
  grDevices::png(f, type = "windows")
  on.exit(grDevices::dev.off())
  expect_identical(resolve_font_family(fam), fam)
  expect_true(fam %in% names(grDevices::windowsFonts()))
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::labs(title = "Title") +
    theme_peoplenotp(base_family = fam)
  expect_no_warning(print(p))
})
