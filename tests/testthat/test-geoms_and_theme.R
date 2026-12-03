test_that("geom_rope() and geom_rops() create ggplot2 rect annotations and validate inputs", {
  p_base <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point()

  p_rope <- p_base + geom_rope(x_range = c(2, 4), y_range = c(15, 25))
  expect_s3_class(p_rope, "ggplot")
  expect_length(p_rope$layers, 2L)

  p_rops <- p_base +
    geom_rops(
      x_range = c(2, 4),
      y_range = c(15, 25),
      better_is = c("higher", "lower")
    )
  expect_s3_class(p_rops, "ggplot")
  expect_length(p_rops$layers, 2L)

  expect_error(geom_rope())
  expect_error(geom_rops())
  expect_error(geom_rops(x_range = c(-1, 1), better_is = "invalid"))
})

test_that("highlight_individual() adds highlight layers and theme_peoplenotp() returns a theme", {
  df <- tibble::tibble(
    id = rep(1:3, each = 4),
    time = rep(1:4, 3),
    val = seq_len(12)
  )

  p <- ggplot2::ggplot(df, ggplot2::aes(time, val, group = id)) +
    ggplot2::geom_line() +
    highlight_individual(target_id = 2, id = id, geom = "both")

  expect_s3_class(p, "ggplot")
  expect_length(p$layers, 3L)

  thm <- theme_peoplenotp(base_family = "sans")
  expect_s3_class(thm, "theme")
})

test_that("use_peoplenotp_theme() returns the previous theme invisibly", {
  before <- ggplot2::get_theme()
  withr_restore <- function() ggplot2::set_theme(before)
  on.exit(withr_restore(), add = TRUE)

  expect_invisible(old <- use_peoplenotp_theme())
  expect_identical(old, before)
  ggplot2::set_theme(old)
  expect_identical(ggplot2::get_theme(), before)
})

test_that("geom_rope_summary() computes quantiles per panel and direction", {
  d <- data.frame(
    x = 1,
    y = 0.5,
    improvement_prob = rep(seq(0, 1, length.out = 101), 2),
    deterioration_prob = rep(seq(0, 0.5, length.out = 101), 2),
    grp = rep(c("A", "B"), each = 101)
  )
  p <- ggplot2::ggplot(d, ggplot2::aes(x, y)) +
    geom_rope_summary() +
    ggplot2::facet_wrap(~grp)
  ld <- ggplot2::layer_data(p, 1)

  expect_identical(nrow(ld), 4L)
  expect_setequal(ld$PANEL, factor(1:2))
  imp <- ld[ld$direction == "Improvement" & ld$PANEL == "1", ]
  expect_equal(
    unlist(imp[c("ymin", "lower", "middle", "upper", "ymax")], use.names = FALSE),
    c(0.1, 0.25, 0.5, 0.75, 0.9)
  )
  expect_no_error(ggplot2::ggplotGrob(p))

  p_inner <- ggplot2::ggplot(d, ggplot2::aes(x, y)) +
    geom_rope_summary(outer = FALSE) +
    ggplot2::facet_grid(grp ~ .)
  expect_no_error(ggplot2::ggplotGrob(p_inner))
})

test_that("geom_rope_summary() validates inputs", {
  expect_error(geom_rope_summary(outer = NA), class = "peoplenotp_error_bad_flag")
  expect_error(geom_rope_summary(probs = c(0.9, 0.1)), class = "peoplenotp_error_bad_probs")
  expect_error(geom_rope_summary(width = -1), class = "peoplenotp_error_bad_size")
  expect_error(geom_rope_summary(alpha = 2), class = "peoplenotp_error_bad_alpha")
})

test_that("plot.pnp_individual_certainty() adds summary boxes with include_summary", {
  draws <- tibble::tibble(
    id = rep(paste0("P", 1:6), each = 50),
    grp = rep(c("A", "B"), each = 150),
    .draw = rep(1:50, 6),
    chg = rnorm(300, rep(c(-4, -1, 0, 1, 4, -3), each = 50))
  )
  res <- individual_certainty(
    draws, id = id, value = chg, mid = 2, better_is = "lower",
    draw = .draw, .by = grp
  )
  p0 <- plot(res)
  p1 <- plot(res, include_summary = TRUE, summary_outer = FALSE)
  expect_length(p1$layers, length(p0$layers) + 1L)
  expect_no_error(ggplot2::ggplotGrob(p1))
  expect_error(plot(res, include_summary = NA), class = "peoplenotp_error_bad_flag")
})

test_that("summary boxes take their colours from color_palette", {
  draws <- tibble::tibble(
    id = rep(paste0("P", 1:6), each = 50),
    .draw = rep(1:50, 6),
    chg = rnorm(300, rep(c(-4, -1, 0, 1, 4, -3), each = 50))
  )
  res <- individual_certainty(
    draws, id = id, value = chg, mid = 2, better_is = "lower", draw = .draw
  )
  fill_values <- function(p) {
    sc <- p$scales$get_scales("fill")
    unlist(sc$palette(2))
  }
  ramp <- palette_ramp("Temps", 3L)
  b1 <- ggplot2::ggplot_build(plot(res, include_summary = TRUE))
  ld <- b1$data[[length(b1$data)]]
  expect_equal(unique(ld$fill[ld$direction == "Improvement"]), ramp[[3]])
  expect_equal(unique(ld$fill[ld$direction == "Deterioration"]), ramp[[1]])

  b2 <- ggplot2::ggplot_build(
    plot(res, include_summary = TRUE, color_palette = "viridis")
  )
  ld2 <- b2$data[[length(b2$data)]]
  expect_equal(
    unique(ld2$fill[ld2$direction == "Improvement"]),
    palette_ramp("viridis", 3L)[[3]]
  )
  expect_error(
    plot(res, include_summary = TRUE, color_palette = "nope"),
    class = "peoplenotp_error_bad_color_palette"
  )
})
