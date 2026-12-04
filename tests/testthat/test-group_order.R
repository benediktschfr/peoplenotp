# Group order: factor levels if the .by column is a factor, otherwise the order
# of first appearance. Print, extractors, result rows, and plot facets agree.

order_draws <- function(groups, n_id = 3, n_draw = 60, as_factor = NULL) {
  z <- stats::qnorm(stats::ppoints(n_draw))
  k <- length(groups)
  d <- tibble::tibble(
    id = rep(paste0("P", seq_len(k * n_id)), each = n_draw),
    grp = rep(groups, each = n_id * n_draw),
    .draw = rep(seq_len(n_draw), k * n_id),
    .epred = rep(rep(seq(-6, 6, length.out = k), each = n_id), each = n_draw) +
      rep(seq_len(k * n_id) / 5, each = n_draw) +
      rep(2 * z, k * n_id),
    y2 = rep(2 * rev(z), k * n_id) + rep(seq_len(k * n_id) / 7, each = n_draw)
  )
  if (!is.null(as_factor)) {
    d$grp <- factor(d$grp, levels = as_factor)
  }
  d
}

# Non-alphabetical order of appearance: Zeta, Alpha, Mid
appearance <- c("Zeta", "Alpha", "Mid")
level_order <- c("Mid", "Zeta", "Alpha")

group_values <- function(df) unique(as.character(df$grp))

print_group_order <- function(x) {
  lines <- utils::capture.output(print(x))
  sub(".*grp = ([^,)]+)[,)].*", "\\1", grep("grp = ", lines, value = TRUE))
}

facet_order <- function(p) {
  lay <- ggplot2::ggplot_build(p)$layout$layout
  as.character(lay$grp[order(as.integer(as.character(lay$PANEL)))])
}

test_that("a factor .by column orders groups by its levels", {
  d <- order_draws(appearance, as_factor = level_order)
  ind <- individual_certainty(d, mid = 2, .by = grp, better_is = "lower")

  expect_identical(group_values(ind$individual_summary), level_order)
  expect_identical(group_values(ind$evidence_matrix), level_order)
  expect_identical(group_values(get_individual_summary(ind)), level_order)
  expect_identical(group_values(get_evidence_matrix(ind)), level_order)
  expect_identical(group_values(get_sensitivity_grid(ind)), level_order)
  expect_identical(ind$meta$group_levels$grp, level_order)
  expect_s3_class(ind$individual_summary$grp, "factor")
})

test_that("a non-factor .by column keeps the order of first appearance", {
  d <- order_draws(appearance)
  ind <- individual_certainty(d, mid = 2, .by = grp, better_is = "lower")

  expect_identical(group_values(ind$individual_summary), appearance)
  expect_identical(group_values(ind$evidence_matrix), appearance)
  expect_identical(group_values(get_sensitivity_grid(ind)), appearance)
  expect_identical(ind$meta$group_levels$grp, appearance)
})

test_that("unused factor levels are ignored", {
  d <- order_draws(appearance, as_factor = c("Unused", level_order))
  ind <- individual_certainty(d, mid = 2, .by = grp, better_is = "lower")
  expect_identical(group_values(ind$individual_summary), level_order)
})

test_that("order does not depend on the row order of the data for factors", {
  d <- order_draws(appearance, as_factor = level_order)
  rev_d <- d[rev(seq_len(nrow(d))), ]
  ind <- individual_certainty(rev_d, mid = 2, .by = grp, better_is = "lower")
  expect_identical(group_values(ind$individual_summary), level_order)

  # Character: first appearance follows the data
  d_chr <- order_draws(appearance)
  ind_chr <- individual_certainty(
    d_chr[rev(seq_len(nrow(d_chr))), ],
    mid = 2,
    .by = grp,
    better_is = "lower"
  )
  expect_identical(group_values(ind_chr$individual_summary), rev(appearance))
})

test_that("rows are grouped even if the data interleave groups", {
  d <- order_draws(appearance, n_id = 2, as_factor = level_order)
  # Shuffle individuals so that groups alternate
  ids <- unique(d$id)
  d <- d[order(match(d$id, ids[c(1, 3, 5, 2, 4, 6)])), ]
  ind <- individual_certainty(d, mid = 2, .by = grp, better_is = "lower")
  expect_identical(
    as.character(ind$individual_summary$grp),
    rep(level_order, each = 2)
  )
})

test_that("cohort_certainty() rows, draws, and print follow the order", {
  d_f <- order_draws(appearance, as_factor = level_order)
  d_c <- order_draws(appearance)

  coh_f <- cohort_certainty(d_f, mid = c(2, 3), .by = grp, better_is = "lower", keep_draws = TRUE)
  expect_identical(group_values(coh_f$cohort_summary), level_order)
  expect_identical(group_values(coh_f$draws), level_order)
  expect_identical(group_values(get_cohort_summary(coh_f)), level_order)
  # Same order within every MID step
  expect_identical(
    as.character(coh_f$cohort_summary$grp),
    rep(level_order, times = 2)
  )
  expect_identical(print_group_order(coh_f), level_order)

  coh_c <- cohort_certainty(d_c, mid = 2, .by = grp, better_is = "lower")
  expect_identical(group_values(coh_c$cohort_summary), appearance)
  expect_identical(print_group_order(coh_c), appearance)
})

test_that("joint_certainty() follows the order", {
  d_f <- order_draws(appearance, as_factor = level_order)
  joint_f <- joint_certainty(
    d_f,
    values = c(.epred, y2),
    mid = list(2, 1),
    .by = grp,
    better_is = c("lower", "higher")
  )
  expect_identical(group_values(joint_f$individual_summary), level_order)
  expect_identical(group_values(joint_f$evidence_matrix), level_order)
  expect_identical(print_group_order(joint_f), level_order)

  joint_c <- joint_certainty(
    order_draws(appearance),
    values = c(.epred, y2),
    mid = list(2, 1),
    .by = grp,
    better_is = c("lower", "higher")
  )
  expect_identical(group_values(joint_c$individual_summary), appearance)
  expect_identical(print_group_order(joint_c), appearance)
})

test_that("print and plot facets use the same order", {
  for (as_factor in list(level_order, NULL)) {
    expected <- as_factor %||% appearance
    d <- order_draws(appearance, as_factor = as_factor)

    ind <- individual_certainty(d, mid = c(2, 3), .by = grp, better_is = "lower")
    expect_identical(print_group_order(ind), expected)
    expect_identical(facet_order(plot(ind)), expected)
    expect_identical(facet_order(plot(ind, type = "sensitivity")), expected)

    joint <- joint_certainty(
      d,
      values = c(.epred, y2),
      mid = list(c(2, 3), c(1, 2)),
      .by = grp,
      better_is = c("lower", "higher")
    )
    expect_identical(print_group_order(joint), expected)
    expect_identical(facet_order(plot(joint)), expected)
    expect_identical(facet_order(plot(joint, type = "sensitivity")), expected)
  }
})

test_that("per-group prints and plots use the same order", {
  labels <- c("Mid", "Zeta", "Alpha")
  d <- order_draws(labels, n_id = 1)
  d$grp <- factor(d$grp, levels = c("Alpha", "Mid", "Zeta"))
  res <- individual_certainty(d, id = NULL, .by = grp, mid = 2, better_is = "lower")

  rows <- utils::capture.output(print(res))
  rows <- sub(" .*", "", grep("^(Alpha|Mid|Zeta) ", rows, value = TRUE))
  expect_identical(rows, c("Alpha", "Mid", "Zeta"))
  expect_identical(facet_order(plot(res)), c("Alpha", "Mid", "Zeta"))
})

test_that("several .by columns are ordered by the first, then the second", {
  d <- order_draws(c("b", "a"), n_id = 2)
  d$site <- rep(c("y", "x", "y", "x"), each = 60)
  ind <- individual_certainty(d, mid = 2, .by = c(grp, site), better_is = "lower")
  s <- ind$individual_summary
  expect_identical(paste(s$grp, s$site), c("b y", "b x", "a y", "a x"))
  expect_identical(
    ind$meta$group_levels,
    list(grp = c("b", "a"), site = c("y", "x"))
  )
})

test_that("a numeric .by column keeps its labels and first-appearance order", {
  d <- order_draws(c("10", "2", "5"))
  d$grp <- as.numeric(d$grp)
  ind <- individual_certainty(d, mid = 2, .by = grp, better_is = "lower")
  expect_identical(unique(ind$individual_summary$grp), c(10, 2, 5))
  expect_identical(facet_order(plot(ind)), c("10", "2", "5"))
})
