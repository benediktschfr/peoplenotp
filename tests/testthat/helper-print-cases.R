# Deterministic fixtures for the print tests. No random numbers: draws are
# means plus scaled normal quantiles, so snapshots do not depend on the RNG.

make_print_draws <- function(n_id = 12, n_draw = 300) {
  z <- stats::qnorm(stats::ppoints(n_draw))
  means <- seq(-25, 20, length.out = n_id)
  per_id <- function(f) as.vector(vapply(seq_len(n_id), f, numeric(n_draw)))
  tibble::tibble(
    id = rep(sprintf("P%02d", seq_len(n_id)), each = n_draw),
    group = rep(c("Waitlist", "Intervention"), each = n_id / 2 * n_draw),
    .draw = rep(seq_len(n_draw), n_id),
    .epred = per_id(function(i) means[[i]] + 6 * z),
    y2 = per_id(function(i) rev(means)[[i]] / 2.5 + 3 * rev(z)),
    y3 = per_id(function(i) means[[i]] / 10 + 1.5 * z)
  )
}

# All print fixtures, built once per session. Each element is a list with the
# object `x` and the arguments `args` passed to print().
print_cases <- local({
  cache <- NULL
  function() {
    if (!is.null(cache)) {
      return(cache)
    }
    d <- make_print_draws()
    d1 <- d[d$id == "P03", c(".draw", ".epred", "y2")]
    p03 <- d[d$id == "P03", ]
    ind_by <- individual_certainty(
      d,
      mid = c(10, 15, 20),
      .by = group,
      better_is = "lower"
    )
    ind10 <- individual_certainty(d, mid = 10:19, better_is = "lower")
    coh10 <- cohort_certainty(d, mid = 10:19, better_is = "lower")
    joint_by <- joint_certainty(
      d,
      values = c(.epred, y2),
      mid = list(c(-15, 15), c(-3, 4)),
      .by = group,
      better_is = c("lower", "higher")
    )

    d_long <- d
    d_long$group <- ifelse(
      d$group == "Waitlist",
      "A rather long name for the waiting list control condition",
      "A rather long name for the intervention condition"
    )
    d_long$site <- rep(c("Heidelberg University Hospital", "Site B"), 6 * 300)

    cache <<- list(
      individual_1mid = list(
        x = individual_certainty(d, mid = 15, better_is = "lower"),
        args = list()
      ),
      individual_3mid = list(
        x = individual_certainty(d, mid = c(10, 15, 20), better_is = "lower"),
        args = list()
      ),
      individual_10mid = list(x = ind10, args = list()),
      individual_10mid_all = list(x = ind10, args = list(mid_select = 10:19)),
      individual_by = list(x = ind_by, args = list()),
      individual_asymmetric = list(
        x = individual_certainty(
          d,
          mid = list(c(-15, 15), c(-20, 10), 12.5),
          better_is = "lower"
        ),
        args = list()
      ),
      individual_integer_list = list(
        x = individual_certainty(
          d,
          mid = list(c(-15L, 15L), 20L),
          better_is = "higher"
        ),
        args = list()
      ),
      individual_count = list(
        x = ind_by,
        args = list(format = "count")
      ),
      individual_prop = list(
        x = ind_by,
        args = list(format = "prop", digits = c(percent = 0))
      ),
      individual_long_titles = list(
        x = individual_certainty(
          d_long,
          mid = 15,
          .by = c(group, site),
          better_is = "lower"
        ),
        args = list()
      ),
      single_symmetric = list(
        x = individual_certainty(
          d1,
          mid = c(10, 15, 20),
          better_is = "lower",
          id = NULL
        ),
        args = list()
      ),
      single_asymmetric = list(
        x = individual_certainty(
          p03,
          mid = list(c(-15, 15), c(-20, 10), c(-12.5, 17.5)),
          better_is = "lower",
          .by = group
        ),
        args = list()
      ),
      single_digits_ci = list(
        x = individual_certainty(
          d1,
          mid = 15,
          better_is = "higher",
          id = NULL,
          ci = 0.9
        ),
        args = list(digits = c(estimate = 3, percent = 0))
      ),
      joint_3steps = list(
        x = joint_certainty(
          d,
          values = c(.epred, y2),
          mid = list(c(10, 15, 20), c(3, 4, 5)),
          better_is = c("lower", "higher")
        ),
        args = list()
      ),
      joint_by = list(x = joint_by, args = list()),
      joint_single = list(
        x = joint_certainty(
          d1,
          values = c(.epred, y2),
          mid = list(c(10, 15, 20), c(3, 4, 5)),
          better_is = c("lower", "higher"),
          id = NULL
        ),
        args = list()
      ),
      joint_three_outcomes = list(
        x = joint_certainty(
          d,
          values = c(.epred, y2, y3),
          mid = list(list(c(-15, 15), c(-20, 10)), c(-3, 4), c(-2.5, 2.5)),
          better_is = c("lower", "higher", "lower")
        ),
        args = list()
      ),
      cohort_1mid = list(
        x = cohort_certainty(d, mid = 15, better_is = "lower"),
        args = list()
      ),
      cohort_10mid = list(x = coh10, args = list()),
      cohort_10mid_all = list(x = coh10, args = list(mid_select = 10:19)),
      cohort_by = list(
        x = cohort_certainty(
          d,
          mid = c(10, 15, 20),
          .by = group,
          better_is = "lower"
        ),
        args = list()
      ),
      cohort_asymmetric = list(
        x = cohort_certainty(d, mid = c(-15, 10), better_is = "higher"),
        args = list(digits = c(percent = 2))
      ),
      per_group_3 = list(x = week_case(3, c(2, 4, 6)), args = list()),
      per_group_11_mid = list(
        x = week_case(11, c(2, 4, 6)),
        args = list(mid_select = 4)
      ),
      per_group_11_all = list(x = week_case(11, c(2, 4, 6)), args = list()),
      per_group_30_mid = list(
        x = week_case(30, c(2, 4, 6)),
        args = list(mid_select = 4)
      ),
      per_group_long_labels = list(
        x = week_case(
          3,
          4,
          labels = c("A very long group label indeed", "B", "Z\u00fcrich site")
        ),
        args = list()
      ),
      per_group_fit_by = list(
        x = week_case(3, 4, by_name = "time_weeks"),
        args = list()
      ),
      per_group_long_by = list(
        x = week_case(3, 4, by_name = "time_since_baseline_weeks"),
        args = list()
      ),
      per_group_multi_by = list(
        x = week_case(4, 4, by2 = c("North", "South")),
        args = list()
      ),
      per_group_joint_3 = list(
        x = week_case(3, c(2, 4, 6), joint = TRUE),
        args = list()
      ),
      per_group_joint_11_mid = list(
        x = week_case(11, c(2, 4, 6), joint = TRUE),
        args = list(mid_select = "4.0 / 2.0")
      ),
      per_group_joint_11_all = list(
        x = week_case(11, c(2, 4, 6), joint = TRUE),
        args = list()
      ),
      per_group_joint_long_labels = list(
        x = week_case(
          2,
          4,
          joint = TRUE,
          labels = c("A very long group label indeed", "B")
        ),
        args = list()
      )
    )
    cache
  }
})

print_lines <- function(case, width = 80) {
  old <- options(width = width)
  on.exit(options(old))
  do.call(print, c(list(case$x), case$args)) |>
    utils::capture.output()
}

# One case per group (id = NULL, .by = week): deterministic draws, one group
# per label. `labels` are the group values (a factor in that order);
# `by2` adds a second .by column that alternates over the groups.
week_case <- function(
  k,
  mids,
  joint = FALSE,
  labels = paste0("W", seq_len(k)),
  by2 = NULL,
  by_name = "week"
) {
  n_draw <- 200
  z <- stats::qnorm(stats::ppoints(n_draw))
  mean1 <- seq(-7, 4, length.out = k)
  mean2 <- seq(4, -3, length.out = k)
  d <- tibble::tibble(
    .by_col = factor(rep(labels, each = n_draw), levels = labels),
    .draw = rep(seq_len(n_draw), k),
    .epred = as.vector(vapply(seq_len(k), function(i) mean1[[i]] + 3 * z, numeric(n_draw))),
    y2 = as.vector(vapply(seq_len(k), function(i) mean2[[i]] + 2 * rev(z), numeric(n_draw)))
  )
  names(d)[names(d) == ".by_col"] <- by_name
  by <- rlang::sym(by_name)
  if (!is.null(by2)) {
    d$site <- rep(rep_len(by2, k), each = n_draw)
    by <- rlang::expr(c(!!rlang::sym(by_name), site))
  }
  if (joint) {
    joint_certainty(
      d,
      id = NULL,
      .by = !!by,
      values = c(.epred, y2),
      mid = list(mids, mids / 2),
      better_is = c("lower", "higher")
    )
  } else {
    individual_certainty(d, id = NULL, .by = !!by, mid = mids, better_is = "lower")
  }
}
