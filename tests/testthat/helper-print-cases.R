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
