make_cohort_fixture <- function() {
  # Analytically known: 4 individuals, 10 draws, higher is better, mid = 15
  #   P1 always +20 (improvement), P2 always 0 (ROPE), P3 always -20
  #   (deterioration), P4 alternates +20 (odd draws) / 0 (even draws).
  n_draws <- 10L
  draw <- seq_len(n_draws)
  tibble::tibble(
    id = rep(1:4, each = n_draws),
    .draw = rep(draw, times = 4),
    .epred = c(
      rep(20, n_draws),
      rep(0, n_draws),
      rep(-20, n_draws),
      ifelse(draw %% 2 == 1, 20, 0)
    )
  )
}

make_cohort_random <- function(n_id = 12, n_draw = 200, seed = 5309) {
  set.seed(seed)
  tibble::tibble(
    id = rep(seq_len(n_id), each = n_draw),
    grp = rep(rep(c("A", "B"), each = n_id / 2), each = n_draw),
    .draw = rep(seq_len(n_draw), times = n_id),
    .epred = round(
      stats::rnorm(
        n_id * n_draw,
        mean = rep(seq(-8, 8, length.out = n_id), each = n_draw),
        sd = 4
      )
    )
  )
}

test_that("cohort_certainty() reproduces analytically known per-draw shares", {
  res <- cohort_certainty(
    make_cohort_fixture(),
    mid = 15,
    better_is = "higher"
  )

  expect_s3_class(res, "pnp_cohort_certainty")
  expect_named(res, c("cohort_summary", "draws", "meta"))

  odd <- res$draws$.draw %% 2 == 1
  expect_equal(res$draws$improvement, ifelse(odd, 0.5, 0.25))
  expect_equal(res$draws$rope, ifelse(odd, 0.25, 0.5))
  expect_equal(res$draws$deterioration, rep(0.25, 10))

  s <- res$cohort_summary
  expect_equal(nrow(s), 1L)
  expect_equal(s$n_individuals, 4L)
  expect_equal(s$n_draws, 10L)
  expect_equal(s$improvement_mean, 0.375)
  expect_equal(s$improvement_median, 0.375)
  expect_equal(s$improvement_ci_low, 0.25)
  expect_equal(s$improvement_ci_high, 0.5)
  expect_equal(s$rope_mean, 0.375)
  expect_equal(s$deterioration_median, 0.25)
  expect_equal(s$deterioration_ci_low, 0.25)
  expect_equal(s$deterioration_ci_high, 0.25)

  expect_named(
    s,
    c(
      "mid", "rope_low", "rope_high", "n_individuals", "n_draws",
      as.vector(outer(
        c("improvement", "rope", "deterioration"),
        c("median", "ci_low", "ci_high", "mean"),
        \(a, b) paste0(a, "_", b)
      ))
    ),
    ignore.order = TRUE
  )

  expect_equal(res$meta$better_is, "higher")
  expect_equal(res$meta$id_col, "id")
  expect_equal(res$meta$value_cols, ".epred")
  expect_equal(res$meta$draw_col, ".draw")
  expect_equal(res$meta$group_cols, character(0))
  expect_equal(res$meta$ci, 0.95)
})

test_that("cohort_certainty() shares sum to one in every draw", {
  res <- cohort_certainty(
    make_cohort_random(),
    mid = c(2, 4, 6),
    better_is = "lower",
    .by = grp
  )

  totals <- res$draws$improvement + res$draws$rope + res$draws$deterioration
  expect_equal(totals, rep(1, length(totals)))
  expect_equal(nrow(res$draws), 2L * 3L * 200L)
})

test_that("cohort_certainty() means equal the means of individual_certainty() probabilities", {
  d <- make_cohort_random()

  for (dir in c("lower", "higher")) {
    cohort <- cohort_certainty(
      d,
      mid = c(2, 5),
      better_is = dir,
      .by = grp
    )$cohort_summary
    indiv <- individual_certainty(
      d,
      mid = c(2, 5),
      better_is = dir,
      .by = grp
    )$individual_summary |>
      dplyr::summarise(
        improvement_mean = mean(improvement_prob),
        rope_mean = mean(rope_prob),
        deterioration_mean = mean(deterioration_prob),
        .by = c(grp, mid)
      )

    joined <- dplyr::inner_join(cohort, indiv, by = c("grp", "mid"), suffix = c("", "_ind"))
    expect_equal(nrow(joined), 4L)
    expect_equal(joined$improvement_mean, joined$improvement_mean_ind)
    expect_equal(joined$rope_mean, joined$rope_mean_ind)
    expect_equal(joined$deterioration_mean, joined$deterioration_mean_ind)
  }
})

test_that("cohort_certainty() matches individual_certainty() on ROPE boundaries and asymmetric MIDs", {
  # Integer-valued draws put many values exactly on the boundaries
  d <- make_cohort_random()
  mid_asym <- c(-3, 5)

  for (dir in c("lower", "higher")) {
    cohort <- cohort_certainty(d, mid = mid_asym, better_is = dir)
    indiv <- individual_certainty(d, mid = mid_asym, better_is = dir)

    expect_equal(cohort$cohort_summary$mid, "[-3.0, 5.0]")
    expect_equal(cohort$cohort_summary$rope_low, -3)
    expect_equal(cohort$cohort_summary$rope_high, 5)
    expect_equal(
      cohort$cohort_summary$improvement_mean,
      mean(indiv$individual_summary$improvement_prob)
    )
    expect_equal(
      cohort$cohort_summary$rope_mean,
      mean(indiv$individual_summary$rope_prob)
    )
    expect_equal(
      cohort$cohort_summary$deterioration_mean,
      mean(indiv$individual_summary$deterioration_prob)
    )
  }

  # Values exactly on the boundary belong to the ROPE (inclusive)
  boundary <- tibble::tibble(
    id = rep(1:2, each = 4),
    .draw = rep(1:4, times = 2),
    .epred = c(rep(-3, 4), rep(5, 4))
  )
  res <- cohort_certainty(boundary, mid = mid_asym, better_is = "higher")
  expect_equal(res$draws$rope, rep(1, 4))
  expect_equal(res$draws$improvement, rep(0, 4))
  expect_equal(res$draws$deterioration, rep(0, 4))

  # Just beyond each boundary is strictly outside
  beyond <- boundary
  beyond$.epred <- beyond$.epred + c(rep(-1e-9, 4), rep(1e-9, 4))
  res_beyond <- cohort_certainty(beyond, mid = mid_asym, better_is = "higher")
  expect_equal(res_beyond$draws$deterioration, rep(0.5, 4))
  expect_equal(res_beyond$draws$improvement, rep(0.5, 4))
})

test_that("cohort_certainty() is symmetric under sign flip and better_is swap", {
  d <- make_cohort_random()
  d_flipped <- dplyr::mutate(d, .epred = -.epred)

  a <- cohort_certainty(d, mid = c(-3, 5), better_is = "higher")
  b <- cohort_certainty(d_flipped, mid = c(-5, 3), better_is = "lower")

  expect_equal(a$draws$improvement, b$draws$improvement)
  expect_equal(a$draws$rope, b$draws$rope)
  expect_equal(a$draws$deterioration, b$draws$deterioration)

  # Swapping better_is alone exchanges improvement and deterioration
  lower <- cohort_certainty(d, mid = 4, better_is = "lower")
  higher <- cohort_certainty(d, mid = 4, better_is = "higher")
  expect_equal(lower$draws$improvement, higher$draws$deterioration)
  expect_equal(lower$draws$deterioration, higher$draws$improvement)
  expect_equal(lower$draws$rope, higher$draws$rope)
})

test_that("cohort_certainty() resolves vector and list MIDs like individual_certainty()", {
  d <- make_cohort_random()

  vec <- cohort_certainty(d, mid = c(2, 4, 4, 6), better_is = "higher")
  expect_equal(vec$cohort_summary$mid, c(2, 4, 6))
  expect_equal(vec$meta$mid, c(2, 4, 6))
  expect_equal(vec$cohort_summary$rope_low, c(-2, -4, -6))
  expect_equal(nrow(vec$draws), 3L * 200L)

  lst <- cohort_certainty(
    d,
    mid = list(c(-3, 5), 4),
    better_is = "higher"
  )
  expect_equal(lst$cohort_summary$mid, c("[-3.0, 5.0]", "4.0"))
  expect_equal(lst$cohort_summary$rope_high, c(5, 4))

  expect_error(cohort_certainty(d, mid = -1, better_is = "higher"), class = "peoplenotp_error_bad_mid")
  expect_error(cohort_certainty(d, better_is = "higher"), class = "peoplenotp_error_bad_mid")
})

test_that("cohort_certainty() supports .by and ignores pre-existing group_by()", {
  d <- make_cohort_random()

  res <- cohort_certainty(d, mid = 3, better_is = "higher", .by = grp)
  expect_equal(res$cohort_summary$grp, c("A", "B"))
  expect_equal(res$cohort_summary$n_individuals, c(6L, 6L))
  expect_equal(res$meta$group_cols, "grp")
  expect_true("grp" %in% names(res$draws))

  per_group <- cohort_certainty(
    dplyr::filter(d, grp == "A"),
    mid = 3,
    better_is = "higher"
  )
  expect_equal(
    res$cohort_summary$improvement_mean[[1]],
    per_group$cohort_summary$improvement_mean
  )

  grouped <- dplyr::group_by(d, grp)
  ungrouped_res <- cohort_certainty(grouped, mid = 3, better_is = "higher")
  expect_equal(nrow(ungrouped_res$cohort_summary), 1L)
  expect_equal(ungrouped_res$cohort_summary$n_individuals, 12L)
})

test_that("cohort_certainty() is invariant to row order and honors custom column names", {
  d <- make_cohort_random()
  shuffled <- d[sample.int(nrow(d)), ]

  a <- cohort_certainty(d, mid = 3, better_is = "higher", .by = grp)
  b <- cohort_certainty(shuffled, mid = 3, better_is = "higher", .by = grp)
  # .by groups appear in order of first appearance, so the shuffled input can
  # list them in another order; the values per group are identical
  expect_equal(
    dplyr::arrange(b$cohort_summary, grp),
    dplyr::arrange(a$cohort_summary, grp)
  )
  expect_equal(
    dplyr::arrange(b$draws, grp, .draw),
    dplyr::arrange(a$draws, grp, .draw)
  )

  renamed <- dplyr::rename(d, subject = id, iter = .draw, change = .epred)
  res <- cohort_certainty(
    renamed,
    id = subject,
    value = change,
    draw = iter,
    mid = 3,
    better_is = "higher",
    .by = grp
  )
  expect_equal(res$meta$id_col, "subject")
  expect_equal(res$meta$value_cols, "change")
  expect_equal(res$meta$draw_col, "iter")
  expect_named(res$draws, c("grp", "mid", "iter", "improvement", "rope", "deterioration"))
  expect_equal(res$cohort_summary, a$cohort_summary)
})

test_that("cohort_certainty(keep_draws = FALSE) omits $draws and keeps the summary", {
  d <- make_cohort_random()
  full <- cohort_certainty(d, mid = 3, better_is = "higher")
  slim <- cohort_certainty(d, mid = 3, better_is = "higher", keep_draws = FALSE)

  expect_null(slim$draws)
  expect_false(slim$meta$keep_draws)
  expect_equal(slim$cohort_summary, full$cohort_summary)
  expect_error(
    cohort_certainty(d, mid = 3, keep_draws = NA, better_is = "higher"),
    class = "peoplenotp_error_bad_flag"
  )
})

test_that("cohort_certainty() reflects dependence across individuals in the interval", {
  set.seed(2417)
  n_id <- 30
  n_draw <- 1000
  shift <- stats::rnorm(n_draw, sd = 5)
  mk <- function(shared) {
    tibble::tibble(
      id = rep(seq_len(n_id), each = n_draw),
      .draw = rep(seq_len(n_draw), times = n_id),
      .epred = stats::rnorm(n_id * n_draw, sd = 3) +
        if (shared) rep(shift, times = n_id) else 0
    )
  }

  width <- function(d) {
    s <- cohort_certainty(d, mid = 4, better_is = "higher")$cohort_summary
    s$improvement_ci_high - s$improvement_ci_low
  }

  # Shared shift makes individual uncertainties move together
  expect_gt(width(mk(TRUE)), width(mk(FALSE)))
})

test_that("cohort_certainty() validates inputs with informative cli errors", {
  d <- make_cohort_random()

  expect_error(
    cohort_certainty(list(), mid = 3, better_is = "higher"),
    class = "peoplenotp_error_bad_data"
  )
  expect_error(
    cohort_certainty(d, mid = 3, better_is = "up"),
    class = "peoplenotp_error_bad_better_is"
  )
  expect_error(
    cohort_certainty(d, mid = 3, ci = 1.2, better_is = "higher"),
    class = "peoplenotp_error_bad_ci"
  )
  expect_error(
    cohort_certainty(d, mid = 3, value = nope, better_is = "higher"),
    class = "peoplenotp_error_missing_column"
  )
  expect_error(
    cohort_certainty(d, mid = 3, draw = nope, better_is = "higher"),
    class = "peoplenotp_error_missing_column"
  )
  expect_error(
    cohort_certainty(dplyr::select(d, -.draw), mid = 3, better_is = "higher"),
    class = "peoplenotp_error_missing_column"
  )
  expect_error(
    cohort_certainty(dplyr::select(d, -id), mid = 3, better_is = "higher"),
    class = "peoplenotp_error_missing_column"
  )
  expect_error(
    cohort_certainty(d, mid = 3, .by = nope, better_is = "higher"),
    class = "peoplenotp_error_missing_column"
  )
  expect_error(
    cohort_certainty(dplyr::mutate(d, .epred = as.character(.epred)), mid = 3, better_is = "higher"),
    class = "peoplenotp_error_bad_column_type"
  )
})

test_that("cohort_certainty() aborts on duplicated rows per individual and draw", {
  d <- make_cohort_random()
  duplicated_rows <- dplyr::bind_rows(d, d[1:3, ])

  expect_error(
    cohort_certainty(duplicated_rows, mid = 3, better_is = "higher"),
    class = "peoplenotp_error_duplicate_draws"
  )

  # Two time points per individual and draw: not silently aggregated
  two_times <- dplyr::bind_rows(
    dplyr::mutate(d, time = "pre"),
    dplyr::mutate(d, time = "post")
  )
  expect_error(
    cohort_certainty(two_times, mid = 3, better_is = "higher"),
    class = "peoplenotp_error_duplicate_draws"
  )
  # ...but stratifying by time is a valid, explicit choice
  res <- cohort_certainty(two_times, mid = 3, .by = time, better_is = "higher")
  expect_equal(nrow(res$cohort_summary), 2L)
})

test_that("cohort_certainty() aborts when individuals do not share the same draws", {
  d <- make_cohort_random()

  missing_draw <- dplyr::filter(d, !(id == 3 & .draw == 7))
  expect_error(
    cohort_certainty(missing_draw, mid = 3, better_is = "higher"),
    class = "peoplenotp_error_unequal_draws"
  )

  # Same number of draws, but different draw indices
  shifted <- d
  shifted$.draw[shifted$id == 2] <- shifted$.draw[shifted$id == 2] + 1000L
  expect_error(
    cohort_certainty(shifted, mid = 3, better_is = "higher"),
    class = "peoplenotp_error_unequal_draws"
  )
})

test_that("cohort_certainty() aborts on missing values and single individuals", {
  d <- make_cohort_random()

  with_na <- d
  with_na$.epred[5] <- NA_real_
  expect_error(
    cohort_certainty(with_na, mid = 3, better_is = "higher"),
    class = "peoplenotp_error_missing_values"
  )

  expect_error(
    cohort_certainty(dplyr::filter(d, id == 1), mid = 3, better_is = "higher"),
    class = "peoplenotp_error_single_individual"
  )

  one_in_group <- dplyr::filter(d, !(grp == "B" & id > 7))
  expect_error(
    cohort_certainty(one_in_group, mid = 3, .by = grp, better_is = "higher"),
    class = "peoplenotp_error_single_individual"
  )
})

test_that("cohort extractors and coercion methods return the summary", {
  res <- cohort_certainty(make_cohort_random(), mid = c(2, 4), .by = grp, better_is = "higher")

  expect_identical(get_cohort_summary(res), res$cohort_summary)
  expect_identical(tibble::as_tibble(res), res$cohort_summary)
  expect_s3_class(as.data.frame(res), "data.frame")
  expect_equal(as.data.frame(res), as.data.frame(res$cohort_summary))

  expect_error(get_cohort_summary(list()), class = "peoplenotp_error_bad_object")
  expect_error(
    get_cohort_summary(individual_certainty(make_cohort_random(), mid = 2, better_is = "higher")),
    class = "peoplenotp_error_bad_object"
  )
  expect_error(
    get_individual_summary(res),
    class = "peoplenotp_error_bad_object"
  )
})

test_that("print.pnp_cohort_certainty() prints a titled summary per .by group", {
  d <- make_cohort_random()

  expect_output(
    out <- print(cohort_certainty(d, mid = c(2, 4), better_is = "higher")),
    "# Cohort Certainty"
  )
  expect_s3_class(out, "pnp_cohort_certainty")

  expect_output(
    print(cohort_certainty(d, mid = 2, better_is = "higher", .by = grp)),
    "grp = B"
  )
  expect_output(
    print(cohort_certainty(d, mid = 2, ci = 0.9, better_is = "higher"), digits = c(percent = 2)),
    "90% CrI"
  )
  expect_error(
    print.pnp_cohort_certainty(list()),
    class = "peoplenotp_error_bad_object"
  )
})

test_that("classify_draws() implements the shared boundary and direction rules", {
  x <- c(-6, -5, 0, 5, 6)

  lower <- classify_draws(x, -5, 5, "lower")
  expect_equal(lower$rope, c(FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(lower$improvement, c(TRUE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(lower$deterioration, c(FALSE, FALSE, FALSE, FALSE, TRUE))

  higher <- classify_draws(x, -5, 5, "higher")
  expect_equal(higher$improvement, lower$deterioration)
  expect_equal(higher$deterioration, lower$improvement)
})

test_that("cohort_certainty() lists .by groups in order of first appearance", {
  d <- make_cohort_random()
  d$grp <- ifelse(d$grp == "A", "Waitlist", "Intervention")

  res <- cohort_certainty(d, mid = c(2, 4), better_is = "higher", .by = grp)
  # Waitlist comes first in the data; alphabetical order would put it second
  expect_identical(
    unique(res$cohort_summary$grp),
    c("Waitlist", "Intervention")
  )
  expect_identical(unique(res$draws$grp), c("Waitlist", "Intervention"))
  # Within each MID step, groups follow the same order
  expect_identical(
    res$cohort_summary$grp,
    rep(c("Waitlist", "Intervention"), times = 2L)
  )

  # Reversing the data reverses the group order, with identical values
  rev_res <- cohort_certainty(
    d[nrow(d):1, ],
    mid = c(2, 4),
    better_is = "higher",
    .by = grp
  )
  expect_identical(unique(rev_res$cohort_summary$grp), c("Intervention", "Waitlist"))
  expect_equal(
    dplyr::arrange(rev_res$cohort_summary, mid, grp),
    dplyr::arrange(res$cohort_summary, mid, grp)
  )
})

# Two outcomes -------------------------------------------------------------

two_outcome_draws <- function(n_id = 8, n_draw = 300, seed = 4417) {
  set.seed(seed)
  shift <- stats::rnorm(n_draw, sd = 3)
  base <- stats::rnorm(n_id, 0, 20)
  tibble::tibble(
    id = rep(seq_len(n_id), each = n_draw),
    grp = rep(c("A", "B"), each = n_id / 2 * n_draw),
    .draw = rep(seq_len(n_draw), times = n_id),
    strength = rep(base, each = n_draw) + rep(shift, n_id) +
      stats::rnorm(n_id * n_draw, sd = 8),
    anxiety = -0.8 * rep(base, each = n_draw) + rep(shift, n_id) +
      stats::rnorm(n_id * n_draw, sd = 6)
  )
}

test_that("two-outcome cohort shares match a direct computation per draw", {
  d <- two_outcome_draws()
  res <- cohort_certainty(
    d,
    values = c(strength, anxiety),
    mid = c(strength = 20, anxiety = 15),
    better_is = c(strength = "higher", anxiety = "lower"),
    .by = grp
  )
  expect_s3_class(res, "pnp_cohort_certainty")
  expect_s3_class(res, "pnp_certainty")

  imp <- d$strength > 20 & d$anxiety < -15
  rope <- abs(d$strength) <= 20 & abs(d$anxiety) <= 15
  det <- d$strength < -20 & d$anxiety > 15
  hand <- function(flag) {
    tab <- tapply(flag, list(d$grp, d$.draw), mean)
    t(apply(tab, 1, function(x) c(
      stats::quantile(x, c(0.5, 0.025, 0.975), names = FALSE), mean(x)
    )))
  }
  s <- get_cohort_summary(res)
  for (case in list(
    list("joint_improvement", imp),
    list("joint_rope", rope),
    list("joint_deterioration", det),
    list("joint_mixed", !(imp | rope | det))
  )) {
    h <- hand(case[[2]])
    nm <- case[[1]]
    expect_equal(s[[paste0(nm, "_median")]], unname(h[, 1]), label = nm)
    expect_equal(s[[paste0(nm, "_ci_low")]], unname(h[, 2]), label = nm)
    expect_equal(s[[paste0(nm, "_ci_high")]], unname(h[, 3]), label = nm)
    expect_equal(s[[paste0(nm, "_mean")]], unname(h[, 4]), label = nm)
  }
  expect_identical(s$grp, c("A", "B"))
  expect_identical(s$n_individuals, c(4L, 4L))
  expect_identical(s$mid, rep("20.0 / 15.0", 2))

  # The four shares sum to 1 in every draw
  dr <- res$draws
  expect_equal(
    dr$joint_improvement + dr$joint_rope + dr$joint_deterioration + dr$joint_mixed,
    rep(1, nrow(dr))
  )
  expect_identical(nrow(dr), 2L * 300L)
  expect_identical(res$meta$value_cols, c("strength", "anxiety"))
  expect_identical(res$meta$better_is, c(strength = "higher", anxiety = "lower"))
})

test_that("two-outcome cohort: mid and better_is by name, position, and MID steps", {
  d <- two_outcome_draws()
  named <- cohort_certainty(
    d, values = c(strength, anxiety), mid = c(strength = 20, anxiety = 15),
    better_is = c(strength = "higher", anxiety = "lower")
  )
  unnamed <- cohort_certainty(
    d, values = c(strength, anxiety), mid = c(20, 15),
    better_is = c("higher", "lower")
  )
  shuffled <- cohort_certainty(
    d, values = c(strength, anxiety), mid = c(anxiety = 15, strength = 20),
    better_is = c(anxiety = "lower", strength = "higher")
  )
  expect_equal(unnamed$cohort_summary, named$cohort_summary)
  expect_equal(shuffled$cohort_summary, named$cohort_summary)

  steps <- cohort_certainty(
    d, values = c(strength, anxiety), mid = list(c(10, 20), c(8, 15)),
    better_is = c("higher", "lower"), keep_draws = FALSE
  )
  expect_identical(steps$cohort_summary$mid, c("10.0 / 8.0", "20.0 / 15.0"))
  expect_null(steps$draws)
  expect_equal(
    steps$cohort_summary[2, names(named$cohort_summary)],
    named$cohort_summary,
    ignore_attr = TRUE
  )
})

test_that("joint cohort mean equals the mean of the joint individual probabilities", {
  d <- two_outcome_draws()
  coh <- cohort_certainty(d, values = c(strength, anxiety), mid = c(20, 15),
    better_is = c("higher", "lower"))
  ind <- joint_certainty(d, values = c(strength, anxiety), mid = c(20, 15),
    better_is = c("higher", "lower"))
  s <- get_individual_summary(ind)
  expect_equal(
    get_cohort_summary(coh)$joint_improvement_mean,
    mean(s$joint_improvement_prob)
  )
  expect_equal(
    get_cohort_summary(coh)$joint_deterioration_mean,
    mean(s$joint_deterioration_prob)
  )
})

test_that("with correlated outcomes the joint share differs from the product", {
  set.seed(7733)
  n_id <- 40
  n_draw <- 400
  strength <- stats::rnorm(n_id, 20, 10)
  anxiety <- -15 - 0.8 * 0.8 * (strength - 20) +
    stats::rnorm(n_id, sd = 8 * sqrt(1 - 0.8^2))
  d <- tibble::tibble(
    id = rep(seq_len(n_id), each = n_draw),
    .draw = rep(seq_len(n_draw), times = n_id),
    strength = rep(strength, each = n_draw) + stats::rnorm(n_id * n_draw, sd = 4),
    anxiety = rep(anxiety, each = n_draw) + stats::rnorm(n_id * n_draw, sd = 3)
  )
  expect_lt(stats::cor(strength, anxiety), -0.6)
  joint <- get_cohort_summary(cohort_certainty(
    d, values = c(strength, anxiety), mid = c(20, 15),
    better_is = c("higher", "lower")
  ))$joint_improvement_mean
  p1 <- get_cohort_summary(cohort_certainty(
    d, value = strength, mid = 20, better_is = "higher"
  ))$improvement_mean
  p2 <- get_cohort_summary(cohort_certainty(
    d, value = anxiety, mid = 15, better_is = "lower"
  ))$improvement_mean
  expect_gt(joint - p1 * p2, 0.08)
  expect_gt(joint / (p1 * p2), 1.3)
  # Direct hand computation of the joint mean
  expect_equal(joint, mean(d$strength > 20 & d$anxiety < -15))
})

test_that("two-outcome cohort errors are classed and helpful", {
  d <- two_outcome_draws()
  expect_error(
    cohort_certainty(d, value = strength, values = c(strength, anxiety),
      mid = 5, better_is = "higher"),
    class = "peoplenotp_error_ambiguous_value"
  )
  expect_error(
    cohort_certainty(d, values = strength, mid = 5, better_is = "higher"),
    class = "peoplenotp_error_bad_values"
  )
  expect_error(
    cohort_certainty(d, values = c(strength, anxiety), mid = 5),
    class = "peoplenotp_error_bad_better_is"
  )
  expect_error(
    cohort_certainty(d, values = c(strength, anxiety), mid = 5,
      better_is = c("higher", "lower", "lower")),
    class = "peoplenotp_error_bad_better_is"
  )
  ind <- joint_certainty(d, values = c(strength, anxiety), mid = 5,
    better_is = c("higher", "lower"))
  expect_error(
    cohort_certainty(ind, values = c(strength, anxiety), mid = 5,
      better_is = c("higher", "lower")),
    "not draws|summaries"
  )
  d$grp <- NULL
  expect_error(
    cohort_certainty(d[d$id == 1, ], values = c(strength, anxiety), mid = 5,
      better_is = c("higher", "lower")),
    class = "peoplenotp_error_single_individual"
  )
})

test_that("two-outcome cohort print: rows, width, MID selection", {
  d <- two_outcome_draws()
  res <- cohort_certainty(
    d, values = c(strength, anxiety), mid = list(c(10, 20, 30), c(8, 15, 20)),
    better_is = c("higher", "lower")
  )
  lines <- utils::capture.output(print(res))
  expect_identical(lines[[1]], "# Cohort Certainty")
  expect_lte(max(nchar(lines)), 80L)
  expect_false(any(grepl("[^ -~]", lines)))
  expect_length(grep("^Joint improvement +\\|", lines), 1L)
  expect_length(grep("^Joint ROPE +\\|", lines), 1L)
  expect_length(grep("^Joint deterioration +\\|", lines), 1L)
  expect_length(grep("^Mixed +\\|", lines), 1L)
  note <- paste(lines[grep("^Note:", lines):length(lines)], collapse = " ")
  expect_match(note, "strength: higher is better; anxiety: lower is better")
  expect_match(note, "8 individuals")
  expect_match(note, "300 draws")
  expect_match(note, "Mixed = neither all improved", fixed = TRUE)

  sel <- utils::capture.output(print(res, mid_select = "20.0 / 15.0"))
  expect_length(grep("^MID|MID = ", sel), 1L)
  expect_match(paste(sel, collapse = " "), "MID = 20.0 / 15.0", fixed = TRUE)
  by <- cohort_certainty(
    d, values = c(strength, anxiety), mid = c(20, 15),
    better_is = c("higher", "lower"), .by = grp
  )
  by_lines <- utils::capture.output(print(by))
  expect_match(by_lines[[1]], "^# Cohort Certainty \\(grp = A, n = 4\\)$")
  expect_lte(max(nchar(by_lines)), 80L)
})
