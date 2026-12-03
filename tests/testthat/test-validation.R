# Shared input policy of individual_certainty(), joint_certainty(), and
# cohort_certainty(): required better_is, explicit id, complete draws, one row
# per individual and draw, MID selection by value or label, error classes.

make_valid_draws <- function() {
  set.seed(7714)
  tibble::tibble(
    id = rep(c("P1", "P2", "P3"), each = 50),
    .draw = rep(1:50, 3),
    .epred = stats::rnorm(150, rep(c(-5, 0, 5), each = 50)),
    y2 = stats::rnorm(150)
  )
}

test_that("better_is is required in all certainty functions and geom_rops()", {
  d <- make_valid_draws()

  expect_error(
    individual_certainty(d, mid = 2),
    class = "peoplenotp_error_bad_better_is"
  )
  expect_error(
    joint_certainty(d, values = c(.epred, y2), mid = 2),
    class = "peoplenotp_error_bad_better_is"
  )
  expect_error(
    cohort_certainty(d, mid = 2),
    class = "peoplenotp_error_bad_better_is"
  )
  expect_error(
    geom_rops(x_range = c(-1, 1)),
    class = "peoplenotp_error_bad_better_is"
  )
  expect_error(
    geom_rops(x_range = c(-1, 1), better_is = c("higher", "lower", "higher")),
    class = "peoplenotp_error_bad_better_is"
  )
  expect_snapshot(individual_certainty(d, mid = 2), error = TRUE)
})

test_that("id must be explicit when data has no `id` column", {
  d <- dplyr::rename(make_valid_draws(), patient = id)

  expect_error(
    individual_certainty(d, mid = 2, better_is = "lower"),
    class = "peoplenotp_error_missing_column"
  )
  expect_error(
    joint_certainty(d, values = c(.epred, y2), mid = 2, better_is = "lower"),
    class = "peoplenotp_error_missing_column"
  )
  expect_error(
    cohort_certainty(d, mid = 2, better_is = "lower"),
    class = "peoplenotp_error_missing_column"
  )
  expect_snapshot(individual_certainty(d, mid = 2, better_is = "lower"), error = TRUE)

  res <- individual_certainty(d, mid = 2, better_is = "lower", id = patient)
  expect_identical(res$meta$id_col, "patient")
  expect_identical(res$meta$n_individuals, 3L)

  # id = NULL is the explicit single-case form (here: one individual only)
  single <- dplyr::filter(d, patient == "P1")
  res_single <- individual_certainty(single, mid = 2, better_is = "lower", id = NULL)
  expect_null(res_single$meta$id_col)
})

test_that("missing values in the draws are an error, not silently dropped", {
  d <- make_valid_draws()
  d$.epred[c(3, 77)] <- NA

  expect_error(
    individual_certainty(d, mid = 2, better_is = "lower"),
    class = "peoplenotp_error_missing_values"
  )
  expect_error(
    joint_certainty(d, values = c(.epred, y2), mid = 2, better_is = "lower"),
    class = "peoplenotp_error_missing_values"
  )
  expect_error(
    cohort_certainty(d, mid = 2, better_is = "lower"),
    class = "peoplenotp_error_missing_values"
  )

  d_na_id <- make_valid_draws()
  d_na_id$id[5] <- NA
  expect_error(
    individual_certainty(d_na_id, mid = 2, better_is = "lower"),
    class = "peoplenotp_error_missing_values"
  )
})

test_that("more than one row per individual and draw is an error", {
  d <- make_valid_draws()
  two_times <- dplyr::bind_rows(
    dplyr::mutate(d, time = 1L),
    dplyr::mutate(d, time = 2L)
  )

  expect_error(
    individual_certainty(two_times, mid = 2, better_is = "lower"),
    class = "peoplenotp_error_duplicate_draws"
  )
  expect_error(
    joint_certainty(two_times, values = c(.epred, y2), mid = 2, better_is = "lower"),
    class = "peoplenotp_error_duplicate_draws"
  )
  expect_snapshot(
    individual_certainty(two_times, mid = 2, better_is = "lower"),
    error = TRUE
  )

  # Splitting by the time variable resolves it
  res <- individual_certainty(two_times, mid = 2, better_is = "lower", .by = time)
  expect_identical(nrow(res$individual_summary), 6L)

  # Single case: duplicates per draw are checked without an id
  single <- dplyr::bind_rows(d[d$id == "P1", ], d[d$id == "P1", ])
  expect_error(
    individual_certainty(single, mid = 2, better_is = "lower", id = NULL),
    class = "peoplenotp_error_duplicate_draws"
  )
})

test_that("the draw column is required and all individuals share the same draws", {
  d <- make_valid_draws()

  expect_error(
    individual_certainty(dplyr::select(d, -.draw), mid = 2, better_is = "lower"),
    class = "peoplenotp_error_missing_column"
  )
  expect_error(
    joint_certainty(
      dplyr::select(d, -.draw),
      values = c(.epred, y2),
      mid = 2,
      better_is = "lower"
    ),
    class = "peoplenotp_error_missing_column"
  )

  res <- individual_certainty(
    dplyr::rename(d, iter = .draw),
    mid = 2,
    better_is = "lower",
    draw = iter
  )
  expect_identical(res$meta$draw_col, "iter")

  expect_error(
    individual_certainty(d[-(1:5), ], mid = 2, better_is = "lower"),
    class = "peoplenotp_error_unequal_draws"
  )
})

test_that("mid_select refers to the displayed MID value or label, never a position", {
  d <- make_valid_draws()

  res <- individual_certainty(d, mid = c(1, 2, 3), better_is = "lower")
  expect_no_error(plot(res, mid_select = 2))
  expect_no_error(plot(res, mid_select = "2.0"))
  # 3 is a valid MID value; it must select MID = 3, not the third MID
  expect_identical(
    unique(plot(res, mid_select = 3)$data$mid),
    3
  )

  res_asym <- individual_certainty(
    d,
    mid = list(c(-2, 2), c(-3, 1), 4),
    better_is = "lower"
  )
  expect_no_error(plot(res_asym, mid_select = "[-3.0, 1.0]"))
  expect_no_error(plot(res_asym, mid_select = c(-3, 1)))
  expect_no_error(plot(res_asym, mid_select = 4))
  # c(-2, 2) is the symmetric MID 2, so 2 selects it by value
  expect_identical(
    unique(plot(res_asym, mid_select = 2)$data$mid),
    "[-2.0, 2.0]"
  )
  # 1 is not a MID; before Phase 2b it selected the first MID by position
  expect_error(
    plot(res_asym, mid_select = 1),
    class = "peoplenotp_error_bad_mid_select"
  )
  expect_error(
    utils::capture.output(print(res_asym, mid_select = 1)),
    class = "peoplenotp_error_bad_mid_select"
  )

  res_joint <- joint_certainty(
    d,
    values = c(.epred, y2),
    mid = list(c(1, 2), c(1, 2)),
    better_is = "lower"
  )
  expect_no_error(plot(res_joint, mid_select = "2.0 / 2.0"))
  expect_no_error(plot(res_joint, mid_select = c(2, 2)))
  expect_error(
    plot(res_joint, mid_select = 1),
    class = "peoplenotp_error_bad_mid_select"
  )
})

test_that("error classes come from one registry", {
  expect_identical(
    error_class("bad_mid"),
    c("peoplenotp_error_bad_mid", "peoplenotp_error")
  )
  expect_error(error_class("not_a_registered_type"), "unregistered")
  expect_false(anyDuplicated(names(error_types)) > 0)

  # Source scan (development only): every abort uses a registered type
  src <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(src), "package sources not available")
  for (f in list.files(src, "\\.R$", full.names = TRUE)) {
    pd <- utils::getParseData(parse(f, keep.source = TRUE))
    aborts <- pd$parent[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text == "cli_abort"]
    for (a in aborts) {
      txt <- utils::getParseText(pd, pd$parent[pd$id == a])
      expect_match(txt, "class = error_class(", fixed = TRUE, info = basename(f))
    }
    types <- regmatches(
      readLines(f),
      gregexpr('error_class\\("[a-z_]+"\\)', readLines(f))
    )
    types <- gsub('error_class\\("|"\\)', "", unlist(types))
    expect_true(all(types %in% names(error_types)), info = basename(f))
  }
})

test_that("every package error carries the shared parent class", {
  d <- make_valid_draws()
  # Evaluated one by one so that each call raises its own error
  calls <- as.list(substitute(list(
    individual_certainty("x", mid = 2, better_is = "lower"),
    individual_certainty(d, mid = 2, better_is = "lower", ci = 2),
    joint_certainty(d, values = c(.epred, y2), mid = 2, better_is = "lower", include_marginals = NA),
    cohort_certainty(d, mid = -1, better_is = "lower"),
    geom_rope(),
    get_individual_summary(list()),
    plot_trace("not a model")
  )))[-1]
  for (cl in calls) {
    expect_error(eval(cl), class = "peoplenotp_error")
  }

  expect_error(geom_rope(), class = "peoplenotp_error_missing_range")
  expect_error(
    individual_certainty(d, mid = 2, better_is = "lower", ci = 2),
    class = "peoplenotp_error_bad_ci"
  )
  cnd <- rlang::catch_cnd(
    individual_certainty(d, mid = 2, better_is = "lower", ci = 2)
  )
  expect_false(inherits(cnd, "peoplenotp_error_bad_ci_width"))
})

test_that("errors name the function the user called, not an internal helper", {
  d <- make_valid_draws()
  ind <- individual_certainty(d, mid = c(1, 2), better_is = "lower")
  joint <- joint_certainty(
    d,
    values = c(.epred, y2),
    mid = list(c(1, 2), c(1, 2)),
    better_is = "lower"
  )
  coh <- cohort_certainty(d, mid = 2, better_is = "lower")
  lm_fit <- stats::lm(mpg ~ wt, data = datasets::mtcars)
  dup <- dplyr::bind_rows(d, d)
  with_na <- d
  with_na$.epred[[3]] <- NA

  # Each element: the call a user would write, named by the function whose
  # name must appear in the error header
  calls <- list(
    list("individual_certainty", quote(individual_certainty(d, mid = -1, better_is = "lower"))),
    list("individual_certainty", quote(individual_certainty(d, mid = 2))),
    list("individual_certainty", quote(individual_certainty(d, mid = 2, better_is = "up"))),
    list("individual_certainty", quote(individual_certainty(d, mid = 2, better_is = "lower", value = nope))),
    list("individual_certainty", quote(individual_certainty(d, mid = 2, better_is = "lower", .by = nope))),
    list("individual_certainty", quote(individual_certainty(dplyr::rename(d, p = id), mid = 2, better_is = "lower"))),
    list("individual_certainty", quote(individual_certainty(with_na, mid = 2, better_is = "lower"))),
    list("individual_certainty", quote(individual_certainty(dup, mid = 2, better_is = "lower"))),
    list("individual_certainty", quote(individual_certainty(d, mid = 2, better_is = "lower", ci = 2))),
    list("joint_certainty", quote(joint_certainty(d, values = c(.epred, y2), mid = c(1, 2, 3), better_is = "lower"))),
    list("joint_certainty", quote(joint_certainty(d, values = c(.epred, y2), mid = 2))),
    list("joint_certainty", quote(joint_certainty(d, values = c(.epred, y2), mid = 2, better_is = c("lower", "up")))),
    list("joint_certainty", quote(joint_certainty(d, values = .epred, mid = 2, better_is = "lower"))),
    list("joint_certainty", quote(joint_certainty(dup, values = c(.epred, y2), mid = 2, better_is = "lower"))),
    list("cohort_certainty", quote(cohort_certainty(d, mid = 2))),
    list("cohort_certainty", quote(cohort_certainty(with_na, mid = 2, better_is = "lower"))),
    list("cohort_certainty", quote(cohort_certainty(d[d$id == "P1", ], mid = 2, better_is = "lower"))),
    list("cohort_certainty", quote(cohort_certainty(d, mid = 2, better_is = "lower", keep_draws = NA))),
    list("plot", quote(plot(ind, type = "x"))),
    list("plot", quote(plot(ind, alpha = 2))),
    list("plot", quote(plot(ind, mid_select = 9))),
    list("plot", quote(plot(ind, color_by = "nope"))),
    list("plot", quote(plot(ind, color_palette = "nope"))),
    list("plot", quote(plot(ind, type = "sensitivity", direction = "x"))),
    list("plot", quote(plot(ind, type = "sensitivity", thresholds = 0))),
    list("plot", quote(plot(ind, type = "sensitivity", mid_select = 9))),
    list("plot", quote(plot(ind, type = "sensitivity", color_palette = "nope"))),
    list("plot", quote(plot(joint, mid_select = 9))),
    list("plot", quote(plot(joint, type = "sensitivity", direction = "x"))),
    list("plot", quote(plot(joint, type = "sensitivity", thresholds = 2))),
    list("plot", quote(plot(joint, type = "sensitivity", color_palette = "nope"))),
    list("plot", quote(plot(joint, outcomes_select = c("y2", "y2")))),
    list("print", quote(print(ind, format = "x"))),
    list("print", quote(print(ind, digits = 1))),
    list("print", quote(print(ind, mid_select = 9))),
    list("print", quote(print(joint, mid_select = 9))),
    list("print", quote(print(coh, mid_select = 9))),
    list("print", quote(print(coh, digits = 1))),
    list("get_sensitivity_grid", quote(get_sensitivity_grid(ind, thresholds = 0))),
    list("get_sensitivity_grid", quote(get_sensitivity_grid(42))),
    list("get_evidence_matrix", quote(get_evidence_matrix(coh))),
    list("get_cohort_summary", quote(get_cohort_summary(ind))),
    list("geom_rope", quote(geom_rope())),
    list("geom_rops", quote(geom_rops(x_range = c(-1, 1)))),
    list("geom_rope_summary", quote(geom_rope_summary(filled = NA))),
    list("plot_ppc", quote(plot_ppc("x"))),
    list("plot_ppc", quote(plot_ppc(lm_fit, alpha = 2))),
    list("plot_trace", quote(plot_trace("x"))),
    list("plot_trace", quote(plot_trace(lm_fit, sigma = NA))),
    list("plot_trace", quote(plot_trace(lm_fit, facet_ncol = 0)))
  )

  for (case in calls) {
    cnd <- rlang::catch_cnd(eval(case[[2]]), classes = "error")
    expect_s3_class(cnd, "peoplenotp_error")
    expect_identical(
      rlang::call_name(cnd$call),
      case[[1]],
      info = paste(deparse(case[[2]]), collapse = " ")
    )
  }
})

test_that("the sensitivity direction error has its own class", {
  d <- make_valid_draws()
  ind <- individual_certainty(d, mid = c(1, 2), better_is = "lower")
  expect_error(
    plot(ind, type = "sensitivity", direction = "x"),
    class = "peoplenotp_error_bad_direction"
  )
  expect_false("bad_outcome" %in% names(error_types))
  expect_true("bad_direction" %in% names(error_types))
})
