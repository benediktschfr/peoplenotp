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
