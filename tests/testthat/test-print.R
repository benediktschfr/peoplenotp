# Print layout: title line, one table per .by group (rows = quantities,
# columns = MIDs, blocks of at most 80 characters), one Note line.

# Snapshots ------------------------------------------------------------------

test_that("individual print: 1, 3, and 10 MIDs", {
  cs <- print_cases()
  expect_snapshot(print(cs$individual_1mid$x))
  expect_snapshot(print(cs$individual_3mid$x))
  # More than two MIDs: first, middle, and last by default
  expect_snapshot(print(cs$individual_10mid$x))
  # All ten MIDs: blocks of equal column width
  expect_snapshot(print(cs$individual_10mid_all$x, mid_select = 10:19))
})

test_that("individual print: .by groups, formats, long titles", {
  cs <- print_cases()
  expect_snapshot(print(cs$individual_by$x))
  expect_snapshot(print(cs$individual_count$x, format = "count"))
  expect_snapshot(print(cs$individual_prop$x, format = "prop", digits = c(percent = 0)))
  expect_snapshot(print(cs$individual_long_titles$x))
})

test_that("individual print: asymmetric, mixed, and integer MIDs", {
  cs <- print_cases()
  expect_snapshot(print(cs$individual_asymmetric$x))
  # Integer input still shows one decimal
  expect_snapshot(print(cs$individual_integer_list$x))
})

test_that("single-case print", {
  cs <- print_cases()
  expect_snapshot(print(cs$single_symmetric$x))
  expect_snapshot(print(cs$single_asymmetric$x))
  expect_snapshot(print(cs$single_digits_ci$x, digits = c(estimate = 3, percent = 0)))
})

test_that("joint print", {
  cs <- print_cases()
  expect_snapshot(print(cs$joint_3steps$x))
  expect_snapshot(print(cs$joint_by$x))
  expect_snapshot(print(cs$joint_single$x))
  # A column too wide for one line: long layout, one block per MID
  expect_snapshot(print(cs$joint_three_outcomes$x))
})

test_that("cohort print", {
  cs <- print_cases()
  expect_snapshot(print(cs$cohort_1mid$x))
  expect_snapshot(print(cs$cohort_10mid$x))
  expect_snapshot(print(cs$cohort_10mid_all$x, mid_select = 10:19))
  expect_snapshot(print(cs$cohort_by$x))
  expect_snapshot(print(cs$cohort_asymmetric$x, digits = c(percent = 2)))
})

# Properties of every print --------------------------------------------------

test_that("every print is at most 80 characters wide, whatever options(width) says", {
  for (nm in names(print_cases())) {
    for (w in c(40, 80, 200)) {
      lines <- print_lines(print_cases()[[nm]], width = w)
      expect_lte(max(nchar(lines)), 80L, label = paste(nm, "at width", w))
    }
  }
})

test_that("every print is ASCII-only", {
  for (nm in names(print_cases())) {
    lines <- print_lines(print_cases()[[nm]])
    expect_false(any(grepl("[^ -~]", lines)), label = nm)
  }
})

test_that("every print has a title, one Note, and no trailing blank line", {
  for (nm in names(print_cases())) {
    lines <- print_lines(print_cases()[[nm]])
    expect_match(lines[[1]], "^# ", label = nm)
    note_start <- grep("^Note: ", lines)
    expect_length(note_start, 1L)
    # The note is the final block; continuation lines are indented
    expect_true(all(startsWith(lines[-seq_len(note_start)], "      ")), label = nm)
    expect_false(lines[[length(lines)]] == "", label = nm)
    expect_false(lines[[note_start - 1L]] != "", label = nm)
  }
})

test_that("print methods return their input invisibly", {
  cs <- print_cases()
  for (nm in c("individual_3mid", "joint_single", "cohort_by")) {
    x <- cs[[nm]]$x
    utils::capture.output(res <- withVisible(print(x)))
    expect_false(res$visible, label = nm)
    expect_identical(res$value, x, label = nm)
  }
})

# Width of each MID column, read from the positions of the "|" separators in
# the header line of every block (the last column has no trailing space)
header_widths <- function(lines) {
  headers <- grep("^(Evidence tier|Proportion|Probability) +\\|", lines, value = TRUE)
  lapply(headers, function(h) {
    bars <- gregexpr("|", h, fixed = TRUE)[[1]]
    c(diff(bars) - 3L, nchar(h) - bars[[length(bars)]] - 1L)
  })
}

test_that("MID columns have the same width in all blocks and .by groups", {
  cs <- print_cases()
  all_blocks <- print_lines(list(x = cs$individual_10mid_all$x, args = list(mid_select = 10:19)))
  w <- unlist(header_widths(all_blocks))
  expect_gt(length(header_widths(all_blocks)), 1L)
  expect_length(unique(w), 1L)

  by_cohort <- header_widths(print_lines(cs$cohort_by))
  expect_length(by_cohort, 2L)
  expect_length(unique(unlist(by_cohort)), 1L)

  by_matrix <- header_widths(print_lines(cs$individual_by))
  expect_length(unique(unlist(by_matrix)), 1L)
})

test_that("tables that do not fit are split, never truncated", {
  cs <- print_cases()
  lines <- print_lines(list(x = cs$individual_10mid_all$x, args = list(mid_select = 10:19)))
  for (lab in sprintf("MID = %.1f", 10:19)) {
    expect_true(any(grepl(lab, lines, fixed = TRUE)), label = lab)
  }

  # Long layout: every joint MID keeps its full label, in a block of its own
  lines <- print_lines(cs$joint_three_outcomes)
  expect_true(any(grepl("MID = [-15.0, 15.0] / [-3.0, 4.0] / [-2.5, 2.5]", lines, fixed = TRUE)))
  expect_true(any(grepl("MID = [-20.0, 10.0] / [-3.0, 4.0] / [-2.5, 2.5]", lines, fixed = TRUE)))
  expect_lte(max(nchar(lines)), 80L)
})

# Content -------------------------------------------------------------------

test_that("the note states polarity, number of individuals, and cell format", {
  cs <- print_cases()
  note <- function(case) {
    lines <- print_lines(case)
    paste(sub("^ +", "", lines[grep("^Note: ", lines):length(lines)]), collapse = " ")
  }
  expect_match(note(cs$individual_3mid), "^Note: lower is better; 12 individuals; cells are n \\(%\\)\\.$")
  expect_match(note(cs$individual_by), "12 individuals in 2 groups")
  expect_match(note(cs$individual_count), "cells are n\\.$")
  expect_match(note(cs$individual_prop), "cells are %\\.$")
  expect_match(note(cs$individual_10mid), "3 of 10 MIDs shown")
  expect_false(grepl("MIDs shown", note(cs$individual_10mid_all)))
  expect_match(note(cs$joint_3steps), ".epred: lower is better; y2: higher is better")
  expect_match(note(cs$single_symmetric), "1 individual; cells are posterior probabilities")
  expect_match(note(cs$single_digits_ci), "higher is better")
  expect_match(note(cs$cohort_by), "300 draws; cells are median \\[95% CrI\\], in %")
})

test_that("single cases show median, interval, and PD directly under the title", {
  cs <- print_cases()
  lines <- print_lines(cs$single_symmetric)
  expect_identical(lines[[1]], "# Individual Certainty")
  expect_match(lines[[2]], "^Median change = -?[0-9]+\\.[0-9]{2}, 95% CrI \\[-?[0-9.]+, -?[0-9.]+\\], PD = [0-9.]+%$")
  expect_identical(lines[[3]], "")

  lines <- print_lines(cs$joint_single)
  expect_match(lines[[2]], "^\\.epred: median change = ")
  expect_match(lines[[3]], "^y2: median change = ")
  expect_match(lines[[4]], "^Joint PD = [0-9.]+%$")

  # Title carries id and .by values
  lines <- print_lines(cs$single_asymmetric)
  expect_identical(lines[[1]], "# Individual Certainty (id = P03, group = Waitlist)")
})

test_that("the interval label follows `ci`", {
  cs <- print_cases()
  expect_match(print_lines(cs$single_digits_ci)[[2]], "90% CrI")
  # Never "CI" or "Credible Interval" in the output
  out <- paste(print_lines(cs$single_digits_ci), collapse = "\n")
  expect_false(grepl("\\bCI\\b", out))
  expect_false(grepl("Credible Interval", out, ignore.case = TRUE))

  coh90 <- cohort_certainty(make_print_draws(), mid = 15, better_is = "lower", ci = 0.9)
  expect_match(paste(print_lines(list(x = coh90, args = list())), collapse = " "), "median \\[90% CrI\\]")
  coh975 <- cohort_certainty(make_print_draws(), mid = 15, better_is = "lower", ci = 0.975)
  expect_match(paste(print_lines(list(x = coh975, args = list())), collapse = " "), "\\[97.5% CrI\\]")
})

test_that("digits control estimates and percentages separately", {
  cs <- print_cases()
  single <- cs$single_symmetric$x

  default <- print_lines(list(x = single, args = list()))
  expect_match(default[[2]], "Median change = -16\\.[0-9]{2},")
  expect_match(default[[2]], "PD = [0-9]+\\.[0-9]%")

  est3 <- print_lines(list(x = single, args = list(digits = c(estimate = 3))))
  expect_match(est3[[2]], "Median change = -16\\.[0-9]{3},")
  expect_match(est3[[2]], "PD = [0-9]+\\.[0-9]%")

  pct0 <- print_lines(list(x = single, args = list(digits = c(percent = 0))))
  expect_match(pct0[[2]], "Median change = -16\\.[0-9]{2},")
  expect_match(pct0[[2]], "PD = [0-9]+%$")
  expect_false(any(grepl("[0-9]\\.[0-9]%", pct0)))

  cohort <- print_lines(list(x = cs$cohort_1mid$x, args = list(digits = c(percent = 0))))
  # Rows only: the header line contains the MID label "15.0"
  expect_false(any(grepl("[0-9]\\.[0-9]", cohort[5:7])))
  expect_match(cohort[[5]], "^Improvement +\\| +[0-9]+ \\[[0-9]+, [0-9]+\\]$")
})

test_that("invalid digits are rejected with the print call", {
  cs <- print_cases()
  x <- cs$individual_3mid$x
  for (bad in list(1, c(2, 1), c(estimate = -1), c(percent = 1.5), c(foo = 1), c(percent = NA), "a", c(percent = 1, percent = 2))) {
    cnd <- rlang::catch_cnd(print(x, digits = bad), classes = "error")
    expect_s3_class(cnd, "peoplenotp_error_bad_digits")
    expect_identical(rlang::call_name(cnd$call), "print")
  }
  expect_snapshot(print(x, digits = 1), error = TRUE)

  expect_error(print(x, format = "x"), class = "peoplenotp_error_bad_format")
  expect_error(print(cs$cohort_1mid$x, digits = 1), class = "peoplenotp_error_bad_digits")
})

test_that("MID labels always show one decimal", {
  expect_identical(mid_labels(c(2L, 10L)), c("2.0", "10.0"))
  expect_identical(mid_labels(c(2.25, 10)), c("2.25", "10.0"))
  expect_identical(mid_labels(c("[-10.0, 5.0]")), "[-10.0, 5.0]")

  d <- make_print_draws()
  res <- individual_certainty(
    d,
    mid = list(c(-10L, 5L), 8L),
    better_is = "lower"
  )
  expect_identical(res$meta$mid, c("[-10.0, 5.0]", "8.0"))
  expect_identical(res$meta$mid_bounds$mid_label, c("[-10.0, 5.0]", "8.0"))

  lines <- print_lines(list(x = individual_certainty(d, mid = 10:12, better_is = "lower"), args = list()))
  expect_match(lines[[3]], "MID = 10\\.0 \\| MID = 11\\.0 \\| MID = 12\\.0$")

  joint <- joint_certainty(d, values = c(.epred, y2), mid = list(4L, 2L), better_is = c("lower", "higher"))
  expect_identical(joint$meta$mid, "4.0 / 2.0")
})

test_that("mid_select works in the cohort print, by value and by label", {
  cs <- print_cases()
  coh <- cs$cohort_10mid$x
  lines <- print_lines(list(x = coh, args = list()))
  expect_match(lines[[3]], "MID = 10\\.0 .* MID = 14\\.0 .* MID = 19\\.0")

  lines <- print_lines(list(x = coh, args = list(mid_select = c(12, 16))))
  expect_match(lines[[3]], "MID = 12\\.0 .* MID = 16\\.0")
  expect_false(grepl("MID = 10", lines[[3]]))

  lines <- print_lines(list(x = coh, args = list(mid_select = "13.0")))
  expect_match(lines[[3]], "MID = 13\\.0")

  expect_error(print(coh, mid_select = 99), class = "peoplenotp_error_bad_mid_select")
  expect_error(print(coh, mid_select = 1), class = "peoplenotp_error_bad_mid_select")
})

test_that("cohort print lists .by groups in order of first appearance", {
  lines <- print_lines(print_cases()$cohort_by)
  titles <- grep("^# Cohort Certainty", lines, value = TRUE)
  expect_identical(
    titles,
    c(
      "# Cohort Certainty (group = Waitlist, n = 6)",
      "# Cohort Certainty (group = Intervention, n = 6)"
    )
  )
})

test_that("the cohort table is labelled Proportion", {
  lines <- print_lines(print_cases()$cohort_1mid)
  expect_match(lines[[3]], "^Proportion +\\| +MID = 15\\.0$")
})

test_that("a long title wraps between terms", {
  lines <- print_lines(print_cases()$individual_long_titles)
  title_end <- which(lines == "")[[1]] - 1L
  title <- lines[seq_len(title_end)]
  expect_gt(length(title), 1L)
  expect_true(all(nchar(title) <= 80L))
  expect_true(all(startsWith(title[-1], "    ")))
  expect_match(title[[1]], "^# Evidence Matrix \\(group = ")
  expect_match(title[[length(title)]], "n = [0-9]+\\)$")
})

# One case per group (id = NULL together with .by) ---------------------------

test_that("per-group print: snapshots", {
  cs <- print_cases()
  expect_snapshot(print(cs$per_group_3$x))
  expect_snapshot(print(cs$per_group_11_mid$x, mid_select = 4))
  expect_snapshot(print(cs$per_group_30_mid$x, mid_select = 4))
  expect_snapshot(print(cs$per_group_long_labels$x))
  expect_snapshot(print(cs$per_group_multi_by$x))
  expect_snapshot(print(cs$per_group_joint_3$x))
  expect_snapshot(print(cs$per_group_joint_11_mid$x, mid_select = "4.0 / 2.0"))
  expect_snapshot(print(cs$per_group_joint_long_labels$x))
  expect_snapshot(print(cs$per_group_fit_by$x))
  expect_snapshot(print(cs$per_group_long_by$x))
})

test_that("per-group print has one row per group and no evidence tier", {
  for (nm in c("per_group_3", "per_group_11_all", "per_group_11_mid", "per_group_30_mid")) {
    lines <- print_lines(print_cases()[[nm]])
    x <- print_cases()[[nm]]$x
    k <- x$meta$n_individuals
    n_mid <- if (is.null(print_cases()[[nm]]$args$mid_select)) 3L else 1L

    expect_match(lines[[1]], "^# Individual Certainty \\(week, n = 1 per group\\)$")
    expect_false(any(grepl("Evidence tier|Definite|Probable|Undecided|Practically", lines)))
    expect_length(grep("^MID = ", lines), n_mid)
    expect_length(grep("^W[0-9]+ +\\|", lines), k * n_mid)
    header <- grep("^week +\\|", lines, value = TRUE)
    expect_length(header, n_mid)
    expect_match(
      header[[1]],
      "^week +\\| +Median \\[95% CrI\\] +\\| +PD +\\| +Improvement +\\| +ROPE +\\| +Deterioration$"
    )
    note <- paste(lines[seq(grep("^Note:", lines), length(lines))], collapse = " ")
    expect_match(note, paste0(k, " groups, 1 individual each"), fixed = TRUE)
    expect_match(note, "Median is the posterior median change", fixed = TRUE)
    expect_false(grepl("individuals in", note))
  }
})

test_that("per-group print: default MIDs, mid_select, and note", {
  lines <- print_lines(print_cases()$per_group_3)
  expect_identical(grep("^MID = ", lines, value = TRUE), c("MID = 2.0", "MID = 4.0", "MID = 6.0"))

  one <- print_lines(print_cases()$per_group_11_mid)
  expect_identical(grep("^MID = ", one, value = TRUE), "MID = 4.0")
  expect_match(paste(one, collapse = " "), "1 of 3 MIDs shown", fixed = TRUE)

  # All groups are shown: no row cap
  many <- print_lines(print_cases()$per_group_30_mid)
  expect_length(grep("^W[0-9]+ +\\|", many), 30L)
  expect_match(paste(many, collapse = " "), "30 groups", fixed = TRUE)

  expect_error(
    print(print_cases()$per_group_3$x, mid_select = 99),
    class = "peoplenotp_error_bad_mid_select"
  )
})

test_that("per-group print: values match the summary", {
  x <- print_cases()$per_group_3$x
  lines <- print_lines(print_cases()$per_group_3)
  s <- x$individual_summary[x$individual_summary$mid == 4, ]
  w1 <- grep("^W1 ", lines, value = TRUE)[[2]]
  expect_match(w1, sprintf("%.1f%%", 100 * s$improvement_prob[[1]]), fixed = TRUE)
  expect_match(w1, sprintf("%.2f [", s$median[[1]]), fixed = TRUE)
})

test_that("per-group print is chosen by the arguments, not the data", {
  d <- make_print_draws()
  one_group <- individual_certainty(
    d[d$id == "P03", ],
    id = NULL,
    mid = 10,
    .by = group,
    better_is = "lower"
  )
  lines <- utils::capture.output(print(one_group))
  expect_match(lines[[1]], "n = 1 per group", fixed = TRUE)
  expect_match(paste(lines, collapse = " "), "1 group, 1 individual each", fixed = TRUE)

  # With an id, .by groups still print one evidence matrix per group
  expect_match(print_lines(print_cases()$individual_by)[[1]], "^# Evidence Matrix \\(group = ")
  # Without .by, a single case keeps its layout
  expect_match(print_lines(print_cases()$single_symmetric)[[1]], "^# Individual Certainty$")
})

test_that("per-group print cuts long and non-ASCII labels", {
  lines <- print_lines(print_cases()$per_group_long_labels)
  expect_true(any(grepl("^A very [a-z ]*\\.\\.\\. +\\|", lines)))
  expect_true(any(grepl("^Zurich \\.\\.\\. +\\|", lines)))
  expect_false(any(grepl("[^ -~]", lines)))
  labels <- sub(" +\\|.*", "", grep("^(A very|B |Zurich)", lines, value = TRUE))
  expect_lte(max(nchar(labels)), 16L)
  expect_lte(max(nchar(lines)), 80L)

  multi <- print_lines(print_cases()$per_group_multi_by)
  expect_match(multi[[1]], "^# Individual Certainty \\(week / site, n = 1 per group\\)$")
  expect_true(any(grepl("^week / site +\\|", multi)))
  expect_true(any(grepl("^W1 / North +\\|", multi)))
})

test_that("joint per-group print: estimates once, then one table per MID", {
  lines <- print_lines(print_cases()$per_group_joint_3)
  expect_match(lines[[1]], "^# Joint Individual Certainty \\(week, n = 1 per group\\)$")
  expect_length(grep("^week +\\| +Outcome ", lines), 1L)
  expect_length(grep("^W[0-9]+ +\\| +(\\.epred|y2) +\\|", lines), 6L)
  expect_identical(
    grep("^MID = ", lines, value = TRUE),
    c("MID = 2.0 / 1.0", "MID = 4.0 / 2.0", "MID = 6.0 / 3.0")
  )
  expect_length(grep("^week +\\| +Joint PD +\\| +Joint improvement", lines), 3L)
  expect_false(any(grepl("Evidence tier|Definite|Undecided", lines)))

  many <- print_lines(print_cases()$per_group_joint_11_all)
  expect_length(grep("^W[0-9]+ +\\| +(\\.epred|y2) +\\|", many), 22L)
  expect_length(grep("^W[0-9]+ +\\| +[0-9.]+% +\\|", many), 33L)

  one <- print_lines(print_cases()$per_group_joint_11_mid)
  expect_length(grep("^MID = ", one), 1L)
  expect_match(paste(one, collapse = " "), "1 of 3 MIDs shown", fixed = TRUE)
  expect_match(paste(one, collapse = " "), "11 groups, 1 individual each", fixed = TRUE)
})

test_that("per-group print labels have the same width in all tables", {
  lines <- print_lines(print_cases()$per_group_joint_long_labels)
  first_col <- vapply(
    strsplit(grep("\\|", lines, value = TRUE), "|", fixed = TRUE),
    function(p) nchar(p[[1]]),
    integer(1)
  )
  expect_length(unique(first_col), 1L)
})

test_that("per-group print keeps the full .by name as column header", {
  make <- function(by_name, joint = FALSE) {
    set.seed(3381)
    n <- 200
    d <- tibble::tibble(
      grp = rep(c("W1", "W2", "W3"), each = n),
      .draw = rep(seq_len(n), 3),
      .epred = stats::rnorm(3 * n, rep(c(-9, -3, 4), each = n), 3),
      y2 = stats::rnorm(3 * n)
    )
    names(d)[1] <- by_name
    by <- rlang::sym(by_name)
    x <- if (joint) {
      joint_certainty(
        d, id = NULL, .by = !!by, values = c(.epred, y2),
        mid = list(2, 1), better_is = c("lower", "higher")
      )
    } else {
      individual_certainty(d, id = NULL, .by = !!by, mid = 2, better_is = "lower")
    }
    utils::capture.output(print(x))
  }

  # Fits only with abbreviated probability headers
  tight <- make("time_in_weeks")
  header <- grep("^time_in_weeks +\\|", tight, value = TRUE)
  expect_length(header, 1L)
  expect_false(any(grepl("\\.\\.\\.", tight)))
  expect_match(header, "Improv\\.")
  expect_lte(max(nchar(tight)), 80L)

  # Short names keep the full probability headers
  roomy <- make("week")
  expect_match(grep("^week +\\|", roomy, value = TRUE), "Improvement")
  expect_match(grep("^week +\\|", roomy, value = TRUE), "Deterioration")

  # Too long even then: the column is headed Group, the title has the name
  long <- make("time_since_baseline_weeks")
  expect_match(long[[1]], "time_since_baseline_weeks", fixed = TRUE)
  expect_length(grep("^Group +\\|", long), 1L)
  expect_false(any(grepl("\\.\\.\\.", long[-1])))
  expect_lte(max(nchar(long)), 80L)

  joint <- make("time_weeks", joint = TRUE)
  expect_length(grep("^time_weeks +\\| +Outcome", joint), 1L)
  expect_length(grep("^time_weeks +\\| +Joint PD", joint), 1L)
  expect_lte(max(nchar(joint)), 80L)
})

test_that("joint prints say that the joint shares do not sum to 100%", {
  for (nm in c("joint_single", "per_group_joint_3")) {
    lines <- paste(print_lines(print_cases()[[nm]]), collapse = " ")
    expect_match(lines, "joint shares do not sum to 100%", fixed = TRUE)
  }
  # The evidence matrix has no joint shares and no such note
  lines <- paste(print_lines(print_cases()$joint_3steps), collapse = " ")
  expect_false(grepl("do not sum", lines, fixed = TRUE))
})

test_that("joint single-case print breaks only between fields", {
  d <- make_print_draws()
  d1 <- d[d$id == "P03", ]
  names(d1)[names(d1) == ".epred"] <- "difference_in_generalized_anxiety_total"
  names(d1)[names(d1) == "y2"] <- "difference_in_athletic_strength_composite"
  x <- joint_certainty(
    d1,
    values = c(
      difference_in_generalized_anxiety_total,
      difference_in_athletic_strength_composite
    ),
    mid = list(c(10, 15), c(3, 4)),
    better_is = c("lower", "higher"),
    id = NULL
  )
  expect_snapshot(print(x))

  lines <- capture.output(print(x))
  expect_true(all(nchar(lines) <= 80))
  expect_false(any(grepl("(PD|=)\\s*$", lines)))
  expect_identical(
    wrap_fields(c("a = 1", "b [2, 3]", "PD = 4"), width = 16),
    c("a = 1, b [2, 3],", "    PD = 4")
  )
})

test_that("scenario groups are counted once in the cohort print", {
  d <- make_print_draws()
  scen <- dplyr::bind_rows(
    dplyr::mutate(d, scenario = "Optimistic"),
    dplyr::mutate(d, .epred = .epred + 3, scenario = "Pessimistic")
  )
  x <- cohort_certainty(scen, mid = 10, .by = scenario, better_is = "lower")
  expect_true(x$meta$groups_are_scenarios)
  expect_identical(x$meta$n_unique_individuals, 12L)
  out <- capture.output(print(x))
  expect_match(paste(out, collapse = " "), "12 individuals in 2 scenarios")
  expect_false(any(grepl("24 individuals", out)))
  expect_snapshot(print(x))

  # Different individuals per group stay subgroups
  y <- cohort_certainty(d, mid = 10, .by = group, better_is = "lower")
  expect_false(y$meta$groups_are_scenarios)
  expect_match(
    paste(capture.output(print(y)), collapse = " "),
    "12 individuals in 2 groups"
  )
})

test_that("ids shared by some groups are counted once, with a comma", {
  d <- make_print_draws()
  ids <- unique(d$id)
  overlap <- dplyr::bind_rows(
    dplyr::mutate(d[d$id %in% ids[1:8], ], grp = "A"),
    dplyr::mutate(d[d$id %in% ids[5:12], ], grp = "B")
  )
  x <- cohort_certainty(overlap, mid = 10, .by = grp, better_is = "lower")
  expect_false(x$meta$groups_are_scenarios)
  expect_identical(x$meta$n_unique_individuals, 12L)
  out <- paste(capture.output(print(x)), collapse = " ")
  expect_match(out, "12 individuals, 2 groups")
  expect_false(grepl("16 individuals", out))
  expect_snapshot(print(x))
})

test_that("the evidence matrix print counts unique ids with .by", {
  d <- make_print_draws()
  note <- function(x) paste(capture.output(print(x)), collapse = " ")

  scen <- dplyr::bind_rows(
    dplyr::mutate(d, scenario = "Optimistic"),
    dplyr::mutate(d, .epred = .epred + 3, scenario = "Pessimistic")
  )
  x <- individual_certainty(scen, mid = 10, .by = scenario, better_is = "lower")
  expect_true(x$meta$groups_are_scenarios)
  expect_match(note(x), "12 individuals in 2 scenarios")
  expect_false(grepl("24 individuals", note(x)))

  y <- individual_certainty(d, mid = 10, .by = group, better_is = "lower")
  expect_false(y$meta$groups_are_scenarios)
  expect_match(note(y), "12 individuals in 2 groups")

  ids <- unique(d$id)
  overlap <- dplyr::bind_rows(
    dplyr::mutate(d[d$id %in% ids[1:8], ], grp = "A"),
    dplyr::mutate(d[d$id %in% ids[5:12], ], grp = "B")
  )
  z <- individual_certainty(overlap, mid = 10, .by = grp, better_is = "lower")
  expect_identical(z$meta$n_unique_individuals, 12L)
  expect_match(note(z), "12 individuals, 2 groups")
  expect_false(grepl("16 individuals", note(z)))
})
