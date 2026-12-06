test_that("plot_ppc() builds a ggplot with density layers for standard models", {
  set.seed(123)
  mock_data <- tibble::tibble(
    day = 1:20,
    severity_score = stats::rnorm(20, mean = 30, sd = 5)
  )

  mock_model <- stats::lm(severity_score ~ day, data = mock_data)

  captured_newdata <- NULL

  local_mocked_bindings(
    add_predicted_draws = function(newdata, object, ..., ndraws = NULL) {
      captured_newdata <<- newdata
      n_draws <- ndraws %||% 10L
      tidyr::expand_grid(
        newdata,
        .draw = seq_len(n_draws)
      ) |>
        dplyr::mutate(
          .prediction = stats::rnorm(dplyr::n(), mean = 30, sd = 5)
        )
    },
    .package = "tidybayes"
  )

  p <- plot_ppc(
    mock_model,
    ndraws = 15,
    alpha = 0.3,
    accent_color = "#E76F51",
    linewidth = 2.5
  )

  expect_s3_class(p, "ggplot")
  expect_true("severity_score" %in% names(captured_newdata))
  expect_length(p$layers, 2L)
  expect_equal(p$layers[[1]]$aes_params$alpha, 0.3)
  expect_equal(p$layers[[2]]$aes_params$colour, "#E76F51")
  expect_equal(p$layers[[2]]$aes_params$linewidth, 2.5)
})

test_that("plot_ppc() removes outcome and informs when ar() is present unless keep_outcome = TRUE", {
  set.seed(42)
  mock_data <- tibble::tibble(
    day = 1:20,
    severity_score = stats::rnorm(20, mean = 30, sd = 5)
  )

  mock_ar_model <- stats::lm(severity_score ~ day, data = mock_data)

  captured_newdata <- NULL

  local_mocked_bindings(
    find_formula = function(x, ...) {
      list(conditional = severity_score ~ day + ar(time = day))
    },
    .package = "insight"
  )

  local_mocked_bindings(
    add_predicted_draws = function(newdata, object, ..., ndraws = NULL) {
      captured_newdata <<- newdata
      n_draws <- ndraws %||% 10L
      tidyr::expand_grid(
        newdata,
        .draw = seq_len(n_draws)
      ) |>
        dplyr::mutate(
          .prediction = stats::rnorm(dplyr::n(), mean = 30, sd = 5)
        )
    },
    .package = "tidybayes"
  )

  expect_message(
    p_dropped <- plot_ppc(mock_ar_model, ndraws = 10),
    class = "peoplenotp_message_ar_outcome_removed"
  )

  expect_s3_class(p_dropped, "ggplot")
  expect_false("severity_score" %in% names(captured_newdata))
  expect_true("severity_score" %in% names(p_dropped$layers[[2]]$data))

  expect_no_message(
    p_kept <- plot_ppc(mock_ar_model, ndraws = 10, keep_outcome = TRUE)
  )
  expect_s3_class(p_kept, "ggplot")
  expect_true("severity_score" %in% names(captured_newdata))
})

test_that("plot_ppc() validates arguments with informative cli errors", {
  mock_data <- tibble::tibble(
    day = 1:10,
    severity_score = stats::rnorm(10)
  )
  valid_model <- stats::lm(severity_score ~ day, data = mock_data)

  expect_error(
    plot_ppc("not_a_model"),
    class = "peoplenotp_error_bad_model"
  )

  expect_error(
    plot_ppc(list(data = "not_a_df")),
    class = "peoplenotp_error_bad_model"
  )

  expect_error(
    plot_ppc(valid_model, ndraws = -5),
    class = "peoplenotp_error_bad_ndraws"
  )

  expect_error(
    plot_ppc(valid_model, ndraws = 2.5),
    class = "peoplenotp_error_bad_ndraws"
  )

  expect_error(
    plot_ppc(valid_model, alpha = 1.5),
    class = "peoplenotp_error_bad_alpha"
  )

  expect_error(
    plot_ppc(valid_model, accent_color = ""),
    class = "peoplenotp_error_bad_accent_color"
  )

  expect_error(
    plot_ppc(valid_model, linewidth = 0),
    class = "peoplenotp_error_bad_linewidth"
  )

  expect_error(
    plot_ppc(valid_model, keep_outcome = NA),
    class = "peoplenotp_error_bad_flag"
  )

  expect_error(
    plot_ppc(valid_model, new_levels = NA),
    class = "peoplenotp_error_bad_flag"
  )

  expect_error(
    plot_ppc(valid_model, new_levels = "yes"),
    class = "peoplenotp_error_bad_flag"
  )
})

test_that("plot_ppc() uses only the outcome when brms addition terms add response variables", {
  # insight::find_response() returns these for `difference | se(s_diff)` and
  # `sick_days | trunc(ub = max_days)` in brms
  cases <- list(
    se = c("difference", "s_diff"),
    trunc = c("difference", "max_days")
  )

  set.seed(4518)
  mock_data <- tibble::tibble(
    id = 1:20,
    difference = stats::rnorm(20, mean = 20, sd = 13),
    s_diff = 6.76,
    max_days = 31
  )
  mock_model <- stats::lm(difference ~ 1, data = mock_data)

  local_mocked_bindings(
    add_predicted_draws = function(newdata, object, ..., ndraws = NULL) {
      tidyr::expand_grid(newdata, .draw = seq_len(ndraws %||% 10L)) |>
        dplyr::mutate(.prediction = stats::rnorm(dplyr::n(), mean = 20, sd = 13))
    },
    .package = "tidybayes"
  )

  for (term in names(cases)) {
    local_mocked_bindings(
      get_data = function(x, ...) mock_data,
      find_response = function(x, ...) cases[[term]],
      .package = "insight"
    )

    p <- plot_ppc(mock_model, ndraws = 10)

    expect_s3_class(p, "ggplot")
    observed <- rlang::eval_tidy(p$layers[[2]]$mapping$x, data = mock_data)
    expect_equal(observed, mock_data$difference, label = term)
  }
})

test_that("plot_ppc() rejects multivariate models", {
  mock_data <- tibble::tibble(y1 = stats::rnorm(10), y2 = stats::rnorm(10))
  mock_model <- stats::lm(y1 ~ 1, data = mock_data)

  local_mocked_bindings(
    is_multivariate = function(x, ...) TRUE,
    .package = "insight"
  )

  expect_error(
    plot_ppc(mock_model),
    class = "peoplenotp_error_multivariate_model"
  )
})

test_that("plot_ppc(new_levels = TRUE) simulates new groups and keeps the group structure", {
  set.seed(9120)
  mock_data <- tibble::tibble(
    id = rep(c(7L, 3L, 12L, 5L), each = 3),
    y = stats::rnorm(12, mean = 20, sd = 10)
  )
  mock_model <- stats::lm(y ~ 1, data = mock_data)

  captured <- list()

  local_mocked_bindings(
    get_data = function(x, ...) mock_data,
    find_random = function(x, ...) "id",
    .package = "insight"
  )

  local_mocked_bindings(
    add_predicted_draws = function(newdata, object, ..., ndraws = NULL) {
      captured <<- list(newdata = newdata, args = list(...))
      tidyr::expand_grid(newdata, .draw = seq_len(ndraws %||% 10L)) |>
        dplyr::mutate(.prediction = stats::rnorm(dplyr::n(), mean = 20, sd = 10))
    },
    .package = "tidybayes"
  )

  p <- plot_ppc(mock_model, ndraws = 5, new_levels = TRUE)

  expect_s3_class(p, "ggplot")
  expect_true(captured$args$allow_new_levels)
  expect_identical(captured$args$sample_new_levels, "gaussian")

  # No relabeled level coincides with an observed one, and rows that shared a
  # level still share one
  expect_false(any(as.character(captured$newdata$id) %in% as.character(mock_data$id)))
  expect_equal(dplyr::n_distinct(captured$newdata$id), 4L)
  expect_equal(
    as.integer(factor(captured$newdata$id, levels = unique(captured$newdata$id))),
    rep(1:4, each = 3)
  )

  # The observed density still uses the untouched model data
  expect_equal(p$layers[[2]]$data$id, mock_data$id)

  # The default leaves groups and prediction arguments alone
  plot_ppc(mock_model, ndraws = 5)
  expect_equal(captured$newdata$id, mock_data$id)
  expect_length(captured$args, 0L)
})

test_that("plot_ppc(new_levels = TRUE) requires a grouping variable", {
  mock_data <- tibble::tibble(y = stats::rnorm(10), x = 1:10)
  mock_model <- stats::lm(y ~ x, data = mock_data)

  local_mocked_bindings(
    get_data = function(x, ...) mock_data,
    find_random = function(x, ...) NULL,
    .package = "insight"
  )

  expect_error(
    plot_ppc(mock_model, new_levels = TRUE),
    class = "peoplenotp_error_no_grouping_variable"
  )
})

test_that("plot_ppc() labels the axes and follows the palette mode", {
  mock_data <- tibble::tibble(
    day = 1:20,
    severity_score = seq(20, 40, length.out = 20)
  )
  mock_model <- stats::lm(severity_score ~ day, data = mock_data)

  local_mocked_bindings(
    add_predicted_draws = function(newdata, object, ..., ndraws = NULL) {
      tidyr::expand_grid(newdata, .draw = seq_len(ndraws %||% 10L)) |>
        dplyr::mutate(.prediction = 30 + (.draw %% 7) - 3 + day / 10)
    },
    .package = "tidybayes"
  )

  p <- plot_ppc(mock_model, ndraws = 5)
  labs <- ggplot2::get_labs(p)
  expect_identical(labs$x, "severity_score")
  expect_identical(labs$y, "Density")
  expect_false(any(grepl("[^ -~]", plot_text(p))))
  expect_identical(p$layers[[2]]$aes_params$colour, "#E76F51")

  # Grayscale mode: black observed density, unless a color is given
  gray <- with_palette("grayscale", plot_ppc(mock_model, ndraws = 5))
  expect_identical(gray$layers[[2]]$aes_params$colour, "black")
  explicit <- with_palette(
    "grayscale",
    plot_ppc(mock_model, ndraws = 5, accent_color = "red")
  )
  expect_identical(explicit$layers[[2]]$aes_params$colour, "red")
})

test_that("plot_ppc() drops NA outcome rows from the observed density without a warning", {
  mock_data <- tibble::tibble(
    day = 1:20,
    severity_score = c(seq(20, 39, length.out = 17), NA, NA, NA)
  )
  mock_model <- stats::lm(severity_score ~ day, data = mock_data)

  local_mocked_bindings(
    add_predicted_draws = function(newdata, object, ..., ndraws = NULL) {
      tidyr::expand_grid(newdata, .draw = 1:5) |>
        dplyr::mutate(.prediction = seq(20, 39, length.out = dplyr::n()))
    },
    .package = "tidybayes"
  )
  local_mocked_bindings(
    get_data = function(x, ...) mock_data,
    .package = "insight"
  )

  p <- plot_ppc(mock_model, ndraws = 5)
  expect_equal(nrow(p$layers[[2]]$data), 17L)
  expect_false(anyNA(p$layers[[2]]$data$severity_score))
  expect_no_warning(ggplot2::ggplot_build(p))
})
