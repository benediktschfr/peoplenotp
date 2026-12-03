# Draws with real brms variable names. tidybayes::get_variables() and
# tidybayes::tidy_draws() run unmocked on this data frame, so the variable
# selection is tested on names such as `ar[1]` and `r_id[1,Intercept]`. Only
# insight::is_model() is mocked, because a data frame is not a model.
make_trace_draws <- function(vars, n_chain = 2L, n_iter = 20L) {
  set.seed(5310)
  draws <- tibble::tibble(
    .chain = rep(seq_len(n_chain), each = n_iter),
    .iteration = rep(seq_len(n_iter), times = n_chain),
    .draw = seq_len(n_chain * n_iter)
  )
  for (v in vars) {
    draws[[v]] <- stats::rnorm(nrow(draws))
  }
  draws
}

brms_vars <- c(
  "b_Intercept",
  "b_day",
  "sd_id__Intercept",
  "sigma",
  "ar[1]",
  "r_id[1,Intercept]",
  "r_id[2,Intercept]",
  "lprior",
  "lp__"
)

section_vars <- function(p) {
  plots <- c(p$patches$plots, list(p))
  lapply(plots, function(pl) sort(unique(pl$data$.variable), method = "radix"))
}

test_that("plot_trace() selects full variable names, including ar[1], per section", {
  draws <- make_trace_draws(brms_vars)
  local_mocked_bindings(is_model = function(x) TRUE, .package = "insight")

  p <- plot_trace(
    draws,
    alpha = 0.7,
    linewidth = 0.8,
    scales = "free",
    facet_ncol = 2,
    patchwork_ncol = 1
  )

  expect_s3_class(p, "patchwork")
  expect_s3_class(p, "ggplot")
  expect_identical(
    section_vars(p),
    list(
      c("b_Intercept", "b_day"),
      "sd_id__Intercept",
      "sigma",
      "ar[1]"
    )
  )
  # Random effects and sampler quantities are never plotted by default
  expect_false(any(grepl("^(r_|lp)", unlist(section_vars(p)))))
  expect_equal(p$layers[[1]]$aes_params$alpha, 0.7)
  expect_equal(p$layers[[1]]$aes_params$linewidth, 0.8)
  expect_equal(p$facet$params$ncol, 2)
  expect_identical(nrow(p$data), 40L)
  expect_no_error(ggplot2::ggplotGrob(p[[1]]))
})

test_that("plot_trace() silently skips enabled parameter groups that do not exist in the model", {
  draws <- make_trace_draws(c("b_Intercept", "b_day", "sigma", "lp__"))
  local_mocked_bindings(is_model = function(x) TRUE, .package = "insight")

  p <- plot_trace(draws)

  expect_s3_class(p, "patchwork")
  expect_identical(
    section_vars(p),
    list(c("b_Intercept", "b_day"), "sigma")
  )
})

test_that("plot_trace() respects individual boolean flags and custom regex override", {
  draws <- make_trace_draws(brms_vars)
  local_mocked_bindings(is_model = function(x) TRUE, .package = "insight")

  p_flags <- plot_trace(draws, fixed = FALSE, sd = FALSE, sigma = FALSE)
  expect_s3_class(p_flags, "patchwork")
  expect_identical(section_vars(p_flags), list("ar[1]"))

  p_regex <- plot_trace(
    draws,
    fixed = FALSE,
    sd = FALSE,
    sigma = FALSE,
    ar = FALSE,
    regex = "^(b_day|sigma)$"
  )
  expect_s3_class(p_regex, "patchwork")
  expect_identical(section_vars(p_regex), list(c("b_day", "sigma")))

  p_bracket <- plot_trace(draws, regex = "^r_id\\[1,")
  expect_identical(section_vars(p_bracket), list("r_id[1,Intercept]"))
})

test_that("plot_trace() validates arguments and throws informative cli errors", {
  mock_data <- tibble::tibble(
    day = 1:10,
    severity_score = stats::rnorm(10)
  )
  valid_model <- stats::lm(severity_score ~ day, data = mock_data)

  local_mocked_bindings(
    get_variables = function(model, ...) {
      c("b_Intercept", "sigma")
    },
    .package = "tidybayes"
  )

  expect_error(
    plot_trace("not_a_model"),
    class = "peoplenotp_error_bad_model"
  )

  expect_error(
    plot_trace(valid_model, fixed = "yes"),
    class = "peoplenotp_error_bad_flag"
  )

  expect_error(
    plot_trace(valid_model, sd = NA),
    class = "peoplenotp_error_bad_flag"
  )

  expect_error(
    plot_trace(
      valid_model,
      fixed = FALSE,
      sd = FALSE,
      sigma = FALSE,
      ar = FALSE
    ),
    class = "peoplenotp_error_no_parameter_groups"
  )

  expect_error(
    plot_trace(valid_model, regex = ""),
    class = "peoplenotp_error_bad_regex"
  )

  expect_error(
    plot_trace(valid_model, alpha = -0.1),
    class = "peoplenotp_error_bad_alpha"
  )

  expect_error(
    plot_trace(valid_model, linewidth = 0),
    class = "peoplenotp_error_bad_linewidth"
  )

  expect_error(
    plot_trace(valid_model, scales = "invalid_scale"),
    class = "peoplenotp_error_bad_scales"
  )

  expect_error(
    plot_trace(valid_model, facet_ncol = 0),
    class = "peoplenotp_error_bad_ncol"
  )

  expect_error(
    plot_trace(valid_model, patchwork_ncol = 1.5),
    class = "peoplenotp_error_bad_ncol"
  )

  expect_error(
    plot_trace(valid_model, regex = "^nonexistent_param_"),
    class = "peoplenotp_error_no_matching_variables"
  )
})

test_that("plot_trace() shows the x title only under the last row of sections", {
  draws <- make_trace_draws(brms_vars)
  local_mocked_bindings(is_model = function(x) TRUE, .package = "insight")

  x_titles <- function(p) {
    vapply(
      c(p$patches$plots, list(p)),
      function(pl) ggplot2::get_labs(pl)$x %||% NA_character_,
      character(1)
    )
  }
  y_titles <- function(p) {
    vapply(
      c(p$patches$plots, list(p)),
      function(pl) ggplot2::get_labs(pl)$y,
      character(1)
    )
  }

  # Four sections stacked: only the bottom one carries "Iteration"
  one_column <- plot_trace(draws)
  expect_identical(x_titles(one_column), c(NA, NA, NA, "Iteration"))
  expect_identical(y_titles(one_column), rep("Value", 4))
  expect_identical(ggplot2::get_labs(one_column)$colour, "Chain")

  # Two columns: the last row holds sections 3 and 4
  expect_identical(
    x_titles(plot_trace(draws, patchwork_ncol = 2)),
    c(NA, NA, "Iteration", "Iteration")
  )

  # Unknown layout: every section keeps its title
  expect_identical(
    x_titles(plot_trace(draws, patchwork_ncol = NULL)),
    rep("Iteration", 4)
  )
})

test_that("plot_trace() colors chains in grays in grayscale mode", {
  draws <- make_trace_draws(brms_vars)
  local_mocked_bindings(is_model = function(x) TRUE, .package = "insight")

  default <- plot_trace(draws)
  expect_null(default$scales$get_scales("colour"))

  gray <- with_palette("grayscale", plot_trace(draws))
  sections <- c(gray$patches$plots, list(gray))
  for (section in sections) {
    scale <- section$scales$get_scales("colour")
    expect_s3_class(scale, "ScaleDiscrete")
    colors <- scale$palette(2)
    rgb <- grDevices::col2rgb(colors)
    expect_true(all(rgb["red", ] == rgb["green", ] & rgb["green", ] == rgb["blue", ]))
  }
})
