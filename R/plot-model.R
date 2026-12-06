#' Plot a posterior predictive check for a Bayesian model
#'
#' @description
#' Generates a density-based posterior predictive check (`ggplot2` object) for a
#' fitted Bayesian model (such as a `brmsfit` object). Extracts the underlying
#' model data and response variable via [insight::get_data()] and
#' [insight::find_response()], draws simulated outcome predictions from the
#' posterior predictive distribution via [tidybayes::add_predicted_draws()],
#' plots each draw as a semi-transparent density curve, and overlays the
#' empirical density of the observed outcome variable.
#'
#' For `brms` models with addition terms on the response side (e.g.,
#' `y | se(s)`, `y | trunc(ub = n)`, or `y | weights(w)`), the observed outcome
#' is the variable before the `|`. Multivariate models are not supported.
#'
#' By default, the predictions reuse each observed group (e.g., each patient)
#' together with its estimated group-level effect. Because a model with one
#' parameter per patient can hardly fail to reproduce the observed scores, this
#' check is lenient. With `new_levels = TRUE`, every group is instead replaced
#' by a new, previously unseen group whose group-level effect is drawn from the
#' estimated population distribution, which is a stricter test of the
#' distributional assumptions.
#'
#' Rows with a missing outcome (for example the incomplete rows of a model
#' with `mi()`) are dropped from the observed outcome density, so ggplot2 does
#' not warn about removed rows. The predictions still use all rows.
#'
#' If the model formula includes an autoregressive structure (e.g., `ar()` or
#' `arma()`), the outcome variable is automatically removed from the prediction
#' input data before calling [tidybayes::add_predicted_draws()] (accompanied by
#' an informational note), unless `keep_outcome = TRUE`.
#'
#' @param model A fitted Bayesian model object supported by `{insight}` and
#'   `{tidybayes}` (typically a `brmsfit` object).
#' @param ndraws A single positive integer specifying the number of posterior
#'   predictive draws to sample and plot, or `NULL` to use all available draws.
#'   Defaults to `300`.
#' @param alpha A single numeric value between `0` and `1` controlling the
#'   opacity of the individual posterior predictive draw density lines.
#'   Defaults to `0.2`.
#' @param accent_color A single character string specifying the color (hex code
#'   or R color name) of the empirical observed outcome density curve.
#'   Defaults to `"#E76F51"`, or to black when
#'   `options(peoplenotp.palette = "grayscale")`, see [peoplenotp_palettes].
#' @param linewidth A single positive numeric value specifying the line width of
#'   the empirical observed outcome density curve. Defaults to `2`.
#' @param keep_outcome A single logical flag (`TRUE` or `FALSE`). When `FALSE`
#'   (the default) and an autoregressive term (`ar()` or `arma()`) is detected
#'   in `model`, the observed outcome column is excluded from the model data
#'   before generating predicted draws, and an informational message is emitted.
#'   Set to `TRUE` to force keeping the outcome column in the prediction data.
#' @param new_levels A single logical flag (`TRUE` or `FALSE`). When `TRUE`,
#'   each level of every group-level (random-effect) grouping variable in the
#'   model data (e.g., `id` for `(1 | id)`) is relabeled to a new level, so
#'   that [tidybayes::add_predicted_draws()] simulates new groups with
#'   `allow_new_levels = TRUE` and `sample_new_levels = "gaussian"`. Group
#'   structure is preserved: rows that share a level in the data still share a
#'   level after relabeling. Requires a model with at least one grouping
#'   variable and is supported for `brmsfit` objects only. Defaults to `FALSE`.
#'
#' @return A [ggplot2::ggplot()] object displaying the posterior predictive
#'   density draws alongside the observed outcome density.
#'
#' @family plots
#'
#' @examples
#' # Needs a fitted model, which takes too long to sample in a help example
#' \dontrun{
#' library(brms)
#' data(misophonia)
#'
#' fit <- brm(
#'   severity_score ~ day * phase + ar(time = day),
#'   data = misophonia
#' )
#'
#' plot_ppc(fit, ndraws = 300)
#'
#' # Stricter check: simulate new groups from the population distribution
#' fit_ml <- brm(severity_score ~ day + (1 | id), data = my_data)
#' plot_ppc(fit_ml, new_levels = TRUE)
#' }
#'
#' @export
plot_ppc <- function(
  model,
  ndraws = 300,
  alpha = 0.2,
  accent_color = "#E76F51",
  linewidth = 2,
  keep_outcome = FALSE,
  new_levels = FALSE
) {
  if (!insight::is_model(model)) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg model} must be a valid fitted model object supported by {.pkg insight}.",
        "i" = "Received an object of class {.cls {class(model)}}."
      ),
      class = error_class("bad_model")
    )
  }

  if (
    !is.null(ndraws) &&
      (!is.numeric(ndraws) ||
        length(ndraws) != 1L ||
        is.na(ndraws) ||
        is.infinite(ndraws) ||
        ndraws < 1 ||
        ndraws != trunc(ndraws))
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg ndraws} must be a single positive integer or {.code NULL}.",
        "i" = "Received {.val {ndraws}}."
      ),
      class = error_class("bad_ndraws")
    )
  }

  check_alpha(alpha, "alpha")

  if (
    !is.character(accent_color) ||
      length(accent_color) != 1L ||
      is.na(accent_color) ||
      !nzchar(accent_color)
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg accent_color} must be a single non-empty character string.",
        "i" = "Received {.val {accent_color}}."
      ),
      class = error_class("bad_accent_color")
    )
  }

  check_linewidth(linewidth)

  check_flag(keep_outcome, "keep_outcome")

  check_flag(new_levels, "new_levels")

  model_data <- insight::get_data(model, verbose = FALSE)
  outcome_col <- resolve_outcome_column(model)

  if (
    is.null(outcome_col) ||
      !is.data.frame(model_data) ||
      !outcome_col %in% names(model_data)
  ) {
    cli::cli_abort(
      c(
        "x" = "Could not extract the outcome variable or data from {.arg model}."
      ),
      class = error_class("missing_outcome")
    )
  }

  pred_data <- model_data
  if (has_ar_structure(model) && !keep_outcome) {
    cli::cli_inform(
      c(
        "i" = "Autoregressive structure detected in {.arg model}: removing outcome column {.field {outcome_col}} before drawing predictions.",
        "i" = "Set {.code keep_outcome = TRUE} to include the outcome column when predicting."
      ),
      class = "peoplenotp_message_ar_outcome_removed"
    )
    pred_data <- dplyr::select(pred_data, -dplyr::all_of(outcome_col))
  }

  predict_args <- list()
  if (new_levels) {
    group_cols <- intersect(
      insight::find_random(model, flatten = TRUE),
      names(pred_data)
    )

    if (length(group_cols) == 0L) {
      cli::cli_abort(
        c(
          "x" = "{.code new_levels = TRUE} requires a model with at least one group-level grouping variable.",
          "i" = "No grouping variable such as {.code (1 | id)} was found in {.arg model}."
        ),
        class = error_class("no_grouping_variable")
      )
    }

    pred_data <- relabel_group_levels(pred_data, group_cols)
    predict_args <- list(
      allow_new_levels = TRUE,
      sample_new_levels = "gaussian"
    )
  }

  pred_draws <- rlang::exec(
    tidybayes::add_predicted_draws,
    pred_data,
    model,
    ndraws = ndraws,
    !!!predict_args
  )

  if (missing(accent_color) && is_grayscale()) {
    accent_color <- "black"
  }

  ggplot2::ggplot(pred_draws, ggplot2::aes(x = .prediction)) +
    ggplot2::geom_line(
      stat = "density",
      ggplot2::aes(group = .draw),
      alpha = alpha
    ) +
    ggplot2::geom_density(
      data = model_data[!is.na(model_data[[outcome_col]]), , drop = FALSE],
      ggplot2::aes(x = .data[[outcome_col]]),
      color = accent_color,
      linewidth = linewidth
    ) +
    ggplot2::labs(x = outcome_col, y = "Density")
}

#' Identify the single outcome column of a model
#'
#' For `brms` models with addition terms such as `y | se(s)` or
#' `y | weights(w)`, [insight::find_response()] returns the outcome followed by
#' the variables used in the addition terms. Only the outcome is needed here.
#'
#' @param model A fitted model object.
#' @return A single character string, or `NULL` if no response was found.
#' @noRd
resolve_outcome_column <- function(model, call = rlang::caller_env()) {
  if (isTRUE(insight::is_multivariate(model))) {
    cli::cli_abort(
      c(
        "x" = "{.fn plot_ppc} does not support multivariate models.",
        "i" = "Fit and check each response separately."
      ),
      class = error_class("multivariate_model"),
      call = call
    )
  }

  response <- insight::find_response(model, combine = TRUE)
  if (length(response) == 0L) {
    return(NULL)
  }

  response[[1L]]
}

#' Replace every level of the grouping variables with a new, unseen level
#'
#' Rows that share a level before relabeling share a level afterwards, so the
#' group structure of the data (e.g., repeated measurements per patient) is
#' preserved. The new labels cannot coincide with observed levels.
#'
#' @param data A data frame.
#' @param group_cols Character vector of grouping column names in `data`.
#' @return `data` with the grouping columns replaced by character labels.
#' @noRd
relabel_group_levels <- function(data, group_cols) {
  for (col in group_cols) {
    levels_in_data <- unique(as.character(data[[col]]))
    data[[col]] <- paste0(
      "new_level_",
      match(as.character(data[[col]]), levels_in_data)
    )
  }
  data
}

#' Detect whether a model contains an autoregressive structure via `{insight}`
#'
#' @param model A fitted model object.
#' @return A single logical (`TRUE` or `FALSE`).
#' @noRd
has_ar_structure <- function(model) {
  formulas <- insight::find_formula(model, verbose = FALSE)
  if (is.null(formulas)) {
    return(FALSE)
  }

  ar_fns <- c("ar", "arma", "cor_ar", "cor_arma")
  formula_names <- unlist(
    lapply(formulas, function(f) {
      if (inherits(f, "formula")) {
        c(all.names(f), all.names(attr(f, "autocor")))
      } else {
        character(0L)
      }
    }),
    use.names = FALSE
  )

  any(ar_fns %in% formula_names)
}

#' Plot MCMC trace plots for key structural parameters of a Bayesian model
#'
#' @description
#' Generates faceted MCMC trace plots for a fitted Bayesian model (such as a
#' `brmsfit` object) while omitting individual-level random effect trajectories
#' (`r_*`) by default for visual clarity.
#'
#' When `regex = NULL` (the default), parameters are organized into distinct
#' structural groups controlled by logical flags:
#' - `fixed`: Population-level (fixed) effects (`^b_`)
#' - `sd`: Group-level standard deviations (`^sd_`)
#' - `sigma`: Residual or distributional scale parameters (`^sigma`)
#' - `ar`: Autoregressive parameters (`^(ar(\\[|$)|cor_ar)`)
#'
#' Any enabled group that is present in `model` receives its own faceted
#' `ggplot2` trace plot section, and all active sections are combined into a
#' unified layout with a shared chain legend via [patchwork::wrap_plots()].
#' Groups that are not present in `model` (e.g., `sd` in a non-hierarchical
#' model or `ar` in a model without autocorrelation) are silently skipped.
#'
#' Supplying a custom regular expression via `regex` overrides the four logical
#' flags and creates a single faceted trace plot for all matching parameters.
#'
#' @param model A fitted Bayesian model object supported by `{insight}` and
#'   `{tidybayes}` (typically a `brmsfit` object).
#' @param fixed A single logical flag (`TRUE` or `FALSE`). If `TRUE` (the
#'   default), includes population-level effects matching `"^b_"`.
#' @param sd A single logical flag (`TRUE` or `FALSE`). If `TRUE` (the default),
#'   includes group-level standard deviations matching `"^sd_"`.
#' @param sigma A single logical flag (`TRUE` or `FALSE`). If `TRUE` (the
#'   default), includes residual scale parameters matching `"^sigma"`.
#' @param ar A single logical flag (`TRUE` or `FALSE`). If `TRUE` (the default),
#'   includes autoregressive parameters matching `"^(ar(\\[|$)|cor_ar)"`.
#' @param regex An optional single character string specifying a custom regular
#'   expression to select model parameters, or `NULL` (the default) to use the
#'   `fixed`, `sd`, `sigma`, and `ar` flags. When provided, `regex` overrides
#'   the individual logical flags.
#' @param alpha A single numeric value between `0` and `1` controlling the
#'   opacity of the trace lines. Defaults to `1`.
#' @param linewidth A single positive numeric value specifying the line width of
#'   the trace lines. Defaults to `0.5`.
#' @param scales A single character string passed to [ggplot2::facet_wrap()]
#'   controlling axis scaling across facets. Must be one of `"free_y"` (the
#'   default), `"fixed"`, `"free_x"`, or `"free"`.
#' @param facet_ncol An optional single positive integer passed to the `ncol`
#'   argument of [ggplot2::facet_wrap()] within each parameter section, or
#'   `NULL` (the default) for automatic facet grid dimensions.
#' @param patchwork_ncol An optional single positive integer passed to the
#'   `ncol` argument of [patchwork::wrap_plots()] to control how parameter
#'   sections are arranged, or `NULL`. Defaults to `1` (vertical stacking).
#'
#' @return A `patchwork` / `ggplot` object displaying the MCMC trace plots for
#'   the selected model parameters.
#'
#' @family plots
#'
#' @examples
#' # Needs a fitted model, which takes too long to sample in a help example
#' \dontrun{
#' library(brms)
#' data(misophonia)
#'
#' fit <- brm(
#'   severity_score ~ day * phase + ar(time = day),
#'   data = misophonia
#' )
#'
#' # Default: fixed effects, SDs, sigma, and AR stacked in sections
#' plot_trace(fit)
#'
#' # Only fixed effects and sigma, with custom styling
#' plot_trace(fit, sd = FALSE, ar = FALSE, alpha = 0.7, facet_ncol = 2)
#'
#' # Custom regex override
#' plot_trace(fit, regex = "^b_.*")
#' }
#'
#' @export
plot_trace <- function(
  model,
  fixed = TRUE,
  sd = TRUE,
  sigma = TRUE,
  ar = TRUE,
  regex = NULL,
  alpha = 1,
  linewidth = 0.5,
  scales = "free_y",
  facet_ncol = NULL,
  patchwork_ncol = 1
) {
  if (!insight::is_model(model)) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg model} must be a valid fitted model object supported by {.pkg insight}.",
        "i" = "Received an object of class {.cls {class(model)}}."
      ),
      class = error_class("bad_model")
    )
  }

  check_flag(fixed, "fixed")
  check_flag(sd, "sd")
  check_flag(sigma, "sigma")
  check_flag(ar, "ar")

  if (
    !is.null(regex) &&
      (!is.character(regex) ||
        length(regex) != 1L ||
        is.na(regex) ||
        !nzchar(regex))
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg regex} must be a single non-empty character string or {.code NULL}.",
        "i" = "Received {.val {regex}}."
      ),
      class = error_class("bad_regex")
    )
  }

  check_alpha(alpha, "alpha")

  check_linewidth(linewidth)

  allowed_scales <- c("free_y", "fixed", "free_x", "free")
  if (
    !is.character(scales) ||
      length(scales) != 1L ||
      is.na(scales) ||
      !scales %in% allowed_scales
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg scales} must be one of {.or {.val {allowed_scales}}}.",
        "i" = "Received {.val {scales}}."
      ),
      class = error_class("bad_scales")
    )
  }

  validate_positive_int_or_null(facet_ncol, "facet_ncol")
  validate_positive_int_or_null(patchwork_ncol, "patchwork_ncol")

  if (is.null(regex) && !any(c(fixed, sd, sigma, ar))) {
    cli::cli_abort(
      c(
        "x" = "At least one parameter group ({.arg fixed}, {.arg sd}, {.arg sigma}, or {.arg ar}) must be {.code TRUE} when {.arg regex} is {.code NULL}.",
        "i" = "Enable at least one parameter flag or provide a custom {.arg regex}."
      ),
      class = error_class("no_parameter_groups")
    )
  }

  all_vars <- tidybayes::get_variables(model)

  if (!is.null(regex)) {
    active_patterns <- stats::setNames(
      regex,
      "custom"
    )
  } else {
    group_patterns <- c(
      fixed = "^b_.*",
      sd = "^sd_.*",
      sigma = "^sigma",
      ar = "^(ar(\\[|$)|cor_ar)"
    )
    enabled_flags <- c(
      fixed = fixed,
      sd = sd,
      sigma = sigma,
      ar = ar
    )
    active_patterns <- group_patterns[enabled_flags]
  }

  matched_vars <- lapply(active_patterns, function(pat) {
    grep(pat, all_vars, value = TRUE)
  })
  matched_vars <- matched_vars[lengths(matched_vars) > 0L]

  if (length(matched_vars) == 0L) {
    cli::cli_abort(
      c(
        "x" = "No variables in {.arg model} matched the requested parameter selection ({.val {unname(active_patterns)}}).",
        "i" = "Available variables include: {.val {utils::head(all_vars, 10)}}."
      ),
      class = error_class("no_matching_variables")
    )
  }

  draws <- tidybayes::tidy_draws(model)

  # Repeating the x title in every section wastes height: with a known number
  # of columns it appears only under the last row of sections
  n_sections <- length(matched_vars)
  last_row_from <- if (is.null(patchwork_ncol)) {
    1L
  } else {
    (ceiling(n_sections / patchwork_ncol) - 1L) * patchwork_ncol + 1L
  }
  plot_list <- lapply(seq_len(n_sections), function(i) {
    build_single_traceplot(
      draws = draws,
      vars = matched_vars[[i]],
      alpha = alpha,
      linewidth = linewidth,
      scales = scales,
      facet_ncol = facet_ncol,
      x_title = i >= last_row_from
    )
  })

  patchwork::wrap_plots(
    plot_list,
    ncol = patchwork_ncol,
    guides = "collect"
  )
}

#' Build a single faceted trace plot for a set of variables
#'
#' Variables are selected by their full names from the wide draws of
#' [tidybayes::tidy_draws()]. `tidybayes::gather_draws()` is not used because
#' its specification parser splits names such as `ar[1]` into a variable and
#' an index, so regular expressions on the full name never match.
#'
#' @param draws Wide draws tibble from [tidybayes::tidy_draws()].
#' @param vars Character vector of full variable names in `draws`.
#' @param alpha Line opacity.
#' @param linewidth Line width.
#' @param scales Facet scales option.
#' @param facet_ncol Facet column count or `NULL`.
#' @param x_title Whether the x-axis title is shown.
#' @return A `ggplot` object.
#' @noRd
build_single_traceplot <- function(
  draws,
  vars,
  alpha,
  linewidth,
  scales,
  facet_ncol,
  x_title = TRUE
) {
  long <- tidyr::pivot_longer(
    dplyr::select(draws, .chain, .iteration, dplyr::all_of(vars)),
    cols = dplyr::all_of(vars),
    names_to = ".variable",
    values_to = ".value"
  )

  p <- ggplot2::ggplot(long, ggplot2::aes(x = .iteration, y = .value)) +
    ggplot2::geom_line(
      ggplot2::aes(color = factor(.chain), group = .chain),
      alpha = alpha,
      linewidth = linewidth
    ) +
    ggplot2::facet_wrap(
      ~.variable,
      scales = scales,
      ncol = facet_ncol
    ) +
    # Few y ticks: the panels are small at 6.5 inches
    ggplot2::scale_y_continuous(breaks = scales::breaks_pretty(n = 3)) +
    ggplot2::labs(
      x = if (x_title) "Iteration",
      y = "Value",
      color = "Chain"
    )

  if (is_grayscale()) {
    p <- p + ggplot2::scale_color_grey(start = 0.1, end = 0.7)
  }
  p
}
