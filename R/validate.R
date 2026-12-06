#' Validate a `palette` argument
#'
#' @param palette Palette name.
#'
#' @return `palette`, invisibly.
#' @noRd
check_palette <- function(palette, call = rlang::caller_env()) {
  if (
    !is.character(palette) ||
      length(palette) != 1L ||
      is.na(palette) ||
      !palette %in% unlist(palette_options(), use.names = FALSE)
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg palette} must be a valid {.pkg rcartocolor} palette, {.pkg viridisLite} option, or a palette in {.code custom_palettes}.",
        "i" = "Received {.val {palette}}."
      ),
      class = error_class("bad_palette"),
      call = call
    )
  }
  invisible(palette)
}

#' Resolve an unquoted or string column selector against a data frame
#'
#' @param data A data frame.
#' @param col_quo Quosure capturing the column argument.
#'
#' @return Single character string column name.
#' @noRd
resolve_id_column <- function(data, id_quo, id_missing = FALSE, call = rlang::caller_env()) {
  if (rlang::quo_is_null(id_quo)) {
    return(NULL)
  }
  if (id_missing && !"id" %in% names(data)) {
    cli::cli_abort(
      c(
        "x" = "No {.arg id} was supplied and {.arg data} has no column named {.code id}.",
        "i" = "Supply the individual identifier, e.g. {.code id = patient}.",
        "i" = "For single-case data (one individual), use {.code id = NULL}."
      ),
      class = error_class("missing_column"),
      call = call
    )
  }
  resolve_column_name(data, id_quo)
}

resolve_column_name <- function(data, col_quo, call = rlang::caller_env()) {
  expr <- rlang::quo_get_expr(col_quo)
  col_name <- if (is.character(expr) && length(expr) == 1L) {
    expr
  } else if (is.symbol(expr)) {
    rlang::as_string(expr)
  } else {
    rlang::as_label(col_quo)
  }

  if (!col_name %in% names(data)) {
    cli::cli_abort(
      c(
        "x" = "Column {.code {col_name}} was not found in {.arg data}.",
        "i" = "Available columns: {.val {names(data)}}."
      ),
      class = error_class("missing_column"),
      call = call
    )
  }

  col_name
}

#' Resolve `.by` grouping columns
#'
#' @param data Original input data frame.
#' @param ungrouped_data Ungrouped input data frame.
#' @param by_quo Quosure for `.by`.
#' @param id_name Resolved individual ID column name.
#'
#' @return Character vector of additional grouping column names.
#' @noRd
resolve_group_columns <- function(data, ungrouped_data, by_quo, id_name, call = rlang::caller_env()) {
  if (!rlang::quo_is_null(by_quo)) {
    selected <- tryCatch(
      names(dplyr::select(ungrouped_data[0, , drop = FALSE], !!by_quo)),
      error = function(cnd) {
        cli::cli_abort(
          c(
            "x" = "Grouping column(s) {.code {rlang::as_label(by_quo)}} not found in {.arg data}.",
            "i" = "Available columns: {.val {names(ungrouped_data)}}."
          ),
          class = error_class("missing_column"),
          call = call,
          parent = cnd
        )
      }
    )
    return(setdiff(selected, c(id_name, ".row")))
  }

  character(0)
}

resolve_value_columns <- function(ungrouped_data, values_quo, call = rlang::caller_env()) {
  selected <- tryCatch(
    names(dplyr::select(ungrouped_data[0, , drop = FALSE], !!values_quo)),
    error = function(cnd) {
      cli::cli_abort(
        c(
          "x" = "Outcome column(s) {.code {rlang::as_label(values_quo)}} not found in {.arg data}.",
          "i" = "Available columns: {.val {names(ungrouped_data)}}."
        ),
        class = error_class("missing_column"),
        call = call,
        parent = cnd
      )
    }
  )

  if (length(selected) < 2L) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg values} must select at least 2 outcome columns (selected {length(selected)}).",
        "i" = "Use {.fn individual_certainty} for single-outcome analyses."
      ),
      class = error_class("bad_values"),
      call = call
    )
  }

  selected
}

resolve_joint_better_is <- function(better_is, value_names, call = rlang::caller_env()) {
  k <- length(value_names)
  if (
    !is.character(better_is) ||
      !(length(better_is) %in% c(1L, k)) ||
      any(is.na(better_is)) ||
      !all(better_is %in% c("lower", "higher"))
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg better_is} must be {.val lower} or {.val higher} (length 1 or length {k} matching {.arg values}).",
        "i" = "Received {.val {better_is}}."
      ),
      class = error_class("bad_better_is"),
      call = call
    )
  }

  if (length(better_is) == 1L) {
    out <- rep(better_is, k)
    names(out) <- value_names
    return(out)
  }

  if (!is.null(names(better_is)) && all(value_names %in% names(better_is))) {
    better_is <- better_is[value_names]
  } else {
    names(better_is) <- value_names
  }

  better_is
}

resolve_outcomes_select <- function(value_cols, outcomes_select = NULL, call = rlang::caller_env()) {
  if (is.null(outcomes_select)) {
    return(value_cols[1:2])
  }

  if (
    is.character(outcomes_select) &&
      length(outcomes_select) == 2L &&
      !any(is.na(outcomes_select)) &&
      all(outcomes_select %in% value_cols) &&
      outcomes_select[[1]] != outcomes_select[[2]]
  ) {
    return(outcomes_select)
  }

  if (
    is.numeric(outcomes_select) &&
      length(outcomes_select) == 2L &&
      !any(is.na(outcomes_select)) &&
      all(outcomes_select %in% seq_along(value_cols)) &&
      outcomes_select[[1]] != outcomes_select[[2]]
  ) {
    return(value_cols[as.integer(outcomes_select)])
  }

  cli::cli_abort(
    c(
      "x" = "Argument {.arg outcomes_select} must specify 2 distinct outcomes from {.val {value_cols}}.",
      "i" = "Received {.val {outcomes_select}}."
    ),
    class = error_class("bad_outcomes_select"),
    call = call
  )
}

#' Validate that an input is a `pnp_cohort_certainty` object
#'
#' @param x Object to validate.
#'
#' @return Invisibly returns `TRUE` or aborts with class
#'   `"peoplenotp_error_bad_object"`.
#' @noRd
validate_cohort_object <- function(x, call = rlang::caller_env()) {
  if (!inherits(x, "pnp_cohort_certainty")) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg x} must be a {.cls pnp_cohort_certainty} object.",
        "i" = "Received an object of class {.cls {class(x)}}."
      ),
      class = error_class("bad_object"),
      call = call
    )
  }
  invisible(TRUE)
}

#' Validate that an input is a `peoplenotp` certainty S3 object
#'
#' @param x Object to validate.
#'
#' @return Invisibly returns `TRUE` or aborts with class
#'   `"peoplenotp_error_bad_object"`.
#' @noRd
validate_certainty_object <- function(x, call = rlang::caller_env()) {
  if (
    !inherits(
      x,
      c("pnp_individual_certainty", "pnp_joint_certainty")
    )
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg x} must be a {.cls pnp_individual_certainty} or {.cls pnp_joint_certainty} object.",
        "i" = "Received an object of class {.cls {class(x)}}."
      ),
      class = error_class("bad_object"),
      call = call
    )
  }
  invisible(TRUE)
}

#' Error classes for `cli::cli_abort()`
#'
#' Every error raised by the package carries a specific class
#' (`peoplenotp_error_<type>`) and the shared parent class `peoplenotp_error`.
#'
#' @param type Error type, e.g. `"bad_mid"`.
#'
#' @return Character vector of length 2.
#' @noRd
error_class <- function(type) {
  if (!type %in% names(error_types)) {
    stop("Internal error: unregistered error type '", type, "'.", call. = FALSE)
  }
  c(paste0("peoplenotp_error_", type), "peoplenotp_error")
}

#' Registry of all error types raised by the package
#'
#' Every `cli::cli_abort()` call uses `error_class(<type>)` with a type from
#' this list, so the full set of error classes is defined here and nowhere
#' else. Each error has the class `peoplenotp_error_<type>` and the parent
#' class `peoplenotp_error`.
#'
#' @noRd
error_types <- c(
  # Input data and columns
  bad_data = "`data` is not a data frame.",
  missing_column = "A selected column (or the default `id`/`.draw`) is not in `data`.",
  bad_column_type = "A value column is not numeric.",
  missing_values = "Missing values in value, id, draw, or `.by` columns.",
  duplicate_draws = "More than one row per individual and draw (within `.by`).",
  unequal_draws = "Individuals within a `.by` group have different numbers of draws.",
  single_individual = "`cohort_certainty()` needs at least two individuals per group.",
  bad_values = "`values` in `joint_certainty()` or `cohort_certainty()` selects fewer than two columns.",
  ambiguous_value = "`cohort_certainty()` got both `value` and `values`.",
  # Clinical arguments
  bad_mid = "Invalid `mid` specification.",
  bad_better_is = "`better_is` missing or not \"lower\"/\"higher\".",
  bad_ci = "`ci` not strictly between 0 and 1.",
  # Result objects and selection
  bad_object = "Object of the wrong class passed to an extractor or method.",
  bad_mid_select = "`mid_select` does not match a computed MID value or label.",
  bad_outcomes_select = "`outcomes_select` does not name two distinct outcomes.",
  bad_format = "`format` in `print()` is not \"both\", \"count\", or \"prop\".",
  bad_digits = "`digits` is not a named vector with `estimate` and/or `percent`.",
  # Plot arguments
  bad_type = "Unknown plot `type`.",
  bad_direction = "Unknown sensitivity `direction`.",
  bad_plot_argument = "Unknown, removed, or unnamed argument in `...` of a plot method.",
  bad_palette_mode = "`options(peoplenotp.palette)` is not \"default\" or \"grayscale\".",
  bad_color_by = "Unknown `color_by` variable.",
  bad_palette = "Unknown `palette`.",
  bad_thresholds = "`thresholds` not in (0, 1].",
  bad_alpha = "Opacity not in [0, 1].",
  bad_flag = "Logical flag that is not a single `TRUE`/`FALSE`.",
  bad_probs = "`probs` of the summary geom not five increasing probabilities.",
  bad_size = "Negative size argument of the summary geom.",
  bad_linewidth = "`linewidth` not a single positive number.",
  bad_accent_color = "`accent_color` not a single non-empty string.",
  bad_ncol = "Column count not a single positive integer or `NULL`.",
  bad_scales = "Unknown facet `scales` option.",
  bad_regex = "`regex` not a single non-empty string or `NULL`.",
  missing_range = "Neither `x_range` nor `y_range` supplied to a ROPE geom.",
  # Model diagnostics
  bad_model = "`model` is not a fitted model supported by insight.",
  bad_ndraws = "`ndraws` not a single positive integer or `NULL`.",
  missing_outcome = "The outcome variable could not be extracted from `model`.",
  multivariate_model = "Multivariate models are not supported by `plot_ppc()`.",
  no_grouping_variable = "`new_levels = TRUE` without a group-level term.",
  no_parameter_groups = "All parameter groups of `plot_trace()` switched off.",
  no_matching_variables = "No model variable matches the requested parameters."
)

#' Validate a single logical flag
#'
#' @param x Value to check.
#' @param arg Argument name (for the message).
#' @param call Environment reported as the error call.
#' @noRd
check_flag <- function(x, arg, call = rlang::caller_env()) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg {arg}} must be a single non-missing logical value (`TRUE` or `FALSE`).",
        "i" = "Received {.val {x}}."
      ),
      class = error_class("bad_flag"),
      call = call
    )
  }
  invisible(x)
}

#' Validate an opacity value in `[0, 1]`
#' @noRd
check_alpha <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 || x > 1) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg {arg}} must be a single numeric value between 0 and 1.",
        "i" = "Received {.val {x}}."
      ),
      class = error_class("bad_alpha"),
      call = call
    )
  }
  invisible(x)
}

#' Validate a credible interval width strictly between 0 and 1
#' @noRd
check_ci <- function(ci, call = rlang::caller_env()) {
  if (!is.numeric(ci) || length(ci) != 1L || is.na(ci) || ci <= 0 || ci >= 1) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg ci} must be a single numeric value strictly between 0 and 1.",
        "i" = "Received {.val {ci}}."
      ),
      class = error_class("bad_ci"),
      call = call
    )
  }
  invisible(ci)
}

#' Validate probability thresholds in `(0, 1]`
#' @noRd
check_thresholds <- function(thresholds, call = rlang::caller_env()) {
  if (
    !is.numeric(thresholds) ||
      length(thresholds) == 0L ||
      any(is.na(thresholds)) ||
      any(thresholds <= 0) ||
      any(thresholds > 1)
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg thresholds} must be a numeric vector with values strictly between 0 and 1 (`(0, 1]`).",
        "i" = "Received {.val {thresholds}}."
      ),
      class = error_class("bad_thresholds"),
      call = call
    )
  }
  invisible(thresholds)
}

#' Validate a single positive line width
#' @noRd
check_linewidth <- function(linewidth, call = rlang::caller_env()) {
  if (
    !is.numeric(linewidth) ||
      length(linewidth) != 1L ||
      is.na(linewidth) ||
      is.infinite(linewidth) ||
      linewidth <= 0
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg linewidth} must be a single positive numeric value.",
        "i" = "Received {.val {linewidth}}."
      ),
      class = error_class("bad_linewidth"),
      call = call
    )
  }
  invisible(linewidth)
}

#' Abort when a required `better_is` argument was not supplied
#'
#' @param fn Name of the calling function (for the message).
#' @noRd
abort_missing_better_is <- function(fn, call = rlang::caller_env()) {
  cli::cli_abort(
    c(
      "x" = "Argument {.arg better_is} is required in {.fn {fn}}.",
      "i" = "Use {.val lower} when lower values mean improvement (e.g. symptom scores) and {.val higher} when higher values do."
    ),
    class = error_class("bad_better_is"),
    call = call
  )
}

#' Resolve and validate a scalar `better_is` argument
#'
#' @param better_is User-supplied `better_is` argument.
#'
#' @return `"lower"` or `"higher"`.
#' @noRd
check_single_better_is <- function(better_is, call = rlang::caller_env()) {
  if (
    !is.character(better_is) ||
      length(better_is) != 1L ||
      is.na(better_is) ||
      !better_is %in% c("lower", "higher")
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg better_is} must be either {.val lower} or {.val higher}.",
        "i" = "Received {.val {better_is}}."
      ),
      class = error_class("bad_better_is"),
      call = call
    )
  }

  better_is
}

#' Validate the draw structure of a posterior draws data frame
#'
#' Single source of truth for the draw policy shared by
#' `individual_certainty()`, `joint_certainty()`, and `cohort_certainty()`:
#'
#' * no missing values in the value, id, draw, or `.by` columns,
#' * exactly one row per `.by` group, individual, and draw,
#' * all individuals within a `.by` group share the same number of draws.
#'
#' @param data Ungrouped data frame.
#' @param value_cols Character vector of value column names.
#' @param id_col Individual id column name, or `NULL` for single-case data.
#' @param draw_col Draw column name.
#' @param group_cols Character vector of `.by` column names.
#' @param fn Name of the calling function (for messages).
#'
#' @return Invisibly, a list of integer codes and counts used by
#'   `cohort_certainty()` (`grp`, `ids`, `drw`, `n_grp`, `n_id`, `n_drw`,
#'   `pair_present`, `pair_grp`, `n_ind_grp`).
#' @noRd
check_draw_structure <- function(
  data,
  value_cols,
  id_col,
  draw_col,
  group_cols,
  fn,
  call = rlang::caller_env()
) {
  check_cols <- c(value_cols, id_col, draw_col, group_cols)
  na_cols <- check_cols[vapply(
    check_cols,
    function(col) anyNA(data[[col]]),
    logical(1)
  )]
  if (length(na_cols) > 0L) {
    cli::cli_abort(
      c(
        "x" = "Missing values found in column(s) {.code {na_cols}}.",
        "i" = "{.fn {fn}} needs complete draws; remove or impute missing values first."
      ),
      class = error_class("missing_values"),
      call = call
    )
  }

  grp <- group_codes(data, group_cols, first_appearance = TRUE)
  ids <- group_codes(data, id_col %||% character(0))
  drw <- group_codes(data, draw_col)
  n_grp <- nrow(grp$keys)
  n_id <- nrow(ids$keys)
  n_drw <- nrow(drw$keys)

  row_key <- (as.numeric(grp$code) - 1) * n_id + (ids$code - 1)
  row_key <- row_key * n_drw + drw$code
  dup_rows <- which(duplicated(row_key))
  if (length(dup_rows) > 0L) {
    first <- dup_rows[[1]]
    example <- paste0(
      if (!is.null(id_col)) "{.code {id_col}} = {.val {data[[id_col]][[first]]}}, ",
      "{.code {draw_col}} = {.val {data[[draw_col]][[first]]}}"
    )
    cli::cli_abort(
      c(
        "x" = "Found {length(dup_rows)} duplicated row{?s} per {if (is.null(id_col)) 'draw' else 'individual and draw'}.",
        "i" = paste0("Example: ", example, "."),
        "i" = "{.fn {fn}} needs exactly one row per {if (is.null(id_col)) '' else 'individual and '}draw (within {.arg .by}). Reduce multiple time points to one value per draw first, or add the time variable to {.arg .by}."
      ),
      class = error_class("duplicate_draws"),
      call = call
    )
  }

  pair_id <- (as.numeric(grp$code) - 1) * n_id + ids$code
  draws_per_pair <- tabulate(pair_id, nbins = n_grp * n_id)
  pair_present <- which(draws_per_pair > 0)
  pair_grp <- (pair_present - 1) %/% n_id + 1

  bin_key <- (as.numeric(grp$code) - 1) * n_drw + drw$code
  bin_grp <- (sort(unique(bin_key)) - 1) %/% n_drw + 1
  n_draws_grp <- tabulate(bin_grp, nbins = n_grp)
  n_ind_grp <- tabulate(pair_grp, nbins = n_grp)

  unequal <- draws_per_pair[pair_present] != n_draws_grp[pair_grp]
  if (any(unequal)) {
    bad_ids <- if (is.null(id_col)) {
      character(0)
    } else {
      ids$keys[[id_col]][(pair_present[unequal] - 1) %% n_id + 1]
    }
    cli::cli_abort(
      c(
        "x" = "All individuals must have the same set of draws (within {.arg .by}).",
        "i" = "{length(bad_ids)} individual{?s} with a different number of draws, e.g. {.val {utils::head(bad_ids, 5)}}."
      ),
      class = error_class("unequal_draws"),
      call = call
    )
  }

  invisible(list(
    grp = grp,
    ids = ids,
    drw = drw,
    n_grp = n_grp,
    n_id = n_id,
    n_drw = n_drw,
    pair_present = pair_present,
    pair_grp = pair_grp,
    n_ind_grp = n_ind_grp
  ))
}

#' Validate a single positive integer or NULL
#'
#' @param x Value to check.
#' @param arg_name Name of the argument.
#' @noRd
validate_positive_int_or_null <- function(x, arg_name, call = rlang::caller_env()) {
  if (
    !is.null(x) &&
      (!is.numeric(x) ||
        length(x) != 1L ||
        is.na(x) ||
        is.infinite(x) ||
        x < 1 ||
        x != trunc(x))
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg {arg_name}} must be a single positive integer or {.code NULL}.",
        "i" = "Received {.val {x}}."
      ),
      class = error_class("bad_ncol"),
      call = call
    )
  }
}
