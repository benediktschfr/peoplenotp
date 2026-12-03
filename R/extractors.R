#' Extract the individual-level summary tibble from a certainty object
#'
#' @description
#' Extracts the raw `$individual_summary` tibble from a
#' `"pnp_individual_certainty"` or `"pnp_joint_individual_certainty"` object for
#' case-by-case inspection, filtering, or custom visualization.
#'
#' @details
#' `makowski_tier` follows the "Significance" reference values of the easystats
#' guidelines
#' (<https://easystats.github.io/bayestestR/articles/guidelines.html>;
#' Makowski et al., 2019), applied direction-specifically: Definite/Probable
#' Deterioration (deterioration probability >99% / >97.5%), Practically
#' Equivalent (>97.5% in ROPE; the guidelines' ">99%" and ">97.5%" negligible
#' levels merged), Definite/Probable Improvement (improvement probability >99%
#' / >97.5%), and Undecided otherwise. The tier conditions on the probability
#' of one direction, not on the ROPE percentage, and all comparisons are
#' strict. See [individual_certainty()] for the full rule table. Makowski et
#' al. recommend the percentages as a **continuous index**, not as an
#' all-or-nothing criterion.
#'
#' @param x An object of class `"pnp_individual_certainty"` or
#'   `"pnp_joint_individual_certainty"`.
#'
#' @return A [tibble::tibble()] containing one row per individual and `mid`
#'   threshold with unformatted posterior summary metrics and Makowski evidence
#'   tier classifications.
#'
#' @examples
#' set.seed(123)
#' draws_df <- tibble::tibble(
#'   id = rep(paste0("P", 1:6), each = 100),
#'   .draw = rep(1:100, times = 6),
#'   net_change = stats::rnorm(600, mean = rep(seq(-4, 2, length.out = 6), each = 100))
#' )
#'
#' res <- individual_certainty(
#'   data = draws_df,
#'   id = id,
#'   value = net_change,
#'   mid = c(2.0, 2.5),
#'   better_is = "lower"
#' )
#'
#' get_individual_summary(res)
#'
#' @export
get_individual_summary <- function(x) {
  validate_certainty_object(x)
  tibble::as_tibble(x$individual_summary)
}

#' Extract the wide evidence matrix tibble from a certainty object
#'
#' @description
#' Extracts the wide inverted Clinical Significance Evidence Matrix
#' (`$matrix_data`) from a `"pnp_individual_certainty"` or
#' `"pnp_joint_individual_certainty"` object as a clean tibble for direct use in
#' table generators (e.g., `gt`, `tinytable`, `knitr::kable`).
#'
#' @param x An object of class `"pnp_individual_certainty"` or
#'   `"pnp_joint_individual_certainty"`.
#'
#' @return A [tibble::tibble()] with `makowski_tier` rows (plus any `.by`
#'   grouping columns) and one column per evaluated `mid` threshold.
#'
#' @examples
#' set.seed(123)
#' draws_df <- tibble::tibble(
#'   id = rep(paste0("P", 1:6), each = 100),
#'   .draw = rep(1:100, times = 6),
#'   net_change = stats::rnorm(600, mean = rep(seq(-4, 2, length.out = 6), each = 100))
#' )
#'
#' res <- individual_certainty(
#'   data = draws_df,
#'   id = id,
#'   value = net_change,
#'   mid = c(2.0, 2.5),
#'   better_is = "lower"
#' )
#'
#' get_matrix_data(res)
#'
#' @export
get_matrix_data <- function(x) {
  validate_certainty_object(x)
  out <- x$matrix_data
  attr(out, "long") <- NULL
  tibble::as_tibble(out)
}

#' Extract the long-format evidence matrix tibble from a certainty object
#'
#' @description
#' Extracts the raw, unformatted long-format Clinical Significance Evidence
#' Matrix (`$meta$matrix_long`) from a `"pnp_individual_certainty"` or
#' `"pnp_joint_individual_certainty"` object for custom plotting or further
#' tabular processing.
#'
#' @param x An object of class `"pnp_individual_certainty"` or
#'   `"pnp_joint_individual_certainty"`.
#'
#' @return A [tibble::tibble()] containing any `.by` grouping columns,
#'   `makowski_tier`, `mid`, integer counts (`n`), raw proportions (`prop` in
#'   `[0, 1]`), and percentages (`pct` in `[0, 100]`).
#'
#' @examples
#' set.seed(123)
#' draws_df <- tibble::tibble(
#'   id = rep(paste0("P", 1:6), each = 100),
#'   .draw = rep(1:100, times = 6),
#'   net_change = stats::rnorm(600, mean = rep(seq(-4, 2, length.out = 6), each = 100))
#' )
#'
#' res <- individual_certainty(
#'   data = draws_df,
#'   id = id,
#'   value = net_change,
#'   mid = c(2.0, 2.5),
#'   better_is = "lower"
#' )
#'
#' get_matrix_long(res)
#'
#' @export
get_matrix_long <- function(x) {
  validate_certainty_object(x)
  out <- x$meta$matrix_long %||% attr(x$matrix_data, "long")
  tibble::as_tibble(out)
}

#' Extract the raw clinical certainty sensitivity grid from a certainty object
#'
#' @description
#' Computes and extracts the raw, unformatted clinical certainty sensitivity
#' grid across all evaluated `mid` thresholds in `x` and a sequence of required
#' probability `thresholds`. Provides the underlying counts and proportions for
#' both clinical improvement and deterioration without plot-layout transformations.
#'
#' @param x An object of class `"pnp_individual_certainty"` or
#'   `"pnp_joint_individual_certainty"`.
#' @param thresholds Numeric vector of probability thresholds strictly in
#'   `(0, 1]`. Defaults to `seq(0.50, 0.99, by = 0.01)`.
#'
#' @return A [tibble::tibble()] containing any `.by` grouping columns, `mid`,
#'   `threshold`, `n_total`, `n_imp`, `n_det`, `prop_imp`, and `prop_det`.
#'
#' @examples
#' set.seed(123)
#' draws_df <- tibble::tibble(
#'   id = rep(paste0("P", 1:6), each = 100),
#'   .draw = rep(1:100, times = 6),
#'   net_change = stats::rnorm(600, mean = rep(seq(-4, 2, length.out = 6), each = 100))
#' )
#'
#' res <- individual_certainty(
#'   data = draws_df,
#'   id = id,
#'   value = net_change,
#'   mid = c(2.0, 2.5),
#'   better_is = "lower"
#' )
#'
#' get_sensitivity_grid(res, thresholds = c(0.80, 0.90, 0.95))
#'
#' @export
get_sensitivity_grid <- function(
  x,
  thresholds = seq(0.50, 0.99, by = 0.01)
) {
  validate_certainty_object(x)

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
      class = "peoplenotp_error_bad_thresholds"
    )
  }

  group_cols <- x$meta$group_cols %||% character(0)
  thresh_vals <- sort(unique(thresholds))

  ind_sum <- if (inherits(x, "pnp_joint_individual_certainty")) {
    dplyr::mutate(
      x$individual_summary,
      improvement_pct = joint_improvement_pct,
      deterioration_pct = joint_deterioration_pct
    )
  } else {
    x$individual_summary
  }

  summary_by <- c(group_cols, "mid")

  thresh_list <- lapply(thresh_vals, function(t_val) {
    agg <- dplyr::summarise(
      ind_sum,
      n_total = dplyr::n(),
      n_imp = sum(improvement_pct >= t_val, na.rm = TRUE),
      n_det = sum(deterioration_pct >= t_val, na.rm = TRUE),
      prop_imp = n_imp / n_total,
      prop_det = n_det / n_total,
      .by = dplyr::all_of(summary_by)
    )
    agg$threshold <- t_val
    dplyr::select(
      agg,
      dplyr::all_of(summary_by),
      threshold,
      n_total,
      n_imp,
      n_det,
      prop_imp,
      prop_det
    )
  })

  tibble::as_tibble(dplyr::bind_rows(thresh_list))
}

#' Extract the cohort summary tibble from a cohort certainty object
#'
#' @description
#' Extracts the `$cohort_summary` tibble from a `"pnp_cohort_certainty"` object
#' created by [cohort_certainty()]. Per-draw shares are available in
#' `x$draws`.
#'
#' @param x An object of class `"pnp_cohort_certainty"`.
#'
#' @return A [tibble::tibble()] with one row per `.by` group and `mid`
#'   threshold, containing `n_individuals`, `n_draws`, and the median, credible
#'   interval limits, and mean of the improvement, ROPE, and deterioration
#'   shares.
#'
#' @examples
#' set.seed(8201)
#' draws_df <- tibble::tibble(
#'   id = rep(1:8, each = 100),
#'   .draw = rep(1:100, times = 8),
#'   .epred = stats::rnorm(800, mean = rep(seq(-4, 10, length.out = 8), each = 100), sd = 3)
#' )
#'
#' res <- cohort_certainty(draws_df, mid = 3, better_is = "higher")
#' get_cohort_summary(res)
#'
#' @export
get_cohort_summary <- function(x) {
  validate_cohort_object(x)
  tibble::as_tibble(x$cohort_summary)
}

#' Coerce a certainty object to a tibble or data frame
#'
#' @description
#' S3 methods for [tibble::as_tibble()] and [base::as.data.frame()] that extract
#' the raw `$individual_summary` table from a `"pnp_individual_certainty"` or
#' `"pnp_joint_individual_certainty"` object, or the `$cohort_summary` table
#' from a `"pnp_cohort_certainty"` object.
#'
#' @param x An object of class `"pnp_individual_certainty"`,
#'   `"pnp_joint_individual_certainty"`, or `"pnp_cohort_certainty"`.
#' @param row.names `NULL` or a character vector giving the row names for the
#'   data frame (passed to [base::as.data.frame()]).
#' @param optional Logical. If `TRUE`, setting row names and converting column
#'   names is optional (passed to [base::as.data.frame()]).
#' @param ... Unused; included for S3 generic compatibility.
#'
#' @return A [tibble::tibble()] (for `as_tibble()`) or a [base::data.frame()]
#'   (for `as.data.frame()`) of `$individual_summary` (or `$cohort_summary`
#'   for cohort objects).
#'
#' @importFrom tibble as_tibble
#' @name as_tibble.pnp_individual_certainty
#' @export
as_tibble.pnp_individual_certainty <- function(x, ...) {
  get_individual_summary(x)
}

#' @rdname as_tibble.pnp_individual_certainty
#' @export
as_tibble.pnp_joint_individual_certainty <- function(x, ...) {
  get_individual_summary(x)
}

#' @rdname as_tibble.pnp_individual_certainty
#' @export
as_tibble.pnp_cohort_certainty <- function(x, ...) {
  get_cohort_summary(x)
}

#' @rdname as_tibble.pnp_individual_certainty
#' @export
as.data.frame.pnp_cohort_certainty <- function(
  x,
  row.names = NULL,
  optional = FALSE,
  ...
) {
  as.data.frame(
    get_cohort_summary(x),
    row.names = row.names,
    optional = optional,
    ...
  )
}

#' @rdname as_tibble.pnp_individual_certainty
#' @export
as.data.frame.pnp_individual_certainty <- function(
  x,
  row.names = NULL,
  optional = FALSE,
  ...
) {
  as.data.frame(
    get_individual_summary(x),
    row.names = row.names,
    optional = optional,
    ...
  )
}

#' @rdname as_tibble.pnp_individual_certainty
#' @export
as.data.frame.pnp_joint_individual_certainty <- function(
  x,
  row.names = NULL,
  optional = FALSE,
  ...
) {
  as.data.frame(
    get_individual_summary(x),
    row.names = row.names,
    optional = optional,
    ...
  )
}

#' Validate that an input is a `peoplenotp` certainty S3 object
#'
#' @param x Object to validate.
#'
#' @return Invisibly returns `TRUE` or aborts with class
#'   `"peoplenotp_error_bad_object"`.
#' @noRd
validate_certainty_object <- function(x) {
  if (
    !inherits(
      x,
      c("pnp_individual_certainty", "pnp_joint_individual_certainty")
    )
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg x} must be a {.cls pnp_individual_certainty} or {.cls pnp_joint_individual_certainty} object.",
        "i" = "Received an object of class {.cls {class(x)}}."
      ),
      class = "peoplenotp_error_bad_object"
    )
  }
  invisible(TRUE)
}
