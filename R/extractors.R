#' Extract the individual-level summary tibble from a certainty object
#'
#' @description
#' Extracts the raw `$individual_summary` tibble from a
#' `"pnp_individual_certainty"` or `"pnp_joint_certainty"` object for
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
#'   `"pnp_joint_certainty"`.
#'
#' @return A [tibble::tibble()] containing one row per individual and `mid`
#'   threshold with unformatted posterior summary metrics and Makowski evidence
#'   tier classifications.
#'
#' @family extractors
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

#' Extract the evidence matrix from a certainty object
#'
#' @description
#' Extracts the evidence matrix from a
#' `"pnp_individual_certainty"` or `"pnp_joint_certainty"` object in long
#' format, for custom tables, plots, or further processing. The formatted,
#' wide matrix is only produced by `print()`.
#'
#' @param x An object of class `"pnp_individual_certainty"` or
#'   `"pnp_joint_certainty"`.
#'
#' @return A [tibble::tibble()] containing any `.by` grouping columns,
#'   `makowski_tier`, `mid`, the number of individuals (`n`, integer), and
#'   their proportion (`prop`, between 0 and 1).
#'
#' @family extractors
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
#' get_evidence_matrix(res)
#'
#' @export
get_evidence_matrix <- function(x) {
  validate_certainty_object(x)
  tibble::as_tibble(x$evidence_matrix)
}

#' Extract the raw certainty sensitivity grid from a certainty object
#'
#' @description
#' Computes and extracts the raw, unformatted certainty sensitivity
#' grid across all evaluated `mid` thresholds in `x` and a sequence of required
#' probability `thresholds`. Provides the underlying counts and proportions for
#' both clinical improvement and deterioration without plot-layout transformations.
#'
#' @details
#' An individual is counted when its probability reaches the threshold
#' (`improvement_prob >= threshold`, and the same for `deterioration_prob`).
#' The evidence tiers of [individual_certainty()] and [joint_certainty()] use
#' strict comparisons (`>`). With \eqn{S} posterior draws the probabilities
#' move in steps of \eqn{1/S}, so an individual with exactly 1,950 of 2,000
#' draws beyond the MID is counted at `thresholds = 0.975` but stays
#' "Undecided" in the tiers. Only individuals exactly on a boundary are
#' affected. Aligning the two rules is planned for a versioned release.
#'
#' @param x An object of class `"pnp_individual_certainty"` or
#'   `"pnp_joint_certainty"`.
#' @param thresholds Numeric vector of probability thresholds strictly in
#'   `(0, 1]`. Defaults to `seq(0.50, 0.99, by = 0.01)`.
#'
#' @return A [tibble::tibble()] containing any `.by` grouping columns, `mid`,
#'   `threshold`, `n_total`, `n_imp`, `n_det`, `prop_imp`, and `prop_det`.
#'
#' @family extractors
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

  check_thresholds(thresholds)

  group_cols <- x$meta$group_cols %||% character(0)
  grid <- count_certain(direction_summary(x), thresholds, group_cols)

  tibble::as_tibble(dplyr::select(
    grid,
    dplyr::all_of(c(group_cols, "mid")),
    threshold,
    n_total,
    n_imp,
    n_det,
    prop_imp,
    prop_det
  ))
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
#' @family extractors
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
#' `"pnp_joint_certainty"` object, or the `$cohort_summary` table
#' from a `"pnp_cohort_certainty"` object.
#'
#' @param x An object of class `"pnp_individual_certainty"`,
#'   `"pnp_joint_certainty"`, or `"pnp_cohort_certainty"`.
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
#' @family extractors
#'
#' @examples
#' set.seed(123)
#' draws_df <- tibble::tibble(
#'   id = rep(paste0("P", 1:6), each = 100),
#'   .draw = rep(1:100, times = 6),
#'   .epred = stats::rnorm(600, mean = rep(seq(-4, 2, length.out = 6), each = 100))
#' )
#' res <- individual_certainty(draws_df, mid = 2, better_is = "lower")
#'
#' tibble::as_tibble(res)
#' as.data.frame(res)
#'
#' @importFrom tibble as_tibble
#' @name as_tibble.pnp_individual_certainty
#' @export
as_tibble.pnp_individual_certainty <- function(x, ...) {
  get_individual_summary(x)
}

#' @rdname as_tibble.pnp_individual_certainty
#' @export
as_tibble.pnp_joint_certainty <- function(x, ...) {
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
as.data.frame.pnp_joint_certainty <- function(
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
