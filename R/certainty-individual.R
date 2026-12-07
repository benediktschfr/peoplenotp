#' Probability of meaningful change for each individual across MID thresholds
#'
#' @description
#' Summarizes individual-level posterior draws across one or more Minimal
#' Important Difference (`mid`) thresholds. Computes posterior medians, credible
#' intervals, Probability of Direction (`pd`), full directional ROPE
#' partitioning (`rope_prob`, `improvement_prob`, `deterioration_prob`),
#' `directed_certainty`, `signed_certainty`, and ordered Makowski evidence tiers
#' (`makowski_tier`), and tabulates an evidence matrix (the number of individuals
#' per evidence tier and MID), optionally stratified by `.by` grouping variables
#' such as therapy conditions.
#'
#' @details
#' **Evidence tiers.** `makowski_tier` uses the reference values for
#' "Significance" from the easystats guidelines
#' (<https://easystats.github.io/bayestestR/articles/guidelines.html>;
#' Makowski et al., 2019) and applies them *direction-specifically*
#' (improvement and deterioration separately). The conditions are evaluated in
#' this order:
#'
#' | Condition | Tier |
#' |:----------|:-----|
#' | `deterioration_prob > 0.99` | Definite Deterioration (>99%) |
#' | `deterioration_prob > 0.975` | Probable Deterioration (>97.5%) |
#' | `rope_prob > 0.975` | Practically Equivalent (>97.5% ROPE) |
#' | `improvement_prob > 0.99` | Definite Improvement (>99%) |
#' | `improvement_prob > 0.975` | Probable Improvement (>97.5%) |
#' | otherwise | Undecided |
#'
#' The guidelines' "negligible" (>99% in ROPE) and "probably negligible"
#' (>97.5% in ROPE) are merged into one tier. The guidelines' "(probably)
#' significant" (<1% / <2.5% in ROPE) are split by direction: the tier
#' conditions on the probability of *one* direction, not on the ROPE
#' percentage. An individual with 0.5% in ROPE but a 60/40 split between
#' improvement and deterioration is therefore "Undecided". All comparisons are
#' strict (`>`), and all probabilities refer to the full posterior, not to a
#' truncated interval.
#'
#' [get_sensitivity_grid()] counts individuals with `improvement_prob >=
#' threshold` (and the same for deterioration), so it includes the boundary
#' that the tiers exclude. With \eqn{S} posterior draws the probabilities move
#' in steps of \eqn{1/S}, and an individual with exactly \eqn{0.975 S} draws
#' beyond the MID (1,950 of 2,000) is "Undecided" here but counted by
#' `get_sensitivity_grid(thresholds = 0.975)`. Only individuals exactly on a
#' boundary are affected.
#'
#' Makowski et al. recommend reporting the percentages as a **continuous
#' index** of evidence rather than as an all-or-nothing criterion. Prefer
#' `improvement_prob`, `rope_prob`, and `deterioration_prob` over the tier labels
#' where possible; the tiers are a convenience summary.
#'
#' **Probability of direction.** `pd` is the larger of the posterior mass above
#' and below zero. A posterior that sits exactly on zero in every draw has
#' `pd = 0` (not 0.5) and no directional mass. This happens, for example, for
#' a change contrast at the reference time point, where every draw of
#' `value - value` is exactly zero. Such rows carry no information about a
#' direction: drop them before summarizing `pd` (for example across time
#' points or individuals), or the zeros pull the summary down.
#'
#' **Models with autoregressive terms.** For `brms` models with `ar()` terms,
#' [tidybayes::add_epred_draws()] treats the rows of the scenario data as
#' consecutive days of one series. If the response column is absent from the
#' scenario data, it also simulates random AR residuals, so contrasts between
#' scenarios are not exactly reproducible (they change from call to call).
#' Switch the residual part off to get contrasts and trends from the
#' systematic part of the model only:
#'
#' ```
#' draws <- add_epred_draws(model, newdata = scenarios, incl_autocor = FALSE)
#' individual_certainty(draws, id = NULL, value = .epred, mid = 2, better_is = "lower")
#' ```
#'
#' @section What the output is, and is not:
#' `improvement_prob`, `rope_prob` and `deterioration_prob` are probabilities
#' that the change of an individual lies beyond the MID (improvement), inside
#' the ROPE, or beyond the MID in the other direction, given the model, the
#' prior, and the MID. They are not the probability that the treatment caused
#' the change. For a single arm or a pre-post design without a control, a causal
#' reading is not supported: the change can also reflect regression to the
#' mean, time, or expectation. "Certainty" refers only to thresholds on these
#' probabilities (the evidence tiers and [get_sensitivity_grid()]).
#'
#' @param data A tidy data frame or tibble containing posterior draws per
#'   individual.
#' @param id <[`data-masking`][rlang::args_data_masking]> Unquoted column name
#'   uniquely identifying individuals (default `id`), or `NULL` for single-case
#'   ($N = 1$) datasets without an ID column.
#' @param value <[`data-masking`][rlang::args_data_masking]> Unquoted column
#'   name containing the individual target estimate per draw (e.g., `.epred`,
#'   `net_change`). Defaults to `.epred`.
#' @param mid Minimal Important Difference threshold(s). Can be supplied as:
#'   * A positive numeric scalar (e.g., `2.5`), defining a symmetric ROPE
#'     `c(-2.5, 2.5)`.
#'   * A numeric vector of length 2 with `mid[1] < 0` and `mid[2] > 0` (e.g.,
#'     `c(-10, 5)`), defining a single asymmetric ROPE range.
#'   * A numeric vector of positive values (e.g., `seq(1.5, 3.5, by = 0.5)`),
#'     defining multiple symmetric MID thresholds for sensitivity analyses.
#'   * A list of MID thresholds (e.g., `list(c(-10, 5), c(-12, 6))`), where each
#'     element is either a positive scalar or a numeric vector of length 2 with
#'     `mid[1] < 0 < mid[2]`, defining multiple MID steps (symmetric or
#'     asymmetric).
#' @param .by <[`tidy-select`][dplyr::dplyr_tidy_select]> Optional additional
#'   grouping column(s) such as therapy condition (e.g., `.by = group` or
#'   `.by = c(group, site)`). When provided, `$individual_summary`,
#'   `$evidence_matrix`, `print()`, and `plot()` are stratified across these
#'   groups. Pre-existing [dplyr::group_by()] attributes on `data` are ignored
#'   unless explicitly supplied via `.by`. Defaults to `NULL`.
#'
#'   **Group order.** The groups appear in the same order in `print()`, the
#'   extractors, the rows of the results (also those of [cohort_certainty()]),
#'   and the facets of `plot()`: if a `.by` column is a factor, in the order of
#'   its levels, otherwise in the order of first appearance in `data`. Use a
#'   factor to control the order. With several `.by` columns, the groups are
#'   ordered by the first column, then by the second, and so on. The order is
#'   stored in `x$meta$group_levels`.
#'
#'   **Groups and scenarios.** The note of the evidence-matrix print counts
#'   each individual once. If the same set of ids appears in every group, the
#'   groups are scenarios (the same individuals under several assumptions) and
#'   the print says, for example, "90 individuals in 2 scenarios". If ids repeat
#'   across some groups only, it says "43 individuals, 6 groups". If every
#'   individual is in one group only (subgroups such as study arms with distinct
#'   ids), it says "60 individuals in 2 groups". The counts are stored in
#'   `x$meta$n_unique_individuals` and `x$meta$groups_are_scenarios`. Ids that
#'   are reused across arms (for example 1 to 30 in each) cannot be told from
#'   scenarios; give individuals unique ids.
#'
#'   With `id = NULL` and `.by`, every group is one case: `print()` then shows
#'   one table per MID with one row per group (without the evidence tier, which
#'   stays available in [get_individual_summary()]). For many groups, use
#'   `mid_select` of `print()` or the extractors.
#' @param better_is Required character string indicating clinical polarity:
#'   `"lower"` if lower values are better (e.g., symptom scores), `"higher"` if
#'   higher values are better. There is no default; omitting it is an error.
#' @param draw <[`data-masking`][rlang::args_data_masking]> Unquoted column
#'   name identifying the MCMC draw index (default `.draw`).
#' @param ci Credible interval width for individual summaries (default `0.95`).
#'
#' @return An S3 list object of class `"pnp_individual_certainty"` containing:
#'   * `$individual_summary`: A [tibble::tibble()] with one row per individual
#'     and `mid` step containing `<id>`, any `.by` grouping columns, `mid`,
#'     `rope_low`, `rope_high`, `median`, `ci_low`, `ci_high`, `pd`, `rope_prob`,
#'     `improvement_prob`, `deterioration_prob`, `directed_certainty`,
#'     `signed_certainty`, and `makowski_tier` (an ordered factor).
#'   * `$evidence_matrix`: A [tibble::tibble()] in long format with one row per
#'     `.by` group (if supplied), `makowski_tier`, and `mid`, containing the
#'     number (`n`) and proportion (`prop`, between 0 and 1) of individuals.
#'     See [get_evidence_matrix()].
#'   * `$meta`: A list of metadata, see the section *Metadata*.
#'
#' @section Metadata:
#' All result objects (classes `"pnp_individual_certainty"`,
#' `"pnp_joint_certainty"`, and `"pnp_cohort_certainty"`, which share the
#' parent class `"pnp_certainty"`) store a `$meta` list with these fields, in
#' this order:
#'
#' * `mid`: The evaluated MIDs, numeric for symmetric MIDs or character labels
#'   (e.g. `"[-10.0, 5.0]"`, joint: `"4.0 / 2.0"`) as soon as one MID is
#'   asymmetric or the analysis is joint.
#' * `mid_bounds` (individual, cohort): A tibble with one row per MID and the
#'   columns `mid`, `mid_label`, `rope_low`, `rope_high`, and `is_asymmetric`.
#'   Joint objects store `mid_grid`, `rope_low_grid`, and `rope_high_grid`
#'   instead: tibbles with one row per joint MID step and one column per
#'   outcome.
#' * `better_is`: `"lower"` or `"higher"` (joint: a named vector, one element
#'   per outcome).
#' * `ci`: Width of the equal-tailed credible interval.
#' * `id_col`: Name of the individual id column, or `NULL` for single cases.
#' * `value_cols`: Name(s) of the value column(s).
#' * `draw_col`: Name of the draw column.
#' * `group_cols`: Names of the `.by` columns (`character(0)` if none).
#' * `n_individuals`: Number of individuals (summed over `.by` groups).
#' * `n_unique_individuals` (individual, joint, cohort): Number of distinct ids;
#'   an individual in several `.by` groups counts once.
#' * `groups_are_scenarios` (individual, joint, cohort): `TRUE` if the same set
#'   of ids appears in every `.by` group.
#'
#' Class-specific fields follow: `include_marginals` (joint) and `keep_draws`
#' (cohort).
#'
#' @family certainty functions
#' @seealso [print.pnp_individual_certainty()] for the printed layout,
#'   [get_individual_summary()] and [get_evidence_matrix()] for the tables, and
#'   [plot.pnp_individual_certainty()] for the plots.
#'
#' @examples
#' set.seed(123)
#' draws_df <- tibble::tibble(
#'   id = rep(paste0("P", 1:10), each = 200),
#'   group = rep(rep(c("Waitlist", "Intervention"), each = 5), each = 200),
#'   .draw = rep(1:200, times = 10),
#'   net_change = stats::rnorm(2000, mean = rep(seq(-5, 2, length.out = 10), each = 200), sd = 1)
#' )
#'
#' res <- individual_certainty(
#'   data = draws_df,
#'   id = id,
#'   value = net_change,
#'   mid = c(2.0, 2.5, 3.0),
#'   .by = group,
#'   better_is = "lower"
#' )
#'
#' print(res)
#' plot(res, mid_select = 2.5)
#'
#' @export
individual_certainty <- function(
  data,
  mid,
  better_is,
  id = id,
  value = .epred,
  draw = .draw,
  .by = NULL,
  ci = 0.95
) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg data} must be a data frame or tibble.",
        "i" = "Received an object of class {.cls {class(data)}}."
      ),
      class = error_class("bad_data")
    )
  }

  mid_info <- resolve_individual_mid(mid)
  mid_vals <- mid_info$mid_vals
  mid_bounds <- mid_info$mid_bounds

  if (missing(better_is)) {
    abort_missing_better_is("individual_certainty")
  }
  better_is <- check_single_better_is(better_is)

  check_ci(ci)

  ungrouped_data <- dplyr::ungroup(data)

  id_quo <- rlang::enquo(id)
  value_quo <- rlang::enquo(value)
  by_quo <- rlang::enquo(.by)
  draw_quo <- rlang::enquo(draw)

  id_name <- resolve_id_column(
    data = ungrouped_data,
    id_quo = id_quo,
    id_missing = missing(id)
  )
  value_name <- resolve_column_name(ungrouped_data, value_quo)

  group_cols <- resolve_group_columns(
    data = data,
    ungrouped_data = ungrouped_data,
    by_quo = by_quo,
    id_name = id_name
  )

  draw_name <- resolve_column_name(ungrouped_data, draw_quo)

  val_vec <- ungrouped_data[[value_name]]
  if (!is.numeric(val_vec)) {
    cli::cli_abort(
      c(
        "x" = "Column {.code {value_name}} must be numeric.",
        "i" = "Column has class {.cls {class(val_vec)}}."
      ),
      class = error_class("bad_column_type")
    )
  }

  check_draw_structure(
    data = ungrouped_data,
    value_cols = value_name,
    id_col = id_name,
    draw_col = draw_name,
    group_cols = group_cols,
    fn = "individual_certainty"
  )

  summary_by <- c(id_name, group_cols)

  base_summary <- dplyr::summarise(
    ungrouped_data,
    compute_individual_base(
      draws = .data[[value_name]],
      ci = ci
    ),
    .by = dplyr::all_of(summary_by)
  )
  glevels <- group_levels(ungrouped_data, group_cols)
  base_summary <- base_summary[
    group_order(base_summary, glevels, group_cols),
    ,
    drop = FALSE
  ]

  mid_summaries <- lapply(seq_len(nrow(mid_bounds)), function(step_idx) {
    m_val <- mid_bounds$mid[[step_idx]]
    r_low <- mid_bounds$rope_low[[step_idx]]
    r_high <- mid_bounds$rope_high[[step_idx]]

    rope_df <- dplyr::summarise(
      ungrouped_data,
      compute_individual_mid(
        draws = .data[[value_name]],
        m = m_val,
        rope_low = r_low,
        rope_high = r_high,
        better_is = better_is
      ),
      .by = dplyr::all_of(summary_by)
    )

    merged <- if (length(summary_by) == 0L) {
      dplyr::bind_cols(base_summary, rope_df)
    } else {
      dplyr::left_join(base_summary, rope_df, by = summary_by)
    }
    dplyr::select(
      merged,
      dplyr::all_of(summary_by),
      mid,
      rope_low,
      rope_high,
      median,
      ci_low,
      ci_high,
      pd,
      rope_prob,
      improvement_prob,
      deterioration_prob,
      directed_certainty,
      signed_certainty,
      makowski_tier
    )
  })

  individual_summary <- tibble::as_tibble(dplyr::bind_rows(mid_summaries))
  n_individuals <- nrow(base_summary)

  evidence_matrix <- build_evidence_matrix_long(
    individual_summary = individual_summary,
    mid_vals = mid_vals,
    group_cols = group_cols
  )

  meta <- list(
    mid = mid_vals,
    mid_bounds = mid_bounds,
    better_is = better_is,
    ci = ci,
    id_col = id_name,
    value_cols = value_name,
    draw_col = draw_name,
    group_cols = group_cols,
    group_levels = glevels,
    n_individuals = n_individuals,
    n_unique_individuals = n_unique_ids(ungrouped_data, id_name),
    groups_are_scenarios = same_ids_in_all_groups(
      ungrouped_data,
      id_name,
      group_cols
    )
  )

  structure(
    list(
      individual_summary = individual_summary,
      evidence_matrix = evidence_matrix,
      meta = meta
    ),
    class = c("pnp_individual_certainty", "pnp_certainty")
  )
}
