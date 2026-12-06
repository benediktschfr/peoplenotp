#' Joint probability of meaningful change across several outcomes
#'
#' @description
#' Summarizes individual-level posterior draws simultaneously across two or more
#' co-primary outcome variables (`values`) and one or more Minimal Important
#' Difference (`mid`) thresholds. By evaluating directional and ROPE conditions
#' row-wise per MCMC draw, it naturally accounts for the posterior correlation
#' among outcomes within each individual.
#'
#' Computes outcome-specific posterior medians, credible intervals, and
#' marginal Probabilities of Direction (`pd_<outcome>`), alongside joint
#' posterior probabilities (`joint_pd`, `joint_rope_prob`,
#' `joint_improvement_prob`, `joint_deterioration_prob`), `directed_certainty`,
#' `signed_certainty`, ordered Makowski evidence tiers (`makowski_tier`), and a
#' joint evidence matrix (the number of individuals per evidence tier and joint
#' MID), optionally stratified by `.by` grouping variables.
#'
#' @details
#' **Evidence tiers.** `makowski_tier` uses the reference values for
#' "Significance" from the easystats guidelines
#' (<https://easystats.github.io/bayestestR/articles/guidelines.html>;
#' Makowski et al., 2019) and applies them *direction-specifically*, here to
#' the joint probabilities. The conditions are evaluated in this order:
#'
#' | Condition | Tier |
#' |:----------|:-----|
#' | `joint_deterioration_prob > 0.99` | Definite Deterioration (>99%) |
#' | `joint_deterioration_prob > 0.975` | Probable Deterioration (>97.5%) |
#' | `joint_rope_prob > 0.975` | Practically Equivalent (>97.5% ROPE) |
#' | `joint_improvement_prob > 0.99` | Definite Improvement (>99%) |
#' | `joint_improvement_prob > 0.975` | Probable Improvement (>97.5%) |
#' | otherwise | Undecided |
#'
#' The guidelines' "negligible" (>99% in ROPE) and "probably negligible"
#' (>97.5% in ROPE) are merged into one tier. The guidelines' "(probably)
#' significant" (<1% / <2.5% in ROPE) are split by direction: the tier
#' conditions on the probability of *one* direction, not on the ROPE
#' percentage. All comparisons are strict (`>`), and all probabilities refer
#' to the full posterior.
#'
#' Makowski et al. recommend reporting the percentages as a **continuous
#' index** of evidence rather than as an all-or-nothing criterion. Prefer the
#' joint percentages over the tier labels where possible.
#'
#' **Joint probabilities do not sum to 1.** Within every draw, the joint
#' improvement holds if *all* outcomes improve beyond their MID, the joint
#' ROPE if *all* outcomes lie inside their ROPE, and the joint deterioration if
#' *all* outcomes deteriorate beyond their MID. Mixed results (for example
#' better on one outcome and worse or equal on another) belong to none of the
#' three, so `joint_improvement_prob + joint_rope_prob +
#' joint_deterioration_prob` is below 1; the remainder is
#' `1 - (joint_improvement_prob + joint_rope_prob + joint_deterioration_prob)`.
#' The `Note:` line of the printed single-case and per-group tables says so.
#'
#' **Outcomes with different directions and MIDs.** `values`, `mid`, and
#' `better_is` are matched to the outcomes by name when named and by position
#' (the order in `values`) when unnamed. Each outcome has its own polarity and
#' MID, so a strength score (higher is better, MID 20) and an anxiety score
#' (lower is better, MID 15) are given as
#' `values = c(strength, anxiety)`, `mid = c(strength = 20, anxiety = 15)`, and
#' `better_is = c(strength = "higher", anxiety = "lower")`. The direction is
#' applied per outcome before the outcomes are combined, so an increase in
#' strength and a decrease in anxiety are both improvements.
#'
#' @param data A tidy data frame or tibble containing posterior draws per
#'   individual.
#' @param id <[`data-masking`][rlang::args_data_masking]> Unquoted column name
#'   uniquely identifying individuals (default `id`), or `NULL` for single-case
#'   ($N = 1$) datasets without an ID column.
#' @param values <[`tidy-select`][dplyr::dplyr_tidy_select]> Two or more numeric
#'   columns containing the individual posterior draws for each outcome (e.g.,
#'   `values = c(strength, anxiety)`). The order defines the order of the
#'   outcomes in `mid` and `better_is` when these are not named.
#' @param mid Minimal Important Difference threshold(s) for the selected
#'   `values`. Can be supplied as:
#'   * A positive numeric scalar (e.g., `2.5`), recycled across all $K$ outcomes
#'     for a single symmetric joint MID evaluation.
#'   * An asymmetric numeric range of length 2 with `mid[1] < 0` and
#'     `mid[2] > 0` (e.g., `c(-10, 5)`), recycled across all $K$ outcomes.
#'   * A positive numeric vector of length $K$ (e.g., `c(5, 2)` or named
#'     `c(strength = 5, anxiety = 2)`), defining one outcome-specific symmetric
#'     joint MID tuple.
#'   * A list of length $K$ (one element per outcome, optionally named by
#'     outcome), where each outcome's element can be:
#'     - A positive numeric scalar or vector (e.g., `c(4, 5, 6)`), defining 1 or
#'       $M$ symmetric MID steps for that outcome.
#'     - A numeric vector of length 2 with `v[1] < 0 < v[2]` (e.g., `c(-10, 5)`),
#'       defining a single asymmetric ROPE range for that outcome.
#'     - A list of scalars or length-2 ranges (e.g.,
#'       `list(c(-10, 5), c(-12, 6))`), defining $M$ steps for that outcome.
#'     Outcomes with 1 step are recycled to $M$.
#' @param .by <[`tidy-select`][dplyr::dplyr_tidy_select]> Optional additional
#'   grouping column(s) such as therapy condition (e.g., `.by = group`). When
#'   provided, `$individual_summary`, `$evidence_matrix`, `print()`, and `plot()`
#'   are stratified across these groups. Pre-existing [dplyr::group_by()]
#'   attributes on `data` are ignored unless explicitly supplied via `.by`.
#'   Defaults to `NULL`.
#'
#'   **Group order.** The groups appear in the same order in `print()`, the
#'   extractors, the rows of the results, and the facets of `plot()`: if a
#'   `.by` column is a factor, in the order of its levels, otherwise in the
#'   order of first appearance in `data`. Use a factor to control the order.
#'   With several `.by` columns, the groups are ordered by the first column,
#'   then by the second, and so on.
#'
#'   With `id = NULL` and `.by`, every group is one case: `print()` then shows
#'   the estimates of the outcomes and one table of joint probabilities per MID,
#'   with one row per group (without the evidence tier, which stays available
#'   in [get_individual_summary()]). For many groups, use `mid_select` of
#'   `print()` or the extractors.
#' @param better_is Required. Character scalar (`"lower"` or `"higher"`,
#'   recycled across all outcomes) or character vector of length $K$ (e.g.,
#'   `c("higher", "lower")`, optionally named by outcome) indicating clinical
#'   polarity for each outcome. There is no default; omitting it is an error.
#' @param draw <[`data-masking`][rlang::args_data_masking]> Unquoted column
#'   name identifying the MCMC draw index (default `.draw`).
#' @param ci Credible interval width for individual outcome summaries (default
#'   `0.95`).
#' @param include_marginals Logical flag (`FALSE` by default). When `TRUE`,
#'   also includes outcome-specific marginal ROPE probabilities
#'   (`rope_prob_<outcome>`, `improvement_prob_<outcome>`,
#'   `deterioration_prob_<outcome>`) in `$individual_summary`.
#'
#' @return An S3 list object of class `"pnp_joint_certainty"`
#'   containing:
#'   * `$individual_summary`: A [tibble::tibble()] with one row per individual
#'     and joint `mid` step containing `<id>`, any `.by` grouping columns,
#'     `mid` (character label of the joint MID tuple), `mid_<outcome>`,
#'     `rope_low_<outcome>`, `rope_high_<outcome>` columns,
#'     `median_<outcome>`, `ci_low_<outcome>`, `ci_high_<outcome>`, and
#'     `pd_<outcome>` for each outcome (plus marginal ROPE columns when
#'     `include_marginals = TRUE`), followed by `joint_pd`, `joint_rope_prob`,
#'     `joint_improvement_prob`, `joint_deterioration_prob`, `directed_certainty`,
#'     `signed_certainty`, and `makowski_tier` (an ordered factor).
#'   * `$evidence_matrix`: A [tibble::tibble()] in long format with one row per
#'     `.by` group (if supplied), `makowski_tier`, and joint `mid` step,
#'     containing the number (`n`) and proportion (`prop`, between 0 and 1) of
#'     individuals. See [get_evidence_matrix()].
#'   * `$meta`: A list of metadata, see the section *Metadata*.
#'
#' @inheritSection individual_certainty Metadata
#'
#' @family certainty functions
#' @seealso [print.pnp_joint_certainty()] for the printed layout,
#'   [get_individual_summary()] and [get_evidence_matrix()] for the tables, and
#'   [plot.pnp_joint_certainty()] for the plots.
#'
#' @examples
#' set.seed(123)
#' draws_df <- tibble::tibble(
#'   id = rep(paste0("P", 1:10), each = 200),
#'   group = rep(rep(c("Waitlist", "Intervention"), each = 5), each = 200),
#'   .draw = rep(1:200, times = 10),
#'   strength = stats::rnorm(
#'     2000,
#'     mean = rep(seq(-2, 8, length.out = 10), each = 200),
#'     sd = 1.5
#'   ),
#'   anxiety = stats::rnorm(
#'     2000,
#'     mean = rep(seq(2, -5, length.out = 10), each = 200),
#'     sd = 1.0
#'   )
#' )
#'
#' res <- joint_certainty(
#'   data = draws_df,
#'   id = id,
#'   values = c(strength, anxiety),
#'   mid = list(strength = c(4, 5), anxiety = c(1.5, 2.0)),
#'   .by = group,
#'   better_is = c("higher", "lower")
#' )
#'
#' print(res)
#' plot(res)
#' plot(res, type = "sensitivity", direction = "improvement")
#'
#' # Two outcomes with different directions and MIDs, for one individual:
#' # strength (higher is better, MID 20), anxiety (lower is better, MID 15)
#' set.seed(5710)
#' n_draw <- 2000
#' one <- tibble::tibble(
#'   .draw = seq_len(n_draw),
#'   strength = stats::rnorm(n_draw, mean = 25, sd = 10),
#'   anxiety = -18 - 0.5 * (strength - 25) + stats::rnorm(n_draw, sd = 6)
#' )
#' joint_one <- joint_certainty(
#'   one,
#'   id = NULL,
#'   values = c(strength, anxiety),
#'   mid = c(strength = 20, anxiety = 15),
#'   better_is = c(strength = "higher", anxiety = "lower")
#' )
#' print(joint_one)
#'
#' # The three joint probabilities do not sum to 1; mixed results are the rest
#' with(
#'   get_individual_summary(joint_one),
#'   1 - (joint_improvement_prob + joint_rope_prob + joint_deterioration_prob)
#' )
#'
#' @export
joint_certainty <- function(
  data,
  values,
  mid,
  better_is,
  id = id,
  draw = .draw,
  .by = NULL,
  ci = 0.95,
  include_marginals = FALSE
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

  if (missing(better_is)) {
    abort_missing_better_is("joint_certainty")
  }

  check_ci(ci)

  check_flag(include_marginals, "include_marginals")

  ungrouped_data <- dplyr::ungroup(data)

  id_quo <- rlang::enquo(id)
  values_quo <- rlang::enquo(values)
  by_quo <- rlang::enquo(.by)
  draw_quo <- rlang::enquo(draw)

  if (missing(values) || rlang::quo_is_null(values_quo)) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg values} must select at least two numeric outcome columns.",
        "i" = "Example: {.code values = c(outcome_1, outcome_2)}."
      ),
      class = error_class("bad_values")
    )
  }

  id_name <- resolve_id_column(
    data = ungrouped_data,
    id_quo = id_quo,
    id_missing = missing(id)
  )

  value_names <- resolve_value_columns(ungrouped_data, values_quo)
  n_outcomes <- length(value_names)

  for (v_name in value_names) {
    val_vec <- ungrouped_data[[v_name]]
    if (!is.numeric(val_vec)) {
      cli::cli_abort(
        c(
          "x" = "Column {.code {v_name}} must be numeric.",
          "i" = "Column has class {.cls {class(val_vec)}}."
        ),
        class = error_class("bad_column_type")
      )
    }
  }

  better_is_vec <- resolve_joint_better_is(better_is, value_names)
  mid_info <- resolve_joint_mid(mid, value_names)
  mid_grid <- mid_info$mid_grid
  rope_low_grid <- mid_info$rope_low_grid
  rope_high_grid <- mid_info$rope_high_grid
  mid_labels <- mid_info$mid_labels

  group_cols <- resolve_group_columns(
    data = data,
    ungrouped_data = ungrouped_data,
    by_quo = by_quo,
    id_name = id_name
  )
  group_cols <- setdiff(group_cols, value_names)

  draw_name <- resolve_column_name(ungrouped_data, draw_quo)

  check_draw_structure(
    data = ungrouped_data,
    value_cols = value_names,
    id_col = id_name,
    draw_col = draw_name,
    group_cols = group_cols,
    fn = "joint_certainty"
  )

  summary_by <- c(id_name, group_cols)

  base_summary <- dplyr::summarise(
    ungrouped_data,
    compute_joint_base(
      df_sub = dplyr::pick(dplyr::all_of(value_names)),
      value_names = value_names,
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

  mid_summaries <- lapply(seq_len(nrow(mid_grid)), function(step_idx) {
    step_mids <- lapply(value_names, function(vn) mid_grid[[vn]][[step_idx]])
    names(step_mids) <- value_names
    step_lows <- as.numeric(rope_low_grid[step_idx, ])
    names(step_lows) <- value_names
    step_highs <- as.numeric(rope_high_grid[step_idx, ])
    names(step_highs) <- value_names
    step_label <- mid_labels[[step_idx]]

    rope_df <- dplyr::summarise(
      ungrouped_data,
      compute_joint_mid_step(
        df_sub = dplyr::pick(dplyr::all_of(value_names)),
        value_names = value_names,
        step_mids = step_mids,
        step_lows = step_lows,
        step_highs = step_highs,
        step_label = step_label,
        better_is_vec = better_is_vec,
        include_marginals = include_marginals
      ),
      .by = dplyr::all_of(summary_by)
    )

    merged <- if (length(summary_by) == 0L) {
      dplyr::bind_cols(base_summary, rope_df)
    } else {
      dplyr::left_join(base_summary, rope_df, by = summary_by)
    }

    mid_col_names <- unlist(
      lapply(value_names, function(vn) {
        paste0(c("mid_", "rope_low_", "rope_high_"), vn)
      }),
      use.names = FALSE
    )
    base_col_names <- unlist(
      lapply(value_names, function(vn) {
        cols <- paste0(c("median_", "ci_low_", "ci_high_", "pd_"), vn)
        if (isTRUE(include_marginals)) {
          cols <- c(
            cols,
            paste0(c("rope_prob_", "improvement_prob_", "deterioration_prob_"), vn)
          )
        }
        cols
      }),
      use.names = FALSE
    )

    dplyr::select(
      merged,
      dplyr::all_of(summary_by),
      mid,
      dplyr::all_of(mid_col_names),
      dplyr::all_of(base_col_names),
      joint_pd,
      joint_rope_prob,
      joint_improvement_prob,
      joint_deterioration_prob,
      directed_certainty,
      signed_certainty,
      makowski_tier
    )
  })

  individual_summary <- tibble::as_tibble(dplyr::bind_rows(mid_summaries))
  n_individuals <- nrow(base_summary)

  evidence_matrix <- build_evidence_matrix_long(
    individual_summary = individual_summary,
    mid_vals = mid_labels,
    group_cols = group_cols
  )

  meta <- list(
    mid = mid_labels,
    mid_grid = mid_grid,
    rope_low_grid = rope_low_grid,
    rope_high_grid = rope_high_grid,
    better_is = better_is_vec,
    ci = ci,
    id_col = id_name,
    value_cols = value_names,
    draw_col = draw_name,
    group_cols = group_cols,
    group_levels = glevels,
    n_individuals = n_individuals,
    n_unique_individuals = n_unique_ids(ungrouped_data, id_name),
    groups_are_scenarios = same_ids_in_all_groups(
      ungrouped_data,
      id_name,
      group_cols
    ),
    include_marginals = include_marginals
  )

  structure(
    list(
      individual_summary = individual_summary,
      evidence_matrix = evidence_matrix,
      meta = meta
    ),
    class = c("pnp_joint_certainty", "pnp_certainty")
  )
}
