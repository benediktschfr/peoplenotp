#' Summarize the expected share of individuals with meaningful change
#'
#' @description
#' Computes, for every posterior draw, the share of individuals whose true
#' change lies beyond the Minimal Important Difference (`mid`) in the direction
#' of improvement (`improvement`), inside the ROPE (`rope`), or beyond the MID
#' in the direction of deterioration (`deterioration`). The per-draw shares are
#' then summarized across draws by their median, a quantile credible interval
#' (via [tidybayes::median_qi()]), and their mean. The result is a
#' threshold-free statement about the cohort with uncertainty.
#'
#' @details
#' **Estimand.** The shares are the expected proportion among the *observed*
#' individuals in `data` (a finite-population proportion). They are **not**
#' predictions for future patients; that would require draws for new
#' individuals from the random-effects distribution, which this function does
#' not do.
#'
#' **Groups and scenarios.** `.by` can hold subgroups (different individuals in
#' each group) or scenarios (the same individuals in every group, for example
#' the same patients under two assumptions). If the same set of ids appears in
#' every group, the groups are treated as scenarios: the print counts each
#' individual once and says, for example, "90 individuals in 2 scenarios"
#' instead of "180 individuals in 2 groups". If ids repeat across groups but
#' not every group has the same ids (for example the same patients under
#' several horizons and treatments, with each patient in only some groups),
#' the print also counts each individual once and reports the groups
#' separately: "43 individuals, 6 groups". The result is available as
#' `$meta$groups_are_scenarios` and `$meta$n_unique_individuals`. If every
#' individual is in one group only (for example study arms with distinct ids),
#' the groups are subgroups and the print says "60 individuals in 2 groups".
#' Ids that are reused across arms (for example 1 to 30 in each) cannot be told
#' from scenarios, so give individuals unique ids. [individual_certainty()] and
#' [joint_certainty()] count individuals the same way.
#'
#' **Why per draw.** Individual posteriors are correlated through shared
#' parameters (population mean, random-effect variances, residual variance).
#' Computing the share within each draw and summarizing afterwards propagates
#' this dependence. A credible interval cannot be reconstructed from already
#' summarized per-individual probabilities.
#'
#' **Difference to [get_sensitivity_grid()].** The sensitivity grid *counts*
#' how many individuals exceed a certainty threshold (for example
#' `improvement_prob >= 0.95`). `cohort_certainty()` has no certainty
#' threshold: each individual contributes its full posterior uncertainty to
#' the share.
#'
#' **Link to [individual_certainty()].** Direction and boundary rules are
#' identical: the ROPE is inclusive (`rope_low <= x <= rope_high`), while
#' improvement and deterioration are strict (`x < rope_low` or `x > rope_high`,
#' depending on `better_is`). Because the expectation is linear, the mean of
#' the per-draw shares (`improvement_mean`, `rope_mean`,
#' `deterioration_mean`) equals the mean of `improvement_prob`, `rope_prob`, and
#' `deterioration_prob` across individuals in [individual_certainty()]. The
#' three shares sum to 1 in every draw.
#'
#' **Two or more outcomes.** With `values = c(strength, anxiety)`, the
#' function answers the question of the "And" chapter at cohort level: in
#' how many people did *all* outcomes change meaningfully at the same time?
#' `mid` and `better_is` are given as in [joint_certainty()] (one value per
#' outcome, in the order of `values` or by name; see there for all forms), so
#' outcomes can differ in direction and MID. Per draw, the shares are
#'
#' * `joint_improvement`: all outcomes improved beyond their MID,
#' * `joint_rope`: all outcomes inside their ROPE,
#' * `joint_deterioration`: all outcomes deteriorated beyond their MID,
#' * `joint_mixed`: everyone else (for example better on one outcome and
#'   worse or inside the ROPE on another).
#'
#' These four sum to 1 in every draw (their medians need not). The shares are
#' computed from the joint draws, so the correlation between outcomes within
#' and across people is kept: the joint share is generally not the product of
#' the shares of the single outcomes. A [joint_certainty()] object cannot be
#' used as `data` because it holds summaries, not draws.
#'
#' **Input requirements.** `data` must contain exactly one row per individual
#' and draw (within each `.by` group). Multiple time points, for example, must
#' be reduced to a single estimate per draw (such as a pre-post difference)
#' before calling this function, or be split via `.by`. All individuals within
#' a `.by` group must share the same set of draws, no value may be missing, and
#' every group needs at least two individuals (use [individual_certainty()]
#' for a single individual).
#'
#' **Memory.** `$draws` contains one row per `.by` group, `mid` step, and draw.
#' With 15,000 draws and a fine grid of about 100 `mid` values this is
#' millions of rows; use `keep_draws = FALSE` to skip it.
#'
#' @inheritParams individual_certainty
#' @param values <[`tidy-select`][dplyr::dplyr_tidy_select]> Optional. Two or
#'   more numeric columns with the draws of the outcomes (e.g.,
#'   `values = c(strength, anxiety)`); `mid` and `better_is` then need one value
#'   per outcome, see [joint_certainty()]. Cannot be combined with `value`
#'   (error `peoplenotp_error_ambiguous_value`). The default `NULL` analyses the
#'   single outcome `value`.
#' @param mid Minimal Important Difference threshold(s), as in
#'   [individual_certainty()]. With `values`, as in [joint_certainty()].
#' @param better_is Required polarity, `"lower"` or `"higher"`. With `values`,
#'   one polarity per outcome (or one for all), as in [joint_certainty()].
#' @param ci Credible interval width for the cohort shares (default `0.95`).
#' @param keep_draws Logical flag (`TRUE` by default). When `TRUE`, the
#'   per-draw shares are returned in `$draws`; when `FALSE`, `$draws` is
#'   `NULL`.
#'
#' @return An S3 list object of class `"pnp_cohort_certainty"` containing:
#'   * `$cohort_summary`: A [tibble::tibble()] with one row per `.by` group and
#'     `mid` step, containing any `.by` columns, `mid`, `rope_low`,
#'     `rope_high`, `n_individuals`, `n_draws`, and for each of `improvement`,
#'     `rope`, and `deterioration` the columns `<share>_median`,
#'     `<share>_ci_low`, `<share>_ci_high`, and `<share>_mean`.
#'   * `$draws`: A [tibble::tibble()] in wide format with one row per `.by`
#'     group, `mid` step, and draw, containing any `.by` columns, `mid`, the
#'     draw column, and the per-draw shares `improvement`, `rope`, and
#'     `deterioration` (or `NULL` if `keep_draws = FALSE`).
#'
#'   With `values`, `mid` is the label of the joint MID (e.g. `"20.0 / 15.0"`),
#'   `rope_low`/`rope_high` are replaced by `mid_<outcome>`,
#'   `rope_low_<outcome>`, and `rope_high_<outcome>`, and the four shares are
#'   `joint_improvement`, `joint_rope`, `joint_deterioration`, and
#'   `joint_mixed` (columns `joint_improvement_median`, `joint_mixed_ci_low`,
#'   and so on). The printed table has the rows `Joint improvement`,
#'   `Joint ROPE`, `Joint deterioration`, and `Mixed`; it is a summary of
#'   proportions, so there is no `plot()` method.
#'   * `$meta`: A list of metadata, see the section *Metadata*.
#'
#' @inheritSection individual_certainty Metadata
#'
#' @family certainty functions
#' @seealso [get_sensitivity_grid()] for the threshold-based alternative,
#'   [get_cohort_summary()] for the summary table, and
#'   [print.pnp_cohort_certainty()] for the printed layout.
#'
#' @examples
#' set.seed(8201)
#' n_id <- 20
#' n_draw <- 500
#' # Shared draw-level shift induces correlation across individuals
#' shift <- stats::rnorm(n_draw, sd = 2)
#' draws_df <- tibble::tibble(
#'   id = rep(seq_len(n_id), each = n_draw),
#'   group = rep(rep(c("Waitlist", "Intervention"), each = n_id / 2), each = n_draw),
#'   .draw = rep(seq_len(n_draw), times = n_id),
#'   .epred = stats::rnorm(
#'     n_id * n_draw,
#'     mean = rep(seq(-5, 25, length.out = n_id), each = n_draw),
#'     sd = 6
#'   ) + rep(shift, times = n_id)
#' )
#'
#' res <- cohort_certainty(
#'   draws_df,
#'   better_is = "higher",
#'   mid = c(-15, 15),
#'   .by = group
#' )
#'
#' res
#' get_cohort_summary(res)
#'
#' # Two outcomes at once: strength (higher is better, MID 20) and anxiety
#' # (lower is better, MID 15), changes correlated at about -0.8 across people
#' set.seed(7733)
#' n_id <- 40
#' n_draw <- 400
#' person <- cbind(
#'   strength = stats::rnorm(n_id, mean = 20, sd = 10),
#'   anxiety = -15
#' )
#' person[, "anxiety"] <- -15 - 0.8 * 8 / 10 * (person[, "strength"] - 20) +
#'   stats::rnorm(n_id, sd = 8 * sqrt(1 - 0.8^2))
#' two <- tibble::tibble(
#'   id = rep(seq_len(n_id), each = n_draw),
#'   .draw = rep(seq_len(n_draw), times = n_id),
#'   strength = rep(person[, "strength"], each = n_draw) +
#'     stats::rnorm(n_id * n_draw, sd = 4),
#'   anxiety = rep(person[, "anxiety"], each = n_draw) +
#'     stats::rnorm(n_id * n_draw, sd = 3)
#' )
#' joint <- cohort_certainty(
#'   two,
#'   values = c(strength, anxiety),
#'   mid = c(strength = 20, anxiety = 15),
#'   better_is = c(strength = "higher", anxiety = "lower")
#' )
#' joint
#'
#' # With r of about -0.8 the joint share clearly exceeds the product of the marginals
#' marginal_strength <- cohort_certainty(
#'   two, value = strength, mid = 20, better_is = "higher"
#' )
#' marginal_anxiety <- cohort_certainty(
#'   two, value = anxiety, mid = 15, better_is = "lower"
#' )
#' c(
#'   joint = get_cohort_summary(joint)$joint_improvement_mean,
#'   product_of_marginals =
#'     get_cohort_summary(marginal_strength)$improvement_mean *
#'     get_cohort_summary(marginal_anxiety)$improvement_mean
#' )
#'
#' @export
cohort_certainty <- function(
  data,
  mid,
  better_is,
  id = id,
  value = .epred,
  values = NULL,
  draw = .draw,
  .by = NULL,
  ci = 0.95,
  keep_draws = TRUE
) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg data} must be a data frame or tibble.",
        "i" = "Received an object of class {.cls {class(data)}}.",
        if (inherits(data, "pnp_certainty")) {
          c("i" = "Certainty objects hold summaries, not draws. Pass the posterior draws instead.")
        }
      ),
      class = error_class("bad_data")
    )
  }

  values_quo <- rlang::enquo(values)
  joint <- !rlang::quo_is_null(values_quo)
  if (joint && !missing(value)) {
    cli::cli_abort(
      c(
        "x" = "Arguments {.arg value} and {.arg values} cannot both be given.",
        "i" = "Use {.arg value} for one outcome and {.arg values} for two or more."
      ),
      class = error_class("ambiguous_value")
    )
  }

  if (missing(better_is)) {
    abort_missing_better_is("cohort_certainty")
  }
  if (!joint) {
    mid_info <- resolve_individual_mid(mid)
    mid_vals <- mid_info$mid_vals
    mid_bounds <- mid_info$mid_bounds
    better_is <- check_single_better_is(better_is)
  }

  check_ci(ci)

  check_flag(keep_draws, "keep_draws")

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
  if (is.null(id_name)) {
    cli::cli_abort(
      c(
        "x" = "{.fn cohort_certainty} requires an individual identifier column.",
        "i" = "Supply it via {.arg id}, or use {.fn individual_certainty} for single-case data."
      ),
      class = error_class("missing_column")
    )
  }
  if (joint) {
    value_names <- resolve_value_columns(ungrouped_data, values_quo)
    better_is <- resolve_joint_better_is(better_is, value_names)
    joint_mid <- resolve_joint_mid(mid, value_names)
    mid_vals <- joint_mid$mid_labels
  } else {
    value_names <- resolve_column_name(ungrouped_data, value_quo)
  }
  draw_name <- resolve_column_name(ungrouped_data, draw_quo)

  group_cols <- resolve_group_columns(
    data = data,
    ungrouped_data = ungrouped_data,
    by_quo = by_quo,
    id_name = id_name
  )
  group_cols <- setdiff(group_cols, c(value_names, draw_name))

  for (value_name in value_names) {
    value_vec <- ungrouped_data[[value_name]]
    if (!is.numeric(value_vec)) {
      cli::cli_abort(
        c(
          "x" = "Column {.code {value_name}} must be numeric.",
          "i" = "Column has class {.cls {class(value_vec)}}."
        ),
        class = error_class("bad_column_type")
      )
    }
  }

  s <- check_draw_structure(
    data = ungrouped_data,
    value_cols = value_names,
    id_col = id_name,
    draw_col = draw_name,
    group_cols = group_cols,
    fn = "cohort_certainty"
  )
  grp <- s$grp
  drw <- s$drw
  n_grp <- s$n_grp
  n_drw <- s$n_drw
  n_ind_grp <- s$n_ind_grp

  bin_key <- (as.numeric(grp$code) - 1) * n_drw + drw$code
  bins <- sort(unique(bin_key))
  bin_grp <- (bins - 1) %/% n_drw + 1
  bin_draw <- (bins - 1) %% n_drw + 1
  n_draws_grp <- tabulate(bin_grp, nbins = n_grp)

  if (any(n_ind_grp < 2L)) {
    cli::cli_abort(
      c(
        "x" = "{.fn cohort_certainty} needs at least two individuals{if (length(group_cols) > 0L) ' per {.arg .by} group'}.",
        "i" = "For a single individual, use {.fn individual_certainty}."
      ),
      class = error_class("single_individual")
    )
  }

  denom <- n_ind_grp[bin_grp]
  idx_by_grp <- split(seq_along(bins), bin_grp)
  share_names <- if (joint) {
    c("joint_improvement", "joint_rope", "joint_deterioration", "joint_mixed")
  } else {
    c("improvement", "rope", "deterioration")
  }
  n_steps <- if (joint) nrow(joint_mid$mid_grid) else nrow(mid_bounds)

  steps <- lapply(seq_len(n_steps), function(step_idx) {
    if (joint) {
      # A row counts only if the condition holds for all outcomes
      masks <- list(
        improvement = rep(TRUE, nrow(ungrouped_data)),
        rope = rep(TRUE, nrow(ungrouped_data)),
        deterioration = rep(TRUE, nrow(ungrouped_data))
      )
      for (vn in value_names) {
        m <- classify_draws(
          ungrouped_data[[vn]],
          joint_mid$rope_low_grid[[vn]][[step_idx]],
          joint_mid$rope_high_grid[[vn]][[step_idx]],
          better_is[[vn]]
        )
        masks <- Map(`&`, masks, m[names(masks)])
      }
      step_info <- tibble::tibble(mid = mid_vals[[step_idx]])
      for (vn in value_names) {
        step_info[[paste0("mid_", vn)]] <- joint_mid$mid_grid[[vn]][[step_idx]]
        step_info[[paste0("rope_low_", vn)]] <- joint_mid$rope_low_grid[[vn]][[step_idx]]
        step_info[[paste0("rope_high_", vn)]] <- joint_mid$rope_high_grid[[vn]][[step_idx]]
      }
    } else {
      r_low <- mid_bounds$rope_low[[step_idx]]
      r_high <- mid_bounds$rope_high[[step_idx]]
      masks <- classify_draws(value_vec, r_low, r_high, better_is)
      step_info <- tibble::tibble(
        mid = mid_bounds$mid[[step_idx]],
        rope_low = r_low,
        rope_high = r_high
      )
    }

    counts <- list(
      improvement = tabulate(bin_key[masks$improvement], nbins = n_grp * n_drw),
      rope = tabulate(bin_key[masks$rope], nbins = n_grp * n_drw),
      deterioration = tabulate(
        bin_key[masks$deterioration],
        nbins = n_grp * n_drw
      )
    )
    counts <- lapply(counts, function(x) x[bins])
    if (joint) {
      counts$mixed <- denom - counts$improvement - counts$rope - counts$deterioration
    }
    shares <- lapply(counts, function(x) x / denom)
    names(shares) <- share_names

    summary_rows <- lapply(seq_len(n_grp), function(g) {
      idx <- idx_by_grp[[g]]
      stats_list <- list()
      for (nm in share_names) {
        s <- summarise_share(shares[[nm]][idx], ci)
        stats_list[[paste0(nm, "_median")]] <- s$median
        stats_list[[paste0(nm, "_ci_low")]] <- s$ci_low
        stats_list[[paste0(nm, "_ci_high")]] <- s$ci_high
        stats_list[[paste0(nm, "_mean")]] <- s$mean
      }
      dplyr::bind_cols(
        grp$keys[g, , drop = FALSE],
        step_info,
        tibble::tibble(
          n_individuals = n_ind_grp[[g]],
          n_draws = n_draws_grp[[g]]
        ),
        tibble::as_tibble(stats_list)
      )
    })

    draws_step <- NULL
    if (isTRUE(keep_draws)) {
      draws_step <- dplyr::bind_cols(
        grp$keys[bin_grp, , drop = FALSE],
        stats::setNames(
          tibble::tibble(
            mid = rep(step_info$mid[[1]], length(bins)),
            drw$keys[[draw_name]][bin_draw]
          ),
          c("mid", draw_name)
        ),
        tibble::as_tibble(shares)
      )
    }

    list(summary = dplyr::bind_rows(summary_rows), draws = draws_step)
  })

  cohort_summary <- dplyr::bind_rows(lapply(steps, `[[`, "summary"))
  draws_out <- if (isTRUE(keep_draws)) {
    dplyr::bind_rows(lapply(steps, `[[`, "draws"))
  } else {
    NULL
  }

  mid_meta <- if (joint) {
    list(
      mid = mid_vals,
      mid_grid = joint_mid$mid_grid,
      rope_low_grid = joint_mid$rope_low_grid,
      rope_high_grid = joint_mid$rope_high_grid
    )
  } else {
    list(mid = mid_vals, mid_bounds = mid_bounds)
  }
  meta <- c(mid_meta, list(
    better_is = better_is,
    ci = ci,
    id_col = id_name,
    value_cols = value_names,
    draw_col = draw_name,
    group_cols = group_cols,
    group_levels = group_levels(ungrouped_data, group_cols),
    n_individuals = sum(n_ind_grp),
    n_unique_individuals = n_unique_ids(ungrouped_data, id_name),
    groups_are_scenarios = same_ids_in_all_groups(
      ungrouped_data,
      id_name,
      group_cols
    ),
    keep_draws = keep_draws
  ))

  structure(
    list(
      cohort_summary = tibble::as_tibble(cohort_summary),
      draws = if (is.null(draws_out)) NULL else tibble::as_tibble(draws_out),
      meta = meta
    ),
    class = c("pnp_cohort_certainty", "pnp_certainty")
  )
}

#' Number of distinct individuals in `data`
#' @noRd
n_unique_ids <- function(data, id_col) {
  if (is.null(id_col)) {
    return(NULL)
  }
  length(unique(data[[id_col]]))
}

#' Does the same set of ids appear in every `.by` group?
#'
#' Then the groups are scenarios (the same individuals analysed under several
#' conditions), not subgroups.
#'
#' @noRd
same_ids_in_all_groups <- function(data, id_col, group_cols) {
  if (is.null(id_col)) {
    return(FALSE)
  }
  if (length(group_cols) == 0L) {
    return(FALSE)
  }
  key <- do.call(
    paste,
    c(lapply(group_cols, function(col) as.character(data[[col]])), sep = "\r")
  )
  sets <- lapply(split(as.character(data[[id_col]]), key), function(i) {
    sort(unique(i))
  })
  length(sets) > 1L && all(vapply(sets[-1], identical, logical(1), sets[[1]]))
}

