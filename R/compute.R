#' Individual summary with direction-generic probability columns
#'
#' Joint results store `joint_improvement_prob` and
#' `joint_deterioration_prob`; this maps them to `improvement_prob` and
#' `deterioration_prob` so that the sensitivity grid works for both classes.
#'
#' @param x A `pnp_individual_certainty` or `pnp_joint_certainty` object.
#'
#' @return A tibble.
#' @noRd
direction_summary <- function(x) {
  if (inherits(x, "pnp_joint_certainty")) {
    return(dplyr::mutate(
      x$individual_summary,
      improvement_prob = joint_improvement_prob,
      deterioration_prob = joint_deterioration_prob
    ))
  }
  x$individual_summary
}

#' Count individuals at or above each certainty threshold
#'
#' Single source of the sensitivity grid used by `get_sensitivity_grid()` and
#' the sensitivity heatmap.
#'
#' @param individual_summary Tibble with `mid`, `improvement_prob`, and
#'   `deterioration_prob` (see `direction_summary()`).
#' @param thresholds Numeric vector of thresholds in `(0, 1]`.
#' @param group_cols Character vector of `.by` column names.
#'
#' @return A tibble with the `.by` columns, `mid`, `n_total`, `n_imp`,
#'   `n_det`, `prop_imp`, `prop_det`, and `threshold`.
#' @noRd
count_certain <- function(individual_summary, thresholds, group_cols) {
  summary_by <- c(group_cols, "mid")
  thresh_list <- lapply(sort(unique(thresholds)), function(t_val) {
    agg <- dplyr::summarise(
      individual_summary,
      n_total = dplyr::n(),
      n_imp = sum(improvement_prob >= t_val, na.rm = TRUE),
      n_det = sum(deterioration_prob >= t_val, na.rm = TRUE),
      prop_imp = n_imp / n_total,
      prop_det = n_det / n_total,
      .by = dplyr::all_of(summary_by)
    )
    agg$threshold <- t_val
    agg
  })
  dplyr::bind_rows(thresh_list)
}

#' Build summarized sensitivity grid from `$individual_summary`
#'
#' @param individual_summary Tibble from `x$individual_summary`.
#' @param selected_mids Numeric vector of MID values to include.
#' @param thresholds Sorted numeric vector of probability thresholds.
#' @param group_cols Character vector of grouping column names.
#' @param direction `"both"`, `"improvement"`, or `"deterioration"`.
#' @param t_base Minimum threshold value used as mirror baseline.
#' @param t_step Step height of each threshold tile.
#'
#' @return A summarized tibble for plotting with `geom_tile()`.
#' @noRd
build_sensitivity_grid <- function(
  individual_summary,
  selected_mids,
  thresholds,
  group_cols = character(0),
  direction = "both",
  t_base = min(thresholds),
  t_step = 0.01
) {
  sub_df <- dplyr::filter(individual_summary, mid %in% selected_mids)
  combined <- count_certain(sub_df, thresholds, group_cols)
  combined <- dplyr::select(combined, -n_imp, -n_det)
  combined$tile_height <- t_step

  if (direction == "improvement") {
    return(
      dplyr::mutate(
        combined,
        direction = "Improvement",
        y_tile = threshold,
        prop_certain = prop_imp,
        prop_signed = prop_imp
      )
    )
  }

  if (direction == "deterioration") {
    return(
      dplyr::mutate(
        combined,
        direction = "Deterioration",
        y_tile = threshold,
        prop_certain = prop_det,
        prop_signed = prop_det
      )
    )
  }

  imp_rows <- dplyr::mutate(
    combined,
    direction = "Improvement",
    y_tile = (threshold - t_base) + t_step / 2,
    prop_certain = prop_imp,
    prop_signed = prop_imp
  )
  det_rows <- dplyr::mutate(
    combined,
    direction = "Deterioration",
    y_tile = -(threshold - t_base) - t_step / 2,
    prop_certain = prop_det,
    prop_signed = -prop_det
  )

  dplyr::bind_rows(imp_rows, det_rows)
}

#' Ordered directed Makowski tier factor levels (6-Tier symmetric)
#'
#' @return Character vector of length 6.
#' @noRd
makowski_tier_levels <- function() {
  c(
    "Definite Deterioration (>99%)",
    "Probable Deterioration (>97.5%)",
    "Undecided",
    "Practically Equivalent (>97.5% ROPE)",
    "Probable Improvement (>97.5%)",
    "Definite Improvement (>99%)"
  )
}

#' Classify directional and ROPE probabilities into ordered Makowski evidence tiers
#'
#' @param rope_prob Numeric vector of ROPE probabilities in `[0, 1]`.
#' @param imp_prob Numeric vector of improvement probabilities in `[0, 1]`.
#' @param det_prob Numeric vector of deterioration probabilities in `[0, 1]`.
#'
#' @return Ordered factor.
#' @noRd
assign_makowski_tier <- function(rope_prob, imp_prob, det_prob) {
  tiers <- dplyr::case_when(
    det_prob > 0.99 ~ "Definite Deterioration (>99%)",
    det_prob > 0.975 ~ "Probable Deterioration (>97.5%)",
    rope_prob > 0.975 ~ "Practically Equivalent (>97.5% ROPE)",
    imp_prob > 0.99 ~ "Definite Improvement (>99%)",
    imp_prob > 0.975 ~ "Probable Improvement (>97.5%)",
    TRUE ~ "Undecided"
  )

  factor(tiers, levels = makowski_tier_levels(), ordered = TRUE)
}

#' Compute MID-invariant individual summary metrics
#'
#' @param draws Numeric vector of posterior draws.
#' @param ci Credible interval width.
#'
#' @return A single-row tibble with `median`, `ci_low`, `ci_high`, and `pd`.
#' @noRd
compute_individual_base <- function(draws, ci) {
  qi <- tidybayes::median_qi(draws, .width = ci)
  pd_val <- max(
    mean(draws > 0, na.rm = TRUE),
    mean(draws < 0, na.rm = TRUE)
  )

  tibble::tibble(
    median = qi$y,
    ci_low = qi$ymin,
    ci_high = qi$ymax,
    pd = pd_val
  )
}

#' Classify draws into ROPE, improvement, and deterioration
#'
#' Single source of truth for the boundary and direction rules: the ROPE is
#' inclusive (`rope_low <= x <= rope_high`), improvement and deterioration are
#' strict. Shared by `individual_certainty()` and `cohort_certainty()`.
#'
#' @param draws Numeric vector of posterior draws.
#' @param rope_low Lower ROPE boundary.
#' @param rope_high Upper ROPE boundary.
#' @param better_is `"lower"` or `"higher"`.
#'
#' @return A list of three logical vectors (`rope`, `improvement`,
#'   `deterioration`) with the length of `draws`.
#' @noRd
classify_draws <- function(draws, rope_low, rope_high, better_is) {
  below <- draws < rope_low
  above <- draws > rope_high

  list(
    rope = draws >= rope_low & draws <= rope_high,
    improvement = if (better_is == "lower") below else above,
    deterioration = if (better_is == "lower") above else below
  )
}

#' Compute MID-specific individual ROPE metrics
#'
#' @param draws Numeric vector of posterior draws.
#' @param m MID step value or label.
#' @param rope_low Lower ROPE boundary.
#' @param rope_high Upper ROPE boundary.
#' @param better_is `"lower"` or `"higher"`.
#'
#' @return A single-row tibble.
#' @noRd
compute_individual_mid <- function(
  draws,
  m,
  rope_low = -m,
  rope_high = m,
  better_is
) {
  masks <- classify_draws(draws, rope_low, rope_high, better_is)
  rope_prob <- mean(masks$rope, na.rm = TRUE)
  imp_prob <- mean(masks$improvement, na.rm = TRUE)
  det_prob <- mean(masks$deterioration, na.rm = TRUE)

  dir_cert <- pmax(imp_prob, det_prob)
  signed_cert <- imp_prob - det_prob

  tibble::tibble(
    mid = m,
    rope_low = rope_low,
    rope_high = rope_high,
    rope_prob = rope_prob,
    improvement_prob = imp_prob,
    deterioration_prob = det_prob,
    directed_certainty = dir_cert,
    signed_certainty = signed_cert,
    makowski_tier = assign_makowski_tier(rope_prob, imp_prob, det_prob)
  )
}

#' Build long evidence matrix counts and proportions (optionally stratified)
#'
#' @param individual_summary Individual summary tibble.
#' @param mid_vals Numeric vector of MID values.
#' @param group_cols Character vector of additional grouping column names.
#'
#' @return A tibble with `group_cols` (if any), `makowski_tier`, `mid`, `n`,
#'   `prop`.
#' @noRd
build_evidence_matrix_long <- function(
  individual_summary,
  mid_vals,
  group_cols = character(0)
) {
  all_tiers <- factor(
    makowski_tier_levels(),
    levels = makowski_tier_levels(),
    ordered = TRUE
  )

  if (length(group_cols) == 0L) {
    n_individuals <- nrow(dplyr::filter(
      individual_summary,
      mid == mid_vals[[1]]
    ))
    grid <- tidyr::expand_grid(
      makowski_tier = all_tiers,
      mid = mid_vals
    )

    counts <- dplyr::summarise(
      individual_summary,
      n = dplyr::n(),
      .by = c(makowski_tier, mid)
    )

    return(
      dplyr::left_join(grid, counts, by = c("makowski_tier", "mid")) |>
        dplyr::mutate(
          n = dplyr::coalesce(n, 0L),
          prop = if (n_individuals > 0L) n / n_individuals else 0
        )
    )
  }

  first_mid_df <- dplyr::filter(individual_summary, mid == mid_vals[[1]])
  grp_totals <- dplyr::summarise(
    first_mid_df,
    n_group = dplyr::n(),
    .by = dplyr::all_of(group_cols)
  )

  grid <- tidyr::expand_grid(
    grp_totals,
    makowski_tier = all_tiers,
    mid = mid_vals
  )

  counts <- dplyr::summarise(
    individual_summary,
    n = dplyr::n(),
    .by = c(dplyr::all_of(group_cols), makowski_tier, mid)
  )

  dplyr::left_join(
    grid,
    counts,
    by = c(group_cols, "makowski_tier", "mid")
  ) |>
    dplyr::mutate(
      n = dplyr::coalesce(n, 0L),
      prop = ifelse(n_group > 0L, n / n_group, 0)
    ) |>
    dplyr::select(-n_group)
}

#' Compute MID-invariant summaries for each outcome of a joint analysis
#'
#' Applies `compute_individual_base()` per outcome and suffixes the columns
#' with the outcome name (`median_<outcome>`, `ci_low_<outcome>`, ...).
#'
#' @param df_sub Data frame of draws for one individual.
#' @param value_names Outcome column names.
#' @param ci Credible interval width.
#'
#' @return A single-row tibble.
#' @noRd
compute_joint_base <- function(df_sub, value_names, ci) {
  out_list <- list()
  for (vn in value_names) {
    base <- compute_individual_base(df_sub[[vn]], ci = ci)
    for (col in names(base)) {
      out_list[[paste0(col, "_", vn)]] <- base[[col]]
    }
  }
  tibble::as_tibble(out_list)
}

#' Compute joint ROPE probabilities for one joint MID step
#'
#' Classifies each outcome's draws with `classify_draws()` and combines the
#' masks row-wise (per draw), so the posterior correlation between outcomes is
#' respected.
#'
#' @return A single-row tibble.
#' @noRd
compute_joint_mid_step <- function(
  df_sub,
  value_names,
  step_mids,
  step_lows,
  step_highs,
  step_label,
  better_is_vec,
  include_marginals = FALSE
) {
  n_draws <- nrow(df_sub)
  all_pd_dom <- rep(TRUE, n_draws)
  all_rope <- rep(TRUE, n_draws)
  all_imp <- rep(TRUE, n_draws)
  all_det <- rep(TRUE, n_draws)

  out_list <- list(mid = step_label)
  for (vn in value_names) {
    out_list[[paste0("mid_", vn)]] <- unname(step_mids[[vn]])
    out_list[[paste0("rope_low_", vn)]] <- unname(step_lows[[vn]])
    out_list[[paste0("rope_high_", vn)]] <- unname(step_highs[[vn]])
  }

  for (vn in value_names) {
    draws <- df_sub[[vn]]
    r_low <- step_lows[[vn]]
    r_high <- step_highs[[vn]]
    dir <- better_is_vec[[vn]]

    pos_prop <- mean(draws > 0, na.rm = TRUE)
    neg_prop <- mean(draws < 0, na.rm = TRUE)
    dom_mask <- if (pos_prop >= neg_prop) draws > 0 else draws < 0

    masks <- classify_draws(draws, r_low, r_high, dir)
    rope_mask <- masks$rope
    imp_mask <- masks$improvement
    det_mask <- masks$deterioration

    all_pd_dom <- all_pd_dom & dom_mask
    all_rope <- all_rope & rope_mask
    all_imp <- all_imp & imp_mask
    all_det <- all_det & det_mask

    if (isTRUE(include_marginals)) {
      out_list[[paste0("rope_prob_", vn)]] <- mean(rope_mask, na.rm = TRUE)
      out_list[[paste0("improvement_prob_", vn)]] <- mean(imp_mask, na.rm = TRUE)
      out_list[[paste0("deterioration_prob_", vn)]] <- mean(
        det_mask,
        na.rm = TRUE
      )
    }
  }

  joint_pd <- mean(all_pd_dom, na.rm = TRUE)
  joint_rope_prob <- mean(all_rope, na.rm = TRUE)
  joint_imp_prob <- mean(all_imp, na.rm = TRUE)
  joint_det_prob <- mean(all_det, na.rm = TRUE)

  dir_cert <- pmax(joint_imp_prob, joint_det_prob)
  signed_cert <- joint_imp_prob - joint_det_prob

  out_list$joint_pd <- joint_pd
  out_list$joint_rope_prob <- joint_rope_prob
  out_list$joint_improvement_prob <- joint_imp_prob
  out_list$joint_deterioration_prob <- joint_det_prob
  out_list$directed_certainty <- dir_cert
  out_list$signed_certainty <- signed_cert
  out_list$makowski_tier <- assign_makowski_tier(
    joint_rope_prob,
    joint_imp_prob,
    joint_det_prob
  )

  tibble::as_tibble(out_list)
}

#' Values of one `.by` column in display order
#'
#' Factors follow their levels (unused levels dropped); all other types follow
#' the order of first appearance.
#'
#' @param x A vector.
#' @return Character vector of the distinct values of `x`.
#' @noRd
group_level_order <- function(x) {
  vals <- as.character(x)
  if (is.factor(x)) {
    lv <- levels(x)
    return(lv[lv %in% vals])
  }
  unique(vals)
}

#' Display order of the values of each `.by` column
#'
#' Stored in `meta$group_levels` so that prints, extractors, and plots share
#' one order.
#'
#' @param data A data frame.
#' @param cols Character vector of `.by` column names.
#' @return Named list of character vectors.
#' @noRd
group_levels <- function(data, cols) {
  stats::setNames(lapply(cols, function(col) group_level_order(data[[col]])), cols)
}

#' Row order that sorts groups by the display order of their columns
#'
#' Groups are ordered by the first `.by` column, then the second, and so on.
#' Rows of the same group keep their order.
#'
#' @param df A data frame containing `cols`.
#' @param levels Output of `group_levels()`.
#' @param cols Character vector of `.by` column names.
#' @return Integer vector for `df[order, ]`.
#' @noRd
group_order <- function(df, levels, cols) {
  if (length(cols) == 0L) {
    return(seq_len(nrow(df)))
  }
  ranks <- lapply(cols, function(col) match(as.character(df[[col]]), levels[[col]]))
  do.call(order, unname(ranks))
}

#' Make the `.by` columns of a plot data frame factors in display order
#'
#' `facet_wrap()` orders panels by factor levels (alphabetically for other
#' types), so this makes the panels follow `meta$group_levels`.
#'
#' @param df A data frame.
#' @param meta The `meta` list of a certainty object.
#' @noRd
apply_group_levels <- function(df, meta) {
  for (col in intersect(meta$group_cols, names(df))) {
    lv <- meta$group_levels[[col]] %||% group_level_order(df[[col]])
    df[[col]] <- factor(as.character(df[[col]]), levels = lv)
  }
  df
}

#' Integer group codes and the matching key table
#'
#' @param data A data frame.
#' @param cols Character vector of column names (may be empty).
#' @param first_appearance Whether groups are numbered in display order, that
#'   is, by factor levels or else by first appearance in `data` (`TRUE`), or in
#'   sorted order (`FALSE`, default).
#'
#' @return A list with `code` (integer vector, one entry per row) and `keys`
#'   (tibble with one row per observed group, row `k` matching code `k`).
#' @noRd
group_codes <- function(data, cols, first_appearance = FALSE) {
  if (length(cols) == 0L) {
    return(list(code = rep(1L, nrow(data)), keys = tibble::tibble(.rows = 1L)))
  }

  if (isTRUE(first_appearance)) {
    df <- tibble::as_tibble(data[cols])
    keys <- dplyr::distinct(df)
    keys <- keys[group_order(keys, group_levels(df, cols), cols), , drop = FALSE]
    keys$.pnp_code <- seq_len(nrow(keys))
    code <- dplyr::left_join(df, keys, by = cols)$.pnp_code
    keys$.pnp_code <- NULL
    return(list(code = code, keys = keys))
  }

  grouped <- dplyr::group_by(
    tibble::as_tibble(data[cols]),
    !!!rlang::syms(cols)
  )
  list(
    code = dplyr::group_indices(grouped),
    keys = dplyr::group_keys(grouped)
  )
}

#' Summarize one vector of per-draw shares
#'
#' @param x Numeric vector of per-draw shares.
#' @param ci Credible interval width.
#'
#' @return A list with `median`, `ci_low`, `ci_high`, and `mean`.
#' @noRd
summarise_share <- function(x, ci) {
  qi <- tidybayes::median_qi(x, .width = ci)
  list(
    median = qi$y,
    ci_low = qi$ymin,
    ci_high = qi$ymax,
    mean = mean(x)
  )
}
