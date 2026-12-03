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
#'   * `$meta`: A list of metadata (`mid`, `mid_bounds`, `better_is`, `ci`,
#'     `id_col`, `group_cols`, `value_col`, `draw_col`, and `keep_draws`).
#'
#' @seealso [individual_certainty()], [get_sensitivity_grid()],
#'   [get_cohort_summary()]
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
#' @export
cohort_certainty <- function(
  data,
  mid,
  better_is = c("lower", "higher"),
  id = id,
  value = .epred,
  draw = .draw,
  .by = NULL,
  ci = 0.95,
  keep_draws = TRUE
) {
  if (!is.data.frame(data)) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg data} must be a data frame or tibble.",
        "i" = "Received an object of class {.cls {class(data)}}."
      ),
      class = "peoplenotp_error_bad_data"
    )
  }

  mid_info <- resolve_individual_mid(mid)
  mid_vals <- mid_info$mid_vals
  mid_bounds <- mid_info$mid_bounds

  better_is <- check_single_better_is(better_is)

  if (
    !is.numeric(ci) ||
      length(ci) != 1L ||
      is.na(ci) ||
      ci <= 0 ||
      ci >= 1
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg ci} must be a single numeric value strictly between 0 and 1.",
        "i" = "Received {.val {ci}}."
      ),
      class = c("peoplenotp_error_bad_ci", "peoplenotp_error_bad_ci_width")
    )
  }

  if (!is.logical(keep_draws) || length(keep_draws) != 1L || is.na(keep_draws)) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg keep_draws} must be a single non-missing logical value (`TRUE` or `FALSE`).",
        "i" = "Received {.val {keep_draws}}."
      ),
      class = "peoplenotp_error_bad_flag"
    )
  }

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
      class = "peoplenotp_error_missing_column"
    )
  }
  value_name <- resolve_column_name(ungrouped_data, value_quo)
  draw_name <- resolve_column_name(ungrouped_data, draw_quo)

  group_cols <- resolve_group_columns(
    data = data,
    ungrouped_data = ungrouped_data,
    by_quo = by_quo,
    id_name = id_name
  )
  group_cols <- setdiff(group_cols, c(value_name, draw_name))

  value_vec <- ungrouped_data[[value_name]]
  if (!is.numeric(value_vec)) {
    cli::cli_abort(
      c(
        "x" = "Column {.code {value_name}} must be numeric.",
        "i" = "Column has class {.cls {class(value_vec)}}."
      ),
      class = "peoplenotp_error_bad_column_type"
    )
  }

  check_cols <- c(value_name, id_name, draw_name, group_cols)
  na_cols <- check_cols[vapply(
    check_cols,
    function(col) anyNA(ungrouped_data[[col]]),
    logical(1)
  )]
  if (length(na_cols) > 0L) {
    cli::cli_abort(
      c(
        "x" = "Missing values found in column(s) {.code {na_cols}}.",
        "i" = "The per-draw cohort share is undefined with missing values; remove or impute them first."
      ),
      class = "peoplenotp_error_missing_values"
    )
  }

  grp <- group_codes(ungrouped_data, group_cols)
  ids <- group_codes(ungrouped_data, id_name)
  drw <- group_codes(ungrouped_data, draw_name)
  n_grp <- nrow(grp$keys)
  n_id <- nrow(ids$keys)
  n_drw <- nrow(drw$keys)

  row_key <- (as.numeric(grp$code) - 1) * n_id + (ids$code - 1)
  row_key <- row_key * n_drw + drw$code
  dup_rows <- which(duplicated(row_key))
  if (length(dup_rows) > 0L) {
    first <- dup_rows[[1]]
    cli::cli_abort(
      c(
        "x" = "Found {length(dup_rows)} duplicated row{?s} per individual and draw.",
        "i" = "Example: {.code {id_name}} = {.val {ungrouped_data[[id_name]][[first]]}}, {.code {draw_name}} = {.val {ungrouped_data[[draw_name]][[first]]}}.",
        "i" = "{.fn cohort_certainty} needs exactly one row per individual and draw (within {.arg .by}). Reduce multiple time points to one value per draw first, or add the time variable to {.arg .by}."
      ),
      class = "peoplenotp_error_duplicate_draws"
    )
  }

  pair_id <- (as.numeric(grp$code) - 1) * n_id + ids$code
  draws_per_pair <- tabulate(pair_id, nbins = n_grp * n_id)
  pair_present <- which(draws_per_pair > 0)
  pair_grp <- (pair_present - 1) %/% n_id + 1

  bin_key <- (as.numeric(grp$code) - 1) * n_drw + drw$code
  bins <- sort(unique(bin_key))
  bin_grp <- (bins - 1) %/% n_drw + 1
  bin_draw <- (bins - 1) %% n_drw + 1
  n_draws_grp <- tabulate(bin_grp, nbins = n_grp)
  n_ind_grp <- tabulate(pair_grp, nbins = n_grp)

  unequal <- draws_per_pair[pair_present] != n_draws_grp[pair_grp]
  if (any(unequal)) {
    bad_ids <- ids$keys[[id_name]][(pair_present[unequal] - 1) %% n_id + 1]
    cli::cli_abort(
      c(
        "x" = "All individuals must have the same set of draws (within {.arg .by}).",
        "i" = "{length(bad_ids)} individual{?s} with a different number of draws, e.g. {.val {utils::head(bad_ids, 5)}}."
      ),
      class = "peoplenotp_error_unequal_draws"
    )
  }

  if (any(n_ind_grp < 2L)) {
    cli::cli_abort(
      c(
        "x" = "{.fn cohort_certainty} needs at least two individuals{if (length(group_cols) > 0L) ' per {.arg .by} group'}.",
        "i" = "For a single individual, use {.fn individual_certainty}."
      ),
      class = "peoplenotp_error_single_individual"
    )
  }

  denom <- n_ind_grp[bin_grp]
  idx_by_grp <- split(seq_along(bins), bin_grp)
  share_names <- c("improvement", "rope", "deterioration")

  steps <- lapply(seq_len(nrow(mid_bounds)), function(step_idx) {
    r_low <- mid_bounds$rope_low[[step_idx]]
    r_high <- mid_bounds$rope_high[[step_idx]]
    masks <- classify_draws(value_vec, r_low, r_high, better_is)

    shares <- list(
      improvement = tabulate(bin_key[masks$improvement], nbins = n_grp * n_drw),
      rope = tabulate(bin_key[masks$rope], nbins = n_grp * n_drw),
      deterioration = tabulate(
        bin_key[masks$deterioration],
        nbins = n_grp * n_drw
      )
    )
    shares <- lapply(shares, function(counts) counts[bins] / denom)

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
        tibble::tibble(
          mid = mid_bounds$mid[[step_idx]],
          rope_low = r_low,
          rope_high = r_high,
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
            mid = rep(mid_bounds$mid[[step_idx]], length(bins)),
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

  meta <- list(
    mid = mid_vals,
    mid_bounds = mid_bounds,
    better_is = better_is,
    ci = ci,
    id_col = id_name,
    group_cols = group_cols,
    value_col = value_name,
    draw_col = draw_name,
    keep_draws = keep_draws
  )

  structure(
    list(
      cohort_summary = tibble::as_tibble(cohort_summary),
      draws = if (is.null(draws_out)) NULL else tibble::as_tibble(draws_out),
      meta = meta
    ),
    class = c("pnp_cohort_certainty", "pnp_certainty")
  )
}

#' Print method for `pnp_cohort_certainty` objects
#'
#' @param x An object of class `"pnp_cohort_certainty"`.
#' @param digits Number of decimal places for percentages (default `1`).
#' @param ... Additional arguments passed to [insight::export_table()].
#'
#' @return Invisibly returns `x`.
#' @export
print.pnp_cohort_certainty <- function(x, digits = 1, ...) {
  validate_cohort_object(x)

  summary_df <- x$cohort_summary
  group_cols <- x$meta$group_cols %||% character(0)
  ci_pct <- round((x$meta$ci %||% 0.95) * 100)

  fmt_cell <- function(share) {
    sprintf(
      paste0("%.", digits, "f [%.", digits, "f, %.", digits, "f]"),
      summary_df[[paste0(share, "_median")]] * 100,
      summary_df[[paste0(share, "_ci_low")]] * 100,
      summary_df[[paste0(share, "_ci_high")]] * 100
    )
  }

  mid_display <- if (is.numeric(summary_df$mid)) {
    format(summary_df$mid, trim = TRUE, nsmall = 1)
  } else {
    as.character(summary_df$mid)
  }

  display_df <- data.frame(
    MID = mid_display,
    N = summary_df$n_individuals,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  unit_lbl <- paste0(" (% median [", ci_pct, "% CrI])")
  display_df[[paste0("Improvement", unit_lbl)]] <- fmt_cell("improvement")
  display_df[[paste0("ROPE", unit_lbl)]] <- fmt_cell("rope")
  display_df[[paste0("Deterioration", unit_lbl)]] <- fmt_cell("deterioration")

  dots <- list(...)
  if (!"table_width" %in% names(dots)) {
    dots$table_width <- Inf
  }
  title_base <- "# Cohort Clinical Significance Summary"

  if (length(group_cols) == 0L) {
    out <- do.call(
      insight::export_table,
      c(list(x = display_df, title = title_base), dots)
    )
  } else {
    grp_rows <- dplyr::distinct(
      summary_df,
      dplyr::across(dplyr::all_of(group_cols))
    )
    table_list <- vector("list", nrow(grp_rows))
    title_list <- vector("list", nrow(grp_rows))

    for (i in seq_len(nrow(grp_rows))) {
      grp_row <- grp_rows[i, , drop = FALSE]
      keep <- dplyr::semi_join(
        dplyr::mutate(summary_df, .row_id = dplyr::row_number()),
        grp_row,
        by = group_cols
      )$.row_id
      sub_df <- display_df[keep, , drop = FALSE]
      rownames(sub_df) <- NULL

      grp_label <- paste(
        vapply(
          group_cols,
          function(col) paste0(col, " = ", as.character(grp_row[[col]])),
          character(1)
        ),
        collapse = ", "
      )
      table_list[[i]] <- sub_df
      title_list[[i]] <- paste0(title_base, " (", grp_label, ")")
    }

    out <- do.call(
      insight::export_table,
      c(list(x = table_list, title = title_list), dots)
    )
  }

  cat(out, "\n", sep = "")
  invisible(x)
}

#' Resolve and validate a scalar `better_is` argument
#'
#' @param better_is User-supplied `better_is` argument.
#'
#' @return `"lower"` or `"higher"`.
#' @noRd
check_single_better_is <- function(better_is) {
  if (identical(better_is, c("lower", "higher"))) {
    better_is <- "lower"
  }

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
      class = "peoplenotp_error_bad_better_is"
    )
  }

  better_is
}

#' Integer group codes and the matching key table
#'
#' @param data A data frame.
#' @param cols Character vector of column names (may be empty).
#'
#' @return A list with `code` (integer vector, one entry per row) and `keys`
#'   (tibble with one row per observed group, row `k` matching code `k`).
#' @noRd
group_codes <- function(data, cols) {
  if (length(cols) == 0L) {
    return(list(code = rep(1L, nrow(data)), keys = tibble::tibble(.rows = 1L)))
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

#' Validate that an input is a `pnp_cohort_certainty` object
#'
#' @param x Object to validate.
#'
#' @return Invisibly returns `TRUE` or aborts with class
#'   `"peoplenotp_error_bad_object"`.
#' @noRd
validate_cohort_object <- function(x) {
  if (!inherits(x, "pnp_cohort_certainty")) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg x} must be a {.cls pnp_cohort_certainty} object.",
        "i" = "Received an object of class {.cls {class(x)}}."
      ),
      class = "peoplenotp_error_bad_object"
    )
  }
  invisible(TRUE)
}
