#' Print method for `pnp_individual_certainty` objects
#'
#' @param x An object of class `"pnp_individual_certainty"`.
#' @param format Character string specifying cell format: `"both"` (default,
#'   `n (%)`), `"count"` (`n`), or `"prop"` (`%`).
#' @param digits Number of decimal places for percentages (default `1`).
#' @param mid_select Optional numeric scalar or vector selecting which `mid`
#'   threshold(s) from `x$meta$mid` to display as columns in the printed
#'   Evidence Matrix. When `NULL` (default), displays the single `mid` if only
#'   one was computed, both `min` and `max` if two were computed, or the `min`,
#'   `middle`, and `max` values of the `mid` sequence if three or more were
#'   computed.
#' @param ... Additional arguments passed to [insight::export_table()].
#'
#' @return Invisibly returns `x`.
#' @export
print.pnp_individual_certainty <- function(
  x,
  format = c("both", "count", "prop"),
  digits = 1,
  mid_select = NULL,
  ...
) {
  format <- check_print_format(format)

  selected_mids <- resolve_print_mids(
    available_mids = x$meta$mid,
    mid_select = mid_select,
    mid_bounds = x$meta$mid_bounds
  )

  if (identical(x$meta$n_individuals, 1L)) {
    single_out <- format_single_case_summary(
      x = x,
      selected_mids = selected_mids,
      digits = digits,
      ...
    )
    cat(single_out, "\n", sep = "")
    return(invisible(x))
  }

  print_evidence_matrix(
    x,
    selected_mids = selected_mids,
    format = format,
    digits = digits,
    title = "# Clinical Significance Evidence Matrix",
    ...
  )
  invisible(x)
}

#' Print method for `pnp_joint_certainty` objects
#'
#' @param x An object of class `"pnp_joint_certainty"`.
#' @param format Character string specifying cell format: `"both"` (default,
#'   `n (%)`), `"count"` (`n`), or `"prop"` (`%`).
#' @param digits Number of decimal places for percentages (default `1`).
#' @param mid_select Optional character vector of joint `mid` labels (from
#'   `x$meta$mid`) or numeric vector of length $K$ (one MID value per outcome)
#'   selecting which joint `mid` threshold(s) to display as columns in the
#'   printed Evidence Matrix. When `NULL` (default), displays up to three
#'   representative steps (`min`, `middle`, and `max`).
#' @param ... Additional arguments passed to [insight::export_table()].
#'
#' @return Invisibly returns `x`.
#' @export
print.pnp_joint_certainty <- function(
  x,
  format = c("both", "count", "prop"),
  digits = 1,
  mid_select = NULL,
  ...
) {
  format <- check_print_format(format)

  selected_mids <- resolve_joint_mid_select(
    meta = x$meta,
    mid_select = mid_select,
    single = FALSE,
    default_all = FALSE
  )

  if (identical(x$meta$n_individuals, 1L)) {
    single_out <- format_joint_single_case_summary(
      x = x,
      selected_mids = selected_mids,
      digits = digits,
      ...
    )
    cat(single_out, "\n", sep = "")
    return(invisible(x))
  }

  print_evidence_matrix(
    x,
    selected_mids = selected_mids,
    format = format,
    digits = digits,
    title = "# Joint Clinical Significance Evidence Matrix",
    ...
  )
  invisible(x)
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

      table_list[[i]] <- sub_df
      title_list[[i]] <- paste0(
        title_base,
        " (",
        group_label(grp_row, group_cols),
        ")"
      )
    }

    out <- do.call(
      insight::export_table,
      c(list(x = table_list, title = title_list), dots)
    )
  }

  cat(out, "\n", sep = "")
  invisible(x)
}

#' Validate the `format` argument of the print methods
#'
#' @param format User-supplied `format`.
#' @param call Environment reported as the error call.
#'
#' @return `"both"`, `"count"`, or `"prop"`.
#' @noRd
check_print_format <- function(format, call = rlang::caller_env()) {
  if (identical(format, c("both", "count", "prop"))) {
    format <- "both"
  }

  if (
    !is.character(format) ||
      length(format) != 1L ||
      is.na(format) ||
      !format %in% c("both", "count", "prop")
  ) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg format} must be one of {.val both}, {.val count}, or {.val prop}.",
        "i" = "Received {.val {format}}."
      ),
      class = error_class("bad_format"),
      call = call
    )
  }

  format
}

#' Label of one `.by` group (or id) for table titles
#'
#' @param row A one-row data frame.
#' @param cols Column names to include.
#'
#' @return A string such as `"group = Waitlist, site = A"`.
#' @noRd
group_label <- function(row, cols) {
  paste(
    vapply(
      cols,
      function(col) paste0(col, " = ", as.character(row[[col]][[1]])),
      character(1)
    ),
    collapse = ", "
  )
}

#' Format proportions as percentages with a fixed number of decimals
#'
#' @param p Numeric vector of proportions in `[0, 1]`.
#' @param digits Number of decimals.
#'
#' @return Character vector such as `"62.3%"`.
#' @noRd
format_pct <- function(p, digits) {
  sprintf(paste0("%.", digits, "f%%"), p * 100)
}

#' Print the evidence matrix of an individual or joint certainty object
#'
#' One table, or one table per `.by` group.
#'
#' @param x A `pnp_individual_certainty` or `pnp_joint_certainty` object.
#' @param selected_mids MIDs to show as columns.
#' @param format,digits Passed to `format_evidence_matrix_wide()`.
#' @param title Table title (group labels are appended in parentheses).
#' @param ... Passed to [insight::export_table()].
#'
#' @return `NULL`, invisibly; prints as a side effect.
#' @noRd
print_evidence_matrix <- function(
  x,
  selected_mids,
  format,
  digits,
  title,
  ...
) {
  group_cols <- x$meta$group_cols %||% character(0)
  filtered_long <- dplyr::filter(
    x$evidence_matrix,
    mid %in% selected_mids
  )

  wide_df <- format_evidence_matrix_wide(
    matrix_long = filtered_long,
    mid_vals = selected_mids,
    group_cols = group_cols,
    format = format,
    digits = digits
  )

  as_display <- function(df) {
    df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
    df[[1]] <- as.character(df[[1]])
    names(df)[1] <- "Evidence Tier"
    rownames(df) <- NULL
    df
  }

  if (length(group_cols) == 0L) {
    out <- insight::export_table(
      as_display(wide_df),
      title = title,
      ...
    )
  } else {
    distinct_grps <- dplyr::distinct(
      wide_df,
      dplyr::across(dplyr::all_of(group_cols))
    )
    table_list <- vector("list", nrow(distinct_grps))
    title_list <- vector("list", nrow(distinct_grps))

    for (i in seq_len(nrow(distinct_grps))) {
      grp_row <- distinct_grps[i, , drop = FALSE]
      sub_wide <- dplyr::inner_join(wide_df, grp_row, by = group_cols) |>
        dplyr::select(-dplyr::all_of(group_cols))

      table_list[[i]] <- as_display(sub_wide)
      title_list[[i]] <- paste0(
        title,
        " (",
        group_label(grp_row, group_cols),
        ")"
      )
    }

    out <- insight::export_table(
      table_list,
      title = title_list,
      ...
    )
  }

  cat(out, "\n", sep = "")
  invisible(NULL)
}

#' Pivot long evidence matrix into wide inverted matrix format
#'
#' Used for individual (numeric or labelled MIDs) and joint objects
#' (labelled MIDs such as `"4.0 / 2.0"`).
#'
#' @param matrix_long Long evidence matrix tibble.
#' @param mid_vals MID values or labels to show as columns.
#' @param group_cols Character vector of additional grouping column names.
#' @param format `"both"`, `"count"`, or `"prop"`.
#' @param digits Number of decimal digits for percentages.
#'
#' @return A wide tibble with `group_cols` (if any), `makowski_tier` rows, and
#'   `MID = ...` columns.
#' @noRd
format_evidence_matrix_wide <- function(
  matrix_long,
  mid_vals,
  group_cols = character(0),
  format = "both",
  digits = 1
) {
  formatted_mids <- if (is.numeric(mid_vals)) {
    format(mid_vals, trim = TRUE, nsmall = 1)
  } else {
    as.character(mid_vals)
  }
  mid_labels <- stats::setNames(
    paste0("MID = ", formatted_mids),
    as.character(mid_vals)
  )

  cells <- if (format == "both") {
    sprintf(paste0("%d (%.", digits, "f%%)"), matrix_long$n, matrix_long$prop * 100)
  } else if (format == "count") {
    as.character(matrix_long$n)
  } else {
    format_pct(matrix_long$prop, digits)
  }

  formatted_long <- dplyr::mutate(
    matrix_long,
    mid_col = unname(mid_labels[as.character(mid)]),
    cell = cells
  )

  tidyr::pivot_wider(
    dplyr::select(
      formatted_long,
      dplyr::all_of(group_cols),
      makowski_tier,
      mid_col,
      cell
    ),
    names_from = mid_col,
    values_from = cell
  )
}

#' Title with `id` and `.by` values of a single-case summary
#'
#' @param base Title without suffix.
#' @param x A certainty object.
#' @param sub_df The filtered individual summary.
#'
#' @return A string.
#' @noRd
single_case_title <- function(base, x, sub_df) {
  header_cols <- c(x$meta$id_col, x$meta$group_cols)
  header_cols <- header_cols[header_cols %in% names(sub_df)]
  if (length(header_cols) > 0L && nrow(sub_df) > 0L) {
    base <- paste0(base, " (", group_label(sub_df[1, , drop = FALSE], header_cols), ")")
  }
  base
}

#' Export a single-case table with an unlimited default table width
#' @noRd
export_single_case <- function(display_df, title, ...) {
  dots <- list(...)
  if (!"table_width" %in% names(dots)) {
    dots$table_width <- Inf
  }
  do.call(
    insight::export_table,
    c(list(x = display_df, title = title), dots)
  )
}

#' Format compact single-case (`n_individuals == 1`) summary table for `print.pnp_individual_certainty()`
#'
#' @param x A `pnp_individual_certainty` object with `n_individuals == 1L`.
#' @param selected_mids Vector of selected MID values/labels.
#' @param digits Number of decimal digits for percentages.
#' @param ... Additional arguments passed to `insight::export_table()`.
#'
#' @return Formatted string from `insight::export_table()`.
#' @noRd
format_single_case_summary <- function(x, selected_mids, digits = 1, ...) {
  sub_df <- dplyr::filter(x$individual_summary, mid %in% selected_mids)
  est_digits <- max(2L, as.integer(digits))
  ci_pct <- round((x$meta$ci %||% 0.95) * 100)
  ci_col_name <- paste0("Median (", ci_pct, "% CI)")

  mid_display <- if (is.numeric(sub_df$mid)) {
    format(sub_df$mid, trim = TRUE, nsmall = 1)
  } else {
    as.character(sub_df$mid)
  }

  display_df <- data.frame(
    MID = mid_display,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  display_df[[ci_col_name]] <- sprintf(
    paste0("%.", est_digits, "f [%.", est_digits, "f, %.", est_digits, "f]"),
    sub_df$median,
    sub_df$ci_low,
    sub_df$ci_high
  )
  display_df[["PD"]] <- format_pct(sub_df$pd, digits)
  display_df[["Improvement"]] <- format_pct(sub_df$improvement_prob, digits)
  display_df[["ROPE"]] <- format_pct(sub_df$rope_prob, digits)
  display_df[["Deterioration"]] <- format_pct(sub_df$deterioration_prob, digits)
  display_df[["Evidence Tier"]] <- as.character(sub_df$makowski_tier)

  export_single_case(
    display_df,
    single_case_title("# Individual Clinical Significance Summary", x, sub_df),
    ...
  )
}

#' Format compact single-case summary table for `print.pnp_joint_certainty()`
#'
#' @inheritParams format_single_case_summary
#' @noRd
format_joint_single_case_summary <- function(x, selected_mids, digits = 1, ...) {
  sub_df <- dplyr::filter(x$individual_summary, mid %in% selected_mids)
  est_digits <- max(2L, as.integer(digits))
  ci_pct <- round((x$meta$ci %||% 0.95) * 100)

  display_df <- data.frame(
    MID = as.character(sub_df$mid),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  for (vn in x$meta$value_cols) {
    col_lbl <- paste0(vn, " (", ci_pct, "% CI)")
    display_df[[col_lbl]] <- sprintf(
      paste0("%.", est_digits, "f [%.", est_digits, "f, %.", est_digits, "f]"),
      sub_df[[paste0("median_", vn)]],
      sub_df[[paste0("ci_low_", vn)]],
      sub_df[[paste0("ci_high_", vn)]]
    )
  }

  display_df[["Joint PD"]] <- format_pct(sub_df$joint_pd, digits)
  display_df[["Joint Improvement"]] <- format_pct(sub_df$joint_improvement_prob, digits)
  display_df[["Joint ROPE"]] <- format_pct(sub_df$joint_rope_prob, digits)
  display_df[["Joint Deterioration"]] <- format_pct(sub_df$joint_deterioration_prob, digits)
  display_df[["Evidence Tier"]] <- as.character(sub_df$makowski_tier)

  export_single_case(
    display_df,
    single_case_title("# Joint Individual Clinical Significance Summary", x, sub_df),
    ...
  )
}
