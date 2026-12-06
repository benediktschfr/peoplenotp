#' Print methods for certainty objects
#'
#' @description
#' All print methods use the same layout, designed to fit a PDF page: a title
#' line, one table per `.by` group with the MIDs as columns, and a single
#' `Note:` line stating the polarity (`better_is`), the number of individuals
#' and the format of the cells. Console output is ASCII-only and at most 80
#' characters wide, independent of `options(width)`. Tables with many MIDs are split into
#' blocks of equal column width; by default, at most three MIDs (the first,
#' middle, and last) are shown (see `mid_select`).
#'
#' * `pnp_individual_certainty` and `pnp_joint_certainty` with several
#'   individuals print the Evidence Matrix: the number (and percentage) of
#'   individuals in each evidence tier.
#' * With `id = NULL` and `.by`, each group is one case. The print has one
#'   table per MID with one row per group and the columns `Median [95% CrI]`
#'   (posterior median change), `PD`, `Improvement`, `ROPE`, and
#'   `Deterioration`; joint results print the estimates of the outcomes once,
#'   then one table of joint probabilities per MID. The evidence tier is not
#'   printed there; it stays available in [get_individual_summary()]. All
#'   groups are shown, so use `mid_select` or the extractors for many groups.
#'   Group labels are cut at 16 characters (`...`), fewer if the table would
#'   otherwise exceed 80 characters. The header (the `.by` names) is never
#'   cut: if it does not fit, `Improvement` and `Deterioration` are
#'   abbreviated (`Improv.`, `Deterior.`), and if that is not enough the
#'   column is headed `Group` (the names stay in the title).
#' * Results for a single individual print the posterior median, the credible
#'   interval, and the probability of direction (PD) in one line under the
#'   title, followed by the MID-dependent probabilities and the evidence tier.
#' * `pnp_cohort_certainty` prints the median and credible interval of the
#'   expected proportions of improvement, ROPE, and deterioration; its `Note:`
#'   line also gives the number of posterior draws.
#'
#' The ASCII-only restriction concerns this console output; plot text can use
#' Unicode (the arrows of the volcano plot).
#'
#' Credible intervals are equal-tailed, labelled with the width in `ci`
#' (default `95% CrI`).
#'
#' @param x An object of class `"pnp_individual_certainty"`,
#'   `"pnp_joint_certainty"`, or `"pnp_cohort_certainty"`.
#' @param format Character string specifying the cell format of the Evidence
#'   Matrix: `"both"` (default, `n (%)`), `"count"` (`n`), or `"prop"` (`%`).
#' @param digits Named numeric vector with the number of decimals of
#'   estimates (`estimate`, default `2`; medians and interval limits of single
#'   cases) and of percentages (`percent`, default `1`). Partial vectors are
#'   allowed, e.g. `c(percent = 0)`.
#' @param mid_select Optional selection of the MIDs to show as columns, by
#'   value or by the label shown in the output, never by position. For
#'   `pnp_individual_certainty` and `pnp_cohort_certainty`: a MID value such as
#'   `2.5`, an asymmetric range such as `c(-10, 5)`, a label such as
#'   `"[-10.0, 5.0]"`, or a vector or list of these. For
#'   `pnp_joint_certainty`: a label such as `"4.0 / 2.0"`, or a numeric vector
#'   with one value per outcome. With `NULL` (default), up to three MIDs are
#'   shown (first, middle, last).
#' @param ... Additional arguments passed to [insight::export_table()].
#'
#' @return Invisibly returns `x`.
#'
#' @section Layout:
#' The 80-character limit is fixed, not read from `options(width)`, so that the
#' same text fits a PDF page in the book. Wide tables are split into blocks of
#' the same column width, and the `Note:` line is wrapped. Percentages and
#' estimates are rounded as set by `digits`; the objects themselves are never
#' rounded (see [get_individual_summary()] and [get_evidence_matrix()] for the
#' unrounded values). The printed titles are `# Individual Certainty`,
#' `# Evidence Matrix`, `# Joint Individual Certainty`,
#' `# Joint Evidence Matrix`, and `# Cohort Certainty`. With `.by` groups, each
#' group gets its own title, e.g. `# Evidence Matrix (group = Waitlist, n = 6)`.
#'
#' @family certainty functions
#' @seealso [individual_certainty()], [joint_certainty()], and
#'   [cohort_certainty()] for the objects, and [get_evidence_matrix()] for the
#'   long format of the evidence matrix.
#'
#' @examples
#' set.seed(7312)
#' n_draw <- 200
#' d <- tibble::tibble(
#'   id = rep(paste0("P", 1:6), each = n_draw),
#'   group = rep(rep(c("Waitlist", "Intervention"), each = 3), each = n_draw),
#'   .draw = rep(seq_len(n_draw), times = 6),
#'   .epred = stats::rnorm(
#'     6 * n_draw,
#'     mean = rep(seq(-9, 6, length.out = 6), each = n_draw),
#'     sd = 3
#'   ),
#'   y2 = stats::rnorm(
#'     6 * n_draw,
#'     mean = rep(seq(5, -4, length.out = 6), each = n_draw),
#'     sd = 2
#'   )
#' )
#'
#' # Single case: median, 95% CrI and PD, then the probabilities per MID
#' single <- individual_certainty(
#'   d[d$id == "P1", ],
#'   id = NULL,
#'   mid = c(2, 4),
#'   better_is = "lower"
#' )
#' print(single)
#'
#' # Several individuals: the evidence matrix (number and percentage per tier)
#' many <- individual_certainty(d, mid = c(2, 4, 6, 8), better_is = "lower")
#' print(many)
#'
#' # Cell format, digits, and a selection of MIDs (by value, not by position)
#' print(many, format = "count", mid_select = c(2, 8))
#' print(many, format = "prop", digits = c(percent = 0))
#'
#' # With .by groups there is one table per group
#' print(individual_certainty(d, mid = 4, .by = group, better_is = "lower"))
#'
#' # Joint evidence matrix: MIDs are labelled with one value per outcome
#' joint <- joint_certainty(
#'   d,
#'   values = c(.epred, y2),
#'   mid = list(c(2, 4), c(1, 2)),
#'   better_is = c("lower", "higher")
#' )
#' print(joint)
#' print(joint, mid_select = "4.0 / 2.0")
#'
#' # Cohort: median and CrI of the expected shares of the individuals
#' cohort <- cohort_certainty(d, mid = c(2, 4), better_is = "lower")
#' print(cohort)
#'
#' # The same evidence matrix in long format, unrounded
#' as.data.frame(utils::head(get_evidence_matrix(many), 6))
#' @name print.pnp_certainty
NULL

#' @rdname print.pnp_certainty
#' @export
print.pnp_individual_certainty <- function(
  x,
  format = c("both", "count", "prop"),
  digits = c(estimate = 2, percent = 1),
  mid_select = NULL,
  ...
) {
  format <- check_print_format(format)
  digits <- check_digits(digits)

  selected_mids <- resolve_print_mids(
    available_mids = x$meta$mid,
    mid_select = mid_select,
    mid_bounds = x$meta$mid_bounds
  )

  lines <- if (is_per_group_case(x$meta)) {
    per_group_lines(
      x,
      selected_mids = selected_mids,
      digits = digits,
      title = "# Individual Certainty",
      ...
    )
  } else if (identical(x$meta$n_individuals, 1L)) {
    single_case_lines(
      x,
      selected_mids = selected_mids,
      digits = digits,
      title = "# Individual Certainty",
      ...
    )
  } else {
    evidence_matrix_lines(
      x,
      selected_mids = selected_mids,
      format = format,
      digits = digits,
      title = "# Evidence Matrix",
      ...
    )
  }

  cat(paste0(lines, "\n"), sep = "")
  invisible(x)
}

#' @rdname print.pnp_certainty
#' @export
print.pnp_joint_certainty <- function(
  x,
  format = c("both", "count", "prop"),
  digits = c(estimate = 2, percent = 1),
  mid_select = NULL,
  ...
) {
  format <- check_print_format(format)
  digits <- check_digits(digits)

  selected_mids <- resolve_joint_mid_select(
    meta = x$meta,
    mid_select = mid_select,
    single = FALSE,
    default_all = FALSE
  )

  lines <- if (is_per_group_case(x$meta)) {
    per_group_lines(
      x,
      selected_mids = selected_mids,
      digits = digits,
      title = "# Joint Individual Certainty",
      ...
    )
  } else if (identical(x$meta$n_individuals, 1L)) {
    single_case_lines(
      x,
      selected_mids = selected_mids,
      digits = digits,
      title = "# Joint Individual Certainty",
      ...
    )
  } else {
    evidence_matrix_lines(
      x,
      selected_mids = selected_mids,
      format = format,
      digits = digits,
      title = "# Joint Evidence Matrix",
      ...
    )
  }

  cat(paste0(lines, "\n"), sep = "")
  invisible(x)
}

#' @rdname print.pnp_certainty
#' @export
print.pnp_cohort_certainty <- function(
  x,
  digits = c(estimate = 2, percent = 1),
  mid_select = NULL,
  ...
) {
  validate_cohort_object(x)
  digits <- check_digits(digits)

  selected_mids <- if (length(x$meta$value_cols) > 1L) {
    resolve_joint_mid_select(
      meta = x$meta,
      mid_select = mid_select,
      single = FALSE,
      default_all = FALSE
    )
  } else {
    resolve_print_mids(
      available_mids = x$meta$mid,
      mid_select = mid_select,
      mid_bounds = x$meta$mid_bounds
    )
  }

  lines <- cohort_lines(
    x,
    selected_mids = selected_mids,
    digits = digits,
    title = "# Cohort Certainty",
    ...
  )

  cat(paste0(lines, "\n"), sep = "")
  invisible(x)
}

# Argument checks -------------------------------------------------------------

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

#' Validate the `digits` argument of the print methods
#'
#' @param digits User-supplied `digits`: a named vector with the elements
#'   `estimate` and/or `percent`.
#' @param call Environment reported as the error call.
#'
#' @return Named numeric vector with both elements, defaults filled in.
#' @noRd
check_digits <- function(digits, call = rlang::caller_env()) {
  defaults <- c(estimate = 2, percent = 1)
  nms <- names(digits)

  valid <- is.numeric(digits) &&
    length(digits) >= 1L &&
    all(is.finite(digits)) &&
    all(digits >= 0) &&
    all(digits == trunc(digits)) &&
    !is.null(nms) &&
    all(nms %in% names(defaults)) &&
    !anyDuplicated(nms)

  if (!valid) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg digits} must be a named vector of non-negative whole numbers with names {.val estimate} and/or {.val percent}.",
        "i" = "Example: {.code digits = c(estimate = 3, percent = 0)}. Received {.val {digits}}."
      ),
      class = error_class("bad_digits"),
      call = call
    )
  }

  defaults[nms] <- digits
  defaults
}

# Number formatting -----------------------------------------------------------

#' Format numbers with a fixed number of decimals
#' @noRd
format_decimal <- function(x, digits) {
  formatC(x, format = "f", digits = digits)
}

#' Format proportions as percentages with a fixed number of decimals
#'
#' @param p Numeric vector of proportions in `[0, 1]`.
#' @param digits Number of decimals.
#'
#' @return Character vector such as `"62.3%"`.
#' @noRd
format_pct <- function(p, digits) {
  paste0(format_decimal(p * 100, digits), "%")
}

#' MID column labels
#'
#' Numeric MIDs always show at least one decimal (`10` becomes `"10.0"`);
#' labelled MIDs (asymmetric ranges, joint MIDs) are used as stored.
#'
#' @param mid Numeric or character MID values.
#' @noRd
mid_labels <- function(mid) {
  if (is.numeric(mid)) {
    return(vapply(mid, format_mid_value, character(1), USE.NAMES = FALSE))
  }
  as.character(mid)
}

#' Label of a credible interval, e.g. `"95% CrI"`
#' @noRd
ci_label <- function(ci) {
  paste0(format(signif(100 * ci, 12), trim = TRUE), "% CrI")
}

#' Evidence tier without the threshold in parentheses
#' @noRd
short_tier <- function(tier) {
  sub(" \\(.*\\)$", "", as.character(tier))
}

# Wrapping -------------------------------------------------------------------

#' Join fields with commas and break only between fields
#'
#' A field that is longer than a line on its own is wrapped between words.
#'
#' @param fields Character vector of fields (they may contain commas).
#' @param width Maximum line width.
#' @param indent Indent of continuation lines.
#'
#' @return Character vector of lines.
#' @noRd
wrap_fields <- function(fields, width = print_width, indent = "    ") {
  lines <- character(0)
  current <- fields[[1]]
  for (k in seq_along(fields)[-1]) {
    candidate <- paste0(current, ", ", fields[[k]])
    # Reserve one character for the "," that ends a wrapped line
    if (nchar(candidate) + (k < length(fields)) > width) {
      lines <- c(lines, paste0(current, ","))
      current <- paste0(indent, fields[[k]])
    } else {
      current <- candidate
    }
  }
  lines <- c(lines, current)
  unlist(lapply(lines, function(l) {
    if (nchar(l) > width) strwrap(l, width = width, exdent = nchar(indent)) else l
  }))
}

# Note line -------------------------------------------------------------------

#' Polarity segments of the note: one per outcome for joint results
#' @noRd
polarity_segments <- function(better_is) {
  if (length(better_is) == 1L && is.null(names(better_is))) {
    return(paste(better_is, "is better"))
  }
  paste0(names(better_is), ": ", better_is, " is better")
}

#' Individual count and wording for prints with `.by` groups
#'
#' Counts unique ids. The same ids in every group are scenarios; ids repeated
#' across only some groups give "N individuals, K groups"; disjoint groups give
#' "N individuals in K groups".
#' @noRd
individual_counts <- function(meta, n_groups) {
  n <- meta$n_individuals
  scenarios <- FALSE
  repeated <- FALSE
  if (n_groups > 0L) {
    unique_n <- meta$n_unique_individuals
    scenarios <- isTRUE(meta$groups_are_scenarios)
    repeated <- !scenarios && !is.null(unique_n) && unique_n < n
    if (scenarios || repeated) {
      n <- unique_n
    }
  }
  list(n = n, scenarios = scenarios, repeated = repeated)
}

#' Number of individuals, with the number of `.by` groups if any
#' @noRd
individuals_text <- function(
  n,
  n_groups = 0L,
  scenarios = FALSE,
  repeated = FALSE
) {
  txt <- paste(n, if (n == 1L) "individual" else "individuals")
  if (n_groups > 0L) {
    unit <- if (scenarios) "scenario" else "group"
    # Ids shared by only some groups: "43 individuals, 6 groups"
    sep <- if (repeated && !scenarios) ", " else " in "
    txt <- paste0(txt, sep, n_groups, " ", unit, if (n_groups != 1L) "s")
  }
  txt
}

#' Note segment of joint prints: the three joint probabilities do not sum to 1
#' @noRd
joint_rest_text <- "joint shares do not sum to 100% (mixed results)"

#' Segment announcing a partial MID selection, or nothing
#' @noRd
shown_text <- function(n_shown, n_total) {
  if (n_shown < n_total) {
    paste0(n_shown, " of ", n_total, " MIDs shown")
  } else {
    character(0)
  }
}

#' Build the `Note:` lines
#'
#' Segments are joined with `"; "` and wrapped between segments; continuation
#' lines are indented by six spaces.
#'
#' @param segments Character vector of note segments.
#' @param width Maximum line width.
#'
#' @return Character vector of lines.
#' @noRd
note_lines <- function(segments, width = print_width) {
  segments[length(segments)] <- paste0(segments[length(segments)], ".")
  lines <- character(0)
  current <- paste0("Note: ", segments[[1]])
  for (k in seq_along(segments)[-1]) {
    candidate <- paste0(current, "; ", segments[[k]])
    # Reserve one character for the ";" that ends a wrapped line
    if (nchar(candidate) + (k < length(segments)) > width) {
      lines <- c(lines, paste0(current, ";"))
      current <- paste0("      ", segments[[k]])
    } else {
      current <- candidate
    }
  }
  lines <- c(lines, current)
  unlist(lapply(lines, function(l) {
    if (nchar(l) > width) strwrap(l, width = width, exdent = 6) else l
  }))
}

# Titles ----------------------------------------------------------------------

#' Title line with group terms, wrapped between terms
#'
#' @param base Title such as `"# Evidence Matrix"`.
#' @param terms Character vector such as `c("group = A", "n = 6")`.
#' @param width Maximum line width.
#'
#' @return Character vector of lines.
#' @noRd
title_lines <- function(base, terms = character(0), width = print_width) {
  if (length(terms) == 0L) {
    return(base)
  }
  single <- paste0(base, " (", paste(terms, collapse = ", "), ")")
  if (nchar(single) <= width) {
    return(single)
  }

  lines <- character(0)
  current <- paste0(base, " (")
  fresh <- TRUE
  for (k in seq_along(terms)) {
    piece <- paste0(terms[[k]], if (k < length(terms)) "," else ")")
    candidate <- if (fresh) paste0(current, piece) else paste0(current, " ", piece)
    if (!fresh && nchar(candidate) > width) {
      lines <- c(lines, current)
      current <- paste0("    ", piece)
    } else {
      current <- candidate
    }
    fresh <- FALSE
  }
  lines <- c(lines, current)
  # A single term can be longer than a line: wrap the whole title between words
  if (any(nchar(lines) > width)) {
    return(strwrap(single, width = width, exdent = 4))
  }
  lines
}

#' `col = value` terms for the first row of a data frame
#' @noRd
group_terms <- function(row, cols) {
  if (length(cols) == 0L) {
    return(character(0))
  }
  paste0(cols, " = ", vapply(cols, function(col) as.character(row[[col]][[1]]), character(1)))
}

# Tables ----------------------------------------------------------------------

#' Maximum line width of all printed output
#'
#' Fixed so that output fits a PDF page, independent of `options(width)`.
#' @noRd
print_width <- 80L

#' Render a data frame as table lines with `insight::export_table()`
#'
#' @param df Data frame of character columns.
#' @param ... Passed to [insight::export_table()]; `table_width` defaults to
#'   `Inf` so that blocks are never re-split.
#'
#' @return Character vector of lines.
#' @noRd
export_lines <- function(df, ...) {
  args <- list(...)
  if (is.null(args$table_width)) {
    args$table_width <- Inf
  }
  out <- do.call(insight::export_table, c(list(x = df), args))
  strsplit(out, "\n", fixed = TRUE)[[1]]
}

#' Pack columns into blocks of at most `width` characters
#'
#' @param widths Integer vector of the MID column widths.
#' @param w_label Width of the row-label column.
#' @param width Maximum line width.
#'
#' @return List of integer vectors (column indices per block).
#' @noRd
pack_columns <- function(widths, w_label, width) {
  blocks <- list()
  current <- integer(0)
  used <- w_label
  for (j in seq_along(widths)) {
    if (length(current) > 0L && used + 3L + widths[[j]] > width) {
      blocks <- c(blocks, list(current))
      current <- integer(0)
      used <- w_label
    }
    current <- c(current, j)
    used <- used + 3L + widths[[j]]
  }
  c(blocks, list(current))
}

#' Split the MID columns of group tables into blocks of at most 80 characters
#'
#' The first column holds the row labels, all other columns the MIDs; all
#' tables (one per `.by` group) share the same column names. Three layouts, in
#' order of preference:
#'
#' 1. All MID columns get the same width, in all blocks and groups, unless that
#'    needs more blocks than the natural widths would.
#' 2. Natural column widths, packed greedily per table.
#' 3. If even the widest MID column does not fit next to the row labels, every
#'    MID is printed in its own two-column block under a heading with the MID
#'    label (long layout).
#'
#' @param tables List of data frames.
#' @param width Maximum line width.
#' @param ... Passed to `export_lines()`.
#'
#' @return A list (one element per table) of lists of character vectors; each
#'   vector holds the lines of one block.
#' @noRd
table_blocks <- function(tables, width = print_width, ...) {
  w_label <- max(nchar(c(
    names(tables[[1]])[[1]],
    unlist(lapply(tables, function(t) t[[1]]))
  )))
  col_widths <- function(t) {
    vapply(
      seq_along(t)[-1],
      function(j) max(nchar(c(names(t)[[j]], t[[j]]))),
      integer(1)
    )
  }
  natural <- lapply(tables, col_widths)
  w_common <- max(unlist(natural))

  if (w_label + 3L + w_common > width) {
    return(lapply(tables, function(t) {
      lapply(seq_along(t)[-1], function(j) {
        c(
          strwrap(names(t)[[j]], width = width, exdent = 4),
          "",
          export_lines(
            stats::setNames(
              data.frame(t[[1]], t[[j]], stringsAsFactors = FALSE),
              c(names(t)[[1]], "Value")
            ),
            ...
          )
        )
      })
    }))
  }

  natural_blocks <- lapply(natural, pack_columns, w_label = w_label, width = width)
  per_block <- (width - w_label) %/% (3L + w_common)
  common_blocks <- lapply(natural, function(w) {
    unname(split(seq_along(w), ceiling(seq_along(w) / per_block)))
  })
  use_common <- all(lengths(common_blocks) <= lengths(natural_blocks))

  pad <- function(x) formatC(x, width = w_common)
  blocks <- if (use_common) common_blocks else natural_blocks
  lapply(seq_along(tables), function(i) {
    t <- tables[[i]]
    lapply(blocks[[i]], function(cs) {
      block <- t[c(1L, cs + 1L)]
      if (use_common) {
        block[-1] <- lapply(block[-1], pad)
        names(block)[-1] <- pad(names(block)[-1])
      }
      export_lines(block, ...)
    })
  })
}

#' Assemble the printed lines of one result
#'
#' @param groups List of groups, each a list with `title` (lines), `subtitle`
#'   (lines directly under the title, possibly empty), and `table` (data
#'   frame).
#' @param note Note segments, see `note_lines()`.
#' @param ... Passed to `export_lines()`.
#'
#' @return Character vector of lines without a trailing blank line.
#' @noRd
render_print <- function(groups, note, ...) {
  blocks <- table_blocks(lapply(groups, `[[`, "table"), ...)

  lines <- character(0)
  for (i in seq_along(groups)) {
    lines <- c(lines, groups[[i]]$title, groups[[i]]$subtitle, "")
    for (block in blocks[[i]]) {
      lines <- c(lines, block, "")
    }
  }
  c(lines, note_lines(note))
}

# Evidence matrix (individual and joint, several individuals) -----------------

#' Cells of the Evidence Matrix in the requested format
#' @noRd
matrix_cells <- function(n, prop, format, digits) {
  pct <- format_pct(prop, digits)
  switch(
    format,
    both = paste0(n, " (", pct, ")"),
    count = as.character(n),
    prop = pct
  )
}

#' Lines of the Evidence Matrix print
#'
#' @param x A `pnp_individual_certainty` or `pnp_joint_certainty` object.
#' @param selected_mids MIDs to show as columns.
#' @param format `"both"`, `"count"`, or `"prop"`.
#' @param digits Validated digits, see `check_digits()`.
#' @param title Title line, e.g. `"# Evidence Matrix"`.
#' @param ... Passed to `export_lines()`.
#' @noRd
evidence_matrix_lines <- function(x, selected_mids, format, digits, title, ...) {
  meta <- x$meta
  em <- x$evidence_matrix
  group_cols <- meta$group_cols %||% character(0)
  mids <- meta$mid[meta$mid %in% selected_mids]
  labels <- mid_labels(mids)
  tiers <- levels(em$makowski_tier)

  make_table <- function(sub) {
    tab <- data.frame(`Evidence tier` = tiers, check.names = FALSE, stringsAsFactors = FALSE)
    for (j in seq_along(mids)) {
      s <- sub[sub$mid == mids[[j]], , drop = FALSE]
      s <- s[match(tiers, as.character(s$makowski_tier)), , drop = FALSE]
      tab[[paste0("MID = ", labels[[j]])]] <- matrix_cells(
        s$n,
        s$prop,
        format,
        digits[["percent"]]
      )
    }
    tab
  }

  if (length(group_cols) == 0L) {
    groups <- list(list(title = title, subtitle = character(0), table = make_table(em)))
    n_groups <- 0L
  } else {
    keys <- unique(em[group_cols])
    groups <- lapply(seq_len(nrow(keys)), function(i) {
      sub <- dplyr::semi_join(em, keys[i, , drop = FALSE], by = group_cols)
      n_group <- sum(sub$n[sub$mid == mids[[1]]])
      list(
        title = title_lines(
          title,
          c(group_terms(keys[i, , drop = FALSE], group_cols), paste0("n = ", n_group))
        ),
        subtitle = character(0),
        table = make_table(sub)
      )
    })
    n_groups <- nrow(keys)
  }
  counts <- individual_counts(meta, n_groups)

  cells <- switch(
    format,
    both = "cells are n (%)",
    count = "cells are n",
    prop = "cells are %"
  )
  render_print(
    groups,
    note = c(
      polarity_segments(meta$better_is),
      individuals_text(counts$n, n_groups, counts$scenarios, counts$repeated),
      cells,
      shown_text(length(mids), length(meta$mid))
    ),
    ...
  )
}

# Single case -------------------------------------------------------------------

#' Lines of the print of a result for a single individual
#'
#' Median, credible interval, and PD do not depend on the MID and stand in
#' one line under the title; the MID-dependent probabilities form the table.
#'
#' @inheritParams evidence_matrix_lines
#' @noRd
single_case_lines <- function(x, selected_mids, digits, title, ...) {
  meta <- x$meta
  joint <- inherits(x, "pnp_joint_certainty")
  mids <- meta$mid[meta$mid %in% selected_mids]
  labels <- mid_labels(mids)
  s <- x$individual_summary
  s <- s[match(mids, s$mid), , drop = FALSE]

  d_est <- digits[["estimate"]]
  d_pct <- digits[["percent"]]
  ci_lab <- ci_label(meta$ci)
  # Returns the lines of one estimate, broken between fields only
  estimate_line <- function(lead, median, lo, hi, pd) {
    wrap_fields(c(
      paste0(lead, " = ", format_decimal(median, d_est)),
      paste0(ci_lab, " [", format_decimal(lo, d_est), ", ", format_decimal(hi, d_est), "]"),
      paste0("PD = ", format_pct(pd, d_pct))
    ))
  }

  if (joint) {
    estimates <- lapply(
      meta$value_cols,
      function(vn) {
        estimate_line(
          paste0(vn, ": median change"),
          s[[paste0("median_", vn)]][[1]],
          s[[paste0("ci_low_", vn)]][[1]],
          s[[paste0("ci_high_", vn)]][[1]],
          s[[paste0("pd_", vn)]][[1]]
        )
      }
    )
    estimates <- c(
      estimates,
      list(paste0("Joint PD = ", format_pct(s$joint_pd[[1]], d_pct)))
    )
    rows <- c(
      "Joint improvement" = "joint_improvement_prob",
      "Joint ROPE" = "joint_rope_prob",
      "Joint deterioration" = "joint_deterioration_prob"
    )
  } else {
    estimates <- estimate_line(
      "Median change",
      s$median[[1]],
      s$ci_low[[1]],
      s$ci_high[[1]],
      s$pd[[1]]
    )
    rows <- c(
      Improvement = "improvement_prob",
      ROPE = "rope_prob",
      Deterioration = "deterioration_prob"
    )
  }
  estimates <- unlist(estimates)

  tab <- data.frame(
    Probability = c(names(rows), "Evidence tier"),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  for (j in seq_along(mids)) {
    tab[[paste0("MID = ", labels[[j]])]] <- c(
      vapply(rows, function(col) format_pct(s[[col]][[j]], d_pct), character(1), USE.NAMES = FALSE),
      short_tier(s$makowski_tier[[j]])
    )
  }

  header_cols <- c(meta$id_col, meta$group_cols)
  header_cols <- header_cols[header_cols %in% names(s)]
  groups <- list(list(
    title = title_lines(title, group_terms(s, header_cols)),
    subtitle = estimates,
    table = tab
  ))
  render_print(
    groups,
    note = c(
      polarity_segments(meta$better_is),
      individuals_text(1L),
      "cells are posterior probabilities",
      if (joint) joint_rest_text,
      shown_text(length(mids), length(meta$mid))
    ),
    ...
  )
}

# One case per group (id = NULL together with .by) ------------------------------

#' Does a result hold one case per `.by` group (`id = NULL` with `.by`)?
#'
#' Decided by the arguments, not by the data.
#' @noRd
is_per_group_case <- function(meta) {
  is.null(meta$id_col) && length(meta$group_cols %||% character(0)) > 0L
}

#' Replace non-ASCII characters so that the output stays ASCII-only
#' @noRd
ascii_text <- function(x) {
  out <- iconv(x, to = "ASCII//TRANSLIT")
  out[is.na(out)] <- x[is.na(out)]
  gsub("[^ -~]", "?", out)
}

#' Cut labels to `width` characters, ending in `...`
#' @noRd
cut_label <- function(x, width) {
  x <- ascii_text(x)
  long <- nchar(x) > width
  x[long] <- paste0(substr(x[long], 1L, width - 3L), "...")
  x
}

#' Largest label-column width that keeps all tables within the print width
#'
#' Not capped at 16; `label_table()` caps the labels, not the header.
#'
#' @param tables List of named lists of character vectors (the non-label columns).
#' @noRd
label_limit <- function(tables) {
  room <- vapply(tables, function(cols) {
    widths <- vapply(
      names(cols),
      function(nm) max(nchar(c(nm, cols[[nm]]))),
      integer(1)
    )
    print_width - sum(widths) - 3L * length(cols)
  }, numeric(1))
  max(5L, min(room))
}

#' Table with one label column and further columns, at most 80 characters wide
#'
#' Labels are cut at 16 characters, and further if the table would otherwise
#' be wider than the print width. The header is not cut by design: the caller
#' makes room for it (see `per_group_lines()`).
#'
#' @param labels Character vector with one label per row.
#' @param header Header of the label column.
#' @param cols Named list of character vectors (the other columns).
#' @param limit Maximum label width, see `label_limit()`.
#' @noRd
label_table <- function(labels, header, cols, limit = label_limit(list(cols))) {
  tab <- data.frame(cut_label(labels, min(16L, limit)), check.names = FALSE, stringsAsFactors = FALSE)
  names(tab) <- cut_label(header, limit)
  for (nm in names(cols)) {
    tab[[nm]] <- cols[[nm]]
  }
  tab
}

#' Shorten the long probability headers of a per-group table
#' @noRd
abbreviate_headers <- function(cols) {
  short <- c(
    Improvement = "Improv.",
    Deterioration = "Deterior.",
    `Joint improvement` = "Joint improv.",
    `Joint deterioration` = "Joint deterior."
  )
  nm <- names(cols)
  hit <- nm %in% names(short)
  nm[hit] <- short[nm[hit]]
  stats::setNames(cols, nm)
}

#' Lines of the print of one case per group
#'
#' One row per group. The median change, its credible interval, and the PD do
#' not depend on the MID, the probabilities do: there is one table per MID
#' (individual results) or one table of estimates plus one table of joint
#' probabilities per MID (joint results). The evidence tier is not printed.
#'
#' @inheritParams evidence_matrix_lines
#' @noRd
per_group_lines <- function(x, selected_mids, digits, title, ...) {
  meta <- x$meta
  joint <- inherits(x, "pnp_joint_certainty")
  group_cols <- meta$group_cols
  mids <- meta$mid[meta$mid %in% selected_mids]
  labels <- mid_labels(mids)
  s <- x$individual_summary
  d_est <- digits[["estimate"]]
  d_pct <- digits[["percent"]]

  rows_of <- function(mid) s[s$mid == mid, , drop = FALSE]
  group_labels <- function(df) {
    do.call(paste, c(lapply(group_cols, function(col) as.character(df[[col]])), sep = " / "))
  }
  header <- paste(group_cols, collapse = " / ")
  interval <- function(median, lo, hi) {
    paste0(
      format_decimal(median, d_est), " [",
      format_decimal(lo, d_est), ", ", format_decimal(hi, d_est), "]"
    )
  }
  median_header <- paste0("Median [", ci_label(meta$ci), "]")

  first <- rows_of(mids[[1]])
  n_groups <- nrow(first)
  out <- c(
    title_lines(title, c(paste(ascii_text(group_cols), collapse = " / "), "n = 1 per group")),
    ""
  )

  if (joint) {
    outcomes <- meta$value_cols
    est <- do.call(rbind, lapply(outcomes, function(vn) {
      data.frame(
        i = seq_len(n_groups),
        j = match(vn, outcomes),
        label = group_labels(first),
        Outcome = cut_label(vn, 16L),
        Median = interval(
          first[[paste0("median_", vn)]],
          first[[paste0("ci_low_", vn)]],
          first[[paste0("ci_high_", vn)]]
        ),
        PD = format_pct(first[[paste0("pd_", vn)]], d_pct),
        stringsAsFactors = FALSE
      )
    }))
    est <- est[order(est$i, est$j), ]
    est_cols <- list(est$Outcome, est$Median, est$PD)
    names(est_cols) <- c("Outcome", median_header, "PD")
  }

  mid_cols <- lapply(mids, function(mid) {
    r <- rows_of(mid)
    if (joint) {
      list(
        `Joint PD` = format_pct(r$joint_pd, d_pct),
        `Joint improvement` = format_pct(r$joint_improvement_prob, d_pct),
        `Joint ROPE` = format_pct(r$joint_rope_prob, d_pct),
        `Joint deterioration` = format_pct(r$joint_deterioration_prob, d_pct)
      )
    } else {
      stats::setNames(
        list(
          interval(r$median, r$ci_low, r$ci_high),
          format_pct(r$pd, d_pct),
          format_pct(r$improvement_prob, d_pct),
          format_pct(r$rope_prob, d_pct),
          format_pct(r$deterioration_prob, d_pct)
        ),
        c(median_header, "PD", "Improvement", "ROPE", "Deterioration")
      )
    }
  })

  # Keep the full .by names as the column header: shorten the data headers
  # first, and only if that is not enough name the column `Group` (the names
  # stay in the title)
  need <- nchar(ascii_text(header))
  all_cols <- function() c(if (joint) list(est_cols), mid_cols)
  if (label_limit(all_cols()) < need) {
    mid_cols <- lapply(mid_cols, abbreviate_headers)
  }
  if (label_limit(all_cols()) < need) {
    header <- "Group"
  }
  limit <- label_limit(all_cols())
  if (joint) {
    out <- c(out, export_lines(label_table(est$label, header, est_cols, limit), ...), "")
  }
  for (k in seq_along(mids)) {
    out <- c(
      out,
      paste0("MID = ", labels[[k]]),
      "",
      export_lines(
        label_table(group_labels(rows_of(mids[[k]])), header, mid_cols[[k]], limit),
        ...
      ),
      ""
    )
  }

  c(
    out,
    note_lines(c(
      polarity_segments(meta$better_is),
      paste0(n_groups, if (n_groups == 1L) " group" else " groups", ", 1 individual each"),
      if (joint) "Median is the posterior median change of each outcome" else "Median is the posterior median change",
      "cells are posterior probabilities",
      if (joint) joint_rest_text,
      shown_text(length(mids), length(meta$mid))
    ))
  )
}

# Cohort ------------------------------------------------------------------------

#' Lines of the cohort print
#'
#' @inheritParams evidence_matrix_lines
#' @noRd
cohort_lines <- function(x, selected_mids, digits, title, ...) {
  meta <- x$meta
  cs <- x$cohort_summary
  group_cols <- meta$group_cols %||% character(0)
  mids <- meta$mid[meta$mid %in% selected_mids]
  labels <- mid_labels(mids)
  d_pct <- digits[["percent"]]
  joint <- length(meta$value_cols) > 1L
  shares <- if (joint) {
    c(
      "Joint improvement" = "joint_improvement",
      "Joint ROPE" = "joint_rope",
      "Joint deterioration" = "joint_deterioration",
      "Mixed" = "joint_mixed"
    )
  } else {
    c(Improvement = "improvement", ROPE = "rope", Deterioration = "deterioration")
  }

  cell <- function(r, share) {
    paste0(
      format_decimal(100 * r[[paste0(share, "_median")]], d_pct), " [",
      format_decimal(100 * r[[paste0(share, "_ci_low")]], d_pct), ", ",
      format_decimal(100 * r[[paste0(share, "_ci_high")]], d_pct), "]"
    )
  }
  make_table <- function(sub) {
    tab <- data.frame(
      Proportion = names(shares),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    for (j in seq_along(mids)) {
      r <- sub[sub$mid == mids[[j]], , drop = FALSE]
      tab[[paste0("MID = ", labels[[j]])]] <- vapply(
        shares,
        function(share) cell(r, share),
        character(1),
        USE.NAMES = FALSE
      )
    }
    tab
  }

  if (length(group_cols) == 0L) {
    groups <- list(list(title = title, subtitle = character(0), table = make_table(cs)))
    n_groups <- 0L
    scenarios <- FALSE
    repeated <- FALSE
    n_individuals <- cs$n_individuals[[1]]
  } else {
    keys <- unique(cs[group_cols])
    groups <- lapply(seq_len(nrow(keys)), function(i) {
      sub <- dplyr::semi_join(cs, keys[i, , drop = FALSE], by = group_cols)
      list(
        title = title_lines(
          title,
          c(
            group_terms(keys[i, , drop = FALSE], group_cols),
            paste0("n = ", sub$n_individuals[[1]])
          )
        ),
        subtitle = character(0),
        table = make_table(sub)
      )
    })
    n_groups <- nrow(keys)
    n_individuals <- meta$n_individuals %||%
      sum(unique(cs[c(group_cols, "n_individuals")])$n_individuals)
    # The same ids in every group: scenarios, count each individual once
    scenarios <- isTRUE(meta$groups_are_scenarios)
    if (scenarios) {
      n_individuals <- meta$n_unique_individuals
    }
    # Ids repeat across some groups: count each individual once
    repeated <- !scenarios &&
      !is.null(meta$n_unique_individuals) &&
      meta$n_unique_individuals < n_individuals
    if (repeated) {
      n_individuals <- meta$n_unique_individuals
    }
  }

  n_draws <- unique(cs$n_draws)
  draws_text <- if (length(n_draws) == 1L) {
    paste(n_draws, "draws")
  } else {
    paste(min(n_draws), "to", max(n_draws), "draws")
  }
  render_print(
    groups,
    note = c(
      polarity_segments(meta$better_is),
      individuals_text(n_individuals, n_groups, scenarios, repeated),
      draws_text,
      paste0("cells are median [", ci_label(meta$ci), "], in %"),
      if (joint) "Mixed = neither all improved, all in ROPE, nor all deteriorated",
      shown_text(length(mids), length(meta$mid))
    ),
    ...
  )
}
