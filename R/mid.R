#' Format a MID value or an asymmetric MID range as a label
#'
#' Labels always show at least one decimal, also for integer input
#' (`10L` becomes `"10.0"`).
#'
#' @param m,low,high Numeric values.
#'
#' @return Character label, e.g. `"2.5"` or `"[-10.0, 5.0]"`.
#' @noRd
format_mid_value <- function(m) {
  format(as.numeric(m), trim = TRUE, nsmall = 1)
}

#' @rdname format_mid_value
#' @noRd
format_mid_range <- function(low, high) {
  paste0("[", format_mid_value(low), ", ", format_mid_value(high), "]")
}

#' MID rows: one row per symmetric MID value or asymmetric range
#'
#' Shared row shape of `resolve_individual_mid()` and `resolve_joint_mid()`:
#' `num_val` (the symmetric MID value or `NA`), `mid_label`, `rope_low`,
#' `rope_high`, and `is_asymmetric`.
#'
#' @param m Positive numeric vector of symmetric MID values.
#' @param low,high Lower (< 0) and upper (> 0) limit of an asymmetric range.
#'
#' @return A tibble.
#' @noRd
mid_rows_symmetric <- function(m) {
  m <- as.numeric(m)
  tibble::tibble(
    num_val = m,
    mid_label = vapply(m, format_mid_value, character(1)),
    rope_low = -m,
    rope_high = m,
    is_asymmetric = FALSE
  )
}

#' @rdname mid_rows_symmetric
#' @noRd
mid_row_asymmetric <- function(low, high) {
  tibble::tibble(
    num_val = NA_real_,
    mid_label = format_mid_range(low, high),
    rope_low = as.numeric(low),
    rope_high = as.numeric(high),
    is_asymmetric = TRUE
  )
}

#' Default MID selection for printing and plotting
#'
#' @param available_mids Vector of computed MIDs (`x$meta$mid`).
#' @param single Whether exactly one MID is needed (default: the first).
#' @param default_all Whether all MIDs are used (otherwise first, middle,
#'   and last when there are more than two).
#'
#' @return Subset of `available_mids`.
#' @noRd
default_mid_selection <- function(available_mids, single, default_all) {
  n_mids <- length(available_mids)
  if (isTRUE(single)) {
    return(available_mids[[1]])
  }
  if (isTRUE(default_all) || n_mids <= 2L) {
    return(available_mids)
  }
  mid_idx <- ceiling(n_mids / 2)
  unique(available_mids[c(1L, mid_idx, n_mids)])
}

#' Resolve and normalize `mid` input for `individual_certainty()`
#'
#' @param mid User-supplied `mid` argument.
#'
#' @return A list with `mid_vals` and `mid_bounds` tibble.
#' @noRd
resolve_individual_mid <- function(mid, call = rlang::caller_env()) {
  abort_bad_mid <- function(val) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg mid} must be a positive numeric scalar/vector, an asymmetric range `c(low, high)` with `low < 0 < high`, or a list of such thresholds.",
        "i" = "Received {.val {val}}."
      ),
      class = error_class("bad_mid"),
      call = call
    )
  }

  if (missing(mid) || is.null(mid)) {
    abort_bad_mid(NULL)
  }

  if (is.numeric(mid)) {
    if (length(mid) == 0L || any(is.na(mid)) || any(is.infinite(mid))) {
      abort_bad_mid(mid)
    }
    if (length(mid) == 2L && mid[[1]] < 0 && mid[[2]] > 0) {
      rows <- mid_row_asymmetric(as.numeric(mid[[1]]), as.numeric(mid[[2]]))
    } else if (all(mid > 0)) {
      rows <- mid_rows_symmetric(unique(as.numeric(mid)))
    } else {
      abort_bad_mid(mid)
    }
  } else if (is.list(mid) && !is.data.frame(mid) && length(mid) >= 1L) {
    rows <- dplyr::bind_rows(lapply(mid, function(el) {
      if (
        !is.numeric(el) ||
          length(el) == 0L ||
          any(is.na(el)) ||
          any(is.infinite(el))
      ) {
        abort_bad_mid(mid)
      }
      if (length(el) == 1L && el > 0) {
        mid_rows_symmetric(el)
      } else if (length(el) == 2L && el[[1]] < 0 && el[[2]] > 0) {
        mid_row_asymmetric(el[[1]], el[[2]])
      } else {
        abort_bad_mid(mid)
      }
    }))
  } else {
    abort_bad_mid(mid)
  }

  bounds <- rows[!duplicated(rows[c("rope_low", "rope_high")]), , drop = FALSE]
  # Labelled MIDs as soon as one range is asymmetric, numeric MIDs otherwise
  mid_vals <- if (any(bounds$is_asymmetric)) bounds$mid_label else bounds$num_val
  bounds$mid <- mid_vals
  bounds <- bounds[c("mid", "mid_label", "rope_low", "rope_high", "is_asymmetric")]
  list(mid_vals = mid_vals, mid_bounds = bounds)
}

#' Resolve MID selection for `print.pnp_individual_certainty()` and `plot.pnp_individual_certainty()`
#'
#' @param available_mids Vector of MIDs stored in `x$meta$mid`.
#' @param mid_select User-supplied `mid_select`.
#' @param mid_bounds Optional `mid_bounds` tibble from `x$meta$mid_bounds`.
#' @param single Logical; whether only a single MID selection is allowed.
#' @param default_all Logical; whether `NULL` selects all MIDs.
#'
#' @return Vector of selected MIDs matching `available_mids` type.
#' @noRd
resolve_print_mids <- function(
  available_mids,
  mid_select = NULL,
  mid_bounds = NULL,
  single = FALSE,
  default_all = FALSE,
  call = rlang::caller_env()
) {
  if (is.null(mid_select)) {
    return(default_mid_selection(available_mids, single, default_all))
  }

  resolved <- NULL

  if (
    (is.numeric(mid_select) || is.character(mid_select)) &&
      length(mid_select) >= 1L &&
      !any(is.na(mid_select)) &&
      all(mid_select %in% available_mids)
  ) {
    resolved <- unique(mid_select)
  } else if (
    is.numeric(mid_select) &&
      length(mid_select) == 2L &&
      !any(is.na(mid_select)) &&
      mid_select[[1]] < 0 &&
      mid_select[[2]] > 0 &&
      !is.null(mid_bounds)
  ) {
    idx <- which(
      mid_bounds$rope_low == mid_select[[1]] &
        mid_bounds$rope_high == mid_select[[2]]
    )
    if (length(idx) >= 1L) {
      resolved <- unique(available_mids[idx])
    }
  } else if (
    is.list(mid_select) &&
      length(mid_select) >= 1L &&
      !is.null(mid_bounds)
  ) {
    matched_idx <- integer(0)
    ok <- TRUE
    for (el in mid_select) {
      if (is.numeric(el) && length(el) == 2L && !any(is.na(el))) {
        idx <- which(
          mid_bounds$rope_low == el[[1]] & mid_bounds$rope_high == el[[2]]
        )
      } else if (is.numeric(el) && length(el) == 1L && !is.na(el)) {
        idx <- which(
          mid_bounds$rope_low == -el & mid_bounds$rope_high == el
        )
      } else {
        idx <- integer(0)
      }
      if (length(idx) == 0L) {
        ok <- FALSE
        break
      }
      matched_idx <- c(matched_idx, idx)
    }
    if (ok && length(matched_idx) >= 1L) {
      resolved <- unique(available_mids[matched_idx])
    }
  } else if (
    !is.null(mid_bounds) &&
      (is.numeric(mid_select) || is.character(mid_select)) &&
      length(mid_select) >= 1L &&
      !any(is.na(mid_select))
  ) {
    # Symmetric MID values among labelled (mixed) MIDs, or printed labels
    # such as "2.0" for numeric MIDs. Never positions.
    idx <- if (is.numeric(mid_select)) {
      match(
        paste(-mid_select, mid_select),
        paste(mid_bounds$rope_low, mid_bounds$rope_high)
      )
    } else {
      match(mid_select, mid_bounds$mid_label)
    }
    if (!anyNA(idx)) {
      resolved <- unique(available_mids[idx])
    }
  }

  if (is.null(resolved) || (isTRUE(single) && length(resolved) != 1L)) {
    labels <- if (is.null(mid_bounds)) available_mids else mid_bounds$mid_label
    cli::cli_abort(
      c(
        "x" = "Argument {.arg mid_select} must {if (single) 'be a single MID' else 'contain MIDs'} as shown in the output: {.val {labels}}.",
        "i" = "Received {.val {mid_select}}. MIDs are selected by value or label, not by position."
      ),
      class = error_class("bad_mid_select"),
      call = call
    )
  }

  resolved
}

resolve_joint_mid <- function(mid, value_names, call = rlang::caller_env()) {
  k <- length(value_names)

  abort_bad_mid <- function(msg = NULL, info = NULL) {
    cli::cli_abort(
      c(
        "x" = msg %||%
          paste0(
            "Argument {.arg mid} must be a positive numeric scalar, an asymmetric range `c(low, high)` with `low < 0 < high`, a positive numeric vector of length ",
            k,
            ", or a list of length ",
            k,
            "."
          ),
        "i" = info %||%
          "Received {.val {if (missing(mid)) NULL else mid}}."
      ),
      class = error_class("bad_mid"),
      call = call
    )
  }

  if (missing(mid) || is.null(mid)) {
    abort_bad_mid()
  }

  is_valid_pos_num <- function(v) {
    is.numeric(v) &&
      length(v) >= 1L &&
      !any(is.na(v)) &&
      !any(is.infinite(v)) &&
      all(v > 0)
  }

  is_asym_range <- function(v) {
    is.numeric(v) &&
      length(v) == 2L &&
      !any(is.na(v)) &&
      !any(is.infinite(v)) &&
      v[[1]] < 0 &&
      v[[2]] > 0
  }

  parse_outcome_element <- function(el) {
    if (is_asym_range(el)) {
      return(mid_row_asymmetric(el[[1]], el[[2]]))
    }

    if (is_valid_pos_num(el)) {
      return(mid_rows_symmetric(el))
    }

    if (is.list(el) && !is.data.frame(el) && length(el) >= 1L) {
      rows <- lapply(el, function(sub_el) {
        if (is_asym_range(sub_el)) {
          mid_row_asymmetric(sub_el[[1]], sub_el[[2]])
        } else if (is_valid_pos_num(sub_el) && length(sub_el) == 1L) {
          mid_rows_symmetric(sub_el)
        } else {
          abort_bad_mid()
        }
      })
      return(dplyr::bind_rows(rows))
    }

    abort_bad_mid()
  }

  if (is.numeric(mid)) {
    if (is_asym_range(mid) && is.null(names(mid))) {
      parsed_list <- replicate(k, parse_outcome_element(mid), simplify = FALSE)
      names(parsed_list) <- value_names
    } else if (is_valid_pos_num(mid) && (length(mid) %in% c(1L, k))) {
      if (length(mid) == 1L) {
        mid_vec <- rep(mid, k)
      } else if (!is.null(names(mid)) && all(value_names %in% names(mid))) {
        mid_vec <- unname(mid[value_names])
      } else {
        mid_vec <- unname(mid)
      }
      parsed_list <- lapply(mid_vec, parse_outcome_element)
      names(parsed_list) <- value_names
    } else {
      abort_bad_mid(
        msg = paste0(
          "Numeric {.arg mid} must be a positive scalar, an asymmetric range `c(low, high)` with `low < 0 < high`, or a positive numeric vector of length ",
          k,
          " (matching the number of outcomes)."
        ),
        info = paste0(
          "To supply outcome-specific asymmetric ranges or multiple MID steps, pass a list of length ",
          k,
          " (e.g., {.code list(c(-10, 5), c(-2, 3))})."
        )
      )
    }
  } else if (is.list(mid) && !is.data.frame(mid)) {
    if (length(mid) != k) {
      abort_bad_mid(
        msg = paste0(
          "List {.arg mid} must have length ",
          k,
          " (one element per outcome)."
        ),
        info = paste0("Received a list of length ", length(mid), ".")
      )
    }

    if (!is.null(names(mid)) && all(value_names %in% names(mid))) {
      mid <- mid[value_names]
    }

    parsed_list <- lapply(mid, parse_outcome_element)
    names(parsed_list) <- value_names
  } else {
    abort_bad_mid()
  }

  lens <- vapply(parsed_list, nrow, integer(1))
  max_len <- max(lens)
  if (!all(lens %in% c(1L, max_len))) {
    abort_bad_mid(
      msg = "All outcomes in {.arg mid} must have the same number of MID steps (or 1 step to be recycled).",
      info = "Received step counts: {.val {lens}}."
    )
  }

  expanded_list <- lapply(parsed_list, function(tbl) {
    if (nrow(tbl) == 1L && max_len > 1L) {
      tbl[rep(1L, max_len), , drop = FALSE]
    } else {
      tbl
    }
  })

  # Deduplicate identical joint steps across all outcomes
  lbl_mat <- lapply(expanded_list, function(tbl) tbl$mid_label)
  step_labels_raw <- do.call(paste, c(lbl_mat, list(sep = " / ")))
  keep_idx <- !duplicated(step_labels_raw)
  mid_labels <- step_labels_raw[keep_idx]

  mid_grid_cols <- lapply(expanded_list, function(tbl) {
    sub_tbl <- tbl[keep_idx, , drop = FALSE]
    if (any(sub_tbl$is_asymmetric)) {
      sub_tbl$mid_label
    } else {
      sub_tbl$num_val
    }
  })
  names(mid_grid_cols) <- value_names

  low_grid_cols <- lapply(expanded_list, function(tbl) {
    tbl$rope_low[keep_idx]
  })
  names(low_grid_cols) <- value_names

  high_grid_cols <- lapply(expanded_list, function(tbl) {
    tbl$rope_high[keep_idx]
  })
  names(high_grid_cols) <- value_names

  list(
    mid_grid = tibble::as_tibble(mid_grid_cols),
    rope_low_grid = tibble::as_tibble(low_grid_cols),
    rope_high_grid = tibble::as_tibble(high_grid_cols),
    mid_labels = mid_labels
  )
}

resolve_joint_mid_select <- function(
  meta,
  mid_select = NULL,
  single = FALSE,
  default_all = FALSE,
  call = rlang::caller_env()
) {
  available_mids <- meta$mid
  k <- length(meta$value_cols)

  if (is.null(mid_select)) {
    return(default_mid_selection(available_mids, single, default_all))
  }

  resolved <- NULL
  if (
    is.character(mid_select) &&
      length(mid_select) >= 1L &&
      !any(is.na(mid_select))
  ) {
    if (all(mid_select %in% available_mids)) {
      resolved <- unique(mid_select)
    }
  } else if (
    is.numeric(mid_select) &&
      !any(is.na(mid_select)) &&
      length(mid_select) >= 1L
  ) {
    # A numeric vector of length K is one MID tuple (one value per outcome)
    if (length(mid_select) == k) {
      candidate_label <- paste(
        vapply(
          as.numeric(mid_select),
          format_mid_value,
          character(1)
        ),
        collapse = " / "
      )
      if (candidate_label %in% available_mids) {
        resolved <- candidate_label
      }
    }
  }

  if (is.null(resolved) || (isTRUE(single) && length(resolved) != 1L)) {
    cli::cli_abort(
      c(
        "x" = "Argument {.arg mid_select} must {if (single) 'be a single joint MID' else 'contain joint MIDs'} as shown in the output: {.val {available_mids}}.",
        "i" = "Received {.val {mid_select}}. Use the label or one value per outcome (length {k}), not a position."
      ),
      class = error_class("bad_mid_select"),
      call = call
    )
  }

  resolved
}
