#' Error classes for `cli::cli_abort()`
#'
#' Every error raised by the package carries a specific class
#' (`peoplenotp_error_<type>`) and the shared parent class `peoplenotp_error`.
#'
#' @param type Error type, e.g. `"bad_mid"`.
#'
#' @return Character vector of length 2.
#' @noRd
error_class <- function(type) {
  c(paste0("peoplenotp_error_", type), "peoplenotp_error")
}

#' Abort when a required `better_is` argument was not supplied
#'
#' @param fn Name of the calling function (for the message).
#' @noRd
abort_missing_better_is <- function(fn) {
  cli::cli_abort(
    c(
      "x" = "Argument {.arg better_is} is required in {.fn {fn}}.",
      "i" = "Use {.val lower} when lower values mean improvement (e.g. symptom scores) and {.val higher} when higher values do."
    ),
    class = error_class("bad_better_is"),
    call = NULL
  )
}

#' Resolve and validate a scalar `better_is` argument
#'
#' @param better_is User-supplied `better_is` argument.
#'
#' @return `"lower"` or `"higher"`.
#' @noRd
check_single_better_is <- function(better_is) {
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
      class = error_class("bad_better_is")
    )
  }

  better_is
}

#' Validate the draw structure of a posterior draws data frame
#'
#' Single source of truth for the draw policy shared by
#' `individual_certainty()`, `joint_certainty()`, and `cohort_certainty()`:
#'
#' * no missing values in the value, id, draw, or `.by` columns,
#' * exactly one row per `.by` group, individual, and draw,
#' * all individuals within a `.by` group share the same number of draws.
#'
#' @param data Ungrouped data frame.
#' @param value_cols Character vector of value column names.
#' @param id_col Individual id column name, or `NULL` for single-case data.
#' @param draw_col Draw column name.
#' @param group_cols Character vector of `.by` column names.
#' @param fn Name of the calling function (for messages).
#'
#' @return Invisibly, a list of integer codes and counts used by
#'   `cohort_certainty()` (`grp`, `ids`, `drw`, `n_grp`, `n_id`, `n_drw`,
#'   `pair_present`, `pair_grp`, `n_ind_grp`).
#' @noRd
check_draw_structure <- function(
  data,
  value_cols,
  id_col,
  draw_col,
  group_cols,
  fn
) {
  check_cols <- c(value_cols, id_col, draw_col, group_cols)
  na_cols <- check_cols[vapply(
    check_cols,
    function(col) anyNA(data[[col]]),
    logical(1)
  )]
  if (length(na_cols) > 0L) {
    cli::cli_abort(
      c(
        "x" = "Missing values found in column(s) {.code {na_cols}}.",
        "i" = "{.fn {fn}} needs complete draws; remove or impute missing values first."
      ),
      class = error_class("missing_values"),
      call = NULL
    )
  }

  grp <- group_codes(data, group_cols)
  ids <- group_codes(data, id_col %||% character(0))
  drw <- group_codes(data, draw_col)
  n_grp <- nrow(grp$keys)
  n_id <- nrow(ids$keys)
  n_drw <- nrow(drw$keys)

  row_key <- (as.numeric(grp$code) - 1) * n_id + (ids$code - 1)
  row_key <- row_key * n_drw + drw$code
  dup_rows <- which(duplicated(row_key))
  if (length(dup_rows) > 0L) {
    first <- dup_rows[[1]]
    example <- paste0(
      if (!is.null(id_col)) "{.code {id_col}} = {.val {data[[id_col]][[first]]}}, ",
      "{.code {draw_col}} = {.val {data[[draw_col]][[first]]}}"
    )
    cli::cli_abort(
      c(
        "x" = "Found {length(dup_rows)} duplicated row{?s} per {if (is.null(id_col)) 'draw' else 'individual and draw'}.",
        "i" = paste0("Example: ", example, "."),
        "i" = "{.fn {fn}} needs exactly one row per {if (is.null(id_col)) '' else 'individual and '}draw (within {.arg .by}). Reduce multiple time points to one value per draw first, or add the time variable to {.arg .by}."
      ),
      class = error_class("duplicate_draws"),
      call = NULL
    )
  }

  pair_id <- (as.numeric(grp$code) - 1) * n_id + ids$code
  draws_per_pair <- tabulate(pair_id, nbins = n_grp * n_id)
  pair_present <- which(draws_per_pair > 0)
  pair_grp <- (pair_present - 1) %/% n_id + 1

  bin_key <- (as.numeric(grp$code) - 1) * n_drw + drw$code
  bin_grp <- (sort(unique(bin_key)) - 1) %/% n_drw + 1
  n_draws_grp <- tabulate(bin_grp, nbins = n_grp)
  n_ind_grp <- tabulate(pair_grp, nbins = n_grp)

  unequal <- draws_per_pair[pair_present] != n_draws_grp[pair_grp]
  if (any(unequal)) {
    bad_ids <- if (is.null(id_col)) {
      character(0)
    } else {
      ids$keys[[id_col]][(pair_present[unequal] - 1) %% n_id + 1]
    }
    cli::cli_abort(
      c(
        "x" = "All individuals must have the same set of draws (within {.arg .by}).",
        "i" = "{length(bad_ids)} individual{?s} with a different number of draws, e.g. {.val {utils::head(bad_ids, 5)}}."
      ),
      class = error_class("unequal_draws"),
      call = NULL
    )
  }

  invisible(list(
    grp = grp,
    ids = ids,
    drw = drw,
    n_grp = n_grp,
    n_id = n_id,
    n_drw = n_drw,
    pair_present = pair_present,
    pair_grp = pair_grp,
    n_ind_grp = n_ind_grp
  ))
}
