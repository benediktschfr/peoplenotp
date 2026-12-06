# Named arguments of the plot() methods. One table feeds both the error for
# unknown or removed arguments and the argument table in the help pages.

#' Former names of plot arguments
#'
#' Single source for the renamed arguments of `plot()` (see
#' `plans/rename-map.md`, sections "Arguments" and "Plots").
#'
#' @noRd
plot_former_names <- c(
  outcome = "direction",
  point_alpha = "alpha",
  color_palette = "palette",
  show_ci = "show_interval"
)

#' Aesthetics that `...` may carry for each plot type
#'
#' Only genuine aesthetics of the geom that draws the points (`geom_point()`)
#' or the tiles (`geom_tile()`). Aesthetics that the package sets itself are
#' left out, with the argument to use instead.
#'
#' @noRd
plot_dots_spec <- function(type) {
  if (type %in% c("volcano", "scatter")) {
    allowed <- c("colour", "color", "shape", "stroke", "fill")
    reserved <- c(size = "point_size", x = NA, y = NA, alpha = "alpha")
  } else {
    allowed <- c("colour", "color", "linewidth", "linetype", "width")
    reserved <- c(
      fill = "palette",
      height = NA,
      x = NA,
      y = NA,
      alpha = "alpha"
    )
  }
  list(allowed = allowed, reserved = reserved)
}

#' Check the named arguments that a plot method forwards through `...`
#'
#' @param dot_names `...names()` of the plot method (`NULL` if none).
#' @param type Resolved plot type.
#' @param call Environment reported as the error call.
#'
#' @return `NULL`, invisibly. Raises `peoplenotp_error_bad_plot_argument`.
#' @noRd
check_plot_dots <- function(dot_names, type, call = rlang::caller_env()) {
  if (is.null(dot_names)) {
    return(invisible(NULL))
  }
  spec <- plot_dots_spec(type)
  geom <- if (type %in% c("volcano", "scatter")) "geom_point" else "geom_tile"

  unnamed <- is.na(dot_names) | !nzchar(dot_names)
  bad <- unnamed | !dot_names %in% spec$allowed
  if (!any(bad)) {
    return(invisible(NULL))
  }

  msgs <- character(0)
  if (any(unnamed)) {
    msgs <- c(
      msgs,
      "x" = "Arguments in {.arg ...} must be named; found {sum(unnamed)} unnamed."
    )
  }
  for (nm in unique(dot_names[bad & !unnamed])) {
    if (nm %in% names(plot_former_names)) {
      msgs <- c(
        msgs,
        "x" = paste0(
          "Argument {.arg ", nm, "} was renamed to {.arg ",
          plot_former_names[[nm]], "}."
        )
      )
    } else if (nm %in% names(spec$reserved)) {
      use <- spec$reserved[[nm]]
      hint <- if (is.na(use)) {
        "is set by the plot"
      } else {
        paste0("is set by {.arg ", use, "}")
      }
      msgs <- c(msgs, "x" = paste0("Argument {.arg ", nm, "} ", hint, "."))
    } else {
      msgs <- c(msgs, "x" = paste0("Unknown argument {.arg ", nm, "}."))
    }
  }
  msgs <- c(
    msgs,
    "i" = paste0(
      "{.arg ...} is only for {.fn ggplot2::", geom, "} aesthetics: ",
      "{.or {.arg {spec$allowed}}}."
    ),
    "i" = "See {.code ?plot.pnp_individual_certainty} for the argument table."
  )

  cli::cli_abort(msgs, class = error_class("bad_plot_argument"), call = call)
}

#' Default of a plot argument, as short text for the help page
#' @noRd
format_plot_default <- function(expr) {
  if (is.null(expr)) {
    return("`NULL`")
  }
  if (is.call(expr) && identical(expr[[1]], as.name("c"))) {
    expr <- expr[[2]]
  }
  paste0("`", paste(deparse(expr, width.cutoff = 500L), collapse = ""), "`")
}

#' Argument table of a plot method
#'
#' Built from the formals of the method and `plot_former_names`.
#'
#' @param fun A plot method.
#' @return A data frame with the columns `argument`, `default`, `former`.
#' @noRd
plot_arg_table <- function(fun) {
  fmls <- as.list(formals(fun))
  fmls <- fmls[!names(fmls) %in% c("x", "...")]
  tibble::tibble(
    argument = names(fmls),
    default = vapply(fmls, format_plot_default, character(1), USE.NAMES = FALSE),
    former = vapply(
      names(fmls),
      function(a) {
        old <- names(plot_former_names)[plot_former_names == a]
        if (length(old)) paste0("`", old, "`", collapse = ", ") else ""
      },
      character(1),
      USE.NAMES = FALSE
    )
  )
}

#' Roxygen lines with the argument table of a plot method (for `@eval`)
#' @noRd
plot_arg_docs <- function(fun) {
  tab <- plot_arg_table(fun)
  rows <- paste0(
    "| `", tab$argument, "` | ", tab$default, " | ", tab$former, " |"
  )
  c(
    "@section Supported arguments:",
    paste0(
      "Arguments are checked. A name that is not listed (or a former ",
      "name) raises an error of class `peoplenotp_error_bad_plot_argument` ",
      "that names the argument and, for a former name, the new one. The ",
      "default shown is the first choice where several are allowed."
    ),
    "",
    "| Argument | Default | Former name |",
    "|:--|:--|:--|",
    rows,
    "",
    paste0(
      "`...` takes only aesthetics of [ggplot2::geom_point()] (volcano ",
      "and scatter: `colour`, `shape`, `stroke`, `fill`) or ",
      "[ggplot2::geom_tile()] (sensitivity: `colour`, `linewidth`, ",
      "`linetype`, `width`). Size, opacity and fill have their own ",
      "arguments."
    )
  )
}
