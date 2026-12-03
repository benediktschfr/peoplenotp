# Layout helpers shared by the plot methods. Sizes assume the page width that
# the package targets, 6.5 inches.

#' Number of facet columns that facet_wrap() chooses for `n_panels` panels
#' @noRd
facet_columns <- function(n_panels) {
  if (n_panels <= 1L) {
    return(1L)
  }
  as.integer(ggplot2::wrap_dims(n_panels)[[2]])
}

#' Width, in characters, at which long `.by` labels in the strips are wrapped
#'
#' Roughly one character per 0.1 inch of the panel width on a 6.5 inch page.
#'
#' @param n_panels Number of facet panels.
#' @noRd
strip_wrap_width <- function(n_panels) {
  max(10L, as.integer(floor(5.5 / facet_columns(n_panels) / 0.1)))
}

#' Facet over the `.by` groups, with long labels wrapped
#'
#' @param group_cols Character vector of `.by` column names.
#' @param n_panels Number of distinct groups.
#' @noRd
facet_by_group <- function(group_cols, n_panels) {
  ggplot2::facet_wrap(
    stats::reformulate(group_cols),
    labeller = ggplot2::label_wrap_gen(
      width = strip_wrap_width(n_panels),
      multi_line = TRUE
    )
  )
}

#' Number of distinct `.by` groups in a data frame
#' @noRd
count_groups <- function(data, group_cols) {
  if (length(group_cols) == 0L) {
    return(1L)
  }
  nrow(unique(as.data.frame(data)[group_cols]))
}

#' Text size (mm) of the direction cues, smaller with more facet columns
#'
#' 3.5 mm is about 10 pt; 2.6 mm is about 7.4 pt, the smallest size used.
#' @noRd
cue_text_size <- function(n_panels) {
  if (facet_columns(n_panels) <= 2L) 3.5 else 2.6
}

#' Number of rows of labels needed so that discrete x-axis labels do not overlap
#'
#' @param labels Character vector of axis labels.
#' @param n_panels Number of facet panels.
#'
#' @return An integer from 1 to 3.
#' @noRd
axis_label_rows <- function(labels, n_panels) {
  label_width <- max(nchar(labels)) * 0.075
  available <- 5.5 / facet_columns(n_panels) / length(labels)
  as.integer(min(3L, max(1L, ceiling(label_width / available))))
}

#' Spacing of a continuous colorbar: room between title and bar, and between
#' bar and labels
#'
#' @param aesthetic `"colour"` or `"fill"`.
#' @param active Whether the scale is continuous; `FALSE` returns `NULL`.
#' @noRd
colorbar_guide <- function(aesthetic = "colour", active = TRUE) {
  if (!active) {
    return(NULL)
  }
  guide <- ggplot2::guide_colourbar(
    theme = ggplot2::theme(
      legend.key.width = ggplot2::unit(35, "mm"),
      legend.title = ggplot2::element_text(margin = ggplot2::margin(r = 10, b = 4)),
      legend.text = ggplot2::element_text(margin = ggplot2::margin(t = 5))
    )
  )
  do.call(ggplot2::guides, stats::setNames(list(guide), aesthetic))
}

#' Number of facet rows that facet_wrap() chooses for `n_panels` panels
#' @noRd
facet_rows <- function(n_panels) {
  if (n_panels <= 1L) {
    return(1L)
  }
  as.integer(ggplot2::wrap_dims(n_panels)[[1]])
}
