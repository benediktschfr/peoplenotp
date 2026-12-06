#' peoplenotp: Clinical Certainty and Individual Meaningful Change Analysis
#'
#' @description
#' Summarizes posterior draws of individual (and cohort) change by how certain
#' it is that the change is meaningful: beyond a Minimal Important Difference
#' (MID) in the direction of improvement, inside the Region of Practical
#' Equivalence (ROPE), or beyond the MID in the direction of deterioration.
#'
#' @section Workflow:
#' 1. **Draws.** Start with a data frame of posterior draws with one row per
#'    individual and draw: an id column (default `id`), a draw column (default
#'    `.draw`), and the change estimate (default `.epred`), e.g. from
#'    [tidybayes::add_epred_draws()]. Use `id = NULL` for a single case.
#' 2. **Certainty.** [individual_certainty()] for one outcome,
#'    [joint_certainty()] for two or more outcomes at once, and
#'    [cohort_certainty()] for the expected share of improved, unchanged and
#'    deteriorated individuals. All take `mid`, `better_is`, an optional `.by`
#'    grouping and the interval width `ci`.
#' 3. **Print.** Printing an object shows an ASCII table of at most 80
#'    characters (console output only; plot text can contain Unicode, such as
#'    the arrows of the volcano plot), see [print.pnp_certainty].
#' 4. **Extract.** [get_individual_summary()], [get_evidence_matrix()],
#'    [get_sensitivity_grid()], and [get_cohort_summary()] return unrounded
#'    tibbles.
#' 5. **Plot.** `plot()` of an individual or joint object, see
#'    [plot.pnp_individual_certainty()] and [plot.pnp_joint_certainty()];
#'    [plot_ppc()] and [plot_trace()] for model checks; [geom_rope()],
#'    [geom_rops()], and [theme_peoplenotp()] for your own figures.
#'
#' @section Polarity:
#' `better_is` is required in every certainty function: `"lower"` if lower
#' values are better, `"higher"` if higher values are better (one value per
#' outcome in [joint_certainty()]). It decides which side of the ROPE counts as
#' improvement. There is no default, so a forgotten polarity cannot silently
#' flip a result.
#'
#' @section Options:
#' `options(peoplenotp.palette = "grayscale")` switches all plots and
#' [theme_peoplenotp()] to a grayscale-safe palette; the default is `"default"`.
#' See [peoplenotp_palettes].
#'
#' @seealso The book "People, Not p-Values" for the background, and
#'   <https://github.com/benediktschfr/peoplenotp> for the source and issues.
#'
#' @keywords internal
"_PACKAGE"

# Column names used inside data-masking (dplyr) and aesthetic (ggplot2) code.
# Only genuine non-standard evaluation targets belong here; internal tibbles
# are subset with strings instead.
utils::globalVariables(c(
  # rlang pronoun
  ".data",
  # tidybayes draw columns
  ".chain",
  ".draw",
  ".epred",
  ".iteration",
  ".prediction",
  ".value",
  # $individual_summary columns
  "ci_high",
  "ci_low",
  "deterioration_prob",
  "directed_certainty",
  "improvement_prob",
  "joint_deterioration_prob",
  "joint_improvement_prob",
  "joint_pd",
  "joint_rope_prob",
  "makowski_tier",
  "median",
  "mid",
  "pd",
  "rope_high",
  "rope_low",
  "rope_prob",
  "signed_certainty",
  # evidence matrix and print helpers
  "cell",
  "mid_col",
  "n",
  "n_group",
  # sensitivity grid and heatmap
  "n_det",
  "n_imp",
  "n_total",
  "prop_certain",
  "prop_det",
  "prop_imp",
  "threshold",
  "tile_height",
  "y_tile"
))
