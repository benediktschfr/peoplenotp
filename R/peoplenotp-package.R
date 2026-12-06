#' peoplenotp: Probability of Meaningful Change for Individuals and Cohorts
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
#' @section Several outcomes:
#' [joint_certainty()] gives the probability that all outcomes improve (or stay
#' inside the ROPE, or deteriorate) together, per individual.
#' `cohort_certainty(values = c(a, b), ...)` gives the same joint proportions
#' for the cohort (improvement, ROPE, deterioration, and mixed results), with
#' one `mid` and one `better_is` per outcome. Proportions refer to the
#' individuals in the data, not to future patients.
#'
#' @section What the output means:
#' All probabilities are probabilities of meaningful change given the model,
#' the prior and the MID, not the probability that a treatment caused the
#' change; see [individual_certainty()].
#'
#' @section The book and the datasets:
#' The package accompanies the book "People, Not p-Values" (Chapters 1 to 13):
#' Chapters 1 to 2 (`thesis`, `imposter`), 3 to 4 (`shoulder`, `phq_9`,
#' [individual_certainty()], [cohort_certainty()], [get_sensitivity_grid()]),
#' 5 to 6 (`burnout`, `espresso`), 7 to 8 (`misophonia`, `man_on_fire`,
#' `return_to_work`), 9 ([joint_certainty()], `athletes`), 10 (`cardiac_rehab`),
#' 11 (validation by simulation), and 12 to 13 (reporting, with `shoulder`
#' again in 12, and `placebo`). All
#' datasets except `placebo` (real data of Claus et al., 2020) are simulated in
#' `data-raw/datasets.R`; each help page states the seed, the direction of the
#' scale and the missing data.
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
