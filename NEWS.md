# peoplenotp 0.0.0.9000

Cleanup of the API (Phases 1 to 5). The package is unreleased, so all changes below are breaking and there are no
deprecation warnings.

## Renamed or removed functions

* `joint_individual_certainty()` is now `joint_certainty()`.
* `get_matrix_data()` and `get_matrix_long()` are replaced by
  `get_evidence_matrix()` (long format with `n` and `prop`).
* `summary()` methods are removed; use `print()`.
* `use_default_theme()` is removed; `use_peoplenotp_theme()` returns the
  previous theme invisibly.
* `geom_rope_summary()`, `GeomRopeSummary` and `StatRopeSummary` are no longer
  exported; use `plot(x, include_summary = TRUE)`.

## Arguments

* Common order for the certainty functions: `data, mid, better_is, id, value,
  draw, .by, ci` (`joint_certainty()` has `values` after `data`).
* `draw_col` is now `draw`; `highlight_individual(id_col =)` is now `id =`.
* `better_is` is required everywhere, including `geom_rops()`. It no longer
  defaults to `"lower"` or `"higher"`.
* `plot()`: `outcome` is now `direction`, `point_alpha` is now `alpha`,
  `color_palette` is now `palette`, `show_ci` is now `show_interval`, and
  `type = "joint"` is now `type = "scatter"`.
* `theme_peoplenotp()`: `continuous_scale` and `discrete_scale` are now
  `palette_continuous` and `palette_discrete`.
* `mid_select` takes a MID value or the printed label, never a position.
* `print(digits = )` takes a named vector, e.g. `c(estimate = 2, percent = 1)`.

## Columns and object structure

* `*_pct` columns are now `*_prob` (proportions between 0 and 1), including
  `joint_*_pct`, the per-outcome columns, and the `color_by` values.
* `x$matrix_data` and `x$meta$matrix_long` are replaced by `x$evidence_matrix`.
* `x$meta$value_col` is now `x$meta$value_cols`; cohort results also have
  `x$meta$n_individuals`.
* Class `pnp_joint_individual_certainty` is now `pnp_joint_certainty`, and all
  result classes also inherit from `pnp_certainty`.
* `.by` groups follow the levels of a factor `.by` column, otherwise the order
  of first appearance in the data, in prints, extractors, result rows (also
  cohort) and plot facets. The order is stored in `x$meta$group_levels`.
* With `id = NULL` and `.by`, `print()` shows one compact table per MID with
  one row per group instead of one evidence matrix per group.

## Behavior

* Missing `id` or draw columns, `NA` draws, duplicate rows per individual and
  draw, and unequal draw counts are errors (use `id = NULL` for a single case).
* Intervals are equal-tailed and labelled "95% CrI" (the level follows `ci`).
* MID labels always have at least one decimal (`[-10.0, 5.0]`, `MID = 10.0`).

## Error classes

* Renamed: `bad_ci_width` to `bad_ci`; `bad_include_marginals`,
  `bad_keep_outcome`, `bad_new_levels` to `bad_flag`; `bad_facet_ncol`,
  `bad_patchwork_ncol` to `bad_ncol`; `bad_outcome` to `bad_direction`;
  `bad_color_palette` to `bad_palette`.
* New: `missing_range`, `bad_digits`, `bad_palette_mode`, and the parent class
  `peoplenotp_error` for every package error.

## Print layout

* One layout for all objects: console output is ASCII only (plots are not),
  at most 80 characters, MIDs as
  columns, a `Note:` line, at most three MIDs by default.
* Titles: `# Evidence Matrix`, `# Joint Evidence Matrix`,
  `# Individual Certainty`, `# Joint Individual Certainty`,
  `# Cohort Certainty` (with `.by`: `(group = Waitlist, n = 6)`).
* The row label is `Evidence tier`; the single-case table has the MIDs as
  columns; the cohort table has one column per MID.
* The evidence-matrix and joint prints count unique ids with `.by`, as the
  cohort print does: "90 individuals in 2 scenarios" (same ids in every
  group), "43 individuals, 6 groups" (ids repeat across some groups) and
  "60 individuals in 2 groups" (each individual in one group). Before, rows
  were counted ("180 individuals in 2 groups").
  `individual_certainty()` and `joint_certainty()` now store
  `meta$n_unique_individuals` and `meta$groups_are_scenarios`. Ids reused
  across arms look like scenarios; use unique ids.


## Plots and option

* The ASCII-only rule applies to console output, not to plots: plot text may
  contain Unicode, namely the direction arrows in the x label of volcano
  plots. Axis labels use "CrI" with the level from the object.
* `plot()` for volcano plots shows the direction cues with arrows (`«`, `»`) on
  their own line between the x-axis tick labels and the x-axis label.
* Long `.by` labels are wrapped, and the plots are laid out for 6.5 inches.
* New: `options(peoplenotp.palette = "grayscale")` switches all plots and the
  theme to a grayscale-safe palette; see `?peoplenotp_palettes`.
* `theme_peoplenotp()` falls back to the default font without an error or a
  warning when the font is missing.

## Follow-ups (after Phase 6)

* Per-group print (`id = NULL` with `.by`): the column header now keeps the
  full `.by` name. If the table is too wide, `Improvement` and `Deterioration`
  are abbreviated (`Improv.`, `Deterior.`); if the name still does not fit, the
  column is headed `Group` (the names stay in the title). Previously the
  header was cut (`tim...`).
* Joint prints (single case and per group) add to the `Note:` line that the
  joint shares do not sum to 100% (mixed results are the rest).
* Documentation: `?individual_certainty` explains `pd = 0` for all-zero
  posteriors (for example a change contrast at the reference time) and how to
  use `add_epred_draws(..., incl_autocor = FALSE)` for `brms` models with
  `ar()` terms; `?joint_certainty` explains `values`, `mid`, and `better_is`
  for outcomes with different directions and MIDs, why the joint shares do not
  sum to 1, and has a new two-outcome example; `?use_peoplenotp_theme` states
  the font fallback.
* New: `cohort_certainty(values = c(a, b), ...)` gives the proportion of the
  individuals with a joint improvement, joint ROPE, joint deterioration (all
  outcomes) and the remainder (`joint_mixed`), per draw, with an equal-tailed
  CrI; `mid` and `better_is` as in `joint_certainty()`. The four shares sum to
  1 in every draw. `value` and `values` together is an error
  (`peoplenotp_error_ambiguous_value`); a certainty object cannot be passed as
  `data`. Single-outcome calls are unchanged.

## Documentation

* New help pages `?peoplenotp` and `?print.pnp_certainty` (print layout,
  `digits`, `mid_select`), and runnable examples for every exported function.

## Datasets

* `espresso` is regenerated with seed 2294 (previously 1775664741). The seed is
  chosen by a rule fixed in advance and written in `data-raw/datasets.R`: among
  seeds 1 to 10000, the seed with the most participants who take 0 or 1 espresso,
  have an observed change of 5 to 9 points, and are classed as inconclusive by the
  context-blind model (probability below 80%) but as clearly improving by the
  context-aware model (at least 97.5%). Seed 2294 has 6 such participants (ids 4, 6,
  12, 24, 31, 41); the next best seed has 4. The data-generating process is
  unchanged; only the random draws differ.

## Second follow-up round (book chapters 9 to 13)

* `plot()` for individual and joint results checks the named arguments in
  `...`. An unknown, removed, reserved, or unnamed argument is an error of
  class `peoplenotp_error_bad_plot_argument` that names the argument and, for
  a former name, the new one (`outcome` to `direction`, `point_alpha` to
  `alpha`, `color_palette` to `palette`, `show_ci` to `show_interval`).
  Previously such names reached `geom_point()` / `geom_tile()` and only
  produced the ggplot warning "Ignoring unknown parameters", so the figure was
  wrong without an error. `...` is for geom aesthetics only (`colour`, `shape`,
  `stroke`, `fill` for points; `colour`, `linewidth`, `linetype`, `width` for
  tiles). The help pages of both methods have a table of the arguments with
  defaults and former names, generated from the same table.
* Joint scatter plot: the default axis titles are the outcome names only; the
  interval wording moved into a caption ("Points: posterior medians. Bars: 95%
  CrI."), because long titles were cut off.
* Joint single-case print: lines break only between fields, so `PD =` and the
  value stay together.
* Cohort print: if the same individuals appear in every `.by` group, the groups
  are scenarios, and the note counts each individual once ("90 individuals in
  2 scenarios" instead of "180 individuals in 2 groups"). New
  `x$meta$groups_are_scenarios` and `x$meta$n_unique_individuals`.
* Cohort print: if ids repeat across `.by` groups without being the same in
  every group (for example horizons and treatment, 43 patients), the note
  counts each individual once and lists the groups: "43 individuals, 6 groups"
  instead of "129 individuals in 6 groups". The scenario wording is unchanged.
* `plot_ppc()` drops rows with a missing outcome (for example from `mi()`
  models) before drawing the observed density, which removes the ggplot2
  warning "Removed 9 rows". `?plot_ppc` says so.
* Fonts: an installed font that is not known to the R font database of Windows
  graphics devices is registered with `grDevices::windowsFonts()`, which stops
  the warning "font family not found in Windows font database" in
  `windows()`, `png(type = "windows")` and similar devices; an unknown font
  falls back to the default family without a warning on every device.
* Documentation: typo fixes ("an joint evidence matrix"); "certainty" is used
  only for thresholds, otherwise "probability of meaningful change";
  `?individual_certainty` says what the output is and is not (not the
  probability that the treatment caused the change; no causal reading for a
  single arm or a pre-post design); `?cohort_certainty` documents scenario
  groups; `?peoplenotp` and the README refer to Chapters 1 to 13 and describe
  `cohort_certainty(values = )`.
* Datasets: every help page was checked against the data and the book. All
  simulated datasets say so in the first line and give the seed and
  `data-raw/datasets.R`. Corrections: `placebo` (citation Claus, Scherbaum and
  Bonnet, doi 10.1159/000505855; PA is "placebo amplification"; 20 TAU and 23
  PA; 3 patients observed only at intake; BDI-II 0 to 63, lower is better;
  direction of `shaps`), `return_to_work` (`size = 2`, upper bound 31, not 100
  and 32), `cardiac_rehab` (activity rises on average, gaps are not permanent
  dropout, 162 of 1,080 values missing), `athletes` (designed correlation -0.75,
  observed person-level correlation about -0.8), `thesis` (MID 100 words in the
  book), `burnout`, `espresso`, `misophonia`, `man_on_fire`, `shoulder`,
  `phq_9`, `imposter`. The label of `phq_9$time` read "Meassurement" and is now
  "Measurement"; no values changed.

## Documentation

* The package title is now "Probability of Meaningful Change for Individuals
  and Cohorts" (was "Clinical Certainty and Individual Meaningful Change
  Analysis"), and the description is rewritten to match the book.
* The "Used in Chapter" lines of the dataset help pages follow the final book:
  `thesis` 1, `imposter` 2, `shoulder` 3 and 12, `phq_9` 3 (described again in
  4), `burnout` 5, `espresso` 6, `misophonia` and `man_on_fire` 7,
  `return_to_work` 8, `athletes` 9, `cardiac_rehab` 10, `placebo` 13,
  `custom_palettes` 8 and 9.
* `?get_sensitivity_grid` and `?individual_certainty` state that the grid
  counts `improvement_prob >= threshold` while the evidence tiers use strict
  comparisons (`>`), so an individual exactly on a boundary (for example
  1,950 of 2,000 draws beyond the MID at 0.975) is counted by the grid but
  "Undecided" in the tiers. No code change; aligning the two rules is planned
  for a versioned release.

## IRT chapter: new PHQ-9 data

* `phq_9` is regenerated by a new generator (breaking: all values change). The
  items follow a graded response model with slopes from 0.8 to 2.0, spread
  thresholds and a rarely endorsed item 9; baseline theta is N(0, 1) and the
  true change N(-1.5, 1.1), so about 9% of patients get worse. Sum scores fall
  from 16.1 (SD 5.2) to 10.0 (SD 6.8). The old data had a ceiling at baseline
  (no 0 on items 1 and 2), which broke a longitudinal calibration. The script
  starts at seed 20261208 and takes the first seed for which every category
  is observed for every item at both occasions; 20261208 passes.
* New dataset `phq_9_truth`: the true latent values per patient (`theta_pre`,
  `theta_post`, change on the latent scale and in points via the true test
  characteristic curve) and the item parameter table (`a`, `b1` to `b3`,
  `d1` to `d3`), so an IRT analysis of `phq_9` can be checked against the truth.
* `data-raw/datasets.R`: the old PHQ-9 block, including the wrong comment
  that the intervention lowers the score "um 1.0" while the code used -2, is
  replaced by the documented generator.
