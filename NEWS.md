# peoplenotp 0.0.0.9000

Cleanup of the API (Phases 1 to 5). The package is unreleased, so all changes below are breaking and there are no
deprecation warnings. Every old name, with an exact search pattern and a note
whether a plain replacement is safe, is listed in
[plans/rename-map.md](plans/rename-map.md) (sections "Functions", "Columns",
"Arguments", "Object structure", "Error classes", "Printed output (Phase 4)",
"Plots (Phase 5)", and the list "Manual rewrites").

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

* One layout for all objects: ASCII only, at most 80 characters, MIDs as
  columns, a `Note:` line, at most three MIDs by default.
* Titles: `# Evidence Matrix`, `# Joint Evidence Matrix`,
  `# Individual Certainty`, `# Joint Individual Certainty`,
  `# Cohort Certainty` (with `.by`: `(group = Waitlist, n = 6)`).
* The row label is `Evidence tier`; the single-case table has the MIDs as
  columns; the cohort table has one column per MID.

## Plots and option

* Plot text is ASCII apart from the direction arrows; axis labels use "CrI"
  with the level from the object.
* `plot()` for volcano plots shows the direction cues with arrows (`←`, `→`) on
  their own line between the x-axis tick labels and the x-axis label.
* Long `.by` labels are wrapped, and the plots are laid out for 6.5 inches.
* New: `options(peoplenotp.palette = "grayscale")` switches all plots and the
  theme to a grayscale-safe palette; see `?peoplenotp_palettes`.
* `theme_peoplenotp()` falls back to the default font without an error or a
  warning when the font is missing.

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
