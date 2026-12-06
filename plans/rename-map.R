# Generates plans/rename-map.md (build-ignored).
#
# Run from the package root: source("plans/rename-map.R")
# Book line numbers are computed fresh from the chapter files on every run.

book_dir <- "../people-not-p-values/03-book"

entries <- list(
  # --- Renamed functions ------------------------------------------------------
  list(
    section = "Functions",
    old = "`joint_individual_certainty()`",
    new = "`joint_certainty()`",
    pattern = "\\bjoint_individual_certainty\\b",
    note = "Same arguments apart from the new order and `draw` (see below)."
  ),
  list(
    section = "Functions",
    old = "`get_matrix_data()`, `get_matrix_long()`",
    new = "`get_evidence_matrix()`",
    pattern = "\\bget_matrix_(data|long)\\b",
    note = paste(
      "Returns the long matrix (`n`, `prop`). The wide, formatted matrix only",
      "exists in `print()`."
    )
  ),
  list(
    section = "Functions",
    old = "`use_default_theme()`",
    new = "removed",
    pattern = "\\buse_default_theme\\b",
    note = paste(
      "`use_peoplenotp_theme()` now returns the previous theme invisibly:",
      "`old <- use_peoplenotp_theme(); ggplot2::set_theme(old)`."
    )
  ),
  list(
    section = "Functions",
    old = "`summary(<certainty object>)`",
    new = "removed; use `print()`",
    pattern = "\\bsummary\\(",
    note = paste(
      "The methods were identical to `print()`. All book hits below are",
      "`summary()` on other objects (brms models, clinicalsignificance) and",
      "need no change."
    )
  ),
  list(
    section = "Functions",
    old = "`geom_rope_summary()`, `GeomRopeSummary`, `StatRopeSummary`",
    new = "internal (not exported)",
    pattern = "\\b(geom_rope_summary|GeomRopeSummary|StatRopeSummary)\\b",
    note = "Use `plot(x, include_summary = TRUE)` instead."
  ),
  # --- Old book-only names (already gone before this cleanup) ---------------
  list(
    section = "Pre-cleanup names still in the book",
    old = "`get_clinical_certainty(data, col, range = , better_is = )`",
    new = "`individual_certainty(data, mid = , better_is = , value = )`",
    pattern = "\\bget_clinical_certainty\\b",
    note = paste(
      "Manual rewrite: `range` becomes `mid`, the second positional argument",
      "(the value column) becomes `value =`. Includes prose mentions."
    )
  ),
  list(
    section = "Pre-cleanup names still in the book",
    old = "`get_joint_clinical_certainty(data, col1, col2, ranges = )`",
    new = "`joint_certainty(data, values = c(col1, col2), mid = list(...))`",
    pattern = "\\bget_joint_clinical_certainty\\b",
    note = "Manual rewrite: the two positional columns become `values`, `ranges` becomes `mid`."
  ),
  list(
    section = "Pre-cleanup names still in the book",
    old = "`get_clinical_sensitivity_grid(col =, id_col =, rope_range =, rope_step =, threshold_range =, threshold_step =, outcome =)`",
    new = "`individual_certainty(mid = seq(...)) |> get_sensitivity_grid(thresholds = seq(...))`",
    pattern = "\\bget_clinical_sensitivity_grid\\b",
    note = "Manual rewrite: MID steps go into `mid`, threshold steps into `thresholds`."
  ),
  list(
    section = "Pre-cleanup names still in the book",
    old = "`get_posteriorpc()`",
    new = "`plot_ppc()`",
    pattern = "\\bget_posteriorpc\\b",
    note = ""
  ),
  list(
    section = "Pre-cleanup names still in the book",
    old = "`range =` / `ranges =` arguments of the old functions",
    new = "`mid =`",
    pattern = "\\branges?\\s*=",
    note = paste(
      "Only the hits inside `get_clinical_certainty()` and",
      "`get_joint_clinical_certainty()` calls change. Hits in `rope()`",
      "(bayestestR) and `geom_rope(x_range = , y_range = )` stay."
    )
  ),
  # --- Intervals ---------------------------------------------------------------
  list(
    section = "Intervals",
    old = "`median_hdi()`",
    new = "`median_qi()`",
    pattern = "\\bmedian_hdi\\b",
    note = paste(
      "All package intervals are equal-tailed (quantile) 95% CrI via",
      "`median_qi()`, labelled \"95% CrI\". Includes prose mentions."
    )
  ),
  # --- Columns -----------------------------------------------------------------
  list(
    section = "Columns",
    old = "`improvement_pct`",
    new = "`improvement_prob`",
    pattern = "\\bimprovement_pct\\b",
    note = paste(
      "Proportion between 0 and 1 (unchanged values). User-created names such",
      "as `mean_improvement_pct` (12:88) do not match this pattern."
    )
  ),
  list(
    section = "Columns",
    old = "`rope_pct`",
    new = "`rope_prob`",
    pattern = "\\brope_pct\\b",
    note = ""
  ),
  list(
    section = "Columns",
    old = "`deterioration_pct`",
    new = "`deterioration_prob`",
    pattern = "\\bdeterioration_pct\\b",
    note = ""
  ),
  list(
    section = "Columns",
    old = "`joint_improvement_pct`, `joint_rope_pct`, `joint_deterioration_pct`",
    new = "`joint_improvement_prob`, `joint_rope_prob`, `joint_deterioration_prob`",
    pattern = "\\bjoint_(improvement|rope|deterioration)_pct\\b",
    note = ""
  ),
  list(
    section = "Columns",
    old = "`rope_pct_<outcome>`, `improvement_pct_<outcome>`, `deterioration_pct_<outcome>` (`include_marginals = TRUE`)",
    new = "`rope_prob_<outcome>`, `improvement_prob_<outcome>`, `deterioration_prob_<outcome>`",
    pattern = "\\b(improvement|rope|deterioration)_pct_[A-Za-z0-9_.]+",
    note = ""
  ),
  list(
    section = "Columns",
    old = "`color_by = \"improvement_pct\"` and the other `*_pct` values (also `joint_*_pct` and the joint aliases `rope_pct` etc.)",
    new = "`color_by = \"improvement_prob\"` etc.",
    pattern = "color_by\\s*=\\s*\"?(joint_)?(improvement|rope|deterioration)_pct",
    note = "Covered by the column patterns above; listed separately for completeness."
  ),
  list(
    section = "Columns",
    old = "default mapping of the internal summary geom: `aes(improvement = improvement_pct, deterioration = deterioration_pct)`",
    new = "`aes(improvement = improvement_prob, deterioration = deterioration_prob)`",
    pattern = "\\bimprovement\\s*=\\s*improvement_pct\\b",
    note = "Internal only (the geom is no longer exported)."
  ),
  list(
    section = "Columns",
    old = "evidence matrix column `pct` (0 to 100)",
    new = "removed; use `prop * 100`",
    pattern = "\\$pct\\b|\\bpct\\s*[,)]",
    note = "The matrix keeps `n` and `prop`."
  ),
  # --- Object structure ------------------------------------------------------
  list(
    section = "Object structure",
    old = "`x$matrix_data` (wide, formatted strings), `x$meta$matrix_long`",
    new = "`x$evidence_matrix` (long: `n`, `prop`)",
    pattern = "\\$matrix_data\\b|\\$matrix_long\\b",
    note = ""
  ),
  list(
    section = "Object structure",
    old = "class `pnp_joint_individual_certainty`",
    new = "class `c(\"pnp_joint_certainty\", \"pnp_certainty\")`",
    pattern = "pnp_joint_individual_certainty",
    note = paste(
      "All three result classes now also inherit from `pnp_certainty`",
      "(`pnp_individual_certainty`, `pnp_cohort_certainty` keep their names)."
    )
  ),
  # --- Arguments -------------------------------------------------------------
  list(
    section = "Arguments",
    old = "`draw_col =` (all three certainty functions)",
    new = "`draw =`",
    pattern = "\\bdraw_col\\s*=",
    note = "`x$meta$draw_col` keeps its name (it stores the column name, like `id_col`)."
  ),
  list(
    section = "Arguments",
    old = "`highlight_individual(id_col = )`",
    new = "`highlight_individual(id = )`",
    pattern = "\\bid_col\\s*=",
    note = paste(
      "Hits inside `highlight_individual()` change to `id =`. Hits inside",
      "`get_clinical_sensitivity_grid()` disappear with that rewrite."
    )
  ),
  list(
    section = "Arguments",
    old = "`plot(<certainty>, type = \"sensitivity\", outcome = )`",
    new = "`direction = `",
    pattern = "\\boutcome\\s*=\\s*\"(both|improvement|deterioration)\"",
    note = paste(
      "Only quoted direction values match. `outcome = imposter_score` and",
      "`outcome = bdi` (clinicalsignificance) are not affected. Hits inside",
      "`get_clinical_sensitivity_grid()` disappear with that rewrite."
    )
  ),
  list(
    section = "Arguments",
    old = "`plot(..., point_alpha = )`",
    new = "`alpha = `",
    pattern = "\\bpoint_alpha\\b",
    note = "Also sets the tile opacity of the sensitivity heatmap."
  ),
  list(
    section = "Arguments",
    old = "`plot(<joint>, type = \"joint\")`",
    new = "`type = \"scatter\"`",
    pattern = "type\\s*=\\s*\"joint\"",
    note = "Default plot type of joint results; only explicit uses change."
  ),
  list(
    section = "Arguments",
    old = "`theme_peoplenotp(continuous_scale = , discrete_scale = )`",
    new = "`palette_continuous = `, `palette_discrete = `",
    pattern = "\\b(continuous_scale|discrete_scale)\\s*=",
    note = ""
  ),
  list(
    section = "Arguments",
    old = "argument order `f(data, id, value, mid, .by, better_is, draw_col, ci)` (cohort: `..., better_is, .by, ...`; joint: `data, id, values, mid, ...`)",
    new = "`individual_certainty(data, mid, better_is, id, value, draw, .by, ci)`, `joint_certainty(data, values, mid, better_is, id, draw, .by, ci, include_marginals)`, `cohort_certainty(data, mid, better_is, id, value, draw, .by, ci, keep_draws)`",
    pattern = NA_character_,
    note = paste(
      "No book call to the current functions passes anything but the data",
      "positionally (parse-based scan of all R chunks). The only positional",
      "calls are to the old functions and are listed under \"Positional",
      "calls\" below."
    )
  )
)

entries <- c(entries, list(
  list(
    section = "Behavior changes (Phase 2b)",
    old = "`better_is` defaulted to `\"lower\"` (individual, joint, cohort) and `c(\"higher\", \"higher\")` (`geom_rops()`)",
    new = "required; omitting it is an error (`peoplenotp_error_bad_better_is`)",
    pattern = "\\bgeom_rops\\(",
    note = paste(
      "Book scan: every certainty call and both `geom_rops()` calls (hits",
      "listed) already pass `better_is`. The old functions defaulted to",
      "`\"higher\"`; all their book calls pass it too."
    )
  ),
  list(
    section = "Behavior changes (Phase 2b)",
    old = "no `id` and no `id` column silently meant \"one individual\"",
    new = "error (`peoplenotp_error_missing_column`); single cases need `id = NULL`",
    pattern = NA_character_,
    note = "See \"Book scan findings\" for the calls without `id =`."
  ),
  list(
    section = "Behavior changes (Phase 2b)",
    old = "`NA` draws silently dropped (individual, joint); missing draw column ignored; duplicate rows per individual and draw silently pooled; unequal draw counts accepted",
    new = "errors: `peoplenotp_error_missing_values`, `_missing_column`, `_duplicate_draws`, `_unequal_draws` (the policy `cohort_certainty()` already had)",
    pattern = NA_character_,
    note = "Depends on the data, so the static book scan cannot check it; the earlier runtime scan found none in the Phase 2b book. Render the book to see them."
  ),
  list(
    section = "Behavior changes (Phase 2b)",
    old = "`mid_select` could be a position (e.g. `1` for the first joint or labelled MID)",
    new = "`mid_select` is the MID value (`2`, `c(-10, 5)`, one value per outcome for joint) or the printed label (`\"2.0\"`, `\"[-10.0, 5.0]\"`, `\"4.0 / 2.0\"`)",
    pattern = "\\bmid_select\\s*=",
    note = "Book does not use `mid_select`."
  ),
  list(
    section = "Error classes",
    old = "error class `peoplenotp_error_bad_ci_width`",
    new = "`peoplenotp_error_bad_ci`",
    pattern = "peoplenotp_error_bad_ci_width",
    note = ""
  ),
  list(
    section = "Error classes",
    old = "error class `peoplenotp_error_bad_include_marginals`",
    new = "`peoplenotp_error_bad_flag`",
    pattern = "peoplenotp_error_bad_include_marginals",
    note = "One class for every single `TRUE`/`FALSE` argument."
  ),
  list(
    section = "Error classes",
    old = "error class `peoplenotp_error_bad_keep_outcome`",
    new = "`peoplenotp_error_bad_flag`",
    pattern = "peoplenotp_error_bad_keep_outcome",
    note = ""
  ),
  list(
    section = "Error classes",
    old = "error class `peoplenotp_error_bad_new_levels`",
    new = "`peoplenotp_error_bad_flag`",
    pattern = "peoplenotp_error_bad_new_levels",
    note = ""
  ),
  list(
    section = "Error classes",
    old = "error class `peoplenotp_error_bad_facet_ncol`",
    new = "`peoplenotp_error_bad_ncol`",
    pattern = "peoplenotp_error_bad_facet_ncol",
    note = "Only `plot_trace()`; the argument names `facet_ncol` and `patchwork_ncol` are unchanged."
  ),
  list(
    section = "Error classes",
    old = "error class `peoplenotp_error_bad_patchwork_ncol`",
    new = "`peoplenotp_error_bad_ncol`",
    pattern = "peoplenotp_error_bad_patchwork_ncol",
    note = ""
  ),
  list(
    section = "Error classes",
    old = "unclassed errors in `geom_rope()` and `geom_rops()` without a range",
    new = "`peoplenotp_error_missing_range`",
    pattern = "peoplenotp_error_missing_range",
    note = "New class. No old text to search; the pattern finds the new class."
  ),
  list(
    section = "Error classes",
    old = "errors without a common parent class",
    new = "every package error also has the parent class `peoplenotp_error`",
    pattern = "class\\s*=\\s*\"peoplenotp_error\"",
    note = "Use `expect_error(class = \"peoplenotp_error\")` or `inherits(e, \"peoplenotp_error\")` to catch any package error."
  ),
  list(
    section = "Error classes",
    old = "invalid `digits` in `print()` (no class)",
    new = "`peoplenotp_error_bad_digits`",
    pattern = "peoplenotp_error_bad_digits",
    note = "New class (Phase 4)."
  ),
  list(
    section = "Error classes",
    old = "invalid `options(peoplenotp.palette)` (option did not exist)",
    new = "`peoplenotp_error_bad_palette_mode`",
    pattern = "peoplenotp_error_bad_palette_mode",
    note = "New class (Phase 5)."
  )
))

entries <- c(entries, list(
  # --- Phase 3 ---------------------------------------------------------------
  list(
    section = "Object structure",
    old = "`x$meta$value_col` (individual and cohort results)",
    new = "`x$meta$value_cols` (as in joint results); cohort results also gain `x$meta$n_individuals`",
    pattern = "meta\\$value_col\\b",
    note = "Phase 3. Shared `$meta` fields are documented in `?individual_certainty`, section Metadata."
  ),
  # --- Phase 4: titles ----------------------------------------------------------
  list(
    section = "Printed output (Phase 4)",
    old = "title `# Clinical Significance Evidence Matrix` (individual print)",
    new = "`# Evidence Matrix`",
    pattern = "Clinical Significance Evidence Matrix",
    note = paste(
      "Book prose that names the printed title. With `.by`, group titles read",
      "`# Evidence Matrix (group = Waitlist, n = 6)`."
    )
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "`# Joint Clinical Significance Evidence Matrix`",
    new = "`# Joint Evidence Matrix`",
    pattern = "Joint Clinical Significance Evidence Matrix",
    note = ""
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "`# Individual Clinical Significance Summary` (single case)",
    new = "`# Individual Certainty`",
    pattern = "Individual Clinical Significance Summary",
    note = "The id and `.by` values stay in parentheses, e.g. `(id = P03, group = Waitlist)`."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "`# Joint Individual Clinical Significance Summary`",
    new = "`# Joint Individual Certainty`",
    pattern = "Joint Individual Clinical Significance Summary",
    note = ""
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "`# Cohort Clinical Significance Summary`",
    new = "`# Cohort Certainty`",
    pattern = "Cohort Clinical Significance Summary",
    note = ""
  ),
  # --- Phase 4: labels and layout -----------------------------------------------
  list(
    section = "Printed output (Phase 4)",
    old = "row label `Evidence Tier`",
    new = "`Evidence tier`",
    pattern = "Evidence Tier",
    note = paste(
      "Book hits describe the tier as \"the last column\" / \"far right of the",
      "summary table\" of the single-case print. In the new single-case print the",
      "tier is the last row of a table with the MIDs as columns, so the prose",
      "needs a manual rewrite. The column name `makowski_tier` of",
      "`$individual_summary` is unchanged. The legend title in plots stays",
      "`Evidence Tier` (capital T), so do not replace it there."
    )
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "single-case table `MID | Median (95% CI) | PD | Improvement | ROPE | Deterioration | Evidence Tier`",
    new = "one line under the title, `Median change = <x>, 95% CrI [<lo>, <hi>], PD = <p>`, then a table with rows Improvement, ROPE, Deterioration, Evidence tier and one column per MID",
    pattern = "Median \\(95% CI\\)",
    note = paste(
      "Book prose that describes the old table (ch 4, lines 198 to 206) needs a",
      "manual rewrite. Single-case tier labels lose their threshold, e.g.",
      "`Definite Improvement` instead of `Definite Improvement (>99%)`; the",
      "evidence matrix keeps the full labels."
    )
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "interval label `95% CI` in print output and joint plot axes",
    new = "`95% CrI` (or `<ci>% CrI`); all intervals are equal-tailed",
    pattern = "\\b[0-9.]+% CI\\b",
    note = "Plot axis labels follow in Phase 5."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "cohort print: one column per share (`Improvement (% median [95% CrI])`, ...) and one row per MID",
    new = "one column per MID and rows `Improvement`, `ROPE`, `Deterioration` under the header `Proportion`; note: `cells are median [95% CrI], in %`",
    pattern = "% median \\[",
    note = "The `N` column moved into the note (`12 individuals`)."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "`print(x, digits = 1)` (a single number for percentages)",
    new = "`print(x, digits = c(estimate = 2, percent = 1))`; partial vectors such as `c(percent = 0)` are allowed; an unnamed number is an error (`peoplenotp_error_bad_digits`)",
    pattern = "print\\([^)]*digits\\s*=",
    note = "No book print call uses `digits`. (`digits = 1` in ch 13, line 1143, is an argument of the book's own helper.)"
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "cohort print always showed every MID",
    new = "first, middle, and last MID by default (note: `3 of 10 MIDs shown`); new argument `print(x, mid_select = )` with the same rules as for individual results",
    pattern = "mid_select\\s*=",
    note = "Book cohort calls use 1 to 3 MIDs, so their prints are not shortened."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "cohort `.by` groups sorted alphabetically (`$cohort_summary`, `$draws`, print)",
    new = "groups in the order of the factor levels if the `.by` column is a factor, otherwise in order of first appearance in `data`, as for individual and joint results (see the group order entry below)",
    pattern = NA_character_,
    note = "No book cohort call uses `.by`. Supersedes the earlier decision \"first appearance for all types\"."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "group order of `.by` results: first appearance of the (id, group) rows in `$individual_summary` and `$evidence_matrix` (so groups could be interleaved), first appearance in the prints, alphabetical (character) or level order (factor) in the plot facets",
    new = "one group order everywhere (print, `get_individual_summary()`, `get_evidence_matrix()`, `get_sensitivity_grid()`, `get_cohort_summary()`, `$draws`, plot facets): the order of the levels if the `.by` column is a factor (unused levels are dropped), otherwise the order of first appearance in `data`; with several `.by` columns, by the first column, then the second, and so on. Rows of `$individual_summary` are grouped by `.by` group, individuals in order of appearance within a group. The order is stored in `x$meta$group_levels`",
    pattern = "\\.by\\s*=",
    note = "Use a factor to control the order (documented under `.by` in `?individual_certainty` and `?joint_certainty`). Changes the facet order of character `.by` columns from alphabetical to first appearance, and the row order of data whose groups are interleaved. Book hits are `.by` calls; check the facet order of the figures they produce."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "`id = NULL` together with `.by`: one evidence matrix per group (`# Evidence Matrix (week = W1, n = 1)`, note `11 individuals in 11 groups`)",
    new = "one compact table per MID with one row per group, titled `# Individual Certainty (week, n = 1 per group)` (`# Joint Individual Certainty (...)` for joint results): columns `week`, `Median [95% CrI]`, `PD`, `Improvement`, `ROPE`, `Deterioration`; joint results print one table of the estimates of each outcome (`week`, `Outcome`, `Median [95% CrI]`, `PD`) and then, per joint MID, `week`, `Joint PD`, `Joint improvement`, `Joint ROPE`, `Joint deterioration`. The evidence tier is not printed (use `get_individual_summary()`). Note: `3 groups, 1 individual each; Median is the posterior median change; cells are posterior probabilities`",
    pattern = "id\\s*=\\s*NULL",
    note = "Chosen by the arguments (`id = NULL` and `.by`), not by the data. All groups are shown (use `mid_select` for fewer blocks). Labels are cut at 16 characters (`...`), fewer if the table would be wider than 80 characters; output is ASCII-only. Book hits are `id = NULL` calls; only those with `.by` change."
  ),
  list(
    section = "Object structure",
    old = "no record of the group order",
    new = "`x$meta$group_levels`: named list (one element per `.by` column) with the values in display order; present in individual, joint, and cohort results",
    pattern = NA_character_,
    note = "Plots use it for the facet order. Objects created before this change fall back to the order of first appearance in the plot data."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "MID labels of integer input: `[-10, 5]`, `MID = 10`",
    new = "always one decimal at least: `[-10.0, 5.0]`, `MID = 10.0`",
    pattern = "MID = [0-9]+(?![0-9.])",
    note = paste(
      "Also changes `x$meta$mid` and `mid_bounds$mid_label` for integer list input.",
      "Both book hits (`MID = 15` in ch 12:294, `MID = 3 to 8 pts` in ch 13:716) are prose and may stay."
    )
  ),
  # --- Phase 4: errors ------------------------------------------------------------
  list(
    section = "Behavior changes (Phase 2b)",
    old = "error class `peoplenotp_error_bad_outcome` (invalid sensitivity `direction`)",
    new = "`peoplenotp_error_bad_direction`; new class `peoplenotp_error_bad_digits`",
    pattern = "bad_outcome\\b",
    note = "Phase 4. `bad_outcomes_select` (plot `outcomes_select`) is a different class and is unchanged."
  ),
  list(
    section = "Behavior changes (Phase 2b)",
    old = "error headers showed internal helpers (`Error in plot_individual_sensitivity(...)`) or nothing",
    new = "every error names the function the user called (`Error in individual_certainty()`, `plot()`, `print()`)",
    pattern = NA_character_,
    note = "Covered by tests for 50 calls across all exported functions."
  )
))

entries <- c(entries, list(
  # --- Phase 5: plots -----------------------------------------------------------
  list(
    section = "Plots (Phase 5)",
    old = "volcano x label `Posterior Median (with Credible Interval)`",
    new = "`Posterior Median (with 95% CrI)`; the level follows the `ci` of the result",
    pattern = "Posterior Median \\(with Credible Interval\\)",
    note = "The book writes its own labels, see the next entry."
  ),
  list(
    section = "Plots (Phase 5)",
    old = "scatter axis labels `<outcome> (Posterior Median & CI)`",
    new = "`<outcome> (Posterior Median & 95% CrI)`",
    pattern = "Posterior Median & CI",
    note = ""
  ),
  list(
    section = "Plots (Phase 5)",
    old = "\"Credible Interval\" in the book's own axis labels and captions",
    new = "\"CrI\" with the level, e.g. `95% CrI`",
    pattern = "Credible Interval",
    note = paste(
      "Not package output: these are the book's own `labs()` and `fig-cap` text",
      "(ch 11:352 and ch 13:524 are plot text). Prose that spells out",
      "\"credible interval\" may stay."
    )
  ),
  list(
    section = "Plots (Phase 5)",
    old = "Unicode arrows in plot text: left and right arrows (U+2190 to U+2193) in `Improvement` / `Deterioration` labels",
    new = "unchanged: the cue line of the volcano plot still uses the Unicode arrows U+2190 (left) and U+2192 (right), `<left arrow> Improvement` and `Deterioration <right arrow>`; plot text is not ASCII-only (only the console print is); plain `Improvement` / `Deterioration` (joint: `Joint Improvement` / `Joint Deterioration`) in the heatmaps",
    pattern = "[\\x{2190}-\\x{2193}] ?(Joint )?(Improvement|Deterioration)|(Improvement|Deterioration) ?[\\x{2190}-\\x{2193}]",
    note = "Book prose that quotes the plot labels would need the new text; there are no hits."
  ),
  list(
    section = "Plots (Phase 5)",
    old = "volcano direction labels: boxes (left arrow `Improvement`, `Deterioration` right arrow) inside the panels, centered on x = 0",
    new = "the first line of the x-axis title, once per plot, outside the data area: `<left arrow> Improvement            Deterioration <right arrow>` above `Posterior Median (with 95% CrI)` (`<left arrow> Deterioration ... Improvement <right arrow>` when higher is better), with the Unicode arrows U+2190 and U+2192; no label layers over the points. The y axis has headroom (limits 0 to 1 with 6% expansion), so points at 0% and 100% are not clipped",
    pattern = "get_labs\\([^)]*\\)\\$x",
    note = "A custom `x_lab` is also flanked by the cues. The y ticks drop to 0%, 50%, 100% when the facets need two or more rows. The heatmap labels `Improvement` / `Deterioration` are unchanged."
  ),
  list(
    section = "Plots (Phase 5)",
    old = "`include_summary = TRUE`: 12 mm plot margins at the top and bottom, 12 mm gap above the bottom legend, small legend keys; colorbar title and bar without spacing, short colorbars; 5 to 6 y ticks in each small trace panel",
    new = "5.5 pt top and bottom margins, no extra legend gap, 7 mm summary keys with larger glyphs; 35 mm colorbars with room between title, bar and labels; about 3 y ticks per trace panel",
    pattern = NA_character_,
    note = "Layout only. At 6.5 x 4 inches, 2 x 2 facets keep panels of at least 0.79 inch height (0.89 inch without the summary)."
  ),
  list(
    section = "Plots (Phase 5)",
    old = "`plot_ppc()` axis labels `.prediction` and `density`; `plot_trace()` axis labels `.iteration` and `.value`, repeated in every section",
    new = "outcome name and `Density`; `Iteration` (only under the last row of sections) and `Value`",
    pattern = "plot_(ppc|trace)\\(",
    note = "Book hits are the calls whose figures change; captions that name the old axis labels need a check."
  ),
  list(
    section = "Plots (Phase 5)",
    old = "long `.by` labels cut off in the facet strips; two legends of `include_summary = TRUE` wider than the plot; overlapping labelled MIDs on the heatmap x axis",
    new = "strip labels wrapped; legend titles above the keys; axis labels on two or three rows when needed",
    pattern = "include_summary\\s*=",
    note = "Layout only. No book call sets `include_summary`."
  ),
  list(
    section = "Plots (Phase 5)",
    old = "`plot(..., color_palette = )` (individual and joint certainty, sensitivity and volcano/scatter colors)",
    new = "`plot(..., palette = )`",
    pattern = "\\bcolor_palette\\b",
    note = paste(
      "Renamed, not removed: the argument chooses between genuinely different palettes",
      "(carto, viridis, `custom_palettes`), not between color and grayscale, which is",
      "`options(peoplenotp.palette = )`. Package lines before the rename:",
      "R/palettes.R 13, 14, 33, 159, 163, 180, 186-188, 190, 192, 194, 198, 199, 202, 209, 214, 220;",
      "R/plot-certainty.R 43, 106, 141, 153, 266, 269, 276, 364, 387, 401, 426, 447, 471, 520, 536, 546, 675, 681, 685, 689, 697, 699, 705, 707, 714, 761, 803, 842;",
      "R/validate.R 1-23, 300;",
      "tests: test-geoms_and_theme.R 105, 125, 133, 134; test-individual_certainty.R 427, 439, 460, 461;",
      "test-plots.R 237, 254; test-validation.R 299, 303, 307.",
      "Internal helpers renamed with it: `check_color_palette()` to `check_palette()`,",
      "`color_palette_options()` to `palette_options()`."
    )
  ),
  list(
    section = "Plots (Phase 5)",
    old = "error class `peoplenotp_error_bad_color_palette`",
    new = "`peoplenotp_error_bad_palette`",
    pattern = "bad_color_palette",
    note = "R/validate.R 19, 300; tests: test-geoms_and_theme.R 134, test-individual_certainty.R 461. `bad_palette_mode` (invalid option value) is separate."
  ),
  list(
    section = "Plots (Phase 5)",
    old = "`plot(<individual or joint>, show_ci = )`",
    new = "`plot(..., show_interval = )`",
    pattern = "\\bshow_ci\\b",
    note = paste(
      "Not renamed to `ci`: `ci` is the interval level in all computing functions, and plots",
      "take the level from the object (`x$meta$ci`). Package lines before the rename:",
      "R/plot-certainty.R 52, 66, 107, 205, 212, 283, 284, 312, 765, 804, 905, 955, 962, 1029;",
      "tests: helper-plot-spec.R 146, 159; test-individual_certainty.R 250, 251, 257, 295, 303, 304;",
      "test-joint_certainty.R 150; test-plots.R 87, 100."
    )
  ),
  list(
    section = "Plots (Phase 5)",
    old = "no switch for print-safe colors",
    new = "new `options(peoplenotp.palette = \"grayscale\")`; the default palette is unchanged, see `?peoplenotp_palettes`",
    pattern = "peoplenotp\\.palette",
    note = "Opt-in. In grayscale mode `palette` is ignored."
  ),
  list(
    section = "Plots (Phase 5)",
    old = "`theme_peoplenotp()` stopped with an error for a missing font and could try to download it; `palette_continuous` / `palette_discrete` had expression defaults",
    new = "a missing font silently falls back to the device default (never downloaded, never a warning); both palette arguments default to `NULL`, meaning \"the palette of the current mode\" (identical colors in the default mode)",
    pattern = "theme_peoplenotp\\(",
    note = paste(
      "The base `pdf()` and `postscript()` devices cannot use installed fonts. The",
      "book's PDF format sets `dev: \"ragg_png\"`, which can, so `use_peoplenotp_theme()`",
      "is safe there."
    )
  )
))

entries <- c(entries, list(
  # --- Closing additions (Phase 6) ---------------------------------------------
  list(
    section = "Printed output (Phase 4)",
    old = "joint single-case table with the columns `<outcome> (95% CI)`, `Joint PD`, `Joint Improvement`, `Joint ROPE`, `Joint Deterioration`, `Evidence Tier`",
    new = "one line per outcome (`<outcome>: median change = <x>, 95% CrI [<lo>, <hi>], PD = <p>`), then `Joint PD = <p>`, then a table with the rows `Joint improvement`, `Joint ROPE`, `Joint deterioration`, `Evidence tier` and one column per joint MID",
    pattern = "\\(95% CI\\)|Joint (PD|Improvement|ROPE|Deterioration)\\b",
    note = "Book prose that describes the old table needs a manual rewrite."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "group title suffix `(group = Waitlist)` of the printed tables",
    new = "`(group = Waitlist, n = 6)`: the number of individuals is part of the title",
    pattern = "(?<![A-Za-z0-9_.])\\(group = [^,)]+\\)",
    note = paste(
      "Only matters where the book quotes a printed title with `.by` groups.",
      "The lookbehind excludes call arguments such as `aes(group = x)`."
    )
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "cohort print column `N` (number of individuals per row)",
    new = "no column; the number of individuals is in the group title and in the note (`12 individuals`)",
    pattern = "\\|\\s*N\\s*\\|",
    note = "See the cohort print layout entry above."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "cohort print without the number of draws",
    new = "the note names the number of posterior draws per group (`300 draws`, or `200 to 300 draws` if the groups differ), between the number of individuals and the cell format: `Note: lower is better; 12 individuals in 2 groups; 300 draws; cells are median [95% CrI], in %.`",
    pattern = "^Note: ",
    note = "New text; relevant where the book quotes a cohort print verbatim. The draw count was the `n_draws` column of `$cohort_summary`, which is unchanged."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "no summary line under the printed tables",
    new = "one `Note:` line with the polarity (`lower is better`), the number of individuals, and the format of the cells",
    pattern = "^Note: ",
    note = "New text; relevant where the book quotes printed output verbatim."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "`summary(x, format = , digits = , mid_select = )` of certainty objects",
    new = "`print(x, format = , digits = , mid_select = )`",
    pattern = "\\bsummary\\([^)]*(format|digits|mid_select)\\s*=",
    note = "`summary()` methods are removed (see Functions)."
  ),
  list(
    section = "Object structure",
    old = "result classes without a shared parent (`pnp_individual_certainty`, `pnp_cohort_certainty`)",
    new = "`c(\"pnp_individual_certainty\", \"pnp_certainty\")` and `c(\"pnp_cohort_certainty\", \"pnp_certainty\")`",
    pattern = "pnp_(individual|cohort)_certainty",
    note = "The old class names still work with `inherits()`; `pnp_certainty` is new."
  ),
  list(
    section = "Object structure",
    old = "S3 methods `print`, `plot`, `as_tibble`, `as.data.frame` for class `pnp_joint_individual_certainty`",
    new = "the same methods for class `pnp_joint_certainty`",
    pattern = "\\b(print|plot|as_tibble|as\\.data\\.frame)\\.pnp_joint_individual_certainty\\b",
    note = "Only visible when a method is called by its full name."
  ),
  list(
    section = "Object structure",
    old = "`$meta$n_individuals` only in individual and joint results",
    new = "also in cohort results (sum over `.by` groups)",
    pattern = "meta\\$n_individuals",
    note = "Addition, not a break."
  )
))

# Second round (book chapters 9 to 13)
entries <- c(entries, list(
  list(
    section = "Plots (Phase 5)",
    old = "unknown, removed or unnamed arguments of `plot()` were forwarded to `geom_point()` / `geom_tile()` (ggplot warning \"Ignoring unknown parameters\")",
    new = "error `peoplenotp_error_bad_plot_argument` that names the argument and, for a former name, the new one; `...` takes only geom aesthetics",
    pattern = "\\boutcome\\s*=\\s*\"(both|improvement|deterioration)\"",
    note = paste(
      "Former names: `outcome` to `direction`, `point_alpha` to `alpha`,",
      "`color_palette` to `palette`, `show_ci` to `show_interval`. The table is",
      "in the help pages of the plot methods. Hits are the book's remaining",
      "`outcome = ` calls."
    )
  ),
  list(
    section = "Plots (Phase 5)",
    old = "joint scatter axis titles `<outcome> (Posterior Median & 95% CrI)`",
    new = "outcome name only; the caption reads `Points: posterior medians. Bars: 95% CrI.`",
    pattern = "Posterior Median & 95% CrI",
    note = "Long titles were cut off at the default figure size."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "joint single-case print broke an outcome line inside a field (`PD =` / `100.0%`)",
    new = "lines break only between fields (`<outcome>: median change = x`, `95% CrI [lo, hi]`, `PD = p`), continuation lines indented by 4",
    pattern = NA_character_,
    note = "Layout only."
  ),
  list(
    section = "Printed output (Phase 4)",
    old = "cohort print note `180 individuals in 2 groups` when the same ids appear in every `.by` group",
    new = "`90 individuals in 2 scenarios`; new `x$meta$groups_are_scenarios` and `x$meta$n_unique_individuals`",
    pattern = NA_character_,
    note = "Subgroups with different individuals are unchanged (`... in 2 groups`)."
  ),
  list(
    section = "Behavior changes (Phase 2b)",
    old = "`theme_peoplenotp()` / `use_peoplenotp_theme()` warned \"font family not found in Windows font database\" on Windows graphics devices when the font is installed",
    new = "an installed font is registered with `windowsFonts()`; an unknown font falls back silently",
    pattern = NA_character_,
    note = "No book change."
  ),
  list(
    section = "Error classes",
    old = "unknown, removed or unnamed argument in `...` of `plot()`",
    new = "`peoplenotp_error_bad_plot_argument`",
    pattern = "peoplenotp_error_bad_plot_argument",
    note = "New class."
  )
))


# How to treat each entry in the book: "safe" = a plain search and replace is
# enough, "manual" = needs a rewrite or a decision, "none" = no action in the
# book (internal, behavior, or layout). Matched by a substring of `old`; every
# entry must match (closed list).
fix_rules <- c(
  "unknown, removed or unnamed arguments of `plot()`" = "manual",
  "joint scatter axis titles" = "none",
  "joint single-case print broke" = "none",
  "cohort print note `180 individuals" = "none",
  "`theme_peoplenotp()` / `use_peoplenotp_theme()` warned" = "none",
  "unknown, removed or unnamed argument in `...`" = "none",
  "`joint_individual_certainty()`" = "safe",
  "`get_matrix_data()`" = "safe",
  "`use_default_theme()`" = "safe",
  "`summary(<certainty object>)`" = "manual",
  "`geom_rope_summary()`" = "manual",
  "`get_clinical_certainty(" = "manual",
  "`get_joint_clinical_certainty(" = "manual",
  "`get_clinical_sensitivity_grid(" = "manual",
  "`get_posteriorpc()`" = "safe",
  "`range =` / `ranges =`" = "manual",
  "`median_hdi()`" = "manual",
  "`improvement_pct`" = "safe",
  "`rope_pct`" = "safe",
  "`deterioration_pct`" = "safe",
  "`joint_improvement_pct`" = "safe",
  "`rope_pct_<outcome>`" = "safe",
  "`color_by = \"improvement_pct\"`" = "safe",
  "default mapping of the internal summary geom" = "none",
  "evidence matrix column `pct`" = "manual",
  "`x$matrix_data`" = "manual",
  "class `pnp_joint_individual_certainty`" = "safe",
  "`draw_col =`" = "safe",
  "`highlight_individual(id_col = )`" = "manual",
  "`plot(<certainty>, type = \"sensitivity\", outcome = )`" = "safe",
  "`plot(..., point_alpha = )`" = "safe",
  "`plot(<joint>, type = \"joint\")`" = "safe",
  "`theme_peoplenotp(continuous_scale" = "safe",
  "argument order" = "manual",
  "`better_is` defaulted" = "manual",
  "no `id` and no `id` column" = "manual",
  "`NA` draws silently dropped" = "manual",
  "`mid_select` could be a position" = "manual",
  "`x$meta$value_col`" = "safe",
  "`# Clinical Significance Evidence Matrix`" = "safe",
  "`# Joint Clinical Significance Evidence Matrix`" = "safe",
  "`# Individual Clinical Significance Summary`" = "safe",
  "`# Joint Individual Clinical Significance Summary`" = "safe",
  "`# Cohort Clinical Significance Summary`" = "safe",
  "row label `Evidence Tier`" = "manual",
  "single-case table `MID" = "manual",
  "interval label `95% CI`" = "safe",
  "cohort print: one column per share" = "manual",
  "`print(x, digits = 1)`" = "manual",
  "cohort print always showed every MID" = "none",
  "cohort `.by` groups sorted" = "none",
  "group order of `.by` results" = "manual",
  "`id = NULL` together with `.by`" = "manual",
  "no record of the group order" = "none",
  "MID labels of integer input" = "manual",
  "error class `peoplenotp_error_bad_outcome`" = "safe",
  "error headers showed internal helpers" = "none",
  "volcano x label" = "safe",
  "scatter axis labels" = "safe",
  "\"Credible Interval\" in the book's own" = "manual",
  "Unicode arrows" = "safe",
  "volcano direction labels" = "none",
  "`include_summary = TRUE`: 12 mm" = "none",
  "`plot_ppc()` axis labels" = "manual",
  "long `.by` labels cut off" = "none",
  "`plot(..., color_palette = )`" = "safe",
  "error class `peoplenotp_error_bad_color_palette`" = "safe",
  "`plot(<individual or joint>, show_ci = )`" = "safe",
  "no switch for print-safe colors" = "none",
  "`theme_peoplenotp()` stopped with an error" = "none",
  "error class `peoplenotp_error_bad_" = "safe",
  "unclassed errors in" = "none",
  "errors without a common parent class" = "none",
  "invalid `digits`" = "none",
  "invalid `options(peoplenotp.palette)`" = "none",
  "joint single-case table" = "manual",
  "group title suffix" = "manual",
  "cohort print column `N`" = "manual",
  "cohort print without the number of draws" = "none",
  "no summary line under" = "none",
  "`summary(x, format" = "manual",
  "result classes without a shared parent" = "none",
  "S3 methods `print`" = "safe",
  "`$meta$n_individuals` only" = "none"
)
assign_fix <- function(old) {
  hit <- names(fix_rules)[vapply(names(fix_rules), function(k) grepl(k, old, fixed = TRUE), logical(1))]
  if (length(hit) == 0L) stop("No fix rule for entry: ", substr(old, 1, 70), call. = FALSE)
  unname(fix_rules[[hit[[1]]]])
}
entries <- lapply(entries, function(e) {
  e$fix <- assign_fix(e$old)
  e
})

# Static scan of the R chunks of every chapter: calls to the certainty
# functions (current and old names). Nothing is executed; line numbers are
# computed from the chapter files on every run.
old_fns <- c(
  "get_clinical_certainty", "get_joint_clinical_certainty",
  "get_clinical_sensitivity_grid", "joint_individual_certainty"
)
new_fns <- c("individual_certainty", "joint_certainty", "cohort_certainty")

# R chunks of a .qmd file: data frame with the first code line and the code
r_chunks <- function(lines) {
  fence <- grep("^```", lines)
  starts <- fence[grepl("^```\\{r", lines[fence])]
  ends <- vapply(starts, function(s) fence[fence > s][1], integer(1))
  Map(function(s, e) {
    list(first = s + 1L, code = lines[(s + 1L):(e - 1L)])
  }, starts, ends)
}

# Calls to `fns` in one chunk: one row per call
scan_chunk <- function(chunk, fns) {
  text <- paste(chunk$code, collapse = "\n")
  pd <- tryCatch(
    utils::getParseData(parse(text = text, keep.source = TRUE)),
    error = function(e) NULL
  )
  if (is.null(pd)) {
    return(NULL)
  }
  tok <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% fns, ]
  rows <- lapply(seq_len(nrow(tok)), function(i) {
    call_id <- pd$parent[pd$id == tok$parent[[i]]]
    siblings <- pd[pd$parent == pd$parent[pd$id == call_id], ]
    piped <- any(siblings$token == "PIPE") &&
      call_id == max(siblings$id[siblings$token == "expr"])
    cl <- tryCatch(
      str2lang(utils::getParseText(pd, call_id)),
      error = function(e) NULL
    )
    if (is.null(cl)) {
      return(NULL)
    }
    arg_names <- names(cl)[-1]
    if (is.null(arg_names)) arg_names <- rep("", length(cl) - 1L)
    data.frame(
      line = chunk$first + tok$line1[[i]] - 1L,
      fn = tok$text[[i]],
      piped = piped,
      args = I(list(arg_names)),
      n_positional = sum(arg_names == ""),
      not_evaluated = any(grepl("^#\\| *eval: *false", chunk$code)),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

scan_book_calls <- function() {
  files <- sort(list.files(book_dir, "\\.qmd$", full.names = TRUE))
  out <- lapply(files, function(f) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    calls <- lapply(r_chunks(lines), scan_chunk, fns = c(old_fns, new_fns))
    calls <- do.call(rbind, calls)
    if (is.null(calls)) {
      return(NULL)
    }
    cbind(file = basename(f), calls, stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

calls <- scan_book_calls()
calls$old <- calls$fn %in% old_fns
calls$location <- paste0(calls$file, ":", calls$line)
calls$extra_positional <- calls$n_positional - ifelse(calls$piped, 0L, 1L)

finding_rows <- function() {
  rows <- list()
  add <- function(sel, finding) {
    if (any(sel)) {
      rows[[length(rows) + 1L]] <<- data.frame(
        location = paste(calls$location[sel], collapse = "; "),
        call = paste(unique(paste0("`", calls$fn[sel], "()`")), collapse = ", "),
        finding = finding,
        stringsAsFactors = FALSE
      )
    }
  }
  has <- function(nm) vapply(calls$args, function(a) nm %in% a, logical(1))
  add(
    calls$old,
    paste(
      "Call to an old function (or the old name `joint_individual_certainty()`):",
      "manual rewrite, see the entries above. Chunks with `eval: false` are",
      "marked in the next table."
    )
  )
  cur <- !calls$old
  add(cur & !has("better_is"), "No `better_is`: error `peoplenotp_error_bad_better_is`.")
  add(
    cur & calls$extra_positional > 0L,
    "Passes more than the data positionally: name the arguments."
  )
  add(
    cur & !has("id"),
    paste(
      "No `id =`: the data needs an `id` column, otherwise the error",
      "`peoplenotp_error_missing_column` follows (single cases need `id = NULL`).",
      "Cannot be decided statically; run the chunk."
    )
  )
  add(
    cur & has("id") & !has("value") & calls$fn != "joint_certainty",
    "No `value =`: reads the column `.epred` (default)."
  )
  do.call(rbind, rows)
}
scan_findings <- finding_rows()

positional <- calls[calls$extra_positional > 0L, c("file", "line", "fn", "not_evaluated")]
not_evaluated <- calls[calls$not_evaluated, c("location", "fn")]
n_calls <- table(factor(calls$old, c(FALSE, TRUE), c("current", "old")))
book_hits <- function(pattern) {
  if (is.na(pattern)) {
    return("n/a")
  }
  files <- sort(list.files(book_dir, "\\.qmd$", full.names = TRUE))
  hits <- unlist(lapply(files, function(f) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    idx <- grep(paste0("(*UTF8)", pattern), lines, perl = TRUE)
    if (length(idx) == 0L) {
      return(NULL)
    }
    paste0("`", basename(f), "`: ", paste(idx, collapse = ", "))
  }))
  if (length(hits) == 0L) "none" else paste(hits, collapse = "<br>")
}

md_escape <- function(x) gsub("|", "\\|", x, fixed = TRUE)

# Number of matching lines per chapter for every entry with a pattern
hit_counts <- function() {
  files <- sort(list.files(book_dir, "\\.qmd$", full.names = TRUE))
  lines <- lapply(files, readLines, warn = FALSE, encoding = "UTF-8")
  names(lines) <- basename(files)
  out <- lapply(entries, function(e) {
    if (is.na(e$pattern)) {
      return(NULL)
    }
    data.frame(
      chapter = names(lines),
      fix = e$fix,
      hits = vapply(lines, function(l) length(grep(paste0("(*UTF8)", e$pattern), l, perl = TRUE)), integer(1)),
      row.names = NULL
    )
  })
  do.call(rbind, out)
}

render_map <- function(path = "plans/rename-map.md") {
  out <- c(
    "# peoplenotp rename map",
    "",
    paste0(
      "Generated by `plans/rename-map.R` on ", format(Sys.Date()),
      " from the chapter files in `", book_dir, "`."
    ),
    "Line numbers shift after every edit of a chapter; searching by pattern is the rule, so rerun the script before each book pass.",
    "",
    "Patterns are Perl-compatible regular expressions (use with",
    "`grep -P` or R `grepl(perl = TRUE)`). Line numbers refer to the",
    "chapter files at the time of generation.",
    "",
    "All changes are breaking unless marked otherwise. The list is closed: it",
    "contains every renamed or removed function, argument, column, class, error",
    "class, printed title and label of Phases 1 to 5. The column Fix says how to",
    "treat an entry in the book: `safe` = a plain search and replace is enough,",
    "`manual` = needs a rewrite or a decision (all of them are gathered under",
    "\"Manual rewrites\" below), `none` = nothing to do in the book (internal,",
    "behavior or layout). Entries without a text pattern are marked `n/a`.",
    ""
  )
  sections <- unique(vapply(entries, `[[`, character(1), "section"))
  for (sec in sections) {
    sec_entries <- Filter(function(e) e$section == sec, entries)
    out <- c(
      out,
      paste0("## ", sec),
      "",
      "| Old | New | Search pattern | Fix | Book hits (file: lines) | Note |",
      "|---|---|---|---|---|---|"
    )
    for (e in sec_entries) {
      pat <- if (is.na(e$pattern)) "n/a" else paste0("`", md_escape(e$pattern), "`")
      out <- c(
        out,
        paste(
          "|", md_escape(e$old),
          "|", md_escape(e$new),
          "|", pat,
          "|", e$fix,
          "|", book_hits(e$pattern),
          "|", md_escape(e$note), "|"
        )
      )
    }
    out <- c(out, "")
  }
  manual <- Filter(function(e) e$fix == "manual", entries)
  out <- c(
    out,
    "## Manual rewrites",
    "",
    "All entries marked `manual` above, in one list.",
    "",
    "| Old | New | Search pattern | Book hits (file: lines) | Note |",
    "|---|---|---|---|---|",
    vapply(manual, function(e) {
      pat <- if (is.na(e$pattern)) "n/a" else paste0("`", md_escape(e$pattern), "`")
      paste("|", md_escape(e$old), "|", md_escape(e$new), "|", pat, "|", book_hits(e$pattern), "|", md_escape(e$note), "|")
    }, character(1)),
    ""
  )
  counts <- hit_counts()
  per_chapter <- as.data.frame.matrix(stats::xtabs(hits ~ chapter + fix, data = counts))
  for (col in c("safe", "manual", "none")) {
    if (!col %in% names(per_chapter)) per_chapter[[col]] <- 0L
  }
  per_chapter$total <- per_chapter$safe + per_chapter$manual + per_chapter$none
  out <- c(
    out,
    "## Book hit counts per chapter",
    "",
    "Matching lines per chapter, summed over all entries with a pattern, by Fix",
    "class. Several entries can match the same line (for example `Evidence Tier`",
    "and a title), and some patterns are broad (`range =`, `summary(`), so the",
    "numbers are an upper bound of the work, not a count of distinct edits.",
    "",
    "| Chapter | safe | manual | none | total |",
    "|---|---|---|---|---|",
    paste("|", rownames(per_chapter), "|", per_chapter$safe, "|", per_chapter$manual, "|", per_chapter$none, "|", per_chapter$total, "|"),
    paste("| **all chapters** |", sum(per_chapter$safe), "|", sum(per_chapter$manual), "|", sum(per_chapter$none), "|", sum(per_chapter$total), "|"),
    ""
  )
  out <- c(
    out,
    "## Book scan findings (Phase 2b)",
    "",
    "Every chapter's R chunks were run with logging stand-ins for the",
    "certainty functions (old and new names) that inspect the input data",
    "(id, draw column, NA, duplicates per individual and draw, unequal draws).",
    "25 of 26 evaluated call sites were reached. No pooling bugs were found:",
    "no call pooled several individuals, and no call had NA draws, duplicate",
    "rows, or unequal draws. These calls fail or need a change under the new",
    "rules:",
    "",
    "| Location | Call | Finding |",
    "|---|---|---|",
    paste("|", scan_findings$location, "|", md_escape(scan_findings$call), "|", md_escape(scan_findings$finding), "|"),
    "",
    "## Positional calls",
    "",
    "Calls that pass more than the data positionally. All three are calls to",
    "old functions and need a manual rewrite with named arguments anyway.",
    "",
    "| File | Line | Call |",
    "|---|---|---|",
    paste("|", positional$file, "|", positional$line, "|", paste0("`", md_escape(positional$call), "`"), "|"),
    ""
  )
  writeLines(out, path, useBytes = TRUE)
  invisible(path)
}

render_map()
