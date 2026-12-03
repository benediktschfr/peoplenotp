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
    note = "See \"Book scan findings\" for the calls that need `id = NULL`."
  ),
  list(
    section = "Behavior changes (Phase 2b)",
    old = "`NA` draws silently dropped (individual, joint); missing draw column ignored; duplicate rows per individual and draw silently pooled; unequal draw counts accepted",
    new = "errors: `peoplenotp_error_missing_values`, `_missing_column`, `_duplicate_draws`, `_unequal_draws` (the policy `cohort_certainty()` already had)",
    pattern = NA_character_,
    note = "Book scan: no NA draws, duplicates, or unequal draws in any reached call. One call loses `.draw` (see findings)."
  ),
  list(
    section = "Behavior changes (Phase 2b)",
    old = "`mid_select` could be a position (e.g. `1` for the first joint or labelled MID)",
    new = "`mid_select` is the MID value (`2`, `c(-10, 5)`, one value per outcome for joint) or the printed label (`\"2.0\"`, `\"[-10.0, 5.0]\"`, `\"4.0 / 2.0\"`)",
    pattern = "\\bmid_select\\s*=",
    note = "Book does not use `mid_select`."
  ),
  list(
    section = "Behavior changes (Phase 2b)",
    old = "error classes `peoplenotp_error_bad_ci_width`, `_bad_include_marginals`, `_bad_keep_outcome`, `_bad_new_levels`, `_bad_facet_ncol`, `_bad_patchwork_ncol`; unclassed errors in `geom_rope()`/`geom_rops()`",
    new = "`_bad_ci`, `_bad_flag` (x3), `_bad_ncol` (x2), `_missing_range`; every error also has the parent class `peoplenotp_error`",
    pattern = "peoplenotp_error_",
    note = ""
  )
))

scan_findings <- data.frame(
  location = c(
    "05-racing-against-time.qmd:329",
    "05-racing-against-time.qmd:488",
    "07-ultimate-individual-focus.qmd:658",
    "06-who-benefits.qmd:461, 468; 07-ultimate-individual-focus.qmd:331, 629, 658; 09-the-and-question.qmd:290",
    "06-who-benefits.qmd:527; 08-beyond-continuous-data.qmd:349; 09-the-and-question.qmd:393; 10-ghosts-in-the-datasets.qmd:420; 13-putting-it-all-together.qmd:633",
    "12-writing-it-up.qmd:442",
    "13-putting-it-all-together.qmd:1093, 1123"
  ),
  call = c(
    "`individual_certainty(value = velocity, ...)` on `teacher_20_rate_of_change`",
    "`individual_certainty(value = therapy_effect, .by = time_weeks, ...)` on `dose_draws`",
    "`mutate(..., .keep = \"used\") |> get_joint_clinical_certainty(first_jump, second_jump, ...)`",
    "old single-case calls (`get_clinical_certainty()`, `get_joint_clinical_certainty()`) without `.by`",
    "old calls with `.by = c(id, ...)`",
    "`individual_certainty(better_is = \"higher\", mid = 15)` on `shoulder_synthetic` draws",
    "old calls in the `eval: false` blueprint chunk"
  ),
  finding = c(
    "Fails: no `id` argument and no `id` column (15,000 rows, one teacher). Add `id = NULL`.",
    "Fails: no `id` argument and no `id` column (165,000 rows = 11 weeks x 15,000 draws of one counterfactual contrast). Add `id = NULL`; no duplicates per (`time_weeks`, `.draw`).",
    "Will fail after the rewrite: `.keep = \"used\"` drops `.draw`. Keep `.draw` and add `id = NULL`.",
    "Rewrite needs `id = NULL`. Each call gets 15,000 rows of one individual; no pooling.",
    "Rewrite as `id = id, .by = <rest>`. No NA, duplicates, or unequal draws under that key.",
    "Not executed in the scan (needs a model refit via `update(..., file = )`). Statically fine: `better_is` given, data has an `id` column with one row per id.",
    "Not executed. Same rewrite rules: 1093 becomes `id = id, .by = treatment`; 1123 becomes `individual_certainty()` + `get_sensitivity_grid()`."
  )
)

positional <- data.frame(
  file = c(
    "06-who-benefits.qmd",
    "06-who-benefits.qmd",
    "07-ultimate-individual-focus.qmd"
  ),
  line = c(461L, 468L, 658L),
  call = c(
    "get_clinical_certainty(participant_9_raw, therapy_effect, better_is = \"higher\", range = c(-5, 5))",
    "get_clinical_certainty(participant_9_refined, therapy_effect, better_is = \"higher\", range = c(-5, 5))",
    "get_joint_clinical_certainty(first_jump, second_jump, ranges = list(c(-20, 20), c(-20, 20)), better_is = ...)"
  )
)

book_hits <- function(pattern) {
  if (is.na(pattern)) {
    return("n/a")
  }
  files <- sort(list.files(book_dir, "\\.qmd$", full.names = TRUE))
  hits <- unlist(lapply(files, function(f) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    idx <- grep(pattern, lines, perl = TRUE)
    if (length(idx) == 0L) {
      return(NULL)
    }
    paste0("`", basename(f), "`: ", paste(idx, collapse = ", "))
  }))
  if (length(hits) == 0L) "none" else paste(hits, collapse = "<br>")
}

md_escape <- function(x) gsub("|", "\\|", x, fixed = TRUE)

render_map <- function(path = "plans/rename-map.md") {
  out <- c(
    "# peoplenotp rename map",
    "",
    paste0(
      "Generated by `plans/rename-map.R` on ", format(Sys.Date()),
      " from the chapter files in `", book_dir, "`."
    ),
    "Patterns are Perl-compatible regular expressions (use with",
    "`grep -P` or R `grepl(perl = TRUE)`). Line numbers refer to the",
    "current chapter files and shift as soon as a chapter is edited, so",
    "rerun the script before each book pass.",
    "",
    "All changes are breaking unless marked otherwise.",
    ""
  )
  sections <- unique(vapply(entries, `[[`, character(1), "section"))
  for (sec in sections) {
    sec_entries <- Filter(function(e) e$section == sec, entries)
    out <- c(
      out,
      paste0("## ", sec),
      "",
      "| Old | New | Search pattern | Book hits (file: lines) | Note |",
      "|---|---|---|---|---|"
    )
    for (e in sec_entries) {
      pat <- if (is.na(e$pattern)) "n/a" else paste0("`", md_escape(e$pattern), "`")
      out <- c(
        out,
        paste(
          "|", md_escape(e$old),
          "|", md_escape(e$new),
          "|", pat,
          "|", book_hits(e$pattern),
          "|", md_escape(e$note), "|"
        )
      )
    }
    out <- c(out, "")
  }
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
