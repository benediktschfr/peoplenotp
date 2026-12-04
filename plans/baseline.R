# Baseline outputs for the cleanup phases (build-ignored).
#
# Run from the package root:
#   source("plans/baseline.R")
#   save_baseline("phase1")          # writes plans/baseline/phase1.rds
#   compare_baseline("phase1")       # compares the current code to it
#
# Later phases rename functions, columns and classes. `compare_baseline()`
# takes a `rename` function that is applied to the stored baseline before
# comparing, so intended renames can be mapped explicitly.

baseline_data <- function() {
  set.seed(6203)
  n_id <- 12
  n_draw <- 300
  tibble::tibble(
    id = rep(sprintf("P%02d", seq_len(n_id)), each = n_draw),
    group = rep(
      rep(c("Waitlist", "Intervention"), each = n_id / 2),
      each = n_draw
    ),
    .draw = rep(seq_len(n_draw), n_id),
    .epred = stats::rnorm(
      n_id * n_draw,
      mean = rep(seq(-25, 20, length.out = n_id), each = n_draw),
      sd = 6
    ) +
      rep(stats::rnorm(n_draw, sd = 2), n_id),
    y2 = stats::rnorm(
      n_id * n_draw,
      mean = rep(seq(10, -8, length.out = n_id), each = n_draw),
      sd = 3
    )
  )
}

baseline_calls <- function() {
  list(
    ind_sym = quote(individual_certainty(
      d, mid = c(10, 15, 20), better_is = "lower"
    )),
    ind_sym_by = quote(individual_certainty(
      d, mid = c(10, 15, 20), .by = group, better_is = "higher"
    )),
    ind_asym = quote(individual_certainty(
      d, mid = c(-15, 10), better_is = "lower"
    )),
    ind_list = quote(individual_certainty(
      d, mid = list(c(-15, 15), c(-20, 10), 12.5), .by = group,
      better_is = "lower"
    )),
    ind_single = quote(individual_certainty(
      d1, id = NULL, mid = c(10, 15), better_is = "lower"
    )),
    joint_sym = quote(joint_certainty(
      d, values = c(.epred, y2), mid = list(c(10, 15, 20), c(3, 4, 5)),
      better_is = c("lower", "higher")
    )),
    joint_asym_by = quote(joint_certainty(
      d, values = c(.epred, y2), mid = list(c(-15, 15), c(-3, 4)),
      .by = group, better_is = c("lower", "higher"), include_marginals = TRUE
    )),
    joint_list = quote(joint_certainty(
      d, values = c(.epred, y2),
      mid = list(list(c(-15, 15), 20), 4), better_is = "lower"
    )),
    joint_single = quote(joint_certainty(
      d1, id = NULL, values = c(.epred, y2), mid = c(10, 3),
      better_is = c("lower", "higher")
    )),
    cohort_sym = quote(cohort_certainty(
      d, mid = c(10, 15, 20), better_is = "lower"
    )),
    cohort_asym_by = quote(cohort_certainty(
      d, mid = c(-15, 10), .by = group, better_is = "higher"
    )),
    cohort_list = quote(cohort_certainty(
      d, mid = list(c(-15, 15), 12.5), better_is = "lower", keep_draws = FALSE
    ))
  )
}

extractor_calls <- function() {
  list(
    individual_summary = function(x) get_individual_summary(x),
    evidence_matrix = function(x) get_evidence_matrix(x),
    sensitivity_grid = function(x) {
      get_sensitivity_grid(x, thresholds = c(0.5, 0.8, 0.95))
    },
    cohort_summary = function(x) get_cohort_summary(x)
  )
}

make_baseline <- function() {
  d <- baseline_data()
  d1 <- d[d$id == "P03", c(".draw", ".epred", "y2")]
  env <- environment()
  calls <- baseline_calls()
  lapply(calls, function(cl) {
    obj <- eval(cl, envir = env)
    is_cohort <- inherits(obj, "pnp_cohort_certainty")
    ex <- extractor_calls()
    ex <- if (is_cohort) ex["cohort_summary"] else ex[names(ex) != "cohort_summary"]
    old_width <- options(width = 80)
    on.exit(options(old_width))
    list(
      object = unclass(obj),
      class = class(obj),
      extractors = lapply(ex, function(f) f(obj)),
      print = utils::capture.output(print(obj))
    )
  })
}

save_baseline <- function(label) {
  pkgload::load_all(".", quiet = TRUE)
  dir.create("plans/baseline", showWarnings = FALSE, recursive = TRUE)
  path <- file.path("plans/baseline", paste0(label, ".rds"))
  saveRDS(make_baseline(), path)
  invisible(path)
}

compare_baseline <- function(label, rename = identity, parts = NULL) {
  pkgload::load_all(".", quiet = TRUE)
  old <- rename(readRDS(file.path("plans/baseline", paste0(label, ".rds"))))
  new <- make_baseline()
  stopifnot(identical(names(old), names(new)))
  parts <- parts %||% c("object", "class", "extractors", "print")
  out <- lapply(names(new), function(nm) {
    vapply(parts, function(p) {
      res <- all.equal(old[[nm]][[p]], new[[nm]][[p]])
      if (isTRUE(res)) "identical" else paste(utils::head(res, 2), collapse = "; ")
    }, character(1))
  })
  as.data.frame(do.call(rbind, out), row.names = names(new))
}

# Phase 2a: intended renames applied to a Phase 1 baseline -------------------
rename_2a <- function(baseline) {
  prob_names <- function(df) {
    names(df) <- sub(
      "(improvement|rope|deterioration)_pct",
      "\\1_prob",
      names(df)
    )
    df
  }
  drop_pct <- function(df) df[setdiff(names(df), "pct")]
  lapply(baseline, function(case) {
    obj <- case$object
    is_cohort <- "pnp_cohort_certainty" %in% case$class
    if (!is_cohort) {
      evidence <- drop_pct(obj$meta$matrix_long)
      obj$meta$matrix_long <- NULL
      obj <- list(
        individual_summary = prob_names(obj$individual_summary),
        evidence_matrix = evidence,
        meta = obj$meta
      )
      case$extractors$individual_summary <- prob_names(
        case$extractors$individual_summary
      )
      ex <- case$extractors
      case$extractors <- list(
        individual_summary = ex$individual_summary,
        evidence_matrix = drop_pct(ex$matrix_long),
        sensitivity_grid = ex$sensitivity_grid
      )
    }
    case$object <- obj
    case$class <- c(
      sub("pnp_joint_individual_certainty", "pnp_joint_certainty", case$class),
      "pnp_certainty"
    )
    case
  })
}

# Edge cases: inputs whose handling changes on purpose in Phase 2b ------------
edge_cases <- function() {
  set.seed(4127)
  base <- tibble::tibble(
    id = rep(c("P1", "P2", "P3"), each = 50),
    .draw = rep(1:50, 3),
    .epred = stats::rnorm(150, rep(c(-5, 0, 5), each = 50)),
    y2 = stats::rnorm(150)
  )
  with_na <- base
  with_na$.epred[c(3, 77)] <- NA
  patient <- dplyr::rename(base, patient = id)
  two_times <- dplyr::bind_rows(base, base)
  no_draw <- dplyr::select(base, -.draw)
  unequal <- base[-(1:5), ]
  asym <- individual_certainty(
    base, mid = list(c(-2, 2), c(-3, 1)), better_is = "lower"
  )
  joint <- joint_certainty(
    base, values = c(.epred, y2), mid = list(c(1, 2), c(1, 2)),
    better_is = "lower"
  )
  list(
    ind_no_better_is = quote(individual_certainty(base, mid = 2)),
    joint_no_better_is = quote(joint_certainty(base, values = c(.epred, y2), mid = 2)),
    cohort_no_better_is = quote(cohort_certainty(base, mid = 2)),
    ind_no_id_col = quote(individual_certainty(patient, mid = 2, better_is = "lower")),
    joint_no_id_col = quote(joint_certainty(patient, values = c(.epred, y2), mid = 2, better_is = "lower")),
    ind_na = quote(individual_certainty(with_na, mid = 2, better_is = "lower")),
    joint_na = quote(joint_certainty(with_na, values = c(.epred, y2), mid = 2, better_is = "lower")),
    cohort_na = quote(cohort_certainty(with_na, mid = 2, better_is = "lower")),
    ind_duplicates = quote(individual_certainty(two_times, mid = 2, better_is = "lower")),
    joint_duplicates = quote(joint_certainty(two_times, values = c(.epred, y2), mid = 2, better_is = "lower")),
    ind_no_draw = quote(individual_certainty(no_draw, mid = 2, better_is = "lower")),
    joint_no_draw = quote(joint_certainty(no_draw, values = c(.epred, y2), mid = 2, better_is = "lower")),
    ind_unequal = quote(individual_certainty(unequal, mid = 2, better_is = "lower")),
    ind_mid_select_index = quote(utils::capture.output(print(asym, mid_select = 2))),
    joint_mid_select_index = quote(plot(joint, mid_select = 1)),
    geom_rops_no_better_is = quote(geom_rops(x_range = c(-1, 1))),
    geom_rope_no_range = quote(geom_rope()),
    ind_bad_data = quote(individual_certainty("x", mid = 2, better_is = "lower")),
    ind_bad_ci = quote(individual_certainty(base, mid = 2, better_is = "lower", ci = 2)),
    joint_bad_flag = quote(joint_certainty(base, values = c(.epred, y2), mid = 2, better_is = "lower", include_marginals = NA))
  ) |>
    lapply(function(e) list(expr = e, env = environment()))
}

run_edges <- function() {
  lapply(edge_cases(), function(case) {
    tryCatch(
      {
        res <- eval(case$expr, envir = case$env)
        list(status = "ran", class = class(res)[[1]])
      },
      error = function(e) list(status = "error", class = setdiff(class(e), c("rlang_error", "error", "condition")))
    )
  })
}

save_edges <- function(label) {
  pkgload::load_all(".", quiet = TRUE)
  path <- file.path("plans/baseline", paste0(label, "-edges.rds"))
  saveRDS(run_edges(), path)
  invisible(path)
}

compare_edges <- function(label) {
  pkgload::load_all(".", quiet = TRUE)
  old <- readRDS(file.path("plans/baseline", paste0(label, "-edges.rds")))
  new <- run_edges()
  fmt <- function(x) paste0(x$status, ": ", paste(x$class, collapse = ", "))
  data.frame(
    before = vapply(old, fmt, character(1)),
    after = vapply(new[names(old)], fmt, character(1)),
    changed = !mapply(identical, old, new[names(old)])
  )
}

# Phase 3 additions: plots and full error messages ----------------------------
capture_plot <- function(p) {
  b <- ggplot2::ggplot_build(p)
  list(
    data = p$data,
    layers = b$data,
    labels = ggplot2::get_labs(p),
    facet = class(p$facet)[[1]],
    ranges = lapply(b$layout$panel_params, function(pp) {
      list(x = pp$x.range, y = pp$y.range)
    }),
    scales = vapply(
      b$plot$scales$scales,
      function(s) paste(class(s)[[1]], paste(s$aesthetics, collapse = ",")),
      character(1)
    )
  )
}

plot_calls <- function(case_class) {
  if ("pnp_individual_certainty" %in% case_class) {
    list(
      volcano = function(x) plot(x),
      volcano_tier = function(x) plot(x, color_by = "makowski_tier"),
      volcano_summary = function(x) plot(x, include_summary = TRUE),
      sensitivity = function(x) plot(x, type = "sensitivity", thresholds = c(0.5, 0.8, 0.95)),
      sensitivity_imp = function(x) {
        plot(x, type = "sensitivity", thresholds = c(0.5, 0.8, 0.95), direction = "improvement")
      }
    )
  } else if ("pnp_joint_certainty" %in% case_class) {
    list(
      scatter = function(x) plot(x),
      scatter_tier = function(x) plot(x, color_by = "makowski_tier", show_interval = FALSE),
      sensitivity = function(x) plot(x, type = "sensitivity", thresholds = c(0.5, 0.8, 0.95)),
      sensitivity_det = function(x) {
        plot(x, type = "sensitivity", thresholds = c(0.5, 0.8, 0.95), direction = "deterioration")
      }
    )
  } else {
    list()
  }
}

make_full_baseline <- function() {
  d <- baseline_data()
  d1 <- d[d$id == "P03", c(".draw", ".epred", "y2")]
  env <- environment()
  lapply(baseline_calls(), function(cl) {
    obj <- eval(cl, envir = env)
    old_width <- options(width = 80)
    on.exit(options(old_width))
    ex <- extractor_calls()
    is_cohort <- inherits(obj, "pnp_cohort_certainty")
    ex <- if (is_cohort) ex["cohort_summary"] else ex[names(ex) != "cohort_summary"]
    list(
      object = unclass(obj),
      class = class(obj),
      extractors = lapply(ex, function(f) f(obj)),
      print = utils::capture.output(print(obj)),
      plots = lapply(plot_calls(class(obj)), function(f) capture_plot(f(obj)))
    )
  })
}

run_edges_full <- function() {
  old <- options(cli.num_colors = 1L, width = 80)
  on.exit(options(old))
  lapply(edge_cases(), function(case) {
    tryCatch(
      {
        res <- eval(case$expr, envir = case$env)
        list(status = "ran", class = class(res)[[1]], message = NA_character_, call = NA_character_)
      },
      error = function(e) {
        list(
          status = "error",
          class = setdiff(class(e), c("rlang_error", "error", "condition")),
          message = cli::ansi_strip(conditionMessage(e)),
          call = paste(deparse(conditionCall(e)), collapse = " ")
        )
      }
    )
  })
}

save_full <- function(label) {
  pkgload::load_all(".", quiet = TRUE)
  dir.create("plans/baseline", showWarnings = FALSE, recursive = TRUE)
  saveRDS(
    list(cases = make_full_baseline(), edges = run_edges_full()),
    file.path("plans/baseline", paste0(label, "-full.rds"))
  )
}

# rename: function applied to the stored cases before comparing
compare_full <- function(label, rename = identity) {
  pkgload::load_all(".", quiet = TRUE)
  ref <- readRDS(file.path("plans/baseline", paste0(label, "-full.rds")))
  old <- rename(ref$cases)
  new <- make_full_baseline()
  parts <- c("object", "class", "extractors", "print", "plots")
  cases <- do.call(rbind, lapply(names(new), function(nm) {
    vapply(parts, function(p) {
      res <- all.equal(old[[nm]][[p]], new[[nm]][[p]])
      if (isTRUE(res)) "identical" else paste(utils::head(res, 2), collapse = "; ")
    }, character(1))
  }))
  rownames(cases) <- names(new)
  new_edges <- run_edges_full()
  edges <- do.call(rbind, lapply(names(ref$edges), function(nm) {
    o <- ref$edges[[nm]]
    n <- new_edges[[nm]]
    data.frame(
      case = nm,
      status_class = identical(o[c("status", "class")], n[c("status", "class")]),
      message = identical(o$message, n$message),
      call = identical(o$call, n$call),
      new_call = n$call
    )
  }))
  list(cases = as.data.frame(cases), edges = edges)
}

# Validation errors whose checks move into helpers in Phase 3
edge_cases_validation <- function() {
  set.seed(4127)
  base <- tibble::tibble(
    id = rep(c("P1", "P2", "P3"), each = 50),
    .draw = rep(1:50, 3),
    .epred = stats::rnorm(150, rep(c(-5, 0, 5), each = 50)),
    y2 = stats::rnorm(150)
  )
  ind <- individual_certainty(base, mid = c(1, 2), better_is = "lower")
  joint <- joint_certainty(base, values = c(.epred, y2), mid = list(c(1, 2), c(1, 2)), better_is = "lower")
  lm_fit <- stats::lm(mpg ~ wt, data = datasets::mtcars)
  calls <- list(
    ind_mid_bad = quote(individual_certainty(base, mid = -1, better_is = "lower")),
    ind_better_is_bad = quote(individual_certainty(base, mid = 2, better_is = "up")),
    ind_value_missing = quote(individual_certainty(base, mid = 2, better_is = "lower", value = nope)),
    ind_by_missing = quote(individual_certainty(base, mid = 2, better_is = "lower", .by = nope)),
    ind_value_type = quote(individual_certainty(dplyr::mutate(base, .epred = as.character(.epred)), mid = 2, better_is = "lower")),
    joint_mid_bad = quote(joint_certainty(base, values = c(.epred, y2), mid = c(1, 2, 3), better_is = "lower")),
    joint_mid_steps = quote(joint_certainty(base, values = c(.epred, y2), mid = list(c(1, 2), c(1, 2, 3)), better_is = "lower")),
    joint_better_is_bad = quote(joint_certainty(base, values = c(.epred, y2), mid = 2, better_is = c("lower", "up"))),
    joint_values_one = quote(joint_certainty(base, values = .epred, mid = 2, better_is = "lower")),
    joint_ci_bad = quote(joint_certainty(base, values = c(.epred, y2), mid = 2, better_is = "lower", ci = 0)),
    cohort_ci_bad = quote(cohort_certainty(base, mid = 2, better_is = "lower", ci = 1)),
    cohort_keep_draws_bad = quote(cohort_certainty(base, mid = 2, better_is = "lower", keep_draws = NA)),
    cohort_single = quote(cohort_certainty(base[base$id == "P1", ], mid = 2, better_is = "lower")),
    cohort_no_id = quote(cohort_certainty(base, mid = 2, better_is = "lower", id = NULL)),
    print_format_bad = quote(utils::capture.output(print(ind, format = "x"))),
    print_joint_format_bad = quote(utils::capture.output(print(joint, format = "x"))),
    print_mid_select_bad = quote(utils::capture.output(print(ind, mid_select = 9))),
    plot_type_bad = quote(plot(ind, type = "x")),
    plot_alpha_bad = quote(plot(ind, alpha = 2)),
    plot_interval_alpha_bad = quote(plot(ind, interval_alpha = -1)),
    plot_show_interval_bad = quote(plot(ind, show_interval = NA)),
    plot_symmetric_bad = quote(plot(ind, symmetric = "yes")),
    plot_color_by_bad = quote(plot(ind, color_by = "nope")),
    plot_palette_bad = quote(plot(ind, palette = "nope")),
    plot_summary_flag_bad = quote(plot(ind, include_summary = NA)),
    plot_direction_bad = quote(plot(ind, type = "sensitivity", direction = "x")),
    plot_thresholds_bad = quote(plot(ind, type = "sensitivity", thresholds = c(0, 0.5))),
    plot_mid_select_bad = quote(plot(ind, mid_select = 9)),
    joint_plot_type_bad = quote(plot(joint, type = "x")),
    joint_plot_alpha_bad = quote(plot(joint, alpha = -1)),
    joint_plot_interval_alpha_bad = quote(plot(joint, interval_alpha = 3)),
    joint_plot_show_rops_bad = quote(plot(joint, show_rops = NA)),
    joint_plot_show_interval_bad = quote(plot(joint, show_interval = NA)),
    joint_plot_color_by_bad = quote(plot(joint, color_by = "nope")),
    joint_plot_outcomes_bad = quote(plot(joint, outcomes_select = c("y2", "y2"))),
    joint_plot_direction_bad = quote(plot(joint, type = "sensitivity", direction = "x")),
    joint_plot_thresholds_bad = quote(plot(joint, type = "sensitivity", thresholds = 2)),
    joint_plot_palette_bad = quote(plot(joint, type = "sensitivity", palette = "nope")),
    grid_thresholds_bad = quote(get_sensitivity_grid(ind, thresholds = 0)),
    grid_bad_object = quote(get_sensitivity_grid(42)),
    cohort_summary_bad_object = quote(get_cohort_summary(ind)),
    summary_geom_probs_bad = quote(geom_rope_summary(probs = c(0.9, 0.1))),
    summary_geom_size_bad = quote(geom_rope_summary(width = -1)),
    summary_geom_alpha_bad = quote(geom_rope_summary(alpha = 2)),
    summary_geom_flag_bad = quote(geom_rope_summary(filled = NA)),
    ppc_bad_model = quote(plot_ppc("x")),
    ppc_ndraws_bad = quote(plot_ppc(lm_fit, ndraws = 0)),
    ppc_alpha_bad = quote(plot_ppc(lm_fit, alpha = 2)),
    ppc_color_bad = quote(plot_ppc(lm_fit, accent_color = "")),
    ppc_linewidth_bad = quote(plot_ppc(lm_fit, linewidth = 0)),
    ppc_keep_outcome_bad = quote(plot_ppc(lm_fit, keep_outcome = NA)),
    ppc_new_levels_bad = quote(plot_ppc(lm_fit, new_levels = NA)),
    trace_flag_bad = quote(plot_trace(lm_fit, sigma = NA)),
    trace_regex_bad = quote(plot_trace(lm_fit, regex = "")),
    trace_alpha_bad = quote(plot_trace(lm_fit, alpha = 2)),
    trace_linewidth_bad = quote(plot_trace(lm_fit, linewidth = -1)),
    trace_scales_bad = quote(plot_trace(lm_fit, scales = "x")),
    trace_ncol_bad = quote(plot_trace(lm_fit, facet_ncol = 0)),
    trace_patch_ncol_bad = quote(plot_trace(lm_fit, patchwork_ncol = 1.5)),
    trace_no_groups = quote(plot_trace(lm_fit, fixed = FALSE, sd = FALSE, sigma = FALSE, ar = FALSE))
  )
  env <- environment()
  lapply(calls, function(e) list(expr = e, env = env))
}

edge_cases <- local({
  edge_cases_core <- edge_cases
  function() c(edge_cases_core(), edge_cases_validation())
})

# Phase 3: intended $meta changes applied to a Phase 2b reference -------------
rename_3 <- function(cases) {
  shared <- c(
    "mid", "mid_bounds", "mid_grid", "rope_low_grid", "rope_high_grid",
    "better_is", "ci", "id_col", "value_cols", "draw_col", "group_cols",
    "n_individuals"
  )
  lapply(cases, function(case) {
    meta <- case$object$meta
    names(meta)[names(meta) == "value_col"] <- "value_cols"
    if ("pnp_cohort_certainty" %in% case$class) {
      s <- case$object$cohort_summary
      first_mid <- s[s$mid == s$mid[[1]], , drop = FALSE]
      meta$n_individuals <- sum(first_mid$n_individuals)
    }
    order <- c(intersect(shared, names(meta)), setdiff(names(meta), shared))
    case$object$meta <- meta[order]
    case
  })
}

# Phase 4 additions ------------------------------------------------------------
# Name of the function a user would call in an edge-case expression
expected_call_name <- function(expr) {
  while (is.call(expr)) {
    nm <- rlang::call_name(expr)
    if (identical(nm, "capture.output")) {
      expr <- expr[[2]]
      next
    }
    return(nm)
  }
  NA_character_
}

# Compare edge cases with a Phase 3 style reference: classes after the
# intended rename, identical message, header naming the user-called function.
compare_edges_mapped <- function(label, class_map = c(
  peoplenotp_error_bad_outcome = "peoplenotp_error_bad_direction"
)) {
  pkgload::load_all(".", quiet = TRUE)
  ref <- readRDS(file.path("plans/baseline", paste0(label, "-full.rds")))$edges
  new <- run_edges_full()
  cases <- edge_cases()
  do.call(rbind, lapply(names(ref), function(nm) {
    o <- ref[[nm]]
    n <- new[[nm]]
    old_class <- ifelse(o$class %in% names(class_map), class_map[o$class], o$class)
    new_call_name <- if (is.na(n$call)) NA_character_ else rlang::call_name(str2lang(n$call))
    data.frame(
      case = nm,
      status_class = identical(o$status, n$status) && identical(unname(old_class), n$class),
      message = identical(o$message, n$message),
      header_ok = identical(n$status, "ran") || identical(new_call_name, expected_call_name(cases[[nm]]$expr)),
      old_call = substr(o$call, 1, 60),
      new_call = substr(n$call, 1, 60)
    )
  }))
}

# Phase 4: intended changes to the data structures, applied to a Phase 3
# reference. `.by` groups of cohort results now follow first appearance in the
# data instead of sorted order; rows are re-ordered within each MID step.
rename_4 <- function(cases) {
  lv <- unique(baseline_data()$group)
  reorder <- function(df) {
    if (is.null(df) || !"group" %in% names(df)) {
      return(df)
    }
    mid_rank <- match(df$mid, unique(df$mid))
    df[order(mid_rank, match(df$group, lv)), , drop = FALSE]
  }
  lapply(cases, function(case) {
    if ("pnp_cohort_certainty" %in% case$class) {
      case$object["cohort_summary"] <- list(reorder(case$object$cohort_summary))
      # `draws` is NULL when keep_draws = FALSE; keep the element
      case$object["draws"] <- list(reorder(case$object$draws))
      case$extractors["cohort_summary"] <- list(reorder(case$extractors$cohort_summary))
    }
    case
  })
}

# Phase 4: the print layout is rewritten, so prints cannot be compared line by
# line. Instead, every number of the old print must still be in the new one.
# Matrices and cohort prints: as a multiset. Single cases: as a set, because
# the old print repeated the MID-independent median on every MID row.
print_tokens <- function(lines) {
  txt <- paste(lines, collapse = " ")
  regmatches(txt, gregexpr("-?[0-9]+(\\.[0-9]+)?%?", txt))[[1]]
}

compare_print_content <- function(label) {
  pkgload::load_all(".", quiet = TRUE)
  old <- readRDS(file.path("plans/baseline", paste0(label, "-full.rds")))$cases
  new <- make_full_baseline()
  do.call(rbind, lapply(names(new), function(nm) {
    o <- print_tokens(old[[nm]]$print)
    n <- print_tokens(new[[nm]]$print)
    single <- identical(old[[nm]]$object$meta$n_individuals, 1L)
    missing <- if (single) {
      setdiff(unique(o), unique(n))
    } else {
      to <- table(o)
      tn <- table(n)
      names(to)[to > ifelse(names(to) %in% names(tn), tn[names(to)], 0L)]
    }
    data.frame(
      case = nm,
      rule = if (single) "set" else "multiset",
      old_lines = length(old[[nm]]$print),
      new_lines = length(new[[nm]]$print),
      max_width_new = max(nchar(new[[nm]]$print)),
      missing_tokens = paste(missing, collapse = " ")
    )
  }))
}

# Phase 5: itemized differences between the current plots and a reference.
# One row per difference: case, plot, component, old value, new value.
diff_plots <- function(label, ref_cases = NULL) {
  pkgload::load_all(".", quiet = TRUE)
  ref <- ref_cases %||% readRDS(file.path("plans/baseline", paste0(label, "-full.rds")))$cases
  new <- make_full_baseline()
  short <- function(x) substr(paste(format(x), collapse = " "), 1, 60)
  rows <- list()
  add <- function(case, plot, component, old, new) {
    rows[[length(rows) + 1L]] <<- data.frame(
      case = case, plot = plot, component = component,
      old = short(old), new = short(new), stringsAsFactors = FALSE
    )
  }
  for (nm in names(new)) {
    for (pn in names(new[[nm]]$plots)) {
      o <- ref[[nm]]$plots[[pn]]
      n <- new[[nm]]$plots[[pn]]
      for (k in union(names(o$labels), names(n$labels))) {
        if (!identical(o$labels[[k]], n$labels[[k]])) add(nm, pn, paste0("label ", k), o$labels[[k]], n$labels[[k]])
      }
      if (!identical(o$facet, n$facet)) add(nm, pn, "facet", o$facet, n$facet)
      if (!identical(o$scales, n$scales)) add(nm, pn, "scales", o$scales, n$scales)
      if (!isTRUE(all.equal(o$ranges, n$ranges))) add(nm, pn, "panel ranges", "...", "...")
      if (!isTRUE(all.equal(o$data, n$data))) add(nm, pn, "plot data", "...", "...")
      if (length(o$layers) != length(n$layers)) {
        add(nm, pn, "number of layers", length(o$layers), length(n$layers))
        next
      }
      for (i in seq_along(n$layers)) {
        lo <- o$layers[[i]]
        ln <- n$layers[[i]]
        kind <- if ("label" %in% names(ln)) "annotation" else if ("ymin" %in% names(ln) && !"xmin" %in% names(ln)) "tile/rect" else paste0("layer")
        for (col in union(names(lo), names(ln))) {
          if (!(col %in% names(lo))) { add(nm, pn, paste0("layer ", i, " (", kind, ") new column ", col), "-", short(ln[[col]])); next }
          if (!(col %in% names(ln))) { add(nm, pn, paste0("layer ", i, " (", kind, ") dropped column ", col), short(lo[[col]]), "-"); next }
          if (!isTRUE(all.equal(lo[[col]], ln[[col]]))) add(nm, pn, paste0("layer ", i, " (", kind, ") ", col), unique(lo[[col]])[1], unique(ln[[col]])[1])
        }
      }
    }
  }
  if (length(rows) == 0L) {
    return(data.frame(case = character(), plot = character(), component = character(), old = character(), new = character()))
  }
  do.call(rbind, rows)
}

summarise_diffs <- function(d) {
  d$component_group <- sub("layer [0-9]+ ", "layer ", d$component)
  agg <- stats::aggregate(case ~ component_group + old + new, data = d, FUN = length)
  names(agg)[names(agg) == "case"] <- "n_plots"
  agg[order(agg$component_group), ]
}

# Group order change: `.by` results gain `meta$group_levels` (display order of
# the groups). Everything else in the Phase 5 references is unchanged; the plot
# differences (group column becomes a factor, PANEL numbers and per-panel
# summary rows follow the new facet order) are compared with diff_plots().
rename_group_order <- function(cases) {
  lv <- list(group = unique(baseline_data()$group))
  lapply(cases, function(case) {
    m <- case$object$meta
    if ("group_cols" %in% names(m)) {
      gc <- m$group_cols
      new <- list(group_levels = if (length(gc)) lv[gc] else stats::setNames(list(), character(0)))
      case$object$meta <- append(m, new, after = match("n_individuals", names(m)) - 1L)
    }
    case
  })
}
