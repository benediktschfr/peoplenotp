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
