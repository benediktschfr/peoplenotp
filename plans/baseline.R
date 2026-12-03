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
    joint_sym = quote(joint_individual_certainty(
      d, values = c(.epred, y2), mid = list(c(10, 15, 20), c(3, 4, 5)),
      better_is = c("lower", "higher")
    )),
    joint_asym_by = quote(joint_individual_certainty(
      d, values = c(.epred, y2), mid = list(c(-15, 15), c(-3, 4)),
      .by = group, better_is = c("lower", "higher"), include_marginals = TRUE
    )),
    joint_list = quote(joint_individual_certainty(
      d, values = c(.epred, y2),
      mid = list(list(c(-15, 15), 20), 4), better_is = "lower"
    )),
    joint_single = quote(joint_individual_certainty(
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
    matrix_long = function(x) get_matrix_long(x),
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
