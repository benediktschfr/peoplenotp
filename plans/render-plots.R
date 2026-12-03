# Renders every plot type at 6.5 x 4 inches, in the default and in the
# grayscale palette mode, for visual review. Output: plans/plots5/<mode>/*.png
#
# Run from the package root: source("plans/render-plots.R"); render_plots()
#
# The model plots need fitted brms models; the path below is the book folder.
# They are skipped if the file is missing.

render_plots <- function(
  modes = c("default", "grayscale"),
  out_dir = "plans/plots5",
  width = 6.5,
  height = 4,
  model_dir = "../people-not-p-values/03-book/models"
) {
  pkgload::load_all(".", quiet = TRUE)
  b <- new.env()
  sys.source("plans/baseline.R", envir = b)
  d <- b$baseline_data()
  long <- d
  long$group <- rep(
    c(
      "Waiting list control condition (usual care)",
      "Brief psychodynamic intervention",
      "Cognitive behavioural therapy, 12 weeks",
      "Mindfulness-based stress reduction"
    ),
    each = 3 * 300
  )

  ind <- individual_certainty(d, mid = c(10, 15, 20), .by = group, better_is = "lower")
  ind_long <- individual_certainty(long, mid = 15, .by = group, better_is = "lower")
  ind_asym <- individual_certainty(
    d, mid = list(c(-15, 15), c(-20, 10), c(-12.5, 17.5)), better_is = "lower"
  )
  joint <- joint_certainty(
    d, values = c(.epred, y2), mid = list(c(10, 15, 20), c(3, 4, 5)),
    .by = group, better_is = c("lower", "higher")
  )
  joint_long <- joint_certainty(
    long, values = c(.epred, y2), mid = list(15, 4), .by = group,
    better_is = c("lower", "higher")
  )

  model_file <- file.path(model_dir, "misophonia-model.rds")
  miso <- if (file.exists(model_file)) readRDS(model_file) else NULL

  plots <- function() {
    out <- list(
      volcano = plot(ind, mid_select = 15),
      volcano_tiers = plot(ind, mid_select = 15, color_by = "makowski_tier"),
      volcano_summary = plot(ind, mid_select = 15, include_summary = TRUE),
      volcano_long_labels = plot(ind_long, include_summary = TRUE),
      sensitivity_both = plot(ind, type = "sensitivity"),
      sensitivity_improvement = plot(ind, type = "sensitivity", direction = "improvement"),
      sensitivity_deterioration = plot(ind, type = "sensitivity", direction = "deterioration"),
      sensitivity_labelled_mids = plot(ind_asym, type = "sensitivity"),
      scatter = plot(joint, mid_select = "10.0 / 3.0"),
      scatter_tiers = plot(joint, mid_select = "10.0 / 3.0", color_by = "makowski_tier"),
      scatter_long_labels = plot(joint_long),
      joint_sensitivity = plot(joint, type = "sensitivity")
    )
    if (!is.null(miso)) {
      out$ppc <- plot_ppc(miso, ndraws = 100)
      out$trace <- plot_trace(miso)
    }
    out
  }

  six <- long
  six$group <- rep(
    c(
      "Brief psychodynamic therapy", "Cognitive behavioural therapy, 12 weeks",
      "Combined treatment (CBT and medication)", "Exercise programme, supervised",
      "Mindfulness-based stress reduction", "Waiting list control (usual care)"
    ),
    each = 2 * 300
  )
  ind_six <- individual_certainty(six, mid = 15, .by = group, better_is = "lower")
  joint_six <- joint_certainty(
    six, values = c(.epred, y2), mid = list(15, 4), .by = group,
    better_is = c("lower", "higher")
  )
  stress <- function() {
    list(volcano_six_groups = plot(ind_six), scatter_six_groups = plot(joint_six))
  }

  files <- character(0)
  for (mode in modes) {
    old_option <- options(peoplenotp.palette = mode)
    old_theme <- ggplot2::set_theme(theme_peoplenotp())
    dir <- file.path(out_dir, mode)
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    set.seed(5107)
    for (nm in names(p_list <- suppressMessages(plots()))) {
      path <- file.path(dir, paste0(nm, ".png"))
      ragg::agg_png(path, width = width, height = height, units = "in", res = 130)
      print(p_list[[nm]])
      grDevices::dev.off()
      files <- c(files, path)
    }
    if (mode == "default") {
      dir.create(file.path(out_dir, "stress"), showWarnings = FALSE)
      for (nm in names(st <- suppressMessages(stress()))) {
        path <- file.path(out_dir, "stress", paste0(nm, ".png"))
        ragg::agg_png(path, width = width, height = height, units = "in", res = 130)
        print(st[[nm]])
        grDevices::dev.off()
        files <- c(files, path)
      }
    }
    ggplot2::set_theme(old_theme)
    options(old_option)
  }
  invisible(files)
}
