# SVG snapshots: one per plot type, default direction. The text-spec snapshots
# in test-plots.R remain the main safeguard; these catch layout regressions.
# Skipped on CRAN and CI because SVG output depends on the platform's svglite
# and graphics stack. The empty font family makes the text independent of
# installed fonts.

svg_plot <- function(name) {
  plot_cases("default")[[name]] +
    ggplot2::theme(text = ggplot2::element_text(family = ""))
}

test_that("SVG snapshots of each plot type", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("vdiffr")

  vdiffr::expect_doppelganger("volcano", svg_plot("volcano"))
  vdiffr::expect_doppelganger("sensitivity both", svg_plot("sensitivity_both"))
  vdiffr::expect_doppelganger("joint scatter", svg_plot("scatter"))
  vdiffr::expect_doppelganger(
    "joint sensitivity both",
    svg_plot("joint_sensitivity_both")
  )
})
