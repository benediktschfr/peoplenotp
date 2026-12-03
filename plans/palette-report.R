# Color-vision-deficiency report for the DEFAULT palette (report only).
# Nothing here changes a color. Simulation: Machado, Oliveira & Fernandes
# (2009), severity 1.0, applied in linear RGB. Distance: CIE76 Delta E in Lab
# (about 2.3 is a just-noticeable difference, 10 or more is clearly different).
#
# Run from the package root: source("plans/palette-report.R"); cvd_report()

cvd_matrices <- list(
  protan = matrix(c(0.152286, 1.052583, -0.204868, 0.114503, 0.786281, 0.099216, -0.003882, -0.048116, 1.051998), 3, byrow = TRUE),
  deutan = matrix(c(0.367322, 0.860646, -0.227968, 0.280085, 0.672501, 0.047413, -0.011820, 0.042940, 0.968881), 3, byrow = TRUE),
  tritan = matrix(c(1.255528, -0.076749, -0.178779, -0.078411, 0.930809, 0.147602, 0.004733, 0.691367, 0.303900), 3, byrow = TRUE)
)

to_linear <- function(x) ifelse(x <= 0.04045, x / 12.92, ((x + 0.055) / 1.055)^2.4)
to_srgb <- function(x) ifelse(x <= 0.0031308, 12.92 * x, 1.055 * x^(1 / 2.4) - 0.055)

simulate <- function(cols, type) {
  rgb <- t(grDevices::col2rgb(cols)) / 255
  lin <- to_linear(rgb)
  if (type != "normal") {
    lin <- t(cvd_matrices[[type]] %*% t(lin))
  }
  out <- pmin(pmax(to_srgb(pmin(pmax(lin, 0), 1)), 0), 1)
  grDevices::rgb(out[, 1], out[, 2], out[, 3])
}

delta_e <- function(a, b, type) {
  lab <- function(cols) grDevices::convertColor(t(grDevices::col2rgb(simulate(cols, type))) / 255, "sRGB", "Lab")
  sqrt(rowSums((lab(a) - lab(b))^2))
}

cvd_report <- function(palette = "Temps") {
  pkgload::load_all(".", quiet = TRUE)
  types <- c("normal", "protan", "deutan", "tritan")
  ramp7 <- palette_ramp(palette, 7L)
  tiers <- stats::setNames(palette_ramp(palette, 6L), makowski_tier_levels())
  dir <- direction_colors(palette)

  pair_table <- function(use, cols, pairs) {
    do.call(rbind, lapply(seq_len(nrow(pairs)), function(i) {
      a <- cols[[pairs[i, 1]]]
      b <- cols[[pairs[i, 2]]]
      row <- data.frame(
        use = use,
        pair = paste(names(cols)[pairs[i, 1]] %||% pairs[i, 1], "vs", names(cols)[pairs[i, 2]] %||% pairs[i, 2]),
        stringsAsFactors = FALSE
      )
      for (t in types) row[[t]] <- round(delta_e(a, b, t))
      row
    }))
  }

  names(ramp7) <- paste0("step", 1:7)
  adjacent <- cbind(1:6, 2:7)
  ends <- matrix(c(1, 7), nrow = 1)
  tier_adjacent <- cbind(1:5, 2:6)
  tier_all <- t(utils::combn(6, 2))
  out <- rbind(
    pair_table("signed ramp, neighbouring steps", ramp7, adjacent),
    pair_table("signed ramp, deterioration end vs improvement end", ramp7, ends),
    pair_table("tiers, neighbouring tiers", unname(tiers) |> stats::setNames(names(tiers)), tier_adjacent),
    pair_table("direction (summary outlines)", dir, matrix(c(1, 2), nrow = 1))
  )
  all_tier_pairs <- pair_table("tiers, all pairs", stats::setNames(unname(tiers), names(tiers)), tier_all)
  summary <- do.call(rbind, lapply(split(rbind(out, all_tier_pairs), c(out$use, all_tier_pairs$use)), function(d) {
    data.frame(
      use = d$use[[1]],
      min_normal = min(d$normal), min_protan = min(d$protan),
      min_deutan = min(d$deutan), min_tritan = min(d$tritan),
      n_pairs_below_10_in_any_cvd = sum(pmin(d$protan, d$deutan, d$tritan) < 10)
    )
  }))
  list(pairs = out, tier_pairs = all_tier_pairs, summary = summary, simulated_ends = vapply(types, function(t) paste(simulate(ramp7[c(1, 7)], t), collapse = " / "), ""))
}
