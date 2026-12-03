# Column names used inside data-masking (dplyr) and aesthetic (ggplot2) code.
# Only genuine non-standard evaluation targets belong here; internal tibbles
# are subset with strings instead.
utils::globalVariables(c(
  # rlang pronoun
  ".data",
  # tidybayes draw columns
  ".chain",
  ".draw",
  ".epred",
  ".iteration",
  ".prediction",
  ".value",
  # $individual_summary columns
  "ci_high",
  "ci_low",
  "deterioration_prob",
  "directed_certainty",
  "improvement_prob",
  "joint_deterioration_prob",
  "joint_improvement_prob",
  "joint_pd",
  "joint_rope_prob",
  "makowski_tier",
  "median",
  "mid",
  "pd",
  "rope_high",
  "rope_low",
  "rope_prob",
  "signed_certainty",
  # evidence matrix and print helpers
  "cell",
  "mid_col",
  "n",
  "n_group",
  # sensitivity grid and heatmap
  "n_det",
  "n_imp",
  "n_total",
  "prop_certain",
  "prop_det",
  "prop_imp",
  "threshold",
  "tile_height",
  "y_tile"
))
