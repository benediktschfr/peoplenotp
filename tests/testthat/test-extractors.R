test_that("extractor functions return raw tibbles for pnp_individual_certainty objects", {
  df_draws <- tibble::tibble(
    id = rep(paste0("P", 1:4), each = 100),
    group = rep(c("Control", "Treatment"), each = 200),
    .draw = rep(1:100, times = 4),
    net_change = c(
      rep(0, 100),
      rep(5, 100),
      rep(-5, 100),
      c(rep(-5, 90), rep(0, 10))
    )
  )

  res <- individual_certainty(
    data = df_draws,
    id = id,
    value = net_change,
    mid = c(2.0, 3.0),
    .by = group,
    better_is = "lower"
  )

  ind_sum <- get_individual_summary(res)
  expect_s3_class(ind_sum, "tbl_df")
  expect_identical(ind_sum, res$individual_summary)
  expect_identical(nrow(ind_sum), 8L) # 4 individuals * 2 MIDs

  mat_wide <- get_matrix_data(res)
  expect_s3_class(mat_wide, "tbl_df")
  expect_null(attr(mat_wide, "long"))
  expect_named(mat_wide, c("group", "makowski_tier", "MID = 2.0", "MID = 3.0"))

  mat_long <- get_matrix_long(res)
  expect_s3_class(mat_long, "tbl_df")
  expect_identical(mat_long, res$meta$matrix_long)
  expect_named(
    mat_long,
    c("group", "makowski_tier", "mid", "n", "prop", "pct")
  )
  expect_type(mat_long$n, "integer")
  expect_type(mat_long$prop, "double")
  expect_type(mat_long$pct, "double")

  sens_grid <- get_sensitivity_grid(res, thresholds = c(0.80, 0.95))
  expect_s3_class(sens_grid, "tbl_df")
  expect_named(
    sens_grid,
    c(
      "group",
      "mid",
      "threshold",
      "n_total",
      "n_imp",
      "n_det",
      "prop_imp",
      "prop_det"
    )
  )
  expect_identical(nrow(sens_grid), 8L) # 2 groups * 2 MIDs * 2 thresholds

  # Treatment has 2 individuals: P3 (100% imp) and P4 (90% imp)
  trt_80 <- dplyr::filter(
    sens_grid,
    group == "Treatment",
    mid == 2.0,
    threshold == 0.80
  )
  expect_identical(trt_80$n_total, 2L)
  expect_identical(trt_80$n_imp, 2L)
  expect_equal(trt_80$prop_imp, 1.0)

  trt_95 <- dplyr::filter(
    sens_grid,
    group == "Treatment",
    mid == 2.0,
    threshold == 0.95
  )
  expect_identical(trt_95$n_imp, 1L)
  expect_equal(trt_95$prop_imp, 0.5)

  # S3 coercion methods
  expect_identical(tibble::as_tibble(res), ind_sum)
  df_coerced <- as.data.frame(res)
  expect_s3_class(df_coerced, "data.frame")
  expect_false(inherits(df_coerced, "tbl_df"))
  expect_identical(nrow(df_coerced), nrow(ind_sum))
})

test_that("extractor functions return raw tibbles for pnp_joint_individual_certainty objects", {
  df_joint <- tibble::tibble(
    id = rep(c("P1", "P2"), each = 100),
    .draw = rep(1:100, times = 2),
    strength = c(rep(0, 100), rep(6, 100)),
    anxiety = c(rep(0, 100), rep(-4, 100))
  )

  res_joint <- joint_individual_certainty(
    data = df_joint,
    id = id,
    values = c(strength, anxiety),
    mid = list(strength = c(3, 4), anxiety = c(1.5, 2)),
    better_is = c("higher", "lower")
  )

  ind_sum <- get_individual_summary(res_joint)
  expect_s3_class(ind_sum, "tbl_df")
  expect_identical(ind_sum, res_joint$individual_summary)

  mat_wide <- get_matrix_data(res_joint)
  expect_s3_class(mat_wide, "tbl_df")
  expect_null(attr(mat_wide, "long"))
  expect_named(
    mat_wide,
    c("makowski_tier", "MID = 3.0 / 1.5", "MID = 4.0 / 2.0")
  )

  mat_long <- get_matrix_long(res_joint)
  expect_s3_class(mat_long, "tbl_df")
  expect_identical(mat_long, res_joint$meta$matrix_long)
  expect_named(mat_long, c("makowski_tier", "mid", "n", "prop", "pct"))

  sens_grid <- get_sensitivity_grid(res_joint, thresholds = c(0.50, 0.90))
  expect_s3_class(sens_grid, "tbl_df")
  expect_named(
    sens_grid,
    c(
      "mid",
      "threshold",
      "n_total",
      "n_imp",
      "n_det",
      "prop_imp",
      "prop_det"
    )
  )
  expect_identical(nrow(sens_grid), 4L) # 2 MID steps * 2 thresholds
  expect_equal(sens_grid$prop_imp, rep(0.5, 4))

  expect_identical(tibble::as_tibble(res_joint), ind_sum)
  expect_s3_class(as.data.frame(res_joint), "data.frame")
})

test_that("extractor functions validate inputs and throw structured errors", {
  expect_error(
    get_individual_summary(list()),
    class = "peoplenotp_error_bad_object"
  )
  expect_error(
    get_matrix_data(data.frame()),
    class = "peoplenotp_error_bad_object"
  )
  expect_error(
    get_matrix_long("not_an_object"),
    class = "peoplenotp_error_bad_object"
  )
  expect_error(
    get_sensitivity_grid(42),
    class = "peoplenotp_error_bad_object"
  )

  df_draws <- tibble::tibble(
    id = rep("P1", 50),
    .draw = 1:50,
    val = rep(-3, 50)
  )
  res <- individual_certainty(df_draws, id = id, value = val, mid = 2)

  expect_error(
    get_sensitivity_grid(res, thresholds = c(0, 0.5)),
    class = "peoplenotp_error_bad_thresholds"
  )
  expect_error(
    get_sensitivity_grid(res, thresholds = 1.2),
    class = "peoplenotp_error_bad_thresholds"
  )
})
