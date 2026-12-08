# The facts stated in the dataset help pages hold for the data.

test_that("placebo has the structure that ?placebo states", {
  one_row <- placebo[!duplicated(placebo$id), ]
  expect_identical(nrow(one_row), 43L)
  expect_identical(as.integer(table(one_row$treatment)[c("TAU", "PA")]), c(20L, 23L))
  expect_identical(nrow(placebo), 172L)
  expect_identical(sort(unique(placebo$time)), c(1, 2, 3, 4))
  expect_false(anyNA(placebo$bdi[placebo$time == 1]))
  expect_identical(sum(is.na(placebo$bdi)), 9L)

  seen <- tapply(!is.na(placebo$bdi), placebo$id, sum)
  intake_only <- as.numeric(names(seen)[seen == 1])
  expect_identical(intake_only, c(4, 17, 27))
  expect_identical(
    as.character(placebo$treatment[match(intake_only, placebo$id)]),
    c("PA", "PA", "TAU")
  )
})

test_that("cardiac_rehab activity rises on average and has the stated gaps", {
  expect_identical(nrow(cardiac_rehab), 1080L)
  expect_identical(sum(is.na(cardiac_rehab$active_minutes)), 162L)
  expect_false(anyNA(cardiac_rehab$active_minutes[cardiac_rehab$week <= 4]))
  weekly <- tapply(cardiac_rehab$active_minutes, cardiac_rehab$week, mean, na.rm = TRUE)
  expect_gt(weekly[["12"]], weekly[["1"]])
  with_gap <- tapply(is.na(cardiac_rehab$active_minutes), cardiac_rehab$id, any)
  expect_identical(sum(with_gap), 26L)
})

test_that("return_to_work counts are bounded at 31", {
  expect_identical(max(return_to_work$sick_days), 31)
  expect_identical(nrow(return_to_work), 300L)
})

test_that("athletes: two outcomes, person-level correlation near -0.8", {
  expect_identical(nrow(athletes), 360L)
  change <- function(x) {
    m <- tapply(x, list(athletes$id, athletes$phase), mean)
    m[, "1"] - m[, "0"]
  }
  r <- stats::cor(change(athletes$strength), change(athletes$anxiety))
  expect_gt(r, -0.85)
  expect_lt(r, -0.75)
})

test_that("burnout and espresso sizes match their help pages", {
  expect_identical(nrow(burnout), 261L)
  expect_identical(as.integer(table(burnout$group)[c("Waitlist", "Intervention")]), c(120L, 141L))
  expect_identical(nrow(espresso), 200L)
  expect_identical(length(unique(espresso$id)), 50L)
})

test_that("phq_9 has the structure and sum scores that ?phq_9 states", {
  expect_identical(nrow(phq_9), 300L)
  expect_identical(levels(phq_9$time), c("pre", "post"))
  expect_identical(as.vector(table(phq_9$id)), rep(2L, 150))
  expect_false(anyNA(phq_9))
  items <- paste0("item_", 1:9)
  expect_equal(as.vector(phq_9$phq_9), rowSums(phq_9[, items]), ignore_attr = TRUE)
  # every category 0 to 3 is observed for every item at both occasions
  for (t in c("pre", "post")) {
    x <- phq_9[phq_9$time == t, items]
    expect_true(all(vapply(x, function(v) all(0:3 %in% v), logical(1))), info = t)
  }
  pre <- phq_9$phq_9[phq_9$time == "pre"]
  post <- phq_9$phq_9[phq_9$time == "post"]
  expect_identical(range(pre), c(3, 26))
  expect_identical(range(post), c(0, 25))
  expect_equal(round(mean(pre), 1), 16.1)
  expect_equal(round(mean(post), 1), 10.0)
  expect_identical(sum(post == 0), 11L)
})

test_that("phq_9_truth matches phq_9 and ?phq_9_truth", {
  p <- phq_9_truth$persons
  it <- phq_9_truth$items
  expect_identical(nrow(p), 150L)
  expect_identical(p$id, 1:150)
  expect_equal(p$change_latent, p$theta_post - p$theta_pre)
  expect_identical(sum(p$change_latent > 0), 14L)
  expect_identical(sum(p$change_points < -5), 91L)
  expect_identical(sum(p$change_points > 5), 1L)
  expect_identical(it$item, paste0("item_", 1:9))
  expect_equal(it$d1, -it$a * it$b1)
  expect_equal(it$d3, -it$a * it$b3)
  expect_true(all(it$b1 < it$b2 & it$b2 < it$b3))
  # true change in points is the difference of the true test characteristic curve
  tcc <- function(theta) {
    rowSums(sapply(seq_len(nrow(it)), function(i) {
      rowSums(stats::plogis(it$a[i] * outer(theta, c(it$b1[i], it$b2[i], it$b3[i]), "-")))
    }))
  }
  expect_equal(p$change_points, tcc(p$theta_post) - tcc(p$theta_pre))
  # higher true severity goes with higher observed sum scores
  expect_gt(stats::cor(p$theta_pre, phq_9$phq_9[phq_9$time == "pre"]), 0.8)
})

test_that("every dataset help page says whether the data are simulated", {
  man <- test_path("..", "..", "man")
  skip_if_not(dir.exists(man))
  sim <- c(
    "thesis", "imposter", "shoulder", "phq_9", "phq_9_truth", "burnout", "espresso",
    "misophonia", "man_on_fire", "return_to_work", "athletes", "cardiac_rehab"
  )
  first_line <- function(topic) {
    rd <- tools::parse_Rd(file.path(man, paste0(topic, ".Rd")))
    tags <- vapply(rd, function(x) attr(x, "Rd_tag"), character(1))
    desc <- paste(unlist(rd[tags == "\\description"]), collapse = "")
    trimws(strsplit(desc, "\n")[[1]])[[2]]
  }
  for (topic in sim) {
    expect_match(first_line(topic), "^Simulated", info = topic)
  }
  expect_match(first_line("placebo"), "^Real data", info = "placebo")
})

