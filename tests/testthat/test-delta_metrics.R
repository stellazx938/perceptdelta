pairs_fixture <- function() {
  data.frame(
    matched_start_year = c(1990, 1990, 1990, 2000),
    measured = c(4, 5, 6, 2),
    perceived = c(6, 5, 7, 5)
  )
}

test_that("delta sign and n_categories - 1 normalisation", {
  m <- calculate_alignment_metrics(pairs_fixture(), "respondent_weighted")
  delta <- c(2, 0, 1, 3)
  expect_equal(m$nMAE, mean(abs(delta)) / 6)
  expect_equal(m$nMBE, mean(delta) / 6)
  expect_equal(m$agreement, 0.25)
  expect_equal(m$within1, 0.5)
  expect_equal(m$flip_rate, 0.25)
  expect_equal(m$flip_severity, (3 * 1) / 4 / 6)
  expect_equal(m$n_start_years, 2L)
  rev <- calculate_alignment_metrics(transform(pairs_fixture(), measured = perceived, perceived = measured))
  expect_equal(rev$nMBE, -m$nMBE)
})

test_that("weighting methods balance start years", {
  d <- pairs_fixture()
  eq <- calculate_alignment_metrics(d, "equal_start_year")
  expect_equal(eq$nMAE, mean(c(mean(c(2, 0, 1)), 3)) / 6)
  inv <- calculate_alignment_metrics(d, "inverse_frequency")
  expect_equal(inv[, c("nMAE", "nMBE", "agreement")], eq[, c("nMAE", "nMBE", "agreement")])
  win <- add_start_window_group(d, window_width = 20, anchor_year = 1990)
  ew <- calculate_alignment_metrics(win, "equal_start_window", start_col = "matched_start_group")
  expect_equal(ew$n_start_years, 1L)
  expect_equal(ew$nMAE, calculate_alignment_metrics(d, "respondent_weighted")$nMAE)
  expect_snapshot(error = TRUE, calculate_alignment_metrics(d, "population_weighted"))
})

test_that("empty input gives NA metrics and empty confusion", {
  empty <- pairs_fixture()[0, ]
  for (wm in c("respondent_weighted", "equal_start_year", "inverse_frequency")) {
    expect_equal(calculate_alignment_metrics(empty, wm)$n, 0L)
    expect_equal(nrow(calculate_alignment_confusion(empty, wm)), 0)
  }
})

test_that("confusion proportions sum to one and match metrics", {
  for (wm in c("respondent_weighted", "equal_start_year", "inverse_frequency")) {
    conf <- calculate_alignment_confusion(pairs_fixture(), wm)
    expect_equal(nrow(conf), 49)
    expect_equal(sum(conf$weighted_prop), 1)
    diag <- sum(conf$weighted_prop[conf$measured == conf$perceived])
    expect_equal(diag, calculate_alignment_metrics(pairs_fixture(), wm)$agreement)
  }
})

test_that("directional metrics", {
  d <- data.frame(matched_start_year = 1990, measured = c(2, 4, 6, 6), perceived = c(6, 4, 7, 3))
  dm <- calculate_directional_alignment(d)$metrics
  expect_equal(dm$direction_agreement, 0.5)
  expect_equal(dm$direction_flip_rate, 0.5)
  expect_equal(dm$neutral_disagreement_rate, 0)
  expect_equal(dm$direction_bias, (2 + 0 + 0 - 2) / 4)
  expect_snapshot(error = TRUE, calculate_directional_alignment())
})

test_that("weighted empirical probabilities", {
  d <- data.frame(matched_start_year = c(1990, 1990, 2000), perceived = c(5, 6, 7))
  expect_equal(get_weighted_category_probs(d), c(0, 0, 0, 0, 1, 1, 1) / 3)
  expect_equal(get_weighted_category_probs(d, weighted_method = "equal_start_year"), c(0, 0, 0, 0, 0.25, 0.25, 0.5))
  expect_equal(get_weighted_category_probs(d[0, ]), rep(NA_real_, 7))
  expect_length(get_weighted_category_probs(d, n_categories = 9), 9)
})

test_that("neutral categories define flips and directions", {
  d <- data.frame(matched_start_year = 1990, measured = c(3, 4, 5, 6), perceived = c(5, 5, 3, 2))
  m7 <- calculate_alignment_metrics(d, "respondent_weighted")
  expect_equal(m7$flip_rate, 0.75) # 3 vs 5, 5 vs 3, and 6 vs 2 are on opposite sides of 4
  m45 <- calculate_alignment_metrics(d, "respondent_weighted", neutral_categories = 4:5)
  expect_equal(m45$flip_rate, 0.25) # only 6 vs 2 is a flip when 4 and 5 are neutral
  dir6 <- calculate_directional_alignment(d, n_categories = 6)
  expect_equal(levels(dir6$confusion$measured_direction), c("Negative (<3)", "Neutral (3-4)", "Positive (>4)"))
  expect_equal(sum(dir6$confusion$weighted_prop), 1)
  conf5 <- calculate_alignment_confusion(data.frame(measured = 1:5, perceived = 5:1), n_categories = 5)
  expect_equal(nrow(conf5), 25)
})

test_that("compare_perception() runs end to end and is seeded", {
  cfg <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations)
  inst <- example_instrument_summary()
  run <- function() suppressMessages(compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", n_null = 100))
  a <- run()
  b <- run()
  expect_identical(a$null_comparison, b$null_comparison)
  expect_equal(nrow(a$metrics), 2)
  expect_equal(a$metrics$SurveyQuestions, c("SC6", "SC6"))
  expect_equal(nrow(a$null_comparison), 8)
  expect_equal(nrow(a$instrumental_detail), 120)
  expect_equal(sum(a$instrumental_detail$MatchedRespondents), nrow(a$confusion_pairs))
  expect_equal(sum(a$confusion_pairs$AnalysisWeightNormalized), 2)
  expect_equal(unique(a$confusion_pairs$ObservedTrend), 0.1)
  expect_named(a$mappings[[1]]$nulls, c("uniform", "empirical", "biased"))

  rw <- suppressMessages(compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", n_null = 50, weighted_method = "respondent_weighted"))
  expect_equal(unique(rw$confusion_pairs$AnalysisWeight), 1)
  ols <- suppressMessages(compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", n_null = 20, trend_method = "ols_slope"))
  expect_false(identical(ols$metrics$obs_nMAE, a$metrics$obs_nMAE))
  expect_snapshot(error = TRUE, compare_perception(inst, example_inputs$survey, cfg, "NOWHERE", n_null = 10))
  expect_snapshot(error = TRUE, compare_perception(transform(inst, end_year = c(2024, 2025)), example_inputs$survey, cfg, "EX_COUNTY"))
  expect_snapshot(error = TRUE, compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", category = "pvalue"))
  renamed <- transform(inst, Variable = toupper(Variable))
  expect_snapshot(error = TRUE, suppressMessages(compare_perception(renamed, example_inputs$survey, cfg, "EX_COUNTY", n_null = 10)))
})

test_that("compare_perception() works on other answer scales", {
  cfg5 <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations,
    n_categories = 5
  )
  inst <- example_instrument_summary()
  inst$category_sen_slope <- rep(c("Q3", "Q4", "Q5", "Q2"), 30)
  res <- suppressMessages(compare_perception(inst, example_inputs$survey, cfg5, "EX_COUNTY", n_null = 50))
  expect_true(all(res$confusion_pairs$PerceivedCategory %in% 1:5))
  expect_equal(nrow(res$confusion), 2 * 25)
  expect_equal(levels(res$direction_confusion$measured_direction), c("Negative (<3)", "Neutral (=3)", "Positive (>3)"))
  expect_snapshot(error = TRUE, compare_perception(inst, example_inputs$survey, cfg5, "EX_COUNTY", bias_profile = rep(1 / 7, 7)))
})
test_that("perception nulls", {
  expect_equal(make_probs(0, rep(1 / 7, 7)), rep(1 / 7, 7))
  expect_equal(sum(make_probs(0.5, c(0.18, 0.105, 0.105, 0.22, 0.105, 0.105, 0.18))), 1)
  set.seed(1)
  p <- simulate_perceived_from_probs(4, 10, c(1, 0, 0, 0, 0, 0, 0))
  expect_true(all(p == 1))
  pairs <- data.frame(matched_start_year = c(1990, 1990, 2000), measured = c(1, 1, 7))
  p3 <- matrix(1L, nrow = 3, ncol = 2)
  expect_equal(get_alignment_metric_dist_from_psim(pairs, p3, "nMAE"), c(2, 2) / 6)
  expect_equal(get_alignment_metric_dist_from_psim(pairs, p3, "nMBE", "equal_start_year"), c(-0.5, -0.5))
  expect_snapshot(error = TRUE, get_alignment_metric_dist_from_psim(pairs, p3, "RMSE"))
})

test_that("p-value categories work without trend-method category columns", {
  cfg <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations)
  inst <- data.frame(
    Region = "Example County, EX", Variable = "meananomanntemp",
    start_year = 1952:2011, end_year = 2025, category_mk_pvalue = rep(c("Q4", "Q6", "Q7"), 20)
  )
  res <- suppressMessages(compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", category = "pvalue", n_null = 20))
  expect_equal(nrow(res$metrics), 1)
  expect_equal(nrow(res$mappings[[1]]$trend_method_categories), 0)
})
