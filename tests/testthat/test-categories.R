test_that("default neutral categories are the middle one or two", {
  expect_equal(default_neutral_categories(7), 4L)
  expect_equal(default_neutral_categories(6), 3:4)
  expect_equal(default_neutral_categories(5), 3L)
  expect_equal(resolve_neutral_categories(8, 4:5), 4:5)
  expect_snapshot(error = TRUE, resolve_neutral_categories(7, 1))
})

test_that("the default bias profile favours the ends and the neutral categories", {
  expect_identical(make_bias_profile(), c(0.18, 0.105, 0.105, 0.22, 0.105, 0.105, 0.18))
  p6 <- make_bias_profile(6)
  expect_equal(sum(p6), 1)
  expect_true(all(p6[c(1, 3, 4, 6)] > p6[c(2, 5)]))
  expect_equal(make_bias_profile(7, neutral_categories = 4:5)[4], make_bias_profile(7, neutral_categories = 4:5)[5])
})

test_that("users can choose the favoured categories", {
  p <- make_bias_profile(7, favoured_categories = 6:7)
  expect_equal(p, c(1, 1, 1, 1, 1, 2, 2) / 9)
  q <- make_bias_profile(7, favoured_categories = 6:7, favoured_probs = c(0.25, 0.25))
  expect_equal(q, c(rep(0.1, 5), 0.25, 0.25))
  expect_equal(make_bias_profile(3, 1:3, c(1, 1, 2)), c(0.25, 0.25, 0.5))
  expect_snapshot(error = TRUE, make_bias_profile(7, favoured_categories = 8))
  expect_snapshot(error = TRUE, make_bias_profile(7, favoured_categories = 1:2, favoured_probs = c(0.7, 0.7)))
})

test_that("palettes and direction labels follow the scale", {
  expect_equal(default_q_palette()[["Q4"]], "#ffffff")
  expect_named(default_q_palette(5), paste0("Q", 1:5))
  expect_equal(direction_labels(4L), c("Negative (<4)", "Neutral (=4)", "Positive (>4)"))
  expect_equal(direction_labels(3:4), c("Negative (<3)", "Neutral (3-4)", "Positive (>4)"))
  expect_equal(direction_value(1:6, 3:4), c(-1, -1, 0, 0, 1, 1))
})

test_that("answer wording is added to legend and axis labels", {
  wording <- c("Much cooler", "", "", "About the same", NA, "", "Much hotter")
  expect_equal(
    unname(answer_legend_labels(wording, 7)),
    c("Q1 Much cooler", "Q2", "Q3", "Q4 About the same", "Q5", "Q6", "Q7 Much hotter")
  )
  expect_equal(names(answer_legend_labels(NULL, 5)), paste0("Q", 1:5))
  expect_equal(unname(answer_legend_labels(NULL, 5)), paste0("Q", 1:5))
  expect_equal(
    answer_axis_labels(wording, 7),
    c("1\nMuch cooler", "2", "3", "4\nAbout the same", "5", "6", "7\nMuch hotter")
  )
  expect_equal(answer_axis_labels(NULL, 3), c("1", "2", "3"))
  expect_error(answer_legend_labels(c("a", "b"), 7), "one entry per category")

  by_question <- list(SC6 = wording)
  expect_equal(answer_labels_for(by_question, "SC6"), wording)
  expect_null(answer_labels_for(by_question, "SC7"))
  expect_null(answer_labels_for(by_question, NA_character_))
  expect_equal(answer_labels_for(wording, "SC7"), wording)
  expect_null(answer_labels_for(NULL, "SC6"))
})
