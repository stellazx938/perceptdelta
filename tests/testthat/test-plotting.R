test_that("instrumental figures are ggplot objects and save files", {
  df <- data.frame(wateryear = 1981:2010, value = 10 + 0.02 * (1:30) + sin(1:30))
  p <- plot_trend_timeseries(df, "Example", "x", "1981-2010")
  expect_s3_class(p, "ggplot")
  expect_null(plot_trend_timeseries(df[1, ], "Example", "x", "2010-2010"))
  set.seed(1)
  f <- withr::local_tempfile(fileext = ".png")
  d <- plot_null_density(rnorm(300, 0, 0.1), 0.15, "Example", "x", "1981-2010", file = f)
  expect_s3_class(d, "ggplot")
  expect_true(file.exists(f))
  expect_s3_class(plot_null_density(rnorm(300, 0, 0.1), 0.15, "Example", "x", "1981-2010", n_categories = 5), "ggplot")
  expect_null(plot_null_density(1:5, 0, "Example", "x", "1981-2010"))
})

test_that("answer wording appears in figure labels", {
  wording <- c("Much cooler", "", "", "About the same", "", "", "Much hotter")
  set.seed(1)
  d <- plot_null_density(rnorm(300, 0, 0.1), 0.15, "Example", "x", "1981-2010", answer_labels = wording)
  expect_equal(d$scales$get_scales("fill")$labels[c(1, 2, 7)], c("Q1 Much cooler", "Q2", "Q7 Much hotter"))
  expect_error(
    plot_null_density(rnorm(300, 0, 0.1), 0.15, "Example", "x", "1981-2010", answer_labels = "Much cooler"),
    "one entry per category"
  )
  m <- example_perception()$result$mappings[[1]]
  expect_s3_class(plot_confusion(m, answer_labels = wording), "ggplot")
  expect_s3_class(plot_trend_method_categories(m, answer_labels = wording), "ggplot")
})

test_that("tile text colour follows the fill", {
  pal <- default_q_palette()
  expect_equal(unname(text_colour_for(pal)), c("white", "white", "grey15", "grey15", "grey15", "white", "white"))
})

test_that("perception figures render", {
  ex <- example_perception()
  m <- ex$result$mappings[[1]]
  expect_s3_class(plot_confusion(m), "ggplot")
  expect_s3_class(plot_confusion(m, cell_text = "count"), "ggplot")
  expect_s3_class(plot_direction_confusion(m), "ggplot")
  expect_s3_class(plot_null_overlay(m, "nMAE"), "ggplot")
  expect_s3_class(plot_null_overlay(m, "nMBE", comparison = 1), "ggplot")
  expect_snapshot(error = TRUE, plot_null_overlay(m, "nMAE", comparison = 0.33))
  expect_s3_class(plot_trend_method_categories(m), "ggplot")
  expect_s3_class(plot_trend_method_categories(m, style = "points"), "ggplot")
  expect_snapshot(error = TRUE, plot_confusion(m, cell_text = "percent"))
})
