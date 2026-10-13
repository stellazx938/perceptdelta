test_that("write_results_csv() writes data frames and drops list columns", {
  dir <- withr::local_tempdir()
  res <- list(a = data.frame(x = 1:2), b = tibble::tibble(y = 1, z = list(1:3)), c = "not a table")
  paths <- write_results_csv(res, dir, prefix = "run_")
  expect_equal(basename(paths), c("run_a.csv", "run_b.csv"))
  expect_named(utils::read.csv(paths[2]), "y")
})

test_that("figure writers save the expected files", {
  dir <- withr::local_tempdir()
  ex <- example_perception(weighted_method = "respondent_weighted")
  paths <- save_perception_figures(ex$result, dir)
  expect_true(all(file.exists(paths)))
  expect_length(paths, 2 * 10)
  expect_true("EX_COUNTY_SC6_meananomanntemp_h1_mag_confusion_count.png" %in% basename(paths))
  expect_true("EX_COUNTY_SC6_meananomannutci_h1_mag_nMBE_lambda1.00.png" %in% basename(paths))

  set.seed(2)
  series <- data.frame(
    Region = "Example", Source = "src", Variable = "meananomanntemp",
    wateryear = 1981:2010, value = cumsum(rnorm(30, 0.05))
  )
  job <- analyze_instrumental_series(series, "Example", "src", "meananomanntemp",
    final_year = 2010, start_years = c(1981, 1995), n_sims = 30,
    survey_category_direction = c(meananomanntemp = 1L)
  )
  inst_paths <- save_instrumental_figures(list(job), dir, periods = "1995-2010")
  expect_equal(basename(inst_paths), c(
    "Example_meananomanntemp_1995-2010_timeseries.png",
    "Example_meananomanntemp_1995-2010_null_density.png"
  ))
  expect_true(all(file.exists(inst_paths)))

  # Answer wording, one vector per question ID.
  wording <- list(SC6 = c("Much cooler", "", "", "About the same", "", "", "Much hotter"))
  labelled <- save_perception_figures(ex$result, withr::local_tempdir(), answer_labels = wording)
  expect_equal(basename(labelled), basename(paths))
  expect_length(save_instrumental_figures(list(job), withr::local_tempdir(),
    config = ex$config, periods = "1995-2010", answer_labels = wording
  ), 2)
})
