test_that("trend_estimate() gives the four statistics", {
  x <- c(1, 2, 4, 3, 5, 7, 6, 8, 9)
  yrs <- 2001:2009
  expect_equal(trend_estimate(x, "sen_slope", yrs), 10)
  expect_equal(trend_estimate(x, "ols_slope", yrs), unname(coef(lm(x ~ yrs))[2]) * 10)
  expect_equal(trend_estimate(x, "kendall_tau", yrs), cor(yrs, x, method = "kendall"))
  expect_equal(trend_estimate(x, "endpoint_mean_change", yrs), (mean(x[7:9]) - mean(x[1:3])) * 10 / 6)
})

test_that("trend_estimate() handles short, missing, and constant series", {
  expect_equal(trend_estimate(1, "sen_slope"), NA_real_)
  expect_equal(trend_estimate(c(1, NA, NA), "ols_slope"), NA_real_)
  expect_equal(trend_estimate(rep(3, 10), "kendall_tau"), 0)
  expect_equal(trend_estimate(c(1, 2), "kendall_tau"), 0)
  expect_equal(trend_estimate(c(1, NA, 3, 4), "sen_slope"), trend_estimate(c(1, 3, 4), "sen_slope"))
  expect_snapshot(error = TRUE, trend_estimate(1:5, "median_slope"))
})

test_that("quantile_category() uses equal-probability bins with ecdf ties", {
  sims <- 1:70
  expect_equal(quantile_category(0, sims), "Q1")
  expect_equal(quantile_category(9, sims), "Q1")
  expect_equal(quantile_category(10, sims), "Q2")
  expect_equal(quantile_category(35, sims), "Q4")
  expect_equal(quantile_category(59, sims), "Q6")
  expect_equal(quantile_category(60, sims), "Q7")
  expect_equal(quantile_category(1000, sims), "Q7")
  expect_equal(quantile_category(1, rep(c(0, 1, 2), each = 10)), "Q5")
  expect_equal(quantile_category(NA, sims), NA_character_)
  expect_equal(quantile_category(0, 1:4), NA_character_)
  expect_equal(quantile_category(35, sims, n_categories = 5), "Q3")
  expect_equal(quantile_category(70, sims, n_categories = 10), "Q10")
})

test_that("mk_category() maps sign and p-value", {
  expect_equal(mk_category(-1, 0.005), "Q1")
  expect_equal(mk_category(1, 0.03), "Q6")
  expect_equal(mk_category(1, 0.07), "Q5")
  expect_equal(mk_category(0, 0.001), "Q4")
  expect_equal(mk_category(-1, 0.5), "Q4")
  expect_equal(mk_category(NA, 0.5), NA_character_)
  expect_equal(mk_category(-1, 0.5, n_categories = 6), "Q3")
  expect_equal(mk_category(1, 0.5, n_categories = 6), "Q4")
  expect_equal(mk_category(1, 0.03, n_categories = 6), "Q5")
  expect_equal(mk_category(1, 0.03, n_categories = 5, pvalue_thresholds = c(0.05, 0.2)), "Q5")
  expect_snapshot(error = TRUE, mk_category(1, 0.03, n_categories = 9))
})

test_that("survey direction reverses categories", {
  set.seed(3)
  df <- data.frame(wateryear = 1971:2010, value = 0.05 * (1:40) + rnorm(40, sd = 0.3))
  df$t <- seq_len(nrow(df))
  fit <- fit_arima_safe(df)
  sims <- simulate_arima_trajectories(fit, nrow(df), 200)
  up <- analyze_trend_window(df, "R", "s", "a", "1971-2010", sims, df$wateryear,
    survey_category_direction = c(a = 1L)
  )
  down <- analyze_trend_window(df, "R", "s", "a", "1971-2010", sims, df$wateryear,
    survey_category_direction = c(a = -1L)
  )
  expect_equal(up$summary_row$category_mk_pvalue, "Q7")
  expect_equal(down$summary_row$category_mk_pvalue, "Q1")
  expect_equal(down$summary_row$direction, -1L)
  expect_equal(up$summary_row$trend_sen_slope, down$summary_row$trend_sen_slope)
  expect_named(up$summary_row, c(
    "Region", "Source", "Variable", "period", "start_year", "end_year", "window_length", "direction",
    "trend_sen_slope", "trend_ols_slope", "trend_kendall_tau", "trend_endpoint_mean_change", "mk_p_value",
    "category_sen_slope", "category_ols_slope", "category_kendall_tau", "category_endpoint_mean_change",
    "category_mk_pvalue"
  ))
  expect_snapshot(error = TRUE, analyze_trend_window(df, "R", "s", "b", "1971-2010", sims,
    df$wateryear,
    survey_category_direction = c(a = 1L)
  ))
})

test_that("analyze_trend_window() skips windows shorter than six years", {
  df <- data.frame(wateryear = 2001:2005, value = 1:5)
  expect_null(analyze_trend_window(df, "R", "s", "a", "2001-2005", NULL,
    survey_category_direction = c(a = 1L)
  ))
})

test_that("analyze_instrumental_series() is reproducible and skips short series", {
  cfg <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations)
  series <- tidyr::pivot_longer(example_inputs$annual_metrics, -"wateryear", names_to = "Variable")
  series <- series[series$Variable == "meananomanntemp", ]
  series$Region <- "Example County, EX"
  series$Source <- "nclim"
  run <- function() {
    analyze_instrumental_series(series, "Example County, EX", "nclim", "meananomanntemp",
      final_year = 2025, start_years = c(1952, 2001, 2021), n_sims = 40,
      survey_category_direction = cfg$survey_category_direction
    )
  }
  a <- run()
  b <- run()
  expect_identical(a$summary_rows, b$summary_rows)
  expect_length(a$summary_rows, 2)
  expect_named(a$windows, c("1952-2025", "2001-2025"))
  expect_equal(nrow(a$diagnostics), 1)

  short <- analyze_instrumental_series(series[1:5, ], "Example County, EX", "nclim", "meananomanntemp",
    final_year = 2025, start_years = 1952, n_sims = 10,
    survey_category_direction = cfg$survey_category_direction
  )
  expect_true(short$skipped)
  expect_length(short$summary_rows, 0)

  tabs <- combine_instrumental_results(list(a, short))
  expect_named(tabs, c("summary_df", "diagnostics_df", "plot_jobs_df"))
  expect_equal(nrow(tabs$summary_df), 2)
  expect_equal(nrow(tabs$diagnostics_df), 1)
  expect_snapshot(error = TRUE, combine_instrumental_results(list(short)))
})

test_that("a year column with another name works", {
  series <- data.frame(
    Region = "R", Variable = "x", year = 1981:2010,
    value = as.numeric(stats::arima.sim(list(ar = 0.3), 30)) + 0.03 * (1:30)
  )
  res <- analyze_instrumental_series(series, "R", "", "x",
    final_year = 2010, start_years = c(1981, 1995), n_sims = 30,
    survey_category_direction = c(x = 1L), year_column = "year"
  )
  expect_length(res$summary_rows, 2)
  expect_s3_class(plot_trend_timeseries(res$windows[[1]], "R", "x", "1981-2010", year_column = "year"), "ggplot")
})

test_that("select, read, and prepare series from files or a data frame", {
  cfg <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations)
  dir <- withr::local_tempdir()
  utils::write.csv(example_inputs$annual_metrics, file.path(dir, "ExampleAnnualMetrics.csv"), row.names = FALSE)
  sel <- select_analysis_variables(cfg, selected_variables = "meananomannutci", announce = FALSE)
  expect_equal(sel$selected_variables, "meananomannutci")
  prep <- suppressMessages(prepare_selected_series(sel, dir, 2020, 1952:2011, 1952:2025))
  expect_equal(prep$final_year, 2020)
  expect_equal(max(prep$start_years_use), 2011)
  expect_equal(nrow(prep$combo_df), 1)
  expect_equal(prep$combo_df$Source, "era5heat")
  expect_equal(nrow(prep$variable_time_series_limits), 1)

  all_sel <- select_analysis_variables(cfg, selected_survey_questions = "SC6", announce = FALSE)
  long <- tidyr::pivot_longer(example_inputs$annual_metrics, -"wateryear", names_to = "Variable", values_to = "value")
  long$LocationID <- "EX_COUNTY"
  from_files <- suppressMessages(prepare_selected_series(all_sel, dir, 2025, 1952:2011, 1952:2025))
  from_df <- prepare_selected_series(all_sel, final_year_target = 2025, start_years = 1952:2011, years = 1952:2025, annual_data = long)
  expect_equal(from_df$series_long, from_files$series_long)

  expect_snapshot(error = TRUE, select_analysis_variables(cfg, selected_variables = "not_a_metric", announce = FALSE))
  expect_snapshot(error = TRUE, select_analysis_variables(cfg, location_ids = "NOWHERE", announce = FALSE))
})

test_that("run_series_jobs() runs serially", {
  expect_equal(
    run_series_jobs(data.frame(x = 1:3), function(row) row$x * 2, parallel_workers = 1),
    list(`1` = 2, `2` = 4, `3` = 6)
  )
  # One job never starts background sessions, whatever parallel_workers is.
  expect_equal(run_series_jobs(data.frame(x = 5), function(row) row$x * 2), list(`1` = 10))
  expect_error(run_series_jobs(data.frame(x = 1), identity, parallel_workers = 0), "at least 1")
  expect_error(run_series_jobs(data.frame(x = 1), identity, worker_setup = "x"), "function")
})

test_that("run_series_jobs() gives the same results in parallel", {
  skip_on_cran()
  jobs <- data.frame(x = 1:5)
  fun <- function(row) row$x * scale_by
  setup <- function() NULL
  # Closures from the global environment, so workers need not load this package.
  environment(fun) <- environment(setup) <- globalenv()
  serial <- run_series_jobs(jobs, function(row) row$x * 3, parallel_workers = 1)
  parallel_res <- run_series_jobs(jobs, fun,
    parallel_workers = 2, export = list(scale_by = 3),
    worker_setup = setup
  )
  expect_equal(parallel_res, serial)
})

test_that("a missing Source is treated as an empty source", {
  series <- data.frame(
    Region = "R", Source = NA, Variable = "x", wateryear = 1981:2010,
    value = as.numeric(stats::arima.sim(list(ar = 0.3), 30))
  )
  res <- analyze_instrumental_series(series, "R", NA, "x",
    final_year = 2010, start_years = 1981, n_sims = 20, survey_category_direction = c(x = 1L)
  )
  expect_false(res$skipped)
  expect_equal(res$Source, "")
})
