test_that("fit_arima_safe() needs eight finite values", {
  expect_null(fit_arima_safe(data.frame(value = c(1:7, NA), t = 1:8)))
})

test_that("simulate_arima_trajectories() is seeded and shaped", {
  set.seed(1)
  df <- data.frame(value = as.numeric(arima.sim(list(ar = 0.4), 40)), t = 1:40)
  fit <- fit_arima_safe(df)
  set.seed(9)
  a <- simulate_arima_trajectories(fit, 40, 5)
  set.seed(9)
  b <- simulate_arima_trajectories(fit, 40, 5)
  expect_identical(a, b)
  expect_equal(dim(a), c(40, 5))
  expect_equal(colnames(a), paste0("sim_", 1:5))
  set.seed(9)
  r <- simulate_arima_trajectories(fit, 40, 5, boot_method = "residual")
  expect_equal(dim(r), c(40, 5))
  expect_true(all(is.na(simulate_arima_trajectories(NULL, 6, 3))))
})

test_that("seed_for_series() is stable", {
  expect_equal(seed_for_series("Elko County, NV", "nclim", "nclim_meananomanntemp", "full_record_no_trend", 2025), 662609192L)
})

test_that("window trend draws match years and need six years", {
  sims <- matrix(rep(1:10, 3), ncol = 3)
  out <- simulated_window_trends_from_sims(sims, 2005:2010, 2001:2010, "sen_slope")
  expect_equal(out$sen_slope, rep(10, 3))
  expect_length(simulated_window_trends_from_sims(sims, 2006:2010, 2001:2010, "sen_slope")$sen_slope, 0)
})
