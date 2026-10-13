test_that("to_int_category() cleans responses", {
  expect_equal(to_int_category(c("1", " 5 ", "Q3", "q7", "9", "0", "Don't know", NA, 4)), c(1L, 5L, 3L, 7L, NA, NA, NA, NA, 4L))
  expect_equal(to_int_category(c("5", "6"), n_categories = 5), c(5L, NA))
  expect_equal(to_int_category("Q10", n_categories = 10), 10L)
})

test_that("prepare_survey_responses() filters location and derives start years", {
  cfg <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations)
  resp <- suppressMessages(prepare_survey_responses(example_inputs$survey, cfg$locations, "h1_mag", 2025, cfg$survey_columns))
  expect_true(all(resp$SurveyCounty == "Example"))
  expect_false(anyNA(resp$duration_years))
  expect_equal(resp$desired_start, as.integer(2025 - resp$duration_years + 1))
  expect_equal(example_inputs$survey$survey_id[resp$SurveyRow], resp$SurveyID)

  state_loc <- cfg$locations
  state_loc$SurveyMatchMode <- "state"
  all_resp <- suppressMessages(prepare_survey_responses(example_inputs$survey, state_loc, "h1_mag", 2025, cfg$survey_columns))
  expect_gt(nrow(all_resp), nrow(resp))
  expect_snapshot(prepare_survey_responses(example_inputs$survey, cfg$locations, "h1_mag", 2025, cfg$survey_columns)[0, ])
  expect_snapshot(error = TRUE, prepare_survey_responses(example_inputs$survey, cfg$locations, "missing_col", 2025, cfg$survey_columns))
})

test_that("start-year matching respects exact and gap rules", {
  windows <- data.frame(start_year = c(1990, 1995, 2000), end_year = 2025, measured_cat = c(5L, 6L, 7L))
  desired <- c(1985L, 1990L, 1997L, 2010L, NA)
  nearest <- pick_measured_with_matched_start(windows, desired, 2025)
  expect_equal(nearest$matched_start_year, c(1990L, 1990L, 1995L, 2000L, NA))
  expect_equal(nearest$measured_cat, c(5L, 5L, 6L, 7L, NA))
  exact <- pick_measured_with_matched_start(windows, desired, 2025, max_start_year_gap = 0)
  expect_equal(exact$matched_start_year, c(NA, 1990L, NA, NA, NA))
  gap2 <- pick_measured_with_matched_start(windows, desired, 2025, max_start_year_gap = 2)
  expect_equal(gap2$matched_start_year, c(NA, 1990L, 1995L, NA, NA))
  other_end <- pick_measured_with_matched_start(windows, desired, 2024)
  expect_true(all(is.na(other_end$matched_start_year)))
  expect_snapshot(error = TRUE, pick_measured_with_matched_start(windows, desired, 2025, max_start_year_gap = -1))
})

test_that("matched pairs drop missing responses and unmatched respondents", {
  m <- tibble::tibble(desired_start = 1:4, matched_start_year = c(1L, NA, 3L, 4L), measured_cat = c(5L, 5L, 5L, 5L))
  pairs <- make_matched_pair_df(c(7L, 7L, NA, 9L), m)
  expect_equal(nrow(pairs), 1)
  expect_equal(pairs$perceived - pairs$measured, 2)
  expect_snapshot(error = TRUE, make_matched_pair_df(1:4, m, respondent_df = data.frame(a = 1:3)))
})

test_that("add_start_window_group() uses anchored windows", {
  out <- add_start_window_group(data.frame(matched_start_year = c(2009, 2010, 2011, 2013, NA)))
  expect_equal(out$matched_start_group, c("2007-2009", "2010-2012", "2010-2012", "2013-2015", NA))
})
