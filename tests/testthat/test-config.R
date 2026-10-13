test_that("build_analysis_config() derives lookups from user tables", {
  cfg <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations)
  expect_equal(cfg$comparisons$Variable, c("meananomanntemp", "meananomannutci"))
  expect_equal(cfg$survey_category_direction, c(meananomanntemp = 1L, meananomannutci = 1L))
  expect_equal(unique(cfg$comparisons$Pmetric), "h1_mag")
  expect_equal(unique(cfg$comparisons$SurveyQuestions), "SC6")
  expect_equal(cfg$n_categories, 7L)
  expect_equal(cfg$neutral_categories, 4L)
  expect_equal(cfg$category_labels, paste0("Q", 1:7))
  expect_equal(cfg$variable_unit_map[["meananomannutci"]], "degC")
})

test_that("variable names are used exactly as given", {
  vars <- data.frame(
    Variable = c("mean_temp", "max_temp"), Unit = "degC", SurveyQuestions = "Q_heat",
    Pmetric = "h1_mag", Direction = c(1L, -1L), Important = c(TRUE, FALSE)
  )
  qs <- data.frame(SurveyQuestions = "Q_heat", Question = "Hotter or cooler?")
  cfg <- build_analysis_config(vars, qs, example_inputs$locations)
  expect_equal(cfg$survey_category_direction, c(mean_temp = 1L, max_temp = -1L))
  expect_equal(cfg$comparisons$Source, c("", ""))
  expect_true("Important" %in% names(cfg$variables))
  expect_equal(survey_category_direction_for("mean_temp", cfg$survey_category_direction), 1L)
})

test_that("response overrides allow several response columns per state", {
  locs <- rbind(example_inputs$locations, transform(example_inputs$locations, LocationID = "EY", State = "EY"))
  overrides <- data.frame(
    Variable = "meananomanntemp", SurveyQuestions = "SC6",
    State = c("EX", "EX", "EY"), Pmetric = c("h1_mag", "h1_alt", "h1_alt")
  )
  cfg <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, locs, response_overrides = overrides)
  temp <- cfg$comparisons[cfg$comparisons$Variable == "meananomanntemp", ]
  expect_setequal(temp$Pmetric[temp$State == "EX"], c("h1_mag", "h1_alt"))
  expect_equal(temp$Pmetric[temp$State == "EY"], "h1_alt")
})

test_that("answer scale settings are validated", {
  cfg6 <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations,
    n_categories = 6
  )
  expect_equal(cfg6$neutral_categories, 3:4)
  cfg8 <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations,
    n_categories = 8, neutral_categories = c(5, 4)
  )
  expect_equal(cfg8$neutral_categories, 4:5)
  expect_snapshot(error = TRUE, build_analysis_config(example_inputs$variables, example_inputs$survey_questions,
    example_inputs$locations,
    neutral_categories = c(3, 5)
  ))
  expect_snapshot(error = TRUE, build_analysis_config(example_inputs$variables, example_inputs$survey_questions,
    example_inputs$locations,
    n_categories = 2
  ))
})

test_that("build_analysis_config() validates inputs", {
  bad <- example_inputs$variables
  bad$Direction[1] <- 0L
  expect_snapshot(error = TRUE, build_analysis_config(bad, example_inputs$survey_questions, example_inputs$locations))
  expect_snapshot(error = TRUE, build_analysis_config(bad[, -1], example_inputs$survey_questions, example_inputs$locations))
  bad_q <- example_inputs$variables
  bad_q$SurveyQuestions[2] <- "SC99"
  expect_snapshot(error = TRUE, build_analysis_config(bad_q, example_inputs$survey_questions, example_inputs$locations))
  dup <- rbind(example_inputs$variables, example_inputs$variables[1, ])
  expect_snapshot(error = TRUE, build_analysis_config(dup, example_inputs$survey_questions, example_inputs$locations))
})
