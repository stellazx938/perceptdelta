example_instrument_summary <- function() {
  data.frame(
    Region = "Example County, EX",
    Variable = rep(c("meananomanntemp", "meananomannutci"), each = 60),
    start_year = rep(1952:2011, 2), end_year = 2025, trend_sen_slope = 0.1,
    category_sen_slope = rep(c("Q5", "Q6", "Q7", "Q4"), 30),
    category_ols_slope = rep(c("Q6", "Q6", "Q7", "Q5"), 30)
  )
}

example_perception <- function(n_null = 100, weighted_method = "equal_start_year") {
  cfg <- build_analysis_config(example_inputs$variables, example_inputs$survey_questions, example_inputs$locations)
  res <- suppressMessages(compare_perception(example_instrument_summary(), example_inputs$survey, cfg, "EX_COUNTY",
    n_null = n_null, weighted_method = weighted_method
  ))
  list(config = cfg, result = res)
}
