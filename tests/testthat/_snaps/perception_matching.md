# prepare_survey_responses() filters location and derives start years

    Code
      prepare_survey_responses(example_inputs$survey, cfg$locations, "h1_mag", 2025,
      cfg$survey_columns)[0, ]
    Message
      Dropping 5 survey rows with missing duration_years for EX_COUNTY.
    Output
      # A tibble: 0 x 8
      # i 8 variables: SurveyRow <int>, SurveyID <chr>, SurveyState <chr>,
      #   SurveyCounty <chr>, duration_years <int>, h1_mag <int>,
      #   desired_start <int>, desired_end <int>

---

    Code
      prepare_survey_responses(example_inputs$survey, cfg$locations, "missing_col",
      2025, cfg$survey_columns)
    Condition
      Error:
      ! Survey data missing configured columns: missing_col

# start-year matching respects exact and gap rules

    Code
      pick_measured_with_matched_start(windows, desired, 2025, max_start_year_gap = -
        1)
    Condition
      Error in `pick_measured_with_matched_start()`:
      ! max_start_year_gap must be one non-negative number, or Inf.

# matched pairs drop missing responses and unmatched respondents

    Code
      make_matched_pair_df(1:4, m, respondent_df = data.frame(a = 1:3))
    Condition
      Error in `make_matched_pair_df()`:
      ! respondent_df must have the same number of rows as perceived_vec and match_df

