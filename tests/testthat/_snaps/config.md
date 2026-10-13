# answer scale settings are validated

    Code
      build_analysis_config(example_inputs$variables, example_inputs$survey_questions,
      example_inputs$locations, neutral_categories = c(3, 5))
    Condition
      Error:
      ! neutral_categories must be consecutive categories between 2 and 6 (n_categories - 1), for example 4.

---

    Code
      build_analysis_config(example_inputs$variables, example_inputs$survey_questions,
      example_inputs$locations, n_categories = 2)
    Condition
      Error:
      ! n_categories must be one whole number of at least 3.

# build_analysis_config() validates inputs

    Code
      build_analysis_config(bad, example_inputs$survey_questions, example_inputs$
        locations)
    Condition
      Error:
      ! Direction must be 1 or -1 for every variable; check: meananomanntemp

---

    Code
      build_analysis_config(bad[, -1], example_inputs$survey_questions,
      example_inputs$locations)
    Condition
      Error:
      ! variables is missing columns: Variable

---

    Code
      build_analysis_config(bad_q, example_inputs$survey_questions, example_inputs$
        locations)
    Condition
      Error:
      ! variables refer to questions missing from survey_questions: SC99

---

    Code
      build_analysis_config(dup, example_inputs$survey_questions, example_inputs$
        locations)
    Condition
      Error:
      ! Each Variable may appear only once in `variables`; repeated: meananomanntemp

