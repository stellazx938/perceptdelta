# weighting methods balance start years

    Code
      calculate_alignment_metrics(d, "population_weighted")
    Condition
      Error:
      ! weighted_method must be exactly one of: respondent_weighted, equal_start_year, inverse_frequency, equal_start_window

# directional metrics

    Code
      calculate_directional_alignment()
    Condition
      Error in `calculate_directional_alignment()`:
      ! Either paired_df or conf_df must be supplied.

# compare_perception() runs end to end and is seeded

    Code
      compare_perception(inst, example_inputs$survey, cfg, "NOWHERE", n_null = 10)
    Condition
      Error:
      ! location_id must match exactly one location in config$locations

---

    Code
      compare_perception(transform(inst, end_year = c(2024, 2025)), example_inputs$
        survey, cfg, "EX_COUNTY")
    Condition
      Error:
      ! instrument_summary must contain exactly one common end_year; found: 2024, 2025

---

    Code
      compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", category = "pvalue")
    Condition
      Error:
      ! instrument_summary has no column category_mk_pvalue. Check `trend_method` and `category`, and that the instrumental analysis computed this trend method.

---

    Code
      suppressMessages(compare_perception(renamed, example_inputs$survey, cfg,
      "EX_COUNTY", n_null = 10))
    Condition
      Warning:
      These instrumental variables are not linked to a survey answer column in state EX and are skipped: MEANANOMANNTEMP, MEANANOMANNUTCI
      Error:
      ! None of the instrumental variables is linked to a survey answer column in state EX. Check `variables` and `response_overrides` in build_analysis_config().

# compare_perception() works on other answer scales

    Code
      compare_perception(inst, example_inputs$survey, cfg5, "EX_COUNTY",
      bias_profile = rep(1 / 7, 7))
    Condition
      Error:
      ! bias_profile must have one probability per answer category (5) and sum to 1

# perception nulls

    Code
      get_alignment_metric_dist_from_psim(pairs, p3, "RMSE")
    Condition
      Error in `get_alignment_metric_dist_from_psim()`:
      ! metric must be "nMAE" or "nMBE", not "RMSE"

