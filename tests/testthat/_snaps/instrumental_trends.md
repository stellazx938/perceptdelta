# trend_estimate() handles short, missing, and constant series

    Code
      trend_estimate(1:5, "median_slope")
    Condition
      Error in `normalize_trend_methods()`:
      ! Unknown trend method(s): median_slope. Use one or more of: sen_slope, ols_slope, kendall_tau, endpoint_mean_change

# mk_category() maps sign and p-value

    Code
      mk_category(1, 0.03, n_categories = 9)
    Condition
      Error:
      ! pvalue_thresholds needs at least 4 values for 9 categories with neutral categories 5.

# survey direction reverses categories

    Code
      analyze_trend_window(df, "R", "s", "b", "1971-2010", sims, df$wateryear,
      survey_category_direction = c(a = 1L))
    Condition
      Error:
      ! No Direction (1 or -1) is configured for variable "b". Add it to the `variables` table of build_analysis_config().

# analyze_instrumental_series() is reproducible and skips short series

    Code
      combine_instrumental_results(list(short))
    Condition
      Error in `combine_instrumental_results()`:
      ! No windows were analysed: every series was skipped (fewer than six years of data).

# select, read, and prepare series from files or a data frame

    Code
      select_analysis_variables(cfg, selected_variables = "not_a_metric", announce = FALSE)
    Condition
      Error:
      ! These selected_variables are not in the `variables` table: not_a_metric

---

    Code
      select_analysis_variables(cfg, location_ids = "NOWHERE", announce = FALSE)
    Condition
      Error:
      ! Unknown location_ids: NOWHERE

