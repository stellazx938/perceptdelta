# perceptdelta 0.1.0

First release.

* `build_analysis_config()` describes a study from three tables: the
  instrumental variables, the survey questions they are compared with, and
  the locations, with the answer scale (`n_categories`, neutral categories)
  as arguments.
* `analyze_instrumental_series()` measures the trend of each period with
  four methods and places it on the survey answer scale (1-7 by default),
  by comparison with trajectories simulated from a fitted ARIMA null model.
* `compare_perception()` matches respondents to available trend windows
  using local duration. It summarises `delta = perceived - measured` with nMAE,
  nMBE, agreement, opposite-direction, and direction-agreement rates under
  four weighting options. The observed values are compared with simulated
  surveys with fixed instrumental categories and uniform, weighted
  empirical, or uniform/bias-profile mixture probabilities.
* `plot_*()` functions draw figures for one variable or one comparison.
  `save_instrumental_figures()`, `save_perception_figures()`, and
  `write_results_csv()` save figures and CSV tables. The figures take
  optional answer wording (`answer_labels`) for the legend and axis labels.
* `run_series_jobs()` runs the series in 4 background R sessions by
  default; `parallel_workers = 1` runs them in the current session, and
  `worker_setup` controls how each session loads the package.
* `example_inputs` provides synthetic annual series and responses, used in
  `vignette("observed-perception")`.
