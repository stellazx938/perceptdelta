#' perceptdelta: Perception-Delta-Instrumental (PDI) analysis of climate perceptions
#'
#' perceptdelta implements the Perception-Delta-Instrumental (PDI) framework.
#' It measures how far people's perceptions of local climate
#' change differ from instrumental trends. Empirical ranks under a fitted
#' ARIMA null place trends on the survey's answer scale (seven categories by
#' default). For each respondent, the difference is
#' `delta = perceived - measured`.
#'
#' @section Workflow:
#' 1. Describe your study: [build_analysis_config()].
#' 2. Read the annual data: [select_analysis_variables()] and
#'    [prepare_selected_series()].
#' 3. Categorise the observed trends of every series and window against
#'    trends under the fitted ARIMA null: [analyze_instrumental_series()]
#'    (run for many series with [run_series_jobs()]) and
#'    [combine_instrumental_results()].
#' 4. Compare respondents' answers with the instrumental categories of the
#'    periods they experienced: [compare_perception()].
#' 5. Make figures and save results: the `plot_*()` functions,
#'    [save_instrumental_figures()], [save_perception_figures()], and
#'    [write_results_csv()].
#'
#' `vignette("observed-perception")` runs all steps on the example data
#' [example_inputs].
#'
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom rlang .data .env
## usethis namespace: end
NULL
