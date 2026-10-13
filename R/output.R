#' Save result tables as CSV files
#'
#' Saves each table in a list as a CSV file named after its list element,
#' for example `perception_metrics.csv`. You can pass the results of
#' [combine_instrumental_results()] or [compare_perception()] directly.
#' Elements that are not tables (such as `mappings`) are skipped, as are
#' table columns that hold lists (such as the simulated slopes). The files
#' contain unformatted CSV tables.
#'
#' @param results A named list of data frames.
#' @param output_dir Folder for the files; created if it does not exist.
#' @param prefix Optional text put in front of every file name, for example
#'   `"perception_"`.
#'
#' @return Invisibly, the paths of the saved files.
#' @export
#' @examples
#' out_dir <- tempfile()
#' paths <- write_results_csv(list(example = data.frame(a = 1:2)), out_dir, prefix = "run1_")
#' basename(paths)
#' read.csv(paths)
write_results_csv <- function(results, output_dir, prefix = "") {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- character()
  for (nm in names(results)) {
    tab <- results[[nm]]
    if (!is.data.frame(tab)) next
    tab <- as.data.frame(tab)
    tab <- tab[, !vapply(tab, is.list, logical(1)), drop = FALSE]
    path <- file.path(output_dir, paste0(prefix, nm, ".csv"))
    utils::write.csv(tab, path, row.names = FALSE)
    paths <- c(paths, path)
  }
  invisible(paths)
}

safe_file_part <- function(x) {
  x <- gsub("[^A-Za-z0-9]+", "_", x)
  x <- gsub("_+", "_", x)
  gsub("^_|_$", "", x)
}


#' Save the trend figures of every analysed series
#'
#' For each series and window, saves two PNG figures in `output_dir`:
#'
#' * `<Region>_<Variable>_<period>_timeseries.png`: the observed values with
#'   their trend line ([plot_trend_timeseries()]);
#' * `<Region>_<Variable>_<period>_null_density.png`: the observed trend
#'   among the simulated trends ([plot_null_density()]).
#'
#' With many start years this produces many files. Use `periods` to save
#' only the windows you need.
#'
#' @param job_results A list of results from [analyze_instrumental_series()].
#' @param output_dir Folder for the figures; created if it does not exist.
#' @param config Optional result of [build_analysis_config()]; supplies
#'   units and the number of categories.
#' @param periods Optional windows to save, for example
#'   `c("1952-2025", "1976-2025")`. All windows are saved by default.
#' @param variable_time_series_limits Optional fixed y-axis ranges, for
#'   example `prep$variable_time_series_limits` from
#'   [prepare_selected_series()].
#' @param answer_labels Optional answer wording for the density legends:
#'   either one character vector (one entry per category) used for every
#'   series, or a list of such vectors named by survey question ID, for
#'   example `list(SC6 = c("Much cooler", "", "", "About the same", "", "", "Much hotter"))`.
#'   With a list, each variable takes the labels of its first survey question
#'   in `config`; variables without labels keep the plain `Q1`, `Q2`, ...
#'   See [plot_null_density()].
#'
#' @return Invisibly, the paths of the saved files.
#' @export
#' @examples
#' \donttest{
#' set.seed(2)
#' series <- data.frame(
#'   Region = "Example", Source = "src", Variable = "meananomanntemp",
#'   wateryear = 1981:2010, value = cumsum(rnorm(30, 0.05))
#' )
#' res <- analyze_instrumental_series(
#'   series, "Example", "src", "meananomanntemp",
#'   final_year = 2010, start_years = 1981, n_sims = 50,
#'   survey_category_direction = c(meananomanntemp = 1L)
#' )
#' basename(save_instrumental_figures(list(res), tempfile()))
#' }
save_instrumental_figures <- function(job_results, output_dir, config = NULL, periods = NULL,
                                      variable_time_series_limits = NULL, answer_labels = NULL) {
  paths <- character()
  for (job in job_results) {
    if (isTRUE(job$skipped)) next
    y_limits <- NULL
    if (!is.null(variable_time_series_limits)) {
      lim <- variable_time_series_limits[variable_time_series_limits$Variable == job$Variable, , drop = FALSE]
      if (nrow(lim) == 1) y_limits <- c(lim$ymin[1], lim$ymax[1])
    }
    year_column <- if (is.null(job$year_column)) "wateryear" else job$year_column
    stem <- paste0(safe_file_part(job$Region), "_", safe_file_part(job$Variable))
    question <- if (is.null(config)) NA_character_ else config$comparisons$SurveyQuestions[match(job$Variable, config$comparisons$Variable)]
    labels <- answer_labels_for(answer_labels, question)
    for (pj in job$plot_jobs) {
      if (!is.null(periods) && !(pj$period %in% periods)) next
      ts_file <- file.path(output_dir, paste0(stem, "_", pj$period, "_timeseries.png"))
      dens_file <- file.path(output_dir, paste0(stem, "_", pj$period, "_null_density.png"))
      plot_trend_timeseries(job$windows[[pj$period]], job$Region, job$Variable, pj$period,
        config = config, y_limits = y_limits, year_column = year_column, file = ts_file
      )
      plot_null_density(pj$sim_slopes, pj$obs_slope, job$Region, job$Variable, pj$period,
        config = config, summary_stats_text = pj$summary_stats_text, answer_labels = labels,
        file = dens_file
      )
      paths <- c(paths, ts_file, dens_file)
    }
  }
  invisible(paths)
}

#' Save the perception figures of every comparison
#'
#' For each comparison in a [compare_perception()] result, saves these PNG
#' figures in `output_dir`, named
#' `<LocationID>_<SurveyQuestions>_<Variable>_<Pmetric>_<figure>.png`:
#'
#' * `confusion`: the cross-table of answers and instrumental categories
#'   ([plot_confusion()]). With `weighted_method = "respondent_weighted"`, a
#'   version showing respondent counts (`confusion_count`) is added.
#' * `direction`: the three-direction cross-table
#'   ([plot_direction_confusion()]).
#' * `nMAE_uniform`, `nMBE_uniform`, `nMAE_lambda<value>`,
#'   `nMBE_lambda<value>`: observed nMAE and nMBE against the simulated
#'   surveys ([plot_null_overlay()]), once against the random-answer null
#'   and once for each lambda in `lambdas`.
#' * `trend_methods`: instrumental categories by start year next to the
#'   answers ([plot_trend_method_categories()]).
#'
#' @param perception_result The result of [compare_perception()].
#' @param output_dir Folder for the figures; created if it does not exist.
#' @param lambdas Lambda values of the response-bias null to plot; each must
#'   be one of the values used in [compare_perception()].
#' @param trend_method_style `"heatmap"` or `"points"`; see
#'   [plot_trend_method_categories()].
#' @param answer_labels Optional answer wording for the confusion and
#'   trend-method figures: either one character vector (one entry per
#'   category) used for every comparison, or a list of such vectors named by
#'   survey question ID. See [plot_confusion()] and
#'   [plot_trend_method_categories()].
#'
#' @return Invisibly, the paths of the saved files.
#' @export
#' @examples
#' \donttest{
#' cfg <- build_analysis_config(
#'   example_inputs$variables, example_inputs$survey_questions,
#'   example_inputs$locations
#' )
#' inst <- data.frame(
#'   Region = "Example County, EX", Variable = "meananomanntemp",
#'   start_year = 1952:2011, end_year = 2025,
#'   category_sen_slope = rep(c("Q5", "Q6", "Q7"), 20)
#' )
#' res <- compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", n_null = 200)
#' basename(save_perception_figures(res, tempfile()))
#' }
save_perception_figures <- function(perception_result, output_dir,
                                    lambdas = c(0.5, 1.0), trend_method_style = "heatmap",
                                    answer_labels = NULL) {
  paths <- character()
  for (mapping in perception_result$mappings) {
    stem <- paste(
      safe_file_part(mapping$LocationID), safe_file_part(mapping$SurveyQuestions),
      safe_file_part(mapping$Variable), safe_file_part(mapping$Pmetric),
      sep = "_"
    )
    labels <- answer_labels_for(answer_labels, mapping$SurveyQuestions)
    fig <- function(name) file.path(output_dir, paste0(stem, "_", name, ".png"))
    files <- c(fig("confusion"), fig("direction"))
    plot_confusion(mapping, answer_labels = labels, file = files[1])
    plot_direction_confusion(mapping, file = files[2])
    if (identical(mapping$weighted_method, "respondent_weighted")) {
      files <- c(files, fig("confusion_count"))
      plot_confusion(mapping, cell_text = "count", answer_labels = labels, file = fig("confusion_count"))
    }
    for (metric in c("nMAE", "nMBE")) {
      f <- fig(paste0(metric, "_uniform"))
      plot_null_overlay(mapping, metric, "uniform", file = f)
      files <- c(files, f)
      for (lam in lambdas) {
        f <- fig(paste0(metric, "_lambda", format(lam, nsmall = 2)))
        plot_null_overlay(mapping, metric, lam, file = f)
        files <- c(files, f)
      }
    }
    f <- fig("trend_methods")
    if (!is.null(plot_trend_method_categories(mapping, style = trend_method_style, answer_labels = labels, file = f))) {
      files <- c(files, f)
    }
    paths <- c(paths, files)
  }
  invisible(paths)
}
