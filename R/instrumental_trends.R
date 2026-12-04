trend_method_label_map <- c(
  sen_slope = "Sen slope",
  ols_slope = "OLS slope",
  kendall_tau = "Kendall tau",
  endpoint_mean_change = "Endpoint mean change"
)

trend_methods_default <- c("sen_slope", "ols_slope", "kendall_tau", "endpoint_mean_change")

#' Estimate the trend of an annual series
#'
#' Computes one of four trend statistics after removing observations with
#' non-finite values or times. The three slope methods are scaled per decade;
#' Kendall's tau is dimensionless.
#'
#' * `"sen_slope"` (used for the main results): the Theil-Sen slope, the
#'   median of the slopes between every pair of years, from
#'   [trend::sens.slope()]. It uses the positions of retained observations
#'   (1, 2, 3, ...), rather than `t`. Scaling by 10 assumes annual spacing;
#'   gaps left by missing observations are not accounted for.
#' * `"ols_slope"`: the ordinary least-squares regression slope of the values
#'   on `t`.
#' * `"kendall_tau"`: Kendall's rank correlation between `t` and the values,
#'   ranging from -1 to 1. It is `0` for constant series and for two retained
#'   observations; fewer than two observations give `NA`.
#' * `"endpoint_mean_change"`: the change between the average of the last few
#'   years and the average of the first few years, per decade. The number of
#'   years averaged at each end is `endpoint_n`, reduced to a third of the
#'   series for short series.
#'
#' @param x Numeric vector of annual values.
#' @param trend_method One of `"sen_slope"`, `"ols_slope"`, `"kendall_tau"`,
#'   or `"endpoint_mean_change"`.
#' @param t Years of the values (for example water years). Defaults to
#'   `1, 2, 3, ...`.
#' @param endpoint_n Largest number of years averaged at each end for
#'   `"endpoint_mean_change"`.
#'
#' @return A single number, or `NA` when fewer than two finite observations
#'   or distinct times remain.
#' @export
#' @examples
#' temperature <- c(10.1, 10.4, 10.2, 10.8, 11.0, 10.9, 11.3, 11.6)
#' years <- 2001:2008
#'
#' # Sen slope: degrees per decade
#' trend_estimate(temperature, "sen_slope", t = years)
#'
#' # All four methods side by side
#' sapply(
#'   c("sen_slope", "ols_slope", "kendall_tau", "endpoint_mean_change"),
#'   function(method) trend_estimate(temperature, method, t = years)
#' )
trend_estimate <- function(x, trend_method = "sen_slope", t = NULL, endpoint_n = 5L) {
  trend_method <- normalize_trend_methods(trend_method)[1]
  x <- as.numeric(x)
  if (is.null(t)) {
    t <- seq_along(x)
  }
  t <- as.numeric(t)
  ok <- is.finite(x) & is.finite(t)
  x <- x[ok]
  t <- t[ok]
  n <- length(x)
  if (n < 2 || length(unique(t)) < 2) {
    return(NA_real_)
  }

  if (trend_method == "sen_slope") {
    return(sen_slope_dec(x))
  }

  if (trend_method == "ols_slope") {
    fit <- tryCatch(stats::lm.fit(cbind(1, t), x), error = function(e) NULL)
    if (is.null(fit) || length(fit$coefficients) < 2 || !is.finite(fit$coefficients[2])) {
      return(NA_real_)
    }
    return(as.numeric(fit$coefficients[2]) * 10)
  }

  if (trend_method == "kendall_tau") {
    if (n < 3 || length(unique(x)) < 2) {
      return(0)
    }
    return(tryCatch(as.numeric(stats::cor(t, x, method = "kendall")), error = function(e) NA_real_))
  }

  if (trend_method == "endpoint_mean_change") {
    endpoint_n <- as.integer(endpoint_n)
    if (is.na(endpoint_n) || endpoint_n < 1) endpoint_n <- 1L
    m <- min(endpoint_n, max(1L, floor(n / 3)))
    first_idx <- seq_len(m)
    last_idx <- seq.int(n - m + 1L, n)
    t_span <- mean(t[last_idx], na.rm = TRUE) - mean(t[first_idx], na.rm = TRUE)
    if (!is.finite(t_span) || t_span == 0) {
      return(NA_real_)
    }
    return((mean(x[last_idx], na.rm = TRUE) - mean(x[first_idx], na.rm = TRUE)) * 10 / t_span)
  }

  NA_real_
}

sen_slope_year <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) < 2) {
    return(NA_real_)
  }
  tryCatch(as.numeric(trend::sens.slope(x)$estimates), error = function(e) NA_real_)
}

sen_slope_dec <- function(x) {
  sen_slope_year(x) * 10
}

normalize_trend_methods <- function(methods = NULL) {
  if (is.null(methods)) {
    methods <- trend_methods_default
  }
  methods <- unique(as.character(methods))
  methods <- methods[nzchar(methods)]
  unknown <- setdiff(methods, names(trend_method_label_map))
  if (length(unknown) > 0) {
    stop(
      "Unknown trend method(s): ", paste(unknown, collapse = ", "),
      ". Use one or more of: ", paste(names(trend_method_label_map), collapse = ", ")
    )
  }
  methods
}

trend_method_label <- function(trend_method) {
  trend_method <- as.character(trend_method)[1]
  out <- unname(trend_method_label_map[trend_method])
  if (length(out) != 1 || is.na(out)) {
    out <- trend_method
  }
  out
}

mk_pval_safe <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) < 3) {
    return(NA_real_)
  }
  tryCatch(trend::mk.test(x)$p.value, error = function(e) NA_real_)
}


# Mann-Kendall category from the sign of the trend (already multiplied by
# Direction) and the test's p-value. With the default 1-7 scale and
# thresholds 0.01, 0.05, 0.10: a decrease gives Q1 (p < 0.01), Q2
# (p < 0.05), or Q3 (p < 0.10); an increase gives Q7, Q6, or Q5 at the same
# levels; anything else is the neutral category Q4. With two neutral
# categories, a non-significant decrease or zero trend gives the lower one
# and a non-significant increase the upper one.
mk_category <- function(obs_slope, pval, n_categories = 7, neutral_categories = NULL,
                        pvalue_thresholds = c(0.01, 0.05, 0.10)) {
  neutral <- resolve_neutral_categories(n_categories, neutral_categories)
  lo <- min(neutral)
  hi <- max(neutral)
  n_below <- lo - 1L
  n_above <- n_categories - hi
  thresholds <- sort(pvalue_thresholds)
  if (length(thresholds) < max(n_below, n_above)) {
    stop("pvalue_thresholds needs at least ", max(n_below, n_above),
      " values for ", n_categories, " categories with neutral categories ",
      paste(neutral, collapse = ", "), ".",
      call. = FALSE
    )
  }
  if (is.na(obs_slope) || is.na(pval)) {
    return(NA_character_)
  }
  level <- which(pval < thresholds)
  level <- if (length(level) == 0) Inf else min(level)
  category <- if (obs_slope < 0 && level <= n_below) {
    level
  } else if (obs_slope > 0 && level <= n_above) {
    n_categories - level + 1L
  } else if (obs_slope > 0) {
    hi
  } else {
    lo
  }
  paste0("Q", category)
}

#' Place an observed trend on the category scale
#'
#' Assigns a category from `Q1` to `Q<n_categories>` using the empirical
#' distribution of simulated trends. With `p` the proportion of finite
#' simulated trends at or below the observed trend, the category is
#' `floor(n_categories * p) + 1`, capped at `n_categories`. Each category
#' covers an equal share of the probability scale (1/7 each on the default
#' 1-7 scale), so the middle category means "a typical trend under the
#' null", not "no trend".
#'
#' Ties count towards `p`. Observed trends below or above every simulated
#' trend get the lowest or highest category. Multiply observed and simulated
#' trends by the variable's `Direction` first, so that the categories follow
#' the survey scale.
#'
#' @param obs_slope The observed trend.
#' @param sim_slopes Numeric vector of simulated trends.
#' @param n_categories Number of categories.
#'
#' @return One label such as `"Q5"`, or `NA` when `obs_slope` is missing or
#'   fewer than five finite simulated trends are available.
#' @export
#' @examples
#' # A standard normal reference distribution of trends
#' set.seed(1)
#' null_trends <- rnorm(1000)
#'
#' quantile_category(-2, null_trends) # far below most: "Q1"
#' quantile_category(0, null_trends) # in the middle: "Q4"
#' quantile_category(2, null_trends) # far above most: "Q7"
#'
#' # The same trend on a five-category scale
#' quantile_category(2, null_trends, n_categories = 5) # "Q5"
quantile_category <- function(obs_slope, sim_slopes, n_categories = 7) {
  n_categories <- check_n_categories(n_categories)
  sim_slopes <- sim_slopes[is.finite(sim_slopes)]
  if (is.na(obs_slope) || length(sim_slopes) < 5) {
    return(NA_character_)
  }
  p <- stats::ecdf(sim_slopes)(obs_slope)
  idx <- findInterval(p, vec = seq(0, 1, length.out = n_categories + 1), rightmost.closed = TRUE)
  idx <- max(min(idx, n_categories), 1L)
  category_labels(n_categories)[idx]
}

short_q_label <- function(x) {
  ifelse(is.na(x), NA_character_, sub("^(Q[0-9]+).*$", "\\1", x))
}

survey_category_direction_for <- function(varname, survey_category_direction) {
  varname <- as.character(varname)[1]
  direction <- if (varname %in% names(survey_category_direction)) {
    unname(survey_category_direction[[varname]])
  } else {
    NA_integer_
  }
  if (length(direction) != 1 || is.na(direction) || !direction %in% c(-1L, 1L)) {
    stop("No Direction (1 or -1) is configured for variable \"", varname,
      "\". Add it to the `variables` table of build_analysis_config().",
      call. = FALSE
    )
  }
  direction
}

calculate_window_summary_stats <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 1) {
    return(list(n = 0L, mean = NA_real_, sd = NA_real_, cv = NA_real_, iqr = NA_real_))
  }
  mean_x <- mean(x)
  sd_x <- if (n >= 2) stats::sd(x) else NA_real_
  cv_x <- if (is.finite(mean_x) && abs(mean_x) > .Machine$double.eps && is.finite(sd_x)) {
    sd_x / abs(mean_x)
  } else {
    NA_real_
  }
  iqr_x <- stats::IQR(x, na.rm = TRUE)
  list(n = n, mean = mean_x, sd = sd_x, cv = cv_x, iqr = iqr_x)
}

format_window_stat_value <- function(x, digits = 3) {
  if (length(x) != 1 || !is.finite(x)) {
    return("NA")
  }
  formatC(x, format = "f", digits = digits)
}

format_window_summary_stats <- function(x, digits = 3) {
  stats <- calculate_window_summary_stats(x)
  paste0(
    "n = ", stats$n,
    " | mean = ", format_window_stat_value(stats$mean, digits),
    " | SD = ", format_window_stat_value(stats$sd, digits),
    " | CV = ", format_window_stat_value(stats$cv, digits),
    " | IQR = ", format_window_stat_value(stats$iqr, digits)
  )
}

#' Choose which variables to analyse
#'
#' Selects the variables to analyse and the locations whose data are read.
#' Choose variables either by survey question (every variable linked to
#' those questions) or by name. With neither, every configured variable is
#' used.
#'
#' @param config The result of [build_analysis_config()].
#' @param selected_survey_questions Survey question identifiers, for example
#'   `"SC6"`.
#' @param selected_variables Variable names, for example
#'   `"meananomanntemp"`.
#' @param location_ids Optional `LocationID`s to analyse; all locations by
#'   default.
#' @param announce Print a one-line summary of the selection.
#'
#' @return A list with `selected_variables` (the sorted variable names),
#'   `selected_survey_questions`, the matching rows of `config$variables`
#'   (`variables`), and `file_map_selected`: one row per location, with the
#'   variables to read from it. Pass the whole list to
#'   [prepare_selected_series()].
#' @export
#' @examples
#' cfg <- build_analysis_config(
#'   example_inputs$variables, example_inputs$survey_questions,
#'   example_inputs$locations
#' )
#'
#' # Every variable linked to question SC6
#' select_analysis_variables(
#'   cfg,
#'   selected_survey_questions = "SC6", announce = FALSE
#' )$selected_variables
#'
#' # One variable, chosen by name
#' select_analysis_variables(
#'   cfg,
#'   selected_variables = "meananomanntemp", announce = FALSE
#' )$selected_variables
select_analysis_variables <- function(config,
                                      selected_survey_questions = NULL,
                                      selected_variables = NULL,
                                      location_ids = NULL,
                                      announce = TRUE) {
  variables <- config$variables
  if (!is.null(selected_survey_questions) && !is.null(selected_variables)) {
    stop("Choose variables either by survey question or by name, not both.", call. = FALSE)
  }
  if (!is.null(selected_variables)) {
    selected_variables <- unique(trimws(as.character(selected_variables)))
    unknown <- setdiff(selected_variables, variables$Variable)
    if (length(unknown) > 0) {
      stop("These selected_variables are not in the `variables` table: ",
        paste(unknown, collapse = ", "),
        call. = FALSE
      )
    }
    variables <- variables[variables$Variable %in% selected_variables, , drop = FALSE]
  } else if (!is.null(selected_survey_questions)) {
    variables <- variables[variables$SurveyQuestions %in% selected_survey_questions, , drop = FALSE]
    if (nrow(variables) < 1) {
      stop("No variables are linked to the selected survey questions: ",
        paste(selected_survey_questions, collapse = ", "),
        call. = FALSE
      )
    }
  }

  file_map <- config$file_map
  if (!is.null(location_ids)) {
    unknown <- setdiff(location_ids, file_map$LocationID)
    if (length(unknown) > 0) {
      stop("Unknown location_ids: ", paste(unknown, collapse = ", "), call. = FALSE)
    }
    file_map <- file_map[file_map$LocationID %in% location_ids, , drop = FALSE]
  }
  variable_lookup <- dplyr::select(variables, "Variable", "Source")
  file_map_selected <- purrr::map_dfr(seq_len(nrow(file_map)), function(i) {
    keep_vars <- intersect(file_map$Variables[[i]], variable_lookup$Variable)
    if (length(keep_vars) < 1) {
      return(NULL)
    }
    file_map[i, ] |>
      dplyr::mutate(
        Variables = list(keep_vars),
        VariableMetadata = list(variable_lookup[variable_lookup$Variable %in% keep_vars, , drop = FALSE])
      )
  })

  selected_survey_questions <- sort(unique(variables$SurveyQuestions))
  selected_variables <- sort(unique(variables$Variable))
  if (isTRUE(announce)) {
    message(
      "Variables selected: ", length(selected_variables),
      " | survey questions: ", paste(selected_survey_questions, collapse = ", "),
      " | locations: ", nrow(file_map_selected)
    )
  }

  list(
    selected_variables = selected_variables,
    selected_survey_questions = selected_survey_questions,
    variables = variables,
    file_map_selected = file_map_selected
  )
}

#' Read one location's annual values
#'
#' Reads a location's annual CSV file and returns the requested variables in
#' long format, one row per variable and year. The file must have a year
#' column (named by `year_column`) and one column per variable, named as in
#' the `Variable` column of your `variables` table. [prepare_selected_series()]
#' calls this function for each location.
#'
#' @param filename Path to the CSV file.
#' @param variable_metadata A data frame with one row per variable to read
#'   and columns `Variable` and (optionally) `Source`.
#' @param region Region name to store with the values.
#' @param location_id Location identifier to store with the values.
#' @param years Years to keep.
#' @param year_column Name of the year column, for example `"wateryear"` or
#'   `"year"`.
#'
#' @return A tibble with the year column and `Variable`, `value`, `Source`,
#'   `Region`, and `LocationID`.
#' @export
#' @examples
#' # A small annual file with one variable
#' csv <- tempfile(fileext = ".csv")
#' write.csv(data.frame(wateryear = 2001:2010, tmean = 1:10), csv, row.names = FALSE)
#'
#' read_annual_metrics(
#'   csv, data.frame(Variable = "tmean"),
#'   region = "Example County", years = 2001:2010
#' )
read_annual_metrics <- function(filename, variable_metadata, region, location_id = region, years,
                                year_column = "wateryear") {
  check_columns(variable_metadata, "Variable", "variable_metadata")
  variable_metadata <- standardise_variable_metadata(variable_metadata)
  message("Reading annual values for ", region, ": ", filename)
  df <- utils::read.csv(filename, stringsAsFactors = FALSE, check.names = FALSE)
  if (!year_column %in% names(df)) {
    stop("Missing year column '", year_column, "' in: ", filename, call. = FALSE)
  }
  missing_vars <- setdiff(variable_metadata$Variable, names(df))
  if (length(missing_vars) > 0) {
    stop("Missing expected variables in ", basename(filename), ": ", paste(missing_vars, collapse = ", "), call. = FALSE)
  }

  df |>
    dplyr::select(dplyr::all_of(c(year_column, variable_metadata$Variable))) |>
    dplyr::filter(.data[[year_column]] %in% years) |>
    dplyr::arrange(.data[[year_column]]) |>
    tidyr::pivot_longer(cols = -dplyr::all_of(year_column), names_to = "Variable", values_to = "value") |>
    dplyr::left_join(variable_metadata, by = "Variable") |>
    dplyr::mutate(Region = region, LocationID = location_id)
}

standardise_variable_metadata <- function(variable_metadata) {
  variable_metadata <- tibble::as_tibble(variable_metadata)
  if (!"Source" %in% names(variable_metadata)) variable_metadata$Source <- ""
  variable_metadata <- variable_metadata |>
    dplyr::mutate(Source = ifelse(is.na(.data$Source), "", as.character(.data$Source))) |>
    dplyr::distinct(.data$Variable, .data$Source)
  if (anyDuplicated(variable_metadata$Variable)) {
    stop("variable_metadata must contain one row per variable", call. = FALSE)
  }
  variable_metadata
}

#' Read the selected variables and set the common final year
#'
#' Collects the annual values of the selected variables at the selected
#' locations, drops missing values, and sets the year that every trend window
#' ends in. That common final year is the earliest of the series' last
#' observed years, capped at `final_year_target`, so all series share one
#' endpoint. Missing years inside a series are not filled.
#'
#' The values come either from one annual CSV file per location (in
#' `input_dir`, named by the `FileName` column of `locations`), or from a
#' data frame you already have (`annual_data`).
#'
#' @param selection The result of [select_analysis_variables()].
#' @param input_dir Folder containing the annual CSV files. Not needed when
#'   `annual_data` is given.
#' @param final_year_target Latest final year allowed.
#' @param start_years Years in which trend windows may start. Start years
#'   after the final year are dropped.
#' @param years Years to use.
#' @param year_column Name of the year column, for example `"wateryear"` or
#'   `"year"`.
#' @param annual_data Optional data frame in long format, used instead of
#'   reading files, with columns `LocationID`, `Variable`, the year column,
#'   and `value`.
#' @param variable_time_series_limits Optional fixed y-axis limits for the
#'   time-series figures: a data frame with columns `Variable`, `ymin`, and
#'   `ymax`. Variables not listed get limits from their data.
#'
#' @return A list with:
#'   * `series_long`: all values, one row per location, variable, and year;
#'   * `combo_df`: one row per series (location and variable) to analyse;
#'   * `final_year`: the common final year;
#'   * `start_years_use`: the window start years that will be analysed;
#'   * `year_column`: the name of the year column;
#'   * `variable_time_series_limits`: y-axis limits for every variable.
#' @export
#' @examples
#' cfg <- build_analysis_config(
#'   example_inputs$variables, example_inputs$survey_questions,
#'   example_inputs$locations
#' )
#' sel <- select_analysis_variables(cfg, announce = FALSE)
#'
#' # From files: write the example values as the location's annual CSV file
#' dir <- tempfile()
#' dir.create(dir)
#' write.csv(example_inputs$annual_metrics,
#'   file.path(dir, "ExampleAnnualMetrics.csv"),
#'   row.names = FALSE
#' )
#' prep <- prepare_selected_series(
#'   sel, dir,
#'   final_year_target = 2025,
#'   start_years = 1952:2011, # windows 1952-2025, 1953-2025, ..., 2011-2025
#'   years = 1952:2025
#' )
#' prep$combo_df # the series to analyse
#' prep$final_year
#'
#' # From a data frame in long format
#' long <- tidyr::pivot_longer(example_inputs$annual_metrics, -"wateryear",
#'   names_to = "Variable", values_to = "value"
#' )
#' long$LocationID <- "EX_COUNTY"
#' prep2 <- prepare_selected_series(sel,
#'   final_year_target = 2025, start_years = 1952:2011,
#'   years = 1952:2025, annual_data = long
#' )
#' identical(prep$series_long$value, prep2$series_long$value)
prepare_selected_series <- function(selection,
                                    input_dir = NULL,
                                    final_year_target,
                                    start_years,
                                    years,
                                    year_column = "wateryear",
                                    annual_data = NULL,
                                    variable_time_series_limits = NULL) {
  file_map_selected <- selection$file_map_selected
  series_long <- purrr::map_dfr(seq_len(nrow(file_map_selected)), function(i) {
    if (is.null(annual_data)) {
      if (is.null(input_dir)) stop("Give input_dir (folder of annual CSV files) or annual_data.", call. = FALSE)
      read_annual_metrics(
        filename = file.path(input_dir, file_map_selected$FileName[i]),
        variable_metadata = file_map_selected$VariableMetadata[[i]],
        region = file_map_selected$Region[i],
        location_id = file_map_selected$LocationID[i],
        years = years,
        year_column = year_column
      )
    } else {
      long_series_for_location(
        annual_data, file_map_selected$VariableMetadata[[i]],
        region = file_map_selected$Region[i],
        location_id = file_map_selected$LocationID[i],
        years = years, year_column = year_column
      )
    }
  }) |>
    dplyr::filter(!is.na(.data$value))

  duplicate_keys <- series_long |>
    dplyr::count(.data$LocationID, .data$Variable, .data[[year_column]], name = "n") |>
    dplyr::filter(.data$n > 1)
  if (nrow(duplicate_keys) > 0) {
    stop("Some location, variable, and year combinations appear more than once in the annual data.", call. = FALSE)
  }

  if (is.null(variable_time_series_limits)) {
    variable_time_series_limits <- tibble::tibble(Variable = character(), ymin = numeric(), ymax = numeric())
  }
  variable_time_series_limits <- complete_time_series_limits(series_long, variable_time_series_limits)
  combo_df <- series_long |>
    dplyr::distinct(.data$Region, .data$Source, .data$Variable) |>
    dplyr::arrange(.data$Variable, .data$Region)
  final_year <- series_long |>
    dplyr::group_by(.data$Region, .data$Source, .data$Variable) |>
    dplyr::summarize(max_year = max(.data[[year_column]], na.rm = TRUE), .groups = "drop") |>
    dplyr::summarize(final_year = min(.data$max_year, na.rm = TRUE)) |>
    dplyr::pull(.data$final_year)
  final_year <- min(final_year, final_year_target)

  list(
    series_long = series_long,
    variable_time_series_limits = variable_time_series_limits,
    combo_df = combo_df,
    final_year = final_year,
    start_years_use = start_years[start_years <= final_year],
    year_column = year_column
  )
}

long_series_for_location <- function(annual_data, variable_metadata, region, location_id, years, year_column) {
  check_columns(annual_data, c("LocationID", "Variable", year_column, "value"), "annual_data")
  variable_metadata <- standardise_variable_metadata(variable_metadata)
  rows <- annual_data[annual_data$LocationID == location_id & annual_data$Variable %in% variable_metadata$Variable, , drop = FALSE]
  missing_vars <- setdiff(variable_metadata$Variable, rows$Variable)
  if (length(missing_vars) > 0) {
    stop("annual_data has no values for location ", location_id, " and variables: ",
      paste(missing_vars, collapse = ", "),
      call. = FALSE
    )
  }
  tibble::as_tibble(rows) |>
    dplyr::select(dplyr::all_of(c(year_column, "Variable", "value"))) |>
    dplyr::filter(.data[[year_column]] %in% years) |>
    dplyr::arrange(.data[[year_column]], match(.data$Variable, variable_metadata$Variable)) |>
    dplyr::left_join(variable_metadata, by = "Variable") |>
    dplyr::mutate(Region = region, LocationID = location_id)
}

valid_limit_pair <- function(lim) {
  !is.null(lim) && length(lim) == 2 && all(is.finite(as.numeric(lim)))
}

lookup_variable_time_series_limits <- function(varname, variable_time_series_limits) {
  if (is.null(variable_time_series_limits) || nrow(variable_time_series_limits) < 1) {
    return(variable_time_series_limits[0, , drop = FALSE])
  }
  hit_idx <- match(as.character(varname)[1], variable_time_series_limits$Variable)
  if (is.na(hit_idx)) {
    return(variable_time_series_limits[0, , drop = FALSE])
  }
  variable_time_series_limits[hit_idx, , drop = FALSE]
}

complete_time_series_limits <- function(series_long, variable_time_series_limits) {
  computed_limits <- series_long |>
    dplyr::filter(is.finite(.data$value)) |>
    dplyr::group_by(.data$Variable) |>
    dplyr::summarize(
      ymin = {
        r <- range(.data$value, na.rm = TRUE)
        pad <- max(diff(r) * 0.06, 1)
        if (r[1] >= 0) max(0, r[1] - pad) else r[1] - pad
      },
      ymax = {
        r <- range(.data$value, na.rm = TRUE)
        pad <- max(diff(r) * 0.06, 1)
        r[2] + pad
      },
      .groups = "drop"
    )

  configured_limits <- purrr::map_dfr(unique(series_long$Variable), function(v) {
    lim_row <- lookup_variable_time_series_limits(v, variable_time_series_limits)
    if (nrow(lim_row) == 1) {
      tibble::tibble(Variable = v, ymin = lim_row$ymin[1], ymax = lim_row$ymax[1])
    } else {
      tibble::tibble(Variable = v, ymin = NA_real_, ymax = NA_real_)
    }
  })

  configured_limits |>
    dplyr::full_join(computed_limits, by = "Variable", suffix = c("", "_computed")) |>
    dplyr::transmute(
      Variable = .data$Variable,
      ymin = dplyr::if_else(is.finite(.data$ymin), .data$ymin, .data$ymin_computed),
      ymax = dplyr::if_else(is.finite(.data$ymax), .data$ymax, .data$ymax_computed)
    )
}

#' Categorise the trend of one window
#'
#' For one series and one window (for example 1976-2025), computes the
#' observed trends and places each on the category scale. The window's
#' trends are compared with the same window cut from each simulated no-trend
#' series (see [quantile_category()]). Observed and simulated trends are
#' first multiplied by the variable's `Direction`, so the categories follow
#' the survey scale. A Mann-Kendall significance category is also given.
#'
#' Most users call [analyze_instrumental_series()], which runs this function
#' for every window of a series.
#'
#' @param sub Data frame of the window's values, with the year column and
#'   `value`.
#' @param region,source,varname Location name, data source, and variable
#'   name, stored in the results.
#' @param period_label Window label, `"<start>-<end>"`.
#' @param sim_record_nt Matrix of simulated no-trend series covering the whole
#'   record, from [simulate_arima_trajectories()].
#' @param sim_record_years Years of the rows of `sim_record_nt`, used to cut
#'   out the window.
#' @param trend_methods Trend methods to compute; see [trend_estimate()].
#' @param survey_category_direction Named vector of `Direction` values, named
#'   by variable (`config$survey_category_direction`).
#' @param n_categories,neutral_categories The answer scale
#'   (`config$n_categories`, `config$neutral_categories`).
#' @param pvalue_thresholds Mann-Kendall p-value thresholds for the
#'   significance categories: with the defaults on a 1-7 scale, a decrease
#'   with p < 0.01 is Q1, p < 0.05 is Q2, p < 0.10 is Q3, and anything else
#'   is the neutral Q4 (increases mirror this with Q7, Q6, Q5). Give at least
#'   as many thresholds as there are categories on each side of the neutral
#'   ones.
#' @param year_column Name of the year column.
#'
#' @return `NULL` for windows shorter than six years. Otherwise a list with:
#'   * `summary_row`: a one-row data frame with the window, the variable's
#'     `direction`, the observed trend of each method (`trend_<method>`),
#'     the Mann-Kendall p-value (`mk_p_value`), the category of each trend
#'     method (`category_<method>`), and the Mann-Kendall significance
#'     category (`category_mk_pvalue`);
#'   * `obs_slope`, `obs_trends`, `obs_mk_p`: the observed values;
#'   * `sim_full_nt`, `sim_full_nt_by_method`: the simulated trends for the
#'     window (Sen slope, and all methods);
#'   * `summary_stats_text`: a text summary of the window's values.
#' @export
#' @examples
#' # A 40-year series with a slight upward drift
#' set.seed(1)
#' df <- data.frame(wateryear = 1971:2010, value = cumsum(rnorm(40, 0.05)))
#' df$t <- seq_len(nrow(df))
#'
#' # Fit the no-trend model to the whole series and simulate 100 series
#' fit <- fit_arima_safe(df, "no_trend")
#' sims <- simulate_arima_trajectories(fit, nrow(df), n_sims = 100)
#'
#' # Categorise the 1991-2010 window
#' res <- analyze_trend_window(
#'   df[df$wateryear >= 1991, ], "Example", "src", "meananomanntemp",
#'   "1991-2010", sims, df$wateryear,
#'   survey_category_direction = c(meananomanntemp = 1L)
#' )
#' res$summary_row[, c("period", "trend_sen_slope", "category_sen_slope", "category_mk_pvalue")]
analyze_trend_window <- function(sub,
                                 region,
                                 source,
                                 varname,
                                 period_label,
                                 sim_record_nt,
                                 sim_record_years = NULL,
                                 trend_methods = trend_methods_default,
                                 survey_category_direction,
                                 n_categories = 7,
                                 neutral_categories = NULL,
                                 pvalue_thresholds = c(0.01, 0.05, 0.10),
                                 year_column = "wateryear") {
  trend_methods <- normalize_trend_methods(trend_methods)
  sub <- dplyr::arrange(sub, .data[[year_column]])
  window_years <- sub[[year_column]]
  L <- nrow(sub)
  if (L < 6) {
    return(NULL)
  }

  obs_trends <- stats::setNames(
    vapply(
      trend_methods,
      function(method) trend_estimate(sub$value, trend_method = method, t = window_years),
      numeric(1)
    ),
    trend_methods
  )
  obs_slope <- if ("sen_slope" %in% names(obs_trends)) obs_trends[["sen_slope"]] else sen_slope_dec(sub$value)
  obs_mk_p <- mk_pval_safe(sub$value)
  category_direction <- survey_category_direction_for(varname, survey_category_direction)
  category_obs_trends <- obs_trends * category_direction
  mk_cat <- mk_category(obs_slope * category_direction, obs_mk_p,
    n_categories = n_categories, neutral_categories = neutral_categories,
    pvalue_thresholds = pvalue_thresholds
  )
  summary_stats_text <- format_window_summary_stats(sub$value)

  sim_full_nt_by_method <- simulated_window_trends_from_sims(
    sim_matrix = sim_record_nt,
    window_years = window_years,
    sim_years = sim_record_years,
    trend_methods = trend_methods
  )
  sim_full_nt <- if ("sen_slope" %in% names(sim_full_nt_by_method)) sim_full_nt_by_method$sen_slope else numeric()
  category_sim_full_nt_by_method <- lapply(sim_full_nt_by_method, function(x) x * category_direction)
  category_cats <- stats::setNames(
    vapply(
      trend_methods,
      function(method) {
        quantile_category(category_obs_trends[[method]], category_sim_full_nt_by_method[[method]], n_categories = n_categories)
      },
      character(1)
    ),
    trend_methods
  )

  id_summary <- data.frame(
    Region = region,
    Source = source,
    Variable = varname,
    period = period_label,
    start_year = as.integer(sub("-.*$", "", period_label)),
    end_year = as.integer(sub("^.*-", "", period_label)),
    window_length = L,
    direction = category_direction,
    stringsAsFactors = FALSE
  )
  trend_values <- as.data.frame(as.list(round(obs_trends, 4)), check.names = FALSE)
  names(trend_values) <- paste0("trend_", names(obs_trends))
  categories <- as.data.frame(as.list(category_cats), check.names = FALSE, stringsAsFactors = FALSE)
  names(categories) <- paste0("category_", names(category_cats))

  list(
    summary_row = cbind(
      id_summary,
      trend_values,
      data.frame(mk_p_value = round(obs_mk_p, 4)),
      categories,
      data.frame(category_mk_pvalue = mk_cat, stringsAsFactors = FALSE)
    ),
    obs_slope = obs_slope,
    obs_trends = obs_trends,
    obs_mk_p = obs_mk_p,
    summary_stats_text = summary_stats_text,
    sim_full_nt = sim_full_nt,
    sim_full_nt_by_method = sim_full_nt_by_method
  )
}

#' Categorise the trends of one series over all windows
#'
#' For one location and variable, the function:
#'
#' 1. fits an ARIMA model without deterministic drift to the whole record
#'    ([fit_arima_safe()]);
#' 2. simulates `n_sims` full-record trajectories under the fitted null model
#'    ([simulate_arima_trajectories()]);
#' 3. for every window from a start year to `final_year`, places the observed
#'    trends among the simulated ones ([analyze_trend_window()]).
#'
#' The random seed is derived from the series identity
#' ([seed_for_series()]), so results do not depend on the order in which
#' series are run, serially or in parallel. The function sets the random seed
#' as a side effect.
#'
#' @param series_long The element `series_long` from
#'   [prepare_selected_series()], or your own data frame in the same layout:
#'   columns `Region`, `Source` (optional), `Variable`, the year column, and
#'   `value`.
#' @param region,source,varname The series to analyse: location name, data
#'   source (`""` when there is none), and variable name (one row of
#'   `combo_df`).
#' @param final_year The year every window ends in.
#' @param start_years The years windows start in. Windows with fewer than six
#'   observed years are skipped. A start year before the series' first
#'   observation gives a window holding all available years, labelled with
#'   the requested start year.
#' @param n_sims Number of simulated series. Smaller values run faster but
#'   give coarser categories.
#' @param boot_method How the random noise of the simulations is drawn:
#'   `"gaussian"` (normal noise with the model's variance) or `"residual"`
#'   (resampled from the model's residuals).
#' @param base_seed Number combined with the series identity to form the
#'   random seed.
#' @param trend_methods Trend methods to compute; see [trend_estimate()].
#' @param survey_category_direction `config$survey_category_direction`.
#' @param n_categories,neutral_categories The answer scale
#'   (`config$n_categories`, `config$neutral_categories`).
#' @param pvalue_thresholds Mann-Kendall p-value thresholds; see
#'   [analyze_trend_window()].
#' @param year_column Name of the year column.
#'
#' @return A list for the series with:
#'   * `Region`, `Source`, `Variable`: the series identity;
#'   * `skipped`: `TRUE` (with a `reason`) when the series has fewer than six
#'     years of data;
#'   * `summary_rows`: one row per window (combine them with
#'     [combine_instrumental_results()]);
#'   * `diagnostics`: one row describing the fitted ARIMA model (order,
#'     coefficients, and fit statistics);
#'   * `plot_jobs`: observed and simulated Sen slopes per window, for
#'     [plot_null_density()];
#'   * `windows`: the observed values of each window, for
#'     [plot_trend_timeseries()].
#' @export
#' @examples
#' # A 30-year series in the long format used by the package
#' set.seed(2)
#' series <- data.frame(
#'   Region = "Example", Source = "src", Variable = "meananomanntemp",
#'   wateryear = 1981:2010, value = cumsum(rnorm(30, 0.05))
#' )
#'
#' # Two windows, 1981-2010 and 1991-2010, with 50 simulated series
#' res <- analyze_instrumental_series(
#'   series, "Example", "src", "meananomanntemp",
#'   final_year = 2010, start_years = c(1981, 1991), n_sims = 50,
#'   survey_category_direction = c(meananomanntemp = 1L)
#' )
#' windows <- do.call(rbind, res$summary_rows)
#' windows[, c("period", "trend_sen_slope", "category_sen_slope")]
#' res$diagnostics
analyze_instrumental_series <- function(series_long,
                                        region,
                                        source,
                                        varname,
                                        final_year,
                                        start_years,
                                        n_sims = 5000,
                                        boot_method = c("gaussian", "residual"),
                                        base_seed = 2025,
                                        trend_methods = trend_methods_default,
                                        survey_category_direction,
                                        n_categories = 7,
                                        neutral_categories = NULL,
                                        pvalue_thresholds = c(0.01, 0.05, 0.10),
                                        year_column = "wateryear") {
  boot_method <- match.arg(boot_method)
  trend_methods <- normalize_trend_methods(trend_methods)
  if (!"Source" %in% names(series_long)) series_long$Source <- ""
  series_long$Source[is.na(series_long$Source)] <- ""
  if (is.null(source) || is.na(source)) source <- ""
  var_df <- series_long |>
    dplyr::filter(
      .data$Region == .env$region,
      .data$Source == .env$source,
      .data$Variable == .env$varname,
      .data[[year_column]] <= .env$final_year
    ) |>
    dplyr::arrange(.data[[year_column]]) |>
    dplyr::mutate(t = seq_len(dplyr::n()))

  out <- list(
    Region = region,
    Source = source,
    Variable = varname,
    year_column = year_column,
    skipped = FALSE,
    summary_rows = list(),
    diagnostics = NULL,
    plot_jobs = list(),
    windows = list()
  )
  if (nrow(var_df) < 6) {
    out$skipped <- TRUE
    out$reason <- "fewer than 6 observations"
    return(out)
  }

  full_fit_nt <- fit_arima_safe(var_df, model_key = "no_trend")
  diag <- extract_arima_diagnostics(full_fit_nt)
  out$diagnostics <- data.frame(
    Region = region,
    Source = source,
    Variable = varname,
    n_years = nrow(var_df),
    arima_order = diag$order,
    drift = round(diag$drift, 6),
    trend = round(diag$trend, 6),
    mean = round(diag$mean, 6),
    intercept = round(diag$intercept, 6),
    sigma = round(diag$sigma, 6),
    AIC = round(diag$AIC, 3),
    AICc = round(diag$AICc, 3),
    BIC = round(diag$BIC, 3),
    stringsAsFactors = FALSE
  )
  set.seed(seed_for_series(
    region = region,
    source = source,
    varname = varname,
    model_key = "full_record_no_trend",
    base_seed = base_seed
  ))
  sim_full_record_nt <- simulate_arima_trajectories(
    fit = full_fit_nt,
    n_obs = nrow(var_df),
    n_sims = n_sims,
    boot_method = boot_method
  )
  full_record_years <- var_df[[year_column]]

  for (start_year in start_years) {
    period_label <- paste0(start_year, "-", final_year)
    sub <- var_df |>
      dplyr::filter(.data[[year_column]] >= .env$start_year, .data[[year_column]] <= .env$final_year) |>
      dplyr::arrange(.data[[year_column]])
    if (nrow(sub) < 6) next

    result <- analyze_trend_window(
      sub = sub,
      region = region,
      source = source,
      varname = varname,
      period_label = period_label,
      sim_record_nt = sim_full_record_nt,
      sim_record_years = full_record_years,
      trend_methods = trend_methods,
      survey_category_direction = survey_category_direction,
      n_categories = n_categories,
      neutral_categories = neutral_categories,
      pvalue_thresholds = pvalue_thresholds,
      year_column = year_column
    )
    if (is.null(result)) next

    out$summary_rows[[length(out$summary_rows) + 1L]] <- result$summary_row
    out$plot_jobs[[length(out$plot_jobs) + 1L]] <- list(
      Region = region,
      Source = source,
      Variable = varname,
      period = period_label,
      obs_slope = result$obs_slope,
      sim_slopes = result$sim_full_nt,
      summary_stats_text = result$summary_stats_text
    )
    out$windows[[period_label]] <- sub
  }
  out
}

#' Combine the results of several series into tables
#'
#' Stacks the per-window results of every analysed series into tables.
#' `summary_df` is the input to [compare_perception()].
#'
#' @param job_results A list of results from [analyze_instrumental_series()],
#'   for example the output of [run_series_jobs()].
#'
#' @return A list of tables:
#'   * `summary_df`: one row per series and window, sorted by variable,
#'     location, and start year, with columns `Region`, `Source`, `Variable`,
#'     `period`, `start_year`, `end_year`, `window_length`, `direction`, the
#'     observed trends (`trend_<method>`, slopes per decade), `mk_p_value`,
#'     the categories of each trend method (`category_<method>`), and the
#'     Mann-Kendall significance category (`category_mk_pvalue`);
#'   * `diagnostics_df`: one row per series describing its fitted ARIMA
#'     model;
#'   * `plot_jobs_df`: observed Sen slope and simulated Sen slopes (list
#'     column `sim_slopes`) for each window.
#' @export
#' @examples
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
#'
#' # With several series, pass the list of all their results.
#' tabs <- combine_instrumental_results(list(res))
#' names(tabs)
#' tabs$summary_df[, c("Variable", "period", "trend_sen_slope", "category_sen_slope")]
combine_instrumental_results <- function(job_results) {
  summary_rows <- unlist(lapply(job_results, function(x) x$summary_rows), recursive = FALSE)
  plot_jobs <- unlist(lapply(job_results, function(x) x$plot_jobs), recursive = FALSE)
  if (length(summary_rows) < 1) {
    stop("No windows were analysed: every series was skipped (fewer than six years of data).")
  }

  summary_df <- dplyr::bind_rows(summary_rows) |>
    dplyr::arrange(.data$Variable, .data$Region, .data$start_year)
  diagnostics_df <- dplyr::bind_rows(lapply(job_results, function(x) x$diagnostics)) |>
    dplyr::arrange(.data$Variable, .data$Region)
  plot_jobs_df <- dplyr::bind_rows(lapply(plot_jobs, function(job) {
    tibble::tibble(
      Region = job$Region,
      Source = job$Source,
      Variable = job$Variable,
      period = job$period,
      obs_slope = job$obs_slope,
      sim_slopes = list(job$sim_slopes),
      summary_stats_text = job$summary_stats_text
    )
  }))

  list(
    summary_df = summary_df,
    diagnostics_df = diagnostics_df,
    plot_jobs_df = plot_jobs_df
  )
}

#' Run an analysis for every series, optionally in parallel
#'
#' Calls `fun` once for each row of `combo_df`, passing that row as a
#' one-row data frame, and returns the results as a list. The rows are
#' shared among `parallel_workers` background R sessions (at most one per
#' row); each session runs `worker_setup` and receives copies of the objects
#' listed in `export`. With `parallel_workers = 1`, or when there is only one
#' row (for example a single variable at a single location), the jobs run
#' one after another in the current session and no background sessions are
#' started. When `fun` calls [analyze_instrumental_series()], per-series
#' seeds make simulation draws independent of worker count for fixed inputs,
#' settings, and software versions. Other functions must manage their own
#' random seeds.
#'
#' @param combo_df A data frame with one row per job, usually `combo_df`
#'   from [prepare_selected_series()].
#' @param fun A function taking one row and returning that job's result,
#'   usually a call to [analyze_instrumental_series()].
#' @param parallel_workers Number of background R sessions (default 4). Use
#'   `1` to run without parallel sessions. More workers than available cores
#'   ([parallel::detectCores()]) can increase overhead and memory use.
#' @param export A named list of objects that `fun` uses and that the
#'   background sessions need, for example
#'   `list(prep = prep, cfg = cfg)`. Not needed when the jobs run in the
#'   current session.
#' @param worker_setup Optional function with no arguments, run once in each
#'   background session before the jobs, for example to load a development
#'   copy of the package with `pkgload::load_all()` or to source helper
#'   files. By default each session runs `library(perceptdelta)`, which
#'   requires the package to be installed.
#'
#' @return A list with one result per row of `combo_df`, in the same order.
#' @export
#' @examples
#' jobs <- data.frame(x = 1:3)
#' run_series_jobs(jobs, function(row) row$x^2, parallel_workers = 1)
#'
#' # Typical use (see vignette("observed-perception")):
#' # results <- run_series_jobs(prep$combo_df, function(row) {
#' #   analyze_instrumental_series(prep$series_long, row$Region, row$Source,
#' #     row$Variable, final_year = prep$final_year,
#' #     start_years = prep$start_years_use,
#' #     survey_category_direction = cfg$survey_category_direction)
#' # }, parallel_workers = 4, export = list(prep = prep, cfg = cfg))
run_series_jobs <- function(combo_df, fun, parallel_workers = 4L, export = list(),
                            worker_setup = NULL) {
  if (length(parallel_workers) != 1 || is.na(parallel_workers) || parallel_workers < 1) {
    stop("`parallel_workers` must be a single number of at least 1.", call. = FALSE)
  }
  if (!is.null(worker_setup) && !is.function(worker_setup)) {
    stop("`worker_setup` must be a function with no arguments, or NULL.", call. = FALSE)
  }
  combo_jobs <- split(combo_df, seq_len(nrow(combo_df)))
  n_workers <- min(as.integer(parallel_workers), length(combo_jobs))
  if (n_workers <= 1) {
    return(lapply(combo_jobs, fun))
  }
  message("Analysing ", length(combo_jobs), " series in ", n_workers, " parallel R sessions")
  cl <- parallel::makeCluster(n_workers)
  on.exit(parallel::stopCluster(cl), add = TRUE)
  if (is.null(worker_setup)) {
    parallel::clusterEvalQ(cl, suppressPackageStartupMessages(library(perceptdelta)))
  } else {
    parallel::clusterCall(cl, worker_setup)
  }
  if (length(export) > 0) {
    export_env <- list2env(export)
    parallel::clusterExport(cl, names(export), envir = export_env)
  }
  parallel::parLapply(cl, combo_jobs, fun)
}
