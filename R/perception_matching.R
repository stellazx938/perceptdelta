#' Clean survey answers into category numbers
#'
#' Converts answers stored as numbers or text into whole numbers from 1 to
#' `n_categories`. Values such as `5`, `"5"`, `" 5 "`, and `"Q5"` all become `5`.
#' Conversion uses `as.integer()`, so fractional numeric values are truncated
#' towards zero before the range check. Non-numeric, missing, and out-of-range
#' values become `NA` and are excluded from comparisons.
#'
#' @param x Survey answers or category labels.
#' @param n_categories Number of answer categories.
#'
#' @return Whole numbers from 1 to `n_categories`, or `NA`, one per value of `x`.
#' @export
#' @examples
#' to_int_category(c("1", " 5 ", "Q3", "9", "Don't know", NA))
#' to_int_category(c("5", "6"), n_categories = 5) # 6 is not on a 1-5 scale
to_int_category <- function(x, n_categories = 7) {
  xi <- suppressWarnings(as.integer(sub("^Q", "", toupper(trimws(x)))))
  xi <- as.integer(round(xi))
  xi[!(xi %in% seq_len(n_categories))] <- NA_integer_
  xi
}

#' Prepare the survey answers for one location
#'
#' Selects respondents for a location and derives a desired window from
#' their local duration. Its start year is `final_year - duration_years + 1`
#' (2001 for a duration of 25 years and final year 2025). This start year is
#' subsequently matched to an available instrumental window by
#' [pick_measured_with_matched_start()].
#'
#' Respondents belong to the location when they are in the same state, and,
#' for locations with `SurveyMatchMode = "state_county"`, also in the same
#' county; names are compared ignoring case and surrounding spaces. Answers
#' are cleaned with [to_int_category()]. Respondents without a duration are
#' dropped, with a message reporting how many, as are respondents whose start
#' year would fall after `final_year` (durations below 1 year). Fractional
#' durations are truncated to whole years.
#'
#' @param survey A data frame of survey responses, one row per respondent.
#' @param location One row of `config$locations`.
#' @param response_columns Names of the answer columns to keep.
#' @param final_year The year the instrumental trend periods end in.
#' @param survey_columns `config$survey_columns`: the names of the
#'   respondent identifier, state, county, and duration columns.
#' @param n_categories Number of answer categories.
#'
#' @return A tibble with one row per kept respondent: `SurveyRow` (row
#'   number in `survey`), `SurveyID`, `SurveyState`, `SurveyCounty`,
#'   `duration_years`, the cleaned answer columns, `desired_start`, and
#'   `desired_end` (the final year).
#' @export
#' @examples
#' cfg <- build_analysis_config(
#'   example_inputs$variables, example_inputs$survey_questions,
#'   example_inputs$locations
#' )
#' resp <- prepare_survey_responses(
#'   example_inputs$survey, cfg$locations[1, ], "h1_mag",
#'   final_year = 2025, survey_columns = cfg$survey_columns
#' )
#'
#' head(resp[, c("SurveyID", "duration_years", "h1_mag", "desired_start")])
prepare_survey_responses <- function(survey, location, response_columns, final_year, survey_columns, n_categories = 7) {
  required <- c(
    survey_columns$id_column, survey_columns$state_column,
    survey_columns$county_column, survey_columns$duration_column
  )
  missing_columns <- setdiff(c(required, response_columns), names(survey))
  if (length(missing_columns) > 0) {
    stop("Survey data missing configured columns: ", paste(missing_columns, collapse = ", "), call. = FALSE)
  }

  normalize_location_text <- function(x) tolower(trimws(as.character(x)))
  keep_location <- normalize_location_text(survey[[survey_columns$state_column]]) ==
    normalize_location_text(location$State[[1]])
  if (identical(location$SurveyMatchMode[[1]], "state_county")) {
    keep_location <- keep_location &
      normalize_location_text(survey[[survey_columns$county_column]]) == normalize_location_text(location$County[[1]])
  } else if (!identical(location$SurveyMatchMode[[1]], "state")) {
    stop("Unsupported SurveyMatchMode: ", location$SurveyMatchMode[[1]], call. = FALSE)
  }
  survey_row <- seq_len(nrow(survey))
  keep <- !is.na(keep_location) & keep_location
  surv_location <- survey[keep, , drop = FALSE]
  survey_row <- survey_row[keep]

  duration_values <- suppressWarnings(as.numeric(surv_location[[survey_columns$duration_column]]))
  missing_duration_n <- sum(is.na(duration_values))
  if (missing_duration_n > 0) {
    message(
      "Dropping ", missing_duration_n, " survey rows with missing ",
      survey_columns$duration_column, " for ", location$LocationID[[1]], "."
    )
  }

  out <- tibble::tibble(
    SurveyRow = survey_row,
    SurveyID = as.character(surv_location[[survey_columns$id_column]]),
    SurveyState = as.character(surv_location[[survey_columns$state_column]]),
    SurveyCounty = as.character(surv_location[[survey_columns$county_column]]),
    duration_years = as.integer(duration_values)
  )
  for (column in response_columns) {
    out[[column]] <- to_int_category(surv_location[[column]], n_categories = n_categories)
  }
  out |>
    dplyr::mutate(
      desired_start = as.integer(round(final_year - .data$duration_years + 1)),
      desired_end = as.integer(final_year)
    ) |>
    dplyr::filter(!is.na(.data$duration_years), .data$desired_start <= final_year)
}

#' Give each respondent the instrumental category of their period
#'
#' For each respondent, finds the instrumental trend window that starts in
#' the respondent's start year (`desired_start`) and ends in `desired_end`,
#' and returns its category. When no window starts in exactly that year,
#' the closest earlier start year is used. If the respondent's start year
#' is before all windows, the earliest window is used. A respondent whose
#' start year is more than `max_start_year_gap` years from the chosen window
#' gets no match.
#'
#' @param i_var_df A data frame of one variable's windows with columns
#'   `start_year`, `end_year`, and `measured_cat` (the instrumental category
#'   number).
#' @param desired_start_vec The respondents' start years.
#' @param desired_end The year the windows end in.
#' @param max_start_year_gap Largest allowed difference, in years, between a
#'   respondent's start year and the start year of the window used. `0`
#'   allows exact matches only. `Inf` (the default) imposes no gap limit:
#'   it uses the latest earlier start, or the earliest available start when
#'   the desired start precedes every window.
#'
#' @return A tibble with one row per respondent, in the input order:
#'   `desired_start`, `matched_start_year` (start year of the window used),
#'   and `measured_cat` (its category). Both are `NA` when there is no match.
#' @export
#' @examples
#' # Windows starting in 1990, 1995, and 2000, all ending in 2025
#' windows <- data.frame(start_year = c(1990, 1995, 2000), end_year = 2025, measured_cat = c(5, 6, 7))
#' start_years <- c(1985, 1990, 1997, 2010)
#'
#' # Earlier start, or earliest available: 1985 -> 1990, 1997 -> 1995, 2010 -> 2000
#' pick_measured_with_matched_start(windows, start_years, 2025)
#'
#' # Exact matches only: only the respondent starting in 1990 is matched
#' pick_measured_with_matched_start(windows, start_years, 2025, max_start_year_gap = 0)
pick_measured_with_matched_start <- function(i_var_df, desired_start_vec, desired_end = 2025,
                                             max_start_year_gap = Inf) {
  if (length(max_start_year_gap) != 1 || is.na(max_start_year_gap) || max_start_year_gap < 0) {
    stop("max_start_year_gap must be one non-negative number, or Inf.")
  }
  i_end <- i_var_df |>
    dplyr::filter(.data$end_year == desired_end, !is.na(.data$start_year), !is.na(.data$measured_cat))
  out <- tibble::tibble(
    desired_start = as.integer(desired_start_vec),
    matched_start_year = rep(NA_integer_, length(desired_start_vec)),
    measured_cat = rep(NA_integer_, length(desired_start_vec))
  )
  if (nrow(i_end) == 0) {
    return(out)
  }

  i_end <- dplyr::arrange(i_end, .data$start_year)
  starts <- i_end$start_year
  cats <- i_end$measured_cat

  idx_exact <- match(desired_start_vec, starts)
  exact_ok <- which(!is.na(idx_exact))
  out$matched_start_year[exact_ok] <- starts[idx_exact[exact_ok]]
  out$measured_cat[exact_ok] <- cats[idx_exact[exact_ok]]

  missing <- which(is.na(idx_exact) & !is.na(desired_start_vec))
  if (length(missing) > 0 && max_start_year_gap > 0) {
    fi <- findInterval(desired_start_vec[missing], starts)
    idx <- ifelse(fi == 0, 1L, fi)
    ok_gap <- abs(desired_start_vec[missing] - starts[idx]) <= max_start_year_gap
    out$matched_start_year[missing[ok_gap]] <- starts[idx[ok_gap]]
    out$measured_cat[missing[ok_gap]] <- cats[idx[ok_gap]]
  }
  out
}

#' Pair each respondent's answer with their instrumental category
#'
#' Puts each respondent's answer (the perceived category) next to the
#' instrumental category of their period. Respondents without a valid answer
#' or without a matched window are dropped. The paired categories can be
#' used to calculate `delta = perceived - measured`; this function does not
#' add a delta column. A positive delta means the perceived category is
#' higher on the oriented survey scale than the instrumental category.
#'
#' @param perceived_vec The respondents' answers (category numbers), one per
#'   respondent.
#' @param match_df The result of [pick_measured_with_matched_start()] for the
#'   same respondents, in the same order.
#' @param n_categories Number of answer categories.
#' @param respondent_df Optional data frame of respondent details (same row
#'   order), such as identifiers, to keep in the result.
#'
#' @return A tibble with one row per complete pair: any respondent columns,
#'   `desired_start`, `matched_start_year`, `measured` (instrumental
#'   category), and `perceived` (answer).
#' @export
#' @examples
#' windows <- data.frame(start_year = 1990:2000, end_year = 2025, measured_cat = 6)
#' m <- pick_measured_with_matched_start(windows, c(1991, 1999, NA), 2025)
#'
#' # The third respondent has no start year, so only two pairs remain
#' pairs <- make_matched_pair_df(c(7, 4, 5), m)
#' pairs
#' pairs$perceived - pairs$measured # each respondent's delta
make_matched_pair_df <- function(perceived_vec, match_df, n_categories = 7, respondent_df = NULL) {
  paired_df <- tibble::tibble(
    desired_start = match_df$desired_start,
    matched_start_year = match_df$matched_start_year,
    measured = match_df$measured_cat,
    perceived = perceived_vec
  )
  if (!is.null(respondent_df)) {
    if (nrow(respondent_df) != nrow(paired_df)) {
      stop("respondent_df must have the same number of rows as perceived_vec and match_df")
    }
    duplicate_columns <- intersect(names(respondent_df), names(paired_df))
    if (length(duplicate_columns) > 0) {
      stop("respondent_df duplicates matched-pair columns: ", paste(duplicate_columns, collapse = ", "))
    }
    paired_df <- dplyr::bind_cols(respondent_df, paired_df)
  }
  paired_df |>
    dplyr::filter(
      !is.na(.data$matched_start_year),
      !is.na(.data$measured), .data$measured %in% seq_len(n_categories),
      !is.na(.data$perceived), .data$perceived %in% seq_len(n_categories)
    )
}

#' Group start years into blocks of several years
#'
#' Assigns each respondent's matched start year to a block of
#' `window_width` consecutive years. Blocks are counted from `anchor_year`:
#' with width 3 and anchor 1950, the blocks are 1950-1952, 1953-1955, and so
#' on, so 2011 falls in `"2010-2012"`. The `"equal_start_window"` weighting
#' method gives each block equal weight. This is useful when single start
#' years have very few respondents.
#'
#' @param paired_df Matched pairs from [make_matched_pair_df()].
#' @param start_col Name of the column holding the matched start year.
#' @param window_width Number of years per block.
#' @param anchor_year A year at which a block begins.
#'
#' @return `paired_df` with three added columns: `matched_start_window_start`
#'   and `matched_start_window_end` (first and last year of the block) and
#'   `matched_start_group` (the block as text, for example `"2010-2012"`).
#' @export
#' @examples
#' add_start_window_group(data.frame(matched_start_year = c(2009, 2010, 2011, 2013)))
add_start_window_group <- function(paired_df, start_col = "matched_start_year",
                                   window_width = 3, anchor_year = 1950) {
  if (length(window_width) != 1 || is.na(window_width) || window_width < 1) {
    stop("window_width must be one positive number.")
  }
  if (length(anchor_year) != 1 || is.na(anchor_year)) {
    stop("anchor_year must be one non-missing year.")
  }
  window_width <- as.integer(window_width)
  anchor_year <- as.integer(anchor_year)
  start_year <- paired_df[[start_col]]
  window_start <- anchor_year + floor((start_year - anchor_year) / window_width) * window_width
  window_end <- window_start + window_width - 1L

  paired_df |>
    dplyr::mutate(
      matched_start_window_start = as.integer(window_start),
      matched_start_window_end = as.integer(window_end),
      matched_start_group = ifelse(
        is.na(.data[[start_col]]),
        NA_character_,
        sprintf("%d-%d", .data$matched_start_window_start, .data$matched_start_window_end)
      )
    )
}
