#' Build the analysis input
#'
#' Combines three tables (instrumental variables, survey questions, and study
#' locations) into the configuration used by the other functions: the
#' variable-answer comparisons made in each state, the direction of each
#' variable, and the answer scale. See `vignette("observed-perception")` for
#' a worked example.
#'
#' **Names.** A variable's name (`Variable`) is used as given everywhere: it
#' is the column name in your annual data, the name in all results, and the
#' key that links the variable to its survey question. Question identifiers
#' (`SurveyQuestions`) are short labels, also used as given.
#'
#' **Direction.** `Direction` orients the variable to the answer scale. Use
#' `1` when an increase in the variable corresponds to the highest answer,
#' for example rising temperature and "much hotter". Use `-1` when an
#' increase corresponds to the lowest answer, for example rising
#' precipitation on a scale from "much wetter" (1) to "much drier" (7).
#' Trends are multiplied by `Direction` before categorisation, so
#' instrumental categories and answers share one orientation.
#'
#' **Answer scale.** Answers are categories `1` to `n_categories`, labelled
#' `Q1` to `Q<n_categories>` in results and figures. The neutral categories
#' (by default the middle one or two, see [default_neutral_categories()])
#' separate "negative" from "positive" categories in the direction summaries,
#' the flip rate, and the Mann-Kendall significance categories.
#'
#' @param variables A data frame with one row per instrumental variable and
#'   these columns:
#'   * `Variable`: the variable's name, as in your annual data.
#'   * `Unit`: unit of the values, used in axis labels.
#'   * `SurveyQuestions`: identifier of the survey question the variable is
#'     compared with; it must appear in `survey_questions`.
#'   * `Pmetric`: name of the column in the survey data that holds the answers
#'     to that question.
#'   * `Direction`: `1` or `-1`, as described above.
#'   * `Source` (optional): short name of the data source, for example
#'     `"nclim"`. It is stored with the results and is part of the random
#'     seed of each series (see [seed_for_series()]).
#'
#'   Any other columns are kept unchanged in the result.
#' @param survey_questions A data frame with one row per question and columns
#'   `SurveyQuestions` (identifier) and `Question` (question text, used in
#'   figure titles).
#' @param locations A data frame with one row per location and columns:
#'   * `LocationID`: short identifier, for example `"SC_ALLENDALE"`.
#'   * `Region`: location name used in results, for example
#'     `"Allendale County, SC"`.
#'   * `State`, `County`: used to find the location's survey respondents.
#'   * `SurveyMatchMode`: `"state_county"` compares respondents from the same
#'     state and county; `"state"` uses every respondent in the state.
#'   * `FileName` (needed only when reading annual CSV files): name of the
#'     location's annual CSV file.
#' @param response_overrides Optional. Use this when a question is answered in
#'   a different survey column in some states. A data frame with columns
#'   `Variable`, `SurveyQuestions`, `State`, and `Pmetric`; for the listed
#'   variables, these rows replace the `Pmetric` of `variables` in every
#'   state. Supply a row for every applicable state. Several answer columns
#'   in one state give separate comparisons.
#' @param survey_columns A named list giving the names of four columns in your
#'   survey data: `id_column` (respondent identifier), `state_column`,
#'   `county_column`, and `duration_column` (number of years the respondent
#'   has lived or worked locally).
#' @param n_categories Number of answer categories on the survey scale.
#' @param neutral_categories The neutral answer categories. `NULL` uses the
#'   middle category, or the two middle categories for an even number of
#'   categories ([default_neutral_categories()]).
#'
#' @return A named list:
#'   * `comparisons`: one row for each comparison the analysis will make (a
#'     variable, a state, and a survey answer column), with the question
#'     text.
#'   * `survey_category_direction`: the `Direction` of each variable, named
#'     by `Variable`.
#'   * `file_map`: which annual file is read for each location.
#'   * `n_categories`, `neutral_categories`, `category_labels`: the answer
#'     scale.
#'   * the cleaned input tables (`variables`, `survey_questions`,
#'     `locations`, `survey_columns`), the answer column of each variable in
#'     each state (`response_map`), and the unit of each variable
#'     (`variable_unit_map`).
#' @export
#' @examples
#' # Two temperature variables compared with one survey question
#' # at one location.
#' cfg <- build_analysis_config(
#'   variables = data.frame(
#'     Variable = c("meananomanntemp", "meananomannutci"),
#'     Unit = "degC",
#'     Source = c("nclim", "era5heat"),
#'     SurveyQuestions = "SC6",
#'     Pmetric = "h1_mag", # survey column with the answers to SC6
#'     Direction = 1L # warmer values point towards the highest answer
#'   ),
#'   survey_questions = data.frame(
#'     SurveyQuestions = "SC6",
#'     Question = "Has it gotten hotter or cooler overall?"
#'   ),
#'   locations = data.frame(
#'     LocationID = "EX_COUNTY", Region = "Example County, EX",
#'     State = "EX", County = "Example", SurveyMatchMode = "state_county",
#'     FileName = "ExampleAnnualMetrics.csv"
#'   )
#' )
#'
#' # The comparisons the analysis will make:
#' cfg$comparisons[, c("Variable", "State", "SurveyQuestions", "Pmetric")]
#'
#' # The answer scale: 7 categories with category 4 as the neutral answer
#' cfg$n_categories
#' cfg$neutral_categories
build_analysis_config <- function(variables,
                                  survey_questions,
                                  locations,
                                  response_overrides = NULL,
                                  survey_columns = list(
                                    id_column = "survey_id",
                                    state_column = "state",
                                    county_column = "county",
                                    duration_column = "duration_years"
                                  ),
                                  n_categories = 7,
                                  neutral_categories = NULL) {
  n_categories <- check_n_categories(n_categories)
  neutral_categories <- resolve_neutral_categories(n_categories, neutral_categories)
  check_columns(variables, c("Variable", "Unit", "SurveyQuestions", "Pmetric", "Direction"), "variables")
  check_columns(survey_questions, c("SurveyQuestions", "Question"), "survey_questions")
  check_columns(locations, c("LocationID", "Region", "State", "County", "SurveyMatchMode"), "locations")
  check_columns(
    as.data.frame(survey_columns),
    c("id_column", "state_column", "county_column", "duration_column"),
    "survey_columns"
  )
  if (!all(locations$SurveyMatchMode %in% c("state", "state_county"))) {
    stop("SurveyMatchMode must be \"state\" or \"state_county\"", call. = FALSE)
  }
  unknown_questions <- setdiff(variables$SurveyQuestions, survey_questions$SurveyQuestions)
  if (length(unknown_questions) > 0) {
    stop("variables refer to questions missing from survey_questions: ",
      paste(unique(unknown_questions), collapse = ", "),
      call. = FALSE
    )
  }

  variables <- tibble::as_tibble(variables)
  variables$Variable <- as.character(variables$Variable)
  if (!"Source" %in% names(variables)) variables$Source <- ""
  variables$Source <- ifelse(is.na(variables$Source), "", trimws(as.character(variables$Source)))
  variables$Direction <- as.integer(variables$Direction)
  if (anyDuplicated(variables$Variable)) {
    stop("Each Variable may appear only once in `variables`; repeated: ",
      paste(unique(variables$Variable[duplicated(variables$Variable)]), collapse = ", "),
      call. = FALSE
    )
  }
  bad_direction <- is.na(variables$Direction) | !variables$Direction %in% c(-1L, 1L)
  if (any(bad_direction)) {
    stop("Direction must be 1 or -1 for every variable; check: ",
      paste(variables$Variable[bad_direction], collapse = ", "),
      call. = FALSE
    )
  }

  survey_questions <- tibble::as_tibble(survey_questions) |>
    dplyr::distinct(.data$SurveyQuestions, .keep_all = TRUE)
  locations <- tibble::as_tibble(locations)
  if (!"FileName" %in% names(locations)) locations$FileName <- NA_character_

  override_variables <- if (is.null(response_overrides)) character() else unique(response_overrides$Variable)
  if (!is.null(response_overrides)) {
    check_columns(response_overrides, c("Variable", "SurveyQuestions", "State", "Pmetric"), "response_overrides")
  }
  default_response_map <- variables |>
    dplyr::filter(!.data$Variable %in% override_variables) |>
    dplyr::filter(!is.na(.data$Pmetric), nzchar(.data$Pmetric)) |>
    dplyr::select("Variable", "SurveyQuestions", "Pmetric") |>
    tidyr::crossing(State = unique(locations$State))
  override_rows <- if (is.null(response_overrides)) NULL else {
    dplyr::select(tibble::as_tibble(response_overrides), "Variable", "SurveyQuestions", "State", "Pmetric")
  }
  response_map <- dplyr::bind_rows(default_response_map, override_rows) |>
    dplyr::distinct(.data$Variable, .data$SurveyQuestions, .data$State, .data$Pmetric)

  comparisons <- variables |>
    dplyr::select("Variable", "Source", "Unit", "SurveyQuestions") |>
    dplyr::inner_join(response_map, by = c("Variable", "SurveyQuestions")) |>
    dplyr::left_join(dplyr::select(survey_questions, "SurveyQuestions", "Question"), by = "SurveyQuestions") |>
    dplyr::select("Variable", "Source", "Unit", "State", "SurveyQuestions", "Pmetric", "Question")

  file_map <- locations |>
    dplyr::select("LocationID", "Region", "State", "County", "SurveyMatchMode", "FileName") |>
    dplyr::mutate(Variables = list(variables$Variable))

  list(
    variables = variables,
    survey_questions = survey_questions,
    locations = locations,
    survey_columns = survey_columns,
    response_map = response_map,
    comparisons = comparisons,
    survey_category_direction = stats::setNames(variables$Direction, variables$Variable),
    variable_unit_map = stats::setNames(as.character(variables$Unit), variables$Variable),
    file_map = file_map,
    n_categories = n_categories,
    neutral_categories = neutral_categories,
    category_labels = category_labels(n_categories)
  )
}

check_columns <- function(df, required, arg) {
  missing <- setdiff(required, names(df))
  if (length(missing) > 0) {
    stop(arg, " is missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  invisible(df)
}
