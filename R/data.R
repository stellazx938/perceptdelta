#' Synthetic annual series and survey responses
#'
#' Synthetic data for one survey question, two annual temperature variables,
#' and 300 respondents at a fictional location. The values are not observed
#' measurements or responses. `data-raw/example_inputs.R` generates the data
#' with a fixed random seed.
#'
#' @format A list of five data frames:
#' \describe{
#'   \item{variables}{The two variables, in the layout expected by the
#'     `variables` argument of [build_analysis_config()]. Both are compared
#'     with question `SC6`, whose answers are in the survey column `h1_mag`.}
#'   \item{survey_questions}{The question identifier and its text.}
#'   \item{locations}{One location, `"Example County, EX"`, whose annual
#'     file is `"ExampleAnnualMetrics.csv"`. Respondents are matched by state
#'     and county.}
#'   \item{annual_metrics}{The annual values for 1952-2025: a `wateryear`
#'     column and one column per variable, laid out like an annual CSV file.}
#'   \item{survey}{The 300 respondents: `survey_id`, `state`, `county`,
#'     `duration_years` (years lived or worked locally; a few missing), and
#'     `h1_mag` (answers 1-7; a few missing or invalid, such as
#'     `"Don't know"`).}
#' }
#' @examples
#' str(example_inputs, max.level = 1)
#' head(example_inputs$survey)
"example_inputs"
