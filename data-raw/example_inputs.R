# Synthetic example inputs for perceptdelta (no real observations or respondents).
# Regenerate with: source("data-raw/example_inputs.R") from the package root.

set.seed(20261003)

variables <- data.frame(
  Variable = c("meananomanntemp", "meananomannutci"),
  Unit = "degC",
  Source = c("nclim", "era5heat"),
  SurveyQuestions = "SC6",
  Pmetric = "h1_mag",
  Direction = 1L,
  stringsAsFactors = FALSE
)

survey_questions <- data.frame(
  SurveyQuestions = "SC6",
  Question = paste(
    "Based on your experience in this community since you have lived or",
    "worked here, has it gotten hotter or cooler overall?"
  ),
  stringsAsFactors = FALSE
)

locations <- data.frame(
  LocationID = "EX_COUNTY",
  Region = "Example County, EX",
  State = "EX",
  County = "Example",
  SurveyMatchMode = "state_county",
  FileName = "ExampleAnnualMetrics.csv",
  stringsAsFactors = FALSE
)

# Annual series: a weak warming trend plus AR(1) noise; the UTCI anomaly
# shares part of the temperature signal.
years <- 1952:2025
n_years <- length(years)
temp_noise <- as.numeric(stats::arima.sim(list(ar = 0.35), n = n_years, sd = 0.45))
utci_noise <- as.numeric(stats::arima.sim(list(ar = 0.25), n = n_years, sd = 0.55))
trend <- 0.015 * (years - 1952)
annual_metrics <- data.frame(
  wateryear = years,
  meananomanntemp = round(-0.5 + trend + temp_noise, 3),
  meananomannutci = round(-0.4 + 0.8 * trend + 0.6 * temp_noise + utci_noise, 3)
)

# Synthetic residence durations and responses favouring warmer categories.
# Missing and non-numeric entries illustrate response filtering.
n_resp <- 300
duration <- pmin(80L, pmax(1L, as.integer(round(stats::rexp(n_resp, 1 / 22)))))
duration[sample(n_resp, 6)] <- NA_integer_
h1_mag <- as.character(sample(1:7, n_resp, replace = TRUE, prob = c(0.02, 0.04, 0.09, 0.30, 0.25, 0.18, 0.12)))
h1_mag[sample(n_resp, 8)] <- NA_character_
h1_mag[sample(n_resp, 2)] <- "Don't know"
survey <- data.frame(
  survey_id = sprintf("EX%04d", seq_len(n_resp)),
  state = "EX",
  county = sample(c("Example", "Neighbour"), n_resp, replace = TRUE, prob = c(0.85, 0.15)),
  duration_years = duration,
  h1_mag = h1_mag,
  stringsAsFactors = FALSE
)

example_inputs <- list(
  variables = variables,
  survey_questions = survey_questions,
  locations = locations,
  annual_metrics = annual_metrics,
  survey = survey
)

usethis::use_data(example_inputs, overwrite = TRUE)
