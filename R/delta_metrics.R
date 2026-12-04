weighting_methods <- c("respondent_weighted", "equal_start_year", "inverse_frequency", "equal_start_window")

check_weighted_method <- function(weighted_method) {
  if (length(weighted_method) != 1 || !(weighted_method %in% weighting_methods)) {
    stop(
      "weighted_method must be exactly one of: respondent_weighted, equal_start_year, inverse_frequency, equal_start_window",
      call. = FALSE
    )
  }
  invisible(weighted_method)
}

empty_alignment_metrics <- function() {
  tibble::tibble(
    n = 0L, n_start_years = 0L,
    nMAE = NA_real_, nMBE = NA_real_,
    agreement = NA_real_, within1 = NA_real_,
    flip_rate = NA_real_, flip_severity = NA_real_
  )
}

empty_confusion <- function() {
  tibble::tibble(measured = integer(), perceived = integer(), weighted_count = numeric(), weighted_prop = numeric())
}

valid_pairs <- function(paired_df, n_categories) {
  paired_df |>
    dplyr::filter(
      !is.na(.data$measured), .data$measured %in% seq_len(n_categories),
      !is.na(.data$perceived), .data$perceived %in% seq_len(n_categories)
    )
}

# TRUE when the answer and the instrumental category lie on opposite sides
# of the neutral categories (one below, the other above).
is_flip <- function(perceived, measured, neutral_categories) {
  direction_value(perceived, neutral_categories) * direction_value(measured, neutral_categories) == -1
}

respondent_weighted_metrics <- function(paired_df, start_col, n_categories, neutral_categories) {
  d <- valid_pairs(paired_df, n_categories)
  if (nrow(d) == 0) {
    return(empty_alignment_metrics())
  }
  err <- d$perceived - d$measured
  flip <- is_flip(d$perceived, d$measured, neutral_categories)
  tibble::tibble(
    n = nrow(d),
    n_start_years = if (start_col %in% names(d)) dplyr::n_distinct(d[[start_col]], na.rm = TRUE) else NA_integer_,
    nMAE = mean(abs(err)) / (n_categories - 1),
    nMBE = mean(err) / (n_categories - 1),
    agreement = mean(err == 0),
    within1 = mean(abs(err) <= 1),
    flip_rate = mean(flip),
    flip_severity = mean(abs(err) * flip) / (n_categories - 1)
  )
}

add_inverse_frequency_weights <- function(paired_df, start_col = "matched_start_year") {
  paired_df |>
    dplyr::filter(!is.na(.data[[start_col]])) |>
    dplyr::group_by(.data[[start_col]]) |>
    dplyr::mutate(n_start_year = dplyr::n(), start_year_weight = 1 / .data$n_start_year) |>
    dplyr::ungroup()
}

inverse_frequency_metrics <- function(paired_df, start_col, n_categories, neutral_categories) {
  d <- add_inverse_frequency_weights(paired_df, start_col = start_col) |> valid_pairs(n_categories)
  if (nrow(d) == 0) {
    return(empty_alignment_metrics())
  }
  w <- d$start_year_weight
  err <- d$perceived - d$measured
  flip <- is_flip(d$perceived, d$measured, neutral_categories)
  tibble::tibble(
    n = nrow(d),
    n_start_years = dplyr::n_distinct(d[[start_col]]),
    nMAE = sum(w * abs(err)) / sum(w) / (n_categories - 1),
    nMBE = sum(w * err) / sum(w) / (n_categories - 1),
    agreement = sum(w * (err == 0)) / sum(w),
    within1 = sum(w * (abs(err) <= 1)) / sum(w),
    flip_rate = sum(w * flip) / sum(w),
    flip_severity = sum(w * abs(err) * flip) / sum(w) / (n_categories - 1)
  )
}

equal_start_year_metrics <- function(paired_df, start_col, n_categories, neutral_categories) {
  by_year <- paired_df |>
    dplyr::filter(!is.na(.data[[start_col]])) |>
    valid_pairs(n_categories) |>
    dplyr::mutate(
      err = .data$perceived - .data$measured,
      flip = is_flip(.data$perceived, .data$measured, neutral_categories)
    ) |>
    dplyr::group_by(.data[[start_col]]) |>
    dplyr::summarise(
      n = dplyr::n(),
      nMAE = mean(abs(.data$err)) / (n_categories - 1),
      nMBE = mean(.data$err) / (n_categories - 1),
      agreement = mean(.data$err == 0),
      within1 = mean(abs(.data$err) <= 1),
      flip_rate = mean(.data$flip),
      flip_severity = mean(abs(.data$err) * .data$flip) / (n_categories - 1),
      .groups = "drop"
    )
  if (nrow(by_year) == 0) {
    return(empty_alignment_metrics())
  }
  by_year |>
    dplyr::summarise(
      n = sum(.data$n),
      n_start_years = dplyr::n(),
      nMAE = mean(.data$nMAE),
      nMBE = mean(.data$nMBE),
      agreement = mean(.data$agreement),
      within1 = mean(.data$within1),
      flip_rate = mean(.data$flip_rate),
      flip_severity = mean(.data$flip_severity),
      .groups = "drop"
    )
}

#' Summarise perceived-minus-measured category differences
#'
#' Summarises the differences between respondents' answers and the
#' instrumental categories of their periods. For each respondent,
#' `delta = perceived - measured`, on the 1 to `n_categories` scale. The
#' summaries are:
#'
#' * `nMAE`: the weighted mean absolute delta divided by `n_categories - 1`,
#'   from 0 (every answer equals the instrumental category) to 1 (every
#'   answer is at the opposite end of the scale).
#' * `nMBE`: the weighted mean delta divided by `n_categories - 1`, from -1
#'   to 1. Positive values mean answers lean towards the high end of the
#'   scale compared with the instruments; negative values mean they lean
#'   towards the low end.
#' * `agreement`: share of respondents whose answer equals the instrumental
#'   category; `within1`: share within one category of it.
#' * `flip_rate`: share of respondents whose answer and instrumental category
#'   are on opposite sides of the neutral categories (for example "cooler"
#'   against an observed warming). Neutral answers never count as flips.
#' * `flip_severity`: the size of delta among flipped respondents, divided by
#'   `n_categories - 1` and averaged over all respondents.
#'
#' Within a comparison, respondents with the same matched start year share
#' an instrumental category. Weighting determines whether respondents,
#' matched start years, or blocks of start years contribute equally:
#'
#' * `"respondent_weighted"`: every respondent counts equally.
#' * `"equal_start_year"`: the metrics are computed separately for each start
#'   year and then averaged, so each start year counts equally.
#' * `"inverse_frequency"`: each respondent is weighted by 1 / (number of
#'   respondents with the same start year). For these metrics it gives the
#'   same result as `"equal_start_year"`.
#' * `"equal_start_window"`: like `"equal_start_year"`, but each block of
#'   several start years counts equally. Add the blocks with
#'   [add_start_window_group()] and set `start_col = "matched_start_group"`.
#'
#' @param paired_df Matched respondents from [make_matched_pair_df()], with
#'   columns `measured` and `perceived`.
#' @param weighted_method One of the four methods above.
#' @param start_col Column that defines the groups for the weighting methods
#'   other than `"respondent_weighted"`.
#' @param n_categories Number of answer categories.
#' @param neutral_categories The neutral answer categories; `NULL` uses the
#'   middle one or two ([default_neutral_categories()]).
#'
#' @return A one-row tibble with `n` (respondents), `n_start_years`
#'   (distinct start years or blocks), `nMAE`, `nMBE`, `agreement`,
#'   `within1`, `flip_rate`, and `flip_severity`. When no valid pairs remain,
#'   `n` is 0 and the metrics are `NA`.
#' @export
#' @examples
#' # Four respondents: three started in 1990, one in 2000
#' pairs <- data.frame(
#'   matched_start_year = c(1990, 1990, 1990, 2000),
#'   measured = c(4, 5, 6, 2),
#'   perceived = c(6, 5, 7, 5)
#' )
#'
#' # Every respondent counts equally
#' calculate_alignment_metrics(pairs, "respondent_weighted")
#'
#' # 1990 and 2000 count equally, so the single 2000 respondent
#' # weighs as much as the three 1990 respondents together
#' calculate_alignment_metrics(pairs, "equal_start_year")
#'
#' # The same answers with 4 and 5 both treated as neutral
#' calculate_alignment_metrics(pairs, "equal_start_year", neutral_categories = 4:5)
calculate_alignment_metrics <- function(paired_df, weighted_method = "respondent_weighted",
                                        start_col = "matched_start_year", n_categories = 7,
                                        neutral_categories = NULL) {
  check_weighted_method(weighted_method)
  neutral_categories <- resolve_neutral_categories(n_categories, neutral_categories)
  if (weighted_method == "respondent_weighted") {
    respondent_weighted_metrics(paired_df, start_col, n_categories, neutral_categories)
  } else if (weighted_method %in% c("equal_start_year", "equal_start_window")) {
    equal_start_year_metrics(paired_df, start_col, n_categories, neutral_categories)
  } else {
    inverse_frequency_metrics(paired_df, start_col, n_categories, neutral_categories)
  }
}

respondent_weighted_confusion <- function(paired_df, n_categories = 7) {
  d <- valid_pairs(paired_df, n_categories) |>
    dplyr::mutate(measured = as.integer(.data$measured), perceived = as.integer(.data$perceived))
  if (nrow(d) == 0) {
    return(empty_confusion())
  }
  grid <- expand.grid(measured = seq_len(n_categories), perceived = seq_len(n_categories))
  conf <- dplyr::count(d, .data$measured, .data$perceived, name = "weighted_count")
  grid |>
    dplyr::left_join(conf, by = c("measured", "perceived")) |>
    dplyr::mutate(
      weighted_count = ifelse(is.na(.data$weighted_count), 0, .data$weighted_count),
      weighted_prop = .data$weighted_count / sum(.data$weighted_count)
    ) |>
    dplyr::arrange(.data$measured, .data$perceived)
}

inverse_frequency_confusion <- function(paired_df, start_col = "matched_start_year", n_categories = 7) {
  d <- add_inverse_frequency_weights(paired_df, start_col = start_col) |>
    valid_pairs(n_categories) |>
    dplyr::mutate(measured = as.integer(.data$measured), perceived = as.integer(.data$perceived))
  if (nrow(d) == 0) {
    return(empty_confusion())
  }
  grid <- expand.grid(measured = seq_len(n_categories), perceived = seq_len(n_categories))
  conf <- d |>
    dplyr::group_by(.data$measured, .data$perceived) |>
    dplyr::summarise(weighted_count = sum(.data$start_year_weight), .groups = "drop")
  grid |>
    dplyr::left_join(conf, by = c("measured", "perceived")) |>
    dplyr::mutate(
      weighted_count = ifelse(is.na(.data$weighted_count), 0, .data$weighted_count),
      weighted_prop = .data$weighted_count / sum(.data$weighted_count)
    ) |>
    dplyr::arrange(.data$measured, .data$perceived)
}

equal_start_year_confusion <- function(paired_df, start_col = "matched_start_year", n_categories = 7) {
  d <- paired_df |>
    dplyr::filter(!is.na(.data[[start_col]])) |>
    valid_pairs(n_categories) |>
    dplyr::mutate(
      start_year_balance_key = .data[[start_col]],
      measured = as.integer(.data$measured),
      perceived = as.integer(.data$perceived)
    )
  if (nrow(d) == 0) {
    return(empty_confusion())
  }
  starts <- sort(unique(d$start_year_balance_key))
  grid <- expand.grid(
    start_year_balance_key = starts,
    measured = seq_len(n_categories),
    perceived = seq_len(n_categories)
  )
  counts <- dplyr::count(d, .data$start_year_balance_key, .data$measured, .data$perceived, name = "n")
  grid |>
    dplyr::left_join(counts, by = c("start_year_balance_key", "measured", "perceived")) |>
    dplyr::mutate(n = ifelse(is.na(.data$n), 0L, .data$n)) |>
    dplyr::group_by(.data$start_year_balance_key) |>
    dplyr::mutate(cell_prop_within_start_year = .data$n / sum(.data$n)) |>
    dplyr::ungroup() |>
    dplyr::group_by(.data$measured, .data$perceived) |>
    dplyr::summarise(
      weighted_count = sum(.data$cell_prop_within_start_year),
      weighted_prop = mean(.data$cell_prop_within_start_year),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$measured, .data$perceived)
}

#' Cross-table of instrumental categories and answers
#'
#' Counts how often each instrumental category (`measured`, rows) occurs
#' together with each answer (`perceived`, columns), using the same
#' weighting as [calculate_alignment_metrics()]. The diagonal of the table
#' holds the respondents whose answer equals the instrumental category. For
#' the methods that weight start years equally, the table's shares are
#' computed within each start year (or block) and then averaged.
#'
#' @inheritParams calculate_alignment_metrics
#'
#' @return A tibble with one row for every combination of `measured` and
#'   `perceived` (49 rows on a 1-7 scale), with the weighted count
#'   (`weighted_count`) and share (`weighted_prop`, summing to 1). Empty when
#'   no valid pairs remain.
#' @export
#' @examples
#' pairs <- data.frame(
#'   matched_start_year = c(1990, 1990, 2000),
#'   measured = c(4, 5, 2), perceived = c(6, 5, 5)
#' )
#' conf <- calculate_alignment_confusion(pairs, "equal_start_year")
#' conf[conf$weighted_prop > 0, ] # only the combinations that occur
calculate_alignment_confusion <- function(paired_df, weighted_method = "respondent_weighted",
                                          start_col = "matched_start_year", n_categories = 7) {
  check_weighted_method(weighted_method)
  if (weighted_method == "respondent_weighted") {
    respondent_weighted_confusion(paired_df, n_categories = n_categories)
  } else if (weighted_method %in% c("equal_start_year", "equal_start_window")) {
    equal_start_year_confusion(paired_df, start_col = start_col, n_categories = n_categories)
  } else {
    inverse_frequency_confusion(paired_df, start_col = start_col, n_categories = n_categories)
  }
}

#' Summarise directional category agreement
#'
#' Reduces categories to three directions: negative (below the neutral
#' categories), neutral (one of the neutral categories), and positive (above
#' them). On the default 1-7 scale these are 1-3, 4, and 5-7. It then
#' compares the direction of each answer with the direction of the
#' instrumental category, using the same weighting as
#' [calculate_alignment_metrics()]. The summaries are:
#'
#' * `direction_agreement`: share with the same direction;
#' * `direction_flip_rate`: share with opposite directions (one negative,
#'   one positive);
#' * `neutral_disagreement_rate`: share where exactly one of the two is
#'   neutral;
#' * `survey_more_positive_rate`, `survey_more_negative_rate`: share whose
#'   answer points in a more positive (or more negative) direction than the
#'   instruments;
#' * `direction_bias`: the average of (answer direction - instrumental
#'   direction), with directions coded -1, 0, 1;
#' * `direction_kappa`: Cohen's kappa, the agreement beyond what would be
#'   expected by chance (negative = below chance, 0 = chance, 1 = perfect).
#'
#' @param paired_df Matched respondents from [make_matched_pair_df()].
#'   Not needed when `conf_df` is given.
#' @param conf_df Optional cross-table from [calculate_alignment_confusion()].
#' @inheritParams calculate_alignment_metrics
#'
#' @return A list with `confusion` (the weighted 3 x 3 table of directions)
#'   and `metrics` (a one-row tibble with the summaries above).
#' @export
#' @examples
#' pairs <- data.frame(matched_start_year = 1990, measured = c(2, 4, 6, 6), perceived = c(6, 4, 7, 3))
#' calculate_directional_alignment(pairs)$metrics
#'
#' # A 1-6 scale: 3 and 4 are neutral by default
#' calculate_directional_alignment(pairs, n_categories = 6)$confusion
calculate_directional_alignment <- function(paired_df = NULL,
                                            conf_df = NULL,
                                            weighted_method = "respondent_weighted",
                                            start_col = "matched_start_year",
                                            n_categories = 7,
                                            neutral_categories = NULL) {
  neutral_categories <- resolve_neutral_categories(n_categories, neutral_categories)
  if (is.null(conf_df)) {
    if (is.null(paired_df)) {
      stop("Either paired_df or conf_df must be supplied.")
    }
    conf_df <- calculate_alignment_confusion(paired_df, weighted_method, start_col, n_categories)
  }
  levels_dir <- direction_labels(neutral_categories)
  label_of <- function(value) {
    factor(levels_dir[match(value, c(-1, 0, 1))], levels = levels_dir)
  }

  dir_conf <- conf_df |>
    dplyr::mutate(
      measured_dir_value = direction_value(.data$measured, neutral_categories),
      perceived_dir_value = direction_value(.data$perceived, neutral_categories),
      measured_direction = label_of(.data$measured_dir_value),
      perceived_direction = label_of(.data$perceived_dir_value)
    ) |>
    dplyr::group_by(
      .data$measured_direction, .data$perceived_direction,
      .data$measured_dir_value, .data$perceived_dir_value
    ) |>
    dplyr::summarise(
      weighted_count = sum(.data$weighted_count, na.rm = TRUE),
      weighted_prop = sum(.data$weighted_prop, na.rm = TRUE),
      .groups = "drop"
    ) |>
    tidyr::complete(
      measured_direction = factor(levels_dir, levels = levels_dir),
      perceived_direction = factor(levels_dir, levels = levels_dir),
      fill = list(weighted_count = 0, weighted_prop = 0)
    ) |>
    dplyr::mutate(
      measured_dir_value = c(-1, 0, 1)[as.integer(.data$measured_direction)],
      perceived_dir_value = c(-1, 0, 1)[as.integer(.data$perceived_direction)]
    ) |>
    dplyr::arrange(.data$measured_direction, .data$perceived_direction)

  total_prop <- sum(dir_conf$weighted_prop, na.rm = TRUE)
  if (!is.finite(total_prop) || total_prop <= 0) {
    total_prop <- 1
  }
  row_marg <- dir_conf |>
    dplyr::group_by(.data$measured_direction) |>
    dplyr::summarise(p = sum(.data$weighted_prop, na.rm = TRUE) / total_prop, .groups = "drop")
  col_marg <- dir_conf |>
    dplyr::group_by(.data$perceived_direction) |>
    dplyr::summarise(p = sum(.data$weighted_prop, na.rm = TRUE) / total_prop, .groups = "drop")
  expected_agreement <- sum(row_marg$p * col_marg$p)
  observed_agreement <- sum(
    dir_conf$weighted_prop[dir_conf$measured_direction == dir_conf$perceived_direction],
    na.rm = TRUE
  ) / total_prop
  direction_kappa <- if (is.finite(expected_agreement) && (1 - expected_agreement) > 1e-12) {
    (observed_agreement - expected_agreement) / (1 - expected_agreement)
  } else {
    NA_real_
  }

  metrics <- tibble::tibble(
    direction_agreement = observed_agreement,
    direction_flip_rate = sum(
      dir_conf$weighted_prop[dir_conf$measured_dir_value * dir_conf$perceived_dir_value == -1],
      na.rm = TRUE
    ) / total_prop,
    neutral_disagreement_rate = sum(
      dir_conf$weighted_prop[
        (dir_conf$measured_dir_value == 0 & dir_conf$perceived_dir_value != 0) |
          (dir_conf$measured_dir_value != 0 & dir_conf$perceived_dir_value == 0)
      ],
      na.rm = TRUE
    ) / total_prop,
    survey_more_positive_rate = sum(
      dir_conf$weighted_prop[dir_conf$perceived_dir_value > dir_conf$measured_dir_value],
      na.rm = TRUE
    ) / total_prop,
    survey_more_negative_rate = sum(
      dir_conf$weighted_prop[dir_conf$perceived_dir_value < dir_conf$measured_dir_value],
      na.rm = TRUE
    ) / total_prop,
    direction_bias = sum(
      (dir_conf$perceived_dir_value - dir_conf$measured_dir_value) * dir_conf$weighted_prop,
      na.rm = TRUE
    ) / total_prop,
    direction_kappa = direction_kappa
  )
  list(confusion = dir_conf, metrics = metrics)
}

#' Share of respondents giving each answer
#'
#' Computes how often each answer (1 to `n_categories`) was given, using the
#' same weighting as [calculate_alignment_metrics()]. These shares define the
#' observed-answer null: simulated respondents who give answers in the same
#' proportions as the real ones, but without any link to their own period's
#' instrumental trend.
#'
#' @param value_col Column holding the answers.
#' @inheritParams calculate_alignment_metrics
#'
#' @return `n_categories` shares that sum to 1 (all `NA` when there are no
#'   valid answers).
#' @export
#' @examples
#' pairs <- data.frame(matched_start_year = c(1990, 1990, 2000), perceived = c(5, 6, 7))
#' get_weighted_category_probs(pairs) # each respondent counts equally
#' # Each start year counts equally
#' get_weighted_category_probs(pairs, weighted_method = "equal_start_year")
get_weighted_category_probs <- function(paired_df, value_col = "perceived",
                                        weighted_method = "respondent_weighted",
                                        start_col = "matched_start_year", n_categories = 7) {
  check_weighted_method(weighted_method)
  d <- paired_df |>
    dplyr::filter(!is.na(.data[[value_col]]), .data[[value_col]] %in% seq_len(n_categories))
  if (weighted_method != "respondent_weighted") {
    d <- dplyr::filter(d, !is.na(.data[[start_col]]))
  }
  if (nrow(d) == 0) {
    return(rep(NA_real_, n_categories))
  }
  if (weighted_method == "respondent_weighted") {
    d$w <- 1
  } else {
    d <- d |>
      dplyr::group_by(.data[[start_col]]) |>
      dplyr::mutate(w = 1 / dplyr::n()) |>
      dplyr::ungroup()
  }
  out <- rep(0, n_categories)
  sums <- tapply(d$w, factor(d[[value_col]], levels = seq_len(n_categories)), sum)
  out[] <- as.numeric(sums)
  out[is.na(out)] <- 0
  out / sum(out)
}

#' Compare perceptions with the instrumental record at one location
#'
#' Runs every comparison configured for one location. A comparison pairs one
#' instrumental variable with one survey answer column (one row of
#' `config$comparisons`). For each comparison, the function:
#'
#' 1. selects the location's respondents and works out the period each has
#'    experienced ([prepare_survey_responses()]);
#' 2. gives each respondent the instrumental category of that period
#'    ([pick_measured_with_matched_start()]);
#' 3. summarises the differences between answers and instrumental categories
#'    ([calculate_alignment_metrics()], [calculate_alignment_confusion()],
#'    [calculate_directional_alignment()]);
#' 4. compares observed nMAE and nMBE with three perception null distributions,
#'    each built from `n_null` simulated surveys of the same respondents:
#'    * the random-answer null (`uniform` in the results): every answer is
#'      equally likely;
#'    * the observed-answer null (`emp`): answers are drawn in the same
#'      proportions as the real answers ([get_weighted_category_probs()]);
#'    * the response-bias null (`biased`): equal probabilities are mixed
#'      with `bias_profile`, whose mixture weight is `lambda` ([make_probs()]).
#'
#' The answer scale (`n_categories` and the neutral categories) comes from
#' `config`. Variables are matched to the configuration by their exact
#' names. Comparisons with fewer than `min_pairs` matched respondents are
#' skipped. If `seed` is supplied, it is set once at the start; the
#' simulated surveys are then drawn comparison by comparison, in the order
#' uniform, observed-answer, and each value of `lambda_grid`.
#'
#' @param instrument_summary The instrumental results, normally `summary_df`
#'   from [combine_instrumental_results()]. Required columns: `Region`,
#'   `Variable`, `start_year`, `end_year`, and the category column chosen by
#'   `category` and `trend_method`.
#' @param survey Your survey data, one row per respondent, with the columns
#'   named in `config$survey_columns` and the answer columns.
#' @param config The result of [build_analysis_config()].
#' @param location_id The `LocationID` of the location to analyse.
#' @param final_year The year the trend windows end in. By default it is
#'   taken from `instrument_summary`, which must then contain one end year.
#' @param category Which instrumental categories to use: `"arima"` (the
#'   categories from the simulated no-trend series, column
#'   `category_<trend_method>`) or `"pvalue"` (the Mann-Kendall significance
#'   categories, column `category_mk_pvalue`).
#' @param trend_method Trend method whose categories are used, for example
#'   `"sen_slope"` (see [trend_estimate()]).
#' @param weighted_method How respondents are weighted; see
#'   [calculate_alignment_metrics()].
#' @param start_window_width,start_window_anchor Block size and starting
#'   year for `weighted_method = "equal_start_window"`; see
#'   [add_start_window_group()].
#' @param max_start_year_gap Largest allowed difference between a
#'   respondent's start year and the start year of the window used; see
#'   [pick_measured_with_matched_start()].
#' @param n_null Number of simulated surveys per null distribution.
#' @param bias_profile Probability of each answer under the response-bias
#'   null (`n_categories` values summing to 1). `NULL` (the default) uses
#'   [make_bias_profile()], which favours the end categories and the
#'   neutral categories; call [make_bias_profile()] yourself to favour other
#'   categories.
#' @param lambda_grid Mixing proportions of the response-bias null.
#' @param seed Random seed set before the simulations. With `NULL`, simulations
#'   continue from the existing random-number stream without resetting it.
#' @param min_pairs Smallest number of matched respondents needed to analyse
#'   a comparison.
#'
#' @return A list. The tables, which [write_results_csv()] writes as CSV
#'   files:
#'   * `metrics`: one row per comparison with the number of respondents
#'     (`n`), `obs_nMAE`, `obs_nMBE`, flip rates, diagonal agreement of the
#'     cross-table, and the direction summaries.
#'   * `null_comparison`: one row per comparison and `lambda`.
#'     `obs_pct_*_left` is the percentage of simulated surveys with a value
#'     at or below the observed one, for each null distribution. Low
#'     percentages for nMAE indicate closer agreement than most null draws.
#'     nMBE is signed: a low left-tail percentage indicates a more negative
#'     bias, rather than closer agreement.
#'   * `instrumental_detail`: each instrumental window with its category and
#'     the number of respondents matched to it.
#'   * `confusion_pairs`: one row per respondent and comparison, with both
#'     categories and the weight used.
#'   * `confusion`, `direction_confusion`: the weighted cross-tables.
#'
#'   `mappings` holds the detailed results of each comparison (matched
#'   respondents, cross-tables, simulated values). It is the input to the
#'   perception plotting functions such as [plot_confusion()].
#' @export
#' @examples
#' cfg <- build_analysis_config(
#'   example_inputs$variables, example_inputs$survey_questions,
#'   example_inputs$locations
#' )
#'
#' # A minimal instrumental result with one category per window start year.
#' # In practice, use summary_df from combine_instrumental_results().
#' inst <- data.frame(
#'   Region = "Example County, EX", Variable = "meananomanntemp",
#'   start_year = 1952:2011, end_year = 2025, trend_sen_slope = 0.1,
#'   category_sen_slope = rep(c("Q5", "Q6", "Q7"), 20)
#' )
#'
#' res <- compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", n_null = 200)
#' res$metrics[, c("Variable", "n", "obs_nMAE", "obs_nMBE")]
#' res$null_comparison[, c(
#'   "lambda", "obs_pct_uniform_left", "obs_pct_emp_left", "obs_pct_biased_left"
#' )]
compare_perception <- function(instrument_summary,
                               survey,
                               config,
                               location_id,
                               final_year = NULL,
                               category = c("arima", "pvalue"),
                               trend_method = "sen_slope",
                               weighted_method = "equal_start_year",
                               start_window_width = 3,
                               start_window_anchor = 1950,
                               max_start_year_gap = Inf,
                               n_null = 10000,
                               bias_profile = NULL,
                               lambda_grid = c(0.25, 0.50, 0.75, 1.00),
                               seed = 123,
                               min_pairs = 5) {
  category <- match.arg(category)
  check_weighted_method(weighted_method)
  trend_method <- normalize_trend_methods(trend_method)[1]
  n_categories <- config$n_categories
  neutral_categories <- config$neutral_categories
  if (is.null(bias_profile)) {
    bias_profile <- make_bias_profile(n_categories, neutral_categories = neutral_categories)
  }
  if (length(bias_profile) != n_categories || abs(sum(bias_profile) - 1) >= 1e-9) {
    stop("bias_profile must have one probability per answer category (", n_categories,
      ") and sum to 1",
      call. = FALSE
    )
  }
  inst_raw <- instrument_summary
  location_row <- config$locations[config$locations$LocationID == location_id, , drop = FALSE]
  if (nrow(location_row) != 1) {
    stop("location_id must match exactly one location in config$locations", call. = FALSE)
  }
  region <- location_row$Region[[1]]

  if (is.null(final_year)) {
    available_end_years <- sort(unique(as.integer(inst_raw$end_year)))
    available_end_years <- available_end_years[!is.na(available_end_years)]
    if (length(available_end_years) != 1) {
      stop("instrument_summary must contain exactly one common end_year; found: ",
        paste(available_end_years, collapse = ", "),
        call. = FALSE
      )
    }
    final_year <- available_end_years[[1]]
  }

  colname_cat <- if (category == "arima") paste0("category_", trend_method) else "category_mk_pvalue"
  if (!(colname_cat %in% names(inst_raw))) {
    stop("instrument_summary has no column ", colname_cat,
      ". Check `trend_method` and `category`, and that the instrumental analysis computed this trend method.",
      call. = FALSE
    )
  }
  check_columns(inst_raw, c("Variable", "start_year", "end_year", "Region", colname_cat), "instrument_summary")

  instrument_variables <- unique(as.character(inst_raw$Variable[as.character(inst_raw$Region) == region]))
  instrument_variables <- instrument_variables[!is.na(instrument_variables) & nzchar(instrument_variables)]
  if (length(instrument_variables) < 1) {
    stop("instrument_summary has no rows for Region \"", region, "\" (location ", location_id,
      "). The Region in `locations` must match the Region in the instrumental results.",
      call. = FALSE
    )
  }
  state_comparisons <- config$comparisons[config$comparisons$State == location_row$State[[1]], , drop = FALSE]
  comparisons <- state_comparisons[state_comparisons$Variable %in% instrument_variables, , drop = FALSE]
  unmapped <- setdiff(instrument_variables, state_comparisons$Variable)
  if (length(unmapped) > 0) {
    warning(
      "These instrumental variables are not linked to a survey answer column in state ",
      location_row$State[[1]], " and are skipped: ", paste(unmapped, collapse = ", "),
      call. = FALSE
    )
  }
  if (nrow(comparisons) < 1) {
    stop("None of the instrumental variables is linked to a survey answer column in state ",
      location_row$State[[1]], ". Check `variables` and `response_overrides` in build_analysis_config().",
      call. = FALSE
    )
  }

  survey_prepared <- prepare_survey_responses(
    survey, location_row, sort(unique(comparisons$Pmetric)), final_year, config$survey_columns,
    n_categories = n_categories
  )

  column_or_default <- function(column, default = NA) {
    if (column %in% names(inst_raw)) inst_raw[[column]] else rep(default, nrow(inst_raw))
  }
  inst_df <- tibble::tibble(
    Variable = as.character(inst_raw[["Variable"]]),
    period = as.character(column_or_default("period")),
    start_year = as.integer(inst_raw[["start_year"]]),
    end_year = as.integer(inst_raw[["end_year"]]),
    Region = as.character(inst_raw[["Region"]]),
    ObservedTrend = as.numeric(column_or_default(paste0("trend_", trend_method))),
    measured_cat = to_int_category(inst_raw[[colname_cat]], n_categories = n_categories)
  ) |>
    dplyr::filter(
      !is.na(.data$Variable), !is.na(.data$start_year), !is.na(.data$end_year),
      !is.na(.data$measured_cat), .data$Region == .env$region
    ) |>
    dplyr::mutate(
      period = dplyr::if_else(
        is.na(.data$period) | !nzchar(.data$period),
        paste(.data$start_year, .data$end_year, sep = "-"),
        .data$period
      )
    )
  inst_method_df <- build_trend_method_category_df(inst_raw, trend_methods_default, region, n_categories = n_categories)

  instrumental_detail_base <- comparisons |>
    dplyr::select("Variable", "Source", "SurveyQuestions", "Pmetric") |>
    dplyr::left_join(
      dplyr::select(inst_df, "Variable", "period", "start_year", "end_year", "ObservedTrend", "measured_cat"),
      by = "Variable",
      relationship = "many-to-many"
    ) |>
    dplyr::filter(!is.na(.data$start_year)) |>
    dplyr::mutate(LocationID = location_id, ObservedInstrumentCategory = .data$measured_cat)

  if (!is.null(seed)) set.seed(seed)
  rows <- list()
  null_rows <- list()
  instrument_match_rows <- list()
  confusion_pair_rows <- list()
  confusion_rows <- list()
  direction_rows <- list()
  mappings <- list()

  for (ii in seq_len(nrow(comparisons))) {
    v_map <- comparisons$Variable[ii]
    question <- comparisons$SurveyQuestions[ii]
    pmetric <- comparisons$Pmetric[ii]
    mapping_key <- paste(v_map, question, pmetric, sep = "__")

    inst_var <- dplyr::filter(inst_df, .data$Variable == v_map)
    if (nrow(inst_var) == 0) {
      message("Skipping ", v_map, ": not found in instrument_summary.")
      next
    }
    m_out <- pick_measured_with_matched_start(inst_var, survey_prepared$desired_start, final_year, max_start_year_gap)
    paired_df <- make_matched_pair_df(
      perceived_vec = survey_prepared[[pmetric]],
      match_df = m_out,
      n_categories = n_categories,
      respondent_df = dplyr::select(survey_prepared, "SurveyRow", "SurveyID", "SurveyState", "SurveyCounty", "duration_years")
    )
    if (nrow(paired_df) > 0) {
      instrument_match_rows[[mapping_key]] <- paired_df |>
        dplyr::count(.data$matched_start_year, name = "MatchedRespondents") |>
        dplyr::mutate(Variable = v_map, SurveyQuestions = question, Pmetric = pmetric)
    }

    balance_start_col <- "matched_start_year"
    if (weighted_method == "equal_start_window") {
      paired_df <- add_start_window_group(paired_df, "matched_start_year", start_window_width, start_window_anchor)
      balance_start_col <- "matched_start_group"
    }
    n_ok <- nrow(paired_df)
    if (n_ok < min_pairs) {
      message("Skipping ", v_map, " / ", pmetric, ": only ", n_ok, " matched respondents (min_pairs = ", min_pairs, ").")
      next
    }

    pair_weights <- if (weighted_method == "respondent_weighted") {
      dplyr::mutate(paired_df, AnalysisWeight = 1)
    } else {
      paired_df |>
        dplyr::group_by(.data[[balance_start_col]]) |>
        dplyr::mutate(AnalysisWeight = 1 / dplyr::n()) |>
        dplyr::ungroup()
    }
    instrument_window_lookup <- inst_var |>
      dplyr::transmute(
        matched_start_year = .data$start_year,
        InstrumentEndYear = .data$end_year,
        ObservedTrend = .data$ObservedTrend
      ) |>
      dplyr::distinct(.data$matched_start_year, .keep_all = TRUE)
    confusion_pair_rows[[mapping_key]] <- pair_weights |>
      dplyr::mutate(AnalysisWeightNormalized = .data$AnalysisWeight / sum(.data$AnalysisWeight)) |>
      dplyr::left_join(instrument_window_lookup, by = "matched_start_year") |>
      dplyr::transmute(
        LocationID = location_id,
        SurveyRow = .data$SurveyRow,
        SurveyID = .data$SurveyID,
        Variable = v_map,
        SurveyQuestions = question,
        Pmetric = pmetric,
        SurveyDurationYears = .data$duration_years,
        SurveyStartYear = .data$desired_start,
        InstrumentStartYear = .data$matched_start_year,
        InstrumentMatchedYears = .data$InstrumentEndYear - .data$matched_start_year + 1L,
        ObservedTrend = .data$ObservedTrend,
        ObservedInstrumentCategory = as.integer(.data$measured),
        PerceivedCategory = as.integer(.data$perceived),
        AnalysisWeight = .data$AnalysisWeight,
        AnalysisWeightNormalized = .data$AnalysisWeightNormalized
      )

    obs_metrics <- calculate_alignment_metrics(paired_df, weighted_method, balance_start_col, n_categories, neutral_categories)
    conf_use <- calculate_alignment_confusion(paired_df, weighted_method, balance_start_col, n_categories)
    confusion_diag_agreement <- sum(conf_use$weighted_prop[conf_use$measured == conf_use$perceived], na.rm = TRUE)
    confusion_within1_agreement <- sum(conf_use$weighted_prop[abs(conf_use$measured - conf_use$perceived) <= 1], na.rm = TRUE)
    direction_result <- calculate_directional_alignment(
      conf_df = conf_use, n_categories = n_categories, neutral_categories = neutral_categories
    )
    direction_metrics <- direction_result$metrics

    confusion_rows[[mapping_key]] <- dplyr::mutate(conf_use, Variable = v_map, SurveyQuestions = question, Pmetric = pmetric, .before = 1)
    direction_rows[[mapping_key]] <- direction_result$confusion |>
      dplyr::mutate(Variable = v_map, SurveyQuestions = question, Pmetric = pmetric) |>
      dplyr::select(
        "Variable", "SurveyQuestions", "Pmetric", "measured_direction",
        "perceived_direction", "weighted_count", "weighted_prop"
      )

    null_dist <- function(p_sim, metric) {
      get_alignment_metric_dist_from_psim(paired_df, p_sim, metric, weighted_method, balance_start_col, n_categories)
    }
    p_sim_uniform <- simulate_perceived_from_probs(n_ok, n_null, rep(1 / n_categories, n_categories), n_categories)
    dist_uniform_nmae <- null_dist(p_sim_uniform, "nMAE")
    dist_uniform_nmbe <- null_dist(p_sim_uniform, "nMBE")
    w_emp <- get_weighted_category_probs(paired_df, "perceived", weighted_method, balance_start_col, n_categories)
    p_sim_emp <- simulate_perceived_from_probs(n_ok, n_null, w_emp, n_categories)
    dist_emp_nmae <- null_dist(p_sim_emp, "nMAE")
    dist_emp_nmbe <- null_dist(p_sim_emp, "nMBE")

    biased <- list()
    for (lam in lambda_grid) {
      probs_biased <- make_probs(lam, bias_profile, n_categories)
      p_sim_biased <- simulate_perceived_from_probs(n_ok, n_null, probs_biased, n_categories)
      dist_biased_nmae <- null_dist(p_sim_biased, "nMAE")
      dist_biased_nmbe <- null_dist(p_sim_biased, "nMBE")
      biased[[format(lam, nsmall = 2)]] <- list(lambda = lam, nmae = dist_biased_nmae, nmbe = dist_biased_nmbe)
      null_rows[[paste(mapping_key, lam, sep = "__")]] <- tibble::tibble(
        Variable = v_map,
        SurveyQuestions = question,
        Pmetric = pmetric,
        lambda = lam,
        obs_nMAE = obs_metrics$nMAE,
        obs_nMBE = obs_metrics$nMBE,
        obs_pct_uniform_left = mean(dist_uniform_nmae <= obs_metrics$nMAE) * 100,
        obs_pct_uniform_left_nMBE = mean(dist_uniform_nmbe <= obs_metrics$nMBE) * 100,
        obs_pct_biased_left = mean(dist_biased_nmae <= obs_metrics$nMAE) * 100,
        obs_pct_biased_left_nMBE = mean(dist_biased_nmbe <= obs_metrics$nMBE) * 100,
        obs_pct_emp_left = mean(dist_emp_nmae <= obs_metrics$nMAE) * 100,
        obs_pct_emp_left_nMBE = mean(dist_emp_nmbe <= obs_metrics$nMBE) * 100,
        biased_mean = mean(dist_biased_nmae),
        biased_q025 = as.numeric(stats::quantile(dist_biased_nmae, 0.025)),
        biased_q975 = as.numeric(stats::quantile(dist_biased_nmae, 0.975))
      )
    }

    rows[[mapping_key]] <- tibble::tibble(
      LocationID = location_id,
      Variable = v_map,
      SurveyQuestions = question,
      Pmetric = pmetric,
      weighted_method = weighted_method,
      n = n_ok,
      n_start_years = obs_metrics$n_start_years,
      obs_nMAE = obs_metrics$nMAE,
      obs_nMBE = obs_metrics$nMBE,
      flip_rate = obs_metrics$flip_rate,
      flip_severity = obs_metrics$flip_severity,
      confusion_diag_agreement = confusion_diag_agreement,
      confusion_within1_agreement = confusion_within1_agreement,
      direction_agreement = direction_metrics$direction_agreement,
      direction_flip_rate = direction_metrics$direction_flip_rate,
      neutral_disagreement_rate = direction_metrics$neutral_disagreement_rate,
      survey_more_positive_rate = direction_metrics$survey_more_positive_rate,
      survey_more_negative_rate = direction_metrics$survey_more_negative_rate,
      direction_bias = direction_metrics$direction_bias,
      direction_kappa = direction_metrics$direction_kappa
    )

    mappings[[mapping_key]] <- list(
      LocationID = location_id,
      Region = region,
      Variable = v_map,
      Source = comparisons$Source[ii],
      Unit = comparisons$Unit[ii],
      SurveyQuestions = question,
      Question = comparisons$Question[ii],
      Pmetric = pmetric,
      final_year = final_year,
      weighted_method = weighted_method,
      n_categories = n_categories,
      neutral_categories = neutral_categories,
      paired_df = paired_df,
      metrics = obs_metrics,
      confusion = conf_use,
      confusion_diag_agreement = confusion_diag_agreement,
      confusion_within1_agreement = confusion_within1_agreement,
      direction = direction_result,
      nulls = list(
        uniform = list(nmae = dist_uniform_nmae, nmbe = dist_uniform_nmbe),
        empirical = list(nmae = dist_emp_nmae, nmbe = dist_emp_nmbe, probs = w_emp),
        biased = biased
      ),
      trend_method_categories = dplyr::filter(inst_method_df, .data$Variable == v_map)
    )
  }

  metrics <- dplyr::bind_rows(rows)
  if (nrow(metrics) > 0) {
    metrics <- dplyr::arrange(metrics, .data$SurveyQuestions, .data$Variable)
  }
  instrument_match_df <- if (length(instrument_match_rows) == 0) {
    tibble::tibble(
      Variable = character(), SurveyQuestions = character(), Pmetric = character(),
      matched_start_year = integer(), MatchedRespondents = integer()
    )
  } else {
    dplyr::bind_rows(instrument_match_rows)
  }
  instrumental_detail <- instrumental_detail_base |>
    dplyr::left_join(
      instrument_match_df,
      by = c("Variable", "SurveyQuestions", "Pmetric", "start_year" = "matched_start_year")
    ) |>
    dplyr::mutate(MatchedRespondents = dplyr::coalesce(.data$MatchedRespondents, 0L)) |>
    dplyr::arrange(.data$SurveyQuestions, .data$Variable, .data$Pmetric, .data$start_year) |>
    dplyr::select(
      "LocationID", "Variable", "Source", "SurveyQuestions", "Pmetric",
      "period", "start_year", "end_year", "ObservedTrend", "ObservedInstrumentCategory", "MatchedRespondents"
    )
  confusion_pairs <- dplyr::bind_rows(confusion_pair_rows)
  if (nrow(confusion_pairs) > 0) {
    confusion_pairs <- dplyr::arrange(confusion_pairs, .data$SurveyQuestions, .data$Variable, .data$Pmetric, .data$SurveyRow)
  }

  list(
    metrics = metrics,
    null_comparison = dplyr::bind_rows(null_rows),
    instrumental_detail = instrumental_detail,
    confusion_pairs = confusion_pairs,
    confusion = dplyr::bind_rows(confusion_rows),
    direction_confusion = dplyr::bind_rows(direction_rows),
    mappings = mappings
  )
}

build_trend_method_category_df <- function(inst_raw, trend_methods, region, n_categories = 7) {
  trend_methods <- normalize_trend_methods(trend_methods)
  trend_methods <- trend_methods[paste0("category_", trend_methods) %in% names(inst_raw)]
  out <- purrr::map_dfr(trend_methods, function(method) {
    category_int <- to_int_category(inst_raw[[paste0("category_", method)]], n_categories = n_categories)
    tibble::tibble(
      Variable = as.character(inst_raw[["Variable"]]),
      start_year = as.integer(inst_raw[["start_year"]]),
      end_year = as.integer(inst_raw[["end_year"]]),
      Region = as.character(inst_raw[["Region"]]),
      trend_method = method,
      trend_method_label = trend_method_label(method),
      category = category_int,
      category_q = paste0("Q", category_int)
    )
  })
  if (nrow(out) == 0) {
    return(tibble::tibble(
      Variable = character(), start_year = integer(), end_year = integer(), Region = character(),
      trend_method = character(), trend_method_label = character(), category = integer(),
      category_q = character()
    ))
  }
  dplyr::filter(
    out,
    !is.na(.data$Variable), !is.na(.data$start_year), !is.na(.data$end_year),
    !is.na(.data$category), .data$Region == .env$region
  )
}
