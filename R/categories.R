#' Default neutral categories of an answer scale
#'
#' Returns the middle of a scale with `n_categories` answers. An odd number
#' of answers has one middle answer (4 on a 1-7 scale); an even number has
#' two (3 and 4 on a 1-6 scale). Answers below the neutral categories count
#' as "negative" and answers above them as "positive" in the direction
#' summaries, the flip metrics, and the Mann-Kendall p-value categories.
#'
#' To use different neutral categories, pass them as `neutral_categories` to
#' [build_analysis_config()], for example `neutral_categories = 4:5` on a
#' 1-8 scale.
#'
#' @param n_categories Number of answer categories.
#'
#' @return Integer vector with one or two category numbers.
#' @export
#' @examples
#' default_neutral_categories(7) # 4
#' default_neutral_categories(6) # 3 and 4
#' default_neutral_categories(5) # 3
default_neutral_categories <- function(n_categories = 7) {
  n <- check_n_categories(n_categories)
  if (n %% 2 == 1) {
    as.integer((n + 1) / 2)
  } else {
    as.integer(c(n / 2, n / 2 + 1))
  }
}

check_n_categories <- function(n_categories) {
  if (length(n_categories) != 1 || is.na(n_categories) || n_categories != round(n_categories) || n_categories < 3) {
    stop("n_categories must be one whole number of at least 3.", call. = FALSE)
  }
  as.integer(n_categories)
}

# Validates the neutral categories (or fills in the default) and returns them
# as a sorted integer vector of consecutive categories, with at least one
# category below and one above.
resolve_neutral_categories <- function(n_categories, neutral_categories = NULL) {
  n <- check_n_categories(n_categories)
  if (is.null(neutral_categories)) {
    return(default_neutral_categories(n))
  }
  neutral <- sort(unique(as.integer(neutral_categories)))
  ok <- length(neutral) >= 1 && !anyNA(neutral) &&
    all(diff(neutral) == 1) && min(neutral) > 1 && max(neutral) < n
  if (!ok) {
    stop("neutral_categories must be consecutive categories between 2 and ", n - 1,
      " (n_categories - 1), for example ", paste(default_neutral_categories(n), collapse = ":"), ".",
      call. = FALSE
    )
  }
  neutral
}

category_labels <- function(n_categories = 7) {
  paste0("Q", seq_len(n_categories))
}

#' Probabilities for the response-bias null
#'
#' Answer probabilities for the response-bias null of [compare_perception()]:
#' simulated respondents who favour certain answers regardless of the
#' instrumental record. The profile is a modelling choice, not an estimate
#' from survey data.
#'
#' There are three ways to set the profile:
#'
#' 1. **Default.** The two end categories and the neutral categories are
#'    favoured, with relative weights 36 (each end category), 44 (each
#'    neutral category), and 21 (every other category), scaled to sum to 1.
#'    On a 1-7 scale this gives
#'    `0.18, 0.105, 0.105, 0.22, 0.105, 0.105, 0.18`.
#' 2. **Your own favoured categories.** Give `favoured_categories`, and
#'    optionally their probabilities in `favoured_probs`; the other
#'    categories share the remaining probability equally. Without
#'    `favoured_probs`, each favoured category is twice as likely as each
#'    other category.
#' 3. **A complete profile.** Pass your own vector of `n_categories`
#'    probabilities as `bias_profile` to [compare_perception()] instead of
#'    using this function.
#'
#' @param n_categories Number of answer categories.
#' @param favoured_categories Categories that respondents pick more often.
#'   `NULL` (the default) favours the end categories and the neutral
#'   categories, as described above.
#' @param favoured_probs Probability of each favoured category, in the same
#'   order as `favoured_categories`. When every category is favoured, these
#'   are rescaled to sum to 1.
#' @param neutral_categories Neutral categories used by the default profile;
#'   `NULL` uses [default_neutral_categories()].
#'
#' @return `n_categories` probabilities that sum to 1.
#' @export
#' @examples
#' make_bias_profile() # 1-7 scale: ends and the middle answer favoured
#' make_bias_profile(6) # 1-6 scale: ends, 3, and 4 favoured
#'
#' # Respondents who favour the two highest answers
#' make_bias_profile(7, favoured_categories = 6:7)
#'
#' # The same, with chosen probabilities
#' make_bias_profile(7, favoured_categories = 6:7, favoured_probs = c(0.25, 0.25))
make_bias_profile <- function(n_categories = 7, favoured_categories = NULL, favoured_probs = NULL,
                              neutral_categories = NULL) {
  n <- check_n_categories(n_categories)
  if (is.null(favoured_categories)) {
    if (!is.null(favoured_probs)) {
      stop("Give favoured_categories together with favoured_probs.", call. = FALSE)
    }
    neutral <- resolve_neutral_categories(n, neutral_categories)
    weights <- rep(21, n)
    weights[c(1L, n)] <- 36
    weights[neutral] <- 44
    return(weights / sum(weights))
  }
  favoured_categories <- as.integer(favoured_categories)
  if (anyNA(favoured_categories) || anyDuplicated(favoured_categories) ||
    any(!favoured_categories %in% seq_len(n))) {
    stop("favoured_categories must be distinct categories from 1 to ", n, ".", call. = FALSE)
  }
  if (is.null(favoured_probs)) {
    weights <- rep(1, n)
    weights[favoured_categories] <- 2
    return(weights / sum(weights))
  }
  if (length(favoured_probs) != length(favoured_categories) || anyNA(favoured_probs) || any(favoured_probs < 0)) {
    stop("favoured_probs must give one non-negative probability per favoured category.", call. = FALSE)
  }
  others <- setdiff(seq_len(n), favoured_categories)
  profile <- numeric(n)
  if (length(others) == 0) {
    profile[favoured_categories] <- favoured_probs / sum(favoured_probs)
    return(profile)
  }
  remainder <- 1 - sum(favoured_probs)
  if (remainder < -1e-12) {
    stop("favoured_probs must sum to at most 1.", call. = FALSE)
  }
  profile[favoured_categories] <- favoured_probs
  profile[others] <- max(remainder, 0) / length(others)
  profile
}

#' Default category colours
#'
#' Diverging colours from dark blue (category 1) through white (the middle)
#' to dark red (the highest category), named `Q1`, `Q2`, and so on. Scales
#' other than seven categories interpolate the seven reference colours.
#'
#' @param n_categories Number of categories.
#'
#' @return Named character vector of colours.
#' @export
#' @examples
#' default_q_palette()
#' default_q_palette(5)
default_q_palette <- function(n_categories = 7) {
  n <- check_n_categories(n_categories)
  anchors <- c("#001f4d", "#0066cc", "#99ccff", "#ffffff", "#ff9999", "#cc0000", "#7f0000")
  colours <- if (n == 7) anchors else tolower(grDevices::colorRampPalette(anchors)(n))
  stats::setNames(colours, category_labels(n))
}

# Direction labels such as "Negative (<4)", "Neutral (=4)", "Positive (>4)".
direction_labels <- function(neutral_categories) {
  lo <- min(neutral_categories)
  hi <- max(neutral_categories)
  neutral_text <- if (lo == hi) paste0("=", lo) else paste0(lo, "-", hi)
  c(
    sprintf("Negative (<%d)", lo),
    sprintf("Neutral (%s)", neutral_text),
    sprintf("Positive (>%d)", hi)
  )
}

# -1 below the neutral categories, 0 within them, 1 above them.
direction_value <- function(x, neutral_categories) {
  lo <- min(neutral_categories)
  hi <- max(neutral_categories)
  ifelse(is.na(x), NA_real_, ifelse(x < lo, -1, ifelse(x > hi, 1, 0)))
}

# Answer wording on figures ----------------------------------------------
#
# `answer_labels` is a character vector with one entry per category, for
# example c("Much cooler", "", "", "About the same", "", "", "Much hotter").
# Empty or NA entries leave that category unlabelled.

check_answer_labels <- function(answer_labels, n_categories) {
  if (is.null(answer_labels)) {
    return(rep("", n_categories))
  }
  answer_labels <- as.character(unlist(answer_labels, use.names = FALSE))
  if (length(answer_labels) != n_categories) {
    stop("`answer_labels` must have one entry per category (", n_categories, "), got ",
      length(answer_labels), ".",
      call. = FALSE
    )
  }
  answer_labels[is.na(answer_labels)] <- ""
  answer_labels
}

# Legend labels such as "Q1 Much cooler", "Q2", ...
answer_legend_labels <- function(answer_labels, n_categories) {
  wording <- check_answer_labels(answer_labels, n_categories)
  q <- category_labels(n_categories)
  stats::setNames(ifelse(nzchar(wording), paste(q, wording), q), q)
}

# Axis labels such as "1\nMuch cooler", "2", ...
answer_axis_labels <- function(answer_labels, n_categories) {
  wording <- check_answer_labels(answer_labels, n_categories)
  i <- as.character(seq_len(n_categories))
  ifelse(nzchar(wording), paste0(i, "\n", wording), i)
}

# The labels for one survey question: `answer_labels` is either one vector
# used for every question, or a list of vectors named by question ID.
answer_labels_for <- function(answer_labels, survey_question) {
  if (is.null(answer_labels) || !is.list(answer_labels)) {
    return(answer_labels)
  }
  if (length(survey_question) != 1 || is.na(survey_question)) {
    return(NULL)
  }
  answer_labels[[survey_question]]
}
