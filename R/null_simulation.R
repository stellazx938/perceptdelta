#' Fit an ARIMA model to an annual series
#'
#' Uses [forecast::auto.arima()] with non-seasonal models, no deterministic
#' drift, and a mean term where applicable. Order selection uses the default
#' AICc criterion with `stepwise = FALSE` and `approximation = FALSE`.
#' Differencing is selected automatically, so the fitted model may be
#' integrated. Excluding deterministic drift does not rule out stochastic
#' trends or establish a physical explanation for the observed variation.
#'
#' The `"no_trend"` fit defines the instrumental null distribution.
#' The optional `"with_trend"` fit includes `t` as a regression covariate.
#'
#' @param df A data frame with columns `value` (annual values) and `t`
#'   (1, 2, 3, ...).
#' @param model_key `"no_trend"` (the model used by the method) or
#'   `"with_trend"` (adds a linear time term, for comparison).
#'
#' @return A fitted `Arima` model, or `NULL` when the series has fewer than
#'   eight finite values or the fit fails. Fitting errors produce a message.
#' @export
#' @examples
#' # A 40-year series where each year partly follows the previous year
#' set.seed(1)
#' df <- data.frame(value = as.numeric(arima.sim(list(ar = 0.4), 40)), t = 1:40)
#'
#' fit <- fit_arima_safe(df)
#' fit
fit_arima_safe <- function(df, model_key = c("no_trend", "with_trend")) {
  model_key <- match.arg(model_key)
  series <- as.numeric(df$value)
  t <- as.numeric(df$t)
  filter_valid <- is.finite(series) & is.finite(t)
  series <- series[filter_valid]
  t <- t[filter_valid]
  if (length(series) < 8) {
    return(NULL)
  }

  tryCatch(
    {
      if (model_key == "with_trend") {
        trend_xreg <- matrix(t, ncol = 1)
        colnames(trend_xreg) <- "trend"
        forecast::auto.arima(
          series,
          seasonal = FALSE,
          xreg = trend_xreg,
          allowdrift = FALSE,
          allowmean = TRUE,
          stepwise = FALSE,
          approximation = FALSE
        )
      } else {
        forecast::auto.arima(
          series,
          seasonal = FALSE,
          allowdrift = FALSE,
          allowmean = TRUE,
          stepwise = FALSE,
          approximation = FALSE
        )
      }
    },
    error = function(e) {
      message("ARIMA fit failed for ", model_key, " model: ", e$message)
      NULL
    }
  )
}

extract_arima_diagnostics <- function(fit) {
  if (is.null(fit)) {
    return(list(
      order = NA_character_, drift = NA_real_, trend = NA_real_, mean = NA_real_,
      intercept = NA_real_, sigma = NA_real_, AIC = NA_real_, AICc = NA_real_, BIC = NA_real_
    ))
  }
  coef_vec <- tryCatch(stats::coef(fit), error = function(e) NULL)
  coef_names <- names(coef_vec)
  get_coef <- function(possible_names) {
    if (is.null(coef_vec) || length(coef_vec) < 1 || is.null(coef_names)) {
      return(NA_real_)
    }
    idx <- which(coef_names %in% possible_names)
    if (length(idx) < 1) {
      return(NA_real_)
    }
    unname(as.numeric(coef_vec[idx[1]]))
  }
  list(
    order = tryCatch(paste(forecast::arimaorder(fit), collapse = ","), error = function(e) NA_character_),
    drift = get_coef("drift"),
    trend = get_coef(c("trend", "t", "xreg")),
    mean = get_coef("mean"),
    intercept = get_coef("intercept"),
    sigma = tryCatch(as.numeric(sqrt(fit$sigma2)), error = function(e) NA_real_),
    AIC = tryCatch(as.numeric(fit$aic), error = function(e) NA_real_),
    AICc = tryCatch(as.numeric(fit$aicc), error = function(e) NA_real_),
    BIC = tryCatch(as.numeric(fit$bic), error = function(e) NA_real_)
  )
}

# Simulate one series of length L: random noise passed through the fitted
# AR/MA structure, plus the fitted mean (and any drift or trend terms).
simulate_arima_replicate <- function(fit,
                                     L,
                                     t = seq_len(L),
                                     boot_method = c("gaussian", "residual"),
                                     recenter = FALSE) {
  boot_method <- match.arg(boot_method)
  if (is.null(fit)) {
    return(rep(NA_real_, L))
  }

  coefs <- stats::coef(fit)
  coef_names <- names(coefs)
  ord <- forecast::arimaorder(fit)
  p <- unname(ord["p"])
  d <- unname(ord["d"])
  q <- unname(ord["q"])
  ar_coefs <- coefs[grepl("^ar", coef_names)]
  ma_coefs <- coefs[grepl("^ma", coef_names)]

  model_list <- list(order = c(p, d, q))
  if (length(ar_coefs) > 0) model_list$ar <- as.numeric(ar_coefs)
  if (length(ma_coefs) > 0) model_list$ma <- as.numeric(ma_coefs)

  if (boot_method == "gaussian") {
    sim_error <- as.numeric(stats::arima.sim(model = model_list, n = L, sd = sqrt(fit$sigma2)))
  } else {
    innov <- as.numeric(stats::residuals(fit))
    innov <- innov[is.finite(innov)]
    innov <- innov - mean(innov)
    if (length(innov) < 2) {
      return(rep(NA_real_, L))
    }
    sim_error <- as.numeric(stats::arima.sim(
      model = model_list,
      n = L,
      innov = sample(innov, size = L, replace = TRUE)
    ))
  }

  sim_error <- as.numeric(sim_error)
  if (length(sim_error) < L) sim_error <- c(sim_error, rep(NA_real_, L - length(sim_error)))
  if (length(sim_error) > L) sim_error <- utils::tail(sim_error, L)

  deterministic <- rep(0, L)
  if ("mean" %in% coef_names) deterministic <- deterministic + unname(coefs["mean"])
  if ("intercept" %in% coef_names) deterministic <- deterministic + unname(coefs["intercept"])
  if ("drift" %in% coef_names) deterministic <- deterministic + unname(coefs["drift"]) * t
  if ("trend" %in% coef_names) deterministic <- deterministic + unname(coefs["trend"]) * t
  if ("t" %in% coef_names) deterministic <- deterministic + unname(coefs["t"]) * t
  if ("xreg" %in% coef_names) deterministic <- deterministic + unname(coefs["xreg"]) * t

  sim_y <- deterministic + sim_error
  if (recenter) {
    observed_mean <- tryCatch(mean(as.numeric(fit$x), na.rm = TRUE), error = function(e) NA_real_)
    if (is.finite(observed_mean)) {
      sim_y <- sim_y - mean(sim_y, na.rm = TRUE) + observed_mean
    }
  }
  sim_y
}

#' Simulate full-record ARIMA trajectories
#'
#' Generates `n_sims` trajectories from a model fitted by [fit_arima_safe()].
#' Each trajectory covers the full record and is reused across its trend
#' windows. The instrumental null uses the `"no_trend"` fit; simulated
#' trajectories can have non-zero trends, including stochastic trends when
#' the fitted model is integrated.
#'
#' Innovations are passed through [stats::arima.sim()] and fitted mean or
#' regression terms are added. Innovations are normal with the fitted
#' variance (`"gaussian"`) or resampled from centred finite residuals
#' (`"residual"`). The residual option supplies resampled innovations for
#' the record; startup innovations retain [stats::arima.sim()] defaults.
#' Set the random seed before simulation; see [seed_for_series()].
#'
#' @param fit A model from [fit_arima_safe()]. With `NULL`, the result is all
#'   `NA`.
#' @param n_obs Length of each simulated series (the number of years).
#' @param n_sims Number of simulated series.
#' @param boot_method `"gaussian"` or `"residual"`, as described above.
#'
#' @return A numeric matrix with one row per year and one column per
#'   simulated series (named `sim_1`, `sim_2`, ...).
#' @export
#' @examples
#' set.seed(1)
#' df <- data.frame(value = as.numeric(arima.sim(list(ar = 0.4), 40)), t = 1:40)
#' fit <- fit_arima_safe(df)
#'
#' # Five simulated 40-year series
#' sims <- simulate_arima_trajectories(fit, n_obs = 40, n_sims = 5)
#' dim(sims)
#'
#' # Sen slopes under the fitted ARIMA null
#' apply(sims, 2, trend_estimate, trend_method = "sen_slope")
simulate_arima_trajectories <- function(fit,
                                        n_obs,
                                        n_sims = 2000,
                                        boot_method = c("gaussian", "residual")) {
  boot_method <- match.arg(boot_method)
  n_obs <- as.integer(n_obs)
  n_sims <- as.integer(n_sims)
  if (is.na(n_obs) || n_obs < 1 || is.na(n_sims) || n_sims < 1) {
    return(matrix(NA_real_, nrow = max(0, n_obs), ncol = max(0, n_sims)))
  }

  sims <- matrix(NA_real_, nrow = n_obs, ncol = n_sims)
  sim_t <- seq_len(n_obs)
  for (i in seq_len(n_sims)) {
    sim <- as.numeric(simulate_arima_replicate(fit = fit, L = n_obs, t = sim_t, boot_method = boot_method))
    if (length(sim) < n_obs) {
      sim <- c(sim, rep(NA_real_, n_obs - length(sim)))
    }
    if (length(sim) > n_obs) {
      sim <- utils::tail(sim, n_obs)
    }
    sims[, i] <- sim
  }
  colnames(sims) <- paste0("sim_", seq_len(n_sims))
  sims
}

# Window statistics reuse full-record draws, with rows matched by year.
simulated_window_trends_from_sims <- function(sim_matrix,
                                              window_years,
                                              sim_years = NULL,
                                              trend_methods = trend_methods_default) {
  trend_methods <- normalize_trend_methods(trend_methods)
  empty <- stats::setNames(lapply(trend_methods, function(x) numeric()), trend_methods)
  if (is.null(sim_matrix) || is.null(dim(sim_matrix)) || ncol(sim_matrix) < 1) {
    return(empty)
  }
  if (length(window_years) < 6) {
    return(empty)
  }
  if (!is.null(sim_years)) {
    match_idx <- match(window_years, sim_years)
    keep_year <- !is.na(match_idx)
    idx <- match_idx[keep_year]
    t_window <- as.numeric(window_years[keep_year])
  } else {
    idx <- seq_len(nrow(sim_matrix))
    t_window <- as.numeric(window_years[seq_along(idx)])
  }
  if (length(idx) < 6) {
    return(empty)
  }
  sim_window <- sim_matrix[idx, , drop = FALSE]
  stats::setNames(
    lapply(trend_methods, function(method) {
      vals <- apply(sim_window, 2, function(x) trend_estimate(x, trend_method = method, t = t_window))
      vals[is.finite(vals)]
    }),
    trend_methods
  )
}

#' Random seed for one series
#'
#' Converts the text key `"base_seed|region|source|varname|model_key"` into
#' an integer seed with a polynomial hash of its UTF-8 bytes (base 131,
#' modulo 2147483646). Per-series seeds make simulation draws independent of
#' job order for fixed inputs, settings, and software versions. Renaming a
#' location, source, or variable changes its seed.
#'
#' @param region,source,varname,model_key Location name, data source (an
#'   empty string when the variable has none), variable name, and model name.
#' @param base_seed Any whole number; change it to get a different, but
#'   still reproducible, set of simulations.
#'
#' @return A positive whole number.
#' @export
#' @examples
#' seed_for_series("Example County, EX", "nclim", "meananomanntemp", "full_record_no_trend")
#'
#' # A different base seed gives a different seed for the same series
#' seed_for_series("Example County, EX", "nclim", "meananomanntemp", "full_record_no_trend",
#'   base_seed = 1
#' )
seed_for_series <- function(region, source, varname, model_key, base_seed = 2025) {
  key <- paste(base_seed, region, source, varname, model_key, sep = "|")
  bytes <- utf8ToInt(enc2utf8(key))
  hash <- 0
  for (byte in bytes) {
    hash <- (hash * 131 + byte) %% 2147483646
  }
  as.integer(hash + 1)
}

#' Mix equal answer probabilities with a bias profile
#'
#' Gives the answer probabilities of the response-bias null for one mixing
#' proportion `lambda`: `(1 - lambda) * equal + lambda * bias_probs`, where
#' `equal` gives every answer probability `1 / n_categories`. With
#' `lambda = 0` every answer is equally likely; with `lambda = 1` answers
#' follow the bias profile exactly. See [make_bias_profile()] for the
#' default profile and how to choose another.
#'
#' @param lambda Share of the bias profile in the mix, from 0 to 1.
#' @param bias_probs Probability of each answer under the bias profile
#'   (`n_categories` values that sum to 1).
#' @param n_categories Number of answer categories.
#'
#' @return `n_categories` probabilities that sum to 1.
#' @export
#' @examples
#' bias <- make_bias_profile(7) # ends and middle answer favoured
#' make_probs(0, bias) # all answers equally likely
#' make_probs(0.5, bias) # half-way mix
#' make_probs(1, bias) # the bias profile itself
make_probs <- function(lambda, bias_probs, n_categories = 7) {
  u <- rep(1 / n_categories, n_categories)
  p <- (1 - lambda) * u + lambda * bias_probs
  p / sum(p)
}

#' Simulate survey answers
#'
#' Draws random answers (1 to `n_categories`) for `n` respondents, `B`
#' times, with the given probability for each answer. Each column is one
#' simulated survey. [get_alignment_metric_dist_from_psim()] compares these
#' answers with fixed instrumental categories to obtain the perception null
#' distributions.
#'
#' @param n Number of respondents.
#' @param B Number of simulated surveys.
#' @param probs Probability of each answer (`n_categories` values), for
#'   example from [make_probs()] or [get_weighted_category_probs()].
#' @param n_categories Number of answer categories.
#'
#' @return An integer matrix with one row per respondent and one column per
#'   simulated survey.
#' @export
#' @examples
#' # Four simulated surveys of three respondents answering at random
#' set.seed(1)
#' simulate_perceived_from_probs(n = 3, B = 4, probs = rep(1 / 7, 7))
simulate_perceived_from_probs <- function(n, B, probs, n_categories = 7) {
  matrix(sample.int(n_categories, size = n * B, replace = TRUE, prob = probs), nrow = n, ncol = B)
}

#' nMAE or nMBE for simulated survey answers
#'
#' Computes nMAE or nMBE for each simulated survey, comparing the simulated
#' answers with fixed instrumental categories. Only the answers are
#' simulated; the instrumental categories stay as observed. A lower nMAE
#' means closer agreement under the specified answer probabilities.
#'
#' Respondents are weighted as in [calculate_alignment_metrics()]: equally
#' for `"respondent_weighted"`, and by 1 / (number of respondents sharing the
#' group defined by `start_col`) for the other methods. For equal-window
#' weighting, first create blocks with [add_start_window_group()].
#'
#' @param paired_df Matched respondents from [make_matched_pair_df()], in the
#'   same order as the rows of `p_sim`.
#' @param p_sim Simulated answers from [simulate_perceived_from_probs()].
#' @param metric `"nMAE"` or `"nMBE"`.
#' @inheritParams calculate_alignment_metrics
#'
#' @return One metric value per simulated survey.
#' @export
#' @examples
#' # Three respondents and their instrumental categories
#' pairs <- data.frame(matched_start_year = c(1990, 1990, 2000), measured = c(5, 6, 7))
#'
#' # nMAE of 1000 surveys with random answers
#' set.seed(1)
#' p_sim <- simulate_perceived_from_probs(3, 1000, rep(1 / 7, 7))
#' summary(get_alignment_metric_dist_from_psim(pairs, p_sim, "nMAE", "equal_start_year"))
get_alignment_metric_dist_from_psim <- function(paired_df, p_sim, metric = "nMAE",
                                                weighted_method = "respondent_weighted",
                                                start_col = "matched_start_year",
                                                n_categories = 7) {
  metric_key <- tolower(metric)
  if (!(metric_key %in% c("nmae", "nmbe"))) {
    stop("metric must be \"nMAE\" or \"nMBE\", not \"", metric, "\"")
  }
  if (nrow(p_sim) != nrow(paired_df)) {
    stop("p_sim must have the same number of rows as paired_df.")
  }
  check_weighted_method(weighted_method)
  valid <- !is.na(paired_df$measured) & paired_df$measured %in% seq_len(n_categories)
  if (weighted_method != "respondent_weighted") {
    valid <- valid & !is.na(paired_df[[start_col]])
  }
  if (!any(valid)) {
    return(rep(NA_real_, ncol(p_sim)))
  }
  m_use <- paired_df$measured[valid]
  p_sim_use <- p_sim[valid, , drop = FALSE]
  if (weighted_method == "respondent_weighted") {
    w <- rep(1, length(m_use))
  } else {
    start_vals <- paired_df[[start_col]][valid]
    n_by_start <- table(start_vals)
    w <- 1 / as.numeric(n_by_start[as.character(start_vals)])
  }
  if (metric_key == "nmae") {
    colSums(abs(p_sim_use - m_use) * w) / sum(w) / (n_categories - 1)
  } else {
    colSums((p_sim_use - m_use) * w) / sum(w) / (n_categories - 1)
  }
}
