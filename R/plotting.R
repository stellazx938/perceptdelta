
save_plot_file <- function(plot, file, width, height, dpi, bg = NULL) {
  if (!is.null(file)) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    if (is.null(bg)) {
      ggplot2::ggsave(file, plot, width = width, height = height, dpi = dpi)
    } else {
      ggplot2::ggsave(file, plot, width = width, height = height, dpi = dpi, bg = bg)
    }
  }
  plot
}

variable_unit <- function(config, varname) {
  if (is.null(config)) {
    return("units")
  }
  out <- unname(config$variable_unit_map[as.character(varname)])
  out[is.na(out)] <- "units"
  out
}

year_axis_label <- function(year_column) {
  if (identical(year_column, "wateryear")) "Water year" else "Year"
}

# Black text on light tiles, white text on dark ones.
text_colour_for <- function(fill) {
  rgb <- grDevices::col2rgb(fill) / 255
  luminance <- 0.299 * rgb[1, ] + 0.587 * rgb[2, ] + 0.114 * rgb[3, ]
  ifelse(luminance < 0.5, "white", "grey15")
}

nice_seq_by_10 <- function(min_year, max_year) {
  seq(floor(min_year / 10) * 10, ceiling(max_year / 10) * 10, by = 10)
}

compute_pretty_limits <- function(x, symmetric = FALSE, pad_frac = 0.08, default_pad = 1) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) < 1) {
    return(c(-1, 1))
  }
  xr <- range(x, na.rm = TRUE)
  if (symmetric) {
    m <- max(abs(xr))
    if (!is.finite(m) || m == 0) m <- 1
    pad <- max(m * pad_frac, 1e-6)
    c(-(m + pad), m + pad)
  } else if (diff(xr) == 0) {
    pad <- max(abs(xr[1]) * pad_frac, default_pad)
    xr + c(-pad, pad)
  } else {
    pad <- diff(xr) * pad_frac
    c(xr[1] - pad, xr[2] + pad)
  }
}

#' Plot annual observations and their Sen trend line
#'
#' Shows the annual values of one window as bars, with a line of the Sen
#' slope passing through the mean of the values (not the Theil-Sen median
#' intercept). A note in the corner gives the Sen slope per decade,
#' the Mann-Kendall test p-value, and the number, mean, standard deviation,
#' coefficient of variation, and interquartile range of the values. The
#' Mann-Kendall test is separate from the fitted ARIMA null comparison.
#'
#' @param window_df A data frame with the year column and `value` for one
#'   window, for example `res$windows[["1976-2025"]]` where `res` is a result
#'   of [analyze_instrumental_series()].
#' @param region,varname Location name and variable name for the title.
#' @param period_label The window, for example `"1976-2025"`, shown under
#'   the title.
#' @param config Optional result of [build_analysis_config()]; supplies the
#'   unit for the axis label.
#' @param y_limits Optional y-axis range, `c(lower, upper)`.
#' @param year_column Name of the year column.
#' @param file Optional path; when given, the figure is also saved there as
#'   a PNG file.
#'
#' @return A ggplot object, or invisibly `NULL` when the window has too few
#'   values for a trend.
#' @export
#' @examples
#' df <- data.frame(wateryear = 1981:2010, value = 10 + 0.02 * (1:30) + sin(1:30))
#' plot_trend_timeseries(df, "Example County", "temperature", "1981-2010")
plot_trend_timeseries <- function(window_df, region, varname, period_label, config = NULL,
                                  y_limits = NULL, year_column = "wateryear", file = NULL) {
  sub <- dplyr::arrange(window_df, .data[[year_column]])
  sub$plot_year <- sub[[year_column]]
  slope_dec <- sen_slope_dec(sub$value)
  mk_p <- mk_pval_safe(sub$value)
  slope_per_year <- sen_slope_year(sub$value)
  if (is.na(slope_per_year)) {
    return(invisible(NULL))
  }
  unit <- variable_unit(config, varname)
  t_index <- seq_len(nrow(sub))
  intercept <- mean(sub$value, na.rm = TRUE) - slope_per_year * mean(t_index, na.rm = TRUE)
  sub$sen_line <- intercept + slope_per_year * t_index
  if (is.null(y_limits)) y_limits <- compute_pretty_limits(sub$value, symmetric = FALSE, pad_frac = 0.05)
  y_span <- diff(y_limits)
  if (!is.finite(y_span) || y_span <= 0) y_span <- 1

  ann_text <- paste0(
    "Sen slope = ", sprintf("%.3f", slope_dec), " ", unit, " per decade",
    "\nM-K p = ", ifelse(is.na(mk_p), "NA", sprintf("%.4f", mk_p)),
    "\n", format_window_summary_stats(sub$value)
  )
  x_annot <- min(sub$plot_year, na.rm = TRUE) + 0.02 * diff(range(sub$plot_year, na.rm = TRUE))
  y_annot <- y_limits[2] - 0.06 * y_span

  p <- ggplot2::ggplot(sub, ggplot2::aes(x = .data$plot_year, y = .data$value)) +
    ggplot2::geom_col(fill = "grey85", color = "grey70", linewidth = 0.2, width = 0.85) +
    ggplot2::geom_line(ggplot2::aes(y = .data$sen_line), color = "black", linewidth = 0.8) +
    ggplot2::annotate("text", x = x_annot, y = y_annot, label = ann_text, hjust = 0, vjust = 1, size = 3.0) +
    ggplot2::labs(
      title = paste(region, varname, sep = " - "),
      subtitle = period_label,
      x = year_axis_label(year_column),
      y = paste0(varname, " (", unit, ")")
    ) +
    ggplot2::coord_cartesian(ylim = y_limits) +
    ggplot2::scale_x_continuous(breaks = nice_seq_by_10(min(sub$plot_year, na.rm = TRUE), max(sub$plot_year, na.rm = TRUE))) +
    ggplot2::theme_classic()
  save_plot_file(p, file, width = 9, height = 4.5, dpi = 160)
}

prepare_density_hist_df <- function(sim_slopes, obs_slope, display_min, display_max, nbins = 30,
                                    n_categories = 7, palette = default_q_palette(n_categories)) {
  labels <- category_labels(n_categories)
  middle_label <- labels[ceiling((n_categories + 1) / 2)]
  sim_slopes <- sim_slopes[is.finite(sim_slopes)]
  if (length(sim_slopes) < 10) {
    return(NULL)
  }
  n_breaks <- n_categories + 1
  qbreaks <- stats::quantile(sim_slopes, probs = seq(0, 1, length.out = n_breaks), na.rm = TRUE)
  if (any(diff(qbreaks) <= 0)) {
    rng <- range(sim_slopes, na.rm = TRUE)
    qbreaks <- if (diff(rng) == 0) {
      seq(rng[1] - 1e-6, rng[2] + 1e-6, length.out = n_breaks)
    } else {
      seq(rng[1], rng[2], length.out = n_breaks)
    }
  }
  bins <- seq(display_min, display_max, length.out = nbins + 1)
  bins[1] <- min(bins[1], min(sim_slopes, na.rm = TRUE) - 1e-8)
  bins[length(bins)] <- max(bins[length(bins)], max(sim_slopes, na.rm = TRUE) + 1e-8)
  h <- graphics::hist(sim_slopes, breaks = bins, plot = FALSE)
  mids <- 0.5 * (h$breaks[-1] + h$breaks[-length(h$breaks)])

  dom_cat <- vapply(seq_along(mids), function(i) {
    lo <- h$breaks[i]
    hi <- h$breaks[i + 1]
    idx <- which(sim_slopes >= lo & sim_slopes < hi)
    if (i == length(mids)) idx <- which(sim_slopes >= lo & sim_slopes <= hi)
    if (length(idx) == 0) {
      return(NA_character_)
    }
    vals <- cut(sim_slopes[idx], breaks = qbreaks, labels = labels, include.lowest = TRUE)
    names(sort(table(vals), decreasing = TRUE))[1]
  }, character(1))
  dom_cat[is.na(dom_cat)] <- middle_label

  hist_df <- data.frame(
    mids = mids,
    counts = h$counts,
    dom_cat = factor(dom_cat, levels = labels),
    dom_qshort = factor(short_q_label(dom_cat), levels = names(palette)),
    outline_col = ifelse(dom_cat == middle_label, "grey90", NA_character_),
    stringsAsFactors = FALSE
  )
  obs_qcat <- quantile_category(obs_slope, sim_slopes, n_categories = n_categories)
  obs_fill_col <- unname(palette[obs_qcat])
  if (length(obs_fill_col) != 1 || is.na(obs_fill_col)) obs_fill_col <- "#DDDDDD"
  obs_bin <- findInterval(obs_slope, h$breaks, rightmost.closed = TRUE, all.inside = TRUE)
  obs_bar_count <- h$counts[obs_bin]
  # The vertical offset separates the observed point from the histogram;
  # its height is not a probability or an additional trend statistic.
  list(
    hist_df = hist_df,
    point_df = data.frame(
      obs_slope = obs_slope, obs_qcat = obs_qcat, obs_fill_col = obs_fill_col,
      obs_bar_count = obs_bar_count,
      dot_y = obs_bar_count + max(0.5, 0.06 * max(h$counts, na.rm = TRUE)),
      stringsAsFactors = FALSE
    ),
    max_count = max(h$counts, na.rm = TRUE)
  )
}

compute_density_ymax <- function(sim_list, nbins = 30, display_min, display_max) {
  sim_list <- sim_list[lengths(sim_list) > 0]
  if (length(sim_list) == 0) {
    return(1)
  }
  bins_template <- seq(display_min, display_max, length.out = nbins + 1)
  max_count <- 0
  for (sim_slopes in sim_list) {
    sim_slopes <- sim_slopes[is.finite(sim_slopes)]
    if (length(sim_slopes) < 1) next
    bins <- bins_template
    bins[1] <- min(bins[1], min(sim_slopes, na.rm = TRUE) - 1e-8)
    bins[length(bins)] <- max(bins[length(bins)], max(sim_slopes, na.rm = TRUE) + 1e-8)
    h <- graphics::hist(sim_slopes, breaks = bins, plot = FALSE)
    max_count <- max(max_count, max(h$counts, na.rm = TRUE))
  }
  if (!is.finite(max_count) || max_count <= 0) max_count <- 1
  max_count * 1.20
}

#' Plot observed and simulated Sen slopes
#'
#' Shows, for one window, a histogram of the Sen slopes of the simulated
#' no-trend series, with the observed Sen slope marked by a point above it.
#' Bars use the most frequent quantile-bin category among their simulated
#' slopes; the observed point uses [quantile_category()]. If quantile
#' breaks are not distinct, bar categories use equally spaced value bins
#' instead. Colours describe the simulated distribution.
#'
#' Slopes and colours are on the variable's own scale, before multiplication
#' by `Direction`. For a variable with `Direction = -1`, the colours are
#' therefore the mirror image of the categories used in the perception
#' comparison.
#'
#' @param sim_slopes Sen slopes (per decade) of the simulated series for the
#'   window, for example `res$plot_jobs[[i]]$sim_slopes` from
#'   [analyze_instrumental_series()].
#' @param obs_slope The observed Sen slope for the window.
#' @param region,varname,period_label Location name, variable name, and
#'   window, used in the title.
#' @param config Optional result of [build_analysis_config()]; supplies the
#'   unit and the number of categories.
#' @param display_limits Optional x-axis range. By default the range is
#'   centred on zero and extends 10% beyond the most extreme slope.
#' @param nbins Number of histogram bars.
#' @param model_label Model description shown under the title.
#' @param summary_stats_text Optional summary of the window's values, shown
#'   under the title (`res$plot_jobs[[i]]$summary_stats_text`).
#' @param n_categories Number of categories; taken from `config` when it is
#'   given.
#' @param palette Colours of the categories.
#' @param answer_labels Optional answer wording, one entry per category, for
#'   example `c("Much cooler", "", "", "About the same", "", "", "Much hotter")`.
#'   Non-empty entries are added to the legend (`"Q1 Much cooler"`); empty or
#'   `NA` entries keep the plain label (`"Q2"`). By default only `Q1`, `Q2`,
#'   and so on are shown.
#' @param file Optional path; when given, the figure is also saved there as
#'   a PNG file.
#'
#' @return A ggplot object, or invisibly `NULL` when fewer than ten simulated
#'   slopes are available.
#' @export
#' @examples
#' # 500 simulated slopes and an observed slope of 0.15 per decade
#' set.seed(1)
#' plot_null_density(rnorm(500, 0, 0.1), 0.15, "Example County", "temperature", "1981-2010")
plot_null_density <- function(sim_slopes, obs_slope, region, varname, period_label, config = NULL,
                              display_limits = NULL, nbins = 30, model_label = "Full record, no trend",
                              summary_stats_text = NULL,
                              n_categories = if (is.null(config)) 7 else config$n_categories,
                              palette = default_q_palette(n_categories), answer_labels = NULL,
                              file = NULL) {
  if (is.null(display_limits)) {
    display_limits <- compute_pretty_limits(c(sim_slopes, obs_slope), symmetric = TRUE, pad_frac = 0.10, default_pad = 0.1)
  }
  display_min <- display_limits[1]
  display_max <- display_limits[2]
  y_axis_max <- compute_density_ymax(list(sim_slopes), nbins = nbins, display_min = display_min, display_max = display_max)
  prep <- prepare_density_hist_df(sim_slopes, obs_slope, display_min, display_max, nbins,
    n_categories = n_categories, palette = palette
  )
  if (is.null(prep)) {
    return(invisible(NULL))
  }
  density_subtitle <- paste(period_label, model_label, sep = " | ")
  if (!is.null(summary_stats_text) && length(summary_stats_text) == 1 && !is.na(summary_stats_text) && nzchar(summary_stats_text)) {
    density_subtitle <- paste(period_label, paste0(model_label, " (", summary_stats_text, ")"), sep = " | ")
  }
  q_labels <- answer_legend_labels(answer_labels, n_categories)
  unit <- variable_unit(config, varname)

  p <- ggplot2::ggplot(prep$hist_df, ggplot2::aes(x = .data$mids, y = .data$counts)) +
    ggplot2::geom_col(
      ggplot2::aes(fill = .data$dom_qshort, color = I(.data$outline_col)),
      width = diff(seq(display_min, display_max, length.out = nbins + 1))[1] * 0.95,
      linewidth = 0.25,
      show.legend = c(color = FALSE)
    ) +
    ggplot2::scale_fill_manual(
      values = palette, breaks = names(q_labels), labels = unname(q_labels),
      name = "Quantile (dominant)", drop = FALSE
    ) +
    ggplot2::geom_point(
      data = data.frame(x = prep$point_df$obs_slope, y = prep$point_df$dot_y),
      ggplot2::aes(x = .data$x, y = .data$y),
      inherit.aes = FALSE, shape = 21, size = 2.8, stroke = 0.60,
      fill = prep$point_df$obs_fill_col, color = "grey35"
    ) +
    ggplot2::labs(
      title = paste(region, varname, sep = " - "),
      subtitle = density_subtitle,
      x = paste0("Sen slope (", unit, "/decade)"),
      y = "Count (simulated)"
    ) +
    ggplot2::scale_x_continuous(limits = c(display_min, display_max), breaks = pretty(display_limits, n = 6)) +
    ggplot2::scale_y_continuous(limits = c(0, y_axis_max), expand = c(0, 0)) +
    ggplot2::theme_classic() +
    ggplot2::theme(
      legend.position = "bottom",
      legend.key = ggplot2::element_rect(fill = "white", color = "grey75", linewidth = 0.25)
    ) +
    ggplot2::guides(fill = ggplot2::guide_legend(override.aes = list(color = "grey75", linewidth = 0.25)))
  save_plot_file(p, file, width = 9, height = 4.2, dpi = 160)
}

confusion_matrix_plot <- function(conf_df, title_text, variable_text, category_levels,
                                  x_labels = category_levels, y_labels = category_levels,
                                  metric_text = NULL, cell_text = "prop",
                                  x_axis_title = "Perceived", y_axis_title = "Measured",
                                  margin_y_label = "Perceived proportion", margin_x_label = "Measured proportion",
                                  prop_digits = 2, cell_text_size = 3,
                                  rel_heights = c(0.17, 0.21, 0.62),
                                  title_y = c(0.25, -0.05, -0.35), title_ylim = c(-0.6, 0.6)) {
  if (!(cell_text %in% c("prop", "count"))) {
    stop('cell_text must be exactly one of: "prop", "count"', call. = FALSE)
  }
  category_levels <- as.character(category_levels)
  k <- length(category_levels)
  base_grid <- expand.grid(Measured = category_levels, Perceived = category_levels, stringsAsFactors = FALSE)
  df <- conf_df |>
    dplyr::transmute(
      Measured = as.character(.data$Measured),
      Perceived = as.character(.data$Perceived),
      Count = as.numeric(.data$Count),
      Prop = as.numeric(.data$Prop)
    )
  df <- base_grid |>
    dplyr::left_join(df, by = c("Measured", "Perceived")) |>
    dplyr::mutate(
      Count = dplyr::coalesce(.data$Count, 0),
      Prop = dplyr::coalesce(.data$Prop, 0),
      Measured = factor(.data$Measured, levels = category_levels),
      Perceived = factor(.data$Perceived, levels = category_levels)
    )
  max_prop <- max(df$Prop, na.rm = TRUE)
  if (!is.finite(max_prop) || max_prop <= 0) max_prop <- 1
  df$CellLabel <- if (cell_text == "prop") {
    sprintf(paste0("%.", prop_digits, "f%%"), 100 * df$Prop)
  } else {
    ifelse(abs(df$Count - round(df$Count)) < 1e-8, as.character(as.integer(round(df$Count))), sprintf("%.2f", df$Count))
  }
  df$text_col <- ifelse(df$Prop >= 0.45 * max_prop, "white", "grey10")
  margin_col <- if (cell_text == "prop") "Prop" else "Count"
  perc_marg <- df |>
    dplyr::group_by(.data$Perceived) |>
    dplyr::summarise(MarginValue = sum(.data[[margin_col]]), .groups = "drop")
  meas_marg <- df |>
    dplyr::group_by(.data$Measured) |>
    dplyr::summarise(MarginValue = sum(.data[[margin_col]]), .groups = "drop")
  white_bg <- ggplot2::theme(
    plot.background = ggplot2::element_rect(fill = "white", color = NA),
    panel.background = ggplot2::element_rect(fill = "white", color = NA)
  )

  p_heat <- ggplot2::ggplot(df, ggplot2::aes(x = .data$Perceived, y = .data$Measured, fill = .data$Prop)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.25) +
    ggplot2::geom_text(ggplot2::aes(label = .data$CellLabel, color = .data$text_col), size = cell_text_size) +
    ggplot2::scale_color_identity() +
    ggplot2::annotate("segment", x = 0.5, y = 0.5, xend = k + 0.5, yend = k + 0.5, linetype = "dotted", color = "grey25") +
    ggplot2::scale_fill_gradientn(
      colors = c("#f7f7f7", "#d9d9d9", "#969696", "#525252", "#252525"),
      limits = c(0, max_prop), guide = "none"
    ) +
    ggplot2::scale_x_discrete(limits = category_levels, labels = x_labels, drop = FALSE) +
    ggplot2::scale_y_discrete(limits = category_levels, labels = y_labels, drop = FALSE) +
    ggplot2::labs(x = x_axis_title, y = y_axis_title) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(
      legend.position = "none",
      axis.ticks.length = grid::unit(0.15, "cm"),
      plot.margin = ggplot2::margin(0, 0, 0, 0)
    ) +
    white_bg
  p_top <- ggplot2::ggplot(perc_marg, ggplot2::aes(x = .data$Perceived, y = .data$MarginValue)) +
    ggplot2::geom_col(fill = "grey55", color = "grey85") +
    ggplot2::scale_x_discrete(limits = category_levels, drop = FALSE) +
    ggplot2::labs(x = NULL, y = margin_y_label) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(
      axis.title.x = ggplot2::element_blank(), axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank(), plot.margin = ggplot2::margin(5, 0, 0, 0)
    ) +
    white_bg
  p_right <- ggplot2::ggplot(meas_marg, ggplot2::aes(y = .data$Measured, x = .data$MarginValue)) +
    ggplot2::geom_col(fill = "grey55", color = "grey85") +
    ggplot2::scale_y_discrete(limits = category_levels, labels = y_labels, drop = FALSE) +
    ggplot2::labs(x = margin_x_label, y = NULL) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(0, 5, 0, 0)
    ) +
    white_bg

  p_title <- ggplot2::ggplot() +
    ggplot2::annotate("text",
      x = 0, y = title_y[1], label = title_text,
      size = if (nchar(title_text) > 105) 3.3 else 4.2, hjust = 0, color = "black"
    ) +
    ggplot2::annotate("text",
      x = 0, y = title_y[2], label = variable_text,
      size = if (nchar(variable_text) > 60) 3.6 else 4.2, hjust = 0, color = "black"
    ) +
    ggplot2::theme_void() +
    white_bg +
    ggplot2::theme(plot.margin = ggplot2::margin(2, 45, 2, 2)) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = title_ylim, clip = "off")
  if (!is.null(metric_text) && length(metric_text) == 1 && !is.na(metric_text) && nzchar(metric_text)) {
    p_title <- p_title +
      ggplot2::annotate("label",
        x = 0, y = title_y[3], label = metric_text,
        size = 3.1, hjust = 0, color = "black", fill = "white", linewidth = 0.2
      )
  }
  white_spacer <- ggplot2::ggplot() +
    ggplot2::theme_void() +
    white_bg
  aligned_main <- cowplot::align_plots(p_top, p_heat, align = "v", axis = "lr")
  aligned_mid <- cowplot::align_plots(aligned_main[[2]], p_right, align = "h", axis = "tb")
  top_row <- cowplot::plot_grid(white_spacer, aligned_main[[1]], white_spacer, ncol = 3, rel_widths = c(0.06, 0.74, 0.20))
  mid_row <- cowplot::plot_grid(white_spacer, aligned_mid[[1]], aligned_mid[[2]], ncol = 3, rel_widths = c(0.06, 0.74, 0.20))
  full_content <- cowplot::plot_grid(p_title, top_row, mid_row, ncol = 1, rel_heights = rel_heights)
  cowplot::ggdraw() +
    cowplot::draw_plot(full_content, x = 0, y = 0, width = 1, height = 1) +
    white_bg
}

#' Plot perceived and instrumental category frequencies
#'
#' Shows the cross-table of one comparison: instrumental categories in rows,
#' survey answers in columns, with the weighted share of respondents in each
#' cell. Cells on the dotted diagonal are respondents whose answer equals the
#' instrumental category. Cells to the right of the diagonal are respondents
#' whose answers are higher on the scale than the instrumental category. The
#' bar charts on the top and right show the distribution of answers and of
#' instrumental categories. The header gives nMAE, nMBE, the share on the
#' diagonal, and the share within one category of it.
#'
#' @param mapping One comparison from the `mappings` element of
#'   [compare_perception()], for example `res$mappings[[1]]`.
#' @param cell_text `"prop"` to show weighted percentages, or `"count"` to
#'   show weighted counts (whole numbers of respondents when every
#'   respondent has weight 1).
#' @param answer_labels Optional answer wording, one entry per category, for
#'   example `c("Much cooler", "", "", "About the same", "", "", "Much hotter")`.
#'   Non-empty entries are printed under the category number on the
#'   perceived (x) axis; empty or `NA` entries leave the number alone. By
#'   default both axes show only the numbers.
#' @param file Optional path; when given, the figure is also saved there as
#'   a PNG file.
#'
#' @return A ggplot object.
#' @export
#' @examples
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
#' plot_confusion(res$mappings[[1]])
plot_confusion <- function(mapping, cell_text = "prop", answer_labels = NULL, file = NULL) {
  metric_text <- paste(
    sprintf("nMAE = %.4f", mapping$metrics$nMAE),
    sprintf("nMBE = %.4f", mapping$metrics$nMBE),
    sprintf("diag agreement = %.2f%%", 100 * mapping$confusion_diag_agreement),
    sprintf("diag within1 = %.2f%%", 100 * mapping$confusion_within1_agreement),
    sep = "    "
  )
  plot_df <- mapping$confusion |>
    dplyr::transmute(Measured = .data$measured, Perceived = .data$perceived, Count = .data$weighted_count, Prop = .data$weighted_prop)
  p <- confusion_matrix_plot(
    plot_df,
    title_text = sprintf("%s. %s", mapping$SurveyQuestions, mapping$Question),
    variable_text = mapping$Variable,
    category_levels = as.character(seq_len(mapping$n_categories)),
    x_labels = answer_axis_labels(answer_labels, mapping$n_categories),
    metric_text = metric_text,
    cell_text = cell_text,
    margin_y_label = if (cell_text == "prop") "Perceived proportion" else "Perceived count",
    margin_x_label = if (cell_text == "prop") "Measured proportion" else "Measured count"
  )
  save_plot_file(p, file, width = 10.5, height = 7.5, dpi = 150, bg = "white")
}

#' Plot directional category frequencies
#'
#' The same cross-table as [plot_confusion()], with answers and instrumental
#' categories reduced to three directions: negative (below the neutral
#' categories), neutral, and positive (above them); on the default 1-7 scale
#' these are 1-3, 4, and 5-7. The header gives the share with the same
#' direction, the share with opposite directions, the share where exactly
#' one side is neutral, and Cohen's kappa (agreement beyond chance). See
#' [calculate_directional_alignment()].
#'
#' @inheritParams plot_confusion
#'
#' @return A ggplot object.
#' @export
#' @examples
#' cfg <- build_analysis_config(
#'   example_inputs$variables, example_inputs$survey_questions,
#'   example_inputs$locations
#' )
#' inst <- data.frame(
#'   Region = "Example County, EX", Variable = "meananomanntemp",
#'   start_year = 1952:2011, end_year = 2025,
#'   category_sen_slope = rep(c("Q4", "Q6", "Q7"), 20)
#' )
#' res <- compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", n_null = 200)
#' plot_direction_confusion(res$mappings[[1]])
plot_direction_confusion <- function(mapping, cell_text = "prop", file = NULL) {
  dm <- mapping$direction$metrics
  metric_text <- sprintf(
    "direction agreement = %.1f%%    flip = %.1f%%    neutral mismatch = %.1f%%    kappa = %.3f",
    100 * dm$direction_agreement[1], 100 * dm$direction_flip_rate[1],
    100 * dm$neutral_disagreement_rate[1], dm$direction_kappa[1]
  )
  plot_df <- mapping$direction$confusion |>
    dplyr::transmute(
      Measured = .data$measured_direction, Perceived = .data$perceived_direction,
      Count = .data$weighted_count, Prop = .data$weighted_prop
    )
  p <- confusion_matrix_plot(
    plot_df,
    title_text = sprintf("%s. %s", mapping$SurveyQuestions, mapping$Question),
    variable_text = mapping$Variable,
    category_levels = direction_labels(mapping$neutral_categories),
    metric_text = metric_text,
    cell_text = cell_text,
    x_axis_title = "Perceived direction",
    y_axis_title = "Measured direction",
    margin_y_label = if (cell_text == "prop") "Perceived direction\nproportion" else "Perceived direction\ncount",
    margin_x_label = if (cell_text == "prop") "Measured direction\nproportion" else "Measured direction\ncount",
    prop_digits = 1,
    cell_text_size = 4,
    rel_heights = c(0.24, 0.18, 0.58),
    title_y = c(0.20, 0.00, -0.22),
    title_ylim = c(-0.42, 0.34)
  )
  save_plot_file(p, file, width = 9.5, height = 7.6, dpi = 150, bg = "white")
}

#' Plot observed metrics and perception null distributions
#'
#' Shows two histograms of nMAE (or nMBE) from simulated surveys of the
#' same respondents, with the observed value as a black point. The light
#' histogram is the observed-answer null: answers in the same proportions as
#' the real ones. The dark histogram is either the random-answer null
#' (`comparison = "uniform"`) or the response-bias null for one value of
#' lambda. Dotted lines mark the central 95% of each histogram. For nMAE, an
#' observed point to the left of a histogram means perceptions agree with
#' the instruments better than those simulated answers do. See
#' [compare_perception()] for the three null distributions.
#'
#' @param mapping One comparison from the `mappings` element of
#'   [compare_perception()], for example `res$mappings[[1]]`.
#' @param metric `"nMAE"` or `"nMBE"`.
#' @param comparison Which null to show in dark: `"uniform"` for the
#'   random-answer null, or a lambda value such as `0.5` for the
#'   response-bias null (one of the values in `lambda_grid`).
#' @param xlim,ylim Optional axis ranges, for example to give several
#'   figures the same axes. By default the range covers both null
#'   distributions and the observed value.
#' @param n_bins Number of histogram bars.
#' @param file Optional path; when given, the figure is also saved there as
#'   a PNG file.
#'
#' @return A ggplot object.
#' @export
#' @examples
#' cfg <- build_analysis_config(
#'   example_inputs$variables, example_inputs$survey_questions,
#'   example_inputs$locations
#' )
#' inst <- data.frame(
#'   Region = "Example County, EX", Variable = "meananomanntemp",
#'   start_year = 1952:2011, end_year = 2025,
#'   category_sen_slope = rep(c("Q5", "Q6", "Q7"), 20)
#' )
#' res <- compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", n_null = 500)
#' plot_null_overlay(res$mappings[[1]], "nMAE")
#' plot_null_overlay(res$mappings[[1]], "nMBE", comparison = 0.5)
plot_null_overlay <- function(mapping, metric = c("nMAE", "nMBE"), comparison = "uniform",
                              xlim = NULL, ylim = NULL, n_bins = 100L, file = NULL) {
  metric <- match.arg(metric)
  key <- tolower(metric)
  dist_light <- mapping$nulls$empirical[[key]]
  if (identical(comparison, "uniform")) {
    dist_dark <- mapping$nulls$uniform[[key]]
    alpha_dark <- 0.30
  } else {
    lam_key <- format(as.numeric(comparison), nsmall = 2)
    if (!lam_key %in% names(mapping$nulls$biased)) {
      stop("No response-bias null was simulated for lambda = ", comparison, ". Available: ",
        paste(names(mapping$nulls$biased), collapse = ", "),
        call. = FALSE
      )
    }
    dist_dark <- mapping$nulls$biased[[lam_key]][[key]]
    alpha_dark <- 0.35
  }
  obs <- mapping$metrics[[metric]]
  breaks <- if (!is.null(xlim)) {
    seq(xlim[1], xlim[2], length.out = max(1L, as.integer(n_bins)) + 1L)
  } else {
    values <- c(dist_light, dist_dark, obs)
    values <- values[is.finite(values)]
    value_range <- range(values)
    if (diff(value_range) == 0) {
      pad <- max(0.01, abs(value_range[1]) * 0.05)
      value_range <- value_range + c(-pad, pad)
    }
    seq(value_range[1], value_range[2], length.out = max(1L, as.integer(n_bins)) + 1L)
  }
  hh_l <- graphics::hist(dist_light, plot = FALSE, breaks = breaks)
  hh_d <- graphics::hist(dist_dark, plot = FALSE, breaks = breaks)
  dot_y <- max(hh_l$counts, hh_d$counts) * 1.05
  ci_l <- as.numeric(stats::quantile(dist_light, c(0.025, 0.975), na.rm = TRUE))
  ci_d <- as.numeric(stats::quantile(dist_dark, c(0.025, 0.975), na.rm = TRUE))

  p <- ggplot2::ggplot() +
    ggplot2::geom_histogram(
      data = data.frame(value = dist_light), ggplot2::aes(x = .data$value),
      breaks = breaks, fill = "grey90", color = "grey85", alpha = 0.35
    ) +
    ggplot2::geom_histogram(
      data = data.frame(value = dist_dark), ggplot2::aes(x = .data$value),
      breaks = breaks, fill = "grey60", color = "grey55", alpha = alpha_dark
    ) +
    ggplot2::geom_vline(xintercept = ci_l, linetype = "dotted", color = "grey80") +
    ggplot2::geom_vline(xintercept = ci_d, linetype = "dotted", color = "grey45") +
    ggplot2::annotate("point", x = obs, y = dot_y, color = "black", size = 2) +
    ggplot2::annotate("text",
      x = -Inf, y = Inf, label = paste(mapping$Variable, mapping$Pmetric, sep = " / "),
      hjust = -0.05, vjust = 1.25, size = 4
    ) +
    ggplot2::labs(x = metric, y = "Counts") +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(legend.position = "none")
  if (!is.null(xlim) || !is.null(ylim)) {
    p <- p + ggplot2::coord_cartesian(xlim = xlim, ylim = ylim)
  }
  save_plot_file(p, file, width = 7.5, height = 5.5, dpi = 150)
}

#' Plot trend-method categories and respondent frequencies
#'
#' For one comparison, shows how the instrumental category changes with the
#' window start year, for each trend method (Sen slope, OLS slope, Kendall
#' tau, endpoint mean change), with the answers of the respondents matched to
#' each start year.
#'
#' * `style = "heatmap"`: the top panel has one row of coloured tiles per
#'   trend method; the bottom panel has one row per answer, with the number
#'   of respondents in each tile.
#' * `style = "points"`: one chart, with a point per trend method and start
#'   year and a faint point per respondent.
#'
#' @param mapping One comparison from the `mappings` element of
#'   [compare_perception()], for example `res$mappings[[1]]`.
#' @param style `"heatmap"` or `"points"`, as described above.
#' @param palette Colours of the categories.
#' @param answer_labels Optional answer wording, one entry per category, added
#'   to the legend of the heatmap (`"Q1 Much cooler"`); empty or `NA` entries
#'   keep the plain label. Not used by `style = "points"`. See
#'   [plot_null_density()].
#' @param file Optional path; when given, the figure is also saved there as
#'   a PNG file.
#'
#' @return A ggplot object, or invisibly `NULL` when there is nothing to
#'   plot.
#' @export
#' @examples
#' cfg <- build_analysis_config(
#'   example_inputs$variables, example_inputs$survey_questions,
#'   example_inputs$locations
#' )
#' inst <- data.frame(
#'   Region = "Example County, EX", Variable = "meananomanntemp",
#'   start_year = 1952:2011, end_year = 2025,
#'   category_sen_slope = rep(c("Q5", "Q6", "Q7"), 20),
#'   category_ols_slope = rep(c("Q4", "Q6", "Q7"), 20)
#' )
#' res <- compare_perception(inst, example_inputs$survey, cfg, "EX_COUNTY", n_null = 100)
#' plot_trend_method_categories(res$mappings[[1]])
plot_trend_method_categories <- function(mapping, style = c("heatmap", "points"),
                                         palette = default_q_palette(mapping$n_categories),
                                         answer_labels = NULL, file = NULL) {
  style <- match.arg(style)
  k <- mapping$n_categories
  q_levels <- category_labels(k)
  final_year <- mapping$final_year
  paired_df <- mapping$paired_df
  title_text <- stringr::str_wrap(sprintf("%s. %s", mapping$SurveyQuestions, mapping$Question), width = 120)
  subtitle_text <- paste(mapping$Region, mapping$Variable, sep = " | ")

  if (style == "points") {
    inst_plot <- mapping$trend_method_categories |>
      dplyr::filter(.data$end_year == final_year, .data$category %in% seq_len(k)) |>
      dplyr::mutate(series_label = factor(.data$trend_method_label, levels = unique(.data$trend_method_label)))
    survey_plot <- paired_df |>
      dplyr::filter(.data$perceived %in% seq_len(k), !is.na(.data$matched_start_year)) |>
      dplyr::transmute(start_year = as.integer(.data$matched_start_year), category = as.integer(.data$perceived), series_label = "Survey respondents")
    if (nrow(inst_plot) < 1 || nrow(survey_plot) < 1) {
      return(invisible(NULL))
    }
    method_levels <- unique(as.character(inst_plot$series_label))
    series_levels <- c(method_levels, "Survey respondents")
    method_palette <- c("Sen slope" = "#009E73", "OLS slope" = "#E69F00", "Kendall tau" = "#0072FF", "Endpoint mean change" = "#E7298A")
    color_values <- c(method_palette[method_levels], "Survey respondents" = "#5F6368")
    shape_values <- c(stats::setNames(rep(16, length(method_levels)), method_levels), "Survey respondents" = 17)
    start_range <- range(c(inst_plot$start_year, survey_plot$start_year), na.rm = TRUE)
    x_breaks <- sort(unique(c(start_range, seq(ceiling(start_range[1] / 5) * 5, floor(start_range[2] / 5) * 5, by = 5))))
    x_breaks <- x_breaks[x_breaks >= start_range[1] & x_breaks <= start_range[2]]
    p <- ggplot2::ggplot() +
      ggplot2::geom_vline(xintercept = sort(unique(c(inst_plot$start_year, survey_plot$start_year))), color = "grey93", linewidth = 0.18) +
      ggplot2::geom_hline(yintercept = seq_len(k), color = "grey91", linewidth = 0.22) +
      ggplot2::geom_point(
        data = inst_plot,
        ggplot2::aes(x = .data$start_year, y = .data$category, color = .data$series_label, shape = .data$series_label),
        position = ggplot2::position_dodge(width = 0.52), size = 2.55, alpha = 0.95, stroke = 0
      ) +
      ggplot2::geom_point(
        data = survey_plot,
        ggplot2::aes(x = .data$start_year, y = .data$category, color = .data$series_label, shape = .data$series_label),
        position = ggplot2::position_jitter(width = 0.08, height = 0.05, seed = 123), size = 1.45, alpha = 0.35, stroke = 0.35
      ) +
      ggplot2::scale_color_manual(values = color_values, breaks = series_levels, name = NULL, drop = FALSE) +
      ggplot2::scale_shape_manual(values = shape_values, breaks = series_levels, name = NULL, drop = FALSE) +
      ggplot2::scale_x_continuous(breaks = x_breaks, limits = start_range + c(-0.5, 0.5), expand = ggplot2::expansion(mult = 0, add = 0)) +
      ggplot2::scale_y_continuous(breaks = seq_len(k), limits = c(0.65, k + 0.35), minor_breaks = NULL) +
      ggplot2::coord_cartesian(clip = "off") +
      ggplot2::labs(title = title_text, subtitle = subtitle_text, x = "Matched start year of subset window", y = "Category") +
      ggplot2::theme_classic(base_size = 11) +
      ggplot2::theme(
        legend.position = "bottom",
        plot.title = ggplot2::element_text(size = 11, face = "bold"),
        plot.subtitle = ggplot2::element_text(size = 10),
        axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
      )
    return(save_plot_file(p, file, width = 12, height = 6.5, dpi = 180))
  }

  q_labels <- answer_legend_labels(answer_labels, k)
  fill_values <- palette[q_levels]
  inst_plot <- mapping$trend_method_categories |>
    dplyr::filter(.data$end_year == final_year, .data$category_q %in% q_levels) |>
    dplyr::mutate(
      trend_method_label = factor(.data$trend_method_label, levels = rev(unique(.data$trend_method_label))),
      category_q = factor(.data$category_q, levels = q_levels)
    )
  survey_plot <- paired_df |>
    dplyr::filter(.data$perceived %in% seq_len(k), !is.na(.data$matched_start_year)) |>
    dplyr::mutate(category_q = paste0("Q", .data$perceived)) |>
    dplyr::count(start_year = .data$matched_start_year, .data$category_q, name = "n") |>
    dplyr::group_by(.data$start_year) |>
    dplyr::mutate(prop = .data$n / sum(.data$n)) |>
    dplyr::ungroup() |>
    tidyr::complete(
      start_year = sort(unique(c(inst_plot$start_year, paired_df$matched_start_year))),
      category_q = q_levels,
      fill = list(n = 0L, prop = 0)
    ) |>
    dplyr::mutate(category_q = factor(.data$category_q, levels = q_levels))
  if (nrow(inst_plot) < 1 || nrow(survey_plot) < 1) {
    return(invisible(NULL))
  }
  start_range <- range(c(inst_plot$start_year, survey_plot$start_year), na.rm = TRUE)
  plot_limits <- start_range + c(-0.5, 0.5)
  x_breaks <- sort(unique(c(start_range, seq(start_range[1], start_range[2], by = 3))))
  x_breaks <- x_breaks[x_breaks >= start_range[1] & x_breaks <= start_range[2]]
  fill_scale <- function(guide = "legend") {
    ggplot2::scale_fill_manual(
      values = fill_values, breaks = q_levels, limits = q_levels, labels = unname(q_labels),
      drop = FALSE, name = "Quantile (dominant)", guide = guide
    )
  }
  p_inst <- ggplot2::ggplot(inst_plot, ggplot2::aes(x = .data$start_year, y = .data$trend_method_label, fill = .data$category_q)) +
    ggplot2::geom_tile(color = "grey82", linewidth = 0.18, width = 0.92, height = 0.86) +
    fill_scale() +
    ggplot2::scale_x_continuous(breaks = x_breaks, limits = plot_limits, expand = ggplot2::expansion(mult = 0, add = 0)) +
    ggplot2::labs(title = title_text, subtitle = subtitle_text, x = NULL, y = "Instrumental method") +
    ggplot2::theme_classic(base_size = 10) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(angle = 0, hjust = 1, vjust = 0.5, size = 8),
      legend.position = "none",
      plot.title = ggplot2::element_text(size = 11, face = "bold"),
      plot.subtitle = ggplot2::element_text(size = 10),
      plot.margin = ggplot2::margin(5, 8, 0, 6)
    )
  survey_nonzero <- survey_plot |>
    dplyr::filter(.data$n > 0) |>
    dplyr::mutate(
      label = as.character(.data$n),
      label_color = text_colour_for(fill_values[as.character(.data$category_q)])
    )
  p_survey <- ggplot2::ggplot(survey_nonzero, ggplot2::aes(x = .data$start_year, y = .data$category_q)) +
    ggplot2::geom_tile(ggplot2::aes(fill = .data$category_q), color = "grey78", linewidth = 0.18, width = 0.92, height = 0.86) +
    ggplot2::geom_text(ggplot2::aes(label = .data$label, color = .data$label_color), size = 2.05) +
    fill_scale(guide = "none") +
    ggplot2::scale_color_identity() +
    ggplot2::scale_x_continuous(breaks = x_breaks, limits = plot_limits, expand = ggplot2::expansion(mult = 0, add = 0)) +
    ggplot2::labs(x = "Matched start year of subset window", y = "Survey category") +
    ggplot2::theme_classic(base_size = 10) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1), plot.margin = ggplot2::margin(0, 8, 5, 6))
  legend_plot <- ggplot2::ggplot(
    tibble::tibble(category_q = factor(q_levels, levels = q_levels), x = seq_along(q_levels), y = 1),
    ggplot2::aes(x = .data$x, y = .data$y, fill = .data$category_q)
  ) +
    ggplot2::geom_tile(color = "grey80", linewidth = 0.25) +
    fill_scale() +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2, title.position = "left")) +
    ggplot2::theme_void(base_size = 10) +
    ggplot2::theme(legend.position = "bottom", plot.background = ggplot2::element_rect(fill = "white", color = NA))
  aligned <- cowplot::align_plots(p_inst, p_survey, align = "v", axis = "lr")
  note <- cowplot::ggdraw() +
    cowplot::draw_label("Note: numbers in bottom-panel cells are respondent counts.", x = 0.02, hjust = 0, size = 9, color = "grey35")
  full <- cowplot::plot_grid(aligned[[1]], aligned[[2]], note, cowplot::get_legend(legend_plot),
    ncol = 1, rel_heights = c(0.43, 0.51, 0.035, 0.13)
  )
  full <- cowplot::ggdraw(full) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "white", color = NA))
  save_plot_file(full, file, width = 13, height = 7.5, dpi = 180, bg = "white")
}
