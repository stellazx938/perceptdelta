# perceptdelta

perceptdelta implements the Perception-Delta-Instrumental (PDI) framework.
It measures how far people's perceptions of local climate change differ
from instrumental trends. Empirical ranks under a fitted ARIMA null
place trends on the same category scale as the survey answers (seven
categories by default). For each respondent, the difference is
`delta = perceived - measured`. The package implements the method of the
manuscript "A probabilistic framework for matching climate perceptions to
instrumental trends across space and time" (Carbone et al., under review at
*Climate Risk Management*):

1. **Instrumental categories.** For each annual series and each period
   ending in a common final year, the package measures the trend (Sen
   slope, OLS slope, Kendall tau, or endpoint mean change). It then places
   the trend in a category from 1 to `n_categories` by comparing it with
   trends of full-record trajectories simulated from a fitted ARIMA null
   model.
2. **Matching.** Local duration defines each respondent's desired start
   year. The respondent is matched to an available instrumental window,
   subject to the chosen start-year gap limit.
3. **Delta summaries.** The deltas are summarised with the normalised mean
   absolute error (nMAE) and mean bias error (nMBE), agreement rates,
   opposite-direction (flip) rates, and direction agreement. Four weighting
   options control how much respondents who share a start year count.
4. **Perception nulls.** Instrumental categories remain fixed while answers
   are drawn from uniform probabilities, weighted empirical proportions,
   or a mixture of uniform probabilities and a bias profile.

You describe your study in plain tables: each variable's name (as in your
annual data), the survey question and answer column it is compared with,
and its direction. The package uses these names as given. Every setting
(number of answer categories, neutral categories, year column, number of
simulations, weighting, seeds) is a function argument with a documented
default.

The package provides the method as a set of functions, figures for one
variable or comparison at a time, and plain CSV outputs.

> **Status:** version 0.1.0, private during manuscript review.

## Installation

From the private GitHub repository (requires access and a personal access
token in `GITHUB_PAT`):

```r
# install.packages("remotes")
remotes::install_github("stellazx938/perceptdelta", build_vignettes = TRUE)
```

From a local copy of the repository:

```r
remotes::install_local("path/to/perceptdelta", build_vignettes = TRUE)
```

R >= 4.3 is required. Building the vignette needs pandoc (bundled with
RStudio).

## Example

```r
library(perceptdelta)

# 1. Describe the study: variables, survey questions, locations.
cfg <- build_analysis_config(
  example_inputs$variables,
  example_inputs$survey_questions,
  example_inputs$locations
)

# 2. Observed trends and ARIMA-null categories for every window.
input_dir <- tempfile()
dir.create(input_dir)
write.csv(example_inputs$annual_metrics, file.path(input_dir, "ExampleAnnualMetrics.csv"), row.names = FALSE)
sel <- select_analysis_variables(cfg)
prep <- prepare_selected_series(sel, input_dir,
  final_year_target = 2025, start_years = 1952:2011, years = 1952:2025)
jobs <- run_series_jobs(prep$combo_df, function(row) {
  analyze_instrumental_series(prep$series_long, row$Region, row$Source, row$Variable,
    final_year = prep$final_year, start_years = prep$start_years_use, n_sims = 200,
    survey_category_direction = cfg$survey_category_direction)
}, parallel_workers = 1) # default: 4 parallel R sessions
inst <- combine_instrumental_results(jobs)

# 3. Perceived versus measured categories, with null comparisons.
perc <- compare_perception(inst$summary_df, example_inputs$survey, cfg, "EX_COUNTY")
perc$metrics[, c("Variable", "n", "obs_nMAE", "obs_nMBE")]

# 4. Figures and CSV outputs.
plot_confusion(perc$mappings[[1]])
write_results_csv(perc, tempfile())
```

See `vignette("observed-perception")` for the full walk-through, including
a larger configuration example and other answer scales.

## Main functions

| Step | Functions |
|---|---|
| Input | `build_analysis_config()`, `example_inputs`, `default_neutral_categories()` |
| Instrumental categories | `trend_estimate()`, `quantile_category()`, `select_analysis_variables()`, `prepare_selected_series()`, `analyze_instrumental_series()`, `combine_instrumental_results()`, `fit_arima_safe()`, `simulate_arima_trajectories()` |
| Matching | `prepare_survey_responses()`, `pick_measured_with_matched_start()`, `make_matched_pair_df()` |
| Delta summaries and perception nulls | `calculate_alignment_metrics()`, `calculate_alignment_confusion()`, `calculate_directional_alignment()`, `make_bias_profile()`, `compare_perception()` |
| Figures | `plot_trend_timeseries()`, `plot_null_density()`, `plot_confusion()`, `plot_direction_confusion()`, `plot_null_overlay()`, `plot_trend_method_categories()` |
| Output | `write_results_csv()`, `save_instrumental_figures()`, `save_perception_figures()` |

## Citation

The R package perceptdelta implements the methodology described in the associated paper.
If you use the package in your research, please cite both the methodological
paper and the R package below.

Methodological paper:

> Carbone, G. J., Hiscox, A. L., Albano, C., Seamon, E., Zhou, L.,
> Rusere, F., Adom, E., Kliskey, A., Gordon, B., Robertson, B. W., and
> Waddington, G. (2026). *A probabilistic framework for matching climate
> perceptions to instrumental trends across space and time*. SSRN preprint.
> https://doi.org/10.2139/ssrn.7344547

R package:

> Zhou, L., Carbone, G. J., and Hiscox, A. L. (2026).
> *perceptdelta: Perception-Delta-Instrumental (PDI) Analysis of Climate
> Trends and Perceptions*. R package version 0.1.0.
> https://github.com/stellazx938/perceptdelta

The associated manuscript is currently under review.

Both references are available in R:

```r
citation("perceptdelta")
```

To obtain the BibTeX entries:

```r
toBibtex(citation("perceptdelta"))
```

## Authors

- Lu Zhou (maintainer, <lz12@email.sc.edu>,
  [ORCID](https://orcid.org/0009-0006-9358-4181)), Department of Statistics,
  McCausland College of Arts and Sciences, University of South Carolina,
  Columbia, SC, USA
- Gregory J. Carbone, Department of Geography, HVRI, McCausland College of
  Arts and Sciences, University of South Carolina, Columbia, SC, USA
- April L. Hiscox, Department of Geography, HVRI, McCausland College of Arts
  and Sciences, University of South Carolina, Columbia, SC, USA

## Licence

MIT. Copyright (c) 2026 Lu Zhou, Gregory J. Carbone, and April L. Hiscox.
See `LICENSE.md`.
