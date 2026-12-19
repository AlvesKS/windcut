# windcut

`windcut` is an R package for plant disease epidemiologists who need to turn
environmental time series into predictors. Define windows before, after,
or around a biological event such as flowering, then summarise measurements
such as rainfall or soil moisture within each window.

<!-- badges: start -->
<a href="https://CRAN.R-project.org/package=windcut"><img height="20" src="https://www.r-pkg.org/badges/version/windcut" alt="Current CRAN release"></a>
<a href="https://cranlogs.r-pkg.org/badges/grand-total/windcut"><img height="20" src="https://cranlogs.r-pkg.org/badges/grand-total/windcut" alt="Total CRAN downloads"></a>
<a href="https://cranlogs.r-pkg.org/badges/last-month/windcut"><img height="20" src="https://cranlogs.r-pkg.org/badges/last-month/windcut" alt="Monthly CRAN downloads"></a>
<a href="https://github.com/AlvesKS/windcut/actions/workflows/R-CMD-check.yaml"><img height="20" src="https://github.com/AlvesKS/windcut/actions/workflows/R-CMD-check.yaml/badge.svg" alt="R CMD check status"></a>
<a href="https://doi.org/10.5281/zenodo.24868748"><img height="20" src="https://zenodo.org/badge/doi/10.5281/zenodo.24868748.svg" alt="Preprint DOI: 10.5281/zenodo.24868748"></a>
<!-- badges: end -->

## Installation and tutorials

**CRAN release (0.1.0).** Install the package from CRAN and open its bundled
tutorials. They use the API available in the installed version.

```r
install.packages("windcut")
browseVignettes(package = "windcut")
```

**GitHub release (0.2.1).** To follow the website tutorials and the examples
below, install this version in a fresh R session:

```r
install.packages("pak")
pak::pak("AlvesKS/windcut@v0.2.1")
```

To install the exact build used in the manuscript, follow the
[reproduction instructions](https://github.com/AlvesKS/windcut-manuscript#run-it-yourself).
Run `packageVersion("windcut")` to check your installed version.

| Workflow | CRAN 0.1.0 | GitHub 0.2.1 |
|---|---|---|
| Daily aggregation | `aggregate_weather_daily(weather_cols = ...)` | `aggregate_to_daily(value_cols = ...)` |
| Define windows | `make_windows()` for a regular grid | `make_windows()` or `define_windows()` for explicit intervals |
| Read window-pane results | `window_pane()` returns the feature table | Read `result$features` and `result$coverage` |

The package website can be built locally with:

```r
source("scripts/build_site.R")
```

## Why `windcut`?

Disease intensity can depend on environmental conditions during periods
that are not known in advance. Instead of choosing one arbitrary period, you
can scan many windows relative to each reference date and ask which combination
of timing and environmental variables is most informative.

Windows can be generated in two ways: fixed-width windows that slide through
time, such as `window_m05_z00`, `window_m04_p01`, and `window_m03_p02`, or
variable-width windows that also compare different exposure durations. In these
labels, `m` means before the reference date, `z` means the reference date, and
`p` means after the reference date. The first boundary is included and the
second is excluded: `window_m05_z00` covers the five days before the
reference date when the unit is days.

## Core workflow

1. Validate and standardise an environmental time series.
2. Generate candidate windows with `make_windows()` or enter your own periods
   with `define_windows(list(c(-15, -10), c(-11, -3)))`.
3. Apply the windows and summary rules to each assessment with `window_pane()`.
4. Inspect coverage and reduce redundancy with `screen_feature_correlations()`.
5. Optionally explore associations with the response using `screen_window_features()`.

Alternatively, use `run_fda_analysis()` to compare environmental trajectories
between groups and `extract_fda_features()` to summarise the selected intervals.

## Example (0.2.1)

`window_pane()` returns two tables. Use `result$features` for modeling and
`result$coverage` to inspect missing percentages and observation counts.

```r
library(windcut)

weather <- window_pane_demo_data$weather
assessments <- window_pane_demo_data$assessments

windows <- make_windows(
  min_offset = -21,
  max_offset = 0,
  width = 7,
  reference_col = "assessment_time"
)

result <- window_pane(
  weather = weather,
  assessments = assessments,
  id_col = "site_id",
  response_col = "disease_intensity",
  windows = windows,
  reference_col = "assessment_time",
  weather_cols = c(
    "daily_mean_temp",
    "daily_mean_rh",
    "daily_sum_rain",
    "daily_sum_leaf_wetness"
  ),
  statistics = list(
    daily_mean_temp = c("mean", "max"),
    daily_mean_rh = list(humid_days = count_at_or_above(90)),
    daily_sum_rain = list(total = "sum"),
    daily_sum_leaf_wetness = list(wet_days = count_above(0))
  )
)
features <- result$features
coverage <- result$coverage

ranked <- screen_window_features(
  data = features,
  response_col = "disease_intensity",
  method = "spearman"
)

less_redundant <- screen_feature_correlations(
  data = features,
  exclude_cols = c("site_id", "assessment_time", "disease_intensity"),
  method = "spearman",
  threshold = 0.8
)
```

## Biologically meaningful weather summaries

`statistics` can use ordinary R summary names, custom functions, and
multivariable conditions. This lets you create predictors such as humid
observations, temperature-range exposure, rain events, wetness spells, and
infection-favorable periods.

Supply both `weather_cols` and `statistics` explicitly. An unnamed
`weather_cols` vector keeps the original column names; a named vector uses its
names as output aliases. A shared character vector of statistics applies to
every selected variable. A named list must cover exactly those variables (or
aliases), with custom functions nested under each variable and an optional
`.conditions` entry. For conditions alone, use `weather_cols = character()`.
Condition expressions refer to original input column names, not aliases.

```r
weather <- simulate_weather_series(seed = 40)

weather <- weather |>
  derive_vpd(temp, rh) |>
  derive_leaf_wetness_from_rh(rh, threshold = 90)

summary_statistics <- list(
  temp = list(
    mean = "mean",
    max = "max",
    hours_18_26 = count_between(18, 26),
    degree_hours_10 = degree_hours_above(10)
  ),
  rh = list(
    mean = "mean",
    humid_hours = humid_hours(90),
    prop_humid = proportion_at_or_above(90)
  ),
  rain = list(
    total = "sum",
    rainy_hours = rainy_hours(0),
    rain_events = rain_events(0.2)
  ),
  leaf_wetness_est = list(
    wet_hours = wet_hours(0),
    max_wet_spell = max_consecutive_wet_hours(0)
  ),
  .conditions = list(
    favorable_hours = count_when(temp >= 18 & temp <= 26 & rh >= 90),
    max_favorable_spell = max_consecutive_when(temp >= 18 & temp <= 26 & rh >= 90),
    warm_rain_total = sum_when(rain, temp >= 18 & temp <= 28)
  )
)

# Slide a 24-hour window through the 72 hours before assessment.
windows <- make_windows(min_offset = -72, max_offset = 0, width = 24, reference_col = "assessment_time")
assessments <- simulate_assessment_data(weather, seed = 42)

features <- window_pane(
  weather = weather,
  assessments = assessments,
  windows = windows,
  unit = "hours",
  reference_col = "assessment_time",
  weather_cols = c("temp", "rh", "rain", "leaf_wetness_est"),
  statistics = summary_statistics
)$features
```

The feature table contains one row per assessment. For the final 24 hours
before assessment, the column names include:

- `temp_mean_window_m24_z00`
- `rain_total_window_m24_z00`
- `favorable_hours_window_m24_z00`

For richer simulated data with daily seasonality, rain events, and one
site-specific disease assessment per weather series, use:

```r
weather <- simulate_weather_series(
  days = 45,
  n_series = 8,
  id_col = "site_id",
  seed = 40
)
assessments <- simulate_assessment_data(weather, id_col = "site_id", seed = 42)
```

## Current summaries

- threshold counts and proportions
- conditional sums and means
- thermal accumulation
- rain-event summaries
- wetness and humidity spell summaries
- multivariable disease-favorable conditions

## Current selection functions

- correlation-based window screening
- Spearman or Pearson association estimates
- multiple-testing correction with `p.adjust()`
- pairwise feature-correlation screening for less redundant modeling inputs

## Current FDA functions

- long-to-matrix conversion for common functional grids
- grouped functional mean summaries and difference curves
- functions for function-on-scalar regression and interval-wise testing
- interval-based feature extraction after FDA screening

## Roadmap

- infection risk indices
- window selection functions for modeling workflows




