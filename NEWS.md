# windcut 0.1.0

- Breaking API change: `aggregate_weather_daily()`, `window_pane()`,
  `scan_windows()` and `summarise_weather_window()` require explicit
  `weather_cols` and `statistics`. Column names no longer imply weather roles
  or default summaries. The `temp_col`, `rh_col`, `rain_col` and
  `leaf_wetness_col` arguments have been removed from these functions.
  For example, use `weather_cols = c(temperature = "T2M", rain = "PREC")`
  with `statistics = list(temperature = "mean", rain = "sum")`.
  For condition-only summaries, use `weather_cols = character()` and
  `statistics = list(.conditions = list(...))`; condition expressions refer
  to original input columns. Each selected variable must have summaries.

- First version: package assemble.
- Added `min_interval_length` to the FDA workflow so users can require a
  minimum run of consecutive tested time points before an interval is retained.
