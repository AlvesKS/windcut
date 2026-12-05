weather_api_fixture <- function() {
  data.frame(
    time = as.POSIXct("2024-01-01", tz = "UTC") + (0:3) * 3600,
    solar_flux = c(2, 4, NA, 10),
    wind_speed = c(1, 3, 5, 7),
    station_label = rep("field", 4)
  )
}

weather_api_calls <- function(weather, tables = FALSE) {
  reference <- as.POSIXct("2024-01-01", tz = "UTC")
  windows <- make_windows(min_offset = 0, max_offset = 4, width = 4)
  select_result <- function(out) if (tables) out else out$features
  list(
    summarise_weather_window = function(...) select_result(summarise_weather_window(weather, ...)),
    aggregate_weather_daily = function(...) aggregate_weather_daily(weather, ...),
    scan_windows = function(...) select_result(scan_windows(
      weather, reference_time = reference, windows = windows, unit = "hours", ...
    )),
    window_pane = function(...) select_result(window_pane(
      weather, assessments = data.frame(assessment_time = reference),
      windows = windows, unit = "hours", ...
    ))
  )
}

for (api_name in names(weather_api_calls(weather_api_fixture()))) {
  test_that(paste(api_name, "requires explicit column and summary specifications"), {
    api <- weather_api_calls(weather_api_fixture())[[api_name]]
    expect_error(api(statistics = "mean"), "weather_cols")
    expect_error(api(weather_cols = "solar_flux"), "statistics")
    expect_error(api(weather_cols = NULL, statistics = "mean"), "weather_cols")
    expect_error(api(weather_cols = "solar_flux", statistics = NULL), "statistics")

    for (old_arg in c("temp_col", "rh_col", "rain_col", "leaf_wetness_col")) {
      args <- list(weather_cols = "solar_flux", statistics = "mean")
      args[[old_arg]] <- "solar_flux"
      expect_error(do.call(api, args), "unused argument")
    }
  })

  test_that(paste(api_name, "validates selected columns and aliases"), {
    api <- weather_api_calls(weather_api_fixture())[[api_name]]
    for (cols in list(NA_character_, "", 1, c(solar = "solar_flux", wind = "absent"))) {
      expect_error(api(weather_cols = cols, statistics = "mean"), "[Cc]olumn|weather_cols")
    }
    expect_error(
      api(weather_cols = c(solar = "solar_flux", solar = "wind_speed"), statistics = "mean"),
      "[Aa]lias|[Nn]ames|[Uu]nique|[Dd]uplicat"
    )
    expect_error(
      api(weather_cols = c(solar = "solar_flux", radiation = "solar_flux"), statistics = "mean"),
      "[Cc]olumn|[Uu]nique|[Dd]uplicat"
    )
    expect_error(api(weather_cols = c("solar_flux", "solar_flux"), statistics = "mean"))
    expect_error(
      api(weather_cols = setNames("solar_flux", NA_character_), statistics = "mean"),
      "[Aa]lias|[Nn]ames|weather_cols"
    )
    expect_error(api(weather_cols = c(solar = "solar_flux", "wind_speed"), statistics = "mean"), "alias|names|weather_cols")
    expect_error(api(weather_cols = c(.conditions = "solar_flux"), statistics = "mean"), "conditions|reserved")
    expect_error(api(weather_cols = "station_label", statistics = "length"), "numeric")
    expect_no_error(api(weather_cols = c(solar = "solar_flux"), statistics = "mean"))
  })

  test_that(paste(api_name, "requires list summaries to match selected aliases exactly"), {
    api <- weather_api_calls(weather_api_fixture())[[api_name]]
    cols <- c(solar = "solar_flux", wind = "wind_speed")
    expect_error(api(weather_cols = cols, statistics = list(solar = "mean")), "wind|[Mm]issing")
    expect_error(
      api(weather_cols = cols, statistics = list(solar = "mean", wind = "sum", station_label = "length")),
      "station_label|[Uu]nknown"
    )
    expect_error(api(weather_cols = cols, statistics = list(solar_flux = "mean", wind_speed = "sum")))
    expect_error(api(weather_cols = cols, statistics = list(avg = mean)))
    expect_error(api(weather_cols = cols, statistics = list(solar = "mean", wind = "sum", solar = "max")))
    expect_error(api(weather_cols = cols, statistics = character()), "statistic|summar")
    expect_error(api(weather_cols = cols, statistics = NA_character_))
    expect_error(api(weather_cols = cols, statistics = ""))
    expect_error(api(weather_cols = cols, statistics = list("mean", "sum")))
    expect_error(api(weather_cols = cols, statistics = list(solar = character(), wind = "sum")))
    expect_error(api(weather_cols = cols, statistics = list(solar = NULL, wind = "sum")))
    expect_error(api(weather_cols = cols, statistics = "windcut_nonexistent_summary"), "not found|[Uu]nknown")
    expect_error(api(weather_cols = cols, statistics = list(solar = "mean", wind = "windcut_nonexistent_summary")))
    expect_no_error(api(weather_cols = cols, statistics = list(wind = "sum", solar = "mean")))
    expect_no_error(api(weather_cols = cols, statistics = c("mean", "sum")))
  })

  test_that(paste(api_name, "requires scalar numeric custom summaries"), {
    api <- weather_api_calls(weather_api_fixture())[[api_name]]
    expect_no_error(api(
      weather_cols = c(solar = "solar_flux"),
      statistics = list(solar = list(avg = function(x) mean(x, na.rm = TRUE)))
    ))
    for (bad_value in list(numeric(), c(1, 2), "1", TRUE, list(1))) {
      expect_error(api(
        weather_cols = c(solar = "solar_flux"),
        statistics = list(solar = list(bad = function(x, ...) bad_value))
      ), "one numeric value")
    }
  })

  test_that(paste(api_name, "allows condition-only summaries only with explicit empty columns"), {
    api <- weather_api_calls(weather_api_fixture())[[api_name]]
    conditions <- list(.conditions = list(bright = count_when(solar_flux >= 4 & wind_speed >= 3)))
    expect_error(api(statistics = conditions), "weather_cols")
    expect_error(api(weather_cols = NULL, statistics = conditions), "weather_cols")
    expect_error(api(weather_cols = "solar_flux", statistics = conditions), "solar_flux|[Mm]issing")
    out <- api(weather_cols = character(), statistics = conditions)
    metric <- grep("^(daily_)?bright", names(out), value = TRUE)
    expect_length(metric, 1)
    expect_identical(out[[metric]], 2)
    expect_error(api(weather_cols = character(), statistics = character()))
    expect_error(api(weather_cols = character(), statistics = list()))
    expect_error(api(weather_cols = character(), statistics = list(.conditions = list(bad = mean))), "condition")
  })
}

test_that("all weather APIs preserve numeric values with arbitrary columns and aliases", {
  weather <- weather_api_fixture()
  cols <- c(solar = "solar_flux", wind = "wind_speed")
  stats <- list(
    solar = list(avg = mean, upper = function(x) max(x, na.rm = TRUE)),
    wind = list(total = "sum"),
    .conditions = list(bright = count_when(solar_flux >= 4 & wind_speed >= 3))
  )
  expected <- c(mean(weather$solar_flux, na.rm = TRUE), max(weather$solar_flux, na.rm = TRUE),
                sum(weather$wind_speed), sum(weather$solar_flux >= 4 & weather$wind_speed >= 3, na.rm = TRUE))
  metric_names <- list(
    summarise_weather_window = c("solar_avg", "solar_upper", "wind_total", "bright"),
    aggregate_weather_daily = c("daily_avg_solar", "daily_upper_solar", "daily_total_wind", "daily_bright"),
    scan_windows = c("solar_avg", "solar_upper", "wind_total", "bright"),
    window_pane = paste0(c("solar_avg", "solar_upper", "wind_total", "bright"), "_window_z00_p04")
  )
  calls <- weather_api_calls(weather)
  for (api_name in names(calls)) {
    out <- calls[[api_name]](weather_cols = cols, statistics = stats)
    metrics <- out[metric_names[[api_name]]]
    expect_true(all(vapply(metrics, is.numeric, logical(1))))
    expect_identical(unname(unlist(metrics)), expected)
    expect_false(any(grepl("station_label|solar_flux|wind_speed", names(out))))
  }
})

test_that("shared character summaries and identity aliases produce identical metrics", {
  weather <- weather_api_fixture()
  cols <- c("solar_flux", "wind_speed")
  calls <- weather_api_calls(weather)
  for (api in calls) {
    shared <- api(weather_cols = cols, statistics = c("mean", "sum"))
    explicit <- api(
      weather_cols = setNames(cols, cols),
      statistics = list(solar_flux = c("mean", "sum"), wind_speed = c("mean", "sum"))
    )
    expect_identical(shared, explicit)
  }
})

test_that("window APIs return NA for empty windows and all-missing measurements", {
  weather <- weather_api_fixture()
  weather$solar_flux <- rep(NA_real_, nrow(weather))
  stats <- c("mean", "min", "max", "sum")
  calls <- weather_api_calls(weather, tables = TRUE)
  for (api in calls[setdiff(names(calls), "aggregate_weather_daily")]) {
    out <- api(weather_cols = "solar_flux", statistics = stats)
    expect_true(all(is.na(unlist(out$features[startsWith(names(out$features), "solar_flux_")]))))
    expect_true(all(unlist(out$coverage[startsWith(names(out$coverage), "missing_pct_")]) == 100))
  }
  out <- summarise_weather_window(weather[FALSE, ], weather_cols = "solar_flux", statistics = stats)
  expect_identical(out$coverage$n_obs, 0L)
  expect_true(all(is.na(out$features[c("solar_flux_mean", "solar_flux_min", "solar_flux_max")])))
  expect_identical(out$features$solar_flux_sum, NA_real_)
  scanned <- scan_windows(
    weather, reference_time = as.POSIXct("2024-02-01", tz = "UTC"),
    windows = make_windows(min_offset = 0, max_offset = 1, width = 1),
    weather_cols = "solar_flux", statistics = stats
  )
  expect_identical(scanned$coverage$n_obs, 0L)
  expect_identical(scanned$features$solar_flux_sum, NA_real_)
  expect_true(is.na(scanned$features$solar_flux_mean))
})

test_that("daily aliases match manual site-by-date calculations", {
  weather <- weather_api_fixture()
  weather <- rbind(weather, transform(weather, time = time + 86400, solar_flux = solar_flux + 10))
  weather <- rbind(transform(weather, site = "A"), transform(weather, site = "B", wind_speed = wind_speed * 3))
  weather <- weather[rev(seq_len(nrow(weather))), ]
  daily <- aggregate_to_daily(
    weather, id_col = "site", value_cols = c(solar = "solar_flux", wind = "wind_speed"),
    statistics = list(solar = c("mean", "max"), wind = "sum")
  )
  expect_equal(nrow(daily), 4)
  expect_identical(daily$site, c("A", "A", "B", "B"))
  expect_identical(daily$date, rep(as.Date("2024-01-01") + 0:1, 2))
  for (i in seq_len(nrow(daily))) {
    group <- weather[weather$site == daily$site[i] & as.Date(weather$time) == daily$date[i], ]
    expect_identical(daily$daily_mean_solar[i], mean(group$solar_flux, na.rm = TRUE))
    expect_identical(daily$daily_max_solar[i], max(group$solar_flux, na.rm = TRUE))
    expect_identical(daily$daily_sum_wind[i], sum(group$wind_speed))
  }
})

test_that("legacy daily aggregation retains named and positional calls", {
  weather <- weather_api_fixture()
  cols <- c(solar = "solar_flux")
  stats <- list(solar = "mean")
  expected <- aggregate_to_daily(weather, value_cols = cols, statistics = stats)
  expect_no_warning({
    named <- aggregate_weather_daily(weather = weather, weather_cols = cols, statistics = stats)
    positional <- aggregate_weather_daily(weather, NULL, "time", "date", cols, stats)
  })
  expect_identical(named, expected)
  expect_identical(positional, expected)
})

test_that("daily aggregation diagnostics identify value_cols", {
  weather <- weather_api_fixture()
  expect_error(aggregate_to_daily(weather, statistics = "mean"), "value_cols")
  expect_error(aggregate_to_daily(weather, value_cols = NULL, statistics = "mean"), "value_cols")
  expect_error(
    aggregate_to_daily(weather, value_cols = character(), statistics = "mean"),
    "value_cols.*conditions"
  )
  expect_error(
    aggregate_to_daily(weather, value_cols = c(.conditions = "solar_flux"), statistics = "mean"),
    "value_cols"
  )
})

test_that("scan and pane aliases match manual half-open window calculations", {
  weather <- weather_api_fixture()
  reference <- weather$time[1]
  windows <- make_windows(min_offset = 0, max_offset = 4, width = 2, slide_by = 1)
  cols <- c(solar = "solar_flux", wind = "wind_speed")
  stats <- list(solar = "mean", wind = "sum")
  scanned <- scan_windows(
    weather, reference_time = reference, windows = windows, unit = "hours",
    weather_cols = cols, statistics = stats
  )$features
  site_weather <- rbind(transform(weather, site = "A"), transform(weather, site = "B", wind_speed = wind_speed * 3))
  assessments <- data.frame(site = c("A", "B"), assessment_time = reference)
  pane <- window_pane(
    site_weather, assessments = assessments, windows = windows, unit = "hours",
    id_col = "site", weather_cols = cols, statistics = stats
  )$features
  for (i in seq_len(nrow(windows))) {
    inside <- weather$time >= reference + windows$relative_start[i] * 3600 &
      weather$time < reference + windows$relative_end[i] * 3600
    expected_mean <- mean(weather$solar_flux[inside], na.rm = TRUE)
    expected_sum <- sum(weather$wind_speed[inside])
    expect_identical(scanned$solar_mean[i], expected_mean)
    expect_identical(scanned$wind_sum[i], expected_sum)
    expect_identical(pane[[paste0("solar_mean_", windows$label[i])]], rep(expected_mean, 2))
    expect_identical(pane[[paste0("wind_sum_", windows$label[i])]], c(expected_sum, expected_sum * 3))
  }
})
