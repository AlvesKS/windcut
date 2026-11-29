test_that("define_windows preserves overlapping intervals, labels, and reference", {
  windows <- define_windows(list(c(-15, -10), c(-11, -3), c(0, 1.5)), "flowering_time")
  expect_equal(windows$relative_start, c(-15, -11, 0))
  expect_equal(windows$relative_end, c(-10, -3, 1.5))
  expect_equal(windows$width, c(5, 8, 1.5))
  expect_identical(windows$label, c("window_m15_m10", "window_m11_m03", "window_z00_p01.5"))
  expect_identical(attr(windows, "reference_col"), "flowering_time")
  expect_identical(define_windows(list(late = c(-11, -3), c(-15, -10)))$label,
                   c("late", "window_m15_m10"))
  expect_s3_class(plot_window_pane(windows), "ggplot")
})

test_that("define_windows rejects malformed pairs and ambiguous labels", {
  expect_error(define_windows(c(-15, -10)), "non-empty list")
  expect_error(define_windows(list()), "non-empty list")
  for (pair in list(-15, c(-15, -10, -3), c(-3, -3), c(-3, -10),
                    c(NA, 0), c(0, Inf), c("1", "2"), c(1i, 2i))) {
    expect_error(define_windows(list(c(-15, -10), pair)), "Interval 2")
  }
  expect_error(define_windows(list(c(-15, -10), c(-15, -10))), "unique")
  expect_error(define_windows(list(a = c(-15, -10), a = c(-11, -3))), "unique")
  expect_error(define_windows(list(c(-15, -10)), " "), "column name")
})

test_that("custom windows use the existing site matching, endpoints, and coverage filter", {
  day <- as.Date("2024-01-05")
  weather <- data.frame(site = "A", time = day + 0:12, rain = c(1:5, NA, 7:13))
  weather <- rbind(weather, transform(weather, site = "B", rain = 1))
  assessments <- data.frame(site = c("B", "A"), assessment = day + 15)
  windows <- define_windows(list(c(-15, -10), c(-11, -3)), "assessment")
  run <- function(...) window_pane(
    weather, assessments, windows, id_col = "site", weather_cols = "rain",
    statistics = "sum", sampling_interval = 1, ...
  )
  expect_message(result <- run(), "missing data")
  expect_identical(result$features$site, c("B", "A"))
  expect_equal(result$features$rain_sum_window_m15_m10, c(5, 15))
  expect_equal(result$features$rain_sum_window_m11_m03, c(8, 62))
  expect_equal(result$coverage$missing_pct_rain_sum_window_m15_m10, c(0, 0))
  expect_equal(result$coverage$missing_pct_rain_sum_window_m11_m03, c(0, 12.5))
  expect_message(filtered <- run(max_allowed_missing_pct = 10), "1 predictor")
  expect_named(filtered$features, c("site", "assessment", "rain_sum_window_m15_m10"))
  expect_identical(filtered$coverage, result$coverage)
  expect_message(
    scanned <- scan_windows(weather[weather$site == "A", ], day + 15, windows,
                            "rain", statistics = "sum", sampling_interval = 1),
    "missing data"
  )
  expect_equal(scanned$features$rain_sum, c(15, 62))
})
