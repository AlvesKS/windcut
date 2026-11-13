#' Scan Candidate Weather Windows Relative to a Reference Time
#'
#' For each candidate window, subsets the weather series relative to a reference
#' time and computes summary features. The reference can be an assessment date,
#' planting date, flowering date, inoculation date, or any other biologically
#' meaningful timestamp.
#'
#' @param weather A weather data frame.
#' @param reference_time Reference time used to place the candidate windows.
#' @param windows A data frame created by [make_windows()].
#' @inheritParams summarise_weather_window
#' @param time_col Name of the weather timestamp column.
#' @param unit Time unit for relative-time windows. One of `"days"` or
#'   `"hours"`.
#' @details The configured time column cannot be selected in `weather_cols`.
#'   Summary names must not collide with window metadata. An empty window grid
#'   is returned unchanged after validating the explicit summary specification.
#'
#' @return A data frame with one row per candidate window and summary metrics.
#' @export
scan_windows <- function(
    weather,
    reference_time,
    windows,
    weather_cols,
    time_col = "time",
    unit = c("days", "hours"),
    statistics
) {
  unit <- match.arg(unit)
  weather_cols <- .resolve_weather_cols(weather_cols, weather, metadata_cols = time_col)
  statistics <- .resolve_window_statistics(statistics, names(weather_cols))
  .validate_summary_names(
    c(names(windows), "window_start", "window_end", "n_obs", .window_metric_names(statistics)),
    "Window output names"
  )
  weather <- validate_weather_data(
    weather,
    time_col = time_col,
    required_cols = unname(weather_cols)
  )

  if (!inherits(reference_time, "POSIXct")) {
    reference_time <- as.POSIXct(reference_time, tz = "UTC")
  }

  if (nrow(windows) == 0) {
    return(windows)
  }

  seconds_per_unit <- if (identical(unit, "days")) 86400 else 3600
  rows <- vector("list", nrow(windows))

  for (i in seq_len(nrow(windows))) {
    relative_start <- windows$relative_start[[i]]
    relative_end <- windows$relative_end[[i]]

    window_start <- reference_time + (relative_start * seconds_per_unit)
    window_end <- reference_time + (relative_end * seconds_per_unit)

    inside <- weather[[time_col]] >= window_start & weather[[time_col]] < window_end
    summary_row <- summarise_weather_window(
      weather = weather[inside, , drop = FALSE],
      weather_cols = weather_cols,
      statistics = statistics
    )

    rows[[i]] <- cbind(
      windows[i, , drop = FALSE],
      window_start = window_start,
      window_end = window_end,
      summary_row,
      row.names = NULL
    )
  }

  do.call(rbind, rows)
}

