#' Scan Candidate Weather Windows Relative to a Reference Time
#'
#' For each candidate window, subsets the weather series relative to a reference
#' time and computes summary features. The reference can be an assessment date,
#' planting date, flowering date, inoculation date, or any other biologically
#' meaningful timestamp.
#'
#' @param weather A weather data frame.
#' @param reference_time Reference time used to place the candidate windows.
#' @param windows A data frame created by [make_windows()] or [define_windows()].
#' @inheritParams summarise_weather_window
#' @param time_col Name of the weather timestamp column.
#' @param unit Time unit for relative-time windows. One of `"days"` or
#'   `"hours"`.
#' @param sampling_interval Expected spacing between measurements, in `unit`.
#'   If `NULL`, uses the shortest gap between recorded timestamps within the
#'   series, or one unit if fewer than two timestamps are available. Supply the
#'   spacing when gaps may hide the actual sampling frequency.
#' @param max_allowed_missing_pct Optional maximum missing percentage (0 to 100).
#'   If any window exceeds it, drop that predictor across windows. The
#'   `missing_pct_` diagnostics are retained. `NULL` keeps all predictors.
#' @details The configured time column cannot be selected in `weather_cols`.
#'   Summary names must not collide with window metadata. An empty window grid
#'   is returned unchanged after validating the explicit summary specification.
#'
#' @return A list of two data frames with one row per candidate window.
#'   `features` contains window metadata and summary metrics. `coverage`
#'   contains window metadata, row counts, and missing percentages.
#' @export
scan_windows <- function(
    weather,
    reference_time,
    windows,
    weather_cols,
    time_col = "time",
    unit = c("days", "hours"),
    statistics,
    sampling_interval = NULL,
    max_allowed_missing_pct = NULL
) {
  .validate_missing_pct(max_allowed_missing_pct)
  out <- .scan_windows(weather, reference_time, windows, weather_cols, time_col,
                       match.arg(unit), statistics, sampling_interval)
  keys <- intersect(c(names(windows), "window_start", "window_end"), names(out))
  .window_result(out, keys, .window_metric_names_for_scan(out, windows),
                 max_allowed_missing_pct)
}

.scan_windows <- function(
    weather, reference_time, windows, weather_cols, time_col, unit, statistics,
    sampling_interval
) {
  weather_cols <- .resolve_weather_cols(weather_cols, weather, metadata_cols = time_col)
  statistics <- .resolve_window_statistics(statistics, names(weather_cols))
  .validate_summary_names(
    c(names(windows), "window_start", "window_end", "n_obs", "n_expected",
      .window_metric_names(statistics), paste0("missing_pct_", .window_metric_names(statistics))),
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
  times <- as.numeric(weather[[time_col]])
  if (is.null(sampling_interval)) {
    step <- if (length(times) > 1L) min(diff(times)) else seconds_per_unit
  } else {
    .validate_numeric_scalar(sampling_interval, "sampling_interval")
    if (sampling_interval <= 0) stop("`sampling_interval` must be positive.", call. = FALSE)
    step <- sampling_interval * seconds_per_unit
  }
  origin <- if (length(times)) times[1L] else as.numeric(reference_time)
  slots <- (times - origin) / step
  if (any(abs(slots - round(slots)) > 1e-7)) {
    stop("Weather timestamps must lie on a regular grid. Check `sampling_interval`.", call. = FALSE)
  }
  slots <- round(slots)
  rows <- vector("list", nrow(windows))

  for (i in seq_len(nrow(windows))) {
    relative_start <- windows$relative_start[[i]]
    relative_end <- windows$relative_end[[i]]

    window_start <- reference_time + (relative_start * seconds_per_unit)
    window_end <- reference_time + (relative_end * seconds_per_unit)

    first <- ceiling((as.numeric(window_start) - origin) / step - 1e-7)
    end <- ceiling((as.numeric(window_end) - origin) / step - 1e-7)
    expected <- max(0, end - first)
    window_slots <- seq_len(expected) + first - 1
    indices <- match(window_slots, slots)
    summary_row <- .summarise_weather_window(
      weather[indices, , drop = FALSE], weather_cols, statistics, expected,
      observed = !is.na(indices)
    )

    rows[[i]] <- cbind(
      windows[i, , drop = FALSE],
      window_start = window_start,
      window_end = window_end,
      n_expected = expected,
      summary_row,
      row.names = NULL
    )
  }

  do.call(rbind, rows)
}

.window_metric_names_for_scan <- function(out, windows) {
  metrics <- setdiff(names(out), c(names(windows), "window_start", "window_end", "n_obs", "n_expected"))
  metrics[paste0("missing_pct_", metrics) %in% names(out)]
}

.is_window_diagnostic <- function(x) {
  grepl("^(missing_pct_|n_expected(_|$)|n_obs(_|$))", x)
}

.validate_missing_pct <- function(limit) {
  if (is.null(limit)) return(invisible(NULL))
  .validate_numeric_scalar(limit, "max_allowed_missing_pct")
  if (limit < 0 || limit > 100) {
    stop("`max_allowed_missing_pct` must be between 0 and 100.", call. = FALSE)
  }
}

.window_result <- function(out, keys, metrics, limit = NULL, response_col = NULL) {
  coverage <- out[if (length(metrics)) paste0("missing_pct_", metrics) else character()]
  affected <- vapply(coverage, function(x) any(x > 0), logical(1))
  dropped <- if (is.null(limit)) character() else
    metrics[vapply(coverage, function(x) any(x > limit), logical(1))]
  if (any(affected)) {
    message(
      sum(affected), " weather predictor(s) have missing data. ",
      if (is.null(limit)) "Set `max_allowed_missing_pct` to drop predictors above a limit."
      else paste(length(dropped), "predictor(s) dropped above the requested limit.")
    )
  }
  diagnostics <- setdiff(names(out), c(keys, response_col, metrics))
  list(
    features = out[, c(keys, response_col, setdiff(metrics, dropped)), drop = FALSE],
    coverage = out[, c(keys, diagnostics), drop = FALSE]
  )
}

