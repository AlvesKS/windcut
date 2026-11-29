#' Build a Wide Feature Table from Weather Windows
#'
#' Applies [scan_windows()] to many site-specific reference dates and returns a
#' wide feature table with one row per reference event and one column per metric-window
#' combination. The reference date can be an assessment date, planting date, or
#' any other timestamp stored in the input table.
#'
#' @param weather A weather data frame.
#' @param assessments A data frame containing reference times and optional IDs
#'   or responses.
#' @param windows A data frame created by [make_windows()] or [define_windows()].
#' @param reference_col Name of the reference timestamp column. If `NULL`, the
#'   function uses metadata stored by [make_windows()] or falls back to
#'   `"assessment_time"`.
#' @param id_col Optional identifier column from `assessments` to retain.
#'   By default it also serves as the site key.
#' @param site_col Column used to match sites in both tables. Defaults to
#'   `id_col`. Set explicitly to `NULL` for one shared weather series, even
#'   when retaining an assessment identifier with `id_col`. A site key must
#'   contain no missing or blank values and every assessment site must have weather.
#' @param response_col Optional response column, such as disease intensity.
#' @inheritParams summarise_weather_window
#' @param time_col Name of the weather timestamp column.
#' @param unit Time unit for relative-time windows. One of `"days"` or
#'   `"hours"`.
#' @inheritParams scan_windows
#' @param max_allowed_missing_pct Optional maximum missing percentage (0 to 100).
#'   Drop a predictor column if any assessment exceeds the limit. Its diagnostics
#'   remain in `coverage`. `NULL` keeps all predictor columns.
#' @details Configured time, ID, site, reference, and response columns cannot be
#'   selected in `weather_cols`. Empty assessment tables are rejected.
#'
#' @return A list with two data frames in assessment order. `features` holds
#'   identifiers, the optional response, and predictors. `coverage` holds
#'   identifiers, row counts, and missing percentages. A single message reports
#'   missing data when present.
#' @export
window_pane <- function(
    weather,
    assessments,
    windows,
    reference_col = NULL,
    id_col = NULL,
    response_col = NULL,
    weather_cols,
    time_col = "time",
    unit = c("days", "hours"),
    statistics,
    site_col = id_col,
    sampling_interval = NULL,
    max_allowed_missing_pct = NULL
) {
  unit <- match.arg(unit)
  .validate_missing_pct(max_allowed_missing_pct)

  if (!is.data.frame(assessments)) {
    stop("`assessments` must be a data frame.", call. = FALSE)
  }

  if (is.null(reference_col)) {
    reference_col <- attr(windows, "reference_col", exact = TRUE)
  }
  if (is.null(reference_col)) {
    reference_col <- "assessment_time"
  }
  weather_cols <- .resolve_weather_cols(
    weather_cols, weather,
    metadata_cols = c(time_col, id_col, site_col, reference_col, response_col)
  )
  statistics <- .resolve_window_statistics(statistics, names(weather_cols))
  if (nrow(assessments) == 0) {
    stop("`assessments` must contain at least one row.", call. = FALSE)
  }

  if (!reference_col %in% names(assessments)) {
    stop(sprintf("`reference_col` '%s' was not found.", reference_col), call. = FALSE)
  }

  if (!is.null(id_col)) {
    if (!id_col %in% names(assessments)) {
      stop(sprintf("`id_col` '%s' was not found in `assessments`.", id_col), call. = FALSE)
    }
  }

  if (!is.null(site_col)) {
    if (!is.character(site_col) || length(site_col) != 1L ||
        is.na(site_col) || !nzchar(site_col)) {
      stop("`site_col` must be NULL or a single non-empty column name.", call. = FALSE)
    }
    if (!site_col %in% names(assessments) || !site_col %in% names(weather)) {
      stop(sprintf(
        "`site_col` '%s' must exist in both tables. Use `site_col = NULL` for shared weather.",
        site_col
      ), call. = FALSE)
    }
    weather_sites <- weather[[site_col]]
    assessment_sites <- assessments[[site_col]]
    if (anyNA(weather_sites) || anyNA(assessment_sites)) {
      stop("`site_col` must not contain missing site IDs.", call. = FALSE)
    }
    if (any(trimws(as.character(weather_sites)) == "") ||
        any(trimws(as.character(assessment_sites)) == "")) {
      stop("`site_col` must not contain blank site IDs.", call. = FALSE)
    }
    if (!all(assessment_sites %in% weather_sites)) {
      stop("Every assessment site must have a matching site in `weather`.", call. = FALSE)
    }
  }

  if (!is.null(response_col) && !response_col %in% names(assessments)) {
    stop(sprintf("`response_col` '%s' was not found in `assessments`.", response_col), call. = FALSE)
  }

  reference_times <- assessments[[reference_col]]
  if (!inherits(reference_times, "POSIXct")) {
    reference_times <- as.POSIXct(reference_times, tz = "UTC")
  }

  rows <- vector("list", nrow(assessments))

  for (i in seq_len(nrow(assessments))) {
    weather_i <- weather
    if (!is.null(site_col)) {
      weather_i <- weather[weather_sites %in% assessment_sites[i], , drop = FALSE]
    }

    scanned <- .scan_windows(
      weather = weather_i,
      reference_time = reference_times[[i]],
      windows = windows,
      weather_cols = weather_cols,
      time_col = time_col,
      unit = unit,
      statistics = statistics,
      sampling_interval = sampling_interval
    )

    metric_cols <- setdiff(
      names(scanned),
      c(names(windows), "window_start", "window_end")
    )
    feature_names <- as.vector(outer(metric_cols, scanned$label, paste, sep = "_"))
    predictors <- as.vector(outer(
      .window_metric_names_for_scan(scanned, windows), scanned$label, paste, sep = "_"
    ))
    .validate_summary_names(
      c(unique(c(id_col, site_col)), reference_col, response_col, feature_names),
      "Feature output names"
    )
    feature_values <- as.vector(t(scanned[, metric_cols, drop = FALSE]))
    row <- stats::setNames(as.list(feature_values), feature_names)

    row[[reference_col]] <- reference_times[[i]]

    if (!is.null(id_col)) {
      row[[id_col]] <- assessments[[id_col]][[i]]
    }
    if (!is.null(site_col)) {
      row[[site_col]] <- assessment_sites[[i]]
    }

    if (!is.null(response_col)) {
      row[[response_col]] <- assessments[[response_col]][[i]]
    }

    rows[[i]] <- as.data.frame(row, check.names = FALSE, stringsAsFactors = FALSE)
  }

  out <- do.call(rbind, rows)

  keys <- c(unique(c(id_col, site_col)), reference_col)
  .window_result(out, keys, predictors, max_allowed_missing_pct, response_col)
}

