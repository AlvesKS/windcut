#' Aggregate Measurements to Daily Data
#'
#' Converts sub-daily observations to one row per day, optionally within
#' each site or location. The same `statistics` style used by the window
#' workflow is supported here: use a character vector to apply the same
#' statistics to every variable, or use a named list to choose different
#' statistics for different variables. The special `.conditions` entry can be
#' used for multivariable summaries within each daily group.
#'
#' @param weather A data frame of environmental or other numeric measurements.
#' @param id_col Optional site, location, or series identifier column. If
#'   supplied, aggregation is done separately within each ID.
#' @param time_col Name of the timestamp column. Use `NULL` when the input data
#'   already have a day/date column and no separate timestamp column is needed.
#' @param date_col Name of the day/date column. If this column already exists in
#'   `weather`, it is used for daily grouping. If it does not exist,
#'   `aggregate_to_daily()` derives it from `time_col` and creates it in
#'   the output.
#' @param value_cols Character vector naming the numeric columns to summarise.
#'   A named vector maps output variable aliases to input column names. Use
#'   `character()` to request only multivariable `.conditions` summaries.
#' @param statistics Required summary specification. A non-empty character
#'   vector applies the same statistics to every selected column. A named list
#'   assigns statistics by column name or alias. Each entry is a character
#'   vector of statistic names or a named list of functions or function names.
#'   The optional `.conditions` entry is a named list of multivariable
#'   condition summaries, such as `count_when(temp >= 18 & rh >= 90)`.
#'   Condition expressions use the original input column names.
#' @details The configured ID, time, and date columns cannot be selected in
#'   `value_cols`. Summary output names must be unique and must not overwrite
#'   retained metadata. An input with no rows is rejected.
#' @param keep_time If `TRUE`, include a daily `POSIXct` time column at midnight.
#'   Set to `FALSE` when `time_col = NULL`.
#' @param name_prefix Prefix used in aggregated columns. The default
#'   creates names such as `daily_mean_temp` and `daily_sum_rain`.
#'
#' @return A daily data frame sorted by ID and date.
#'
#' @examples
#' hourly <- simulate_weather_series(days = 5, n_series = 2, id_col = "site_id", seed = 1)
#'
#' aggregate_to_daily(
#'   hourly,
#'   id_col = "site_id",
#'   value_cols = c("temp", "rh", "rain"),
#'   statistics = list(temp = c("mean", "max"), rh = "mean", rain = "sum")
#' )
#'
#' @export
aggregate_to_daily <- function(
    weather,
    id_col = NULL,
    time_col = "time",
    date_col = "date",
    value_cols,
    statistics,
    keep_time = TRUE,
    name_prefix = "daily"
) {
  .aggregate_daily(
    weather, id_col, time_col, date_col, value_cols, statistics,
    keep_time, name_prefix, cols_arg = "value_cols"
  )
}

.aggregate_daily <- function(
    weather, id_col, time_col, date_col, value_cols, statistics,
    keep_time, name_prefix, cols_arg
) {
  if (!is.null(id_col) && (!is.character(id_col) || length(id_col) != 1 || !nzchar(id_col))) {
    stop("`id_col` must be `NULL` or a single non-empty string.", call. = FALSE)
  }
  if (!is.null(time_col) && (!is.character(time_col) || length(time_col) != 1 || !nzchar(time_col))) {
    stop("`time_col` must be `NULL` or a single non-empty string.", call. = FALSE)
  }
  if (!is.character(date_col) || length(date_col) != 1 || !nzchar(date_col)) {
    stop("`date_col` must be a single non-empty string.", call. = FALSE)
  }
  if (!is.logical(keep_time) || length(keep_time) != 1 || is.na(keep_time)) {
    stop("`keep_time` must be `TRUE` or `FALSE`.", call. = FALSE)
  }
  if (!is.character(name_prefix) || length(name_prefix) != 1 || is.na(name_prefix)) {
    stop("`name_prefix` must be a single character string.", call. = FALSE)
  }

  value_cols <- .resolve_weather_cols(
    value_cols, weather, metadata_cols = c(id_col, time_col, date_col),
    cols_arg = cols_arg
  )
  statistics <- .resolve_window_statistics(statistics, names(value_cols), cols_arg = cols_arg)
  daily_names <- unlist(lapply(names(statistics), function(variable) {
    vapply(names(statistics[[variable]]), function(statistic) {
      .daily_output_name(if (variable == ".conditions") "" else variable, statistic, name_prefix)
    }, character(1))
  }), use.names = FALSE)
  .validate_summary_names(
    c(id_col, date_col, if (keep_time) time_col, daily_names),
    "Daily output names"
  )
  if (nrow(weather) == 0) {
    stop("`weather` must contain at least one row for daily aggregation.", call. = FALSE)
  }
  has_date_col <- date_col %in% names(weather)
  if (is.null(time_col) && !has_date_col) {
    stop("`date_col` must exist in `weather` when `time_col = NULL`.", call. = FALSE)
  }

  required_cols <- unname(value_cols)
  if (!is.null(time_col)) {
    required_cols <- c(time_col, required_cols)
  }
  if (has_date_col) {
    required_cols <- c(date_col, required_cols)
  }
  if (!is.null(id_col)) {
    required_cols <- c(id_col, required_cols)
  }
  missing_cols <- setdiff(required_cols, names(weather))
  if (length(missing_cols) > 0) {
    stop(
      sprintf("Missing required columns: %s", paste(missing_cols, collapse = ", ")),
      call. = FALSE
    )
  }

  if (!is.null(time_col) && !inherits(weather[[time_col]], "POSIXct")) {
    weather[[time_col]] <- as.POSIXct(weather[[time_col]], tz = "UTC")
  }
  if (!is.null(time_col) && any(is.na(weather[[time_col]]))) {
    stop("`time_col` could not be converted to valid POSIXct values.", call. = FALSE)
  }

  if (has_date_col) {
    weather$.windcut_date <- as.Date(weather[[date_col]])
    if (any(is.na(weather$.windcut_date))) {
      stop("`date_col` could not be converted to valid Date values.", call. = FALSE)
    }
  } else {
    weather$.windcut_date <- as.Date(weather[[time_col]])
  }

  group_cols <- if (is.null(id_col)) ".windcut_date" else c(id_col, ".windcut_date")
  split_key <- interaction(weather[group_cols], drop = TRUE, lex.order = TRUE)
  split_weather <- split(weather, split_key)

  rows <- lapply(split_weather, function(group_data) {
    out <- data.frame(.windcut_row = 1L, stringsAsFactors = FALSE)
    if (!is.null(id_col)) {
      out[[id_col]] <- group_data[[id_col]][[1]]
    }
    out[[date_col]] <- group_data$.windcut_date[[1]]
    if (keep_time) {
      if (is.null(time_col)) {
        stop("`keep_time = TRUE` requires `time_col` when `time_col = NULL`.", call. = FALSE)
      }
      out[[time_col]] <- as.POSIXct(out[[date_col]], tz = "UTC")
    }

    for (variable in names(statistics)) {
      variable_stats <- statistics[[variable]]
      for (statistic_name in names(variable_stats)) {
        if (identical(variable, ".conditions")) {
          output_name <- .daily_output_name(
            variable = "",
            statistic = statistic_name,
            name_prefix = name_prefix
          )
          out[[output_name]] <- .compute_condition_statistic(
            group_data,
            variable_stats[[statistic_name]]
          )
        } else {
          output_name <- .daily_output_name(
            variable = variable,
            statistic = statistic_name,
            name_prefix = name_prefix
          )
          out[[output_name]] <- .compute_window_statistic(
            group_data[[value_cols[[variable]]]],
            variable_stats[[statistic_name]]
          )
        }
      }
    }

    out
  })

  out <- do.call(rbind, rows)
  out$.windcut_row <- NULL
  rownames(out) <- NULL
  order_cols <- if (is.null(id_col)) date_col else c(id_col, date_col)
  out <- out[do.call(order, out[order_cols]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Aggregate Weather Observations to Daily Data (Legacy)
#'
#' This name is retained for compatibility. Use [aggregate_to_daily()] in new
#' code, replacing `weather_cols` with `value_cols`.
#'
#' @inheritParams aggregate_to_daily
#' @param weather_cols Column selection passed to `value_cols` in
#'   [aggregate_to_daily()].
#' @return A daily data frame sorted by ID and date.
#' @export
aggregate_weather_daily <- function(
    weather,
    id_col = NULL,
    time_col = "time",
    date_col = "date",
    weather_cols,
    statistics,
    keep_time = TRUE,
    name_prefix = "daily"
) {
  .aggregate_daily(
    weather, id_col, time_col, date_col, weather_cols, statistics,
    keep_time, name_prefix, cols_arg = "weather_cols"
  )
}

.daily_output_name <- function(variable, statistic, name_prefix) {
  pieces <- c(name_prefix, statistic, variable)
  pieces <- pieces[nzchar(pieces)]
  paste(pieces, collapse = "_")
}
