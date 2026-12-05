#' Summarise Weather Inside a Single Window
#'
#' Computes a small set of epidemiology-friendly summaries from a subset of a
#' weather time series.
#'
#' @param weather A validated weather data frame.
#' @param weather_cols Required character vector of existing numeric weather
#'   columns. Column names must be unique, non-missing, and non-empty. If named,
#'   every entry must have a unique, non-missing, non-empty output alias;
#'   `.conditions` is reserved. No columns are inferred. Use `character()`
#'   explicitly for condition-only summaries.
#' @param statistics Required summary specification. Use a non-empty character vector to
#'   apply the same statistics to all `weather_cols`, such as
#'   `c("mean", "sd", "IQR")`. Alternatively, use a named list keyed by every
#'   selected column's output alias (or column name when unnamed), with no
#'   unknown keys. Each entry must be a non-empty character vector or a nested
#'   named list of functions or single function names, for example
#'   `list(temp = list(avg = "mean", spread = stats::sd))`. Statistic names
#'   must be unique, non-missing, and non-empty. No summaries are inferred.
#'   The optional `.conditions` entry is a named list of
#'   multivariable condition summaries such as
#'   `count_when(temp >= 18 & rh >= 90)`.
#'
#' @return A list of two one-row data frames. `features` contains summary
#'   metrics. `coverage` contains the row count and missing percentages
#'   relative to supplied rows. Use [scan_windows()] to count missing timestamps.
#' @export
summarise_weather_window <- function(
    weather,
    weather_cols,
    statistics
) {
  weather_cols <- .resolve_weather_cols(weather_cols, weather)
  statistics <- .resolve_window_statistics(statistics, names(weather_cols))
  out <- .summarise_weather_window(weather, weather_cols, statistics, nrow(weather))
  .window_result(out, character(), .window_metric_names(statistics))
}

.summarise_weather_window <- function(weather, weather_cols, statistics, n_expected,
                                      observed = rep(TRUE, nrow(weather))) {
  metrics <- .window_metric_names(statistics)
  .validate_summary_names(c("n_obs", metrics, paste0("missing_pct_", metrics)), "Window output names")
  out <- data.frame(
    n_obs = sum(observed),
    stringsAsFactors = FALSE
  )
  if (any(!observed)) attr(weather, "windcut_unobserved") <- !observed

  for (variable in names(statistics)) {
    for (statistic_name in names(statistics[[variable]])) {
      statistic_fun <- statistics[[variable]][[statistic_name]]
      if (identical(variable, ".conditions")) {
        metric <- statistic_name
        args <- environment(statistic_fun)
        inputs <- intersect(
          c(all.vars(args$condition_expr), all.vars(args$variable_expr)),
          names(weather)
        )
        valid <- observed
        if (length(inputs)) valid <- valid & stats::complete.cases(weather[inputs])
        value <- if (any(valid)) .compute_condition_statistic(weather, statistic_fun) else NA_real_
      } else {
        metric <- paste(variable, statistic_name, sep = "_")
        x <- weather[[weather_cols[[variable]]]]
        valid <- !is.na(x)
        value <- if (any(valid)) .compute_window_statistic(x, statistic_fun) else NA_real_
      }
      out[[metric]] <- value
      out[[paste0("missing_pct_", metric)]] <- if (n_expected > 0) {
        100 * (n_expected - sum(valid)) / n_expected
      } else {
        100
      }
    }
  }

  out
}

.resolve_weather_cols <- function(weather_cols, weather, metadata_cols = character(),
                                  cols_arg = "weather_cols") {
  cols_label <- paste0("`", cols_arg, "`")
  if (!is.data.frame(weather)) {
    stop("`weather` must be a data frame.", call. = FALSE)
  }
  .validate_summary_names(names(weather), "Column names in `weather`")
  if (!is.character(weather_cols) || !is.null(dim(weather_cols))) {
    stop(cols_label, " must be a character vector; use `character()` for condition-only summaries.", call. = FALSE)
  }
  if (length(weather_cols) == 0) {
    return(stats::setNames(character(), character()))
  }
  .validate_summary_names(unname(weather_cols), cols_label)
  if (is.null(names(weather_cols))) {
    names(weather_cols) <- weather_cols
  }
  .validate_summary_names(names(weather_cols), paste("Aliases in", cols_label))
  if (".conditions" %in% names(weather_cols)) {
    stop("`.conditions` is reserved and cannot be a ", cols_label, " alias.", call. = FALSE)
  }
  missing_cols <- setdiff(weather_cols, names(weather))
  if (length(missing_cols) > 0) {
    stop(sprintf("Missing weather columns: %s.", paste(missing_cols, collapse = ", ")), call. = FALSE)
  }
  metadata <- intersect(weather_cols, metadata_cols)
  if (length(metadata) > 0) {
    stop(sprintf("%s cannot aggregate metadata columns: %s.", cols_label, paste(metadata, collapse = ", ")), call. = FALSE)
  }
  numeric_cols <- vapply(weather[unname(weather_cols)], function(x) {
    is.numeric(x) && is.null(dim(x))
  }, logical(1))
  if (any(!numeric_cols)) {
    stop(sprintf("Selected weather columns must be numeric vectors: %s.", paste(weather_cols[!numeric_cols], collapse = ", ")), call. = FALSE)
  }
  weather_cols
}

.resolve_window_statistics <- function(statistics, variables, cols_arg = "weather_cols") {
  if (is.character(statistics)) {
    statistic_spec <- .resolve_weather_statistic_spec(statistics)
    if (length(variables) == 0) {
      stop("Empty `", cols_arg, "` requires `.conditions` summaries.", call. = FALSE)
    }
    out <- stats::setNames(
      rep(list(statistic_spec), length(variables)),
      variables
    )
    .validate_summary_names(c("n_obs", .window_metric_names(out)), "Summary output names")
    return(out)
  }

  if (!is.list(statistics) || length(statistics) == 0) {
    stop("`statistics` must be a non-empty character vector or a named per-variable list.", call. = FALSE)
  }
  .validate_summary_names(names(statistics), "Keys in `statistics`")

  unknown_variables <- setdiff(names(statistics), c(variables, ".conditions"))
  if (length(unknown_variables) > 0) {
    stop(sprintf("Unknown weather variables in `statistics`: %s.", paste(unknown_variables, collapse = ", ")), call. = FALSE)
  }
  missing_variables <- setdiff(variables, names(statistics))
  if (length(missing_variables) > 0) {
    stop(sprintf("Missing statistics for weather variables: %s.", paste(missing_variables, collapse = ", ")), call. = FALSE)
  }

  out <- list()
  for (variable in variables) {
    out[[variable]] <- .resolve_weather_statistic_spec(statistics[[variable]])
  }
  if (".conditions" %in% names(statistics)) {
    out[[".conditions"]] <- .resolve_condition_statistic_spec(statistics[[".conditions"]])
  }

  .validate_summary_names(c("n_obs", .window_metric_names(out)), "Summary output names")
  out
}

.validate_summary_names <- function(x, label) {
  if (is.null(x) || anyNA(x) || any(!nzchar(x)) || anyDuplicated(x)) {
    stop(sprintf("%s must be unique, non-missing, non-empty names.", label), call. = FALSE)
  }
}

.resolve_weather_statistic_spec <- function(statistics) {
  if (is.character(statistics) && is.null(dim(statistics)) && length(statistics) > 0) {
    .validate_summary_names(unname(statistics), "Statistic names")
  } else if (is.list(statistics) && length(statistics) > 0) {
    .validate_summary_names(names(statistics), "Custom statistic names")
    valid <- vapply(statistics, function(x) {
      is.function(x) || (is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x))
    }, logical(1))
    if (!all(valid)) {
      stop("Each custom statistic must be a function or a single non-empty function name.", call. = FALSE)
    }
  } else {
    stop("Each variable's statistics must be a non-empty character vector or a nested named list of custom functions.", call. = FALSE)
  }
  # FDA callers retain the shared resolver's existing contract.
  .resolve_statistic_spec(statistics)
}

.resolve_statistic_spec <- function(statistics) {
  if (is.function(statistics)) {
    stop("Custom statistic functions must be supplied in a named list.", call. = FALSE)
  }

  if (is.character(statistics)) {
    unique_statistics <- unique(statistics)
    resolved <- lapply(unique_statistics, function(statistic) {
      tryCatch(
        match.fun(statistic),
        error = function(e) {
          stop(sprintf("Statistic function `%s` was not found.", statistic), call. = FALSE)
        }
      )
    })
    names(resolved) <- unique_statistics
    return(resolved)
  }

  if (!is.list(statistics) || length(statistics) == 0 || is.null(names(statistics)) || any(!nzchar(names(statistics)))) {
    stop("Custom statistic functions must be supplied in a named list.", call. = FALSE)
  }

  resolved <- lapply(seq_along(statistics), function(i) {
    statistic <- statistics[[i]]
    if (is.character(statistic) && length(statistic) == 1) {
      return(tryCatch(
        match.fun(statistic),
        error = function(e) {
          stop(sprintf("Statistic function `%s` was not found.", statistic), call. = FALSE)
        }
      ))
    }
    if (is.function(statistic)) {
      return(statistic)
    }
    stop("Each custom statistic must be a function or a single function name.", call. = FALSE)
  })
  names(resolved) <- names(statistics)
  resolved
}

.window_metric_names <- function(statistics) {
  unlist(lapply(names(statistics), function(variable) {
    if (identical(variable, ".conditions")) {
      return(names(statistics[[variable]]))
    }
    paste(variable, names(statistics[[variable]]), sep = "_")
  }), use.names = FALSE)
}

.compute_window_statistic <- function(x, statistic_fun) {
  value <- tryCatch(
    suppressWarnings(statistic_fun(x, na.rm = TRUE)),
    error = function(e) statistic_fun(x)
  )
  if (is.numeric(value) && length(value) == 1 && is.infinite(value)) {
    return(NA_real_)
  }
  if (!is.numeric(value) || length(value) != 1 || !is.finite(value)) {
    if (is.numeric(value) && length(value) == 1 && is.na(value)) {
      return(NA_real_)
    }
    stop("Each statistic function must return one numeric value.", call. = FALSE)
  }
  as.numeric(value)
}

.resolve_condition_statistic_spec <- function(statistics) {
  if (!is.list(statistics) || length(statistics) == 0) {
    stop("`.conditions` must be a non-empty named list of condition summary functions.", call. = FALSE)
  }
  .validate_summary_names(names(statistics), "`.conditions` names")
  resolved <- lapply(seq_along(statistics), function(i) {
    statistic <- statistics[[i]]
    if (!.is_condition_summary(statistic)) {
      stop("Each `.conditions` entry must be created by a condition summary function such as `count_when()`.", call. = FALSE)
    }
    statistic
  })
  names(resolved) <- names(statistics)
  resolved
}

.compute_condition_statistic <- function(weather, statistic_fun) {
  value <- statistic_fun(weather)
  if (!is.numeric(value) || length(value) != 1 || !is.finite(value)) {
    if (is.numeric(value) && length(value) == 1 && is.na(value)) {
      return(NA_real_)
    }
    stop("Each condition summary function must return one numeric value.", call. = FALSE)
  }
  as.numeric(value)
}

