#' windcut: Environmental Predictors for Plant Disease Epidemiology
#'
#' `windcut` constructs predictors from environmental time series aligned
#' to biological events. Define windows directly or identify intervals by
#' comparing trajectories between disease classes. Inspect observation
#' coverage and screen the resulting predictors for redundancy.
#' Simulated weather and assessment datasets are available for practice.
#'
#' @keywords internal
"_PACKAGE"

utils::globalVariables(c(
  "corrected_p_value",
  "difference",
  "end",
  "estimate",
  "group",
  "label",
  "lower",
  "mean_value",
  "relative_end",
  "relative_start",
  "start",
  "time",
  "timing",
  "upper",
  "variable_label",
  "width"
))

