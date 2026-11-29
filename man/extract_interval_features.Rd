\name{extract_interval_features}
\alias{extract_interval_features}
\title{Extract Features from Functional Intervals}
\usage{
extract_interval_features(
  data,
  id_col,
  time_col,
  value_col,
  intervals,
  prefix = NULL,
  statistics = "mean",
  time_grid = NULL,
  max_allowed_missing_pct = NULL
)
}
\arguments{
  \item{data}{A data frame in long format.}

  \item{id_col}{Subject identifier column.}

  \item{time_col}{Time column, such as relative day or days after planting.}

  \item{value_col}{Measured series column.}

  \item{intervals}{A data frame with \code{start} and \code{end} columns.}

  \item{prefix}{Prefix used when naming the resulting features.}

  \item{statistics}{Interval statistics to compute. Use function names such as
\code{"mean"}, \code{"sd"}, and \code{"IQR"}, or a named list of custom functions.}

  \item{time_grid}{Expected numeric measurement times on the original scale.
If \code{NULL}, uses the union of observed times across subjects. Supply the
expected grid to count times missing for every subject. Use measurement
times, rather than the denser grid used to plot smoothed curves.}

  \item{max_allowed_missing_pct}{Maximum missing percentage (0 to 100). Drop
a predictor if any subject exceeds this limit. \code{NULL} keeps all predictors.
The \code{coverage} table keeps the diagnostics for dropped predictors.}
}
\value{
A list of two data frames with one row per subject. \code{features}
contains interval summaries. \code{coverage} contains recorded and expected
counts and missing percentages. An interval without any valid measurement
for a subject returns \code{NA} and 100 percent missing.
}
\description{
Uses one or more time intervals to compute subject-level summaries from a
long-format weather series. This is useful after interval-wise testing has
identified periods of functional divergence.
}
\details{
Both interval endpoints are included. Feature names encode the
endpoints using the offset codes from \code{\link[=make_windows]{make_windows()}}, such as
\code{m02_z00} for an interval from -2 through 0. Subject-time pairs must be
unique and infinite measurements are rejected.
}




