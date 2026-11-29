#' Define Custom Relative-Time Windows
#'
#' Supply one pair of offsets per window. Negative offsets are before the
#' reference time, zero is the reference time, and positive offsets are after
#' it. The start is included and the end is excluded. Windows may overlap and
#' are returned in input order.
#'
#' @param intervals Non-empty list of numeric pairs. Each pair contains a
#'   finite start and end, with the start strictly before the end. Optional
#'   list names are used as labels and must be unique and non-blank. Unnamed
#'   pairs get labels that encode their offsets, as in [make_windows()].
#' @param reference_col Optional name of the reference timestamp column.
#'   It is stored on the result for [window_pane()].
#'
#' @return A data frame with `relative_start`, `relative_end`, `width`, and
#'   `label`. Use it with [window_pane()], [scan_windows()], or
#'   [plot_window_pane()]. Set the time unit when calculating summaries.
#'
#' @examples
#' define_windows(list(c(-15, -10), c(-11, -3)))
#' define_windows(list(early = c(-15, -10), late = c(-11, -3)))
#' @export
define_windows <- function(intervals, reference_col = NULL) {
  if (!is.list(intervals) || !is.null(dim(intervals)) ||
      is.data.frame(intervals) || length(intervals) == 0L) {
    stop("`intervals` must be a non-empty list of numeric pairs.", call. = FALSE)
  }
  for (i in seq_along(intervals)) {
    pair <- intervals[[i]]
    if (!is.numeric(pair) || is.complex(pair) || !is.null(dim(pair)) || length(pair) != 2L ||
        any(!is.finite(pair)) || pair[[1L]] >= pair[[2L]] ||
        !is.finite(as.double(pair[[2L]]) - as.double(pair[[1L]]))) {
      stop(sprintf("Interval %d must contain two finite numbers with start before end and finite width.", i),
           call. = FALSE)
    }
  }
  if (!is.null(reference_col) &&
      (!is.character(reference_col) || length(reference_col) != 1L ||
       is.na(reference_col) || !nzchar(trimws(reference_col)))) {
    stop("`reference_col` must be NULL or a non-blank column name.", call. = FALSE)
  }

  start <- vapply(intervals, function(pair) pair[[1L]], numeric(1), USE.NAMES = FALSE)
  end <- vapply(intervals, function(pair) pair[[2L]], numeric(1), USE.NAMES = FALSE)
  labels <- names(intervals)
  if (is.null(labels)) labels <- rep("", length(intervals))
  unnamed <- !is.na(labels) & labels == ""
  labels[unnamed] <- .format_window_label(start, end)[unnamed]
  if (anyNA(labels) || any(!nzchar(trimws(labels))) || anyDuplicated(labels)) {
    stop("Window labels must be unique and non-blank.", call. = FALSE)
  }

  windows <- data.frame(relative_start = start, relative_end = end,
                        width = end - start, label = labels, stringsAsFactors = FALSE)
  attr(windows, "reference_col") <- reference_col
  windows
}
