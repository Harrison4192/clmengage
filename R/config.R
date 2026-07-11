#' Create a marketing exposure analysis configuration
#'
#' @param windows Named numeric vector of symmetric window lengths in days.
#' @param duration_threshold Minimum content item display time for primary analyses.
#' @param analysis_start,analysis_end Optional inclusive marketing exposure dates.
#'   When omitted, [derive_analysis_period()] finds the largest period with
#'   complete activity coverage for the longest requested window.
#' @return A `marketing_config` object.
#' @export
marketing_config <- function(
    windows = c(`2 weeks` = 14L, `1 month` = 30L, `2 months` = 60L),
    duration_threshold = 60,
    analysis_start = NULL,
    analysis_end = NULL) {
  windows <- validate_windows(windows)
  if (length(duration_threshold) != 1L || is.na(duration_threshold) || duration_threshold < 0) {
    stop("`duration_threshold` must be one non-negative number.", call. = FALSE)
  }
  if (!is.null(analysis_start)) analysis_start <- as_date_strict(analysis_start, "analysis_start")
  if (!is.null(analysis_end)) analysis_end <- as_date_strict(analysis_end, "analysis_end")
  if (!is.null(analysis_start) && !is.null(analysis_end) && analysis_start > analysis_end) {
    stop("`analysis_start` must not be later than `analysis_end`.", call. = FALSE)
  }
  structure(
    list(
      windows = windows,
      duration_threshold = as.numeric(duration_threshold),
      analysis_start = analysis_start,
      analysis_end = analysis_end
    ),
    class = "marketing_config"
  )
}

#' Derive a complete marketing exposure analysis period
#'
#' @param exposure Prepared marketing exposure data.
#' @param activity Prepared activity data.
#' @param config A [marketing_config()] object.
#' @return A one-row tibble containing the marketing exposure period, required activity
#'   reference period, and maximum window length.
#' @export
derive_analysis_period <- function(exposure, activity, config = marketing_config()) {
  exposure <- prepare_exposure_data(exposure)
  activity <- prepare_activity_data(activity)
  if (!inherits(config, "marketing_config")) {
    stop("`config` must be created by `marketing_config()`.", call. = FALSE)
  }

  max_window <- max(config$windows)
  exposure_start <- max_date(c(min_date(exposure$event_date), min_date(activity$event_date) + max_window))
  exposure_end <- min_date(c(max_date(exposure$event_date), max_date(activity$event_date) - max_window))
  if (!is.null(config$analysis_start)) exposure_start <- config$analysis_start
  if (!is.null(config$analysis_end)) exposure_end <- config$analysis_end

  required_activity_start <- exposure_start - max_window
  required_activity_end <- exposure_end + max_window
  if (
    is.na(exposure_start) || is.na(exposure_end) || exposure_start > exposure_end ||
      min_date(activity$event_date) > required_activity_start ||
      max_date(activity$event_date) < required_activity_end
  ) {
    stop(
      "No valid marketing exposure period has complete activity coverage for the longest window.",
      call. = FALSE
    )
  }

  tibble::tibble(
    exposure_start = exposure_start,
    exposure_end = exposure_end,
    activity_start = required_activity_start,
    activity_end = required_activity_end,
    max_window_days = max_window
  )
}

#' @export
print.marketing_config <- function(x, ...) {
  cat("<marketing_config>\n")
  cat("  windows:", paste(paste0(names(x$windows), "=", x$windows), collapse = ", "), "days\n")
  cat("  duration threshold:", x$duration_threshold, "seconds\n")
  invisible(x)
}
