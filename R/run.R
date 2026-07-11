empty_paired <- function(exposures) {
  exposures[0, , drop = FALSE] |>
    dplyr::mutate(
      window_days = integer(),
      window_label = factor(),
      activity = character(),
      before = numeric(),
      after = numeric(),
      change = numeric(),
      any_before = logical(),
      any_after = logical()
    )
}

pair_units_safely <- function(units, activity, windows) {
  if (!nrow(units)) return(empty_paired(units))
  match_activity_windows(units, activity, windows)
}

#' Run the complete modular marketing exposure analysis
#'
#' @param exposure Marketing exposure data accepted by [prepare_exposure_data()].
#' @param activity Omnichannel activity data accepted by
#'   [prepare_activity_data()].
#' @param config A [marketing_config()] object.
#' @param pack_bins Maximum empirical bins for content-pack duration.
#' @return A `marketing_analysis` list. Every analysis table remains accessible as a
#'   regular tibble and can be replaced by a custom module built from the same
#'   unit and pairing functions.
#' @export
run_marketing_analysis <- function(
    exposure,
    activity,
    config = marketing_config(),
    pack_bins = 5L) {
  exposure <- prepare_exposure_data(exposure)
  activity <- prepare_activity_data(activity)
  period <- derive_analysis_period(exposure, activity, config)
  exposure_period <- filter_period(exposure, period)

  content_items <- build_content_units(exposure_period, period, config$duration_threshold)
  interactions <- build_interaction_units(exposure_period, period, config$duration_threshold)
  packs <- build_content_pack_units(exposure_period, period, pack_bins)
  message_pairs <- build_message_pair_units(
    exposure_period,
    period,
    config$duration_threshold
  )
  threshold_content_items <- build_content_units(exposure_period, period, NULL) |>
    dplyr::mutate(
      duration_group = factor(
        ifelse(
          .data$message_duration < config$duration_threshold,
          "below_threshold",
          "at_or_above_threshold"
        ),
        levels = c("below_threshold", "at_or_above_threshold")
      )
    )

  content_paired <- pair_units_safely(content_items, activity, config$windows)
  interaction_paired <- pair_units_safely(interactions, activity, config$windows)
  pack_paired <- pair_units_safely(packs, activity, config$windows)
  pair_paired <- pair_units_safely(message_pairs, activity, config$windows)
  threshold_paired <- pair_units_safely(threshold_content_items, activity, config$windows)

  duration_results <- analyze_pack_duration(pack_paired)
  content_count_results <- analyze_content_counts(interaction_paired)
  results <- list(
    metadata = tibble::tibble(
      exposure_start = period$exposure_start,
      exposure_end = period$exposure_end,
      activity_start = period$activity_start,
      activity_end = period$activity_end,
      max_window_days = period$max_window_days,
      duration_threshold = config$duration_threshold
    ),
    denominators = denominator_summary(exposure_period, content_items, interactions, packs),
    monthly_overview = monthly_overview(exposure_period, activity, config$duration_threshold),
    overall = analyze_overall(content_paired),
    message = analyze_messages(content_paired),
    pack_duration = duration_results$by_bin,
    pack_duration_correlation = duration_results$correlation,
    message_pair = analyze_message_pairs(pair_paired),
    content_count = content_count_results$by_bin,
    content_count_correlation = content_count_results$correlation,
    duration_threshold = analyze_duration_threshold(threshold_paired),
    segment = analyze_segments(content_paired, segment),
    tier = analyze_segments(content_paired, tier)
  )
  structure(results, class = c("marketing_analysis", "list"), config = config)
}

#' Write marketing analysis result tables
#'
#' @param x A `marketing_analysis` object.
#' @param path Existing or new output directory.
#' @return The normalized output path, invisibly.
#' @export
write_marketing_results <- function(x, path) {
  if (!inherits(x, "marketing_analysis")) {
    stop("`x` must be returned by `run_marketing_analysis()`.", call. = FALSE)
  }
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  tables <- x[vapply(x, is.data.frame, logical(1))]
  purrr::iwalk(tables, function(table, name) {
    utils::write.csv(
      table,
      file.path(path, paste0(name, ".csv")),
      row.names = FALSE,
      na = ""
    )
  })
  invisible(normalizePath(path))
}

#' @export
print.marketing_analysis <- function(x, ...) {
  metadata <- x$metadata[1, ]
  cat("<marketing_analysis>\n")
  cat(
    "  exposure period: ", as.character(metadata$exposure_start), " to ",
    as.character(metadata$exposure_end), "\n", sep = ""
  )
  cat(
    "  activity reference: ", as.character(metadata$activity_start), " to ",
    as.character(metadata$activity_end), "\n", sep = ""
  )
  cat("  products: ", paste(x$denominators$product, collapse = ", "), "\n", sep = "")
  cat("  result tables: ", sum(vapply(x, is.data.frame, logical(1))), "\n", sep = "")
  invisible(x)
}
