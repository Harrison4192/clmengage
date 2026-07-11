#' Match activity to symmetric windows around marketing exposure
#'
#' Activity is matched only when `product` and `entity_id` equal the exposure row
#' and the activity date falls inside the requested window. The exposure date
#' itself is excluded from both periods. Missing activity is represented by a
#' zero count for every observed activity type.
#'
#' @param exposures A data frame with unique `analysis_id`, `product`,
#'   `entity_id`, and `anchor_date` fields. Additional columns are retained.
#' @param activity Activity event data accepted by [prepare_activity_data()].
#' @param windows Named numeric vector of window lengths in days.
#' @return A paired tibble with one row per analysis unit, window, and activity
#'   type. `before`, `after`, and `change` are event counts.
#' @export
match_activity_windows <- function(
    exposures,
    activity,
    windows = c(`2 weeks` = 14L, `1 month` = 30L, `2 months` = 60L)) {
  exposures <- tibble::as_tibble(exposures)
  required <- c("analysis_id", "product", "entity_id", "anchor_date")
  check_required_fields(exposures, required, "exposures")
  windows <- validate_windows(windows)
  activity <- prepare_activity_data(activity)

  if (anyDuplicated(exposures$analysis_id)) {
    stop("`analysis_id` must uniquely identify exposure rows.", call. = FALSE)
  }
  if (!nrow(exposures)) {
    return(
      exposures |>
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
    )
  }

  exposures <- exposures |>
    dplyr::mutate(
      product = toupper(as_nonempty_character(.data$product)),
      entity_id = as_nonempty_character(.data$entity_id),
      anchor_date = as_date_strict(.data$anchor_date, "anchor_date")
    ) |>
    dplyr::filter(
      !is.na(.data$product), !is.na(.data$entity_id), !is.na(.data$anchor_date)
    )

  activity_daily <- activity |>
    dplyr::count(.data$product, .data$entity_id, .data$event_date, .data$activity,
                 name = "activity_count")
  activity_types <- sort(unique(activity_daily$activity))
  if (!length(activity_types)) {
    stop("`activity` contains no valid activity types.", call. = FALSE)
  }

  base <- exposures |>
    dplyr::select(dplyr::all_of(c("analysis_id", "product", "entity_id", "anchor_date")))
  labels <- names(windows)
  event_windows <- purrr::map2_dfr(windows, labels, function(days, label) {
    dplyr::bind_rows(
      base |>
        dplyr::mutate(
          window_days = as.integer(days),
          window_label = label,
          period = "before",
          start_date = .data$anchor_date - as.integer(days),
          end_date = .data$anchor_date - 1L
        ),
      base |>
        dplyr::mutate(
          window_days = as.integer(days),
          window_label = label,
          period = "after",
          start_date = .data$anchor_date + 1L,
          end_date = .data$anchor_date + as.integer(days)
        )
    )
  })

  hit_counts <- activity_daily |>
    dplyr::inner_join(
      event_windows,
      by = dplyr::join_by(
        product, entity_id, event_date >= start_date, event_date <= end_date
      ),
      relationship = "many-to-many"
    ) |>
    dplyr::summarise(
      touches = sum(.data$activity_count),
      .by = c("analysis_id", "window_days", "window_label", "period", "activity")
    )

  grid <- tidyr::expand_grid(
    analysis_id = exposures$analysis_id,
    window_days = unname(windows),
    activity = activity_types
  ) |>
    dplyr::mutate(
      window_label = names(windows)[match(.data$window_days, unname(windows))]
    )

  grid |>
    dplyr::left_join(exposures, by = "analysis_id") |>
    dplyr::left_join(
      hit_counts,
      by = c("analysis_id", "window_days", "window_label", "activity")
    ) |>
    tidyr::pivot_wider(
      names_from = "period",
      values_from = "touches",
      values_fill = 0
    ) |>
    dplyr::mutate(
      before = tidyr::replace_na(.data$before, 0),
      after = tidyr::replace_na(.data$after, 0),
      change = .data$after - .data$before,
      any_before = .data$before > 0,
      any_after = .data$after > 0,
      window_label = factor(.data$window_label, levels = names(windows))
    )
}

#' Summarize paired before/after activity
#'
#' @param paired Output from [match_activity_windows()].
#' @param group_vars Character vector of grouping fields. Missing or blank
#'   grouping values are removed before aggregation.
#' @return A tibble containing denominators, activity change, reach change,
#'   and paired significance metrics.
#' @details `activity_change` is the mean of `after - before` per analysis
#'   unit. `activity_change_per_100_units` is the same quantity multiplied by
#'   100. `reach_change_pp` is 100 times the difference between the proportion
#'   of units with any activity after and before. The activity p-value uses a
#'   paired Wilcoxon signed-rank test. The reach p-value uses the exact
#'   two-sided binomial form of McNemar's test on discordant units.
#' @export
summarize_pre_post <- function(
    paired,
    group_vars = c("product", "window_days", "window_label", "activity")) {
  paired <- tibble::as_tibble(paired)
  required <- c(
    "analysis_id", "entity_id", "before", "after", "change",
    "any_before", "any_after"
  )
  check_required_fields(paired, required, "paired")
  group_vars <- normalize_group_vars(group_vars, paired)
  paired <- drop_missing_groups(paired, group_vars)

  paired |>
    dplyr::summarise(
      units = dplyr::n_distinct(.data$analysis_id),
      entities = dplyr::n_distinct(.data$entity_id),
      before_total = sum(.data$before, na.rm = TRUE),
      after_total = sum(.data$after, na.rm = TRUE),
      activity_change = mean(.data$change, na.rm = TRUE),
      activity_change_per_100_units = mean(.data$change, na.rm = TRUE) * 100,
      reach_before = mean(.data$any_before, na.rm = TRUE),
      reach_after = mean(.data$any_after, na.rm = TRUE),
      reach_change_pp = (
        mean(.data$any_after, na.rm = TRUE) -
          mean(.data$any_before, na.rm = TRUE)
      ) * 100,
      reach_discordant_units = sum(.data$any_before != .data$any_after, na.rm = TRUE),
      activity_p_value = safe_paired_wilcox(.data$before, .data$after),
      reach_p_value = safe_reach_test(.data$any_before, .data$any_after),
      .by = dplyr::all_of(group_vars)
    ) |>
    dplyr::mutate(
      direction = dplyr::case_when(
        .data$activity_change > 0 ~ "after_higher",
        .data$activity_change < 0 ~ "after_lower",
        TRUE ~ "no_change"
      )
    )
}

summarize_correlations <- function(paired, predictors, group_vars) {
  paired <- tibble::as_tibble(paired)
  group_vars <- normalize_group_vars(group_vars, paired)
  predictors <- normalize_group_vars(predictors, paired)
  grouped <- split(paired, interaction(paired[group_vars], drop = TRUE, lex.order = TRUE))
  if (!length(grouped)) return(tibble::tibble())

  purrr::map_dfr(grouped, function(chunk) {
    keys <- chunk[1, group_vars, drop = FALSE]
    estimates <- purrr::map_dfr(predictors, function(predictor) {
      result <- safe_spearman(chunk[[predictor]], chunk$change)
      tibble::tibble(
        predictor = predictor,
        units = dplyr::n_distinct(chunk$analysis_id),
        spearman_rho = result[["estimate"]],
        p_value = result[["p_value"]]
      )
    })
    dplyr::bind_cols(keys[rep(1, nrow(estimates)), , drop = FALSE], estimates)
  })
}
