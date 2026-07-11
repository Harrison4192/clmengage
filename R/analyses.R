#' Analyze overall paired activity
#'
#' @param paired Content-item-level paired activity from [match_activity_windows()].
#' @return A pre/post summary by product, window, and activity type.
#' @export
analyze_overall <- function(paired) {
  summarize_pre_post(
    paired,
    c("product", "window_days", "window_label", "activity")
  )
}

#' Analyze activity by message
#'
#' @param paired Content-item-level paired activity containing `message_name`.
#' @return A pre/post summary by message.
#' @export
analyze_messages <- function(paired) {
  summarize_pre_post(
    paired,
    c("product", "window_days", "window_label", "message_name", "activity")
  )
}

#' Analyze content-pack duration
#'
#' @param paired Content-pack paired activity containing `duration_bin` and
#'   `total_pack_duration`.
#' @return A list with `by_bin` summaries and Spearman `correlation` results.
#' @export
analyze_pack_duration <- function(paired) {
  list(
    by_bin = summarize_pre_post(
      paired,
      c("product", "window_days", "window_label", "duration_bin", "activity")
    ),
    correlation = summarize_correlations(
      paired,
      "total_pack_duration",
      c("product", "window_days", "window_label", "activity")
    )
  )
}

#' Analyze message pairs
#'
#' @param paired Message-pair paired activity containing `message_1` and
#'   `message_2`.
#' @return A pre/post summary by message pair.
#' @export
analyze_message_pairs <- function(paired) {
  summarize_pre_post(
    paired,
    c(
      "product", "window_days", "window_label",
      "message_1", "message_2", "activity"
    )
  )
}

#' Analyze the number of content items per interaction
#'
#' @param paired Interaction-level paired activity containing `content_count_bin`,
#'   `total_items`, and `total_duration`.
#' @return A list with `by_bin` summaries and Spearman `correlation` results.
#' @export
analyze_content_counts <- function(paired) {
  list(
    by_bin = summarize_pre_post(
      paired,
      c("product", "window_days", "window_label", "content_count_bin", "activity")
    ),
    correlation = summarize_correlations(
      paired,
      c("total_items", "total_duration"),
      c("product", "window_days", "window_label", "activity")
    )
  )
}

#' Analyze duration-threshold groups
#'
#' @param paired Content-item-level paired activity containing `duration_group`.
#' @return A pre/post summary by threshold group.
#' @export
analyze_duration_threshold <- function(paired) {
  summarize_pre_post(
    paired,
    c("product", "window_days", "window_label", "duration_group", "activity")
  )
}

#' Analyze a segment field
#'
#' Missing or blank segment identifiers are removed before aggregation.
#'
#' @param paired Content-item-level paired activity.
#' @param segment_var Name of a segment column, such as `segment` or
#'   `tier`.
#' @return A pre/post summary by segment.
#' @export
analyze_segments <- function(paired, segment_var) {
  segment_var <- rlang::as_name(rlang::ensym(segment_var))
  summarize_pre_post(
    paired,
    c("product", "window_days", "window_label", segment_var, "activity")
  )
}

denominator_summary <- function(exposure_period, content_units, interaction_units, pack_units) {
  products <- sort(unique(exposure_period$product))
  tibble::tibble(product = products) |>
    dplyr::left_join(
      content_units |>
        dplyr::summarise(items_at_threshold = dplyr::n(), .by = "product"),
      by = "product"
    ) |>
    dplyr::left_join(
      pack_units |>
        dplyr::summarise(content_packs = dplyr::n(), .by = "product"),
      by = "product"
    ) |>
    dplyr::left_join(
      interaction_units |>
        dplyr::summarise(interactions = dplyr::n(), .by = "product"),
      by = "product"
    ) |>
    dplyr::left_join(
      exposure_period |>
        dplyr::summarise(entities = dplyr::n_distinct(.data$entity_id), .by = "product"),
      by = "product"
    ) |>
    dplyr::mutate(
      dplyr::across(-dplyr::all_of("product"), ~ tidyr::replace_na(.x, 0L))
    )
}

monthly_overview <- function(exposure_period, activity, threshold) {
  exposure_month <- exposure_period |>
    dplyr::mutate(month = lubridate::floor_date(.data$event_date, "month"))
  monthly_core <- exposure_month |>
    dplyr::summarise(
      reached_entities = dplyr::n_distinct(.data$entity_id),
      interactions = dplyr::n_distinct(.data$interaction_id),
      content_items = dplyr::n(),
      items_at_threshold = sum(
        !is.na(.data$message_duration) & .data$message_duration >= threshold
      ),
      .by = c("product", "month")
    ) |>
    dplyr::mutate(
      interactions_per_reached_entity = .data$interactions / .data$reached_entities,
      content_items_per_interaction = .data$content_items / .data$interactions,
      pct_items_at_threshold = 100 * .data$items_at_threshold / .data$content_items
    )

  exposure_entity_month <- exposure_month |>
    dplyr::distinct(.data$product, .data$month, .data$entity_id)
  activity_entity_month <- activity |>
    dplyr::mutate(month = lubridate::floor_date(.data$event_date, "month")) |>
    dplyr::distinct(.data$product, .data$month, .data$entity_id, .data$activity) |>
    dplyr::mutate(reached = TRUE)
  types <- sort(unique(activity$activity))

  reach <- exposure_entity_month |>
    tidyr::crossing(activity = types) |>
    dplyr::left_join(
      activity_entity_month,
      by = c("product", "month", "entity_id", "activity")
    ) |>
    dplyr::mutate(reached = tidyr::replace_na(.data$reached, FALSE)) |>
    dplyr::summarise(
      activity_reach_pct = 100 * mean(.data$reached),
      .by = c("product", "month", "activity")
    )

  monthly_core |>
    dplyr::left_join(reach, by = c("product", "month")) |>
    dplyr::arrange(.data$product, .data$month, .data$activity)
}
