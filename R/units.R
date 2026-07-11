filter_period <- function(exposure, period) {
  exposure |>
    dplyr::filter(.data$event_date >= period$exposure_start, .data$event_date <= period$exposure_end)
}

add_analysis_id <- function(data) {
  data |>
    dplyr::mutate(analysis_id = seq_len(dplyr::n()))
}

#' Build content item-level analysis units
#'
#' @param exposure Prepared or raw marketing exposure data.
#' @param period One-row period from [derive_analysis_period()].
#' @param duration_threshold Minimum display duration. Set to `NULL` to retain
#'   all non-missing durations.
#' @return One row per eligible content item.
#' @export
build_content_units <- function(exposure, period, duration_threshold = 60) {
  exposure <- prepare_exposure_data(exposure) |> filter_period(period)
  exposure <- exposure |> dplyr::filter(!is.na(.data$message_duration))
  if (!is.null(duration_threshold)) {
    exposure <- exposure |>
      dplyr::filter(.data$message_duration >= duration_threshold)
  }
  exposure |>
    dplyr::mutate(anchor_date = .data$event_date) |>
    add_analysis_id()
}

#' Build interaction-level analysis units
#'
#' @param exposure Prepared or raw marketing exposure data.
#' @param period One-row period from [derive_analysis_period()].
#' @param duration_threshold Minimum duration for content items counted inside an interaction.
#' @param content_count_breaks Numeric breaks passed to [base::cut()].
#' @param content_count_labels Labels for the intervals.
#' @return One row per eligible interaction.
#' @export
build_interaction_units <- function(
    exposure,
    period,
    duration_threshold = 60,
    content_count_breaks = c(0, 1, 3, 5, 10, Inf),
    content_count_labels = c("1", "2-3", "4-5", "6-10", "11+")) {
  content_items <- build_content_units(exposure, period, duration_threshold) |>
    dplyr::filter(!is.na(.data$interaction_id))
  if (length(content_count_labels) != length(content_count_breaks) - 1L) {
    stop("`content_count_labels` must label every interval.", call. = FALSE)
  }

  content_items |>
    dplyr::summarise(
      entity_id = dplyr::first(.data$entity_id),
      anchor_date = dplyr::first(.data$event_date),
      total_items = dplyr::n(),
      total_duration = sum(.data$message_duration, na.rm = TRUE),
      unique_messages = dplyr::n_distinct(.data$message_name, na.rm = TRUE),
      .by = c("product", "interaction_id")
    ) |>
    dplyr::mutate(
      content_count_bin = cut(
        .data$total_items,
        breaks = content_count_breaks,
        labels = content_count_labels,
        include.lowest = TRUE,
        right = TRUE
      )
    ) |>
    add_analysis_id()
}

#' Create empirical quantile bins
#'
#' @param x Numeric vector.
#' @param max_bins Maximum number of quantile bins.
#' @return An ordered factor. Missing inputs remain missing; duplicate
#'   quantiles are collapsed automatically.
#' @export
empirical_bins <- function(x, max_bins = 5L) {
  x <- as.numeric(x)
  valid <- x[!is.na(x)]
  if (!length(valid)) return(factor(rep(NA_character_, length(x))))
  if (max_bins < 1L) stop("`max_bins` must be positive.", call. = FALSE)

  breaks <- unique(as.numeric(stats::quantile(
    valid,
    probs = seq(0, 1, length.out = as.integer(max_bins) + 1L),
    na.rm = TRUE,
    names = FALSE,
    type = 7
  )))
  if (length(breaks) < 2L) {
    label <- format(breaks[[1]], trim = TRUE, scientific = FALSE)
    return(factor(ifelse(is.na(x), NA_character_, label), levels = label, ordered = TRUE))
  }

  labels <- paste0(
    format(utils::head(breaks, -1L), trim = TRUE, scientific = FALSE), "-",
    format(utils::tail(breaks, -1L), trim = TRUE, scientific = FALSE), " sec"
  )
  cut_breaks <- breaks
  cut_breaks[[1]] <- -Inf
  cut_breaks[[length(cut_breaks)]] <- Inf
  cut(
    x,
    breaks = cut_breaks,
    labels = labels,
    include.lowest = TRUE,
    right = TRUE,
    ordered_result = TRUE
  )
}

#' Build content-pack analysis units
#'
#' Display duration is summed across all non-missing content-item rows belonging to
#' the same presentation inside the same interaction. No duration threshold is
#' applied before summation.
#'
#' @param exposure Prepared or raw marketing exposure data.
#' @param period One-row period from [derive_analysis_period()].
#' @param max_bins Maximum empirical duration bins.
#' @return One row per interaction and presentation combination.
#' @export
build_content_pack_units <- function(exposure, period, max_bins = 5L) {
  prepare_exposure_data(exposure) |>
    filter_period(period) |>
    dplyr::filter(
      !is.na(.data$interaction_id), !is.na(.data$content_pack_name),
      !is.na(.data$message_duration)
    ) |>
    dplyr::summarise(
      entity_id = dplyr::first(.data$entity_id),
      anchor_date = dplyr::first(.data$event_date),
      total_pack_duration = sum(.data$message_duration, na.rm = TRUE),
      items_in_pack = dplyr::n(),
      messages_in_pack = dplyr::n_distinct(.data$message_name, na.rm = TRUE),
      .by = c("product", "interaction_id", "content_pack_name")
    ) |>
    dplyr::mutate(duration_bin = empirical_bins(.data$total_pack_duration, max_bins)) |>
    dplyr::filter(!is.na(.data$duration_bin)) |>
    add_analysis_id()
}

ordered_unique_messages <- function(message, order) {
  tibble::tibble(
    message = as_nonempty_character(message),
    sequence = suppressWarnings(as.numeric(order)),
    row_order = seq_along(message)
  ) |>
    dplyr::filter(!is.na(.data$message)) |>
    dplyr::mutate(sort_order = dplyr::coalesce(.data$sequence, Inf)) |>
    dplyr::arrange(.data$sort_order, .data$row_order, .data$message) |>
    dplyr::distinct(.data$message) |>
    dplyr::pull("message")
}

#' Build message-pair analysis units
#'
#' All unique two-message combinations inside an eligible interaction are returned in
#' separate `message_1` and `message_2` columns. Missing messages, self-pairs,
#' and one-message interactions are excluded.
#'
#' @param exposure Prepared or raw marketing exposure data.
#' @param period One-row period from [derive_analysis_period()].
#' @param duration_threshold Minimum eligible content item duration.
#' @return One row per interaction and unique message pair.
#' @export
build_message_pair_units <- function(exposure, period, duration_threshold = 60) {
  interactions <- build_content_units(exposure, period, duration_threshold) |>
    dplyr::filter(!is.na(.data$interaction_id), !is.na(.data$message_name)) |>
    dplyr::summarise(
      entity_id = dplyr::first(.data$entity_id),
      anchor_date = dplyr::first(.data$event_date),
      messages = list(ordered_unique_messages(.data$message_name, .data$sequence)),
      .by = c("product", "interaction_id")
    ) |>
    dplyr::mutate(
      pairs = purrr::map(.data$messages, function(messages) {
        if (length(messages) < 2L) {
          return(tibble::tibble(message_1 = character(), message_2 = character()))
        }
        matrix <- utils::combn(messages, 2L)
        tibble::tibble(message_1 = matrix[1, ], message_2 = matrix[2, ])
      })
    ) |>
    tidyr::unnest(cols = "pairs") |>
    dplyr::select(-dplyr::all_of("messages"))

  interactions |>
    dplyr::filter(
      !is.na(.data$message_1), !is.na(.data$message_2),
      .data$message_1 != .data$message_2
    ) |>
    add_analysis_id()
}
