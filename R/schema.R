#' Normalize a data-frame schema
#'
#' Converts field names to lowercase snake case without modifying values.
#' This allows extracts with uppercase or mixed-case field names to use the
#' canonical package schemas.
#'
#' @param data A data frame.
#' @return A tibble with normalized field names.
#' @export
normalize_schema <- function(data) {
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  out <- tibble::as_tibble(data)
  names(out) <- names(out) |>
    gsub("[^A-Za-z0-9]+", "_", x = _) |>
    gsub("^_+|_+$", "", x = _) |>
    tolower()
  if (anyDuplicated(names(out))) {
    stop("Field names are not unique after schema normalization.", call. = FALSE)
  }
  out
}

check_required_fields <- function(data, required, data_name) {
  missing <- setdiff(required, names(data))
  if (length(missing)) {
    stop(
      "`", data_name, "` is missing required field(s): ",
      paste(missing, collapse = ", "), ".",
      call. = FALSE
    )
  }
  invisible(data)
}

#' Prepare marketing exposure data
#'
#' @param exposure A data frame containing exposure rows. Required fields are
#'   `PRODUCT`, `ENTITY_ID`, `EVENT_DATE`, `INTERACTION_ID`, `MESSAGE_NAME`,
#'   `MESSAGE_DURATION`, and `CONTENT_PACK_NAME`; field matching is case
#'   insensitive after normalization.
#' @return A canonical tibble. Rows without product, entity, or date identifiers
#'   are removed. Missing durations and grouping fields remain missing so each
#'   analysis module can apply its documented filter.
#' @export
prepare_exposure_data <- function(exposure) {
  exposure <- normalize_schema(exposure)
  required <- c(
    "product", "entity_id", "event_date", "interaction_id", "message_name",
    "message_duration", "content_pack_name"
  )
  check_required_fields(exposure, required, "exposure")

  optional <- c("sequence", "segment", "tier")
  for (field in setdiff(optional, names(exposure))) {
    exposure[[field]] <- NA
  }

  exposure |>
    dplyr::mutate(
      product = toupper(as_nonempty_character(.data$product)),
      entity_id = as_nonempty_character(.data$entity_id),
      event_date = as_date_strict(.data$event_date, "event_date"),
      interaction_id = as_nonempty_character(.data$interaction_id),
      message_name = as_nonempty_character(.data$message_name),
      content_pack_name = as_nonempty_character(.data$content_pack_name),
      message_duration = suppressWarnings(as.numeric(.data$message_duration)),
      sequence = suppressWarnings(as.numeric(.data$sequence)),
      segment = as_nonempty_character(.data$segment),
      tier = as_nonempty_character(.data$tier)
    ) |>
    dplyr::filter(!is.na(.data$product), !is.na(.data$entity_id), !is.na(.data$event_date))
}

#' Prepare omnichannel activity data
#'
#' @param activity A data frame containing activity events. Required fields are
#'   `PRODUCT`, `ENTITY_ID`, `EVENT_DATE`, and `ACTIVITY`; field matching is case
#'   insensitive after normalization.
#' @return A canonical tibble with invalid identifier rows removed.
#' @export
prepare_activity_data <- function(activity) {
  activity <- normalize_schema(activity)
  required <- c("product", "entity_id", "event_date", "activity")
  check_required_fields(activity, required, "activity")

  activity |>
    dplyr::mutate(
      product = toupper(as_nonempty_character(.data$product)),
      entity_id = as_nonempty_character(.data$entity_id),
      event_date = as_date_strict(.data$event_date, "event_date"),
      activity = tolower(as_nonempty_character(.data$activity)),
      activity = dplyr::recode(
        .data$activity,
        bplus = "bplus",
        b_plus = "bplus",
        `b-plus` = "bplus"
      )
    ) |>
    dplyr::filter(
      !is.na(.data$product), !is.na(.data$entity_id),
      !is.na(.data$event_date), !is.na(.data$activity)
    )
}
