#' Simulate a synthetic marketing analysis project
#'
#' Generates fictional product, entity, exposure, and activity records suitable for
#' examples, tests, demonstrations, and training.
#'
#' @param n_entities Number of fictional entities.
#' @param products Fictional product names.
#' @param exposure_start,exposure_end Inclusive marketing exposure date range.
#' @param activity_padding Days of activity coverage on each side of the exposure
#'   date range.
#' @param seed Random seed.
#' @return A list with `exposure` and `activity` tibbles.
#' @export
simulate_marketing_project <- function(
    n_entities = 120L,
    products = c("ALPHA", "BETA", "GAMMA"),
    exposure_start = as.Date("2026-01-01"),
    exposure_end = as.Date("2026-03-31"),
    activity_padding = 60L,
    seed = 20260711L) {
  if (n_entities < 6L) stop("`n_entities` must be at least 6.", call. = FALSE)
  products <- toupper(as_nonempty_character(products))
  if (anyNA(products) || anyDuplicated(products)) {
    stop("`products` must contain unique non-missing names.", call. = FALSE)
  }
  exposure_start <- as_date_strict(exposure_start, "exposure_start")
  exposure_end <- as_date_strict(exposure_end, "exposure_end")
  if (exposure_start > exposure_end) stop("`exposure_start` must not exceed `exposure_end`.", call. = FALSE)
  if (activity_padding < 1L) stop("`activity_padding` must be positive.", call. = FALSE)

  withr_seed(seed, {
    entities <- sprintf("E%04d", seq_len(n_entities))
    segments <- c("early_adopter", "established", "selective")
    deciles <- c("1-3", "4-7", "8-10")
    profile <- tibble::tibble(
      entity_id = entities,
      segment = sample(segments, n_entities, replace = TRUE),
      tier = sample(deciles, n_entities, replace = TRUE)
    )

    interaction_base <- tidyr::expand_grid(product = products, entity_id = entities) |>
      dplyr::mutate(n_interactions = stats::rpois(dplyr::n(), lambda = 1.8)) |>
      tidyr::uncount(n_interactions, .id = "entity_interaction_number") |>
      dplyr::mutate(
        interaction_id = sprintf("INT%06d", dplyr::row_number()),
        event_date = sample(seq(exposure_start, exposure_end, by = "day"), dplyr::n(), replace = TRUE),
        n_content_items = sample(1:7, dplyr::n(), replace = TRUE, prob = c(4, 5, 5, 4, 3, 2, 1)),
        content_pack_name = paste0("PACK_", sample(LETTERS[1:5], dplyr::n(), replace = TRUE))
      ) |>
      dplyr::left_join(profile, by = "entity_id")

    messages <- c("Efficacy", "Safety", "Dosing", "Patient profile", "Administration")
    exposure <- interaction_base |>
      tidyr::uncount(n_content_items, .id = "sequence") |>
      dplyr::mutate(
        message_name = sample(messages, dplyr::n(), replace = TRUE),
        message_duration = round(stats::rgamma(dplyr::n(), shape = 2.4, scale = 34)),
        message_duration = ifelse(stats::runif(dplyr::n()) < 0.02, NA, .data$message_duration)
      ) |>
      dplyr::select(dplyr::all_of(c(
        "product", "entity_id", "event_date", "interaction_id", "content_pack_name",
        "sequence", "message_name", "message_duration", "segment",
        "tier"
      ))) |>
      dplyr::arrange(.data$product, .data$event_date, .data$interaction_id, .data$sequence)

    activity_start <- exposure_start - as.integer(activity_padding)
    activity_end <- exposure_end + as.integer(activity_padding)
    activity_types <- c("edetail", "webinar", "bplus", "fue")
    activity <- tidyr::expand_grid(
      product = products,
      entity_id = entities,
      activity = activity_types
    ) |>
      dplyr::mutate(
        n_events = stats::rpois(
          dplyr::n(),
          lambda = rep(c(2.8, 0.8, 1.6, 1.2), times = length(products) * n_entities)
        )
      ) |>
      tidyr::uncount(n_events) |>
      dplyr::mutate(
        event_date = sample(seq(activity_start, activity_end, by = "day"), dplyr::n(), replace = TRUE)
      ) |>
      dplyr::left_join(profile, by = "entity_id") |>
      dplyr::select(dplyr::all_of(c(
        "product", "entity_id", "event_date", "activity", "tier", "segment"
      )))

    boundary_rows <- tidyr::expand_grid(
      product = products,
      entity_id = entities[[1]],
      event_date = c(activity_start, activity_end),
      activity = "edetail"
    ) |>
      dplyr::left_join(profile, by = "entity_id")
    activity <- dplyr::bind_rows(activity, boundary_rows) |>
      dplyr::arrange(.data$product, .data$event_date, .data$entity_id, .data$activity)

    list(exposure = exposure, activity = activity)
  })
}

withr_seed <- function(seed, code) {
  old_seed_exists <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (old_seed_exists) old_seed <- get(".Random.seed", envir = .GlobalEnv)
  on.exit({
    if (old_seed_exists) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  set.seed(seed)
  force(code)
}
