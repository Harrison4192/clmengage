minimal_exposure <- function() {
  tibble::tribble(
    ~product, ~entity_id, ~event_date, ~interaction_id, ~content_pack_name, ~sequence, ~message_name, ~message_duration, ~segment, ~tier,
    "ALPHA", "H1", as.Date("2026-01-10"), "C1", "P1", 1, "A", 80, "S1", "1-3",
    "ALPHA", "H1", as.Date("2026-01-10"), "C1", "P1", 2, "B", 70, "S1", "1-3",
    "ALPHA", "H1", as.Date("2026-01-10"), "C1", "P1", 3, "C", 40, "S1", "1-3",
    "ALPHA", "H2", as.Date("2026-01-12"), "C2", "P2", 1, NA, 90, NA, "4-7"
  )
}

minimal_period <- function() {
  tibble::tibble(
    exposure_start = as.Date("2026-01-01"),
    exposure_end = as.Date("2026-01-31"),
    activity_start = as.Date("2025-12-01"),
    activity_end = as.Date("2026-03-01"),
    max_window_days = 30L
  )
}

test_that("message pairs exclude blanks and self-pairs", {
  pairs <- build_message_pair_units(minimal_exposure(), minimal_period(), 0)
  expect_equal(nrow(pairs), 3L)
  expect_setequal(
    paste(pairs$message_1, pairs$message_2),
    c("A B", "A C", "B C")
  )
  expect_false(anyNA(pairs$message_1))
  expect_true(all(pairs$message_1 != pairs$message_2))
})

test_that("content item packs use all non-missing durations without threshold filtering", {
  packs <- build_content_pack_units(minimal_exposure(), minimal_period(), max_bins = 2)
  p1 <- packs |> dplyr::filter(interaction_id == "C1")
  expect_equal(p1$total_pack_duration, 190)
  expect_equal(p1$items_in_pack, 3L)
})

test_that("missing segment identifiers do not form groups", {
  paired <- tibble::tibble(
    analysis_id = 1:2,
    product = "ALPHA",
    entity_id = c("H1", "H2"),
    window_days = 30L,
    window_label = "30 days",
    activity = "edetail",
    segment = c("S1", NA),
    before = c(0, 1),
    after = c(1, 0),
    change = c(1, -1),
    any_before = c(FALSE, TRUE),
    any_after = c(TRUE, FALSE)
  )
  result <- analyze_segments(paired, segment)
  expect_equal(nrow(result), 1L)
  expect_equal(result$segment, "S1")
  expect_equal(result$units, 1L)
})

test_that("binned analyses retain within-bin denominators", {
  synthetic <- simulate_marketing_project(n_entities = 18, seed = 8)
  result <- run_marketing_analysis(
    synthetic$exposure,
    synthetic$activity,
    marketing_config(windows = c(`30 days` = 30))
  )
  expect_true("units" %in% names(result$pack_duration))
  expect_true("units" %in% names(result$content_count))
  expect_true("units" %in% names(result$duration_threshold))
  expect_true(all(result$pack_duration$units > 0))
})
