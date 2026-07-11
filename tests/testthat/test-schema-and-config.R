test_that("uppercase schemas are normalized and invalid identifiers are removed", {
  exposure <- data.frame(
    PRODUCT = c("alpha", NA),
    ENTITY_ID = c("E1", "E2"),
    EVENT_DATE = as.Date(c("2026-01-10", "2026-01-11")),
    INTERACTION_ID = c("I1", "I2"),
    MESSAGE_NAME = c("A", "B"),
    MESSAGE_DURATION = c(60, 70),
    CONTENT_PACK_NAME = c("P1", "P2")
  )

  prepared <- prepare_exposure_data(exposure)
  expect_named(
    prepared,
    c(
      "product", "entity_id", "event_date", "interaction_id", "message_name",
      "message_duration", "content_pack_name", "sequence",
      "segment", "tier"
    )
  )
  expect_equal(nrow(prepared), 1L)
  expect_equal(prepared$product, "ALPHA")
})

test_that("analysis period requires complete longest-window activity coverage", {
  synthetic <- simulate_marketing_project(
    n_entities = 10,
    exposure_start = as.Date("2026-01-01"),
    exposure_end = as.Date("2026-01-31"),
    activity_padding = 30,
    seed = 2
  )
  config <- marketing_config(windows = c(`30 days` = 30))
  period <- derive_analysis_period(synthetic$exposure, synthetic$activity, config)
  expect_equal(period$exposure_start, as.Date("2026-01-01"))
  expect_equal(period$exposure_end, as.Date("2026-01-31"))
  expect_equal(period$activity_start, as.Date("2025-12-02"))
  expect_equal(period$activity_end, as.Date("2026-03-02"))

  shortened <- synthetic$activity |>
    dplyr::filter(event_date > as.Date("2025-12-02"))
  fixed <- marketing_config(
    windows = c(`30 days` = 30),
    analysis_start = as.Date("2026-01-01"),
    analysis_end = as.Date("2026-01-31")
  )
  expect_error(
    derive_analysis_period(synthetic$exposure, shortened, fixed),
    "complete activity coverage"
  )
})

test_that("configuration rejects invalid windows", {
  expect_error(marketing_config(windows = c(0, 30)), "positive")
  expect_error(marketing_config(windows = c(a = 30, b = 30)), "unique")
  expect_error(marketing_config(duration_threshold = -1), "non-negative")
})
