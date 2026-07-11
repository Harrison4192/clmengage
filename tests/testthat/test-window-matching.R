test_that("window matching requires the same product and entity and excludes day zero", {
  exposures <- tibble::tibble(
    analysis_id = 1L,
    product = "ALPHA",
    entity_id = "H1",
    anchor_date = as.Date("2026-01-10")
  )
  activity <- tibble::tribble(
    ~PRODUCT, ~ENTITY_ID, ~EVENT_DATE, ~ACTIVITY,
    "ALPHA", "H1", as.Date("2026-01-09"), "edetail",
    "ALPHA", "H1", as.Date("2026-01-10"), "edetail",
    "ALPHA", "H1", as.Date("2026-01-11"), "edetail",
    "BETA",  "H1", as.Date("2026-01-09"), "edetail",
    "ALPHA", "H2", as.Date("2026-01-11"), "edetail"
  )

  paired <- match_activity_windows(exposures, activity, c(`1 day` = 1))
  expect_equal(paired$before, 1)
  expect_equal(paired$after, 1)
  expect_equal(paired$change, 0)
})

test_that("multiple events are counted and absent activity is zero filled", {
  exposures <- tibble::tibble(
    analysis_id = 1:2,
    product = c("ALPHA", "ALPHA"),
    entity_id = c("H1", "H2"),
    anchor_date = as.Date(c("2026-01-10", "2026-01-10"))
  )
  activity <- tibble::tribble(
    ~product, ~entity_id, ~event_date, ~activity,
    "ALPHA", "H1", as.Date("2026-01-09"), "edetail",
    "ALPHA", "H1", as.Date("2026-01-09"), "edetail",
    "ALPHA", "H1", as.Date("2026-01-11"), "webinar"
  )

  paired <- match_activity_windows(exposures, activity, c(`1 day` = 1))
  h1_edetail <- paired |>
    dplyr::filter(entity_id == "H1", activity == "edetail")
  h2_webinar <- paired |>
    dplyr::filter(entity_id == "H2", activity == "webinar")
  expect_equal(h1_edetail$before, 2)
  expect_equal(h1_edetail$after, 0)
  expect_equal(h2_webinar$before, 0)
  expect_equal(h2_webinar$after, 0)
})
