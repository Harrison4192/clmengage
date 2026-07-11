test_that("complete synthetic workflow returns documented result tables", {
  synthetic <- simulate_marketing_project(n_entities = 20, seed = 9)
  result <- run_marketing_analysis(
    synthetic$exposure,
    synthetic$activity,
    marketing_config(windows = c(`14 days` = 14, `30 days` = 30))
  )
  expected <- c(
    "metadata", "denominators", "monthly_overview", "overall",
    "message", "pack_duration", "pack_duration_correlation",
    "message_pair", "content_count", "content_count_correlation",
    "duration_threshold", "segment", "tier"
  )
  expect_s3_class(result, "marketing_analysis")
  expect_named(result, expected)
  expect_setequal(result$denominators$product, c("ALPHA", "BETA", "GAMMA"))
})

test_that("result writer creates one CSV per table", {
  synthetic <- simulate_marketing_project(n_entities = 10, seed = 10)
  result <- run_marketing_analysis(
    synthetic$exposure,
    synthetic$activity,
    marketing_config(windows = c(`14 days` = 14))
  )
  output <- withr::local_tempdir()
  write_marketing_results(result, output)
  files <- list.files(output, pattern = "\\.csv$")
  expect_equal(length(files), 13L)
  expect_true("overall.csv" %in% files)
})
