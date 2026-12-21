test_that("results_status() tells when the model results are out of date", {
  t0 <- as.POSIXct("2027-01-05 10:00:00", tz = "UTC")
  app_data <- list(
    original_data = list(points = "points"),
    data_timestamp = t0,
    fetch_timestamp = t0 + 60,
    depth_timestamp = NULL,
    model_results = "results",
    model_params = list(
      data_timestamp = t0,
      fetch_timestamp = t0 + 60,
      depth_timestamp = NULL
    )
  )
  expect_true(results_status(app_data)$current)

  # Fetch run again after the model
  rerun <- app_data
  rerun$fetch_timestamp <- t0 + 120
  expect_false(results_status(rerun)$current)
  expect_match(results_status(rerun)$message, "fetch results were run again")

  # Depth run after the model
  depth <- app_data
  depth$depth_timestamp <- t0 + 120
  expect_match(results_status(depth)$message, "depth results were run again")

  # Fetch cleared after the model
  cleared <- app_data
  cleared$fetch_timestamp <- NULL
  expect_match(results_status(cleared)$message, "fetch results were cleared")

  # No model, no data
  expect_match(
    results_status(app_data[setdiff(names(app_data), "model_results")])$message,
    "Apply the model first"
  )
  expect_match(results_status(list())$message, "Load data first")
})
