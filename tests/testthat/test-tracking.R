test_that("track_event() records nothing unless tracking is configured", {
  session <- list(token = "abc123")

  # Default configuration: off, even with a URL
  withr::local_envvar(
    R_CONFIG_ACTIVE = "default",
    SAVM_TRACKING_URL = "http://127.0.0.1:9/exec"
  )
  expect_false(track_event(session, "fetch_run"))

  # Production configuration without a URL: off
  withr::local_envvar(R_CONFIG_ACTIVE = "production", SAVM_TRACKING_URL = "")
  expect_false(track_event(session, "fetch_run"))
})

test_that("track_event() does not fail when the store is unreachable", {
  withr::local_envvar(
    R_CONFIG_ACTIVE = "production",
    SAVM_TRACKING_URL = "http://127.0.0.1:9/exec"
  )
  expect_no_error(
    started <- track_event(list(token = "abc123"), "model_run", n_points = 10)
  )
  expect_true(started)
  # Let the background request fail
  later::run_now(timeoutSecs = 2)
})

test_that("tracking requests hold only the event fields", {
  withr::local_envvar(SAVM_INSTANCE = "beta")
  body <- tracking_body("abc123", "model_run", 10)
  fields <- strsplit(strsplit(body, "&")[[1]], "=")

  expect_identical(
    vapply(fields, `[`, character(1), 1),
    c("session", "event", "instance", "version", "n_points")
  )
  expect_identical(
    vapply(fields, `[`, character(1), 2),
    c(
      "abc123",
      "model_run",
      "beta",
      as.character(utils::packageVersion("SAVM")),
      "10"
    )
  )
  expect_match(tracking_body("abc123", "session_start"), "n_points=$")
})
