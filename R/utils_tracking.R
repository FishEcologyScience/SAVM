#' Record an anonymous usage event
#'
#' @description Sends one usage event to the tracking store, a Google Sheet
#' written by the Apps Script web app of `inst/tracking/`. The event holds
#' the event name, a random session identifier, the instance, the SAVM
#' version, and optionally a number of points; never a user name, an IP
#' address, or uploaded data. The store adds the timestamp.
#'
#' Tracking is on only when the golem configuration sets `usage_tracking`
#' (the `production` configuration does) and the environment variable
#' `SAVM_TRACKING_URL` holds the URL of the web app. Otherwise, the function
#' does nothing.
#'
#' The request is sent in the background: the function returns at once, and
#' a failure of the request is ignored, so tracking never slows down or stops
#' the app.
#'
#' @param session The Shiny session, or a module session.
#' @param event Event name, such as `"fetch_run"`.
#' @param n_points Number of points of a run, if any.
#' @return `TRUE` if a request was started, `FALSE` otherwise, invisibly.
#' @noRd
track_event <- function(session, event, n_points = NA_integer_) {
  url <- tracking_url()
  if (!nzchar(url)) {
    return(invisible(FALSE))
  }

  started <- tryCatch(
    {
      handle <- curl::new_handle(
        post = TRUE,
        postfields = tracking_body(session$token, event, n_points),
        timeout = 10
      )
      pool <- curl::new_pool()
      curl::curl_fetch_multi(
        url,
        done = function(res) NULL,
        fail = function(msg) NULL,
        pool = pool,
        handle = handle
      )
      run_tracking_pool(pool)
      TRUE
    },
    error = function(e) FALSE
  )
  invisible(started)
}


#' URL of the tracking store, or an empty string when tracking is off
#' @noRd
tracking_url <- function() {
  if (!isTRUE(get_golem_config("usage_tracking"))) {
    return("")
  }
  Sys.getenv("SAVM_TRACKING_URL")
}


#' Body of a tracking request, form encoded
#' @noRd
tracking_body <- function(session_id, event, n_points = NA_integer_) {
  fields <- c(
    session = session_id,
    event = event,
    instance = Sys.getenv("SAVM_INSTANCE"),
    version = as.character(utils::packageVersion("SAVM")),
    n_points = if (is.na(n_points)) "" else as.character(n_points)
  )
  paste0(
    names(fields),
    "=",
    vapply(fields, curl::curl_escape, character(1)),
    collapse = "&"
  )
}


#' Run a curl pool without blocking, until its requests are done
#' @noRd
run_tracking_pool <- function(pool) {
  pending <- tryCatch(
    curl::multi_run(timeout = 0, pool = pool)$pending,
    error = function(e) 0
  )
  if (pending > 0) {
    later::later(function() run_tracking_pool(pool), delay = 0.2)
  }
  invisible(NULL)
}
