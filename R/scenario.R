#' Maximum number of saved scenarios, the base included
#' @noRd
max_scenarios <- function() {
  5L
}


#' Build a scenario from the current run
#'
#' @description A scenario is a snapshot of a complete run: the settings of
#' each step, as recorded when the step ran, and the results needed to
#' compare scenarios. Fetch transect lines are left out to save memory.
#'
#' @param app_data Reactive values object, or a list with the same elements
#' @param name Name of the scenario
#' @return A list: `name`, `saved_at`, `data_timestamp`, `model_timestamp`,
#' `fetch_params`, `depth_params`, `model_params`, `fetch_mean` (a data
#' frame of the mean fetch per point, or `NULL` when fetch was not
#' calculated), and `results` (the model results with the input columns, an
#' sf object)
#' @noRd
new_scenario <- function(app_data, name) {
  fetch_mean <- NULL
  if (!is.null(app_data$fetch_results)) {
    fetch_mean <- sf::st_drop_geometry(app_data$fetch_results$mean_fetch)
  }
  list(
    name = name,
    saved_at = Sys.time(),
    data_timestamp = app_data$data_timestamp,
    model_timestamp = app_data$model_timestamp,
    fetch_params = app_data$fetch_params,
    depth_params = app_data$depth_params,
    model_params = app_data$model_params,
    fetch_mean = fetch_mean,
    results = combine_results(
      app_data$model_results,
      app_data$original_data,
      id_columns(app_data)
    )
  )
}


#' Find a saved scenario with the same settings as a new one
#'
#' @description Two scenarios have the same settings when their fetch, depth,
#' and model settings are identical, the times of each run aside.
#'
#' @param scenario A scenario, from `new_scenario()`
#' @param scenarios The saved scenarios, a list
#' @return The name of the first saved scenario with the same settings, or
#' `NULL`
#' @noRd
same_settings_as <- function(scenario, scenarios) {
  settings <- function(x) {
    drop_times <- function(params) {
      params[!grepl("timestamp$|^n_points", names(params))]
    }
    list(
      drop_times(x$fetch_params),
      drop_times(x$depth_params),
      drop_times(x$model_params)
    )
  }
  for (saved in scenarios) {
    if (identical(settings(scenario), settings(saved))) {
      return(saved$name)
    }
  }
  NULL
}


#' Summarise a scenario
#'
#' @description Counts the points in water and on land (outsiders of the
#' fetch calculation; unknown when fetch was not calculated), the points
#' predicted to hold SAV after the post-hoc treatment, and the mean
#' predicted cover after the post-hoc treatment.
#'
#' @param scenario A scenario, from `new_scenario()`
#' @return A one-row data frame
#' @noRd
scenario_summary <- function(scenario) {
  results <- sf::st_drop_geometry(scenario$results)
  outsider <- if (is.null(scenario$fetch_mean)) {
    rep(NA, nrow(results))
  } else {
    scenario$fetch_mean$outsider[
      match(results$id_point, scenario$fetch_mean$id_point)
    ]
  }
  presence <- results$sav_pa_post_hoc
  cover <- results$sav_cover_post_hoc

  polygon_name <- scenario$fetch_params$polygon_name
  if (is.null(polygon_name)) {
    polygon_name <- "not calculated"
  }

  data.frame(
    scenario = scenario$name,
    water_polygon = polygon_name,
    n_points = nrow(results),
    n_water = if (all(is.na(outsider))) NA_integer_ else sum(!outsider),
    n_land = if (all(is.na(outsider))) NA_integer_ else sum(outsider),
    n_sav = sum(presence == 1, na.rm = TRUE),
    mean_cover = if (all(is.na(cover))) NA_real_ else mean(cover, na.rm = TRUE)
  )
}


#' The points of a scenario, for comparison
#'
#' @param scenario A scenario, from `new_scenario()`
#' @param id_cols Identifier column names, as returned by `id_columns()`
#' @return An sf object, one row per point: the identifier columns,
#' `in_water` (`NA` when fetch was not calculated), `fetch_km`, `depth_m`,
#' `presence`, and `cover`, the last two after the post-hoc treatment
#' @noRd
scenario_points <- function(scenario, id_cols = "id_point") {
  results <- scenario$results
  outsider <- if (is.null(scenario$fetch_mean)) {
    NA
  } else {
    scenario$fetch_mean$outsider[
      match(results$id_point, scenario$fetch_mean$id_point)
    ]
  }
  value <- function(col) {
    if (col %in% names(results)) results[[col]] else NA_real_
  }
  out <- results[intersect(id_cols, names(results))]
  out$in_water <- !outsider
  out$fetch_km <- value("sav_fetch_km")
  out$depth_m <- value("sav_depth_m")
  out$presence <- value("sav_pa_post_hoc")
  out$cover <- value("sav_cover_post_hoc")
  out
}


#' Compare a scenario with the base, point by point
#'
#' @description Matches the points of the two scenarios by `id_point` and
#' labels the change of each point, in this order of precedence: moved to
#' land, moved to water, SAV gained, SAV lost, cover up or down by at least
#' one percentage point, no change.
#'
#' @param base,scenario Scenarios, from `new_scenario()`
#' @param id_cols Identifier column names, as returned by `id_columns()`
#' @return A data frame, one row per point: the identifier columns, the
#' fetch, presence, and cover of the base and of the scenario, and `change`
#' @noRd
compare_to_base <- function(base, scenario, id_cols = "id_point") {
  b <- sf::st_drop_geometry(scenario_points(base, id_cols))
  s <- sf::st_drop_geometry(scenario_points(scenario, id_cols))
  s <- s[match(b$id_point, s$id_point), ]

  change <- rep("No change", nrow(b))
  cover_diff <- s$cover - b$cover
  change[!is.na(cover_diff) & cover_diff <= -1] <- "Cover down"
  change[!is.na(cover_diff) & cover_diff >= 1] <- "Cover up"
  change[b$presence %in% 1 & s$presence %in% 0] <- "SAV lost"
  change[b$presence %in% 0 & s$presence %in% 1] <- "SAV gained"
  change[b$in_water %in% FALSE & s$in_water %in% TRUE] <- "Moved to water"
  change[b$in_water %in% TRUE & s$in_water %in% FALSE] <- "Moved to land"

  data.frame(
    b[intersect(id_cols, names(b))],
    fetch_km_base = b$fetch_km,
    fetch_km_scenario = s$fetch_km,
    presence_base = b$presence,
    presence_scenario = s$presence,
    cover_base = b$cover,
    cover_scenario = s$cover,
    change = change,
    check.names = FALSE
  )
}


#' All scenarios in one table, for export
#'
#' @param scenarios The saved scenarios, a named list
#' @param id_cols Identifier column names, as returned by `id_columns()`
#' @return A data frame: column `scenario`, then the columns of
#' `build_export_data()` for each scenario, one row per scenario and point
#' @noRd
scenarios_export_data <- function(scenarios, id_cols = "id_point") {
  tables <- lapply(scenarios, function(scenario) {
    data <- build_export_data(scenario$results, id_cols)
    data.frame(scenario = scenario$name, data, check.names = FALSE)
  })
  out <- dplyr::bind_rows(tables)
  rownames(out) <- NULL
  out
}
