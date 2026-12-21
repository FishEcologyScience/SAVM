#' Assemble data for modeling
#'
#' Combines original point data with available fetch and depth results
#' to create a complete dataset for model application
#'
#' @param app_data Reactive values object containing all data
#' @return sf object with assembled data
#' @noRd
assemble_modeling_data <- function(app_data) {
  # Start with original data
  if (is.null(app_data$original_data)) {
    stop("No original data available", call. = FALSE)
  }

  base_data <- app_data$original_data$points

  # Add fetch results if available
  if (!is.null(app_data$fetch_results) && app_data$fetch_calculated) {
    base_data <- merge_fetch_data(base_data, app_data$fetch_results)
  }

  # Add depth results if available
  if (!is.null(app_data$depth_results) && app_data$depth_extracted) {
    base_data <- merge_depth_data(base_data, app_data$depth_results)
  }

  return(base_data)
}

#' Merge fetch calculation results
#'
#' Safely merges fetch calculation results with point data
#'
#' @param points_data sf object with original point data
#' @param fetch_results List containing fetch calculation results
#' @return sf object with fetch data merged
#' @noRd
merge_fetch_data <- function(points_data, fetch_results) {
  if (is.null(fetch_results$mean_fetch)) {
    warning("Fetch results missing mean_fetch data", call. = FALSE)
    return(points_data)
  }

  # Extract fetch columns we want to merge
  fetch_data <- fetch_results$mean_fetch |>
    sf::st_drop_geometry() |>
    dplyr::select(dplyr::any_of(c("id_point", "fetch_km", "weighted_fetch_km")))

  # Create id_point if it doesn't exist in original data
  if (!"id_point" %in% names(points_data)) {
    points_data$id_point <- seq_len(nrow(points_data))
  }

  # Check input data for presence of fetch
  if ("fetch_km" %in% colnames(points_data)) {
    points_data <- points_data |>
      dplyr::rename(fetch_km_ori = fetch_km)
  }

  # Merge fetch data
  result <- points_data |>
    dplyr::left_join(fetch_data, by = "id_point")

  return(result)
}

#' Merge depth extraction results
#'
#' Safely merges depth extraction results with point data
#'
#' @param points_data sf object with point data
#' @param depth_results List containing depth extraction results
#' @return sf object with depth data merged
#' @noRd
merge_depth_data <- function(points_data, depth_results) {
  if (is.null(depth_results$points_with_depth)) {
    warning("Depth results missing points_with_depth data", call. = FALSE)
    return(points_data)
  }

  # Extract depth column
  depth_data <- depth_results$points_with_depth |>
    sf::st_drop_geometry() |>
    dplyr::select(dplyr::any_of(c("id_point", "depth_m")))

  # Create id_point if it doesn't exist
  if (!"id_point" %in% names(points_data)) {
    points_data$id_point <- seq_len(nrow(points_data))
  }

  # Check input data for presence of depth
  if ("depth_m" %in% colnames(points_data)) {
    points_data <- points_data |>
      dplyr::rename(depth_m_ori = depth_m)
  }

  # Merge depth data
  result <- points_data |>
    dplyr::left_join(depth_data, by = "id_point")

  return(result)
}

#' Get available predictors
#'
#' Determines which predictors are available in the assembled data
#'
#' @param app_data Reactive values object
#' @return Character vector of available predictors
#' @noRd
get_available_predictors <- function(app_data) {
  predictors <- c()

  # Check original data for existing columns
  if (!is.null(app_data$original_data)) {
    # The identifier column is never a predictor, whatever its name
    original_cols <- setdiff(
      names(app_data$original_data$points),
      app_data$id_column
    )
    if (any(grepl("^depth", original_cols, ignore.case = TRUE))) {
      predictors <- c(predictors, "depth")
    }
    if (any(grepl("^fetch", original_cols, ignore.case = TRUE))) {
      predictors <- c(predictors, "fetch")
    }
  }

  # Check calculated results
  if (app_data$fetch_calculated && !is.null(app_data$fetch_results)) {
    predictors <- c(predictors, "fetch")
  }

  if (app_data$depth_extracted && !is.null(app_data$depth_results)) {
    predictors <- c(predictors, "depth")
  }

  return(unique(predictors))
}

#' Get data summary
#'
#' Creates a summary of available data and calculations
#'
#' @param app_data Reactive values object
#' @return List with data summary information
#' @noRd
get_data_summary <- function(app_data) {
  summary_info <- list(
    original_loaded = !is.null(app_data$original_data),
    n_points = if (!is.null(app_data$original_data)) {
      nrow(app_data$original_data$points)
    } else {
      0
    },
    fetch_calculated = app_data$fetch_calculated,
    depth_extracted = app_data$depth_extracted,
    model_applied = app_data$model_applied,
    available_predictors = get_available_predictors(app_data),
    fetch_timestamp = app_data$fetch_timestamp,
    depth_timestamp = app_data$depth_timestamp,
    model_timestamp = app_data$model_timestamp
  )

  return(summary_info)
}

#' Validate data compatibility
#'
#' Checks if calculation results are compatible with original data
#'
#' @param app_data Reactive values object
#' @return List with validation results
#' @noRd
validate_data_compatibility <- function(app_data) {
  issues <- c()

  if (is.null(app_data$original_data)) {
    issues <- c(issues, "No original data loaded")
    return(list(valid = FALSE, issues = issues))
  }

  n_original <- nrow(app_data$original_data$points)

  # Check fetch results compatibility
  if (!is.null(app_data$fetch_results)) {
    n_fetch <- nrow(app_data$fetch_results$mean_fetch)
    if (n_fetch != n_original) {
      issues <- c(
        issues,
        sprintf(
          "Fetch results have %d points, original has %d",
          n_fetch,
          n_original
        )
      )
    }
  }

  # Check depth results compatibility
  if (!is.null(app_data$depth_results)) {
    n_depth <- nrow(app_data$depth_results$points_with_depth)
    if (n_depth != n_original) {
      issues <- c(
        issues,
        sprintf(
          "Depth results have %d points, original has %d",
          n_depth,
          n_original
        )
      )
    }
  }

  return(list(
    valid = length(issues) == 0,
    issues = issues
  ))
}

#' Clear calculation results
#'
#' Safely clears specific calculation results while preserving others
#'
#' @param app_data Reactive values object
#' @param clear_what Character vector of what to clear ("fetch", "depth", "model")
#' @noRd
clear_calculation_results <- function(
  app_data,
  clear_what = c("fetch", "depth", "model")
) {
  if ("fetch" %in% clear_what) {
    app_data$fetch_results <- NULL
    app_data$fetch_params <- NULL
    app_data$fetch_timestamp <- NULL
    app_data$fetch_calculated <- FALSE
  }

  if ("depth" %in% clear_what) {
    app_data$depth_results <- NULL
    app_data$depth_params <- NULL
    app_data$depth_timestamp <- NULL
    app_data$depth_extracted <- FALSE
  }

  if ("model" %in% clear_what) {
    app_data$model_results <- NULL
    app_data$model_params <- NULL
    app_data$model_timestamp <- NULL
    app_data$model_applied <- FALSE
  }
}


#' Identifier columns
#'
#' @description The columns that identify each point: the internal
#' `id_point`, then the identifier column chosen by the user, if any.
#'
#' @param app_data Reactive values object
#' @return Character vector of column names
#' @noRd
id_columns <- function(app_data) {
  c("id_point", app_data$id_column)
}


#' Put the identifier columns first
#'
#' @param data A data frame or sf object
#' @param id_cols Identifier column names, as returned by `id_columns()`
#' @return `data` with the identifier columns that it holds first
#' @noRd
order_id_first <- function(data, id_cols) {
  cols <- names(data)
  first <- intersect(id_cols, cols)
  data[, c(first, setdiff(cols, first)), drop = FALSE]
}


#' Add the identifier chosen by the user to a results table
#'
#' @description Joins the identifier column of the input points to `data` by
#' `id_point`, then puts the identifier columns first.
#'
#' @param data A data frame or sf object with column `id_point`
#' @param app_data Reactive values object
#' @return `data` with the identifier columns first
#' @noRd
add_id_columns <- function(data, app_data) {
  id_cols <- id_columns(app_data)
  points <- app_data$original_data$points
  user_cols <- intersect(setdiff(id_cols, "id_point"), names(points))
  if (length(user_cols) > 0) {
    ids <- sf::st_drop_geometry(points)[c("id_point", user_cols)]
    data <- dplyr::left_join(data, ids, by = "id_point")
  }
  order_id_first(data, id_cols)
}


#' Build the fetch tables for CSV export
#'
#' @description Builds the two fetch exports of the fetch calculation page
#' from the results of `compute_fetch()`:
#' * `mean`: one row per point, outsiders included, with the identifier
#'   columns, the coordinates in EPSG:4326, `outsider`, `fetch_km`, and
#'   `weighted_fetch_km`;
#' * `bearings`: one row per point and bearing, for the points that are not
#'   outsiders, with the identifier columns, `direction`, `cardinal_direction`,
#'   `weight`, `fetch_km` (the transect length in km), and `rank`.
#'
#' @param app_data Reactive values object
#' @return A list of two data frames, `mean` and `bearings`
#' @noRd
build_fetch_exports <- function(app_data) {
  fetch_results <- app_data$fetch_results
  if (is.null(fetch_results)) {
    stop("No fetch results available", call. = FALSE)
  }

  mean_fetch <- add_id_columns(fetch_results$mean_fetch, app_data) |>
    build_export_data(id_columns(app_data))

  bearings <- data.frame(
    id_point = integer(0),
    direction = numeric(0),
    cardinal_direction = character(0),
    weight = numeric(0),
    fetch_km = numeric(0),
    rank = integer(0)
  )
  if (!is.null(fetch_results$transect_lines)) {
    bearings <- fetch_results$transect_lines |>
      sf::st_drop_geometry() |>
      dplyr::ungroup() |>
      dplyr::transmute(
        id_point,
        direction,
        cardinal_direction,
        weight,
        fetch_km = as.numeric(units::set_units(transect_length, "km")),
        rank
      ) |>
      as.data.frame()
  }

  list(
    mean = mean_fetch,
    bearings = add_id_columns(bearings, app_data)
  )
}


#' Build the results table for CSV export
#'
#' @description Drops the geometry of an sf object and adds its coordinates
#' in EPSG:4326, then puts the identifier and coordinate columns first.
#'
#' @param data A data frame or sf object of results
#' @param id_cols Identifier column names, as returned by `id_columns()`
#' @return A data frame
#' @noRd
build_export_data <- function(data, id_cols = "id_point") {
  export_data <- data
  if (inherits(data, "sf")) {
    export_data <- sf::st_drop_geometry(data)

    # Always add EPSG:4326 coordinates for export
    pts_4326 <- if (
      is.na(sf::st_crs(data)$epsg) || sf::st_crs(data)$epsg != 4326
    ) {
      sf::st_transform(data, 4326)
    } else {
      data
    }

    coords <- sf::st_coordinates(pts_4326) |> as.data.frame()
    coord_cols <- coords |>
      dplyr::select(c(X, Y)) |>
      dplyr::rename(longitude_epsg4326 = X, latitude_epsg4326 = Y)

    # Avoid duplicating columns if already present
    coord_cols <- coord_cols[,
      setdiff(names(coord_cols), names(export_data)),
      drop = FALSE
    ]

    export_data <- dplyr::bind_cols(export_data, coord_cols)
  }

  priority_cols <- c(
    id_cols,
    "longitude_epsg4326",
    "latitude_epsg4326",
    "longitude",
    "latitude"
  )
  order_id_first(export_data, priority_cols)
}


#' Combine model results with the input columns
#'
#' @description Prefixes the model result columns with `sav_`, binds the
#' columns of the input points to them, row by row, and puts the identifier
#' columns first. When the input points cannot be read or do not match the
#' results row for row, only the prefixed results are returned.
#'
#' @param model_results Model results, a data frame or sf object
#' @param input_data Input data: an sf object, a data frame, or a list with
#' element `points`
#' @param id_cols Identifier column names, as returned by `id_columns()`
#' @return The prefixed results, with the input columns when they match
#' @noRd
combine_results <- function(model_results, input_data, id_cols = "id_point") {
  model_prefixed <- if (inherits(model_results, "sf")) {
    sf_col <- attr(model_results, "sf_column")
    if (is.null(sf_col)) {
      sf_col <- "geometry"
    }
    dplyr::rename_with(
      model_results,
      ~ paste0("sav_", .x),
      -dplyr::all_of(sf_col)
    )
  } else {
    dplyr::rename_with(model_results, ~ paste0("sav_", .x))
  }

  if (is.null(input_data)) {
    return(model_prefixed)
  }

  input_df <- tryCatch(
    {
      if (inherits(input_data, "sf")) {
        sf::st_drop_geometry(input_data)
      } else if (is.list(input_data) && "points" %in% names(input_data)) {
        pts_input <- input_data$points
        if (inherits(pts_input, "sf")) {
          sf::st_drop_geometry(pts_input)
        } else {
          as.data.frame(pts_input)
        }
      } else {
        as.data.frame(input_data)
      }
    },
    error = function(e) NULL
  )

  if (is.null(input_df) || nrow(input_df) != nrow(model_prefixed)) {
    return(model_prefixed)
  }

  order_id_first(cbind(model_prefixed, input_df), id_cols)
}


#' Describe the columns created by the app
#'
#' @description Returns the rows of the column dictionary,
#' `inst/extdata/column_dictionary.csv`, for the columns given, in their
#' order. Columns of the uploaded file are not in the dictionary and are
#' left out.
#'
#' @param columns Column names
#' @param shapefile Whether to keep the column `shapefile_name`, the short
#' name of each column in the shapefile export
#' @return A data frame with columns `column`, `unit`, and `description`,
#' and `shapefile_name` if `shapefile` is `TRUE`
#' @noRd
column_descriptions <- function(columns, shapefile = FALSE) {
  dictionary <- utils::read.csv(
    app_sys("extdata", "column_dictionary.csv"),
    colClasses = "character",
    na.strings = character(0)
  )
  out <- dictionary[match(intersect(columns, dictionary$column), dictionary$column), ]
  rownames(out) <- NULL
  if (!shapefile) {
    out$shapefile_name <- NULL
  }
  out
}


#' Write tables and their column descriptions to a ZIP archive
#'
#' @param tables Named list of data frames; names are the CSV file names
#' @param file Path of the ZIP archive
#' @noRd
write_export_zip <- function(tables, file) {
  tmp_dir <- tempfile("export_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  for (name in names(tables)) {
    utils::write.csv(tables[[name]], file.path(tmp_dir, name), row.names = FALSE)
  }
  columns <- unique(unlist(lapply(tables, names)))
  utils::write.csv(
    column_descriptions(columns),
    file.path(tmp_dir, "column_descriptions.csv"),
    row.names = FALSE
  )
  utils::zip(zipfile = file, files = list.files(tmp_dir, full.names = TRUE), flags = "-jq")
}


#' Write results to a GeoPackage, with a layer of column descriptions
#'
#' @param data An sf object of results
#' @param file Path of the GeoPackage
#' @noRd
write_results_gpkg <- function(data, file) {
  if (!inherits(data, "sf")) {
    stop("Data is not a spatial object", call. = FALSE)
  }
  sf::st_write(
    data,
    file,
    layer = "sav_results",
    delete_dsn = file.exists(file),
    quiet = TRUE
  )
  sf::st_write(
    column_descriptions(names(data)),
    file,
    layer = "column_descriptions",
    append = TRUE,
    quiet = TRUE
  )
}


#' Write results to a zipped shapefile, with their column descriptions
#'
#' @description The columns created by the app take the short names of the
#' column dictionary, so that they are the same on every run; the columns of
#' the uploaded file are shortened by the ESRI Shapefile driver.
#'
#' @param data An sf object of results
#' @param file Path of the ZIP archive
#' @noRd
write_results_shapefile <- function(data, file) {
  if (!inherits(data, "sf")) {
    stop("Data is not a spatial object", call. = FALSE)
  }
  descriptions <- column_descriptions(names(data), shapefile = TRUE)
  descriptions <- descriptions[nzchar(descriptions$shapefile_name), ]
  names(data)[match(descriptions$column, names(data))] <-
    descriptions$shapefile_name

  tmp_dir <- tempfile("shp_export_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  sf::st_write(
    data,
    file.path(tmp_dir, "sav_results_spatial.shp"),
    driver = "ESRI Shapefile",
    quiet = TRUE
  )
  utils::write.csv(
    descriptions,
    file.path(tmp_dir, "column_descriptions.csv"),
    row.names = FALSE
  )
  utils::zip(zipfile = file, files = list.files(tmp_dir, full.names = TRUE), flags = "-jq")
}


#' Table header with the column descriptions as tooltips
#'
#' @description Builds the `container` of a DT table whose header cells show
#' the description and unit of each column the app creates on hover. Columns
#' of the uploaded file get a plain header.
#'
#' @param columns Column names of the table
#' @param rownames Whether the table shows row names
#' Pass `described_header_callback()` as the `callback` of the table to show
#' the descriptions as Bootstrap tooltips, which appear at once and in every
#' browser.
#'
#' @return An HTML table tag for `DT::datatable(container = )`
#' @noRd
described_header <- function(columns, rownames = TRUE) {
  descriptions <- column_descriptions(columns)
  tooltips <- ifelse(
    nzchar(descriptions$unit),
    paste0(descriptions$description, " Unit: ", descriptions$unit, "."),
    descriptions$description
  )
  names(tooltips) <- descriptions$column

  cells <- lapply(columns, function(col) {
    if (col %in% names(tooltips)) {
      tags$th(col, title = tooltips[[col]], class = "sav-described-column")
    } else {
      tags$th(col)
    }
  })
  if (rownames) {
    cells <- c(list(tags$th("")), cells)
  }
  tags$table(tags$thead(tags$tr(cells)))
}


#' DT callback that turns the header descriptions into Bootstrap tooltips
#' @noRd
described_header_callback <- function() {
  DT::JS(
    "$(table.table().header())",
    "  .find('th.sav-described-column')",
    "  .tooltip({container: 'body', placement: 'top'});",
    "return table;"
  )
}


#' Whether the model results match the current data, fetch, and depth
#'
#' @description The model records the data, fetch, and depth runs it used.
#' Its results are out of date when data was loaded, or fetch or depth was
#' run or cleared, after it.
#'
#' @param app_data Reactive values object
#' @return A list: `current`, `TRUE` when model results exist and are up to
#' date, and `message`, a sentence for the user
#' @noRd
results_status <- function(app_data) {
  status <- function(current, message) {
    list(current = current, message = message)
  }
  if (is.null(app_data$original_data)) {
    return(status(FALSE, "Load data first."))
  }
  used <- app_data$model_params
  if (is.null(app_data$model_results) || is.null(used)) {
    return(status(FALSE, "Apply the model first."))
  }
  if (!identical(used$data_timestamp, app_data$data_timestamp)) {
    return(status(FALSE, "New data was loaded: run every step again."))
  }
  for (step in c("fetch", "depth")) {
    stamp <- paste0(step, "_timestamp")
    if (!identical(used[[stamp]], app_data[[stamp]])) {
      change <- if (is.null(app_data[[stamp]])) "cleared" else "run again"
      return(status(
        FALSE,
        sprintf(
          "The %s results were %s after the model was applied: apply the model again.",
          step,
          change
        )
      ))
    }
  }
  status(TRUE, "The model results are up to date.")
}


#' Name of a model method, as the model page shows it
#'
#' @param method Method code of `sav_model()`: `"rf"`, `"gam"`, or `"lmm"`
#' @return The name, or `method` itself when it is not a known code
#' @noRd
model_method_label <- function(method) {
  labels <- c(
    rf = "Random Forest",
    lmm = "LMM",
    gam = "GAM"
  )
  if (length(method) == 1 && method %in% names(labels)) {
    labels[[method]]
  } else {
    as.character(method)
  }
}
