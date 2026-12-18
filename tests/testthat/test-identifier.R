withr::with_options(
  list(savm.verbose = "quiet"),
  {
    # Lake Erie points, two in the water and two on land
    le_in_out <- system.file(
      "example",
      "le_in_out.geojson",
      package = "SAVM"
    ) |>
      sf::st_read(quiet = TRUE)
    le_bound <- system.file("example", "lake_erie.gpkg", package = "SAVM") |>
      sf::st_read(quiet = TRUE)

    write_points_csv <- function(...) {
      coords <- sf::st_coordinates(le_in_out)
      temp_csv <- tempfile(fileext = ".csv")
      utils::write.csv(
        data.frame(
          ...,
          longitude = coords[, 1],
          latitude = coords[, 2],
          depth_m = c(2, 4, 6, 8)
        ),
        temp_csv,
        row.names = FALSE
      )
      temp_csv
    }

    test_that("id_column_choices() lists the non-model columns of a CSV", {
      temp_csv <- write_points_csv(
        station = c("S01", "S02", "S03", "S04"),
        empty = NA,
        notes = "a"
      )

      expect_identical(
        id_column_choices(temp_csv, "csv"),
        c("station", "notes")
      )
      expect_identical(id_column_choices(temp_csv, "spatial_polygon"), character(0))
    })

    test_that("id_column_choices() reads spatial files and shapefile attributes", {
      pts <- le_in_out
      pts$site <- c("A", "B", "C", "D")
      pts$depth_m <- c(2, 4, 6, 8)

      temp_gpkg <- tempfile(fileext = ".gpkg")
      sf::st_write(pts, temp_gpkg, quiet = TRUE)
      expect_identical(id_column_choices(temp_gpkg, "spatial_points"), "site")

      temp_dir <- tempfile()
      dir.create(temp_dir)
      sf::st_write(pts, file.path(temp_dir, "pts.shp"), quiet = TRUE)
      shp_files <- list.files(temp_dir, full.names = TRUE)
      expect_identical(id_column_choices(shp_files, "spatial_points"), "site")
    })

    test_that("process_input_data() keeps the chosen identifier", {
      temp_csv <- write_points_csv(station = c("001", "002", "003", "004"))

      res <- process_input_data(temp_csv, "csv", id_col = "station")

      expect_identical(res$points$station, c("001", "002", "003", "004"))
      expect_identical(res$points$id_point, 1:4)
    })

    test_that("order_id_first() and id_columns() put identifiers first", {
      app_data <- list(id_column = "station")
      df <- data.frame(a = 1, station = "S1", id_point = 1L, b = 2)

      expect_identical(id_columns(app_data), c("id_point", "station"))
      expect_identical(id_columns(list()), "id_point")
      expect_identical(
        names(order_id_first(df, id_columns(app_data))),
        c("id_point", "station", "a", "b")
      )
    })

    test_that("the identifier survives fetch, model, and export, outsiders included", {
      temp_csv <- write_points_csv(station = c("S01", "S02", "S03", "S04"))
      original_data <- process_input_data(
        temp_csv,
        "csv",
        crs_output = 3857,
        id_col = "station"
      )

      fetch_results <- compute_fetch(
        original_data$points,
        le_bound |> sf::st_transform(3857),
        max_dist = 10
      )
      expect_true(any(is.na(fetch_results$mean_fetch$fetch_km)))

      app_data <- list(
        original_data = original_data,
        id_column = "station",
        fetch_results = fetch_results,
        fetch_calculated = TRUE,
        depth_results = NULL,
        depth_extracted = FALSE
      )

      modeling_data <- assemble_modeling_data(app_data)
      expect_identical(modeling_data$station, c("S01", "S02", "S03", "S04"))
      expect_false("station" %in% get_available_predictors(app_data))

      model_results <- suppressWarnings(
        sav_model(modeling_data, depth = "depth_m", fetch = "fetch_km")
      )
      results <- combine_results(
        model_results,
        original_data,
        id_columns(app_data)
      )
      expect_identical(names(results)[1:2], c("id_point", "station"))
      expect_identical(results$station, c("S01", "S02", "S03", "S04"))

      export_data <- build_export_data(results, id_columns(app_data))
      expect_identical(
        names(export_data)[1:4],
        c("id_point", "station", "longitude_epsg4326", "latitude_epsg4326")
      )
      expect_identical(export_data$station, c("S01", "S02", "S03", "S04"))

      # Each row keeps the identifier of its input point
      expect_equal(
        export_data$longitude_epsg4326,
        sf::st_coordinates(le_in_out)[, 1],
        tolerance = 1e-6
      )
    })
  }
)
