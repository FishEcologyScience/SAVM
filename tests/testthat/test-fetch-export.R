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
      sf::st_read(quiet = TRUE) |>
      sf::st_transform(3857)

    coords <- sf::st_coordinates(le_in_out)
    temp_csv <- tempfile(fileext = ".csv")
    utils::write.csv(
      data.frame(
        station = c("S01", "S02", "S03", "S04"),
        longitude = coords[, 1],
        latitude = coords[, 2]
      ),
      temp_csv,
      row.names = FALSE
    )
    original_data <- process_input_data(
      temp_csv,
      "csv",
      crs_output = 3857,
      id_col = "station"
    )
    fetch_results <- compute_fetch(
      original_data$points,
      le_bound,
      max_dist = 10,
      n_bearings = 8
    )

    test_that("build_fetch_exports() builds the mean and bearing tables", {
      res <- build_fetch_exports(
        list(
          original_data = original_data,
          id_column = "station",
          fetch_results = fetch_results
        )
      )

      # Mean fetch: one row per point, outsiders included
      expect_false(inherits(res$mean, "sf"))
      expect_identical(
        names(res$mean),
        c(
          "id_point",
          "station",
          "longitude_epsg4326",
          "latitude_epsg4326",
          "outsider",
          "fetch_km",
          "weighted_fetch_km"
        )
      )
      expect_identical(res$mean$station, c("S01", "S02", "S03", "S04"))
      expect_true(all(is.na(res$mean$fetch_km[res$mean$outsider])))

      # Bearings: one row per bearing for the points in the water, in km,
      # without the columns of the polygon
      expect_identical(
        names(res$bearings),
        c(
          "id_point",
          "station",
          "direction",
          "cardinal_direction",
          "weight",
          "fetch_km",
          "rank"
        )
      )
      expect_identical(res$bearings$station, rep(c("S01", "S02"), each = 8))
      expect_type(res$bearings$fetch_km, "double")
      expect_true(all(res$bearings$fetch_km > 0 & res$bearings$fetch_km <= 10))
    })

    test_that("build_fetch_exports() works without an identifier or transects", {
      no_id <- build_fetch_exports(
        list(original_data = original_data, fetch_results = fetch_results)
      )
      expect_identical(names(no_id$mean)[2], "longitude_epsg4326")
      expect_identical(names(no_id$bearings)[2], "direction")

      all_out <- fetch_results
      all_out$transect_lines <- NULL
      res <- build_fetch_exports(
        list(
          original_data = original_data,
          id_column = "station",
          fetch_results = all_out
        )
      )
      expect_identical(nrow(res$bearings), 0L)
      expect_identical(names(res$bearings)[1:2], c("id_point", "station"))
    })
  }
)
