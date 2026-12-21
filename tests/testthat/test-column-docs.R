withr::with_options(
  list(savm.verbose = "quiet"),
  {
    # Lake Erie points, two in the water and two on land, with every
    # optional model input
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
        latitude = coords[, 2],
        depth_m = c(2, 4, 6, 8),
        secchi = 3,
        substrate = c(0, 1, 0, 0),
        limitation = c(1, 0, 0, 0)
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
    app_data <- list(
      original_data = original_data,
      id_column = "station",
      fetch_results = fetch_results,
      fetch_calculated = TRUE,
      depth_results = NULL,
      depth_extracted = FALSE
    )
    model_results <- suppressWarnings(
      sav_model(
        assemble_modeling_data(app_data),
        depth = "depth_m",
        fetch = "fetch_km",
        substrate = "substrate",
        secchi = "secchi",
        limitation = "limitation"
      )
    )
    results <- combine_results(
      model_results,
      original_data,
      id_columns(app_data)
    )
    fetch_exports <- build_fetch_exports(app_data)

    # Columns of the uploaded file are kept unchanged and not described
    user_cols <- c(names(sf::st_drop_geometry(original_data$points)), "geometry")

    test_that("every column created by the app has a description", {
      created <- setdiff(
        c(
          names(results),
          names(build_export_data(results, id_columns(app_data))),
          names(fetch_exports$mean),
          names(fetch_exports$bearings)
        ),
        setdiff(user_cols, "id_point")
      )
      descriptions <- column_descriptions(created)

      expect_setequal(descriptions$column, created)
      expect_true(all(nzchar(descriptions$description)))
      expect_false("shapefile_name" %in% names(descriptions))
    })

    test_that("the shapefile export uses fixed short names and describes them", {
      zip_file <- tempfile(fileext = ".zip")
      write_results_shapefile(results, zip_file)
      out_dir <- tempfile()
      utils::unzip(zip_file, exdir = out_dir)

      shp <- sf::st_read(
        file.path(out_dir, "sav_results_spatial.shp"),
        quiet = TRUE
      )
      descriptions <- utils::read.csv(
        file.path(out_dir, "column_descriptions.csv")
      )
      created <- setdiff(names(results), user_cols)

      expect_setequal(descriptions$column, c("id_point", created))
      expect_true(all(descriptions$shapefile_name %in% names(shp)))
      expect_true(all(nchar(descriptions$shapefile_name) <= 10))
      expect_false(anyDuplicated(descriptions$shapefile_name) > 0)
    })
  }
)
