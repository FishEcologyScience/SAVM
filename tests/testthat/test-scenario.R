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
        longitude = coords[, 1],
        latitude = coords[, 2],
        depth_m = c(2, 4, 6, 8)
      ),
      temp_csv,
      row.names = FALSE
    )
    original_data <- process_input_data(temp_csv, "csv", crs_output = 3857)
    t0 <- as.POSIXct("2027-01-05 10:00:00", tz = "UTC")

    # A complete run on a water polygon, as the app records it
    run <- function(polygon, polygon_name) {
      fetch_results <- compute_fetch(
        original_data$points,
        polygon,
        max_dist = 10,
        n_bearings = 8
      )
      app_data <- list(
        original_data = original_data,
        data_timestamp = t0,
        fetch_results = fetch_results,
        fetch_calculated = TRUE,
        fetch_timestamp = t0 + 60,
        fetch_params = list(
          polygon = polygon,
          polygon_name = polygon_name,
          max_dist = 10,
          n_bearings = 8,
          used_wind_weights = FALSE,
          wind_weights = NULL
        ),
        depth_results = NULL,
        depth_extracted = FALSE,
        model_timestamp = t0 + 120
      )
      app_data$model_results <- suppressWarnings(
        sav_model(
          assemble_modeling_data(app_data),
          depth = "depth_m",
          fetch = "fetch_km"
        )
      )
      app_data$model_params <- list(
        method_pa = "rf",
        method_cover = "rf",
        pa_threshold = 0.5,
        data_timestamp = t0,
        fetch_timestamp = t0 + 60,
        depth_timestamp = NULL,
        n_points_modeled = 4L
      )
      app_data
    }

    # The scenario: the first water point is now on land
    point_1 <- sf::st_buffer(original_data$points[1, ], 2000)
    le_modified <- suppressWarnings(sf::st_difference(le_bound, point_1))

    base <- new_scenario(run(le_bound, "lake_erie.gpkg"), "Base")
    modified <- new_scenario(run(le_modified, "modified.gpkg"), "Infill")

    test_that("new_scenario() keeps the settings and results, not the transects", {
      expect_identical(base$name, "Base")
      expect_identical(base$fetch_params$polygon_name, "lake_erie.gpkg")
      expect_s3_class(base$results, "sf")
      expect_identical(nrow(base$results), 4L)
      expect_identical(names(base$results)[1], "id_point")
      expect_null(base$transect_lines)
      expect_false("geometry" %in% names(base$fetch_mean))
    })

    test_that("same_settings_as() finds a saved scenario with the same settings", {
      again <- new_scenario(run(le_bound, "lake_erie.gpkg"), "Again")
      again$model_params$fetch_timestamp <- t0 + 600

      expect_identical(same_settings_as(again, list(Base = base)), "Base")
      expect_null(same_settings_as(modified, list(Base = base)))
      expect_null(same_settings_as(base, list()))
    })

    test_that("scenario_summary() counts points in water, on land, and with SAV", {
      summary_base <- scenario_summary(base)
      summary_modified <- scenario_summary(modified)

      expect_identical(summary_base$n_points, 4L)
      expect_identical(c(summary_base$n_water, summary_base$n_land), c(2L, 2L))
      expect_identical(
        c(summary_modified$n_water, summary_modified$n_land),
        c(1L, 3L)
      )
      expect_identical(summary_modified$water_polygon, "modified.gpkg")
      expect_true(summary_base$n_sav <= summary_base$n_water)
    })

    test_that("compare_to_base() labels the change of each point", {
      comparison <- compare_to_base(base, modified)

      expect_identical(nrow(comparison), 4L)
      expect_identical(comparison$id_point, 1:4)
      expect_identical(comparison$change[1], "Moved to land")
      expect_true(is.na(comparison$fetch_km_scenario[1]))
      expect_identical(
        comparison$fetch_km_base[2],
        comparison$fetch_km_scenario[2]
      )
      expect_identical(compare_to_base(base, base)$change[2], "No change")
    })

    test_that("scenarios_export_data() stacks the scenarios, all columns described", {
      export <- scenarios_export_data(list(Base = base, Infill = modified))

      expect_identical(nrow(export), 8L)
      expect_identical(names(export)[1:2], c("scenario", "id_point"))
      expect_identical(unique(export$scenario), c("Base", "Infill"))

      user_cols <- names(sf::st_drop_geometry(original_data$points))
      created <- setdiff(names(export), setdiff(user_cols, "id_point"))
      expect_setequal(column_descriptions(created)$column, created)
    })

    test_that("render_scenario_report() writes a PDF of the scenarios", {
      skip_if_not(nzchar(Sys.which("quarto")), "Quarto is not installed")
      skip_on_cran()

      pdf <- tempfile(fileext = ".pdf")
      render_scenario_report(
        list(Base = base, Infill = modified),
        "Base",
        pdf
      )
      expect_true(file.exists(pdf))
      expect_identical(readBin(pdf, "raw", 4), charToRaw("%PDF"))
    })

    test_that("the report tables have readable headers and escape user text", {
      counts <- change_counts_table(list(Base = base, Infill = modified))
      expect_identical(names(counts)[1:3], c("Scenario", "Moved to land", "Moved to water"))
      expect_identical(counts$`Moved to land`, 1L)

      settings <- scenario_settings_table(list(Base = base, Infill = modified))
      expect_identical(names(settings), c("Setting", "Base", "Infill"))
      expect_identical(settings$Infill[1], "modified.gpkg")

      expect_identical(md_escape("Site_1 | *A*"), "Site\\_1 \\| \\*A\\*")
      expect_identical(
        md_table(data.frame(a = "x", b = 1)),
        c("| a | b |", "|:---|---:|", "| x | 1 |")
      )
    })
  }
)
