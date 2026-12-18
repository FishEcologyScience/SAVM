withr::with_options(
  list(savm.verbose = "quiet"),
  {
    test_that("read_sav_csv() correctly reads a valid CSV file", {
      # Create a temporary CSV file
      temp_csv <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          longitude = c(-82.5, -83.0, -83.2),
          latitude = c(42.5, 42.8, 42.6),
          depth_m = c(5, 10, 7),
          fetch_km = c(2.5, 3.0, 2.8),
          secchi = c(1.2, 2.3, 1.8),
          substrate = c(TRUE, FALSE, TRUE),
          limitation = c(FALSE, FALSE, TRUE)
        ),
        temp_csv,
        row.names = FALSE
      )

      # Run the function
      result <- read_sav_csv(temp_csv, crs = 32617, crs_input = 4326)

      # Check outputs
      expect_s3_class(result, "sf") # Should return an sf object
      expect_true("geometry" %in% colnames(result)) # Ensure it has a geometry column
      expect_gt(nrow(result), 0) # Ensure at least one row exists
    })

    test_that("read_sav_csv() correctly transforms CRS when needed", {
      # Create a CSV file in EPSG:4326
      temp_csv <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          longitude = c(-82.5, -83.0, -83.2),
          latitude = c(42.5, 42.8, 42.6),
          depth_m = c(5, 10, 7),
          fetch_km = c(2.5, 3.0, 2.8),
          secchi = c(1.2, 2.3, 1.8),
          substrate = c(TRUE, FALSE, TRUE),
          limitation = c(FALSE, FALSE, TRUE)
        ),
        temp_csv,
        row.names = FALSE
      )

      # Run the function with default CRS (should transform to EPSG:32617)
      result <- read_sav_csv(temp_csv, crs_input = 4326)
      expect_true(sf::st_crs(result)$epsg == 32617)
    })

    test_that("read_sav_csv() correctly retains required and optional columns", {
      # Create a CSV file with extra columns
      temp_csv <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          longitude = c(-82.5, -83.0),
          latitude = c(42.5, 42.8),
          depth_m = c(5, 10),
          extra_col = c("A", "B") # This column should be removed
        ),
        temp_csv,
        row.names = FALSE
      )

      result <- read_sav_csv(temp_csv, crs = 32617)

      # Expected columns
      expected_cols <- c(
        "longitude",
        "latitude",
        "depth_m",
        "fetch_km",
        "secchi",
        "substrate",
        "limitation",
        "geometry"
      )

      expect_setequal(
        colnames(result),
        intersect(colnames(result), expected_cols)
      ) # Ensure only expected columns exist
      expect_false("extra_col" %in% colnames(result)) # Extra column should be removed
    })

    test_that("read_sav_csv() throws an error when required columns are missing", {
      # Create a CSV file missing longitude
      temp_csv <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          longitude = c(-82.5, -83.0, -83.2),
          depth_m = c(5, 10, 7),
          fetch_km = c(2.5, 3.0, 2.8),
          secchi = c(1.2, 2.3, 1.8),
          substrate = c(TRUE, FALSE, TRUE)
        ),
        temp_csv,
        row.names = FALSE
      )
      # Expect an error about missing required columns
      expect_error(read_sav_csv(temp_csv), "Missing required columns")
    })

    test_that("read_sav_csv() handles missing files gracefully", {
      suppressWarnings(
        expect_error(
          read_sav_csv("nonexistent_file.csv"),
          "cannot open the connection"
        )
      )
    })

    test_that("read_sav_csv() correctly updates longitude and latitude after CRS transformation", {
      # Create a CSV file in EPSG:4326
      temp_csv <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          longitude = c(-82.5, -83.0, -83.2),
          latitude = c(42.5, 42.8, 42.6),
          depth_m = c(5, 10, 7),
          fetch_km = c(2.5, 3.0, 2.8),
          secchi = c(1.2, 2.3, 1.8),
          substrate = c(TRUE, FALSE, TRUE)
        ),
        temp_csv,
        row.names = FALSE
      )
      # Run function with a non-32617 CRS (to trigger transformation)
      result <- read_sav_csv(temp_csv, crs = 32617, crs_input = 4326)

      # Extract transformed coordinates
      transformed_coords <- sf::st_coordinates(result)

      # Ensure longitude and latitude are updated
      expect_equal(result$longitude, transformed_coords[, 1])
      expect_equal(result$latitude, transformed_coords[, 2])
    })

    test_that("read_sav_csv() correctly handles different user-specified CRS", {
      # Create a CSV file with coordinates in EPSG:4326
      temp_csv <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          longitude = c(-82.5, -83.0),
          latitude = c(42.5, 42.8),
          depth_m = c(5, 10)
        ),
        temp_csv,
        row.names = FALSE
      )

      # Run function with EPSG:26917 (UTM zone 17N)
      result <- read_sav_csv(temp_csv, crs = 26917, crs_input = 4326)
      expect_true(sf::st_crs(result)$epsg == 26917)
    })

    test_that("read_sav_csv() drops empty columns", {
      temp_csv <- tempfile(fileext = ".csv")
      writeLines(
        c(
          "longitude,latitude,depth_m,secchi,",
          "-82.5,42.5,,1.2,",
          "-83.0,42.8,,2.3,"
        ),
        temp_csv
      )

      result <- read_sav_csv(temp_csv, crs = 32617)
      expect_false("depth_m" %in% colnames(result))
      expect_true("secchi" %in% colnames(result))
      expect_equal(nrow(result), 2)
    })

    test_that("read_sav_csv() keeps the identifier column as text", {
      temp_csv <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          station = c("001", "002", "010"),
          longitude = c(-82.5, -83.0, -83.2),
          latitude = c(42.5, 42.8, 42.6),
          depth_m = c(5, 10, 7),
          notes = c("a", "b", "c")
        ),
        temp_csv,
        row.names = FALSE
      )

      result <- read_sav_csv(temp_csv, id_col = "station")

      expect_true("station" %in% colnames(result))
      expect_identical(result$station, c("001", "002", "010"))
      expect_false("notes" %in% colnames(result))
      expect_equal(colnames(result)[1], "station")

      # Without id_col, the column is dropped as before
      result <- read_sav_csv(temp_csv)
      expect_false("station" %in% colnames(result))
    })

    test_that("read_sav_csv() renames an identifier that clashes with a SAVM column", {
      temp_csv <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          id_point = c(10, 20),
          longitude = c(-82.5, -83.0),
          latitude = c(42.5, 42.8)
        ),
        temp_csv,
        row.names = FALSE
      )

      result <- read_sav_csv(temp_csv, id_col = "id_point")

      expect_false("id_point" %in% colnames(result))
      expect_identical(result$id_point_input, c("10", "20"))
    })

    test_that("read_sav_csv() rejects an invalid identifier column", {
      temp_csv <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          station = c(NA, NA),
          longitude = c(-82.5, -83.0),
          latitude = c(42.5, 42.8),
          depth_m = c(5, 10)
        ),
        temp_csv,
        row.names = FALSE
      )

      expect_error(read_sav_csv(temp_csv, id_col = "site"), "missing")
      expect_error(read_sav_csv(temp_csv, id_col = "station"), "empty")
      expect_error(read_sav_csv(temp_csv, id_col = "depth_m"), "model column")
      expect_error(read_sav_csv(temp_csv, id_col = c("a", "b")), "single")
    })
  }
)
