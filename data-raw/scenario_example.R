# Example data for the scenario module, in inst/example/scenario/:
# - points.csv: points of interest in the inner bay of Long Point, Lake Erie,
#   with a site identifier; two of them on land;
# - water_base.gpkg: the water polygon of the area, from lake_erie.gpkg;
# - water_breakwater_infill.gpkg: the same with a breakwater east of the
#   points and an infilled area along the shore;
# - depth_base.tif: a synthetic depth raster, deepening with the distance
#   from the shore of the base polygon;
# - depth_dredged.tif: the same with a dredged channel.
# The depths are made up to test the app; they are not survey data.

out_dir <- file.path("inst", "example", "scenario")
utm <- 32617

lake <- sf::st_read(
  file.path("inst", "example", "lake_erie.gpkg"),
  quiet = TRUE
) |>
  sf::st_zm()

# Base water polygon: the eastern basin around Long Point, simplified
area <- sf::st_bbox(
  c(xmin = -80.6, xmax = -79.9, ymin = 42.45, ymax = 42.85),
  crs = 4326
)
water_base <- suppressWarnings(sf::st_crop(lake, area)) |>
  sf::st_transform(utm) |>
  sf::st_simplify(dTolerance = 10) |>
  sf::st_make_valid() |>
  sf::st_union() |>
  sf::st_as_sf()

# Design changes, drawn in longitude and latitude
to_utm <- function(coords) {
  sf::st_sfc(sf::st_polygon(list(coords)), crs = 4326) |>
    sf::st_transform(utm)
}
breakwater <- to_utm(rbind(
  c(-80.4065, 42.598),
  c(-80.4055, 42.598),
  c(-80.4055, 42.632),
  c(-80.4065, 42.632),
  c(-80.4065, 42.598)
))
infill <- to_utm(rbind(
  c(-80.450, 42.611),
  c(-80.431, 42.611),
  c(-80.431, 42.623),
  c(-80.450, 42.623),
  c(-80.450, 42.611)
))
water_modified <- sf::st_difference(
  water_base,
  sf::st_union(breakwater, infill)
)

# Points: a grid along the west shore, kept in the water, and two on land
grid <- expand.grid(
  longitude = seq(-80.438, -80.410, by = 0.004),
  latitude = seq(42.603, 42.633, by = 0.005)
)
grid_sf <- sf::st_as_sf(grid, coords = c("longitude", "latitude"), crs = 4326)
in_water <- lengths(
  sf::st_intersects(sf::st_transform(grid_sf, utm), water_base)
) > 0
points <- rbind(
  grid[in_water, ],
  data.frame(longitude = c(-80.455, -80.452), latitude = c(42.628, 42.606))
)
points <- data.frame(
  site = sprintf("S%02d", seq_len(nrow(points))),
  points
)

# Depth: deepens with the distance from the shore, up to 3 m
depth_raster <- function(water, channel = NULL) {
  template <- stars::st_as_stars(
    sf::st_bbox(
      sf::st_transform(
        sf::st_as_sfc(sf::st_bbox(
          c(xmin = -80.47, xmax = -80.37, ymin = 42.59, ymax = 42.65),
          crs = 4326
        )),
        utm
      )
    ),
    dx = 50,
    dy = 50
  )
  cells <- sf::st_as_sf(template, as_points = TRUE)
  shore <- sf::st_cast(sf::st_boundary(water), "MULTILINESTRING")
  dist <- as.numeric(sf::st_distance(cells, shore))
  depth <- 0.3 + 2.7 * (1 - exp(-dist / 1500))
  if (!is.null(channel)) {
    in_channel <- lengths(sf::st_intersects(cells, channel)) > 0
    depth[in_channel] <- depth[in_channel] + 2
  }
  depth[lengths(sf::st_intersects(cells, water)) == 0] <- NA
  template[[1]][] <- round(depth, 2)
  names(template) <- "depth_m"
  template
}
channel <- to_utm(rbind(
  c(-80.4300, 42.6265),
  c(-80.3900, 42.6265),
  c(-80.3900, 42.6280),
  c(-80.4300, 42.6280),
  c(-80.4300, 42.6265)
))

utils::write.csv(points, file.path(out_dir, "points.csv"), row.names = FALSE)
sf::st_write(
  water_base,
  file.path(out_dir, "water_base.gpkg"),
  delete_dsn = TRUE,
  quiet = TRUE
)
sf::st_write(
  water_modified,
  file.path(out_dir, "water_breakwater_infill.gpkg"),
  delete_dsn = TRUE,
  quiet = TRUE
)
stars::write_stars(
  depth_raster(water_base),
  file.path(out_dir, "depth_base.tif")
)
stars::write_stars(
  depth_raster(water_base, channel),
  file.path(out_dir, "depth_dredged.tif")
)
