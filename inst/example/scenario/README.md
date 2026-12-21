# Scenario example

A small example to try the Scenarios page of the app: points of interest in the inner bay of Long Point, Lake Erie, two water polygons, and two depth rasters. The depths are synthetic, made up for testing; they are not survey data. `data-raw/scenario_example.R` builds these files.

| File | Content |
| --- | --- |
| `points.csv` | 58 points, with a site identifier (`site`); 56 in the water, 2 on land |
| `water_base.gpkg` | The water polygon of the area |
| `water_breakwater_infill.gpkg` | The same with a breakwater east of the points, which shelters them from the east, and an infilled area along the shore, which puts 6 more points on land |
| `depth_base.tif` | Depth deepening with the distance from the shore, up to 3 m |
| `depth_dredged.tif` | The same with a dredged channel, 2 m deeper, through the north of the points |

## Trying it in the app

1. **Data Input:** upload `points.csv` and choose `site` as the identifier column.
2. **Fetch Calculation:** upload `water_base.gpkg` and calculate fetch.
3. **Depth Extraction:** upload `depth_base.tif` and extract depth.
4. **Model Application:** apply the model with the default settings.
5. **Scenarios:** save the run, named for example "Base".
6. Back on **Fetch Calculation**, upload `water_breakwater_infill.gpkg`, calculate fetch, apply the model again, and save the run as "Breakwater and infill".
7. To test depth, extract depth again with `depth_dredged.tif`, apply the model again, and save a third scenario.

With the breakwater, the fetch of the points in the water drops by about half, and the infill puts 6 points on land.
