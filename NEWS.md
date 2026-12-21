# SAVM (development version)

* `read_sav()`, `read_sav_csv()`, and `read_sav_pts()` gain argument `id_col` to keep a column of the input points, such as a site or station, as their identifier (FishEcologyScience/SAVM#23).
* The app lets users choose an identifier column when they upload point data; it comes first in the Data Explorer and in every export (FishEcologyScience/SAVM#23).
* The fetch calculation page of the app offers a download once fetch is calculated: a ZIP archive with the mean fetch per point and the fetch for each bearing of each point in the water, as CSV files (FishEcologyScience/SAVM#16).
* Every column the app creates is described in a data dictionary, shown in the Data Explorer, on hover over a column name and in a "Column descriptions" window opened from the table's title bar, and included in every download: as a CSV file in the zipped CSV and shapefile downloads, and as a `column_descriptions` layer in the GeoPackage. The results CSV download is now a ZIP archive, and the shapefile columns created by the app take fixed short names, such as `sav_cv_ph` for `sav_cover_post_hoc` (FishEcologyScience/SAVM#22).
* On the fetch calculation and model application pages of the app, clicking a point on the map selects its row in the table, and selecting a row circles its point on the map. The model results table now shows the identifier columns first (FishEcologyScience/SAVM#24).
* The deployed app can record anonymous usage events (sessions, fetch, depth, and model runs, and downloads) in a Google Sheet; tracking is off unless the `production` configuration is active and `SAVM_TRACKING_URL` is set. See `inst/tracking/README.md` (FishEcologyScience/SAVM#17).
* A new Scenarios page saves complete runs (water polygon, depth, model, and their results) as scenarios, once the model results are up to date with fetch and depth. Up to five scenarios, one of them the base, are kept for the session; they are cleared when new data is loaded (FishEcologyScience/SAVM#18).
* The Scenarios page compares the saved scenarios: a map that switches between scenarios, the distribution of predicted cover for each, the changes of each point from the base (moved to land, SAV gained or lost, cover up or down), and a download of all scenarios in one table (FishEcologyScience/SAVM#18).
* The Scenarios page writes a PDF report of the saved scenarios: their summaries, the changes from the base, the settings of each, the distribution of predicted cover, and a map of each. The report is a Quarto template, `inst/report/scenario_report.qmd`, with its style in `inst/report/_style.typ`; it needs Quarto, which converts it to PDF through Typst (FishEcologyScience/SAVM#18).
* The Help and Welcome pages of the app document the identifier column, the fetch download, the linked maps and tables, the column descriptions, the downloads, the scenarios and their report, and running the app locally.
* `read_sav()` now passes `crs_input` on to `read_sav_csv()`, so the Input CRS chosen in the app applies to CSV files; they were always read as EPSG:4326.


# SAVM 0.1.1

* Notify users when predictor values are all NAs.
* Drop empty columns from user input data. 
* Add SAVM version in the top left of the navbar.  


# SAVM 0.1.0

* Fix problematic conversion to one-column matrix.
* Lint code. 
* CI update + manifest update.


# SAVM 0.0.2

* New shiny app that exposes the package capacities.
* `compute_fetch()` gains argument `land_polygon` to work with land polygons.
* Bearings are oriented properly and the element `transect_lines` of the object returned by `compute_fetch()` gains a column `cardinal_direction` (see #15).
* Argument `remove_outsiders` has been removed from `compute_fetch()`, instead
a column `outsider` which identifies outsiders has been added.  
* `identify_outsiders()` has been renamed `visualize_outsiders()`.
* `sav_load_model()` is now exposed and the vignette "SAV Prediction Models" details the model available.
* Only models using both fetch and depth are supported, therefore argument 
`type` has been dropped from `sav_model()`.
* New `glmm` and `gam` models available.


# SAVM 0.0.1

* `compute_fetch()` has a new argument `remove_outsider` to remove points falling outside the polygon. Also, `identify_outsiders()` helps visualize outsiders (see #13).
* Model and plot functions have been adjusted to handle `sf` objects (see #11).
* The element `mean_fetch` returned by `compute_fetch()` is now a `sf` object (see #9).
* `preview_grid()` allows to preview grid (see #8).
* Add more guidance on reading shapefiles in the vignette (see #6). 
* `invert_polygon()` has been added to invert polygon (see #6).
* `compute_fetch()` has a new argument `n_bearings` that provides the number of bearings, it replaces `n_quad_seg` (see #4 and #5). 
* `compute_fetch()` only compute the mean fetch for all bearings, columns with 
suffix `_all` where therefore removed (see #4).
