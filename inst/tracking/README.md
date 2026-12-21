# Usage tracking

The deployed SAVM app can record anonymous usage events in a Google Sheet. Each event is one row of the sheet's `events` tab:

| Column | Content |
| --- | --- |
| `timestamp` | Date and time the store received the event |
| `session` | Random identifier of the app session |
| `event` | What happened (see below) |
| `instance` | Value of `SAVM_INSTANCE`, such as `public` or `beta` |
| `version` | SAVM version |
| `n_points` | Number of points of a run; empty for other events |

No row holds a user name, an IP address, or uploaded data.

Events:

- `session_start`: a session opens.
- `fetch_run`, `depth_run`, `model_run`: a fetch calculation, depth extraction, or model application succeeds.
- `download_fetch`: the fetch download of the fetch calculation page.
- `download_results_csv`, `download_results_gpkg`, `download_results_shp`: a results download (zipped CSV, GeoPackage, or zipped shapefile).
- `download_plot`: a plot download.
- `scenario_saved`: a run saved as a scenario.
- `download_scenarios`: the download of all scenarios.
- `download_report`: the PDF report of the scenarios.

## Turning tracking on

Tracking runs only with the golem configuration `production`, which `app.R` sets, and when the environment variable `SAVM_TRACKING_URL` is set. Run locally, the app records nothing.

1. Create a Google Sheet.
2. In the sheet, open **Extensions > Apps Script**, replace the editor's content with [`apps_script.js`](apps_script.js), and save.
3. Select **Deploy > New deployment**, type **Web app**, execute as **Me**, access **Anyone**. Authorize the script, and copy the web app URL. Google warns that it has not verified the app, as it does for any script its author authorizes: select **Advanced**, then **Go to … (unsafe)**, and allow access. The script can only reach this spreadsheet.
4. On each deployment of the app, set the environment variables:
   - `SAVM_TRACKING_URL`: the web app URL;
   - `SAVM_INSTANCE`: a name for the deployment, such as `public` or `beta`.
5. Open the app once, and check that a `session_start` row appears in the `events` tab.

Keep the URL private: anyone who has it can add rows. After an edit of the script, deploy a new version of the web app (**Deploy > Manage deployments**) so the URL serves it.

## Monthly counts

Add a tab to the sheet and use a pivot table on `events`, or this formula, which counts each event per month for the `public` instance:

```
=QUERY(events!A:F, "select year(A), month(A)+1, C, count(C) where D = 'public' group by year(A), month(A)+1, C label year(A) 'year', month(A)+1 'month', count(C) 'count'", 1)
```

Sessions that stopped at fetch are the `session` values with a `fetch_run` row and no `model_run` row.

A `session_start` row counts a page load, and the hosting platform can load the app more than once per visit. To count visits, count the sessions that ran something, such as a `fetch_run`.
