# Companion site (Shiny)

This folder holds the interactive companion site for the study. It has nine tabs: a district hazard map, national and regional trends, racial and ethnic disparities, school finance, a comparison of ozone datasets, a comparison of smoke datasets, the Colorado facility case study, a download page, and an About page with sources and methods.

## Data

The app reads only the compact files in `app/data/`, which `R/17_build_app_data.R` builds from the pipeline outputs. Run the pipeline first (`run_all.R`, then `run_sensitivities.R`, which ends by building the app data). To rebuild only the app data:

```r
source("R/17_build_app_data.R")
```

The build simplifies the district boundaries and writes about 13 MB. The public data files are in the repository. The Colorado district map file (`states_maps.rds`) stays out of it, and no campus-level or state facility records go into `app/data/`.

## Run locally

```r
shiny::runApp("app")
```

The app needs shiny, bslib, leaflet, plotly, DT, sf, fst, data.table, htmlwidgets and markdown, all pinned in `renv.lock`.

## Deploy on Posit Connect Cloud

1. Build `app/data/` and commit the public files.
2. Refresh the manifest after any change to the app or its packages with `rsconnect::writeManifest(appDir = "app", appPrimaryDoc = "app.R")`, and commit `app/manifest.json`.
3. Sign in at connect.posit.cloud, connect your GitHub account, and choose Publish, then Shiny.
4. Pick this repository, the `main` branch and `app/app.R` as the primary file, and publish.

Connect Cloud redeploys when you push to `main`, if you turn on automatic publishing.
