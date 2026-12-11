# Companion site (Shiny)

This folder holds the interactive companion site for the study. It has six tabs: a district hazard map, national and regional trends, racial and ethnic disparities, school finance, the Colorado, Maryland and Florida case studies, and an About page with sources and methods.

## Data

The app reads only the compact files in `app/data/`, which `R/17_build_app_data.R` builds from the pipeline outputs. Run the pipeline first (`run_all.R`, then `R/15_reviewer_analyses.R`), then build the app data:

```r
source("R/17_build_app_data.R")
```

The build simplifies the district boundaries and writes about 13 MB. The data files are not in the repository yet. We will add them when the paper is published, and `app/data/` stays in `.gitignore` until then.

## Run locally

```r
shiny::runApp("app")
```

The app needs shiny, bslib, leaflet, plotly, DT, sf, fst, data.table, htmlwidgets and markdown, all pinned in `renv.lock`.

## Deploy on Posit Connect Cloud

1. Build `app/data/` and commit it (only once the data are ready to be public).
2. Refresh the manifest after any change to the app or its packages with `rsconnect::writeManifest(appDir = "app", appPrimaryDoc = "app.R")`, and commit `app/manifest.json`.
3. Sign in at connect.posit.cloud, connect your GitHub account, and choose Publish, then Shiny.
4. Pick this repository, the `main` branch and `app/app.R` as the primary file, and publish.

Connect Cloud redeploys when you push to `main`, if you turn on automatic publishing.
