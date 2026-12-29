# Companion site (Shiny)

This folder holds the interactive companion site for the study, Environmental Hazard Exposure, School Investment, and Cooling Infrastructure in U.S. School Districts. It opens on an Overview with the headline findings and a district search, followed by pages to explore each district's hazards, changes over time, overlapping hazards, the school calendar and who is most exposed. A Schools and resources menu holds school funding, school buildings in Colorado and an exploratory analysis of test scores and absenteeism. A Data and methods menu holds the ozone, wildfire smoke and fine particulate matter dataset comparisons, Download data and About the study.

## Data

The app reads only the compact files in `app/data/`, which `R/17_build_app_data.R` builds from the pipeline outputs. The Test scores and absenteeism page reads `app/data/outcomes.rds`, which `R/20_build_outcomes_app_data.R` builds from the model results in `../hazards_national_schools/output/lea10/`. Chronic absence there uses only school years that count students who missed at least 10% of school days (2016-17 to 2018-19, 2021-22 and 2022-23). The file holds model estimates and yearly district counts only, and it leaves out NACR because that product is for research use only. The Overlapping hazards, School calendar, Who is most exposed? and School funding pages also read `app/data/overlap.rds`, which `R/21_build_overlap_app_data.R` builds from the tables in `output/revision/` (school-year windows, seasonally adjusted co-occurrence, disparity widening and geography, and finance robustness). It also holds district-year counts from September to May, from `output/revision/school_year_windows/district_year_sep_may.csv`, which drive the September to May option on the district map. The EPA standards and nonattainment page reads `app/data/validation.rds`, which `R/22_build_validation_app_data.R` builds from the comparison tables in `data/derived/validation/` (written by `R/15v`, `R/15w` and `R/15x`). It holds national summaries and county-year design value pairs, and it leaves out NACR and the Anenberg NO2 data. Run the pipeline first (`run_all.R`, then `run_sensitivities.R`, which ends by building the app data). To rebuild only the app data:

```r
source("R/17_build_app_data.R")
source("R/22_build_validation_app_data.R")
```

The build simplifies the district boundaries and writes about 18 MB. The public data files are in the repository. The Colorado district map file (`states_maps.rds`) stays out of it, and no campus-level or state facility records go into `app/data/`.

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
