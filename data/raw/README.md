# Raw inputs

Everything in `data/raw/` is either downloaded by a script or supplied by hand.
Nothing here is edited. Paths are set in `R/00_config.R`; large files can be
symlinked in or pointed to with the environment variables named there.

## Downloaded automatically

| Input | Script | Source |
|---|---|---|
| NCES EDGE composite school district boundaries, 2010-2023 | `01_district_panel.R` | https://nces.ed.gov/programs/edge/Geographic/DistrictBoundaries (cached in `nces_districts_raw/`) |
| SAIPE school district poverty estimates | `01_district_panel.R` | Urban Institute Education Data API (`educationdata` package) |
| PRISM 800 m daily maximum temperature, 2010-2023 | `02_prism_heat.R` | https://data.prism.oregonstate.edu (zips are deleted after extraction) |
| IBTrACS v04r01, North Atlantic + East Pacific | `04_tropical_cyclones.R` | https://www.ncei.noaa.gov/products/international-best-track-archive (to `ibtracs/`) |
| Global daily MDA8 ozone 2013-2022 (Wang et al. 2025), ug/m3 | `05a_ozone_wang.R` | Zenodo 10.5281/zenodo.16683952, ~2 GB per year (to `ozone_wang/`) |
| CONUS daily MDA8 ozone 1980-2023 (Liu et al. 2026), ppb | `05b_ozone_liu.R` | Yale Dataverse doi:10.60600/YU/M1WT9R, ~0.8 GB per month (to `ozone_liu/`) |
| Enrollment by race, finance, CCD directory | `06`, `07`, `10` | Urban Institute Education Data API |
| Census 2020 urban areas (cb_2020_us_ua20_500k) | `09_urbanicity_density.R` | https://www2.census.gov/geo/tiger/GENZ2020/shp/ |

## Supplied by hand (scripts stop with a message if missing)

| File | Used by | Where to get it |
|---|---|---|
| `10km_grid_wgs84/10km_grid_wgs84.shp` | `03_smoke.R` | Childs et al. 2022, daily 10 km smoke PM2.5 (github.com/echolab-stanford/daily-10km-smokePM). On Priyanka's Mac this is a symlink to `~/Downloads/10km_grid_wgs84`. |
| `smoke/smokePM2pt5_predictions_daily_10km_20060101-20231231.rds` | `03_smoke.R` | Same source. On Priyanka's Mac this is a symlink to `~/data/pm25_residentialmobility/data/raw/smoke/`. |
| `wfbz_disasters_2000-2025.geojson` | `08_coexposure.R` | Wildfire burn zone disasters 2000-2025. **Source to confirm.** |
| `DistrictCostDatabase_2025.xlsx` | `10_merge_analytic_panel.R` | District Cost Database (2025 release). **Source to confirm.** |
| `state_facilities/Colorado_School_Results.xlsx` | `13_state_case_studies.R` | Colorado statewide school facility assessment. **Source to confirm.** |
| `state_facilities/Facilities_20260426081418.csv` | `13_state_case_studies.R` | Maryland school facilities inventory export (2026-04-26). **Source to confirm.** |
| `state_facilities/0074728-ageoffacilities.csv` | `13_state_case_studies.R` | Florida age of facilities data. **Source to confirm.** |
