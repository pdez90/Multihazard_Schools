# Raw inputs

The scripts download most inputs into `data/raw/`, and a few must be added by
hand. No script edits anything in this folder. `R/00_config.R` sets each path,
and you can symlink large files in or point to them with the environment
variables named there.

## Downloaded automatically

| Input | Script | Source |
|---|---|---|
| NCES EDGE composite school district boundaries, 2010-2023 | `01_district_panel.R` | https://nces.ed.gov/programs/edge/Geographic/DistrictBoundaries (cached in `nces_districts_raw/`) |
| SAIPE school district poverty estimates | `01_district_panel.R` | Urban Institute Education Data API (`educationdata` package) |
| PRISM 800 m daily maximum temperature, 2010-2023 | `02_prism_heat.R` | https://data.prism.oregonstate.edu (the script deletes each zip after extraction) |
| IBTrACS v04r01, North Atlantic + East Pacific | `04_tropical_cyclones.R` | https://www.ncei.noaa.gov/products/international-best-track-archive (to `ibtracs/`) |
| Global daily MDA8 ozone 2013-2022 (Wang et al. 2025), ug/m3 | `05a_ozone_wang.R` | Zenodo 10.5281/zenodo.16683952, ~2 GB per year (to `ozone_wang/`) |
| CONUS daily MDA8 ozone 1980-2023 (Liu et al. 2026), ppb | `05b_ozone_liu.R` | Yale Dataverse doi:10.60600/YU/M1WT9R, ~0.8 GB per month (to `ozone_liu/`) |
| Enrollment by race, finance, CCD directory | `06`, `07`, `10` | Urban Institute Education Data API |
| Census 2020 urban areas (cb_2020_us_ua20_500k) | `09_urbanicity_density.R` | https://www2.census.gov/geo/tiger/GENZ2020/shp/ |

## Supplied by hand

If one of these files is missing, the script that needs it stops and says where to get it.

| File | Used by | Where to get it |
|---|---|---|
| `10km_grid_wgs84/10km_grid_wgs84.shp` | `03_smoke.R` | The 10 km grid for the Childs et al. (2022) smoke predictions, downloaded from the Stanford ECHO Lab at https://www.stanfordecholab.com/wildfire_smoke. If you keep it elsewhere, symlink the folder here. |
| `smoke/smokePM2pt5_predictions_daily_10km_20060101-20231231.rds` | `03_smoke.R` | Daily smoke PM2.5 predictions on the 10 km grid, 2006-2023, from the same page. Childs, M. L. et al. (2022), *Environmental Science & Technology* 56, 13607-13621, https://doi.org/10.1021/acs.est.2c02934. If you keep the file elsewhere, symlink it here or set `SMOKE_PRED_RDS`. |
| `wfbz/wfbz_disasters_2000-2025.geojson` | `08_coexposure.R` | US wildfire burn zone disasters, 2000-2025, from Harvard Dataverse at https://doi.org/10.7910/DVN/DWILBW. The folder also holds the data dictionary and the paper, Wilner, L. et al. (2025), *Scientific Data* 12, 1948, https://doi.org/10.1038/s41597-025-06226-8. The script uses `wildfire_ignition_date` as the start of each fire and `wildfire_containment_date` as its end. |
| `DistrictCostDatabase_2025.xlsx` | `10_merge_analytic_panel.R` | District Cost Database (2025 release). **Source to confirm.** |
| `state_facilities/Colorado_School_Results.xlsx` | `13_state_case_studies.R` | Colorado statewide school facility assessment. **Source to confirm.** |
| `state_facilities/Facilities_20260426081418.csv` | `13_state_case_studies.R` | Maryland school facilities inventory export (2026-04-26). **Source to confirm.** |
| `state_facilities/0074728-ageoffacilities.csv` | `13_state_case_studies.R` | Florida age of facilities data. **Source to confirm.** |
