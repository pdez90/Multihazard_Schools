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
| Global daily MDA8 ozone 2013-2022 (Wang et al. 2025), ug/m3. Sensitivity ozone, cutoff 137.2 ug/m3 (70 ppb) | `05a_ozone_wang.R` | Zenodo 10.5281/zenodo.16683952, ~2 GB per year (to `ozone_wang/`). The published 2017.zip matches its MD5 checksum but holds three damaged members (8, 16 and 17 September 2017). The downloader renames those files to `*.nc.badcrc`, so the pipeline treats the three days as missing. Two 2015 members (8 and 9 June 2015) contain only zero bytes, and the downloader renames them to `*.nc.badformat` for the same reason. |
| CONUS daily MDA8 ozone 1980-2023 (Liu et al. 2026), ppb. Main ozone, cutoff 70 ppb, used for 2010-2023 | `05b_ozone_liu.R` | Yale Dataverse doi:10.60600/YU/M1WT9R, ~0.8 GB per month (to `ozone_liu/`). We chose it as the main product after comparing both ozone products with EPA monitors (see the AQS row). |
| EPA AQS daily ozone, 2013, 2017 and 2022 | `qa_ozone_units.R` | Pre-generated files from https://aqs.epa.gov/aqsweb/airdata/download_files.html, `daily_44201_YYYY.zip` (to `aqs/`). Across about 1,200 CONUS monitors, Liu correlated 0.98 with monitor MDA8 and caught 72% of monitor days above 70 ppb. Wang correlated 0.90 but caught 44% of those days and read about 9 ppb low on them. Liu used these monitors in training, so its agreement is partly in-sample. |
| USHighPM2.5 daily total PM2.5, 1 km, 2010-2020 (Wei et al. 2023, *Lancet Planetary Health* 7, e963-e975). Main PM2.5 product for the sensitivity analysis | `download_pm25.R` | Zenodo https://doi.org/10.5281/zenodo.7884640, CC BY 4.0, one zip of daily NetCDF per year, about 16 GB, checked against Zenodo MD5s (to `ushighpm25/`). The daily files end in 2020. |
| NACR 1.0 daily total PM2.5, CMAQ reanalysis, 12 km, 2010-2021 (Tong 2025) | `download_pm25.R` | GMU Dataverse https://doi.org/10.13021/ORC2020/PME0RX, listed as CC0 (the provider README says CC BY-SA 4.0, research use), about 2 GB, checked against Dataverse MD5s (to `nacr_pm25/`) |
| GlobalHighPM2.5 daily total PM2.5, 1 km, 2010-2022 (Wei et al. 2023, *Nature Communications* 14, 8349) | `download_globalhighpm25.R` | One Zenodo record per year linked from https://doi.org/10.5281/zenodo.21975240, CC BY 4.0, about 490 GB of global monthly zips. Each month is checked against its MD5, cut to the contiguous US as GeoTIFF (to `globalhighpm25_conus/`) and the global copy deleted. Resumable. |
| EPA AQS daily PM2.5, 2010-2023 | `download_pm25.R` | Pre-generated files `daily_88101_YYYY.zip` from https://aqs.epa.gov/aqsweb/airdata/download_files.html (to `aqs/`), used by `15e_pm25_products.R` to check each PM2.5 product against monitors |
| Enrollment by race, finance, CCD directory | `06`, `07`, `10` | Urban Institute Education Data API |
| District Cost Database, 2026 v6 release, and its codebook | `10_merge_analytic_panel.R` | School Finance Indicators Database, Albert Shanker Institute and Rutgers Graduate School of Education, https://schoolfinancedata.org/download-data/ (to `dcd/`). The file covers about 12,000 districts each year from school year 2008-09 to 2022-23 (coded 2009 to 2023). |
| Census 2020 urban areas (cb_2020_us_ua20_500k) | `09_urbanicity_density.R` | https://www2.census.gov/geo/tiger/GENZ2020/shp/ |
| Alternative smoke products for the smoke comparison | `download_smoke_alt.R` | Hu et al. (2025), *Earth System Science Data* 17, 3741-3756, fire-sourced PM2.5, Zenodo https://doi.org/10.5281/zenodo.15493914 (GFED version) and https://doi.org/10.5281/zenodo.15496596 (QFED version), CC BY 4.0, 2010-2023 only, about 36 GB. Qiu et al. (2024), *Environmental Science & Technology* 58, 22880-22893, GEOS-Chem and CMAQ smoke PM2.5 for 2020, Dropbox folder linked from https://github.com/mhqiu/smokePM_mortality_evaluate, 1.6 GB. NOAA HMS smoke plume shapefiles, 2010-2023, https://satepsanone.nesdis.noaa.gov/pub/FIRE/web/HMS/Smoke_Polygons/Shapefile/, about 80 MB. Each goes to `smoke_alt/<dataset>/` with its own README. |
| Campus locations, campus temperature and elevation for the Colorado campus SI | `13e`-`13i` | NCES CCD school directory through the Education Data API, PRISM daily tmax at campus points, USGS Elevation Point Query Service (https://epqs.nationalmap.gov) |

## Supplied by hand

If one of these files is missing, the script that needs it stops and says where to get it.

| File | Used by | Where to get it |
|---|---|---|
| `10km_grid_wgs84/10km_grid_wgs84.shp` | `03_smoke.R` | The 10 km grid for the Childs et al. (2022) smoke predictions, downloaded from the Stanford ECHO Lab at https://www.stanfordecholab.com/wildfire_smoke. If you keep it elsewhere, symlink the folder here. |
| `smoke/smokePM2pt5_predictions_daily_10km_20060101-20231231.rds` | `03_smoke.R` | Daily smoke PM2.5 predictions on the 10 km grid, 2006-2023, from the same page (version 2.0 beta in every year, md5 f959006efa6fe2ab4287be6ac480a88f). Childs, M. L. et al. (2022), *Environmental Science & Technology* 56, 13607-13621, https://doi.org/10.1021/acs.est.2c02934. If you keep the file elsewhere, symlink it here or set `SMOKE_PRED_RDS`. |
| `wfbz/wfbz_disasters_2000-2025.geojson` | `08_coexposure.R` | US wildfire burn zone disasters, 2000-2025, from Harvard Dataverse at https://doi.org/10.7910/DVN/DWILBW. The folder also holds the data dictionary and the paper, Wilner, L. et al. (2025), *Scientific Data* 12, 1948, https://doi.org/10.1038/s41597-025-06226-8. The script uses `wildfire_ignition_date` as the start of each fire and `wildfire_containment_date` as its end. |
| `state_facilities/colorado/260212-Statewide_School_Results.xlsx` | `13a_colorado.R` | Colorado Department of Education (CDE) Statewide Facility Assessment, school results by district (sheet "State by Dist"). CDE's Statewide Facility Assessment team sent this export by email in April 2026 after a request to CDE Capital Construction. It is not a public download. It covers grant-eligible public schools only. The column `Modeled` flags campuses whose condition comes from a model rather than an inspection: 592 of the 1,984 campuses say Yes, 1,204 say No and 188 leave it blank. |
| `state_facilities/colorado/261211-State_HVAC_Systems.xlsx` | `13d_colorado_hvac_systems.R` | Every HVAC system CDE's Statewide Facility Assessment has assessed, with its campus, condition and replacement cost. The same CDE team sent it by email in December 2026. It is not a public download and must never be committed. |
| `smoke_alt/wilkins_connolly_2024/<year>_fireonly.tif` | `03d_smoke_alt_products.R` | Wilkins, J. and Connolly, R. (2024), Wildland fire PM2.5 modeled estimates for the US from 2008-2018, Dryad, https://doi.org/10.5061/dryad.sxksn03b3, CC0. Dryad refuses scripted downloads, so download the yearly files for 2010-2018 by hand from that page. The smoke comparison runs without them if they are missing. |
| `state_facilities/colorado/260604-State_HVAC_Systems_SCI.xlsx` | `13a_colorado.R`, when present | District HVAC replacement cost, needs and system condition index (SCI). CDE's Statewide Facility Assessment team sent it by email. |
| `state_facilities/colorado/260604-Academy_20_HVAC_Systems.xlsx` | not used yet | Asset-level HVAC systems for one district (Academy 20), sent by email by the same CDE team. |
