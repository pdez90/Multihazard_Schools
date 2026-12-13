# Climate hazard co-exposure in US school districts, 2010-2023

This repository builds a district-level panel of five climate hazards (extreme
heat, wildfire smoke, ozone, tropical cyclones and wildfire burn zones) for US
school districts. It joins the hazards to district boundaries, child poverty,
enrollment by race and school finance, and it runs the descriptive, disparity
and state case-study analyses built on that panel.

The pipeline began as one R Markdown file, which is kept in
`archive/SchoolDistricts.Rmd`. This repository splits it into numbered scripts,
one per stage, and each script reads only what earlier stages wrote. The header
of each script lists every change made to the original code.

## Reproduce

```r
install.packages("renv")
renv::restore()        # installs the package versions pinned in renv.lock
source("run_all.R")    # runs R/01 ... R/15 in order, skipping finished steps
```

To run only some steps, use `ONLY_STEPS="01,02" Rscript run_all.R`. To force a
finished step to run again, use `FORCE_STEPS="03"`. Each step writes its log to `logs/`.

`R/00_config.R` sets every path once, relative to the repository root. Raw
inputs live in `data/raw/`, and [data/raw/README.md](data/raw/README.md) lists
the files that no script can download. Everything the scripts write goes in
`data/derived/`.

## Pipeline

| Step | Script | What it does |
|---|---|---|
| 01 | `01_district_panel.R` | NCES EDGE district boundaries 2010-2023 joined to SAIPE |
| 02 | `02_prism_heat.R` | PRISM 800 m daily tmax, district-day mean |
| 03 | `03_smoke.R` | Childs et al. daily smoke PM2.5, district-day |
| 04 | `04_tropical_cyclones.R` | IBTrACS + StormR wind fields, district-year |
| 05a | `05a_ozone_wang.R` | Sensitivity ozone: Wang et al. MDA8, ug/m3, 2013-2022, exceedance >= 137.2 ug/m3 (70 ppb) |
| 05b | `05b_ozone_liu.R` | Main ozone: Liu et al. MDA8, ppb, 2010-2023, exceedance >= 70 ppb |
| 06 | `06_enrollment_race.R` | Enrollment by race (Education Data API) |
| 07 | `07_finance.R` | District finance panel (Education Data API) |
| 08 | `08_coexposure.R` | Daily hazard indicators and co-exposure, district-year counts |
| 09 | `09_urbanicity_density.R` | NCES locale, Census urban areas, population density |
| 09b | `09b_spatial_coverage_check.R` | Hazard coverage check for CONUS, Alaska, Hawaii and the territories |
| 10 | `10_merge_analytic_panel.R` | Merge race, finance, CCD directory, District Cost Database |
| 11 | `11_descriptives_figures.R` | Ozone QA, maps, descriptive tables and main figures |
| 12 | `12_race_disparities.R` | Race disparity models |
| 13 | `13_state_case_studies.R` | Runs the Colorado facility case study (`13a`) and the Colorado HVAC systems analysis (`13d`). The Maryland (`13b`) and Florida (`13c`) scripts are kept but are no longer part of the paper. They run only with `INCLUDE_MD_FL=1`. |
| 14 | `14_national_finance.R` | National finance and heterogeneity analyses |
| 15 | `15_reviewer_analyses.R` | Analyses requested by reviewers (ozone sensitivity, BH q-values, composite index, co-exposure under independence, robustness) |
| 16 | `16_old_vs_new_numbers.R` | Compares every number cited in the manuscript with the rebuilt results |
| 17 | `17_build_app_data.R` | Builds the compact data files for the Shiny companion site |

A district has a heat day when its mean daily maximum temperature reaches both
its own May-September 2010-2014 95th percentile and 90 F.
Districts with no May-September 2010-2014 PRISM record (a few hundred, mostly in
Vermont and Maine, that first appear after 2014) have missing heat days and missing
multi-hazard counts.

A district has a tropical storm day when StormR's wind field reached 18 m/s somewhere
in the district during that storm (33 m/s for a hurricane) and the storm's IBTrACS
track passed within 300 km of the district that day. A hurricane day also needs track
winds of at least 64 kt that day. Before the December 2026 audit, step 08 counted
every day of an exposed storm's life, which overstated storm days about fivefold. The
old count is kept as `days_tc_storm_or_hurricane_lifetime`.

Finance results are in nominal dollars. Step 14 also writes a sensitivity table in
2020 dollars (CPI-U) with each outcome trimmed to its 1st-99th percentile.

## Runtime and disk

Downloads take most of the time. On a 16-core Mac with a home connection, step
01 takes 30 to 45 minutes because it fetches 14 NCES boundary files of about
140 MB each. PRISM (step 02) is the longest step. It downloads one 40 MB file
per day for 5,113 days, about 205 GB in all, deletes each file after use and
resumes month by month if interrupted. The Wang ozone files for step 05a take
about 20 GB, and the Liu files for step 05b take about 130 GB for 2010-2023.

`OZONE_MAIN` in `R/00_config.R` picks the ozone product that steps 08 onward use. It defaults
to `liu`. Run `OZONE_MAIN=wang Rscript run_all.R` for the Wang sensitivity analysis. Each choice
writes to its own folder, `data/derived/coexposure_outputs_liu` or
`data/derived/coexposure_outputs_wang137`. We chose Liu as the main product after comparing both
with EPA monitors in `R/qa_ozone_units.R`. Wang tracked daily monitor values well but caught
fewer than half of the days when a monitor exceeded 70 ppb.
Setting `DELETE_LIU_NC_AFTER_USE=1` deletes each Liu month once it is
extracted. Step 03 loads the 10 km smoke predictions into memory and needs
several GB of RAM.

## Data sources

Every reference below was checked against its DOI record or landing page on 2026-12-10.

- Childs, M. L., Li, J., Wen, J., Heft-Neal, S., Driscoll, A., Wang, S., Gould, C. F., Qiu, M., Burney, J. & Burke, M. (2022). Daily local-level estimates of ambient wildfire smoke PM2.5 for the contiguous US. *Environmental Science & Technology* 56, 13607-13621. https://doi.org/10.1021/acs.est.2c02934. We downloaded the daily 10 km predictions (2006-2023) and the 10 km grid from the Stanford ECHO Lab at https://www.stanfordecholab.com/wildfire_smoke.
- Wang, R., Shen, H., Zeng, C., Chen, J., Wang, Y. & Li, Y. (2025). A global land daily 10-km-resolution surface ozone dataset from 2013-2022. *Scientific Data* 12, 1710. https://doi.org/10.1038/s41597-025-05990-x. Data on Zenodo at https://doi.org/10.5281/zenodo.16683952.
- Liu, R., Chu, L., Deziel, N. C. & Chen, K. (2026). Four-decade (1980-2023) surface ozone concentrations across the contiguous United States: fine-resolution estimates and health implications. *Environmental Science & Technology* 60, 14292-14306. https://doi.org/10.1021/acs.est.5c16412. Data on Yale Dataverse at https://doi.org/10.60600/YU/M1WT9R.
- Knapp, K. R., Kruk, M. C., Levinson, D. H., Diamond, H. J. & Neumann, C. J. (2010). The International Best Track Archive for Climate Stewardship (IBTrACS). *Bulletin of the American Meteorological Society* 91, 363-376. https://doi.org/10.1175/2009BAMS2755.1
- Delaporte, B., Ibanez, T., Keppel, G., Jullien, S., Menkes, C., Biton, A. & Arsouze, T. (2026). StormR: Analyzing the behaviour of wind generated by tropical storms and cyclones. R package version 0.3.0. https://doi.org/10.32614/CRAN.package.StormR
- PRISM Climate Group, Oregon State University. Daily 800 m maximum temperature, 2010-2023. https://prism.oregonstate.edu
- National Center for Education Statistics, Education Demographic and Geographic Estimates (EDGE). Composite school district boundaries, 2010-2023. https://nces.ed.gov/programs/edge/Geographic/DistrictBoundaries
- US Census Bureau Small Area Income and Poverty Estimates (SAIPE) and the Common Core of Data enrollment, directory and finance files, all accessed through the Urban Institute Education Data Portal and its `educationdata` R package. https://educationdata.urban.org
- US Census Bureau. 2020 cartographic boundary file of urban areas (cb_2020_us_ua20_500k). https://www2.census.gov/geo/tiger/GENZ2020/shp/
- Wilner, L., Piepmeier, L., Gordon, M., Steiger, B., Northrop, A., McBrien, H., Shea, B., Meltzer, G., Bedi, N., Blake, E., Benmarhnia, T., Braun, D. & Casey, J. (2025). Two and a half decades of United States wildfire burn zone disaster data, 2000-2025. *Scientific Data* 12, 1948. https://doi.org/10.1038/s41597-025-06226-8. Data on Harvard Dataverse at https://doi.org/10.7910/DVN/DWILBW.
- Colorado Department of Education, Statewide Facility Assessment school results (export received by email, April 2026).
- Maryland school facilities list (optional, not used in the paper). https://www.devmdschoolconstruction.org/web/facilities/list
- Florida Department of Education, Florida Inventory of School Houses (FISH) (optional, not used in the paper). https://www.fldoe.org/finance/edual-facilities/fl-inventory-of-school-houses-fish.stml
- School Finance Indicators Database, District Cost Database, 2026 v6 release. Albert Shanker Institute and Rutgers Graduate School of Education. https://schoolfinancedata.org/download-data/. The rebuild uses the 2026 v6 release, while the submitted manuscript used the 2025 release, so the funding gap figures may shift slightly.

## Website

The companion site is the Shiny app in `app/`, which [app/README.md](app/README.md) describes.
`R/17_build_app_data.R` builds its data. The older Quarto skeleton in `site/` is kept for
reference but is no longer the companion site.
