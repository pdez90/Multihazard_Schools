# Climate hazard co-exposure in US school districts, 2010-2023

Code for a district-level panel of five climate hazards (extreme heat, wildfire
smoke, ozone, tropical cyclones and wildfire burn zones) joined to school
district boundaries, child poverty, enrollment by race and school finance, and
the descriptive, disparity and state case-study analyses built on it.

The pipeline was originally one R Markdown file (`SchoolDistricts.Rmd`). It is
split here into numbered scripts, one per stage, each reading only from earlier
stages' outputs. Each script's header lists what was changed from the Rmd.

## Reproduce

```r
install.packages("renv")
renv::restore()        # installs the package versions pinned in renv.lock
source("run_all.R")    # runs R/01 ... R/15 in order, skipping finished steps
```

Run only some steps with `ONLY_STEPS="01,02" Rscript run_all.R`; force a step
with `FORCE_STEPS="03"`. Logs are written to `logs/`.

All paths are set once in `R/00_config.R`, relative to the repository root.
Raw inputs go in `data/raw/` (see [data/raw/README.md](data/raw/README.md) for
the files that cannot be downloaded by script); everything the scripts write
goes in `data/derived/`.

## Pipeline

| Step | Script | What it does |
|---|---|---|
| 01 | `01_district_panel.R` | NCES EDGE district boundaries 2010-2023 joined to SAIPE |
| 02 | `02_prism_heat.R` | PRISM 800 m daily tmax, district-day mean |
| 03 | `03_smoke.R` | Childs et al. daily smoke PM2.5, district-day |
| 04 | `04_tropical_cyclones.R` | IBTrACS + StormR wind fields, district-year |
| 05a | `05a_ozone_wang.R` | Main ozone: Wang et al. MDA8, ug/m3, exceedance >= 140 ug/m3 |
| 05b | `05b_ozone_liu.R` | Sensitivity ozone: Liu et al. MDA8, ppb, exceedance >= 70 ppb |
| 06 | `06_enrollment_race.R` | Enrollment by race (Education Data API) |
| 07 | `07_finance.R` | District finance panel (Education Data API) |
| 08 | `08_coexposure.R` | Daily hazard indicators and co-exposure, district-year counts |
| 09 | `09_urbanicity_density.R` | NCES locale, Census urban areas, population density |
| 10 | `10_merge_analytic_panel.R` | Merge race, finance, CCD directory, District Cost Database |
| 11 | `11_descriptives_figures.R` | Ozone QA, maps, descriptive tables and main figures |
| 12 | `12_race_disparities.R` | Race disparity models |
| 13 | `13_state_case_studies.R` | Colorado, Maryland, Florida facility case studies |
| 14 | `14_national_finance.R` | National finance and heterogeneity analyses |
| 15 | `15_reviewer_analyses.R` | Placeholder for analyses requested by reviewers |

Heat days: district tmax >= the district's May-September 2010-2014 95th
percentile and >= 90 F.

## Runtime and disk

Rough figures on a 16-core Mac with a home connection; downloads dominate.

- 01: about 30-45 min (14 NCES boundary zips of ~140 MB each).
- 02 PRISM: the longest step. One 40 MB zip per day for 5,113 days (~205 GB
  transferred, deleted after use). Resumes month by month.
- 05a: ~20 GB of ozone NetCDF. 05b: ~96 GB for 2013-2022 (set
  `DELETE_LIU_NC_AFTER_USE=1` to delete each month after extraction).
- 03 needs the 10 km smoke predictions file in memory (several GB of RAM).

## Data sources

- NCES Education Demographic and Geographic Estimates (EDGE), composite school district boundaries.
- US Census Bureau, Small Area Income and Poverty Estimates (SAIPE), via the Urban Institute Education Data Portal.
- Urban Institute Education Data Portal (`educationdata` R package): CCD enrollment, directory and finance.
- PRISM Climate Group, Oregon State University. PRISM 800 m daily data. https://prism.oregonstate.edu
- Childs, M. L. et al. (2022). Daily local-level estimates of ambient wildfire smoke PM2.5 for the contiguous US. *Environmental Science & Technology* 56, 13607-13621.
- Knapp, K. R. et al. (2010). The International Best Track Archive for Climate Stewardship (IBTrACS). *BAMS* 91, 363-376. Wind fields via the StormR package.
- Wang, R., Shen, H., Zeng, C., Chen, J., Wang, Y. & Li, Y. (2025). A global land daily 10-km resolution surface ozone dataset from 2013-2022. *Scientific Data*. Data: Zenodo 10.5281/zenodo.16683952.
- Liu, R., Chu, L., Deziel, N. C. & Chen, K. (2026). Four-decade (1980-2023) surface ozone concentrations across the contiguous United States. *Environmental Science & Technology* 60, 14292-14306. Data: Yale Dataverse doi:10.60600/YU/M1WT9R.
- US Census Bureau, 2020 cartographic boundary urban areas.
- Wildfire burn zone disasters 2000-2025, District Cost Database 2025, and Colorado, Maryland and Florida school facility files: see `data/raw/README.md`.

## Website

`site/` is a Quarto website that renders into `docs/` for GitHub Pages:
`quarto render site`.
