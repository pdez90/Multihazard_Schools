# Climate hazard co-exposure in US school districts, 2010-2023

This repository builds a district-level panel of five climate hazards (extreme
heat, wildfire smoke, ozone, tropical cyclones and wildfire burn zones) for US
school districts. It joins the hazards to district boundaries, child poverty,
enrollment by race and school finance, and it runs the descriptive, disparity
and state case-study analyses built on that panel.


## Reproduce

```r
install.packages("renv")
renv::restore()        # installs the package versions pinned in renv.lock
source("run_all.R")            # runs R/01 ... R/15 in order, skipping finished steps
source("run_sensitivities.R")  # sensitivity runs, smoke comparison, app data
```

Every step is an R script, and nothing is done by hand in a console. A few inputs cannot be
downloaded by a script, and [data/raw/README.md](data/raw/README.md) says where to get each:
the Wilkins and Connolly (2024) smoke files, because Dryad refuses scripted downloads, the
Childs et al. smoke predictions and grid from the Stanford ECHO Lab page, the wildfire burn
zone file, and the Colorado Department of Education facility files, which CDE sent by email
and which must never be committed. The Colorado results can therefore be reproduced only by
someone who has those files; everything else runs from public data. The bootstrap intervals in
steps 15f, 15p and 15q draw random numbers from fixed seeds set in those scripts.
The download scripts use the system `unzip` for the Wang et al. ozone files only, because R's
own unzip stops part way through a damaged member and only warns.

To run only some steps, use `ONLY_STEPS="01,02" Rscript run_all.R`. To force a
finished step to run again, use `FORCE_STEPS="03"`. Each step writes its log to `logs/`.

`run_all.R` skips a step only when it is up to date. After each step it checks the outputs (for
PRISM and Liu ozone: every day, every district once, no gaps in the lower 48 states) and records
the step's code, settings, inputs and the runs it read from (`R/pipeline_state.R`). When any of
these changes, or a step is forced, that step and everything that uses it run again, in the
sensitivity folders too. Outputs without such a record are rebuilt, even if they look complete. To keep outputs
whose origin you have checked yourself, name their steps, for example `ADOPT_STEPS="02,05b"`; this is not possible
for the storm steps 04 and 04b. `DRY_RUN=1 Rscript run_all.R` lists what would run and why. Models that
fail, warn or drop a term are listed in `logs/model_failures.csv`.

Missing data are kept apart from "no hazard". A daily hazard flag is 1, 0 or missing, and a day
counts as having two or more hazards, or fewer, only when the known flags settle it. A district-year
count is missing when fewer than 95% of its days are known (`R/coexposure_helpers.R`). Smoke and
ozone are missing outside the lower 48 states, where the products have no data.

`R/00_config.R` sets every path once, relative to the repository root. Raw
inputs live in `data/raw/`, and [data/raw/README.md](data/raw/README.md) lists
the files that no script can download. Everything the scripts write goes in
`data/derived/`.

The code for further analyses is in [analyses/](analyses/README.md).

## Pipeline

| Step | Script | What it does |
|---|---|---|
| 01 | `01_district_panel.R` | NCES EDGE district boundaries 2010-2023 joined to SAIPE |
| 02 | `02_prism_heat.R` | PRISM 800 m daily tmax, district-day mean |
| 02b | `02b_prism_final_day.R` | The PRISM file labelled 1 January 2024, which holds the maximum temperature of 31 December 2023 |
| 03 | `03_smoke.R` | Childs et al. daily smoke PM2.5, district-day |
| 04 | `04_tropical_cyclones.R` | IBTrACS + StormR wind fields, district-year |
| 04b | `04b_storm_days.R` | Storm and hurricane days from hourly StormR wind |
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
| 13 | `13_state_case_studies.R` | Runs the Colorado facility case study (`13a`), the Colorado HVAC systems analysis (`13d`) and the campus-level supplement (`13e`-`13i`). |
| 14 | `14_national_finance.R` | National finance and heterogeneity analyses |
| 15 | `15_supplementary_analyses.R` | Supplementary analyses (ozone sensitivity, BH q-values, composite index, co-exposure under independence, robustness) |
| 17 | `17_build_app_data.R` | Builds the compact data files for the Shiny companion site |
| 18 | `18_trend_windows.R` | Hazard trends over several year windows |
| 19 | `19_heat_baseline_check.R` | Heat days against other baseline periods |
| 03b | `03b_smoke_metrics.R` | The five long-term smoke metrics of Casey et al. (2024) per district-year |
| 03c | `03c_smoke_allocation_check.R` | Childs smoke by centroid cell (main), area-weighted mean and highest cell |
| 03d | `03d_smoke_alt_products.R` | District daily smoke from the alternative smoke products (Hu et al. 2025, Wilkins and Connolly 2024, Qiu et al. 2024, NOAA HMS) |
| 03e | `03e_smoke_station_validation.R` | Each smoke product against station smoke PM2.5, 2020 |
| 15b | `15b_smoke_threshold_sensitivity.R` | Smoke above 5 ug/m3 and the 2-day co-exposure window (Hu et al. 2025) beside the main run |
| 15c | `15c_smoke_metrics_casey.R` | Trends, disparities and finance models for the Casey et al. metrics |
| 15d | `15d_smoke_alt_comparison.R` | Compares the smoke products: national averages, agreement, trends, race models, 2+ and 3+ hazard days |
| 15n | `15n_finance_between_within_inference.R` | Mundlak and between-district finance models, county with state-by-year fixed effects, alternative standard errors and trend inference, and Figure 6 (persistent and annual exposure to three or more hazards and finance) |
| 15y | `15y_finance_validation.R` | Repeats the persistent and annual exposure finance models on common periods, balanced panels and with district fixed effects |
| 15o | `15o_coexposure_excess.R` | Co-exposure excess over the within-month expectation in days, for all districts and the most exposed |
| 15p | `15p_scale_checks.R` | September-May smoke trends, between-county and between-state shares of district means, and state bootstrap intervals for the school-year disparity ratios |
| 15q | `15q_calendar_window_sensitivity.R` | Exposure and disparities over school-year windows and single summer months, absolute, per 100 days, relative to mean exposure and from Poisson models, with a paired state bootstrap and county splits |
| 15r | `15r_county_scale.R` | Counties with two or more districts, within-county variance of enrollment and exposure, and districts per 10 km smoke grid cell |
| 15s | `15s_finance_scale_influence.R` | Persistent-exposure finance estimates scaled to the interquartile range and 90th-to-10th percentile difference, and stability checks for capital outlay and debt |
| 15z | `15z_main_text_figures.R` | Main-text Figures 2, 3 and 4, combined from the outputs of steps 11, 15h and 15t |
| 15t | `15t_calendar_window_figures.R` | School calendar figure for the main text and the window figure for the Supporting Information |
| 15u | `15u_planning_numbers.R` | Districts and students above fixed smoke-day and PM2.5-day thresholds in school months, by state and by race and ethnicity, and Colorado campus smoke days by cooling and central air system (aggregates only) |
| 03g | `03g_no2_and_sedac.R` | District means of surface NO2 (three products) and of the NASA SEDAC PM2.5 and NO2 grids, for the website comparisons |
| 15v | `15v_product_validation.R` | Compares the PM2.5, NO2 and ozone products with each other, with EPA monitors and with nonattainment status |
| 15w | `15w_naaqs_design_values.R` | Compares the products with EPA design values and nonattainment areas, in the form of each standard |
| 15x | `15x_exceptional_events_smoke.R` | Compares smoke days with EPA exceptional event flags and the fire days EPA agreed to exclude (listed in `reference/`) |
| 26 | `26_storm_rule_checks.R` | How storm strength, time zone, wind threshold and post-tropical status change storm days and trends |
| 22 | `22_build_validation_app_data.R` | Builds `app/data/validation.rds` for the EPA standards page of the companion site, from the 15v, 15w and 15x tables |

`run_all.R` runs steps 01-15. `run_sensitivities.R` runs the rest. It reruns steps 08-14 for
each ozone sensitivity (`OZONE_MAIN=wang`, and `OZONE_MAIN=liumax` after building each district's
highest Liu cell with `OZONE_LIU_STAT=max`), steps 11-15 for `ANALYSIS_WINDOW=2013_2022`, and
steps 08-15 for `SMOKE_MAIN=gt5` and `COEXP_DAYS=2`. Each setting writes to its own folder and
its own logs. It then runs the smoke comparison, the EPA monitor check in `R/qa_ozone_units.R`,
steps 18, 19 and 26, and step 17, which builds the app data.

We define heat days following Hu et al. (2025), who combine a local relative threshold with an absolute floor. A heat day is a day when a district's daily maximum temperature reached both its own heat threshold and 90°F (32.2°C). We took daily maximum temperature from PRISM at 800 m resolution and averaged it over each district's boundary for that year, weighting each grid cell by the share of it that falls inside the district. Each district's threshold is the 95th percentile of its own daily maximum temperatures from May through September of 2010 to 2014, so the threshold differs from place to place. Hu et al. took temperature from gridMET and set the threshold over May to September 2006-2010. Our panel starts in 2010, so we use PRISM and May to September 2010-2014. We count heat days in every month of the year, although 99% of them fall between May and September. Because the baseline is fixed at 2010-2014, a period that includes the very hot summers of 2011 and 2012, the thresholds are set by hot years. Later years therefore show fewer heat days than they would against a baseline from cooler years, and the 2010-2023 heat trend starts from two of the hottest years in the record.

In the contiguous US, 177 districts have no PRISM record for May-September 2010-2014,
because they first appear in the boundary files after 2014 (about half are in Vermont
and Maine). Their 893 district-years (2016-2023) have missing heat days and missing
multi-hazard counts rather than zeros.

A district has a storm day (a cyclone-associated strong-wind day) on each local date when StormR's
modelled wind at an hourly time point reached 18 m/s (about 35 knots) in any part of it while the
storm's own recorded maximum was also at least 18 m/s in that hour. A hurricane day needs 33 m/s for
both. Dates follow the district's clock time. Post-tropical stages count. The variable does not
capture thunderstorms, flooding or outages without such wind, and wind in one part of a district does
not mean that every school had it. Step 26 shows how each part of the rule changes the counts and
trends. The panel also keeps
`days_tc_storm_or_hurricane_lifetime`, which counts every day of an exposed storm's life,
for comparison. StormR loses the hour of track times written as `2021-08-26T12:00:00Z`, so
`R/storm_helpers.R` writes them as `2021-08-26 12:00:00` and stops if an hour is lost.

Standard errors in every national model are clustered by state, because districts in the same
state share weather, smoke plumes and state funding systems. `NATIONAL_CLUSTER` in `R/00_config.R`
sets this (`state` by default, `district` for the earlier specification), and the scripts use
`NAT_CL`. The Colorado campus models keep standard errors clustered by district. Step 15n
reports the headline models with standard errors clustered by district, two-way by state and
year, and Conley spatial standard errors, and the trends with errors clustered by year. State
clustering does not capture shocks that reach districts in many states in the same year.
Benjamini-Hochberg q-values are computed from the state-clustered p-values.

Finance results, including the District Cost Database funding gap, are in 2020 dollars.
Steps 11, 14 and 17 convert each year's current-dollar values with the BLS CPI-U annual
average (series CUUR0000SA0, U.S. city average, all items) using the factors in
`R/00_config.R`. Set `FINANCE_DOLLARS=nominal` to keep current-year dollars. Step 14 also
writes `Table_finance_sensitivity_2020_trimmed_nominal.csv`, which sets the main
estimates beside a version trimmed to each outcome's 1st-99th percentile and a nominal
dollar version.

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
`data/derived/coexposure_outputs_wang137` (and `coexposure_outputs_liumax` for the highest-cell
sensitivity). We chose Liu as the main product after comparing both
with EPA monitors in `R/qa_ozone_units.R`. Wang tracked daily monitor values well but caught
fewer than half of the days when a monitor exceeded 70 ppb.
Setting `DELETE_LIU_NC_AFTER_USE=1` deletes each Liu month once it is
extracted. Step 03 loads the 10 km smoke predictions into memory and needs
several GB of RAM.

## Data sources

Every reference below was checked against its DOI record or landing page on 2026-12-10.

- Childs, M. L., Li, J., Wen, J., Heft-Neal, S., Driscoll, A., Wang, S., Gould, C. F., Qiu, M., Burney, J. & Burke, M. (2022). Daily local-level estimates of ambient wildfire smoke PM2.5 for the contiguous US. *Environmental Science & Technology* 56, 13607-13621. https://doi.org/10.1021/acs.est.2c02934. We downloaded the daily 10 km predictions (2006-2023) and the 10 km grid from the Stanford ECHO Lab at https://www.stanfordecholab.com/wildfire_smoke.
- Childs, M., Martins, M., Wilson, A., Qiu, M., Heft-Neal, S. & Burke, M. (2025). Growing wildfire-derived PM2.5 across the contiguous U.S. and implications for air quality regulation. *EarthArXiv* preprint. https://doi.org/10.31223/X57H95 (the smoke data used here are the provider's version 2.0 beta)
- Hu, Y., Tian, C., Yue, X., Lei, Y., Cao, Y., Xu, R. & Guo, Y. (2025). Global high-resolution fire-sourced PM2.5 concentrations for 2000-2023. *Earth System Science Data* 17, 3741-3756. https://doi.org/10.5194/essd-17-3741-2025. Data on Zenodo at https://doi.org/10.5281/zenodo.15493914 (GFED version) and https://doi.org/10.5281/zenodo.15496596 (QFED version), CC BY 4.0. Smoke comparison only.
- Wilkins, J. & Connolly, R. (2024). Wildland fire PM2.5 modeled estimates for the US from 2008-2018. Dryad, version 3, CC0. https://doi.org/10.5061/dryad.sxksn03b3. Downloaded by hand, because Dryad refuses scripted downloads. Smoke comparison only.
- Qiu, M., Kelp, M., Heft-Neal, S., Jin, X., Gould, C. F., Tong, D. Q. & Burke, M. (2024). Evaluating chemical transport and machine learning models for wildfire smoke PM2.5: Implications for assessment of health impacts. *Environmental Science & Technology* 58, 22880-22893. https://doi.org/10.1021/acs.est.4c05922. Smoke comparison and station check only.
- NOAA NESDIS Office of Satellite and Product Operations. Hazard Mapping System Fire and Smoke Product, daily smoke shapefiles 2010-2023. https://www.ospo.noaa.gov/products/land/hms.html. Smoke comparison only.
- Hu, J. K., Trišović, A., Bakshi, A., Braun, D., Dominici, F. & Casey, J. A. (2025). Coexposure to extreme heat, wildfire burn zones, and wildfire smoke in the Western US from 2006 to 2020. *Science Advances* 11, eadq6453. https://doi.org/10.1126/sciadv.adq6453. Source of the heat and smoke day definitions and the smoke sensitivity analyses.
- Casey, J. A., Kioumourtzoglou, M.-A., Padula, A., González, D. J. X., Elser, H., Aguilera, R., et al. (2024). Measuring long-term exposure to wildfire PM2.5 in California: Time-varying inequities in environmental burden. *Proceedings of the National Academy of Sciences* 121, e2306729121. https://doi.org/10.1073/pnas.2306729121. Source of the five long-term smoke metrics.
- Wang, R., Shen, H., Zeng, C., Chen, J., Wang, Y. & Li, Y. (2025). A global land daily 10-km-resolution surface ozone dataset from 2013-2022. *Scientific Data* 12, 1710. https://doi.org/10.1038/s41597-025-05990-x. Data on Zenodo at https://doi.org/10.5281/zenodo.16683952.
- Liu, R., Chu, L., Deziel, N. C. & Chen, K. (2026). Four-decade (1980-2023) surface ozone concentrations across the contiguous United States: fine-resolution estimates and health implications. *Environmental Science & Technology* 60, 14292-14306. https://doi.org/10.1021/acs.est.5c16412. Data on Yale Dataverse at https://doi.org/10.60600/YU/M1WT9R.
- Knapp, K. R., Kruk, M. C., Levinson, D. H., Diamond, H. J. & Neumann, C. J. (2010). The International Best Track Archive for Climate Stewardship (IBTrACS). *Bulletin of the American Meteorological Society* 91, 363-376. https://doi.org/10.1175/2009BAMS2755.1
- Delaporte, B., Ibanez, T., Keppel, G., Jullien, S., Menkes, C., Biton, A. & Arsouze, T. (2026). StormR: Analyzing the behaviour of wind generated by tropical storms and cyclones. R package version 0.3.0. https://doi.org/10.32614/CRAN.package.StormR
- PRISM Climate Group, Oregon State University. Daily 800 m maximum temperature, 2010-2023. https://prism.oregonstate.edu
- National Center for Education Statistics, Education Demographic and Geographic Estimates (EDGE). Composite school district boundaries, 2010-2023. https://nces.ed.gov/programs/edge/Geographic/DistrictBoundaries
- US Census Bureau Small Area Income and Poverty Estimates (SAIPE) and the Common Core of Data enrollment, directory and finance files, all accessed through the Urban Institute Education Data Portal and its `educationdata` R package. https://educationdata.urban.org
- US Census Bureau. 2020 cartographic boundary file of urban areas (cb_2020_us_ua20_500k). https://www2.census.gov/geo/tiger/GENZ2020/shp/
- Wilner, L., Piepmeier, L., Gordon, M., Steiger, B., Northrop, A., McBrien, H., Shea, B., Meltzer, G., Bedi, N., Blake, E., Benmarhnia, T., Braun, D. & Casey, J. (2025). Two and a half decades of United States wildfire burn zone disaster data, 2000-2025. *Scientific Data* 12, 1948. https://doi.org/10.1038/s41597-025-06226-8. Data on Harvard Dataverse at https://doi.org/10.7910/DVN/DWILBW.
- Colorado Department of Education, Statewide Facility Assessment school results (export received by email, April 2026) and statewide inventory of HVAC systems (export received by email, December 2026). Neither is a public download, and neither is in this repository.
- Baker, Bruce D., Di Carlo, Matthew, Srikanth, Ajay, and Weber, Mark A. 2026. School Finance Indicators Database: District Cost Database 2026 (6th Release). Washington, DC: Albert Shanker Institute. Retrieved from: http://www.schoolfinancedata.org. We use it for non-commercial research under its data use agreement. Please cite it as above. We use the 2026 6th release.

## Website

The companion site is the Shiny app in `app/`, which [app/README.md](app/README.md) describes.
`R/17_build_app_data.R` builds its data.
