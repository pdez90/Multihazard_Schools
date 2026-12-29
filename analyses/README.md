# Follow-on analyses

These folders hold the code for analyses that build on the main district panel. The main pipeline in the top-level `R/` folder must run first, because most of these scripts read the daily district file it writes. This repository holds code only, so the data, results and manuscripts are not here.

| Folder | What the code does |
|---|---|
| `hazards_outcomes` | Links hazards in each school year to district test scores and chronic absence |
| `hazards_national_schools` | Repeats the chronic absence analysis for individual schools, and for districts using the 10% definition only |
| `hazards_compound_scores` | Tests whether days with both heat and smoke go with lower test scores |
| `hazards_storm_closures` | Links tropical storms to school closures and scores |
| `hazards_attendance` | Daily school attendance and hazards in New York City and Rhode Island, including school calendar checks and a replication of Lim et al. (2026, https://doi.org/10.1016/j.envint.2026.110299) |
| `hazards_calendar_paper` | Draws the national figures for the school calendar analysis |
| `hazards_outcomes_colorado` | Colorado schools through 2022-23, with building and HVAC data |
| `hazards_outcomes_colorado_2023on` | Colorado schools from 2023-24 onward |

## Running the code

Each script finds its folders through environment variables. If you do not set them, the scripts look in `~/Downloads`. To run from a clone, set the variables first and start R from the repository root so that it uses the packages pinned in `renv.lock`.

```sh
export MAIN_REPO="$PWD"
export HO_DIR="$PWD/analyses/hazards_outcomes"
export HN_DIR="$PWD/analyses/hazards_national_schools"
export HCS_DIR="$PWD/analyses/hazards_compound_scores"
export SC_DIR="$PWD/analyses/hazards_storm_closures"
export HA_DIR="$PWD/analyses/hazards_attendance"
export HCP_DIR="$PWD/analyses/hazards_calendar_paper"
export CO_DIR="$PWD/analyses/hazards_outcomes_colorado"

Rscript analyses/hazards_outcomes/R/run_all.R
```

Run `hazards_outcomes` first, then `hazards_outcomes_colorado`, `hazards_national_schools` and `hazards_storm_closures`, because the later ones read files of the earlier ones. In `hazards_outcomes`, `hazards_national_schools` and `hazards_storm_closures`, a step runs again when its code, its settings or an input file has changed, for example the daily hazard file (`R/analysis_runner.R`). `DRY_RUN=1` shows what would run.

`hazards_attendance` reads daily hazard files of the main pipeline, the district boundaries and the raw smoke, ozone and PM2.5 files, so run the main pipeline first. `ONLY_STEPS` checks only the inputs of the chosen steps. Its lag models need the package `dlnm`, and its downloads need `httr2`; both are in `renv.lock`. Two optional checks compare results with the packages `gnm` and `qgcomp`, which are not pinned.

For `hazards_outcomes_colorado_2023on`, set `CO2_DIR` to its folder and `STATE_FACILITIES_DIR` to the folder with the Colorado Department of Education facility files. Those files came by email and are not in this repository. A daily smoke mean needs at least 6 of its 8 hours, and a school's yearly smoke counts need smoke on at least 75% of days.
