# ============================================================
# run_all.R -- runs every step in order.
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_national_schools/R/run_all.R
# Run hazards_outcomes and hazards_outcomes_colorado first, because steps 12 to 16 read their files.
# A step is skipped only if its code, settings, input files (such as the daily hazard file) and the steps it reads from are
# unchanged since it ran. R/analysis_runner.R in SchoolDistricts explains DRY_RUN, FORCE, FORCE_STEPS, ONLY_STEPS and ADOPT_STEPS.
# HN_WORKERS sets the number of processes (default 5). Console output of each step goes to logs/.
# Step 17 (17_writeup_tables.R) is run by hand, because it reads the finished website data.
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
STEP_CODE_DIR <- file.path(path.expand(HN_DIR), "R")
source(here::here("R", "analysis_runner.R"))

CO_DIR <- path.expand(Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado"))
D <- function(...) file.path(DERIVED_DIR, ...); O <- function(...) file.path(OUT_DIR, ...)
ho <- function(...) file.path(path.expand(HO_DIR), ...)
ho_code <- function(...) ho("R", c("00_config.R", "functions.R", ...)); co_code <- file.path(CO_DIR, "R", c("00_config.R", "02b_campus_schoolyear_pm25.R", "04_models.R"))
files_in <- function(d) sort(list.files(d, full.names = TRUE, recursive = TRUE))
pm25 <- function(p) file.path(MAIN_DERIVED, "pm25", p, "district_daily.fst")
hn_step <- function(id, script, ..., helpers = character()) analysis_step(id, script, ..., helpers = c("functions.R", helpers))
extract <- function(id, prod, years, inputs) hn_step(id, "04_extract_points.R", deps = "03", args = prod, inputs = inputs,
                                                     outputs = D("daily", sprintf("%s_%d.rds", prod, years)), adoptable = TRUE)
ho_outputs <- ho("output", c("assoc_single_hazards.csv", "assoc_combinations.csv", "assoc_day_types.csv", "assoc_hazard_counts.csv",
                             "mixture_qgcomp.csv", "mixture_qgcomp_weights.csv", "placebo_lead.csv", "leave_one_state_out_summary.csv", "poverty_split.csv"))
ho_panels <- ho("data", "derived", c("panel_absence_district_sy.fst", "panel_scores_district_sy.fst", "district_schoolyear_hazards.fst"))
co_data <- file.path(CO_DIR, "data", "derived", c("campus_schoolyear_hazards.csv", "campus_buildings.csv", "school_campus_links.csv", "panel_cmas.csv", "panel_attendance.csv", "panel_crdc.csv"))
lea10_pm <- function(id, p) hn_step(id, "14_district_pm25_10pct.R", deps = "12", env = paste0("PRODUCT=", p), helpers = ho_code(),
                                    inputs = c(pm25(p), ho("output", sprintf("assoc_pm25_%s.csv", p)), ho_panels, PANEL_FST), outputs = O("lea10", "models", sprintf("assoc_pm25_%s.csv", p)))

run_analysis(list(
  hn_step("01", "01_download_ccd.R", outputs = file.path(RAW_DIR, "ccd", c(sprintf("directory_%d.csv", CCD_FALLS), sprintf("race_%d.csv", RACE_FALLS))), adoptable = TRUE),
  hn_step("02", "02_outcome_panel.R", deps = "01", inputs = c(files_in(CRDC_DIR), files_in(EDE_DIR), files_in(EDE_MANUAL_DIR)), outputs = c(D("outcome_kept.fst"), O("outcome_state_flags.csv"))),
  hn_step("03", "03_points.R", deps = "01", inputs = DISTRICT_RDATA, outputs = D(c("school_points.fst", "points.fst", "point_district.fst")), adoptable = TRUE),
  extract("04smoke", "smoke", 2010:2023, c(SMOKE_PRED_RDS, SMOKE_GRID_SHP)),
  extract("04burn", "burn", 2010:2023, WFBZ_GEOJSON),
  extract("04ozone", "ozone", 2010:2023, files_in(OZONE_LIU_DIR)),
  extract("04pm", "pm", 2017:2022, files_in(GHAP_DIR)),
  hn_step("05", "05_exposure_panel.R", deps = c("03", "04smoke", "04burn", "04ozone", "04pm"), inputs = c(DAILY_FST, PANEL_FST, files_in(PRISM_DISTRICT_DIR)),
          outputs = c(D("daily", sprintf("district_%d.rds", 2010:2023)), D("exposure_points_sy.fst"))),
  hn_step("06", "06_analysis_panel.R", deps = c("01", "02", "03", "05"), inputs = PANEL_FST, outputs = D(c("analysis_panel.fst", "main_years.csv"))),
  hn_step("07", "07_models.R", deps = c("02", "06"), outputs = O(c("main_tests.csv", "checks_all.csv", "leave_one_state_out.csv"))),
  hn_step("07b", "07b_pair_totals.R", deps = "06", outputs = O("pair_totals_checks.csv")),
  hn_step("08", "08_strata.R", deps = "06", outputs = O("strata_differences.csv")),
  hn_step("11", "11_download_edfacts_lea.R", outputs = file.path(RAW_DIR, "edfacts_lea", "download_log.csv"), adoptable = TRUE),
  hn_step("12", "12_district_outcome_10pct.R", deps = c("01", "11"), helpers = ho_code("03_build_panels.R"), inputs = c(ho_panels, PANEL_FST), outputs = D("lea10", c("panel_10pct.fst", "state_flags.rds"))),
  hn_step("13", "13_district_models_10pct.R", deps = "12", env = "MODE=new", helpers = ho_code("04_single_hazards.R", "05_combinations_counts.R", "06_mixture_qgcomp.R", "08_placebo_robustness.R"),
          inputs = c(ho_panels, ho_outputs, PANEL_FST), outputs = O("lea10", "models", c("assoc_single_hazards.csv", "assoc_hazard_counts.csv", "check_against_published.csv"))),
  lea10_pm("14us", "ushighpm25"), lea10_pm("14global", "globalhighpm25"),
  hn_step("15", "15_colorado_10pct.R", deps = "02", env = "MODE=new", helpers = co_code, inputs = co_data, outputs = O("lea10", "colorado", "Table_CO_school_hazard_models_long.csv")),
  hn_step("16", "16_extra_checks_10pct.R", deps = c("12", "15"), helpers = ho_code(), inputs = c(ho_panels, co_data, PANEL_FST), outputs = O("lea10", c("models/absence_sensitivity.csv", "colorado/modifier_year_check.csv"))),
  hn_step("10", "10_provenance.R", deps = c("01", "03", "05"), inputs = DAILY_FST, outputs = O("sources.csv"))))
