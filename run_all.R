# ============================================================
# run_all.R  --  rebuild the whole pipeline in order.
#
#   renv::restore()
#   source("run_all.R")              # or: Rscript run_all.R
#
# A step is skipped only when it is up to date: its outputs passed their check when they were made, and since then neither
# its code, its settings, its raw inputs nor any step it reads from has changed (R/pipeline_state.R). Rebuilding one step
# therefore also rebuilds every later step that uses it. PRISM (02) and Liu ozone (05b) resume month by month.
#   DRY_RUN=1            only say which steps would run, and why
#   FORCE_STEPS="03,08"  rebuild these steps and everything that uses them
#   ADOPT_STEPS="02,05b" keep these outputs although nothing records how they were made (not possible for the storm steps)
#   ONLY_STEPS="11,12"   run only these steps; stops if a step they read from is out of date
# Each script runs in a fresh R process (Rscript) so steps cannot leak objects
# into each other, and each writes its log to logs/<script>.log.
# ============================================================

source(here::here("R", "00_config.R"))

source(here::here("R", "pipeline_state.R"))
source(here::here("R", "model_helpers.R"))
suppressPackageStartupMessages(library(data.table))

COMBO_FST <- file.path(COEXP_DIR, "district_year_hazard_combo_counts_2010_2023.fst")
DENSITY_FST <- file.path(COEXP_DIR, "district_year_hazard_combo_counts_2010_2023_urban_density.fst")
PANEL_FST <- file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst")
derived <- function(...) file.path(DERIVED_DIR, ...)
steps <- list(
  new_step("01",  "01_district_panel.R", outputs = DISTRICT_PANEL_RDATA),
  new_step("02",  "02_prism_heat.R", deps = "01", outputs = prism_month_files(), check = check_prism),
  new_step("02b", "02b_prism_final_day.R", deps = "01", outputs = PRISM_FINAL_CSV,
           check = function() check_daily(fread(PRISM_FINAL_CSV, colClasses = list(character = "join_id")), PRISM_FINAL_LABEL, "tmax_daily", "PRISM final day")),
  new_step("03",  "03_smoke.R", deps = "01", outputs = derived("district_smoke_annual.RData"), inputs = c(SMOKE_GRID_SHP, SMOKE_PRED_RDS)),
  new_step("04",  "04_tropical_cyclones.R", deps = "01", helpers = "storm_helpers.R", outputs = file.path(TC_OUT_DIR, c("district_tc_stormr_outputs.RData", "district_tc_storm_exposure_stormr.csv", "stormr_model_log.csv")), adoptable = FALSE,
           check = function() check_storm_models(file.path(TC_OUT_DIR, "stormr_model_log.csv"), file.path(TC_OUT_DIR, "district_tc_storm_exposure_stormr.csv"))),
  new_step("04b", "04b_storm_days.R", deps = c("01", "04"), helpers = "storm_helpers.R", outputs = file.path(TC_OUT_DIR, "storm_days_hourly.csv"), adoptable = FALSE,
           config = list(STORM_STRENGTH_RULE, STORM_DATE_ZONE), check = function() check_storm_days(file.path(TC_OUT_DIR, "storm_days_hourly.csv"), STORM_STRENGTH_RULE)),
  new_step("05a", "05a_ozone_wang.R", deps = "01", outputs = derived("district_year_ozone_mean.RData")),
  new_step("05b", "05b_ozone_liu.R", deps = "01", outputs = derived("district_ozone_liu_daily_mean.csv"), check = check_ozone_liu),
  new_step("06",  "06_enrollment_race.R", helpers = "enrollment_helpers.R", outputs = derived("educationdata_enrollment_race_2010_2023.RData")),
  new_step("07",  "07_finance.R", helpers = "enrollment_helpers.R", outputs = derived("educationdata_big_revenue_panel_2010_2020_analytic.RData")),
  new_step("08",  "08_coexposure.R", deps = c("01", "02", "02b", "03", "04", "04b", if (OZONE_MAIN == "liu") "05b", if (OZONE_MAIN == "wang") "05a"),
           helpers = "coexposure_helpers.R", outputs = COMBO_FST, inputs = c(WFBZ_GEOJSON, if (OZONE_MAIN == "liumax") OZONE_DAILY_CSV),
           config = list(OZONE_MAIN, OZONE_THRESHOLD_UGM3, SMOKE_MAIN, COEXP_DAYS), check = function() check_district_year(COMBO_FST), shared = FALSE),
  new_step("09",  "09_urbanicity_density.R", deps = c("01", "08"), outputs = DENSITY_FST, check = function() check_district_year(DENSITY_FST), shared = FALSE),
  new_step("09b", "09b_spatial_coverage_check.R", deps = "09", shared = FALSE,
           outputs = file.path(COEXP_DIR, "rigorous_state_territory_coverage_check", "state_panel_coverage_rigorous.csv")),
  new_step("10",  "10_merge_analytic_panel.R", deps = c("06", "07", "09"), outputs = PANEL_FST, check = function() check_district_year(PANEL_FST), shared = FALSE),
  # analysis steps are cheap relative to the builds above and always rerun
  new_step("11",  "11_descriptives_figures.R", deps = "10", always = TRUE),
  new_step("12",  "12_race_disparities.R", deps = "10", always = TRUE),
  new_step("13",  "13_state_case_studies.R", deps = "10", always = TRUE),   # runs 13a, 13d and the campus SI 13e-13i
  new_step("14",  "14_national_finance.R", deps = "10", always = TRUE),
  new_step("15",  "15_supplementary_analyses.R", deps = "10", always = TRUE)
)
names(steps) <- vapply(steps, `[[`, "", "id")

env_list <- function(x) { v <- trimws(strsplit(Sys.getenv(x, ""), ",")[[1]]); if (length(setdiff(v, names(steps)))) stop(x, " names an unknown step: ", paste(setdiff(v, names(steps)), collapse = ", ")); v }
force <- env_list("FORCE_STEPS"); only <- env_list("ONLY_STEPS"); adopt <- env_list("ADOPT_STEPS")
dry_run <- Sys.getenv("DRY_RUN") == "1"
started <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

# Each script runs in its own R process. Each sensitivity setting gets its own log name.
run_script <- function(s, env) {
  log_sfx <- paste0(switch(OZONE_MAIN, liu = "", liumax = "_liumax", wang = "_wang137"),
                    if (ANALYSIS_WINDOW != "main") paste0("_", ANALYSIS_WINDOW) else "",
                    if (SMOKE_MAIN != "gt0") paste0("_smoke", SMOKE_MAIN) else "",
                    if (COEXP_DAYS > 1) paste0("_window", COEXP_DAYS, "day") else "")
  log_file <- file.path(LOG_DIR, sub("\\.R$", paste0(log_sfx, ".log"), s$script))
  message("  log: ", log_file)
  status <- system2(file.path(R.home("bin"), "Rscript"), shQuote(here::here("R", s$script)), stdout = log_file, stderr = log_file, env = env)
  if (status != 0) stop("Step ", s$id, " failed; see ", log_file, call. = FALSE)
}
run_steps(steps, force, only, dry_run, run_script, adopt)

if (file.exists(MODEL_FAILURE_LOG)) {
  mf <- fread(MODEL_FAILURE_LOG, colClasses = "character")[time >= started]
  if (nrow(mf)) { message("Model problems in this run (", MODEL_FAILURE_LOG, "):"); print(mf[, .N, by = .(script, problem)]) }
}

message("run_all.R complete.")
