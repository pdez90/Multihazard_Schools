# ============================================================
# run_all.R -- cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_storm_closures/R/run_all.R
# Run hazards_outcomes and hazards_national_schools first, because this reads their downloads (SEDA test scores and the CCD directory).
# A step is skipped only if its code, settings, input files (such as the storm tables) and the steps it reads from are
# unchanged since it ran. R/analysis_runner.R in SchoolDistricts explains DRY_RUN, FORCE, FORCE_STEPS, ONLY_STEPS and ADOPT_STEPS.
# SC_WORKERS sets the number of processes (default 5).
# ============================================================
source(file.path(Sys.getenv("SC_DIR", "~/Downloads/hazards_storm_closures"), "R", "00_config.R"))
STEP_CODE_DIR <- file.path(path.expand(SC_DIR), "R")
source(here::here("R", "analysis_runner.R"))

D <- function(...) file.path(DERIVED_DIR, ...); O <- function(...) file.path(OUT_DIR, ...)
sc_step <- function(id, script, ...) analysis_step(id, script, ...)
CCD_CSV <- file.path(CCD_DIR, "schools_ccd_directory.csv")
run_analysis(list(
  sc_step("01", "01_download.R", outputs = c(CDC_CSV, CDC_META, file.path(RAW_DIR, "cdc", "sources.csv")), adoptable = TRUE),
  sc_step("02", "02_closures.R", deps = "01", inputs = c(CCD_CSV, PANEL_FST), outputs = D(c("closures.fst", "ccd_districts.fst", "holidays.rds"))),
  sc_step("03", "03_events.R", deps = "02", inputs = c(DAILY_FST, TC_CSV, PANEL_FST), outputs = c(D("district_events.fst"), O("closure_storm_links.csv"))),
  sc_step("04", "04_describe.R", deps = c("02", "03"), outputs = O("closures_by_cause.csv")),
  sc_step("05", "05_closure_models.R", deps = c("02", "03"), inputs = PANEL_FST, outputs = c(D("district_events_groups.fst"), O(c("closure_main.csv", "closure_rates_by_group.csv")))),
  sc_step("06", "06_scores.R", deps = "05", inputs = SEDA_CSV, outputs = O(c("scores_all.csv", "scores_leave_one_out.csv"))),
  sc_step("07", "07_provenance.R", deps = c("01", "03"), inputs = c(CCD_CSV, DAILY_FST, TC_CSV, PANEL_FST, SEDA_CSV), outputs = O("sources.csv"))))
