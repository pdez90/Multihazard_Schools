# ============================================================
# run_all.R -- runs the whole hazards-outcomes analysis in order.
#
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_outcomes/R/run_all.R
#
# Run it from the SchoolDistricts folder so that R uses that project's renv library.
# A step is skipped only if its code, settings, input files (such as the daily hazard file) and the steps it reads from are
# unchanged since it ran. R/analysis_runner.R in SchoolDistricts explains DRY_RUN, FORCE, FORCE_STEPS, ONLY_STEPS and ADOPT_STEPS.
# Console output goes to logs/.
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
need <- c("data.table", "fst", "fixest", "educationdata")
miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) stop("Missing R packages: ", paste(miss, collapse = ", "),
                       ". Run this from ~/Downloads/SchoolDistricts (renv), or install them.", call. = FALSE)
STEP_CODE_DIR <- file.path(path.expand(HO_DIR), "R")
source(here::here("R", "analysis_runner.R"))

D <- function(...) file.path(DERIVED_DIR, ...); O <- function(...) file.path(OUT_DIR, ...)
ho_step <- function(id, script, ...) analysis_step(id, script, ..., helpers = "functions.R")
PM25_FILES <- file.path(Sys.getenv("PM25_DIR", file.path(MAIN_REPO, "data", "derived", "pm25")), c("ushighpm25", "globalhighpm25"), "district_daily.fst")
data_steps <- c("01", "02", "03")
run_analysis(list(
  ho_step("01", "01_schoolyear_hazards.R", inputs = c(DAILY_FST, PANEL_FST), outputs = D("district_schoolyear_hazards.fst")),
  ho_step("02", "02_download_outcomes.R", outputs = file.path(RAW_DIR, "crdc", sprintf("crdc_enrollment_%d.csv", CRDC_YEARS)), adoptable = TRUE),
  ho_step("03", "03_build_panels.R", deps = c("01", "02"), inputs = PANEL_FST,
          outputs = D(c("panel_absence_district_sy.fst", "panel_scores_district_sy.fst", "crdc_school_chronic_absence.fst"))),
  ho_step("04", "04_single_hazards.R", deps = data_steps, outputs = O("assoc_single_hazards.csv")),
  ho_step("05", "05_combinations_counts.R", deps = data_steps, outputs = O(c("assoc_combinations.csv", "assoc_day_types.csv", "assoc_hazard_counts.csv"))),
  ho_step("06", "06_mixture_qgcomp.R", deps = data_steps, outputs = O(c("mixture_qgcomp.csv", "mixture_qgcomp_weights.csv"))),
  ho_step("07", "07_school_absence_check.R", deps = data_steps, outputs = O("school_level_absence_check.csv")),
  ho_step("08", "08_placebo_robustness.R", deps = data_steps, inputs = PANEL_FST,
          outputs = O(c("placebo_lead.csv", "leave_one_state_out.csv", "leave_one_state_out_summary.csv", "poverty_split.csv"))),
  ho_step("09", "09_pm25.R", deps = data_steps, inputs = PM25_FILES, outputs = O("assoc_pm25.csv")),
  ho_step("10", "10_ozone_confounding.R", deps = c(data_steps, "09"), inputs = DAILY_FST, outputs = O(c("ozone_by_season.csv", "ozone_by_locale.csv", "ozone_copollutant.csv")))))
cat("\nResults are in ", OUT_DIR, "\n", sep = "")
