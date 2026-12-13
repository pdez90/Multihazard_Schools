# ============================================================
# run_all.R  --  rebuild the whole pipeline in order.
#
#   renv::restore()
#   source("run_all.R")              # or: Rscript run_all.R
#
# Each step is skipped when its key output already exists, so the pipeline
# can be stopped and resumed. PRISM (step 02) also resumes month by month.
# Force a step by deleting its output, or with FORCE_STEPS="03,08" in the env.
# Each script runs in a fresh R process (Rscript) so steps cannot leak objects
# into each other, and each writes its log to logs/<script>.log.
# ============================================================

source(here::here("R", "00_config.R"))

prism_complete <- function() {
  months <- format(seq(as.Date("2010-01-01"), as.Date("2023-12-01"), by = "month"), "%Y-%m")
  files <- file.path(PRISM_OUT_DIR, paste0("prism_", substr(months, 1, 4)), "monthly_csv",
                     paste0("district_prism_daily_", months, ".csv"))
  all(file.exists(files))
}

steps <- list(
  list(id = "01",  script = "01_district_panel.R",       done = function() file.exists(DISTRICT_PANEL_RDATA)),
  list(id = "02",  script = "02_prism_heat.R",           done = prism_complete),
  list(id = "03",  script = "03_smoke.R",                done = function() file.exists(file.path(DERIVED_DIR, "district_smoke_annual.RData"))),
  list(id = "04",  script = "04_tropical_cyclones.R",    done = function() file.exists(file.path(TC_OUT_DIR, "district_tc_stormr_outputs.RData"))),
  list(id = "05a", script = "05a_ozone_wang.R",          done = function() file.exists(file.path(DERIVED_DIR, "district_year_ozone_mean.RData"))),
  list(id = "05b", script = "05b_ozone_liu.R",           done = function() length(list.files(file.path(DERIVED_DIR, "ozone_liu_monthly_done"), "\\.done$")) == 12 * length(OZONE_LIU_YEARS)),
  list(id = "06",  script = "06_enrollment_race.R",      done = function() file.exists(file.path(DERIVED_DIR, "educationdata_enrollment_race_2010_2023.RData"))),
  list(id = "07",  script = "07_finance.R",              done = function() file.exists(file.path(DERIVED_DIR, "educationdata_big_revenue_panel_2010_2020_analytic.RData"))),
  list(id = "08",  script = "08_coexposure.R",           done = function() file.exists(file.path(COEXP_DIR, "district_year_hazard_combo_counts_2010_2023.RData"))),
  list(id = "09",  script = "09_urbanicity_density.R",   done = function() file.exists(file.path(COEXP_DIR, "district_year_hazard_combo_counts_2010_2023_urban_density.RData"))),
  list(id = "09b", script = "09b_spatial_coverage_check.R", done = function() file.exists(file.path(COEXP_DIR, "rigorous_state_territory_coverage_check", "state_panel_coverage_rigorous.csv"))),
  list(id = "10",  script = "10_merge_analytic_panel.R", done = function() file.exists(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.RData"))),
  # analysis steps are cheap relative to the builds above and always rerun
  list(id = "11",  script = "11_descriptives_figures.R", done = function() FALSE),
  list(id = "12",  script = "12_race_disparities.R",     done = function() FALSE),
  list(id = "13",  script = "13_state_case_studies.R",   done = function() FALSE),  # runs 13a, 13d and the campus SI 13e-13i (13b, 13c only with INCLUDE_MD_FL=1)
  list(id = "14",  script = "14_national_finance.R",     done = function() FALSE),
  list(id = "15",  script = "15_reviewer_analyses.R",    done = function() FALSE)
)

force <- trimws(strsplit(Sys.getenv("FORCE_STEPS", ""), ",")[[1]])
only  <- trimws(strsplit(Sys.getenv("ONLY_STEPS", ""), ",")[[1]])

for (s in steps) {
  if (length(only) && !(s$id %in% only)) next
  if (!(s$id %in% force) && isTRUE(s$done())) {
    message(sprintf("[%s] %s: output exists, skipping", s$id, s$script))
    next
  }
  # Each sensitivity setting gets its own log name, so sensitivity runs do not overwrite the main logs.
  log_sfx <- paste0(switch(OZONE_MAIN, liu = "", liumax = "_liumax", wang = "_wang137"),
                    if (ANALYSIS_WINDOW != "main") paste0("_", ANALYSIS_WINDOW) else "",
                    if (SMOKE_MAIN != "gt0") paste0("_smoke", SMOKE_MAIN) else "",
                    if (COEXP_DAYS > 1) paste0("_window", COEXP_DAYS, "day") else "")
  log_file <- file.path(LOG_DIR, sub("\\.R$", paste0(log_sfx, ".log"), s$script))
  message(sprintf("[%s] %s: running (log: %s)", s$id, s$script, log_file))
  t0 <- Sys.time()
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    shQuote(here::here("R", s$script)),
    stdout = log_file, stderr = log_file
  )
  message(sprintf("[%s] finished in %.1f min, exit status %s",
                  s$id, as.numeric(difftime(Sys.time(), t0, units = "mins")), status))
  if (status != 0) stop("Step ", s$id, " failed; see ", log_file, call. = FALSE)
}

message("run_all.R complete.")
