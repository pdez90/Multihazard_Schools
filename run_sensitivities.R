# ============================================================
# run_sensitivities.R
# Runs every sensitivity analysis and the steps that compare and publish the results, after
# run_all.R has built the main analysis. Like run_all.R, each script runs in a fresh R
# process, and each run of run_all.R skips the builds that are up to date (R/pipeline_state.R). The settings share steps
# 01-07, so a rebuilt shared step also rebuilds the co-exposure panel of every setting. The run stops at the start if the
# main analysis is out of date.
#
#   source("run_all.R")            # main analysis (Liu ozone, smoke > 0, same-day co-exposure)
#   source("run_sensitivities.R")  # everything below
#
# Set SKIP_DOWNLOADS=1 to skip downloading the alternative smoke and PM2.5 products. The Wilkins and
# Connolly (2024) files must be downloaded by hand (see data/raw/README.md). Without them the
# smoke comparison runs with the other products.
# ============================================================

source(here::here("R", "00_config.R"))

rscript <- file.path(R.home("bin"), "Rscript")
run <- function(label, script, args = character(), env = character()) {
  log_file <- file.path(LOG_DIR, paste0("sens_", label, ".log"))
  message(sprintf("[%s] %s %s: running (log: %s)", label, script, paste(args, collapse = " "), log_file))
  t0 <- Sys.time()
  status <- system2(rscript, c(shQuote(here::here(script)), args), env = env, stdout = log_file, stderr = log_file)
  message(sprintf("[%s] finished in %.1f min, exit status %s", label, as.numeric(difftime(Sys.time(), t0, units = "mins")), status))
  if (status != 0) stop("Step ", label, " failed; see ", log_file, call. = FALSE)
}

started <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
main_state <- system2(rscript, shQuote(here::here("run_all.R")), env = "DRY_RUN=1", stdout = TRUE, stderr = TRUE)
late <- grep("would run", grep("always run", main_state, invert = TRUE, value = TRUE), value = TRUE)
if (length(late)) stop("The main analysis is out of date. Run run_all.R first.\n", paste(late, collapse = "\n"), call. = FALSE)

# ---------------- Alternative builds of steps 08-15 ----------------
# Each writes to its own folder under data/derived (see R/00_config.R).
# The two ozone runs stop before step 15. Step 15 reads their panels itself (section A),
# and running it under another ozone setting would overwrite the main tables in output/revision.
OZONE_RUN_STEPS <- "ONLY_STEPS=01,02,02b,03,04,05a,05b,06,07,08,09,09b,10,11,12,13,14"
run("ozone_wang",   "run_all.R", env = c("OZONE_MAIN=wang", OZONE_RUN_STEPS))     # Wang et al. ozone, 2013-2022
run("ozone_liu_max_cells", "R/05b_ozone_liu.R", env = "OZONE_LIU_STAT=max")       # each district's highest Liu cell
run("ozone_liumax", "run_all.R", env = c("OZONE_MAIN=liumax", OZONE_RUN_STEPS))   # Liu et al. ozone, highest cell
run("window_2013_2022", "run_all.R", env = c("ANALYSIS_WINDOW=2013_2022", "ONLY_STEPS=11,12,13,14,15"))
run("smoke_gt5",    "run_all.R", env = "SMOKE_MAIN=gt5")       # smoke day above 5 ug/m3
run("window2day",   "run_all.R", env = "COEXP_DAYS=2")         # hazards on the same or adjacent days

# Section A of step 15 compares the ozone products, so it runs again now that their panels are new
run("15_after_ozone", "run_all.R", env = "ONLY_STEPS=15")

# ---------------- Smoke analyses ----------------
run("03b", "R/03b_smoke_metrics.R")                  # Casey et al. (2024) smoke metrics
run("15b", "R/15b_smoke_threshold_sensitivity.R")    # smoke > 5 and 2-day window beside the main run
run("15c", "R/15c_smoke_metrics_casey.R")
run("03c", "R/03c_smoke_allocation_check.R")         # centroid cell vs area-weighted vs highest cell
if (Sys.getenv("SKIP_DOWNLOADS") != "1") run("download_smoke_alt", "R/download_smoke_alt.R", c("qiu", "hms", "hu_gfed", "hu_qfed"))
run("03d", "R/03d_smoke_alt_products.R", c("childs", "qiu", "wilkins", "hms", "hu_gfed", "hu_qfed", "metrics"))
run("03e", "R/03e_smoke_station_validation.R")
run("15d", "R/15d_smoke_alt_comparison.R")

# ---------------- Daily total PM2.5 (EPA 35 and WHO 15 ug/m3 days) ----------------
# R/download_pm25.R fetches USHighPM2.5, NACR 1.0 and EPA AQS PM2.5 (about 18 GB).
# R/download_globalhighpm25.R fetches and crops GlobalHighPM2.5 (about 490 GB, a day or more).
# Each 03f run handles one year at a time and skips finished years.
if (Sys.getenv("SKIP_DOWNLOADS") != "1") {
  run("download_pm25", "R/download_pm25.R")
  run("download_globalhighpm25", "R/download_globalhighpm25.R")
}
for (p in c("nacr", "ushighpm25", "globalhighpm25")) run(paste0("03f_", p), "R/03f_pm25_products.R", env = paste0("PM25_PRODUCT=", p))
run("15e", "R/15e_pm25_products.R")

# ---------------- Further sensitivity analyses ----------------
run("15f", "R/15f_coexposure_seasonal.R")           # co-occurrence beyond chance, with seasonality removed
run("15g", "R/15g_school_year_windows.R")           # hazard days over school-year months
run("15k", "R/15k_finance_robustness.R")            # finance results across fixed effects and without 2012
run("15l", "R/15l_sep_may_district_file.R")          # September-May counts per district-year, for the site
run("15m", "R/15m_school_calendar_figure.R")         # school calendar figure (main text)
run("15n", "R/15n_finance_between_within_inference.R")  # Mundlak finance, county + state-by-year FE, alternative standard errors, trend inference
run("15y", "R/15y_finance_validation.R")               # finance on common periods and balanced panels, and with district fixed effects
run("15o", "R/15o_coexposure_excess.R")                # absolute co-exposure excess, most exposed districts, 3+ share by year
run("15p", "R/15p_scale_checks.R")                     # school-year smoke trend, between-county shares, bootstrap ratio intervals
run("15q", "R/15q_calendar_window_sensitivity.R")      # school-year windows and single months, relative and Poisson disparities, paired state bootstrap, county splits
run("15r", "R/15r_county_scale.R")                     # counties with several districts, within-county variance, districts per smoke grid cell
run("15s", "R/15s_finance_scale_influence.R")          # finance estimates scaled to long-run exposure differences and stability checks
run("15t", "R/15t_calendar_window_figures.R")          # school calendar figures from 15q
run("15u", "R/15u_planning_numbers.R")                 # districts and students above smoke and PM2.5 day thresholds in school months, and smoke by Colorado campus system
run("15h", "R/15h_disparity_widening.R")            # widening gaps with state-by-year FE, year-by-year gaps, attenuation within counties
run("15z", "R/15z_main_text_figures.R")              # main-text Figures 2, 3 and 4, from the outputs of 11, 15h and 15t
run("15i", "R/15i_smoke_vs_pm25.R")                 # smoke and total PM2.5 days over the same 2010-2020 district-years
run("15j", "R/15j_ozone_agreement.R")               # agreement of the two ozone products across districts and over time
run("13j", "R/13j_colorado_cooling_heat_trends.R")  # Colorado heat trends by campus cooling (local outputs only)

# ---------------- Comparison tables and the app ----------------
run("18", "R/18_trend_windows.R")
run("19", "R/19_heat_baseline_check.R")
run("26", "R/26_storm_rule_checks.R")              # storm strength, time zone, wind threshold and post-tropical status
run("qa_ozone_units", "R/qa_ozone_units.R")          # EPA monitor checks shown on the app's ozone page
run("17", "R/17_build_app_data.R")
run("21", "R/21_build_overlap_app_data.R")           # overlap.rds, which the app needs to start
if (dir.exists(file.path(DERIVED_DIR, "validation", "naaqs"))) run("22", "R/22_build_validation_app_data.R") else message("App data: validation.rds not built (run 15v, 15w and 15x first); the app leaves that page out")
ho <- Sys.getenv("HO_OUT", file.path("..", "hazards_national_schools", "output", "lea10", "models"))
if (dir.exists(ho)) run("20", "R/20_build_outcomes_app_data.R") else message("App data: outcomes.rds not built (no results in ", ho, "); the app leaves that page out")
need <- file.path("app", "data", c("districts.rds", "trends.rds", "disparities.rds", "finance.rds", "states_models.rds", "ozone.rds", "overlap.rds"))
if (!all(file.exists(need))) stop("The app cannot start without ", paste(need[!file.exists(need)], collapse = ", "))
log <- file.path(LOG_DIR, "model_failures.csv")
if (file.exists(log)) {
  mf <- utils::read.csv(log, colClasses = "character"); mf <- mf[mf$time >= started, ]
  if (nrow(mf)) { message("Model problems in this run (", log, "):"); print(table(mf$script, mf$problem)) }
}
message("run_sensitivities.R complete.")
