# ============================================================
# 00_config.R -- paths and settings for the hazards-outcomes analysis.
#
# Run every script from the SchoolDistricts repository root so that its renv library
# (fixest 0.14.2, data.table, fst, educationdata, readxl) is used:
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_outcomes/R/run_all.R
#
# Inputs from the main pipeline (main run: Liu ozone >= 70 ppb, smoke day = smoke PM2.5 > 0):
#   data/derived/coexposure_outputs_liu/district_day_2010_2023_hazards_coexposures.fst
#   data/derived/coexposure_outputs_liu/final_analytic_panel/district_year_final_analytic_panel_directory_dcd.fst
# Outcome downloads and everything this analysis writes go under HO_DIR.
# ============================================================
suppressPackageStartupMessages({ library(data.table) })

MAIN_REPO <- Sys.getenv("MAIN_REPO", normalizePath("~/Downloads/SchoolDistricts", mustWork = FALSE))
HO_DIR    <- Sys.getenv("HO_DIR",    normalizePath("~/Downloads/hazards_outcomes", mustWork = FALSE))

COEXP_DIR   <- file.path(MAIN_REPO, "data", "derived", "coexposure_outputs_liu")
DAILY_FST   <- Sys.getenv("DAILY_FST", file.path(COEXP_DIR, "district_day_2010_2023_hazards_coexposures.fst"))
PANEL_FST   <- file.path(COEXP_DIR, "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")

RAW_DIR     <- file.path(HO_DIR, "data", "raw")        # downloaded outcome files
DERIVED_DIR <- file.path(HO_DIR, "data", "derived")    # school-year hazards, panels
OUT_DIR     <- file.path(HO_DIR, "output")             # model results
LOG_DIR     <- file.path(HO_DIR, "logs")
for (d in c(RAW_DIR, DERIVED_DIR, OUT_DIR, LOG_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# Complete school years in the daily hazard panel (calendar 2010-2023): school year t runs
# 1 July (t-1) to 30 June t and is labelled by its spring year t.
SY_RANGE <- 2011:2023

# The five primary hazards (daily 0/1 columns in the daily file) and the names used here.
HAZARDS <- c(heat  = "heat_eh_paper",
             smoke = "smoke_gt0",
             ozone = "ozone_ge140_ugm3",        # >= 137.2 ug/m3 = 70 ppb (column name kept from the main run)
             storm = "tc_storm_or_hurricane",
             burn  = "wildfire_burn_any")
HAZARD_LABELS <- c(heat = "Extreme heat", smoke = "Smoke (any smoke PM2.5)", ozone = "Ozone (MDA8 >= 70 ppb)",
                   storm = "Tropical storm or hurricane", burn = "Wildfire burn zone")

# Reporting unit (days) for each exposure: per 10 days for common exposures, per day for rare ones.
# A combination or count variable gets the unit given here or, if absent, 1.
PER_DAYS <- c(heat = 10, smoke = 10, smoke_gt5 = 10, ozone = 10, storm = 1, burn = 1,
              exactly_1 = 10, exactly_2 = 10, atleast_2 = 10, atleast_3 = 1, any_hazard = 10,
              heat_smoke = 1, heat_ozone = 1, smoke_ozone = 1)

# SEDA 2025.2 (Reardon et al. 2026), used under the SEDA data use agreement (accepted 2026-12-14).
SEDA_BASE  <- "https://stacks.stanford.edu/file/np279jm6134"
SEDA_FILES <- c("seda_admindist_annualsub_cs_2025.2.csv", "seda_codebook_admindist_2025.2.xlsx",
                "SEDA_documentation_2025.2.pdf")
# ED Data Express chronic absenteeism (EDFacts FS195 / DG814, DG814PCT), November 2024 release.
EDE_ZIPS <- c(SY2021 = "https://eddataexpress.ed.gov/sites/default/files/2024-11/SY2021%20Chronic%20Absenteeism%20EDE%2011.12.24.zip",
              SY2122 = "https://eddataexpress.ed.gov/sites/default/files/2024-11/SY2122%20Chronic%20Absenteeism%20EDE%20110724.zip",
              SY2223 = "https://eddataexpress.ed.gov/sites/default/files/2024-11/SY2223%20Chronic%20Absenteeism%20EDE%20110724.zip")
# CRDC years (Urban Institute coding: fall of the school year, 2013 = 2013-14).
CRDC_YEARS <- c(2013, 2015, 2017)

say <- function(..., log = NULL) {
  msg <- paste0(...)
  cat(msg, "\n")
  if (!is.null(log)) cat(msg, "\n", file = log, append = TRUE)
}
