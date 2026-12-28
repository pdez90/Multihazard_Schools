# ============================================================
# 00_config.R -- paths and settings for the Colorado school-level hazards analysis.
#
# Question: within Colorado schools, are years with more hazard days (heat, smoke, ozone,
# wildfire burn zones, and their co-occurrence) followed by lower test scores and attendance,
# and is the association stronger in buildings with little or no cooling or in worse condition?
#
# Exposure is measured at each school's own location (not the district average), using the
# campus-point daily files that the main pipeline already built for the Colorado HVAC
# supplement (SchoolDistricts R/13e-13h):
#   data/derived/prism_co_campus_points/campus_tmax_YYYY-MM.csv     PRISM 800 m daily tmax
#       (dates are PRISM's label, the morning the 24 h end: R/02 moves them back one day)
#   data/derived/co_campus_daily_smoke_ozone_burn.fst               smoke, ozone, burn by day
#   <hvac_systems>/campus_locations.csv                             campus -> NCES school
#   <hvac_systems>/campus_hvac_indicators.csv                       cooling and HVAC condition
# Building information: CDE statewide facility assessment (campus FCI, year built) and the
# CDE statewide HVAC systems inventory, as processed by SchoolDistricts R/13d.
#
# Run from the SchoolDistricts repository root so that its renv library is used:
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_outcomes_colorado/R/run_all.R
# ============================================================
suppressPackageStartupMessages({ library(data.table) })

MAIN_REPO <- Sys.getenv("MAIN_REPO", normalizePath("~/Downloads/SchoolDistricts", mustWork = FALSE))
CO_DIR    <- Sys.getenv("CO_DIR",    normalizePath("~/Downloads/hazards_outcomes_colorado", mustWork = FALSE))
# CDE facility workbook (statewide school results: campus code, FCI, year constructed)
FACILITY_XLSX <- Sys.getenv("FACILITY_XLSX", file.path(MAIN_REPO, "data", "raw", "state_facilities", "colorado",
                                                      "260212-Statewide_School_Results.xlsx"))

# CDE statewide HVAC systems inventory (one row per system, with replacement cost)
HVAC_XLSX <- Sys.getenv("HVAC_XLSX", file.path(dirname(FACILITY_XLSX), "261211-State_HVAC_Systems.xlsx"))

MAIN_DERIVED <- file.path(MAIN_REPO, "data", "derived")
HV_DIR <- file.path(MAIN_DERIVED, "coexposure_outputs_liu", "final_analytic_panel",
                    "colorado_infrastructure_case_study_FINAL", "hvac_systems")
TMAX_DIR  <- file.path(MAIN_DERIVED, "prism_co_campus_points")
DAILY_FST <- file.path(MAIN_DERIVED, "co_campus_daily_smoke_ozone_burn.fst")
ELEV_CSV  <- file.path(MAIN_DERIVED, "co_campus_elevation_usgs.csv")
# Daily total PM2.5 at the campus points, one file per product, built by the main pipeline
# workflow: <SchoolDistricts>/data/derived/pm25/<product>/co_campus_daily.fst with columns
# ncessch, date, pm25 (ug/m3). USHighPM2.5 is the main product; the others are comparisons.
#   ushighpm25      USHighPM2.5, 1 km, 2010-2020 (Wei et al. 2023 Lancet Planet Health; Zenodo 7884640)
#   nacr            GMU NACR1.0 reanalysis, 12 km, 2010-2021 (licence unclear: keep derived data private)
#   globalhighpm25  GlobalHighPM2.5 (GHAP), 1 km, 2010-2022 (Wei et al. 2023 Nat Commun; Zenodo 21975240)
PM25_DIR <- path.expand(Sys.getenv("PM25_DIR", file.path(MAIN_DERIVED, "pm25")))
PM25_PRODUCTS <- c("ushighpm25", "nacr", "globalhighpm25")
PM25_MAIN <- "ushighpm25"
pm25_file <- function(p) file.path(PM25_DIR, p, "co_campus_daily.fst")

RAW_DIR     <- file.path(CO_DIR, "data", "raw")       # downloaded outcome files (CDE, CRDC, CCD)
DERIVED_DIR <- file.path(CO_DIR, "data", "derived")   # school-year hazards and panels
OUT_DIR     <- file.path(CO_DIR, "output")            # model results and figures
LOG_DIR     <- file.path(CO_DIR, "logs")
for (d in c(RAW_DIR, DERIVED_DIR, OUT_DIR, LOG_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ---------------- Hazard definitions (same as the main pipeline and R/13h) ----------------
#   heat   campus daily max at or above both its own May-Sep 2010-2014 95th percentile and 90 F
#   smoke  Childs et al. smoke PM2.5 > 0 in the 10 km cell containing the campus
#   ozone  Liu et al. MDA8 >= 70 ppb in the 0.01 degree cell containing the campus
#   burn   a Wilner et al. wildfire burn zone within 1 km of the campus, ignition to containment
# Tropical storms never reach Colorado, so the hazard count uses these four.
HAZARDS <- c("heat", "smoke", "ozone", "burn")
HAZARD_LABELS <- c(heat = "Extreme heat days", heat90 = "Days at or above 90 F", smoke = "Smoke days",
                   ozone = "Ozone days (MDA8 >= 70 ppb)", burn = "Wildfire burn zone days",
                   exactly_1 = "Days with exactly 1 hazard", atleast_2 = "Days with 2+ hazards",
                   any_hazard = "Days with any hazard",
                   heat_smoke = "Heat + smoke days", heat_ozone = "Heat + ozone days",
                   smoke_ozone = "Smoke + ozone days", heat_burn = "Heat + burn days",
                   smoke_burn = "Smoke + burn days", ozone_burn = "Ozone + burn days",
                   pm25_gt35 = "Days with PM2.5 > 35 ug/m3 (EPA 24-h NAAQS level)",
                   pm25_gt15 = "Days with PM2.5 > 15 ug/m3 (WHO 2021 24-h guideline)",
                   pm25_mean = "Mean daily PM2.5 (per 1 ug/m3)")
# Reporting unit: per 10 days for common exposures, per day for rare ones. In Colorado school
# windows, extreme heat (paper definition), ozone and 2+ hazard days average about one day per
# school year and vary by less than a day within a school, so they are reported per day here
# (the national district analysis reports them per 10 days).
PER_DAYS <- c(heat = 1, heat90 = 10, smoke = 10, ozone = 1, burn = 1, exactly_1 = 10, atleast_2 = 1,
              any_hazard = 10, heat_smoke = 1, heat_ozone = 1, smoke_ozone = 1, heat_burn = 1,
              smoke_burn = 1, ozone_burn = 1, pm25_gt35 = 1, pm25_gt15 = 10, pm25_mean = 1)

# PRISM's daily maximum labelled day D covers the 24 h ending 12 UTC (early morning) on D, so the
# afternoon maximum happened on calendar day D - 1. Smoke, ozone and burn dates are calendar days.
# R/01b checks this against the ozone data and EPA monitors.
PRISM_LABEL_SHIFT_DAYS <- 1L

# ---------------- Little or no cooling (main building modifier) ----------------
# Replacement cost of all central and room cooling equipment on the campus under $2 per square
# foot of campus area. System names are matched ignoring case. Computer-room units never count.
# COOL_NOT drops equipment that only heats, but "w/Gas Heat" units whose name also says cooling
# ("Rooftop Unitary AC - Cooling w/Gas Heat") are cooling and are kept (COOL_HEAT_AND_COOL).
# little_cooling_strict in R/03 leaves that exception out, as a comparison.
LITTLE_COOLING_USD_SQFT <- 2
COOL_COMPUTER <- "computer room|server|data room|IDF|MDF"
COOL_CENTRAL  <- paste0("chiller|rooftop|RTU|DX condens|condensing unit|packaged DX|packaged compressor|cooling tower|",
                        "heat pump|VRF|VRV|furnace with AC|4 pipe|four pipe|cooling - DX|DX cooling|packaged cooling|",
                        "split-system air|cooling systems - (air|water)")
COOL_NOT      <- "steam|exhaust|gas heat$|heating only"
COOL_HEAT_AND_COOL <- "(rooftop|unitary ac|RTU).*cooling.*heat"
COOL_ROOM     <- "window|thru-?wall|through-?wall|mini.?split"
# Denver Public Schools (CDE district 0880) schools publicly listed as having no air conditioning,
# all uncooled through 2022-23: little_cooling is 1 for them whatever the inventory says.
DPS_NO_AC <- c("0388", "0418", "0964", "1076", "1106", "1324", "1846", "1908", "1928", "2027", "2125", "2127", "2167",
               "2174", "2258", "2506", "2652", "2880", "3032", "3478", "3512", "3600", "3704", "3746", "4450", "4730",
               "4762", "4782", "5158", "5448", "5716", "5826", "5897", "5973", "6002", "6754", "6957", "7554", "7942",
               "7972", "8006", "8149", "8222", "8232", "8242", "8776", "8822", "8888", "8945", "8970", "9050", "9693")

# ---------------- Exposure windows ----------------
# School year t is labelled by its spring year. Colorado schools start in mid-August.
#   attendance and chronic absence: 15 August (t-1) to 31 May t
#   CMAS tests (given in April):    15 August (t-1) to 15 April t (exposure before the test)
# Sensitivity: weekdays only in the same windows, and the whole school year (1 July - 30 June),
# the window the national district analysis uses.
WIN_START <- "08-15"; WIN_END_ATT <- "05-31"; WIN_END_TEST <- "04-15"

# ---------------- Outcome files ----------------
# CDE CMAS Math and ELA District and School Overall Results, one workbook per spring.
# Links from the CDE CMAS Data and Results pages (https://ed.cde.state.co.us/assessment/cmas/cmas-dataandresults),
# retrieved 2026-12-14. 2020: no CMAS (COVID-19). 2021: reduced testing (ELA grades 3, 5, 7; math 4, 6, 8).
CDE_RM <- "https://ed.cde.state.co.us/fs/resource-manager/view/"
CMAS_IDS <- c(`2015` = "46ef2161-84b6-4229-8edb-76d98f070372",
              `2016` = "3993e942-80b1-437f-ac64-492340a935c5",
              `2017` = "9bbb4ec7-ff14-4811-8cab-4354f880e069",
              `2018` = "298b1c43-b572-47ce-87b5-f24311f57e84",
              `2019` = "f211593e-4e86-4521-ac4b-edeb2dcaf2e8",
              `2021` = "8a7de0fa-b774-4158-b6bb-a727428e1d5c",
              `2022` = "b0b9bfba-827a-4756-ba94-a080dbaf3586",
              `2023` = "4881a64a-4b04-4945-93b0-e9fe6c1edcb6")
# CDE Attendance and Truancy Rates by School, from the Attendance Data Insights, Resources &
# Archives page (https://ed.cde.state.co.us/cdereval/attendancestatistics/attendancedatadatainsightsresourcesarchives),
# retrieved 2026-12-14. School-level files start in 2019-20. CDE's school-level chronic absenteeism
# files start in 2023-24, after the hazard data end (December 2023), so chronic absence comes from CRDC.
ATT_IDS <- c(`2020` = "7f087b5a-51d5-4a86-b83f-c76cab3b7656",
             `2021` = "e1c9dae1-3d44-4b1a-b04b-1040818f5718",
             `2022` = "e1501fc7-9792-40b8-90e3-c244e2035779",
             `2023` = "9a5a5ea0-e88e-4fa7-8583-7c824a02be28")
# File names CDE's server gives these downloads. CDE refuses scripted downloads (HTTP 403), so
# the files may need to be saved from a browser; R/01 then picks them up from DOWNLOADS_DIR by
# these names (a browser's " (1)" copies too).
# Folders searched, in order; set DOWNLOADS_DIR="dir1;dir2" to change them.
DOWNLOADS_DIR <- Sys.getenv("DOWNLOADS_DIR", "~/Downloads/Colorado_schools;~/Downloads")
DOWNLOADS_DIR <- normalizePath(strsplit(DOWNLOADS_DIR, ";")[[1]], mustWork = FALSE)
CMAS_NAMES <- c(`2015` = "CMASPARCCDistrictSchoolParticipationAchievement2015.xlsx",
                `2016` = "2016ELAMathDistrictandSchoolSummaryfinal.xlsx",
                `2017` = "2017CMASELAMathDistrictSchoolOverallResultsFINAL_0.xlsx",
                `2018` = "2018CMASELAandMathDistrictandSchoolSummaryAchievementResults_FINAL.xlsx",
                `2019` = "2019CMASELAMATHDistrictandSchoolAchievementResults.xlsx",
                `2021` = "2021CMASELAandMathDistrictandSchoolSummaryAchievementResults-RequiredTests_1.xlsx",
                `2022` = "2022CMASELAandMathDistrictandSchoolSummaryAchievementResults.xlsx",
                `2023` = "2023CMASELAandMathDistrictandSchoolSummaryAchievementResults.xlsx")
ATT_NAMES <- c(`2020` = "2019-2020_Attendance_SCHOOL_TruancyData.xlsx",
               `2021` = "2020-2021_Attendance_SCHOOL_TruancyData.xlsx",
               `2022` = "2021-2022_Attendance_SCHOOL_TruancyData.xlsx",
               `2023` = "2022-2023_Attendance_SCHOOL_TruancyAttendanceRates.xlsx")
# CRDC chronic absenteeism and enrollment, Urban Institute Education Data Portal (fall year coding:
# 2013 = 2013-14). 2020-21 is kept as a sensitivity only (pandemic year).
CRDC_YEARS <- c(2013, 2015, 2017, 2020)
CCD_YEAR <- 2022   # CCD directory year used for the NCES -> CDE school code crosswalk (seasch)

say <- function(..., log = NULL) {
  msg <- paste0(...)
  cat(msg, "\n")
  if (!is.null(log)) cat(msg, "\n", file = log, append = TRUE)
}
