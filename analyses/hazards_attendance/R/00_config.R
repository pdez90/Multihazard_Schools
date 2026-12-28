# ============================================================
# 00_config.R -- paths and settings for the daily school attendance x multiple hazards analysis,
# New York City (NYC) and Rhode Island (RI).
#
# Question: on school days with climate hazards (heat, smoke, ozone, tropical storms), and with
# more than one hazard, is the share of students absent higher than on other days in the same
# school, school year and calendar month?
#
# Exposure is measured at each school's own location with the same products and cutoffs as the
# Colorado campus files (SchoolDistricts R/13e-13h, hazards_outcomes_colorado R/02).
#
# Run from the SchoolDistricts repository root so that its renv library is used:
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_attendance/R/run_all.R
# ============================================================
suppressPackageStartupMessages({ library(data.table) })

MAIN_REPO <- Sys.getenv("MAIN_REPO", normalizePath("~/Downloads/SchoolDistricts", mustWork = FALSE))
HA_DIR    <- Sys.getenv("HA_DIR",    normalizePath("~/Downloads/hazards_attendance", mustWork = FALSE))
MAIN_RAW     <- file.path(MAIN_REPO, "data", "raw")
MAIN_DERIVED <- file.path(MAIN_REPO, "data", "derived")

RAW_DIR     <- file.path(HA_DIR, "data", "raw")
DERIVED_DIR <- file.path(HA_DIR, "data", "derived")
OUT_DIR     <- file.path(HA_DIR, "output")
LOG_DIR     <- file.path(HA_DIR, "logs")
for (d in c(RAW_DIR, DERIVED_DIR, OUT_DIR, LOG_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ---------------- Hazard inputs already on disk (read only) ----------------
SMOKE_GRID_SHP <- file.path(MAIN_RAW, "10km_grid_wgs84", "10km_grid_wgs84.shp")
SMOKE_PRED_RDS <- file.path(MAIN_RAW, "smoke", "smokePM2pt5_predictions_daily_10km_20060101-20231231.rds")
OZONE_LIU_DIR  <- file.path(MAIN_RAW, "ozone_liu")
WFBZ_GEOJSON   <- file.path(MAIN_RAW, "wfbz", "wfbz_disasters_2000-2025.geojson")
USHIGH_DIR     <- file.path(MAIN_RAW, "ushighpm25")
GHAP_DIR       <- file.path(MAIN_RAW, "globalhighpm25_conus")
DISTRICT_DAY_FST <- file.path(MAIN_DERIVED, "coexposure_outputs_liu", "district_day_2010_2023_hazards_coexposures.fst")

# ---------------- Hazard definitions (same as the main pipeline) ----------------
OZONE_PPB <- 70; HEAT_F <- 90; SMOKE_HI <- 5; PM_EPA <- 35; PM_WHO <- 15; BURN_M <- 1000
DATE_MIN <- as.IDate("2010-01-01"); DATE_MAX <- as.IDate("2023-12-31")
# box around NYC and RI (west, east, south, north), used to crop national rasters
BOX <- c(-74.40, -71.00, 40.40, 42.15)

# ---------------- Outcomes ----------------
NYC_IDS <- c(`2006_09` = "xwxx-rnki", `2009_12` = "wpqj-3buw", `2012_15` = "pffu-gbfi",
             `2015_18` = "3y5p-x48f", `2018_21` = "xc44-2jrh")
ERIDE_URL <- "https://www.eride.ri.gov/eride2K5/AggregateAttendance/AttendanceReports.aspx"
NYC_COUNTIES <- c("36005", "36047", "36061", "36081", "36085")

# ---------------- Analysis ----------------
MAIN_START <- as.IDate("2010-01-01"); MAIN_END <- as.IDate("2020-03-13")   # before pandemic closures
RI_POST <- as.IDate(c("2021-07-01", "2023-12-31"))
RI_MIN_REPORT <- 0.80         # RI main sample: school-months with at least 80% of days reported
MIN_DATES <- 5                # fewer distinct exposed dates than this = "too few dates"
HAZARDS <- c("heat", "smoke", "ozone", "storm")

# PRISM names a daily grid after the date on which its 24 hours end (12:00 UTC), so the maximum and most of the rain of calendar day D are in the file of D + 1; the minimum of the early morning of D is in file D.
# prism_day turns a matrix with one column per file date (all days, in order) into calendar days; the last day has no next file.
PRISM_NEXT <- c("tmax", "ppt")
prism_day <- function(m, product) { if (!product %in% PRISM_NEXT) return(m); d <- colnames(m); if (!is.null(d)) stopifnot(all(diff(as.integer(as.IDate(d))) == 1L)); z <- cbind(m[, -1, drop = FALSE], NA_real_); colnames(z) <- d; z }

say <- function(..., log = NULL) {
  msg <- paste0(...)
  cat(msg, "\n")
  if (!is.null(log)) cat(msg, "\n", file = log, append = TRUE)
}
