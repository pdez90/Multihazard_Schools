# ============================================================
# 00_config.R -- paths and settings, national school-by-year chronic absence x multiple hazards.
#
# Run from the SchoolDistricts repository root so that its renv library is used:
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_national_schools/R/run_all.R
# Everything written goes under HN_DIR. Other folders are read only.
# School year t = 1 July (t-1) to 30 June t, labelled by its spring year (sy).
# ============================================================
suppressPackageStartupMessages({ library(data.table) })
# PRISM labels a day by the morning it ends (12 UTC), so the maximum temperature labelled D is the afternoon of D - 1.
# A 31 December whose next label is not in the files keeps its own label.
prism_calendar <- function(t, id) { s <- data.table::copy(t)[, date := date - 1L]; l <- t[format(date, "%m-%d") == "12-31"][!s, on = c(id, "date")]; rbind(s, l) }
MAIN_REPO <- Sys.getenv("MAIN_REPO", normalizePath("~/Downloads/SchoolDistricts", mustWork = FALSE))
HO_DIR    <- Sys.getenv("HO_DIR", normalizePath("~/Downloads/hazards_outcomes", mustWork = FALSE))
HN_DIR    <- Sys.getenv("HN_DIR", normalizePath("~/Downloads/hazards_national_schools", mustWork = FALSE))
MAIN_RAW <- file.path(MAIN_REPO, "data", "raw"); MAIN_DERIVED <- file.path(MAIN_REPO, "data", "derived")
RAW_DIR <- file.path(HN_DIR, "data", "raw"); DERIVED_DIR <- file.path(HN_DIR, "data", "derived")
OUT_DIR <- file.path(HN_DIR, "output"); LOG_DIR <- file.path(HN_DIR, "logs")
for (d in c(RAW_DIR, DERIVED_DIR, OUT_DIR, LOG_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# ---- inputs on disk (read only) ----
DAILY_FST <- file.path(MAIN_DERIVED, "coexposure_outputs_liu", "district_day_2010_2023_hazards_coexposures.fst")
PANEL_FST <- file.path(MAIN_DERIVED, "coexposure_outputs_liu", "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")
DISTRICT_RDATA <- file.path(MAIN_DERIVED, "district_saipe_panel_final.RData")
PRISM_DISTRICT_DIR <- file.path(MAIN_DERIVED, "prism_district_outputs_all_years")
SMOKE_GRID_SHP <- file.path(MAIN_RAW, "10km_grid_wgs84", "10km_grid_wgs84.shp")
SMOKE_PRED_RDS <- file.path(MAIN_RAW, "smoke", "smokePM2pt5_predictions_daily_10km_20060101-20231231.rds")
OZONE_LIU_DIR  <- file.path(MAIN_RAW, "ozone_liu")
WFBZ_GEOJSON   <- file.path(MAIN_RAW, "wfbz", "wfbz_disasters_2000-2025.geojson")
GHAP_DIR       <- file.path(MAIN_RAW, "globalhighpm25_conus")      # daily total PM2.5, 2010-2022
EDE_DIR  <- file.path(HO_DIR, "data", "raw", "ed_data_express")
CRDC_DIR <- file.path(HO_DIR, "data", "raw", "crdc")
# Files a person downloads by hand from ED Data Express (step 03 reads any CSV placed here)
EDE_MANUAL_DIR <- file.path(RAW_DIR, "ede_manual"); dir.create(EDE_MANUAL_DIR, showWarnings = FALSE)

# ---- definitions (as in the campus files, SchoolDistricts R/13e-13h) ----
OZONE_PPB <- 70; PM_EPA <- 35; PM_WHO <- 15; BURN_M <- 1000
NON_CONUS <- c("02", "15", "60", "66", "69", "72", "78")
SY_ALL <- 2011:2023                             # school years fully inside the 2010-2023 hazard files
CCD_FALLS <- c(2013, 2015:2022)                 # fall years of the CCD directory (2016 and 2018 are for extra outcome years)
RACE_FALLS <- c(2017, 2021)                     # fall years of CCD enrollment by race (fixed composition)
SY_15DAY <- c(2014, 2016)                       # CRDC, 15 or more days
SY_10PCT <- c(2018, 2021, 2022, 2023)           # 10% or more of days (2017, 2019 added if files are found)
HAZ <- c("heat", "smoke", "ozone", "storm", "burn")
HAZ_LAB <- c(heat = "Extreme heat", smoke = "Smoke (any smoke PM2.5)", ozone = "Ozone (MDA8 >= 70 ppb)",
             storm = "Tropical storm or hurricane", burn = "Wildfire burn zone within 1 km")
WINDOWS <- c(sch = "Proxy school days (Mon-Fri, 15 Aug-15 Jun, not 20 Dec-3 Jan)",
             full = "1 July-30 June", sepmay = "September-May")
WORKERS <- as.integer(Sys.getenv("HN_WORKERS", "5"))   # another analysis shares this machine (16 cores)

pad <- function(x, n) { x <- sub("\\.0$", "", trimws(as.character(x))); paste0(strrep("0", pmax(0, n - nchar(x))), x) }
say <- function(..., log = NULL) { msg <- paste0(...); cat(msg, "\n"); if (!is.null(log)) cat(msg, "\n", file = log, append = TRUE) }

# Half-width of a 95% interval in standard errors, from the t distribution that gave the p value. With errors clustered by state the
# t distribution has about 47 degrees of freedom, so this is about 2.01 and not 1.96, and the interval leaves out zero exactly when
# p < 0.05. The degrees of freedom are found from estimate, se and p. Where p is missing or too small to use, the median of the others
# in the call is used, or that of 48 clusters.
ci_mult <- function(estimate, se, p) {
  t <- abs(estimate / se); ok <- is.finite(t) & is.finite(p) & p > 1e-300 & p < 1 & t > 5e-5
  one <- function(t, p) {
    f <- function(l) stats::pt(-t, exp(l), log.p = TRUE) + log(2) - log(p)
    if (f(log(1e7)) > -1e-7 * min(1, t)) return(stats::qnorm(.975)); if (f(0) < 0) return(NA_real_)
    stats::qt(.975, exp(stats::uniroot(f, c(0, log(1e7)), tol = 1e-10)$root))
  }
  k <- rep(NA_real_, length(t)); if (any(ok)) k[ok] <- mapply(one, t[ok], p[ok])
  k[is.na(k)] <- if (any(!is.na(k))) stats::median(k, na.rm = TRUE) else stats::qt(.975, 47)
  k
}

# A finished piece is reused only if it is newer than the files it was made from and, when run_all.R rebuilds the step, newer than
# the start of that rebuild (as in the main pipeline).
cache_ok <- function(files, made_from = character()) {
  since <- suppressWarnings(as.numeric(Sys.getenv("PIPELINE_REBUILD_SINCE")))
  after <- max(c(as.numeric(file.info(made_from[file.exists(made_from)])$mtime), since, -Inf), na.rm = TRUE)
  t <- as.numeric(file.info(files)$mtime); !is.na(t) & t >= after
}
