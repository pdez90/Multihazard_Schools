# 00_config.R -- settings for the Colorado 2023-24-onward school hazards analysis.
# School years are named by their spring year (2024 = 2023-24). 2022-23 is kept as the
# comparison year before the 2023-24 start, so that schools can be compared with themselves.
suppressPackageStartupMessages({ library(data.table) })
CO2_DIR  <- normalizePath(Sys.getenv("CO2_DIR", "."), mustWork = TRUE)
STATE_DIR <- Sys.getenv("STATE_FACILITIES_DIR", "/mnt/project-files/state_facilities/colorado")
CDE_DIR  <- Sys.getenv("CDE_DIR", file.path(CO2_DIR, "data", "raw", "cde"))
RAW_DIR  <- Sys.getenv("RAW_DIR", file.path(CO2_DIR, "data", "raw"))
DER_DIR  <- file.path(CO2_DIR, "data", "derived"); OUT_DIR <- file.path(CO2_DIR, "output")
for (d in c(RAW_DIR, DER_DIR, OUT_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
SCHOOL_YEARS <- 2023:2026
WIN_START <- "08-15"; WIN_END_ATT <- "05-31"; WIN_END_TEST <- "04-15"   # same windows as hazards_outcomes_colorado
SMOKE_TO_UG <- 1e9   # HRRR MASSDEN is kg/m3
MIN_SMOKE_HOURS <- 6   # of the 8 hours that make a daily smoke mean
CORES <- max(1L, parallel::detectCores())
window_dates <- function(sy, end = WIN_END_ATT) seq(as.Date(sprintf("%d-%s", sy - 1L, WIN_START)), as.Date(sprintf("%d-%s", sy, end)), by = "day")
