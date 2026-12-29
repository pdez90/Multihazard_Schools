# ============================================================
# 00_config.R -- tropical storms and prolonged school closures, 2011-08 to 2019-06.
# Run from the SchoolDistricts repository root so that its renv library is used:
#   cd ~/Downloads/SchoolDistricts && Rscript ~/Downloads/hazards_storm_closures/R/run_all.R
# Everything written goes under SC_DIR. Other folders are read only.
# ============================================================
suppressPackageStartupMessages({ library(data.table); library(fst) })
MAIN_REPO <- Sys.getenv("MAIN_REPO", normalizePath("~/Downloads/SchoolDistricts", mustWork = FALSE))
HO_DIR <- Sys.getenv("HO_DIR", normalizePath("~/Downloads/hazards_outcomes", mustWork = FALSE))
HN_DIR <- Sys.getenv("HN_DIR", normalizePath("~/Downloads/hazards_national_schools", mustWork = FALSE))
SC_DIR <- Sys.getenv("SC_DIR", normalizePath("~/Downloads/hazards_storm_closures", mustWork = FALSE))
RAW_DIR <- file.path(SC_DIR, "data", "raw"); DERIVED_DIR <- file.path(SC_DIR, "data", "derived"); OUT_DIR <- file.path(SC_DIR, "output"); LOG_DIR <- file.path(SC_DIR, "logs")
for (d in c(file.path(RAW_DIR, c("cdc", "ccd")), DERIVED_DIR, OUT_DIR, LOG_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
CDC_ID <- "5iuf-feyd"; CDC_CSV <- file.path(RAW_DIR, "cdc", "closures_5iuf-feyd.csv"); CDC_META <- file.path(RAW_DIR, "cdc", "closures_5iuf-feyd_metadata.json")
MD <- file.path(MAIN_REPO, "data", "derived")
DAILY_FST <- file.path(MD, "coexposure_outputs_liu", "district_day_2010_2023_hazards_coexposures.fst")
PANEL_FST <- file.path(MD, "coexposure_outputs_liu", "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")
TC_CSV <- file.path(MD, "tc_stormr_district", "district_tc_storm_exposure_stormr.csv")
SEDA_CSV <- file.path(HO_DIR, "data", "raw", "seda", "seda_admindist_annualsub_cs_2025.2.csv")
CCD_DIR <- file.path(HN_DIR, "data", "raw", "ccd")
NON_CONUS <- c("02", "15", "60", "66", "69", "72", "78"); WORKERS <- as.integer(Sys.getenv("SC_WORKERS", "5"))
pad <- function(x, n) { x <- sub("\\.0$", "", trimws(as.character(x))); ifelse(is.na(x) | x == "", NA_character_, paste0(strrep("0", pmax(0, n - nchar(x))), x)) }
say <- function(..., log = NULL) { m <- paste0(...); cat(m, "\n"); if (!is.null(log)) cat(m, "\n", file = log, append = TRUE) }
fmt <- function(e, l, h, k = 3) ifelse(is.na(e), "", sprintf(paste0("%.", k, "f (%.", k, "f, %.", k, "f)"), e, l, h))

# A finished piece is reused only if it is newer than the files it was made from and, when run_all.R rebuilds the step, newer than
# the start of that rebuild (as in the main pipeline).
cache_ok <- function(files, made_from = character()) {
  since <- suppressWarnings(as.numeric(Sys.getenv("PIPELINE_REBUILD_SINCE")))
  after <- max(c(as.numeric(file.info(made_from[file.exists(made_from)])$mtime), since, -Inf), na.rm = TRUE)
  t <- as.numeric(file.info(files)$mtime); !is.na(t) & t >= after
}
