# ============================================================
# 00_config.R  --  every path in the pipeline is defined here, once.
#
# All paths are relative to the repository root (found by here::here()).
#   data/raw      inputs downloaded or supplied by hand (never edited)
#   data/derived  everything the numbered scripts write (intermediate panels,
#                 diagnostics, and the stage-specific output folders that the
#                 original Rmd created under its base_dir)
#   output        reserved for final paper tables/figures copied out of data/derived
#
# Large inputs that live elsewhere on a machine can be linked into data/raw
# (symlinks) or pointed to with the environment variables below.
# ============================================================

suppressPackageStartupMessages(library(here))

REPO_DIR    <- here::here()
RAW_DIR     <- here::here("data", "raw")
DERIVED_DIR <- here::here("data", "derived")
OUTPUT_DIR  <- here::here("output")
LOG_DIR     <- here::here("logs")

for (d in c(RAW_DIR, DERIVED_DIR, OUTPUT_DIR, LOG_DIR)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

# The original Rmd wrote every derived file under one base_dir.
# Keeping that name means the lifted code needs almost no edits.
base_dir <- DERIVED_DIR

# ---------------- Stage 01: districts ----------------
NCES_RAW_DIR <- file.path(RAW_DIR, "nces_districts_raw")          # EDGE composite boundary zips
DISTRICT_PANEL_RDATA <- file.path(DERIVED_DIR, "district_saipe_panel_final.RData")

# ---------------- Stage 02: PRISM ----------------
PRISM_OUT_DIR <- file.path(DERIVED_DIR, "prism_district_outputs_all_years")

# ---------------- Stage 03: smoke (Childs et al. 2022) ----------------
SMOKE_GRID_SHP <- Sys.getenv(
  "SMOKE_GRID_SHP",
  file.path(RAW_DIR, "10km_grid_wgs84", "10km_grid_wgs84.shp")
)
SMOKE_PRED_RDS <- Sys.getenv(
  "SMOKE_PRED_RDS",
  file.path(RAW_DIR, "smoke", "smokePM2pt5_predictions_daily_10km_20060101-20231231.rds")
)

# ---------------- Stage 04: tropical cyclones ----------------
IBTRACS_DIR <- file.path(RAW_DIR, "ibtracs")
TC_OUT_DIR  <- file.path(DERIVED_DIR, "tc_stormr_district")

# ---------------- Stage 05: ozone ----------------
# 05a main: Wang et al. 2025 Sci Data, Zenodo 10.5281/zenodo.16683952, MDA8, ug/m3, 0.1 deg, 2013-2022
OZONE_WANG_DIR <- Sys.getenv("OZONE_WANG_DIR", file.path(RAW_DIR, "ozone_wang"))
OZONE_WANG_ZENODO_RECORD <- "16683952"
OZONE_WANG_THRESHOLD_UGM3 <- 140

# 05b sensitivity: Liu, Chu, Deziel & Chen 2026 ES&T, Yale Dataverse doi:10.60600/YU/M1WT9R, MDA8, ppb, 0.01 deg
OZONE_LIU_DIR <- Sys.getenv("OZONE_LIU_DIR", file.path(RAW_DIR, "ozone_liu"))
OZONE_LIU_DOI <- "doi:10.60600/YU/M1WT9R"
OZONE_LIU_DATAVERSE <- "https://dataverse.yale.edu"
OZONE_LIU_THRESHOLD_PPB <- 70

OZONE_YEARS <- 2013:2022

# ---------------- Stage 08: co-exposure ----------------
# Wilner et al. 2025 Sci Data, Harvard Dataverse doi:10.7910/DVN/DWILBW
WFBZ_DIR     <- file.path(RAW_DIR, "wfbz")
WFBZ_GEOJSON <- file.path(WFBZ_DIR, "wfbz_disasters_2000-2025.geojson")
COEXP_DIR <- file.path(DERIVED_DIR, "coexposure_outputs")
FINAL_DIR <- file.path(COEXP_DIR, "final_analytic_panel")

# ---------------- Stage 09: urban areas ----------------
URBAN_TMP_DIR <- file.path(RAW_DIR, "tmp_urban_areas_2020")

# ---------------- Stage 10: District Cost Database ----------------
# School Finance Indicators Database (Albert Shanker Institute and Rutgers), 2026 v6 release.
# The submitted manuscript used the 2025 release, which the site no longer lists.
DCD_DIR      <- file.path(RAW_DIR, "dcd")
DCD_XLSX     <- file.path(DCD_DIR, "districtcostdatabase_2026.xlsx")
DCD_URL      <- "https://schoolfinancedata.org/sites/default/files/data/districtcostdatabase_2026.xlsx"
DCD_CODEBOOK <- file.path(DCD_DIR, "dcd_codebook_2026.pdf")
DCD_CODEBOOK_URL <- "https://schoolfinancedata.org/sites/default/files/data/dcd_codebook_2026.pdf"

# ---------------- Stage 13: state facility case studies ----------------
# Colorado: CDE Statewide Facility Assessment export, obtained by email from CDE Capital Construction
CO_FACILITIES_XLSX <- file.path(RAW_DIR, "state_facilities", "colorado", "260212-Statewide_School_Results.xlsx")
# Maryland: school facilities list from devmdschoolconstruction.org, exported 2026-12-10
MD_FACILITIES_CSV  <- file.path(RAW_DIR, "state_facilities", "maryland", "Facilities_20261210120138.csv")
# Florida: Florida Inventory of School Houses (FISH), May 2026 snapshot (sheet AgePermanentNSF)
FL_FACILITIES_CSV  <- file.path(RAW_DIR, "state_facilities", "florida", "0074728-ageoffacilities.xls")

# ---------------- helpers ----------------
require_input <- function(path, how_to_get) {
  if (!file.exists(path)) {
    stop(
      "\nMissing required input:\n  ", path,
      "\nHow to get it:\n  ", how_to_get,
      "\nSee data/raw/README.md.\n",
      call. = FALSE
    )
  }
  invisible(path)
}
