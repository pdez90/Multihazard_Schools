# ============================================================
# 00_config.R  --  every path in the pipeline is defined here, once.
#
# All paths are relative to the repository root (found by here::here()).
#   data/raw      inputs downloaded or supplied by hand (never edited)
#   data/derived  everything the numbered scripts write (intermediate panels,
#                 diagnostics, and the stage-specific output folders that the
#                 scripts create under base_dir)
#   output        tables and figures for the paper and supplement (steps 15-19 write here)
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

base_dir <- DERIVED_DIR

# ---------------- Stage 01: districts ----------------
NCES_RAW_DIR <- file.path(RAW_DIR, "nces_districts_raw")          # EDGE composite boundary zips
DISTRICT_PANEL_RDATA <- file.path(DERIVED_DIR, "district_saipe_panel_final.RData")

# ---------------- Stage 02: PRISM ----------------
PRISM_OUT_DIR <- file.path(DERIVED_DIR, "prism_district_outputs_all_years")
# The PRISM file labelled the day after the panel ends holds the maximum temperature of its last day (R/02b)
PRISM_FINAL_LABEL <- as.Date("2024-01-01")
PRISM_FINAL_CSV <- file.path(DERIVED_DIR, "prism_final_day", "district_prism_daily_2024-01.csv")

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
# 05a sensitivity: Wang et al. 2025 Sci Data, Zenodo 10.5281/zenodo.16683952, MDA8, ug/m3, 0.1 deg, 2013-2022
OZONE_WANG_DIR <- Sys.getenv("OZONE_WANG_DIR", file.path(RAW_DIR, "ozone_wang"))
OZONE_WANG_ZENODO_RECORD <- "16683952"
# 70 ppb x 1.96 (25 C, 1 atm, the reference state Wang et al. use). The submitted
# manuscript used 140 ug/m3.
OZONE_PPB_TO_UGM3 <- 1.96
OZONE_WANG_THRESHOLD_UGM3 <- 70 * OZONE_PPB_TO_UGM3

# 05b main: Liu, Chu, Deziel & Chen 2026 ES&T, Yale Dataverse doi:10.60600/YU/M1WT9R, MDA8, ppb, 0.01 deg
OZONE_LIU_DIR <- Sys.getenv("OZONE_LIU_DIR", file.path(RAW_DIR, "ozone_liu"))
OZONE_LIU_DOI <- "doi:10.60600/YU/M1WT9R"
OZONE_LIU_DATAVERSE <- "https://dataverse.yale.edu"
OZONE_LIU_THRESHOLD_PPB <- 70

OZONE_YEARS <- 2013:2022            # Wang covers 2013-2022
OZONE_LIU_YEARS <- 2010:2023        # Liu covers 1980-2023, so it spans the full panel

# Main ozone input for step 08 onward: "liu" (Liu et al., >= 70 ppb) or "wang" (Wang et al.,
# >= 137.2 ug/m3). The EPA monitor check in R/qa_ozone_units.R showed that Wang misses more
# than half of monitor exceedance days, so Liu is the default and Wang is the sensitivity.
# Each choice writes to its own coexposure folder. The original Wang run at 140 ug/m3 stays
# in data/derived/coexposure_outputs.
OZONE_MAIN <- Sys.getenv("OZONE_MAIN", "liu")
# "liumax" is the Liu sensitivity that uses each district's highest cell (05b with OZONE_LIU_STAT=max).
stopifnot(OZONE_MAIN %in% c("liu", "liumax", "wang"))
# Step 08 works in ug/m3, so Liu ppb values are converted with the same factor, and the
# cutoff 137.2 ug/m3 equals 70 ppb for both products. Column names such as
# days_ozone_ge140_ugm3 keep their original names and now mean "days at or above the cutoff".
OZONE_THRESHOLD_UGM3 <- 70 * OZONE_PPB_TO_UGM3
OZONE_DAILY_CSV <- file.path(DERIVED_DIR, switch(OZONE_MAIN, liu = "district_ozone_liu_daily_mean.csv",
  liumax = "district_ozone_liu_daily_max.csv", wang = "district_ozone_daily_mean.csv"))
OZONE_DAILY_RDATA <- if (OZONE_MAIN != "wang") NA_character_ else file.path(DERIVED_DIR, "district_ozone_daily_mean.RData")
OZONE_DAILY_TO_UGM3 <- if (OZONE_MAIN == "wang") 1 else OZONE_PPB_TO_UGM3

# ---------------- Stage 08: co-exposure ----------------
# Wilner et al. 2025 Sci Data, Harvard Dataverse doi:10.7910/DVN/DWILBW
WFBZ_DIR     <- file.path(RAW_DIR, "wfbz")
WFBZ_GEOJSON <- file.path(WFBZ_DIR, "wfbz_disasters_2000-2025.geojson")
COEXP_SUBDIR <- switch(OZONE_MAIN, liu = "coexposure_outputs_liu", liumax = "coexposure_outputs_liumax",
  wang = "coexposure_outputs_wang137")
# Smoke day rule for the multi-hazard counts. The main analysis counts a smoke day when the
# district's smoke PM2.5 is above 0. Two sensitivity analyses rerun steps 08-15 in a parallel
# folder with a different daily smoke rule:
#   SMOKE_MAIN=gt5   smoke PM2.5 above 5 ug/m3 (folder ending _smokegt5)
#   SMOKE_MAIN=wave  smoke-wave days, days inside a run of 2+ consecutive days above
#                    15 ug/m3 (Casey et al. 2024) (folder ending _smokewave)
# In those folders the primary hazard set, days_smoke_gt0 and every multi-hazard count use the
# new rule. Heat, ozone, storm and burn days are unchanged, so only the smoke rule differs.
SMOKE_MAIN <- Sys.getenv("SMOKE_MAIN", "gt0")
stopifnot(SMOKE_MAIN %in% c("gt0", "gt5", "wave"))
if (SMOKE_MAIN == "gt5") COEXP_SUBDIR <- paste0(COEXP_SUBDIR, "_smokegt5")
if (SMOKE_MAIN == "wave") COEXP_SUBDIR <- paste0(COEXP_SUBDIR, "_smokewave")
# Coexposure window for the multi-hazard counts. 1 (main): hazards co-occur when they fall on
# the same day. 2: the same day or adjacent days (Hu et al. 2025), in a folder ending _window2day.
COEXP_DAYS <- as.integer(Sys.getenv("COEXP_DAYS", "1"))
stopifnot(COEXP_DAYS %in% c(1L, 2L))
if (COEXP_DAYS == 2L) COEXP_SUBDIR <- paste0(COEXP_SUBDIR, "_window2day")
COEXP_SUBDIR <- Sys.getenv("COEXP_SUBDIR_OVERRIDE", COEXP_SUBDIR)   # for tests against another run
COEXP_DIR <- file.path(DERIVED_DIR, COEXP_SUBDIR)
FINAL_DIR <- file.path(COEXP_DIR, "final_analytic_panel")

# ---------------- Storm days (step 04b) ----------------
# A storm (hurricane) day needs hourly wind of 18 (33) m/s in the district, and the storm's own recorded maximum wind must reach the
# same value in the same hour ("hour", main analysis) or at some hour of that date ("date"). "none" drops this condition.
# Dates use the clock time of each district ("local", main analysis) or one UTC offset per state without daylight saving time ("standard").
STORM_STRENGTH_RULE <- Sys.getenv("STORM_STRENGTH_RULE", "hour"); stopifnot(STORM_STRENGTH_RULE %in% c("none", "date", "hour"))
STORM_DATE_ZONE <- Sys.getenv("STORM_DATE_ZONE", "local"); stopifnot(STORM_DATE_ZONE %in% c("standard", "local"))

# ---------------- Analysis window (steps 11 onward) ----------------
# The main analysis covers every year in the panel, 2010-2023. The shorter window
# 2013-2022 is a sensitivity analysis: run any step with ANALYSIS_WINDOW=2013_2022.
# 2011 and 2012 were the hottest years in the panel and 2013-2014 among the calmest, so the
# start year changes the heat and multi-hazard trends (see R/18_trend_windows.R).
MAIN_YEARS        <- 2010:2023
SENSITIVITY_YEARS <- 2013:2022
ANALYSIS_WINDOW   <- Sys.getenv("ANALYSIS_WINDOW", "main")
stopifnot(ANALYSIS_WINDOW %in% c("main", "2013_2022"))
ANALYSIS_YEARS <- if (ANALYSIS_WINDOW == "main") MAIN_YEARS else SENSITIVITY_YEARS
# Wang ozone only covers 2013-2022, so its runs keep to those years.
if (OZONE_MAIN == "wang") ANALYSIS_YEARS <- intersect(ANALYSIS_YEARS, OZONE_YEARS)
ANALYSIS_START <- min(ANALYSIS_YEARS)
ANALYSIS_END   <- max(ANALYSIS_YEARS)
WINDOW_TAG     <- sprintf("%d_%d", ANALYSIS_START, ANALYSIS_END)
WINDOW_LABEL   <- sprintf("%d-%d", ANALYSIS_START, ANALYSIS_END)
# CCD finance (F-33) ends in 2020, so finance models use every analysis year through 2020.
FINANCE_YEARS  <- intersect(ANALYSIS_YEARS, 2010:2020)
# Results for the main window go in COEXP_DIR as before. Results for the sensitivity window go
# in a parallel folder, so both sets can sit side by side.
RESULTS_DIR       <- if (ANALYSIS_WINDOW == "main") COEXP_DIR else file.path(COEXP_DIR, paste0("window_", WINDOW_TAG))
RESULTS_FINAL_DIR <- file.path(RESULTS_DIR, "final_analytic_panel")
SENS_RESULTS_DIR  <- file.path(COEXP_DIR, "window_2013_2022")
# Early and late halves of the window, for the early-versus-late comparison (Table S3) and the
# recent-period urbanicity table (Table S7). 2010-2023 splits into 2010-2016 and 2017-2023.
EARLY_YEARS <- ANALYSIS_YEARS[seq_len(ceiling(length(ANALYSIS_YEARS) / 2))]
LATE_YEARS  <- setdiff(ANALYSIS_YEARS, EARLY_YEARS)
EARLY_LABEL <- sprintf("%d-%d", min(EARLY_YEARS), max(EARLY_YEARS))
LATE_LABEL  <- sprintf("%d-%d", min(LATE_YEARS), max(LATE_YEARS))

# ---------------- Stage 09: urban areas ----------------
URBAN_TMP_DIR <- file.path(RAW_DIR, "tmp_urban_areas_2020")

# ---------------- Stage 10: District Cost Database ----------------
# School Finance Indicators Database (Albert Shanker Institute and Rutgers), 2026 v6 release.
DCD_DIR      <- file.path(RAW_DIR, "dcd")
DCD_XLSX     <- file.path(DCD_DIR, "districtcostdatabase_2026.xlsx")
DCD_URL      <- "https://schoolfinancedata.org/sites/default/files/data/districtcostdatabase_2026.xlsx"
DCD_CODEBOOK <- file.path(DCD_DIR, "dcd_codebook_2026.pdf")
DCD_CODEBOOK_URL <- "https://schoolfinancedata.org/sites/default/files/data/dcd_codebook_2026.pdf"

# ---------------- Stage 13: state facility case studies ----------------
# Colorado: CDE Statewide Facility Assessment export, obtained by email from CDE Capital Construction
CO_FACILITIES_XLSX <- file.path(RAW_DIR, "state_facilities", "colorado", "260212-Statewide_School_Results.xlsx")

# ---------------- helpers ----------------
# For scripts that resume part way: a finished piece is reused only if it is newer than the files it was made from and,
# when run_all.R rebuilds the step, newer than the start of that rebuild (R/pipeline_state.R).
cache_ok <- function(files, made_from = character()) {
  since <- suppressWarnings(as.numeric(Sys.getenv("PIPELINE_REBUILD_SINCE")))
  after <- max(c(as.numeric(file.info(made_from[file.exists(made_from)])$mtime), since, -Inf), na.rm = TRUE)
  t <- as.numeric(file.info(files)$mtime)
  !is.na(t) & t >= after
}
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

# Colorado HVAC case study (R/13d, R/13h): which cooling measure is the main outcome.
#   "central"      the campus has central cooling (chillers, cooling towers, chilled water,
#                  rooftop or packaged units over 5 tons, furnaces with AC, VRF and similar)
#   "refrigerated" the campus has any refrigerated system, even one small split unit
# The other measure is fitted as a sensitivity.
COOLING_MAIN <- Sys.getenv("COOLING_MAIN", "central")
stopifnot(COOLING_MAIN %in% c("central", "refrigerated"))
COOLING_LABELS <- c(central = "Campus lacks central cooling (pp)", refrigerated = "Campus has no refrigerated cooling (pp)")
COOLING_SHORT  <- c(central = "without central cooling", refrigerated = "without any refrigerated cooling")
COOLING_SENS   <- setdiff(names(COOLING_LABELS), COOLING_MAIN)

# Dollars. Finance outcomes (Urban Institute F-33 revenue, spending and debt per pupil) and the
# District Cost Database funding gap are reported in current-year dollars. The main analysis
# converts every per-pupil dollar amount to 2020 dollars with the BLS CPI-U annual average
# (series CUUR0000SA0, U.S. city average, all items, 1982-84 = 100). Set FINANCE_DOLLARS=nominal
# to keep current-year dollars.
FINANCE_DOLLARS <- Sys.getenv("FINANCE_DOLLARS", "2020")
stopifnot(FINANCE_DOLLARS %in% c("2020", "nominal"))
CPI_U_ANNUAL <- c(`2009` = 214.537, `2010` = 218.056, `2011` = 224.939, `2012` = 229.594, `2013` = 232.957,
                  `2014` = 236.736, `2015` = 237.017, `2016` = 240.007, `2017` = 245.120, `2018` = 251.107,
                  `2019` = 255.657, `2020` = 258.811, `2021` = 270.970, `2022` = 292.655, `2023` = 304.702)
DOLLAR_LABEL <- if (FINANCE_DOLLARS == "2020") "2020 dollars" else "nominal dollars"
# Multiply a current-year dollar amount by this factor to express it in 2020 dollars.
to_2020_factor <- function(year) unname(CPI_U_ANNUAL["2020"] / CPI_U_ANNUAL[as.character(year)])

# Standard errors for the national models. The primary analysis clusters by state, because districts
# share weather, smoke plumes and state funding systems. NATIONAL_CLUSTER=district reproduces the
# district-clustered errors reported in the Supporting Information. Colorado campus models keep
# district clustering in their own scripts.
NATIONAL_CLUSTER <- Sys.getenv("NATIONAL_CLUSTER", "state")
state_of <- function(x) substr(formatC(as.integer(gsub("[^0-9]", "", as.character(x))), width = 7, flag = "0"), 1, 2)
NAT_CL <- if (NATIONAL_CLUSTER == "district") ~join_id else ~state_of(join_id)

# Label for storm days in figures and tables. The data columns and the result files keep the short name "Tropical storm".
STORM_LABEL <- "Cyclone-associated strong wind"
storm_label <- function(x, wrap = FALSE) {
  f <- function(z) sub("^Tropical (cyclone / )?storm$", if (wrap) sub("associated ", "associated\n", STORM_LABEL) else STORM_LABEL, z, ignore.case = TRUE)
  if (is.factor(x)) factor(f(as.character(x)), levels = f(levels(x))) else f(x)
}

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
