# ============================================================
# 03_smoke.R
# Childs et al. daily smoke PM2.5 (10 km grid) -> district daily + annual
#
# Lifted from SchoolDistricts.Rmd ("#Join with Marissa Childs fire data" lines 793-1145).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (7 lines, each marked "# CHANGED").
#   - stops early with a clear message if the 10 km grid or the prediction .rds is missing.
# ============================================================

source(here::here("R", "00_config.R"))
require_input(SMOKE_GRID_SHP, "Download the 10 km grid from the Stanford ECHO Lab (https://www.stanfordecholab.com/wildfire_smoke) and put or symlink the 10km_grid_wgs84 folder in data/raw.")  # CHANGED
require_input(SMOKE_PRED_RDS, "Download the daily 10 km smoke PM2.5 predictions (2006-2023) from the Stanford ECHO Lab (https://www.stanfordecholab.com/wildfire_smoke) and put or symlink the .rds in data/raw/smoke.")  # CHANGED

# ---------------------------------------------------------------
# #Join with Marissa Childs fire data  (Rmd lines 793-1145)
# ---------------------------------------------------------------

# ============================================================
# Childs daily smoke PM2.5 (10km grid) -> US school districts
# DAILY + ANNUAL SUMMARIES
#
# UPDATED:
# - Uses district_saipe_panel_final.RData directly
# - Assigns each district-year to a 10km grid cell
# - Builds full district x day panel for 2010-2023
# - Left-joins smoke predictions and sets missing smokePM_pred = 0
# - Outputs:
#     1) district_smoke_daily
#     2) district_smoke_annual
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(dplyr)
})

# ---------------------------
# PATHS
# ---------------------------
district_panel_rdata <- DISTRICT_PANEL_RDATA  # CHANGED: path from R/00_config.R

grid_shp <- SMOKE_GRID_SHP  # CHANGED: path from R/00_config.R

pred_rds <- SMOKE_PRED_RDS  # CHANGED: path from R/00_config.R

# outputs
out_daily_rdata <- file.path(DERIVED_DIR, "district_smoke_daily.RData")  # CHANGED: path from R/00_config.R

out_daily_csv <- file.path(DERIVED_DIR, "district_smoke_daily.csv")  # CHANGED: path from R/00_config.R

out_annual_rdata <- file.path(DERIVED_DIR, "district_smoke_annual.RData")  # CHANGED: path from R/00_config.R

out_annual_csv <- file.path(DERIVED_DIR, "district_smoke_annual.csv")  # CHANGED: path from R/00_config.R

# ---------------------------
# OPTIONS
# ---------------------------
start_date_use <- as.Date("2010-01-01")
end_date_use   <- as.Date("2023-12-31")

exclude_nonconus <- FALSE

# ---------------------------
# LOAD DISTRICT PANEL
# ---------------------------
load(district_panel_rdata)

stopifnot(exists("district_saipe_panel_final"))

# ---------------------------
# 1) SCHOOL DISTRICT GEOMETRIES
# ---------------------------
districts_sf <- district_saipe_panel_final %>%
  st_make_valid() %>%
  st_transform(4326) %>%
  mutate(
    join_id = as.character(join_id),
    district_id = as.character(district_id),
    state_fips = as.character(state_fips),
    year = as.integer(year),
    district_uid = paste0(year, "_", join_id)
  )

if (isTRUE(exclude_nonconus)) {
  districts_sf <- districts_sf %>%
    filter(!(state_fips %in% c("02", "15", "72")))
}

districts_sf <- districts_sf %>%
  group_by(district_uid) %>%
  slice(1) %>%
  ungroup()

cat("District-year rows for smoke join:", nrow(districts_sf), "\n")

cat(
  "District years in geometry file:",
  paste(sort(unique(districts_sf$year)), collapse = ", "),
  "\n"
)

# ---------------------------
# 2) READ 10km GRID
# ---------------------------
grid <- st_read(grid_shp, quiet = TRUE) %>%
  st_make_valid()

if (!("ID" %in% names(grid))) {
  stop("Grid shapefile must contain field 'ID'")
}

# ---------------------------
# 3) CENTROID JOIN DISTRICTS TO GRID
# ---------------------------
districts_g <- st_transform(districts_sf, st_crs(grid))

districts_cent <- st_centroid(districts_g)

districts_id <- st_join(
  districts_cent,
  grid[, c("ID")],
  join = st_intersects,
  left = TRUE
)

# nearest-neighbor fallback
miss <- which(is.na(districts_id$ID))

if (length(miss) > 0) {
  nn <- st_nearest_feature(districts_cent[miss, ], grid)
  districts_id$ID[miss] <- grid$ID[nn]
}

district_lookup <- as.data.table(st_drop_geometry(districts_id))

setnames(district_lookup, "ID", "grid_id_10km")

cat(
  "District-year rows after grid assignment:",
  nrow(district_lookup),
  "\n"
)

cat(
  "Missing grid IDs:",
  sum(is.na(district_lookup$grid_id_10km)),
  "\n"
)

# ---------------------------
# 4) READ SMOKE PREDICTIONS
# ---------------------------
pred <- as.data.table(readRDS(pred_rds))

pred[, date := as.Date(date)]

pred <- pred[
  date >= start_date_use &
    date <= end_date_use,
  .(grid_id_10km, date, smokePM_pred)
]

cat("Prediction rows retained:", nrow(pred), "\n")

cat(
  "Prediction date range:",
  as.character(min(pred$date)),
  "to",
  as.character(max(pred$date)),
  "\n"
)

# ---------------------------
# 5) FULL DISTRICT x DATE PANEL
# ---------------------------
district_lookup_smoke <- district_lookup[
  year >= as.integer(format(start_date_use, "%Y")) &
    year <= as.integer(format(end_date_use, "%Y"))
]

all_dates <- seq(start_date_use, end_date_use, by = "day")

panel <- CJ(
  district_uid = district_lookup_smoke$district_uid,
  date = all_dates,
  unique = TRUE
)

panel <- merge(
  panel,
  district_lookup_smoke,
  by = "district_uid",
  all.x = TRUE
)

# keep only dates within district year
panel[, panel_year := as.integer(format(date, "%Y"))]

panel <- panel[panel_year == year]

panel[, panel_year := NULL]

cat(
  "Rows in district-date panel before smoke join:",
  nrow(panel),
  "\n"
)

# ---------------------------
# 6) JOIN SMOKE TO DISTRICT-DAILY PANEL
# ---------------------------
setkey(pred, grid_id_10km, date)
setkey(panel, grid_id_10km, date)

district_smoke_daily <- pred[panel]

district_smoke_daily[
  is.na(smokePM_pred),
  smokePM_pred := 0
]

setcolorder(
  district_smoke_daily,
  c(
    "district_uid",
    "join_id",
    "district_id",
    "year",
    "date",
    "grid_id_10km",
    "smokePM_pred",
    setdiff(
      names(district_smoke_daily),
      c(
        "district_uid",
        "join_id",
        "district_id",
        "year",
        "date",
        "grid_id_10km",
        "smokePM_pred"
      )
    )
  )
)

cat(
  "Rows in district_smoke_daily:",
  nrow(district_smoke_daily),
  "\n"
)

# ---------------------------
# 7) DAILY DIAGNOSTICS
# ---------------------------
smoke_diag_year <- district_smoke_daily[
  ,
  .(
    n_rows = .N,
    n_unique_districts = uniqueN(district_uid),
    mean_smoke = mean(smokePM_pred, na.rm = TRUE),
    max_smoke = max(smokePM_pred, na.rm = TRUE),
    pct_zero = mean(smokePM_pred == 0, na.rm = TRUE)
  ),
  by = year
][order(year)]

print(smoke_diag_year)

# ---------------------------
# 8) CREATE ANNUAL SMOKE SUMMARIES
# ---------------------------
district_smoke_annual <- district_smoke_daily[
  ,
  .(
    smokePM_annual_mean = mean(smokePM_pred, na.rm = TRUE),
    smokePM_annual_sum = sum(smokePM_pred, na.rm = TRUE),
    smokePM_annual_max = max(smokePM_pred, na.rm = TRUE),
    smokePM_days_gt0 = sum(smokePM_pred > 0, na.rm = TRUE),
    smokePM_days_gt5 = sum(smokePM_pred > 5, na.rm = TRUE),
    smokePM_days_gt10 = sum(smokePM_pred > 10, na.rm = TRUE)
  ),
  by = .(
    district_uid,
    year,
    join_id,
    district_id
  )
]

# ---------------------------
# 9) SAVE OUTPUTS
# ---------------------------
save(
  district_smoke_daily,
  smoke_diag_year,
  file = out_daily_rdata
)

save(
  district_smoke_annual,
  file = out_annual_rdata
)

fwrite(
  district_smoke_daily,
  out_daily_csv
)

fwrite(
  district_smoke_annual,
  out_annual_csv
)

# ---------------------------
# 10) FINAL CHECKS
# ---------------------------
cat("\nDONE.\n")

cat(
  "Saved daily smoke RData: ",
  out_daily_rdata,
  "\n",
  sep = ""
)

cat(
  "Saved daily smoke CSV: ",
  out_daily_csv,
  "\n",
  sep = ""
)

cat(
  "Saved annual smoke RData: ",
  out_annual_rdata,
  "\n",
  sep = ""
)

cat(
  "Saved annual smoke CSV: ",
  out_annual_csv,
  "\n",
  sep = ""
)

print(smoke_diag_year)

print(
  district_smoke_annual[
    1:min(10, .N)
  ]
)

cat("\nMissing annual smoke means by year:\n")

print(
  district_smoke_annual[
    ,
    .(
      n = .N,
      n_missing_smoke = sum(is.na(smokePM_annual_mean))
    ),
    by = year
  ][order(year)]
)
