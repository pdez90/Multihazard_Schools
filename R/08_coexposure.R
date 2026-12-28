# ============================================================
# 08_coexposure.R
# Daily heat, smoke, ozone, TC, wildfire burn -> district-day co-exposure and district-year dataset
#
# ============================================================

source(here::here("R", "00_config.R"))
source(here::here("R", "coexposure_helpers.R"))
require_input(WFBZ_GEOJSON, "Download wfbz_disasters_2000-2025.geojson from Harvard Dataverse (https://doi.org/10.7910/DVN/DWILBW) and put it in data/raw/wfbz.")

# ---------------------------------------------------------------
# #Creating co-exposures
# ---------------------------------------------------------------


# ============================================================
# DISTRICT x DAY HAZARD + WILDFIRE BURN + CO-EXPOSURES
#
# Uses already-created:
#   - district_saipe_panel_final.RData
#   - PRISM daily CSVs
#   - district_smoke_daily.RData / CSV
#   - the daily district ozone file named by OZONE_DAILY_CSV in R/00_config.R
#   - district_tc_stormr_outputs.RData
#   - ibtracs_NA_EP_clean_valid_for_stormr.csv
#   - wfbz_disasters_2000-2025.geojson
#
# Ozone exposure:
#   ozone_ge140_ugm3 = 1 if mean_ozone >= 70 ppb (137.2 ug/m3). The column keeps its
#   original name so downstream scripts read it unchanged.
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(dplyr)
  library(lubridate)
  library(fst)
})

options(timeout = 600)
sf::sf_use_s2(FALSE)

# ------------------------------------------------------------
# PATHS
# ------------------------------------------------------------
base_dir <- DERIVED_DIR

district_panel_rdata <- file.path(base_dir, "district_saipe_panel_final.RData")
prism_base_dir <- file.path(base_dir, "prism_district_outputs_all_years")

smoke_rdata <- file.path(base_dir, "district_smoke_daily.RData")
smoke_csv   <- file.path(base_dir, "district_smoke_daily.csv")

ozone_rdata <- OZONE_DAILY_RDATA  # main ozone input set by OZONE_MAIN in R/00_config.R
ozone_csv   <- OZONE_DAILY_CSV

tc_rdata <- file.path(base_dir, "tc_stormr_district/district_tc_stormr_outputs.RData")
ib_clean_valid_csv <- file.path(base_dir, "tc_stormr_district/ibtracs_NA_EP_clean_valid_for_stormr.csv")

wfbz_path <- WFBZ_GEOJSON

coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # folder depends on OZONE_MAIN
dir.create(coexp_dir, recursive = TRUE, showWarnings = FALSE)

out_daily_fst <- file.path(coexp_dir, "district_day_2010_2023_hazards_coexposures.fst")
out_daily_csv <- file.path(coexp_dir, "district_day_2010_2023_hazards_coexposures.csv")

out_year_fst <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023.fst")
out_year_csv <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023.csv")
out_year_rdata <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023.RData")

out_diag_csv <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023_diagnostics.csv")
out_burn_csv <- file.path(coexp_dir, "wildfire_burn_daily_districts_2010_2023.csv")
out_geom_gpkg <- file.path(coexp_dir, "district_geometry_2023_with_hazard_summaries.gpkg")

date_start <- as.Date("2010-01-01")
date_end   <- as.Date("2023-12-31")

# hours from UTC to local standard time by state, for storm dates (split states take the zone of most of their area)
utc_offset <- function(st) fcase(st %in% c("01","05","17","19","20","22","27","28","29","31","38","40","46","47","48","55"), -6,
                                 st %in% c("04","08","16","30","35","49","56"), -7, st %in% c("06","32","41","53"), -8, default = -5)

ozone_threshold_ugm3 <- OZONE_THRESHOLD_UGM3  # 137.2 ug/m3 = 70 ppb

# ------------------------------------------------------------
# HELPERS
# ------------------------------------------------------------
std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

pad_state <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%02d", as.integer(x[keep]))
  out
}

safe_num <- function(x) {
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- NA_real_
  out
}

fix_geom <- function(x) {
  x <- st_make_valid(x)
  x <- x[!st_is_empty(x), ]

  if (any(st_geometry_type(x) == "GEOMETRYCOLLECTION")) {
    x <- suppressWarnings(st_collection_extract(x, "POLYGON"))
  }

  if (all(st_geometry_type(x) %in% c("POLYGON", "MULTIPOLYGON"))) {
    x <- suppressWarnings(st_cast(x, "MULTIPOLYGON"))
  }

  x
}

make_combo_name <- function(prefix, vars) {
  paste0(prefix, "_", paste(vars, collapse = "__and__"))
}

add_combo_set <- function(dt, vars_use, prefix) {
  vars_use <- vars_use[vars_use %in% names(dt)]

  if (length(vars_use) < 2) {
    warning("Fewer than 2 variables for ", prefix, "; skipping combinations.")
    return(dt)
  }

  # Three-valued rules, so that an unknown hazard is never read as absent (R/coexposure_helpers.R)
  p <- flag_known_present(dt, vars_use)
  m <- flag_unknown(dt, vars_use)
  for (k in 0:length(vars_use)) set(dt, j = paste0(prefix, "_exactly_", k, "_hazards"), value = exactly_k(p, m, k))
  for (k in 2:length(vars_use)) set(dt, j = paste0(prefix, "_atleast_", k, "_hazards"), value = at_least_k(p, m, k))
  for (k in 2:length(vars_use)) for (vars_i in combn(vars_use, k, simplify = FALSE)) {
    set(dt, j = make_combo_name(prefix, vars_i), value = all_present(dt, vars_i))
  }
  dt
}

# ------------------------------------------------------------
# 1) DISTRICT-DAY SKELETON
# ------------------------------------------------------------
load(district_panel_rdata)
stopifnot(exists("district_saipe_panel_final"))

districts_panel <- district_saipe_panel_final %>%
  st_make_valid() %>%
  st_transform(4326) %>%
  mutate(
    join_id = std_join_id(join_id),
    district_id = as.character(district_id),
    state_fips = pad_state(state_fips),
    year = as.integer(year),
    district_uid = paste0(year, "_", join_id)
  ) %>%
  filter(
    year >= year(date_start),
    year <= year(date_end),
    !is.na(join_id)
  ) %>%
  group_by(district_uid, year, join_id, district_id) %>%
  slice(1) %>%
  ungroup()

district_lookup <- as.data.table(st_drop_geometry(districts_panel))[
  ,
  .(
    district_uid,
    year,
    join_id,
    district_id,
    district_name,
    state_fips,
    district_type,
    est_population_total,
    est_population_5_17,
    est_population_5_17_poverty,
    est_population_5_17_poverty_pct,
    est_population_5_17_pct
  )
]

# Each district-year gets the days of its own year only.
stopifnot(!anyDuplicated(district_lookup, by = c("join_id", "year")))
district_day <- district_lookup[, .(date = seq(as.Date(sprintf("%d-01-01", year)), as.Date(sprintf("%d-12-31", year)), by = "day")),
                                by = district_uid]
district_day <- merge(district_day, district_lookup, by = "district_uid", all.x = TRUE)

cat("District-day skeleton rows:", format(nrow(district_day), big.mark = ","), "\n")

# ------------------------------------------------------------
# 2) HEAT FROM PRISM
# ------------------------------------------------------------
prism_files <- list.files(
  prism_base_dir,
  pattern = "^district_prism_daily_.*\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

if (length(prism_files) != 168) stop("Expected 168 monthly PRISM files (2010-2023) in ", prism_base_dir, ", found ", length(prism_files))
require_input(PRISM_FINAL_CSV, "Run R/02b_prism_final_day.R.")
prism_files <- c(prism_files, PRISM_FINAL_CSV)

read_one_prism <- function(f) {
  x <- fread(f)
  setnames(x, names(x), tolower(names(x)))

  need <- c("join_id", "date", "tmax_daily")
  miss <- setdiff(need, names(x))

  if (length(miss) > 0) {
    stop("Missing PRISM columns in ", basename(f), ": ", paste(miss, collapse = ", "))
  }

  x[, join_id := std_join_id(join_id)]
  x[, date := as.Date(date)]
  x[, tmax_c := safe_num(tmax_daily)]
  x[, tmax_f := tmax_c * 9 / 5 + 32]

  x[
    date >= date_start & date <= date_end + 1L,  # one day past the panel: see the PRISM day label below
    .(join_id, date, tmax_c, tmax_f)
  ]
}

heat_daily <- rbindlist(
  lapply(prism_files, read_one_prism),
  use.names = TRUE,
  fill = TRUE
)

# PRISM labels a day by the morning it ends (12 UTC), so the maximum temperature labelled D is the afternoon of D - 1.
# 31 December 2023 therefore needs the file labelled 1 January 2024 (R/02b_prism_final_day.R). A district that leaves the
# panel has no file for the day after its last 31 December, so its heat on that one day is unknown.
heat_daily[, date := date - 1L]
heat_daily <- unique(heat_daily[date >= date_start & date <= date_end], by = c("join_id", "date"))
if (!heat_daily[date == date_end & !is.na(tmax_c), .N]) {
  stop("No PRISM temperature for ", date_end, ". Run R/02b_prism_final_day.R first.", call. = FALSE)
}

heat_daily[, year := year(date)]
heat_daily[, month := month(date)]

baseline <- heat_daily[
  year %in% 2010:2014 &
    month %in% 5:9 &
    !is.na(tmax_c),
  .(p95_tmax_c = as.numeric(quantile(tmax_c, 0.95, na.rm = TRUE, type = 7))),
  by = join_id
]

heat_daily <- merge(heat_daily, baseline, by = "join_id", all.x = TRUE)
# Districts with no May-September 2010-2014 PRISM record (mostly districts that first appear
# after 2014) have no heat baseline. Their heat days are unknown, not zero, so heat and every
# multi-hazard count are set to missing for them after aggregation.
heat_no_baseline_ids <- setdiff(unique(std_join_id(district_saipe_panel_final$join_id)), baseline$join_id)
cat("Districts with no heat baseline:", length(heat_no_baseline_ids), "\n")

# NA when the temperature or the district's threshold is missing
heat_daily[, heat_eh_paper := as.integer(tmax_c >= p95_tmax_c & tmax_f >= 90)]
heat_daily[is.na(tmax_c) | is.na(p95_tmax_c), heat_eh_paper := NA_integer_]

heat_daily <- heat_daily[, .(join_id, date, heat_eh_paper)]

cat("Heat rows:", format(nrow(heat_daily), big.mark = ","), "\n")

# ------------------------------------------------------------
# 3) SMOKE DAILY
# ------------------------------------------------------------
if (file.exists(smoke_rdata)) {
  load(smoke_rdata)
  smoke_daily <- as.data.table(copy(district_smoke_daily))
} else if (file.exists(smoke_csv)) {
  smoke_daily <- fread(smoke_csv)
} else {
  stop("Missing smoke daily file.")
}

setnames(smoke_daily, names(smoke_daily), tolower(names(smoke_daily)))

smoke_col <- intersect(
  c("smokepm_pred", "smokepm", "smoke_pm", "smokepm_daily"),
  names(smoke_daily)
)[1]

if (is.na(smoke_col)) {
  stop("Could not find smoke PM column.")
}

smoke_daily[, join_id := std_join_id(join_id)]
smoke_daily[, date := as.Date(date)]
smoke_daily[, smoke_value := safe_num(get(smoke_col))]

smoke_daily <- smoke_daily[
  date >= date_start & date <= date_end,
  .(
    join_id,
    date,
    # Step 03 writes 0 for days with no smoke, so NA here means that the smoke data do not cover the district.
    smoke_gt0 = as.integer(smoke_value > 0),
    smoke_gt5 = as.integer(smoke_value > 5),
    smoke_gt15 = as.integer(smoke_value > 15)
  )
]
# Smoke-wave days (Casey et al. 2024): days inside a run of 2 or more consecutive days with
# smoke PM2.5 above 15 ug/m3. Used only by the SMOKE_MAIN=wave sensitivity analysis.
setorder(smoke_daily, join_id, date)
smoke_daily[, run_id := cumsum(is.na(shift(join_id)) | join_id != shift(join_id) |
                                 date != shift(date) + 1L | !((smoke_gt15 == shift(smoke_gt15)) %in% TRUE))]
smoke_daily[, smoke_wave := as.integer(smoke_gt15 == 1L & .N >= 2L), by = run_id]
smoke_daily[, c("run_id", "smoke_gt15") := NULL]

cat("Smoke rows:", format(nrow(smoke_daily), big.mark = ","), "\n")

# ------------------------------------------------------------
# 4) OZONE DAILY — READ EXISTING DAILY MDA8 MEAN OZONE OUTPUT
# ------------------------------------------------------------
# Manuscript definition:
#   ozone exposure = district-days when daily MDA8 ozone >= 70 ppb.
#
# This section assumes the ozone file contains daily district-level area-weighted
# MDA8 ozone in ug/m3. It creates the exceedance indicator at the DAILY level,
# then the annual aggregation later sums ozone_ge140_ugm3 to
# days_ozone_ge140_ugm3.

if (!is.na(ozone_rdata) && file.exists(ozone_rdata)) {

  load(ozone_rdata)

  if (exists("district_ozone_daily_mean")) {
    ozone_daily <- as.data.table(copy(district_ozone_daily_mean))
  } else {
    stop("district_ozone_daily_mean not found inside: ", ozone_rdata)
  }

} else if (file.exists(ozone_csv)) {

  message("Ozone RData not found. Reading ozone CSV instead: ", ozone_csv)
  ozone_daily <- fread(ozone_csv)

} else {

  stop(
    "Could not find ozone daily mean file.\n",
    "Missing both:\n",
    ozone_rdata, "\n",
    ozone_csv
  )
}

setDT(ozone_daily)
setnames(ozone_daily, names(ozone_daily), tolower(names(ozone_daily)))

# Prefer explicit ug/m3 MDA8 names if they exist; otherwise use mean_ozone.
ozone_value_col <- intersect(
  c(
    "mean_ozone_ugm3",
    "mda8_ozone_ugm3",
    "mda8_o3_ugm3",
    "mean_mda8_ozone_ugm3",
    "mean_ozone"
  ),
  names(ozone_daily)
)[1]

if (is.na(ozone_value_col)) {
  stop(
    "Ozone daily file must contain a daily MDA8 district mean ozone column, ",
    "for example mean_ozone_ugm3, mda8_ozone_ugm3, or mean_ozone. Available columns:\n",
    paste(names(ozone_daily), collapse = ", ")
  )
}

need_ozone <- c("join_id", "date", ozone_value_col)
miss_ozone <- setdiff(need_ozone, names(ozone_daily))

if (length(miss_ozone) > 0) {
  stop("Ozone daily file missing: ", paste(miss_ozone, collapse = ", "))
}

ozone_daily[, join_id := std_join_id(join_id)]
ozone_daily[, date := as.Date(date)]
ozone_daily[, mean_ozone_ugm3 := safe_num(get(ozone_value_col)) * OZONE_DAILY_TO_UGM3]  # Liu ppb to ug/m3

# Keep one row per district-day. This prevents accidental duplicated ozone rows
# from inflating annual exceedance-day counts.
ozone_daily <- ozone_daily[
  date >= date_start &
    date <= date_end &
    !is.na(join_id) &
    !is.na(date),
  .(
    mean_ozone_ugm3 = mean(mean_ozone_ugm3, na.rm = TRUE)
  ),
  by = .(join_id, date)
]

ozone_daily[!is.finite(mean_ozone_ugm3), mean_ozone_ugm3 := NA_real_]

# Correct manuscript exceedance indicator:
# daily district MDA8 ozone >= 70 ppb.
ozone_daily[
  ,
  ozone_ge140_ugm3 := as.integer(mean_ozone_ugm3 >= ozone_threshold_ugm3)  # NA when ozone is missing
]

# Backward-compatible alias used in annual summary sections.
ozone_daily[, mean_ozone := mean_ozone_ugm3]

ozone_daily <- ozone_daily[
  ,
  .(
    join_id,
    date,
    mean_ozone,
    mean_ozone_ugm3,
    ozone_ge140_ugm3
  )
]

ozone_daily_diag <- ozone_daily[
  ,
  .(
    n_district_days = .N,
    n_nonmissing_ozone = sum(!is.na(mean_ozone_ugm3)),
    pct_nonmissing_ozone = mean(!is.na(mean_ozone_ugm3)),
    mean_ozone_ugm3 = mean(mean_ozone_ugm3, na.rm = TRUE),
    p95_ozone_ugm3 = as.numeric(quantile(mean_ozone_ugm3, 0.95, na.rm = TRUE, names = FALSE)),
    max_ozone_ugm3 = max(mean_ozone_ugm3, na.rm = TRUE),
    n_exceedance_days = sum(ozone_ge140_ugm3 == 1L, na.rm = TRUE),
    pct_exceedance_district_days = 100 * mean(ozone_ge140_ugm3 == 1L, na.rm = TRUE)
  ),
  by = .(year = year(date))
][order(year)]

cat("Ozone rows:", format(nrow(ozone_daily), big.mark = ","), "\n")
cat("Ozone value column used:", ozone_value_col, "\n")
cat("Ozone threshold used:", ozone_threshold_ugm3, "ug/m3\n")
cat("Ozone years:", paste(sort(unique(format(ozone_daily$date, "%Y"))), collapse = ", "), "\n")
cat("\nOzone daily exceedance diagnostics:\n")
print(ozone_daily_diag)

# ------------------------------------------------------------
# 5) TROPICAL CYCLONE DAILY
# ------------------------------------------------------------
load(tc_rdata)

tc_obj_name <- NULL

for (obj in c("district_tc_storm_exposure_stormr", "district_tc_exposure", "tc_storm_exposure")) {
  if (exists(obj)) {
    tc_obj_name <- obj
    break
  }
}

if (is.null(tc_obj_name)) {
  stop("No storm-level TC exposure object found.")
}

tc_exp <- as.data.table(copy(get(tc_obj_name)))
setnames(tc_exp, names(tc_exp), tolower(names(tc_exp)))

tc_exp[, join_id := std_join_id(join_id)]

storm_id_col_tc <- intersect(c("storm_id", "storm_uid"), names(tc_exp))[1]
if (is.na(storm_id_col_tc)) {
  stop("TC exposure object must contain storm_id or storm_uid.")
}
tc_exp[, storm_id := as.character(get(storm_id_col_tc))]

tc_exp[, tc_storm_or_hurricane := as.integer(
  if ("tc_area_frac_exp18" %in% names(tc_exp)) {
    !is.na(tc_area_frac_exp18) & tc_area_frac_exp18 > 0
  } else if ("tc_exposed_ts" %in% names(tc_exp)) {
    tc_exposed_ts == 1
  } else {
    FALSE
  }
)]

tc_exp[, tc_hurricane := as.integer(
  if ("tc_area_frac_exp33" %in% names(tc_exp)) {
    !is.na(tc_area_frac_exp33) & tc_area_frac_exp33 > 0
  } else if ("tc_exposed_cat1" %in% names(tc_exp)) {
    tc_exposed_cat1 == 1
  } else {
    FALSE
  }
)]

tc_exp <- unique(
  tc_exp[
    tc_storm_or_hurricane == 1 | tc_hurricane == 1,
    .(join_id, storm_id, tc_storm_or_hurricane, tc_hurricane)
  ],
  by = c("join_id", "storm_id")
)

ib <- fread(ib_clean_valid_csv)
setnames(ib, names(ib), tolower(names(ib)))

storm_id_col <- intersect(c("storm_uid", "storm_id"), names(ib))[1]
time_col <- intersect(c("iso_time", "isotime", "time", "iso_datetime"), names(ib))[1]

if (is.na(storm_id_col) || is.na(time_col)) {
  stop("Could not identify storm ID or time column in IBTrACS valid file.")
}

ib[, storm_id := as.character(get(storm_id_col))]
ib[, storm_time := as.POSIXct(get(time_col), tz = "UTC")]

# Storm days. A district has a storm day on each local date when wind of at least 18 m/s touched any part of it, and a hurricane day
# at 33 m/s, from the hourly wind fields of R/04b.
#
# Two other rules are kept for comparison, both based on the whole-storm exposure of R/04, which StormR smooths over about 23 km:
#   track     a storm day on each local date when a track point lay within TC_NEAR_KM of the district's boundary (or came closest, if none did);
#             a hurricane day also needs track winds of at least 64 kt on that date. Saved in storm_days_track_rule.fst and compared in R/25.
#   lifetime  every date from the storm's first to its last track point, for districts with at least one storm day
TC_NEAR_KM <- 300
ib[, date := as.Date(storm_time)]
ib[, season_num := as.integer(sub("^[A-Z]+_.*_([0-9]{4})_[^_]+$", "\\1", storm_id))]
tc_exp[, season := as.integer(sub("^[A-Z]+_.*_([0-9]{4})_[^_]+$", "\\1", storm_id))]
tc_exp <- tc_exp[!is.na(season) & storm_id %in% ib$storm_id]

storm_dates <- ib[
  !is.na(storm_id) & !is.na(storm_time),
  .(storm_start = as.Date(min(storm_time, na.rm = TRUE)), storm_end = as.Date(max(storm_time, na.rm = TRUE))),
  by = storm_id
]
tc_hourly <- fread(file.path(TC_OUT_DIR, "storm_days_hourly.csv"), colClasses = list(character = "join_id"))
tc_hourly[, `:=`(join_id = std_join_id(join_id), date = as.Date(date), storm_id = storm_uid)]
if (length(setdiff(unique(tc_hourly$storm_id), unique(tc_exp$storm_id))) || length(setdiff(unique(tc_exp[season >= 2010, storm_id]), sub("\\.fst$", "", list.files(file.path(TC_OUT_DIR, "storm_wind_hours"), "\\.fst$"))))) {
  stop("storm_days_hourly.csv does not match the storms of R/04. Run R/04b_storm_days.R again.")
}
tc_life <- merge(tc_hourly[, .(tc_storm_or_hurricane = as.integer(any(hours_18 > 0)), tc_hurricane = as.integer(any(hours_33 > 0))), by = .(join_id, storm_id)],
                 storm_dates, by = "storm_id")
tc_daily_lifetime <- if (nrow(tc_life) == 0) {
  data.table(join_id = character(), date = as.Date(character()),
             tc_storm_or_hurricane_lifetime = integer(), tc_hurricane_lifetime = integer())
} else {
  tc_life[, .(date = seq(storm_start, storm_end, by = "day")), by = .(join_id, storm_id, tc_storm_or_hurricane, tc_hurricane)][
    date >= date_start & date <= date_end,
    .(tc_storm_or_hurricane_lifetime = as.integer(any(tc_storm_or_hurricane == 1L)),
      tc_hurricane_lifetime = as.integer(any(tc_hurricane == 1L))),
    by = .(join_id, date)]
}

old_s2_tc <- sf::sf_use_s2(); sf::sf_use_s2(FALSE)
tc_geom <- districts_panel %>% dplyr::select(join_id, year) %>% st_transform(5070)
tc_geom <- tc_geom[tc_geom$join_id %in% unique(tc_exp$join_id), ]
ib_sf <- st_transform(st_as_sf(ib[!is.na(lon) & !is.na(lat), .(storm_id, storm_time, wind, lon, lat)],
                               coords = c("lon", "lat"), crs = 4326), 5070)  # storm_time kept for local dates
tc_near_list <- lapply(split(tc_exp, by = "storm_id"), function(ee) {
  sid <- ee$storm_id[1]
  pts <- ib_sf[ib_sf$storm_id == sid, ]
  gg <- tc_geom[tc_geom$year == ee$season[1] & tc_geom$join_id %in% ee$join_id, ]
  if (nrow(pts) == 0 || nrow(gg) == 0) return(NULL)
  dkm <- matrix(as.numeric(st_distance(gg, pts)), nrow = nrow(gg)) / 1000
  out <- rbindlist(lapply(seq_len(nrow(gg)), function(k) {
    d <- dkm[k, ]
    near <- d <= TC_NEAR_KM
    if (!any(near)) near <- d == min(d)
    hur_ok <- near & pts$wind >= 64
    if (!any(hur_ok)) hur_ok <- near & d == min(d[near])
    pdate <- as.Date(pts$storm_time + 3600 * utc_offset(substr(gg$join_id[k], 1, 2)))  # local date, not UTC date
    data.table(join_id = gg$join_id[k], date = pdate[near], hur_date = pdate[near] %in% pdate[hur_ok])
  }))
  out <- merge(out, ee[, .(join_id, tc_storm_or_hurricane, tc_hurricane)], by = "join_id")
  out[, .(tc_storm_or_hurricane = as.integer(any(tc_storm_or_hurricane == 1L)),
          tc_hurricane = as.integer(any(tc_hurricane == 1L & hur_date))), by = .(join_id, date)]
})
sf::sf_use_s2(old_s2_tc)
tc_daily <- rbindlist(tc_near_list, fill = TRUE)
if (nrow(tc_daily) == 0) {
  tc_daily <- data.table(join_id = character(), date = as.Date(character()),
                         tc_storm_or_hurricane = integer(), tc_hurricane = integer())
}
tc_track <- tc_daily[date >= date_start & date <= date_end,
                     .(tc_storm_or_hurricane = max(tc_storm_or_hurricane), tc_hurricane = max(tc_hurricane)),
                     by = .(join_id, date)]
write_fst(tc_track, file.path(COEXP_DIR, "storm_days_track_rule.fst"))
tc_daily <- tc_hourly[date >= date_start & date <= date_end & hours_18 > 0,
                      .(tc_storm_or_hurricane = 1L, tc_hurricane = as.integer(any(hours_33 > 0))), by = .(join_id, date)]
tc_daily <- merge(tc_daily, tc_daily_lifetime, by = c("join_id", "date"), all = TRUE)
for (cc in c("tc_storm_or_hurricane", "tc_hurricane", "tc_storm_or_hurricane_lifetime", "tc_hurricane_lifetime")) {
  tc_daily[is.na(get(cc)), (cc) := 0L]
}
cat("TC storm days (hourly wind):", sum(tc_daily$tc_storm_or_hurricane), " near-track rule:", sum(tc_track$tc_storm_or_hurricane),
    " whole-lifetime rule:", sum(tc_daily$tc_storm_or_hurricane_lifetime), "\n")

cat("TC daily rows:", format(nrow(tc_daily), big.mark = ","), "\n")

# ------------------------------------------------------------
# 6) WILDFIRE BURN DAILY
# ------------------------------------------------------------
if (!file.exists(wfbz_path)) {

  stop("Wildfire burn file not found: ", wfbz_path)

} else {

  wfbz <- st_read(wfbz_path, quiet = TRUE)
  names(wfbz) <- tolower(names(wfbz))
  wfbz <- fix_geom(wfbz)

  # name the date columns explicitly instead of finding them with regular
  # expressions, which picked these same two columns from the 2000-2025 release.
  ign_col <- "wildfire_ignition_date"     # earliest recorded ignition date
  con_col <- "wildfire_containment_date"  # earliest recorded containment date
  if (!all(c(ign_col, con_col) %in% names(wfbz))) ign_col <- NA_character_  # falls through to the existing check below

  if (is.na(ign_col) || is.na(con_col)) {
    stop(
      "Could not identify wildfire start/end columns. Available columns:\n",
      paste(names(wfbz), collapse = ", ")
    )
  }

  wfbz[[ign_col]] <- as.Date(wfbz[[ign_col]])
  wfbz[[con_col]] <- as.Date(wfbz[[con_col]])

  wfbz[[ign_col]][is.na(wfbz[[ign_col]])] <- wfbz[[con_col]][is.na(wfbz[[ign_col]])]
  wfbz[[con_col]][is.na(wfbz[[con_col]])] <- wfbz[[ign_col]][is.na(wfbz[[con_col]])]

  wfbz <- wfbz[
    !is.na(wfbz[[ign_col]]) &
      !is.na(wfbz[[con_col]]) &
      wfbz[[con_col]] >= wfbz[[ign_col]] &
      wfbz[[con_col]] >= date_start &
      wfbz[[ign_col]] <= date_end,
  ]

  if (nrow(wfbz) == 0) {

    burn_daily <- data.table(
      join_id = character(),
      date = as.Date(character()),
      wildfire_burn_any = integer()
    )

  } else {

    districts_burn <- districts_panel %>%
      dplyr::select(join_id, year, geometry) %>%
      group_by(join_id) %>%
      slice_max(order_by = year, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      st_transform(5070) %>%
      fix_geom()

    wfbz_aea <- wfbz %>%
      st_transform(5070) %>%
      fix_geom()

    hits <- suppressWarnings(st_intersects(districts_burn, wfbz_aea))

    burn_pairs <- rbindlist(lapply(seq_along(hits), function(i) {
      if (length(hits[[i]]) == 0) return(NULL)

      data.table(
        join_id = districts_burn$join_id[i],
        fire_row = hits[[i]]
      )
    }), fill = TRUE)

    if (is.null(burn_pairs) || nrow(burn_pairs) == 0) {

      burn_daily <- data.table(
        join_id = character(),
        date = as.Date(character()),
        wildfire_burn_any = integer()
      )

    } else {

      fire_dates <- data.table(
        fire_row = seq_len(nrow(wfbz_aea)),
        fire_start = as.Date(wfbz_aea[[ign_col]]),
        fire_end = as.Date(wfbz_aea[[con_col]])
      )

      burn_pairs <- merge(burn_pairs, fire_dates, by = "fire_row", all.x = TRUE)

      burn_pairs <- burn_pairs[
        !is.na(fire_start) &
          !is.na(fire_end) &
          fire_end >= date_start &
          fire_start <= date_end
      ]

      burn_daily <- rbindlist(lapply(seq_len(nrow(burn_pairs)), function(i) {
        rr <- burn_pairs[i]

        data.table(
          join_id = rr$join_id,
          date = seq(
            max(rr$fire_start, date_start),
            min(rr$fire_end, date_end),
            by = "day"
          ),
          wildfire_burn_any = 1L
        )
      }), fill = TRUE)

      burn_daily <- unique(burn_daily, by = c("join_id", "date"))
    }
  }
}

fwrite(burn_daily, out_burn_csv)

cat("Burn daily rows:", format(nrow(burn_daily), big.mark = ","), "\n")

# ------------------------------------------------------------
# 7) MERGE DAILY HAZARDS
# ------------------------------------------------------------
daily <- merge(district_day, heat_daily, by = c("join_id", "date"), all.x = TRUE)
daily <- merge(daily, smoke_daily, by = c("join_id", "date"), all.x = TRUE)
daily <- merge(daily, ozone_daily, by = c("join_id", "date"), all.x = TRUE)
daily <- merge(daily, tc_daily, by = c("join_id", "date"), all.x = TRUE)
daily <- merge(daily, burn_daily, by = c("join_id", "date"), all.x = TRUE)
# Smoke threshold sensitivity (SMOKE_MAIN=gt5, see R/00_config.R): the primary set's smoke
# flag uses the >5 ug/m3 rule, so every primary multi-hazard count follows it.
if (SMOKE_MAIN == "gt5") daily[, smoke_gt0 := smoke_gt5]
if (SMOKE_MAIN == "wave") daily[, smoke_gt0 := smoke_wave]
daily[, smoke_wave := NULL]

hazard_flags <- c(
  "heat_eh_paper",
  "smoke_gt0",
  "smoke_gt5",
  "ozone_ge140_ugm3",
  "tc_storm_or_hurricane",
  "tc_hurricane",
  "tc_storm_or_hurricane_lifetime",
  "tc_hurricane_lifetime",
  "wildfire_burn_any"
)

miss_flags <- setdiff(hazard_flags, names(daily))
if (length(miss_flags)) stop("Hazard flags missing from the daily file: ", paste(miss_flags, collapse = ", "))
# Storms and fires come from lists of events, so a day without a listed event is a known 0. Temperature, smoke and
# ozone are measured fields, so a day without a value stays NA.
event_flags <- grep("^tc_|^wildfire_", hazard_flags, value = TRUE)
for (cc in event_flags) set(daily, which(is.na(daily[[cc]])), cc, 0L)
for (cc in hazard_flags) set(daily, j = cc, value = as.integer(daily[[cc]]))
# The smoke product covers the lower 48 states and DC. Districts elsewhere were matched to the nearest cell.
daily[state_fips %in% c("02", "15", "60", "66", "69", "72", "78"), c("smoke_gt0", "smoke_gt5") := NA_integer_]
flag_coverage <- daily[, c(list(district_days = .N), lapply(.SD, function(x) sum(is.na(x)))),
                       by = .(lower48 = !state_fips %in% c("02", "15", "60", "66", "69", "72", "78"), year), .SDcols = hazard_flags]
fwrite(flag_coverage[order(-lower48, year)], file.path(coexp_dir, "district_day_missing_flags_by_year.csv"))
cat("\nDistrict-days with an unknown flag:\n"); print(flag_coverage[order(-lower48, year)])

# ------------------------------------------------------------
# 8) CREATE DAILY CO-EXPOSURES
# ------------------------------------------------------------
primary_hazards <- c(
  "heat_eh_paper",
  "smoke_gt0",
  "ozone_ge140_ugm3",
  "tc_storm_or_hurricane",
  "wildfire_burn_any"
)

supplementary_hazards <- c(
  "heat_eh_paper",
  "smoke_gt5",
  "ozone_ge140_ugm3",
  "tc_hurricane",
  "wildfire_burn_any"
)

daily <- add_combo_set(daily, primary_hazards, "primary")
daily <- add_combo_set(daily, supplementary_hazards, "supplementary")

daily[, any_primary_hazard := any_present(flag_known_present(.SD, primary_hazards), flag_unknown(.SD, primary_hazards)), .SDcols = primary_hazards]

daily[, any_supplementary_hazard := any_present(flag_known_present(.SD, supplementary_hazards), flag_unknown(.SD, supplementary_hazards)), .SDcols = supplementary_hazards]

daily[, total_hazard_days_main := any_primary_hazard]

# ------------------------------------------------------------
# 9) AGGREGATE TO DISTRICT-YEAR
# ------------------------------------------------------------
id_cols <- c(
  "district_uid",
  "year",
  "join_id",
  "district_id",
  "district_name",
  "state_fips",
  "district_type",
  "est_population_total",
  "est_population_5_17",
  "est_population_5_17_poverty",
  "est_population_5_17_poverty_pct",
  "est_population_5_17_pct"
)

flag_cols <- names(daily)[
  names(daily) %in% c(
    hazard_flags,
    "any_primary_hazard",
    "any_supplementary_hazard",
    "total_hazard_days_main"
  ) |
    grepl("^primary_", names(daily)) |
    grepl("^supplementary_", names(daily))
]

district_year_hazard_coexposure <- count_known_by(daily, flag_cols, id_cols)

# Rename simple hazard day counts
rename_map <- c(
  heat_eh_paper = "days_heat_eh_paper",
  smoke_gt0 = "days_smoke_gt0",
  smoke_gt5 = "days_smoke_gt5",
  ozone_ge140_ugm3 = "days_ozone_ge140_ugm3",
  tc_storm_or_hurricane = "days_tc_storm_or_hurricane",
  tc_hurricane = "days_tc_hurricane",
  tc_storm_or_hurricane_lifetime = "days_tc_storm_or_hurricane_lifetime",
  tc_hurricane_lifetime = "days_tc_hurricane_lifetime",
  wildfire_burn_any = "days_wildfire_burn_any",
  any_primary_hazard = "days_any_primary_hazard",
  any_supplementary_hazard = "days_any_supplementary_hazard",
  total_hazard_days_main = "total_hazard_days_main"
)

for (old in names(rename_map)) {
  if (old %in% names(district_year_hazard_coexposure)) {
    setnames(district_year_hazard_coexposure, old, rename_map[[old]])
  }
}

heat_dep_cols <- grep("heat|^primary_|^supplementary_|any_primary|any_supplementary|total_hazard_days",
                      names(district_year_hazard_coexposure), value = TRUE)
district_year_hazard_coexposure[join_id %in% heat_no_baseline_ids, (heat_dep_cols) := NA]
cat("District-years set to missing for heat-based outcomes:",
    district_year_hazard_coexposure[join_id %in% heat_no_baseline_ids, .N], "\n")

# Keep original daily ozone MDA8 annual summaries too.
# Annual exceedance days are already stored as days_ozone_ge140_ugm3 above
# because ozone_ge140_ugm3 is included in hazard_flags and summed in Step 9.
ozone_annual_from_daily <- daily[
  ,
  .(
    mean_ozone_ugm3 = mean(mean_ozone_ugm3, na.rm = TRUE),
    mean_ozone = mean(mean_ozone, na.rm = TRUE),
    max_daily_mean_ozone_ugm3 = max(mean_ozone_ugm3, na.rm = TRUE),
    max_daily_mean_ozone = max(mean_ozone, na.rm = TRUE),
    n_obs_ozone = sum(!is.na(mean_ozone_ugm3)),
    n_days_ozone_ge140_ugm3_check = count_known(ozone_ge140_ugm3)
  ),
  by = .(district_uid, year, join_id)
]

ozone_annual_from_daily[!is.finite(mean_ozone_ugm3), mean_ozone_ugm3 := NA_real_]
ozone_annual_from_daily[!is.finite(mean_ozone), mean_ozone := NA_real_]
ozone_annual_from_daily[!is.finite(max_daily_mean_ozone_ugm3), max_daily_mean_ozone_ugm3 := NA_real_]
ozone_annual_from_daily[!is.finite(max_daily_mean_ozone), max_daily_mean_ozone := NA_real_]

district_year_hazard_coexposure <- merge(
  district_year_hazard_coexposure,
  ozone_annual_from_daily,
  by = c("district_uid", "year", "join_id"),
  all.x = TRUE
)

# ------------------------------------------------------------
# 10) DIAGNOSTICS
# ------------------------------------------------------------
diag_year <- district_year_hazard_coexposure[
  ,
  .(
    n_districts = .N,
    mean_days_heat = mean(days_heat_eh_paper, na.rm = TRUE),
    mean_days_smoke_gt0 = mean(days_smoke_gt0, na.rm = TRUE),
    mean_days_smoke_gt5 = mean(days_smoke_gt5, na.rm = TRUE),
    mean_days_ozone_ge140_ugm3 = mean(days_ozone_ge140_ugm3, na.rm = TRUE),
    mean_days_tc = mean(days_tc_storm_or_hurricane, na.rm = TRUE),
    mean_days_hurricane = mean(days_tc_hurricane, na.rm = TRUE),
    mean_days_burn = mean(days_wildfire_burn_any, na.rm = TRUE),
    mean_days_atleast_2 = mean(primary_atleast_2_hazards, na.rm = TRUE),
    mean_days_atleast_3 = mean(primary_atleast_3_hazards, na.rm = TRUE),
    mean_total_hazard_days_main = mean(total_hazard_days_main, na.rm = TRUE)
  ),
  by = year
][order(year)]

cat("\nDistrict-year diagnostics:\n")
print(diag_year)

# ------------------------------------------------------------
# 11) SAVE OUTPUTS
# ------------------------------------------------------------
write_fst(daily, out_daily_fst)
if (Sys.getenv("WRITE_DAILY_CSV", "1") == "1") fwrite(daily, out_daily_csv)   # about 22 GB; later steps read the fst file

write_fst(district_year_hazard_coexposure, out_year_fst)
fwrite(district_year_hazard_coexposure, out_year_csv)
fwrite(diag_year, out_diag_csv)

if (exists("ozone_daily_diag")) {
  fwrite(
    ozone_daily_diag,
    file.path(coexp_dir, "district_ozone_daily_exceedance_diagnostics.csv")
  )
}

save(
  district_year_hazard_coexposure,
  diag_year,
  file = out_year_rdata
)

# Optional 2023 geometry with latest annual hazards attached
geom_2023 <- districts_panel %>%
  filter(year == 2023) %>%
  group_by(join_id) %>%
  slice(1) %>%
  ungroup()

geom_2023 <- merge(
  geom_2023,
  as.data.frame(district_year_hazard_coexposure[year == 2023]),
  by = c("district_uid", "year", "join_id", "district_id", "district_name", "state_fips"),
  all.x = TRUE
)

if (file.exists(out_geom_gpkg)) {
  file.remove(out_geom_gpkg)
}

st_write(
  geom_2023,
  out_geom_gpkg,
  layer = "district_2023_hazards",
  append = FALSE,
  quiet = TRUE
)

cat("\nDONE.\n")
cat("Saved daily FST: ", out_daily_fst, "\n", sep = "")
cat("Saved daily CSV: ", out_daily_csv, "\n", sep = "")
cat("Saved annual FST: ", out_year_fst, "\n", sep = "")
cat("Saved annual CSV: ", out_year_csv, "\n", sep = "")
cat("Saved annual RData: ", out_year_rdata, "\n", sep = "")
cat("Saved diagnostics CSV: ", out_diag_csv, "\n", sep = "")
cat("Saved burn daily CSV: ", out_burn_csv, "\n", sep = "")
cat("Saved 2023 geometry GPKG: ", out_geom_gpkg, "\n", sep = "")

print(district_year_hazard_coexposure[1:min(10, .N)])



# ---------------------------------------------------------------
# #Creating district-year dataset
# ---------------------------------------------------------------

# ============================================================
# AGGREGATE DISTRICT-DAY HAZARD PANEL TO DISTRICT-YEAR
# WITH PRIMARY + SUPPLEMENTARY CO-EXPOSURE COMBINATIONS
#
# This step:
# - Includes ozone_ge140_ugm3
# - Prevents repeated i.* duplicate metadata columns
# - Uses clean merge() joins by district_uid/year/join_id
# - Pairwise and higher-order named combinations count days when the selected
#   hazards are present, even if additional hazards are also present.
#   Exact-k and at-least-k summary columns are still generated separately.
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(lubridate)
})

gc()

# ------------------------------------------------------------
# PATHS
# ------------------------------------------------------------
in_dir <- file.path(DERIVED_DIR, COEXP_SUBDIR)

in_fst <- file.path(
  in_dir,
  "district_day_2010_2023_hazards_coexposures.fst"
)

in_csv <- file.path(
  in_dir,
  "district_day_2010_2023_hazards_coexposures.csv"
)

out_rdata <- file.path(
  in_dir,
  "district_year_hazard_combo_counts_2010_2023.RData"
)

out_csv <- file.path(
  in_dir,
  "district_year_hazard_combo_counts_2010_2023.csv"
)

out_fst <- file.path(
  in_dir,
  "district_year_hazard_combo_counts_2010_2023.fst"
)

out_diag <- file.path(
  in_dir,
  "district_year_hazard_combo_counts_2010_2023_diagnostics.csv"
)

# ------------------------------------------------------------
# HELPERS
# ------------------------------------------------------------
std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_

  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)

  out[keep] <- sprintf("%07d", as.integer(x[keep]))

  out
}

make_combo_name <- function(prefix, vars) {
  paste0(prefix, "_", paste(vars, collapse = "__AND__"))
}

make_exact_name <- function(prefix, k) {
  paste0(prefix, "_days_exactly_", k, "_hazards")
}

make_atleast_name <- function(prefix, k) {
  paste0(prefix, "_days_atleast_", k, "_hazards")
}

clean_merge <- function(x, y, key_cols) {
  y_extra <- setdiff(names(y), c(key_cols, setdiff(names(y), key_cols)))

  merge(
    x,
    y,
    by = key_cols,
    all.x = TRUE,
    sort = FALSE
  )
}

drop_duplicate_i_cols <- function(dt) {
  bad_cols <- grep("^i\\.", names(dt), value = TRUE)

  if (length(bad_cols) > 0) {
    dt[, (bad_cols) := NULL]
  }

  dt
}

# ------------------------------------------------------------
# 1) LOAD DAILY PANEL
# ------------------------------------------------------------
if (file.exists(in_fst)) {

  avail_cols <- names(read_fst(in_fst, from = 1, to = 1))

  needed_vars <- c(
    "district_uid",
    "join_id",
    "district_id",
    "district_name",
    "state_fips",
    "district_type",
    "est_population_total",
    "est_population_5_17",
    "est_population_5_17_poverty",
    "est_population_5_17_poverty_pct",
    "est_population_5_17_pct",
    "date",
    "year",
    "heat_eh_paper",
    "smoke_gt0",
    "smoke_gt5",
    "ozone_ge140_ugm3",
    "tc_storm_or_hurricane",
    "tc_hurricane",
    "tc_storm_or_hurricane_lifetime",
    "tc_hurricane_lifetime",
    "wildfire_burn_any"
  )

  read_cols <- intersect(needed_vars, avail_cols)

  district_day <- as.data.table(
    read_fst(in_fst, columns = read_cols)
  )

} else if (file.exists(in_csv)) {

  message("FST not found. Reading CSV instead: ", in_csv)

  district_day <- fread(in_csv)

} else {

  stop(
    "Could not find daily coexposure input.\n",
    "Missing both:\n",
    in_fst, "\n",
    in_csv
  )
}

district_day <- drop_duplicate_i_cols(district_day)

if (!("join_id" %in% names(district_day))) {
  stop("join_id missing in input daily panel.")
}

if (!("date" %in% names(district_day)) && !("year" %in% names(district_day))) {
  stop("Need date or year in input daily panel.")
}

district_day[, join_id := std_join_id(join_id)]

if ("district_uid" %in% names(district_day)) {
  district_day[, district_uid := as.character(district_uid)]
} else {
  if (!("year" %in% names(district_day))) {
    district_day[, year := lubridate::year(as.Date(date))]
  }
  district_day[, district_uid := paste0(year, "_", join_id)]
}

if ("date" %in% names(district_day)) {
  district_day[, date := as.Date(date)]
}

if (!("year" %in% names(district_day))) {
  district_day[, year := lubridate::year(date)]
} else {
  district_day[, year := as.integer(year)]
}

hazard_vars_all <- intersect(
  c(
    "heat_eh_paper",
    "smoke_gt0",
    "smoke_gt5",
    "ozone_ge140_ugm3",
    "tc_storm_or_hurricane",
    "tc_hurricane",
    "tc_storm_or_hurricane_lifetime",
    "tc_hurricane_lifetime",
    "wildfire_burn_any"
  ),
  names(district_day)
)

for (v in hazard_vars_all) {
  district_day[, (v) := as.integer(as.numeric(get(v)) > 0)]  # NA stays NA
}

cat("Loaded daily panel.\n")
cat("Rows:", format(nrow(district_day), big.mark = ","), "\n")
cat("Districts:", uniqueN(district_day$join_id), "\n")
cat("Years:", paste(range(district_day$year, na.rm = TRUE), collapse = " - "), "\n")
cat("Hazard vars available:\n")
print(hazard_vars_all)

gc()

# ------------------------------------------------------------
# 2) DEFINE PRIMARY + SUPPLEMENTARY HAZARD SETS
# ------------------------------------------------------------
primary_vars <- c(
  "heat_eh_paper",
  "smoke_gt0",
  "ozone_ge140_ugm3",
  "tc_storm_or_hurricane",
  "wildfire_burn_any"
)

supp_vars <- c(
  "heat_eh_paper",
  "smoke_gt5",
  "ozone_ge140_ugm3",
  "tc_hurricane",
  "wildfire_burn_any"
)

primary_vars <- intersect(primary_vars, names(district_day))
supp_vars <- intersect(supp_vars, names(district_day))

if (length(primary_vars) < 2) {
  stop("Primary hazard set has fewer than 2 available variables.")
}

if (length(supp_vars) < 2) {
  stop("Supplementary hazard set has fewer than 2 available variables.")
}

cat("\nPrimary hazard set:\n")
print(primary_vars)

cat("\nSupplementary hazard set:\n")
print(supp_vars)

# ------------------------------------------------------------
# 3) START DISTRICT-YEAR PANEL
# ------------------------------------------------------------
id_cols <- intersect(
  c(
    "district_uid",
    "year",
    "join_id",
    "district_id",
    "district_name",
    "state_fips",
    "district_type",
    "est_population_total",
    "est_population_5_17",
    "est_population_5_17_poverty",
    "est_population_5_17_poverty_pct",
    "est_population_5_17_pct"
  ),
  names(district_day)
)

key_cols <- c("district_uid", "year", "join_id")

district_year <- district_day[
  ,
  .(n_days_observed = .N),
  by = id_cols
]

district_year <- drop_duplicate_i_cols(district_year)

# ------------------------------------------------------------
# 4) INDIVIDUAL HAZARD DAY COUNTS
# ------------------------------------------------------------
indiv_dt <- count_known_by(district_day, hazard_vars_all, key_cols)

setnames(
  indiv_dt,
  old = hazard_vars_all,
  new = paste0("days_", hazard_vars_all)
)

district_year <- merge(
  district_year,
  indiv_dt,
  by = key_cols,
  all.x = TRUE,
  sort = FALSE
)

district_year <- drop_duplicate_i_cols(district_year)

rm(indiv_dt)
gc()

# ------------------------------------------------------------
# 5) FUNCTION TO ADD COMBINATION COUNTS
# ------------------------------------------------------------
# Named combinations are not mutually exclusive. They count days when all selected hazards are present, even if others
# occur too. A day with heat, smoke and ozone counts toward heat + smoke, heat + ozone, smoke + ozone and all three.
# The exactly-k columns are separate. Unknown flags follow the rules in R/coexposure_helpers.R.
add_combo_set <- function(dt_daily, dt_year, vars_use, prefix, key_cols) {
  p <- flag_known_present(dt_daily, vars_use)
  m <- flag_unknown(dt_daily, vars_use)
  add <- function(value, nm) {
    set(dt_daily, j = "tmp__", value = value)
    x <- count_known_by(dt_daily, "tmp__", key_cols)
    setnames(x, "tmp__", nm)
    dt_year <<- merge(dt_year, x, by = key_cols, all.x = TRUE, sort = FALSE)
  }
  for (k in 0:length(vars_use)) add(exactly_k(p, m, k), make_exact_name(prefix, k))
  for (k in 2:length(vars_use)) add(at_least_k(p, m, k), make_atleast_name(prefix, k))
  for (k in 2:length(vars_use)) for (vars_i in combn(vars_use, k, simplify = FALSE)) {
    add(all_present(dt_daily, vars_i), make_combo_name(prefix, vars_i))
  }
  dt_daily[, tmp__ := NULL]
  list(dt_daily = dt_daily, dt_year = drop_duplicate_i_cols(dt_year))
}

# Two-day coexposure window (COEXP_DAYS=2, see R/00_config.R), following the sensitivity
# analysis of Hu et al. (2025). Single-hazard day counts above stay as they are. For the
# multi-hazard counts, a hazard counts as present on a day when it occurred that day or the
# day before in the same district, so two hazards on the same or adjacent days co-occur.
if (COEXP_DAYS == 2L) {
  setorder(district_day, join_id, date)
  for (v in union(primary_vars, supp_vars)) {
    has_prev <- district_day[, !is.na(shift(join_id)) & shift(join_id) == join_id & shift(date) == date - 1L]
    prev <- shift(district_day[[v]]); prev[!has_prev] <- 0L
    set(district_day, j = v, value = either_day(district_day[[v]], prev))
  }
}
# ------------------------------------------------------------
# 6) PRIMARY COMBINATIONS
# ------------------------------------------------------------
res_primary <- add_combo_set(
  dt_daily = district_day,
  dt_year = district_year,
  vars_use = primary_vars,
  prefix = "primary",
  key_cols = key_cols
)

district_day <- res_primary$dt_daily
district_year <- res_primary$dt_year

rm(res_primary)
gc()

# ------------------------------------------------------------
# 7) SUPPLEMENTARY COMBINATIONS
# ------------------------------------------------------------
res_supp <- add_combo_set(
  dt_daily = district_day,
  dt_year = district_year,
  vars_use = supp_vars,
  prefix = "supp",
  key_cols = key_cols
)

district_day <- res_supp$dt_daily
district_year <- res_supp$dt_year

rm(res_supp)
gc()

# ------------------------------------------------------------
# 8) DAYS WITH A KNOWN VALUE
# ------------------------------------------------------------
known_days <- district_day[, .(known_days_temperature_flag = sum(!is.na(heat_eh_paper)), known_days_smoke = sum(!is.na(smoke_gt0)),
                               known_days_ozone = sum(!is.na(ozone_ge140_ugm3))), by = key_cols]
if (COEXP_DAYS == 1L) fwrite(known_days, file.path(in_dir, "district_year_known_days.csv"))

# ------------------------------------------------------------
# 9) ORDER COLUMNS
# ------------------------------------------------------------
base_cols <- intersect(
  c(
    "district_uid",
    "year",
    "join_id",
    "district_id",
    "district_name",
    "state_fips",
    "district_type",
    "est_population_total",
    "est_population_5_17",
    "est_population_5_17_poverty",
    "est_population_5_17_poverty_pct",
    "est_population_5_17_pct",
    "n_days_observed"
  ),
  names(district_year)
)

indiv_cols <- intersect(
  paste0("days_", hazard_vars_all),
  names(district_year)
)

primary_cols <- grep("^primary_", names(district_year), value = TRUE)
supp_cols <- grep("^supp_", names(district_year), value = TRUE)

setcolorder(
  district_year,
  c(
    base_cols,
    sort(indiv_cols),
    sort(primary_cols),
    sort(supp_cols)
  )
)

# ------------------------------------------------------------
# 10) DIAGNOSTICS
# ------------------------------------------------------------
dup_i_cols <- grep("^i\\.", names(district_year), value = TRUE)

if (length(dup_i_cols) > 0) {
  stop(
    "Duplicate i.* columns still present: ",
    paste(dup_i_cols[1:min(10, length(dup_i_cols))], collapse = ", ")
  )
}

diag_overall <- data.table(
  metric = c(
    "n_rows",
    "n_districts",
    "n_years",
    "n_individual_hazard_cols",
    "n_primary_combo_related_cols",
    "n_supp_combo_related_cols",
    "n_duplicate_i_cols",
    "named_combo_definition"
  ),
  value = as.character(c(
    nrow(district_year),
    uniqueN(district_year$join_id),
    uniqueN(district_year$year),
    length(indiv_cols),
    length(primary_cols),
    length(supp_cols),
    length(dup_i_cols),
    "selected hazards present; combinations are not mutually exclusive; exact-k columns are separate"
  ))
)

diag_year <- district_year[
  ,
  .(
    n_rows = as.integer(.N),
    n_districts = as.integer(uniqueN(join_id)),
    mean_days_observed = as.numeric(mean(as.numeric(n_days_observed), na.rm = TRUE)),
    median_days_observed = as.numeric(median(as.numeric(n_days_observed), na.rm = TRUE))
  ),
  by = year
][order(year)]

diag_hazard_means <- district_year[
  ,
  lapply(.SD, function(x) as.numeric(mean(as.numeric(x), na.rm = TRUE))),
  .SDcols = indiv_cols
]

diag_hazard_means <- melt(
  cbind(
    data.table(stat = "mean_days_per_district_year"),
    diag_hazard_means
  ),
  id.vars = "stat",
  variable.name = "hazard",
  value.name = "value"
)

# Sanity diagnostics for non-mutually-exclusive named combinations.
# Pairwise named combinations can exceed exact-2 counts because they include
# days with 3+ simultaneous hazards. This is expected and desired.
combo_sanity <- data.table(
  metric = c(
    "primary_exact2_total",
    "primary_atleast2_total",
    "primary_atleast3_total",
    "supp_exact2_total",
    "supp_atleast2_total",
    "supp_atleast3_total"
  ),
  value = c(
    if ("primary_days_exactly_2_hazards" %in% names(district_year)) sum(district_year$primary_days_exactly_2_hazards, na.rm = TRUE) else NA_real_,
    if ("primary_days_atleast_2_hazards" %in% names(district_year)) sum(district_year$primary_days_atleast_2_hazards, na.rm = TRUE) else NA_real_,
    if ("primary_days_atleast_3_hazards" %in% names(district_year)) sum(district_year$primary_days_atleast_3_hazards, na.rm = TRUE) else NA_real_,
    if ("supp_days_exactly_2_hazards" %in% names(district_year)) sum(district_year$supp_days_exactly_2_hazards, na.rm = TRUE) else NA_real_,
    if ("supp_days_atleast_2_hazards" %in% names(district_year)) sum(district_year$supp_days_atleast_2_hazards, na.rm = TRUE) else NA_real_,
    if ("supp_days_atleast_3_hazards" %in% names(district_year)) sum(district_year$supp_days_atleast_3_hazards, na.rm = TRUE) else NA_real_
  )
)


fwrite(diag_overall, out_diag)
fwrite(diag_year, sub("\\.csv$", "_by_year.csv", out_diag))
fwrite(diag_hazard_means, sub("\\.csv$", "_hazard_means.csv", out_diag))
fwrite(combo_sanity, sub("\\.csv$", "_combo_sanity.csv", out_diag))

# ------------------------------------------------------------
# 11) SAVE
# ------------------------------------------------------------
# Districts with no heat baseline: heat and every multi-hazard count are unknown.
heat_dep_cols2 <- grep("heat|^primary_|^supp_|any_primary|any_supp|total_hazard", names(district_year), value = TRUE)
district_year[join_id %in% heat_no_baseline_ids, (heat_dep_cols2) := NA]
cat("District-years with missing heat-based outcomes:", district_year[join_id %in% heat_no_baseline_ids, .N], "\n")

save(
  district_year,
  primary_vars,
  supp_vars,
  diag_overall,
  diag_year,
  diag_hazard_means,
  combo_sanity,
  file = out_rdata
)

fwrite(district_year, out_csv)

write_fst(
  as.data.frame(district_year),
  out_fst,
  compress = 50
)

# ------------------------------------------------------------
# 12) FINAL SUMMARY
# ------------------------------------------------------------
cat("\n==================================================\n")
cat("DONE: CREATED CLEAN DISTRICT-YEAR HAZARD + COMBINATION COUNTS\n")
cat("==================================================\n")
cat("Input FST: ", in_fst, "\n", sep = "")
cat("Input CSV fallback: ", in_csv, "\n", sep = "")
cat("Output rows: ", nrow(district_year), "\n", sep = "")
cat("Unique districts: ", uniqueN(district_year$join_id), "\n", sep = "")
cat("Years: ", paste(range(district_year$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")
cat("Primary hazards: ", paste(primary_vars, collapse = ", "), "\n", sep = "")
cat("Supplementary hazards: ", paste(supp_vars, collapse = ", "), "\n", sep = "")
cat("Duplicate i.* columns: ", length(dup_i_cols), "\n", sep = "")
cat("Named combination definition: selected hazards present, non-mutually exclusive\n", sep = "")
cat("Saved RData: ", out_rdata, "\n", sep = "")
cat("Saved CSV: ", out_csv, "\n", sep = "")
cat("Saved FST: ", out_fst, "\n", sep = "")
cat("Saved diagnostics: ", out_diag, "\n", sep = "")

print(district_year[1:min(10, .N)])
