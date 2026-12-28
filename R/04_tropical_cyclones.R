# ============================================================
# 04_tropical_cyclones.R
# IBTrACS (NA + EP) -> StormR wind fields -> district-year tropical cyclone exposure
#
# ============================================================

source(here::here("R", "00_config.R"))
source(here::here("R", "storm_helpers.R"))
Sys.setenv(TZ = "UTC")  # StormR reads track times in the session's time zone
TC_WORKERS <- as.integer(Sys.getenv("TC_WORKERS", 1))  # storms processed at the same time
dir.create(IBTRACS_DIR, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------
# #Tropical cyclone
# ---------------------------------------------------------------

# ============================================================
# TROPICAL CYCLONES WITH StormR
# DISTRICT-YEAR OUTPUT
#
# Notes:
# - Uses district_saipe_panel_final.RData directly
# - Does NOT require district_air_long_smoke_wfbz
# - Does NOT require district_air_panel_sf_smoke_wfbz
# - Does NOT merge back to air/smoke/wfbz panels
# - Outputs standalone:
#     1) district_tc_storm_exposure_stormr
#     2) district_tc_yearly_stormr
#     3) diagnostics/logs
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(data.table)
  library(terra)
  library(exactextractr)
  library(StormR)
})

# ---------------------------
# SETTINGS
# ---------------------------
years_to_run <- 2010:2023
exclude_nonconus <- TRUE

stormr_method <- "Willoughby"
stormr_asymmetry <- "Chen"
stormr_empirical_rmw <- TRUE
stormr_space_res <- "2.5min"
stormr_temp_res <- 60
stormr_wind_thresholds <- c(18, 33, 42, 49, 58, 70)

remove_unnamed_storms <- TRUE

# ---------------------------
# PATHS
# ---------------------------
district_panel_rdata <- DISTRICT_PANEL_RDATA

out_dir_tc <- TC_OUT_DIR
dir.create(out_dir_tc, recursive = TRUE, showWarnings = FALSE)

ib_url_na <- "https://www.ncei.noaa.gov/data/international-best-track-archive-for-climate-stewardship-ibtracs/v04r01/access/csv/ibtracs.NA.list.v04r01.csv"
ib_url_ep <- "https://www.ncei.noaa.gov/data/international-best-track-archive-for-climate-stewardship-ibtracs/v04r01/access/csv/ibtracs.EP.list.v04r01.csv"

ib_csv_na <- file.path(IBTRACS_DIR, "ibtracs.NA.list.v04r01.csv")
ib_csv_ep <- file.path(IBTRACS_DIR, "ibtracs.EP.list.v04r01.csv")

ib_clean_csv_raw   <- file.path(out_dir_tc, "ibtracs_NA_EP_clean_raw_for_stormr.csv")
ib_clean_csv_valid <- file.path(out_dir_tc, "ibtracs_NA_EP_clean_valid_for_stormr.csv")
stormr_input_csv   <- file.path(out_dir_tc, "stormr_track_input.csv")  # 3-hourly points, times written so StormR keeps the hour

out_bad_storms_csv     <- file.path(out_dir_tc, "stormr_bad_input_storms.csv")
out_master_storms_csv  <- file.path(out_dir_tc, "stormr_master_storms.csv")
storm_raster_dir       <- file.path(out_dir_tc, "storm_rasters")
out_storm_exposure_csv <- file.path(out_dir_tc, "district_tc_storm_exposure_stormr.csv")
out_yearly_csv         <- file.path(out_dir_tc, "district_tc_yearly_stormr.csv")
out_storm_log_csv      <- file.path(out_dir_tc, "stormr_storm_log.csv")
out_model_log_csv      <- file.path(out_dir_tc, "stormr_model_log.csv")
out_diag_csv           <- file.path(out_dir_tc, "district_tc_yearly_diagnostics.csv")
out_rdata              <- file.path(out_dir_tc, "district_tc_stormr_outputs.RData")

dir.create(storm_raster_dir, recursive = TRUE, showWarnings = FALSE)

# ---------------------------
# LOAD DISTRICT PANEL
# ---------------------------
load(district_panel_rdata)
stopifnot(exists("district_saipe_panel_final"))

# ---------------------------
# 1) PREP DISTRICT POLYGONS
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
  ) %>%
  filter(year %in% years_to_run)

if (isTRUE(exclude_nonconus)) {
  districts_sf <- districts_sf %>%
    filter(!(state_fips %in% c("02", "15", "72")))
}

districts_sf <- districts_sf %>%
  group_by(district_uid, year, join_id, district_id) %>%
  slice(1) %>%
  ungroup()

districts_sf$district_area_km2 <- as.numeric(
  st_area(st_transform(districts_sf, 5070))
) / 1e6

cat("District-year rows retained:", nrow(districts_sf), "\n")
cat("Years:", paste(sort(unique(districts_sf$year)), collapse = ", "), "\n")

# ---------------------------
# ROBUST AOI BUILDER
# ---------------------------
old_s2 <- sf::sf_use_s2()
sf::sf_use_s2(FALSE)

districts_sf_proj <- districts_sf %>%
  st_transform(5070) %>%
  st_make_valid() %>%
  st_buffer(0)

district_aoi_geom <- st_union(st_geometry(districts_sf_proj))
district_aoi_geom <- st_make_valid(district_aoi_geom)
district_aoi_geom <- st_buffer(district_aoi_geom, 0)

district_aoi <- st_as_sf(
  data.frame(id = 1),
  geometry = st_sfc(district_aoi_geom, crs = st_crs(districts_sf_proj))
) %>%
  st_make_valid() %>%
  st_transform(4326)

sf::sf_use_s2(old_s2)

cat("AOI built successfully.\n")

# ---------------------------
# 2) DOWNLOAD / READ / CLEAN IBTRACS NA + EP
# ---------------------------
if (!file.exists(ib_csv_na)) download.file(ib_url_na, ib_csv_na, mode = "wb")
if (!file.exists(ib_csv_ep)) download.file(ib_url_ep, ib_csv_ep, mode = "wb")

ib_na_raw <- fread(ib_csv_na, na.strings = c("", "NA", "-9999", "-9999.0"))
ib_ep_raw <- fread(ib_csv_ep, na.strings = c("", "NA", "-9999", "-9999.0"))

clean_ibtracs_for_stormr <- function(dt, basin_code, years_to_run) {
  x <- copy(dt)

  x[, season := suppressWarnings(as.integer(SEASON))]
  x[, iso_time := as.POSIXct(ISO_TIME, tz = "UTC")]
  x[, lon := suppressWarnings(as.numeric(LON))]
  x[, lat := suppressWarnings(as.numeric(LAT))]
  x[, wind := suppressWarnings(as.numeric(USA_WIND))]
  x[, name := trimws(as.character(NAME))]
  x[name == "" | is.na(name), name := "UNNAMED"]
  x[, sid := as.character(SID)]

  x <- x[
    !is.na(season) &
      season %in% years_to_run &
      !is.na(iso_time) &
      !is.na(lon) & lon >= -180 & lon <= 180 &
      !is.na(lat) & lat >= -90 & lat <= 90 &
      !is.na(wind) &
      !is.na(sid) & sid != ""
  ]

  x[, storm_uid := paste0(basin_code, "_", name, "_", season, "_", sid)]

  x <- x[, .(
    basin_code = basin_code,
    storm_uid,
    season,
    iso_time,
    lon,
    lat,
    wind
  )]

  setorder(x, storm_uid, iso_time)
  unique(x, by = c("storm_uid", "iso_time"))
}

ib_na_clean <- clean_ibtracs_for_stormr(ib_na_raw, "NA", years_to_run)
ib_ep_clean <- clean_ibtracs_for_stormr(ib_ep_raw, "EP", years_to_run)

ib_clean_raw <- rbindlist(
  list(ib_na_clean, ib_ep_clean),
  use.names = TRUE,
  fill = TRUE
)

setorder(ib_clean_raw, basin_code, storm_uid, iso_time)
ib_clean_raw <- unique(ib_clean_raw, by = c("storm_uid", "iso_time"))

# ---------------------------
# 2B) REMOVE CROSS-BASIN DUPLICATES
# ---------------------------
ib_clean_raw[, sid_core := sub("^[A-Z]+_[^_]+_[0-9]{4}_", "", storm_uid)]
ib_clean_raw[, basin_priority := fifelse(basin_code == "NA", 1L, 2L)]

storm_basin_map <- unique(
  ib_clean_raw[, .(sid_core, basin_code, basin_priority)]
)

sid_keep <- storm_basin_map[
  order(sid_core, basin_priority)
][
  , .SD[1], by = sid_core
][
  , .(sid_core, basin_code_keep = basin_code)
]

dup_cross_basin <- storm_basin_map[
  ,
  .(
    n_basins = uniqueN(basin_code),
    basins = paste(sort(unique(basin_code)), collapse = ",")
  ),
  by = sid_core
][n_basins > 1]

if (nrow(dup_cross_basin) > 0) {
  cat("\nCross-basin duplicates detected and collapsed by sid_core:\n")
  print(dup_cross_basin)
}

ib_clean_raw <- merge(
  ib_clean_raw,
  sid_keep,
  by = "sid_core",
  all.x = TRUE
)

ib_clean_raw <- ib_clean_raw[basin_code == basin_code_keep]
ib_clean_raw[, basin_code_keep := NULL]

setorder(ib_clean_raw, basin_code, storm_uid, iso_time)
ib_clean_raw <- unique(ib_clean_raw, by = c("storm_uid", "iso_time"))

fwrite(ib_clean_raw, ib_clean_csv_raw)

cat("\nRaw clean rows after cross-basin dedupe:", nrow(ib_clean_raw), "\n")
cat("Raw clean storms after cross-basin dedupe:", uniqueN(ib_clean_raw$storm_uid), "\n")
cat("Raw clean storms by basin:\n")
print(
  unique(ib_clean_raw[, .(storm_uid, basin_code)])[
    ,
    .N,
    by = basin_code
  ][order(basin_code)]
)

# ---------------------------
# 3) PRE-SCREEN STORMS THAT StormR CAN INGEST
# ---------------------------
storm_index <- unique(ib_clean_raw[, .(storm_uid, season, basin_code)])
setorder(storm_index, season, storm_uid)

validate_one_storm <- function(storm_uid_value, storm_season_value, dt_all, district_aoi_obj) {
  tmp <- dt_all[storm_uid == storm_uid_value]

  if (nrow(tmp) == 0) {
    return(data.table(
      storm_uid = storm_uid_value,
      season = storm_season_value,
      basin_code = NA_character_,
      ok = FALSE,
      note = "No rows found for storm_uid"
    ))
  }

  basin_here <- unique(tmp$basin_code)[1]

  tmp_file <- tempfile(fileext = ".csv")

  write_stormr_tracks(
    tmp[, .(
      storm_uid,
      season,
      iso_time,
      lon,
      lat,
      wind
    )],
    tmp_file
  )

  sds_tmp <- tryCatch(
    StormR::defStormsDataset(
      filename = tmp_file,
      fields = c(
        names = "storm_uid",
        seasons = "season",
        isoTime = "iso_time",
        lon = "lon",
        lat = "lat",
        msw = "wind"
      )
    ),
    error = function(e) e
  )

  if (inherits(sds_tmp, "error")) {
    return(data.table(
      storm_uid = storm_uid_value,
      season = storm_season_value,
      basin_code = basin_here,
      ok = FALSE,
      note = paste("defStormsDataset failed:", conditionMessage(sds_tmp))
    ))
  }

  sts_tmp <- tryCatch(
    StormR::defStormsList(
      sds = sds_tmp,
      loi = district_aoi_obj,
      seasons = c(storm_season_value, storm_season_value),
      maxDist = 1000,
      verbose = 0
    ),
    error = function(e) e
  )

  if (inherits(sts_tmp, "error")) {
    return(data.table(
      storm_uid = storm_uid_value,
      season = storm_season_value,
      basin_code = basin_here,
      ok = FALSE,
      note = paste("defStormsList failed:", conditionMessage(sts_tmp))
    ))
  }

  data.table(
    storm_uid = storm_uid_value,
    season = storm_season_value,
    basin_code = basin_here,
    ok = TRUE,
    note = "ok"
  )
}

validation_log <- rbindlist(
  parallel::mclapply(seq_len(nrow(storm_index)), mc.cores = TC_WORKERS, mc.preschedule = FALSE, FUN = function(i) {
    validate_one_storm(
      storm_uid_value = storm_index$storm_uid[i],
      storm_season_value = storm_index$season[i],
      dt_all = ib_clean_raw,
      district_aoi_obj = district_aoi
    )
  }),
  use.names = TRUE,
  fill = TRUE
)

bad_storms <- validation_log[ok == FALSE]
good_storms <- validation_log[ok == TRUE]

fwrite(bad_storms, out_bad_storms_csv)

# A storm may be left out only because its track never came within 1,000 km of the districts. StormR also stops on tracks of one or
# two points, so any other reason is accepted only when no track point lies in a box 15 degrees wider than the districts.
near_box <- st_bbox(district_aoi) + c(-15, -15, 15, 15)
near_storms <- ib_clean_raw[lon >= near_box["xmin"] & lon <= near_box["xmax"] & lat >= near_box["ymin"] & lat <= near_box["ymax"], unique(storm_uid)]
unexpected <- bad_storms[!grepl("No storm(s|\\(s\\) )? ?found", note)]
if (nrow(unexpected) > 0) {
  cat("\nStorms StormR could not read:\n"); print(unexpected)
  if (any(unexpected$storm_uid %in% near_storms)) stop("A storm near the districts could not be read, see ", out_bad_storms_csv)
}

cat("Validation summary:\n")
print(validation_log[, .N, by = .(basin_code, ok)][order(basin_code, -ok)])

if (nrow(bad_storms) > 0) {
  cat("\nFirst bad storms:\n")
  print(bad_storms[1:min(20, .N)])
}

ib_clean <- ib_clean_raw[storm_uid %in% good_storms$storm_uid]
setorder(ib_clean, basin_code, storm_uid, iso_time)

fwrite(ib_clean, ib_clean_csv_valid)
write_stormr_tracks(ib_clean, stormr_input_csv)

cat("\nValidated rows kept:", nrow(ib_clean), "\n")
cat("Validated storms kept:", uniqueN(ib_clean$storm_uid), "\n")
cat("Validated storms by basin:\n")
print(
  unique(ib_clean[, .(storm_uid, basin_code)])[
    ,
    .N,
    by = basin_code
  ][order(basin_code)]
)

# ---------------------------
# 4) BUILD StormR DATASET + MASTER STORMS LIST
# ---------------------------
sds <- StormR::defStormsDataset(
  filename = stormr_input_csv,
  fields = c(
    names = "storm_uid",
    seasons = "season",
    isoTime = "iso_time",
    lon = "lon",
    lat = "lat",
    msw = "wind"
  )
)

sts_master <- StormR::defStormsList(
  sds = sds,
  loi = district_aoi,
  seasons = c(min(years_to_run), max(years_to_run)),
  maxDist = 1000,
  verbose = 1
)

storm_keys_master <- unique(data.table(
  storm_uid = as.character(StormR::getNames(sts_master)),
  storm_season = as.integer(StormR::getSeasons(sts_master))
))[order(storm_season, storm_uid)]

if (isTRUE(remove_unnamed_storms)) {
  storm_keys_master <- storm_keys_master[
    !grepl("_(UNNAMED|NOT_NAMED)_", storm_uid)
  ]
}

storm_keys_master[, storm_id := storm_uid]
storm_keys_master[, basin_code := sub("_.*$", "", storm_uid)]

fwrite(storm_keys_master, out_master_storms_csv)

cat("Usable storms in master list:", nrow(storm_keys_master), "\n")
cat("Usable storms by basin in master list:\n")
print(storm_keys_master[, .N, by = basin_code][order(basin_code)])

if (nrow(storm_keys_master) == 0) {
  stop("StormR found no usable storms near the district AOI.")
}

# ---------------------------
# 5) HELPERS
# ---------------------------
pick_layer <- function(lyr_names, patterns) {
  hits <- character(0)

  for (p in patterns) {
    h <- lyr_names[grepl(p, lyr_names, ignore.case = TRUE)]
    if (length(h) > 0) hits <- c(hits, h)
  }

  hits <- unique(hits)

  if (length(hits) == 0) return(NA_character_)

  hits[1]
}

fix_stormr_longitude <- function(r) {
  e <- terra::ext(r)

  if (e$xmax > 180) {
    r <- terra::rotate(r)
  }

  r
}

count_overlap_cells <- function(r, polys_sf) {
  vals <- exactextractr::exact_extract(
    r,
    polys_sf,
    function(values, coverage_fraction) {
      sum(!is.na(values))
    }
  )

  as.integer(vals)
}

extract_mean_safe <- function(r, polys_sf) {
  vals <- exactextractr::exact_extract(r, polys_sf, "mean")
  vals <- as.numeric(vals)
  vals[is.nan(vals)] <- NA_real_
  vals
}

extract_max_safe <- function(r, polys_sf) {
  vals <- exactextractr::exact_extract(r, polys_sf, "max")
  vals <- as.numeric(vals)
  vals[is.nan(vals)] <- NA_real_
  vals
}

extract_frac_positive_safe <- function(r, polys_sf) {
  vals <- exactextractr::exact_extract(
    r,
    polys_sf,
    function(values, coverage_fraction) {
      keep <- !is.na(values) & !is.na(coverage_fraction)

      if (!any(keep)) return(NA_real_)

      weighted.mean(values[keep] > 0, coverage_fraction[keep])
    }
  )

  vals <- as.numeric(vals)
  vals[is.nan(vals)] <- NA_real_
  vals
}

build_single_storm_sts <- function(sds_obj, district_aoi_obj, storm_uid_value, storm_season_value) {
  tryCatch(
    StormR::defStormsList(
      sds = sds_obj,
      loi = district_aoi_obj,
      names = storm_uid_value,
      seasons = c(storm_season_value, storm_season_value),
      maxDist = 1000,
      verbose = 0
    ),
    error = function(e) e
  )
}

extract_one_storm_to_districts <- function(
    storm_uid_value,
    storm_season_value,
    sds_obj,
    district_aoi_obj,
    districts_year,
    storm_raster_dir
) {
  msg_id <- storm_uid_value
  message("Processing storm: ", msg_id)

  if (nrow(districts_year) == 0) {
    return(list(
      exposure = NULL,
      log = data.table(
        storm_uid = storm_uid_value,
        storm_season = storm_season_value,
        storm_id = msg_id,
        status = "no_districts",
        note = "No district polygons for this year",
        n_districts = 0L,
        n_overlap_districts = NA_integer_,
        n_nonmissing_msw = NA_integer_,
        n_any_exp18 = NA_integer_,
        max_msw = NA_real_
      )
    ))
  }

  sts_one <- build_single_storm_sts(
    sds_obj = sds_obj,
    district_aoi_obj = district_aoi_obj,
    storm_uid_value = storm_uid_value,
    storm_season_value = storm_season_value
  )

  if (inherits(sts_one, "error") || is.null(sts_one)) {
    return(list(
      exposure = NULL,
      log = data.table(
        storm_uid = storm_uid_value,
        storm_season = storm_season_value,
        storm_id = msg_id,
        status = "defStormsList_single_failed",
        note = if (inherits(sts_one, "error")) conditionMessage(sts_one) else "NULL returned",
        n_districts = nrow(districts_year),
        n_overlap_districts = NA_integer_,
        n_nonmissing_msw = NA_integer_,
        n_any_exp18 = NA_integer_,
        max_msw = NA_real_
      )
    ))
  }

  nm_one <- tryCatch(
    as.character(StormR::getNames(sts_one)),
    error = function(e) character(0)
  )

  ss_one <- tryCatch(
    as.integer(StormR::getSeasons(sts_one)),
    error = function(e) integer(0)
  )

  if (
    length(nm_one) == 0 ||
      !(storm_uid_value %in% nm_one) ||
      !(storm_season_value %in% ss_one)
  ) {
    return(list(
      exposure = NULL,
      log = data.table(
        storm_uid = storm_uid_value,
        storm_season = storm_season_value,
        storm_id = msg_id,
        status = "single_storm_not_found",
        note = paste("Returned names:", paste(nm_one, collapse = "; ")),
        n_districts = nrow(districts_year),
        n_overlap_districts = NA_integer_,
        n_nonmissing_msw = NA_integer_,
        n_any_exp18 = NA_integer_,
        max_msw = NA_real_
      )
    ))
  }

  check_stormr_times(StormR::getObs(StormR::getStorm(sts_one, storm_uid_value))$iso.time, storm_uid_value)

  ras <- tryCatch(
    StormR::spatialBehaviour(
      sts = sts_one,
      product = c("MSW", "Exposure"),
      windThreshold = stormr_wind_thresholds,
      method = stormr_method,
      asymmetry = stormr_asymmetry,
      empiricalRMW = stormr_empirical_rmw,
      spaceRes = stormr_space_res,
      tempRes = stormr_temp_res,
      verbose = 0
    ),
    error = function(e) e
  )

  if (inherits(ras, "error") || is.null(ras)) {
    return(list(
      exposure = NULL,
      log = data.table(
        storm_uid = storm_uid_value,
        storm_season = storm_season_value,
        storm_id = msg_id,
        status = "spatialBehaviour_failed",
        note = if (inherits(ras, "error")) conditionMessage(ras) else "NULL returned",
        n_districts = nrow(districts_year),
        n_overlap_districts = NA_integer_,
        n_nonmissing_msw = NA_integer_,
        n_any_exp18 = NA_integer_,
        max_msw = NA_real_
      )
    ))
  }

  ras <- fix_stormr_longitude(ras)
  lyr_names <- names(ras)

  msw_layer   <- pick_layer(lyr_names, c("^MSW$", "MSW"))
  exp18_layer <- pick_layer(lyr_names, c("Exposure_18$", "Exposure.*18"))
  exp33_layer <- pick_layer(lyr_names, c("Exposure_33$", "Exposure.*33"))
  exp42_layer <- pick_layer(lyr_names, c("Exposure_42$", "Exposure.*42"))
  exp49_layer <- pick_layer(lyr_names, c("Exposure_49$", "Exposure.*49"))
  exp58_layer <- pick_layer(lyr_names, c("Exposure_58$", "Exposure.*58"))
  exp70_layer <- pick_layer(lyr_names, c("Exposure_70$", "Exposure.*70"))

  if (is.na(msw_layer)) {
    return(list(
      exposure = NULL,
      log = data.table(
        storm_uid = storm_uid_value,
        storm_season = storm_season_value,
        storm_id = msg_id,
        status = "missing_msw_layer",
        note = paste(lyr_names, collapse = "; "),
        n_districts = nrow(districts_year),
        n_overlap_districts = NA_integer_,
        n_nonmissing_msw = NA_integer_,
        n_any_exp18 = NA_integer_,
        max_msw = NA_real_
      )
    ))
  }

  safe_name <- gsub("[^A-Za-z0-9_]+", "_", msg_id)
  out_rast_file <- file.path(storm_raster_dir, paste0("stormr_", safe_name, ".tif"))

  try(
    terra::writeRaster(ras, out_rast_file, overwrite = TRUE),
    silent = TRUE
  )

  get_mean <- function(layer_name) {
    if (is.na(layer_name)) return(rep(NA_real_, nrow(districts_year)))
    extract_mean_safe(ras[[layer_name]], districts_year)
  }

  get_max <- function(layer_name) {
    if (is.na(layer_name)) return(rep(NA_real_, nrow(districts_year)))
    extract_max_safe(ras[[layer_name]], districts_year)
  }

  get_frac <- function(layer_name) {
    if (is.na(layer_name)) return(rep(NA_real_, nrow(districts_year)))
    extract_frac_positive_safe(ras[[layer_name]], districts_year)
  }

  exposure_dt <- data.table(
    district_uid = districts_year$district_uid,
    year = districts_year$year,
    join_id = districts_year$join_id,
    district_id = districts_year$district_id,
    storm_uid = storm_uid_value,
    storm_season = storm_season_value,
    storm_id = msg_id,
    tc_msw_mean = get_mean(msw_layer),
    tc_msw_max = get_max(msw_layer),
    tc_area_frac_exp18 = get_frac(exp18_layer),
    tc_area_frac_exp33 = get_frac(exp33_layer),
    tc_area_frac_exp42 = get_frac(exp42_layer),
    tc_area_frac_exp49 = get_frac(exp49_layer),
    tc_area_frac_exp58 = get_frac(exp58_layer),
    tc_area_frac_exp70 = get_frac(exp70_layer),
    tc_hours_exp18_mean = get_mean(exp18_layer),
    tc_hours_exp33_mean = get_mean(exp33_layer),
    tc_hours_exp42_mean = get_mean(exp42_layer),
    tc_hours_exp49_mean = get_mean(exp49_layer),
    tc_hours_exp58_mean = get_mean(exp58_layer),
    tc_hours_exp70_mean = get_mean(exp70_layer)
  )

  overlap_cells <- count_overlap_cells(ras[[msw_layer]], districts_year)
  n_overlap_districts <- sum(overlap_cells > 0, na.rm = TRUE)
  n_nonmissing_msw <- sum(!is.na(exposure_dt$tc_msw_max))
  n_any_exp18 <- sum(
    !is.na(exposure_dt$tc_area_frac_exp18) &
      exposure_dt$tc_area_frac_exp18 > 0
  )

  status_here <- if (n_overlap_districts > 0) "ok" else "ok_no_overlap"

  if (status_here == "ok_no_overlap") {
    exposure_dt <- NULL
  }

  list(
    exposure = exposure_dt,
    log = data.table(
      storm_uid = storm_uid_value,
      storm_season = storm_season_value,
      storm_id = msg_id,
      status = status_here,
      note = paste0(
        out_rast_file,
        " | n_district_overlap_cells>0=",
        n_overlap_districts
      ),
      n_districts = nrow(districts_year),
      n_overlap_districts = n_overlap_districts,
      n_nonmissing_msw = n_nonmissing_msw,
      n_any_exp18 = n_any_exp18,
      max_msw = if (
        is.null(exposure_dt) || all(is.na(exposure_dt$tc_msw_max))
      ) {
        NA_real_
      } else {
        max(exposure_dt$tc_msw_max, na.rm = TRUE)
      }
    )
  )
}

# ---------------------------
# 6) RUN STORM EXTRACTION YEAR-BY-YEAR
# ---------------------------
storm_results_all <- vector("list", length(years_to_run))
names(storm_results_all) <- as.character(years_to_run)

storm_log_list <- vector("list", length(years_to_run))
names(storm_log_list) <- as.character(years_to_run)

for (yy in years_to_run) {
  cat("\n====================================\n")
  cat("Processing StormR extractions for year:", yy, "\n")
  cat("====================================\n")

  districts_y <- districts_sf %>% filter(year == yy)

  cat("Districts this year:", nrow(districts_y), "\n")

  if (nrow(districts_y) == 0) {
    storm_results_all[[as.character(yy)]] <- NULL
    storm_log_list[[as.character(yy)]] <- NULL
    next
  }

  storm_keys_y <- storm_keys_master[storm_season == yy]
  setorder(storm_keys_y, storm_uid)

  cat("Storms this year:", nrow(storm_keys_y), "\n")

  if (nrow(storm_keys_y) == 0) {
    storm_results_all[[as.character(yy)]] <- NULL
    storm_log_list[[as.character(yy)]] <- NULL
    rm(districts_y, storm_keys_y)
    gc()
    next
  }

  res_y <- parallel::mclapply(seq_len(nrow(storm_keys_y)), mc.cores = TC_WORKERS, mc.preschedule = FALSE, FUN = function(i) {
    extract_one_storm_to_districts(
      storm_uid_value = storm_keys_y$storm_uid[i],
      storm_season_value = storm_keys_y$storm_season[i],
      sds_obj = sds,
      district_aoi_obj = district_aoi,
      districts_year = districts_y,
      storm_raster_dir = storm_raster_dir
    )
  })

  # A worker that stops returns an error or nothing, so check that every storm came back
  bad <- !vapply(res_y, function(z) is.list(z) && is.data.frame(z$log), logical(1))
  if (length(res_y) < nrow(storm_keys_y) || any(bad)) {
    stop("Storms failed in ", yy, ": ", paste(storm_keys_y$storm_uid[bad], vapply(res_y[bad], function(z) paste(as.character(z), collapse = " "), ""), collapse = "; "))
  }

  results_y <- lapply(res_y, `[[`, "exposure")
  logs_y <- lapply(res_y, `[[`, "log")
  rm(res_y)

  results_y <- results_y[!vapply(results_y, is.null, logical(1))]
  logs_y <- logs_y[!vapply(logs_y, is.null, logical(1))]

  storm_results_all[[as.character(yy)]] <- if (length(results_y) == 0) {
    NULL
  } else {
    rbindlist(results_y, use.names = TRUE, fill = TRUE)
  }

  storm_log_list[[as.character(yy)]] <- if (length(logs_y) == 0) {
    NULL
  } else {
    rbindlist(logs_y, use.names = TRUE, fill = TRUE)
  }

  year_log_dt <- storm_log_list[[as.character(yy)]]

  if (!is.null(year_log_dt) && nrow(year_log_dt) > 0) {
    cat("\nModel status counts for", yy, ":\n")
    print(year_log_dt[, .N, by = status][order(-N)])

    cat("\nTop 10 storm logs for", yy, ":\n")
    print(year_log_dt[1:min(10, .N)])
  }

  rm(districts_y, storm_keys_y, results_y, logs_y, year_log_dt)
  gc()
}

storm_results <- storm_results_all[!vapply(storm_results_all, is.null, logical(1))]
model_log <- storm_log_list[!vapply(storm_log_list, is.null, logical(1))]

model_log_dt <- if (length(model_log) == 0) {
  data.table(
    storm_uid = character(),
    storm_season = integer(),
    storm_id = character(),
    status = character(),
    note = character(),
    n_districts = integer(),
    n_overlap_districts = integer(),
    n_nonmissing_msw = integer(),
    n_any_exp18 = integer(),
    max_msw = numeric()
  )
} else {
  rbindlist(model_log, use.names = TRUE, fill = TRUE)
}

fwrite(model_log_dt, out_model_log_csv)

cat("\nOverall model log summary:\n")
print(model_log_dt[, .N, by = status][order(-N)])

# A storm that failed is not a storm without exposure, so nothing is saved until every storm has run
failed_storms <- model_log_dt[!status %in% c("ok", "ok_no_overlap")]
if (nrow(failed_storms) > 0) {
  stop(nrow(failed_storms), " storms failed, see ", out_model_log_csv, ": ", paste(failed_storms$storm_uid, failed_storms$status, collapse = "; "))
}

if (length(storm_results) == 0) {
  stop(
    "No storm-level district exposure outputs were created by StormR. See model log: ",
    out_model_log_csv
  )
}

district_tc_storm_exposure_stormr <- rbindlist(
  storm_results,
  use.names = TRUE,
  fill = TRUE
)

district_tc_storm_exposure_stormr <- unique(
  district_tc_storm_exposure_stormr,
  by = c("district_uid", "year", "join_id", "district_id", "storm_id")
)

cat("\nStorm-level exposure rows:", nrow(district_tc_storm_exposure_stormr), "\n")
cat(
  "Unique storms with exposure output:",
  uniqueN(district_tc_storm_exposure_stormr$storm_id),
  "\n"
)

storm_log <- district_tc_storm_exposure_stormr[
  ,
  .(
    n_districts = .N,
    max_tc_msw_max = if (all(is.na(tc_msw_max))) NA_real_ else max(tc_msw_max, na.rm = TRUE),
    mean_tc_msw_mean = if (all(is.na(tc_msw_mean))) NA_real_ else mean(tc_msw_mean, na.rm = TRUE),
    n_any_exp18 = sum(!is.na(tc_area_frac_exp18) & tc_area_frac_exp18 > 0, na.rm = TRUE),
    n_any_exp33 = sum(!is.na(tc_area_frac_exp33) & tc_area_frac_exp33 > 0, na.rm = TRUE)
  ),
  by = .(year, storm_id, storm_uid, storm_season)
][order(year, storm_id)]

fwrite(storm_log, out_storm_log_csv)

cat("\nStorm exposure summary, first 20 rows:\n")
print(storm_log[1:min(20, .N)])

# ---------------------------
# 7) AGGREGATE TO DISTRICT-YEAR
# ---------------------------
district_tc_storm_exposure_stormr[
  ,
  `:=`(
    tc_any_exp18 = as.integer(!is.na(tc_area_frac_exp18) & tc_area_frac_exp18 > 0),
    tc_any_exp33 = as.integer(!is.na(tc_area_frac_exp33) & tc_area_frac_exp33 > 0),
    tc_any_exp42 = as.integer(!is.na(tc_area_frac_exp42) & tc_area_frac_exp42 > 0),
    tc_any_exp49 = as.integer(!is.na(tc_area_frac_exp49) & tc_area_frac_exp49 > 0),
    tc_any_exp58 = as.integer(!is.na(tc_area_frac_exp58) & tc_area_frac_exp58 > 0),
    tc_any_exp70 = as.integer(!is.na(tc_area_frac_exp70) & tc_area_frac_exp70 > 0)
  )
]

district_tc_yearly_stormr <- district_tc_storm_exposure_stormr[
  ,
  .(
    tc_n_storms_any_18 = sum(tc_any_exp18 == 1, na.rm = TRUE),
    tc_n_storms_any_33 = sum(tc_any_exp33 == 1, na.rm = TRUE),
    tc_n_storms_any_42 = sum(tc_any_exp42 == 1, na.rm = TRUE),
    tc_n_storms_any_49 = sum(tc_any_exp49 == 1, na.rm = TRUE),
    tc_n_storms_any_58 = sum(tc_any_exp58 == 1, na.rm = TRUE),
    tc_n_storms_any_70 = sum(tc_any_exp70 == 1, na.rm = TRUE),

    tc_exposed_ts = as.integer(any(tc_any_exp18 == 1, na.rm = TRUE)),
    tc_exposed_cat1 = as.integer(any(tc_any_exp33 == 1, na.rm = TRUE)),
    tc_exposed_cat2 = as.integer(any(tc_any_exp42 == 1, na.rm = TRUE)),
    tc_exposed_cat3 = as.integer(any(tc_any_exp49 == 1, na.rm = TRUE)),
    tc_exposed_cat4 = as.integer(any(tc_any_exp58 == 1, na.rm = TRUE)),
    tc_exposed_cat5 = as.integer(any(tc_any_exp70 == 1, na.rm = TRUE)),

    tc_msw_year_max = if (all(is.na(tc_msw_max))) NA_real_ else max(tc_msw_max, na.rm = TRUE),
    tc_msw_year_mean_of_stormmax = if (all(is.na(tc_msw_max))) NA_real_ else mean(tc_msw_max, na.rm = TRUE),

    tc_max_area_frac_ts = if (all(is.na(tc_area_frac_exp18))) NA_real_ else max(tc_area_frac_exp18, na.rm = TRUE),
    tc_max_area_frac_cat1 = if (all(is.na(tc_area_frac_exp33))) NA_real_ else max(tc_area_frac_exp33, na.rm = TRUE),
    tc_max_area_frac_cat2 = if (all(is.na(tc_area_frac_exp42))) NA_real_ else max(tc_area_frac_exp42, na.rm = TRUE),
    tc_max_area_frac_cat3 = if (all(is.na(tc_area_frac_exp49))) NA_real_ else max(tc_area_frac_exp49, na.rm = TRUE),
    tc_max_area_frac_cat4 = if (all(is.na(tc_area_frac_exp58))) NA_real_ else max(tc_area_frac_exp58, na.rm = TRUE),
    tc_max_area_frac_cat5 = if (all(is.na(tc_area_frac_exp70))) NA_real_ else max(tc_area_frac_exp70, na.rm = TRUE),

    tc_max_hours_exp18_mean = if (all(is.na(tc_hours_exp18_mean))) NA_real_ else max(tc_hours_exp18_mean, na.rm = TRUE),
    tc_max_hours_exp33_mean = if (all(is.na(tc_hours_exp33_mean))) NA_real_ else max(tc_hours_exp33_mean, na.rm = TRUE),
    tc_max_hours_exp42_mean = if (all(is.na(tc_hours_exp42_mean))) NA_real_ else max(tc_hours_exp42_mean, na.rm = TRUE),
    tc_max_hours_exp49_mean = if (all(is.na(tc_hours_exp49_mean))) NA_real_ else max(tc_hours_exp49_mean, na.rm = TRUE),
    tc_max_hours_exp58_mean = if (all(is.na(tc_hours_exp58_mean))) NA_real_ else max(tc_hours_exp58_mean, na.rm = TRUE),
    tc_max_hours_exp70_mean = if (all(is.na(tc_hours_exp70_mean))) NA_real_ else max(tc_hours_exp70_mean, na.rm = TRUE)
  ),
  by = .(district_uid, year, join_id, district_id)
]

# ---------------------------
# 7B) COMPLETE DISTRICT-YEAR PANEL WITH ZEROES
# ---------------------------
all_district_years <- as.data.table(
  st_drop_geometry(districts_sf)[
    ,
    c("district_uid", "year", "join_id", "district_id", "state_fips", "district_name", "nces_name")
  ]
)

district_tc_yearly_stormr <- merge(
  all_district_years,
  district_tc_yearly_stormr,
  by = c("district_uid", "year", "join_id", "district_id"),
  all.x = TRUE
)

flag_cols <- c(
  "tc_exposed_ts", "tc_exposed_cat1", "tc_exposed_cat2",
  "tc_exposed_cat3", "tc_exposed_cat4", "tc_exposed_cat5"
)

count_cols <- c(
  "tc_n_storms_any_18", "tc_n_storms_any_33", "tc_n_storms_any_42",
  "tc_n_storms_any_49", "tc_n_storms_any_58", "tc_n_storms_any_70"
)

num_fill_zero <- c(
  "tc_msw_year_max", "tc_msw_year_mean_of_stormmax",
  "tc_max_area_frac_ts", "tc_max_area_frac_cat1", "tc_max_area_frac_cat2",
  "tc_max_area_frac_cat3", "tc_max_area_frac_cat4", "tc_max_area_frac_cat5",
  "tc_max_hours_exp18_mean", "tc_max_hours_exp33_mean",
  "tc_max_hours_exp42_mean", "tc_max_hours_exp49_mean",
  "tc_max_hours_exp58_mean", "tc_max_hours_exp70_mean"
)

for (cc in flag_cols) {
  district_tc_yearly_stormr[is.na(get(cc)), (cc) := 0L]
}

for (cc in count_cols) {
  district_tc_yearly_stormr[is.na(get(cc)), (cc) := 0L]
}

for (cc in num_fill_zero) {
  district_tc_yearly_stormr[is.na(get(cc)) | !is.finite(get(cc)), (cc) := 0]
}

cat("\nDistrict-year tropical cyclone rows:", nrow(district_tc_yearly_stormr), "\n")
cat(
  "Unique district-years with TC summary:",
  uniqueN(district_tc_yearly_stormr[, .(district_uid, year)]),
  "\n"
)

# ---------------------------
# 8) DIAGNOSTICS
# ---------------------------
diag_tc_year <- district_tc_yearly_stormr[
  ,
  .(
    n_districts = .N,
    pct_exposed_ts = mean(tc_exposed_ts == 1, na.rm = TRUE),
    pct_exposed_cat1 = mean(tc_exposed_cat1 == 1, na.rm = TRUE),
    mean_tc_msw_year_max = mean(tc_msw_year_max, na.rm = TRUE),
    mean_tc_n_storms_any_18 = mean(tc_n_storms_any_18, na.rm = TRUE)
  ),
  by = year
][order(year)]

cat("\nStormR district-year diagnostics:\n")
print(diag_tc_year)

# ---------------------------
# 9) SAVE OUTPUTS
# ---------------------------
fwrite(district_tc_storm_exposure_stormr, out_storm_exposure_csv)
fwrite(district_tc_yearly_stormr, out_yearly_csv)
fwrite(diag_tc_year, out_diag_csv)

save(
  sds,
  sts_master,
  storm_keys_master,
  storm_log,
  model_log_dt,
  district_tc_storm_exposure_stormr,
  district_tc_yearly_stormr,
  diag_tc_year,
  districts_sf,
  district_aoi,
  file = out_rdata
)

cat("\nDONE.\n")
cat("Saved master storms CSV: ", out_master_storms_csv, "\n", sep = "")
cat("Saved storm exposure CSV: ", out_storm_exposure_csv, "\n", sep = "")
cat("Saved yearly TC CSV: ", out_yearly_csv, "\n", sep = "")
cat("Saved storm log CSV: ", out_storm_log_csv, "\n", sep = "")
cat("Saved model log CSV: ", out_model_log_csv, "\n", sep = "")
cat("Saved yearly diagnostics CSV: ", out_diag_csv, "\n", sep = "")
cat("Saved RData: ", out_rdata, "\n", sep = "")

print(diag_tc_year)
print(district_tc_yearly_stormr[1:min(10, .N)])
