# ============================================================
# qa_ozone_units.R
# Checks ozone units, thresholds and exceedance counts against EPA monitors.
#
# 1. Units, scale factors and fill values in one Wang and one Liu file.
# 2. Exceedance counts at 140 ug/m3 versus 137.2 ug/m3 (70 ppb x 1.96 at 25 C).
# 3. EPA AQS monitors (2013, 2017, 2022) against Wang and Liu at the monitor cells.
# 4. District polygon mean versus the district's highest cell, for 2017.
# 5. Annual mean MDA8 in ppb for both products.
# Outputs go to output/qa/ozone_units_check/.
# ============================================================

source(here::here("R", "00_config.R"))

suppressPackageStartupMessages({
  library(data.table)
  library(ncdf4)
  library(sf)
  library(terra)
})

qa_dir <- file.path(OUTPUT_DIR, "qa", "ozone_units_check")
dir.create(qa_dir, recursive = TRUE, showWarnings = FALSE)
aqs_dir <- file.path(RAW_DIR, "aqs")
dir.create(aqs_dir, recursive = TRUE, showWarnings = FALSE)

PPB_TO_UGM3 <- 1.96          # 25 C and 1 atm, the reference state Wang et al. use
THRESH_PPB  <- 70
THRESH_UG_EQ <- THRESH_PPB * PPB_TO_UGM3   # 137.2
AQS_YEARS <- c(2013L, 2017L, 2022L)
SPATIAL_YEAR <- 2017L
only_parts <- Sys.getenv("QA_PARTS", "1,2,3,4,5")
run_part <- function(k) k %in% strsplit(only_parts, ",")[[1]]

wang_file <- function(d) {
  file.path(OZONE_WANG_DIR, format(d, "%Y"), format(d, "%Y"), paste0("ozone-", format(d, "%Y%m%d"), ".nc"))
}
liu_file <- function(y, m) file.path(OZONE_LIU_DIR, sprintf("CONUS_O3_MDA8_p01_daily_%d%02d.nc", y, m))

# ------------------------------------------------------------
# 1) Units, scale factors and fill values
# ------------------------------------------------------------
if (run_part("1")) {
  describe_nc <- function(path, var = "O3") {
    nc <- nc_open(path); on.exit(nc_close(nc))
    att <- ncatt_get(nc, var)
    v  <- ncvar_get(nc, var)
    vr <- ncvar_get(nc, var, raw_datavals = TRUE)
    data.table(
      file = basename(path),
      units = if (is.null(att$units)) NA_character_ else att$units,
      long_name = if (is.null(att$long_name)) NA_character_ else att$long_name,
      scale_factor = if (is.null(att$scale_factor)) NA_real_ else att$scale_factor,
      add_offset = if (is.null(att$add_offset)) NA_real_ else att$add_offset,
      fill_value = if (is.null(att[["_FillValue"]])) NA_real_ else att[["_FillValue"]],
      min_value = min(v, na.rm = TRUE), max_value = max(v, na.rm = TRUE),
      pct_na = 100 * mean(is.na(v)),
      n_negative = sum(v < 0, na.rm = TRUE),
      unpacked_equals_raw = isTRUE(all.equal(v, vr))
    )
  }
  units_dt <- rbind(
    describe_nc(wang_file(as.Date("2017-07-15"))),
    describe_nc(liu_file(2017, 7))
  )
  fwrite(units_dt, file.path(qa_dir, "1_netcdf_units.csv"))
  print(units_dt)
}

# ------------------------------------------------------------
# 2) and 5) Thresholds and annual means from the district-day files
# ------------------------------------------------------------
if (run_part("2") || run_part("5")) {
  wang_dd <- fread(file.path(DERIVED_DIR, "district_ozone_daily_mean.csv"),
                   select = c("district_uid", "year", "state_fips", "mean_ozone"))
  liu_dd  <- fread(file.path(DERIVED_DIR, "district_ozone_liu_daily_mean.csv"),
                   select = c("district_uid", "year", "state_fips", "mean_ozone"))
  conus <- function(dt) dt[!(state_fips %in% c(2L, 15L, 72L, "02", "15", "72"))]
  wang_dd <- conus(wang_dd); liu_dd <- conus(liu_dd)

  if (run_part("2")) {
    thr <- wang_dd[, .(
      district_days = .N,
      n_ge140 = sum(mean_ozone >= 140, na.rm = TRUE),
      n_137_to_140 = sum(mean_ozone >= THRESH_UG_EQ & mean_ozone < 140, na.rm = TRUE),
      n_ge137 = sum(mean_ozone >= THRESH_UG_EQ, na.rm = TRUE),
      n_districts = uniqueN(district_uid)
    ), by = year][order(year)]
    thr[, mean_days_ge140_per_district := n_ge140 / n_districts]
    thr[, mean_days_ge137_per_district := n_ge137 / n_districts]
    liu_thr <- liu_dd[, .(liu_n_gt70 = sum(mean_ozone > 70, na.rm = TRUE),
                          liu_n_ge70 = sum(mean_ozone >= 70, na.rm = TRUE),
                          liu_n_districts = uniqueN(district_uid)), by = year]
    thr <- merge(thr, liu_thr, by = "year")
    thr[, liu_mean_days_ge70_per_district := liu_n_ge70 / liu_n_districts]
    fwrite(thr, file.path(qa_dir, "2_threshold_sensitivity.csv"))
    print(thr)
  }

  if (run_part("5")) {
    am <- merge(
      wang_dd[, .(wang_mean_ugm3 = mean(mean_ozone, na.rm = TRUE),
                  wang_p99_ugm3 = quantile(mean_ozone, 0.99, na.rm = TRUE)), by = year],
      liu_dd[, .(liu_mean_ppb = mean(mean_ozone, na.rm = TRUE),
                 liu_p99_ppb = quantile(mean_ozone, 0.99, na.rm = TRUE)), by = year],
      by = "year"
    )
    am[, wang_mean_ppb := wang_mean_ugm3 / PPB_TO_UGM3]
    am[, wang_p99_ppb := wang_p99_ugm3 / PPB_TO_UGM3]
    fwrite(am[order(year)], file.path(qa_dir, "5_annual_mean_mda8.csv"))
    print(am[order(year)])
  }
  rm(wang_dd, liu_dd); gc()
}

# ------------------------------------------------------------
# 3) EPA AQS monitors against Wang and Liu
# ------------------------------------------------------------
region_of_state <- function(st) {
  ne <- c("09","23","25","33","44","50","34","36","42")
  mw <- c("17","18","26","39","55","19","20","27","29","31","38","46")
  so <- c("10","11","12","13","24","37","45","51","54","01","21","28","47","05","22","40","48")
  we <- c("04","08","16","30","32","35","49","56","06","41","53")
  fifelse(st %in% ne, "Northeast", fifelse(st %in% mw, "Midwest",
          fifelse(st %in% so, "South", fifelse(st %in% we, "West", NA_character_))))
}

if (run_part("3")) {
  aqs <- rbindlist(lapply(AQS_YEARS, function(y) {
    z <- file.path(aqs_dir, sprintf("daily_44201_%d.zip", y))
    if (!file.exists(z)) {
      download.file(sprintf("https://aqs.epa.gov/aqsweb/airdata/daily_44201_%d.zip", y), z, mode = "wb")
    }
    d <- fread(cmd = paste("unzip -p", shQuote(z)), colClasses = list(character = c("State Code", "County Code", "Site Num")))
    d[`Pollutant Standard` == "Ozone 8-hour 2015" & `Observation Percent` >= 75]
  }))
  aqs[, site := paste(`State Code`, `County Code`, `Site Num`, sep = "-")]
  aqs[, date := as.Date(`Date Local`)]
  # One value per site and day: the highest POC, as EPA design values do.
  aqs <- aqs[, .(mda8_ppb = 1000 * max(`1st Max Value`), lat = Latitude[1], lon = Longitude[1],
                 state = `State Code`[1]), by = .(site, date)]
  aqs <- aqs[!(state %in% c("02", "15", "72", "78", "80", "CC")) & lon > -125 & lon < -66 & lat > 24 & lat < 50]
  aqs[, region := region_of_state(state)]
  sites <- unique(aqs[, .(site, lat, lon)])
  message("AQS CONUS sites: ", nrow(sites), "  site-days: ", nrow(aqs))

  # Wang: index cells by the file's own coordinate vectors, which is independent of
  # how 05a builds its raster.
  nc0 <- nc_open(wang_file(as.Date("2017-07-15")))
  wlat <- ncvar_get(nc0, "latitude"); wlon <- ncvar_get(nc0, "longitude"); nc_close(nc0)
  sites[, wi := vapply(lat, function(a) which.min(abs(wlat - a)), integer(1))]
  sites[, wj := vapply(lon, function(a) which.min(abs(wlon - a)), integer(1))]

  wang_pts <- rbindlist(lapply(sort(unique(aqs$date)), function(d) {
    f <- wang_file(d)
    if (!file.exists(f)) return(NULL)
    v <- tryCatch({ nc <- nc_open(f); on.exit(nc_close(nc)); ncvar_get(nc, "O3") }, error = function(e) NULL)
    if (is.null(v)) return(NULL)
    data.table(site = sites$site, date = d, wang_ugm3 = v[cbind(sites$wi, sites$wj)])
  }))

  # Liu: one monthly read, indexed by its coordinate vectors.
  nc0 <- nc_open(liu_file(2017, 7))
  llat <- ncvar_get(nc0, "lat"); llon <- ncvar_get(nc0, "lon"); nc_close(nc0)
  sites[, li := vapply(lon, function(a) which.min(abs(llon - a)), integer(1))]
  sites[, lj := vapply(lat, function(a) which.min(abs(llat - a)), integer(1))]
  liu_pts <- rbindlist(lapply(AQS_YEARS, function(y) rbindlist(lapply(1:12, function(m) {
    nc <- nc_open(liu_file(y, m)); on.exit(nc_close(nc))
    nd <- nc$dim$time$len
    v <- ncvar_get(nc, "O3")
    dates <- seq(as.Date(sprintf("%d-%02d-01", y, m)), by = "day", length.out = nd)
    rbindlist(lapply(seq_len(nd), function(k) data.table(
      site = sites$site, date = dates[k], liu_ppb = v[cbind(sites$li, sites$lj, k)])))
  }))))

  m <- merge(aqs, wang_pts, by = c("site", "date"), all.x = TRUE)
  m <- merge(m, liu_pts, by = c("site", "date"), all.x = TRUE)
  m[, wang_ppb := wang_ugm3 / PPB_TO_UGM3]
  m[, year := as.integer(format(date, "%Y"))]
  fwrite(m, file.path(qa_dir, "3_aqs_site_days_matched.csv"))

  daily_stats <- function(dt) {
    dt[!is.na(wang_ppb) & !is.na(liu_ppb), .(
      n_site_days = .N,
      r_wang = cor(mda8_ppb, wang_ppb), r_liu = cor(mda8_ppb, liu_ppb),
      bias_wang_ppb = mean(wang_ppb - mda8_ppb), bias_liu_ppb = mean(liu_ppb - mda8_ppb),
      monitor_mean_ppb = mean(mda8_ppb),
      n_monitor_days_gt70 = sum(mda8_ppb > 70),
      bias_wang_when_monitor_gt70 = mean((wang_ppb - mda8_ppb)[mda8_ppb > 70]),
      bias_liu_when_monitor_gt70 = mean((liu_ppb - mda8_ppb)[mda8_ppb > 70]),
      hit_rate_wang = mean(wang_ppb[mda8_ppb > 70] > 70),
      hit_rate_liu = mean(liu_ppb[mda8_ppb > 70] > 70),
      # the same shares at the threshold the site uses, at or above 70 ppb (137.2 ug/m3 for Wang)
      n_monitor_days_ge70 = sum(mda8_ppb >= 70),
      hit_rate_wang_ge70 = mean(wang_ugm3[mda8_ppb >= 70] >= THRESH_UG_EQ),
      hit_rate_liu_ge70 = mean(liu_ppb[mda8_ppb >= 70] >= 70)
    )]
  }
  st_all <- cbind(scope = "CONUS", daily_stats(m))
  st_reg <- m[!is.na(region), cbind(scope = region, daily_stats(.SD)), by = region][, region := NULL]
  st_yr  <- m[, cbind(scope = as.character(year), daily_stats(.SD)), by = year][, year := NULL]
  daily_dt <- rbind(st_all, st_reg, st_yr, fill = TRUE)
  fwrite(daily_dt, file.path(qa_dir, "3_aqs_daily_agreement.csv"))
  print(daily_dt)

  # Annual exceedance days per monitor.
  ex <- m[!is.na(wang_ppb) & !is.na(liu_ppb), .(
    monitor_days_gt70 = sum(mda8_ppb > 70),
    wang_days_ge137 = sum(wang_ugm3 >= THRESH_UG_EQ),
    wang_days_ge140 = sum(wang_ugm3 >= 140),
    liu_days_gt70 = sum(liu_ppb > 70),
    n_days = .N
  ), by = .(site, year, region)]
  ex_sum <- rbind(
    ex[, .(scope = "CONUS", n_site_years = .N,
           monitor = mean(monitor_days_gt70), wang_137 = mean(wang_days_ge137),
           wang_140 = mean(wang_days_ge140), liu_70 = mean(liu_days_gt70),
           pct_sites_any_monitor = 100 * mean(monitor_days_gt70 > 0),
           pct_sites_any_wang140 = 100 * mean(wang_days_ge140 > 0),
           pct_sites_any_liu = 100 * mean(liu_days_gt70 > 0)), by = year],
    ex[!is.na(region), .(n_site_years = .N,
           monitor = mean(monitor_days_gt70), wang_137 = mean(wang_days_ge137),
           wang_140 = mean(wang_days_ge140), liu_70 = mean(liu_days_gt70),
           pct_sites_any_monitor = 100 * mean(monitor_days_gt70 > 0),
           pct_sites_any_wang140 = 100 * mean(wang_days_ge140 > 0),
           pct_sites_any_liu = 100 * mean(liu_days_gt70 > 0)), by = .(year, scope = region)]
  )
  setcolorder(ex_sum, c("scope", "year"))
  fwrite(ex_sum[order(scope, year)], file.path(qa_dir, "3_aqs_exceedance_days_per_monitor.csv"))
  print(ex_sum[order(scope, year)])
}

# ------------------------------------------------------------
# 4) District mean versus district maximum cell, one year
# ------------------------------------------------------------
if (run_part("4")) {
  load(DISTRICT_PANEL_RDATA)
  d_sf <- district_saipe_panel_final[district_saipe_panel_final$year == SPATIAL_YEAR, ]
  d_sf <- st_transform(st_make_valid(d_sf), 4326)
  d_sf <- d_sf[!(substr(d_sf$join_id, 1, 2) %in% c("02", "15", "72")), ]
  d_sf <- d_sf[!duplicated(d_sf$join_id), ]
  rm(district_saipe_panel_final); gc()

  nc0 <- nc_open(wang_file(as.Date("2017-07-15")))
  wlat <- ncvar_get(nc0, "latitude"); wlon <- ncvar_get(nc0, "longitude"); nc_close(nc0)
  # Crop to CONUS before extraction to save time.
  ii <- which(wlat >= 24 & wlat <= 50); jj <- which(wlon >= -125 & wlon <= -66)
  ext_conus <- ext(min(wlon[jj]) - 0.05, max(wlon[jj]) + 0.05, min(wlat[ii]) - 0.05, max(wlat[ii]) + 0.05)

  days <- seq(as.Date(sprintf("%d-01-01", SPATIAL_YEAR)), as.Date(sprintf("%d-12-31", SPATIAL_YEAR)), by = "day")
  res <- rbindlist(lapply(days, function(d) {
    f <- wang_file(d)
    if (!file.exists(f)) return(NULL)
    nc <- nc_open(f); v <- ncvar_get(nc, "O3", start = c(min(ii), min(jj)), count = c(length(ii), length(jj))); nc_close(nc)
    r <- rast(v, extent = ext_conus, crs = "EPSG:4326")
    e <- exactextractr::exact_extract(r, d_sf, c("mean", "max"), progress = FALSE)
    data.table(join_id = d_sf$join_id, date = d, mean_ugm3 = e$mean, max_ugm3 = e$max)
  }))
  fwrite(res, file.path(qa_dir, "4_district_mean_vs_max_2017_daily.csv"))
  per_d <- res[, .(days_mean_ge140 = sum(mean_ugm3 >= 140, na.rm = TRUE),
                   days_max_ge140 = sum(max_ugm3 >= 140, na.rm = TRUE),
                   days_mean_ge137 = sum(mean_ugm3 >= THRESH_UG_EQ, na.rm = TRUE),
                   days_max_ge137 = sum(max_ugm3 >= THRESH_UG_EQ, na.rm = TRUE)), by = join_id]
  sp <- per_d[, .(n_districts = .N,
                  mean_days_mean_ge140 = mean(days_mean_ge140), mean_days_max_ge140 = mean(days_max_ge140),
                  mean_days_mean_ge137 = mean(days_mean_ge137), mean_days_max_ge137 = mean(days_max_ge137),
                  pct_any_mean_ge140 = 100 * mean(days_mean_ge140 > 0), pct_any_max_ge140 = 100 * mean(days_max_ge140 > 0))]
  fwrite(sp, file.path(qa_dir, "4_district_mean_vs_max_2017_summary.csv"))
  print(sp)
}

message("Done. Outputs in ", qa_dir)
