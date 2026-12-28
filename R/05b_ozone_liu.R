# ============================================================
# 05b_ozone_liu.R
# MAIN ozone: Liu, Chu, Deziel & Chen (2026) ES&T, "Four-Decade (1980-2023)
# Surface Ozone Concentrations across the Contiguous United States".
# Daily MDA8 O3, 0.01 deg CONUS, ppb. Yale Dataverse doi:10.60600/YU/M1WT9R
# Each monthly file (CONUS_O3_MDA8_p01_daily_YYYYMM.nc) is about 0.8 GB, so 2010-2023 is about 130 GB.
#
# Mirrors 05a_ozone_wang.R so the two can be swapped:
#   - same district geometries (district_saipe_panel_final, EPSG:4326, one row per year x join_id)
#   - same output columns (mean_ozone), plus units recorded explicitly
#   - annual summary adds n_days_ozone_ge70ppb (sensitivity cutoff from config)
# Reads one day at a time from each monthly NetCDF to keep memory small.
#
# It detects the variable and dimension names at run time and prints them in the log.
# ============================================================

source(here::here("R", "00_config.R"))

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(dplyr)
  library(terra)
  library(ncdf4)
  library(exactextractr)
  library(jsonlite)
})

years_to_run <- OZONE_LIU_YEARS
dir.create(OZONE_LIU_DIR, recursive = TRUE, showWarnings = FALSE)

# OZONE_LIU_STAT=max takes each district's highest cell instead of its area-weighted mean,
# for the sensitivity analysis on spatial averaging. The value column stays mean_ozone so
# that step 08 reads either file the same way.
liu_stat <- Sys.getenv("OZONE_LIU_STAT", "mean")
stopifnot(liu_stat %in% c("mean", "max"))
sfx <- if (liu_stat == "max") "_max" else ""
out_daily_csv    <- file.path(DERIVED_DIR, if (liu_stat == "max") "district_ozone_liu_daily_max.csv" else "district_ozone_liu_daily_mean.csv")
out_annual_csv   <- file.path(DERIVED_DIR, paste0("district_year_ozone_liu", sfx, ".csv"))
out_annual_rdata <- file.path(DERIVED_DIR, paste0("district_year_ozone_liu", sfx, ".RData"))
out_diag_csv     <- file.path(DERIVED_DIR, paste0("district_ozone_liu_daily", sfx, "_diagnostics.csv"))
done_dir         <- file.path(DERIVED_DIR, paste0("ozone_liu_monthly_done", sfx))   # resume markers
dir.create(done_dir, recursive = TRUE, showWarnings = FALSE)

# Test mode: OZONE_TEST_MONTH=201301 (and optionally OZONE_TEST_DAYS=3) processes only that
# month, writes to data/derived/ozone_test and leaves the real outputs alone.
test_month <- Sys.getenv("OZONE_TEST_MONTH")
test_days  <- suppressWarnings(as.integer(Sys.getenv("OZONE_TEST_DAYS")))
if (nzchar(test_month)) {
  test_dir <- file.path(DERIVED_DIR, "ozone_test")
  dir.create(test_dir, recursive = TRUE, showWarnings = FALSE)
  for (nm in c("out_daily_csv", "out_annual_csv", "out_annual_rdata", "out_diag_csv")) {
    assign(nm, file.path(test_dir, basename(get(nm))))
  }
  unlink(c(out_daily_csv, out_diag_csv))
  done_dir <- file.path(test_dir, "done")
  unlink(done_dir, recursive = TRUE)
  dir.create(done_dir, recursive = TRUE, showWarnings = FALSE)
}

# ---------------------------------------------------------------
# 1) DOWNLOAD monthly daily files from Yale Dataverse with R/download_ozone.R,
#    which skips complete files. SKIP_OZONE_DOWNLOAD=1 uses only files on disk.
# ---------------------------------------------------------------
source(here::here("R", "download_ozone.R"))
liu_index <- data.table::as.data.table(liu_file_index())
if (nzchar(test_month)) liu_index <- liu_index[ym == test_month]
cat("Liu monthly files to use:", nrow(liu_index), "(", round(sum(liu_index$size) / 1e9, 1), "GB )\n")

# ---------------------------------------------------------------
# 2) DISTRICTS (same construction as 05a)
# ---------------------------------------------------------------
std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x)); x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x)); keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep])); out
}
pad_state <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x)); x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x)); keep <- !is.na(x)
  out[keep] <- sprintf("%02d", as.integer(x[keep])); out
}

load(DISTRICT_PANEL_RDATA)
districts_sf <- district_saipe_panel_final %>%
  filter(year %in% years_to_run) %>%
  st_make_valid() %>%
  st_transform(4326) %>%
  mutate(
    join_id = std_join_id(join_id),
    district_id = as.character(district_id),
    district_name = as.character(district_name),
    state_fips = pad_state(state_fips),
    year = as.integer(year),
    district_uid = paste0(year, "_", join_id)
  ) %>%
  filter(!is.na(join_id), !is.na(state_fips)) %>%
  group_by(district_uid, year, join_id, district_id, state_fips) %>%
  slice(1) %>%
  ungroup()

# ---------------------------------------------------------------
# 3) NetCDF helpers (dimension names detected at run time)
# ---------------------------------------------------------------
nc_layout <- function(nc) {
  dims <- names(nc$dim)
  lon_name <- intersect(c("lon", "longitude", "x"), dims)[1]
  lat_name <- intersect(c("lat", "latitude", "y"), dims)[1]
  time_name <- intersect(c("time", "day", "date", "t"), dims)[1]
  cand <- setdiff(names(nc$var), c(lon_name, lat_name, time_name, "crs", "time_bnds"))
  hit <- grep("o3|ozone|mda8", cand, ignore.case = TRUE, value = TRUE)
  var <- if (length(hit)) hit[1] else cand[1]
  vdims <- vapply(nc$var[[var]]$dim, function(d) d$name, character(1))
  list(lon = lon_name, lat = lat_name, time = time_name, var = var, vdims = vdims,
       units = nc$var[[var]]$units)
}

read_day <- function(nc, lay, lon, lat, k) {
  start <- rep(1, length(lay$vdims)); count <- rep(-1, length(lay$vdims))
  ti <- match(lay$time, lay$vdims); start[ti] <- k; count[ti] <- 1
  v <- ncdf4::ncvar_get(nc, lay$var, start = start, count = count, collapse_degen = TRUE)
  d2 <- lay$vdims[-ti]
  m <- if (d2[1] == lay$lon) t(v) else v           # rows = lat, cols = lon
  if (lat[1] < lat[length(lat)]) m <- m[nrow(m):1, , drop = FALSE]   # north at top
  if (lon[1] > lon[length(lon)]) m <- m[, ncol(m):1, drop = FALSE]
  rx <- abs(diff(range(lon))) / (length(lon) - 1); ry <- abs(diff(range(lat))) / (length(lat) - 1)
  terra::rast(m, crs = "EPSG:4326",
              extent = terra::ext(min(lon) - rx / 2, max(lon) + rx / 2, min(lat) - ry / 2, max(lat) + ry / 2))
}

# ---------------------------------------------------------------
# 4) LOOP over months: download -> extract each day -> append
# ---------------------------------------------------------------
diag_list <- list()
for (i in seq_len(nrow(liu_index))) {
  fi <- liu_index[i]
  marker <- file.path(done_dir, paste0(fi$ym, ".done"))
  part_csv <- file.path(done_dir, paste0(fi$ym, ".csv"))
  if (cache_ok(marker, DISTRICT_PANEL_RDATA) || cache_ok(part_csv, DISTRICT_PANEL_RDATA)) next

  message("Liu ozone ", fi$ym, " (", i, "/", nrow(liu_index), ")")
  f <- if (identical(Sys.getenv("SKIP_OZONE_DOWNLOAD"), "1")) file.path(OZONE_LIU_DIR, fi$filename) else download_liu_month(fi)
  if (!file.exists(f)) stop("Missing Liu ozone file: ", f)

  nc <- ncdf4::nc_open(f)
  lay <- nc_layout(nc)
  lon <- ncdf4::ncvar_get(nc, lay$lon); lat <- ncdf4::ncvar_get(nc, lay$lat)
  n_t <- nc$dim[[lay$time]]$len
  if (!is.na(test_days)) n_t <- min(n_t, test_days)
  if (i == 1 || !exists("printed_layout")) {
    cat("Variable:", lay$var, "| dims:", paste(lay$vdims, collapse = ","), "| units:", lay$units, "\n")
    printed_layout <- TRUE
  }

  month_start <- as.Date(paste0(fi$ym, "01"), "%Y%m%d")
  d_y <- districts_sf %>% filter(year == fi$year)

  month_rows <- vector("list", n_t)
  for (k in seq_len(n_t)) {
    d <- month_start + (k - 1)
    t_day <- Sys.time()
    r <- read_day(nc, lay, lon, lat, k)
    vals <- exactextractr::exact_extract(r, d_y, liu_stat, progress = FALSE)
    message("  ", d, " extracted in ", round(as.numeric(difftime(Sys.time(), t_day, units = "secs")), 1), " s")
    vals[!is.finite(vals)] <- NA_real_
    month_rows[[k]] <- data.table(
      district_uid = d_y$district_uid, year = fi$year, date = d,
      join_id = d_y$join_id, district_id = d_y$district_id,
      district_name = d_y$district_name, state_fips = d_y$state_fips,
      mean_ozone = vals, ozone_units = "ppb"
    )
  }
  ncdf4::nc_close(nc)

  mdt <- rbindlist(month_rows)
  # Check the month before it is kept: every day of the month, one row per district and day, and a value for every
  # district in the lower 48. Then write it under a temporary name and rename it, so an interrupted write is never read.
  n_month <- as.integer(format(seq(month_start, by = "month", length.out = 2)[2] - 1, "%d"))
  if (is.na(test_days) && n_t != n_month) stop(fi$ym, ": ", n_t, " days in the file, ", n_month, " in the month")
  if (anyDuplicated(mdt, by = c("join_id", "date"))) stop(fi$ym, ": repeated district-days")
  n_gap <- mdt[!state_fips %in% c("02", "15", "60", "66", "69", "72", "78") & is.na(mean_ozone), .N]
  if (n_gap) stop(fi$ym, ": ", n_gap, " district-days without ozone in the lower 48")
  fwrite(mdt, paste0(part_csv, ".part")); file.rename(paste0(part_csv, ".part"), part_csv)
  fwrite(mdt[, .(n_rows = .N, pct_nonmissing = mean(!is.na(mean_ozone)),
                 mean_ozone = mean(mean_ozone, na.rm = TRUE)), by = date],
         out_diag_csv, append = file.exists(out_diag_csv))

  if (identical(Sys.getenv("DELETE_LIU_NC_AFTER_USE"), "1")) file.remove(f)
  rm(mdt, month_rows); gc()
}

# ---------------------------------------------------------------
# 5) ANNUAL summary (sensitivity cutoff: MDA8 >= 70 ppb)
# ---------------------------------------------------------------
# Add the new months to the daily file. Rows of a month already in the file are replaced, so a run that stopped half way
# cannot leave a month in twice. The markers are written last.
key_class <- list(character = c("join_id", "district_id", "state_fips"))
new_parts <- list.files(done_dir, "^[0-9]{6}[.]csv$", full.names = TRUE)
daily <- if (file.exists(out_daily_csv)) fread(out_daily_csv, colClasses = key_class) else NULL
if (length(new_parts)) {
  add <- rbindlist(lapply(new_parts, fread, colClasses = key_class))
  if (!is.null(daily)) daily <- daily[!format(date, "%Y%m") %in% unique(format(add$date, "%Y%m"))]
  daily <- rbind(daily, add); rm(add)
  fwrite(daily, paste0(out_daily_csv, ".part")); file.rename(paste0(out_daily_csv, ".part"), out_daily_csv)
  file.create(sub("[.]csv$", ".done", new_parts)); file.remove(new_parts)
}
stopifnot(!anyDuplicated(daily, by = c("join_id", "date")))
district_year_ozone_liu <- daily[
  ,
  .(
    mean_ozone = mean(mean_ozone, na.rm = TRUE),
    max_daily_mean_ozone = max(mean_ozone, na.rm = TRUE),
    n_obs_ozone = sum(!is.na(mean_ozone)),
    n_days_ozone_ge70ppb = sum(mean_ozone >= OZONE_LIU_THRESHOLD_PPB, na.rm = TRUE)
  ),
  by = .(district_uid, year, join_id, district_id, district_name, state_fips)
]
district_year_ozone_liu[!is.finite(mean_ozone), mean_ozone := NA_real_]
district_year_ozone_liu[!is.finite(max_daily_mean_ozone), max_daily_mean_ozone := NA_real_]

fwrite(district_year_ozone_liu, out_annual_csv)
save(district_year_ozone_liu, file = out_annual_rdata)
print(district_year_ozone_liu[, .(n = .N, mean_o3 = mean(mean_ozone, na.rm = TRUE),
                                  mean_days_ge70 = mean(n_days_ozone_ge70ppb)), by = year][order(year)])
