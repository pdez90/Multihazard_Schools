# ============================================================
# 13g_colorado_campus_smoke_ozone_burn.R   (NEW CODE, not in the Rmd)
#
# Daily smoke, ozone and wildfire burn exposure at each located Colorado campus,
# 2010-2023, using the same products and cutoffs as the district panel:
#   smoke   Childs et al. daily smoke PM2.5 on the 10 km grid. A campus takes the grid cell
#           that contains it, and a smoke day is any day with smoke PM2.5 above zero.
#           (Step 03 assigns districts the cell that contains their centroid.)
#   ozone   Liu et al. daily MDA8 ozone on the 0.01 degree grid. A campus takes the cell that
#           contains it, and an ozone day is MDA8 at or above 70 ppb.
#   burn    Wilner et al. wildfire burn zones. A campus has a burn day when a burn zone lies
#           within 1 km of it between the fire's ignition and containment dates. Step 08
#           instead intersects burn zones with each district's most recent boundary, with no buffer.
# Tropical storms never reach Colorado, so they count as zero.
#
# Output (local only): data/derived/co_campus_daily_smoke_ozone_burn.fst
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(sf)
  library(ncdf4)
  library(fst)
})
source(here::here("R", "00_config.R"))
sf_use_s2(FALSE)

hv_dir <- file.path(RESULTS_FINAL_DIR, "colorado_infrastructure_case_study_FINAL", "hvac_systems")
pts <- unique(fread(file.path(hv_dir, "campus_locations.csv"), colClasses = list(character = "ncessch"))[
  , .(ncessch, latitude, longitude)])
pts_sf <- st_as_sf(pts, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
dates <- seq(as.Date("2010-01-01"), as.Date("2023-12-31"), by = "day")
base <- CJ(ncessch = pts$ncessch, date = dates)

# ---------------- Smoke ----------------
grid <- st_read(SMOKE_GRID_SHP, quiet = TRUE)
cell <- st_join(st_transform(pts_sf, st_crs(grid)), grid[, "ID"], join = st_intersects, left = TRUE)
miss <- which(is.na(cell$ID))
if (length(miss)) cell$ID[miss] <- grid$ID[st_nearest_feature(cell[miss, ], grid)]
lookup <- data.table(ncessch = cell$ncessch, grid_id_10km = cell$ID)
pred <- as.data.table(readRDS(SMOKE_PRED_RDS))[grid_id_10km %in% lookup$grid_id_10km]
pred[, date := as.Date(date)]
smoke <- merge(lookup, pred[date %in% dates, .(grid_id_10km, date, smokePM_pred)], by = "grid_id_10km", allow.cartesian = TRUE)
base <- merge(base, smoke[, .(ncessch, date, smoke_pm = smokePM_pred)], by = c("ncessch", "date"), all.x = TRUE)
base[is.na(smoke_pm), smoke_pm := 0]
rm(pred, smoke); gc()

# ---------------- Ozone ----------------
oz_files <- file.path(OZONE_LIU_DIR, sprintf("CONUS_O3_MDA8_p01_daily_%s.nc", format(seq(as.Date("2010-01-01"), as.Date("2023-12-01"), by = "month"), "%Y%m")))
stopifnot(all(file.exists(oz_files)))
ozone <- rbindlist(lapply(oz_files, function(f) {
  nc <- nc_open(f); on.exit(nc_close(nc))
  dims <- names(nc$dim)
  lon_n <- dims[grepl("^lon", dims)][1]; lat_n <- dims[grepl("^lat", dims)][1]; t_n <- dims[grepl("time", dims)][1]
  var <- setdiff(names(nc$var), c(lon_n, lat_n, t_n, "crs", "time_bnds"))[1]
  lon <- ncvar_get(nc, lon_n); lat <- ncvar_get(nc, lat_n)
  vd <- vapply(nc$var[[var]]$dim, function(d) d$name, character(1))
  # Read only the box around the campuses
  li <- range(sapply(pts$longitude, function(x) which.min(abs(lon - x)))) + c(-1, 1)
  la <- range(sapply(pts$latitude, function(x) which.min(abs(lat - x)))) + c(-1, 1)
  start <- c(li[1], la[1], 1)[match(vd, c(lon_n, lat_n, t_n))]
  count <- c(diff(li) + 1, diff(la) + 1, -1)[match(vd, c(lon_n, lat_n, t_n))]
  v <- ncvar_get(nc, var, start = start, count = count, collapse_degen = FALSE)
  v <- aperm(v, match(c(lon_n, lat_n, t_n), vd))   # lon x lat x day
  ix <- sapply(pts$longitude, function(x) which.min(abs(lon[li[1]:li[2]] - x)))
  iy <- sapply(pts$latitude, function(x) which.min(abs(lat[la[1]:la[2]] - x)))
  n_t <- dim(v)[3]
  d0 <- as.Date(paste0(sub(".*_(\\d{6})\\.nc$", "\\1", basename(f)), "01"), "%Y%m%d")
  rbindlist(lapply(seq_len(n_t), function(k) data.table(ncessch = pts$ncessch, date = d0 + k - 1, ozone_ppb = v[cbind(ix, iy, k)])))
}))
base <- merge(base, ozone, by = c("ncessch", "date"), all.x = TRUE)
rm(ozone); gc()

# ---------------- Burn ----------------
wfbz <- st_read(WFBZ_GEOJSON, quiet = TRUE)
names(wfbz) <- tolower(names(wfbz))
wfbz$ign <- as.Date(wfbz$wildfire_ignition_date); wfbz$con <- as.Date(wfbz$wildfire_containment_date)
wfbz$ign[is.na(wfbz$ign)] <- wfbz$con[is.na(wfbz$ign)]
wfbz$con[is.na(wfbz$con)] <- wfbz$ign[is.na(wfbz$con)]
wfbz <- wfbz[!is.na(wfbz$ign) & wfbz$con >= wfbz$ign & wfbz$con >= min(dates) & wfbz$ign <= max(dates), ]
wfbz <- st_make_valid(st_transform(wfbz, 5070))
buf <- st_buffer(st_transform(pts_sf, 5070), 1000)
hits <- st_intersects(buf, wfbz)
burn <- rbindlist(lapply(seq_along(hits), function(i) {
  if (!length(hits[[i]])) return(NULL)
  rbindlist(lapply(hits[[i]], function(j) data.table(ncessch = pts$ncessch[i], date = seq(wfbz$ign[j], wfbz$con[j], by = "day"))))
}))
if (nrow(burn)) burn <- unique(burn)[, burn := 1L] else burn <- data.table(ncessch = character(), date = as.Date(character()), burn = integer())
base <- merge(base, burn, by = c("ncessch", "date"), all.x = TRUE)
base[is.na(burn), burn := 0L]

base[, `:=`(smoke_day = as.integer(smoke_pm > 0), ozone_day = as.integer(ozone_ppb >= OZONE_LIU_THRESHOLD_PPB))]
write_fst(base, file.path(DERIVED_DIR, "co_campus_daily_smoke_ozone_burn.fst"), compress = 80)
print(base[, .(smoke_days = sum(smoke_day) / uniqueN(ncessch), ozone_days = sum(ozone_day, na.rm = TRUE) / uniqueN(ncessch),
               burn_days = sum(burn) / uniqueN(ncessch), ozone_missing = mean(is.na(ozone_ppb))), by = .(year = year(date))][order(year)])
