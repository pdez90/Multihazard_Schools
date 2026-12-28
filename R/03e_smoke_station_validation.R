# ============================================================
# 03e_smoke_station_validation.R
# Checks each smoke product against station smoke PM2.5 for January to November 2020.
#
# Qiu et al. (2024) published station-day smoke PM2.5 for 2020, built from EPA monitors
# the way Childs et al. (2022) build their training data: total PM2.5 on a smoke day minus
# the monitor's usual non-smoke level. Each station sits in a cell of the Childs 10 km grid.
# We compare every product that covers 2020 at those cells:
#   Childs et al. (2022), from the raw predictions (absent = 0)
#   Qiu et al. GEOS-Chem and CMAQ, from the same station file
#   Hu et al. (2025) GFED and QFED, extracted at the centre of each station's grid cell
# Childs et al. trained on these monitors, so its agreement is partly in-sample.
# Output: data/derived/smoke_alt/station_validation_2020.csv (and the station-day file)
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({
  library(sf)
  library(terra)
  library(data.table)
  library(fst)
})
ALT_RAW <- file.path(RAW_DIR, "smoke_alt")
ALT_OUT <- file.path(DERIVED_DIR, "smoke_alt")

st <- as.data.table(readRDS(file.path(ALT_RAW, "qiu_2024", "station_model_conc_combined_10km.rds")))
st <- st[, .(date = as.Date(date), grid_id_10km = as.integer(grid_id_10km), station = station_smokePM,
             qiu_gc = pmax(gc_smokePM, 0), qiu_cmaq = pmax(cmaq_smokePM, 0), smoke_condition)]
st <- st[!is.na(station)]

# Grid cell centres
grid <- st_read(SMOKE_GRID_SHP, quiet = TRUE)
grid <- grid[grid$ID %in% unique(st$grid_id_10km), "ID"]
xy <- suppressWarnings(st_coordinates(st_centroid(st_make_valid(grid))))
cells <- data.table(grid_id_10km = grid$ID, lon = xy[, 1], lat = xy[, 2])
st <- merge(st, cells, by = "grid_id_10km")

# Childs et al.
pred <- as.data.table(readRDS(SMOKE_PRED_RDS))
pred <- pred[grid_id_10km %in% cells$grid_id_10km & date >= as.Date("2020-01-01") & date <= as.Date("2020-12-31"),
             .(grid_id_10km, date = as.Date(date), childs = smokePM_pred)]
st <- merge(st, pred, by = c("grid_id_10km", "date"), all.x = TRUE)
st[is.na(childs), childs := 0]
rm(pred); gc()

# Hu et al., both versions
for (v in c("gfed", "qfed")) {
  tgz <- file.path(ALT_RAW, paste0("hu_2025_", v), sprintf("2020%sfirepm25.nc.tar.gz", v))
  if (!file.exists(tgz)) { st[, (paste0("hu_", v)) := NA_real_]; next }
  tmp <- file.path(ALT_OUT, paste0("_tmp_station_", v)); dir.create(tmp, showWarnings = FALSE)
  utils::untar(tgz, exdir = tmp)
  nc <- list.files(tmp, "\\.nc$", full.names = TRUE, recursive = TRUE)
  r <- crop(rast(nc, subds = "PM25"), ext(-126, -66, 24, 50))
  stopifnot(nlyr(r) == 366)
  m <- as.matrix(terra::extract(r, cbind(cells$lon, cells$lat)))
  m[!is.na(m) & m < 0] <- 0
  dates <- seq(as.Date("2020-01-01"), as.Date("2020-12-31"), by = "day")
  h <- data.table(grid_id_10km = rep(cells$grid_id_10km, times = 366), date = rep(dates, each = nrow(cells)), v = as.numeric(m))
  setnames(h, "v", paste0("hu_", v))
  st <- merge(st, h, by = c("grid_id_10km", "date"), all.x = TRUE)
  unlink(tmp, recursive = TRUE)
}
write_fst(st, file.path(ALT_OUT, "station_days_2020.fst"))

prods <- c("childs", "hu_gfed", "hu_qfed", "qiu_gc", "qiu_cmaq")
st[, region := fifelse(lon < -100, "West", "East")]
val <- rbindlist(lapply(c("All US", "West", "East"), function(rg) {
  d <- if (rg == "All US") st else st[region == rg]
  rbindlist(lapply(prods, function(p) {
    x <- d[!is.na(get(p))]
    est <- x[[p]]; obs <- x$station
    sm <- obs > 0
    data.table(scope = rg, product = p, n_station_days = nrow(x), n_station_smoke_days = sum(sm),
               r_all = cor(est, obs), r_smoke_days = cor(est[sm], obs[sm]),
               rmse_smoke_days = sqrt(mean((est[sm] - obs[sm])^2)), bias_smoke_days = mean(est[sm] - obs[sm]),
               station_mean_smoke_days = mean(obs[sm]), product_mean_smoke_days = mean(est[sm]),
               n_station_gt5 = sum(obs > 5), hit_rate_gt5 = mean(est[obs > 5] > 5),
               precision_gt5 = mean(obs[est > 5] > 5), product_gt5_on_no_smoke_days = mean(est[!sm] > 5))
  }))
}))
fwrite(val, file.path(ALT_OUT, "station_validation_2020.csv"))
print(val)
