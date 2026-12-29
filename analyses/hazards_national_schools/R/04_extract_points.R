# ============================================================
# 04_extract_points.R -- daily hazard flags at every school location, one file per calendar year.
# Usage: Rscript 04_extract_points.R <smoke|ozone|burn|pm>   Finished years are skipped.
#   smoke  Childs et al. smoke PM2.5 in the 10 km cell holding the point; day = value above 0. Days with no
#          record are smoke-free (the product lists smoke days only). Points more than 10 km outside the
#          grid (Alaska, Hawaii, Puerto Rico) are missing, not zero.
#   ozone  Liu et al. MDA8 (ppb) in the 0.01 degree cell holding the point; day = 70 ppb or more.
#   pm     GlobalHighPM2.5 (GHAP) daily total PM2.5, 0.01 degree cell, calendar 2017-2022.
#          Ozone and PM2.5: waterfront points on a cell without data take the nearest cell with data within 5 km.
#   burn   Wilner et al. wildfire burn zone within 1 km of the point, ignition to containment date.
#          Fires cover the 50 states; Puerto Rico and the territories are missing.
# Grids are read with their own coordinate vectors, and latitude order is checked, so no raster is flipped by assumption.
# Files: derived/daily/<product>_<year>.rds, list(cell = index of each pid, m = cells x days raw matrix, 0/1/2 = missing)
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(sf); library(fst); library(ncdf4); library(terra); library(parallel) }); sf_use_s2(FALSE)
prod <- commandArgs(TRUE)[1]; stopifnot(prod %in% c("smoke", "ozone", "burn", "pm"))
DD <- file.path(DERIVED_DIR, "daily"); dir.create(DD, showWarnings = FALSE)
P <- read_fst(file.path(DERIVED_DIR, "points.fst"), as.data.table = TRUE); n <- nrow(P)
days_of <- function(y) seq(as.Date(sprintf("%d-01-01", y)), as.Date(sprintf("%d-12-31", y)), by = 1)
fout <- function(y) file.path(DD, sprintf("%s_%d.rds", prod, y))
save1 <- function(x, y) { saveRDS(x, paste0(fout(y), ".part"), compress = FALSE); file.rename(paste0(fout(y), ".part"), fout(y)); cat(format(Sys.time(), "%H:%M:%S"), prod, y, "\n") }
SRC <- file.path(DERIVED_DIR, "points.fst")
todo <- function(ys) ys[!cache_ok(vapply(ys, fout, ""), SRC)]
# nearest grid cell with data; NA where the point is over 5 km from any
cell_index <- function(lon, lat, ok) {
  stopifnot(length(lon) == nrow(ok), length(lat) == ncol(ok))
  near <- function(v, g) { s <- (g[length(g)] - g[1]) / (length(g) - 1); i <- round((v - g[1]) / s) + 1; i[i < 1 | i > length(g)] <- NA; as.integer(i) }
  ix <- near(P$lon, lon); iy <- near(P$lat, lat); out <- is.na(ix) | is.na(iy); good <- !out; good[good] <- ok[cbind(ix[good], iy[good])]
  fill <- 0L
  for (i in which(!out & !good)) {
    xs <- max(1, ix[i] - 8):min(length(lon), ix[i] + 8); ys <- max(1, iy[i] - 8):min(length(lat), iy[i] + 8)
    w <- which(ok[xs, ys, drop = FALSE], arr.ind = TRUE); if (!nrow(w)) next
    km <- 111.2 * sqrt(((lon[xs[w[, 1]]] - P$lon[i]) * cos(P$lat[i] * pi / 180))^2 + (lat[ys[w[, 2]]] - P$lat[i])^2); j <- which.min(km)
    if (km[j] <= 5) { ix[i] <- xs[w[j, 1]]; iy[i] <- ys[w[j, 2]]; good[i] <- TRUE; fill <- fill + 1L }
  }
  ix[!good] <- NA; iy[!good] <- NA
  cat(prod, "points", n, "| on a data cell", sum(good) - fill, "| nearest cell used", fill, "| no value", sum(!good), "\n")
  fwrite(data.table(product = prod, points = n, nearest_cell = fill, no_value = sum(!good)), file.path(DD, paste0("fills_", prod, ".csv")))
  k <- ix + (iy - 1L) * length(lon); u <- sort(unique(k[good])); list(ux = (u - 1L) %% length(lon) + 1L, uy = (u - 1L) %/% length(lon) + 1L, cell = match(k, u))
}

if (prod == "smoke") {
  g <- st_read(SMOKE_GRID_SHP, quiet = TRUE); s <- st_transform(st_as_sf(P, coords = c("lon", "lat"), crs = 4326), st_crs(g))
  h <- suppressMessages(st_intersects(s, g)); id <- g$ID[vapply(h, function(k) if (length(k)) k[1] else NA_integer_, 1L)]
  miss <- which(is.na(id)); nn <- suppressMessages(st_nearest_feature(s[miss, ], g))
  km <- as.numeric(st_distance(st_transform(s[miss, ], 5070), st_transform(g[nn, ], 5070), by_element = TRUE)) / 1000; id[miss] <- ifelse(km <= 10, g$ID[nn], NA)
  fwrite(data.table(product = prod, points = n, nearest_cell = sum(km <= 10), no_value = sum(is.na(id))), file.path(DD, "fills_smoke.csv")); cat("smoke: outside a cell", length(miss), "| nearest used", sum(km <= 10), "| missing", sum(is.na(id)), "\n")
  z <- as.data.table(readRDS(SMOKE_PRED_RDS)); z[, date := as.Date(date)]; print(range(z$date)); u <- sort(unique(id)); z <- z[grid_id_10km %in% u & smokePM_pred > 0]
  for (y in todo(2010:2023)) { dd <- days_of(y); q <- z[date >= dd[1] & date <= dd[length(dd)]]; m <- matrix(as.raw(0), length(u), length(dd)); m[cbind(match(q$grid_id_10km, u), match(q$date, dd))] <- as.raw(1); save1(list(cell = match(id, u), m = m), y) }
}
if (prod == "ozone") {
  f1 <- function(y, m) file.path(OZONE_LIU_DIR, sprintf("CONUS_O3_MDA8_p01_daily_%d%02d.nc", y, m))
  nc <- nc_open(f1(2010, 1)); lon <- ncvar_get(nc, "lon"); lat <- ncvar_get(nc, "lat"); v <- ncvar_get(nc, "O3", start = c(1, 1, 1), count = c(-1, -1, 1)); nc_close(nc)
  I <- cell_index(lon, lat, !is.na(v)); ij <- cbind(I$ux, I$uy)
  month1 <- function(y, m) {
    nc <- nc_open(f1(y, m)); on.exit(nc_close(nc)); stopifnot(all.equal(ncvar_get(nc, "lon"), lon), all.equal(ncvar_get(nc, "lat"), lat), identical(vapply(nc$var$O3$dim, function(d) d$name, ""), c("lon", "lat", "time")))
    nt <- nc$dim$time$len; stopifnot(nt == sum(format(days_of(y), "%m") == sprintf("%02d", m)))
    # the files are chunked in blocks of 10 days, so read whole blocks
    do.call(cbind, lapply(split(seq_len(nt), (seq_len(nt) - 1) %/% 10), function(ks) { b <- ncvar_get(nc, "O3", start = c(1, 1, ks[1]), count = c(-1, -1, length(ks)), collapse_degen = FALSE)
      vapply(seq_along(ks), function(k) { v <- b[cbind(ij, k)]; r <- as.raw(v >= OZONE_PPB & !is.na(v)); r[is.na(v)] <- as.raw(2); r }, raw(nrow(ij))) }))
  }
  yy <- todo(2010:2023); g <- CJ(y = yy, m = 1:12)
  r <- mclapply(yy, function(y) { save1(list(cell = I$cell, m = do.call(cbind, lapply(1:12, function(m) month1(y, m)))), y); TRUE }, mc.cores = WORKERS, mc.preschedule = FALSE)
  stopifnot(all(vapply(r, isTRUE, TRUE)))
}
if (prod == "pm") {
  fs <- function(y) { f <- sort(list.files(file.path(GHAP_DIR, y), "\\.tif$", full.names = TRUE)); stopifnot(identical(sub(".*_(\\d{8})\\.tif$", "\\1", basename(f)), format(days_of(y), "%Y%m%d"))); f }
  r0 <- rast(fs(2017)[1]); lon <- xFromCol(r0, 1:ncol(r0)); lat <- yFromRow(r0, 1:nrow(r0)); v <- matrix(!is.na(values(r0)[, 1]), ncol(r0), nrow(r0))   # [lon, lat]: values run along rows
  I <- cell_index(lon, lat, v); cl <- cellFromRowCol(r0, I$uy, I$ux)
  r <- mclapply(todo(2017:2022), function(y) {
    m <- vapply(fs(y), function(f) { q <- rast(f); stopifnot(ncell(q) == ncell(r0)); as.integer(round(10 * q[cl][, 1])) }, integer(length(cl)), USE.NAMES = FALSE); save1(list(cell = I$cell, m = m), y); TRUE }, mc.cores = WORKERS, mc.preschedule = FALSE)
  stopifnot(all(vapply(r, isTRUE, TRUE)))
}
if (prod == "burn") {
  g <- st_read(WFBZ_GEOJSON, quiet = TRUE); names(g) <- tolower(names(g)); g$ign <- as.Date(g$wildfire_ignition_date); g$con <- as.Date(g$wildfire_containment_date)
  g$ign[is.na(g$ign)] <- g$con[is.na(g$ign)]; g$con[is.na(g$con)] <- g$ign[is.na(g$con)]
  g <- g[!is.na(g$ign) & g$con >= g$ign & g$con >= as.Date("2010-01-01") & g$ign <= as.Date("2023-12-31"), ]; cat("fires used:", nrow(g), "\n")
  aea <- function(epsg, sel) { s <- st_transform(st_as_sf(P[sel], coords = c("lon", "lat"), crs = 4326), epsg); h <- st_intersects(st_buffer(s, BURN_M), st_make_valid(st_transform(g, epsg))); data.table(pid = rep(P$pid[sel], lengths(h)), k = unlist(h)) }
  ak <- P$lat > 50; hi <- P$lon < -150 & P$lat < 30; h <- rbind(aea(5070, !ak & !hi), aea(3338, ak), aea(26904, hi))       # equal-area or local metres
  none <- P$lat < 20 & P$lon > -80; cat("points with a burn zone within 1 km:", uniqueN(h$pid), "| territories set to missing:", sum(none), "\n")
  u <- sort(unique(h$pid))
  for (y in todo(2010:2023)) { dd <- days_of(y); m <- matrix(as.raw(0), length(u) + 1L, length(dd))     # last row = never near a burn zone
    for (i in seq_len(nrow(h))) { a <- max(g$ign[h$k[i]], dd[1]); b <- min(g$con[h$k[i]], dd[length(dd)]); if (a <= b) m[match(h$pid[i], u), as.integer(a - dd[1] + 1):as.integer(b - dd[1] + 1)] <- as.raw(1) }
    cell <- match(P$pid, u); cell[is.na(cell)] <- length(u) + 1L; cell[none] <- NA; save1(list(cell = cell, m = m), y) }
  fwrite(data.table(product = prod, points = n, nearest_cell = 0L, no_value = sum(none)), file.path(DD, "fills_burn.csv"))
}
cat("done", prod, "\n")
