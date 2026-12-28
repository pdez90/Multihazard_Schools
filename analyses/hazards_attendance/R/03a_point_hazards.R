# ============================================================
# 03a_point_hazards.R -- daily hazard values at every school location, 2010-2023, one matrix
# (points x days) per product, in data/derived/points/<product>.rds.
#   smoke   Childs et al. smoke PM2.5, 10 km cell that contains the point (no record = 0)
#   ozone   Liu et al. MDA8, 0.01 degree cell that contains the point (ppb)
#   ushigh  USHighPM2.5 daily PM2.5, 1 km (2010-2020);  ghap  GlobalHighPM2.5, 1 km (2010-2022)
#   tmax    PRISM 800 m;  tmin, ppt  PRISM 4 km (controls)
#   geo     storm days of the district polygon that contains the point (main pipeline rule: any part
#           of the district had winds of 18 m/s or more from the storm, and a storm track point lay
#           within 300 km that day) and burn zones within 1 km (Wilner et al.)
# Waterfront points on cells without data take the nearest cell with data (fills.csv).
# Usage: Rscript 03a_point_hazards.R <product|all>. Finished products are skipped.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(terra); library(sf); library(ncdf4); library(fst) })
sf_use_s2(FALSE)
PT <- file.path(DERIVED_DIR, "points"); dir.create(PT, showWarnings = FALSE)
a <- commandArgs(TRUE); prod <- if (length(a)) a[1] else "all"
if (prod == "all") {
  for (k in c("smoke", "ozone", "ushigh", "ghap", "tmax", "tmin", "ppt", "geo")) stopifnot(system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(HA_DIR, "R", "03a_point_hazards.R")), k)) == 0)
  fwrite(rbindlist(lapply(list.files(PT, "^fills_", full.names = TRUE), fread)), file.path(PT, "points_complete.csv")); quit(save = "no")
}
out <- file.path(PT, paste0(prod, ".rds")); if (file.exists(out) && file.mtime(out) > file.mtime(file.path(DERIVED_DIR, "points.csv"))) { cat(prod, "already done\n"); quit(save = "no") }
pts <- fread(file.path(DERIVED_DIR, "points.csv")); P <- as.matrix(pts[, .(lon4, lat4)])
dates <- seq(as.Date(DATE_MIN), as.Date(DATE_MAX), by = 1)
fills <- function(n, km) fwrite(data.table(product = prod, points = nrow(pts), filled = n, max_km = km), file.path(PT, paste0("fills_", prod, ".csv")))
# index of the cell holding each point, or of the nearest cell with data. lon, lat: cell centres; ok: [lon, lat]
index <- function(lon, lat, ok) {
  ix <- vapply(P[, 1], function(v) which.min(abs(lon - v)), 1L); iy <- vapply(P[, 2], function(v) which.min(abs(lat - v)), 1L)
  miss <- which(!ok[cbind(ix, iy)]); km <- 0
  if (length(miss)) {
    v <- which(ok, arr.ind = TRUE); cl <- cos(41 * pi / 180)
    for (i in miss) { d <- ((lon[v[, 1]] - P[i, 1]) * cl)^2 + (lat[v[, 2]] - P[i, 2])^2; j <- which.min(d); km <- max(km, 111.2 * sqrt(d[j])); ix[i] <- v[j, 1]; iy[i] <- v[j, 2] }
  }
  fills(length(miss), km); cbind(ix, iy)
}
save_m <- function(m, d) { dimnames(m) <- list(NULL, format(as.Date(d))); saveRDS(m, paste0(out, ".part"), compress = FALSE); file.rename(paste0(out, ".part"), out); cat(prod, dim(m), "missing", sum(is.na(m)), "mean", mean(m, na.rm = TRUE), "\n") }

if (prod == "smoke") {
  grid <- st_read(SMOKE_GRID_SHP, quiet = TRUE); s <- st_transform(st_as_sf(pts, coords = c("lon4", "lat4"), crs = 4326), st_crs(grid))
  id <- st_join(s, grid[, "ID"], left = TRUE); id <- id[!duplicated(id$pid), ]$ID
  miss <- which(is.na(id)); if (length(miss)) id[miss] <- grid$ID[st_nearest_feature(s[miss, ], grid)]; fills(length(miss), NA)
  z <- as.data.table(readRDS(SMOKE_PRED_RDS))[grid_id_10km %in% id]; z[, date := as.Date(date)]; z <- z[date %in% dates]
  u <- unique(id); m <- matrix(0, length(u), length(dates)); m[cbind(match(z$grid_id_10km, u), match(z$date, dates))] <- z$smokePM_pred
  save_m(m[match(id, u), ], dates)
}
if (prod == "ozone") {
  fs <- file.path(OZONE_LIU_DIR, sprintf("CONUS_O3_MDA8_p01_daily_%s.nc", format(seq(as.Date("2010-01-01"), as.Date("2023-12-01"), by = "month"), "%Y%m"))); stopifnot(all(file.exists(fs)))
  idx <- NULL
  l <- lapply(fs, function(f) {
    nc <- nc_open(f); on.exit(nc_close(nc)); dims <- names(nc$dim)
    n <- c(dims[grepl("^lon", dims)][1], dims[grepl("^lat", dims)][1], dims[grepl("time", dims)][1])
    var <- setdiff(names(nc$var), c(n, "crs", "time_bnds"))[1]; lon <- ncvar_get(nc, n[1]); lat <- ncvar_get(nc, n[2])
    vd <- vapply(nc$var[[var]]$dim, function(d) d$name, ""); li <- range(which(lon >= BOX[1] & lon <= BOX[2])); la <- range(which(lat >= BOX[3] & lat <= BOX[4]))
    v <- ncvar_get(nc, var, start = c(li[1], la[1], 1)[match(vd, n)], count = c(diff(li) + 1, diff(la) + 1, -1)[match(vd, n)], collapse_degen = FALSE)
    v <- aperm(v, match(n, vd)); if (is.null(idx)) idx <<- index(lon[li[1]:li[2]], lat[la[1]:la[2]], !is.na(v[, , 1]))
    vapply(seq_len(dim(v)[3]), function(k) v[, , k][idx], numeric(nrow(pts)))
  })
  m <- do.call(cbind, l); stopifnot(ncol(m) == length(dates)); save_m(m, dates)
}
if (prod == "ushigh") {
  one <- function(y) {
    tmp <- file.path(tempdir(), paste0("u", y)); unzip(file.path(USHIGH_DIR, sprintf("USHAP_PM2.5_D1K_%d_V1.zip", y)), exdir = tmp); on.exit(unlink(tmp, recursive = TRUE))
    fs <- sort(list.files(tmp, "\\.nc$", recursive = TRUE, full.names = TRUE)); idx <- NULL
    d <- as.Date(sub(".*_D1K_(\\d{8})_V1\\.nc$", "\\1", basename(fs)), "%Y%m%d")
    m <- vapply(fs, function(f) {
      nc <- nc_open(f); on.exit(nc_close(nc)); lon <- ncvar_get(nc, "lon"); lat <- ncvar_get(nc, "lat")
      li <- range(which(lon >= BOX[1] & lon <= BOX[2])); la <- range(which(lat >= BOX[3] & lat <= BOX[4])); vd <- vapply(nc$var[["PM2.5"]]$dim, function(q) q$name, "")
      v <- ncvar_get(nc, "PM2.5", start = c(li[1], la[1])[match(vd, c("lon", "lat"))], count = c(diff(li) + 1, diff(la) + 1)[match(vd, c("lon", "lat"))]); if (vd[1] == "lat") v <- t(v)
      if (is.null(idx)) idx <<- index(lon[li[1]:li[2]], lat[la[1]:la[2]], !is.na(v)); v[idx]
    }, numeric(nrow(pts))); cat("ushigh", y, length(d), "days\n"); list(m = m, d = d)
  }
  l <- lapply(2010:2020, one); save_m(do.call(cbind, lapply(l, `[[`, "m")), do.call(c, lapply(l, `[[`, "d")))
}
stack_extract <- function(fs, d) {   # list of raster files, all layers in date order
  idx <- NULL
  m <- do.call(cbind, lapply(fs, function(f) {
    r <- crop(rast(f), ext(BOX)); if (is.null(idx)) { ok <- t(matrix(!is.na(values(r[[1]])[, 1]), nrow(r), ncol(r), byrow = TRUE)); i <- index(xFromCol(r, 1:ncol(r)), yFromRow(r, 1:nrow(r)), ok); idx <<- cellFromRowCol(r, i[, 2], i[, 1]) }
    v <- values(r, mat = TRUE); v[idx, , drop = FALSE] }))
  stopifnot(ncol(m) == length(d)); save_m(m, d)
}
if (prod == "ghap") {
  fs <- sort(list.files(file.path(GHAP_DIR, 2010:2022), "\\.tif$", full.names = TRUE)); d <- as.Date(sub(".*_(\\d{8})\\.tif$", "\\1", basename(fs)), "%Y%m%d"); o <- order(d); stack_extract(fs[o], d[o])
}
if (prod %in% c("tmax", "tmin", "ppt")) {
  dd <- file.path(RAW_DIR, "prism_box", paste0(prod, if (prod == "tmax") "_800m" else "_4km")); fs <- file.path(dd, sprintf("%s_%s.tif", prod, format(seq(as.Date("2010-01-01"), as.Date("2023-12-01"), by = "month"), "%Y-%m")))
  if (!all(file.exists(fs))) stop(prod, ": months missing: ", sum(!file.exists(fs))); stack_extract(fs, dates)
}
if (prod == "geo") {
  s <- st_as_sf(pts, coords = c("lon4", "lat4"), crs = 4326)
  e <- new.env(); load(file.path(MAIN_DERIVED, "district_saipe_panel_final.RData"), envir = e); D <- e$district_saipe_panel_final; D$join_id <- sprintf("%07d", as.integer(gsub("[^0-9]", "", D$join_id)))
  D <- D[D$year == 2019 & substr(D$join_id, 1, 2) %in% c("36", "44"), "join_id"]; D <- st_transform(st_make_valid(D), 4326)
  h <- st_intersects(s, D); jid <- vapply(h, function(k) if (length(k)) D$join_id[k[1]] else NA_character_, "")
  miss <- which(is.na(jid)); if (length(miss)) jid[miss] <- D$join_id[st_nearest_feature(s[miss, ], D)]
  fwrite(data.table(pid = pts$pid, join_id = jid), file.path(DERIVED_DIR, "point_district.csv"))
  w <- read_fst(DISTRICT_DAY_FST, columns = "join_id")$join_id; keep <- which(w %in% unique(jid)); rm(w)
  cols <- c("join_id", "date", "heat_eh_paper", "smoke_gt0", "ozone_ge140_ugm3", "tc_storm_or_hurricane", "tc_hurricane", "wildfire_burn_any")
  runs <- split(keep, cumsum(c(1, diff(keep) != 1)))
  nd <- rbindlist(lapply(runs, function(r) read_fst(DISTRICT_DAY_FST, columns = cols, from = r[1], to = r[length(r)], as.data.table = TRUE)))
  write_fst(nd, file.path(DERIVED_DIR, "national_district_day_subset.fst")); cat("national subset rows", nrow(nd), "districts", uniqueN(nd$join_id), "\n")
  g <- st_read(WFBZ_GEOJSON, quiet = TRUE); names(g) <- tolower(names(g)); g$ign <- as.Date(g$wildfire_ignition_date); g$con <- as.Date(g$wildfire_containment_date)
  g$ign[is.na(g$ign)] <- g$con[is.na(g$ign)]; g$con[is.na(g$con)] <- g$ign[is.na(g$con)]; g <- g[!is.na(g$ign) & g$con >= g$ign & g$con >= min(dates) & g$ign <= max(dates), ]
  hit <- st_intersects(st_buffer(st_transform(s, 5070), BURN_M), st_make_valid(st_transform(g, 5070))); cat("points with a burn zone within 1 km:", sum(lengths(hit) > 0), "\n")
  bz <- rbindlist(lapply(which(lengths(hit) > 0), function(i) data.table(pid = pts$pid[i], ignition = g$ign[hit[[i]]], containment = g$con[hit[[i]]], fire = g$wildfire_complex_names[hit[[i]]])))
  fwrite(bz, file.path(OUT_DIR, "burn_zones_within_1km.csv")); print(bz)
  u <- unique(jid); z <- nd[tc_storm_or_hurricane == 1]; m <- matrix(0, length(u), length(dates)); m[cbind(match(z$join_id, u), match(as.Date(z$date), dates))] <- 1; save_m(m[match(jid, u), ], dates)
}
