# ============================================================
# 03d_smoke_alt_products.R
# Daily smoke PM2.5 for every district from the alternative smoke products, for the smoke
# data comparison (R/15d). Every product uses the same assignment as the main smoke
# measure: a district takes the value at its centroid, using that year's boundary.
#
#   childs      Childs et al. (2022), 10 km, 2010-2023 (the main product, rebuilt here from the
#               raw predictions so every product goes through the same code)
#   hu_gfed     Hu et al. (2025), ESSD, fire-sourced PM2.5, GFED4.1s emissions, 0.25 degree, 2010-2023
#   hu_qfed     Hu et al. (2025), ESSD, fire-sourced PM2.5, QFED2.5 emissions, 0.25 degree, 2010-2023
#   wilkins     Wilkins and Connolly (2024), CMAQ wildland fire PM2.5, 12 km, 2010-2018
#   qiu_gc      Qiu et al. (2024), GEOS-Chem smoke PM2.5 on the Childs 10 km grid, Jan-Nov 2020
#   qiu_cmaq    Qiu et al. (2024), CMAQ smoke PM2.5 on the Childs 10 km grid, 2020
#   hms         NOAA HMS smoke plumes over the centroid (any plume, and the densest plume)
#
#   Rscript R/03d_smoke_alt_products.R childs wilkins qiu hms hu_gfed hu_qfed
#
# Output: data/derived/smoke_alt/<product>/<year>.fst with join_id, date and pm (ug/m3), or
# for hms plume_any and plume_density (0 none, 1 light, 2 medium, 3 heavy, NA unknown).
# Then data/derived/smoke_alt/district_year_smoke_alt_metrics.fst with the same district-year
# metrics as R/03b for every product.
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
dir.create(ALT_OUT, recursive = TRUE, showWarnings = FALSE)
YEARS <- 2010:2023

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", gsub("\\.0+$", "", as.character(x))); x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x)); k <- !is.na(x); out[k] <- sprintf("%07d", as.integer(x[k])); out
}
days_of <- function(y) seq(as.Date(sprintf("%d-01-01", y)), as.Date(sprintf("%d-12-31", y)), by = "day")
out_file <- function(p, y) { d <- file.path(ALT_OUT, p); dir.create(d, showWarnings = FALSE); file.path(d, paste0(y, ".fst")) }

# ---------------- District centroids, built the same way as R/03 ----------------
cent_file <- file.path(ALT_OUT, "district_centroids.fst")
if (!cache_ok(cent_file, DISTRICT_PANEL_RDATA)) {
  load(DISTRICT_PANEL_RDATA)
  d <- st_transform(st_make_valid(district_saipe_panel_final), 4326)
  d$join_id <- std_join_id(d$join_id); d$year <- as.integer(d$year)
  d$district_uid <- paste0(d$year, "_", d$join_id)
  d <- d[!duplicated(d$district_uid) & d$year %in% YEARS & !(substr(d$join_id, 1, 2) %in% c("02", "15", "72")), ]
  ce <- st_centroid(d[, c("join_id", "year")])
  grid <- st_make_valid(st_read(SMOKE_GRID_SHP, quiet = TRUE))[, "ID"]
  ce <- st_join(ce, grid, join = st_intersects, left = TRUE)
  miss <- which(is.na(ce$ID))
  if (length(miss)) ce$ID[miss] <- grid$ID[st_nearest_feature(ce[miss, ], grid)]
  xy <- st_coordinates(ce)
  cent <- data.table(join_id = ce$join_id, year = ce$year, lon = xy[, 1], lat = xy[, 2], grid_id_10km = ce$ID)
  cent <- unique(cent, by = c("join_id", "year"))
  write_fst(cent, cent_file)
  rm(d, ce, grid); gc()
}
cent <- as.data.table(read_fst(cent_file))
cat("District-years with centroids:", nrow(cent), "\n")

# Dense daily table for one year from sparse grid values (absent = 0)
dense_from_grid <- function(vals, y) {
  cy <- cent[year == y, .(join_id, grid_id_10km)]
  x <- merge(cy, vals, by = "grid_id_10km", allow.cartesian = TRUE)[, .(join_id, date, pm)]
  full <- CJ(join_id = cy$join_id, date = days_of(y))
  x <- merge(full, x, by = c("join_id", "date"), all.x = TRUE)
  x[is.na(pm), pm := 0]
  x
}

# Dense daily table from a matrix of districts (rows) by days (columns)
dense_from_matrix <- function(ids, m, dates) {
  data.table(join_id = rep(ids, times = length(dates)), date = rep(dates, each = length(ids)),
             pm = as.numeric(m))
}

# ---------------- Childs et al. ----------------
do_childs <- function() {
  if (all(cache_ok(out_file("childs", YEARS), c(cent_file, SMOKE_PRED_RDS)))) return(invisible())
  pred <- as.data.table(readRDS(SMOKE_PRED_RDS))
  setnames(pred, "smokePM_pred", "pm")
  pred[, date := as.Date(date)]
  for (y in YEARS) {
    v <- pred[date >= as.Date(sprintf("%d-01-01", y)) & date <= as.Date(sprintf("%d-12-31", y))]
    write_fst(dense_from_grid(v, y), out_file("childs", y))
    message("childs ", y)
  }
  rm(pred); gc()
}

# ---------------- Qiu et al. (GEOS-Chem and CMAQ, 2020) ----------------
do_qiu <- function() {
  for (p in c("qiu_gc", "qiu_cmaq")) {
    f <- out_file(p, 2020)
    if (cache_ok(f, c(cent_file, DISTRICT_PANEL_RDATA))) next
    x <- as.data.table(readRDS(file.path(ALT_RAW, "qiu_2024", if (p == "qiu_gc") "GC_results_10km.rds" else "CMAQ_results_10km.rds")))
    x <- x[, .(grid_id_10km = as.integer(grid_id_10km), date = as.Date(date), pm = pmax(as.numeric(smoke_PM25), 0))]
    covered <- sort(unique(x$date))
    out <- dense_from_grid(x, 2020)
    out[!date %in% covered, pm := NA_real_]   # GEOS-Chem ends on 30 November 2020
    write_fst(out, f)
    message(p, " 2020, days covered: ", length(covered))
  }
}

# ---------------- Wilkins and Connolly (CMAQ, 2010-2018) ----------------
do_wilkins <- function() {
  for (y in 2010:2018) {
    f <- out_file("wilkins", y)
    if (cache_ok(f, c(cent_file, DISTRICT_PANEL_RDATA))) next
    tif <- file.path(ALT_RAW, "wilkins_connolly_2024", sprintf("%d_fireonly.tif", y))
    if (!file.exists(tif)) { message("wilkins ", y, ": file not found, download it by hand (see data/raw/README.md)"); next }
    r <- rast(tif)
    cy <- cent[year == y]
    pts <- project(vect(cy, geom = c("lon", "lat"), crs = "EPSG:4326"), crs(r))
    m <- as.matrix(terra::extract(r, pts, ID = FALSE))
    m[!is.na(m) & m < 0] <- 0    # small negative differences from the with/without-fire runs
    dates <- days_of(y)
    stopifnot(ncol(m) == length(dates))
    write_fst(dense_from_matrix(cy$join_id, m, dates), f)
    message("wilkins ", y, ", districts outside the grid: ", sum(is.na(m[, 1])))
  }
}

# ---------------- Hu et al. (ESSD, GFED and QFED) ----------------
do_hu <- function(version) {
  p <- paste0("hu_", version)
  tmp <- file.path(ALT_OUT, paste0("_tmp_", p)); dir.create(tmp, showWarnings = FALSE)
  for (y in YEARS) {
    f <- out_file(p, y)
    if (cache_ok(f, c(cent_file, DISTRICT_PANEL_RDATA))) next
    tgz <- file.path(ALT_RAW, paste0("hu_2025_", version), sprintf("%d%sfirepm25.nc.tar.gz", y, version))
    if (!file.exists(tgz)) { message(p, " ", y, ": not downloaded yet"); next }
    unlink(list.files(tmp, full.names = TRUE, recursive = TRUE))
    utils::untar(tgz, exdir = tmp)
    nc <- sort(list.files(tmp, "\\.nc$", full.names = TRUE, recursive = TRUE))
    r <- rast(nc, subds = HU_VAR)
    # The time axis is stored as text ("2011-01-01 12:00:00"), which terra does not read, so
    # check the layer count against the calendar instead. Latitude runs south to north and
    # GDAL flips it, which we checked against a direct ncdf4 read.
    dates <- days_of(y)
    stopifnot(nlyr(r) == length(dates))
    r <- crop(r, ext(-126, -66, 24, 50))
    cy <- cent[year == y]
    m <- as.matrix(terra::extract(r, vect(cy, geom = c("lon", "lat"), crs = "EPSG:4326"), ID = FALSE))
    stopifnot(ncol(m) == length(dates), all(format(dates, "%Y") == y))
    m[!is.na(m) & m < 0] <- 0
    write_fst(dense_from_matrix(cy$join_id, m, dates), f)
    unlink(list.files(tmp, full.names = TRUE, recursive = TRUE))
    message(p, " ", y, ", days: ", length(dates), ", NA districts: ", sum(is.na(m[, 1])))
  }
}
HU_VAR <- "PM25"

# ---------------- NOAA HMS plumes ----------------
do_hms <- function() {
  sf_use_s2(FALSE)
  dens_code <- function(x) {
    x <- tolower(trimws(as.character(x)))
    out <- rep(NA_integer_, length(x))
    out[x %in% c("light", "5")] <- 1L; out[x %in% c("medium", "16")] <- 2L; out[x %in% c("heavy", "27")] <- 3L
    out
  }
  for (y in YEARS) {
    f <- out_file("hms", y)
    if (cache_ok(f, c(cent_file, DISTRICT_PANEL_RDATA))) next
    cy <- cent[year == y]
    pts <- st_as_sf(cy, coords = c("lon", "lat"), crs = 4326)
    res <- rbindlist(lapply(days_of(y), function(d) tryCatch(hms_day(d, y, cy, pts), error = function(e) {
      cat(format(d), "day failed:", conditionMessage(e), "\n", file = file.path(ALT_OUT, "hms_dropped_plumes.txt"), append = TRUE)
      data.table(join_id = cy$join_id, date = d, plume_any = NA_integer_, plume_density = NA_integer_)
    })))
    write_fst(res, f)
    message("hms ", y, ", missing days: ", res[is.na(plume_any), uniqueN(date)])
  }
}
# Closes each ring of a polygon whose last point does not repeat its first, and drops rings
# with fewer than three distinct points.
close_rings <- function(geom) {
  xy <- st_coordinates(geom)
  ring_col <- if ("L2" %in% colnames(xy)) c("L1", "L2") else "L1"
  key <- do.call(paste, as.data.frame(xy[, ring_col, drop = FALSE]))
  rings <- lapply(split(seq_len(nrow(xy)), factor(key, levels = unique(key))), function(ix) {
    m <- xy[ix, c("X", "Y"), drop = FALSE]
    if (any(m[1, ] != m[nrow(m), ])) m <- rbind(m, m[1, ])
    if (nrow(unique(m)) < 3) NULL else m
  })
  rings <- Filter(Negate(is.null), rings)
  if (!length(rings)) stop("no usable ring")
  st_sfc(st_multipolygon(lapply(rings, list)), crs = st_crs(geom))
}
hms_day <- function(d, y, cy, pts) {
  dens_code <- function(x) {
    x <- tolower(trimws(as.character(x)))
    out <- rep(NA_integer_, length(x))
    out[x %in% c("light", "5")] <- 1L; out[x %in% c("medium", "16")] <- 2L; out[x %in% c("heavy", "27")] <- 3L
    out
  }
  {
      z <- file.path(ALT_RAW, "noaa_hms", y, sprintf("hms_smoke%s.zip", format(d, "%Y%m%d")))
      none <- data.table(join_id = cy$join_id, date = d, plume_any = NA_integer_, plume_density = NA_integer_)
      if (!file.exists(z)) return(none)
      shp <- tryCatch(st_read(paste0("/vsizip/", z), quiet = TRUE), error = function(e) NULL)
      if (is.null(shp)) return(none)
      none[, plume_any := 0L]; none[, plume_density := 0L]
      if (nrow(shp) == 0) return(none)
      shp <- st_set_crs(st_zm(shp), 4326)
      # A few analyst-drawn plumes have rings that do not close. Repair each plume on its own
      # and drop the ones that cannot be repaired, counting them.
      g <- lapply(seq_len(nrow(shp)), function(i) tryCatch(st_make_valid(st_geometry(shp)[i]), error = function(e)
        tryCatch(st_make_valid(close_rings(st_geometry(shp)[i])), error = function(e2) NULL)))
      bad <- vapply(g, is.null, logical(1))
      if (any(bad)) cat(format(d), sum(bad), "\n", file = file.path(ALT_OUT, "hms_dropped_plumes.txt"), append = TRUE)
      shp <- shp[!bad, ]
      if (nrow(shp) == 0) return(none)
      st_geometry(shp) <- do.call(c, g[!bad])
      dc <- if ("Density" %in% names(shp)) dens_code(shp$Density) else rep(NA_integer_, nrow(shp))
      hit <- tryCatch(suppressMessages(st_intersects(pts, shp)), error = function(e) NULL)
      if (is.null(hit)) {
        # Test plume by plume and skip any plume GEOS cannot read
        per <- lapply(seq_len(nrow(shp)), function(i) tryCatch(suppressMessages(lengths(st_intersects(pts, shp[i, ])) > 0),
                                                                error = function(e) NULL))
        bad <- vapply(per, is.null, logical(1))
        cat(format(d), sum(bad), "unreadable\n", file = file.path(ALT_OUT, "hms_dropped_plumes.txt"), append = TRUE)
        idx <- which(!bad)
        hit <- lapply(seq_len(nrow(pts)), function(k) idx[vapply(per[idx], function(v) v[k], logical(1))])
      }
      n <- lengths(hit)
      none[, plume_any := as.integer(n > 0)]
      none[, plume_density := vapply(hit, function(i) if (!length(i)) 0L else
        if (all(is.na(dc[i]))) NA_integer_ else max(dc[i], na.rm = TRUE), integer(1))]
      none
  }
}

# ---------------- District-year metrics, as in R/03b ----------------
metrics <- function(p) {
  fs <- out_file(p, YEARS); fs <- fs[file.exists(fs)]
  s <- rbindlist(lapply(fs, read_fst, as.data.table = TRUE))
  setorder(s, join_id, date)
  s[, year := as.integer(format(date, "%Y"))]
  s[, gt15 := !is.na(pm) & pm > 15]
  s[, run_id := cumsum(is.na(shift(join_id)) | join_id != shift(join_id) | year != shift(year) |
                         date != shift(date) + 1L | gt15 != shift(gt15))]
  s[, run_len := .N, by = run_id]
  s[, wave_day := gt15 & run_len >= 2L]
  s[, wave_start := wave_day & (is.na(shift(run_id)) | run_id != shift(run_id))]
  annual <- s[, .(days_smoke_gt0 = sum(pm > 0, na.rm = TRUE), days_smoke_gt1 = sum(pm > 1, na.rm = TRUE),
                  days_smoke_gt5 = sum(pm > 5, na.rm = TRUE), days_smoke_gt15 = sum(pm > 15, na.rm = TRUE),
                  n_smoke_waves = sum(wave_start), smoke_wave_days = sum(wave_day),
                  mean_smoke_pm = mean(pm, na.rm = TRUE), n_days = sum(!is.na(pm))), by = .(join_id, year)]
  s[, iso_year := as.integer(format(date, "%G"))]
  s[, iso_week := as.integer(format(date, "%V"))]
  wk <- s[, .(week_mean = mean(pm), n = sum(!is.na(pm))), by = .(join_id, iso_year, iso_week)]
  wk <- wk[n == 7L]
  weekly <- wk[, .(weeks_smoke_gt5 = sum(week_mean > 5), peak_week_smoke_mean = max(week_mean)),
               by = .(join_id, year = iso_year)]
  out <- merge(annual, weekly, by = c("join_id", "year"), all.x = TRUE)
  out[, product := p]
  out
}
metrics_hms <- function() {
  fs <- out_file("hms", YEARS); fs <- fs[file.exists(fs)]
  s <- rbindlist(lapply(fs, read_fst, as.data.table = TRUE))
  s[, year := as.integer(format(date, "%Y"))]
  s[, .(days_plume_any = sum(plume_any, na.rm = TRUE), days_plume_medium_heavy = sum(plume_density >= 2L, na.rm = TRUE),
        days_plume_heavy = sum(plume_density == 3L, na.rm = TRUE), n_days = sum(!is.na(plume_any)), product = "hms"),
    by = .(join_id, year)]
}

args <- commandArgs(trailingOnly = TRUE)
if (!length(args)) args <- c("childs", "qiu", "wilkins", "hms", "hu_gfed", "hu_qfed", "metrics")
for (a in args) switch(a,
  childs = do_childs(), qiu = do_qiu(), wilkins = do_wilkins(), hms = do_hms(),
  hu_gfed = do_hu("gfed"), hu_qfed = do_hu("qfed"),
  metrics = {
    prods <- intersect(c("childs", "hu_gfed", "hu_qfed", "wilkins", "qiu_gc", "qiu_cmaq"), list.files(ALT_OUT))
    out <- rbindlist(lapply(prods, metrics), fill = TRUE)
    write_fst(out, file.path(ALT_OUT, "district_year_smoke_alt_metrics.fst"))
    if (dir.exists(file.path(ALT_OUT, "hms"))) write_fst(metrics_hms(), file.path(ALT_OUT, "district_year_hms_metrics.fst"))
    print(out[, lapply(.SD, mean, na.rm = TRUE), by = .(product, year),
              .SDcols = c("days_smoke_gt0", "days_smoke_gt5", "mean_smoke_pm")][order(product, year)])
  },
  stop("Unknown step: ", a))
