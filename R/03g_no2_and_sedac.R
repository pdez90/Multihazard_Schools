# ============================================================
# 03g_no2_and_sedac.R -- district means of surface NO2 and of the NASA SEDAC (Di et al.) grids.
# Modelled on 03f_pm25_products.R: same district polygons for each year, area-weighted means.
#
# Parts (PART env var, comma separated; default all):
#   ait            AiT-NO2 annual 0.1 deg, Mu et al. 2026 (Zenodo 10.5281/zenodo.13842191, CC BY 4.0).
#                  The paper reports ppbv, but the public file (no units attribute) is in ug/m3: its global
#                  means are 2.0 times the paper's ppbv in every year compared, and it is 1.86 times the
#                  annual mean at EPA monitors. Divided here by 1.88 ug/m3 per ppb (25 C, 1 atm).
#   anenberg       Mohegh & Anenberg annual 1 km, ppb, 2010-2020 (figshare 10.6084/m9.figshare.12968114.v4)
#   sedac_no2      SEDAC AQDH NO2 v1.10 annual 1 km, ppb, 2010-2016 (Di et al.)
#   sedac_pm_year  SEDAC AQDH PM2.5 v1.10 annual 1 km, ug/m3, 2010-2016
#   sedac_pm_day   SEDAC AQDH PM2.5 v1.10 daily 1 km, 2010-2016; DAY_YEARS picks years
#   sedac_pm_bind  combines the daily years into district_daily.fst and district_year.fst
#
# The AiT file leaves out latitude rows with no data, so its latitude axis is not evenly
# spaced. Values are placed on a full 0.1 degree grid by their own latitude before use.
# Outputs: data/derived/no2/{ait,anenberg,sedac}/district_year.fst (and .csv),
#          data/derived/pm25/sedac_di/ with the same columns as the other PM2.5 products.
# Existing files are never replaced: a finished output is skipped.
# ============================================================
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(sf); library(data.table); library(terra); library(ncdf4); library(exactextractr); library(fst) })
tmp_terra <- file.path(tempdir(), "terra"); dir.create(tmp_terra); terraOptions(memfrac = 0.2, tempdir = tmp_terra)
parts <- strsplit(Sys.getenv("PART", "ait,anenberg,sedac_no2,sedac_pm_year,sedac_pm_day,sedac_pm_bind"), ",")[[1]]
PM_DIR <- file.path(DERIVED_DIR, "pm25", "sedac_di"); SEDAC_RAW <- file.path(RAW_DIR, "sedac_aqdh")
dir.create(file.path(PM_DIR, "by_year"), recursive = TRUE, showWarnings = FALSE)

if (!identical(parts, "sedac_pm_bind")) {
  std_join_id <- function(x) {
    x <- gsub("[^0-9]", "", as.character(x)); x[x == ""] <- NA_character_
    out <- rep(NA_character_, length(x)); keep <- !is.na(x); out[keep] <- sprintf("%07d", as.integer(x[keep])); out
  }
  load(DISTRICT_PANEL_RDATA); districts <- district_saipe_panel_final; rm(district_saipe_panel_final)
  districts$join_id <- std_join_id(districts$join_id)
  districts <- districts[!is.na(districts$join_id) & districts$year %in% 2010:2023, c("year", "join_id", "state_fips")]
  districts <- st_transform(st_make_valid(districts), 4326)
  districts <- districts[!duplicated(st_drop_geometry(districts)[, c("year", "join_id")]), ]
  cat("district-years:", nrow(districts), "\n")
}
polys <- function(y, r) { d <- districts[districts$year == y, ]; if (same.crs(r, "EPSG:4326")) d else st_transform(d, crs(r)) }
na_fix <- function(x) { x[!is.finite(x)] <- NA_real_; x }

annual <- function(years, get_r, val, out_file) {
  if (file.exists(out_file)) { cat("exists, skipped:", out_file, "\n"); return(invisible()) }
  dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
  o <- rbindlist(lapply(years, function(y) {
    r <- get_r(y); d <- polys(y, r)
    e <- exact_extract(r, d, c("mean", "max"), progress = FALSE)
    ncell_cov <- exact_extract(!is.na(r), d, "mean", progress = FALSE)   # share of district area with data
    cat(y, "mean", round(mean(e$mean, na.rm = TRUE), 3), "missing", sum(!is.finite(e$mean)), "of", nrow(d), "\n")
    x <- data.table(join_id = d$join_id, leaid = d$join_id, year = y, m = na_fix(e$mean), mx = na_fix(e$max), share_area_with_data = ncell_cov)
    setnames(x, c("m", "mx"), val); x
  }))
  write_fst(o, out_file); fwrite(o, sub("fst$", "csv", out_file))
}

AIT_UGM3_PER_PPB <- 1.88
if ("ait" %in% parts) {
  nc <- nc_open(file.path(RAW_DIR, "no2_ait", "Annually.nc"))
  lat <- ncvar_get(nc, "latitude"); lon <- ncvar_get(nc, "longitude")
  yrs <- as.integer(format(as.Date("2005-12-31") + ncvar_get(nc, "time"), "%Y"))
  stopifnot(identical(yrs, 2005:2023), all(abs(diff(lon) - 0.1) < 1e-3))
  get_ait <- function(y) {
    v <- ncvar_get(nc, "NO2_AiT", start = c(1, 1, which(yrs == y)), count = c(-1, -1, 1))   # [lon, lat]
    full <- matrix(NA_real_, 1800, 3600)                                  # row 1 = 89.95 N
    row <- round((89.95 - lat) / 0.1) + 1; stopifnot(!anyDuplicated(row), max(abs(89.95 - (row - 1) * 0.1 - lat)) < 1e-2)
    full[row, ] <- t(v) / AIT_UGM3_PER_PPB
    rast(full, crs = "EPSG:4326", extent = ext(-180, 180, -90, 90))
  }
  annual(2010:2023, get_ait, c("no2_mean", "no2_max"), file.path(DERIVED_DIR, "no2/ait/district_year.fst"))
  nc_close(nc)
}
if ("anenberg" %in% parts) {
  box <- ext(-180, -60, 15, 72)
  annual(2010:2020, function(y) { r <- crop(rast(file.path(RAW_DIR, "no2_anenberg", sprintf("%d_final_1km.tif", y))), box); r[r < 0] <- NA; r },
         c("no2_mean", "no2_max"), file.path(DERIVED_DIR, "no2/anenberg/district_year.fst"))
}
sedac_annual <- function(sp, tag) function(y)
  rast(file.path(SEDAC_RAW, sp, "annual", sprintf("PredictionStep2_Annual_%s_USGrid_%d0101_%d1231.tif", tag, y, y)))
if ("sedac_no2" %in% parts)
  annual(2010:2016, sedac_annual("no2", "NO2"), c("no2_mean", "no2_max"), file.path(DERIVED_DIR, "no2/sedac/district_year.fst"))
if ("sedac_pm_year" %in% parts)
  annual(2010:2016, sedac_annual("pm25", "PM25"), c("pm25_mean", "pm25_max"), file.path(PM_DIR, "district_year_from_annual_grid.fst"))

# Daily PM2.5. The grid never changes, so each district's cells and coverage fractions are found
# once per year; a day's district mean is sum(fraction * value) / sum(fraction) over cells with data.
if ("sedac_pm_day" %in% parts) for (y in as.integer(strsplit(Sys.getenv("DAY_YEARS", "2010,2011,2012,2013,2014,2015,2016"), ",")[[1]])) {
  f_out <- file.path(PM_DIR, "by_year", sprintf("district_daily_%d.fst", y))
  if (file.exists(f_out)) { cat(y, "cached\n"); next }
  t0 <- Sys.time()
  zips <- file.path(SEDAC_RAW, "pm25", "daily", sprintf("aqdh-pm2-5-concentrations-contiguous-us-1-km-v1-10-2000-2016-%d%02d-geotiff.zip", y, 1:12))
  if (!all(file.exists(zips))) { cat(y, "skipped: missing months", which(!file.exists(zips)), "\n"); next }
  tmp <- file.path(tempdir(), paste0("sedac_", y)); rows <- list(); W <- NULL
  for (z in zips) {
    unlink(tmp, recursive = TRUE); dir.create(tmp); unzip(z, exdir = tmp)
    fs <- sort(list.files(tmp, "\\.tif$", recursive = TRUE, full.names = TRUE))
    for (f in fs) {
      day <- as.Date(sub(".*_(\\d{8})(_\\d{8})?\\.tif$", "\\1", basename(f)), "%Y%m%d"); stopifnot(!is.na(day))
      r <- rast(f)
      if (is.null(W)) {
        d <- polys(y, r); geo0 <- list(dim(r), as.vector(ext(r)), crs(r))
        ids <- d$join_id; miss_ids <- ids
        ex <- exact_extract(r, d, include_cell = TRUE, progress = FALSE)
        W <- rbindlist(lapply(seq_along(ex), function(i) if (nrow(ex[[i]])) data.table(i = i, cell = ex[[i]]$cell, w = ex[[i]]$coverage_fraction)))
        W <- W[w > 0]; rm(ex)
        check <- exact_extract(r, d, c("mean", "max"), progress = FALSE)
      }
      stopifnot(identical(dim(r), geo0[[1]]), all.equal(as.vector(ext(r)), geo0[[2]]))
      v <- values(r, mat = FALSE); set(W, j = "v", value = v[W$cell])
      a <- W[!is.na(v), .(m = sum(w * v) / sum(w), mx = max(v)), by = i]
      out <- data.table(join_id = ids, date = day, pm25_mean = NA_real_, pm25_max = NA_real_)
      out[a$i, `:=`(pm25_mean = a$m, pm25_max = a$mx)]
      if (!length(rows)) {
        stopifnot(isTRUE(all.equal(na_fix(check$mean), out$pm25_mean, tolerance = 1e-5)), isTRUE(all.equal(na_fix(check$max), out$pm25_max, tolerance = 1e-5)))
        cat(y, "first day matches exact_extract\n")
      }
      rows[[length(rows) + 1]] <- out
    }
    cat(format(Sys.time(), "%H:%M:%S"), basename(z), length(fs), "days\n")
  }
  dd <- rbindlist(rows); n_exp <- as.integer(as.Date(sprintf("%d-12-31", y)) - as.Date(sprintf("%d-01-01", y))) + 1L
  if (uniqueN(dd$date) != n_exp) cat("WARNING", y, "has", uniqueN(dd$date), "of", n_exp, "days\n")
  write_fst(dd, f_out, compress = 80); unlink(tmp, recursive = TRUE)
  cat(sprintf("%d done in %.1f min\n", y, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

if ("sedac_pm_bind" %in% parts) {
  if (file.exists(file.path(PM_DIR, "district_daily.fst"))) stop("district_daily.fst exists; not replaced")
  fs <- list.files(file.path(PM_DIR, "by_year"), "^district_daily_\\d{4}\\.fst$", full.names = TRUE); stopifnot(length(fs) > 0)
  dd <- rbindlist(lapply(fs, read_fst, as.data.table = TRUE))
  dd[, `:=`(leaid = join_id, year = year(date), gt35 = as.integer(pm25_mean > 35), gt15 = as.integer(pm25_mean > 15),
            gt35_max = as.integer(pm25_max > 35), gt15_max = as.integer(pm25_max > 15))]
  setcolorder(dd, c("join_id", "leaid", "date", "year", "pm25_mean", "pm25_max", "gt35", "gt15", "gt35_max", "gt15_max"))
  write_fst(dd, file.path(PM_DIR, "district_daily.fst"), compress = 80)
  dy <- dd[, .(pm25_annual_mean = mean(pm25_mean, na.rm = TRUE), n_days_obs = sum(!is.na(pm25_mean)),
               days_pm25_gt35 = sum(gt35, na.rm = TRUE), days_pm25_gt15 = sum(gt15, na.rm = TRUE),
               days_pm25_gt35_max = sum(gt35_max, na.rm = TRUE), days_pm25_gt15_max = sum(gt15_max, na.rm = TRUE)), by = .(join_id, leaid, year)]
  dy[!is.finite(pm25_annual_mean), pm25_annual_mean := NA_real_]
  write_fst(dy, file.path(PM_DIR, "district_year.fst")); fwrite(dy, file.path(PM_DIR, "district_year.csv"))
  print(dy[, .(n = .N, with_data = sum(n_days_obs > 0), mean = mean(pm25_annual_mean, na.rm = TRUE), gt35 = mean(days_pm25_gt35), gt15 = mean(days_pm25_gt15), min_days = min(n_days_obs[n_days_obs > 0])), by = year])
}
