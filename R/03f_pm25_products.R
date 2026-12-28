# ============================================================
# 03f_pm25_products.R
# Daily total PM2.5 for districts and Colorado campuses, from gridded products.
# Sensitivity analysis only. PM2.5 stays out of the co-occurrence counts,
# because total PM2.5 already contains wildfire smoke.
#
# Products (PM25_PRODUCT env var):
#   ushighpm25     Wei, Wang & Li (2023), USHighPM2.5, daily 1 km (0.01 deg), CONUS,
#                  2000-2020. Zenodo doi:10.5281/zenodo.7884640, CC BY 4.0.
#                  Paper: Wei et al. (2023) Lancet Planet Health 7, e963-e975.
#   nacr           Tong, NACR 1.0 surface daily PM2.5 (CMAQ reanalysis), 12 km Lambert
#                  grid, 2002-2021. GMU Dataverse doi:10.13021/ORC2020/PME0RX, CC0.
#   globalhighpm25 Wei et al. (2023) Nat Commun 14, 8349, GlobalHighPM2.5 v2, daily 1 km,
#                  2000-2022, cropped to CONUS by download_globalhighpm25.R. CC BY 4.0.
#
# For each district-day: area-weighted mean and highest-cell value (ug/m3), and 0/1 flags
# for days above 35 ug/m3 (EPA 24-hour NAAQS) and above 15 ug/m3 (WHO 2021 24-hour
# guideline). Flags use the district mean. For each Colorado campus point: the value of
# the cell that contains it, or of the nearest valid cell when that cell is missing.
#
# Outputs (data/derived/pm25/<product>/):
#   district_daily.fst, district_year.fst, co_campus_daily.fst (1,455 hvac campus points),
#   co_campus_daily_fills.csv, co_campus_year.csv and data_dictionary.csv
# Years run one at a time in this process, with a wait whenever macOS reports memory pressure.
# Each finished year is cached in by_year/ and skipped on rerun. GlobalHighPM2.5 years with
# missing days are skipped until the download completes.
# ============================================================

source(here::here("R", "00_config.R"))

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(terra)
  library(ncdf4)
  library(exactextractr)
  library(fst)
})

product <- Sys.getenv("PM25_PRODUCT", "ushighpm25")
stopifnot(product %in% c("ushighpm25", "nacr", "globalhighpm25"))
years <- switch(product, ushighpm25 = 2010:2020, nacr = 2010:2021, globalhighpm25 = 2010:2022)
if (nzchar(Sys.getenv("PM25_YEARS"))) years <- eval(parse(text = Sys.getenv("PM25_YEARS")))
tmp_terra <- file.path(DERIVED_DIR, "pm25", "_terra_tmp"); dir.create(tmp_terra, recursive = TRUE, showWarnings = FALSE)
terraOptions(memfrac = 0.25, tempdir = tmp_terra)

PM25_NAAQS_24H <- 35   # EPA primary 24-hour standard, ug/m3
PM25_WHO_24H   <- 15   # WHO 2021 24-hour guideline, ug/m3

raw_dir  <- file.path(RAW_DIR, c(ushighpm25 = "ushighpm25", nacr = "nacr_pm25", globalhighpm25 = "globalhighpm25_conus")[[product]])
out_dir  <- file.path(DERIVED_DIR, "pm25", product)
if (nzchar(Sys.getenv("PM25_TEST_DAYS"))) out_dir <- file.path(DERIVED_DIR, "pm25", "_test", product)
year_dir <- file.path(out_dir, "by_year")
dir.create(year_dir, recursive = TRUE, showWarnings = FALSE)

# ---------------------------------------------------------------
# 1) Districts and campus points
# ---------------------------------------------------------------
std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x)); x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x)); keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep])); out
}
load(DISTRICT_PANEL_RDATA)
districts <- district_saipe_panel_final
districts <- districts[districts$year %in% years, ]
rm(district_saipe_panel_final); invisible(gc())
districts$join_id <- std_join_id(districts$join_id)
districts <- districts[!is.na(districts$join_id), c("year", "join_id", "state_fips")]
districts <- st_transform(st_make_valid(districts), 4326)
districts <- districts[!duplicated(st_drop_geometry(districts)[, c("year", "join_id")]), ]

campus_file <- file.path(DERIVED_DIR, "coexposure_outputs_liu/final_analytic_panel/colorado_infrastructure_case_study_FINAL/hvac_systems/campus_locations.csv")
campus <- unique(fread(campus_file, colClasses = list(character = c("ncessch", "join_id")))[, .(ncessch, latitude, longitude)])
campus <- campus[!duplicated(ncessch)]
campus_v <- vect(campus, geom = c("longitude", "latitude"), crs = "EPSG:4326")
cat("Districts:", nrow(districts), "district-years | Colorado campus points:", nrow(campus), "\n")

# ---------------------------------------------------------------
# 2) Readers: each returns a function(day_index) -> SpatRaster in ug/m3
# ---------------------------------------------------------------
open_year <- function(y) {
  if (product == "ushighpm25") {
    zip <- file.path(raw_dir, sprintf("USHAP_PM2.5_D1K_%d_V1.zip", y))
    tmp <- file.path(tempdir(), paste0("ushigh_", y)); dir.create(tmp, showWarnings = FALSE)
    unzip(zip, exdir = tmp)
    files <- sort(list.files(tmp, "\\.nc$", recursive = TRUE, full.names = TRUE))
    dates <- as.Date(sub(".*_D1K_(\\d{8})_V1\\.nc$", "\\1", basename(files)), "%Y%m%d")
    list(dates = dates, cleanup = function() unlink(tmp, recursive = TRUE),
         read = function(k) {
           nc <- nc_open(files[k]); on.exit(nc_close(nc))
           v <- ncvar_get(nc, "PM2.5")            # [lon, lat], scale factor applied by ncdf4
           lon <- ncvar_get(nc, "lon"); lat <- ncvar_get(nc, "lat")
           m <- t(v); if (lat[1] < lat[length(lat)]) m <- m[nrow(m):1, , drop = FALSE]
           rast(m, crs = "EPSG:4326", extent = ext(min(lon) - 0.005, max(lon) + 0.005, min(lat) - 0.005, max(lat) + 0.005))
         })
  } else if (product == "nacr") {
    f <- list.files(raw_dir, sprintf("PM25_TOT_surface_AQF5X_%d_daily", y), full.names = TRUE)
    nc <- nc_open(f)
    a <- ncatt_get(nc, 0)
    crs_lcc <- sprintf("+proj=lcc +lat_1=%s +lat_2=%s +lat_0=%s +lon_0=%s +x_0=0 +y_0=0 +a=6370000 +b=6370000 +units=m +no_defs",
                       a$P_ALP, a$P_BET, a$YCENT, a$XCENT)
    e <- ext(a$XORIG, a$XORIG + a$NCOLS * a$XCELL, a$YORIG, a$YORIG + a$NROWS * a$YCELL)
    n_t <- nc$dim$TSTEP$len
    sdate <- as.Date(sprintf("%07d", a$SDATE), "%Y%j")
    arr <- ncvar_get(nc, "PM25_TOT", collapse_degen = FALSE)[, , 1, , drop = TRUE]   # [COL, ROW, day], read once
    nc_close(nc)
    list(dates = sdate + 0:(n_t - 1), cleanup = function() invisible(NULL),
         read = function(k) {
           m <- t(arr[, , k])[a$NROWS:1, , drop = FALSE]                                     # row 1 = north
           rast(m, crs = crs_lcc, extent = e)
         })
  } else {
    files <- sort(list.files(file.path(raw_dir, y), "\\.tif$", full.names = TRUE))
    dates <- as.Date(sub(".*_(\\d{8})\\.tif$", "\\1", basename(files)), "%Y%m%d")
    list(dates = dates, cleanup = function() invisible(NULL), read = function(k) rast(files[k]))
  }
}

# ---------------------------------------------------------------
# 3) One year: districts (mean, max) and campus points (cell, nearest fill)
# ---------------------------------------------------------------
nearest_fill <- function(r, pts, vals) {
  miss <- which(is.na(vals))
  if (!length(miss)) return(list(vals = vals, filled = integer(0)))
  w <- 5
  for (i in miss) {
    cell <- cellFromXY(r, crds(pts[i]))
    rc <- rowColFromCell(r, cell)
    for (w in c(1, 2, 3, 5, 10)) {
      rows <- max(1, rc[1] - w):min(nrow(r), rc[1] + w); cols <- max(1, rc[2] - w):min(ncol(r), rc[2] + w)
      cells <- cellFromRowColCombine(r, rows, cols)
      v <- r[cells][, 1]
      if (any(!is.na(v))) {
        xy <- xyFromCell(r, cells[!is.na(v)])
        d <- (xy[, 1] - crds(pts[i])[1])^2 + (xy[, 2] - crds(pts[i])[2])^2
        vals[i] <- v[!is.na(v)][which.min(d)]; break
      }
    }
  }
  list(vals = vals, filled = miss)
}

run_year <- function(y) {
  out_f <- file.path(year_dir, paste0("district_daily_", y, ".fst"))
  if (cache_ok(out_f, DISTRICT_PANEL_RDATA)) return(paste(y, "cached"))
  t0 <- Sys.time()
  src <- open_year(y); on.exit(src$cleanup())
  n_expect <- as.integer(as.Date(paste0(y, "-12-31")) - as.Date(paste0(y, "-01-01"))) + 1L
  if (length(src$dates) < n_expect) return(sprintf("%d skipped: only %d of %d days on disk", y, length(src$dates), n_expect))
  d_y <- districts[districts$year == y, ]
  pts <- campus_v
  r1 <- src$read(1)
  if (!same.crs(r1, "EPSG:4326")) { d_y <- st_transform(d_y, crs(r1)); pts <- project(campus_v, crs(r1)) }
  n_days <- length(src$dates)
  test_days <- suppressWarnings(as.integer(Sys.getenv("PM25_TEST_DAYS", NA)))
  if (!is.na(test_days)) n_days <- test_days
  drows <- vector("list", length(src$dates)); crows <- drows
  for (k in seq_len(n_days)) {
    r <- if (k == 1) r1 else src$read(k)
    ex <- exact_extract(r, d_y, c("mean", "max"), progress = FALSE)
    drows[[k]] <- data.table(join_id = d_y$join_id, date = src$dates[k],
                             pm25_mean = ex$mean, pm25_max = ex$max)
    cv <- terra::extract(r, pts, ID = FALSE)[[1]]
    nf <- nearest_fill(r, pts, cv)
    if (k %% 30 == 0) cat(format(Sys.time(), "%H:%M"), y, "day", k, "of", n_days, "\n")
    crows[[k]] <- data.table(ncessch = campus$ncessch, date = src$dates[k], pm25 = nf$vals,
                             filled_nearest = seq_len(nrow(campus)) %in% nf$filled)
  }
  rm(r, r1); dd <- rbindlist(drows); cc <- rbindlist(crows); rm(drows, crows)
  for (v in c("pm25_mean", "pm25_max")) dd[!is.finite(get(v)), (v) := NA_real_]
  write_fst(cc, file.path(year_dir, paste0("co_campus_daily_", y, ".fst")), compress = 80)
  write_fst(dd, out_f, compress = 80)
  sprintf("%d done: %d days in %.1f min", y, n_days, as.numeric(difftime(Sys.time(), t0, units = "mins")))
}

# One year at a time in this one process (forked workers crashed in netCDF and ran the Mac
# out of memory). Before each year, wait while macOS reports memory pressure.
mem_free_pct <- function() {
  x <- suppressWarnings(system("memory_pressure -Q 2>/dev/null", intern = TRUE))
  v <- as.numeric(sub(".*: *([0-9]+)%.*", "\\1", grep("free percentage", x, value = TRUE)))
  if (length(v)) v else 100
}
todo <- years[!cache_ok(file.path(year_dir, paste0("district_daily_", years, ".fst")), DISTRICT_PANEL_RDATA)]
cat(product, "years to run:", paste(todo, collapse = " "), "\n")
for (y in todo) {
  while (mem_free_pct() < 25) { cat(format(Sys.time(), "%H:%M"), "memory free below 25%, waiting\n"); Sys.sleep(120) }
  cat(tryCatch(run_year(y), error = function(e) paste(y, "ERROR:", conditionMessage(e))), "\n")
  gc()
}

# ---------------------------------------------------------------
# 4) Combine years, add flags, district-year counts
# ---------------------------------------------------------------
have <- years[file.exists(file.path(year_dir, paste0("district_daily_", years, ".fst")))]
dd <- rbindlist(lapply(have, function(y) read_fst(file.path(year_dir, paste0("district_daily_", y, ".fst")), as.data.table = TRUE)))
dd[, `:=`(leaid = join_id, year = as.integer(format(date, "%Y")),
          gt35 = as.integer(pm25_mean > PM25_NAAQS_24H), gt15 = as.integer(pm25_mean > PM25_WHO_24H),
          gt35_max = as.integer(pm25_max > PM25_NAAQS_24H), gt15_max = as.integer(pm25_max > PM25_WHO_24H))]
setcolorder(dd, c("join_id", "leaid", "date", "year", "pm25_mean", "pm25_max", "gt35", "gt15", "gt35_max", "gt15_max"))
write_fst(dd, file.path(out_dir, "district_daily.fst"), compress = 80)

dy <- dd[, .(pm25_annual_mean = mean(pm25_mean, na.rm = TRUE),
             n_days_obs = sum(!is.na(pm25_mean)),
             days_pm25_gt35 = sum(gt35, na.rm = TRUE), days_pm25_gt15 = sum(gt15, na.rm = TRUE),
             days_pm25_gt35_max = sum(gt35_max, na.rm = TRUE), days_pm25_gt15_max = sum(gt15_max, na.rm = TRUE)),
         by = .(join_id, leaid, year)]
dy[!is.finite(pm25_annual_mean), pm25_annual_mean := NA_real_]
write_fst(dy, file.path(out_dir, "district_year.fst"))
fwrite(dy, file.path(out_dir, "district_year.csv"))

cc <- rbindlist(lapply(have, function(y) read_fst(file.path(year_dir, paste0("co_campus_daily_", y, ".fst")), as.data.table = TRUE)))
cc[, `:=`(gt35 = as.integer(pm25 > PM25_NAAQS_24H), gt15 = as.integer(pm25 > PM25_WHO_24H))]
write_fst(cc, file.path(out_dir, "co_campus_daily.fst"), compress = 80)
fwrite(cc[filled_nearest == TRUE, .(days_filled = .N), by = ncessch], file.path(out_dir, "co_campus_daily_fills.csv"))
cy <- cc[, .(pm25_annual_mean = mean(pm25, na.rm = TRUE), days_pm25_gt35 = sum(gt35, na.rm = TRUE),
             days_pm25_gt15 = sum(gt15, na.rm = TRUE)), by = .(ncessch, year = as.integer(format(date, "%Y")))]
fwrite(cy, file.path(out_dir, "co_campus_year.csv"))

dict <- data.table(
  file = c(rep("district_daily.fst", 10), rep("district_year.fst", 9), rep("co_campus_daily.fst", 6)),
  column = c("join_id", "leaid", "date", "year", "pm25_mean", "pm25_max", "gt35", "gt15", "gt35_max", "gt15_max",
             "join_id", "leaid", "year", "pm25_annual_mean", "n_days_obs", "days_pm25_gt35", "days_pm25_gt15", "days_pm25_gt35_max", "days_pm25_gt15_max",
             "ncessch", "date", "pm25", "filled_nearest", "gt35", "gt15"),
  description = c("7-digit district id used across this repo (EDGE GEOID)", "7-digit NCES LEAID (same value as join_id)", "Day (UTC day of the product)", "Calendar year",
                  "Area-weighted mean daily PM2.5 over the district boundary for that year, ug/m3", "Highest grid cell touching the district, ug/m3",
                  "1 if pm25_mean > 35 ug/m3 (EPA 24-hour NAAQS)", "1 if pm25_mean > 15 ug/m3 (WHO 2021 24-hour guideline)",
                  "1 if pm25_max > 35", "1 if pm25_max > 15",
                  "District id", "NCES LEAID", "Year", "Mean of daily district means, ug/m3", "Days with data",
                  "Days with district mean above 35", "Days with district mean above 15", "Days with highest cell above 35", "Days with highest cell above 15",
                  "12-digit NCES school id, from campus_locations.csv", "Day", "PM2.5 in the grid cell containing the campus, ug/m3",
                  "TRUE if that cell was missing and the nearest valid cell was used", "1 if pm25 > 35", "1 if pm25 > 15"))
fwrite(cbind(product = product, dict), file.path(out_dir, "data_dictionary.csv"))

cat("\n", product, ": district_daily rows ", nrow(dd), ", dates ", format(min(dd$date)), " to ", format(max(dd$date)),
    "\nCampus daily rows ", nrow(cc), ", campus-days filled from nearest cell ", sum(cc$filled_nearest), "\n", sep = "")
print(dy[, .(districts = .N, mean_pm25 = round(mean(pm25_annual_mean, na.rm = TRUE), 2),
             mean_days_gt35 = round(mean(days_pm25_gt35), 2), mean_days_gt15 = round(mean(days_pm25_gt15), 2)), by = year][order(year)])
