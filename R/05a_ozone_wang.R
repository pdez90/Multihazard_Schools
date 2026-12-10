# ============================================================
# 05a_ozone_wang.R
# MAIN ozone: Wang et al. 2025 global daily MDA8 (ug/m3, 0.1 deg) -> district daily + annual mean
#
# Lifted from SchoolDistricts.Rmd ("#Ozone" lines 2212-2759).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (2 lines, each marked "# CHANGED").
#   - adds a Zenodo download step for 2013-2022 (set SKIP_OZONE_DOWNLOAD=1 to skip).
#   - ozone_dir now points to data/raw/ozone_wang.
#   - units stay in ug/m3, and 08_coexposure.R applies the 140 ug/m3 exceedance cutoff.
#   - The raster is no longer flipped east to west. The Rmd's flip mirrored the ozone
#     field, so values over each district came from the opposite side of the globe.
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# DOWNLOAD (added): R/download_ozone.R fetches each yearly zip from Zenodo,
# checks its MD5 and unpacks it. Complete years are skipped.
# Set SKIP_OZONE_DOWNLOAD=1 to use only the files already on disk.
# ---------------------------------------------------------------
source(here::here("R", "download_ozone.R"))
if (!identical(Sys.getenv("SKIP_OZONE_DOWNLOAD"), "1")) {
  wang_idx <- wang_file_index()
  for (k in seq_len(nrow(wang_idx))) download_wang_year(wang_idx[k, ])
}

# ---------------------------------------------------------------
# #Ozone  (Rmd lines 2212-2759)
# ---------------------------------------------------------------

# ============================================================
# OZONE NETCDF -> DAILY + ANNUAL MEAN OZONE FOR SCHOOL DISTRICTS
#
# UPDATED AFTER ORIENTATION QA:
# - Reads NetCDF with ncdf4
# - Uses explicit latitude/longitude dimensions
# - DOES NOT convert units
# - Keeps ozone in original NetCDF units, e.g., µg/m3
# - Correct raster orientation based on QA:
#       no transpose + horizontal flip
# - Standardizes join_id and state_fips
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(dplyr)
  library(terra)
  library(raster)
  library(ncdf4)
  library(exactextractr)
})

base_dir <- DERIVED_DIR  # CHANGED: path from R/00_config.R

district_panel_rdata <- file.path(base_dir, "district_saipe_panel_final.RData")
ozone_dir <- OZONE_WANG_DIR  # CHANGED: path from R/00_config.R

out_daily_csv   <- file.path(base_dir, "district_ozone_daily_mean.csv")
out_daily_rdata <- file.path(base_dir, "district_ozone_daily_mean.RData")

out_annual_csv   <- file.path(base_dir, "district_year_ozone_mean.csv")
out_annual_rdata <- file.path(base_dir, "district_year_ozone_mean.RData")

out_bad_files_csv  <- file.path(base_dir, "district_ozone_bad_files.csv")
out_file_index_csv <- file.path(base_dir, "district_ozone_file_index.csv")
out_diag_csv       <- file.path(base_dir, "district_ozone_daily_mean_diagnostics.csv")
out_summary_csv    <- file.path(base_dir, "district_year_ozone_summary_stats.csv")

# CHANGED: test mode. OZONE_TEST_DAYS=3 processes only the first 3 daily files and
# writes to data/derived/ozone_test, leaving the real outputs alone.
test_days <- suppressWarnings(as.integer(Sys.getenv("OZONE_TEST_DAYS")))
if (!is.na(test_days)) {
  test_dir <- file.path(DERIVED_DIR, "ozone_test")
  dir.create(test_dir, recursive = TRUE, showWarnings = FALSE)
  for (nm in c("out_daily_csv", "out_daily_rdata", "out_annual_csv", "out_annual_rdata",
               "out_bad_files_csv", "out_file_index_csv", "out_diag_csv", "out_summary_csv")) {
    assign(nm, file.path(test_dir, basename(get(nm))))
  }
}

scratch_dir <- file.path(base_dir, "_terra_tmp_ozone")
dir.create(scratch_dir, recursive = TRUE, showWarnings = FALSE)
terraOptions(tempdir = scratch_dir, memfrac = 0.7, progress = 0)

years_to_run <- 2013:2022
exclude_nonconus <- FALSE
overwrite_existing <- TRUE

if (overwrite_existing) {
  old_files <- c(
    out_daily_csv, out_daily_rdata,
    out_annual_csv, out_annual_rdata,
    out_bad_files_csv, out_file_index_csv,
    out_diag_csv, out_summary_csv
  )
  for (ff in old_files) if (file.exists(ff)) file.remove(ff)
  cat("Old ozone outputs removed.\n")
}

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

pad_state <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%02d", as.integer(x[keep]))
  out
}

parse_ozone_date <- function(path) {
  x <- basename(path)
  d <- sub(".*ozone-([0-9]{8})\\.nc$", "\\1", x)
  suppressWarnings(as.Date(d, format = "%Y%m%d"))
}

safe_mean <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  mean(x)
}

safe_max <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  max(x)
}

safe_quantile <- function(x, p) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  as.numeric(quantile(x, probs = p, na.rm = TRUE, names = FALSE))
}

pick_ozone_varname <- function(nc_path) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  candidates <- c("ozone", "O3", "o3", "MDA8", "mda8", "MDA8_O3", "surface_ozone", "OZONE")
  existing <- names(nc$var)
  hit <- candidates[candidates %in% existing]

  if (length(hit) > 0) return(hit[1])

  non_coord <- setdiff(existing, c("lon", "longitude", "lat", "latitude", "time", "crs", "x", "y"))

  if (length(non_coord) == 0) {
    stop("No usable ozone variable found in: ", basename(nc_path))
  }

  non_coord[1]
}

find_first_readable_file <- function(files) {
  for (f in files) {
    ok <- tryCatch({
      nc <- ncdf4::nc_open(f)
      ncdf4::nc_close(nc)
      TRUE
    }, error = function(e) FALSE)

    if (isTRUE(ok)) return(f)
  }

  stop("No readable NetCDF files found.")
}

read_ozone_raster_explicit <- function(nc_path, varname) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  lat_name <- intersect(c("latitude", "lat"), names(nc$dim))[1]
  lon_name <- intersect(c("longitude", "lon"), names(nc$dim))[1]

  if (is.na(lat_name) || is.na(lon_name)) {
    stop("Could not find latitude/longitude dimensions in ", basename(nc_path))
  }

  lat <- ncdf4::ncvar_get(nc, lat_name)
  lon <- ncdf4::ncvar_get(nc, lon_name)
  vals <- ncdf4::ncvar_get(nc, varname)

  if (length(dim(vals)) != 2) {
    stop("Expected 2D ozone array, got dim: ", paste(dim(vals), collapse = " x "))
  }

  if (!all(dim(vals) == c(length(lat), length(lon)))) {
    stop(
      "Unexpected dimension order in ", basename(nc_path),
      ": O3 dim = ", paste(dim(vals), collapse = " x "),
      "; lat = ", length(lat),
      "; lon = ", length(lon)
    )
  }

  # IMPORTANT:
  # Orientation QA selected: no_transpose_flip_horizontal.
  # Do NOT use t(vals). The old t(vals) orientation displaced high ozone away from the West.
  r <- terra::rast(
    vals,
    extent = terra::ext(
      min(lon, na.rm = TRUE),
      max(lon, na.rm = TRUE),
      min(lat, na.rm = TRUE),
      max(lat, na.rm = TRUE)
    ),
    crs = "EPSG:4326"
  )

  # CHANGED (2026-12-10): no horizontal flip. The Wang NetCDF stores latitude from
  # 90 to -90 and longitude from -180 to 180 in a [lat, lon] array, which already
  # matches terra's layout. On 2013-01-01 the unflipped raster correlates 0.83 with
  # Liu et al. at 3,000 random CONUS points, while the flipped raster correlates -0.50
  # because the flip mirrors the globe east to west.
  # r <- terra::flip(r, direction = "horizontal")
  names(r) <- "ozone"

  r
}

load(district_panel_rdata)
stopifnot(exists("district_saipe_panel_final"))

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
  filter(!is.na(join_id), !is.na(state_fips))

if (exclude_nonconus) {
  districts_sf <- districts_sf %>%
    filter(!(state_fips %in% c("02", "15", "72")))
}

districts_sf <- districts_sf %>%
  group_by(district_uid, year, join_id, district_id, state_fips) %>%
  slice(1) %>%
  ungroup()

cat("District-year rows retained:", nrow(districts_sf), "\n")
print(as.data.table(st_drop_geometry(districts_sf))[, .N, by = year][order(year)])

ozone_files <- list.files(
  ozone_dir,
  pattern = "^ozone-[0-9]{8}\\.nc$",
  recursive = TRUE,
  full.names = TRUE
)

if (length(ozone_files) == 0) {
  stop("No ozone NetCDF files found in: ", ozone_dir)
}

file_index <- data.table(
  file = ozone_files,
  basename = basename(ozone_files),
  date = parse_ozone_date(ozone_files)
)

file_index[, year := as.integer(format(date, "%Y"))]

file_index <- file_index[
  !is.na(date) & year %in% years_to_run
][order(date)]

file_index <- file_index[!duplicated(date)]

if (nrow(file_index) == 0) {
  stop("No ozone files matched years_to_run.")
}

fwrite(file_index, out_file_index_csv)

if (!is.na(test_days)) file_index <- file_index[seq_len(min(test_days, .N))]  # CHANGED: test mode
ozone_files <- file_index$file
ozone_dates <- file_index$date

cat("Found ozone files:", length(ozone_files), "\n")
cat("Date range:", as.character(min(ozone_dates)), "to", as.character(max(ozone_dates)), "\n")
print(file_index[, .N, by = year][order(year)])

first_readable <- find_first_readable_file(ozone_files)
ozone_var <- pick_ozone_varname(first_readable)

cat("Using ozone variable:", ozone_var, "\n")
cat("Raster orientation: no transpose, no flip\n")  # CHANGED
cat("Units: original NetCDF units retained; no ppb conversion applied.\n")

bad_files <- list()
diag_list <- vector("list", length(ozone_files))
first_write <- TRUE

for (i in seq_along(ozone_files)) {
  f <- ozone_files[i]
  d <- ozone_dates[i]
  yy <- as.integer(format(d, "%Y"))

  message("Ozone ", i, "/", length(ozone_files), ": ", basename(f), " | ", d)

  districts_y <- districts_sf %>% filter(year == yy)

  if (nrow(districts_y) == 0) {
    bad_files[[length(bad_files) + 1]] <- data.table(file = f, date = d, reason = "no districts for year")
    next
  }

  r <- tryCatch(
    read_ozone_raster_explicit(f, ozone_var),
    error = function(e) {
      bad_files[[length(bad_files) + 1]] <<- data.table(
        file = f,
        date = d,
        reason = paste("raster construction failed:", conditionMessage(e))
      )
      NULL
    }
  )

  if (is.null(r)) {
    rm(districts_y)
    gc()
    next
  }

  vals <- tryCatch(
    {
      r_extract <- raster::raster(r)
      exactextractr::exact_extract(r_extract, districts_y, "mean")
    },
    error = function(e) {
      bad_files[[length(bad_files) + 1]] <<- data.table(
        file = f,
        date = d,
        reason = paste("extraction failed:", conditionMessage(e))
      )
      NULL
    }
  )

  if (is.null(vals)) {
    rm(r, districts_y)
    gc()
    next
  }

  vals <- suppressWarnings(as.numeric(vals))
  vals[!is.finite(vals)] <- NA_real_

  out_i <- data.table(
    district_uid = as.character(districts_y$district_uid),
    year = as.integer(yy),
    date = as.Date(d),
    join_id = as.character(districts_y$join_id),
    district_id = as.character(districts_y$district_id),
    district_name = as.character(districts_y$district_name),
    state_fips = as.character(districts_y$state_fips),
    mean_ozone = vals
  )

  fwrite(
    out_i,
    out_daily_csv,
    append = !first_write,
    col.names = first_write
  )

  first_write <- FALSE

  diag_list[[i]] <- data.table(
    file = basename(f),
    date = as.Date(d),
    year = as.integer(yy),
    n_districts = nrow(districts_y),
    n_rows_written = nrow(out_i),
    n_nonmissing = sum(!is.na(out_i$mean_ozone)),
    pct_nonmissing = mean(!is.na(out_i$mean_ozone)),
    mean_ozone = safe_mean(out_i$mean_ozone),
    p95_ozone = safe_quantile(out_i$mean_ozone, 0.95),
    max_ozone = safe_max(out_i$mean_ozone)
  )

  if (i %% 25 == 0) {
    fwrite(
      rbindlist(Filter(Negate(is.null), diag_list), fill = TRUE),
      out_diag_csv
    )

    if (length(bad_files) > 0) {
      fwrite(rbindlist(bad_files, fill = TRUE), out_bad_files_csv)
    }

    gc()
  }

  rm(r, vals, out_i, districts_y)
  gc()
}

diag_dt <- rbindlist(Filter(Negate(is.null), diag_list), fill = TRUE)
fwrite(diag_dt, out_diag_csv)

if (length(bad_files) > 0) {
  bad_files_dt <- rbindlist(bad_files, fill = TRUE)
} else {
  bad_files_dt <- data.table(file = character(), date = as.Date(character()), reason = character())
}

fwrite(bad_files_dt, out_bad_files_csv)

if (!file.exists(out_daily_csv)) {
  stop("No daily ozone CSV was written.")
}

district_ozone_daily_mean <- fread(out_daily_csv)

district_ozone_daily_mean[, date := as.Date(date)]
district_ozone_daily_mean[, year := as.integer(year)]
district_ozone_daily_mean[, join_id := std_join_id(join_id)]
district_ozone_daily_mean[, state_fips := pad_state(state_fips)]
district_ozone_daily_mean[, district_uid := paste0(year, "_", join_id)]
district_ozone_daily_mean[, district_id := as.character(district_id)]
district_ozone_daily_mean[, district_name := as.character(district_name)]

fwrite(district_ozone_daily_mean, out_daily_csv)

qa_overall <- district_ozone_daily_mean[
  ,
  .(
    n_rows = .N,
    n_dates = uniqueN(date),
    first_date = min(date),
    last_date = max(date),
    n_districts = uniqueN(join_id),
    n_nonmissing = sum(!is.na(mean_ozone)),
    pct_nonmissing = mean(!is.na(mean_ozone)),
    mean_ozone = safe_mean(mean_ozone),
    p95_ozone = safe_quantile(mean_ozone, 0.95),
    max_ozone = safe_max(mean_ozone)
  )
]

qa_year <- district_ozone_daily_mean[
  ,
  .(
    n_rows = .N,
    n_dates = uniqueN(date),
    first_date = min(date),
    last_date = max(date),
    n_districts = uniqueN(join_id),
    n_nonmissing = sum(!is.na(mean_ozone)),
    pct_nonmissing = mean(!is.na(mean_ozone)),
    mean_ozone = safe_mean(mean_ozone),
    p95_ozone = safe_quantile(mean_ozone, 0.95),
    max_ozone = safe_max(mean_ozone)
  ),
  by = year
][order(year)]

cat("\nOverall daily mean ozone QA:\n")
print(qa_overall)

cat("\nYearly daily mean ozone QA:\n")
print(qa_year)

district_year_ozone_mean <- district_ozone_daily_mean[
  ,
  .(
    mean_ozone = safe_mean(mean_ozone),
    max_daily_mean_ozone = safe_max(mean_ozone),
    n_obs_ozone = sum(!is.na(mean_ozone))
  ),
  by = .(
    district_uid,
    year,
    join_id,
    district_id,
    district_name,
    state_fips
  )
]

district_year_ozone_mean[!is.finite(mean_ozone), mean_ozone := NA_real_]
district_year_ozone_mean[!is.finite(max_daily_mean_ozone), max_daily_mean_ozone := NA_real_]

ozone_diag_year <- district_year_ozone_mean[
  ,
  .(
    n_districts = .N,
    n_with_ozone_obs = sum(n_obs_ozone > 0, na.rm = TRUE),
    pct_with_ozone_obs = mean(n_obs_ozone > 0, na.rm = TRUE),
    mean_obs_per_district = mean(n_obs_ozone, na.rm = TRUE),
    mean_ozone = safe_mean(mean_ozone),
    mean_max_daily_mean_ozone = safe_mean(max_daily_mean_ozone)
  ),
  by = year
][order(year)]

cat("\nAnnual district-year ozone diagnostics:\n")
print(ozone_diag_year)

ozone_summary_overall <- district_year_ozone_mean[
  !is.na(mean_ozone),
  .(
    n_district_years = .N,
    n_unique_districts = uniqueN(join_id),
    mean_ozone = mean(mean_ozone),
    sd_ozone = sd(mean_ozone),
    min_ozone = min(mean_ozone),
    p25_ozone = as.numeric(quantile(mean_ozone, 0.25)),
    median_ozone = median(mean_ozone),
    p75_ozone = as.numeric(quantile(mean_ozone, 0.75)),
    p95_ozone = as.numeric(quantile(mean_ozone, 0.95)),
    max_ozone = max(mean_ozone)
  )
]

ozone_summary_yearly <- district_year_ozone_mean[
  !is.na(mean_ozone),
  .(
    n_districts = .N,
    mean_ozone = mean(mean_ozone),
    sd_ozone = sd(mean_ozone),
    min_ozone = min(mean_ozone),
    p25_ozone = as.numeric(quantile(mean_ozone, 0.25)),
    median_ozone = median(mean_ozone),
    p75_ozone = as.numeric(quantile(mean_ozone, 0.75)),
    p95_ozone = as.numeric(quantile(mean_ozone, 0.95)),
    max_ozone = max(mean_ozone)
  ),
  by = year
][order(year)]

fwrite(
  rbindlist(
    list(
      data.table(summary_level = "overall", ozone_summary_overall),
      data.table(summary_level = "yearly", ozone_summary_yearly)
    ),
    fill = TRUE
  ),
  out_summary_csv
)

fwrite(district_year_ozone_mean, out_annual_csv)

save(
  district_ozone_daily_mean,
  bad_files_dt,
  diag_dt,
  qa_overall,
  qa_year,
  ozone_diag_year,
  file = out_daily_rdata
)

save(
  district_year_ozone_mean,
  ozone_diag_year,
  ozone_summary_overall,
  ozone_summary_yearly,
  file = out_annual_rdata
)

cat("\nDONE.\n")
cat("Saved daily mean ozone CSV: ", out_daily_csv, "\n", sep = "")
cat("Saved daily mean ozone RData: ", out_daily_rdata, "\n", sep = "")
cat("Saved annual mean ozone CSV: ", out_annual_csv, "\n", sep = "")
cat("Saved annual mean ozone RData: ", out_annual_rdata, "\n", sep = "")
cat("Saved bad files: ", out_bad_files_csv, "\n", sep = "")
cat("Saved file index: ", out_file_index_csv, "\n", sep = "")
cat("Saved diagnostics: ", out_diag_csv, "\n", sep = "")
cat("Saved summary stats: ", out_summary_csv, "\n", sep = "")

print(ozone_summary_overall)
print(ozone_summary_yearly)
