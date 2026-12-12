# ============================================================
# 13f_colorado_campus_heat.R   (NEW CODE, not in the Rmd)
#
# Daily maximum temperature at each located Colorado campus, 2010-2023, from PRISM 800 m
# daily tmax (the same product as step 02). Step 02 deleted the national rasters after it
# averaged them over districts, so this script downloads each day again, reads the value
# at about 1,500 campus points and deletes the file.
#
# Only March through November are needed. Heat days require at least 90 F, and no Colorado
# district mean reached 88 F from December through February in 2010-2023 (the highest was
# 86 F). Campus points can run a little hotter than district means, so the script keeps
# March and November as a margin.
#
# The loop is resumable: each finished month is written to its own file and skipped on a
# rerun. It downloads one file at a time with a short pause, to stay gentle on the PRISM
# server, and retries a failed day up to three times.
#
# Output (local only): data/derived/prism_co_campus_points/campus_tmax_YYYY-MM.csv
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(terra)
})
source(here::here("R", "00_config.R"))

hv_dir <- file.path(RESULTS_FINAL_DIR, "colorado_infrastructure_case_study_FINAL", "hvac_systems")
pts <- unique(fread(file.path(hv_dir, "campus_locations.csv"), colClasses = list(character = "ncessch"))[
  , .(ncessch, latitude, longitude)])
pts_v <- vect(pts, geom = c("longitude", "latitude"), crs = "EPSG:4326")

out_dir <- file.path(DERIVED_DIR, "prism_co_campus_points")
tmp_dir <- file.path(out_dir, "tmp")
dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

url_for <- function(d) sprintf("https://data.prism.oregonstate.edu/time_series/us/an/800m/tmax/daily/%s/prism_tmax_us_30s_%s.zip",
                               format(d, "%Y"), format(d, "%Y%m%d"))

read_day <- function(d) {
  zip <- file.path(tmp_dir, basename(url_for(d)))
  for (attempt in 1:3) {
    ok <- tryCatch({ download.file(url_for(d), zip, mode = "wb", quiet = TRUE); file.size(zip) > 0 }, error = function(e) FALSE)
    if (isTRUE(ok)) break
    Sys.sleep(30 * attempt)
  }
  if (!isTRUE(ok)) return(NULL)
  ex <- file.path(tmp_dir, format(d, "%Y%m%d"))
  unzip(zip, exdir = ex)
  tif <- list.files(ex, pattern = "\\.(tif|bil)$", full.names = TRUE)[1]
  r <- rast(tif)
  v <- terra::extract(r, project(pts_v, crs(r)), ID = FALSE)[[1]]
  unlink(c(zip, ex), recursive = TRUE)
  data.table(ncessch = pts$ncessch, date = d, tmax_c = v)
}

months <- format(seq(as.Date("2010-03-01"), as.Date("2023-11-01"), by = "month"), "%Y-%m")
months <- months[as.integer(substr(months, 6, 7)) %in% 3:11]
for (m in months) {
  f <- file.path(out_dir, sprintf("campus_tmax_%s.csv", m))
  if (file.exists(f)) next
  days <- seq(as.Date(paste0(m, "-01")), by = "day", length.out = 31)
  days <- days[format(days, "%Y-%m") == m]
  res <- rbindlist(lapply(days, function(d) { x <- read_day(d); Sys.sleep(1); x }))
  if (nrow(res) < length(days) * nrow(pts)) {
    message(m, ": ", length(days) - uniqueN(res$date), " day(s) failed, month not saved. Rerun to retry.")
    next
  }
  fwrite(res, f)
  message(m, " done (", nrow(res), " rows)")
}
message("Months finished: ", length(list.files(out_dir, "^campus_tmax_")), " of ", length(months))
