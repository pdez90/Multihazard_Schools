# 04b: dates of tropical storm and hurricane days from hourly wind
#
# Step 04 gives the highest wind of a whole storm, smoothed by StormR over 11 by 11 grid cells (about 23 km each way). It says neither
# on which dates the wind came nor exactly where it reached a threshold. This step runs the same wind model again for every storm and
# the districts step 04 marks as exposed (a wider set, because of the smoothing) and keeps every hour with wind of 17 m/s or more in
# the district, without smoothing. The hours are values at one moment each, not means over an hour.
# A storm day is a date when wind of at least 18 m/s (about 35 knots) touched any part of the district, and a hurricane day a date with
# at least 33 m/s. The storm's own recorded maximum wind must reach the same value, because the wind model adds the storm's forward
# speed to the recorded wind and so overstates weak, fast storms. R/00_config.R sets how this is checked (STORM_STRENGTH_RULE) and
# which clock gives the date (STORM_DATE_ZONE). R/26_storm_rule_checks.R compares the choices.
#
# StormR sets the wind to missing more than 2.5 degrees from the storm centre, so very wide wind fields are cut off there.
#
# Output: storm_days_hourly.csv in TC_OUT_DIR, and one cached file of hours per storm in TC_OUT_DIR/storm_wind_hours
# Run from the repository root:  Rscript R/04b_storm_days.R   (large storms need a lot of memory, 27 GB for Ida 2021, so one worker is the default)

source(here::here("R", "00_config.R")); source(here::here("R", "storm_helpers.R"))
Sys.setenv(TZ = "UTC")  # StormR reads track times in the session's time zone
suppressPackageStartupMessages({ library(sf); library(terra); library(data.table); library(fst); library(parallel) })
cache <- file.path(TC_OUT_DIR, "storm_wind_hours"); dir.create(cache, showWarnings = FALSE)
track_csv <- file.path(TC_OUT_DIR, "stormr_track_input.csv"); exposure_csv <- file.path(TC_OUT_DIR, "district_tc_storm_exposure_stormr.csv")
ex <- fread(exposure_csv, select = c("join_id", "year", "storm_uid", "tc_area_frac_exp18"), colClasses = list(character = "join_id"))
ex <- ex[tc_area_frac_exp18 > 0][, join_id := sprintf("%07d", as.integer(join_id))]
storms <- unique(ex[, .(storm_uid, year)])[order(year, storm_uid)]; storms[, file := file.path(cache, paste0(storm_uid, ".fst"))]
todo <- storms[!cache_ok(file, c(track_csv, exposure_csv, DISTRICT_PANEL_RDATA))]
cat(nrow(storms), "storms,", nrow(ex), "district exposures,", nrow(todo), "storms to run\n")

if (nrow(todo)) {
  load(DISTRICT_PANEL_RDATA); g <- district_saipe_panel_final[, c("join_id", "year")]; rm(district_saipe_panel_final)
  g$join_id <- sprintf("%07d", as.integer(g$join_id)); g$year <- as.integer(g$year)
  g <- g[paste(g$join_id, g$year) %in% ex[storm_uid %in% todo$storm_uid, paste(join_id, year)], ]
  g <- st_transform(st_make_valid(g[!duplicated(st_drop_geometry(g)), ]), 4326); invisible(gc())
  sds <- StormR::defStormsDataset(filename = track_csv, fields = c(names = "storm_uid", seasons = "season", isoTime = "iso_time", lon = "lon", lat = "lat", msw = "wind"))
  one <- function(i) {
    id <- todo$storm_uid[i]; gg <- g[g$year == todo$year[i] & g$join_id %in% ex[storm_uid == id, join_id], ]
    x <- storm_hourly_wind(sds, id, todo$year[i], gg)[, storm_uid := id]
    p <- st_coordinates(st_point_on_surface(st_geometry(gg)))
    x[, zone := lutz::tz_lookup_coords(p[, 2], p[, 1], method = "accurate", warn = FALSE)[match(join_id, gg$join_id)]][, when := as.numeric(when)]
    write_fst(x, paste0(todo$file[i], ".part")); file.rename(paste0(todo$file[i], ".part"), todo$file[i])
    paste(id, nrow(gg), "districts,", x[wind >= 18, uniqueN(join_id)], "with 18 m/s")
  }
  r <- mclapply(seq_len(nrow(todo)), function(i) tryCatch(one(i), error = function(e) paste(todo$storm_uid[i], "FAILED:", conditionMessage(e))),
                mc.cores = as.integer(Sys.getenv("TC_WORKERS", 1)), mc.preschedule = FALSE)
  r <- unlist(lapply(r, function(z) if (is.null(z)) "FAILED: worker stopped" else as.character(z))); cat(r, sep = "\n")
  if (any(grepl("FAILED|Error", r)) || !all(file.exists(todo$file))) stop("Some storms failed")
}
h <- rbindlist(lapply(storms$file, read_fst, as.data.table = TRUE)); h[, when := as.POSIXct(when, origin = "1970-01-01", tz = "UTC")]
tk <- fread(track_csv, select = c("storm_uid", "iso_time", "wind"), colClasses = list(character = "iso_time"))[, iso_time := as.POSIXct(iso_time, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")]
d <- h[, storm_days(.SD, tk[storm_uid == .BY$storm_uid], STORM_STRENGTH_RULE, if (STORM_DATE_ZONE == "local") zone else "standard"), by = storm_uid]
if (STORM_STRENGTH_RULE == "none") d[, storm_wind := NULL]
stopifnot(!anyDuplicated(d[, .(join_id, date, storm_uid)]), d[, all(wind_max >= 18 - 1e-6)], d[hours_33 > 0, all(wind_max >= 33 - 1e-6)])
setcolorder(d, c("join_id", "date", "storm_uid")); setorder(d, storm_uid, join_id, date); f <- file.path(TC_OUT_DIR, "storm_days_hourly.csv"); fwrite(d, paste0(f, ".part")); file.rename(paste0(f, ".part"), f)
cat("Rule: strength", STORM_STRENGTH_RULE, "| dates in", STORM_DATE_ZONE, "time\n")
cat(nrow(d), "district storm days,", d[hours_33 > 0, .N], "hurricane days,", uniqueN(d$storm_uid), "storms\n")
