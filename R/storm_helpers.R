# Helpers for the storm tracks that go into StormR (used by 04 and 25)
#
# StormR reads track times with as.POSIXct() and no format. Base R cannot read "2021-08-26T12:00:00Z", the format fwrite() uses by
# default, and silently returns midnight for it. All points of one day then share one time and StormR averages them into a single
# daily position and wind speed. These helpers write times as "2021-08-26 12:00:00" and check that the hours survive.
# StormR also reads times in the session's time zone, so 04 and 25 set it to UTC to avoid gaps when clocks change.

# Points StormR can use: 3-hourly times. StormR takes the time step of the whole track from its first two points, and gets it
# wrong when they fall either side of midnight or are 6 hours apart, so the track must start with two points 3 hours apart.
stormr_track_points <- function(d) {
  h <- data.table::hour(d$iso_time); keep <- data.table::minute(d$iso_time) == 0 & data.table::second(d$iso_time) == 0 & h %% 3 == 0
  d <- d[keep]; h <- h[keep]
  ok <- which(diff(h) == 3 & diff(as.numeric(d$iso_time)) == 3 * 3600)
  if (length(ok) && ok[1] > 1) d <- d[ok[1]:.N]
  d
}

write_stormr_tracks <- function(d, file) {
  x <- data.table::copy(d)[order(storm_uid, iso_time)]
  x <- x[, stormr_track_points(.SD), by = storm_uid, .SDcols = setdiff(names(x), "storm_uid")]
  x[, iso_time := format(iso_time, "%Y-%m-%d %H:%M:%S", tz = "UTC")]
  back <- as.POSIXct(x$iso_time, tz = "UTC")
  if (anyNA(back) || any(format(back, "%Y-%m-%d %H:%M:%S") != x$iso_time)) stop("Track times lose their hour when read back")
  data.table::fwrite(x, file, quote = FALSE)
  invisible(x)
}

# Stops if the times inside a StormR object no longer have different values for different track points
check_stormr_times <- function(iso_time, storm = "") {
  tt <- as.numeric(as.POSIXct(iso_time, tz = "UTC"))
  if (anyNA(tt) || anyDuplicated(tt)) stop("StormR would read several track points as one time ", storm)
  invisible(TRUE)
}

# One UTC offset per state, standard time
storm_utc_offset <- function(st) data.table::fcase(st %in% c("01","05","17","19","20","22","27","28","29","31","38","40","46","47","48","55"), -6,
                                                   st %in% c("04","08","16","30","35","49","56"), -7, st %in% c("06","32","41","53"), -8, default = -5)

# Hours with wind of at least `keep` m/s. w: one row per district (join_id), one column per hour of `when` (UTC), m/s
strong_wind_hours <- function(w, join_id, when, keep = 17) {
  stopifnot(nrow(w) == length(join_id), ncol(w) == length(when))
  i <- which(is.finite(w) & w >= keep, arr.ind = TRUE)
  data.table::data.table(join_id = join_id[i[, 1]], when = when[i[, 2]], wind = w[i])
}

# Date of each hour: "standard" takes one UTC offset per state without daylight saving time, otherwise a time zone name per row
local_date <- function(when, join_id, tz = "standard") {
  if (identical(tz, "standard")) return(data.table::as.IDate(as.Date(when + 3600 * storm_utc_offset(substr(join_id, 1, 2)))))
  tz <- rep_len(tz, length(when)); stopifnot(!anyNA(tz)); out <- data.table::as.IDate(rep(NA, length(when)))
  for (z in unique(tz)) out[tz == z] <- data.table::as.IDate(as.Date(format(when[tz == z], "%Y-%m-%d", tz = z)))
  out
}

# The storm's own recorded maximum wind (m/s) at given hours. The track file holds knots every 3 hours, and values are interpolated
# in a straight line, as StormR does. tracks: iso_time and wind of one storm
storm_strength_at <- function(tracks, when) {
  k <- tracks[is.finite(wind)][order(iso_time)]; if (nrow(k) < 2) return(rep(NA_real_, length(when)))
  approx(as.numeric(k$iso_time), k$wind * 0.514444, as.numeric(when))$y
}

# Storm and hurricane days from the hours of strong_wind_hours() for one storm: highest wind and hours at or above each threshold.
#   strength = "none"  modelled wind only
#              "date"  the storm's recorded maximum also reaches the threshold at some hour of the same date
#              "hour"  it reaches the threshold in the same hour as the wind
storm_days <- function(h, tracks, strength = "date", tz = "standard", limits = c(18, 33), strong = limits) {
  stopifnot(strength %in% c("none", "date", "hour")); e <- 1e-6
  h <- data.table::copy(h)[, date := local_date(when, join_id, tz)][, storm_now := storm_strength_at(tracks, when)]
  if (strength != "none" && anyNA(h$storm_now)) stop("No recorded storm wind for ", sum(is.na(h$storm_now)), " hours")
  if (strength == "date") {
    data.table::set(h, j = "zone", value = if (identical(tz, "standard")) as.character(storm_utc_offset(substr(h$join_id, 1, 2))) else rep_len(tz, nrow(h)))
    hours <- seq(min(tracks$iso_time), max(tracks$iso_time), by = "hour"); s <- data.table::data.table(when = hours, storm_now = storm_strength_at(tracks, hours))
    s <- data.table::rbindlist(lapply(unique(h[, .(zone, join_id)], by = "zone")$zone, function(z) { one <- h[zone == z]$join_id[1]
      s[, .(zone = z, date = local_date(when, rep(one, .N), if (identical(tz, "standard")) tz else z), storm_now)] }))[, .(storm_wind = max(storm_now, na.rm = TRUE)), by = .(zone, date)]
    h[s, storm_wind := i.storm_wind, on = c("zone", "date")]
  } else h[, storm_wind := storm_now]
  hit <- function(k) h$wind >= limits[k] - e & (strength == "none" | h$storm_wind >= strong[k] - e)
  h[, `:=`(a = hit(1), b = hit(2))]
  h[, .(wind_max = max(wind), hours_18 = sum(a), hours_33 = sum(b), storm_wind = if (any(a)) max(storm_wind[a]) else max(storm_wind)), by = .(join_id, date)][hours_18 > 0]
}

# Hourly wind of one storm in the districts in g (sf, lon-lat, column join_id), same wind model as step 04; hours of 17 m/s or more
storm_hourly_wind <- function(sds, id, season, g, space_res = "2.5min") {
  sf::sf_use_s2(TRUE)
  aoi <- sf::st_as_sf(sf::st_as_sfc(sf::st_bbox(g) + c(-.5, -.5, .5, .5)))
  sts <- StormR::defStormsList(sds = sds, loi = aoi, names = id, seasons = c(season, season), maxDist = 1000, verbose = 0)
  one <- StormR::getStorm(sts, id); t_obs <- StormR::getObs(one)$iso.time; check_stormr_times(t_obs, id); t_obs <- as.POSIXct(t_obs, tz = "UTC")
  r <- StormR::spatialBehaviour(sts, product = "Profiles", method = "Willoughby", asymmetry = "Chen", empiricalRMW = TRUE, spaceRes = space_res, tempRes = 60, verbose = 0)
  r <- r[[grepl("_Speed_", names(r))]]; if (terra::xmax(r) > 180) r <- terra::rotate(r)
  # One layer an hour from the first to the last observation near the area, without the last hour. The layer names are not used
  # because StormR garbles them from observation 100 onward (it removes ".00" as a pattern, so "100.33" becomes ".33").
  near <- range(StormR::getInObs(one)); when <- seq(t_obs[near[1]], t_obs[near[2]], by = "hour"); when <- when[-length(when)]
  if (length(when) != terra::nlyr(r)) stop(terra::nlyr(r), " wind layers for ", length(when), " hours")
  named <- suppressWarnings(as.numeric(sub(".*_Speed_", "", names(r)))); expected <- approx(as.numeric(t_obs), seq_along(t_obs), as.numeric(when))$y
  if (any(abs(named - expected) > .02 & expected < 99.9, na.rm = TRUE)) stop("Wind layers are not in hourly order")
  strong_wind_hours(as.matrix(exactextractr::exact_extract(r, g, "max", progress = FALSE)), g$join_id, when)
}
