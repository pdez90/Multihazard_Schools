# 02b_burn_zones.R -- school days with a wildfire disaster burn zone nearby (Wilner et al., 2000-2025).
# A school-day counts if a burn zone lies within 1, 5 or 10 km between ignition and containment.
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R")); suppressMessages(library(sf))
z <- st_read(file.path(RAW_DIR, "wfbz_disasters_2000-2025.geojson"), quiet = TRUE, query = "SELECT wildfire_id, wildfire_year, wildfire_states, wildfire_complex_names, wildfire_ignition_date, wildfire_containment_date FROM wfbz WHERE wildfire_year >= 2022 AND (wildfire_states LIKE '%CO%' OR wildfire_states LIKE '%WY%' OR wildfire_states LIKE '%UT%' OR wildfire_states LIKE '%NM%')")
pts <- rbindlist(lapply(list.files(file.path(RAW_DIR, "ccd"), full.names = TRUE), fread, colClasses = list(character = "ncessch")), fill = TRUE)[order(-year)]
pts <- unique(pts, by = "ncessch")[!is.na(latitude) & latitude > 36.9 & latitude < 41.1 & longitude < -102 & longitude > -109.1]
sf_use_s2(FALSE); P <- st_transform(st_as_sf(pts, coords = c("longitude", "latitude"), crs = 4269), 5070); Z <- st_make_valid(st_transform(z, 5070))
D <- matrix(as.numeric(st_distance(P, Z)), nrow(P)); Z <- st_drop_geometry(Z); setDT(Z)
o <- rbindlist(lapply(which(apply(D, 2, min) <= 10000), function(j) data.table(ncessch = pts$ncessch, d = D[, j], fire = Z$wildfire_complex_names[j], start = as.Date(Z$wildfire_ignition_date[j]), end = as.Date(Z$wildfire_containment_date[j]))[d <= 10000]))
o[is.na(end), end := start + 14]
cat("fires within 10 km of a school, 2022-2025:\n"); print(o[, .(schools10 = .N, schools5 = sum(d <= 5000), schools1 = sum(d <= 1000), start = start[1], end = end[1]), by = fire])
days <- o[, .(date = seq(start, end, by = "day")), by = .(ncessch, d, fire)]
sd <- days[, .(burn1 = as.integer(any(d <= 1000)), burn5 = as.integer(any(d <= 5000)), burn10 = 1L), by = .(ncessch, date)]
r <- rbindlist(lapply(SCHOOL_YEARS, function(s) sd[date >= window_dates(s)[1] & date <= tail(window_dates(s), 1), .(sy = s, burn1 = sum(burn1), burn5 = sum(burn5), burn10 = sum(burn10)), by = ncessch]))
print(r[, .(schools_1km = sum(burn1 > 0), schools_5km = sum(burn5 > 0), schools_10km = sum(burn10 > 0), days10 = sum(burn10)), by = sy])
fwrite(r, file.path(DER_DIR, "school_year_burn.csv"))
