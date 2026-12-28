# ============================================================
# 02c_match_schools.R -- attendance school codes -> NCES ncessch, coordinates and district, by school year.
#
# RI:  eRIDE school code = CCD state school code (seasch, last 5 digits).
# NYC: DBN dd B nnn (15K321 = district 15, Brooklyn, school 321) from the 12-digit BEDS code in
#      CCD: digits 1-2 borough county (31 M, 32 X, 33 K, 34 Q, 35 R), digits 3-4 district, last
#      three digits school number. District 75 (special education, prefix 30 75) has no borough in
#      the code, so the county of the school is used. Charter schools (digits 5-6 = 86) are not in
#      the attendance files and are left out.
# The CCD fall year of the school year is used; if the school is missing that year, its nearest
# CCD year (year_gap in the output). NYC schools not in the CCD but in the city's own school location
# files (NYC Open Data wg9x-4ke6, p6h4-mpyy) take that location and stay without an ncessch.
# Checks: names (RI), and the city file's own BEDS code and coordinates (NYC).
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(fst); library(stringdist) })
log_file <- file.path(LOG_DIR, "02c_match_schools.log"); unlink(log_file)
ccd <- fread(file.path(RAW_DIR, "ccd_directory_nyc_ri_2009_2023.csv"), colClasses = list(character = c("ncessch", "leaid", "seasch", "county_code")))
ccd[, code := sub(".*-", "", seasch)]
ccd <- ccd[is.finite(latitude) & is.finite(longitude) & latitude > 40 & latitude < 43]
b <- c(`31` = "M", `32` = "X", `33` = "K", `34` = "Q", `35` = "R"); cb <- c(`36061` = "M", `36005` = "X", `36047` = "K", `36081` = "Q", `36085` = "R")
ny <- ccd[fips == 36 & substr(code, 5, 6) != "86"]
ny[, boro := fifelse(substr(code, 1, 4) == "3075", cb[county_code], b[substr(code, 1, 2)])]
ny[, unit := paste0(substr(code, 3, 4), boro, substr(code, 10, 12))]
say("NYC CCD rows ", nrow(ny), "; rows sharing a DBN within a year: ", ny[, .N, by = .(unit, year)][N > 1, sum(N)], log = log_file)
rr <- ccd[fips == 44][, unit := code]
say("RI CCD rows ", nrow(rr), "; rows sharing a code within a year: ", rr[, .N, by = .(unit, year)][N > 1, sum(N)], log = log_file)
dir <- rbind(ny[, place := "NYC"], rr[, place := "RI"], fill = TRUE)
setorder(dir, place, unit, year, school_status); dir <- unique(dir, by = c("place", "unit", "year"))

att <- rbindlist(lapply(c("nyc", "ri"), function(p) read_fst(file.path(DERIVED_DIR, paste0("attendance_", p, ".fst")), as.data.table = TRUE)[date >= DATE_MIN]), fill = TRUE)
us <- att[, .(enr = mean(enrolled[use], na.rm = TRUE), days_used = sum(use), student_days = sum(enrolled[use]), school_name_att = if (place[1] == "RI") school_name[.N] else NA_character_,
              lea_name_att = if (place[1] == "RI") lea_name[.N] else NA_character_), by = .(place, unit, sy)]
us[, fall := sy - 1L]
m <- dir[us[, .(place, unit, sy, fall)], on = .(place, unit), allow.cartesian = TRUE][, year_gap := abs(year - fall)]
setorder(m, place, unit, sy, year_gap, na.last = TRUE); m <- unique(m, by = c("place", "unit", "sy"))
x <- merge(us, m[, .(place, unit, sy, ncessch, leaid, ccd_name = school_name, ccd_lea_name = lea_name, latitude, longitude, year_gap, school_level, school_type, zip_location)], by = c("place", "unit", "sy"), all.x = TRUE)

# city location files (reference)
g1 <- fread(file.path(RAW_DIR, "nyc_reference", "school_locations_wg9x-4ke6.csv"), colClasses = "character")
g2 <- fread(file.path(RAW_DIR, "nyc_reference", "school_locations_p6h4-mpyy.csv"), colClasses = "character", fill = TRUE)
g1 <- g1[, .(unit = trimws(system_code), beds, city_name = location_name, lat_c = as.numeric(latitude), lon_c = as.numeric(longitude))]
ll <- regmatches(g2$location_1, gregexpr("-?[0-9]+\\.[0-9]+", g2$location_1))
g2 <- g2[, .(unit = trimws(ats_system_code), beds = beds_number, city_name = location_name,
             lat_c = vapply(ll, function(v) { v <- as.numeric(v); if (length(v) > 1) v[v > 0][1] else NA_real_ }, 1), lon_c = vapply(ll, function(v) { v <- as.numeric(v); if (length(v) > 1) v[v < 0][1] else NA_real_ }, 1))]
g <- unique(rbind(g1, g2)[is.finite(lat_c) & is.finite(lon_c) & lat_c > 40 & lat_c < 41.2 & unit != ""], by = "unit")
x <- merge(x, g, by = "unit", all.x = TRUE)
x[place == "RI", `:=`(beds = NA, city_name = NA, lat_c = NA, lon_c = NA)]
x[, match := fcase(!is.na(ncessch) & year_gap == 0, "CCD same year", !is.na(ncessch), "CCD nearest year", !is.na(lat_c), "city location file only", default = "none")]
x[match == "city location file only", `:=`(latitude = lat_c, longitude = lon_c)]
hav <- function(a1, o1, a2, o2) { r <- pi / 180; h <- sin((a2 - a1) * r / 2)^2 + cos(a1 * r) * cos(a2 * r) * sin((o2 - o1) * r / 2)^2; 2 * 6371 * asin(sqrt(h)) }
x[place == "NYC" & !is.na(ncessch) & !is.na(lat_c), km_city := hav(latitude, longitude, lat_c, lon_c)]
# Bad CCD geocodes: NYC coordinates more than 3 km from the city's own location, and RI coordinates more
# than 3 km from the school's median CCD location over the years, are replaced by that reference.
x[, coord_fixed := 0L]
x[place == "NYC" & km_city > 3, `:=`(latitude = lat_c, longitude = lon_c, coord_fixed = 1L)]
med <- rr[, .(mlat = median(latitude), mlon = median(longitude)), by = unit]
x <- merge(x, med, by = "unit", all.x = TRUE)
x[place == "RI" & !is.na(ncessch) & hav(latitude, longitude, mlat, mlon) > 3, `:=`(latitude = mlat, longitude = mlon, coord_fixed = 1L)]
say("school-years whose CCD coordinates were replaced: NYC ", x[place == "NYC", sum(coord_fixed)], ", RI ", x[place == "RI", sum(coord_fixed)], log = log_file)
norm <- function(s) { s <- tolower(gsub("[^A-Za-z0-9 ]", " ", gsub(".", "", s, fixed = TRUE))); s <- gsub("\\b(school|the|elementary|middle|high|academy|charter|of|and|es|ms|hs|ps|is|jhs|sch)\\b", " ", s); s <- gsub("\\b0+(?=[1-9])", "", s, perl = TRUE); trimws(gsub("\\s+", " ", s)) }
x[, name_ref := fifelse(place == "RI", school_name_att, city_name)]
x[!is.na(ncessch) & !is.na(name_ref) & norm(name_ref) != "" & norm(ccd_name) != "", name_dist := stringdist(norm(name_ref), norm(ccd_name), method = "jw", p = 0.1)]
dby <- merge(ny[, .(unit, code)][, .(code = code[1]), by = unit], g, by = "unit")
say("NYC DBNs present both in CCD and in the city file: ", nrow(dby), "; BEDS code identical: ", dby[code == beds, .N], log = log_file)
x[, district := fifelse(place == "NYC", substr(unit, 1, 2), leaid)]
rate <- function(d) d[, .(schools = uniqueN(unit), schools_ncessch = uniqueN(unit[!is.na(ncessch)]), schools_located = uniqueN(unit[match != "none"]),
  pct_schools_ncessch = 100 * uniqueN(unit[!is.na(ncessch)]) / uniqueN(unit), pct_studentdays_ncessch = 100 * sum(student_days[!is.na(ncessch)]) / sum(student_days),
  pct_studentdays_same_year = 100 * sum(student_days[match == "CCD same year"]) / sum(student_days), pct_studentdays_located = 100 * sum(student_days[match != "none"]) / sum(student_days),
  name_dist_median = median(name_dist, na.rm = TRUE), name_dist_gt_0.3 = uniqueN(unit[which(name_dist > 0.3)]), km_city_median = median(km_city, na.rm = TRUE), km_city_gt1 = uniqueN(unit[which(km_city > 1)]))]
r <- rbind(cbind(place = "NYC", rate(x[place == "NYC"])), cbind(place = "RI", rate(x[place == "RI"])))
fwrite(r, file.path(OUT_DIR, "match_rates.csv")); print(t(r))
fwrite(x[, .(schools = .N, studentdays_pct_ncessch = 100 * sum(student_days[!is.na(ncessch)]) / sum(student_days)), by = .(place, sy)][order(place, sy)], file.path(OUT_DIR, "match_rates_by_year.csv"))
un <- x[is.na(ncessch), .(school_years = .N, sy_range = paste(range(sy), collapse = "-"), student_days = sum(student_days), name = name_ref[.N], lea = lea_name_att[.N], match = match[1]), by = .(place, unit)]
fwrite(un[order(place, -student_days)], file.path(OUT_DIR, "unmatched_schools.csv")); print(un[order(place, -student_days)], nrows = 70)
fwrite(unique(x[name_dist > 0.3, .(place, unit, name_ref, ccd_name, name_dist, km_city)], by = c("place", "unit"))[order(-name_dist)], file.path(OUT_DIR, "match_name_check.csv"))
# points: coordinates rounded to 4 decimals (about 10 m)
x[, `:=`(lat4 = round(latitude, 4), lon4 = round(longitude, 4))]
# every CCD, city-file and RI median location, so the hazard step does not depend on the attendance rows
p <- unique(rbind(dir[, .(lat4 = round(latitude, 4), lon4 = round(longitude, 4))], g[, .(lat4 = round(lat_c, 4), lon4 = round(lon_c, 4))],
                  med[, .(lat4 = round(mlat, 4), lon4 = round(mlon, 4))]))
setorder(p, lat4, lon4); p[, pid := .I]
x <- merge(x, p, by = c("lat4", "lon4"), all.x = TRUE)
fwrite(p, file.path(DERIVED_DIR, "points.csv")); write_fst(x[, !c("beds")], file.path(DERIVED_DIR, "school_year_match.fst"))
say("distinct school locations: ", nrow(p), log = log_file)
