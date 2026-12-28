# ============================================================
# 21_replication_sample.R -- REPLICATION. School-day file for the design of Lim et al. 2026, 2011-12 to 2018-19.
#   rows      every row of the NYC files with a usable count (enrollment > 0, absent <= enrollment, not every student absent or released); weekends
#             left out; days on which fewer than half of the schools report are kept and marked `holiday` (the paper adjusts for a "school
#             holiday" that it does not define)
#   level     grades with enrollment in that year's demographic snapshot: only K-5 = elementary, only 6-8 = middle, only 9-12 = high; others out.
#             No snapshot covers 2012-13: 2011-12 is used, or 2013-14 for schools without one.
#   outcome   y_rec = students recorded absent;  y_np = enrolled - present, which is the paper's enrolled x (1 - attendance rate) if the
#             attendance rate is present / enrolled. The two differ by students marked "released", mostly on the last days of June.
#   smoke     Childs et al. tract file (2006-2020), at the school's tract (s_tract); our 10 km cell value (s_cell)
#   weather   mean of hourly temperature and relative humidity (from dew point) at the nearest of JFK, LaGuardia and Central Park, local day
#   calendar  days_rem = instructional days left in the school year (0 = last day); days_since = instructional days since the first
# Output: data/derived/replication_sample.fst; output/replication_sample_check.csv (against the paper's Table 1)
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R")); source(file.path(HA_DIR, "R", "functions.R")); suppressPackageStartupMessages(library(sf))
D <- file.path(RAW_DIR, "replication"); n <- function(v) suppressWarnings(as.numeric(gsub("[^0-9.]", "", v)))
x <- read_fst(file.path(DERIVED_DIR, "attendance_nyc.fst"), as.data.table = TRUE)[sy %in% 2012:2019 & status == "reported" & dup_drop == 0 & enr0 == 0 & abs_gt_enr == 0 & all_abs == 0 & all_rel == 0 & weekend == 0]
G <- paste0("g", 0:12); a <- fread(file.path(D, "snapshot_ihfw-zy9j.csv"), colClasses = "character"); a <- a[, c(list(unit = trimws(dbn), sy = as.integer(substr(schoolyear, 5, 8))), lapply(.SD, n)), .SDcols = c("k", paste0("grade", 1:12))]
r <- function(i) { z <- fread(file.path(D, paste0("snapshot_", i, ".csv")), colClasses = "character"); z[, c(list(unit = trimws(dbn), sy = as.integer(substr(year, 1, 4)) + 1L), lapply(.SD, n)), .SDcols = c("grade_k", paste0("grade_", 1:12))] }
b <- r("s52a-8aq6"); cc <- r("45j8-f6um"); for (z in list(a, b, cc)) setnames(z, 3:15, G); s <- rbind(a[sy == 2012], b, cc[sy == 2019]); for (g in G) s[is.na(get(g)), (g) := 0]
s[, span := paste0(ifelse(g0 + g1 + g2 + g3 + g4 + g5 > 0, "E", ""), ifelse(g6 + g7 + g8 > 0, "M", ""), ifelse(g9 + g10 + g11 + g12 > 0, "H", ""))]; s <- s[, .(unit, sy, span)]
s <- rbind(s, copy(s[sy == 2012])[, sy := 2013L]); s <- rbind(s, copy(s[sy == 2014 & !unit %in% s[sy == 2013, unit]])[, sy := 2013L]); x[s, span := i.span, on = .(unit, sy)]
cat("school-days without a snapshot:", x[is.na(span), .N], "of", nrow(x), "\n"); N0 <- x[, .(schools = uniqueN(unit), rows = .N)]
x <- x[span %in% c("E", "M", "H")]; x[, level := c(E = "elementary", M = "middle", H = "high")[span]]
M <- unique(read_fst(file.path(DERIVED_DIR, "school_year_match.fst"), as.data.table = TRUE)[place == "NYC" & !is.na(pid), .(unit, sy, pid)]); x[M, pid := i.pid, on = .(unit, sy)]; cat("rows without a location:", x[is.na(pid), .N], "\n"); nl <- x[is.na(pid), .N]; x <- x[!is.na(pid)]
P <- fread(file.path(DERIVED_DIR, "points.csv")); lat <- grep("^lat", names(P), value = TRUE)[1]; lon <- grep("^lon", names(P), value = TRUE)[1]; P <- P[pid %in% x$pid]; pt <- st_as_sf(data.frame(pid = P$pid, lon = P[[lon]], lat = P[[lat]]), coords = c("lon", "lat"), crs = 4326)
td <- file.path(D, "tiger"); if (!dir.exists(td)) unzip(file.path(D, "tl_2019_36_tract.zip"), exdir = td); tr <- st_transform(st_read(file.path(td, "tl_2019_36_tract.shp"), quiet = TRUE), 4326); tr <- tr[paste0(tr$STATEFP, tr$COUNTYFP) %in% NYC_COUNTIES, ]
P[, GEOID := tr$GEOID[st_nearest_feature(st_transform(pt, 32118), st_transform(tr, 32118))]]; cat("points outside every tract, given the nearest:", sum(lengths(st_intersects(pt, tr)) == 0), "\n")
stn <- st_as_sf(data.frame(st = c("JFK", "LGA", "NYC"), lon = c(-73.7639, -73.8803, -73.9692), lat = c(40.6386, 40.7794, 40.7790)), coords = c("lon", "lat"), crs = 4326); P[, st := stn$st[st_nearest_feature(pt, stn)]]
x[P, `:=`(GEOID = i.GEOID, st = i.st), on = "pid"]
# --- smoke
f <- file.path(DERIVED_DIR, "replication_tract_smoke_nyc.csv"); if (!file.exists(f)) { rf <- unzip(file.path(D, "childs_tract_smoke.zip"), files = "smokePM2pt5_predictions_daily_tract_20060101-20201231.rds", exdir = D); q <- as.data.table(readRDS(rf)); q <- q[substr(GEOID, 1, 5) %in% NYC_COUNTIES]; fwrite(q[, .(GEOID, date = format(as.Date(date)), smoke = smokePM_pred)], f); rm(q) }
q <- fread(f, colClasses = c(GEOID = "character"))[, date := as.IDate(date)]; x[, s_tract := 0]; x[q, s_tract := i.smoke, on = .(GEOID, date)]
sm <- readRDS(file.path(DERIVED_DIR, "points", "smoke.rds")); x[, s_cell := sm[cbind(pid, match(date, as.IDate(colnames(sm))))]]
# --- weather
W <- rbindlist(lapply(list.files(D, "^hourly_", full.names = TRUE), function(k) fread(k, colClasses = "character", select = c("DATE", "REPORT_TYPE", "TMP", "DEW"))[, st := substr(basename(k), 8, 10)]))[trimws(REPORT_TYPE) %in% c("FM-15")]
v <- function(z) { u <- as.numeric(sub(",.*", "", z)) / 10; u[u > 900 | sub(".*,", "", z) %in% c("2", "3", "6", "7")] <- NA; u }
W[, `:=`(t = v(TMP), d = v(DEW), loc = as.POSIXct(DATE, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"))]; W[, date := as.IDate(format(loc, "%Y-%m-%d", tz = "America/New_York"))]; W[, rh := pmin(100, 100 * exp(17.625 * d / (243.04 + d) - 17.625 * t / (243.04 + t)))]
W <- W[, .(temp = mean(t, na.rm = TRUE), rh = mean(rh, na.rm = TRUE), hours = sum(!is.na(t) & !is.na(rh))), by = .(st, date)]; ct <- W[hours >= 18, .(temp = mean(temp), rh = mean(rh)), by = date]; W <- W[hours >= 18]
x[W, `:=`(temp = i.temp, rh = i.rh), on = .(st, date)]; miss <- x[is.na(temp) | is.na(rh), .N]; x[ct, `:=`(temp = fifelse(is.na(temp), i.temp, temp), rh = fifelse(is.na(rh), i.rh, rh)), on = "date"]; cat("rows whose nearest station had under 18 hours, given the city mean:", miss, "; still missing:", x[is.na(temp) | is.na(rh), .N], "\n")
# --- calendar and our own covariates
cal <- fread(file.path(OUT_DIR, "calendar_nyc.csv"))[, date := as.IDate(date)][sy %in% 2012:2019 & offday == 0 & usable > 0 & !wday(date) %in% c(1, 7)][order(date)]; cal[, `:=`(days_since = seq_len(.N) - 1L, days_rem = .N - seq_len(.N)), by = sy]
x[cal, `:=`(days_since = i.days_since, days_rem = i.days_rem), on = "date"]; x[, holiday := as.integer(is.na(days_rem))]
L <- load_panel("school", "NYC")[sy %in% 2012:2019]; DD <- unique(L[, .(date, snow, snow_prev, pre_break, post_break, first_week, late_june)]); x <- merge(x, DD, by = "date", all.x = TRUE); x[L, `:=`(tmin = i.tmin, tmax = i.tmax, ppt = i.ppt, main = i.main, o3 = i.o3, pm = i.pm), on = .(unit, date)]
x[, `:=`(y_rec = absent, y_np = enrolled - present, mon = month(date), dow = wday(date), week = as.integer(date - as.IDate("2010-01-04")) %/% 7L)]
x <- x[, .(unit, pid, GEOID, st, borough = substr(unit, 3, 3), level, date, sy, mon, dow, week, enrolled, present, y_rec, y_np, released, zero_abs, s_tract, s_cell, temp, rh, holiday, days_since, days_rem, snow, snow_prev, pre_break, post_break, first_week, late_june, tmin, tmax, ppt, main, o3, pm)][order(unit, date)]
write_fst(x, file.path(DERIVED_DIR, "replication_sample.fst"), compress = 80); options(width = 200)
att <- function(z) z[, .(schools = uniqueN(unit), school_days = .N, mean_enrollment = mean(enrolled), attendance_recorded_absent = 100 - mean(100 * y_rec / enrolled), attendance_present_over_enrolled = mean(100 * present / enrolled), temp = mean(temp, na.rm = TRUE), temp_sd = sd(temp, na.rm = TRUE), rh = mean(rh, na.rm = TRUE), rh_sd = sd(rh, na.rm = TRUE), pct_smoke_days = 100 * mean(s_tract > 0), smoke_on_smoke_days = mean(s_tract[s_tract > 0]), smoke_dates = uniqueN(date[s_tract > 0]))]
B <- rbind(cbind(group = "all", att(x)), rbindlist(lapply(c("X", "K", "M", "Q", "R"), function(k) cbind(group = k, att(x[borough == k])))), rbindlist(lapply(unique(x$level), function(k) cbind(group = k, att(x[level == k]))))); fwrite(B, file.path(OUT_DIR, "replication_sample_check.csv")); print(N0); print(B)
print(x[s_tract > 0 | s_cell > 0, .(rows = .N, both = sum(s_tract > 0 & s_cell > 0), tract_only = sum(s_tract > 0 & s_cell == 0), cell_only = sum(s_tract == 0 & s_cell > 0), r = cor(s_tract, s_cell))]); print(x[, .(cell_dates = uniqueN(date[s_cell > 0]), tract_dates = uniqueN(date[s_tract > 0]))]); print(x[days_rem <= 12, .(recorded = 100 * sum(y_rec) / sum(enrolled), not_present = 100 * sum(y_np) / sum(enrolled), schools_per_day = .N / 8), by = days_rem][order(days_rem)])
