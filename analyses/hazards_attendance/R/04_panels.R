# ============================================================
# 04_panels.R -- school-day and district-day panels: attendance + hazards + controls.
#   data/derived/panel_school_<nyc|ri>.fst, panel_district_<nyc|ri>.fst (panel_date_<nyc|ri>.fst is made by step 06)
# Hazards at the school point (same definitions as the Colorado campus files):
#   heat   PRISM tmax at or above both the point's own May-Sep 2010-2014 95th percentile and 90 F
#   heat90 tmax >= 90 F;  smoke  smoke PM2.5 > 0;  smoke5  > 5 ug/m3;  ozone  MDA8 >= 70 ppb
#   storm  tropical storm or hurricane day of the district polygon containing the school (district based)
# Lags and leads count SCHOOL days (days when at least half of the city's or state's schools
# have usable data), within the same school year.
# District hazards: enrollment-weighted means of the school-point values (weights = each school's
# mean enrollment that school year); flags recomputed from the means, heat with the district's own
# 95th percentile. NYC districts: the 32 community school districts from the DBN (Districts 75 and
# 79 have no geographic area and are left out). RI: the school's LEA.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
suppressPackageStartupMessages(library(fst))
log_file <- file.path(LOG_DIR, "04_panels.log"); unlink(log_file)
PT <- file.path(DERIVED_DIR, "points"); rd <- function(p) prism_day(readRDS(file.path(PT, paste0(p, ".rds"))), p)
all_dates <- seq(DATE_MIN, DATE_MAX, by = 1L)
M <- list(tmax = rd("tmax"), tmin = rd("tmin"), ppt = rd("ppt"), smoke_pm = rd("smoke"), o3 = rd("ozone"), storm = rd("geo"), pm = rd("ushigh"), pm_ghap = rd("ghap"))
for (k in names(M)) { d <- as.IDate(colnames(M[[k]])); stopifnot(!anyDuplicated(d)); if (length(d) != length(all_dates)) { z <- matrix(NA_real_, nrow(M[[k]]), length(all_dates)); z[, match(d, all_dates)] <- M[[k]]; M[[k]] <- z } }
base_col <- which(year(all_dates) %in% 2010:2014 & month(all_dates) %in% 5:9)
p95 <- apply(M$tmax[, base_col], 1, quantile, 0.95, na.rm = TRUE)
pdist <- fread(file.path(DERIVED_DIR, "point_district.csv"), colClasses = list(character = "join_id"))

# snowfall (mm): mean of Central Park, LaGuardia and JFK for NYC; Providence for RI
gh <- function(s) { x <- fread(file.path(RAW_DIR, "ghcn", paste0(s, ".csv")), select = c("DATE", "SNOW", "SNWD")); x[, date := as.IDate(DATE)][date >= DATE_MIN - 3 & date <= DATE_MAX, .(date, snow = as.numeric(SNOW), st = s)] }
snow <- rbind(rbindlist(lapply(c("USW00094728", "USW00014732", "USW00094789"), gh))[, .(snow = mean(snow, na.rm = TRUE), place = "NYC"), by = date], gh("USW00014765")[, .(date, snow, place = "RI")])
snow <- merge(CJ(place = c("NYC", "RI"), date = seq(DATE_MIN - 3L, DATE_MAX, by = 1L)), snow, by = c("place", "date"), all.x = TRUE)
say("snowfall days missing, set to 0: ", paste(snow[is.na(snow), .N, by = place][, paste(place, N)], collapse = "; "), log = log_file)
snow[is.na(snow), snow := 0]; setorder(snow, place, date); snow[, snow_prev := shift(snow, fill = 0), by = place]

cal_vars <- function(cal, place) {        # cal: one row per date with offday; returns school-day calendar
  # days since opening and days remaining come from step 02f, which also holds September to December 2009, so 4 January 2010 is known to follow a break
  ps <- fread(file.path(DERIVED_DIR, "school_positions.csv"))[, date := as.IDate(date)]; pl_ <- place; ps <- ps[ps[["place"]] == pl_]; s <- cal[offday == 0 & usable > 0 & !wday(date) %in% c(1, 7), .(sy, date)]; s <- rbind(ps[date < DATE_MIN, .(sy, date)], s)[order(date)]; s[, `:=`(k = seq_len(.N), n = .N), by = sy]; s[ps, `:=`(days_since = i.days_since, days_rem = i.days_rem), on = "date"]; stopifnot(!anyNA(s$days_since))
  bd <- function(a, b) { v <- seq(a, b, by = 1L); sum(!wday(v) %in% c(1, 7)) - 2L }   # weekdays strictly between two school days
  s[, gap_after := c(mapply(bd, date[-.N], date[-1]), 0L), by = sy]; s[, gap_before := shift(gap_after, fill = 0L), by = sy]
  s[, `:=`(pre_break = as.integer(gap_after > 0), post_break = as.integer(gap_before > 0), first_week = as.integer(days_since < 5),
           late_june = as.integer(month(date) == 6 & mday(date) >= 17), dow = wday(date), mon = month(date), week = as.integer(date - as.IDate("2010-01-04")) %/% 7L)]
  s[, place := place]; s[, c("days_since", "days_rem") := NULL]
  stopifnot(s[, all(k == seq_len(.N)), by = sy]$V1, s[, sum(first_week) %in% c(0L, 5L), by = sy]$V1, all(month(s[first_week == 1, date]) %in% 8:9), all(s$dow %in% 2:6))   # added after the first-week error
  s[date >= DATE_MIN][]
}
flags <- function(x) {
  x[, `:=`(heat90 = as.integer(tmax * 1.8 + 32 >= HEAT_F), smoke = as.integer(smoke_pm > 0), smoke5 = as.integer(smoke_pm > SMOKE_HI), ozone = as.integer(o3 >= OZONE_PPB),
           pm35 = as.integer(pm > PM_EPA), pm15 = as.integer(pm > PM_WHO), pm35_ghap = as.integer(pm_ghap > PM_EPA), pm15_ghap = as.integer(pm_ghap > PM_WHO), cold = pmax(0, -tmin))]
  x[, heat := as.integer(tmax >= p95 & heat90 == 1L)]
  x[, n_haz := heat + smoke + ozone + storm]
  x[, `:=`(exactly_1 = as.integer(n_haz == 1), atleast_2 = as.integer(n_haz >= 2), any_hazard = as.integer(n_haz >= 1))]
  x[, type := fcase(storm == 1L, "storm", is.na(heat + smoke + ozone + storm), NA_character_,   # a missing hazard gives no type
                    heat + smoke + ozone == 0L, "none", heat == 1L & smoke + ozone == 0L, "heat_only", smoke == 1L & heat + ozone == 0L, "smoke_only",
                    ozone == 1L & heat + smoke == 0L, "ozone_only", heat == 1L & ozone == 1L & smoke == 0L, "heat_ozone", heat == 1L & smoke == 1L & ozone == 0L, "heat_smoke",
                    smoke == 1L & ozone == 1L & heat == 0L, "smoke_ozone", heat == 1L & smoke == 1L & ozone == 1L, "heat_smoke_ozone", default = NA_character_)]
  x[, `:=`(heat_smoke = heat * smoke, heat_ozone = heat * ozone, smoke_ozone = smoke * ozone, heat_smoke_ozone = heat * smoke * ozone)][]
}
LV <- c("heat", "smoke", "ozone", "storm", "any_hazard", "atleast_2")
# hazards for every id and school day, with lags 0-3 and the number of hazard days 5 to 10 school days ahead
expand <- function(H, cal) {               # H: id, date, values and flags on ALL school days of cal
  setorder(H, id, sy, k); stopifnot(H[, !is.unsorted(date, strictly = TRUE), by = .(id, sy)]$V1)
  for (v in LV) { for (l in 1:3) H[, (paste0(v, "_l", l)) := shift(get(v), l), by = .(id, sy)]
    H[, (paste0(v, "_f5_10")) := Reduce(`+`, lapply(5:10, function(j) shift(get(v), -j))), by = .(id, sy)] }
  H[]
}
geti <- function(rows, cols) { v <- lapply(M, function(m) m[cbind(rows, cols)]); as.data.table(v) }
m <- read_fst(file.path(DERIVED_DIR, "school_year_match.fst"), as.data.table = TRUE)
dates_tab <- list(); cmp <- list()
for (pl in c("NYC", "RI")) {
  A <- read_fst(file.path(DERIVED_DIR, paste0("attendance_", tolower(pl), ".fst")), as.data.table = TRUE)[date >= DATE_MIN & date <= DATE_MAX]
  cal <- cal_vars(fread(file.path(OUT_DIR, paste0("calendar_", tolower(pl), ".csv")))[, date := as.IDate(date)][date >= DATE_MIN & date <= DATE_MAX], pl)
  mm <- m[place == pl & !is.na(pid), .(unit, sy, pid, ncessch, leaid, district, school_level)]
  A <- merge(A[date %in% cal$date], mm, by = c("unit", "sy"))
  A <- A[dup_drop == 0]
  # ---- school-point hazards on every school day
  ps <- unique(A[, .(pid, sy)]); H <- merge(ps, cal[, .(sy, k, date)], by = "sy", allow.cartesian = TRUE)
  H <- cbind(H, geti(H$pid, match(H$date, all_dates))); H[, p95 := p95[pid]]; setnames(H, "pid", "id"); flags(H); H <- expand(H, cal)
  setnames(H, "id", "pid")
  S <- merge(A[, .(unit, sy, date, enrolled, absent, released, status, use, jump, level = if (pl == "RI") level else NA_character_, pid, ncessch, leaid, district)], H[, !c("k")], by = c("pid", "sy", "date"))
  S <- merge(S, cal, by = c("sy", "date")); S <- merge(S, snow[place == pl, .(date, snow, snow_prev)], by = "date")
  S[use == TRUE, rate := 100 * absent / enrolled]
  if (pl == "RI") {
    S[, `:=`(rep_month = mean(use)), by = .(unit, sy, mon)]; S[, main := use & rep_month >= RI_MIN_REPORT]
  } else S[, main := use]
  S[, place := pl]
  write_fst(S, file.path(DERIVED_DIR, paste0("panel_school_", tolower(pl), ".fst")), compress = 60)
  say(pl, " school-day panel: ", nrow(S), " rows, ", uniqueN(S$unit), " schools, ", uniqueN(S$date), " dates; main ", S[main == TRUE, .N], log = log_file)
  # ---- district hazards from the school points
  if (pl == "NYC") S <- S[as.integer(district) <= 32]
  W <- S[use == TRUE, .(w = mean(enrolled)), by = .(district, sy, unit, pid)]
  dh <- rbindlist(lapply(split(W, by = c("district", "sy")), function(w) {
    cc <- which(year(all_dates) + (month(all_dates) >= 7) == w$sy[1]); z <- lapply(M, function(x) as.vector(crossprod(x[w$pid, cc, drop = FALSE], w$w)) / sum(w$w))
    data.table(district = w$district[1], sy = w$sy[1], date = all_dates[cc], as.data.table(z)) }))
  # heat baseline: the district's schools over all years (mean enrollment as weight), so districts whose
  # schools opened after 2014 also have a May-Sep 2010-2014 baseline at their locations
  b <- W[, .(w = mean(w)), by = .(district, pid)][, .(p95 = quantile(as.vector(crossprod(M$tmax[pid, base_col, drop = FALSE], w)) / sum(w), 0.95, na.rm = TRUE)), by = district]
  dh <- merge(dh, b, by = "district", all.x = TRUE); dh[, storm := as.integer(storm >= 0.5)]; flags(dh)
  D <- dh[date %in% cal$date]; D <- merge(D, cal[, .(date, k)], by = "date"); setnames(D, "district", "id"); D <- expand(D, cal); setnames(D, "id", "district")
  Y <- S[main == TRUE, .(enrolled = sum(enrolled), absent = sum(absent), n_schools = .N), by = .(district, sy, date)]
  Y[, rate := 100 * absent / enrolled]
  # a district-day counts when the schools with data hold at least 80% of the district's main-sample enrollment
  Y <- merge(Y, S[main == TRUE, .(e = mean(enrolled)), by = .(district, sy, unit)][, .(full = sum(e)), by = .(district, sy)], by = c("district", "sy")); Y[, cover := enrolled / full]
  Y[, main := cover >= 0.8]
  D <- merge(D[, !c("k")], Y, by = c("district", "sy", "date")); D <- merge(D, cal, by = c("sy", "date")); D <- merge(D, snow[place == pl, .(date, snow, snow_prev)], by = "date"); D[, `:=`(unit = district, place = pl)]
  write_fst(D, file.path(DERIVED_DIR, paste0("panel_district_", tolower(pl), ".fst")), compress = 60)
  say(pl, " district-day panel: ", nrow(D), " rows, ", uniqueN(D$unit), " districts; main ", D[main == TRUE, .N], log = log_file)
  # ---- (a) point-based vs (b) national district-day file
  nd <- read_fst(file.path(DERIVED_DIR, "national_district_day_subset.fst"), as.data.table = TRUE)[, date := as.IDate(date)]
  setnames(nd, c("heat_eh_paper", "smoke_gt0", "ozone_ge140_ugm3", "tc_storm_or_hurricane"), paste0("n_", HAZARDS))
  if (pl == "NYC") {   # citywide: enrollment-weighted over the 32 districts, compared with the one city polygon
    cw <- S[use == TRUE, .(w = mean(enrolled)), by = .(sy, unit, pid)]
    cx <- rbindlist(lapply(split(cw, by = "sy"), function(w) { cc <- which(year(all_dates) + (month(all_dates) >= 7) == w$sy[1]); data.table(district = "3620580", sy = w$sy[1], date = all_dates[cc], as.data.table(lapply(M, function(x) as.vector(crossprod(x[w$pid, cc, drop = FALSE], w$w)) / sum(w$w)))) }))
    cx[, p95 := quantile(tmax[year(date) %in% 2010:2014 & month(date) %in% 5:9], 0.95, na.rm = TRUE)][, storm := as.integer(storm >= 0.5)]; flags(cx); E <- cx
  } else E <- dh
  E <- merge(E[date %in% cal$date], nd[, c("join_id", "date", paste0("n_", HAZARDS)), with = FALSE], by.x = c("district", "date"), by.y = c("join_id", "date"))
  cmp[[pl]] <- rbindlist(lapply(HAZARDS, function(h) { a <- E[[h]]; bb <- E[[paste0("n_", h)]]; ok <- !is.na(a) & !is.na(bb); a <- a[ok]; bb <- bb[ok]; po <- mean(a == bb); pe <- mean(a) * mean(bb) + (1 - mean(a)) * (1 - mean(bb))
    data.table(place = pl, districts = uniqueN(E$district), hazard = h, district_schooldays = length(a), days_points = sum(a), days_national = sum(bb), both = sum(a & bb), pct_agree = 100 * po, kappa = (po - pe) / (1 - pe)) }))
}
cmp <- rbindlist(cmp); fwrite(cmp, file.path(OUT_DIR, "district_points_vs_national.csv")); print(cmp)
