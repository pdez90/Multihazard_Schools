# ============================================================
# 05_descriptives.R -- samples, hazard days and distinct dates, storm closures, RI missingness.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
source(file.path(HA_DIR, "R", "functions.R"))
PLS <- c("NYC", "RI"); S <- setNames(lapply(PLS, function(p) load_panel("school", p)), PLS)
smry <- function(d, level) d[main == TRUE, .(units = uniqueN(unit), dates = uniqueN(date), unit_days = .N, student_days = sum(enrolled), absence_rate = 100 * sum(absent) / sum(enrolled)), by = .(place, sy)][, level := level][]
smp <- rbindlist(lapply(PLS, function(p) rbind(smry(S[[p]], "school"), smry(load_panel("district", p), "district"))))
ms <- rbindlist(lapply(PLS, function(p) S[[p]][main == TRUE & date >= MAIN_START & date <= MAIN_END, .(place = p, sy = 0L, units = uniqueN(unit), dates = uniqueN(date), unit_days = .N, student_days = sum(enrolled), absence_rate = 100 * sum(absent) / sum(enrolled), level = "school")]))
ms2 <- rbindlist(lapply(PLS, function(p) load_panel("district", p)[main == TRUE & date >= MAIN_START & date <= MAIN_END, .(place = p, sy = 0L, units = uniqueN(unit), dates = uniqueN(date), unit_days = .N, student_days = sum(enrolled), absence_rate = 100 * sum(absent) / sum(enrolled), level = "district")]))
smp <- rbind(smp, ms, ms2); smp[, period := fifelse(sy == 0, "main period 2010 to 13 Mar 2020", paste0(sy - 1, "-", sy))]; fwrite(smp[order(place, level, sy)], file.path(OUT_DIR, "sample_sizes.csv"))

# ---- distinct dates per hazard, pair, triple and count
vs <- c("heat", "heat90", "smoke", "smoke5", "ozone", "storm", "heat_smoke", "heat_ozone", "smoke_ozone", "heat_smoke_ozone", paste0("t_", TYPES), "exactly_1", "atleast_2", "any_hazard", "pm35", "pm15")
dd <- function(d, period) rbindlist(lapply(vs, function(v) { z <- d[, .(e = sum(get(v), na.rm = TRUE), n = .N), by = date][e > 0][order(date)]
  data.table(place = d$place[1], period = period, exposure = v, school_days = sum(z$e), distinct_dates = nrow(z), dates_10pct = z[e / n >= 0.1, .N], dates_50pct = z[e / n >= 0.5, .N], dates = paste(paste0(z$date, " (", round(100 * z$e / z$n), "%)"), collapse = "; ")) }))
main <- lapply(S, main_sample)
D <- rbindlist(c(lapply(PLS, function(p) dd(main[[p]], "main")), list(dd(S$RI[main == TRUE & date >= RI_POST[1] & date <= RI_POST[2]], "RI post-pandemic"), dd(S$NYC[main == TRUE & sy == 2021], "NYC 2020-21"), dd(S$RI[use == TRUE & date >= MAIN_START & date <= MAIN_END], "RI all reported"))))
fwrite(D, file.path(OUT_DIR, "distinct_dates.csv")); print(D[, !"dates"], nrows = 200)
fwrite(rbindlist(main, fill = TRUE)[, lapply(.SD, sum), by = .(place, sy, mon), .SDcols = c(HAZARDS, "heat90", "smoke5")][order(place, sy, mon)], file.path(OUT_DIR, "hazard_schooldays_by_month.csv"))

# ---- storm days of the district polygons and weekday closures around them
geo <- fst::read_fst(file.path(DERIVED_DIR, "national_district_day_subset.fst"), as.data.table = TRUE)[tc_storm_or_hurricane == 1, .(districts = .N), by = .(place = fifelse(substr(join_id, 1, 2) == "36", "NYC", "RI"), date = as.IDate(date))]
cal <- rbindlist(lapply(PLS, function(p) fread(file.path(OUT_DIR, paste0("calendar_", tolower(p), ".csv")))[, `:=`(place = p, date = as.IDate(date))]))
geo <- merge(geo, cal[, .(place, date, listed, usable, offday)], by = c("place", "date"), all.x = TRUE)
geo[, status := fcase(wday(date) %in% c(1, 7), "weekend", is.na(usable) & month(date) %in% 7:8, "summer", is.na(usable) | offday == 1, "weekday, schools closed or no data", default = "school day")]
fwrite(geo[order(place, date)], file.path(OUT_DIR, "storm_days_and_closures.csv")); print(geo[order(place, date)], nrows = 200)
cl <- cal[, .(date = date[offday == 0]), by = place]; wk <- CJ(place = PLS, date = seq(MAIN_START, DATE_MAX, by = 1L))[!wday(date) %in% c(1, 7) & !month(date) %in% 7:8]
wk <- wk[!cl, on = .(place, date)]; storm_near <- function(p, d) any(abs(as.integer(geo[place == p, date] - d)) <= 5)
wk[, near_storm := mapply(storm_near, place, date)]; fwrite(wk[near_storm == TRUE], file.path(OUT_DIR, "closures_within_5_days_of_storms.csv")); print(wk[near_storm == TRUE], nrows = 100)

# ---- RI reporting
R <- S$RI[, nr := 100 * as.integer(!use)]
R[, haz := fifelse(any_hazard == 1, "hazard day", "no hazard")]
g <- function(by) R[, .(school_days_listed = .N, pct_usable = 100 * mean(use), pct_NR = 100 * mean(status == "NR"), pct_unusable_zero_or_error = 100 * mean(!use & status == "reported")), by = by]
rr <- rbind(cbind(by = "school year", g("sy")[, .(level = as.character(sy), school_days_listed, pct_usable, pct_NR, pct_unusable_zero_or_error)]), cbind(by = "month", g("mon")[, .(level = as.character(mon), school_days_listed, pct_usable, pct_NR, pct_unusable_zero_or_error)]),
            cbind(by = "hazard status", g("haz")[, .(level = haz, school_days_listed, pct_usable, pct_NR, pct_unusable_zero_or_error)]))
for (h in c(HAZARDS, "atleast_2")) rr <- rbind(rr, cbind(by = h, g(h)[, .(level = as.character(get(h)), school_days_listed, pct_usable, pct_NR, pct_unusable_zero_or_error)]))
ln <- unique(fst::read_fst(file.path(DERIVED_DIR, "attendance_ri.fst"), columns = c("unit", "lea_name"), as.data.table = TRUE), by = "unit"); R <- merge(R, ln, by = "unit")
rr <- rbind(rr, cbind(by = "district", R[, .(school_days_listed = .N, pct_usable = 100 * mean(use), pct_NR = 100 * mean(status == "NR"), pct_unusable_zero_or_error = 100 * mean(!use & status == "reported")), by = .(level = lea_name)]))
fwrite(rr, file.path(OUT_DIR, "ri_reporting.csv")); print(rr[by != "district"], nrows = 100); print(rr[by == "district"][order(pct_usable)], nrows = 90)
fwrite(R[, .(pct_usable = 100 * mean(use), schools = uniqueN(unit)), by = .(lea_name, sy)][order(lea_name, sy)], file.path(OUT_DIR, "ri_reporting_by_district_year.csv"))
mn <- R[, .(share80 = 100 * mean(main)), by = sy]; print(mn[order(sy)])
# does a hazard day predict missing data? linear probability model with the main fixed effects
R[, one := 1]; mis <- list()
for (per in c("main", "post")) { q <- if (per == "main") R[date <= MAIN_END] else R[date >= RI_POST[1]]; q <- copy(q)[, rate := nr]
  for (x in c(HAZARDS, "any_hazard", "atleast_2")) mis[[length(mis) + 1]] <- fit(q, x, meta = list(period = per, model = "one at a time"), w = "one")
  mis[[length(mis) + 1]] <- fit(q, HAZARDS, meta = list(period = per, model = "together"), w = "one") }
mis <- rbindlist(mis); fwrite(mis, file.path(OUT_DIR, "ri_missing_on_hazards.csv")); print(mis[, .(period, model, term, estimate, ci_low, ci_high, p, n_dates, flag)])
