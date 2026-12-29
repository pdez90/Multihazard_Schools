# 26: how the choices in the storm day rule change the results
#
# The variable counts cyclone-associated strong-wind days: dates when modelled wind of at least 18 m/s from a tracked cyclone touched
# any part of the district. This compares, for the lower 48 states:
#   strength  the storm's recorded maximum reaches the threshold in the same hour, at some hour of the same date, or is not checked
#   dates     the clock time of each district, or one standard-time offset per state
#   limits    18 and 33 m/s, or the official 34 and 64 knots (17.49 and 32.92 m/s)
#   status    every tracked cyclone, or only hours when IBTrACS gives a tropical or subtropical status
# and shows how the counts and the storm, 2+ and 3+ day trends move, and how many days come from post-tropical storms.
#
# Output: output/revision/storm_rule_checks/*.csv.   Run from the repository root after step 08:  Rscript R/26_storm_rule_checks.R

source(here::here("R", "00_config.R")); source(here::here("R", "storm_helpers.R")); source(here::here("R", "model_helpers.R"))
suppressPackageStartupMessages({ library(data.table); library(fst); library(fixest) })
out <- here::here("output", "revision", "storm_rule_checks"); dir.create(out, recursive = TRUE, showWarnings = FALSE)
OUTSIDE <- c("02", "15", "60", "66", "69", "72", "78"); KT <- c(34, 64) * 0.514444

h <- rbindlist(lapply(list.files(file.path(TC_OUT_DIR, "storm_wind_hours"), "\\.fst$", full.names = TRUE), read_fst, as.data.table = TRUE))
h <- h[!substr(join_id, 1, 2) %in% OUTSIDE][, when := as.POSIXct(when, origin = "1970-01-01", tz = "UTC")]
tk <- fread(file.path(TC_OUT_DIR, "stormr_track_input.csv"), select = c("storm_uid", "iso_time", "wind"), colClasses = list(character = "iso_time"))
tk <- tk[storm_uid %in% h$storm_uid][, iso_time := as.POSIXct(iso_time, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")]

# Status at the last track point at or before each hour. NATURE: TS tropical, SS subtropical, ET extratropical, DS disturbance, NR not reported
ib <- rbindlist(lapply(list.files(IBTRACS_DIR, "ibtracs\\.(NA|EP)\\.list.*csv$", full.names = TRUE), function(f)
  fread(f, skip = 0, colClasses = "character", na.strings = NULL)[-1][as.integer(SEASON) >= 2009, .(sid = SID, iso_time = as.POSIXct(ISO_TIME, tz = "UTC"), nature = NATURE, usa_status = trimws(USA_STATUS))]))
ib <- unique(ib[!is.na(iso_time)], by = c("sid", "iso_time")); setorder(ib, sid, iso_time)
h[, sid := sub(".*_", "", storm_uid)]; h[, c("nature", "usa_status") := ib[h, on = .(sid, iso_time = when), roll = 6 * 3600, .(nature, usa_status)]]
h[, tropical := nature %in% c("TS", "SS")]

make <- function(strength = "hour", clock = "local", limits = c(18, 33), only_tropical = FALSE) {
  x <- if (only_tropical) h[tropical == TRUE] else h
  d <- x[, storm_days(.SD, tk[storm_uid == .BY$storm_uid], strength, if (clock == "local") zone else "standard", limits), by = storm_uid]
  d[, .(storm = 1L, hurricane = as.integer(any(hours_33 > 0))), by = .(join_id, date)]
}
rules <- list(`main: same hour, local time` = make(), `same date, local time` = make("date"), `same hour, standard time` = make(clock = "standard"),
              `same date, standard time` = make("date", "standard"), `no strength check, local time` = make("none"),
              `same hour, local time, 34 and 64 knots` = make(limits = KT), `same hour, local time, tropical or subtropical only` = make(only_tropical = TRUE))

S5 <- c("heat_eh_paper", "smoke_gt0", "ozone_ge140_ugm3", "wildfire_burn_any")
d <- read_fst(file.path(COEXP_DIR, "district_day_2010_2023_hazards_coexposures.fst"), columns = c("join_id", "date", S5), as.data.table = TRUE)[!substr(join_id, 1, 2) %in% OUTSIDE]
d[, `:=`(date = as.IDate(date), others = heat_eh_paper + smoke_gt0 + ozone_ge140_ugm3 + wildfire_burn_any)][, (S5) := NULL]
d[, sm := month(date) >= 9 | month(date) <= 5]   # September to May
base <- d[, .(two = sum(others >= 2), three = sum(others >= 3), two_sm = sum(others >= 2 & sm), three_sm = sum(others >= 3 & sm)), by = .(join_id, year = year(date))]
main <- rules[[1]]
R <- lapply(names(rules), function(r) {
  a <- merge(rules[[r]], d, by = c("join_id", "date"))   # a storm adds a 2+ day where one other hazard is present and a 3+ day where two are
  add <- a[, .(storm = .N, hurricane = sum(hurricane), storm_sm = sum(sm), hurricane_sm = sum(hurricane * sm),
               add2 = sum(others == 1), add3 = sum(others == 2), add2_sm = sum(others == 1 & sm), add3_sm = sum(others == 2 & sm)), by = .(join_id, year = year(date))]
  y <- merge(base, add, by = c("join_id", "year"), all.x = TRUE); for (v in c("storm", "hurricane", "storm_sm", "hurricane_sm")) set(y, which(is.na(y[[v]])), v, 0L)
  noadd <- is.na(y$add2) & !paste(y$join_id, y$year) %in% paste(add$join_id, add$year); y[noadd, `:=`(add2 = 0L, add3 = 0L, add2_sm = 0L, add3_sm = 0L)]
  y[, `:=`(two = two + add2, three = three + add3, two_sm = two_sm + add2_sm, three_sm = three_sm + add3_sm, st = substr(join_id, 1, 2))]
  both <- nrow(fintersect(a[, .(join_id, date)], main[, .(join_id, date)]))
  n <- data.table(rule = r, storm_days = nrow(a), hurricane_days = sum(a$hurricane), storm_days_sep_may = sum(a$sm), also_in_main = both, only_here = nrow(a) - both, only_in_main = nrow(main) - both)
  m <- rbindlist(lapply(c("storm", "hurricane", "two", "three", "storm_sm", "hurricane_sm", "two_sm", "three_sm"), function(v) cbind(data.table(rule = r, count = sub("_sm$", "", v), window = if (endsWith(v, "_sm")) "September to May" else "calendar year", mean_days = mean(y[[v]], na.rm = TRUE)),
                                                                                           fit_or_record(as.formula(paste(v, "~ year | join_id")), y, "year", ~st))))
  list(n = n, m = m)
})
N <- rbindlist(lapply(R, `[[`, "n")); M <- rbindlist(lapply(R, `[[`, "m"), fill = TRUE)
M[, `:=`(lo = estimate - ci_mult(estimate, se, p) * se, hi = estimate + ci_mult(estimate, se, p) * se), by = rule]   # days per year, 95% intervals
fwrite(N, file.path(out, "counts.csv")); fwrite(M, file.path(out, "trends.csv"))
print(N); print(M[, .(rule, count, window, mean_days, estimate, lo, hi, p, error)])
fwrite(merge(main, unique(d[, .(join_id, date)]), by = c("join_id", "date"))[, .(storm_days = .N, sep_may = sum(month(date) >= 9 | month(date) <= 5)), by = .(year = year(date))][order(year)],
       file.path(out, "main_rule_by_year.csv"))

# Which status the storms had in the hours that make a main storm day
q <- h[wind >= 18][, storm_now := storm_strength_at(tk[storm_uid == .BY$storm_uid], when), by = storm_uid][storm_now >= 18 - 1e-6]
q[, date := local_date(when, join_id, zone)]
st <- q[, .(status = if (all(tropical)) "tropical or subtropical in every hour" else if (any(tropical)) "both" else "post-tropical, extratropical or other in every hour"), by = .(join_id, date)]
fwrite(st[, .(district_days = .N), by = status][, share := district_days / sum(district_days)][], file.path(out, "storm_status.csv"))
fwrite(q[, .(district_days = uniqueN(paste(join_id, date))), by = .(storm_uid, nature, usa_status)][order(-district_days)], file.path(out, "storm_status_by_storm.csv"))
print(st[, .N, by = status])

# New York City and Rhode Island dates under every rule
fwrite(rbindlist(lapply(names(rules), function(r) rules[[r]][join_id == "3620580" | substr(join_id, 1, 2) == "44", .(rule = r, districts = .N), by = .(place = fifelse(join_id == "3620580", "New York City", "Rhode Island"), date)]))[order(place, date, rule)],
       file.path(out, "nyc_ri_dates.csv"))
# Districts whose clock differs from the state offset in winter
z <- unique(h[, .(join_id, zone)]); z[, winter := as.numeric(as.POSIXct(format(as.POSIXct("2021-01-15 12:00", tz = "UTC"), tz = zone[1]), tz = "UTC") - as.POSIXct("2021-01-15 12:00", tz = "UTC"), units = "hours"), by = zone]
fwrite(z[winter != storm_utc_offset(substr(join_id, 1, 2)), .(districts = .N), by = .(state = substr(join_id, 1, 2), zone, winter)][order(state)], file.path(out, "split_state_districts.csv"))
