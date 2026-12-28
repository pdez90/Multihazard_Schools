# ============================================================
# 03_events.R -- district-by-storm-event table.
# STORM DAY   main pipeline flag tc_storm_or_hurricane: modelled winds of 18 m/s or more somewhere in the district, on dates when the
#             storm track was within 300 km. The wind model covers the lower 48 states and DC; elsewhere the flag is missing, not zero.
# EVENT       within a district, storm days no more than 3 days apart are one event. It is labelled with the named storm
#             that gave the district its strongest wind among storms active on those dates; districts sharing a storm share the event.
# STRENGTH    tc_msw_max, the highest modelled sustained wind (m/s) in the district during that storm (SchoolDistricts R/04).
# IN SESSION  at least one storm day on a school weekday: Mon-Fri, 15 Aug-15 Jun, not a holiday listed in step 02.
# UNFLAGGED   for each event, every other district in a state with at least one in-session storm day in that event (strength "none").
# CLOSED      a public district record (5+ school days) with cause hurricane/tropical storm or flood/heavy rain and a closing date from 7 days
#             before the first to 7 days after the last storm day (unflagged districts: the state's first and last storm day).
# Districts are the hazard polygons; New York City's geographic districts are combined. Charter agencies have no polygon and are left out.
# ============================================================
source(file.path(Sys.getenv("SC_DIR", "~/Downloads/hazards_storm_closures"), "R", "00_config.R")); options(width = 200); lg <- file.path(LOG_DIR, "03_events.log"); unlink(lg)
hol <- readRDS(file.path(DERIVED_DIR, "holidays.rds")); X <- read_fst(file.path(DERIVED_DIR, "closures.fst"), as.data.table = TRUE); L <- read_fst(file.path(DERIVED_DIR, "ccd_districts.fst"), as.data.table = TRUE)
D <- read_fst(DAILY_FST, columns = c("join_id", "date", "tc_storm_or_hurricane"), as.data.table = TRUE)[date >= "2011-08-01" & date <= "2019-06-30"]
say("storm flag missing in the file: ", sum(is.na(D$tc_storm_or_hurricane)), " district-days; districts outside the lower 48 set to missing: ", uniqueN(D[substr(join_id, 1, 2) %in% NON_CONUS]$join_id), log = lg)
D <- D[tc_storm_or_hurricane == 1 & !substr(join_id, 1, 2) %in% NON_CONUS, .(join_id, date = as.IDate(date))]; setorder(D, join_id, date)
D[, run := cumsum(c(TRUE, diff(date) > 3)), by = join_id]
D[, sess := !wday(date) %in% c(1, 7) & !date %in% hol & !(month(date) == 7 | (month(date) == 6 & mday(date) > 15) | (month(date) == 8 & mday(date) < 15) | (month(date) == 12 & mday(date) >= 20) | (month(date) == 1 & mday(date) <= 3))]
E <- D[, .(first = min(date), last = max(date), storm_days = .N, session_days = sum(sess)), by = .(join_id, run)]
W <- fread(TC_CSV, select = c("year", "join_id", "storm_uid", "tc_msw_max", "tc_area_frac_exp18", "tc_area_frac_exp33"))[tc_area_frac_exp18 > 0 & year %in% 2011:2019]; W[, join_id := pad(join_id, 7)]
ib <- fread(file.path(dirname(TC_CSV), "ibtracs_NA_EP_clean_valid_for_stormr.csv"), select = c("storm_uid", "iso_time")); ib <- ib[, .(s0 = as.IDate(min(iso_time)) - 1L, s1 = as.IDate(max(iso_time))), by = storm_uid]; W <- merge(W, ib, by = "storm_uid")
J <- W[E, on = .(join_id, s0 <= last, s1 >= first), .(join_id, run, storm_uid, wind = tc_msw_max, hur_area = tc_area_frac_exp33), nomatch = NULL, allow.cartesian = TRUE]
say("district events: ", nrow(E), "; with no named storm found: ", nrow(E[!J, on = .(join_id, run)]), "; with more than one candidate storm (strongest kept): ", nrow(J[, .N, by = .(join_id, run)][N > 1]), log = lg)
E <- merge(E, J[order(-wind)][, .SD[1], by = .(join_id, run)], by = c("join_id", "run")); E[, storm := tools::toTitleCase(tolower(sub("^[A-Z]+_([A-Z]+)_([0-9]{4})_.*$", "\\1 \\2", storm_uid)))]
E <- E[order(-session_days, -wind)][!duplicated(paste(join_id, storm))]                # one row per district and storm
E[, `:=`(st = substr(join_id, 1, 2), yr = year(first))]; ev <- E[, .(first_any = min(first), last_any = max(last), flagged = .N, flagged_session = sum(session_days > 0)), by = storm]
ss <- E[session_days > 0, .(s_first = min(first), s_last = max(last)), by = .(storm, st, yr)]
P <- unique(read_fst(PANEL_FST, columns = c("join_id", "year"), as.data.table = TRUE)); setnames(P, "year", "yr"); P[, st := substr(join_id, 1, 2)]
U <- merge(ss, P, by = c("st", "yr"), allow.cartesian = TRUE); T1 <- merge(U, E[, .(join_id, storm, first, last, storm_days, session_days, wind, hur_area)], by = c("join_id", "storm"), all.x = TRUE)
wk <- E[session_days == 0 & !paste(storm, st) %in% paste(ss$storm, ss$st)]; T1 <- rbind(T1, wk[, .(join_id, storm, st, yr, first, last, storm_days, session_days, wind, hur_area)], fill = TRUE)   # out-of-session only: sensitivity
T1[, `:=`(flag = as.integer(!is.na(wind)), w0 = fcoalesce(first, s_first), w1 = fcoalesce(last, s_last))]
T1[, use := flag == 0 | session_days > 0]                                             # main sample
T1[, fall := year(w0) - (month(w0) < 7)]; T1[, sy := fall + 1L]; T1 <- merge(T1, L[, .(join_id = leaid, fall, schools, students)], by = c("join_id", "fall"), all.x = TRUE)
nyc <- L[leaid %in% X[grepl("NEW YORK CITY GEOGRAPHIC", toupper(distname))]$leaid, .(schools = sum(schools), students = sum(students)), by = fall]; T1[join_id == "3620580", c("schools", "students") := nyc[.SD, on = "fall", .(schools, students)]]
say("rows without an operating school in the directory (dropped): ", T1[is.na(schools), .N], log = lg); T1 <- T1[!is.na(schools)]
# ---- closures ----
X[, geo := fifelse(grepl("NEW YORK CITY GEOGRAPHIC", toupper(distname)), "3620580", leaid)]; X[, stormy := grepl("^[15]", cause)]
XD <- unique(X[type == "D", .(geo, close, reopen, days_closed, cause, stormy, eventname)], by = c("geo", "close", "reopen"))
T1[, rid := .I]; mk <- function(pre, post, all_causes = FALSE) { z <- XD[all_causes | stormy == TRUE][T1[, .(rid, join_id, a = w0 - pre, b = w1 + post)], on = .(geo = join_id, close >= a, close <= b), .(rid, close = x.close, days_closed, eventname), nomatch = NULL]; z[order(close)][!duplicated(rid)] }
m <- mk(7L, 7L); T1[m$rid, `:=`(close = m$close, days_closed = m$days_closed, cdc_event = m$eventname)]; T1[, closed := as.integer(!is.na(close))]
T1[, closed14 := 0L]; T1[mk(7L, 14L)$rid, closed14 := 1L]; T1[, closed_any := 0L]; T1[mk(7L, 7L, TRUE)$rid, closed_any := 1L]; T1[, days_to_close := as.integer(close - first)]
T1[, wcat := fcase(flag == 0, "0 none", wind < 25, "1 under 25 m/s", wind < 33, "2 25 to 33 m/s", default = "3 33 m/s or more")]
used <- X[type == "D" & grepl("^1", cause) & geo %in% P$join_id]; used[, linked := paste(geo, close) %in% T1[closed == 1, paste(join_id, close)]]
used[, why := fcase(linked, "linked", !paste(geo, year(close)) %in% E[, paste(join_id, yr)], "district has no storm day that year", default = "closing date outside the window of a storm day")]
cat("\nhurricane or tropical storm district records with a polygon, by link to a storm event:\n"); print(dcast(used[, .N, by = .(eventname, why)], eventname ~ why, value.var = "N", fill = 0)); fwrite(used[, .N, by = .(eventname, why)], file.path(OUT_DIR, "closure_storm_links.csv"))
cat("\nnamed storm vs CDC event name, linked closures\n"); print(T1[closed == 1, .N, by = .(storm, cdc_event, flag, use)][order(-N)])
B <- T1[use == TRUE, .(states = uniqueN(st), districts = .N, flagged = sum(flag), closed_flagged = sum(closed[flag == 1]), closed_unflagged = sum(closed[flag == 0]), max_wind = round(max(wind, na.rm = TRUE), 1)), by = storm][order(-closed_flagged, -flagged)]; cat("\nevents in the main sample\n"); print(B, nrows = 60); fwrite(B, file.path(OUT_DIR, "events_main_sample.csv"))
say("main sample: ", T1[use == TRUE, .N], " district-events, ", T1[use == TRUE, uniqueN(join_id)], " districts, ", T1[use == TRUE, uniqueN(storm)], " storms, ", T1[use == TRUE, uniqueN(st)], " states; storms with a closure ", B[closed_flagged + closed_unflagged > 0, .N], log = lg); write_fst(T1, file.path(DERIVED_DIR, "district_events.fst"))
