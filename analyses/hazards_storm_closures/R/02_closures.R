# ============================================================
# 02_closures.R -- clean the CDC file, classify causes, count school days closed, match to NCES districts.
#
# CAUSE RULE, first match wins (event name = EventName, description = EventDesc, both upper case):
#   1 hurricane or tropical storm : name has HURRICANE or TROPICAL STORM, or description is HURRICANE
#   2 wildfire or smoke           : name has WILDFIRE, or description is WILDFIRE (a building FIRE is "other")
#   3 heat                        : description is NO AC, or name has HEAT
#   4 winter weather              : name has SNOW, ICE, COLD, BLIZZARD or NOREASTER, or description is ICE/SNOW
#   5 flood or heavy rain         : name has FLOOD, or description is FLOOD (RIVER/CREEK) or RAIN (...)
#   6 illness                     : broad type is ILLNESS, or name has FLU or ILLNESS
#   7 other                       : everything else (strikes, building problems, contamination, violence, tornado, ...)
# SCHOOL DAYS CLOSED: the file has two dates and no day count. Weekdays from the closing date up to the day before
# reopening, without Labor Day, Thanksgiving Thursday and Friday, 20 December-3 January, M. L. King Day and Memorial Day.
# Local calendars are not known, so counts are approximate.
# ============================================================
source(file.path(Sys.getenv("SC_DIR", "~/Downloads/hazards_storm_closures"), "R", "00_config.R")); options(width = 200)
# ---- CCD school directory, falls 2011-2018 (from the bulk file downloaded for hazards_national_schools) ----
f <- file.path(DERIVED_DIR, "ccd_schools_2011_2018.fst")
if (!cache_ok(f, file.path(CCD_DIR, "schools_ccd_directory.csv"))) { z <- fread(file.path(CCD_DIR, "schools_ccd_directory.csv"), select = c("year", "ncessch", "leaid", "lea_name", "school_name", "fips", "enrollment", "urban_centric_locale", "school_status"), colClasses = list(character = c("ncessch", "leaid")))[year %in% 2011:2018]
  z[, `:=`(ncessch = pad(ncessch, 12), leaid = pad(leaid, 7), enrollment = fifelse(enrollment >= 0, enrollment, NA_integer_))]; write_fst(z, f) }
S <- read_fst(f, as.data.table = TRUE); S <- S[!school_status %in% c(2, 6, 7)]      # closed, inactive, future
L <- S[!is.na(leaid), .(schools = .N, students = sum(enrollment, na.rm = TRUE)), by = .(leaid, fall = year)]
x <- fread(CDC_CSV, colClasses = "character", na.strings = ""); x[, `:=`(close = as.IDate(substr(dateclosure, 1, 10)), reopen = as.IDate(substr(datereopened, 1, 10)), leaid = pad(districtncesid, 7))]
x[, `:=`(fall = year(close) - (month(close) < 7), nm = toupper(eventname), ds = toupper(fcoalesce(eventdesc, "")))]; x[, sy := fall + 1L]
x[, cause := fcase(grepl("HURRICANE|TROPICAL STORM", nm) | ds == "HURRICANE", "1 hurricane or tropical storm", grepl("WILDFIRE", nm) | ds == "WILDFIRE", "2 wildfire or smoke", ds == "NO AC" | grepl("\\bHEAT\\b", nm), "3 heat",
  grepl("SNOW|\\bICE\\b|COLD|BLIZZARD|NOREASTER", nm) | ds == "ICE/SNOW", "4 winter weather", grepl("FLOOD", nm) | grepl("^RAIN|^FLOOD \\(RIVER", ds), "5 flood or heavy rain", toupper(eventtype_2) == "ILLNESS" | grepl("\\bFLU\\b|ILLNESS", nm), "6 illness", default = "7 other")]
nth <- function(y, m, wd, n) { d <- as.IDate(sprintf("%d-%02d-01", y, m)) + 0:30; d <- d[month(d) == m & wday(d) == wd]; if (n > 0) d[n] else d[length(d)] }
hol <- as.IDate(unlist(lapply(2011:2019, function(y) { t <- nth(y, 11, 5, 4); c(nth(y, 9, 2, 1), t, t + 1L, nth(y, 1, 2, 3), nth(y, 5, 2, -1)) })), origin = "1970-01-01")
is_school_day <- function(d) !wday(d) %in% c(1, 7) & !d %in% hol & !((month(d) == 12 & mday(d) >= 20) | (month(d) == 1 & mday(d) <= 3))
saveRDS(hol, file.path(DERIVED_DIR, "holidays.rds"))
x[, days_closed := mapply(function(a, b) sum(is_school_day(seq(a, b - 1L, by = 1L))), close, reopen)]
cat("records", nrow(x), "; types (D district, S school):", paste(names(table(x$type)), table(x$type)), "; bad dates:", sum(x$reopen <= x$close | is.na(x$close)), "\n")
x[, unit := fcase(type == "D", "public district", nchar(schoolncesid) == 12, "public school", !is.na(schoolncesid), "private school (8-character survey id)", default = "school without id")]; print(x[, .N, by = unit])
cat("\nstate codes:", uniqueN(x$state), "; territories in file:", sum(x$state %in% c("PR", "VI", "GU", "AS", "MP")), "\n")
cat("\n== causes ==\n"); C <- x[, .(records = .N, districts = sum(type == "D"), schools = sum(type == "S"), median_days = as.numeric(median(days_closed)), max_days = as.numeric(max(days_closed))), by = cause][order(cause)]; print(C); fwrite(C, file.path(OUT_DIR, "causes.csv"))
print(x[, .N, by = .(cause, eventtype_2, eventdesc)][order(cause, -N)], nrows = 100); fwrite(x[, .N, by = .(cause, eventname, eventtype, eventdesc)][order(cause, -N)], file.path(OUT_DIR, "cause_rule_applied.csv"))
cat("\nstorm-like names not classed as hurricane:\n"); print(x[!grepl("^1", cause) & grepl("STORM|RAIN", paste(nm, ds)), .N, by = .(eventname, eventdesc, cause)][order(-N)])
# ---- duplicates: same district or school with overlapping dates ----
x[, key := fifelse(type == "D", leaid, fcoalesce(schoolncesid, paste(state, schoolname)))]; setorder(x, type, key, close); x[, overlaps_previous := close <= shift(cummax(as.integer(reopen)), fill = -1L), by = .(type, key)]
cat("\nrepeat records overlapping an earlier one of the same district or school:", sum(x$overlaps_previous, na.rm = TRUE), "\n"); print(x[key %in% x[overlaps_previous == TRUE]$key, .(uniqueid, eventname, distname, schoolname, close, reopen, days_closed)], nrows = 40)
cat("days closed under 5 by my count:", sum(x$days_closed < 5), "of", nrow(x), "; storm records:", sum(x$days_closed < 5 & grepl("^1", x$cause)), "\n")
x[, exact_repeat := duplicated(x[, .(type, key, close, reopen)])]; cat("exact repeats dropped:", sum(x$exact_repeat), "\n"); x <- x[exact_repeat == FALSE]
# ---- match to CCD ----
x <- merge(x, L, by = c("leaid", "fall"), all.x = TRUE); x[type == "S" & nchar(schoolncesid) == 12, c("sch_ok", "sch_students") := S[.SD, on = .(ncessch = schoolncesid, year = fall), .(!is.na(school_name), enrollment)]]
P <- read_fst(PANEL_FST, columns = c("join_id", "year"), as.data.table = TRUE); x[, in_polygons := paste(leaid, pmin(fall, 2022L)) %in% paste(P$join_id, P$year)]
x[, ccd_ok := !is.na(schools)]
m <- x[, .(records = .N, id_missing = sum(is.na(leaid)), in_ccd = sum(ccd_ok), in_hazard_districts = sum(in_polygons), school_in_ccd = sum(sch_ok %in% TRUE)), by = unit]; cat("\n== match rates ==\n"); print(m); fwrite(m, file.path(OUT_DIR, "match_rates.csv"))
u <- x[(type == "D" & (!ccd_ok | !in_polygons)) | (unit == "public school" & !sch_ok %in% TRUE), .(uniqueid, state, distname, leaid, schoolname, schoolncesid, eventname, ccd_ok, in_polygons)]; cat("\nnot matched (districts, public schools):", nrow(u), "\n"); print(u, nrows = 120); fwrite(u, file.path(OUT_DIR, "unmatched_records.csv"))
write_fst(x[, !c("nm", "ds")], file.path(DERIVED_DIR, "closures.fst")); write_fst(L, file.path(DERIVED_DIR, "ccd_districts.fst"))
