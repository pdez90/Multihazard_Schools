# ============================================================
# 02f_school_positions.R -- place of every instructional day in its FULL school year: days since opening (0 = first day) and days remaining (0 = last day).
# The calendars of step 02b start in January 2010 and, for some years, do not hold the whole school year, so counting inside them is wrong at the edges:
#   2009-10   both places: September to December 2009 is added from the attendance records themselves (NYC file 2009-12; RI reports, step 30)
#   2011-12   RI: the state site holds no reports before 1 November 2011; the days before it = median number of instructional days before 1 November in the other years
#   2019-20   NYC: counted to the planned end of the year; days left after 13 March 2020 = median of the other years (schools closed on 16 March)
# Output: data/derived/school_positions.csv (place, sy, date, days_since, days_rem, note); output/school_positions_check.csv
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R")); suppressPackageStartupMessages(library(fst))
cal <- function(p) fread(file.path(OUT_DIR, paste0("calendar_", tolower(p), ".csv")))[, date := as.IDate(date)][offday == 0 & usable > 0 & !wday(date) %in% c(1, 7), .(sy, date)]
usable <- function(x) { u <- x[, .(n = uniqueN(unit)), by = date]; u[n >= .5 * median(n) & !wday(date) %in% c(1, 7), date] }
a <- read_fst(file.path(DERIVED_DIR, "attendance_nyc.fst"), as.data.table = TRUE)[date >= as.IDate("2009-08-15") & date < DATE_MIN & good == TRUE]; f09 <- list(NYC = sort(usable(a)))
f <- list.files(file.path(RAW_DIR, "round2", "ri"), "^2009(08|09|10|11|12).*csv$", full.names = TRUE); stopifnot(length(f) > 60); r <- rbindlist(lapply(f, function(k) fread(k, colClasses = "character", encoding = "Latin-1")[, date := as.IDate(sub("\\.csv$", "", basename(k)), "%Y%m%d")])); f09$RI <- sort(usable(r[!is.na(suppressWarnings(as.numeric(Absent))), .(unit = SCH_CODE, date)]))
o <- rbindlist(lapply(c("NYC", "RI"), function(p) { t <- rbind(data.table(sy = 2010L, date = f09[[p]]), cal(p))[order(date)]; stopifnot(!anyDuplicated(t$date)); t[, `:=`(days_since = seq_len(.N) - 1L, days_rem = .N - seq_len(.N)), by = sy]; t[, note := ""]; full <- t[sy %in% 2010:2023]
  if (p == "RI") { b <- full[!sy %in% c(2012, 2020:2021), sum(date < as.IDate(paste0(sy[1] - 1, "-11-01"))), by = sy]$V1; t[sy == 2012, `:=`(days_since = days_since + as.integer(median(b)), note = "days before 1 November estimated")] } else { m <- full[!sy %in% 2020:2021, sum(date > as.IDate(paste0(sy[1], "-03-13"))), by = sy]$V1; t[sy == 2020, `:=`(days_rem = days_rem + as.integer(median(m)), note = "days after 13 March estimated")] }
  t[, place := p][] })); setcolorder(o, "place")
k <- o[sy %in% 2010:2020, .(first = min(date), last = max(date), days = .N, since_first = min(days_since), rem_last = min(days_rem), total = max(days_since + days_rem) + 1L, note = max(note)), by = .(place, sy)]; print(k); fwrite(k, file.path(OUT_DIR, "school_positions_check.csv"))
# assertions: consecutive counting, plausible year length, opening in late August or September unless marked
stopifnot(o[, all(diff(days_since) == 1L) & all(diff(days_rem) == -1L), by = .(place, sy)]$V1, o[sy %in% 2010:2020, uniqueN(days_since + days_rem) == 1L, by = .(place, sy)]$V1, k$total >= 160, k$total <= 190, k[note != "days before 1 November estimated", all(month(first) %in% 8:9 & since_first == 0)], k[note != "days after 13 March estimated", all(month(last) == 6 & rem_last == 0)])
fwrite(o, file.path(DERIVED_DIR, "school_positions.csv"))
