# ============================================================
# 02b_outcomes_qc.R -- one harmonised school-day file per place, with quality flags.
#
# Columns: unit (NYC DBN / RI school code), date, sy (spring year), enrolled, present, absent,
# released (NYC only), status, and one 0/1 column per rule. Nothing is dropped silently:
# output/qc_counts.csv counts rows per rule and school year, and `use` marks the rows the
# analysis keeps. Rules (fixed before any model was fitted):
#   dup         same school and date more than once. Identical rows: one kept. Conflicting rows:
#               the row with the larger enrollment kept.
#   enr0        enrollment 0                                         -> not used
#   abs_gt_enr  absent above enrollment                              -> not used
#   all_abs     100% absent (school closed or no roll taken)         -> not used
#   all_rel     every student released (school closed), NYC          -> not used
#   zero_abs    0 absent with enrollment of 50 or more (a placeholder, not a real count) -> not used
#   offday      fewer than half of the school year's median number of schools have usable data
#               that day (holiday, clerical day, exam day, storm closure)  -> not used
#   weekend     Saturday or Sunday                                   -> not used
#   fedhol      federal holiday (counted only; offday removes real closures)
#   jump        enrollment differs from the school's previous usable day by over 50% and 30 pupils (counted only)
# RI also keeps status: "reported", "NR" (school listed, not reported). Weekdays for which the
# site lists no report at all are counted in output/ri_calendar_summary.csv.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(fst); library(timeDate) })
log_file <- file.path(LOG_DIR, "02b_outcomes_qc.log"); unlink(log_file)
num <- function(x) suppressWarnings(as.numeric(gsub(",", "", x)))

# ---------------- NYC ----------------
f <- file.path(RAW_DIR, "nyc", paste0("nyc_daily_attendance_", names(NYC_IDS), "_", NYC_IDS, ".csv"))
nyc <- rbindlist(lapply(f, function(k) { d <- fread(k, colClasses = "character"); setnames(d, c("unit", "date", "syc", "enrolled", "present", "absent", "released")); d }))
nyc[, d := as.IDate(NA)]
nyc[grepl("^\\d{8}$", date), d := as.IDate(date, "%Y%m%d")]
nyc[grepl("^\\d{2}/\\d{2}/\\d{4}$", date), d := as.IDate(date, "%m/%d/%Y")]
nyc[grepl("^\\d{4}-\\d{2}-\\d{2}T", date), d := as.IDate(substr(date, 1, 10))]
stopifnot(!anyNA(nyc$d))
nyc[, `:=`(date = d, d = NULL, sy = as.integer(substr(syc, 5, 8)), syc = NULL, unit = trimws(unit), status = "reported")]
for (v in c("enrolled", "present", "absent", "released")) nyc[, (v) := num(get(v))]
say("NYC rows ", nrow(nyc), "; rows where present + absent + released differs from enrolled: ",
    nyc[abs(present + absent + released - enrolled) > 0, .N], log = log_file)
nyc[is.na(enrolled) | is.na(absent), status := "NR"]
say("NYC rows with a blank or non-numeric count (kept as not reported): ", nyc[status == "NR", .N], log = log_file)
nyc[, place := "NYC"]

# ---------------- RI ----------------
f <- list.files(file.path(RAW_DIR, "ri", "daily"), "\\.csv$", full.names = TRUE)
ri <- rbindlist(lapply(f, function(k) { d <- fread(k, colClasses = "character", encoding = "Latin-1"); d[, file_date := as.IDate(sub("\\.csv$", "", basename(k)), "%Y%m%d")]; d }), fill = TRUE)
ri[, date := as.IDate(AttendanceDate, "%m/%d/%Y")]
say("RI daily files ", length(f), "; rows ", nrow(ri), "; rows whose date differs from the file asked for: ", ri[is.na(date) | date != file_date, .N], log = log_file)
ri <- ri[, .(unit = trimws(SCH_CODE), date = file_date, enrolled = num(Enrollment), absent = num(Absent), pct = num(PercentageAbsent),
             released = 0, lea_code = trimws(LEA_CODE), lea_name = trimws(LEA_NAME), school_name = trimws(SCH_NAME), level = SCH_LEVEL_NAME,
             status = fifelse(is.na(num(Enrollment)) | is.na(num(Absent)), "NR", "reported"))]
ri[, `:=`(present = enrolled - absent, sy = year(date) + (month(date) >= 7), place = "RI")]
say("RI largest gap between the published percent and 100*absent/enrolled: ", ri[status == "reported" & enrolled > 0, max(abs(pct - 100 * absent / enrolled), na.rm = TRUE)], log = log_file)
say("RI non-public school rows set aside (not in the CCD, listed only when they report): ", ri[lea_name == "NonPublic School", .N], log = log_file)
ri <- ri[lea_name != "NonPublic School"]

flag <- function(x) {
  n0 <- nrow(x)
  x[, n_same := .N, by = .(unit, date)]
  x[, dup := as.integer(n_same > 1)]
  x[, conflict := as.integer(n_same > 1 & uniqueN(paste(enrolled, absent)) > 1), by = .(unit, date)]
  setorder(x, unit, date, -enrolled, na.last = TRUE)
  x[, dup_drop := as.integer(rowid(unit, date) > 1)]
  r <- x$status == "reported"
  x[, `:=`(enr0 = as.integer(r & enrolled == 0), abs_gt_enr = as.integer(r & absent > enrolled),
           all_abs = as.integer(r & enrolled > 0 & absent == enrolled), all_rel = as.integer(r & enrolled > 0 & released >= enrolled),
           zero_abs = as.integer(r & enrolled >= 50 & absent == 0 & released < enrolled), weekend = as.integer(wday(date) %in% c(1, 7)))]
  hol <- as.IDate(as.Date(c(sapply(2006:2023, function(y) as.character(as.Date(c(USNewYearsDay(y), USMLKingsBirthday(y), USPresidentsDay(y),
           USMemorialDay(y), USIndependenceDay(y), USLaborDay(y), USColumbusDay(y), USVeteransDay(y), USThanksgivingDay(y), USChristmasDay(y))))))))
  x[, fedhol := as.integer(date %in% hol)]
  x[, good := r & dup_drop == 0 & enr0 == 0 & abs_gt_enr == 0 & all_abs == 0 & all_rel == 0 & zero_abs == 0 & weekend == 0]
  cal <- x[, .(listed = uniqueN(unit), usable = sum(good)), by = .(sy, date)]
  cal[, med := median(as.numeric(usable[usable > 0])), by = sy]
  cal[, offday := as.integer(usable < 0.5 * med)]
  x[cal, offday := i.offday, on = .(date)]
  x[, use := good & offday == 0]
  x[good == TRUE, `:=`(prev = shift(enrolled)), by = unit]
  x[, jump := as.integer(!is.na(prev) & abs(enrolled - prev) > 30 & abs(enrolled / prev - 1) > 0.5)]
  x[, c("prev", "n_same") := NULL]
  list(x = x, cal = cal[order(date)])
}
N <- flag(nyc); R <- flag(ri)
RULES <- c("dup", "conflict", "dup_drop", "enr0", "abs_gt_enr", "all_abs", "all_rel", "zero_abs", "weekend", "fedhol", "offday", "jump")
qc <- rbindlist(lapply(list(N$x, R$x), function(x) x[, c(list(rows = .N, not_reported = sum(status == "NR")), lapply(.SD, sum), list(used = sum(use))), by = .(place, sy), .SDcols = RULES]))
fwrite(qc[order(place, sy)], file.path(OUT_DIR, "qc_counts.csv")); print(qc[order(place, sy)])
fwrite(N$cal[date >= DATE_MIN], file.path(OUT_DIR, "calendar_nyc.csv")); fwrite(R$cal, file.path(OUT_DIR, "calendar_ri.csv"))
write_fst(N$x[date >= DATE_MIN - 200], file.path(DERIVED_DIR, "attendance_nyc.fst"), compress = 80)
write_fst(R$x, file.path(DERIVED_DIR, "attendance_ri.fst"), compress = 80)

# RI: weekdays without any report on the site, by month
wd <- data.table(date = seq(DATE_MIN, DATE_MAX, by = 1))[!wday(date) %in% c(1, 7) & month(date) != 7]
cf <- list.files(file.path(RAW_DIR, "ri", "calendar"), "\\.csv$", full.names = TRUE)
listed <- rbindlist(lapply(cf, function(k) { d <- fread(k); if (nrow(d)) d[, .(date = as.IDate(date))] else NULL }))
wd[, `:=`(on_site = date %in% listed$date, have_file = date %in% R$x$date)]
fwrite(wd[, .(weekdays = .N, listed_on_site = sum(on_site), file_downloaded = sum(have_file), no_report = sum(!on_site)), by = .(year = year(date), month = month(date))],
       file.path(OUT_DIR, "ri_calendar_summary.csv"))
say("RI days listed on the site but not downloaded: ", wd[on_site & !have_file, .N], log = log_file)
