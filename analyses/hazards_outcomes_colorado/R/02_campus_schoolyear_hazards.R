# ============================================================
# 02_campus_schoolyear_hazards.R -- hazard days at each Colorado campus point, by school year.
#
# Daily indicators come from the files the main pipeline built for the campus-level HVAC
# supplement, with the same definitions as SchoolDistricts R/13h:
#   heat    PRISM tmax at the campus at or above both the campus's own May-September 2010-2014
#           95th percentile and 90 F. The stored dates are PRISM's label (the morning the 24 h
#           end), so they are moved back one day to the calendar day of the maximum before
#           anything else is computed. Only March-November labels are stored (R/13f), and no
#           Colorado district reached 88 F in December-February 2010-2023, so other days count
#           0. After the shift that includes 30 November (its label is 1 December).
#   heat90  tmax at or above 90 F (absolute heat, the load a building's cooling has to meet)
#   smoke   smoke PM2.5 > 0 in the campus's 10 km cell;  ozone  MDA8 >= 70 ppb;
#   burn    a wildfire burn zone within 1 km
# Co-occurrence uses the four hazards (heat, smoke, ozone, burn): days with exactly one,
# days with two or more, any hazard, and each pair.
#
# Output: data/derived/campus_schoolyear_hazards.csv, one row per NCES school (campus point),
# school year (spring year, 2011-2023) and window:
#   att        15 Aug - 31 May (attendance, chronic absence)
#   test       15 Aug - 15 Apr (CMAS, given in April)
#   att_wkday, test_wkday   the same windows, Monday-Friday only
#   full       1 Jul - 30 Jun (the national district analysis's school year)
# ============================================================
source(file.path(Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado"), "R", "00_config.R"))
suppressPackageStartupMessages(library(fst))
log_file <- file.path(LOG_DIR, "02_campus_schoolyear_hazards.log"); unlink(log_file)

tmax_files <- list.files(TMAX_DIR, "^campus_tmax_\\d{4}-\\d{2}\\.csv$", full.names = TRUE)
months_needed <- format(seq(as.Date("2010-03-01"), as.Date("2023-11-01"), by = "month"), "%Y-%m")
months_needed <- months_needed[as.integer(substr(months_needed, 6, 7)) %in% 3:11]
have <- sub("^campus_tmax_(\\d{4}-\\d{2})\\.csv$", "\\1", basename(tmax_files))
if (length(setdiff(months_needed, have))) stop("missing campus tmax months: ", paste(setdiff(months_needed, have), collapse = ", "))
tmax <- rbindlist(lapply(tmax_files, fread, colClasses = list(character = "ncessch")))
# PRISM label -> calendar day (R/00_config.R)
tmax[, `:=`(date = as.IDate(date) - PRISM_LABEL_SHIFT_DAYS, tmax_f = tmax_c * 9 / 5 + 32)]
p95 <- tmax[year(date) %in% 2010:2014 & month(date) %in% 5:9, .(p95 = quantile(tmax_c, 0.95, na.rm = TRUE)), by = ncessch]
tmax <- merge(tmax, p95, by = "ncessch")
tmax[, `:=`(heat = as.integer(tmax_c >= p95 & tmax_f >= 90), heat90 = as.integer(tmax_f >= 90))]
say("campus tmax: ", uniqueN(tmax$ncessch), " points, ", nrow(tmax), " point-days, missing tmax ", sum(is.na(tmax$tmax_c)), log = log_file)

daily <- read_fst(DAILY_FST, columns = c("ncessch", "date", "smoke_day", "ozone_day", "burn"), as.data.table = TRUE)
daily[, date := as.IDate(date)]
daily <- merge(daily, tmax[, .(ncessch, date, heat, heat90)], by = c("ncessch", "date"), all.x = TRUE)
# December-February and, after the shift, 30 November are not stored: no heat days (see header).
# Any other gap is a real gap.
daily[, not_stored := month(date) %in% c(12, 1, 2) | (month(date) == 11 & mday(date) == 30)]
no_tmax <- setdiff(unique(daily$ncessch), unique(tmax$ncessch))
say("campus points with no PRISM tmax at all (heat left missing, so they drop from heat and ",
    "hazard-count models): ", length(no_tmax), if (length(no_tmax)) paste0(" (", paste(no_tmax, collapse = ", "), ")"), log = log_file)
gap <- daily[not_stored == FALSE & is.na(heat) & !ncessch %in% no_tmax, .N]
say("other campus-days 1 March - 29 November without tmax: ", gap, log = log_file)
stopifnot(gap == 0)
daily[not_stored == TRUE & is.na(heat) & !ncessch %in% no_tmax, `:=`(heat = 0L, heat90 = 0L)]
setnames(daily, c("smoke_day", "ozone_day"), c("smoke", "ozone"))
say("ozone missing campus-days: ", daily[is.na(ozone), .N], log = log_file)

daily[, n_haz := heat + smoke + ozone + burn]
daily[, `:=`(exactly_1 = as.integer(n_haz == 1), atleast_2 = as.integer(n_haz >= 2), any_hazard = as.integer(n_haz >= 1))]
pairs <- combn(HAZARDS, 2, simplify = FALSE)
for (p in pairs) daily[, (paste(p, collapse = "_")) := get(p[1]) * get(p[2])]   # missing if either is missing
pair_names <- vapply(pairs, paste, character(1), collapse = "_")

# school year (spring year) and window membership
daily[, `:=`(m = month(date), d = mday(date), y = year(date))]
daily[, sy := fifelse(m >= 7L, y + 1L, y)]
md <- daily$m * 100L + daily$d
s_md <- as.integer(sub("-", "", WIN_START)); e_att <- as.integer(sub("-", "", WIN_END_ATT)); e_test <- as.integer(sub("-", "", WIN_END_TEST))
daily[, `:=`(in_att = md >= s_md | md <= e_att, in_test = md >= s_md | md <= e_test,
             wkday = wday(date) %in% 2:6)]
daily <- daily[sy %in% 2011:2023]

vars <- c("heat", "heat90", "smoke", "ozone", "burn", "exactly_1", "atleast_2", "any_hazard", pair_names)
count <- function(sel, win) {
  x <- daily[sel, c(list(n_days = .N), lapply(.SD, sum)), by = .(ncessch, sy), .SDcols = vars]
  x[, window := win][]
}
sy_haz <- rbindlist(list(
  count(daily$in_att, "att"), count(daily$in_test, "test"),
  count(daily$in_att & daily$wkday, "att_wkday"), count(daily$in_test & daily$wkday, "test_wkday"),
  count(rep(TRUE, nrow(daily)), "full")))

# checks: every school year is complete, and window counts never exceed the full year
stopifnot(all(sy_haz[window == "full", n_days] %in% c(365L, 366L)))
chk <- merge(sy_haz[window == "att"], sy_haz[window == "full"], by = c("ncessch", "sy"), suffixes = c("_w", "_f"))
for (v in vars) stopifnot(all(chk[[paste0(v, "_w")]] <= chk[[paste0(v, "_f")]], na.rm = TRUE))
# a day counted as 1 hazard or 2+ hazards is a hazard day: exactly_1 + atleast_2 = any_hazard
stopifnot(all(sy_haz[, exactly_1 + atleast_2 == any_hazard], na.rm = TRUE))

fwrite(sy_haz, file.path(DERIVED_DIR, "campus_schoolyear_hazards.csv"))
say("wrote ", nrow(sy_haz), " campus x school-year x window rows for ", uniqueN(sy_haz$ncessch), " campus points", log = log_file)
summ <- sy_haz[, c(list(campus_years = .N), lapply(.SD, function(v) round(mean(v, na.rm = TRUE), 2))), by = window, .SDcols = vars]
fwrite(summ, file.path(OUT_DIR, "Table_CO_campus_hazard_days_by_window.csv"))
print(summ)
