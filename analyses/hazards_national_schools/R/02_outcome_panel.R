# ============================================================
# 02_outcome_panel.R -- chronic absence, percent of enrolled students, one row per school and school year.
#
#   2020-21 to 2022-23  EDFacts FS195 / DG814 school files (ED Data Express, Nov 2024), SUBGROUP == ALLSCH
#   2017-18             CRDC file, supplied by EDFacts (10%+ of days)
#   2013-14, 2015-16    CRDC (15+ days), used only in a sensitivity analysis
#   2016-17, 2018-19    any DG814 school CSV placed in data/raw/ede_manual
# Denominator: CCD enrollment, fall of the same school year. Every exclusion is counted.
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
suppressPackageStartupMessages(library(fst)); options(width = 200)
lg <- file.path(LOG_DIR, "02_outcome_panel.log"); unlink(lg)
read_ede <- function(f) {
  x <- fread(f, colClasses = "character", encoding = "UTF-8"); setnames(x, sub("^\ufeff", "", names(x)))
  raw <- nrow(x[SUBGROUP == "ALLSCH"])
  x <- unique(x[SUBGROUP == "ALLSCH", .(ncessch = pad(NCES_SCH, 12), state_name = STATE_NAME, sy = as.integer(substr(SCHOOL_YEAR, 6, 9)), n_abs = suppressWarnings(as.numeric(NUMERIC_VALUE)))])
  dup <- x[duplicated(ncessch) | duplicated(ncessch, fromLast = TRUE)]
  if (nrow(dup)) { cat("schools listed twice in", basename(f), "\n"); print(dup) }
  x <- x[order(ncessch, is.na(n_abs))][!duplicated(ncessch)]
  say(basename(f), ": ALLSCH rows ", raw, ", schools ", nrow(x), ", no numeric count ", sum(is.na(x$n_abs)), log = lg)
  x[, source := "EDFacts (10%+ of days)"]; x
}
fs <- c(Sys.glob(file.path(EDE_DIR, "SY*", "*DG814_SCH_*.csv")), Sys.glob(file.path(EDE_MANUAL_DIR, "*.csv")))
ede <- rbindlist(lapply(fs, read_ede)); stopifnot(!anyDuplicated(ede[, .(ncessch, sy)]))
say("schools in all three EDFacts years: ", ede[sy %in% 2021:2023, .N, by = ncessch][, sum(N == 3)], log = lg)
total_rows <- function(d) { for (cc in intersect(c("disability", "lep", "homeless"), names(d))) d <- d[is.na(get(cc)) | get(cc) == "" | get(cc) == "99"]; d }
crdc <- rbindlist(lapply(c(2013, 2015, 2017), function(y) {
  a <- total_rows(fread(file.path(CRDC_DIR, sprintf("crdc_chronic-absenteeism_%d.csv", y)), colClasses = "character"))
  b <- total_rows(fread(file.path(CRDC_DIR, sprintf("crdc_enrollment_%d.csv", y)), colClasses = "character"))
  a <- a[, .(ncessch = pad(ncessch, 12), n_abs = as.numeric(students_chronically_absent))]; b <- b[, .(ncessch = pad(ncessch, 12), enr_crdc = as.numeric(enrollment_crdc))]
  bad <- unique(c(a[duplicated(ncessch), ncessch], b[duplicated(ncessch), ncessch]))    # CRDC-only records sharing an NCES id: unresolvable, left out
  x <- merge(a[!ncessch %in% bad], b[!ncessch %in% bad], by = "ncessch", all.x = TRUE); x[n_abs < 0, n_abs := NA]; x[enr_crdc < 0, enr_crdc := NA]
  say("CRDC ", y, "-", (y + 1) %% 100, ": schools ", nrow(x), ", left out for a shared id ", length(bad), ", missing count ", sum(is.na(x$n_abs)), log = lg)
  x[, `:=`(sy = y + 1L, source = if (y == 2017) "CRDC file from EDFacts (10%+ of days)" else "CRDC (15+ days)")]; x }))
o <- rbind(ede[, .(ncessch, sy, n_abs, source)], crdc, fill = TRUE)
# ---- CCD ----
ccd <- rbindlist(lapply(CCD_FALLS, function(y) fread(file.path(RAW_DIR, "ccd", sprintf("directory_%d.csv", y)), colClasses = list(character = c("ncessch", "leaid")))), fill = TRUE)
ccd[, `:=`(ncessch = pad(ncessch, 12), leaid = pad(leaid, 7), sy = year + 1L)]; ccd[enrollment < 0, enrollment := NA]; stopifnot(!anyDuplicated(ccd[, .(ncessch, sy)]))
o <- merge(o, ccd[, .(ncessch, sy, leaid, enrollment, school_level, urban_centric_locale, school_type, virtual, in_ccd = TRUE)], by = c("ncessch", "sy"), all.x = TRUE)
o[, st := substr(ncessch, 1, 2)]; o[, pct := 100 * n_abs / enrollment]; o[!is.finite(pct), pct := NA]
o[, status := fifelse(is.na(n_abs), "1 missing count", fifelse(is.na(enrollment), "2 no enrollment match", fifelse(enrollment < 10, "3 enrollment under 10", fifelse(pct > 100, "4 above 100%", "0 kept"))))]
o[, def10 := !sy %in% SY_15DAY]
tab <- o[, .(schools = .N, missing_count = sum(is.na(n_abs)), not_in_ccd = sum(is.na(in_ccd)), no_enrollment = sum(is.na(enrollment)), enrollment_under_10 = sum(enrollment < 10, na.rm = TRUE),
             above_100 = sum(enrollment >= 10 & pct > 100, na.rm = TRUE), zero_count = sum(n_abs == 0, na.rm = TRUE), kept = sum(status == "0 kept"), zero_kept_pct = round(100 * mean(pct[status == "0 kept"] == 0), 2),
             students = sum(enrollment[status == "0 kept"]), rate_pct = round(100 * sum(n_abs[status == "0 kept"]) / sum(enrollment[status == "0 kept"]), 2)), by = .(sy, source)][order(sy)]
print(tab); fwrite(tab, file.path(OUT_DIR, "outcome_counts_by_year.csv"))
# ---- enrollment check, 2017-18: CCD vs CRDC ----
for (s in c(2014, 2016, 2018)) { k <- o[sy == s & enrollment >= 10 & enr_crdc >= 10]
  say("sy ", s, " CCD vs CRDC enrollment: schools ", nrow(k), ", correlation ", round(cor(k$enrollment, k$enr_crdc), 4), ", within 10%: ", round(100 * mean(abs(k$enr_crdc / k$enrollment - 1) <= .1), 1), "%; absence percent with either denominator, correlation ",
      round(k[!is.na(n_abs) & pct <= 100 & n_abs <= enr_crdc, cor(pct, 100 * n_abs / enr_crdc)], 4), log = lg) }
# ---- definition evidence and state jumps ----
K <- o[status == "0 kept"]
op <- ccd[enrollment >= 10, .(ccd_schools = .N, ccd_students = sum(enrollment)), by = .(st = substr(ncessch, 1, 2), sy)]
s <- merge(op[sy %in% unique(o$sy)], K[, .(schools = .N, students = sum(enrollment), rate = 100 * sum(n_abs) / sum(enrollment), zero_pct = 100 * mean(n_abs == 0)), by = .(st, sy)], by = c("st", "sy"), all.x = TRUE)
s[is.na(schools), `:=`(schools = 0L, students = 0)]; s[, cover_pct := 100 * students / ccd_students]
setorder(s, st, sy); s[, `:=`(prev_sy = shift(sy), ratio = rate / shift(rate), diff = rate - shift(rate)), by = st]; fwrite(s, file.path(OUT_DIR, "outcome_state_year.csv"))
z <- o[!is.na(n_abs), .(zero_pct = round(100 * mean(n_abs == 0), 2), under5_pct = round(100 * mean(n_abs > 0 & n_abs < 5), 2)), by = sy][order(sy)]; cat("\nzero counts by year\n"); print(z)
w <- dcast(s, st ~ sy, value.var = "rate"); cat("\nstate rates, %\n"); print(w[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 1) else x)], nrows = 60)
# flags fixed in advance: under 50% of students covered; rate changes by a factor of 2 or more between consecutive
# 10%-definition years; rate under 3%
f <- s[!sy %in% SY_15DAY]; f[, `:=`(prev_sy = shift(sy), ratio = rate / shift(rate)), by = st]
f[, flag := paste0(fifelse(cover_pct < 50, "mostly missing; ", ""), fifelse(!is.na(ratio) & (ratio >= 2 | ratio <= .5), sprintf("rate x%.2f since %d; ", ratio, prev_sy), ""), fifelse(!is.na(rate) & rate < 3, "rate under 3%; ", ""))]
f <- f[flag != "", .(st, sy, schools, cover_pct = round(cover_pct, 1), rate = round(rate, 1), flag)]; fwrite(f, file.path(OUT_DIR, "outcome_state_flags.csv")); cat("\nflagged state-years\n"); print(f, nrows = 100)
write_fst(o, file.path(DERIVED_DIR, "outcome_all.fst")); write_fst(K, file.path(DERIVED_DIR, "outcome_kept.fst"))
n10 <- K[def10 == TRUE, .N, by = ncessch]; say("kept, 10%-definition years: school-years ", nrow(K[def10 == TRUE]), ", schools ", nrow(n10), ", in every year ", sum(n10$N == uniqueN(K[def10 == TRUE]$sy)), log = lg)
