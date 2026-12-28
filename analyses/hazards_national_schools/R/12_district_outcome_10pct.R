# ============================================================
# 12_district_outcome_10pct.R -- district chronic absence, 10%-of-days definition only, one row per district and school year.
#
#   2016-17, 2017-18, 2018-19  EDFacts FS195 / DG814 district files (step 11): counts of chronically absent students, "All Students",
#                              divided by CCD enrollment (sum of the district's schools, fall of the same school year)
#   2017-18                    the CRDC file (supplied by EDFacts) already used by hazards_outcomes stays the main 2017-18 value;
#                              the new 2017-18 district file is compared with it and serves as a sensitivity
#   2020-21 to 2022-23         EDFacts DG814PCT district percentages, as in hazards_outcomes
#
# Counts are summed from schools, so a student absent in two schools counts twice. Rates above 100% are dropped, as in
# hazards_outcomes. The checks in this script were fixed before any hazard model was run on these years.
# Writes output/lea10/*.csv and data/derived/lea10/{outcome_lea_10pct,panel_10pct}.fst.
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
suppressPackageStartupMessages(library(fst)); options(width = 220)
OUT10 <- file.path(OUT_DIR, "lea10"); DER10 <- file.path(DERIVED_DIR, "lea10"); for (d in c(OUT10, DER10)) dir.create(d, showWarnings = FALSE)
lg <- file.path(LOG_DIR, "12_district_outcome_10pct.log"); unlink(lg)

# ---- counts ----
LEA_DIR <- file.path(RAW_DIR, "edfacts_lea")
cnt <- rbindlist(lapply(c("SY1617", "SY1718", "SY1819"), function(k) {
  x <- fread(file.path(LEA_DIR, k, paste0(k, "_FS195_DG814_LEA.csv")), colClasses = "character")[Subgroup == "All Students"]
  x <- x[, .(leaid = pad(`NCES LEA ID`, 7), state = State, sy = as.integer(substr(`School Year`, 6, 9)), raw = Value, n_abs = suppressWarnings(as.numeric(gsub(",", "", Value))))]
  bad <- x[is.na(n_abs), .N, by = raw]
  say(k, ": all-student rows ", nrow(x), ", districts ", uniqueN(x$leaid), ", repeated districts ", sum(duplicated(x$leaid)), ", no numeric count ", sum(is.na(x$n_abs)),
      if (nrow(bad)) paste0(" (", paste(bad$raw, bad$N, sep = "=", collapse = " "), ")"), ", zero counts ", sum(x$n_abs == 0, na.rm = TRUE), ", students ", format(sum(x$n_abs, na.rm = TRUE), big.mark = ","), log = lg)
  x[, raw := NULL] }))
stopifnot(!anyDuplicated(cnt[, .(leaid, sy)]))
# ---- CCD district enrollment ----
ccd <- rbindlist(lapply(2016:2022, function(y) fread(file.path(RAW_DIR, "ccd", sprintf("directory_%d.csv", y)), select = c("year", "ncessch", "leaid", "enrollment"), colClasses = list(character = c("ncessch", "leaid")))))
ccd[, `:=`(leaid = pad(leaid, 7), sy = year + 1L)]; ccd[enrollment < 0, enrollment := NA]
enr <- ccd[, .(ccd_enr = sum(enrollment, na.rm = TRUE), ccd_schools = .N, ccd_no_enr = sum(is.na(enrollment))), by = .(leaid, sy)]
# ---- the outcome panel of hazards_outcomes (2017-18 CRDC, 2020-21 onward EDFacts percentages), read only ----
old <- read_fst(file.path(HO_DIR, "data", "derived", "panel_absence_district_sy.fst"), columns = c("leaid", "sy", "n_abs", "n_enr", "chronic_abs_pct", "source"), as.data.table = TRUE)
k <- merge(old[sy %in% 2021:2023], enr, by = c("leaid", "sy")); k <- k[ccd_enr > 0]
say("CCD school-sum enrollment against the EDFacts denominator, 2020-21 to 2022-23: districts ", nrow(k), ", correlation ", round(cor(k$n_enr, k$ccd_enr), 5), ", within 5%: ", round(100 * mean(abs(k$n_enr / k$ccd_enr - 1) <= .05), 1), "%", log = lg)
new <- merge(cnt, enr, by = c("leaid", "sy"), all.x = TRUE)
new[, status := fifelse(is.na(n_abs), "1 no count", fifelse(is.na(ccd_enr) | ccd_enr == 0, "2 no CCD enrollment", fifelse(n_abs > ccd_enr, "3 above 100%", "0 kept")))]
new[, pct := 100 * n_abs / ccd_enr]
print(dcast(new[, .N, by = .(sy, status)], sy ~ status, value.var = "N", fill = 0))
new[status == "3 above 100%", print(summary(ccd_enr))]
# ---- state by year: totals, coverage, rate, zeros ----
s <- merge(enr[sy %in% 2017:2019 & ccd_enr > 0, .(ccd_districts = .N, ccd_students = sum(ccd_enr)), by = .(st = substr(leaid, 1, 2), sy)],
           new[, .(districts = sum(status == "0 kept"), count = sum(n_abs, na.rm = TRUE), covered = sum(ccd_enr[status == "0 kept"]), zero_pct = round(100 * mean(n_abs == 0, na.rm = TRUE), 1),
                   rate = 100 * sum(n_abs[status == "0 kept"]) / sum(ccd_enr[status == "0 kept"])), by = .(st = substr(leaid, 1, 2), sy)], by = c("st", "sy"), all.x = TRUE)
o <- old[sy %in% c(2018, 2021:2023), .(rate_old = 100 * sum(n_abs, na.rm = TRUE) / sum(n_enr, na.rm = TRUE)), by = .(st = substr(leaid, 1, 2), sy)]
s[, `:=`(cover_pct = round(100 * covered / ccd_students, 1), rate = round(rate, 2))]; s[is.na(districts), `:=`(districts = 0L, count = 0, cover_pct = 0)]
crd <- o[sy == 2018, .(st, crdc18 = round(rate_old, 2))]
w <- merge(dcast(s, st ~ sy, value.var = c("cover_pct", "rate", "zero_pct")), crd, by = "st", all.x = TRUE); w <- merge(w, dcast(o[sy > 2018], st ~ paste0("ede", sy), value.var = "rate_old"), by = "st", all.x = TRUE)
nm <- names(w)[-1]; w[, (nm) := lapply(.SD, round, 1), .SDcols = nm]; print(w, nrows = 70)
fwrite(s, file.path(OUT10, "state_year_checks.csv"))
# ---- 2017-18 district file against CRDC 2017-18 ----
c18 <- merge(new[sy == 2018 & status == "0 kept", .(leaid, pct_new = pct, n_new = n_abs, ccd_enr)], old[sy == 2018, .(leaid, pct_crdc = chronic_abs_pct, n_crdc = n_abs, n_enr)], by = "leaid", all = TRUE)
b <- c18[!is.na(pct_new) & !is.na(pct_crdc)]
say("2017-18, new file against CRDC: both ", nrow(b), ", new only ", c18[is.na(pct_crdc), .N], " (outside the hazard panel or no CRDC), CRDC only ", c18[is.na(pct_new), .N], "; correlation ", round(cor(b$pct_new, b$pct_crdc), 4),
    "; within 1 point ", round(100 * mean(abs(b$pct_new - b$pct_crdc) <= 1), 1), "%, within 2 points ", round(100 * mean(abs(b$pct_new - b$pct_crdc) <= 2), 1), "%; mean ", round(mean(b$pct_new), 2), " against ", round(mean(b$pct_crdc), 2),
    "; same count ", round(100 * mean(b$n_new == b$n_crdc), 1), "%", log = lg)
print(b[, .(n = .N, r = round(cor(pct_new, pct_crdc), 3), mean_diff = round(mean(pct_new - pct_crdc), 2), over5 = sum(abs(pct_new - pct_crdc) > 5)), by = .(st = substr(leaid, 1, 2))][r < .9 | abs(mean_diff) > 1 | over5 > 10])
# year-to-year agreement within districts (a break in counting shows up as a low correlation)
y <- dcast(new[status == "0 kept" & ccd_enr >= 100], leaid ~ sy, value.var = "pct"); setnames(y, c("leaid", "a", "b", "c"))
print(y[, .(n = sum(!is.na(a) & !is.na(b)), r_17_18 = round(cor(a, b, use = "p"), 3), r_18_19 = round(cor(b, c, use = "p"), 3)), by = .(st = substr(leaid, 1, 2))][r_17_18 < .7 | r_18_19 < .7])
write_fst(new, file.path(DER10, "lea_counts_2017_2019.fst"))

# ============================================================
# Panels
# ============================================================
# Rules fixed before any hazard model was run:
#   * state-years where the file covers under 60% of enrolled students are left out (New Hampshire 2016-17: 56% covered, rate 0.1%)
#   * FLAGGED: states whose data notes report a break or an error in 2016-17 or 2017-18 (dropped in a sensitivity analysis)
#   * SUSPECT: unflagged states with a rate under 5% in 2016-17 to 2018-19 or a change by a factor of 1.5 or more between
#     consecutive years of the new files (dropped, together with FLAGGED, in a second sensitivity analysis)
FLAGGED <- c(CO = "08", MI = "26", MO = "29", NV = "32", NH = "33", OH = "39", PR = "72", TN = "47", TX = "48", SD = "46")
low <- s[districts > 0 & cover_pct < 60, .(st, sy)]
setorder(s, st, sy); s[, ratio := rate / shift(rate), by = st]
SUSPECT <- setdiff(s[districts > 0 & (rate < 5 | (!is.na(ratio) & (ratio >= 1.5 | ratio <= 1 / 1.5))), unique(st)], FLAGGED)
say("state-years left out for coverage under 60%: ", paste(low$st, low$sy, collapse = ", "), "; suspect states beyond the flagged ones: ", paste(SUSPECT, collapse = " "), log = lg)
saveRDS(list(FLAGGED = FLAGGED, SUSPECT = SUSPECT), file.path(DER10, "state_flags.rds"))

# The hazard panel is rebuilt by running the first part of hazards_outcomes R/03 as it stands (up to the SEDA section).
src <- parse(file.path(HO_DIR, "R", "03_build_panels.R"))
stop_at <- which(vapply(src, function(e) is.call(e) && identical(e[[1]], as.name("<-")) && identical(e[[2]], as.name("seda")), TRUE))[1]
E <- new.env(parent = globalenv())
cfg <- parse(file.path(HO_DIR, "R", "00_config.R")); cfg <- cfg[!vapply(cfg, function(e) is.call(e) && identical(e[[1]], as.name("for")), TRUE)]
for (e in cfg) eval(e, E)
skip <- function(e) { t <- paste(deparse(e), collapse = " "); grepl("^source\\(|^log_file|^suppressPackage", t) }
E$log_file <- lg
for (e in src[seq_len(stop_at - 1)]) if (!skip(e)) eval(e, E)
panel <- E$panel
stored <- read_fst(file.path(HO_DIR, "data", "derived", "panel_absence_district_sy.fst"), as.data.table = TRUE)
# check: the rebuilt hazard panel equals the stored one on every shared district-year and column
cc <- setdiff(intersect(names(panel), names(stored)), c("n_abs", "n_enr", "n_sch", "source", "chronic_abs_pct"))
chk <- merge(stored[, .(leaid, sy)], panel[, ..cc], by = c("leaid", "sy")); setkey(chk, leaid, sy); st2 <- stored[, ..cc]; setkey(st2, leaid, sy)
stopifnot(isTRUE(all.equal(chk, st2, check.attributes = FALSE)))
say("rebuilt hazard panel equals the stored panel on ", nrow(chk), " district-years and ", length(cc), " columns", log = lg)

keep18 <- stored[sy %in% c(2018, 2021:2023), .(leaid, sy, n_abs, n_enr, n_sch, chronic_abs_pct, source)]
new[, st := substr(leaid, 1, 2)]
add <- new[status == "0 kept"][!low, on = c("st", "sy")]
absn <- rbind(cbind(keep18, version = "main"),
              add[, .(leaid, sy, n_abs, n_enr = ccd_enr, n_sch = ccd_schools, chronic_abs_pct = pct, source = "EDFacts district file / CCD enrollment (10%+ of days)", version = fifelse(sy == 2018, "file18", "main"))])
stopifnot(all(absn$chronic_abs_pct >= 0 & absn$chronic_abs_pct <= 100), !anyDuplicated(absn[, .(leaid, sy, version)]))
p10 <- merge(panel, absn, by = c("leaid", "sy"), allow.cartesian = TRUE)
write_fst(p10, file.path(DER10, "panel_10pct.fst"), compress = 75)
cov <- merge(panel[, .(hazard_districts = .N), by = sy], p10[, .(districts = .N, states = uniqueN(state_fips), students = sum(n_enr), mean_pct = round(mean(chronic_abs_pct), 2), pooled_pct = round(100 * sum(n_abs) / sum(n_enr), 2)), by = .(sy, version)], by = "sy")
print(cov[order(sy, version)]); fwrite(cov[order(sy, version)], file.path(OUT10, "coverage_by_year.csv"))
file_cov <- new[, .(districts_in_file = .N, no_ccd_enrollment = sum(status == "2 no CCD enrollment"), above_100pct = sum(status == "3 above 100%"), kept = sum(status == "0 kept")), by = sy]
file_cov[, matched_to_hazards := new[status == "0 kept"][panel[, .(leaid, sy)], on = c("leaid", "sy"), nomatch = NULL][, .N, by = sy][file_cov, on = "sy", N]]
print(file_cov); fwrite(file_cov, file.path(OUT10, "new_files_matching.csv"))
u <- new[status == "0 kept"][!panel, on = c("leaid", "sy")]; cat("students in kept but unmatched districts, share by year\n"); print(u[, .(students = sum(ccd_enr)), by = sy][new[status == "0 kept", .(all = sum(ccd_enr)), by = sy], on = "sy"][, .(sy, pct = round(100 * students / all, 1))])
