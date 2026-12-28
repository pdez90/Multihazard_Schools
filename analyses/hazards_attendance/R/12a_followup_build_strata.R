# ============================================================
# 12a_followup_build_strata.R -- FOLLOW-UP. One fixed stratum per school (and per district), defined within each city.
#   poverty   free / reduced-price lunch (FRPL) share of enrollment, mean of falls 2009-2013 (before universal meals), CCD.
#             Median split (as in the original study, hazards_outcomes R/08) and tertiles. Districts: RI = SAIPE child poverty,
#             mean 2010-2019; NYC community districts = enrollment-weighted school FRPL (SAIPE has NYC as one district).
#   race      share Black, Hispanic, Asian, White of enrollment, mean of falls 2009-2019; tertiles (original: quartiles).
#   level     most frequent CCD school level; locale (RI) most frequent NCES locale; borough (NYC) from the school code.
#   cooling   NYC only: share of regular classrooms with working A/C by building (DOE survey of 2015-16, Council report of January
#             2017), schools matched to buildings with the October 2016 report; split at the median. Needs poppler's pdftotext,
#             called from R; the parsed table is kept in data/derived/nyc_ac_by_school.csv.
# Outputs: data/derived/strata_school.csv, strata_district.csv; output/followup_D_strata_description.csv
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R")); source(file.path(HA_DIR, "R", "functions.R"))
D <- file.path(RAW_DIR, "ccd_strata"); rd <- function(k) rbindlist(lapply(list.files(D, paste0("^", k, "_"), full.names = TRUE), fread, colClasses = list(character = "ncessch")), fill = TRUE)
dir <- rd("directory"); race <- rd("race"); stopifnot(uniqueN(dir[, .(substr(ncessch, 1, 2), year)]) == 30, uniqueN(race[, .(substr(ncessch, 1, 2), year)]) == 30)
M <- unique(read_fst(file.path(DERIVED_DIR, "school_year_match.fst"), as.data.table = TRUE)[!is.na(ncessch) & student_days > 0, .(place, unit, sy, year = fall, ncessch, w = student_days, district)])
top <- function(x, w) { z <- tapply(w, x, sum); if (!length(z)) NA_character_ else names(z)[which.max(z)] }
A <- merge(M, dir[, .(ncessch, year, enr = enrollment, frpl = free_or_reduced_price_lunch, lev = school_level, loc = urban_centric_locale)], by = c("ncessch", "year"), all.x = TRUE)
R <- dcast(race[race %in% c(1:4, 99) & enrollment >= 0], ncessch + year ~ race, value.var = "enrollment", fun.aggregate = sum, fill = 0)
setnames(R, as.character(c(1:4, 99)), c("white", "black", "hispanic", "asian", "tot")); A <- merge(A, R, by = c("ncessch", "year"), all.x = TRUE)
A[!(frpl >= 0 & enr > 0), frpl := NA]; A[, fs := pmin(1, frpl / enr)]
wm <- function(x, w) if (any(!is.na(x) & w > 0)) weighted.mean(x, w, na.rm = TRUE) else NA_real_
LV <- c(`1` = "elementary", `2` = "middle", `3` = "high", `4` = "other", `-1` = "other", `-2` = "other", `0` = "other", `5` = "other", `6` = "other", `7` = "other")
S <- A[order(sy), .(district = district[.N], frpl = mean(fs[year <= 2013], na.rm = TRUE), black = mean((black / tot)[year <= 2019 & tot > 0], na.rm = TRUE), hispanic = mean((hispanic / tot)[year <= 2019 & tot > 0], na.rm = TRUE),
  asian = mean((asian / tot)[year <= 2019 & tot > 0], na.rm = TRUE), white = mean((white / tot)[year <= 2019 & tot > 0], na.rm = TRUE), level4 = unname(LV[top(lev[!is.na(lev)], w[!is.na(lev)])]), lc = top((loc %/% 10)[!is.na(loc) & loc > 0], w[!is.na(loc) & loc > 0])), by = .(place, unit)]
for (v in c("frpl", "black", "hispanic", "asian", "white")) S[is.nan(get(v)), (v) := NA]
S[, locale := c(`1` = "city", `2` = "suburb", `3` = "town", `4` = "rural")[lc]][place == "NYC", locale := NA]; S[, lc := NULL]
S[place == "NYC", borough := c(M = "Manhattan", X = "Bronx", K = "Brooklyn", Q = "Queens", R = "Staten Island")[substr(unit, 3, 3)]]
# --- NYC classroom air conditioning
F <- file.path(DERIVED_DIR, "nyc_ac_by_school.csv"); if (nzchar(Sys.which("pdftotext"))) {
  tx <- function(f) system2("pdftotext", c("-layout", shQuote(file.path(RAW_DIR, "cooling", f)), "-"), stdout = TRUE)
  b <- trimws(tx("nyc_ac_2017_01.pdf")); b <- b[grepl("^[MXKQR][0-9]{3}\\s.*[0-9]+%$", b)]; B <- data.table(building = substr(b, 1, 4), pct_ac = as.numeric(sub(".*\\s([0-9]+)%$", "\\1", b)), rooms = as.numeric(sub(".*\\s([0-9]+)\\s+[0-9]+%$", "\\1", b)))
  cat("buildings with an A/C share:", nrow(B), "distinct:", uniqueN(B$building), "\n"); B <- B[, .SD[1], by = building]
  k <- trimws(tx("nyc_ac_2016_10.pdf")); k <- k[grepl("^[0-9]{2}[MXKQR][0-9]{3}\\s.*\\s[MXKQR][0-9]{3}$", k)]; K <- unique(data.table(unit = substr(k, 1, 6), building = substr(k, nchar(k) - 3, nchar(k)))); cat("school-building pairs:", nrow(K), "schools:", uniqueN(K$unit), "\n")
  W <- merge(K, B, by = "building")[rooms > 0, .(pct_ac = weighted.mean(pct_ac, rooms), buildings = .N), by = unit]; fwrite(W, F) }
S <- merge(S, fread(F)[, .(unit, pct_ac)], by = "unit", all.x = TRUE); S[place != "NYC", pct_ac := NA]
# --- cut points over the schools in the main sample
used <- rbindlist(lapply(c("NYC", "RI"), function(p) { d <- main_sample(load_panel("school", p)); d[, .(place = p, days = .N, student_days = sum(enrolled)), by = unit] }))
S <- merge(used, S, by = c("place", "unit"), all.x = TRUE)
med <- function(x, a, b) ifelse(is.na(x), NA, ifelse(x > median(x, na.rm = TRUE), b, a)); ter <- function(x) { q <- quantile(x, c(1, 2) / 3, na.rm = TRUE); ifelse(is.na(x), NA, ifelse(x <= q[1], "1 low", ifelse(x <= q[2], "2 middle", "3 high"))) }
S[, `:=`(s_poverty2 = med(frpl, "1 lower poverty", "2 higher poverty"), s_poverty3 = ter(frpl), s_black = ter(black), s_hispanic = ter(hispanic), s_asian = ter(asian), s_white = ter(white)), by = place]
S[place == "NYC", s_cooling := med(pct_ac, "2 less A/C", "1 more A/C")]
S[, s_level := c(elementary = "1 elementary", middle = "2 middle", high = "3 high", other = "4 other")[level4]]; S[, s_place := fifelse(place == "RI", c(city = "1 city", suburb = "2 suburb", town = "3 town", rural = "4 rural")[locale], c(Brooklyn = "1 Brooklyn", Manhattan = "2 Manhattan", Bronx = "3 Bronx", Queens = "4 Queens", `Staten Island` = "5 Staten Island")[borough])]
fwrite(S, file.path(DERIVED_DIR, "strata_school.csv"))
# --- districts
e <- new.env(); load(file.path(MAIN_DERIVED, "district_saipe_panel_final.RData"), e); z <- as.data.frame(e[[ls(e)[1]]]); z <- as.data.table(z[, c("year", "leaid_saipe", "fips", "est_population_5_17_poverty_pct")]); rm(e)
z <- z[as.integer(fips) == 44 & year %in% 2010:2019, .(pov = mean(est_population_5_17_poverty_pct, na.rm = TRUE)), by = .(district = as.character(as.integer(leaid_saipe)))]
dd <- rbind(z[district %in% unique(main_sample(load_panel("district", "RI"))$district), .(place = "RI", district, pov)], S[place == "NYC" & !is.na(frpl), .(place = "NYC", pov = weighted.mean(frpl, student_days)), by = .(district = sprintf("%02d", as.integer(district)))][district %in% unique(main_sample(load_panel("district", "NYC"))$district)])
dd[, `:=`(s_poverty2 = med(pov, "1 lower poverty", "2 higher poverty"), s_poverty3 = ter(pov)), by = place]; fwrite(dd, file.path(DERIVED_DIR, "strata_district.csv"))
# --- description, with Rhode Island reporting completeness
P <- load_panel("school", "RI")[date >= MAIN_START & date <= MAIN_END]; rc <- P[, .(place = "RI", rep = mean(status == "reported"), inmain = mean(main == TRUE)), by = unit]; S <- merge(S, rc, by = c("place", "unit"), all.x = TRUE)
O <- rbindlist(lapply(grep("^s_", names(S), value = TRUE), function(v) S[, .(variable = sub("^s_", "", v), schools = .N, student_days = sum(student_days), mean_frpl = mean(frpl, na.rm = TRUE), mean_black = mean(black, na.rm = TRUE), mean_hispanic = mean(hispanic, na.rm = TRUE), mean_asian = mean(asian, na.rm = TRUE), mean_white = mean(white, na.rm = TRUE), mean_pct_classrooms_ac = mean(pct_ac, na.rm = TRUE),
  pct_school_days_reported = 100 * mean(rep), pct_school_days_in_main_sample = 100 * mean(inmain)), by = .(place, stratum = get(v))]))
O <- O[!(place == "RI" & variable == "cooling")]; O[is.na(stratum), stratum := "not classified (left out)"]; setorder(O, place, variable, stratum); fwrite(O, file.path(OUT_DIR, "followup_D_strata_description.csv")); options(width = 220)
print(O[, lapply(.SD, function(x) if (is.numeric(x)) signif(x, 3) else x)], nrows = 200); print(dd[, .N, by = .(place, s_poverty2)]); print(S[, lapply(.SD, function(x) round(quantile(x, c(1/3, .5, 2/3), na.rm = TRUE), 3)), by = place, .SDcols = c("frpl", "black", "hispanic", "asian", "white", "pct_ac")])
print(dcast(S[place=="NYC"], s_cooling ~ s_poverty2, value.var = "unit", fun.aggregate = length))
