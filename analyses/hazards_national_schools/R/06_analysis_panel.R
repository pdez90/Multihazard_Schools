# ============================================================
# 06_analysis_panel.R -- joins outcome, exposure (this year and next year) and fixed school strata;
# prints missing-value counts and school-point vs district agreement BEFORE any model.
#
# Strata, one value per school (cut points: hazards_outcomes R/08 median split for poverty, SchoolDistricts R/12 quartiles
# for race/ethnicity shares, NCES locale groups):
#   poverty   free or reduced-price lunch (FRPL) share, fall 2013 (before most schools joined universal meals), in states
#             where at least 90% of schools with enrollment report it and the share of schools at 99% or more is under 20%;
#             elsewhere (and for schools without a fall 2013 value) district child poverty, SAIPE, mean 2010-2019. Each split at its own median.
#   poverty_saipe  the SAIPE split for every school
#   race      mean share of enrollment, falls 2017 and 2021, quartiles
#   level     most frequent CCD level; locale  most frequent NCES locale group
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R")); source(file.path(HN_DIR, "R", "functions.R")); options(width = 220)
lg <- file.path(LOG_DIR, "06_analysis_panel.log"); unlink(lg)
K <- read_fst(file.path(DERIVED_DIR, "outcome_kept.fst"), as.data.table = TRUE); X <- read_fst(file.path(DERIVED_DIR, "exposure_points_sy.fst"), as.data.table = TRUE); SP <- read_fst(file.path(DERIVED_DIR, "school_points.fst"), as.data.table = TRUE); PD <- read_fst(file.path(DERIVED_DIR, "point_district.fst"), as.data.table = TRUE)
d <- merge(K[, .(ncessch, sy, st, leaid, pct, n_abs, enrollment, source, def10, virtual, school_type)], SP, by = c("ncessch", "sy"), all.x = TRUE)
say("school-years kept in step 02: ", nrow(d), "; without coordinates (dropped): ", sum(is.na(d$pid)), log = lg); d <- d[!is.na(pid)]
fwrite(data.table(sy = sort(unique(d[def10 == TRUE]$sy))), file.path(DERIVED_DIR, "main_years.csv"))
ex <- setdiff(names(X), c("pid", "sy")); d <- merge(d, X, by = c("pid", "sy"), all.x = TRUE)
lv <- grep("^(heat|smoke|ozone|storm|burn|heat_smoke|smoke_ozone)_sch_p$", ex, value = TRUE); L <- X[, c("pid", "sy", lv), with = FALSE]; L[, sy := sy - 1L]; setnames(L, lv, paste0("lead_", lv)); d <- merge(d, L, by = c("pid", "sy"), all.x = TRUE)
g <- merge(d[, .(ncessch, sy, pid)], PD[, .(pid, sy = year, join_id)], by = c("pid", "sy"), all.x = TRUE)[order(ncessch, sy)][, .(geo = { v <- join_id[!is.na(join_id)]; if (length(v)) v[length(v)] else NA_character_ }), by = ncessch]
d <- merge(d, g, by = "ncessch"); d[is.na(geo), geo := leaid]; d[, `:=`(state_sy = paste(st, sy), def_state_sy = paste(def10, st, sy), geo_sy = paste(geo, sy))]
say("schools whose CCD district is not the district polygon holding them (charters and others): ", round(100 * d[, .SD[.N], by = ncessch][, mean(leaid != geo)], 1), "%", log = lg)

# ---- missing is not zero ----
m <- d[, c(.(school_years = .N, outside_lower48 = sum(st %in% NON_CONUS)), lapply(.SD, function(v) sum(is.na(v)))), by = sy, .SDcols = c(paste0(HAZ, "_sch_p"), "atleast_2_sch_p", paste0(HAZ, "_sch_d"))][order(sy)]; cat("\nschool-years set to missing (would be 0 in the national daily file)\n"); print(m); fwrite(m, file.path(OUT_DIR, "missing_exposure_by_year.csv"))
m2 <- d[is.na(heat_sch_p) & !st %in% NON_CONUS, .(school_years = .N, districts = uniqueN(geo)), by = sy][order(sy)]; cat("heat missing inside the lower 48\n"); print(m2)
cat("schools with a virtual flag of fully virtual (1), 10%-years:\n"); print(d[def10 == TRUE, .N, by = virtual])

# ---- strata ----
ccd <- rbindlist(lapply(CCD_FALLS, function(y) fread(file.path(RAW_DIR, "ccd", sprintf("directory_%d.csv", y)), select = c("year", "ncessch", "enrollment", "free_or_reduced_price_lunch", "school_level", "urban_centric_locale"), colClasses = list(character = "ncessch"))))
ccd[, `:=`(ncessch = pad(ncessch, 12), fr = fifelse(free_or_reduced_price_lunch >= 0 & enrollment > 0, pmin(1, free_or_reduced_price_lunch / enrollment), NA_real_))]; ccd <- ccd[ncessch %in% d$ncessch]
r <- ccd[year == 2013 & enrollment >= 10, .(schools = .N, reported = mean(!is.na(fr)), full = mean(fr >= .99, na.rm = TRUE)), by = .(st = substr(ncessch, 1, 2))][order(st)]; r[, frpl_ok := reported >= .9 & full < .2]; fwrite(r, file.path(OUT_DIR, "strata_frpl_reliability.csv")); cat("\nstates where FRPL is not used (fall 2013)\n"); print(r[frpl_ok == FALSE])
mode1 <- function(v) { v <- v[!is.na(v)]; if (!length(v)) NA_integer_ else as.integer(names(which.max(table(v)))) }
cc <- ccd[, .(level = mode1(school_level), loc = mode1((urban_centric_locale %/% 10L)[urban_centric_locale > 0]), frpl = fr[year == 2013][1]), by = ncessch]
cc[!substr(ncessch, 1, 2) %in% r[frpl_ok == TRUE]$st, frpl := NA]
sp <- read_fst(PANEL_FST, columns = c("join_id", "year", "est_population_5_17_poverty_pct"), as.data.table = TRUE)[year %in% 2010:2019, .(saipe = mean(est_population_5_17_poverty_pct, na.rm = TRUE)), by = .(geo = join_id)]
rc <- rbindlist(lapply(RACE_FALLS, function(y) fread(file.path(RAW_DIR, "ccd", sprintf("race_%d.csv", y)), colClasses = list(character = "ncessch"))))[race %in% c(1:4, 99) & enrollment >= 0]; rc <- dcast(rc, ncessch + year ~ race, value.var = "enrollment", fill = 0); setnames(rc, as.character(c(1:4, 99)), c("white", "black", "hispanic", "asian", "tot"))
rc <- rc[tot >= 10, lapply(.SD, function(v) mean(v / tot)), by = .(ncessch = pad(ncessch, 12)), .SDcols = c("white", "black", "hispanic", "asian")]
S <- merge(merge(merge(unique(d[, .(ncessch, geo)]), cc, by = "ncessch", all.x = TRUE), sp, by = "geo", all.x = TRUE), rc, by = "ncessch", all.x = TRUE); S10 <- S[ncessch %in% d[def10 == TRUE]$ncessch]
mf <- median(S10$frpl, na.rm = TRUE); ms <- median(S10$saipe, na.rm = TRUE); S[, s_poverty_saipe := fifelse(saipe > ms, "2 higher", "1 lower")]; S[, s_poverty := fifelse(!is.na(frpl), fifelse(frpl > mf, "2 higher", "1 lower"), s_poverty_saipe)]; S[, pov_source := fifelse(!is.na(frpl), "FRPL", fifelse(!is.na(saipe), "SAIPE", "none"))]
for (v in c("black", "hispanic", "asian", "white")) { q <- quantile(S10[[v]], c(.25, .5, .75), na.rm = TRUE); cat(v, "quartile cut points:", round(q, 4), "\n"); S[, (paste0("s_", v)) := paste0("Q", findInterval(get(v), q, left.open = TRUE) + 1L)]; S[is.na(get(v)), (paste0("s_", v)) := NA] }
S[, s_level := c("1 elementary", "2 middle", "3 high")[match(level, 1:3)]]; S[, s_locale := c("1 city", "2 suburb", "3 town", "4 rural")[loc]]
cat("medians: FRPL", round(mf, 4), " SAIPE", round(ms, 4), "\n"); print(S[ncessch %in% S10$ncessch, .N, by = pov_source]); cat("schools classed the same by SAIPE and by the main poverty split:", round(100 * S[, mean(s_poverty == s_poverty_saipe, na.rm = TRUE)], 1), "%\n")
print(S[ncessch %in% S10$ncessch, lapply(.SD, function(v) sum(is.na(v))), .SDcols = patterns("^s_")])
d <- merge(d, S[, c("ncessch", "saipe", grep("^s_", names(S), value = TRUE)), with = FALSE], by = "ncessch"); write_fst(d, file.path(DERIVED_DIR, "analysis_panel.fst"))

# ---- school point vs district ----
D <- d[def10 == TRUE]; A <- rbindlist(lapply(names(WINDOWS), function(w) rbindlist(lapply(c(HAZ, "heat_smoke", "smoke_ozone", "exactly_1", "atleast_2"), function(h) { p <- D[[paste(h, w, "p", sep = "_")]]; q <- D[[paste(h, w, "d", sep = "_")]]; k <- !is.na(p) & !is.na(q); f <- D$ncessch[k]
  data.table(window = w, exposure = h, n = sum(k), mean_school = mean(p[k]), mean_district = mean(q[k]), mean_diff = mean(p[k] - q[k]), r = cor(p[k], q[k]), r_within_school = suppressWarnings(cor(p[k] - ave(p[k], f), q[k] - ave(q[k], f))), pct_equal = 100 * mean(p[k] == q[k])) }))))
fwrite(A, file.path(OUT_DIR, "agreement_school_vs_district.csv")); cat("\nschool point minus district, 10%-definition years\n"); print(A[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 3) else v)])
Z <- rbindlist(lapply(c(HAZ, "heat_smoke", "smoke_ozone", "heat_ozone", "exactly_1", "atleast_2"), function(h) D[, { v <- get(paste0(h, "_sch_p")); .(exposure = h, mean = mean(v, na.rm = TRUE), p50 = as.numeric(median(v, na.rm = TRUE)), p90 = quantile(v, .9, na.rm = TRUE), max = max(v, na.rm = TRUE), pct_any = 100 * mean(v > 0, na.rm = TRUE)) }, by = sy])); fwrite(Z, file.path(OUT_DIR, "exposure_by_year.csv")); cat("\nhazard days per proxy school year, school point\n"); print(dcast(Z, exposure ~ sy, value.var = "mean")[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)])
say("analysis panel: ", nrow(d), " school-years; main years ", paste(sort(unique(D$sy)), collapse = " "), ": ", nrow(D), " school-years, ", uniqueN(D$ncessch), " schools, ", uniqueN(D$geo), " districts", log = lg)
