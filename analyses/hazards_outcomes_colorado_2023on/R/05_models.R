# 05_models.R -- hazards and school outcomes from 2023-24, and whether cooling changes them.
#   y_st = b H_st + g H_st x NoCooling_s + school + year + e     SE clustered by district
# Each school is compared with itself across school years, relative to other Colorado schools in the
# same year. Main sample: 2023-24 to 2025-26. Choices fixed before results were seen:
#   primary hazards  heat90 (days >= 90 F), pm15 (PM2.5 > 15), smoke5 (smoke >= 5 ug/m3), oz70
#   primary outcomes absence rate, chronic absenteeism;  CMAS score as the learning outcome
#   primary modifier little or no cooling (for every hazard); ducted air for PM2.5 and smoke
# Benjamini-Hochberg q-values within each block of the primary table.
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R")); suppressMessages(library(fixest)); setFixest_notes(FALSE)
ch <- list(character = c("ncessch", "cde_dist", "cde_sch"))
b <- fread(file.path(DER_DIR, "school_buildings.csv"), colClasses = ch); a <- fread(file.path(DER_DIR, "panel_attendance.csv"), colClasses = list(character = c("cde_dist", "cde_sch")))
cm <- fread(file.path(DER_DIR, "panel_cmas.csv"), colClasses = list(character = c("cde_dist", "cde_sch"))); ex <- fread(file.path(DER_DIR, "school_year_exposures.csv"), colClasses = list(character = "ncessch"))
bn <- fread(file.path(DER_DIR, "school_year_burn.csv"), colClasses = list(character = "ncessch"))
b <- b[!(virtual %in% c(1, 3))]   # drop virtual schools (1 = fully, 3 = primarily virtual)
LAB <- c(heat90 = "Days at or above 90 F", heat80 = "Days at or above 80 F", heat = "Extreme heat days (local 95th pct and 90 F)", pm15 = "Days with PM2.5 > 15", pm35 = "Days with PM2.5 > 35", pm25_mean = "Mean PM2.5 (per 1 ug/m3)",
  smoke5 = "Days with smoke >= 5 ug/m3", smoke1 = "Days with smoke >= 1 ug/m3", smoke_mean = "Mean smoke (per 1 ug/m3)", smokypm = "Smoky days with PM2.5 > 15", oz70 = "Days with ozone >= 70 ppb", oz60 = "Days with ozone >= 60 ppb", heat_smoke = "Warm (80 F) and smoky days",
  cold0 = "Days at or below 0 F", wet25 = "Days with 1+ inch precipitation", burn10 = "Wildfire disaster within 10 km (days)")
UNIT <- setNames(rep(5, length(LAB)), names(LAB)); UNIT[c("pm25_mean", "smoke_mean", "pm35", "oz70", "heat", "heat_smoke", "smokypm", "wet25")] <- 1
mk <- function(p, win = "att", days_ = "all") { x <- merge(p, b[, setdiff(names(b), c("cde_dist", "cde_sch", "school_name")), with = FALSE], by = "school_id"); x <- merge(x, ex[window == win & days == days_], by = c("ncessch", "sy"))
  x <- merge(x, bn[, .(ncessch, sy, burn10)], by = c("ncessch", "sy"), all.x = TRUE); x[is.na(burn10), burn10 := 0L]
  # exposure needs a monitor within 50 km on at least 75% of days for PM2.5 and ozone
  for (v in c("pm15", "pm35", "pm25_mean", "smokypm")) x[pm_cov < .75, (v) := NA]; for (v in c("oz70", "oz60")) x[oz_cov < .6, (v) := NA]
  for (v in c("smoke1", "smoke5", "smoke_mean", "smokypm", "heat_smoke")) x[sm_cov < .75, (v) := NA]   # and modeled smoke on at least 75% of days
  # little or no cooling: under $2 of cooling equipment per sq ft; Denver's published lists and dates override it
  # and switch a school to "cooled" from the year its project finished
  x[, nocool := as.integer(cool_psf < 2)]; x[dps_uncooled_2024 == 1, nocool := 1L]; x[!is.na(dps_cooled_sy), nocool := as.integer(sy < dps_cooled_sy)]
  x[, `:=`(nocool1 = as.integer(cool_psf < 1), nocool3 = as.integer(cool_psf < 3), nocentral = as.integer(central_cooling == 0), noduct = as.integer(ducted_air == 0))]; x }
Pa <- mk(a); Pc <- mk(cm, "test"); Pc[, `:=`(cell = paste(school_id, subject, grade), yg = paste(sy, subject, grade))]
OUT <- list(absence = list(d = Pa, y = "absence", fe = "school_id + sy", w = NULL, l = "Absence rate (% of days)"), chronic = list(d = Pa[!is.na(chronic)], y = "chronic", fe = "school_id + sy", w = NULL, l = "Chronic absenteeism (% of students)"),
  excused = list(d = Pa, y = "excused_pct", fe = "school_id + sy", w = NULL, l = "Excused absence (% of days)"), unexcused = list(d = Pa, y = "unexcused_pct", fe = "school_id + sy", w = NULL, l = "Unexcused absence (% of days)"),
  cmas = list(d = Pc, y = "mss", fe = "cell + yg", w = ~n, l = "CMAS scale score (points)"))
one <- function(o, h, yrs = 2024:2026, mod = NULL, ctrl = NULL, cl = "cde_dist", w = o$w, fe = o$fe, d = o$d) { d <- d[sy %in% yrs]; d <- d[!is.na(get(h))]; d[, H := get(h) / UNIT[[h]]]; cl <- as.formula(paste("~", cl))
  if (uniqueN(d$sy) < 2 || uniqueN(d[get(h) > 0, .(school_id, sy)]) < 30) return(NULL)
  rhs <- if (is.null(mod)) "H" else { d[, M := get(mod)]; "H + i(M, H, ref = 0) + M" }; if (length(ctrl)) rhs <- paste(rhs, "+", paste(ctrl, collapse = " + "))
  arg <- list(as.formula(paste(o$y, "~", rhs, "|", fe)), data = d, cluster = cl); if (!is.null(w)) arg$weights <- w
  f <- tryCatch(do.call(feols, arg), error = function(e) { message("model failed: ", o$l, " on ", h, if (!is.null(mod)) paste(" by", mod), ": ", conditionMessage(e)); NULL }); if (is.null(f) || !"H" %in% names(coef(f))) return(NULL); V <- vcov(f); g <- function(L, term) { e <- sum(coef(f)[names(L)] * L); s <- sqrt(drop(t(L) %*% V[names(L), names(L), drop = FALSE] %*% L)); df <- degrees_freedom(f, "t"); data.table(term, est = e, se = s, lo = e - qt(.975, df) * s, hi = e + qt(.975, df) * s, p = 2 * pt(-abs(e / s), df)) }
  k <- grep("^M::1:H", names(coef(f)), value = TRUE)
  r <- if (is.null(mod)) g(c(H = 1), "all schools") else { if (!length(k)) return(NULL); rbind(g(c(H = 1), "feature absent"), g(setNames(c(1, 1), c("H", k)), "feature present"), g(setNames(1, k), "difference")) }
  r[, `:=`(outcome = o$l, hazard = h, label = LAB[[h]], per = UNIT[[h]], modifier = if (is.null(mod)) "" else mod, years = paste(range(yrs), collapse = "-"), n = nobs(f), schools = uniqueN(d$school_id), schools_feature = if (is.null(mod)) NA_integer_ else uniqueN(d[M == 1, school_id]), districts = uniqueN(d$cde_dist))][] }
PRI <- c("heat90", "pm15", "smoke5", "oz70"); ALL <- names(LAB)
# ---- 1. all hazards, all schools
t1 <- rbindlist(lapply(OUT, function(o) rbindlist(lapply(ALL, function(h) one(o, h))))); t1[, primary := hazard %in% PRI]
t1[primary == TRUE & outcome %in% c(OUT$absence$l, OUT$chronic$l, OUT$cmas$l), q := p.adjust(p, "BH")]; fwrite(t1, file.path(OUT_DIR, "Table1_hazards_all_schools.csv"))
# ---- 2. by cooling and by ducted air
t2 <- rbindlist(lapply(OUT[c("absence", "chronic", "cmas")], function(o) rbindlist(lapply(c(PRI, "heat80", "heat_smoke", "cold0"), function(h) rbindlist(lapply(c("nocool", "nocool1", "nocool3", "nocentral", if (h %in% c("pm15", "smoke5")) "noduct"), function(m) one(o, h, mod = m)))))))
t2[term == "difference" & modifier == "nocool" & hazard %in% PRI, q := p.adjust(p, "BH")]; fwrite(t2, file.path(OUT_DIR, "Table2_by_cooling_and_ducted_air.csv"))
# ---- 3. sensitivity for the primary rows
S <- list(main = list(), adds_2022_23 = list(yrs = 2023:2026), district_trend = list(fe2 = "+ cde_dist[sy]"), climate_controls = list(ctrl = c("tmax_mean", "cold0", "wet25")), student_weighted = list(w = ~students), cluster_county = list(cl = "county_code"), no_denver = list(sub = quote(cde_dist != "0880")), assessed_only = list(sub = quote(any_modeled == 0)), not_charter = list(sub = quote(charter == 0)), exact_name_links = list(sub = quote(score == 1)))
t3 <- rbindlist(lapply(names(S), function(k) { s <- S[[k]]; rbindlist(lapply(OUT[c("absence", "chronic", "cmas")], function(o) rbindlist(lapply(PRI, function(h) { d <- o$d; if (!is.null(s$sub)) d <- d[eval(s$sub)]
  A <- list(o = o, h = h, d = d, ctrl = s$ctrl); if (!is.null(s$yrs)) A$yrs <- s$yrs; if (!is.null(s$cl)) A$cl <- s$cl; if (!is.null(s$w)) A$w <- if (o$y == "mss") ~n else s$w; if (!is.null(s$fe2)) A$fe <- paste(o$fe, s$fe2)
  r <- rbind(do.call(one, A), do.call(one, c(A, mod = "nocool"))[term == "difference"]); r[, check := k]; r })))) })); 
# weekday-only exposure and next year's exposure as a placebo
Pw <- mk(a, days_ = "weekday"); t3w <- rbindlist(lapply(c("absence", "chronic"), function(k) rbindlist(lapply(PRI, function(h) one(OUT[[k]], h, d = Pw[!is.na(get(OUT[[k]]$y))])[, check := "weekday_exposure"]))))
exL <- copy(ex)[, sy := sy - 1L]; bk <- ex; ex <- exL; PL <- mk(a); PLc <- mk(cm, "test")[, `:=`(cell = paste(school_id, subject, grade), yg = paste(sy, subject, grade))]; ex <- bk; t3l <- rbindlist(lapply(c("absence", "cmas"), function(k) rbindlist(lapply(PRI, function(h) { r <- one(OUT[[k]], h, yrs = 2023:2025, d = if (k == "cmas") PLc else PL); if (is.null(r)) NULL else r[, check := "placebo_next_year"] }))))
# monitor hazards scaled up for days with no reading (Colorado sent AirNow no data on 28 Nov-10 Dec 2023 and a few other days)
Ps <- copy(Pa)[, `:=`(pm15 = pm15 / pm_cov, oz70 = oz70 / oz_cov)]; t3s <- rbindlist(lapply(c("absence", "chronic"), function(k) rbindlist(lapply(c("pm15", "oz70"), function(h) one(OUT[[k]], h, d = Ps[!is.na(get(OUT[[k]]$y))])[, check := "scaled_for_missing_days"]))))
t3 <- rbind(t3, t3w, t3l, t3s, fill = TRUE); fwrite(t3, file.path(OUT_DIR, "Table3_sensitivity.csv"))
# ---- 4. exposure summary
xs <- Pa[, .(schools = uniqueN(school_id), nocool = mean(nocool), absence = mean(absence), chronic = mean(chronic, na.rm = TRUE)), by = sy][order(sy)]
xd <- melt(Pa, id.vars = c("school_id", "sy"), measure.vars = intersect(ALL, names(Pa)))[, .(mean = mean(value, na.rm = TRUE), p90 = quantile(value, .9, na.rm = TRUE), max = max(value, na.rm = TRUE), pct_with_any = 100 * mean(value > 0, na.rm = TRUE), pct_missing = 100 * mean(is.na(value))), by = .(hazard = variable, sy)][order(hazard, sy)]
ws <- melt(Pa[sy >= 2024], id.vars = c("school_id", "sy"), measure.vars = intersect(ALL, names(Pa)))[, .(value, sy, variable, dm = value - mean(value)), by = .(school_id, v2 = variable)][, dm2 := dm - mean(dm, na.rm = TRUE), by = .(sy, v2)][, .(within_sd = sd(dm2, na.rm = TRUE)), by = .(hazard = v2)]
fwrite(xs, file.path(OUT_DIR, "Table0_sample.csv")); fwrite(merge(xd, ws, by = "hazard"), file.path(OUT_DIR, "Table0_exposure_summary.csv"))
print(xs); print(ws)
