# ============================================================
# 09_followup_day_counts.R -- FOLLOW-UP, specified after the main results were seen.
# Why are there so few heat and smoke school days? Counts distinct dates from all calendar days down to the analysis sample.
#   output/followup_A_funnel.csv, _by_month.csv, _by_year.csv, _definitions.csv, _heat_threshold.csv, _smoke_check.csv
# A date counts as "any" when one or more schools are exposed and as "10%" when at least 10% of the place's schools are.
# Stages up to "term" use every matched school of that school year, whether or not it reported that day; NYC attendance files end
# in June 2021, so later NYC dates use the 2020-21 schools.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
source(file.path(HA_DIR, "R", "functions_followup.R")); suppressPackageStartupMessages(library(fst))
tm <- c2f(rd_pt("tmax")); sm <- rd_pt("smoke"); o3 <- rd_pt("ozone"); st <- rd_pt("geo")
p90 <- rowq(tm[, base_cols], .90); p95 <- rowq(tm[, base_cols], .95)
m <- read_fst(file.path(DERIVED_DIR, "school_year_match.fst"), as.data.table = TRUE)[!is.na(pid), .(place, unit, sy, pid)]
gh <- function(s) { x <- fread(file.path(RAW_DIR, "ghcn", paste0(s, ".csv"))); x[, date := as.IDate(DATE)]; if (!"ADPT" %in% names(x)) return(NULL); x[date >= DATE_MIN & date <= DATE_MAX & !is.na(ADPT), .(date, dp = as.numeric(ADPT) / 10, st = s)] }
# Rothfusz heat index (F) with the simple formula below 80 F; dew point = daily mean at the airport, so this is approximate
hi_f <- function(tf, dpc) { tc <- f2c(tf); rh <- pmin(100, 100 * exp(17.625 * dpc / (243.04 + dpc) - 17.625 * tc / (243.04 + tc)))
  a <- 0.5 * (tf + 61 + (tf - 68) * 1.2 + rh * 0.094); b <- -42.379 + 2.04901523 * tf + 10.14333127 * rh - .22475541 * tf * rh - .00683783 * tf^2 - .05481717 * rh^2 + .00122874 * tf^2 * rh + .00085282 * tf * rh^2 - .00000199 * tf^2 * rh^2
  ifelse((a + tf) / 2 >= 80, b, a) }
fun <- list(); mon <- list(); yr <- list(); def <- list(); thr <- list(); cov <- list()
for (pl in c("NYC", "RI")) {
  cal <- calendar_term(pl); term <- ALLD %in% cal$date; mm <- m[place == pl]; last <- max(mm$sy); pids <- sort(unique(mm$pid)); W <- vapply(sort(unique(SYD)), function(s) tabulate(match(mm[sy == min(max(s, min(mm$sy)), last), pid], pids), length(pids)), numeric(length(pids))); colnames(W) <- sort(unique(SYD))
  w <- W[, match(SYD, colnames(W))]; tot <- colSums(w); share <- function(F) { z <- colSums(F * w, na.rm = TRUE); list(any = z > 0, ten = z / tot >= .10) }
  T <- tm[pids, ]; K <- sm[pids, ]; O <- o3[pids, ]; heat <- (T >= 90 & T >= p95[pids]) * 1L; s0 <- (K > 0) * 1L; oz <- (O >= OZONE_PPB) * 1L; stm <- (st[pids, ] >= .5) * 1L
  tq95 <- rowq(T[, term & ALLD <= MAIN_END], .95)
  dp <- rbindlist(lapply(if (pl == "NYC") c("USW00094728", "USW00014732", "USW00094789") else "USW00014765", gh))
  dpv <- dp[, .(dp = mean(dp)), by = date][match(ALLD, date), dp]; cov[[pl]] <- data.table(place = pl, year = year(ALLD), ok = !is.na(dpv), term)[, .(days = sum(ok), term_days = sum(term), term_with_dew_point = sum(ok & term)), by = .(place, year)]
  HI <- matrix(NA_real_, nrow(T), ncol(T)); j <- which(!is.na(dpv)); HI[, j] <- hi_f(T[, j], matrix(dpv[j], nrow(T), length(j), byrow = TRUE))
  wk <- !wday(ALLD) %in% c(1, 7)
  E <- list(heat = heat, smoke = s0, ozone = oz, `heat+smoke` = heat * s0, `heat+ozone` = heat * oz, `2+ hazards` = (heat + s0 + oz + stm >= 2) * 1L)
  stage <- list(`1 all calendar days` = rep(TRUE, length(ALLD)), `2 weekdays` = wk, `3 school days with attendance taken` = term, `4 school days to 13 Mar 2020` = term & ALLD <= MAIN_END)
  P <- read_fst(file.path(DERIVED_DIR, paste0("panel_school_", tolower(pl), ".fst")), as.data.table = TRUE, columns = c("date", "main", "use", "heat", "smoke", "ozone", "storm"))
  P[, `:=`(`heat+smoke` = heat * smoke, `heat+ozone` = heat * ozone, `2+ hazards` = as.integer(heat + smoke + ozone + storm >= 2))]
  for (e in names(E)) { q <- share(E[[e]]); for (s in names(stage)) fun[[length(fun) + 1]] <- data.table(place = pl, exposure = e, stage = s, dates_in_stage = sum(stage[[s]]), any = sum(q$any & stage[[s]]), ten_pct = sum(q$ten & stage[[s]]))
    ps <- list(`5 analysis sample, to 13 Mar 2020` = P[main == TRUE & date <= MAIN_END]); if (pl == "RI") ps <- c(list(`4b schools with a usable report, to 13 Mar 2020` = P[use == TRUE & date <= MAIN_END]), ps, list(`6 analysis sample, Sep 2021 to Dec 2023` = P[main == TRUE & date >= RI_POST[1]]))
    for (s in names(ps)) { z <- ps[[s]][, .(v = mean(get(e), na.rm = TRUE)), by = date]; fun[[length(fun) + 1]] <- data.table(place = pl, exposure = e, stage = s, dates_in_stage = nrow(z), any = sum(z$v > 0), ten_pct = sum(z$v >= .10)) }
    D <- data.table(place = pl, exposure = e, year = year(ALLD), month = month(ALLD), ten = q$ten, any = q$any, wk, term, main = term & ALLD <= MAIN_END); ag <- function(b) D[, .(calendar_10 = sum(ten), weekday_10 = sum(ten & wk), school_10 = sum(ten & term), main_10 = sum(ten & main), calendar_any = sum(any), school_any = sum(any & term), main_any = sum(any & main)), by = b]
    mon[[length(mon) + 1]] <- ag(c("place", "exposure", "month")); yr[[length(yr) + 1]] <- ag(c("place", "exposure", "year")) }
  hd <- list(`strict: 90 F and own 95th pct` = heat, `tmax >= 80 F` = (T >= 80) * 1L, `tmax >= 85 F` = (T >= 85) * 1L, `tmax >= 90 F` = (T >= 90) * 1L, `own 90th pct May-Sep` = (T >= p90[pids]) * 1L, `own 95th pct May-Sep` = (T >= p95[pids]) * 1L,
             `own 95th pct of school days` = (T >= tq95) * 1L, `heat index >= 90 F` = (HI >= 90) * 1L)
  s3 <- roll_any(s0, 3); cnt <- function(d, F, set) { q <- share(F); data.table(place = pl, set, definition = d, calendar_any = sum(q$any), calendar_10 = sum(q$ten), school_any = sum(q$any & term), school_10 = sum(q$ten & term), main_any = sum(q$any & term & ALLD <= MAIN_END), main_10 = sum(q$ten & term & ALLD <= MAIN_END)) }
  for (d in names(hd)) { hd[[d]][is.na(hd[[d]])] <- 0L; def <- c(def, list(cnt(d, hd[[d]], "heat"), cnt(d, hd[[d]] * s0, "heat with smoke the same day"), cnt(d, hd[[d]] * s3, "heat with smoke that day or the 3 days before"))) }
  for (k in c(0, 5, 10)) def <- c(def, list(cnt(paste0("smoke > ", k), (K > k) * 1L, "smoke")))
  iu <- match(unique(mm[, .(unit, pid)])[, .SD[.N], by = unit]$pid, pids); g <- function(v, n) data.table(place = pl, threshold = n, mean_F = mean(v[iu]), min_F = min(v[iu]), max_F = max(v[iu]), pct_schools_at_or_above_90 = 100 * mean(v[iu] >= 90))
  thr <- c(thr, list(g(p95[pids], "95th pct of May-Sep 2010-14"), g(p90[pids], "90th pct of May-Sep 2010-14"), g(tq95, "95th pct of school days to 13 Mar 2020")))
}
fun <- rbindlist(fun)[order(place, exposure, stage)]; def <- rbindlist(def); thr <- rbindlist(thr); mon <- rbindlist(mon); yr <- rbindlist(yr)
w_ <- function(x, n) fwrite(cbind(x, note = NOTE), file.path(OUT_DIR, paste0("followup_A_", n, ".csv")))
w_(fun, "funnel"); w_(mon, "by_month"); w_(yr, "by_year"); w_(def, "definitions"); w_(thr, "heat_threshold"); w_(rbindlist(cov), "dew_point_coverage")
# ---- smoke: school points against the national district-day file, all calendar days, and the product's own dates
nd <- read_fst(file.path(DERIVED_DIR, "national_district_day_subset.fst"), as.data.table = TRUE, columns = c("join_id", "date", "smoke_gt0", "heat_eh_paper"))[, date := as.IDate(date)]
pd <- fread(file.path(DERIVED_DIR, "point_district.csv"), colClasses = list(character = "join_id")); up <- unique(m$pid); pd <- pd[pid %in% up & join_id %in% nd$join_id]
heatA <- (tm >= 90 & tm >= p95) * 1L
C <- rbindlist(lapply(split(pd, by = "join_id"), function(x) data.table(join_id = x$join_id[1], date = ALLD, pts_smoke = as.integer(colMeans(sm[x$pid, , drop = FALSE]) > 0), pts_heat = as.integer(colMeans(heatA[x$pid, , drop = FALSE]) >= .5))))
C <- merge(C, nd, by = c("join_id", "date")); C[, place := fifelse(join_id == "3620580", "NYC", "RI")]
w_(C[, .(districts = uniqueN(join_id), district_days = .N, smoke_points = sum(pts_smoke), smoke_national = sum(smoke_gt0), smoke_agree_pct = 100 * mean(pts_smoke == smoke_gt0), heat_points = sum(pts_heat, na.rm = TRUE), heat_national = sum(heat_eh_paper, na.rm = TRUE), heat_agree_pct = 100 * mean(pts_heat == heat_eh_paper, na.rm = TRUE)), by = .(place, year = year(date))][order(place, year)], "smoke_check")
r <- as.data.table(readRDS(SMOKE_PRED_RDS)); r[, date := as.IDate(as.Date(date))]; cat("Childs product: rows", nrow(r), "dates", format(min(r$date)), "to", format(max(r$date)), "\n")
w_(data.table(product = "Childs et al. smoke PM2.5, 10 km", first_date = min(r$date), last_date = max(r$date), rows = nrow(r)), "smoke_product_dates")
options(width = 200); print(fun, nrows = 200); print(thr); print(def, nrows = 100); print(rbindlist(cov), nrows = 40); print(mon[calendar_any > 0], nrows = 100); print(yr, nrows = 200); print(fread(file.path(OUT_DIR, "followup_A_smoke_check.csv"))[, !"note"], nrows = 40)
