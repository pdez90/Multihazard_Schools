# 02_school_exposures.R -- daily hazards at each school, then days per school year.
#   heat     nClimGrid-Daily tmax in the school's ~5 km cell >= its own May-Sep 2010-2014 95th
#            percentile AND >= 90 F (same rule as hazards_outcomes_colorado; PRISM there, nClimGrid here)
#   heat90   tmax >= 90 F;  heat80 tmax >= 80 F (warm classrooms without cooling)
#   PM2.5    inverse-distance-squared mean of AirNow 24-h means at monitors within 50 km (up to 5)
#   ozone    the same for daily 8-h maximum; ozone day >= 70 ppb
#   smoke    HRRR-Smoke near-surface smoke, mean of eight 3-hourly analyses over the MST calendar day, ug/m3
#            smoke1: >= 1 ug/m3; smoke5: >= 5 ug/m3; smoke_pm: school-window sum/mean
#   cold0    daily minimum <= 0 F;  wet25 precipitation >= 25.4 mm (1 inch) in the day
#   smoky PM day: PM2.5 >= 15 on a day with HRRR smoke >= 5
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R"))
library(terra); library(parallel)
pts <- rbindlist(lapply(list.files(file.path(RAW_DIR, "ccd"), full.names = TRUE), fread, colClasses = list(character = c("ncessch", "seasch"))), fill = TRUE)[order(-year)]
pts <- unique(pts, by = "ncessch")[!is.na(latitude) & latitude > 36.9 & latitude < 41.1 & longitude < -102 & longitude > -109.1]
xy <- as.matrix(pts[, .(longitude, latitude)])
# ---- temperature
nc <- list.files(file.path(RAW_DIR, "nclimgrid"), "^\\d{6}\\.nc$", full.names = TRUE)
tx <- rbindlist(mclapply(nc, function(f) { ym <- sub("\\.nc$", "", basename(f)); 
  nd <- as.integer(format(seq(as.Date(paste0(ym, "01"), "%Y%m%d"), by = "month", length.out = 2)[2] - 1, "%d"))
  gv <- function(k) as.vector(as.matrix(extract(rast(f, subds = k), xy))[, seq_len(nd)])
  data.table(ncessch = rep(pts$ncessch, nd), date = rep(as.IDate(paste0(ym, "01"), "%Y%m%d") + 0:(nd - 1L), each = nrow(pts)), tmax = gv("tmax"), tmin = gv("tmin"), prcp = gv("prcp")) }, mc.cores = CORES))
# nClimGrid-Daily labels each 24 hours by the morning it ends, like PRISM. The high and most rain dated D
# therefore belong to calendar day D-1; the overnight low dated D belongs to D. Tested in 02d.
tx <- merge(tx[, .(ncessch, date = date - 1L, tmax, prcp)], tx[, .(ncessch, date, tmin)], by = c("ncessch", "date"), all.x = TRUE)
base <- tx[year(date) <= 2014 & month(date) %in% 5:9, unique(date)]; want <- do.call(c, lapply(2010:2014, function(y) seq(as.IDate(paste0(y, "-05-01")), as.IDate(paste0(y, "-09-30")), by = 1L)))
if (!setequal(base, want)) stop("the May-September 2010-2014 baseline lacks ", length(setdiff(want, base)), " days; run 01_download_hazards.R again")
p95 <- tx[year(date) <= 2014 & month(date) %in% 5:9, .(p95 = quantile(tmax, .95, na.rm = TRUE)), by = ncessch]
tx <- merge(tx[year(date) >= 2022], p95, by = "ncessch")[, tf := tmax * 9 / 5 + 32]
cat("temperature: point-days", nrow(tx), "missing", sum(is.na(tx$tmax)), "range F", range(tx$tf, na.rm = TRUE), "\n")
# ---- monitors
an <- list.files(file.path(RAW_DIR, "airnow"), "\\.dat$", full.names = TRUE)
mon <- rbindlist(mclapply(an, function(f) { x <- tryCatch(fread(f, sep = "|", header = FALSE, quote = "", fill = TRUE, encoding = "Latin-1", colClasses = "character"), error = function(e) NULL)
  if (is.null(x) || ncol(x) < 12) return(NULL)
  x[V4 %in% c("PM2.5-24hr", "OZONE-8HR") , .(date = as.IDate(V1, "%m/%d/%y"), site = V2, param = V4, value = as.numeric(V6), lat = as.numeric(V11), lon = as.numeric(V12))] }, mc.cores = CORES))
mon <- mon[lat > 36 & lat < 42 & lon > -110 & lon < -101 & value > -5 & value < 1000]
mon <- mon[, .(value = max(0, mean(value)), lat = lat[1], lon = lon[1]), by = .(site, param, date)]
cat("monitors:"); print(mon[, .(sites = uniqueN(site), days = uniqueN(date), mean = mean(value)), by = param])
hav <- function(a1, o1, a2, o2) { r <- pi / 180; 2 * 6371 * asin(pmin(1, sqrt(sin((a2 - a1) * r / 2)^2 + cos(a1 * r) * cos(a2 * r) * sin((o2 - o1) * r / 2)^2))) }
idw <- function(p) { m <- mon[param == p]; s <- unique(m, by = "site")
  D <- outer(seq_len(nrow(pts)), seq_len(nrow(s)), function(i, j) hav(pts$latitude[i], pts$longitude[i], s$lat[j], s$lon[j]))
  k <- as.data.table(which(D <= 50, arr.ind = TRUE)); k[, `:=`(ncessch = pts$ncessch[row], site = s$site[col], d = D[cbind(row, col)])]
  k <- k[order(ncessch, d)][, head(.SD, 12), by = ncessch]   # 12 nearest is ample to find 5 that report
  z <- merge(k[, .(ncessch, site, d)], m[, .(site, date, value)], by = "site", allow.cartesian = TRUE)[order(ncessch, date, d)]
  z[, r := rowid(ncessch, date)]; z[r <= 5, .(v = weighted.mean(value, 1 / pmax(d, .5)^2), near_km = min(d), n_mon = .N), by = .(ncessch, date)] }
pm <- idw("PM2.5-24hr"); setnames(pm, "v", "pm25"); oz <- idw("OZONE-8HR"); setnames(oz, "v", "ozone8")
# leave-one-monitor-out check of the interpolation
loo <- function(p) { m <- mon[param == p & lat > 36.9 & lat < 41.1 & lon > -109.1 & lon < -102]; s <- unique(m, by = "site"); setkey(m, date)
  rbindlist(lapply(s$site, function(a) { o <- s[site != a]; o[, d := hav(s[site == a, lat], s[site == a, lon], lat, lon)]; o <- o[d <= 50]; if (!nrow(o)) return(NULL)
    e <- merge(m[site != a], o[, .(site, d)], by = "site")[order(date, d)][, r := rowid(date)][r <= 5, .(pred = weighted.mean(value, 1 / pmax(d, .5)^2)), by = date]
    merge(m[site == a, .(date, obs = value, site)], e, by = "date") }))[, .(n = .N, sites = uniqueN(site), r = cor(obs, pred), rmse = sqrt(mean((obs - pred)^2)), bias = mean(pred - obs)), ] }
v <- rbind(cbind(param = "PM2.5 24-h (ug/m3)", loo("PM2.5-24hr")), cbind(param = "Ozone 8-h max (ppb)", loo("OZONE-8HR"))); print(v); fwrite(v, file.path(OUT_DIR, "Table_monitor_leave_one_out.csv"))
# ---- HRRR smoke (units from the file's metadata are checked here: MASSDEN is kg/m3)
hf <- list.files(file.path(RAW_DIR, "hrrr_co_mst"), "^\\d{8}\\.tif$", full.names = TRUE)
sm <- rbindlist(mclapply(hf, function(f) { r <- rast(f); z <- extract(r, project(xy, "EPSG:4326", crs(r)))
  data.table(ncessch = pts$ncessch, date = as.IDate(sub("\\.tif$", "", basename(f)), "%Y%m%d"), smoke = z[, 1] * SMOKE_TO_UG, n_hours = z[, 2]) }, mc.cores = CORES))
cat("smoke: days", uniqueN(sm$date), "with <8 hours:", uniqueN(sm[n_hours < 8, date]), "\n"); print(quantile(sm$smoke, c(.5, .9, .95, .99, 1)))
# a daily mean needs at least 6 of its 8 hours
sm[n_hours < MIN_SMOKE_HOURS, smoke := NA]
fwrite(unique(sm[, .(date, n_hours)])[order(date)], file.path(OUT_DIR, "Table_smoke_hours_per_day.csv"))
day <- merge(tx[, .(ncessch, date, tmax, tf, p95, tnf = tmin * 9 / 5 + 32, prcp)], pm[, .(ncessch, date, pm25)], by = c("ncessch", "date"), all.x = TRUE)
day <- merge(day, oz[, .(ncessch, date, ozone8)], by = c("ncessch", "date"), all.x = TRUE)
day <- merge(day, sm[, .(ncessch, date, smoke)], by = c("ncessch", "date"), all.x = TRUE)
day[, `:=`(heat = as.integer(tmax >= p95 & tf >= 90), heat90 = as.integer(tf >= 90), heat80 = as.integer(tf >= 80), cold0 = as.integer(tnf <= 0), wet25 = as.integer(prcp >= 25.4),
           pm15 = as.integer(pm25 > 15), pm35 = as.integer(pm25 > 35), oz70 = as.integer(ozone8 >= 70), oz60 = as.integer(ozone8 >= 60),
           smoke1 = as.integer(smoke >= 1), smoke5 = as.integer(smoke >= 5))]
day[, smokypm := as.integer(pm25 > 15 & smoke >= 5)]
day[, heat_smoke := as.integer(heat80 == 1 & smoke5 == 1)]
saveRDS(day, file.path(DER_DIR, "school_day.rds"))
HV <- c("heat", "heat90", "heat80", "pm15", "pm35", "oz70", "oz60", "smoke1", "smoke5", "smokypm", "heat_smoke", "cold0", "wet25")
ex <- rbindlist(lapply(SCHOOL_YEARS, function(sy) rbindlist(lapply(c(att = WIN_END_ATT, test = WIN_END_TEST), function(e) {
  w <- window_dates(sy, e); x <- day[date >= as.IDate(w[1]) & date <= as.IDate(tail(w, 1))]; wk <- x[wday(date) %in% 2:6]
  f <- function(z, sfx) { a <- z[, c(lapply(.SD, sum, na.rm = TRUE), .(pm25_mean = mean(pm25, na.rm = TRUE), smoke_mean = mean(smoke, na.rm = TRUE), ozone_mean = mean(ozone8, na.rm = TRUE), tmax_mean = mean(tf, na.rm = TRUE),
      pm_cov = mean(!is.na(pm25)), oz_cov = mean(!is.na(ozone8)), sm_cov = mean(!is.na(smoke)))), by = ncessch, .SDcols = HV]; a[, days := sfx]; a }
  rbind(f(x, "all"), f(wk, "weekday"))[, sy := ..sy] }), idcol = "window")))
fwrite(ex, file.path(DER_DIR, "school_year_exposures.csv"))
