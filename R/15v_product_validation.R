# ============================================================
# 15v_product_validation.R -- how well do the PM2.5, NO2 and ozone products do?
#
# PART (env var, comma separated; default all):
#   naa   district-year nonattainment status 2010-2023 (EPA Green Book)
#   year  annual metrics for each PM2.5 product and Liu ozone (design-value style)
#   pm    PM2.5 products vs NASA SEDAC (Di et al.) and vs each other, 2010-2016; monitor check
#   no2   AiT, Anenberg and SEDAC NO2 against each other and against EPA monitors
#   att   product values against nonattainment status
#   fig   figures
# Everything goes to data/derived/validation/. Run 03g_no2_and_sedac.R first.
#
# Notes
# - The SEDAC NO2 grid is the annual mean of the DAILY 1-HOUR MAXIMUM (confirmed here against EPA
#   monitors), while AiT and Anenberg are annual means. Bias and RMSE against SEDAC therefore
#   mix a real difference with a difference in definition; r is the fair statistic.
# - Nonattainment: the shapefiles have no dates and phistory.xls has county-by-year status. Each
#   area is cut by county, and a piece counts in a year only if phistory lists that county that
#   year for that standard. "any" = more than 1% of district area (drops boundary slivers);
#   "half" = at least 50%.
# - Nonattainment is an administrative status set by monitors at the worst site over earlier
#   years and kept until EPA redesignates the area, so agreement is not expected to be perfect.
# - NACR-derived results must stay out of anything public (licence unclear).
# ============================================================
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(sf); library(data.table); library(terra); library(ncdf4); library(fst); library(fixest); library(ggplot2); library(patchwork) })
setFixest_notes(FALSE); sf_use_s2(FALSE)
part <- strsplit(Sys.getenv("PART", "naa,year,pm,no2,att,fig"), ",")[[1]]
OUT <- file.path(DERIVED_DIR, "validation"); dir.create(OUT, showWarnings = FALSE)
GB <- file.path(RAW_DIR, "epa_greenbook")
std_join_id <- function(x) { x <- gsub("[^0-9]", "", as.character(x)); x[x == ""] <- NA; o <- rep(NA_character_, length(x)); k <- !is.na(x); o[k] <- sprintf("%07d", as.integer(x[k])); o }
CONUS <- function(id) !(substr(id, 1, 2) %in% c("02", "15", "72"))
EPA <- list(`1` = c("09","23","25","33","44","50"), `2` = c("34","36"), `3` = c("10","11","24","42","51","54"), `4` = c("01","12","13","21","28","37","45","47"),
            `5` = c("17","18","26","27","39","55"), `6` = c("05","22","35","40","48"), `7` = c("19","20","29","31"), `8` = c("08","30","38","46","49","56"),
            `9` = c("04","06","32"), `10` = c("16","41","53"))
REG <- setNames(rep(names(EPA), lengths(EPA)), unlist(EPA))
ABBR <- c(`01`="AL",`04`="AZ",`05`="AR",`06`="CA",`08`="CO",`09`="CT",`10`="DE",`11`="DC",`12`="FL",`13`="GA",`16`="ID",`17`="IL",`18`="IN",`19`="IA",`20`="KS",`21`="KY",`22`="LA",`23`="ME",`24`="MD",`25`="MA",`26`="MI",`27`="MN",`28`="MS",`29`="MO",`30`="MT",`31`="NE",`32`="NV",`33`="NH",`34`="NJ",`35`="NM",`36`="NY",`37`="NC",`38`="ND",`39`="OH",`40`="OK",`41`="OR",`42`="PA",`44`="RI",`45`="SC",`46`="SD",`47`="TN",`48`="TX",`49`="UT",`50`="VT",`51`="VA",`53`="WA",`54`="WV",`55`="WI",`56`="WY")
PM <- c("ushighpm25", "nacr", "globalhighpm25", "sedac_di")
pm_file <- function(p, f) file.path(DERIVED_DIR, "pm25", p, f)
get_districts <- function() {
  load(DISTRICT_PANEL_RDATA); d <- district_saipe_panel_final; d$join_id <- std_join_id(d$join_id)
  d <- d[!is.na(d$join_id) & d$year %in% 2010:2023, c("year", "join_id")]
  d[!duplicated(st_drop_geometry(d)) & CONUS(d$join_id), ]
}
agree <- function(a, b) {                       # a = product, b = reference
  k <- is.finite(a) & is.finite(b); a <- a[k]; b <- b[k]
  if (length(a) < 3) return(NULL)
  data.table(n = length(a), mean_a = mean(a), mean_b = mean(b), r = cor(a, b), rmse = sqrt(mean((a - b)^2)), bias = mean(a - b),
             rmse_after_bias_removed = sd(a - b), slope_a_on_b = cov(a, b) / var(b))
}
exceed <- function(a, b, cut) {
  k <- is.finite(a) & is.finite(b); A <- a[k] > cut; B <- b[k] > cut
  n <- as.numeric(length(A)); tp <- as.numeric(sum(A & B)); pa <- mean(A); pb <- mean(B); po <- mean(A == B); pe <- pa * pb + (1 - pa) * (1 - pb)
  data.table(cut = cut, n = n, days_a = sum(A), days_b = sum(B), kappa = (po - pe) / (1 - pe), sensitivity = tp / sum(B),
             specificity = sum(!A & !B) / sum(!B), ppv = tp / sum(A))
}
if (any(c("naa", "pm", "no2") %in% part)) { dist <- get_districts(); cat("districts", nrow(dist), "\n") }

# ---------------- nonattainment status ----------------
if ("naa" %in% part) {
  ph <- as.data.table(readxl::read_excel(file.path(GB, "phistory.xls")))
  ph[, cty := sprintf("%02d%03d", as.integer(fips_state), as.integer(fips_cnty))]
  cl <- melt(ph, id.vars = c("pollutant", "cty", "countyname"), measure.vars = patterns("^pw_"), variable.name = "v", value.name = "status")
  cl[, year := as.integer(sub("pw_", "", v))]; cl <- cl[!is.na(status) & year %in% 2010:2023]
  no2n <- cl[pollutant == "Nitrogen Dioxide (1971)", .N]; cat("NO2 nonattainment county-years 2010-2023:", no2n, "\n")
  no2last <- max(sapply(1992:2026, function(y) if (any(!is.na(ph[pollutant == "Nitrogen Dioxide (1971)"][[paste0("pw_", y)]]))) y else 0))
  fwrite(data.table(no2_nonattainment_county_years_2010_2023 = no2n, last_year_any_no2_nonattainment = no2last), file.path(OUT, "no2_nonattainment_check.csv"))
  ST <- data.table(std = c("pm25_1997", "pm25_2006", "pm25_2012", "o3_2008", "o3_2015"),
                   pollutant = c("PM-2.5 (1997)", "PM-2.5 (2006)", "PM-2.5 (2012)", "8-Hour Ozone (2008)", "8-Hour Ozone (2015)"),
                   dir = c("pm25_1997std", "pm25_2006std", "pm25_2012std", "ozone_8hr_2008std", "ozone_8hr_2015std"))
  cnty <- st_transform(st_read(file.path(RAW_DIR, "census_counties", "cb_2015"), quiet = TRUE)[, "GEOID"], 5070)
  cnty <- st_make_valid(cnty[substr(cnty$GEOID, 1, 2) %in% names(REG), ])
  d5 <- st_make_valid(st_transform(dist, 5070)); d5$area <- as.numeric(st_area(d5))
  res <- list(); chk <- list()
  for (i in seq_len(nrow(ST))) {
    s <- st_read(list.files(file.path(GB, ST$dir[i]), "\\.shp$", full.names = TRUE), quiet = TRUE)
    if (is.na(st_crs(s)) || ST$std[i] == "pm25_1997") st_crs(s) <- 4269        # its .prj is plain lat/long
    s <- st_union(st_make_valid(st_transform(st_make_valid(st_zm(s[, "AREA_NAME"])), 5070)))         # all areas of the standard
    L <- cl[pollutant == ST$pollutant[i]]
    ids <- unique(L$cty)
    pc <- suppressWarnings(st_intersection(cnty[cnty$GEOID %in% ids, ], s)); pc <- pc[as.numeric(st_area(pc)) > 1e6, ]
    miss <- setdiff(ids, pc$GEOID)
    whole <- intersect(miss, L[status == "W", cty])                            # listed whole, absent from the shapefile
    if (length(whole)) pc <- rbind(pc, cnty[cnty$GEOID %in% whole, ])
    chk[[i]] <- data.table(std = ST$std[i], counties_in_history = length(ids), with_polygon = length(ids) - length(miss),
                           whole_county_used = length(whole), not_mapped = paste(setdiff(miss, whole), collapse = " "))
    for (y in 2010:2023) {
      a <- pc[pc$GEOID %in% L[year == y, cty], ]; if (!nrow(a)) next
      dy <- d5[d5$year == y, ]; cov <- st_union(a)
      hit <- dy[lengths(st_intersects(dy, cov)) > 0, ]
      x <- suppressWarnings(st_intersection(hit, cov))
      res[[length(res) + 1]] <- data.table(std = ST$std[i], year = y, join_id = x$join_id, share = pmin(1, as.numeric(st_area(x)) / x$area))
    }
    cat(ST$std[i], "done\n")
  }
  R <- rbindlist(res)[, .(share = sum(share)), by = .(std, year, join_id)]
  first <- cl[, .(y0 = min(year)), by = pollutant]
  full <- CJ(std = ST$std, k = seq_len(nrow(d5)))[, .(std, year = d5$year[k], join_id = d5$join_id[k])]
  full <- merge(full, R, by = c("std", "year", "join_id"), all.x = TRUE)
  full[is.na(share), share := 0]
  full <- merge(full, ST[, .(std, pollutant)], by = "std"); full <- merge(full, first, by = "pollutant")[year >= y0]   # years the standard had designations
  full[, `:=`(naa_any = as.integer(share > 0.01), naa_half = as.integer(share >= 0.5), pollutant = NULL, y0 = NULL)]
  write_fst(full, file.path(OUT, "district_year_nonattainment.fst")); fwrite(full, file.path(OUT, "district_year_nonattainment.csv"))
  fwrite(rbindlist(chk), file.path(OUT, "nonattainment_mapping_check.csv")); print(rbindlist(chk))
  t <- full[, .(districts = .N, naa_any = sum(naa_any), naa_half = sum(naa_half)), by = .(std, year)]; fwrite(t, file.path(OUT, "nonattainment_counts_by_year.csv")); print(dcast(t, year ~ std, value.var = "naa_any"))
}

# ---------------- annual metrics, EPA design-value style ----------------
# 98th percentile of n days = the floor(0.98 n)+1-th smallest value (8th highest of 365).
p98 <- function(x) { x <- x[is.finite(x)]; n <- length(x); if (n < 300) NA_real_ else sort(x)[floor(0.98 * n) + 1] }
h4  <- function(x) { x <- x[is.finite(x)]; if (length(x) < 300) NA_real_ else -sort(-x, partial = 4)[4] }
roll3 <- function(d, v) {                        # mean of years t-2, t-1, t; all three needed
  a <- CJ(join_id = unique(d$join_id), year = min(d$year):max(d$year)); a <- d[a, on = c("join_id", "year")]; setorder(a, join_id, year)
  for (z in v) a[, (paste0(z, "_3y")) := (get(z) + data.table::shift(get(z)) + data.table::shift(get(z), 2)) / 3, by = join_id]
  a
}
if ("year" %in% part) {
  setDTthreads(8)
  pmy <- rbindlist(lapply(PM, function(p) {
    x <- read_fst(pm_file(p, "district_daily.fst"), columns = c("join_id", "year", "pm25_mean", "pm25_max"), as.data.table = TRUE)[CONUS(join_id)]
    o <- x[, .(annual = mean(pm25_mean, na.rm = TRUE), p98 = p98(pm25_mean), annual_maxcell = mean(pm25_max, na.rm = TRUE), p98_maxcell = p98(pm25_max), n = sum(is.finite(pm25_mean))), by = .(join_id, year)]
    cat(p, nrow(o), "\n"); roll3(o[n >= 300], c("annual", "p98", "annual_maxcell", "p98_maxcell"))[, product := p]
  }))
  write_fst(pmy, file.path(OUT, "district_year_pm25_design_metrics.fst"))
  ozr <- function(f) fread(file.path(DERIVED_DIR, f), select = c("join_id", "year", "mean_ozone"), colClasses = list(character = "join_id"))[CONUS(join_id)]
  o1 <- ozr("district_ozone_liu_daily_mean.csv")[, .(h4 = h4(mean_ozone)), by = .(join_id, year)]; gc()
  o2 <- ozr("district_ozone_liu_daily_max.csv")[, .(h4_maxcell = h4(mean_ozone)), by = .(join_id, year)]
  oz <- roll3(merge(o1, o2, by = c("join_id", "year"), all = TRUE), c("h4", "h4_maxcell"))
  write_fst(oz, file.path(OUT, "district_year_ozone_liu_design_metrics.fst"))
}

# ---------------- PM2.5 against SEDAC and each other ----------------
if ("pm" %in% part) {
  D <- NULL
  for (p in PM) {
    x <- read_fst(pm_file(p, "district_daily.fst"), columns = c("join_id", "date", "pm25_mean"), as.data.table = TRUE)
    x <- x[date >= as.Date("2010-01-01") & date <= as.Date("2016-12-31") & CONUS(join_id)]; setnames(x, "pm25_mean", p); setkey(x, join_id, date)
    D <- if (is.null(D)) x else merge(D, x, by = c("join_id", "date")); cat(p, nrow(D), "\n"); rm(x); gc()
  }
  D <- D[complete.cases(D)]; D[, `:=`(year = year(date), st = substr(join_id, 1, 2))]; D[, region := REG[st]]
  Y <- D[, lapply(.SD, mean), by = .(join_id, st, region, year), .SDcols = PM]
  write_fst(Y, file.path(OUT, "pm25_district_year_all_products_2010_2016.fst"))
  prs <- list(c("ushighpm25", "sedac_di"), c("nacr", "sedac_di"), c("globalhighpm25", "sedac_di"),
              c("ushighpm25", "nacr"), c("ushighpm25", "globalhighpm25"), c("globalhighpm25", "nacr"))
  by_scope <- function(T, f) rbindlist(lapply(prs, function(q) rbind(
    T[, f(.SD[[q[1]]], .SD[[q[2]]]), .SDcols = q][, `:=`(scope = "all", level = "2010-2016")],
    T[, f(.SD[[q[1]]], .SD[[q[2]]]), by = .(level = as.character(year)), .SDcols = q][, scope := "year"],
    T[, f(.SD[[q[1]]], .SD[[q[2]]]), by = .(level = region), .SDcols = q][, scope := "EPA region"],
    T[, f(.SD[[q[1]]], .SD[[q[2]]]), by = .(level = ABBR[st]), .SDcols = q][, scope := "state"], use.names = TRUE)[, `:=`(a = q[1], b = q[2])]))
  A <- by_scope(Y, agree)
  # year-to-year agreement inside districts, after district and state-by-year effects (what the outcome models use)
  dm <- demean(as.matrix(Y[, ..PM]), Y[, .(join_id, paste(st, year))]); 
  w <- rbindlist(lapply(prs, function(q) data.table(a = q[1], b = q[2], r_within_district_and_state_year = cor(dm[, q[1]], dm[, q[2]]))))
  A <- merge(A, w[, .(a, b, scope = "all", r_within_district_and_state_year)], by = c("a", "b", "scope"), all.x = TRUE)
  ord <- c("a", "b", "scope", "level"); setcolorder(A, ord); fwrite(A, file.path(OUT, "pm25_agreement_district_year.csv")); print(A[scope == "all"])
  B <- by_scope(D, agree); setcolorder(B, ord); fwrite(B, file.path(OUT, "pm25_agreement_district_day.csv")); print(B[scope == "all"])
  E <- rbindlist(lapply(c(35, 15), function(k) by_scope(D, function(a, b) exceed(a, b, k)))); setcolorder(E, ord)
  fwrite(E, file.path(OUT, "pm25_agreement_exceedance_days.csv")); print(E[scope == "all"])
  # monitors: same monitor-days for all four products, district that contains the monitor
  d4 <- st_make_valid(st_transform(dist[dist$year <= 2016, ], 4326))
  mon <- rbindlist(lapply(2010:2016, function(y) {
    a <- fread(cmd = paste("unzip -p", shQuote(file.path(RAW_DIR, "aqs", sprintf("daily_88101_%d.zip", y)))),
               select = c("State Code", "County Code", "Site Num", "POC", "Latitude", "Longitude", "Sample Duration", "Date Local", "Event Type", "Arithmetic Mean"))
    setnames(a, c("s", "c", "n", "poc", "lat", "lon", "dur", "date", "event", "pm"))
    a <- unique(a[event %in% c("None", "Included") & grepl("24|1 HOUR", dur) & !is.na(pm)], by = c("s", "c", "n", "poc", "dur", "date"))
    a <- a[, .(pm = mean(pm), lat = lat[1], lon = lon[1]), by = .(site = paste(s, c, n), date = as.Date(date))]
    si <- unique(a[, .(site, lat, lon)], by = "site")
    j <- as.data.table(st_drop_geometry(st_join(st_as_sf(si, coords = c("lon", "lat"), crs = 4326), d4[d4$year == y, "join_id"], left = FALSE)))[!duplicated(site)]
    merge(a[, .(site, date, pm)], j, by = "site")
  }))
  M <- merge(mon, D, by = c("join_id", "date"))
  mc <- rbindlist(lapply(PM, function(p) cbind(product = p, agree(M[[p]], M$pm), exceed(M[[p]], M$pm, 35)[, .(kappa35 = kappa, sens35 = sensitivity, ppv35 = ppv)], exceed(M[[p]], M$pm, 15)[, .(kappa15 = kappa, sens15 = sensitivity, ppv15 = ppv)])))
  my <- M[, c(list(nd = .N, pm = mean(pm)), lapply(.SD, mean)), by = .(site, year), .SDcols = PM][nd >= 50]
  mcy <- rbindlist(lapply(PM, function(p) cbind(product = p, agree(my[[p]], my$pm))))
  fwrite(mc, file.path(OUT, "pm25_monitor_check_daily_2010_2016.csv")); fwrite(mcy, file.path(OUT, "pm25_monitor_check_site_year_2010_2016.csv")); print(mc); print(mcy)
  rm(D, M); gc()
}

# ---------------- NO2 ----------------
if ("no2" %in% part) {
  rd <- function(k) read_fst(file.path(DERIVED_DIR, "no2", k, "district_year.fst"), as.data.table = TRUE)[CONUS(join_id), .(join_id, year, v = no2_mean)]
  N <- merge(merge(rd("ait")[, .(join_id, year, ait = v)], rd("anenberg")[, .(join_id, year, anenberg = v)], by = c("join_id", "year"), all = TRUE),
             rd("sedac")[, .(join_id, year, sedac = v)], by = c("join_id", "year"), all = TRUE)
  N[, st := substr(join_id, 1, 2)]; N[, region := REG[st]]
  prs <- list(c("ait", "sedac"), c("anenberg", "sedac"), c("ait", "anenberg"))
  A <- rbindlist(lapply(prs, function(q) {
    T <- N[is.finite(get(q[1])) & is.finite(get(q[2]))]
    f <- function(S) agree(S[[q[1]]], S[[q[2]]])
    dm <- demean(as.matrix(T[, ..q]), T[, .(join_id, paste(st, year))])
    o <- rbind(f(T)[, `:=`(scope = "all", level = paste(range(T$year), collapse = "-"), r_within_district_and_state_year = cor(dm)[1, 2])],
          T[, f(.SD), by = .(level = as.character(year))][, scope := "year"], T[, f(.SD), by = .(level = region)][, scope := "EPA region"],
          T[, f(.SD), by = .(level = ABBR[st])][, scope := "state"], fill = TRUE)
    o[, `:=`(a = q[1], b = q[2])]
  }))
  setcolorder(A, c("a", "b", "scope", "level")); fwrite(A, file.path(OUT, "no2_agreement_district_year.csv")); print(A[scope %in% c("all", "year")])
  # EPA monitors, read at the monitor's grid cell
  mon <- rbindlist(lapply(2010:2023, function(y) {
    x <- fread(cmd = paste("unzip -p", shQuote(file.path(RAW_DIR, "aqs_no2", sprintf("annual_conc_by_monitor_%d.zip", y)))))[`Parameter Code` == 42602 & `Event Type` %in% c("No Events", "Events Included") & `Observation Percent` >= 75]
    x[, metric := fcase(`Metric Used` == "Observed values", "annual_mean", grepl("Daily Maximum", `Metric Used`), "daily_1h_max")]
    dcast(x[!is.na(metric), .(v = mean(`Arithmetic Mean`), lat = Latitude[1], lon = Longitude[1]), by = .(site = paste(`State Code`, `County Code`, `Site Num`), metric)], site + lat + lon ~ metric, value.var = "v")[, year := y]
  }))
  pts <- vect(as.data.frame(mon), geom = c("lon", "lat"), crs = "EPSG:4326")
  nc <- nc_open(file.path(RAW_DIR, "no2_ait", "Annually.nc")); lat <- ncvar_get(nc, "latitude"); rw <- round((89.95 - lat) / 0.1) + 1
  mon[, c("ait", "anenberg", "sedac") := NA_real_]
  for (y in 2010:2023) {
    i <- which(mon$year == y); m <- matrix(NA_real_, 1800, 3600); m[rw, ] <- t(ncvar_get(nc, "NO2_AiT", start = c(1, 1, y - 2004), count = c(-1, -1, 1))) / 1.88   # file is in ug/m3, see 03g
    mon$ait[i] <- terra::extract(rast(m, crs = "EPSG:4326", extent = ext(-180, 180, -90, 90)), pts[i], ID = FALSE)[[1]]
    if (y <= 2020) mon$anenberg[i] <- terra::extract(rast(file.path(RAW_DIR, "no2_anenberg", sprintf("%d_final_1km.tif", y))), pts[i], ID = FALSE)[[1]]
    if (y <= 2016) { r <- rast(list.files(file.path(RAW_DIR, "sedac_aqdh/no2/annual"), sprintf("_%d0101_.*tif$", y), full.names = TRUE)); mon$sedac[i] <- terra::extract(r, project(pts[i], crs(r)), ID = FALSE)[[1]] }
  }
  nc_close(nc); fwrite(mon, file.path(OUT, "no2_monitor_site_years.csv"))
  common <- mon[year <= 2016 & is.finite(ait) & is.finite(anenberg) & is.finite(sedac)]
  wr <- function(T, v, m) { T <- T[is.finite(get(v)) & is.finite(get(m))]; T <- T[, if (.N > 1) .SD, by = site]; g <- as.matrix(T[, c(v, m), with = FALSE]); cor(demean(g, T[, .(site, year)]))[1, 2] }
  mc <- rbindlist(lapply(c("ait", "anenberg", "sedac"), function(p) rbindlist(lapply(c("annual_mean", "daily_1h_max"), function(m) rbind(
    cbind(product = p, monitor_metric = m, sample = "own years", agree(mon[[p]], mon[[m]]), r_within_site_and_year = wr(mon, p, m)),
    cbind(product = p, monitor_metric = m, sample = "same site-years 2010-2016", agree(common[[p]], common[[m]]), r_within_site_and_year = wr(common, p, m)))))))
  fwrite(mc, file.path(OUT, "no2_monitor_check.csv")); print(mc)
}

# ---------------- products against nonattainment ----------------
auc <- function(x, y) { k <- is.finite(x) & !is.na(y); x <- x[k]; y <- y[k]; n1 <- as.numeric(sum(y)); n0 <- length(y) - n1; if (!n1 || !n0) NA_real_ else (sum(rank(x)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
if ("att" %in% part) {
  S <- read_fst(file.path(OUT, "district_year_nonattainment.fst"), as.data.table = TRUE)
  pmy <- read_fst(file.path(OUT, "district_year_pm25_design_metrics.fst"), as.data.table = TRUE); oz <- read_fst(file.path(OUT, "district_year_ozone_liu_design_metrics.fst"), as.data.table = TRUE)
  # EPA rounding: annual PM2.5 to 0.1, 24-hour PM2.5 to 1 ug/m3, ozone truncated to 1 ppb
  rnd <- list(annual = function(x) round(x, 1), p98 = function(x) round(x), h4 = floor)
  cmp <- rbind(CJ(product = PM, std = "pm25_1997", metric = "annual", limit = 15), CJ(product = PM, std = "pm25_2006", metric = "p98", limit = 35),
               CJ(product = PM, std = "pm25_2012", metric = "annual", limit = 12), CJ(product = "ozone_liu", std = "o3_2008", metric = "h4", limit = 75), CJ(product = "ozone_liu", std = "o3_2015", metric = "h4", limit = 70))
  # every PM2.5 metric is also scored against every PM2.5 standard (AUC only needs a ranking)
  one <- function(d, v, met, lim, flag) {
    d <- d[is.finite(get(v))]; y <- d[[flag]]; x <- d[[v]]; e <- rnd[[met]](x) > lim
    data.table(n_districts = nrow(d), n_naa = sum(y), mean_naa = mean(x[y == 1]), mean_attain = mean(x[y == 0]), auc = auc(x, y),
               share_naa_exceeding = mean(e[y == 1]), share_attain_exceeding = mean(e[y == 0]), share_exceeding_that_are_naa = mean(y[e]))
  }
  run <- function(lag = 0, years = NULL) rbindlist(lapply(seq_len(nrow(cmp)), function(i) {
    cc <- cmp[i]; M <- if (cc$product == "ozone_liu") oz else pmy[product == cc$product]
    d <- merge(S[std == cc$std], copy(M)[, year := year + lag], by = c("join_id", "year"))
    if (!is.null(years)) d <- d[year == years[[cc$std]]]
    rbindlist(lapply(c("", "_maxcell"), function(sfx) rbindlist(lapply(c("naa_any", "naa_half"), function(fl) {
      v <- paste0(cc$metric, sfx, "_3y"); y1 <- d[, one(.SD, v, cc$metric, cc$limit, fl), by = .(year = as.character(year))]
      o <- if (is.null(years)) rbind(y1, d[, one(.SD, v, cc$metric, cc$limit, fl)][, year := "all"], use.names = TRUE) else y1
      cbind(cc, district_value = if (sfx == "") "district mean" else "highest cell", naa_rule = fl, o)
    }))))
  }))
  a <- run(); a <- a[n_districts > 0]; fwrite(a, file.path(OUT, "nonattainment_vs_products_by_year.csv"))
  print(a[year == "all" & naa_rule == "naa_any"])
  # Fairest test: value over the years EPA used, against status in the year areas were first designated.
  # 2012 annual: designated 2015 on 2012-14 data (2011-13 in some areas). 2015 ozone: 2018 on 2015-17 (2014-16). 2008 ozone: 2012 on
  # 2009-11 (2008-10); our first 3-year window is 2010-12, so that standard is scored in 2013 on 2010-12.
  cmp <- cmp[std %in% c("pm25_2012", "o3_2008", "o3_2015")]
  b <- run(lag = 1, years = list(pm25_2012 = 2015, o3_2008 = 2013, o3_2015 = 2018)); fwrite(b, file.path(OUT, "nonattainment_vs_products_at_designation.csv")); print(b[naa_rule == "naa_any"])
  # AUC of both metrics for each PM2.5 standard
  cmp <- CJ(product = PM, std = c("pm25_1997", "pm25_2006", "pm25_2012"), metric = c("annual", "p98")); cmp[, limit := fifelse(metric == "p98", 35, fifelse(std == "pm25_1997", 15, 12))]
  g <- run()[n_districts > 0]; fwrite(g, file.path(OUT, "nonattainment_auc_all_pm25_metrics.csv")); print(dcast(g[year == "all" & naa_rule == "naa_any" & district_value == "district mean"], std + metric ~ product, value.var = "auc"))
  # products over the same district-years (2012-2016, the years all four cover)
  pmy <- pmy[year %in% 2012:2016]; h <- run()[n_districts > 0]; fwrite(h, file.path(OUT, "nonattainment_auc_common_years_2012_2016.csv")); print(dcast(h[year == "all" & naa_rule == "naa_any"], std + metric + district_value ~ product, value.var = "auc"))
}

# ---------------- figures ----------------
if ("fig" %in% part) {
  th <- theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#e7e7e7", linewidth = 0.3), text = element_text(colour = "#191919"),
    axis.text = element_text(colour = "#666666"), axis.title = element_text(colour = "#666666"), plot.subtitle = element_text(colour = "#666666", size = 8.5), plot.background = element_rect(fill = "white", colour = NA))
  hexp <- function(d, x, y, xl, yl, ti, lim) {
    s <- agree(d[[y]], d[[x]])
    ggplot(d, aes(.data[[x]], .data[[y]])) + geom_bin_2d(binwidth = diff(lim) / 80) + geom_abline(colour = "#666666", linewidth = 0.4, linetype = 2) + geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "#191919", linewidth = 0.5) +
      scale_fill_gradientn(colours = c("#cce3fd", "#84b9f3", "#338ced", "#1b64be", "#0e3d7e"), trans = "log10", limits = c(1, 3000), oob = scales::squish, name = "District-years") + coord_equal(xlim = lim, ylim = lim, expand = FALSE) +
      labs(x = xl, y = yl, title = ti, subtitle = sprintf("r = %.2f, RMSE = %.2f, bias = %+.2f", s$r, s$rmse, s$bias)) + th
  }
  Y <- read_fst(file.path(OUT, "pm25_district_year_all_products_2010_2016.fst"), as.data.table = TRUE)
  nm <- c(ushighpm25 = "USHighPM2.5 (main)", globalhighpm25 = "GHAP", nacr = "NACR")
  p <- wrap_plots(lapply(names(nm), function(k) hexp(Y, "sedac_di", k, "NASA SEDAC annual mean (ug/m3)", "Product annual mean (ug/m3)", nm[[k]], c(0, 20)))) + plot_layout(guides = "collect") +
    plot_annotation(title = "PM2.5 products against the NASA SEDAC 1 km ensemble, US school districts, 2010-2016", caption = "Dashed: 1:1 line. Solid: linear fit. Internal use: NACR licence unclear.")
  ggsave(file.path(OUT, "fig_pm25_vs_sedac.png"), p, width = 11.5, height = 4.6, dpi = 200)
  rd <- function(k) read_fst(file.path(DERIVED_DIR, "no2", k, "district_year.fst"), as.data.table = TRUE)[CONUS(join_id) & is.finite(no2_mean), .(join_id, year, v = no2_mean)]
  mk <- function(a, b) { x <- merge(rd(a), rd(b), by = c("join_id", "year")); setnames(x, c("v.x", "v.y"), c("a", "b")); x }
  q <- hexp(mk("ait", "sedac"), "b", "a", "SEDAC, daily 1-h maximum (ppb)", "AiT, annual mean (ppb)", "AiT vs SEDAC, 2010-2016", c(0, 50)) +
       hexp(mk("anenberg", "sedac"), "b", "a", "SEDAC, daily 1-h maximum (ppb)", "Anenberg, annual mean (ppb)", "Anenberg vs SEDAC, 2010-2016", c(0, 50)) +
       hexp(mk("ait", "anenberg"), "b", "a", "Anenberg, annual mean (ppb)", "AiT, annual mean (ppb)", "AiT vs Anenberg, 2010-2020", c(0, 35)) + plot_layout(guides = "collect") +
    plot_annotation(title = "Annual NO2 in US school districts: three products", caption = "Dashed: 1:1 line. Solid: linear fit. SEDAC averages the daily 1-hour maximum, so points are expected below the 1:1 line in the first two panels.")
  ggsave(file.path(OUT, "fig_no2_three_products.png"), q, width = 11.5, height = 4.6, dpi = 200)
}
cat("done:", part, "\n")
