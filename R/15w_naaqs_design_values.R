# ============================================================
# 15w_naaqs_design_values.R -- air quality products in the form of the EPA standards,
# checked against EPA's published design values (DVs) and nonattainment areas.
#
# PART (env var, comma separated):
#   dv      read EPA design-value reports into one table (latest report wins for each site and period)
#   sites   monitor coordinates, the district that holds each monitor, the county of each district
#   cells   daily value of the grid cell that holds each monitor; PRODUCT and YEARS pick the job
#   metrics district and monitor-cell design-value proxies (daily standards)
#   check   daily standards: product against EPA DV by site and by county
#   naa     daily standards: product against nonattainment status
#   annual  annual standards (run last)
# Outputs: data/derived/validation/naaqs/. Existing files are never replaced.
#
# Standards: PM2.5 24-hour, 98th percentile averaged over 3 years, 35 ug/m3. Ozone, 4th-highest daily
# 8-hour maximum averaged over 3 years, 75 ppb (2008) and 70 ppb (2015). NO2 1-hour, 98th percentile of
# daily 1-hour maxima averaged over 3 years, 100 ppb. Rounding follows EPA: PM2.5 24-hour and NO2 to the
# nearest integer, ozone truncated to 1 ppb, annual PM2.5 to 0.1.
# EPA DVs leave out days EPA agreed were exceptional events (often smoke). The products do not.
# NACR-derived results must stay out of anything public (licence unclear).
# ============================================================
source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(sf); library(data.table); library(terra); library(ncdf4); library(fst) })
sf_use_s2(FALSE); setDTthreads(8)
part <- strsplit(Sys.getenv("PART", "dv,sites"), ",")[[1]]
VAL <- file.path(DERIVED_DIR, "validation"); OUT <- file.path(VAL, "naaqs"); dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
put <- function(x, f) { p <- file.path(OUT, f); if (file.exists(p)) stop("exists, not replaced: ", p); if (grepl("fst$", f)) write_fst(x, p) else fwrite(x, p); cat("wrote", f, nrow(x), "\n") }
std_join_id <- function(x) { x <- gsub("[^0-9]", "", as.character(x)); x[x == ""] <- NA; o <- rep(NA_character_, length(x)); k <- !is.na(x); o[k] <- sprintf("%07d", as.integer(x[k])); o }
CONUS <- function(id) !(substr(id, 1, 2) %in% c("02", "15", "60", "66", "69", "72", "78", "80"))

# ---------------- EPA design values ----------------
if ("dv" %in% part) {
  rd <- function(f, s) suppressMessages(as.matrix(readxl::read_excel(f, sheet = s, col_names = FALSE, col_types = "text", .name_repair = "minimal")))
  ffill <- function(x) { for (i in seq_along(x)[-1]) if (is.na(x[i])) x[i] <- x[i - 1]; x }
  fs <- list.files(file.path(RAW_DIR, "epa_design_values"), "\\.xlsx$", full.names = TRUE)
  res <- list(); cnt <- list()
  for (f in fs) {
    b <- tolower(basename(f)); pol <- if (grepl("^no2", b)) "no2" else if (grepl("^pm25", b)) "pm25" else "o3"
    vint <- as.integer(sub(".*designvalues_20\\d{2}_?(20\\d{2}).*", "\\1", b)); stopifnot(vint %in% 2012:2023)
    sh <- readxl::excel_sheets(f)
    for (s in grep("table ?(4|6)", sh, ignore.case = TRUE, value = TRUE)) {
      m <- rd(f, s); tb <- sub(".*table ?([46]).*", "\\1", tolower(s))
      first <- which(apply(m, 1, function(r) sum(grepl("^\\d{8,9}$", r)) > 0 | sum(grepl("^\\d{2}$", r)) >= 1 & sum(grepl("^\\d{3}$", r)) >= 1))[1]   # first data row
      if (is.na(first)) { cat("NO DATA ROWS", basename(f), s, "\n"); next }
      h <- m[max(1, first - 3):(first - 1), , drop = FALSE]
      own <- h[nrow(h), ]; up <- if (nrow(h) > 1) ffill(h[nrow(h) - 1, ]) else rep(NA, ncol(m))
      d <- m[first:nrow(m), , drop = FALSE]
      sitecol <- which(apply(d, 2, function(v) mean(grepl("^\\d{8,9}$", v))) > 0.5)[1]
      lab <- trimws(gsub("\\s+", " ", own))
      st <- which(grepl("^(ST|State FIPS)$", lab))[1]; co <- which(grepl("^(COU|County FIPS|County FIPs)$", lab))[1]; si <- which(lab == "Site")[1]
      id <- if (!is.na(sitecol)) sprintf("%09d", as.integer(d[, sitecol])) else if (tb == "6" && !anyNA(c(st, co, si))) sprintf("%02d%03d%04d", as.integer(d[, st]), as.integer(d[, co]), as.integer(d[, si]))
            else if (tb == "4") sprintf("%02d%03d", as.integer(d[, st]), as.integer(d[, co])) else { cat("NO SITE ID", basename(f), s, "\n"); next }
      if (tb == "4") id <- substr(id, 1, 5)
      per <- function(x) { z <- regmatches(x, regexec("(\\d{4}) ?- ?(\\d{4})", x))[[1]]; if (length(z)) as.integer(z[3]) else { z <- regmatches(x, regexec("^(\\d{4}) ", x))[[1]]; if (length(z) && grepl("Design Value", x)) as.integer(z[2]) else NA } }
      for (j in seq_len(ncol(m))) {
        if (is.na(lab[j])) next
        y <- per(lab[j]); txt <- paste(up[j], lab[j], if (pol != "o3") s); if (is.na(y) || !grepl("design value|DV hist", paste(up[j], lab[j], s), ignore.case = TRUE)) next
        if (grepl("percent|complete|valid", lab[j], ignore.case = TRUE)) next
        std <- if (pol == "o3") "o3" else { A <- grepl("annual", txt, ignore.case = TRUE); D <- grepl("24-?h|1-? ?h", txt, ignore.case = TRUE)
          lA <- grepl("annual", lab[j], ignore.case = TRUE); lD <- grepl("24-?h|1-? ?h", lab[j], ignore.case = TRUE)
          if (lA != lD) { A <- lA; D <- lD } ; if (A == D && pol == "no2") { D <- grepl("-", lab[j]); A <- !D }   # annual columns carry one year, 1-hour columns a range
          if (A == D) { cat("AMBIGUOUS", basename(f), "|", s, "|", up[j], "|", lab[j], "\n"); next }; paste0(pol, if (A) "_annual" else "_daily") }
        v <- suppressWarnings(as.numeric(d[, j])); if (pol == "o3") v <- round(v * 1000)
        k <- is.finite(v) & !grepl("NA", id)
        if (pol == "pm25" && tb == "6" && j < ncol(m) && is.na(own[j + 1])) k <- k & !(d[, j + 1] %in% c("NV", "NV ", "nv"))   # "NV" beside a value: not valid
        o <- data.table(std = std, id = id[k], year = y, dv = v[k], vintage = vint, ppm = grepl("ppm", lab[j]))
        if (tb == "6") res[[length(res) + 1]] <- o else cnt[[length(cnt) + 1]] <- o
      }
    }
  }
  S <- rbindlist(res)[, .(dv = max(dv)), by = .(std, id, year, vintage)]; setorder(S, std, id, year, -vintage)
  print(dcast(S[, .N, by = .(std, vintage, year)][year >= 2012], std + vintage ~ year, value.var = "N"))
  lat <- S[, .(dv_latest = dv[1], vintage = vintage[1], spread = max(dv) - min(dv)), by = .(std, site = id, year)]
  setnames(lat, "dv_latest", "dv"); print(lat[, .(n = .N, min = min(dv), med = median(dv), max = max(dv), revised = mean(spread > 0)), by = std])
  C <- rbindlist(cnt)[, .(dv = max(dv)), by = .(std, county = id, year, vintage)]; setorder(C, std, county, year, -vintage); C <- C[, .SD[1], by = .(std, county, year)]
  print(dcast(lat[year %in% 2010:2023, .N, by = .(std, year)], year ~ std, value.var = "N")); print(dcast(C[, .N, by = .(std, year)], year ~ std, value.var = "N"))
  put(lat[year >= 2010], "epa_design_values_site.csv"); put(C, "epa_design_values_county.csv")
}

get_districts <- function(yrs = 2010:2023) {
  load(DISTRICT_PANEL_RDATA); d <- district_saipe_panel_final; d$join_id <- std_join_id(d$join_id)
  d <- d[!is.na(d$join_id) & d$year %in% yrs, c("year", "join_id")]; d[!duplicated(st_drop_geometry(d)) & CONUS(d$join_id), ]
}
# ---------------- monitors, their districts, and district counties ----------------
if ("sites" %in% part) {
  a <- rbindlist(lapply(2010:2023, function(y) {
    x <- fread(cmd = paste("unzip -p", shQuote(file.path(RAW_DIR, "aqs_no2", sprintf("annual_conc_by_monitor_%d.zip", y)))), select = c("State Code", "County Code", "Site Num", "Parameter Code", "Latitude", "Longitude", "Datum"))
    setnames(x, c("s", "c", "n", "par", "lat", "lon", "datum")); unique(x[par %in% c(88101, 88502, 44201, 42602)])[, year := y] }))
  a[, `:=`(s = suppressWarnings(as.integer(s)))]; a <- a[!is.na(s) & s <= 56 & abs(lat) > 1]
  a[, site := sprintf("%02d%03d%04d", s, as.integer(c), as.integer(n))]; setorder(a, site, -year)
  si <- a[, .(lat = lat[1], lon = lon[1], datum = datum[1], pm25 = any(par == 88101), pm25_nonfrm = any(par == 88502), o3 = any(par == 44201), no2 = any(par == 42602)), by = site][CONUS(site)]
  dv <- fread(file.path(OUT, "epa_design_values_site.csv"), colClasses = c(site = "character"))
  cat("CONUS DV sites:", uniqueN(dv[CONUS(site)]$site), "without coordinates:", length(setdiff(dv[CONUS(site)]$site, si$site)), "\n"); print(setdiff(dv[CONUS(site)]$site, si$site))
  put(si, "monitor_sites.csv")
  d <- st_make_valid(st_transform(get_districts(), 4326)); p <- st_as_sf(si[, .(site, lat, lon)], coords = c("lon", "lat"), crs = 4326)
  j <- rbindlist(lapply(2010:2023, function(y) { z <- as.data.table(st_drop_geometry(st_join(p, d[d$year == y, "join_id"], left = FALSE))); z[!duplicated(site)][, year := y] }))
  cat("share of sites inside a district, 2016:", nrow(j[year == 2016]) / nrow(si), "\n"); put(j, "monitor_site_district_year.csv")
  # county holding most of each district's area
  cn <- st_make_valid(st_transform(st_read(file.path(RAW_DIR, "census_counties", "cb_2015"), quiet = TRUE)[, "GEOID"], 5070))
  d5 <- st_make_valid(st_transform(d[order(abs(d$year - 2016)), ], 5070)); d5 <- d5[!duplicated(d5$join_id), ]
  x <- suppressWarnings(st_intersection(d5[, "join_id"], cn)); x <- data.table(join_id = x$join_id, county = x$GEOID, area = as.numeric(st_area(x)))
  x[, share := area / sum(area), by = join_id]; setorder(x, join_id, -share); put(x[share > 0.01, .(join_id, county, share)], "district_county.csv")
}

# ---------------- daily value of the cell that holds each monitor ----------------
if ("cells" %in% part) {
  pr <- Sys.getenv("PRODUCT"); cd <- file.path(OUT, "cells"); dir.create(cd, showWarnings = FALSE)
  si <- fread(file.path(OUT, "monitor_sites.csv"), colClasses = c(site = "character"))
  si <- if (pr == "ozone_liu") si[o3 == TRUE] else if (pr == "sedac_no2") si[no2 == TRUE] else si[pm25 == TRUE | pm25_nonfrm == TRUE]
  pt <- vect(as.data.frame(si), geom = c("lon", "lat"), crs = "EPSG:4326")
  sedac <- function(sp, pre) function(y, f) for (m in 1:12) {
    z <- file.path(RAW_DIR, "sedac_aqdh", sp, "daily", sprintf("aqdh-%s-concentrations-contiguous-us-1-km-v1-10-2000-2016-%d%02d-geotiff.zip", pre, y, m)); stopifnot(file.exists(z))
    tmp <- file.path(tempdir(), paste0(sp, y, m)); dir.create(tmp); unzip(z, exdir = tmp)
    for (g in sort(list.files(tmp, "\\.tif$", recursive = TRUE, full.names = TRUE))) f(as.Date(sub(".*_(\\d{8})(_\\d{8})?\\.tif$", "\\1", basename(g)), "%Y%m%d"), rast(g))
    unlink(tmp, recursive = TRUE); cat(format(Sys.time(), "%H:%M:%S"), y, m, "\n") }
  ncr <- function(nc, var, k = NULL) {                       # lon-lat grid to raster, north up
    lon <- ncvar_get(nc, intersect(c("lon", "longitude", "x"), names(nc$dim))[1]); lat <- ncvar_get(nc, intersect(c("lat", "latitude", "y"), names(nc$dim))[1])
    vd <- vapply(nc$var[[var]]$dim, function(d) d$name, ""); st <- rep(1, length(vd)); ct <- rep(-1, length(vd))
    if (!is.null(k)) { ti <- which(!(vd %in% c("lon", "longitude", "x", "lat", "latitude", "y"))); st[ti] <- k; ct[ti] <- 1; vd <- vd[-ti] }
    v <- ncvar_get(nc, var, start = st, count = ct); m <- if (vd[1] %in% c("lon", "longitude", "x")) t(v) else v
    if (lat[1] < lat[length(lat)]) m <- m[nrow(m):1, ]
    if (lon[1] > lon[length(lon)]) m <- m[, ncol(m):1]
    rx <- diff(range(lon)) / (length(lon) - 1); ry <- diff(range(lat)) / (length(lat) - 1)
    rast(m, crs = "EPSG:4326", extent = ext(min(lon) - rx / 2, max(lon) + rx / 2, min(lat) - ry / 2, max(lat) + ry / 2)) }
  days_of <- switch(pr,
    ushighpm25 = function(y, f) { tmp <- file.path(tempdir(), paste0("u", y)); dir.create(tmp); unzip(file.path(RAW_DIR, "ushighpm25", sprintf("USHAP_PM2.5_D1K_%d_V1.zip", y)), exdir = tmp)
      for (g in sort(list.files(tmp, "\\.nc$", recursive = TRUE, full.names = TRUE))) { nc <- nc_open(g); r <- ncr(nc, "PM2.5"); nc_close(nc); f(as.Date(sub(".*_D1K_(\\d{8})_V1\\.nc$", "\\1", basename(g)), "%Y%m%d"), r) }; unlink(tmp, recursive = TRUE) },
    globalhighpm25 = function(y, f) for (g in sort(list.files(file.path(RAW_DIR, "globalhighpm25_conus", y), "\\.tif$", full.names = TRUE))) f(as.Date(sub(".*_(\\d{8})\\.tif$", "\\1", basename(g)), "%Y%m%d"), rast(g)),
    nacr = function(y, f) { nc <- nc_open(list.files(file.path(RAW_DIR, "nacr_pm25"), sprintf("AQF5X_%d_daily", y), full.names = TRUE)); a <- ncatt_get(nc, 0)
      cr <- sprintf("+proj=lcc +lat_1=%s +lat_2=%s +lat_0=%s +lon_0=%s +x_0=0 +y_0=0 +a=6370000 +b=6370000 +units=m +no_defs", a$P_ALP, a$P_BET, a$YCENT, a$XCENT)
      e <- ext(a$XORIG, a$XORIG + a$NCOLS * a$XCELL, a$YORIG, a$YORIG + a$NROWS * a$YCELL); A <- ncvar_get(nc, "PM25_TOT", collapse_degen = FALSE)[, , 1, , drop = TRUE]; nc_close(nc)
      for (k in seq_len(dim(A)[3])) f(as.Date(sprintf("%07d", a$SDATE), "%Y%j") + k - 1, rast(t(A[, , k])[a$NROWS:1, ], crs = cr, extent = e)) },
    ozone_liu = function(y, f) for (m in 1:12) { nc <- nc_open(file.path(RAW_DIR, "ozone_liu", sprintf("CONUS_O3_MDA8_p01_daily_%d%02d.nc", y, m)))
      vn <- grep("o3|ozone|mda8", names(nc$var), ignore.case = TRUE, value = TRUE)[1]; nd <- as.integer(format(seq(as.Date(sprintf("%d-%02d-01", y, m)), by = "month", length.out = 2)[2] - 1, "%d"))
      stopifnot(max(sapply(nc$var[[vn]]$dim, function(d) if (d$name %in% c("lon", "lat", "longitude", "latitude", "x", "y")) 0 else d$len)) == nd)
      A <- ncvar_get(nc, vn); g <- ncr(nc, vn, 1); nc_close(nc)           # whole month at once: the file's small chunks make day-by-day reads slow
      day_r <- function(k) { r <- g; o <- t(A[, , k]); if (flip) o <- o[nrow(o):1, ]; values(r) <- as.vector(t(o)); r }
      flip <- FALSE; if (!isTRUE(all.equal(values(day_r(1), mat = FALSE), values(g, mat = FALSE)))) flip <- TRUE; stopifnot(isTRUE(all.equal(values(day_r(1), mat = FALSE), values(g, mat = FALSE))))
      for (k in seq_len(nd)) f(as.Date(sprintf("%d-%02d-%02d", y, m, k)), day_r(k)); rm(A); cat(format(Sys.time(), "%H:%M:%S"), y, m, "\n") },
    sedac_di = sedac("pm25", "pm2-5"), sedac_no2 = sedac("no2", "no2"))
  do_dist <- pr == "sedac_no2"; dd <- file.path(DERIVED_DIR, "no2", "sedac_daily"); if (do_dist) dir.create(dd, showWarnings = FALSE)
  for (y in as.integer(strsplit(Sys.getenv("YEARS"), ",")[[1]])) {
    fo <- file.path(cd, sprintf("%s_%d.fst", pr, y)); if (file.exists(fo)) { cat(y, "cached\n"); next }
    rows <- list(); drows <- list(); cell <- NULL; geo <- NULL; W <- NULL
    if (do_dist) d_y <- st_make_valid(st_transform(get_districts(y), 4326))
    days_of(y, function(day, r) {
      if (is.null(cell)) {
        cell <<- cellFromXY(r, crds(project(pt, crs(r)))); geo <<- list(dim(r), as.vector(ext(r)))
        if (do_dist) {
          library(exactextractr); d_y <<- st_transform(d_y, crs(r)); ex <- exact_extract(r, d_y, include_cell = TRUE, progress = FALSE)
          W <<- rbindlist(lapply(seq_along(ex), function(i) if (nrow(ex[[i]])) data.table(i = i, cell = ex[[i]]$cell, w = ex[[i]]$coverage_fraction)))[w > 0]
          chk <<- exact_extract(r, d_y, c("mean", "max"), progress = FALSE)
        }
      }
      stopifnot(!is.na(day), identical(dim(r), geo[[1]]), isTRUE(all.equal(as.vector(ext(r)), geo[[2]])))
      v <- values(r, mat = FALSE); rows[[length(rows) + 1]] <<- data.table(site = si$site, date = day, v = v[cell])
      if (do_dist) {
        set(W, j = "v", value = v[W$cell]); a <- W[!is.na(v), .(m = sum(w * v) / sum(w), mx = max(v)), by = i]
        o <- data.table(join_id = d_y$join_id, date = day, no2_mean = NA_real_, no2_max = NA_real_); o[a$i, `:=`(no2_mean = a$m, no2_max = a$mx)]
        if (!length(drows)) { nf <- function(x) { x[!is.finite(x)] <- NA; x }; stopifnot(isTRUE(all.equal(nf(chk$mean), o$no2_mean, tolerance = 1e-5)), isTRUE(all.equal(nf(chk$max), o$no2_max, tolerance = 1e-5))); cat(y, "first day matches exact_extract\n") }
        drows[[length(drows) + 1]] <<- o
      }
    })
    o <- rbindlist(rows); cat(pr, y, "days", uniqueN(o$date), "mean", round(mean(o$v, na.rm = TRUE), 2), "share of sites with no cell value", round(o[, mean(is.na(v))], 4), "\n")
    stopifnot(uniqueN(o$date) >= 365); write_fst(o, fo, compress = 80)
    if (do_dist) write_fst(rbindlist(drows), file.path(dd, sprintf("district_daily_%d.fst", y)), compress = 80)
  }
}

# ---------------- statistics ----------------
p98 <- function(x) { x <- x[is.finite(x)]; n <- length(x); if (n < 300) NA_real_ else sort(x)[floor(0.98 * n) + 1] }   # 8th highest of 365
h4  <- function(x) { x <- x[is.finite(x)]; if (length(x) < 300) NA_real_ else -sort(-x, partial = 4)[4] }
roll3 <- function(d, id, v) {                    # mean of years t-2, t-1, t; all three needed
  a <- CJ(i = unique(d[[id]]), year = min(d$year):max(d$year)); setnames(a, "i", id); a <- d[a, on = c(id, "year")]; setorderv(a, c(id, "year"))
  for (z in v) a[, (z) := (get(z) + data.table::shift(get(z)) + data.table::shift(get(z), 2)) / 3, by = id]
  a
}
agree <- function(a, b) {                        # a = product, b = EPA
  k <- is.finite(a) & is.finite(b); a <- a[k]; b <- b[k]; if (length(a) < 5) return(data.table(n = length(a)))
  data.table(n = length(a), mean_product = mean(a), mean_epa = mean(b), r = cor(a, b), bias = mean(a - b), rmse = sqrt(mean((a - b)^2)))
}
exceed <- function(A, B) {                       # A, B logical: product, EPA
  k <- !is.na(A) & !is.na(B); A <- A[k]; B <- B[k]; pa <- mean(A); pb <- mean(B); pe <- pa * pb + (1 - pa) * (1 - pb)
  data.table(n_epa_over = sum(B), n_product_over = sum(A), n_both = sum(A & B), sensitivity = if (any(B)) mean(A[B]) else NA_real_, specificity = if (any(!B)) mean(!A[!B]) else NA_real_, ppv = if (any(A)) mean(B[A]) else NA_real_, kappa = if (pe < 1) (mean(A == B) - pe) / (1 - pe) else NA_real_)
}
auc <- function(x, y) { k <- is.finite(x) & !is.na(y); x <- x[k]; y <- y[k]; n1 <- as.numeric(sum(y)); n0 <- length(y) - n1; if (!n1 || !n0) NA_real_ else (sum(rank(x)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0) }
EPA <- list(`1` = c("09","23","25","33","44","50"), `2` = c("34","36"), `3` = c("10","11","24","42","51","54"), `4` = c("01","12","13","21","28","37","45","47"), `5` = c("17","18","26","27","39","55"),
            `6` = c("05","22","35","40","48"), `7` = c("19","20","29","31"), `8` = c("08","30","38","46","49","56"), `9` = c("04","06","32"), `10` = c("16","41","53"))
REG <- setNames(rep(names(EPA), lengths(EPA)), unlist(EPA))
PM <- c("ushighpm25", "globalhighpm25", "nacr", "sedac_di")
RND <- list(pm25_daily = function(x) floor(x + 0.5), no2_daily = function(x) floor(x + 0.5), o3 = function(x) floor(x + 1e-9), pm25_annual = function(x) floor(x * 10 + 0.5 + 1e-9) / 10, no2_annual = function(x) floor(x + 0.5))
LIM <- rbind(data.table(std = "pm25_daily", limit = 35, naa = "pm25_2006"), data.table(std = "o3", limit = c(75, 70), naa = c("o3_2008", "o3_2015")), data.table(std = "no2_daily", limit = 100, naa = NA))
LIM_A <- rbind(data.table(std = "pm25_annual", limit = c(15, 12, 9), naa = c("pm25_1997", "pm25_2012", NA)), data.table(std = "no2_annual", limit = 53, naa = NA))

# ---------------- design-value proxies ----------------
if ("metrics" %in% part) {
  cl <- function(p) rbindlist(lapply(list.files(file.path(OUT, "cells"), paste0("^", p, "_\\d{4}\\.fst$"), full.names = TRUE), read_fst, as.data.table = TRUE))
  ny <- c(ushighpm25 = 11, globalhighpm25 = 13, nacr = 12, sedac_di = 7, ozone_liu = 14, sedac_no2 = 7)
  cm <- rbindlist(lapply(names(ny), function(p) {
    x <- cl(p); stopifnot(uniqueN(year(x$date)) == ny[[p]]); f <- if (p == "ozone_liu") h4 else p98
    o <- x[, .(d = f(v), a = if (sum(is.finite(v)) >= 300) mean(v, na.rm = TRUE) else NA_real_), by = .(site, year = year(date))]
    o <- merge(o, roll3(o[, .(site, year, d3 = d, a3 = a)], "site", c("d3", "a3")), by = c("site", "year"), all = TRUE)
    o[, product := p] }))
  setnames(cm, c("d", "a", "d3", "a3"), c("daily_stat_1y", "annual_mean_1y", "daily_stat_3y", "annual_mean_3y")); put(cm, "monitor_cell_metrics.fst")
  n <- rbindlist(lapply(2010:2016, function(y) read_fst(file.path(DERIVED_DIR, "no2", "sedac_daily", sprintf("district_daily_%d.fst", y)), as.data.table = TRUE)))
  stopifnot(uniqueN(n$date) == 2557)
  n <- n[, .(mean_v = p98(no2_mean), maxcell_v = p98(no2_max)), by = .(join_id, year = year(date))]
  n3 <- roll3(n, "join_id", c("mean_v", "maxcell_v"))[, `:=`(std = "no2_daily", product = "sedac_no2")]
  pm <- read_fst(file.path(VAL, "district_year_pm25_design_metrics.fst"), as.data.table = TRUE)[, .(join_id, year, mean_v = p98_3y, maxcell_v = p98_maxcell_3y, std = "pm25_daily", product)]
  oz <- read_fst(file.path(VAL, "district_year_ozone_liu_design_metrics.fst"), as.data.table = TRUE)[, .(join_id, year, mean_v = h4_3y, maxcell_v = h4_maxcell_3y, std = "o3", product = "ozone_liu")]
  D <- rbind(pm, oz, n3, use.names = TRUE)[is.finite(mean_v) & CONUS(join_id)]
  put(D, "district_daily_standard_proxies.fst")
  s <- rbindlist(lapply(seq_len(nrow(LIM)), function(i) D[std == LIM$std[i], .(limit = LIM$limit[i], districts = .N, median = median(mean_v), max = max(mean_v), n_over = sum(RND[[std]](mean_v) > LIM$limit[i]), share_over = mean(RND[[std]](mean_v) > LIM$limit[i]),
    n_over_highest_cell = sum(RND[[std]](maxcell_v) > LIM$limit[i], na.rm = TRUE)), by = .(std, product, year)])); put(s, "district_share_over_daily_limits_by_year.csv")
  print(s[year %in% c(2012, 2016, 2020, 2023)])
}

# ---------------- products against EPA design values ----------------
run_check <- function(D, cm, LIM, tag) {    # D: district proxies; cm: cell values with column v
  dv <- fread(file.path(OUT, "epa_design_values_site.csv"), colClasses = c(site = "character"))[CONUS(site) & std %in% LIM$std]
  j <- fread(file.path(OUT, "monitor_site_district_year.csv"), colClasses = c(site = "character", join_id = "character"))
  pr <- unique(D[, .(std, product)])
  L <- rbindlist(lapply(seq_len(nrow(pr)), function(i) { s <- pr$std[i]; p <- pr$product[i]
    x <- merge(dv[std == s, .(std, site, year, dv)], j, by = c("site", "year"), all.x = TRUE)
    x <- merge(x, D[std == s & product == p, .(join_id, year, district_mean = mean_v, district_highest_cell = maxcell_v)], by = c("join_id", "year"), all.x = TRUE)
    x <- merge(x, cm[std == s & product == p, .(site, year, monitor_cell = v)], by = c("site", "year"), all.x = TRUE); x[, product := p] }))
  L <- melt(L, measure.vars = c("monitor_cell", "district_mean", "district_highest_cell"), variable.name = "place", value.name = "v")[is.finite(v)]
  L[, region := REG[substr(site, 1, 2)]]; put(L, paste0("site_pairs_", tag, ".csv"))
  f <- function(d, s) { a <- agree(d$v, d$dv); rbindlist(lapply(LIM[std == s]$limit, function(l) cbind(limit = l, a, exceed(RND[[s]](d$v) > l, d$dv > l)))) }
  g <- function(L, lab) rbind(L[, f(.SD, std[1]), by = .(std, product, place), .SDcols = c("v", "dv", "std")][, `:=`(sample = lab, scope = "all", level = paste(range(L$year), collapse = "-"))],
    L[, f(.SD, std[1]), by = .(std, product, place, level = as.character(year)), .SDcols = c("v", "dv", "std")][, `:=`(sample = lab, scope = "year")],
    L[, f(.SD, std[1]), by = .(std, product, place, level = region), .SDcols = c("v", "dv", "std")][, `:=`(sample = lab, scope = "region")], use.names = TRUE, fill = TRUE)
  R <- g(L, "own years")
  pmL <- L[grepl("^pm25", std)]; pmL[, k := uniqueN(product), by = .(std, site, year, place)]; if (nrow(pmL)) R <- rbind(R, g(pmL[k == 4], "same sites and years, all 4 products"), use.names = TRUE, fill = TRUE)
  setcolorder(R, c("std", "limit", "product", "place", "sample", "scope", "level")); put(R, paste0("site_check_", tag, ".csv")); print(R[scope == "all" & limit != 9])
  # county: highest district in the county against EPA's county design value
  dc <- fread(file.path(OUT, "district_county.csv"), colClasses = c(join_id = "character", county = "character")); setorder(dc, join_id, -share); dc <- dc[!duplicated(join_id)]
  cv <- fread(file.path(OUT, "epa_design_values_county.csv"), colClasses = c(county = "character"))[CONUS(county)]
  sm <- merge(cv[std %in% LIM$std], dv[, .(site_max = max(dv)), by = .(std, county = substr(site, 1, 5), year)], by = c("std", "county", "year")); cat("county DV equals highest valid site DV:", sm[, mean(dv == site_max)], "of", nrow(sm), "\n")
  E <- merge(D, dc[, .(join_id, county)], by = "join_id")[, .(district_mean = max(mean_v), district_highest_cell = max(maxcell_v, na.rm = TRUE), n_districts = .N), by = .(std, product, county, year)]
  E <- merge(E, cv[, .(std, county, year, dv)], by = c("std", "county", "year")); E <- melt(E, measure.vars = c("district_mean", "district_highest_cell"), variable.name = "place", value.name = "v")[is.finite(v)]; E[, region := REG[substr(county, 1, 2)]]
  put(E, paste0("county_pairs_", tag, ".csv")); Rc <- g(E, "highest district in county vs county DV"); setcolorder(Rc, c("std", "limit", "product", "place", "sample", "scope", "level")); put(Rc, paste0("county_check_", tag, ".csv")); print(Rc[scope == "all" & limit != 9])
}
run_naa <- function(D, LIM, tag) {
  S <- read_fst(file.path(VAL, "district_year_nonattainment.fst"), as.data.table = TRUE)
  dc <- fread(file.path(OUT, "district_county.csv"), colClasses = c(join_id = "character", county = "character")); setorder(dc, join_id, -share); dc <- dc[!duplicated(join_id), .(join_id, county)]
  cv <- fread(file.path(OUT, "epa_design_values_county.csv"), colClasses = c(county = "character"))[std %in% LIM$std]
  ref <- merge(dc, cv, by = "county", allow.cartesian = TRUE)[, .(join_id, year, mean_v = dv, maxcell_v = dv, std, product = "EPA county design value")]
  X <- melt(rbind(D[, .(join_id, year, mean_v, maxcell_v, std, product)], ref), measure.vars = c("mean_v", "maxcell_v"), variable.name = "place", value.name = "v")[is.finite(v)][!(product == "EPA county design value" & place == "maxcell_v")]
  hasdv <- unique(ref[, .(std, join_id, year, monitored = TRUE)]); X <- merge(X, hasdv, by = c("std", "join_id", "year"), all.x = TRUE); X[is.na(monitored), monitored := FALSE]
  one <- function(v, y, s, l) { e <- RND[[s]](v) > l; list(districts = length(y), n_nonattainment = sum(y), auc = auc(v, y), share_nonattainment_over = mean(e[y == 1]), share_attainment_over = mean(e[y == 0]), share_over_that_are_nonattainment = if (any(e)) mean(y[e]) else NA_real_, median_nonattainment = median(v[y == 1]), median_attainment = median(as.numeric(v[y == 0]))) }
  R <- rbindlist(lapply(which(!is.na(LIM$naa)), function(i) { s <- LIM$std[i]; l <- LIM$limit[i]; d <- merge(X[std == s], S[std == LIM$naa[i], .(join_id, year, naa_any, naa_half)], by = c("join_id", "year"))
    rbind(d[, one(v, naa_any, s, l), by = .(product, place)][, `:=`(level = "all years", sample = "all districts")], d[monitored == TRUE, one(v, naa_any, s, l), by = .(product, place)][, `:=`(level = "all years", sample = "districts in counties with an EPA design value")],
          d[, one(v, naa_any, s, l), by = .(product, place, level = as.character(year))][, sample := "all districts"], use.names = TRUE)[, `:=`(standard = LIM$naa[i], limit = l)] }))
  setcolorder(R, c("standard", "limit", "product", "place", "sample", "level")); put(R, paste0("nonattainment_", tag, ".csv")); print(R[level == "all years"])
}
cells <- function(kind) { m <- c(ushighpm25 = "pm25", globalhighpm25 = "pm25", nacr = "pm25", sedac_di = "pm25", ozone_liu = "o3", sedac_no2 = "no2"); cm <- read_fst(file.path(OUT, "monitor_cell_metrics.fst"), as.data.table = TRUE)
  if (kind == "daily") cm[, .(site, year, product, std = fifelse(m[product] == "o3", "o3", paste0(m[product], "_daily")), v = daily_stat_3y)] else cm[product %in% PM, .(site, year, product, std = "pm25_annual", v = annual_mean_3y)] }
if ("check" %in% part) run_check(read_fst(file.path(OUT, "district_daily_standard_proxies.fst"), as.data.table = TRUE), cells("daily"), LIM, "daily")
if ("naa" %in% part) {
  D <- read_fst(file.path(OUT, "district_daily_standard_proxies.fst"), as.data.table = TRUE); run_naa(D, LIM, "daily")
  dv <- fread(file.path(OUT, "epa_design_values_site.csv"), colClasses = c(site = "character"))[std == "no2_daily" & CONUS(site)]
  n <- merge(D[std == "no2_daily", .(districts = .N, highest_district = max(mean_v), districts_over_100 = sum(RND$no2_daily(mean_v) > 100), highest_cell = max(maxcell_v), districts_with_a_cell_over_100 = sum(RND$no2_daily(maxcell_v) > 100)), by = year],
             dv[, .(epa_sites = .N, highest_epa = max(dv), epa_sites_over_100 = sum(dv > 100)), by = year], by = "year", all = TRUE); put(n, "no2_1hour_counts_over_100ppb.csv"); print(n)
}

# ---------------- annual standards (last) ----------------
if ("annual" %in% part) {
  pm <- read_fst(file.path(VAL, "district_year_pm25_design_metrics.fst"), as.data.table = TRUE)[CONUS(join_id), .(join_id, year, mean_v = annual_3y, maxcell_v = annual_maxcell_3y, std = "pm25_annual", product)]
  no2 <- rbindlist(lapply(c("ait", "anenberg", "sedac"), function(k) read_fst(file.path(DERIVED_DIR, "no2", k, "district_year.fst"), as.data.table = TRUE)[CONUS(join_id), .(join_id, year, mean_v = no2_mean, maxcell_v = no2_max, std = "no2_annual", product = k)]))   # one calendar year, as the standard asks
  D <- rbind(pm, no2)[is.finite(mean_v)]
  mn <- fread(file.path(VAL, "no2_monitor_site_years.csv")); mn[, site := { z <- tstrsplit(site, " "); sprintf("%s%03d%04d", sprintf("%02d", as.integer(z[[1]])), as.integer(z[[2]]), as.integer(z[[3]])) }]
  cm <- rbind(cells("annual"), melt(mn[, .(site, year, ait, anenberg, sedac)], id.vars = c("site", "year"), variable.name = "product", value.name = "v", variable.factor = FALSE)[, std := "no2_annual"], use.names = TRUE)
  s <- rbindlist(lapply(seq_len(nrow(LIM_A)), function(i) D[std == LIM_A$std[i], .(limit = LIM_A$limit[i], districts = .N, median = median(mean_v), max = max(mean_v), n_over = sum(RND[[std]](mean_v) > LIM_A$limit[i]), share_over = mean(RND[[std]](mean_v) > LIM_A$limit[i]), n_over_highest_cell = sum(RND[[std]](maxcell_v) > LIM_A$limit[i], na.rm = TRUE)), by = .(std, product, year)]))
  put(s, "district_share_over_annual_limits_by_year.csv"); print(s[year %in% c(2012, 2016, 2020, 2022)])
  run_check(D, cm, LIM_A, "annual"); run_naa(D[std == "pm25_annual"], LIM_A[std == "pm25_annual"], "annual")
  # ozone has no annual standard; annual mean of daily 8-hour maxima, for description only
  o <- fread(file.path(DERIVED_DIR, "district_ozone_liu_daily_mean.csv"), select = c("join_id", "year", "mean_ozone"), colClasses = list(character = "join_id"))[CONUS(join_id), .(mean_mda8 = mean(mean_ozone, na.rm = TRUE)), by = .(join_id, year)]
  put(o[is.finite(mean_mda8), .(districts = .N, p10 = quantile(mean_mda8, .1), median = median(mean_mda8), p90 = quantile(mean_mda8, .9)), by = year], "ozone_annual_mean_mda8_descriptive.csv")
}
cat("done:", part, "\n")
