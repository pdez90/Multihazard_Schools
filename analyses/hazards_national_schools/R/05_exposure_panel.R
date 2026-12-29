# ============================================================
# 05_exposure_panel.R -- hazard days by school location and school year (July-June), three windows.
#
# suffix _p  school-point measure: smoke, ozone, burn zone at the school; heat and storm from the district
#            holding the school (national PRISM rasters are not on disk, and storms are defined by district)
# suffix _d  district measure: all five from the national district-day file
# Storm day (SchoolDistricts R/08): winds of 18 m/s or more from the storm somewhere in the district, on dates when
# a storm track point lay within the main pipeline's distance of it.
# Missing is not zero. A count is missing when its source is missing on any day of the window:
#   heat   no May-Sept 2010-2014 PRISM baseline for the district, or missing tmax
#   ozone  no value in the product (outside the contiguous US)
#   smoke, storm  outside the contiguous US (the smoke grid and the storm model cover only the lower 48 states and DC)
#   burn   Puerto Rico and the territories
# Counts of several hazards need all five sources.
# Usage: Rscript 05_exposure_panel.R [prep | sy]; without arguments all years run in parallel and are combined.
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(fst); library(parallel) }); options(width = 200); setDTthreads(2)
DD <- file.path(DERIVED_DIR, "daily"); PD <- read_fst(file.path(DERIVED_DIR, "point_district.fst"), as.data.table = TRUE); np <- max(PD$pid)
days_of <- function(y) seq(as.Date(sprintf("%d-01-01", y)), as.Date(sprintf("%d-12-31", y)), by = 1)
DC <- c(heat = "heat_eh_paper", smoke = "smoke_gt0", ozone = "ozone_ge140_ugm3", storm = "tc_storm_or_hurricane", burn = "wildfire_burn_any")

# district x day flags for one calendar year, kept until the daily file or the panel changes
prep_district <- function() {
  f <- file.path(DD, sprintf("district_%d.rds", 2010:2023)); if (all(cache_ok(f, c(DAILY_FST, PANEL_FST)))) return(invisible())
  z <- read_fst(DAILY_FST, columns = c("join_id", "date", DC, "mean_ozone"), as.data.table = TRUE); setnames(z, DC, names(DC)); z[, y := year(date)]
  base <- read_fst(PANEL_FST, columns = c("join_id", "year", "days_heat_eh_paper"), as.data.table = TRUE)[is.na(days_heat_eh_paper)]
  say("districts with no heat baseline in one or more years: ", uniqueN(base$join_id), "; district-years: ", nrow(base))
  for (yy in 2010:2023) {
    q <- z[y == yy]; id <- sort(unique(q$join_id)); dd <- days_of(yy); ij <- cbind(match(q$join_id, id), as.integer(as.Date(q$date) - dd[1]) + 1L); stopifnot(!anyDuplicated(ij))
    mk <- function(v, na) { m <- matrix(as.raw(2), length(id), length(dd)); r <- as.raw(v); r[na] <- as.raw(2); m[ij] <- r; m }
    out <- substr(q$join_id, 1, 2) %in% NON_CONUS; terr <- substr(q$join_id, 1, 2) %in% setdiff(NON_CONUS, c("02", "15"))
    t <- rbindlist(lapply(list.files(file.path(PRISM_DISTRICT_DIR, paste0("prism_", yy + 0:1), "monthly_csv"), full.names = TRUE), fread, select = c("date", "join_id", "tmax_daily"), colClasses = list(character = "join_id")))
    t <- t[is.finite(tmax_daily), .(join_id = pad(join_id, 7), date = as.IDate(date), ok = TRUE)]; t <- unique(prism_calendar(unique(t), "join_id"))[year(date) == yy]; q <- t[q, on = c("join_id", "date")]
    hna <- !(q$ok %in% TRUE) | q$join_id %in% base[year == yy]$join_id
    l <- list(id = id, heat = mk(q$heat, hna), smoke = mk(q$smoke, out), ozone = mk(q$ozone, is.na(q$mean_ozone)), storm = mk(q$storm, out), burn = mk(q$burn, terr))
    saveRDS(l, f[yy - 2009], compress = FALSE); cat("district", yy, length(id), "districts; heat missing for", uniqueN(q$join_id[hna]), "(", uniqueN(base[year == yy]$join_id), "without baseline ); ozone missing for", uniqueN(q$join_id[is.na(q$mean_ozone)]), "\n")
  }
}
types <- lapply(1:31, function(k) HAZ[bitwAnd(k, 2^(0:4)) > 0]); tname <- c("none", vapply(types, function(s) paste0("only_", paste(s, collapse = "_")), ""))
has <- function(h) which(vapply(0:31, function(k) all(bitwAnd(k, 2^(match(h, HAZ) - 1)) > 0), TRUE)); nh <- vapply(0:31, function(k) sum(bitwAnd(k, 2^(0:4)) > 0), 1)

one_sy <- function(sy) {
  dd <- c(days_of(sy - 1L), days_of(sy)); keep <- which(dd >= as.Date(sprintf("%d-07-01", sy - 1)) & dd <= as.Date(sprintf("%d-06-30", sy))); d <- dd[keep]; m <- as.integer(format(d, "%m")); md <- as.integer(format(d, "%m%d"))
  W <- list(sch = which(!format(d, "%u") %in% c("6", "7") & (md >= 815 | md <= 615) & !(md >= 1220 | md <= 103)), full = seq_along(d), sepmay = which(m >= 9 | m <= 5))
  get_p <- function(prod) { a <- lapply((sy - 1L):sy, function(y) { x <- readRDS(file.path(DD, sprintf("%s_%d.rds", prod, y))); r <- x$m[x$cell, ]; r[is.na(x$cell), ] <- as.raw(2); r }); cbind(a[[1]], a[[2]])[, keep] }
  D <- lapply((sy - 1L):sy, function(y) readRDS(file.path(DD, sprintf("district_%d.rds", y)))); row <- lapply(1:2, function(i) { j <- PD[year == sy - 2L + i][order(pid)]$join_id; match(j, D[[i]]$id) })
  get_d <- function(h) { a <- lapply(1:2, function(i) { r <- D[[i]][[h]][row[[i]], ]; r[is.na(row[[i]]), ] <- as.raw(2); r }); cbind(a[[1]], a[[2]])[, keep] }
  res <- data.table(pid = seq_len(np), sy = sy); two <- as.raw(2); one <- as.raw(1)
  for (src in c("p", "d")) {
    M <- matrix(0L, np, length(d)); na <- list()
    for (i in 1:5) { h <- HAZ[i]; x <- if (src == "p" && h %in% c("smoke", "ozone", "burn")) get_p(h) else get_d(h)
      M <- M + (x == one) * as.integer(2^(i - 1)); na[[h]] <- lapply(W, function(w) rowSums(x[, w] == two)) }
    for (w in names(W)) {
      X <- M[, W[[w]]]; T32 <- vapply(0:31, function(k) as.integer(rowSums(X == k)), integer(np)); stopifnot(all(rowSums(T32) == length(W[[w]])))
      N <- vapply(HAZ, function(h) na[[h]][[w]] > 0, logical(np)); put <- function(nm, v, bad) { v[bad] <- NA; set(res, j = paste(nm, w, src, sep = "_"), value = as.integer(v)) }
      sm <- function(k) if (length(k) == 1) T32[, k] else rowSums(T32[, k])
      for (h in HAZ) put(h, sm(has(h)), N[, h])
      for (pr in list(c("heat", "smoke"), c("smoke", "ozone"), c("heat", "ozone"))) put(paste(pr, collapse = "_"), sm(has(pr)), rowSums(N[, pr]) > 0)
      anyN <- rowSums(N) > 0; put("exactly_1", sm(which(nh == 1)), anyN); put("atleast_2", sm(which(nh >= 2)), anyN); put("any_hazard", sm(which(nh >= 1)), anyN)
      if (w == "sch") for (k in 2:32) put(tname[k], T32[, k], anyN)
    }
    rm(M); gc(verbose = FALSE)
  }
  for (w in names(W)) set(res, j = paste0("ndays_", w), value = length(W[[w]]))
  if (all(file.exists(file.path(DD, sprintf("pm_%d.rds", (sy - 1):sy))))) {
    a <- lapply((sy - 1L):sy, function(y) { x <- readRDS(file.path(DD, sprintf("pm_%d.rds", y))); x$m[x$cell, ] / 10 }); X <- cbind(a[[1]], a[[2]])[, keep]
    for (w in names(W)) { x <- X[, W[[w]]]; bad <- rowSums(is.na(x)) > 0; for (k in list(list("pm_mean", rowMeans(x)), list("pm_gt35", rowSums(x > PM_EPA)), list("pm_gt15", rowSums(x > PM_WHO)))) { v <- as.numeric(k[[2]]); v[bad] <- NA; set(res, j = paste(k[[1]], w, "p", sep = "_"), value = v) } }
  }
  f <- file.path(DERIVED_DIR, "exposure"); dir.create(f, showWarnings = FALSE); write_fst(res, file.path(f, sprintf("exposure_%d.fst", sy))); cat(format(Sys.time(), "%H:%M:%S"), "school year", sy, "windows", lengths(W), "\n"); TRUE
}
a <- commandArgs(TRUE); prep_district(); if (identical(a, "prep")) quit(save = "no")
ys <- if (length(a)) as.integer(a) else SY_ALL
r <- mclapply(ys, one_sy, mc.cores = 3, mc.preschedule = FALSE); if (!all(vapply(r, isTRUE, TRUE))) { print(r); stop("a year failed") }
if (!length(a)) { x <- rbindlist(lapply(SY_ALL, function(y) read_fst(file.path(DERIVED_DIR, "exposure", sprintf("exposure_%d.fst", y)), as.data.table = TRUE)), fill = TRUE); write_fst(x, file.path(DERIVED_DIR, "exposure_points_sy.fst")); cat("rows", nrow(x), "columns", ncol(x), "\n") }
