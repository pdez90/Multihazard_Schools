# ============================================================
# 07b_added_checks.R -- ADDED AFTER THE MAIN RESULTS WERE SEEN (24 December 2026). Leaves every earlier estimate as it was.
#  1. Total PM2.5: the complete planned set (days > 35, days > 15, per 10 ug/m3; USHighPM2.5 and GlobalHighPM2.5; with and
#     without smoke days in the model). GlobalHighPM2.5 with smoke was planned but had not been run. Plus two checks:
#     placebo (exposure 5-10 school days ahead, adjusted for the same day) and leaving out 17-30 June.
#  2. Days at 90 F or hotter (heat90): placebo, without 17-30 June, date effects, leave-one-year-out, permutation tests.
# Usage: Rscript 07b_added_checks.R           runs everything (independent parts side by side)
#        Rscript 07b_added_checks.R <NYC|RI> <leads|pm|heat90|loo|perm>
# The script stops if it cannot reproduce the saved leads, the saved estimates or the saved permutation p-values for heat.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
source(file.path(HA_DIR, "R", "functions.R")); setFixest_nthreads(3)
a <- commandArgs(TRUE); PDIR <- file.path(OUT_DIR, "parts_added"); dir.create(PDIR, showWarnings = FALSE)
FLAG <- c("heat90", "pm35", "pm15", "pm35_ghap", "pm15_ghap"); CONT <- c("pm", "pm_ghap")
same <- function(x, y, what) if (!isTRUE(all.equal(x, y, tolerance = 1e-6))) stop(what, " not reproduced: ", x, " vs ", y)

if (!length(a)) {
  run <- function(j) unlist(parallel::mclapply(seq_len(nrow(j)), function(i) { lg <- file.path(LOG_DIR, sprintf("07b_%s_%s.txt", j$place[i], j$part[i]))
    system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(HA_DIR, "R", "07b_added_checks.R")), j$place[i], j$part[i]), stdout = lg, stderr = lg) }, mc.cores = 8, mc.preschedule = FALSE))
  for (p in list("leads", c("pm", "heat90", "loo", "perm"))) { j <- expand.grid(part = p, place = c("NYC", "RI"), stringsAsFactors = FALSE); if (any(run(j) != 0)) stop("a part failed; see logs/07b_*.txt") }
  rd <- function(k) { r <- rbindlist(lapply(c("NYC", "RI"), function(p) fread(file.path(PDIR, paste0(p, "_", k, ".csv")))), fill = TRUE); if ("flag" %in% names(r)) r[is.na(flag), flag := ""]; r }
  P <- rd("pm"); P[, q := NA_real_]; P[check == "main" & flag == "", q := p.adjust(p, "BH"), by = .(place, level, smoke_in_model)]
  fwrite(P, file.path(OUT_DIR, "added_pm25.csv")); fwrite(rd("heat90"), file.path(OUT_DIR, "added_heat90_checks.csv"))
  fwrite(rd("loo"), file.path(OUT_DIR, "added_heat90_leave_one_year_out.csv")); fwrite(rd("perm"), file.path(OUT_DIR, "added_heat90_permutation.csv"))
  cat("PM2.5 rows:", nrow(P), "\n"); quit(save = "no")
}
PL <- a[1]; part <- a[2]; res <- list(); add <- function(r) if (!is.null(r) && nrow(r)) res[[length(res) + 1]] <<- r
LF <- function(level) file.path(DERIVED_DIR, paste0("leads_added_", level, "_", tolower(PL), ".fst"))

if (part == "leads") {   # exposure 5-10 school days ahead, on every school day, built as in 04_panels.R
  all_dates <- seq(DATE_MIN, DATE_MAX, by = 1L); rd <- function(p) { x <- prism_day(readRDS(file.path(DERIVED_DIR, "points", paste0(p, ".rds"))), p); z <- matrix(NA_real_, nrow(x), length(all_dates)); z[, match(as.IDate(colnames(x)), all_dates)] <- x; z }
  M <- list(tmax = rd("tmax"), smoke_pm = rd("smoke"), pm = rd("ushigh"), pm_ghap = rd("ghap"))
  cal <- fread(file.path(OUT_DIR, paste0("calendar_", tolower(PL), ".csv")))[, date := as.IDate(date)][date >= DATE_MIN & date <= DATE_MAX]
  cal <- cal[offday == 0 & usable > 0 & !wday(date) %in% c(1, 7), .(sy, date)][order(date)]
  lead_ <- function(H) { H[, `:=`(heat90 = as.integer(tmax * 1.8 + 32 >= HEAT_F), smoke = as.integer(smoke_pm > 0), pm35 = as.integer(pm > PM_EPA), pm15 = as.integer(pm > PM_WHO), pm35_ghap = as.integer(pm_ghap > PM_EPA), pm15_ghap = as.integer(pm_ghap > PM_WHO))]
    setorder(H, id, sy, date); for (v in c("smoke", FLAG)) H[, (paste0(v, "_f5_10")) := Reduce(`+`, lapply(5:10, function(j) shift(get(v), -j))), by = .(id, sy)]
    for (v in CONT) H[, (paste0(v, "_f5_10")) := Reduce(`+`, lapply(5:10, function(j) shift(get(v), -j))) / 6 / 10, by = .(id, sy)]
    H[, c("id", "sy", "date", paste0(c("smoke", FLAG, CONT), "_f5_10")), with = FALSE] }
  S <- load_panel("school", PL); H <- merge(unique(S[, .(id = pid, sy)]), cal, by = "sy", allow.cartesian = TRUE); ix <- cbind(H$id, match(H$date, all_dates)); for (v in names(M)) H[, (v) := M[[v]][ix]]
  L <- lead_(H); z <- L[S[, .(id = pid, sy, date, old = smoke_f5_10)], on = .(id, sy, date)]; stopifnot(identical(is.na(z$old), is.na(z$smoke_f5_10)), all(z$old == z$smoke_f5_10, na.rm = TRUE)); setnames(L, "id", "pid"); write_fst(L, LF("school"))
  if (PL == "NYC") S <- S[as.integer(district) <= 32]
  W <- S[use == TRUE, .(w = mean(enrolled)), by = .(district, sy, unit, pid)]
  D <- rbindlist(lapply(split(W, by = c("district", "sy")), function(w) { dd <- cal[sy == w$sy[1], date]; cc <- match(dd, all_dates); data.table(id = w$district[1], sy = w$sy[1], date = dd, as.data.table(lapply(M, function(x) as.vector(crossprod(x[w$pid, cc, drop = FALSE], w$w)) / sum(w$w)))) }))
  L <- lead_(D); P <- load_panel("district", PL); z <- L[P[, .(id = district, sy, date, old = smoke_f5_10)], on = .(id, sy, date)]; stopifnot(identical(is.na(z$old), is.na(z$smoke_f5_10)), all(z$old == z$smoke_f5_10, na.rm = TRUE)); setnames(L, "id", "district"); write_fst(L, LF("district"))
  cat("leads built; smoke leads equal the saved ones on every row\n"); quit(save = "no")
}
get_ <- function(level) { d <- main_sample(load_panel(level, PL)); k <- c(if (level == "school") "pid" else "district", "sy", "date"); L <- read_fst(LF(level), as.data.table = TRUE)[, smoke_f5_10 := NULL]
  n <- nrow(d); d <- merge(d, L, by = k); stopifnot(nrow(d) == n); d[, `:=`(pm_10 = pm / 10, pm_ghap_10 = pm_ghap / 10)][] }
E0 <- fread(file.path(OUT_DIR, "all_estimates.csv"))[place == PL & sample == "main" & spec == "main"]
lv <- function(x) c("school", "district")

if (part == "pm") {
  X <- data.table(x = c("pm35", "pm15", "pm_10", "pm35_ghap", "pm15_ghap", "pm_ghap_10"), lead = paste0(c("pm35", "pm15", "pm", "pm35_ghap", "pm15_ghap", "pm_ghap"), "_f5_10"), cont = c(FALSE, FALSE, TRUE), product = rep(c("USHighPM2.5", "GlobalHighPM2.5"), each = 3), exposure = c("days > 35", "days > 15", "per 10 ug/m3"))
  for (l in lv()) { d <- get_(l); for (i in seq_len(nrow(X))) for (s in c(FALSE, TRUE)) { sm <- if (s) "smoke"; m <- function(k) list(place = PL, level = l, product = X$product[i], exposure = X$exposure[i], smoke_in_model = s, check = k)
      r <- fit(d, X$x[i], extra = sm, meta = m("main"), continuous = X$cont[i])
      if (is.null(r)) { cat(l, X$x[i], "no exposed day\n"); add(data.table(as.data.table(m("main")), term = X$x[i], n_dates = 0, n_dates_10pct = 0, flag = "too few dates")); next }
      old <- E0[level == l & family == if (s) "pm25 adjusted for smoke days" else "pm25"][term == sub("_10$", "", X$x[i]), estimate]; if (length(old)) same(r$estimate / if (X$cont[i]) 10 else 1, old, paste(l, X$x[i])) else cat("not run before: ", l, X$x[i], "smoke in model", s, "\n")
      add(r); add(fit(d[late_june == 0], X$x[i], extra = sm, meta = m("without 17-30 June"), continuous = X$cont[i]))
      add(fit(d, X$lead[i], extra = c(X$x[i], sm), meta = m("placebo, 5-10 school days ahead"), continuous = X$cont[i])) } }
}
if (part == "heat90") for (l in lv()) { d <- get_(l); m <- function(k) list(place = PL, level = l, check = k)
  r <- fit(d, "heat90", meta = m("main")); same(r$estimate, E0[level == l & term == "heat90", estimate], paste(l, "heat90")); add(r)
  add(fit(d, "heat90_f5_10", extra = "heat90", meta = m("placebo, 5-10 school days ahead"))); add(fit(d[late_june == 0], "heat90", meta = m("without 17-30 June"))); add(fit(d, "heat90", FE_DATE, meta = m("date effects"))) }
if (part == "loo") { d <- main_sample(load_panel("school", PL)); for (y in sort(unique(d$sy))) add(fit(d[sy != y], "heat90", meta = list(place = PL, level = "school", left_out = y))) }
if (part == "perm") {    # same code and seed as 06_models.R; heat is run first and must give the saved p-values
  d <- main_sample(load_panel("school", PL)); xs <- c("heat", "heat90"); z <- copy(d); for (v in c("rate", xs)) z[, (v) := as.numeric(get(v))]
  z[, rate := rate - weighted.mean(rate, enrolled), by = .(unit, sy)]
  Dt <- z[, c(lapply(.SD, weighted.mean, w = enrolled), list(w = sum(enrolled))), by = .(date, sy, mon, dow, week), .SDcols = c("rate", xs, WX, CALV)][order(date)]
  X <- model.matrix(~ factor(paste(mon, sy)) + factor(dow) + ppt + snow + snow_prev + cold + pre_break + post_break + first_week + late_june, Dt); X <- X[, colSums(X != 0) > 0]; sw <- sqrt(Dt$w / mean(Dt$w))
  Q <- qr(X * sw); ry <- qr.resid(Q, Dt$rate * sw); dfm <- nrow(X) - Q$rank - 1
  tstat <- function(H) { rh <- qr.resid(Q, H * sw); ss <- colSums(rh^2); b <- colSums(rh * ry) / ss; e <- sum(ry^2) - b^2 * ss; ifelse(ss < 1e-8, 0, b / sqrt(pmax(e, 1e-12) / dfm / ss)) }
  bhat <- function(H) { rh <- qr.resid(Q, H * sw); colSums(rh * ry) / colSums(rh^2) }
  Dt[, wk0 := as.integer(date - as.IDate(paste0(sy - 1, "-09-01"))) %/% 7L]
  key <- paste(Dt$sy, Dt$wk0, Dt$dow); yrs <- sort(unique(Dt$sy)); n <- nrow(Dt); set.seed(20261224); NP <- 2000
  perm <- function(H, B) { t0 <- tstat(cbind(H))
    P1 <- vapply(seq_len(B), function(b) { s <- sample(yrs); if (all(s == yrs)) s <- rev(yrs); j <- match(paste(s[match(Dt$sy, yrs)], Dt$wk0, Dt$dow), key); v <- H[j]; v[is.na(v)] <- 0; v }, numeric(n))
    wn <- uniqueN(Dt$week); w0 <- match(Dt$week, sort(unique(Dt$week))); wd <- paste(w0, Dt$dow); sh <- sample(wn - 1, B, replace = TRUE)
    P2 <- vapply(sh, function(s) { j <- match(paste((w0 - 1 + s) %% wn + 1, Dt$dow), wd); v <- H[j]; v[is.na(v)] <- 0; v }, numeric(n))
    c(t0, (1 + sum(abs(tstat(P1)) >= abs(t0))) / (B + 1), (1 + sum(abs(tstat(P2)) >= abs(t0))) / (B + 1)) }
  pm <- rbindlist(lapply(xs, function(v) { H <- Dt[[v]]; k <- perm(H, NP); data.table(place = PL, exposure = v, estimate_date_level = bhat(cbind(H)), t = k[1], p_perm_year_swap = k[2], p_perm_week_shift = k[3], permutations = NP, dates = n, exposed_dates = ndates(d, v)[1]) }))
  o <- fread(file.path(OUT_DIR, paste0("permutation_", PL, ".csv")))[exposure == "heat"]; same(unlist(pm[1, .(t, p_perm_year_swap, p_perm_week_shift)]), unlist(o[, .(t, p_perm_year_swap, p_perm_week_shift)]), "permutation for heat"); add(pm[exposure == "heat90"])
}
r <- rbindlist(res, fill = TRUE); fwrite(r, file.path(PDIR, paste0(PL, "_", part, ".csv"))); cat("finished", PL, part, nrow(r), "rows\n")
