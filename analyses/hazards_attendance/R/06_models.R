# ============================================================
# 06_models.R -- all models fixed in advance (see README).
# Usage: Rscript 06_models.R <NYC|RI> <main|lags|datefe|checks|loo|perm|all>. The parts do not depend on each other and
# can run side by side. Estimates go to output/parts/, and 07_tables_figures.R combines them.
# Families: single, together, day types + additivity, counts, alternative definitions, continuous,
# PM2.5, lags, placebo; the same at district level; date fixed effects; checks.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
source(file.path(HA_DIR, "R", "functions.R")); setFixest_nthreads(3)
a <- commandArgs(TRUE); PL <- a[1]; part <- if (length(a) > 1) a[2] else "all"; PARTS <- c("main", "lags", "datefe", "checks", "loo", "perm")
stopifnot(PL %in% c("NYC", "RI"), part %in% c(PARTS, "all")); do <- function(k) part %in% c(k, "all"); res <- list()
dir.create(file.path(OUT_DIR, "parts"), showWarnings = FALSE)
add <- function(r) if (!is.null(r) && nrow(r)) res[[length(res) + 1]] <<- r
tT <- paste0("t_", TYPES)
core <- function(d, smp, level, fe = FE_MAIN, spec = "main", w = "enrolled", only = NULL) {
  mt <- function(fam) list(place = PL, level = level, sample = smp, spec = spec, family = fam)
  ok <- function(f) is.null(only) || f %in% only
  if (ok("single")) for (h in HAZARDS) add(fit(d, h, fe, meta = mt("single"), w = w))
  if (ok("together")) add(fit(d, HAZARDS, fe, meta = mt("together"), w = w))
  if (ok("day type")) add(fit(d, tT, fe, meta = mt("day type"), w = w, contrasts = CONTR))
  if (ok("count")) add(fit(d, c("exactly_1", "atleast_2"), fe, meta = mt("count"), w = w))
  if (ok("alternative")) { for (h in c("heat90", "smoke5")) add(fit(d, h, fe, meta = mt("alternative"), w = w)) }
  if (ok("continuous")) for (h in c("tmax", "smoke_pm", "o3")) add(fit(d, h, fe, meta = mt("continuous"), w = w, continuous = TRUE))
  if (ok("pm25")) {
    for (h in c("pm35", "pm15", "pm35_ghap", "pm15_ghap")) add(fit(d, h, fe, meta = mt("pm25"), w = w))
    for (h in c("pm", "pm_ghap")) add(fit(d, h, fe, meta = mt("pm25"), w = w, continuous = TRUE))
    for (h in c("pm35", "pm15", "pm")) add(fit(d, h, fe, extra = "smoke", meta = mt("pm25 adjusted for smoke days"), w = w, continuous = h == "pm")) }
  if (ok("lag")) for (h in c(HAZARDS, "any_hazard", "atleast_2")) add(fit(d, c(h, paste0(h, "_l", 1:3)), fe, meta = mt("lag"), w = w, contrasts = cum(h)))
  if (ok("placebo")) for (h in c(HAZARDS, "any_hazard", "atleast_2")) add(fit(d, paste0(h, "_f5_10"), fe, extra = h, meta = mt("placebo"), w = w))
}
S0 <- load_panel("school", PL); d <- main_sample(S0); D0 <- load_panel("district", PL); dd <- main_sample(D0)
F4 <- c("single", "together", "day type", "count"); FL <- c("lag", "placebo")
if (do("main")) { core(d, "main", "school", only = c(F4, "alternative", "continuous", "pm25")); core(dd, "main", "district", only = c(F4, "alternative", "continuous", "pm25")) }
if (do("lags")) { core(d, "main", "school", only = FL); core(dd, "main", "district", only = FL) }
if (do("datefe")) { core(d, "main", "school", FE_DATE, "date FE", only = F4); core(dd, "main", "district", FE_DATE, "date FE", only = F4) }
if (do("checks")) {
core(d[late_june == 0], "without 17-30 June", "school", only = F4)
for (h in c("heat", "ozone")) add(fit(d, h, extra = setdiff(HAZARDS, h), meta = list(place = PL, level = "school", sample = "main", spec = "main", family = paste("adjusted for the other hazards")), w = "enrolled"))
if (PL == "RI") {
  a <- S0[use == TRUE & date >= MAIN_START & date <= MAIN_END]; core(a, "all reported days", "school", only = F4)
  # inverse probability of reporting: logit on district, school year, month, weekday, hazards and weather
  q <- S0[date >= MAIN_START & date <= MAIN_END]; q[, u := as.integer(use)]
  v <- c(HAZARDS, WX, CALV); q <- q[complete.cases(q[, ..v])]; v <- v[vapply(v, function(k) uniqueN(q[[k]]) > 1, TRUE)]
  lg <- feglm(as.formula(paste("u ~", paste(v, collapse = "+"), "| leaid^sy + mon^sy + dow")), data = q, family = "logit")
  # district-years that always or never report leave the logit: probability 1 or 0 there
  q[, pr := NA_real_]; q[obs(lg), pr := fitted(lg)]; q[is.na(pr) & use == TRUE, pr := 1]
  z <- q[use == TRUE]; z[, ipw := pmin(1 / pr, quantile(1 / pr, 0.99)) * enrolled]
  cat("IPW: reported school-days ", nrow(z), "; weight 1/p median ", median(1 / z$pr), ", 99th percentile ", quantile(1 / z$pr, 0.99), "\n")
  core(z, "all reported days, inverse probability weights", "school", w = "ipw", only = F4)
  po <- S0[main == TRUE & date >= RI_POST[1] & date <= RI_POST[2]]; core(po, "post-pandemic, Sep 2021 - Dec 2023", "school", only = c(F4, "placebo"))
  po <- D0[main == TRUE & date >= RI_POST[1] & date <= RI_POST[2]]; core(po, "post-pandemic, Sep 2021 - Dec 2023", "district", only = F4)
}
}
r <- rbindlist(res, fill = TRUE); if (nrow(r)) fwrite(r, file.path(OUT_DIR, "parts", paste0("models_", PL, "_", part, ".csv")))

# ---- leave one school year out (school level)
if (do("loo")) {
loo <- rbindlist(lapply(sort(unique(d$sy)), function(y) { z <- d[sy != y]; rbind(rbindlist(lapply(HAZARDS, function(h) fit(z, h, meta = list(place = PL, left_out = y, family = "single")))),
  fit(z, c("exactly_1", "atleast_2"), meta = list(place = PL, left_out = y, family = "count")), fit(z, tT, meta = list(place = PL, left_out = y, family = "day type"), contrasts = CONTR)) }), fill = TRUE)
fwrite(loo, file.path(OUT_DIR, paste0("leave_one_year_out_", PL, ".csv")))
}

# ---- permutation tests on one row per date. The school-day outcome and exposures are averaged by
# date after removing each school's school-year mean, then the date series is fitted with the same
# month-by-year, weekday, calendar and weather terms. The hazard series is reassigned (1) by
# swapping whole school years (same week of the year and weekday) and (2) by shifting it by whole weeks (circular
# within the pooled series). p = share of reassignments with |t| at least as large.
if (do("perm")) {
xs <- c(HAZARDS, "exactly_1", "atleast_2", "any_hazard", tT)
z <- copy(d); for (v in c("rate", xs)) z[, (v) := as.numeric(get(v))]
z[, rate := rate - weighted.mean(rate, enrolled), by = .(unit, sy)]
Dt <- z[, c(lapply(.SD, weighted.mean, w = enrolled), list(w = sum(enrolled))), by = .(date, sy, mon, dow, week), .SDcols = c("rate", xs, WX, CALV)][order(date)]
write_fst(Dt, file.path(DERIVED_DIR, paste0("panel_date_", tolower(PL), ".fst")))
X <- model.matrix(~ factor(paste(mon, sy)) + factor(dow) + ppt + snow + snow_prev + cold + pre_break + post_break + first_week + late_june, Dt); X <- X[, colSums(X != 0) > 0]; sw <- sqrt(Dt$w / mean(Dt$w))
Q <- qr(X * sw); ry <- qr.resid(Q, Dt$rate * sw); dfm <- nrow(X) - Q$rank - 1
tstat <- function(H) { rh <- qr.resid(Q, H * sw); ss <- colSums(rh^2); b <- colSums(rh * ry) / ss; e <- sum(ry^2) - b^2 * ss; ifelse(ss < 1e-8, 0, b / sqrt(pmax(e, 1e-12) / dfm / ss)) }
bhat <- function(H) { rh <- qr.resid(Q, H * sw); colSums(rh * ry) / colSums(rh^2) }
xs <- xs[vapply(xs, function(v) sum(Dt[[v]]) > 0, TRUE)]
# position of each date in its school year: blocks of 7 days counted from 1 September, and weekday
Dt[, wk0 := as.integer(date - as.IDate(paste0(sy - 1, "-09-01"))) %/% 7L]
key <- paste(Dt$sy, Dt$wk0, Dt$dow); yrs <- sort(unique(Dt$sy)); n <- nrow(Dt); set.seed(20261224); NP <- 2000
perm <- function(H, B) { t0 <- tstat(cbind(H)); hit <- rep(0L, 2); cnt <- rep(0L, 2)
  P1 <- vapply(seq_len(B), function(b) { s <- sample(yrs); if (all(s == yrs)) s <- rev(yrs); j <- match(paste(s[match(Dt$sy, yrs)], Dt$wk0, Dt$dow), key); v <- H[j]; v[is.na(v)] <- 0; v }, numeric(n))
  wi <- split(seq_len(n), Dt$week); wn <- length(wi); wd <- paste(match(Dt$week, sort(unique(Dt$week))), Dt$dow)
  sh <- sample(wn - 1, B, replace = TRUE); w0 <- match(Dt$week, sort(unique(Dt$week)))
  P2 <- vapply(sh, function(s) { j <- match(paste((w0 - 1 + s) %% wn + 1, Dt$dow), wd); v <- H[j]; v[is.na(v)] <- 0; v }, numeric(n))
  c(t0, (1 + sum(abs(tstat(P1)) >= abs(t0))) / (B + 1), (1 + sum(abs(tstat(P2)) >= abs(t0))) / (B + 1)) }
pm <- rbindlist(lapply(xs, function(v) { H <- Dt[[v]]; k <- perm(H, NP); data.table(place = PL, exposure = v, estimate_date_level = bhat(cbind(H)), t = k[1], p_perm_year_swap = k[2], p_perm_week_shift = k[3], permutations = NP, dates = n, exposed_dates = ndates(d, v)[1]) }))
fwrite(pm, file.path(OUT_DIR, paste0("permutation_", PL, ".csv")))
}
cat("finished ", PL, part, ": ", nrow(r), " estimates\n")
