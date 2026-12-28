# ============================================================
# 15q_calendar_window_sensitivity.R
# How the definition of the school year changes exposure and disparities.
#
# R/15g compares the calendar year with August-June and September-May. This script adds
# windows that move the start and end of the school year one month or half a month at a time,
# so the contribution of August and of June can be read separately, and weekday versions of
# each window:
#   calendar      all days
#   aug_jun       August 1 to June 30 (every month except July)
#   aug_may       August 1 to May 31 (adds August to September-May)
#   sep_jun       September 1 to June 30 (adds June to September-May)
#   sep_may       September 1 to May 31
#   aug15_jun15   August 15 to June 15
#   aug15_may31   August 15 to May 31
#   sep1_jun15    September 1 to June 15
#   *_wd          the same windows, Monday to Friday only (no holiday adjustment)
#   jun, jul, aug June, July or August alone, to isolate each summer month
# No national dataset gives each district's school start and end dates, so the windows bracket
# common calendars rather than reproduce them.
#
# For each window it refits the main disparity model (race shares + log density, state-by-year
# fixed effects, standard errors clustered by state) and reports each estimate in absolute terms
# (days per 10 points) and relative to the window's mean exposure. A Poisson pseudo-maximum
# likelihood model with the same fixed effects gives the relative disparity directly, as the
# percent change in expected hazard days per 10-point higher share. It also refits the district
# fixed-effects trend and computes the co-occurrence ratio against within-month independence.
#
# Outputs, in output/revision/calendar_windows/:
#   cw_means.csv        mean days per district-year and days in window, by window
#   cw_race.csv         linear disparity models, absolute and relative to the window mean
#   cw_race_ppml.csv    Poisson models, percent change per 10 points
#   cw_trends.csv       trend models (district fixed effects, linear year)
#   cw_ratio.csv        observed and expected multi-hazard days under within-month independence
#   cw_county.csv       disparities with county fixed effects and split into between- and within-county
#                       parts (county mean of each share and the deviation from it), by window
#   cw_boot.csv         paired state cluster bootstrap for the key three disparities: share of the
#                       calendar-year estimate kept, and the difference from the calendar year on the
#                       absolute, relative-to-mean, per-100-eligible-days and Poisson scales, with p-values
#   cw_boot_draws.csv   the bootstrap draws
# ============================================================

source(here::here("R", "00_config.R"))
source(here::here("R", "model_helpers.R"))
source(here::here("R", "coexposure_helpers.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
})
setDTthreads(4)
setFixest_notes(FALSE)
out_dir <- file.path(OUTPUT_DIR, "revision", "calendar_windows")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  ifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x)
}
CONUS_FIPS <- c("01","04","05","06","08","09","10","11","12","13","16","17","18","19","20","21","22","23","24","25",
                "26","27","28","29","30","31","32","33","34","35","36","37","38","39","40","41","42","44","45","46",
                "47","48","49","50","51","53","54","55","56")
day_cols <- c(heat = "heat_eh_paper", ozone = "ozone_ge140_ugm3", smoke = "smoke_gt0",
              tc = "tc_storm_or_hurricane", burn = "wildfire_burn_any")
H <- length(day_cols)
RACE <- c("race_hispanic", "race_black", "race_asian", "race_aian")
BASE <- c("calendar", "aug_jun", "aug_may", "sep_jun", "sep_may", "aug15_jun15", "aug15_may31", "sep1_jun15")
WINDOWS <- c(BASE, paste0(setdiff(BASE, "calendar"), "_wd"), "jun", "jul", "aug")
B_REPS <- as.integer(Sys.getenv("CW_BOOT_REPS", "300"))

# ---------------- Panel covariates ----------------
pan <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
  columns = c("join_id", "year", "days_heat_eh_paper", "log_pop_density", paste0("pct_", c("hispanic", "black", "asian", "aian")))))
pan[, join_id := std_join_id(join_id)]
pan <- pan[year %in% ANALYSIS_YEARS & substr(join_id, 1, 2) %in% CONUS_FIPS]
pan[, `:=`(st = substr(join_id, 1, 2), log_pop_density_plus1 = as.numeric(log_pop_density))]
pan[, state_year := paste0(st, "_", year)]
for (r in c("hispanic", "black", "asian", "aian")) {
  v <- as.numeric(pan[[paste0("pct_", r)]]); if (max(v, na.rm = TRUE) > 1.5) v <- v / 100
  pan[, (paste0("race_", r)) := v]
}
heat_ok <- pan[!is.na(days_heat_eh_paper), paste(join_id, year)]

# ---------------- Daily data ----------------
dd <- as.data.table(read_fst(file.path(COEXP_DIR, "district_day_2010_2023_hazards_coexposures.fst"),
                             columns = c("join_id", "date", "year", unname(day_cols))))
dd[, join_id := std_join_id(join_id)]
dd <- dd[year %in% ANALYSIS_YEARS & paste(join_id, year) %in% pan[, paste(join_id, year)]]
fill_flags_checked(dd, unname(day_cols), heat_known = heat_ok)  # stops if a missing value would be counted as no hazard
dd[, date := as.IDate(date)]
dd[, `:=`(m = month(date), md = mday(date), wd = wday(date))]
dd[, n_haz := Reduce(`+`, .SD), .SDcols = unname(day_cols)]
gc()

in_base <- function(w) {
  m <- dd$m; md <- dd$md
  switch(w,
    calendar = rep(TRUE, nrow(dd)),
    aug_jun = m != 7L,
    aug_may = !m %in% 6:7,
    sep_jun = !m %in% 7:8,
    sep_may = !m %in% 6:8,
    aug15_jun15 = !(m == 7L | (m == 6L & md > 15L) | (m == 8L & md < 15L)),
    aug15_may31 = !(m %in% 6:7 | (m == 8L & md < 15L)),
    sep1_jun15 = !(m %in% 7:8 | (m == 6L & md > 15L)),
    jun = m == 6L, jul = m == 7L, aug = m == 8L)
}
in_window <- function(w) {
  if (endsWith(w, "_wd")) in_base(sub("_wd$", "", w)) & dd$wd %in% 2:6 else in_base(w)
}

pb_expect <- function(g) {
  pm <- lapply(day_cols, function(cc) g[[cc]] / g$n_days)
  q <- lapply(pm, function(p) 1 - p)
  prodq <- function(skip = integer()) Reduce(`*`, q[setdiff(seq_len(H), skip)])
  p0 <- prodq(); p1 <- Reduce(`+`, lapply(seq_len(H), function(k) pm[[k]] * prodq(k)))
  list(exp_2plus = g$n_days * (1 - p0 - p1))
}

counts <- rbindlist(lapply(WINDOWS, function(w) {
  keep <- in_window(w)
  x <- dd[keep, c(list(n_days = .N, days_2plus = sum(n_haz >= 2L), days_3plus = sum(n_haz >= 3L)), lapply(.SD, sum)),
          by = .(join_id, year), .SDcols = unname(day_cols)]
  xm <- dd[keep, c(list(n_days = .N), lapply(.SD, sum)), by = .(join_id, year, m), .SDcols = unname(day_cols)]
  em <- pb_expect(xm)
  xm <- xm[, .(join_id, year, e2 = em$exp_2plus)][, .(exp_2plus_month = sum(e2)), by = .(join_id, year)]
  x <- merge(x, xm, by = c("join_id", "year"))
  x[, window := w]
  message("window ", w, ": ", nrow(x), " district-years")
  x
}))
rm(dd); gc()
setnames(counts, unname(day_cols), paste0("days_", names(day_cols)))
hz_cols <- c("days_heat", "days_2plus", "days_3plus", "exp_2plus_month")
counts[!paste(join_id, year) %in% heat_ok, (hz_cols) := NA_real_]
d <- merge(counts, pan[, c("join_id", "year", "st", "state_year", "log_pop_density_plus1", RACE), with = FALSE],
           by = c("join_id", "year"))

OUT <- c("Heat" = "days_heat", "Ozone >=70 ppb" = "days_ozone", "Smoke >0 ug/m3" = "days_smoke",
         "Tropical storm" = "days_tc", "Wildfire burn" = "days_burn",
         "At least 2 hazards" = "days_2plus", "At least 3 hazards" = "days_3plus")

means <- d[, c(list(district_years = .N, days_in_window = mean(n_days)), lapply(.SD, mean, na.rm = TRUE)),
           by = window, .SDcols = unname(OUT)]
for (v in unname(OUT)) means[, (paste0(v, "_per100")) := 100 * get(v) / days_in_window]
fwrite(means, file.path(out_dir, "cw_means.csv"))

tidy <- function(m, keep) {
  if (is.null(m)) return(NULL)
  ct <- as.data.table(coeftable(m), keep.rownames = "term"); setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct[term %in% keep][, n_obs := nobs(m)][]
}
rhs <- paste(c(RACE, "log_pop_density_plus1"), collapse = " + ")

# Linear models, absolute and relative to the window mean
rc <- rbindlist(lapply(WINDOWS, function(w) rbindlist(lapply(names(OUT), function(lbl) {
  x <- d[window == w]
  m <- tryCatch(feols(as.formula(paste(OUT[[lbl]], "~", rhs, "| state_year")), data = x, cluster = NAT_CL, warn = FALSE),
                error = model_failed)
  t <- tidy(m, RACE)
  if (!is.null(t)) t[, `:=`(window = w, outcome = lbl, mean_days = mean(x[[OUT[[lbl]]]], na.rm = TRUE))]
  t
}))))
rc[, q_bh := p.adjust(p, "BH"), by = window]
rc[, `:=`(estimate_per10 = estimate / 10, se_per10 = se / 10)]
rc[, `:=`(rel_per10 = estimate_per10 / mean_days, rel_se_per10 = se_per10 / mean_days,
          lo_per10 = estimate_per10 - ci_mult(estimate, se, p) * se_per10, hi_per10 = estimate_per10 + ci_mult(estimate, se, p) * se_per10)]
rc <- merge(rc, means[, .(window, days_in_window)], by = "window")
rc[, rate_per10 := 100 * estimate_per10 / days_in_window]
cal <- rc[window == "calendar", .(term, outcome, cal_per10 = estimate_per10, cal_rel = rel_per10)]
rc <- merge(rc, cal, by = c("term", "outcome"))
rc[, `:=`(share_of_calendar = estimate_per10 / cal_per10, rel_share_of_calendar = rel_per10 / cal_rel)]
fwrite(rc[order(outcome, term, match(window, WINDOWS))], file.path(out_dir, "cw_race.csv"))

# Poisson pseudo-maximum likelihood, relative disparity per 10 points
PP <- c("Heat", "Smoke >0 ug/m3", "At least 2 hazards", "Ozone >=70 ppb")
pp <- rbindlist(lapply(WINDOWS, function(w) rbindlist(lapply(PP, function(lbl) {
  m <- tryCatch(fepois(as.formula(paste(OUT[[lbl]], "~", rhs, "| state_year")), data = d[window == w], cluster = NAT_CL),
                error = model_failed)
  t <- tidy(m, RACE)
  if (!is.null(t)) t[, `:=`(window = w, outcome = lbl)]
  t
}))))
pp[, q_bh := p.adjust(p, "BH"), by = window]
# district-years dropped because the outcome is zero in every district of a state-year
pp <- merge(pp, d[, .(n_window = sum(!is.na(days_heat))), by = window], by = "window")
pp[, n_dropped := n_window - n_obs]
pp[, `:=`(pct_per10 = 100 * (exp(estimate / 10) - 1),
          pct_lo = 100 * (exp((estimate - ci_mult(estimate, se, p) * se) / 10) - 1), pct_hi = 100 * (exp((estimate + ci_mult(estimate, se, p) * se) / 10) - 1))]
fwrite(pp[order(outcome, term, match(window, WINDOWS))], file.path(out_dir, "cw_race_ppml.csv"))

# Trends
tr <- rbindlist(lapply(WINDOWS, function(w) rbindlist(lapply(c("Smoke >0 ug/m3", "Heat", "At least 2 hazards"), function(lbl) {
  m <- tryCatch(feols(as.formula(paste(OUT[[lbl]], "~ year | join_id")), data = d[window == w], cluster = NAT_CL, warn = FALSE),
                error = model_failed)
  t <- tidy(m, "year")
  if (!is.null(t)) t[, `:=`(window = w, outcome = lbl)]
  t
}))))
fwrite(tr, file.path(out_dir, "cw_trends.csv"))

ratio <- d[!is.na(days_2plus), .(obs_2plus = mean(days_2plus), exp_2plus_month = mean(exp_2plus_month)), by = window]
ratio[, ratio_2plus_month := obs_2plus / exp_2plus_month]
fwrite(ratio, file.path(out_dir, "cw_ratio.csv"))

# County adjustment and the within-between county split, by window. The county comes from the
# district's most recent CCD directory record.
cty <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
                              columns = c("join_id", "year", "ccd_dir_county_code")))
cty[, join_id := std_join_id(join_id)]
cty <- cty[!is.na(ccd_dir_county_code) & !ccd_dir_county_code %in% c("", "NA")][order(-year)][, .(county = as.character(ccd_dir_county_code[1])), by = join_id]
d <- merge(d, cty, by = "join_id", all.x = TRUE)
for (r in RACE) d[, (paste0(r, "_cm")) := mean(get(r), na.rm = TRUE), by = .(window, county, year)]
for (r in RACE) d[, (paste0(r, "_cd")) := get(r) - get(paste0(r, "_cm"))]
CO <- c("Heat", "Smoke >0 ug/m3", "At least 2 hazards", "Ozone >=70 ppb")
cm <- rbindlist(lapply(WINDOWS, function(w) rbindlist(lapply(CO, function(lbl) {
  x <- d[window == w & !is.na(county)]
  y <- OUT[[lbl]]
  m1 <- feols(as.formula(paste(y, "~", rhs, "| state_year")), x, cluster = NAT_CL, warn = FALSE)
  m2 <- feols(as.formula(paste(y, "~", rhs, "| state_year + county")), x, cluster = NAT_CL, warn = FALSE)
  m3 <- feols(as.formula(paste(y, "~", paste(c(paste0(RACE, "_cm"), paste0(RACE, "_cd"), "log_pop_density_plus1"), collapse = " + "),
                               "| state_year")), x, cluster = NAT_CL, warn = FALSE)
  rbind(tidy(m1, RACE)[, model := "state-by-year FE"], tidy(m2, RACE)[, model := "plus county FE"],
        tidy(m3, paste0(RACE, "_cm"))[, `:=`(model = "between counties", term = sub("_cm$", "", term))],
        tidy(m3, paste0(RACE, "_cd"))[, `:=`(model = "within counties", term = sub("_cd$", "", term))])[, `:=`(window = w, outcome = lbl)]
}))))
cm[, q_bh := p.adjust(p, "BH"), by = .(window, model)]
cm[, `:=`(estimate_per10 = estimate / 10, se_per10 = se / 10)]
fwrite(cm[order(outcome, term, match(window, WINDOWS), model)], file.path(out_dir, "cw_county.csv"))

# State cluster bootstrap with paired draws. The same resampled states are used for every window, so
# the difference between a window and the calendar year is computed within each draw. Drawing states
# with replacement is equivalent to weighting each state by the number of times it is drawn, because
# every state-by-year fixed-effect group lies within one state.
KEY <- list(c("Heat", "race_hispanic"), c("At least 2 hazards", "race_hispanic"), c("Smoke >0 ug/m3", "race_black"))
BW <- c("calendar", "aug_jun", "aug_may", "sep_jun", "sep_may", "aug15_jun15", "aug15_may31", "sep1_jun15", "jun", "jul", "aug")
states <- sort(unique(d$st))
set.seed(20261217)
draws <- replicate(B_REPS, table(factor(sample(states, length(states), replace = TRUE), levels = states)))
bt <- rbindlist(lapply(KEY, function(k) {
  y <- OUT[[k[1]]]
  rbindlist(lapply(BW, function(w) {
    x <- d[window == w & !is.na(get(y))]
    sidx <- match(x$st, states); f <- as.formula(paste(y, "~", rhs, "| state_year"))
    est <- t(vapply(seq_len(B_REPS), function(b) {
      wt <- as.numeric(draws[sidx, b])
      ml <- feols(f, data = x, weights = wt, vcov = "iid", warn = FALSE, notes = FALSE)
      mp <- tryCatch(fepois(f, data = x, weights = wt, vcov = "iid", notes = FALSE, warn = FALSE), error = model_failed)
      c(b = unname(coef(ml)[k[2]]), mu = weighted.mean(x[[y]], wt), len = weighted.mean(x$n_days, wt),
        bp = if (is.null(mp)) NA_real_ else unname(coef(mp)[k[2]]))
    }, numeric(4)))
    message("bootstrap ", k[1], " ", w)
    data.table(outcome = k[1], term = k[2], window = w, rep = seq_len(B_REPS), est)
  }))
}))
fwrite(bt, file.path(out_dir, "cw_boot_draws.csv"))
bt[, `:=`(abs10 = b / 10, rel10 = b / 10 / mu, rate10 = 100 * b / 10 / len, pct10 = 100 * (exp(bp / 10) - 1))]
cal_b <- bt[window == "calendar", .(outcome, term, rep, c_abs = abs10, c_rel = rel10, c_rate = rate10, c_pct = pct10, c_mu = mu)]
bt <- merge(bt, cal_b, by = c("outcome", "term", "rep"))
pq <- function(v) 2 * min(mean(v <= 0, na.rm = TRUE), mean(v >= 0, na.rm = TRUE))
lo <- function(v) quantile(v, 0.025, na.rm = TRUE); hi <- function(v) quantile(v, 0.975, na.rm = TRUE)
boot <- bt[, .(kept_lo = lo(abs10 / c_abs), kept_hi = hi(abs10 / c_abs),
               mean_kept_lo = lo(mu / c_mu), mean_kept_hi = hi(mu / c_mu),
               rel_lo = lo(rel10), rel_hi = hi(rel10),
               d_abs = NA_real_, d_abs_lo = lo(abs10 - c_abs), d_abs_hi = hi(abs10 - c_abs), d_abs_p = pq(abs10 - c_abs),
               d_rel_lo = lo(rel10 - c_rel), d_rel_hi = hi(rel10 - c_rel), d_rel_p = pq(rel10 - c_rel),
               d_rate_lo = lo(rate10 - c_rate), d_rate_hi = hi(rate10 - c_rate), d_rate_p = pq(rate10 - c_rate),
               d_pct_lo = lo(pct10 - c_pct), d_pct_hi = hi(pct10 - c_pct), d_pct_p = pq(pct10 - c_pct),
               ppml_failed = sum(is.na(bp))),
           by = .(outcome, term, window)]
boot[, d_abs := NULL]
# point estimates on each scale from the full sample
pt <- merge(rc[, .(outcome, term, window, abs10 = estimate_per10, mu = mean_days)],
            means[, .(window, len = days_in_window)], by = "window")
pt <- merge(pt, pp[, .(outcome, term, window, pct10 = pct_per10)], by = c("outcome", "term", "window"), all.x = TRUE)
pt[, `:=`(rel10 = abs10 / mu, rate10 = 100 * abs10 / len)]
pc <- pt[window == "calendar", .(outcome, term, c_abs = abs10, c_rel = rel10, c_rate = rate10, c_pct = pct10, c_mu = mu)]
pt <- merge(pt, pc, by = c("outcome", "term"))
pt[, `:=`(kept = abs10 / c_abs, mean_kept = mu / c_mu, d_abs = abs10 - c_abs, d_rel = rel10 - c_rel,
          d_rate = rate10 - c_rate, d_pct = pct10 - c_pct)]
boot <- merge(pt, boot, by = c("outcome", "term", "window"))
boot[, reps := B_REPS]
fwrite(boot[order(outcome, term, match(window, WINDOWS))], file.path(out_dir, "cw_boot.csv"))

options(width = 220)
print(means, digits = 3)
print(dcast(rc[term %in% c("race_hispanic", "race_black") & outcome %in% c("Heat", "Smoke >0 ug/m3", "At least 2 hazards")],
            outcome + term ~ window, value.var = "estimate_per10"), digits = 3)
print(dcast(pp[term %in% c("race_hispanic", "race_black")], outcome + term ~ window, value.var = "pct_per10"), digits = 3)
message("15q_calendar_window_sensitivity.R done. Outputs in ", out_dir)
