# ============================================================
# 15g_school_year_windows.R
# Hazard exposure counted over the months when school is in session.
#
# The main analysis counts hazard days over the whole calendar year. This script recounts
# every hazard and the days with 2+ and 3+ hazards over four windows within each calendar
# year, so every window uses the same district-years, covariates and models:
#   calendar          all days (the main analysis)
#   aug_jun           every month except July (a long school year)
#   sep_may           January-May and September-December (a typical school year)
#   sep_may_weekdays  the same months, Monday to Friday only (no holiday calendar)
# For each window it refits the headline trend model (district fixed effects, linear year)
# and the main disparity model (race shares + log density, state-by-year fixed effects),
# and computes the co-occurrence ratios within the window's days, under annual independence
# (R/15 section D) and within-month independence (R/15f).
#
# Outputs, in output/revision/school_year_windows/:
#   window_means.csv            mean days per district-year, by window
#   window_means_by_year.csv    the same by year
#   window_trends.csv           trend models
#   window_race.csv             disparity models (estimates per 1.0 share and per 10 points)
#   window_coexposure_ratio.csv observed and expected 2+ and 3+ days under independence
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
out_dir <- file.path(OUTPUT_DIR, "revision", "school_year_windows")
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
WINDOWS <- c(calendar = "Calendar year (main)", aug_jun = "August-June", sep_may = "September-May",
             sep_may_weekdays = "September-May weekdays")

# ---------------- Panel covariates ----------------
pan <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
  columns = c("join_id", "year", "days_heat_eh_paper", "primary_days_atleast_2_hazards", "primary_days_atleast_3_hazards",
              "days_smoke_gt0", "log_pop_density", paste0("pct_", c("hispanic", "black", "asian", "aian")))))
pan[, join_id := std_join_id(join_id)]
pan <- pan[year %in% ANALYSIS_YEARS & substr(join_id, 1, 2) %in% CONUS_FIPS]
pan[, `:=`(st = substr(join_id, 1, 2), log_pop_density_plus1 = as.numeric(log_pop_density))]
pan[, state_year := paste0(st, "_", year)]
for (r in c("hispanic", "black", "asian", "aian")) {
  v <- as.numeric(pan[[paste0("pct_", r)]]); if (max(v, na.rm = TRUE) > 1.5) v <- v / 100
  pan[, (paste0("race_", r)) := v]
}
heat_ok <- pan[!is.na(days_heat_eh_paper), paste(join_id, year)]

# ---------------- Daily counts by window ----------------
dd <- as.data.table(read_fst(file.path(COEXP_DIR, "district_day_2010_2023_hazards_coexposures.fst"),
                             columns = c("join_id", "date", "year", unname(day_cols))))
dd[, join_id := std_join_id(join_id)]
dd <- dd[year %in% ANALYSIS_YEARS & paste(join_id, year) %in% pan[, paste(join_id, year)]]
fill_flags_checked(dd, unname(day_cols), heat_known = heat_ok)  # stops if a missing value would be counted as no hazard
dd[, date := as.IDate(date)]
dd[, `:=`(m = month(date), wd = wday(date))]
dd[, n_haz := Reduce(`+`, .SD), .SDcols = unname(day_cols)]
gc()

in_window <- function(w) switch(w,
  calendar = rep(TRUE, nrow(dd)),
  aug_jun = dd$m != 7L,
  sep_may = !dd$m %in% 6:8,
  sep_may_weekdays = !dd$m %in% 6:8 & dd$wd %in% 2:6)

pb_expect <- function(g) {
  pm <- lapply(day_cols, function(cc) g[[cc]] / g$n_days)
  q <- lapply(pm, function(p) 1 - p)
  prodq <- function(skip = integer()) Reduce(`*`, q[setdiff(seq_len(H), skip)])
  p0 <- prodq(); p1 <- Reduce(`+`, lapply(seq_len(H), function(k) pm[[k]] * prodq(k)))
  p2 <- Reduce(`+`, lapply(combn(H, 2, simplify = FALSE), function(i) pm[[i[1]]] * pm[[i[2]]] * prodq(i)))
  list(exp_2plus = g$n_days * (1 - p0 - p1), exp_3plus = g$n_days * (1 - p0 - p1 - p2))
}

counts <- rbindlist(lapply(names(WINDOWS), function(w) {
  x <- dd[in_window(w), c(list(n_days = .N, days_2plus = sum(n_haz >= 2L), days_3plus = sum(n_haz >= 3L)), lapply(.SD, sum)),
          by = .(join_id, year), .SDcols = unname(day_cols)]
  e <- pb_expect(x)
  x[, `:=`(exp_2plus = e$exp_2plus, exp_3plus = e$exp_3plus, window = w)]
  # within-month independence (as in R/15f), summed over the window's months
  xm <- dd[in_window(w), c(list(n_days = .N), lapply(.SD, sum)), by = .(join_id, year, m), .SDcols = unname(day_cols)]
  em <- pb_expect(xm)
  xm <- xm[, .(join_id, year, e2 = em$exp_2plus, e3 = em$exp_3plus)][, .(exp_2plus_month = sum(e2), exp_3plus_month = sum(e3)), by = .(join_id, year)]
  merge(x, xm, by = c("join_id", "year"))
}))
rm(dd); gc()
setnames(counts, unname(day_cols), paste0("days_", names(day_cols)))
# District-years without a heat baseline have unknown heat days, as in the main panel.
hz_cols <- c("days_heat", "days_2plus", "days_3plus", "exp_2plus", "exp_3plus", "exp_2plus_month", "exp_3plus_month")
counts[!paste(join_id, year) %in% heat_ok, (hz_cols) := NA_real_]
d <- merge(counts, pan[, c("join_id", "year", "st", "state_year", "log_pop_density_plus1", RACE,
                           "days_heat_eh_paper", "primary_days_atleast_2_hazards", "primary_days_atleast_3_hazards", "days_smoke_gt0"), with = FALSE],
           by = c("join_id", "year"))
# The calendar window must reproduce the main panel
chk <- d[window == "calendar", .(heat = max(abs(days_heat - days_heat_eh_paper), na.rm = TRUE),
                                 two = max(abs(days_2plus - primary_days_atleast_2_hazards), na.rm = TRUE),
                                 three = max(abs(days_3plus - primary_days_atleast_3_hazards), na.rm = TRUE),
                                 smoke = max(abs(days_smoke - days_smoke_gt0), na.rm = TRUE))]
print(chk)
if (any(unlist(chk) > 0)) warning("Calendar-window counts differ from the main panel")

OUT <- c("Heat" = "days_heat", "Ozone >=70 ppb" = "days_ozone", "Smoke >0 ug/m3" = "days_smoke",
         "Tropical storm" = "days_tc", "Wildfire burn" = "days_burn",
         "At least 2 hazards" = "days_2plus", "At least 3 hazards" = "days_3plus")

means <- d[, c(list(district_years = .N, days_in_window = mean(n_days)), lapply(.SD, mean, na.rm = TRUE)), by = window, .SDcols = unname(OUT)]
fwrite(means, file.path(out_dir, "window_means.csv"))
fwrite(d[, lapply(.SD, mean, na.rm = TRUE), by = .(window, year), .SDcols = unname(OUT)][order(window, year)],
       file.path(out_dir, "window_means_by_year.csv"))

tidy <- function(m, keep) {
  if (is.null(m)) return(NULL)
  ct <- as.data.table(coeftable(m), keep.rownames = "term"); setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct[term %in% keep][, n_obs := nobs(m)][]
}
fit <- function(f, x) tryCatch(feols(f, data = x, cluster = NAT_CL, warn = FALSE), error = model_failed)
tr <- rbindlist(lapply(names(WINDOWS), function(w) rbindlist(lapply(names(OUT), function(lbl) {
  t <- tidy(fit(as.formula(paste(OUT[[lbl]], "~ year | join_id")), d[window == w]), "year")
  if (!is.null(t)) t[, `:=`(window = w, outcome = lbl)]
  t
}))))
fwrite(tr, file.path(out_dir, "window_trends.csv"))

rc <- rbindlist(lapply(names(WINDOWS), function(w) rbindlist(lapply(names(OUT), function(lbl) {
  t <- tidy(fit(as.formula(paste(OUT[[lbl]], "~", paste(c(RACE, "log_pop_density_plus1"), collapse = " + "), "| state_year")),
                d[window == w]), RACE)
  if (!is.null(t)) t[, `:=`(window = w, outcome = lbl)]
  t
}))))
rc[, q_bh := p.adjust(p, "BH"), by = window]
rc[, `:=`(estimate_per10 = estimate / 10, se_per10 = se / 10)]
fwrite(rc, file.path(out_dir, "window_race.csv"))

ratio <- d[!is.na(days_2plus), .(district_years = .N, obs_2plus = mean(days_2plus), exp_2plus = mean(exp_2plus),
                                 obs_3plus = mean(days_3plus), exp_3plus = mean(exp_3plus),
                                 exp_2plus_month = mean(exp_2plus_month), exp_3plus_month = mean(exp_3plus_month)), by = window]
ratio[, `:=`(ratio_2plus = obs_2plus / exp_2plus, ratio_3plus = obs_3plus / exp_3plus,
             ratio_2plus_month = obs_2plus / exp_2plus_month, ratio_3plus_month = obs_3plus / exp_3plus_month)]
fwrite(ratio, file.path(out_dir, "window_coexposure_ratio.csv"))

options(width = 200)
print(means, digits = 3)
print(dcast(tr, outcome ~ window, value.var = "estimate"), digits = 3)
print(dcast(rc[term %in% c("race_hispanic", "race_black")], outcome + term ~ window, value.var = "estimate_per10"), digits = 3)
print(ratio, digits = 3)
message("15g_school_year_windows.R done. Outputs in ", out_dir)
