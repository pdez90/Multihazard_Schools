# ============================================================
# 03b_smoke_metrics.R
# Five long-term wildfire smoke PM2.5 metrics per district-year, 2010-2023, following
# Casey et al. (2024), PNAS 121(8), e2306729121, doi:10.1073/pnas.2306729121:
#   1. weeks_smoke_gt5       weeks whose mean daily smoke PM2.5 is above 5 ug/m3
#   2. days_smoke_gt0        days with smoke PM2.5 above 0 (the main smoke measure)
#   3. peak_week_smoke_mean  mean daily smoke PM2.5 in the year's highest week
#   4. n_smoke_waves         runs of 2 or more consecutive days above 15 ug/m3
#   5. mean_smoke_pm         mean daily smoke PM2.5 over the year
# plus days_smoke_gt5 and smoke_wave_days (days inside a smoke wave), which the
# multi-hazard sensitivity analyses use.
#
# Smoke values come from R/03 (Childs et al. 2022 daily 10 km smoke PM2.5). Each district
# takes the value of the 10 km grid cell that contains its centroid, the same assignment
# as the main smoke measure, and missing predictions count as 0 (no smoke).
#
# Weeks. Casey et al. do not say how they split the year into weeks, so we use ISO 8601
# weeks (Monday to Sunday). Each ISO week belongs to the ISO year that holds its Thursday,
# so every week has 7 days and ISO years 2010-2023 run from 4 January 2010 to 31 December
# 2023. The weekly metrics (1 and 3) use ISO years. The daily and annual metrics (2, 4, 5)
# use calendar years. A smoke wave that crosses 31 December counts in each year it touches
# only if it has at least 2 days in that year.
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
})

# Helpers, copied from step 11
std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.0+$", "", x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

in_rdata <- file.path(DERIVED_DIR, "district_smoke_daily.RData")
out_fst  <- file.path(DERIVED_DIR, "district_year_smoke_metrics_casey2024.fst")
out_csv  <- file.path(DERIVED_DIR, "district_year_smoke_metrics_casey2024.csv")
require_input(in_rdata, "Run R/03_smoke.R first.")

e <- new.env()
load(in_rdata, envir = e)
s <- as.data.table(e$district_smoke_daily)
rm(e); gc()
s <- s[, .(join_id = std_join_id(join_id), date = as.Date(date), pm = as.numeric(smokePM_pred))]
s[is.na(pm), pm := 0]
s <- unique(s, by = c("join_id", "date"))
s <- s[date >= as.Date("2010-01-01") & date <= as.Date("2023-12-31")]
setorder(s, join_id, date)
s[, year := as.integer(format(date, "%Y"))]

# Smoke waves within each calendar year
s[, gt15 := pm > 15]
s[, run_id := cumsum(is.na(shift(join_id)) | join_id != shift(join_id) | year != shift(year) |
                       date != shift(date) + 1L | gt15 != shift(gt15))]
s[, run_len := .N, by = run_id]
s[, wave_day := gt15 & run_len >= 2L]
s[, wave_start := wave_day & (is.na(shift(run_id)) | run_id != shift(run_id))]

annual <- s[, .(
  days_smoke_gt0 = sum(pm > 0),
  days_smoke_gt5 = sum(pm > 5),
  n_smoke_waves = sum(wave_start),
  smoke_wave_days = sum(wave_day),
  mean_smoke_pm = mean(pm),
  n_days = .N
), by = .(join_id, year)]

# ISO weeks
s[, iso_year := as.integer(format(date, "%G"))]
s[, iso_week := as.integer(format(date, "%V"))]
wk <- s[iso_year %in% 2010:2023, .(week_mean = mean(pm), n = .N), by = .(join_id, iso_year, iso_week)]
# A district that enters or leaves the boundary panel in a given year can have a partial ISO
# week at that edge. Only complete 7-day weeks count.
cat("ISO weeks with fewer than 7 days, dropped:", wk[n < 7L, .N], "of", nrow(wk), "\n")
wk <- wk[n == 7L]
weekly <- wk[, .(weeks_smoke_gt5 = sum(week_mean > 5), peak_week_smoke_mean = max(week_mean), n_weeks = .N),
             by = .(join_id, year = iso_year)]

out <- merge(annual, weekly, by = c("join_id", "year"), all = TRUE)
setcolorder(out, c("join_id", "year", "weeks_smoke_gt5", "days_smoke_gt0", "peak_week_smoke_mean",
                   "n_smoke_waves", "mean_smoke_pm", "days_smoke_gt5", "smoke_wave_days"))
write_fst(out, out_fst)
fwrite(out, out_csv)
cat("District-years:", nrow(out), "\n")
print(out[, lapply(.SD, mean, na.rm = TRUE), by = year, .SDcols = c("weeks_smoke_gt5", "days_smoke_gt0",
          "peak_week_smoke_mean", "n_smoke_waves", "mean_smoke_pm")][order(year)])
