# ============================================================
# 13i_colorado_elevation_heat_trends.R
# SI check: are heat days rising faster at higher-elevation Colorado schools?
#
# Uses the campus points, PRISM daily maximum temperature and USGS elevations from
# R/13e, R/13f and R/13h, and the district heat days in the final analytic panel.
# For each window (MAIN_YEARS and SENSITIVITY_YEARS) and each outcome we fit
#   1. a linear trend that varies with elevation (km x year), with unit and year fixed effects
#   2. separate linear trends for elevation terciles, with unit fixed effects
#   3. a Poisson version of (1), which measures proportional rather than absolute growth
# Standard errors are clustered by district.
#
# Outcomes: campus heat days (paper definition at the campus point), campus days at or
# above 90 F and 95 F, and district heat days from the panel.
#
# Outputs (local only, like every campus-level result):
#   <13d hvac_systems>/campus_level/Table_SI_CO_elevation_heat_trends.csv
#   <13d hvac_systems>/campus_level/Table_SI_CO_elevation_heat_by_period.csv
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
})
source(here::here("R", "00_config.R"))

hv_dir <- file.path(RESULTS_FINAL_DIR, "colorado_infrastructure_case_study_FINAL", "hvac_systems")
out_dir <- file.path(hv_dir, "campus_level")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

elev_cache <- file.path(DERIVED_DIR, "co_campus_elevation_usgs.csv")
if (!file.exists(elev_cache)) stop("Campus elevations are missing. Run R/13h first.")

loc  <- fread(file.path(hv_dir, "campus_locations.csv"), colClasses = list(character = c("ncessch", "join_id")))
elev <- fread(elev_cache, colClasses = list(character = "ncessch"))

# ---------------- Campus-year heat ----------------
tmax_files <- list.files(file.path(DERIVED_DIR, "prism_co_campus_points"), "^campus_tmax_\\d{4}-\\d{2}\\.csv$", full.names = TRUE)
tmax <- rbindlist(lapply(tmax_files, fread, colClasses = list(character = "ncessch")))
tmax[, `:=`(date = as.IDate(date), tmax_f = tmax_c * 9 / 5 + 32)]
tmax[, date := date - 1L]   # PRISM labels a day by the morning it ends (12 UTC), so the maximum labelled D is the afternoon of D - 1
p95 <- tmax[year(date) %in% 2010:2014 & month(date) %in% 5:9, .(p95 = quantile(tmax_c, 0.95, na.rm = TRUE)), by = ncessch]
tmax <- merge(tmax, p95, by = "ncessch")
cy <- tmax[, .(heat   = sum(tmax_c >= p95 & tmax_f >= 90, na.rm = TRUE),
               heat90 = sum(tmax_f >= 90, na.rm = TRUE),
               heat95 = sum(tmax_f >= 95, na.rm = TRUE)), by = .(ncessch, year = year(date))]
cy <- merge(cy, elev, by = "ncessch")
cy <- merge(cy, unique(loc[, .(ncessch, join_id)]), by = "ncessch")
cy[, elev_km := elevation_m / 1000]
ccut <- quantile(unique(cy[, .(ncessch, elevation_m)])$elevation_m, c(1 / 3, 2 / 3))
cy[, tercile := cut(elevation_m, c(-Inf, ccut, Inf), labels = c("Low", "Middle", "High"))]

# ---------------- District-year heat ----------------
pan <- as.data.table(read_fst(file.path(RESULTS_FINAL_DIR, "district_year_final_analytic_panel.fst"),
                              columns = c("join_id", "year", "state_fips", "days_heat_eh_paper")))
dy <- pan[as.integer(state_fips) == 8L, .(join_id = as.character(join_id), year, heat = days_heat_eh_paper)]
delev <- unique(cy[, .(join_id, ncessch, elev_km)])[, .(elev_km = mean(elev_km)), by = join_id]
dy <- merge(dy, delev, by = "join_id")
dcut <- quantile(delev$elev_km, c(1 / 3, 2 / 3))
dy[, tercile := cut(elev_km, c(-Inf, dcut, Inf), labels = c("Low", "Middle", "High"))]

# ---------------- Models ----------------
fit <- function(d, y, id, yrs, level) {
  d <- d[year %in% yrs][, t := year - min(yrs)]
  m_lin <- feols(as.formula(paste(y, "~ elev_km:t |", id, "+ year")), d, cluster = ~join_id)
  m_ter <- feols(as.formula(paste(y, "~ i(tercile, t) |", id)), d, cluster = ~join_id)
  m_poi <- fepois(as.formula(paste(y, "~ elev_km:t |", id, "+ year")), d, cluster = ~join_id)
  ct <- coeftable(m_ter)
  data.table(level = level, outcome = y, years = paste(range(yrs), collapse = "-"),
             units = uniqueN(d[[id]]), mean_days = mean(d[[y]]),
             elev_x_year = coef(m_lin)[[1]], elev_x_year_se = se(m_lin)[[1]], elev_x_year_p = pvalue(m_lin)[[1]],
             trend_low = ct[1, 1], trend_low_p = ct[1, 4], trend_middle = ct[2, 1], trend_middle_p = ct[2, 4],
             trend_high = ct[3, 1], trend_high_p = ct[3, 4],
             poisson_elev_x_year = coef(m_poi)[[1]], poisson_se = se(m_poi)[[1]], poisson_p = pvalue(m_poi)[[1]])
}

windows <- list(MAIN_YEARS, SENSITIVITY_YEARS)
res <- rbindlist(c(
  lapply(windows, function(w) fit(dy, "heat", "join_id", w, "District (panel heat days)")),
  unlist(lapply(c("heat", "heat90", "heat95"), function(v)
    lapply(windows, function(w) fit(cy, v, "ncessch", w, "Campus"))), recursive = FALSE)))
res[, outcome := fcase(outcome == "heat", "Heat days (paper definition)",
                       outcome == "heat90", "Days at or above 90 F",
                       outcome == "heat95", "Days at or above 95 F")]
res[, `:=`(tercile_cuts_m = fifelse(level == "Campus", paste(round(ccut), collapse = " / "), paste(round(1000 * dcut), collapse = " / ")))]
fwrite(res, file.path(out_dir, "Table_SI_CO_elevation_heat_trends.csv"))

half <- floor(median(MAIN_YEARS))
by_period <- cy[year %in% MAIN_YEARS, .(campuses = uniqueN(ncessch), heat = mean(heat), heat90 = mean(heat90), heat95 = mean(heat95)),
                by = .(tercile, period = fifelse(year <= half, paste0(min(MAIN_YEARS), "-", half), paste0(half + 1, "-", max(MAIN_YEARS))))][order(tercile, period)]
by_period <- rbind(by_period,
  cy[year %in% MAIN_YEARS & elevation_m > 2200, .(tercile = "Above 2,200 m", campuses = uniqueN(ncessch), heat = mean(heat), heat90 = mean(heat90), heat95 = mean(heat95)),
     by = .(period = fifelse(year <= half, paste0(min(MAIN_YEARS), "-", half), paste0(half + 1, "-", max(MAIN_YEARS))))], use.names = TRUE)
fwrite(by_period, file.path(out_dir, "Table_SI_CO_elevation_heat_by_period.csv"))

options(width = 200)
print(res[, .(level, outcome, years, elev_x_year = round(elev_x_year, 3), p = signif(elev_x_year_p, 2),
              low = round(trend_low, 2), high = round(trend_high, 2), poisson = round(poisson_elev_x_year, 3), poisson_p = signif(poisson_p, 2))])
print(by_period)
