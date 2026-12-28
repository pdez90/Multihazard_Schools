# ============================================================
# 13j_colorado_cooling_heat_trends.R
# Are Colorado campuses without central cooling seeing the fastest rise in hot days?
#
# Uses the campus heat series of R/13i (PRISM daily maximum temperature at each located
# campus, 2010-2023) and the campus cooling tiers of R/13d. For days at or above 90 F, and
# for campus heat days, it fits
#   1. a linear trend for each cooling tier, with campus fixed effects (absolute change),
#   2. a Poisson version (proportional change),
#   3. both again with an elevation-by-year term, so tiers are compared at the same elevation,
# and tests whether the trend in campuses without central cooling differs from the trend in
# campuses with it. Standard errors are clustered by district.
#
# It also shows how the share of campuses without central cooling (17.5%) depends on the 24
# campuses whose only cooling-related records are generic "heating and or cooling" units.
# The main measure counts them as lacking central cooling.
#
# Outputs (local only, like every campus-level result), in <13d hvac_systems>/campus_level/:
#   Table_SI_CO_cooling_tier_heat_trends.csv
#   Table_SI_CO_cooling_tier_heat_by_period.csv
#   Table_SI_CO_no_central_share_generic_sensitivity.csv   (aggregate counts only)
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})
source(here::here("R", "00_config.R"))
setFixest_notes(FALSE)

hv_dir <- file.path(RESULTS_FINAL_DIR, "colorado_infrastructure_case_study_FINAL", "hvac_systems")
out_dir <- file.path(hv_dir, "campus_level")
elev <- fread(file.path(DERIVED_DIR, "co_campus_elevation_usgs.csv"), colClasses = list(character = "ncessch"))
loc  <- fread(file.path(hv_dir, "campus_locations.csv"), colClasses = list(character = c("ncessch", "join_id")))
hv   <- fread(file.path(hv_dir, "campus_hvac_indicators.csv"), colClasses = list(character = "join_id"))

# ---------------- 1. Sensitivity of the share to the generic-record campuses ----------------
tiers <- hv[, .N, by = cooling_tier][order(-N)]
n_all <- nrow(hv)
gen <- hv[cooling_tier == "Generic heating-or-cooling records only", .N]
share_tab <- data.table(
  classification = c("Main: generic-record campuses counted as lacking central cooling",
                     "Generic-record campuses counted as having central cooling",
                     "Generic-record campuses left out"),
  campuses = c(n_all, n_all, n_all - gen),
  without_central = c(sum(hv$no_central_cooling == 100), sum(hv$no_central_cooling == 100) - gen, sum(hv$no_central_cooling == 100) - gen))
share_tab[, pct_without_central := 100 * without_central / campuses]
share_tab[, generic_record_campuses := gen]
fwrite(share_tab, file.path(out_dir, "Table_SI_CO_no_central_share_generic_sensitivity.csv"))
print(tiers); print(share_tab, digits = 4)

# ---------------- 2. Campus heat series (as in R/13i) ----------------
tmax_files <- list.files(file.path(DERIVED_DIR, "prism_co_campus_points"), "^campus_tmax_\\d{4}-\\d{2}\\.csv$", full.names = TRUE)
tmax <- rbindlist(lapply(tmax_files, fread, colClasses = list(character = "ncessch")))
tmax[, `:=`(date = as.IDate(date), tmax_f = tmax_c * 9 / 5 + 32)]
tmax[, date := date - 1L]   # PRISM labels a day by the morning it ends (12 UTC), so the maximum labelled D is the afternoon of D - 1
p95 <- tmax[year(date) %in% 2010:2014 & month(date) %in% 5:9, .(p95 = quantile(tmax_c, 0.95, na.rm = TRUE)), by = ncessch]
tmax <- merge(tmax, p95, by = "ncessch")
cy <- tmax[, .(heat = sum(tmax_c >= p95 & tmax_f >= 90, na.rm = TRUE), heat90 = sum(tmax_f >= 90, na.rm = TRUE)),
           by = .(ncessch, year = year(date))]
rm(tmax); gc()
cy <- merge(cy, elev, by = "ncessch")
# A campus point can serve more than one inventory campus. Use the point once, with its
# campuses' cooling: it lacks central cooling only if every campus at it does.
lk <- merge(unique(loc[, .(ncessch, join_id, district_name, campus_name)]),
            hv[, .(district_name, campus_name, no_central_cooling, cooling_tier)], by = c("district_name", "campus_name"))
pt <- lk[, .(join_id = join_id[1], no_central = all(no_central_cooling == 100),
             tier = fifelse(any(cooling_tier == "Central cooling"), "Central cooling",
                    fifelse(any(cooling_tier == "Spot cooling only"), "Spot cooling only",
                    fifelse(any(cooling_tier == "Generic heating-or-cooling records only"), "Generic records only", "No refrigerated cooling")))),
         by = ncessch]
cy <- merge(cy, pt, by = "ncessch")
cy <- cy[year %in% MAIN_YEARS]
cy[, `:=`(t = year - min(MAIN_YEARS), elev_km = elevation_m / 1000,
          group = factor(fifelse(no_central, "Without central cooling", "With central cooling"),
                         levels = c("With central cooling", "Without central cooling")))]
message("Campus points: ", uniqueN(cy$ncessch), " (", cy[, uniqueN(ncessch[no_central == TRUE])], " without central cooling)")

fit_one <- function(y, with_elev, family) {
  rhs <- paste0("i(group, t)", if (with_elev) " + elev_km:t" else "")
  f <- as.formula(paste(y, "~", rhs, "| ncessch"))
  m <- if (family == "linear") feols(f, cy, cluster = ~join_id) else fepois(f, cy, cluster = ~join_id)
  # difference between groups: same model with a common trend plus the without-cooling interaction
  rhs2 <- paste0("t + t:I(group == 'Without central cooling')", if (with_elev) " + elev_km:t" else "")
  f2 <- as.formula(paste(y, "~", rhs2, "| ncessch"))
  m2 <- if (family == "linear") feols(f2, cy, cluster = ~join_id) else fepois(f2, cy, cluster = ~join_id)
  ct <- coeftable(m); ct2 <- coeftable(m2)
  k <- grep("Without", rownames(ct2))
  data.table(outcome = y, model = family, elevation_x_year = with_elev,
             trend_with = ct[1, 1], trend_with_se = ct[1, 2], trend_without = ct[2, 1], trend_without_se = ct[2, 2],
             difference = ct2[k, 1], difference_se = ct2[k, 2], difference_p = ct2[k, 4],
             campuses = uniqueN(cy$ncessch), campus_years = nobs(m))
}
res <- rbindlist(lapply(c("heat90", "heat"), function(y) rbindlist(lapply(c(FALSE, TRUE), function(e)
  rbindlist(lapply(c("linear", "poisson"), function(fm) fit_one(y, e, fm)))))))
res[, outcome := fifelse(outcome == "heat90", "Days at or above 90 F", "Heat days (paper definition)")]
fwrite(res, file.path(out_dir, "Table_SI_CO_cooling_tier_heat_trends.csv"))

half <- floor(median(MAIN_YEARS))
per <- cy[, .(campuses = uniqueN(ncessch), median_elevation_m = median(elevation_m), heat90 = mean(heat90), heat = mean(heat)),
          by = .(group, period = fifelse(year <= half, paste0(min(MAIN_YEARS), "-", half), paste0(half + 1, "-", max(MAIN_YEARS))))][order(group, period)]
per[, pct_change_heat90 := 100 * (heat90 / shift(heat90) - 1), by = group]
fwrite(per, file.path(out_dir, "Table_SI_CO_cooling_tier_heat_by_period.csv"))
options(width = 200)
print(res, digits = 3); print(per, digits = 3)
message("13j_colorado_cooling_heat_trends.R done. Outputs in ", out_dir)
