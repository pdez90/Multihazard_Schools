# ============================================================
# 18_trend_windows.R
#
# Checks whether the choice of years drives the hazard trends in Table S4.
# 2012 was an unusually hot, smoky, high-ozone year and 2013 was a low one, so
# starting the window in 2013 could make the rise look larger. This script refits
# the Table S4 model (district fixed effects, linear year term, standard errors
# clustered by state) over several windows and puts the slopes side by side.
#
# Windows:
#   2010-2023  every year in the panel, the main window since the revision
#   2013-2022  a shorter comparison window
#   2014-2022  the manuscript window without its low first year
#   2010-2022  every year before 2023, which was itself an extreme smoke year
#   2011-2022 and 2012-2022  start years that fall inside the 2011-2012 heat peak
#
# Output: output/revision/trend_window_sensitivity.csv and _wide.csv
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
})
source(here::here("R", "00_config.R"))

out_dir <- here::here("output", "revision")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

hazards <- c(
  "Extreme heat days"            = "days_heat_eh_paper",
  "Wildfire smoke days"          = "days_smoke_gt0",
  "Ozone days (Liu, 70 ppb)"     = "days_ozone_ge140_ugm3",
  "Wildfire burn days"           = "days_wildfire_burn_any",
  "Tropical storm days"          = "days_tc_storm_or_hurricane",
  "Days with 2+ hazards"         = "primary_days_atleast_2_hazards",
  "Days with 3+ hazards"         = "primary_days_atleast_3_hazards"
)

panel_file <- file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst")
dt <- as.data.table(read_fst(panel_file, columns = c("join_id", "year", unname(hazards))))
dt[, year := as.integer(year)]
# Contiguous US only, matching the rest of the analysis
dt[, st := substr(formatC(as.integer(gsub("[^0-9]", "", as.character(join_id))), width = 7, flag = "0"), 1, 2)]
dt <- dt[!st %in% c("02", "15", "60", "66", "69", "72", "78")]

windows <- list(
  "2010-2023 (main)"          = 2010:2023,
  "2013-2022 (comparison window)" = 2013:2022,
  "2014-2022 (drop 2013)"     = 2014:2022,
  "2010-2022 (all but 2023)"  = 2010:2022,
  "2011-2022"                 = 2011:2022,
  "2012-2022"                 = 2012:2022
)

res <- rbindlist(lapply(names(windows), function(w) {
  d <- dt[year %in% windows[[w]]]
  rbindlist(lapply(names(hazards), function(h) {
    v <- hazards[[h]]
    m <- feols(as.formula(paste0(v, " ~ year | join_id")), data = d, cluster = NAT_CL,
               warn = FALSE, notes = FALSE)
    co <- coeftable(m)["year", ]
    data.table(window = w, hazard = h, variable = v,
               slope_days_per_year = co[["Estimate"]], std_error = co[["Std. Error"]],
               p_value = co[["Pr(>|t|)"]], n_obs = nobs(m),
               mean_days_in_window = mean(d[[v]], na.rm = TRUE))
  }))
}))
res[, ci_low := slope_days_per_year - ci_mult(slope_days_per_year, std_error, p_value) * std_error]
res[, ci_high := slope_days_per_year + ci_mult(slope_days_per_year, std_error, p_value) * std_error]
fwrite(res, file.path(out_dir, "trend_window_sensitivity.csv"))

fmt <- function(b, se) sprintf("%+.3f (%.3f)", b, se)
wide <- dcast(res[, .(hazard, window, cell = fmt(slope_days_per_year, std_error))],
              hazard ~ window, value.var = "cell")
setcolorder(wide, c("hazard", names(windows)))
wide <- wide[match(names(hazards), hazard)]
fwrite(wide, file.path(out_dir, "trend_window_sensitivity_wide.csv"))
print(wide)

# National means by year, to show which years sit at the window edges
yr_means <- dt[, lapply(.SD, mean, na.rm = TRUE), by = year, .SDcols = unname(hazards)][order(year)]
setnames(yr_means, unname(hazards), names(hazards))
fwrite(yr_means, file.path(out_dir, "national_mean_days_by_year.csv"))
