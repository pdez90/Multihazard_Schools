# 15l: September-May hazard counts for every district-year, for the website's school calendar map
#
# Counts each hazard and the days with 2+ and 3+ hazards over January-May and September-December
# of each calendar year, the "sep_may" window of R/15g, for the same district-years as the main
# panel. District-years without a heat baseline get missing heat, 2+ and 3+ counts, as in the
# main panel. The smoke-derived columns carry the CC BY-SA 4.0 terms of the smoke data.
#
# Output: output/revision/school_year_windows/district_year_sep_may.csv
# Run from the repository root:  Rscript R/15l_sep_may_district_file.R

source(here::here("R", "00_config.R"))
source(here::here("R", "coexposure_helpers.R"))
suppressPackageStartupMessages({ library(data.table); library(fst) })
setDTthreads(4)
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

pan <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
                              columns = c("join_id", "year", "days_heat_eh_paper")))
pan[, join_id := std_join_id(join_id)]
pan <- pan[year %in% ANALYSIS_YEARS & substr(join_id, 1, 2) %in% CONUS_FIPS]
keys <- pan[, paste(join_id, year)]
heat_ok <- pan[!is.na(days_heat_eh_paper), paste(join_id, year)]

dd <- as.data.table(read_fst(file.path(COEXP_DIR, "district_day_2010_2023_hazards_coexposures.fst"),
                             columns = c("join_id", "date", "year", unname(day_cols))))
dd[, join_id := std_join_id(join_id)]
dd <- dd[year %in% ANALYSIS_YEARS & paste(join_id, year) %in% keys]
dd <- dd[!month(as.IDate(date)) %in% 6:8]
fill_flags_checked(dd, unname(day_cols), heat_known = heat_ok)  # stops if a missing value would be counted as no hazard
dd[, n_haz := Reduce(`+`, .SD), .SDcols = unname(day_cols)]

x <- dd[, c(list(n_days = .N), lapply(.SD, sum), list(days_2plus = sum(n_haz >= 2L), days_3plus = sum(n_haz >= 3L))),
        by = .(join_id, year), .SDcols = unname(day_cols)]
rm(dd); gc()
setnames(x, unname(day_cols), paste0("days_", names(day_cols)))
x[!paste(join_id, year) %in% heat_ok, c("days_heat", "days_2plus", "days_3plus") := NA_integer_]
setorder(x, join_id, year)
fwrite(x, file.path(out_dir, "district_year_sep_may.csv"))
message(sprintf("%s district-years, %d to %d, %s districts", format(nrow(x), big.mark = ","),
                min(x$year), max(x$year), format(uniqueN(x$join_id), big.mark = ",")))
print(x[, lapply(.SD, mean, na.rm = TRUE), .SDcols = patterns("^days_")])

# Linear trends in September-May smoke and 2+ hazard days (district fixed effects, errors
# clustered by state), over the full window and over 2010-2020, the years before
# the large smoke seasons of 2021 and 2023. The smoke file is version 2.0 beta in every year.
suppressPackageStartupMessages(library(fixest))
setFixest_notes(FALSE)
tr <- rbindlist(lapply(list(`2010-2023` = ANALYSIS_YEARS, `2010-2020` = intersect(ANALYSIS_YEARS, 2010:2020)), function(yrs) {
  rbindlist(lapply(c("days_smoke", "days_2plus", "days_heat"), function(v) {
    m <- feols(as.formula(paste(v, "~ year | join_id")), data = x[year %in% yrs], cluster = NAT_CL)
    data.table(outcome = v, estimate = coef(m)[["year"]], se = se(m)[["year"]], p = pvalue(m)[["year"]], n_obs = nobs(m))
  }))
}), idcol = "period")
fwrite(tr, file.path(out_dir, "sep_may_trends_by_period.csv"))
print(tr)
