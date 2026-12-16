# ============================================================
# 15i_smoke_vs_pm25.R
# Smoke days and total PM2.5 days over the same years and district-years.
#
# Total PM2.5 from USHighPM2.5 covers 2010-2020, while the smoke results in the paper cover
# 2010-2023. To compare like with like, this script fits the headline trend model (district
# fixed effects, linear year) and the main disparity model (race shares + log density,
# state-by-year fixed effects) to four outcomes on the same 2010-2020 district-years:
# smoke days above 0 and above 5 ug/m3 (Childs et al.), and USHighPM2.5 days above
# 15 ug/m3 (WHO 24-hour guideline) and above 35 ug/m3 (EPA 24-hour standard).
#
# Output: output/revision/smoke_vs_pm25/smoke_vs_pm25_2010_2020.csv (and _means.csv)
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
})
setFixest_notes(FALSE)
out_dir <- file.path(OUTPUT_DIR, "revision", "smoke_vs_pm25")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  ifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x)
}
CONUS_FIPS <- c("01","04","05","06","08","09","10","11","12","13","16","17","18","19","20","21","22","23","24","25",
                "26","27","28","29","30","31","32","33","34","35","36","37","38","39","40","41","42","44","45","46",
                "47","48","49","50","51","53","54","55","56")
RACE <- c("race_hispanic", "race_black", "race_asian", "race_aian")
YEARS <- 2010:2020

d <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
  columns = c("join_id", "year", "days_smoke_gt0", "days_smoke_gt5", "log_pop_density", paste0("pct_", c("hispanic", "black", "asian", "aian")))))
d[, join_id := std_join_id(join_id)]
d <- d[year %in% YEARS & substr(join_id, 1, 2) %in% CONUS_FIPS]
d[, `:=`(st = substr(join_id, 1, 2), log_pop_density_plus1 = as.numeric(log_pop_density))]
d[, state_year := paste0(st, "_", year)]
for (r in c("hispanic", "black", "asian", "aian")) {
  v <- as.numeric(d[[paste0("pct_", r)]]); if (max(v, na.rm = TRUE) > 1.5) v <- v / 100
  d[, (paste0("race_", r)) := v]
}
pm <- read_fst(file.path(DERIVED_DIR, "pm25", "ushighpm25", "district_year.fst"), as.data.table = TRUE)
pm <- pm[, .(join_id = std_join_id(join_id), year, n_days_obs, days_pm25_gt15, days_pm25_gt35)]
pm <- pm[n_days_obs >= 300]          # as in R/15e
d <- merge(d, pm, by = c("join_id", "year"))
message("Common district-years 2010-2020: ", nrow(d))

OUT <- c("Smoke days, smoke PM2.5 >0" = "days_smoke_gt0", "Smoke days, smoke PM2.5 >5" = "days_smoke_gt5",
         "Total PM2.5 >15 (USHighPM2.5)" = "days_pm25_gt15", "Total PM2.5 >35 (USHighPM2.5)" = "days_pm25_gt35")
tidy <- function(m, keep) {
  ct <- as.data.table(coeftable(m), keep.rownames = "term"); setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct[term %in% keep][, n_obs := nobs(m)][]
}
res <- rbindlist(lapply(names(OUT), function(lbl) {
  y <- OUT[[lbl]]
  t1 <- tidy(feols(as.formula(paste(y, "~ year | join_id")), d, cluster = ~join_id), "year")[, model := "Trend (district FE)"]
  t2 <- tidy(feols(as.formula(paste(y, "~", paste(c(RACE, "log_pop_density_plus1"), collapse = " + "), "| state_year")), d, cluster = ~join_id),
             RACE)[, model := "Disparity (state-by-year FE + log density)"]
  rbind(t1, t2)[, `:=`(outcome = lbl, mean_days = mean(d[[y]]))]
}))
res[model != "Trend (district FE)", q_bh := p.adjust(p, "BH")]
res[, `:=`(estimate_per10 = fifelse(term == "year", NA_real_, estimate / 10), se_per10 = fifelse(term == "year", NA_real_, se / 10))]
fwrite(res, file.path(out_dir, "smoke_vs_pm25_2010_2020.csv"))
fwrite(d[, lapply(.SD, mean), by = year, .SDcols = unname(OUT)][order(year)], file.path(out_dir, "smoke_vs_pm25_means_by_year.csv"))
options(width = 200)
print(res[, .(outcome, model, term, estimate = round(estimate, 3), se = round(se, 3), p = signif(p, 2), per10 = round(estimate_per10, 3), mean_days = round(mean_days, 2))])
message("15i_smoke_vs_pm25.R done. Outputs in ", out_dir)
