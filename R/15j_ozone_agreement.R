# ============================================================
# 15j_ozone_agreement.R
# How closely do the two ozone products agree across districts, and do they agree on trends?
#
# Compares Liu et al. (district mean, >= 70 ppb, the main measure) with Wang et al.
# (district mean, >= 137.2 ug/m3) over 2013-2022, the years both cover:
#   - correlation of district averages of daily MDA8 ozone (annual mean of the district series)
#   - correlation of district averages of ozone days
#   - correlation of district-year ozone days
#   - the trend in ozone days under each product (district fixed effects, linear year)
#
# Output: output/revision/ozone_agreement/ozone_product_agreement.csv
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
})
setFixest_notes(FALSE)
out_dir <- file.path(OUTPUT_DIR, "revision", "ozone_agreement")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  ifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x)
}
CONUS_FIPS <- c("01","04","05","06","08","09","10","11","12","13","16","17","18","19","20","21","22","23","24","25",
                "26","27","28","29","30","31","32","33","34","35","36","37","38","39","40","41","42","44","45","46",
                "47","48","49","50","51","53","54","55","56")
YRS <- OZONE_YEARS

daily_mean <- function(dir) {
  f <- file.path(DERIVED_DIR, dir, "district_day_2010_2023_hazards_coexposures.fst")
  x <- read_fst(f, columns = c("join_id", "year", "mean_ozone_ugm3", "ozone_ge140_ugm3"), as.data.table = TRUE)
  x[, join_id := std_join_id(join_id)]
  x <- x[year %in% YRS & substr(join_id, 1, 2) %in% CONUS_FIPS]
  x[, .(mda8_mean = mean(mean_ozone_ugm3, na.rm = TRUE), ozone_days = sum(ozone_ge140_ugm3 == 1L, na.rm = TRUE)), by = .(join_id, year)]
}
liu <- daily_mean("coexposure_outputs_liu"); gc()
wang <- daily_mean("coexposure_outputs_wang137"); gc()
x <- merge(liu, wang, by = c("join_id", "year"), suffixes = c("_liu", "_wang"))
avg <- x[, lapply(.SD, mean), by = join_id, .SDcols = c("mda8_mean_liu", "mda8_mean_wang", "ozone_days_liu", "ozone_days_wang")]
tr <- function(y) { m <- feols(as.formula(paste(y, "~ year | join_id")), x, cluster = ~join_id); c(coef(m)[["year"]], se(m)[["year"]], pvalue(m)[["year"]]) }
tl <- tr("ozone_days_liu"); tw <- tr("ozone_days_wang")
res <- data.table(
  years = paste(range(YRS), collapse = "-"), districts = nrow(avg), district_years = nrow(x),
  pearson_district_avg_mda8 = cor(avg$mda8_mean_liu, avg$mda8_mean_wang, use = "complete.obs"),
  spearman_district_avg_mda8 = cor(avg$mda8_mean_liu, avg$mda8_mean_wang, method = "spearman", use = "complete.obs"),
  pearson_district_avg_ozone_days = cor(avg$ozone_days_liu, avg$ozone_days_wang),
  spearman_district_avg_ozone_days = cor(avg$ozone_days_liu, avg$ozone_days_wang, method = "spearman"),
  pearson_district_year_ozone_days = cor(x$ozone_days_liu, x$ozone_days_wang),
  mean_days_liu = mean(x$ozone_days_liu), mean_days_wang = mean(x$ozone_days_wang),
  trend_liu = tl[1], trend_liu_se = tl[2], trend_liu_p = tl[3], trend_wang = tw[1], trend_wang_se = tw[2], trend_wang_p = tw[3])
fwrite(res, file.path(out_dir, "ozone_product_agreement.csv"))
print(t(res))
message("15j_ozone_agreement.R done. Outputs in ", out_dir)
