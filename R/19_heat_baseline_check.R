# ============================================================
# 19_heat_baseline_check.R
#
# Step 08 counts an extreme heat day when a district's mean daily maximum temperature
# reaches both its own 95th percentile of May-September days in 2010-2014 and 90 F.
# Now that the main analysis covers 2010-2023, that baseline sits inside the window, and
# it includes 2011 and 2012, the two hottest years in the panel. This script recounts heat
# days under other baselines so we can see how much the choice matters:
#
#   2010-2014  the baseline used in the paper
#   2010-2023  every year in the panel
#   2015-2019  a later five years that leaves out the 2011-2012 heat
#
# Our PRISM extraction starts in 2010, so a baseline from earlier decades (for example
# 1991-2020) would need PRISM daily data from before 2010, which we have not downloaded.
#
# Output in output/revision/:
#   heat_baseline_check_by_year.csv   national mean heat days per district, each baseline
#   heat_baseline_check_summary.csv   window means and district fixed-effects trends
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
})
source(here::here("R", "00_config.R"))

out_dir <- here::here("output", "revision")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

std_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  fifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x)
}

prism_files <- list.files(PRISM_OUT_DIR, pattern = "^district_prism_daily_.*\\.csv$",
                          recursive = TRUE, full.names = TRUE)
stopifnot(length(prism_files) == 168)
prism_files <- c(prism_files, PRISM_FINAL_CSV)   # holds the maximum of 31 December 2023 (R/02b_prism_final_day.R)

heat <- rbindlist(lapply(prism_files, function(f) {
  x <- fread(f, select = c("join_id", "date", "tmax_daily"))
  x[, `:=`(join_id = std_id(join_id), date = as.IDate(date), tmax_c = as.numeric(tmax_daily))]
  x[!is.na(tmax_c), .(join_id, date, tmax_c)]
}))
heat[, date := date - 1L]   # the maximum labelled D is the afternoon of D - 1
heat[, `:=`(year = year(date), month = month(date))]
heat <- heat[year %in% 2010:2023 & !substr(join_id, 1, 2) %in% c("02", "15", "60", "66", "69", "72", "78")]
heat[, tmax_f := tmax_c * 9 / 5 + 32]

baselines <- list("2010-2014 (paper)" = 2010:2014, "2010-2023" = 2010:2023, "2015-2019" = 2015:2019)

counts <- rbindlist(lapply(names(baselines), function(b) {
  p95 <- heat[year %in% baselines[[b]] & month %in% 5:9,
              .(p95 = as.numeric(quantile(tmax_c, 0.95, type = 7))), by = join_id]
  h <- merge(heat[, .(join_id, year, tmax_c, tmax_f)], p95, by = "join_id")
  h[, .(heat_days = sum(tmax_c >= p95 & tmax_f >= 90)), by = .(join_id, year)][, baseline := b]
}))

by_year <- dcast(counts[, .(mean_heat_days = mean(heat_days)), by = .(baseline, year)],
                 year ~ baseline, value.var = "mean_heat_days")
fwrite(by_year, file.path(out_dir, "heat_baseline_check_by_year.csv"))

windows <- list("2010-2023" = 2010:2023, "2013-2022" = 2013:2022)
summary_tab <- rbindlist(lapply(names(baselines), function(b) {
  rbindlist(lapply(names(windows), function(w) {
    d <- counts[baseline == b & year %in% windows[[w]]]
    m <- feols(heat_days ~ year | join_id, data = d, cluster = NAT_CL, warn = FALSE, notes = FALSE)
    data.table(baseline = b, window = w,
               mean_heat_days_per_district_year = mean(d$heat_days),
               trend_days_per_year = coef(m)[["year"]], trend_se = se(m)[["year"]])
  }))
}))
fwrite(summary_tab, file.path(out_dir, "heat_baseline_check_summary.csv"))
print(by_year[, lapply(.SD, round, 2)])
print(summary_tab[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 3) else x)])
