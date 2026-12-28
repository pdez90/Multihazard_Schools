# 02c_smoke_check.R -- does modeled smoke agree with monitor PM2.5 at the same schools and days?
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R"))
day <- readRDS(file.path(DER_DIR, "school_day.rds")); setDT(day)
keep <- rbindlist(lapply(SCHOOL_YEARS, function(sy) data.table(date = as.IDate(window_dates(sy, WIN_END_ATT)))))
d <- day[date %in% keep$date & !is.na(pm25) & !is.na(smoke)]
d[, smoke_band := cut(smoke, c(-Inf, 1, 5, 10, Inf), right = FALSE, labels = c("<1", "1 to <5", "5 to <10", "10+"))]
v <- d[, .(school_days = .N, calendar_days = uniqueN(date), mean_pm25 = mean(pm25), share_pm25_over_15 = mean(pm25 > 15)), keyby = smoke_band]
v[, spearman_all := cor(d$smoke, d$pm25, method = "spearman")]
print(v); fwrite(v, file.path(OUT_DIR, "Table_smoke_vs_monitors.csv"))
