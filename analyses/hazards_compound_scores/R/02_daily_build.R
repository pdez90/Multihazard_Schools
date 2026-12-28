# District x month counts and intensity from the daily files: heat, smoke, ozone, storm and burn days,
# their overlaps, tmax and smoke PM2.5. Also a compact district-day file for later testing-calendar windows.
source(file.path(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"), "R", "00_config.R"))
t0 <- Sys.time(); tick <- function(...) cat(format(round(difftime(Sys.time(), t0, units = "mins"), 1)), ..., "\n")
pad7 <- function(x) { x <- as.character(x); paste0(strrep("0", pmax(0, 7 - nchar(x))), x) }
d <- read_fst(DAILY, columns = c("join_id", "date", "state_fips", "heat_eh_paper", "smoke_gt0", "ozone_ge140_ugm3", "tc_storm_or_hurricane", "wildfire_burn_any", "mean_ozone_ugm3"), as.data.table = TRUE)
setnames(d, c("leaid", "date", "state_fips", "h", "s", "o", "tc", "bz", "o3")); setkey(d, leaid, date); tick("daily flags", nrow(d))
f <- list.files(file.path(MAIN, "data/derived/prism_district_outputs_all_years"), "^district_prism_daily_.*csv$", recursive = TRUE, full.names = TRUE)
stopifnot(length(f) == 168)
tm <- rbindlist(lapply(f, fread, select = c("join_id", "date", "tmax_daily"), colClasses = list(character = "join_id")))
tm[, `:=`(leaid = pad7(join_id), join_id = NULL, date = as.IDate(date))]; tm <- unique(tm, by = c("leaid", "date")); tm <- prism_calendar(tm, "leaid"); tick("tmax", nrow(tm))
p95 <- tm[!is.na(tmax_daily) & year(date) %in% 2010:2014 & month(date) %in% 5:9, .(p95 = quantile(tmax_daily, .95, type = 7)), by = leaid]   # the main pipeline's baseline: May-September 2010-2014
d[tm, tmax := i.tmax_daily, on = c("leaid", "date")]; rm(tm); gc()
load(file.path(MAIN, "data/derived/district_smoke_daily.RData")); sm <- as.data.table(district_smoke_daily); rm(district_smoke_daily)
setnames(sm, tolower(names(sm))); sc <- intersect(c("smokepm_pred", "smokepm", "smoke_pm", "smokepm_daily"), names(sm))[1]
sm <- sm[, .(leaid = pad7(join_id), date = as.IDate(date), v = get(sc))]; sm <- unique(sm, by = c("leaid", "date")); d[sm, pm := i.v, on = c("leaid", "date")]; rm(sm); gc()
d[is.na(pm), pm := 0]; tick("smoke")
d[state_fips %in% c("02", "15", "60", "66", "69", "72", "78"), c("s", "o", "tc", "pm") := .(NA_integer_, NA_integer_, NA_integer_, NA_real_)]   # products cover the lower 48 only
cat("smoke flag equals PM > 0:", d[, mean((pm > 0) == (s == 1), na.rm = TRUE)], "\n")
write_fst(d, file.path(DER, "district_day.fst"), compress = 50); fwrite(p95, file.path(DER, "p95.csv")); tick("saved")
cat("NA tmax:", d[, mean(is.na(tmax))], " min tmax on heat days:", d[h == 1, min(tmax, na.rm = TRUE)], "\n")
