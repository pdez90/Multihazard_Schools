# Analysis panel: scores, controls, window exposures, leads, season flag, region, county, location.
source(file.path(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"), "R", "00_config.R"))
sc <- read_fst(file.path(HO, "data/derived/panel_scores_district_sy.fst"), as.data.table = TRUE)
sc <- sc[, c("leaid", "sy", "state_fips", "days_heat", "days_smoke", "days_heat_smoke", "days_ozone", "days_heat_ozone", "days_smoke_ozone", "days_heat_smoke_ozone", CONTROLS, "est_population_5_17", unname(YS)), with = FALSE]
w <- read_fst(file.path(DER, "district_schoolyear_windows.fst"), as.data.table = TRUE)
d <- merge(sc, w, by = c("leaid", "sy"), all.x = TRUE)
for (k in 1:2) { l <- w[, c("leaid", "sy", paste0(c("H", "S", "HS"), "_A"), paste0(c("H", "S", "HS"), "_D")), with = FALSE][, sy := sy - k]
  l <- l[w[n_A >= 365, .(leaid, sy = sy - k)], on = c("leaid", "sy"), nomatch = NULL]   # complete school years only
  setnames(l, 3:8, paste0("L", k, names(l)[3:8])); d <- merge(d, l, by = c("leaid", "sy"), all.x = TRUE) }
# complete exposure years only (daily data stop in December 2023)
d[sy > 2022, grep("^L1", names(d), value = TRUE) := NA]; d[sy > 2021, grep("^L2", names(d), value = TRUE) := NA]
# districts without a heat baseline have unknown heat days, not zero
hc <- grep("^(L[12])?(H|HS|HSO|HO|DD|VH|DDHS|PMHS|HS5)_", names(d), value = TRUE); d[is.na(days_heat), (hc) := NA]
d[NOT_SPRING, first_spring := i.first_spring, on = "state_fips"]
d[, `:=`(spring = is.na(first_spring) | sy >= first_spring, state_sy = paste(state_fips, sy))]
reg <- list(Northeast = c("09","10","23","24","25","33","34","36","42","44","50"), UpperMidwest = c("19","26","27","55"), OhioValley = c("17","18","21","29","39","47","54"),
  Southeast = c("01","11","12","13","37","45","51"), NRockiesPlains = c("30","31","38","46","56"), South = c("05","20","22","28","40","48"),
  Southwest = c("04","08","35","49"), Northwest = c("16","41","53"), West = c("06","32"))
d[data.table(state_fips = unlist(reg), region = rep(names(reg), lengths(reg))), region := i.region, on = "state_fips"]; d[state_fips %in% c("02", "15"), region := state_fips]; stopifnot(!anyNA(d$region))
d[, region_sy := paste(region, sy)]
cc <- read_fst(PANEL, columns = c("join_id", "year", "ccd_dir_county_code", "ccd_dir_latitude", "ccd_dir_longitude"), as.data.table = TRUE)
md <- function(x) { x <- x[!is.na(x) & x != ""]; if (length(x)) names(which.max(table(x))) else NA_character_ }
cc <- cc[join_id %in% d$leaid, .(county = md(as.character(ccd_dir_county_code)), lat = median(as.numeric(ccd_dir_latitude), na.rm = TRUE), lon = median(as.numeric(ccd_dir_longitude), na.rm = TRUE)), by = .(leaid = join_id)]
d <- merge(d, cc, by = "leaid", all.x = TRUE); d[, county_sy := fifelse(is.na(county), NA_character_, paste(state_fips, county, sy))]
write_fst(d, file.path(DER, "model_panel.fst"), compress = 75)
cat("rows", nrow(d), "spring", d[, sum(spring)], "not spring", d[, sum(!spring)], "no county", d[, sum(is.na(county))], "no location", d[, sum(is.na(lat))], "\n"); print(d[spring == FALSE, .(rows = .N, years = paste(range(sy), collapse = "-")), by = state_fips])
