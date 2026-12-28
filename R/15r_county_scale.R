# 15r: how much variation lies within counties, as context for the county fixed-effects results
#
# A. Counties with two or more districts, and the share of districts and of enrollment in them
#    (district-years 2010-2023 in the analysis panel, county from the most recent CCD directory record).
# B. Within-county share of the variance of district mean Hispanic and Black enrollment shares and of
#    district mean annual hazard days (1 minus the R-squared of county fixed effects), over all districts
#    and over districts in counties with 2 or more districts.
# C. Resolution: districts per cell of the 10 km smoke grid, assigning each district's CCD location to the
#    cell that contains it, and the share of districts that share a cell with another district.
#
# Outputs in output/revision/county_scale/
# Run from the repository root:  Rscript R/15r_county_scale.R

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(data.table); library(fst); library(fixest); library(sf) })
setFixest_notes(FALSE)
out_dir <- here::here("output", "revision", "county_scale"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
panel_fst <- file.path(DERIVED_DIR, COEXP_SUBDIR, "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")
race <- c("pct_hispanic", "pct_black")
hz <- c(heat = "days_heat_eh_paper", ozone = "days_ozone_ge140_ugm3", smoke = "days_smoke_gt0", two_plus = "primary_days_atleast_2_hazards")
d <- as.data.table(read_fst(panel_fst, columns = c("join_id", "year", "ccd_dir_county_code", "enrollment_total",
                                                   "ccd_dir_latitude", "ccd_dir_longitude", race, unname(hz))))
d[, `:=`(join_id = sprintf("%07d", as.integer(gsub("[^0-9]", "", as.character(join_id)))), year = as.integer(year))]
d <- d[!substr(join_id, 1, 2) %in% c("02", "15", "72") & year %in% ANALYSIS_YEARS]
for (r in race) { x <- as.numeric(d[[r]]); if (max(x, na.rm = TRUE) > 1.5) x <- x / 100; d[, (r) := x] }
cty <- d[!is.na(ccd_dir_county_code) & !ccd_dir_county_code %in% c("", "NA")][order(-year)][, .(county = as.character(ccd_dir_county_code[1])), by = join_id]
loc <- d[!is.na(ccd_dir_latitude) & !is.na(ccd_dir_longitude)][order(-year)][, .(lat = as.numeric(ccd_dir_latitude[1]), lon = as.numeric(ccd_dir_longitude[1])), by = join_id]
dm <- d[, c(list(enroll = mean(as.numeric(enrollment_total), na.rm = TRUE)), lapply(.SD, function(v) mean(as.numeric(v), na.rm = TRUE))),
        by = join_id, .SDcols = c(race, unname(hz))]
dm <- merge(merge(dm, cty, by = "join_id", all.x = TRUE), loc, by = "join_id", all.x = TRUE)
dm[, st := substr(join_id, 1, 2)]
setnames(dm, unname(hz), names(hz))

# A
cc <- dm[!is.na(county), .(n_districts = .N, enroll = sum(enroll, na.rm = TRUE)), by = county]
dm <- merge(dm, cc[, .(county, n_districts)], by = "county", all.x = TRUE)
A <- data.table(districts = nrow(dm), districts_with_county = sum(!is.na(dm$county)), counties = nrow(cc),
                counties_2plus = sum(cc$n_districts >= 2), counties_1 = sum(cc$n_districts == 1),
                share_districts_in_2plus = dm[!is.na(county), mean(n_districts >= 2)],
                share_enroll_in_2plus = dm[!is.na(county), sum(enroll[n_districts >= 2], na.rm = TRUE) / sum(enroll, na.rm = TRUE)],
                median_districts_per_county = median(cc$n_districts), mean_districts_per_county = mean(cc$n_districts))
fwrite(A, file.path(out_dir, "counties.csv"))

# B
# Districts present in only some years have means over other years than their neighbours, which looks like variation within counties
# when a hazard has a trend, so a third sample keeps districts with a value for every hazard in every year.
full <- d[rowSums(!is.finite(as.matrix(d[, lapply(.SD, as.numeric), .SDcols = unname(hz)]))) == 0, uniqueN(year), by = join_id][V1 == length(ANALYSIS_YEARS), join_id]
B <- rbindlist(lapply(c(race, names(hz)), function(v) rbindlist(lapply(1:3, function(k) {
  z <- dm[!is.na(county) & (k != 2 | n_districts >= 2) & (k != 3 | join_id %in% full) & is.finite(get(v))]
  r2c <- r2(feols(as.formula(paste(v, "~ 1 | county")), z), "r2")
  r2s <- r2(feols(as.formula(paste(v, "~ 1 | st")), z), "r2")
  data.table(variable = v, sample = c("all districts", "counties with 2+ districts", "districts present in every year")[k], districts = nrow(z),
             sd = sd(z[[v]]), share_between_states = r2s, share_between_counties = r2c, share_within_counties = 1 - r2c,
             within_county_sd = sqrt(mean((z[[v]] - ave(z[[v]], z$county))^2)))
}))))
fwrite(B, file.path(out_dir, "within_county_variance.csv"))

# C
g <- st_read(file.path(RAW_DIR, "10km_grid_wgs84", "10km_grid_wgs84.shp"), quiet = TRUE)
g$cell <- seq_len(nrow(g))
p <- st_as_sf(dm[!is.na(lat) & !is.na(lon)], coords = c("lon", "lat"), crs = 4326)
p <- st_transform(p, st_crs(g))
sf_use_s2(FALSE)
j <- st_join(p, g[, "cell"], join = st_within)
cells <- as.data.table(st_drop_geometry(j))[!is.na(cell)]
per <- cells[, .N, by = cell]
cells <- merge(cells, per, by = "cell")
C <- data.table(districts_located = nrow(cells), cells_with_district = nrow(per), median_districts_per_occupied_cell = median(per$N),
                mean_districts_per_occupied_cell = mean(per$N), share_districts_sharing_cell = mean(cells$N >= 2),
                max_districts_in_cell = max(per$N))
fwrite(C, file.path(out_dir, "smoke_grid_cells.csv"))
print(A); print(B); print(C)
