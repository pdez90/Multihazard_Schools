# ============================================================
# 03c_smoke_allocation_check.R
# How the way we assign Childs et al. (2022) smoke PM2.5 to a district changes the results.
# The main analysis (R/03) gives each district the 10 km grid cell that contains its
# centroid. This script compares that with two alternatives, for every district-year
# 2010-2023 in the contiguous US:
#   area   area-weighted mean of every grid cell the district overlaps
#   max    the highest value among the cells the district overlaps
# (Holloway et al. 2026 and Acker et al. 2026, GeoHealth, summarize gridded PM2.5 within a
# county with a high percentile of the cells, which "max" brackets from above.)
# For each rule it computes smoke days above 0 and above 5 ug/m3 and the annual mean, then
# fits the paper's trend model (district FE) and main race model (state-year FE and log population density).
# District boundaries are the boundaries of each year, as in the main analysis.
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(fst)
  library(fixest)
})
sf_use_s2(FALSE)

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x)); x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x)); k <- !is.na(x); out[k] <- sprintf("%07d", as.integer(x[k])); out
}
out_dir <- file.path(OUTPUT_DIR, "revision", "smoke_allocation_check")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
w_file <- file.path(DERIVED_DIR, "smoke_grid_district_weights.fst")
dy_file <- file.path(DERIVED_DIR, "district_year_smoke_allocation_check.fst")

# ---------------- 1) Overlap weights between districts and grid cells ----------------
if (!cache_ok(w_file, c(DISTRICT_PANEL_RDATA, SMOKE_GRID_SHP))) {
  load(DISTRICT_PANEL_RDATA)
  d <- st_make_valid(district_saipe_panel_final)
  d$join_id <- std_join_id(d$join_id); d$year <- as.integer(d$year)
  d <- d[!(substr(d$join_id, 1, 2) %in% c("02", "15", "72")) & d$year %in% 2010:2023, c("join_id", "year")]
  d <- d[!duplicated(paste(d$join_id, d$year)), ]
  grid <- st_make_valid(st_read(SMOKE_GRID_SHP, quiet = TRUE))[, "ID"]
  grid <- st_transform(grid, 5070); d <- st_transform(d, 5070)
  w <- rbindlist(lapply(sort(unique(d$year)), function(y) {
    dy <- d[d$year == y, ]
    ix <- st_intersection(dy, grid)
    data.table(join_id = ix$join_id, year = y, grid_id_10km = ix$ID, area = as.numeric(st_area(ix)))
  }))
  w <- w[area > 0]
  w[, weight := area / sum(area), by = .(join_id, year)]
  write_fst(w, w_file)
  rm(d, grid); gc()
}
w <- as.data.table(read_fst(w_file))
cat("District-years with overlap weights:", uniqueN(w[, .(join_id, year)]), "\n")

# ---------------- 2) Daily smoke by rule, aggregated to district-year ----------------
if (!cache_ok(dy_file, c(w_file, SMOKE_PRED_RDS))) {
  pred <- as.data.table(readRDS(SMOKE_PRED_RDS))
  pred <- pred[date >= as.Date("2010-01-01") & date <= as.Date("2023-12-31")]
  pred[, year := as.integer(format(date, "%Y"))]
  setnames(pred, "smokePM_pred", "pm")
  res <- rbindlist(lapply(2010:2023, function(y) {
    p <- pred[year == y, .(grid_id_10km, date, pm)]
    ww <- w[year == y, .(join_id, grid_id_10km, weight)]
    x <- merge(ww, p, by = "grid_id_10km", allow.cartesian = TRUE)  # smoke days only; absent = 0
    daily <- x[, .(pm_area = sum(weight * pm), pm_max = max(pm)), by = .(join_id, date)]
    nd <- as.integer(as.Date(sprintf("%d-12-31", y)) - as.Date(sprintf("%d-01-01", y))) + 1L
    out <- daily[, .(days_gt0_area = sum(pm_area > 0), days_gt5_area = sum(pm_area > 5), mean_area = sum(pm_area) / nd,
                     days_gt0_max = sum(pm_max > 0), days_gt5_max = sum(pm_max > 5), mean_max = sum(pm_max) / nd),
                 by = join_id]
    out <- merge(unique(ww[, .(join_id)]), out, by = "join_id", all.x = TRUE)
    for (v in setdiff(names(out), "join_id")) out[is.na(get(v)), (v) := 0]
    out[, year := y]
    out
  }))
  rm(pred); gc()
  write_fst(res, dy_file)
}
res <- as.data.table(read_fst(dy_file))

# Centroid rule from the main smoke file (R/03)
cent <- fread(file.path(DERIVED_DIR, "district_smoke_annual.csv"),
              select = c("join_id", "year", "smokePM_annual_mean", "smokePM_days_gt0", "smokePM_days_gt5"))
cent[, join_id := std_join_id(join_id)]
cent <- unique(cent, by = c("join_id", "year"))
setnames(cent, c("smokePM_annual_mean", "smokePM_days_gt0", "smokePM_days_gt5"), c("mean_centroid", "days_gt0_centroid", "days_gt5_centroid"))
all <- merge(cent, res, by = c("join_id", "year"))

# ---------------- 3) Models with each rule ----------------
panel <- as.data.table(read_fst(file.path(DERIVED_DIR, "coexposure_outputs_liu", "final_analytic_panel",
                                          "district_year_final_analytic_panel_directory_dcd.fst")))
setnames(panel, names(panel), tolower(names(panel)))
panel[, join_id := std_join_id(join_id)]
panel <- panel[year %in% MAIN_YEARS & !(substr(join_id, 1, 2) %in% c("02", "15", "72"))]
for (r in c("hispanic", "black", "asian", "aian")) {
  v <- as.numeric(panel[[paste0("pct_", r)]]); if (max(v, na.rm = TRUE) > 1.5) v <- v / 100
  panel[, (paste0("race_", r)) := v]
}
panel[, state_year := paste0(substr(join_id, 1, 2), "_", year)]
panel[, year_centered := year - min(MAIN_YEARS)]
panel[, log_pop_density := as.numeric(log_pop_density)]
m <- merge(panel[, .(join_id, year, state_year, year_centered, race_hispanic, race_black, race_asian, race_aian, log_pop_density)], all,
           by = c("join_id", "year"))
cat("Panel district-years matched:", nrow(m), "of", nrow(panel), "\n")

rules <- c(centroid = "Centroid cell (main)", area = "Area-weighted mean", max = "Highest cell")
meas <- c(days_gt0 = "Smoke days > 0", days_gt5 = "Smoke days > 5 ug/m3", mean = "Annual mean smoke PM2.5")
RACE <- c("race_hispanic", "race_black", "race_asian", "race_aian")
out <- list()
for (r in names(rules)) for (k in names(meas)) {
  v <- paste0(k, "_", r)
  t1 <- feols(as.formula(paste0(v, " ~ year_centered | join_id")), m, cluster = NAT_CL, warn = FALSE, notes = FALSE)
  t2 <- feols(as.formula(paste0(v, " ~ ", paste(RACE, collapse = " + "), " + log_pop_density | state_year")), m, cluster = NAT_CL, warn = FALSE, notes = FALSE)
  ct <- rbind(as.data.table(coeftable(t1), keep.rownames = "term"), as.data.table(coeftable(t2), keep.rownames = "term"))
  setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct[, `:=`(rule = rules[[r]], measure = meas[[k]], mean_2010 = m[year == 2010, mean(get(v))],
            mean_2023 = m[year == 2023, mean(get(v))], mean_all = m[, mean(get(v))])]
  out[[length(out) + 1]] <- ct
}
out <- rbindlist(out)
out[, cell := sprintf("%s (%s)%s", formatC(estimate, digits = 3, format = "fg", flag = "#"),
                      formatC(se, digits = 2, format = "fg", flag = "#"),
                      fcase(p < 0.001, "***", p < 0.01, "**", p < 0.05, "*", default = ""))]
fwrite(out, file.path(out_dir, "smoke_allocation_models_long.csv"))
wide <- dcast(out, measure + term ~ rule, value.var = "cell")
fwrite(wide, file.path(out_dir, "Table_SI_smoke_allocation_check.csv"))
means <- unique(out[, .(measure, rule, mean_2010, mean_2023, mean_all)])
fwrite(means, file.path(out_dir, "smoke_allocation_means.csv"))
cors <- rbindlist(lapply(names(meas), function(k) data.table(
  measure = meas[[k]],
  centroid_vs_area = cor(m[[paste0(k, "_centroid")]], m[[paste0(k, "_area")]], method = "spearman"),
  centroid_vs_max = cor(m[[paste0(k, "_centroid")]], m[[paste0(k, "_max")]], method = "spearman"))))
fwrite(cors, file.path(out_dir, "smoke_allocation_correlations.csv"))
print(means); print(cors); print(wide)
