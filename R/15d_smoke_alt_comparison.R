# ============================================================
# 15d_smoke_alt_comparison.R
# Compares the main smoke product (Childs et al. 2022) with the alternative smoke products
# built in R/03d, the way the ozone page compares ozone products.
#
# For each product it reports national averages by year, agreement with Childs et al.,
# agreement with EPA-based station smoke estimates in 2020 (from R/03e), the 2010-2023 trend,
# the main race model (state-year fixed effects and log population density) and days with 2+ and 3+ hazards when the
# product replaces Childs et al. as the smoke hazard.
#
# Products differ in what they count as smoke. Childs et al. estimate wildfire smoke PM2.5
# from monitors, satellites and machine learning. Hu et al. (2025) and the CMAQ and GEOS-Chem
# runs estimate PM2.5 from all fires in the emission inventory, including prescribed and
# agricultural burning, on grids of 10 km to 0.25 degree. A chemical transport model puts a
# little fire PM2.5 almost everywhere almost every day, so "days above 0" means little for
# those products. The comparison therefore leans on days above 5 ug/m3 and the annual mean.
#
# Windows. Childs et al., Hu et al. and NOAA HMS cover 2010-2023. Wilkins and Connolly
# (2024) cover 2010-2018, so every model also runs on 2010-2018 with all five products.
# Qiu et al. (2024) cover 2020 only and enter the 2020 comparison.
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
  library(ggplot2)
})

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", gsub("\\.0+$", "", as.character(x))); x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x)); k <- !is.na(x); out[k] <- sprintf("%07d", as.integer(x[k])); out
}
ALT <- file.path(DERIVED_DIR, "smoke_alt")
out_dir <- file.path(OUTPUT_DIR, "revision", "smoke_alt_comparison")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

PRODUCTS <- c(childs = "Childs et al. (2022), main", hu_gfed = "Hu et al. (2025), GFED", hu_qfed = "Hu et al. (2025), QFED",
              wilkins = "Wilkins and Connolly (2024), CMAQ", hms = "NOAA HMS plumes",
              qiu_gc = "Qiu et al. (2024), GEOS-Chem", qiu_cmaq = "Qiu et al. (2024), CMAQ")
CONUS <- function(id) !(substr(id, 1, 2) %in% c("02", "15", "72"))

# ---------------- Inputs ----------------
mt <- as.data.table(read_fst(file.path(ALT, "district_year_smoke_alt_metrics.fst")))
hm <- as.data.table(read_fst(file.path(ALT, "district_year_hms_metrics.fst")))
mt <- mt[CONUS(join_id) & year %in% 2010:2023]
hm <- hm[CONUS(join_id) & year %in% 2010:2023]
prods_pm <- intersect(names(PRODUCTS), unique(mt$product))

# Wilkins covers 2010-2018 only. Drop any district-year a product does not cover.
mt <- mt[n_days > 0]

# Check: Childs rebuilt here equals the main smoke count from R/03 and R/03b
main_b <- as.data.table(read_fst(file.path(DERIVED_DIR, "district_year_smoke_metrics_casey2024.fst")))
chk <- merge(mt[product == "childs", .(join_id, year, a = days_smoke_gt0, am = mean_smoke_pm)],
             main_b[, .(join_id, year, b = days_smoke_gt0, bm = mean_smoke_pm)], by = c("join_id", "year"))
cat(sprintf("Childs check: %d district-years matched, %.2f%% identical smoke days, max mean diff %.4f\n",
            nrow(chk), 100 * chk[, mean(a == b)], chk[, max(abs(am - bm))]))

# ---------------- 1) National averages by year ----------------
yearly <- mt[, .(mean_pm = mean(mean_smoke_pm), days_gt0 = mean(days_smoke_gt0), days_gt5 = mean(days_smoke_gt5),
                 days_gt15 = mean(days_smoke_gt15), weeks_gt5 = mean(weeks_smoke_gt5, na.rm = TRUE),
                 peak_week = mean(peak_week_smoke_mean, na.rm = TRUE), waves = mean(n_smoke_waves),
                 pct_any_gt5 = 100 * mean(days_smoke_gt5 > 0), n = .N), by = .(product, year)]
yearly_hms <- hm[, .(days_plume_any = mean(days_plume_any), days_plume_medium_heavy = mean(days_plume_medium_heavy),
                     days_plume_heavy = mean(days_plume_heavy), n = .N), by = year]
fwrite(yearly[order(product, year)], file.path(out_dir, "national_means_by_product_year.csv"))
fwrite(yearly_hms[order(year)], file.path(out_dir, "national_means_hms_by_year.csv"))

# ---------------- 2) Agreement with Childs et al. ----------------
ch <- mt[product == "childs", .(join_id, year, c_mean = mean_smoke_pm, c_gt5 = days_smoke_gt5)]
agree <- rbindlist(lapply(setdiff(prods_pm, "childs"), function(p) {
  x <- merge(mt[product == p, .(join_id, year, mean_smoke_pm, days_smoke_gt5)], ch, by = c("join_id", "year"))
  if (p %in% c("qiu_gc", "qiu_cmaq")) return(NULL)   # 2020 only, see the 2020 table
  avg <- x[, .(m = mean(mean_smoke_pm), cm = mean(c_mean), g = mean(days_smoke_gt5), cg = mean(c_gt5)), by = join_id]
  data.table(product = p, years = paste(range(x$year), collapse = "-"), n_district_years = nrow(x),
             spearman_mean_district_year = cor(x$mean_smoke_pm, x$c_mean, method = "spearman"),
             spearman_gt5_district_year = cor(x$days_smoke_gt5, x$c_gt5, method = "spearman"),
             pearson_mean_district_average = cor(avg$m, avg$cm), spearman_mean_district_average = cor(avg$m, avg$cm, method = "spearman"),
             spearman_gt5_district_average = cor(avg$g, avg$cg, method = "spearman"),
             ratio_mean_to_childs = mean(x$mean_smoke_pm) / mean(x$c_mean),
             ratio_gt5_to_childs = mean(x$days_smoke_gt5) / mean(x$c_gt5))
}))

# Daily agreement, district-days pooled within each year
daily_file <- function(p, y) file.path(ALT, p, paste0(y, ".fst"))
daily_r <- rbindlist(lapply(setdiff(prods_pm, "childs"), function(p) rbindlist(lapply(2010:2023, function(y) {
  if (!file.exists(daily_file(p, y))) return(NULL)
  a <- read_fst(daily_file(p, y), as.data.table = TRUE)
  b <- read_fst(daily_file("childs", y), as.data.table = TRUE)
  x <- merge(a, b, by = c("join_id", "date"), suffixes = c("", "_c"))[CONUS(join_id) & !is.na(pm)]
  data.table(product = p, year = y, n = nrow(x), r_daily = cor(x$pm, x$pm_c),
             share_childs_gt5_also_gt5 = x[pm_c > 5, mean(pm > 5)], share_gt5_childs_also_gt5 = x[pm > 5, mean(pm_c > 5)])
}))))
fwrite(daily_r, file.path(out_dir, "daily_agreement_with_childs_by_year.csv"))
agree <- merge(agree, daily_r[, .(r_daily_median_year = median(r_daily), share_childs_gt5_also_gt5 = sum(share_childs_gt5_also_gt5 * n) / sum(n)),
                              by = product], by = "product", all.x = TRUE)
fwrite(agree, file.path(out_dir, "agreement_with_childs.csv"))

# HMS against Childs, district-days
hms_agree <- rbindlist(lapply(2010:2023, function(y) {
  a <- read_fst(daily_file("hms", y), as.data.table = TRUE)
  b <- read_fst(daily_file("childs", y), as.data.table = TRUE)
  x <- merge(a, b, by = c("join_id", "date"))[CONUS(join_id) & !is.na(plume_any)]
  data.table(year = y, n = nrow(x), childs_gt0_under_plume = x[pm > 0, mean(plume_any == 1L)],
             childs_gt5_under_plume = x[pm > 5, mean(plume_any == 1L)],
             childs_gt5_under_medium_heavy = x[pm > 5, mean(plume_density >= 2L, na.rm = TRUE)],
             medium_heavy_with_childs_gt5 = x[plume_density >= 2L, mean(pm > 5)])
}))
fwrite(hms_agree, file.path(out_dir, "hms_agreement_with_childs_by_year.csv"))

# ---------------- 3) Station smoke estimates, 2020 (from R/03e) ----------------
st_file <- file.path(ALT, "station_validation_2020.csv")
if (file.exists(st_file)) file.copy(st_file, file.path(out_dir, "station_validation_2020.csv"), overwrite = TRUE)

# ---------------- 4) 2+ and 3+ hazard days with each product as the smoke hazard ----------------
hz_cols <- c("join_id", "date", "year", "heat_eh_paper", "smoke_gt0", "ozone_ge140_ugm3", "tc_storm_or_hurricane",
             "wildfire_burn_any", "primary_atleast_2_hazards", "primary_atleast_3_hazards")
hz <- read_fst(file.path(DERIVED_DIR, "coexposure_outputs_liu", "district_day_2010_2023_hazards_coexposures.fst"),
               columns = hz_cols, as.data.table = TRUE)
hz[, join_id := std_join_id(join_id)]
hz <- hz[CONUS(join_id)]
hz[, other := (heat_eh_paper %in% 1L) + (ozone_ge140_ugm3 %in% 1L) + (tc_storm_or_hurricane %in% 1L) + (wildfire_burn_any %in% 1L)]
hz[, date := as.Date(date)]
coexp <- list()
for (p in c("childs", "hu_gfed", "hu_qfed", "wilkins", "hms")) {
  yrs <- if (p == "wilkins") 2010:2018 else 2010:2023
  d <- rbindlist(lapply(yrs, function(y) if (file.exists(daily_file(p, y))) read_fst(daily_file(p, y), as.data.table = TRUE)))
  if (!nrow(d)) next
  d[, date := as.Date(date)]
  if (p == "hms") d[, flag := as.integer(plume_density %in% 2:3)] else d[, flag := as.integer(!is.na(pm) & pm > 5)]
  x <- merge(hz[year %in% yrs, .(join_id, date, year, other, smoke_gt0, primary_atleast_2_hazards, primary_atleast_3_hazards)],
             d[, .(join_id, date, flag, pm0 = if ("pm" %in% names(d)) as.integer(!is.na(pm) & pm > 0) else NA_integer_)],
             by = c("join_id", "date"))
  if (p == "childs") cat(sprintf("Childs >0 flag equals the step 08 smoke flag on %.3f%% of district-days\n",
                                 100 * x[, mean(pm0 == smoke_gt0, na.rm = TRUE)]))
  coexp[[p]] <- x[, .(days_2plus = sum(other + flag >= 2L), days_3plus = sum(other + flag >= 3L),
                      days_2plus_main = sum(primary_atleast_2_hazards %in% 1L), days_3plus_main = sum(primary_atleast_3_hazards %in% 1L)),
                  by = .(join_id, year)][, product := p]
  rm(d, x); gc()
}
coexp <- rbindlist(coexp)
rm(hz); gc()
fwrite(coexp[, .(days_2plus = mean(days_2plus), days_3plus = mean(days_3plus), pct_any_3plus = 100 * mean(days_3plus > 0),
                 days_2plus_main = mean(days_2plus_main)), by = .(product, year)][order(product, year)],
       file.path(out_dir, "coexposure_means_by_product_year.csv"))

# ---------------- 5) Trend and race models ----------------
panel <- as.data.table(read_fst(file.path(DERIVED_DIR, "coexposure_outputs_liu", "final_analytic_panel",
                                          "district_year_final_analytic_panel_directory_dcd.fst")))
setnames(panel, names(panel), tolower(names(panel)))
panel[, join_id := std_join_id(join_id)]
panel <- panel[year %in% MAIN_YEARS & CONUS(join_id)]
for (r in c("hispanic", "black", "asian", "aian")) {
  v <- as.numeric(panel[[paste0("pct_", r)]]); if (max(v, na.rm = TRUE) > 1.5) v <- v / 100
  panel[, (paste0("race_", r)) := v]
}
panel[, state_year := paste0(substr(join_id, 1, 2), "_", year)]
panel[, log_pop_density := as.numeric(log_pop_density)]
panel <- unique(panel[, .(join_id, year, state_year, race_hispanic, race_black, race_asian, race_aian, log_pop_density)], by = c("join_id", "year"))

long <- rbind(
  melt(mt, id.vars = c("join_id", "year", "product"),
       measure.vars = c("days_smoke_gt5", "mean_smoke_pm", "days_smoke_gt0", "weeks_smoke_gt5", "peak_week_smoke_mean", "n_smoke_waves"),
       variable.name = "outcome"),
  melt(hm, id.vars = c("join_id", "year", "product"), measure.vars = c("days_plume_any", "days_plume_medium_heavy"), variable.name = "outcome"),
  melt(coexp, id.vars = c("join_id", "year", "product"), measure.vars = c("days_2plus", "days_3plus"), variable.name = "outcome"))
long <- long[!product %in% c("qiu_gc", "qiu_cmaq")]
long <- merge(long, panel, by = c("join_id", "year"))
long[, year_centered := year - 2010L]

RACE <- c("race_hispanic", "race_black", "race_asian", "race_aian")
fit_one <- function(d) {
  t1 <- feols(value ~ year_centered | join_id, d, cluster = ~join_id, warn = FALSE, notes = FALSE)
  t2 <- feols(as.formula(paste("value ~", paste(RACE, collapse = " + "), "+ log_pop_density | state_year")), d, cluster = ~join_id, warn = FALSE, notes = FALSE)
  ct <- rbind(as.data.table(coeftable(t1), keep.rownames = "term"), as.data.table(coeftable(t2), keep.rownames = "term"))
  setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct[, `:=`(mean_outcome = mean(d$value), n = nrow(d))]
}
windows <- list("2010-2023" = 2010:2023, "2010-2018" = 2010:2018)
models <- rbindlist(lapply(names(windows), function(w) {
  long[year %in% windows[[w]], {
    if (w == "2010-2023" && product == "wilkins") NULL else fit_one(.SD)
  }, by = .(product, outcome)][, window := w]
}))
models[, q := p.adjust(p, "BH"), by = .(product, window)]
models[, product_label := PRODUCTS[product]]
fwrite(models, file.path(out_dir, "models_long.csv"))

fmt <- function(e, s, q) sprintf("%s (%s)%s", formatC(e, digits = 3, format = "fg", flag = "#"),
                                formatC(s, digits = 2, format = "fg", flag = "#"),
                                fcase(q < 0.001, "***", q < 0.01, "**", q < 0.05, "*", default = ""))
models[, cell := fmt(estimate, se, q)]
wide <- dcast(models[term %in% c("year_centered", "race_hispanic", "race_black")],
              window + outcome + term ~ product_label, value.var = "cell")
fwrite(wide, file.path(out_dir, "Table_SI_smoke_products_models.csv"))

# ---------------- 6) 2020 cross-section with Qiu et al. (January to November) ----------------
y20 <- rbindlist(lapply(c("childs", "hu_gfed", "hu_qfed", "qiu_gc", "qiu_cmaq"), function(p) {
  if (!file.exists(daily_file(p, 2020))) return(NULL)
  d <- read_fst(daily_file(p, 2020), as.data.table = TRUE)[CONUS(join_id) & date < as.Date("2020-12-01")]
  d[, .(mean_pm = mean(pm, na.rm = TRUE), days_gt5 = sum(pm > 5, na.rm = TRUE)), by = join_id][, product := p]
}))
c20 <- y20[product == "childs", .(join_id, c_mean = mean_pm, c_gt5 = days_gt5)]
t20 <- merge(y20, c20, by = "join_id")[, .(mean_pm = mean(mean_pm), days_gt5 = mean(days_gt5),
                                          spearman_mean_vs_childs = cor(mean_pm, c_mean, method = "spearman"),
                                          spearman_gt5_vs_childs = cor(days_gt5, c_gt5, method = "spearman")), by = product]
p20 <- merge(y20, panel[year == 2020], by = "join_id")
p20[, state := substr(join_id, 1, 2)]
r20 <- p20[, {
  f <- feols(as.formula(paste("days_gt5 ~", paste(RACE, collapse = " + "), "+ log_pop_density | state")), .SD, cluster = ~join_id, warn = FALSE, notes = FALSE)
  ct <- as.data.table(coeftable(f), keep.rownames = "term"); setnames(ct, c("term", "estimate", "se", "t", "p")); ct
}, by = product]
fwrite(t20, file.path(out_dir, "comparison_2020_jan_nov.csv"))
fwrite(r20, file.path(out_dir, "race_2020_jan_nov_days_gt5.csv"))

# ---------------- 7) Figure ----------------
fy <- copy(yearly)[, name := factor(PRODUCTS[product], levels = PRODUCTS)][!product %in% c("qiu_gc", "qiu_cmaq")]
fyl <- melt(fy, id.vars = c("name", "year"), measure.vars = c("mean_pm", "days_gt5"))
fyl[, variable := fifelse(variable == "mean_pm", "Annual mean smoke PM2.5 (ug/m3)", "Days above 5 ug/m3")]
g <- ggplot(fyl, aes(year, value, colour = name)) + geom_line(linewidth = 0.8) + geom_point(size = 1.4) +
  facet_wrap(~ variable, scales = "free_y", ncol = 2) +
  scale_colour_manual(values = c("#1f5f8b", "#d95f02", "#e6ab02", "#1b9e77")) +
  labs(x = NULL, y = NULL, colour = NULL, title = "Smoke in the average school district under four smoke products") +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave(file.path(out_dir, "Figure_SI_smoke_products_by_year.png"), g, width = 10, height = 4.6, dpi = 300, bg = "white")

# ---------------- 8) District-year values for the app ----------------
app_dy <- dcast(mt[!product %in% c("qiu_gc", "qiu_cmaq")], join_id + year ~ product, value.var = c("days_smoke_gt5", "mean_smoke_pm"))
app_dy <- merge(app_dy, hm[, .(join_id, year, days_plume_medium_heavy)], by = c("join_id", "year"), all = TRUE)
write_fst(app_dy, file.path(out_dir, "district_year_smoke_products.fst"))

writeLines(c(
  "Smoke data comparison (R/15d). Each district takes the value at its centroid for every product.",
  "Childs et al. (2022) 10 km, 2010-2023. Hu et al. (2025) ESSD 0.25 degree, GFED4.1s and QFED2.5 versions, 2010-2023.",
  "Wilkins and Connolly (2024) CMAQ 12 km, 2010-2018. Qiu et al. (2024) GEOS-Chem (Jan-Nov) and CMAQ on the Childs grid, 2020.",
  "NOAA HMS plume polygons over the district centroid, 2010-2023, medium or heavy plumes as the smoke flag for 2+/3+ hazard days.",
  "Models: trend value ~ year | district, race value ~ race shares + log population density | state-year, SEs clustered by district, BH within product and window.",
  "2+ and 3+ hazard days swap Childs smoke >0 for the product's smoke >5 ug/m3 (HMS: medium or heavy plume) and keep heat,",
  "ozone (Liu >= 70 ppb), tropical cyclones and wildfire burn from the main analysis."),
  file.path(out_dir, "README.txt"))
print(yearly[year %in% c(2010, 2018, 2023)]); print(agree); print(hms_agree); print(wide)
