# ============================================================
# 15e_pm25_products.R
# Daily total PM2.5 as a sensitivity analysis: days above the EPA 24-hour standard (35 ug/m3)
# and the WHO 2021 24-hour guideline (15 ug/m3) in each district-year, from the products built
# by R/03f_pm25_products.R.
#
#   ushighpm25      Wei, Wang & Li (2023), 1 km, 2010-2020 (primary PM2.5 product)
#   globalhighpm25  Wei et al. (2023), GlobalHighPM2.5, 1 km, 2010-2022
#   nacr            Tong (2025), NACR 1.0 CMAQ reanalysis, 12 km, 2010-2021
#
# Total PM2.5 includes wildfire smoke, so it stays out of the 2+ and 3+ hazard-day counts.
# Models follow the main analysis: trend value ~ year | district, race value ~ race shares +
# log population density | state-year, SEs clustered by district. Benjamini-Hochberg within
# each product and window (the PM2.5 family). Each product runs over its own years and over
# the common years 2010-2020. The district mean is the main measure, the highest cell a check.
# EPA AQS daily PM2.5 monitors (parameter 88101) check each product against measurements in
# the district that contains the monitor.
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({
  library(data.table); library(fst); library(fixest); library(ggplot2); library(sf)
})

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", gsub("\\.0+$", "", as.character(x))); x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x)); k <- !is.na(x); out[k] <- sprintf("%07d", as.integer(x[k])); out
}
CONUS <- function(id) !(substr(id, 1, 2) %in% c("02", "15", "72"))
PM_DIR <- file.path(DERIVED_DIR, "pm25")
out_dir <- file.path(OUTPUT_DIR, "revision", "pm25_products")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

PRODUCTS <- c(ushighpm25 = "USHighPM2.5 (Wei et al. 2023c), main",
              globalhighpm25 = "GlobalHighPM2.5 (Wei et al. 2023a, 2026)",
              nacr = "NACR 1.0 CMAQ reanalysis (Tong 2025)")
COMMON <- 2010:2020

# ---------------- Inputs ----------------
have <- names(PRODUCTS)[file.exists(file.path(PM_DIR, names(PRODUCTS), "district_year.fst"))]
dy <- rbindlist(lapply(have, function(p) read_fst(file.path(PM_DIR, p, "district_year.fst"), as.data.table = TRUE)[, product := p]))
dy <- dy[CONUS(join_id) & n_days_obs >= 300]
# A product joins only once it covers every common year (GlobalHighPM2.5 fills in as its download finishes)
part <- dy[, .(full = all(COMMON %in% year)), by = product][full == FALSE, product]
if (length(part)) { cat("Waiting for the full years of:", paste(part, collapse = ", "), "\n"); dy <- dy[!product %in% part]; have <- setdiff(have, part) }
cat("Products:", paste(have, collapse = ", "), "\n")
print(dy[, .(years = paste(range(year), collapse = "-"), district_years = .N), by = product])

# ---------------- 1) National averages by year ----------------
yearly <- dy[, .(mean_pm25 = mean(pm25_annual_mean, na.rm = TRUE), days_gt35 = mean(days_pm25_gt35), days_gt15 = mean(days_pm25_gt15),
                 days_gt35_max = mean(days_pm25_gt35_max), days_gt15_max = mean(days_pm25_gt15_max),
                 pct_any_gt35 = 100 * mean(days_pm25_gt35 > 0), pct_any_gt15 = 100 * mean(days_pm25_gt15 > 0), n = .N),
             by = .(product, year)][order(product, year)]
fwrite(yearly, file.path(out_dir, "national_means_by_product_year.csv"))
overall <- dy[, .(years = paste(range(year), collapse = "-"), mean_pm25 = mean(pm25_annual_mean, na.rm = TRUE),
                  days_gt35 = mean(days_pm25_gt35), days_gt15 = mean(days_pm25_gt15),
                  days_gt35_max = mean(days_pm25_gt35_max), days_gt15_max = mean(days_pm25_gt15_max),
                  pct_any_gt35 = 100 * mean(days_pm25_gt35 > 0), n = .N), by = product]
overall_common <- dy[year %in% COMMON, .(years = "2010-2020", mean_pm25 = mean(pm25_annual_mean, na.rm = TRUE),
                                         days_gt35 = mean(days_pm25_gt35), days_gt15 = mean(days_pm25_gt15),
                                         days_gt35_max = mean(days_pm25_gt35_max), days_gt15_max = mean(days_pm25_gt15_max),
                                         pct_any_gt35 = 100 * mean(days_pm25_gt35 > 0), n = .N), by = product]
fwrite(rbind(overall, overall_common), file.path(out_dir, "national_means_by_product.csv"))

# ---------------- 2) Agreement between products, district-years 2010-2020 ----------------
pairs <- if (length(have) > 1) combn(have, 2, simplify = FALSE) else list()
agree <- rbindlist(lapply(pairs, function(pp) {
  x <- merge(dy[product == pp[1] & year %in% COMMON], dy[product == pp[2] & year %in% COMMON], by = c("join_id", "year"))
  data.table(product_a = pp[1], product_b = pp[2], n_district_years = nrow(x),
             spearman_gt35 = cor(x$days_pm25_gt35.x, x$days_pm25_gt35.y, method = "spearman"),
             spearman_gt15 = cor(x$days_pm25_gt15.x, x$days_pm25_gt15.y, method = "spearman"),
             pearson_annual_mean = cor(x$pm25_annual_mean.x, x$pm25_annual_mean.y, use = "complete.obs"),
             ratio_gt15_a_to_b = mean(x$days_pm25_gt15.x) / mean(x$days_pm25_gt15.y))
}))
fwrite(agree, file.path(out_dir, "agreement_between_products_2010_2020.csv"))

# District mean against the highest cell in the district, each product over its own years
mean_vs_max <- dy[, .(n_district_years = .N,
                      spearman_gt35 = cor(days_pm25_gt35, days_pm25_gt35_max, method = "spearman"),
                      spearman_gt15 = cor(days_pm25_gt15, days_pm25_gt15_max, method = "spearman"),
                      ratio_gt35_max_to_mean = mean(days_pm25_gt35_max) / mean(days_pm25_gt35),
                      ratio_gt15_max_to_mean = mean(days_pm25_gt15_max) / mean(days_pm25_gt15)), by = product]
fwrite(mean_vs_max, file.path(out_dir, "district_mean_vs_highest_cell.csv"))

# Agreement with the Childs et al. smoke days (smoke is part of total PM2.5)
sm <- as.data.table(read_fst(file.path(DERIVED_DIR, "district_year_smoke_metrics_casey2024.fst")))[, .(join_id = std_join_id(join_id), year, days_smoke_gt5, mean_smoke_pm)]
smoke_link <- merge(dy, sm, by = c("join_id", "year"))[, .(spearman_gt35_vs_smoke_gt5 = cor(days_pm25_gt35, days_smoke_gt5, method = "spearman"),
                                                           spearman_gt15_vs_smoke_gt5 = cor(days_pm25_gt15, days_smoke_gt5, method = "spearman"),
                                                           pearson_mean_vs_smoke_mean = cor(pm25_annual_mean, mean_smoke_pm, use = "complete.obs")), by = product]
fwrite(smoke_link, file.path(out_dir, "agreement_with_smoke_days.csv"))

# ---------------- 3) EPA AQS monitors ----------------
aqs_dir <- file.path(RAW_DIR, "aqs")
read_aqs <- function(y) {
  z <- file.path(aqs_dir, sprintf("daily_88101_%d.zip", y)); if (!file.exists(z)) return(NULL)
  a <- fread(cmd = paste("unzip -p", shQuote(z)), select = c("State Code", "County Code", "Site Num", "POC", "Latitude", "Longitude",
                                                             "Sample Duration", "Date Local", "Event Type", "Arithmetic Mean"))
  setnames(a, c("st", "co", "site", "poc", "lat", "lon", "dur", "date", "event", "pm"))
  a <- a[event %in% c("None", "Included") & grepl("24|1 HOUR", dur) & !is.na(pm)]
  a <- unique(a, by = c("st", "co", "site", "poc", "dur", "date"))
  a[, .(pm = mean(pm), lat = first(lat), lon = first(lon)), by = .(site_id = sprintf("%02d%03d%04d", as.integer(st), as.integer(co), as.integer(site)), date = as.Date(date))]
}
load(DISTRICT_PANEL_RDATA)
dist <- district_saipe_panel_final[, c("year", "join_id")]; rm(district_saipe_panel_final)
dist$join_id <- std_join_id(dist$join_id); dist <- st_make_valid(st_transform(dist, 4326))
mon <- rbindlist(lapply(2010:2022, function(y) {
  a <- read_aqs(y); if (is.null(a)) return(NULL)
  s <- unique(a[, .(site_id, lat, lon)], by = "site_id")
  sp <- st_as_sf(s, coords = c("lon", "lat"), crs = 4326)
  j <- st_join(sp, dist[dist$year == y, "join_id"], left = FALSE)
  merge(a, as.data.table(st_drop_geometry(j))[!duplicated(site_id)], by = "site_id")
}))
mon <- mon[CONUS(join_id)]
FIPS_REGION <- c(setNames(rep("Northeast", 9), c("09", "23", "25", "33", "44", "50", "34", "36", "42")),
                 setNames(rep("Midwest", 12), c("17", "18", "26", "39", "55", "19", "20", "27", "29", "31", "38", "46")),
                 setNames(rep("South", 17), c("10", "11", "12", "13", "24", "37", "45", "51", "54", "01", "21", "28", "47", "05", "22", "40", "48")),
                 setNames(rep("West", 11), c("04", "08", "16", "30", "32", "35", "49", "56", "06", "41", "53")))
mon[, region := FIPS_REGION[substr(join_id, 1, 2)]]
mon_stats <- function(x) x[, .(monitor_days = .N, sites = uniqueN(site_id), r = cor(pm, pm25_mean), mean_monitor = mean(pm), mean_product = mean(pm25_mean),
        bias = mean(pm25_mean - pm), bias_monitor_gt35 = mean((pm25_mean - pm)[pm > 35]),
        monitor_gt35_days = sum(pm > 35), share_monitor_gt35_flagged = mean(pm25_mean[pm > 35] > 35),
        share_monitor_gt35_flagged_max = mean(pm25_max[pm > 35] > 35),
        share_product_gt35_confirmed = mean(pm[pm25_mean > 35] > 35),
        share_product_gt35_confirmed_max = mean(pm[pm25_max > 35] > 35),
        monitor_gt15_days = sum(pm > 15), share_monitor_gt15_flagged = mean(pm25_mean[pm > 15] > 15),
        share_monitor_gt15_flagged_max = mean(pm25_max[pm > 15] > 15),
        share_product_gt15_confirmed = mean(pm[pm25_mean > 15] > 15),
        share_product_gt15_confirmed_max = mean(pm[pm25_max > 15] > 15))]
mon_check <- rbindlist(lapply(have, function(p) {
  dd <- read_fst(file.path(PM_DIR, p, "district_daily.fst"), columns = c("join_id", "date", "pm25_mean", "pm25_max"), as.data.table = TRUE)
  x <- merge(mon, dd, by = c("join_id", "date"))[!is.na(pm25_mean)]
  rm(dd); gc()
  x[, window := fifelse(year(date) <= 2020, "2010-2020", "2021-2022")]
  rbind(x[, mon_stats(.SD), by = window][, scope := "CONUS"],
        x[window == "2010-2020" & !is.na(region), mon_stats(.SD), by = .(window, scope = region)],
        x[window == "2010-2020", mon_stats(.SD), by = .(window, scope = as.character(year(date)))], use.names = TRUE)[, product := p]
}))
setcolorder(mon_check, c("window", "scope", "product"))
fwrite(mon_check[order(window, scope != "CONUS", scope, product)], file.path(out_dir, "aqs_monitor_check.csv"))

# ---------------- 4) Trend and race models ----------------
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

OUTCOMES <- c(days_pm25_gt35 = "Days above 35 ug/m3 (EPA 24-h standard)", days_pm25_gt15 = "Days above 15 ug/m3 (WHO 24-h guideline)",
              days_pm25_gt35_max = "Days above 35, highest cell", days_pm25_gt15_max = "Days above 15, highest cell",
              pm25_annual_mean = "Annual mean PM2.5 (ug/m3)")
long <- melt(dy, id.vars = c("join_id", "year", "product"), measure.vars = names(OUTCOMES), variable.name = "outcome")
long <- merge(long, panel, by = c("join_id", "year"))
long[, year_centered := year - 2010L]
RACE <- c("race_hispanic", "race_black", "race_asian", "race_aian")
fit_one <- function(d) {
  t1 <- feols(value ~ year_centered | join_id, d, cluster = ~join_id, warn = FALSE, notes = FALSE)
  t2 <- feols(as.formula(paste("value ~", paste(RACE, collapse = " + "), "+ log_pop_density | state_year")), d, cluster = ~join_id, warn = FALSE, notes = FALSE)
  ct <- rbind(as.data.table(coeftable(t1), keep.rownames = "term"), as.data.table(coeftable(t2), keep.rownames = "term"))
  setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct[, `:=`(mean_outcome = mean(d$value), n = nrow(d), years = paste(range(d$year), collapse = "-"))]
}
models <- rbind(long[, fit_one(.SD), by = .(product, outcome)][, window := "All years of the product"],
                long[year %in% COMMON, fit_one(.SD), by = .(product, outcome)][, window := "2010-2020"])
models <- models[!(window == "All years of the product" & years == "2010-2020")]   # same model as the 2010-2020 window
models[, q := p.adjust(p, "BH"), by = .(product, window)]
models[, `:=`(product_label = PRODUCTS[product], outcome_label = OUTCOMES[as.character(outcome)])]
fwrite(models, file.path(out_dir, "models_long.csv"))

fmt <- function(e, s, q) sprintf("%s (%s)%s", formatC(e, digits = 3, format = "fg", flag = "#"),
                                formatC(s, digits = 2, format = "fg", flag = "#"),
                                fcase(q < 0.001, "***", q < 0.01, "**", q < 0.05, "*", default = ""))
models[, cell := fmt(estimate, se, q)]
models[, term_label := c(year_centered = "Trend per year", race_hispanic = "Hispanic share", race_black = "Black share",
                         race_asian = "Asian share", race_aian = "AIAN share", log_pop_density = "Log population density")[term]]
wide <- dcast(models[term != "log_pop_density"], window + years + outcome_label + term_label ~ product_label, value.var = "cell")
fwrite(wide, file.path(out_dir, "Table_SI_pm25_products_models.csv"))

# ---------------- 5) Figure ----------------
fy <- rbind(yearly[, .(product, year, cell = "District average", mean_pm25, days_gt15, days_gt35)],
            yearly[, .(product, year, cell = "Highest cell", mean_pm25 = NA_real_, days_gt15 = days_gt15_max, days_gt35 = days_gt35_max)])
fy <- melt(fy, id.vars = c("product", "year", "cell"), measure.vars = c("mean_pm25", "days_gt15", "days_gt35"), na.rm = TRUE)
fy[, `:=`(name = factor(PRODUCTS[product], levels = PRODUCTS),
          variable = factor(c(mean_pm25 = "Annual mean PM2.5 (ug/m3)", days_gt15 = "Days above 15 ug/m3 (WHO 24-hour guideline)",
                              days_gt35 = "Days above 35 ug/m3 (EPA 24-hour standard)")[as.character(variable)],
                            levels = c("Annual mean PM2.5 (ug/m3)", "Days above 15 ug/m3 (WHO 24-hour guideline)", "Days above 35 ug/m3 (EPA 24-hour standard)")))]
g <- ggplot(fy, aes(year, value, colour = name, linetype = cell)) + geom_line(linewidth = 0.8) + geom_point(size = 1.2) +
  facet_wrap(~ variable, scales = "free_y", ncol = 3) + scale_x_continuous(breaks = seq(2010, 2022, 2)) +
  scale_colour_manual(values = setNames(c("#1f5f8b", "#d95f02", "#1b9e77"), PRODUCTS)) +
  scale_linetype_manual(values = c("District average" = "solid", "Highest cell" = "dashed")) +
  labs(x = NULL, y = NULL, colour = NULL, linetype = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
ggsave(file.path(out_dir, "Figure_SI_pm25_products_by_year.png"), g, width = 12, height = 4.6, dpi = 300, bg = "white")

# ---------------- 6) App data and README ----------------
app_dy <- dcast(dy, join_id + year ~ product, value.var = c("days_pm25_gt35", "days_pm25_gt15", "days_pm25_gt35_max", "days_pm25_gt15_max", "pm25_annual_mean"))
write_fst(app_dy, file.path(out_dir, "district_year_pm25_products.fst"))
writeLines(c(
  "Daily total PM2.5 sensitivity (R/03f builds, R/15e models).",
  "USHighPM2.5: Wei, Wang & Li (2023) Lancet Planet Health 7, e963-e975, 1 km, 2010-2020. Main PM2.5 product.",
  "GlobalHighPM2.5: Wei et al. (2023) Nat Commun 14, 8349, 1 km, 2010-2022 (cropped to the US).",
  "NACR 1.0: Tong (2025), CMAQ reanalysis with fire emissions, 12 km, 2010-2021, GMU Dataverse doi:10.13021/ORC2020/PME0RX.",
  "District value: area-weighted mean of the cells in the district (highest cell as a check). Thresholds: 35 ug/m3 (EPA 24-h) and 15 ug/m3 (WHO 2021 24-h).",
  "District-years with fewer than 300 days of data are dropped. Contiguous US only.",
  "Models: trend value ~ year | district, race value ~ race shares + log population density | state-year, SEs clustered by district, BH within product and window.",
  "Monitor check: EPA AQS daily PM2.5 (88101), each monitor-day against the district that contains the monitor."),
  file.path(out_dir, "README.txt"))
print(overall); print(overall_common); print(agree); print(mean_vs_max); print(mon_check[scope == "CONUS"])
print(models[term %in% c("year_centered", "race_hispanic", "race_black") & outcome %in% c("days_pm25_gt35", "days_pm25_gt15"),
             .(product, window, outcome, term, estimate = signif(estimate, 3), se = signif(se, 2), q = signif(q, 2))])
