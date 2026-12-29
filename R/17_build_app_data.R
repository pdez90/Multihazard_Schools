# ============================================================
# 17_build_app_data.R
# Builds the compact data files the Shiny companion site reads (app/data/).
#
# Run it after run_all.R and 15_supplementary_analyses.R.
# Everything the app shows is computed here, so the app itself does no heavy work.
# The district boundaries are simplified with rmapshaper so the map loads quickly.
# ============================================================

source(here::here("R", "00_config.R"))
source(here::here("R", "site_intervals.R"))   # state_clusters and t-based intervals for the tables the app draws

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(sf)
  library(rmapshaper)
})

app_dir  <- here::here("app", "data")
rev_dir  <- here::here("output", "revision")
res_final <- RESULTS_FINAL_DIR   # results for the analysis window in R/00_config.R
final    <- FINAL_DIR
dir.create(app_dir, recursive = TRUE, showWarnings = FALSE)

keep_share <- as.numeric(Sys.getenv("APP_SIMPLIFY_KEEP", "0.03"))

state_abb <- c(
  "01" = "AL", "04" = "AZ", "05" = "AR", "06" = "CA", "08" = "CO", "09" = "CT", "10" = "DE",
  "11" = "DC", "12" = "FL", "13" = "GA", "16" = "ID", "17" = "IL", "18" = "IN", "19" = "IA",
  "20" = "KS", "21" = "KY", "22" = "LA", "23" = "ME", "24" = "MD", "25" = "MA", "26" = "MI",
  "27" = "MN", "28" = "MS", "29" = "MO", "30" = "MT", "31" = "NE", "32" = "NV", "33" = "NH",
  "34" = "NJ", "35" = "NM", "36" = "NY", "37" = "NC", "38" = "ND", "39" = "OH", "40" = "OK",
  "41" = "OR", "42" = "PA", "44" = "RI", "45" = "SC", "46" = "SD", "47" = "TN", "48" = "TX",
  "49" = "UT", "50" = "VT", "51" = "VA", "53" = "WA", "54" = "WV", "55" = "WI", "56" = "WY"
)
region_of <- function(st) {
  fcase(
    st %in% c("09", "23", "25", "33", "34", "36", "42", "44", "50"), "Northeast",
    st %in% c("17", "18", "19", "20", "26", "27", "29", "31", "38", "39", "46", "55"), "Midwest",
    st %in% c("01", "05", "10", "11", "12", "13", "21", "22", "24", "28", "37", "40", "45", "47", "48", "51", "54"), "South",
    st %in% c("04", "06", "08", "16", "30", "32", "35", "41", "49", "53", "56"), "West",
    default = NA_character_
  )
}
std_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  fifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x)
}

hazards <- c(
  heat = "days_heat_eh_paper",
  smoke = "days_smoke_gt0",
  ozone = "days_ozone_ge140_ugm3",
  burn = "days_wildfire_burn_any",
  storm = "days_tc_storm_or_hurricane",
  at2 = "primary_days_atleast_2_hazards",
  at3 = "primary_days_atleast_3_hazards"
)

# ------------------------------------------------------------
# 1) District-year panel
# ------------------------------------------------------------
panel_file <- file.path(final, "district_year_final_analytic_panel_directory_dcd.fst")
keep_cols <- c("join_id", "year", "district_name", "enrollment_total", "pct_hispanic", "pct_black",
               "pct_asian", "pct_aian", "pct_white", "nces_locale_group4", "est_population_5_17_poverty_pct",
               unname(hazards), "rev_total_pp", "rev_local_pp", "rev_local_prop_tax_pp",
               "rev_state_pp", "rev_fed_pp", "dcd_fundinggap", "dcd_funding_gap_pct_predcost")
avail <- names(read_fst(panel_file, from = 1, to = 1))
dy <- as.data.table(read_fst(panel_file, columns = intersect(keep_cols, avail)))
# enrollment_total covers every year. The finance file's enrollment column stops in 2020.
if ("enrollment_total" %in% names(dy)) setnames(dy, "enrollment_total", "enrollment")
# Finance amounts in 2020 dollars (CPI-U, see R/00_config.R), matching the R/14 models.
if (FINANCE_DOLLARS == "2020") {
  for (v in intersect(c("rev_total_pp", "rev_local_pp", "rev_local_prop_tax_pp", "rev_state_pp", "rev_fed_pp", "dcd_fundinggap"), names(dy)))
    dy[, (v) := get(v) * to_2020_factor(year)]
}
setnames(dy, unname(hazards), names(hazards))
dy[, join_id := std_id(join_id)]
dy[, st := substr(join_id, 1, 2)]
dy <- dy[st %in% names(state_abb)]
dy[, `:=`(state = unname(state_abb[st]), region = region_of(st), year = as.integer(year))]
if ("nces_locale_group4" %in% names(dy)) {
  dy[, urbanicity := fcase(grepl("city", tolower(nces_locale_group4)), "City",
                           grepl("suburb", tolower(nces_locale_group4)), "Suburb",
                           grepl("town", tolower(nces_locale_group4)), "Town",
                           grepl("rural", tolower(nces_locale_group4)), "Rural",
                           default = NA_character_)]
  dy[, nces_locale_group4 := NULL]
}
dy[, composite := heat + smoke + ozone + burn + storm]
for (r in c("hispanic", "black", "asian", "aian", "white")) {
  v <- paste0("pct_", r)
  if (v %in% names(dy)) dy[get(v) > 1.5, (v) := get(v) / 100]
}
num_cols <- setdiff(names(dy)[vapply(dy, is.numeric, logical(1))], "year")
for (v in num_cols) set(dy, j = v, value = round(dy[[v]], 3))
write_fst(dy, file.path(app_dir, "district_year.fst"), compress = 100)

# ------------------------------------------------------------
# 2) Simplified district boundaries, one per district
# ------------------------------------------------------------
geo_file <- file.path(COEXP_DIR, "district_geometry_2023_with_hazard_summaries.gpkg")
lyr <- st_layers(geo_file)$name[1]
g <- st_read(geo_file, query = sprintf('SELECT join_id, geom FROM "%s"', lyr), quiet = TRUE)
g$join_id <- std_id(g$join_id)
g <- g[!duplicated(g$join_id) & g$join_id %in% dy$join_id, ]
g <- st_make_valid(st_transform(g, 4326))
# The national file is too large for mapshaper's JavaScript engine in one piece,
# so it is simplified one state at a time.
g$st <- substr(g$join_id, 1, 2)
g <- do.call(rbind, lapply(split(g, g$st), function(x) ms_simplify(x, keep = keep_share, keep_shapes = TRUE)))
g$st <- NULL
g <- st_make_valid(g)
g <- st_cast(g, "MULTIPOLYGON")
names_latest <- dy[order(-year), .(district_name = district_name[1], state = state[1]), by = join_id]
g <- merge(g, names_latest, by = "join_id", all.x = TRUE)
saveRDS(g, file.path(app_dir, "districts.rds"), compress = "xz")

# ------------------------------------------------------------
# 3) Trends
# ------------------------------------------------------------
hz <- c(names(hazards), "composite")
long <- melt(dy, id.vars = c("join_id", "year", "region", "urbanicity"), measure.vars = hz,
             variable.name = "hazard", value.name = "days")
trend_nat <- long[, .(mean_days = mean(days, na.rm = TRUE), pct_any = 100 * mean(days > 0, na.rm = TRUE)), by = .(hazard, year)]
trend_reg <- long[!is.na(region), .(mean_days = mean(days, na.rm = TRUE)), by = .(hazard, year, group = region)]
trend_urb <- long[!is.na(urbanicity), .(mean_days = mean(days, na.rm = TRUE)), by = .(hazard, year, group = urbanicity)]
saveRDS(list(
  national = trend_nat, region = trend_reg, urbanicity = trend_urb,
  fe_trends = fread(file.path(res_final, "updated_results_exposure_trends", "Table_S4_panel_FE_annual_trends.csv")),
  obs_exp = fread(file.path(rev_dir, "D_observed_vs_expected_coexposure.csv")),
  obs_exp_pairs = fread(file.path(rev_dir, "D_observed_vs_expected_pairs.csv")),
  # Slopes over several year windows, from R/18_trend_windows.R
  windows = add_state_clusters(fread(here::here("output", "revision", "trend_window_sensitivity.csv")), "trend_window_sensitivity.csv",
                               "slope_days_per_year", "std_error", "p_value", list("window"))
), file.path(app_dir, "trends.rds"))

# ------------------------------------------------------------
# 4) Disparities
# ------------------------------------------------------------
race_b <- fread(file.path(rev_dir, "B_bh_qvalues_race.csv"))
race_s <- fread(file.path(rev_dir, "B_bh_qvalues_race_strat.csv"))
efg    <- fread(file.path(rev_dir, "EFG_race_model_robustness_long.csv"))
# Public labels without the internal table letters (E, F, G).
efg[, spec := sub("^[EFG]: ", "", spec)]
race_b <- add_state_clusters(race_b, "B_bh_qvalues_race.csv", "estimate", "std_error", "p_value", list(c("n_obs", "spec"), "spec"))
race_s <- add_state_clusters(race_s, "B_bh_qvalues_race_strat.csv", "estimate", "std_error", "p_value", list(c("n_obs", "group_value"), "group_value"))
efg    <- add_state_clusters(efg, "EFG_race_model_robustness_long.csv", "estimate", "se", "p", list(c("n_obs", "spec"), "spec"))
saveRDS(list(race = race_b, strat = race_s, robust = efg), file.path(app_dir, "disparities.rds"))

# ------------------------------------------------------------
# 5) Finance
# ------------------------------------------------------------
fin_dir <- file.path(res_final, "national_finance_heterogeneity_analysis_UPDATED", "tables")
dcd_long <- file.path(fin_dir, "Table_National_DCD_adequacy_hazard_models_long.csv")
dcd_race <- file.path(fin_dir, "Table_National_DCD_adequacy_race_interactions_long.csv")

# Revenue composition by quartile of each district's average exposure over the analysis window.
avg <- dy[year %in% ANALYSIS_YEARS, lapply(.SD, mean, na.rm = TRUE), by = join_id, .SDcols = hz]
q_long <- melt(avg, id.vars = "join_id", variable.name = "hazard", value.name = "avg_days")
# Districts without data for a hazard (no heat baseline) stay out of the exposure groups.
q_long <- q_long[is.finite(avg_days)]
q_long[, quartile := {
  br <- unique(quantile(avg_days, seq(0, 1, 0.25), na.rm = TRUE))
  if (length(br) < 5) {
    # Many zeros: zero exposure versus thirds of the exposed districts.
    pos <- avg_days > 0
    b2 <- unique(quantile(avg_days[pos], c(0, 1/3, 2/3, 1), na.rm = TRUE))
    fifelse(avg_days == 0, "None", paste0("Exposed group ", findInterval(avg_days, b2, rightmost.closed = TRUE)))
  } else paste0("Q", findInterval(avg_days, br, rightmost.closed = TRUE))
}, by = hazard]
fin_vars <- intersect(c("rev_total_pp", "rev_local_pp", "rev_local_prop_tax_pp", "rev_state_pp", "rev_fed_pp", "dcd_fundinggap"), names(dy))
fin_panel <- merge(dy[, c("join_id", "year", fin_vars), with = FALSE], q_long[, .(join_id, hazard, quartile)],
                   by = "join_id", allow.cartesian = TRUE)
explorer <- fin_panel[, lapply(.SD, median, na.rm = TRUE), by = .(hazard, quartile, year), .SDcols = fin_vars]

saveRDS(list(
  national = add_state_clusters(fread(file.path(rev_dir, "B_bh_qvalues_fin.csv")), "B_bh_qvalues_fin.csv",
                                "estimate", "se", "p", list(c("n_obs", "outcome"), "outcome")),
  race = fread(file.path(rev_dir, "B_bh_qvalues_fin_race.csv")),
  strat = add_state_clusters(fread(file.path(rev_dir, "B_bh_qvalues_fin_strat.csv")), "B_bh_qvalues_fin_strat.csv",
                             "estimate", "se", "p", list(c("n_obs", "strata_value"), c("outcome", "strata_value"))),
  dcd = if (file.exists(dcd_long)) add_state_clusters(fread(dcd_long), basename(dcd_long), "estimate", "se", "p", list("n_obs", "outcome")) else data.table(),
  dcd_race = if (file.exists(dcd_race)) fread(dcd_race) else data.table(),
  explorer = explorer
), file.path(app_dir, "finance.rds"))

# ------------------------------------------------------------
# 6) State case studies
# ------------------------------------------------------------
# Colorado is the paper's only state case study (Maryland and Florida were dropped).
st_dirs <- c(CO = "colorado_infrastructure_case_study_FINAL")
rd <- function(...) { p <- file.path(...); if (file.exists(p)) fread(p) else data.table() }
states <- lapply(names(st_dirs), function(s) {
  t <- file.path(res_final, st_dirs[[s]], "tables")
  out <- list(
    data = rd(t, paste0(s, "_state_case_study_analysis_dataset.csv")),
    models = rd(t, paste0(s, "_adjusted_hazard_facility_models_full.csv"))
  )
  if (nrow(out$data)) out$data[, join_id := std_id(join_id)]
  if (s == "CO") {
    out$hvac <- rd(t, "CO_hvac_analysis_dataset.csv")
    if (nrow(out$hvac)) out$hvac[, join_id := std_id(join_id)]
    out$hvac_models <- rd(t, "CO_hvac_hazard_models_full.csv")
    out$hvac_quartiles <- rd(t, "Table_CO_hvac_by_hazard_quartile.csv")
    # Statewide HVAC systems inventory (R/13d): campus shares by group only, never campus rows
    out$hvac_systems <- rd(file.path(t, "..", "hvac_systems", "tables"), "Table_CO_hvac_campus_summary_by_group.csv")
  }
  out
})
names(states) <- names(st_dirs)
# Model results and group summaries are safe to publish. The district-level facility
# measures come from state files whose reuse terms we have not confirmed (Colorado's came
# by email from CDE), so they go in a separate file that stays out of the public repository
# until those terms are clear. The app draws the state maps only when that file is present.
states_models <- lapply(states, function(x) x[intersect(names(x), c("models", "hvac_models", "hvac_quartiles", "hvac_systems"))])
states_maps   <- lapply(states, function(x) x[intersect(names(x), c("data", "hvac"))])
saveRDS(states_models, file.path(app_dir, "states_models.rds"))
saveRDS(states_maps, file.path(app_dir, "states_maps.rds"))
if (file.exists(file.path(app_dir, "states.rds"))) file.remove(file.path(app_dir, "states.rds"))

# The public district-year file leaves out the District Cost Database columns. Readers can
# get those directly from schoolfinancedata.org. The app's finance explorer uses only the
# group medians computed above.
dy_public <- dy[, setdiff(names(dy), grep("^dcd_", names(dy), value = TRUE)), with = FALSE]
write_fst(dy_public, file.path(app_dir, "district_year.fst"), compress = 100)

# ------------------------------------------------------------
# 7) Data dictionary for the downloadable district-year file
# ------------------------------------------------------------
dict <- data.table(
  column = c("join_id", "district_name", "state", "st", "region", "urbanicity", "year", "enrollment",
             "pct_hispanic", "pct_black", "pct_asian", "pct_aian", "pct_white", "est_population_5_17_poverty_pct",
             "heat", "smoke", "ozone", "burn", "storm", "at2", "at3", "composite",
             "rev_total_pp", "rev_local_pp", "rev_local_prop_tax_pp", "rev_state_pp", "rev_fed_pp"),
  description = c(
    "NCES local education agency ID (7 digits)", "District name", "State postal code", "State FIPS code",
    "Census region", "NCES locale group (City, Suburb, Town, Rural)", "Calendar year", "Total enrollment reported by the district",
    "Share of students with a reported race who are Hispanic", "Share of students with a reported race who are Black", "Share of students with a reported race who are Asian",
    "Share of students with a reported race who are American Indian or Alaska Native", "Share of students with a reported race who are White",
    "Share of children aged 5-17 living in poverty",
    "Extreme heat days: district daily maximum temperature (PRISM 800 m, area-weighted mean over the district) at or above both 90 F and the district's own 95th percentile for May-September 2010-2014. Missing for districts with no 2010-2014 record",
    "Wildfire smoke days: smoke PM2.5 above 0 in the 10 km grid cell that contains the district's centroid",
    "Ozone days: district mean maximum daily 8-hour ozone at or above 70 ppb (Liu et al.)",
    "Wildfire burn days: days the district overlaps an active wildfire burn zone",
    "Cyclone-associated strong-wind days: dates (the district's own clock time) when the modelled wind of a tracked cyclone reached 18 m/s at an hourly time point in some part of the district while the storm's recorded maximum was also at least 18 m/s in that hour. Post-tropical stages count",
    "Days with two or more of the five hazards", "Days with three or more of the five hazards",
    "Sum of the five hazards' days (a day with two hazards counts twice)",
    "Total revenue per pupil", "Local revenue per pupil", "Local property tax revenue per pupil",
    "State revenue per pupil", "Federal revenue per pupil"),
  units = c("", "", "", "", "", "", "", "students", "proportion (0-1)", "proportion (0-1)", "proportion (0-1)",
            "proportion (0-1)", "proportion (0-1)", "proportion (0-1)", rep("days per year", 8), rep(paste0("US ", DOLLAR_LABEL, " (CPI-U)"), 5)),
  source = c(rep("NCES EDGE boundaries and Common Core of Data, via the Urban Institute Education Data Portal (ODC-By 1.0)", 2),
             rep("Derived from the NCES district ID", 3), "NCES locale codes", "", "Common Core of Data, via the Urban Institute Education Data Portal (ODC-By 1.0)",
             rep("Common Core of Data enrollment by race, via the Urban Institute Education Data Portal (ODC-By 1.0)", 5),
             "Census SAIPE, via the Urban Institute Education Data Portal (ODC-By 1.0)",
             "PRISM Climate Group, Oregon State University (free reproduction with attribution)",
             "Childs et al. (2022, 2025), version 2.0 beta from the Stanford ECHO Lab (the earlier version is on Harvard Dataverse, CC BY-SA 4.0)", "Liu et al. (2026), Yale Dataverse (CC BY 4.0)",
             "Wilner et al. (2025), Harvard Dataverse (CC0 1.0)", "IBTrACS, NOAA NCEI (open access), with StormR wind fields",
             rep("Computed from the five hazards above", 3),
             rep("Common Core of Data finance (F-33), via the Urban Institute Education Data Portal (ODC-By 1.0)", 5))
)
stopifnot(all(dict$column %in% names(dy_public)))
fwrite(dict, file.path(app_dir, "data_dictionary.csv"))

# ------------------------------------------------------------
# Ozone products compared (app page "Ozone data")
# ------------------------------------------------------------
# Three ozone measures: Liu et al. district mean (main), Liu et al. highest cell and Wang et al.
# district mean (sensitivities). Each has its own coexposure folder from step 08.
oz_dirs <- c(liu = "coexposure_outputs_liu", liumax = "coexposure_outputs_liumax", wang = "coexposure_outputs_wang137")
oz_dy <- Reduce(function(a, b) merge(a, b, by = c("join_id", "year"), all = TRUE), lapply(names(oz_dirs), function(k) {
  f <- file.path(DERIVED_DIR, oz_dirs[[k]], "district_year_hazard_combo_counts_2010_2023.fst")
  x <- as.data.table(read_fst(f, columns = c("join_id", "year", "days_ozone_ge140_ugm3")))
  x[, join_id := std_id(join_id)]
  setnames(x, "days_ozone_ge140_ugm3", k)[]
}))
oz_dy[!year %in% OZONE_YEARS, wang := NA_real_]   # Wang covers 2013-2022 only
oz_dy <- oz_dy[join_id %in% dy_public$join_id & year %in% 2010:2023]

oz_yearly <- melt(oz_dy, id.vars = c("join_id", "year"), variable.name = "product", value.name = "days")[
  !is.na(days), .(mean_days = mean(days), pct_any = 100 * mean(days > 0)), by = .(product, year)]

qa_dir <- here::here("output", "qa", "ozone_units_check")
race_long  <- fread(file.path(rev_dir, "A_ozone_sensitivity_race_long.csv"))
trend_long <- fread(file.path(rev_dir, "A_ozone_sensitivity_trends_long.csv"))
variant_key <- c("Liu, district mean, >=70 ppb" = "liu", "Liu, highest cell, >=70 ppb" = "liumax",
                 "Wang, district mean, >=137.2 ug/m3" = "wang")
# q-values: Benjamini-Hochberg within each product's family of race models and of trend models
race_long[, q := p.adjust(p, "BH"), by = variant]
trend_long[, q := p.adjust(p, "BH"), by = variant]
coef_race <- race_long[outcome == "Ozone >=70 ppb" & term %in% c("race_hispanic", "race_black"),
  .(product = variant_key[variant], label = fifelse(term == "race_hispanic",
      "Hispanic share and ozone days (0 to 100%)", "Black share and ozone days (0 to 100%)"),
    estimate, se, p, q, years = "2013-2022")]
coef_trend <- trend_long[outcome == "Ozone >=70 ppb", .(product = variant_key[variant],
  label = "Yearly change in ozone days", estimate, se, p, q, years = "2013-2022")]
coef_fin <- rbindlist(lapply(names(oz_dirs), function(k) {
  f <- file.path(DERIVED_DIR, oz_dirs[[k]], "final_analytic_panel", "national_finance_heterogeneity_analysis_UPDATED",
                 "tables", "Table_National_finance_hazard_models_long.csv")
  x <- fread(f)[, q := p.adjust(p, "BH")]
  x[hazard == "days_ozone_ge140_ugm3" & outcome %in% c("rev_local_pp", "rev_state_pp"),
    .(product = k, label = fifelse(outcome == "rev_local_pp", paste0("Local revenue per pupil (", DOLLAR_LABEL, ") per ozone day"),
                                   paste0("State revenue per pupil (", DOLLAR_LABEL, ") per ozone day")),
      estimate, se, p, q, years = if (k == "wang") "2013-2020" else "2010-2020")]
}))
# The app compares both products with monitors at the site's own threshold, at or above 70 ppb
oz_monitor <- fread(file.path(qa_dir, "3_aqs_daily_agreement.csv"))
if (!all(c("n_monitor_days_ge70", "hit_rate_wang_ge70", "hit_rate_liu_ge70") %in% names(oz_monitor)))
  stop("3_aqs_daily_agreement.csv has no columns for monitor days at or above 70 ppb. Rerun R/qa_ozone_units.R with QA_PARTS=3.")
saveRDS(list(
  district_year = oz_dy,
  yearly = oz_yearly,
  monitor = oz_monitor,
  monitor_days = fread(file.path(qa_dir, "3_aqs_exceedance_days_per_monitor.csv")),
  coefs = add_state_clusters(rbind(coef_race, coef_trend, coef_fin), "ozone coefs", "estimate", "se", "p", list("label"))
), file.path(app_dir, "ozone.rds"), compress = "xz")

# ------------------------------------------------------------
# Smoke products compared (app page "Smoke data"), from R/03c, R/03e and R/15d
# ------------------------------------------------------------
sm_dir <- file.path(OUTPUT_DIR, "revision", "smoke_alt_comparison")
if (file.exists(file.path(sm_dir, "models_long.csv"))) {
  sm_dy <- as.data.table(read_fst(file.path(sm_dir, "district_year_smoke_products.fst")))
  sm_dy[, join_id := std_id(join_id)]
  sm_dy <- sm_dy[join_id %in% dy_public$join_id & year %in% 2010:2023]
  sm_models <- fread(file.path(sm_dir, "models_long.csv"))
  keep_terms <- c(year_centered = "Yearly change", race_hispanic = "Hispanic share (0 to 100%)", race_black = "Black share (0 to 100%)")
  keep_out <- c(days_smoke_gt5 = "smoke days above 5 ug/m3", mean_smoke_pm = "annual mean smoke PM2.5 (ug/m3)",
                days_plume_medium_heavy = "days under a medium or heavy HMS plume", days_2plus = "days with 2+ hazards")
  sm_coefs <- sm_models[window == "2010-2018" & term %in% names(keep_terms) & outcome %in% names(keep_out)]
  sm_coefs[outcome == "days_plume_medium_heavy", product := "hms"]
  sm_coefs <- sm_coefs[, .(product, label = paste0(keep_terms[term], " and ", keep_out[outcome]), outcome, term,
                           estimate, se, p, q, years = window)]
  alloc_file <- file.path(OUTPUT_DIR, "revision", "smoke_allocation_check", "smoke_allocation_models_long.csv")
  st_file <- file.path(sm_dir, "station_validation_2020.csv")
  saveRDS(list(
    district_year = sm_dy,
    yearly = fread(file.path(sm_dir, "national_means_by_product_year.csv")),
    yearly_hms = fread(file.path(sm_dir, "national_means_hms_by_year.csv")),
    agreement = fread(file.path(sm_dir, "agreement_with_childs.csv")),
    coexposure = fread(file.path(sm_dir, "coexposure_means_by_product_year.csv")),
    station = if (file.exists(st_file)) fread(st_file) else data.table(),
    allocation = if (file.exists(alloc_file)) fread(alloc_file) else data.table(),
    coefs = add_state_clusters(sm_coefs, "smoke coefs", "estimate", "se", "p", list("label"))
  ), file.path(app_dir, "smoke.rds"), compress = "xz")
}

# ------------------------------------------------------------
# Daily total PM2.5 compared (app page "PM2.5 data"), from R/03f and R/15e
# ------------------------------------------------------------
pm_dir <- file.path(OUTPUT_DIR, "revision", "pm25_products")
if (file.exists(file.path(pm_dir, "models_long.csv"))) {
  pm_dy <- as.data.table(read_fst(file.path(pm_dir, "district_year_pm25_products.fst")))
  pm_dy[, join_id := std_id(join_id)]
  pm_dy <- pm_dy[join_id %in% dy_public$join_id]
  # NACR 1.0 stays off the public site entirely until its license terms are clear (the provider
  # README says CC BY-SA 4.0, research use only), so every table below drops it.
  pm_dy <- pm_dy[, !grepl("_nacr$", names(pm_dy)), with = FALSE]
  no_nacr <- function(d) { for (cc in intersect(c("product", "product_a", "product_b"), names(d))) d <- d[get(cc) != "nacr"]; d }
  pm_models <- fread(file.path(pm_dir, "models_long.csv"))
  keep_terms <- c(year_centered = "Yearly change", race_hispanic = "Hispanic share (0 to 100%)", race_black = "Black share (0 to 100%)")
  keep_out <- c(days_pm25_gt35 = "days above 35 ug/m3", days_pm25_gt15 = "days above 15 ug/m3")
  # One "measure" per product and district value (district average or highest cell), as on the ozone page
  pm_coefs <- pm_models[years == "2010-2020" & term %in% names(keep_terms) & sub("_max$", "", outcome) %in% names(keep_out)]
  pm_coefs[, `:=`(measure = paste0(product, fifelse(grepl("_max$", outcome), "max", "")), base = sub("_max$", "", outcome))]
  pm_coefs <- pm_coefs[, .(product, measure, label = paste0(keep_terms[term], " and ", keep_out[base]), outcome, term, estimate, se, p, q, years)]
  pm_mvm <- file.path(pm_dir, "district_mean_vs_highest_cell.csv")
  saveRDS(list(
    district_year = pm_dy,
    yearly = no_nacr(fread(file.path(pm_dir, "national_means_by_product_year.csv"))),
    overall = no_nacr(fread(file.path(pm_dir, "national_means_by_product.csv"))),
    agreement = no_nacr(fread(file.path(pm_dir, "agreement_between_products_2010_2020.csv"))),
    mean_vs_max = if (file.exists(pm_mvm)) no_nacr(fread(pm_mvm)) else data.table(),
    monitor = no_nacr(fread(file.path(pm_dir, "aqs_monitor_check.csv"))),
    coefs = add_state_clusters(no_nacr(pm_coefs), "PM2.5 coefs", "estimate", "se", "p", list("label"))
  ), file.path(app_dir, "pm25.rds"), compress = "xz")
}

sizes <- file.info(list.files(app_dir, full.names = TRUE))
print(data.table(file = basename(rownames(sizes)), MB = round(sizes$size / 1e6, 2)))
cat("Total MB:", round(sum(sizes$size) / 1e6, 1), "\n")
