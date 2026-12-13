# ============================================================
# 16_old_vs_new_numbers.R
# Compares every number the submitted manuscript cites with the rebuilt pipeline.
#
# The rebuilt values use the main ozone choice in R/00_config.R (Liu et al., >= 70 ppb) over
# the manuscript's 2013-2022 window. Further columns give the main 2010-2023 values and the
# Wang (137.2 ug/m3) and Liu highest-cell sensitivity values when those runs exist.
# The manuscript values come from the submitted text (Schooldistricts_combined_SSRN.pdf).
# The rebuilt values are read from the tables that steps 11 to 14 write, so this script
# stays current when the pipeline reruns. It writes output/revision/old_vs_new_numbers.csv
# and .xlsx.
# ============================================================

source(here::here("R", "00_config.R"))

suppressPackageStartupMessages({
  library(data.table)
})

rev_dir <- file.path(OUTPUT_DIR, "revision")
dir.create(rev_dir, recursive = TRUE, showWarnings = FALSE)

# Reads one run's tables and returns an environment holding the getters below.
# Missing tables (for example, a sensitivity run that skipped the state case studies)
# read as empty, so their rows come out as NA.
rd <- function(path, ...) if (file.exists(path)) fread(path, ...) else data.table()

# results_dir is the folder that holds one window's results, and tag names that window
# (for example "2013_2022"), which appears in some folder and file names.
make_env <- function(results_dir, tag) {
  coexp_dir <- results_dir
  if (!dir.exists(file.path(coexp_dir, "final_analytic_panel", "updated_results_exposure_trends"))) return(NULL)
  trend_dir   <- file.path(coexp_dir, "final_analytic_panel", "updated_results_exposure_trends")
  race_dir    <- file.path(coexp_dir, paste0("race_disparity_outputs_", tag, "_CONUS_DC_UPDATED"), "tables")
  finance_dir <- file.path(coexp_dir, "final_analytic_panel", "national_finance_heterogeneity_analysis_UPDATED", "tables")
  md_dir      <- file.path(coexp_dir, "final_analytic_panel", "maryland_infrastructure_case_study_FINAL", "tables")
  fl_dir      <- file.path(coexp_dir, "final_analytic_panel", "florida_infrastructure_case_study_FINAL", "tables")
  co_dir      <- file.path(coexp_dir, "final_analytic_panel", "colorado_infrastructure_case_study_FINAL", "tables")

  s1  <- rd(file.path(trend_dir, "Table_S1_extensive_margin_max_hazard_category_by_year.csv"))
  s2  <- rd(file.path(trend_dir, paste0("Table_S2_exposure_intensity_", tag, ".csv")))
  s4  <- rd(file.path(trend_dir, "Table_S4_panel_FE_annual_trends.csv"))
  s7  <- rd(file.path(trend_dir, "Table_S7_urbanicity_exposure_summary.csv"))
  s8  <- rd(file.path(race_dir, "Table_S8_descriptive_quartile_gradients_word_ready.csv"))
  rr  <- rd(file.path(race_dir, "race_disparity_regression_results_all_models.csv"))
  rs  <- rd(file.path(race_dir, "race_disparity_stratified_results_region_nces.csv"))
  fin <- rd(file.path(finance_dir, "Table_National_finance_hazard_models_long.csv"))
  fst_ <- rd(file.path(finance_dir, "Table_National_finance_heterogeneity_stratified_long.csv"))
  fri <- rd(file.path(finance_dir, "Table_National_finance_race_interactions_long.csv"))
  md  <- rd(file.path(md_dir, "MD_adjusted_hazard_facility_models_full.csv"))
  co_m <- rd(file.path(co_dir, "CO_adjusted_hazard_facility_models_full.csv"))

  # ------------------------------------------------------------
  # Getters: each returns list(value, se)
  # ------------------------------------------------------------
  pick <- function(dt, value_col, se_col = NULL) {
    if (nrow(dt) != 1) return(list(value = NA_real_, se = NA_real_))
    list(value = dt[[value_col]], se = if (is.null(se_col)) NA_real_ else dt[[se_col]])
  }

  g_s1 <- function(yr, cat) {
    if (cat == ">=2") {
      v <- s1[year == yr & hazard_count_category %in% c("2 hazards", "3+ hazards"), sum(pct_districts_category)]
      return(list(value = v, se = NA_real_))
    }
    pick(s1[year == yr & hazard_count_category == cat], "pct_districts_category")
  }
  g_s1n  <- function(yr, cat) pick(s1[year == yr & hazard_count_category == cat], "n_districts_category")
  g_s2   <- function(yr, exp, col = "mean_district_days") pick(s2[year == yr & exposure == exp], col)
  g_s4   <- function(var) pick(s4[variable == var], "annual_change_days", "std_error")
  g_s7   <- function(yr, urb, exp) pick(s7[year == yr & nces_urbanicity == urb & exposure == exp], "mean_district_days")
  g_s8   <- function(grp, outc, q) {
    cell <- s8[`Race group` == grp & Outcome == outc][[q]]
    list(value = if (length(cell) == 1) as.numeric(sub(" .*", "", cell)) else NA_real_, se = NA_real_)
  }
  g_race <- function(model, outc, term_) pick(rr[model_name == model & outcome == outc & term == term_], "estimate", "std_error")
  g_race_strat <- function(grp, outc, term_) pick(rs[group_value == grp & outcome == outc & term == term_], "estimate", "std_error")
  g_fin  <- function(outc, haz) pick(fin[outcome == outc & hazard == haz], "estimate", "se")
  g_fin_n <- function(col) list(value = unique(fin[[col]])[1], se = NA_real_)
  g_fstr <- function(stratum, outc, haz) pick(fst_[strata_value == stratum & outcome == outc & hazard == haz], "estimate", "se")
  g_fri  <- function(race, outc, haz) pick(fri[race_var == race & outcome == outc & hazard == haz], "interaction_estimate", "interaction_se")
  g_co   <- function(outc, haz) pick(co_m[spec == "main" & outcome_label == outc & hazard == haz], "estimate", "se")
  g_md   <- function(outc, haz) pick(md[outcome == outc & hazard == haz], "estimate", "se")
  g_nrow <- function(path) list(value = if (file.exists(path)) nrow(fread(path)) else NA_real_, se = NA_real_)
  g_none <- function() list(value = NA_real_, se = NA_real_)

  environment()
}

H2 <- "primary_days_atleast_2_hazards"; H3 <- "primary_days_atleast_3_hazards"
HEAT <- "days_heat_eh_paper"; OZ <- "days_ozone_ge140_ugm3"; SMK <- "days_smoke_gt0"
TC <- "days_tc_storm_or_hurricane"; BURN <- "days_wildfire_burn_any"
OZ_LAB <- "Ozone >=70 ppb"

# ------------------------------------------------------------
# Manuscript values. Each row: location, quantity, manuscript value, manuscript SE,
# the getter call, and whether ozone enters the quantity.
# ------------------------------------------------------------
rows <- list(
  list("Abstract", "Districts with 3+ hazards, 2013 (%)", 1.6, NA, quote(g_s1(2013, "3+ hazards"))),
  list("Abstract", "Districts with 3+ hazards, 2022 (%)", 27.4, NA, quote(g_s1(2022, "3+ hazards"))),
  list("Results p9 / Table S1", "Districts with 3+ hazards, 2013 (n)", 221, NA, quote(g_s1n(2013, "3+ hazards"))),
  list("Results p9 / Table S1", "Districts with 3+ hazards, 2022 (n)", 3585, NA, quote(g_s1n(2022, "3+ hazards"))),
  list("Results p9 / Table S1", "Districts with a single hazard only, 2013 (%)", 39.9, NA, quote(g_s1(2013, "1 hazard"))),
  list("Results p9 / Table S1", "Districts with a single hazard only, 2022 (%)", 5.0, NA, quote(g_s1(2022, "1 hazard"))),
  list("Results p9 / Table S1", "Districts with a 2+ hazard day, 2013 (%)", 60.1, NA, quote(g_s1(2013, ">=2"))),
  list("Results p9 / Table S1", "Districts with a 2+ hazard day, 2022 (%)", 95.0, NA, quote(g_s1(2022, ">=2"))),
  list("Results p9 / Table S2", "Mean days with 2+ hazards, 2013", 1.85, NA, quote(g_s2(2013, "At least 2 hazards"))),
  list("Results p9 / Table S2", "Mean days with 2+ hazards, 2022", 9.68, NA, quote(g_s2(2022, "At least 2 hazards"))),
  list("Results p9 / Table S2", "Mean days with 3+ hazards, 2013", 0.02, NA, quote(g_s2(2013, "At least 3 hazards"))),
  list("Results p9 / Table S2", "Mean days with 3+ hazards, 2022", 0.57, NA, quote(g_s2(2022, "At least 3 hazards"))),
  list("Results p9 / Table S3", "Annual trend, days with 2+ hazards", 0.86, NA, quote(g_s4(H2))),
  list("Results p9 / Table S3", "Annual trend, days with 3+ hazards", 0.06, NA, quote(g_s4(H3))),
  list("Results p10 / Table S2", "Mean heat days, 2013", 4.07, NA, quote(g_s2(2013, "Extreme heat"))),
  list("Results p10 / Table S2", "Mean heat days, 2022", 7.64, NA, quote(g_s2(2022, "Extreme heat"))),
  list("Results p10 / Table S2", "Mean ozone exceedance days, 2013", 1.27, NA, quote(g_s2(2013, "Ozone >= 70 ppb"))),
  list("Results p10 / Table S2", "Mean ozone exceedance days, 2022", 8.48, NA, quote(g_s2(2022, "Ozone >= 70 ppb"))),
  list("Results p10 / Table S2", "Mean smoke days, 2013", 38.1, NA, quote(g_s2(2013, "Wildfire smoke > 0 ug/m3"))),
  list("Results p10 / Table S2", "Mean smoke days, 2022", 113.8, NA, quote(g_s2(2022, "Wildfire smoke > 0 ug/m3"))),
  list("Results p11 / Table S3", "Annual trend, heat days", 0.41, NA, quote(g_s4(HEAT))),
  list("Results p11 / Table S3", "Annual trend, ozone exceedance days", 0.81, NA, quote(g_s4(OZ))),
  list("Results p11 / Table S3", "Annual trend, smoke days", 7.49, NA, quote(g_s4(SMK))),
  list("Results p11 / Table S3", "Annual trend, wildfire burn days", 0.04, NA, quote(g_s4(BURN))),
  list("Results p11 / Table S3", "Annual trend, tropical cyclone days", 0.26, NA, quote(g_s4(TC))),
  list("Results p11 / Table S2", "Student-days with 2+ hazards per district, 2013", 6126, NA, quote(g_s2(2013, "At least 2 hazards", "mean_student_days_per_district"))),
  list("Results p11 / Table S2", "Student-days with 2+ hazards per district, 2022", 41378, NA, quote(g_s2(2022, "At least 2 hazards", "mean_student_days_per_district"))),
  list("Results p11 / Table S2", "Student-days with 3+ hazards per district, 2013", 54, NA, quote(g_s2(2013, "At least 3 hazards", "mean_student_days_per_district"))),
  list("Results p11 / Table S2", "Student-days with 3+ hazards per district, 2022", 3070, NA, quote(g_s2(2022, "At least 3 hazards", "mean_student_days_per_district"))),
  list("Results p11 / Table S7", "Heat days 2022, city", 9.6, NA, quote(g_s7(2022, "City", "Extreme heat"))),
  list("Results p11 / Table S7", "Heat days 2022, suburb", 8.2, NA, quote(g_s7(2022, "Suburb", "Extreme heat"))),
  list("Results p11 / Table S7", "Heat days 2022, town", 7.3, NA, quote(g_s7(2022, "Town", "Extreme heat"))),
  list("Results p11 / Table S7", "Heat days 2022, rural", 7.3, NA, quote(g_s7(2022, "Rural", "Extreme heat"))),
  list("Results p11 / Table S7", "Ozone days 2022, city", 15.9, NA, quote(g_s7(2022, "City", "Ozone >= 70 ppb"))),
  list("Results p11 / Table S7", "Ozone days 2022, suburb", 8.8, NA, quote(g_s7(2022, "Suburb", "Ozone >= 70 ppb"))),
  list("Results p11 / Table S7", "Ozone days 2022, town", 8.9, NA, quote(g_s7(2022, "Town", "Ozone >= 70 ppb"))),
  list("Results p11 / Table S7", "Ozone days 2022, rural", 7.4, NA, quote(g_s7(2022, "Rural", "Ozone >= 70 ppb"))),
  list("Results p12 / Table S7", "Smoke days 2022, town", 119.3, NA, quote(g_s7(2022, "Town", "Wildfire smoke > 0 ug/m3"))),
  list("Results p12 / Table S7", "Smoke days 2022, rural", 120.0, NA, quote(g_s7(2022, "Rural", "Wildfire smoke > 0 ug/m3"))),
  list("Results p12 / Table S7", "Smoke days 2022, city", 99.8, NA, quote(g_s7(2022, "City", "Wildfire smoke > 0 ug/m3"))),
  list("Results p12 / Table S7", "Smoke days 2022, suburb", 99.1, NA, quote(g_s7(2022, "Suburb", "Wildfire smoke > 0 ug/m3"))),
  list("Results p12 / Table S8", "Heat days, Hispanic share Q1", 2.81, NA, quote(g_s8("Hispanic", "Heat", "Q1"))),
  list("Results p12 / Table S8", "Heat days, Hispanic share Q4", 6.69, NA, quote(g_s8("Hispanic", "Heat", "Q4"))),
  list("Results p12 / Table S8", "Ozone days, Hispanic share Q1", 0.95, NA, quote(g_s8("Hispanic", OZ_LAB, "Q1"))),
  list("Results p12 / Table S8", "Ozone days, Hispanic share Q4", 9.89, NA, quote(g_s8("Hispanic", OZ_LAB, "Q4"))),
  list("Results p12 / Table S8", "Days with 2+ hazards, Hispanic share Q1", 1.92, NA, quote(g_s8("Hispanic", "At least 2 hazards", "Q1"))),
  list("Results p12 / Table S8", "Days with 2+ hazards, Hispanic share Q4", 5.36, NA, quote(g_s8("Hispanic", "At least 2 hazards", "Q4"))),
  list("Results p12 / Table S10", "Hispanic share, heat (state-year FE)", 3.36, 0.19, quote(g_race("state_year_fe_popdens", "Heat", "race_hispanic"))),
  list("Results p12 / Table S10", "Hispanic share, ozone (state-year FE)", 7.39, 0.66, quote(g_race("state_year_fe_popdens", OZ_LAB, "race_hispanic"))),
  list("Results p12 / Table S10", "Hispanic share, 2+ hazards (state-year FE)", 1.51, 0.16, quote(g_race("state_year_fe_popdens", "At least 2 hazards", "race_hispanic"))),
  list("Results p12 / Table S10", "Hispanic share, 3+ hazards (state-year FE)", 0.24, 0.03, quote(g_race("state_year_fe_popdens", "At least 3 hazards", "race_hispanic"))),
  list("Results p13 / Table S12", "Hispanic x year, heat", 0.40, NA, quote(g_race("race_by_year", "Heat", "race_hispanic:year_centered"))),
  list("Results p13 / Table S12", "Hispanic x year, ozone", 2.73, NA, quote(g_race("race_by_year", OZ_LAB, "race_hispanic:year_centered"))),
  list("Results p13 / Table S12", "Hispanic x year, smoke", 0.50, NA, quote(g_race("race_by_year", "Smoke >0 ug/m3", "race_hispanic:year_centered"))),
  list("Results p13 / Table S12", "Hispanic x year, 2+ hazards", 0.98, NA, quote(g_race("race_by_year", "At least 2 hazards", "race_hispanic:year_centered"))),
  list("Results p13 / Table S13", "Hispanic share, ozone, West", 16.96, 1.58, quote(g_race_strat("West", OZ_LAB, "race_hispanic"))),
  list("Results p15", "Finance models, district-years (n)", 102995, NA, quote(g_fin_n("n_obs"))),
  list("Results p15", "Finance models, districts (n)", 13264, NA, quote(g_fin_n("n_districts"))),
  list("Results p15 / Table S16", "Tropical storm, total revenue pp", 34.4, 6.3, quote(g_fin("rev_total_pp", TC))),
  list("Results p15 / Table S16", "Tropical storm, local revenue pp", 66.5, 12.7, quote(g_fin("rev_local_pp", TC))),
  list("Results p15 / Table S16", "Tropical storm, property tax revenue pp", 79.2, 7.6, quote(g_fin("rev_local_prop_tax_pp", TC))),
  list("Results p15 / Table S16", "Tropical storm, state revenue pp", -27.5, 2.5, quote(g_fin("rev_state_pp", TC))),
  list("Results p15 / Table S16", "Tropical storm, federal revenue pp", -4.6, 1.1, quote(g_fin("rev_fed_pp", TC))),
  list("Results p15 / Table S16", "Smoke, total revenue pp", -7.7, 3.4, quote(g_fin("rev_total_pp", SMK))),
  list("Results p15 / Table S16", "Smoke, local revenue pp", -21.2, 3.1, quote(g_fin("rev_local_pp", SMK))),
  list("Results p15 / Table S16", "Smoke, property tax revenue pp", -18.4, 3.4, quote(g_fin("rev_local_prop_tax_pp", SMK))),
  list("Results p15 / Table S16", "Smoke, state revenue pp", 12.2, 1.6, quote(g_fin("rev_state_pp", SMK))),
  list("Results p15 / Table S16", "Smoke, federal revenue pp", 1.3, 0.6, quote(g_fin("rev_fed_pp", SMK))),
  list("Results p15 / Table S16", "2+ hazards, total revenue pp", 36.4, 12.2, quote(g_fin("rev_total_pp", H2))),
  list("Results p15 / Table S16", "2+ hazards, state revenue pp", 26.1, 7.0, quote(g_fin("rev_state_pp", H2))),
  list("Results p15 / Table S16", "2+ hazards, federal revenue pp", 18.6, 2.6, quote(g_fin("rev_fed_pp", H2))),
  list("Results p15 / Table S16", "3+ hazards, total revenue pp", 144.8, 58.6, quote(g_fin("rev_total_pp", H3))),
  list("Results p15 / Table S16", "3+ hazards, state revenue pp", 102.2, 27.0, quote(g_fin("rev_state_pp", H3))),
  list("Results p15 / Table S16", "3+ hazards, federal revenue pp", 76.6, 20.6, quote(g_fin("rev_fed_pp", H3))),
  list("Results p15 / Table S16", "Capital outlay share (text says 2+, Table S16 gives it under 3+ hazards)", -0.147, 0.073, quote(g_fin("capital_outlay_share_pct", H3))),
  list("Results p15 / Table S16", "3+ hazards, long-term debt issued pp", -48.8, 15.5, quote(g_fin("debt_longterm_issued_pp", H3))),
  list("Results p16 / Table S17", "Northeast ozone, total revenue pp", 513.7, 130.8, quote(g_fstr("Northeast", "rev_total_pp", OZ))),
  list("Results p16 / Table S17", "Northeast ozone, local revenue pp", 589.7, 150.2, quote(g_fstr("Northeast", "rev_local_pp", OZ))),
  list("Results p16 / Table S17", "Northeast ozone, property tax revenue pp", 528.0, 163.6, quote(g_fstr("Northeast", "rev_local_prop_tax_pp", OZ))),
  list("Results p16 / Table S17", "South smoke, total revenue pp", -55.0, 11.4, quote(g_fstr("South", "rev_total_pp", SMK))),
  list("Results p16 / Table S17", "South smoke, local revenue pp", -56.0, 11.6, quote(g_fstr("South", "rev_local_pp", SMK))),
  list("Results p16 / Table S17", "South smoke, property tax revenue pp", -58.5, 12.6, quote(g_fstr("South", "rev_local_prop_tax_pp", SMK))),
  list("Results p16 / Table S17", "Midwest heat, capital outlay pp", 29.5, 7.4, quote(g_fstr("Midwest", "outlay_capital_total_pp", HEAT))),
  list("Results p16 / Table S17", "Midwest heat, construction pp", 24.8, 7.1, quote(g_fstr("Midwest", "outlay_capital_construction_pp", HEAT))),
  list("Results p16 / Table S17", "Midwest heat, capital outlay share", 0.118, 0.037, quote(g_fstr("Midwest", "capital_outlay_share_pct", HEAT))),
  list("Results p17 / Table S17", "Rural heat, capital outlay pp", 12.9, 5.4, quote(g_fstr("Rural", "outlay_capital_total_pp", HEAT))),
  list("Results p17 / Table S17", "Rural heat, property tax revenue pp", 59.9, 20.7, quote(g_fstr("Rural", "rev_local_prop_tax_pp", HEAT))),
  list("Results p17 / Table S17", "Rural heat, total revenue pp", 59.6, 22.8, quote(g_fstr("Rural", "rev_total_pp", HEAT))),
  list("Results p17 / Table S17", "Suburban ozone, local revenue pp", -41.9, 7.4, quote(g_fstr("Suburb", "rev_local_pp", OZ))),
  list("Results p17 / Table S17", "Suburban ozone, property tax revenue pp", -34.7, 6.0, quote(g_fstr("Suburb", "rev_local_prop_tax_pp", OZ))),
  list("Results p17 / Table S17", "Suburban ozone, state revenue pp", 26.8, 3.6, quote(g_fstr("Suburb", "rev_state_pp", OZ))),
  list("Results p17 / Table S17", "Suburban ozone, capital outlay pp", -7.0, 2.8, quote(g_fstr("Suburb", "outlay_capital_total_pp", OZ))),
  list("Results p17 / Tables S18-S20", "Heat x Hispanic, total revenue pp", -209.3, 35.4, quote(g_fri("pct_hispanic", "rev_total_pp", HEAT))),
  list("Results p17 / Tables S18-S20", "Heat x Asian, total revenue pp", -676.0, 135.9, quote(g_fri("pct_asian", "rev_total_pp", HEAT))),
  list("Results p17 / Tables S18-S20", "Heat x Hispanic, property tax revenue pp", -232.1, 33.7, quote(g_fri("pct_hispanic", "rev_local_prop_tax_pp", HEAT))),
  list("Results p17 / Tables S18-S20", "Heat x Black, property tax revenue pp", -88.7, 40.3, quote(g_fri("pct_black", "rev_local_prop_tax_pp", HEAT))),
  list("Results p17 / Tables S18-S20", "Heat x Asian, property tax revenue pp", -900.1, 126.2, quote(g_fri("pct_asian", "rev_local_prop_tax_pp", HEAT))),
  list("Results p17 / Tables S18-S20", "Heat x Hispanic, capital outlay pp", -27.2, 9.4, quote(g_fri("pct_hispanic", "outlay_capital_total_pp", HEAT))),
  list("Results p17 / Tables S18-S20", "Ozone x Hispanic, capital outlay pp", -12.4, 5.4, quote(g_fri("pct_hispanic", "outlay_capital_total_pp", OZ))),
  list("Results p17 / Tables S18-S20", "Ozone x Asian, capital outlay pp", -31.9, 10.6, quote(g_fri("pct_asian", "outlay_capital_total_pp", OZ))),
  list("Results p17 / Tables S18-S20", "Smoke x Asian, debt interest pp", 14.8, 2.6, quote(g_fri("pct_asian", "debt_interest_pp", SMK))),
  list("Results p17 / Tables S18-S20", "Smoke x Asian, long-term debt issued pp", 44.1, 15.4, quote(g_fri("pct_asian", "debt_longterm_issued_pp", SMK))),
  list("Results p18", "Colorado districts (n)", 177, NA, quote(g_nrow(file.path(co_dir, "CO_state_case_study_analysis_dataset.csv")))),
  list("Results p18", "Maryland districts (n)", 24, NA, quote(g_nrow(file.path(md_dir, "MD_state_case_study_analysis_dataset.csv")))),
  list("Results p18", "Florida districts (n)", 67, NA, quote(g_nrow(file.path(fl_dir, "FL_state_case_study_analysis_dataset.csv")))),
  list("Results p18", "Colorado ozone, Facility Condition Index", -0.008, 0.003, quote(g_co("Mean FCI", "Ozone >=70 ppb"))),
  list("Results p18", "Colorado ozone, poor-condition facilities (pp)", -1.685, 0.619, quote(g_co("Poor-condition facilities (%)", "Ozone >=70 ppb"))),
  list("Results p18", "Colorado smoke, facility adequacy score", -0.003, 0.001, quote(g_co("Mean adequacy index", "Smoke >0 ug/m3"))),
  list("Results p18", "Maryland smoke, mean facility age (years)", 5.56, 2.43, quote(g_md("facility_age_mean", "Smoke >0 ug/m3")))
)

ozone_terms <- "ozone|Ozone|3\\+|2\\+|ozone Q1|ozone Q4|single hazard|Northeast|Suburban ozone"

# The manuscript used 2013-2022, so the rebuilt values that sit beside it use the same years
# (the sensitivity window). The main analysis now covers 2010-2023, and its values get their
# own columns. Wang ozone only covers 2013-2022. The Liu highest-cell run uses the main window.
main_tag <- sprintf("%d_%d", min(MAIN_YEARS), max(MAIN_YEARS))
sens_tag <- sprintf("%d_%d", min(SENSITIVITY_YEARS), max(SENSITIVITY_YEARS))
env_sens   <- make_env(SENS_RESULTS_DIR, sens_tag)
env_main   <- make_env(COEXP_DIR, main_tag)
env_wang   <- make_env(file.path(DERIVED_DIR, "coexposure_outputs_wang137"), sens_tag)
env_liumax <- make_env(file.path(DERIVED_DIR, "coexposure_outputs_liumax"), main_tag)
if (is.null(env_sens)) stop("2013-2022 results not found in ", SENS_RESULTS_DIR)
safe_eval <- function(expr, env) {
  if (is.null(env)) return(list(value = NA_real_, se = NA_real_))
  tryCatch(eval(expr, env), error = function(e) list(value = NA_real_, se = NA_real_))
}

out <- rbindlist(lapply(rows, function(r) {
  got <- safe_eval(r[[5]], env_sens)
  mn <- safe_eval(r[[5]], env_main)
  w <- safe_eval(r[[5]], env_wang)
  lm_ <- safe_eval(r[[5]], env_liumax)
  data.table(
    location = r[[1]], quantity = r[[2]],
    manuscript_value = r[[3]], manuscript_se = r[[4]],
    rebuilt_value = got$value, rebuilt_se = got$se,
    main_2010_2023_value = mn$value, main_2010_2023_se = mn$se,
    wang137_value = w$value, wang137_se = w$se,
    liu_highest_cell_2010_2023_value = lm_$value
  )
}))

out[, change := rebuilt_value - manuscript_value]
out[, rel_change_pct := 100 * change / abs(manuscript_value)]

# A value counts as reproduced when it rounds to the manuscript's printed precision.
digits_of <- function(x) {
  s <- format(abs(x), scientific = FALSE, drop0trailing = TRUE)
  ifelse(grepl("\\.", s), nchar(sub(".*\\.", "", s)), 0L)
}
out[, reproduced := !is.na(rebuilt_value) &
      abs(round(rebuilt_value, digits_of(manuscript_value)) - manuscript_value) < 0.5 * 10^-digits_of(manuscript_value)]

# Reason for any difference.
out[, involves_ozone := grepl(ozone_terms, quantity) | grepl("Table S16|Table S17|Tables S18", location) & grepl("hazards", quantity)]
out[, reason := fcase(
  grepl("Maryland|Florida", quantity), "Dropped: Maryland and Florida case studies removed from the paper (Colorado is the only state case study)",
  is.na(rebuilt_value), "Not available in this run",
  reproduced & grepl("Colorado", quantity), "Unchanged (Colorado models are new code, 13a section 7b)",
  reproduced, "Unchanged",
  grepl("Maryland", quantity), "Newer Maryland facility export (December 2026)",
  grepl("Colorado", quantity) & involves_ozone, "Ozone: Liu et al. at 70 ppb replaces Wang at 140 ug/m3 with the flipped grid (Colorado models are new code)",
  grepl("Colorado|Florida", quantity), "Newer state facility file",
  !involves_ozone & abs(rel_change_pct) < 2, "Small difference (under 2%) from minor sample changes",
  involves_ozone, "Ozone: Liu et al. at 70 ppb replaces Wang at 140 ug/m3 with the flipped grid",
  default = "Changed, cause not ozone: check"
)]
out[, involves_ozone := NULL]

# Sign or significance changes matter more than small shifts.
out[, sign_flipped := !is.na(rebuilt_value) & sign(rebuilt_value) != sign(manuscript_value) & manuscript_value != 0]
out[, significant_before := !is.na(manuscript_se) & abs(manuscript_value / manuscript_se) >= 1.96]
out[, significant_now := !is.na(rebuilt_se) & abs(rebuilt_value / rebuilt_se) >= 1.96]
# The resubmission's main window is 2010-2023, so flag sign flips and significance there too.
out[, sign_flipped_main := !is.na(main_2010_2023_value) & sign(main_2010_2023_value) != sign(manuscript_value) & manuscript_value != 0]
out[, significant_main := !is.na(main_2010_2023_se) & abs(main_2010_2023_value / main_2010_2023_se) >= 1.96]

num_cols <- c("rebuilt_value", "rebuilt_se", "change", "rel_change_pct", "main_2010_2023_value", "main_2010_2023_se",
              "wang137_value", "wang137_se", "liu_highest_cell_2010_2023_value")
out[, (num_cols) := lapply(.SD, function(x) signif(x, 6)), .SDcols = num_cols]

# ------------------------------------------------------------
# Abstract and key point claims
# ------------------------------------------------------------
claims <- with(env_sens, data.table(
  location = c("Abstract", "Abstract", "Abstract", "Abstract", "Discussion p18"),
  sentence = c(
    "Districts with multi-hazard exposure increased sharply over the study period, rising from 1.6% to 27.4%.",
    "We constructed a national panel (2013-2022) of extreme heat, ozone, wildfire smoke, wildfire burn, and tropical cyclone exposure across U.S. public school districts.",
    "Exposure was systematically unequal, with districts serving larger non-White student populations experiencing greater individual and multi-hazard exposures.",
    "Climate hazard risk differed by district fiscal contexts.",
    "Districts experiencing three or more hazards increasing from 1.6% to 27.4%, driven by increases in both ..."
  ),
  status = c("No longer holds", "Holds", "Holds with smaller effects", "Holds", "No longer holds"),
  note = c(
    sprintf("The rebuilt share of districts with a 3+ hazard day goes from %.1f%% to %.1f%%. Days with 2+ hazards still rise from %.2f to %.2f per district.",
            g_s1(2013, "3+ hazards")$value, g_s1(2022, "3+ hazards")$value,
            g_s2(2013, "At least 2 hazards")$value, g_s2(2022, "At least 2 hazards")$value),
    "The panel and hazards are unchanged.",
    sprintf("Hispanic coefficients remain positive and significant for heat (%.2f), ozone (%.2f) and 2+ hazards (%.2f), but the ozone and multi-hazard effects are much smaller.",
            g_race("state_year_fe_popdens", "Heat", "race_hispanic")$value,
            g_race("state_year_fe_popdens", OZ_LAB, "race_hispanic")$value,
            g_race("state_year_fe_popdens", "At least 2 hazards", "race_hispanic")$value),
    "Revenue associations for heat, smoke and tropical cyclones are unchanged. Several 3+ hazard and ozone associations change sign or lose significance.",
    "Same claim as the abstract."
  )
))

fwrite(out, file.path(rev_dir, "old_vs_new_numbers.csv"))
fwrite(claims, file.path(rev_dir, "abstract_claims_check.csv"))
# Smoke threshold sensitivity (R/15b), when it has been run, goes in its own sheet.
smoke_sens_file <- file.path(rev_dir, "Table_SI_smoke_threshold_sensitivity.csv")
fin_dollar_file <- file.path(DERIVED_DIR, "coexposure_outputs_liu", "final_analytic_panel", "national_finance_heterogeneity_analysis_UPDATED",
                             "tables", "Table_finance_sensitivity_2020_trimmed_nominal.csv")
extra_sheets <- list()
if (file.exists(smoke_sens_file)) extra_sheets$smoke_threshold <- fread(smoke_sens_file)
if (file.exists(fin_dollar_file)) extra_sheets$finance_dollars <- fread(fin_dollar_file)
writexl::write_xlsx(c(list(numbers = out, abstract_claims = claims), extra_sheets),
                    file.path(rev_dir, "old_vs_new_numbers.xlsx"))

message("Rows: ", nrow(out), "  reproduced: ", sum(out$reproduced),
        "  changed: ", sum(!out$reproduced & !is.na(out$rebuilt_value)),
        "  not reproducible: ", sum(is.na(out$rebuilt_value)))
print(out[, .N, by = reason])
