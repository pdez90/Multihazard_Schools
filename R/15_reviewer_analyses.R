# ============================================================
# 15_reviewer_analyses.R
# Analyses added in response to reviewers, GeoHealth 2026GH002075.
#
# All analyses use the main ozone choice in R/00_config.R (Liu et al., >= 70 ppb) and the
# analysis window set in R/00_config.R (2010-2023 by default), unless a section says otherwise. Outputs go
# to output/revision/, and output/revision/README.md describes each file.
#
#   A. Ozone sensitivity: main results with Liu (district mean), Liu (highest cell) and
#      Wang (137.2 ug/m3), side by side.
#   B. Benjamini-Hochberg q-values within each model family.
#   C. A composite annual hazard-days index, with its trend and race models.
#   D. Observed versus expected co-exposure days if hazards occurred independently within
#      each district-year.
#   E. Unified districts only, and models that add log district area.
#   F. Race models with county fixed effects.
#   G. Race models that add child poverty (SAIPE).
#   H. How Colorado districts compare with the national distribution (the paper's state case study).
# ============================================================

source(here::here("R", "00_config.R"))

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
})

rev_dir <- if (ANALYSIS_WINDOW == "main") file.path(OUTPUT_DIR, "revision") else file.path(OUTPUT_DIR, "revision", paste0("window_", WINDOW_TAG))
if (SMOKE_MAIN != "gt0") rev_dir <- file.path(OUTPUT_DIR, "revision", paste0("smoke_", SMOKE_MAIN))
if (COEXP_DAYS == 2L) rev_dir <- file.path(OUTPUT_DIR, "revision", "window2day")
dir.create(rev_dir, recursive = TRUE, showWarnings = FALSE)
YEARS <- ANALYSIS_YEARS
# Wang ozone covers only 2013-2022, so the ozone comparison in section A uses the years every
# product shares.
A_YEARS <- intersect(ANALYSIS_YEARS, OZONE_YEARS)
setFixest_notes(FALSE)

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  ifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x)
}

state_abb <- c("01"="AL","04"="AZ","05"="AR","06"="CA","08"="CO","09"="CT","10"="DE","11"="DC",
  "12"="FL","13"="GA","16"="ID","17"="IL","18"="IN","19"="IA","20"="KS","21"="KY","22"="LA",
  "23"="ME","24"="MD","25"="MA","26"="MI","27"="MN","28"="MS","29"="MO","30"="MT","31"="NE",
  "32"="NV","33"="NH","34"="NJ","35"="NM","36"="NY","37"="NC","38"="ND","39"="OH","40"="OK",
  "41"="OR","42"="PA","44"="RI","45"="SC","46"="SD","47"="TN","48"="TX","49"="UT","50"="VT",
  "51"="VA","53"="WA","54"="WV","55"="WI","56"="WY")
region_of <- function(st) {
  fifelse(st %in% c("09","23","25","33","44","50","34","36","42"), "Northeast",
  fifelse(st %in% c("17","18","26","39","55","19","20","27","29","31","38","46"), "Midwest",
  fifelse(st %in% c("10","11","12","13","24","37","45","51","54","01","21","28","47","05","22","40","48"), "South",
  fifelse(st %in% c("04","08","16","30","32","35","49","56","06","41","53"), "West", NA_character_))))
}

HAZ <- c(heat = "days_heat_eh_paper", ozone = "days_ozone_ge140_ugm3", smoke = "days_smoke_gt0",
         tc = "days_tc_storm_or_hurricane", burn = "days_wildfire_burn_any")
OUTCOMES <- c(
  "Heat" = "days_heat_eh_paper", "Ozone >=70 ppb" = "days_ozone_ge140_ugm3",
  "Smoke >0 ug/m3" = "days_smoke_gt0", "Tropical storm" = "days_tc_storm_or_hurricane",
  "Wildfire burn" = "days_wildfire_burn_any",
  "At least 2 hazards" = "primary_days_atleast_2_hazards",
  "At least 3 hazards" = "primary_days_atleast_3_hazards",
  "Composite index (z)" = "composite_z", "Composite index (days)" = "composite_days"
)
RACE <- c("race_hispanic", "race_black", "race_asian", "race_aian")

# ------------------------------------------------------------
# Load the main analytic panel and build the model variables used in step 12
# ------------------------------------------------------------
load_panel <- function(coexp_dir) {
  f <- file.path(coexp_dir, "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")
  if (!file.exists(f)) return(NULL)
  d <- as.data.table(read_fst(f))
  setnames(d, names(d), tolower(names(d)))
  d[, join_id := std_join_id(join_id)]
  d[, year := as.integer(year)]
  d[, st := substr(join_id, 1, 2)]
  d <- d[year %in% YEARS & st %in% names(state_abb)]
  d[, region := region_of(st)]
  d[, state_year := paste0(st, "_", year)]
  d[, year_centered := year - ANALYSIS_START]
  for (r in c("hispanic", "black", "asian", "aian", "white")) {
    v <- as.numeric(d[[paste0("pct_", r)]])
    if (max(v, na.rm = TRUE) > 1.5) v <- v / 100
    d[, (paste0("race_", r)) := v]
  }
  d[, log_pop_density_plus1 := as.numeric(log_pop_density)]
  d[, log_area_km2 := log(as.numeric(district_area_km2))]
  d[, child_poverty := as.numeric(est_population_5_17_poverty_pct)]
  d[, county := as.character(ccd_dir_county_code)]
  d[, nces4 := fcase(grepl("city", tolower(nces_locale_group4)), "City",
                     grepl("suburb", tolower(nces_locale_group4)), "Suburb",
                     grepl("town", tolower(nces_locale_group4)), "Town",
                     grepl("rural", tolower(nces_locale_group4)), "Rural")]
  # C. Composite index: equal-weight sum of hazard days standardized over the analysis window
  # district-years, and the plain sum of hazard days.
  for (h in HAZ) d[, (paste0("z_", h)) := (get(h) - mean(get(h), na.rm = TRUE)) / sd(get(h), na.rm = TRUE)]
  d[, composite_z := rowSums(.SD), .SDcols = paste0("z_", HAZ)]
  d[, composite_days := rowSums(.SD), .SDcols = unname(HAZ)]
  d[]
}

dt <- load_panel(COEXP_DIR)
if (is.null(dt)) stop("Main analytic panel not found in ", COEXP_DIR, ". Run steps 08-10 first.")
message("Main panel: ", OZONE_MAIN, ", ", nrow(dt), " district-years")

tidy_model <- function(m, spec, outcome, keep = RACE) {
  if (is.null(m)) return(NULL)
  ct <- as.data.table(coeftable(m), keep.rownames = "term")
  setnames(ct, c("term", "estimate", "se", "t", "p"))
  ct <- ct[term %in% keep]
  ct[, `:=`(spec = spec, outcome = outcome, n_obs = nobs(m))]
  ct[]
}
fit <- function(fml, data) tryCatch(feols(fml, data = data, cluster = ~join_id, warn = FALSE), error = function(e) NULL)

race_models <- function(data, spec, extra = character(), fe = "state_year") {
  rbindlist(lapply(names(OUTCOMES), function(lbl) {
    y <- OUTCOMES[[lbl]]
    f <- as.formula(paste0(y, " ~ ", paste(c(RACE, "log_pop_density_plus1", extra), collapse = " + "), " | ", fe))
    tidy_model(fit(f, data), spec, lbl, keep = c(RACE, extra))
  }))
}

trend_models <- function(data, spec) {
  rbindlist(lapply(names(OUTCOMES), function(lbl) {
    y <- OUTCOMES[[lbl]]
    tidy_model(fit(as.formula(paste0(y, " ~ year | join_id")), data), spec, lbl, keep = "year")
  }))
}

fmt <- function(est, se, p) {
  stars <- fcase(p < 0.001, "***", p < 0.01, "**", p < 0.05, "*", p < 0.1, "†", default = "")
  sprintf("%.3f (%.3f)%s", est, se, stars)
}

# ------------------------------------------------------------
# A. Ozone sensitivity
# ------------------------------------------------------------
variants <- c(liu = "Liu, district mean, >=70 ppb", liumax = "Liu, highest cell, >=70 ppb",
              wang = "Wang, district mean, >=137.2 ug/m3")
variant_dirs <- c(liu = "coexposure_outputs_liu", liumax = "coexposure_outputs_liumax",
                  wang = "coexposure_outputs_wang137")
sens <- list()
for (v in names(variants)) {
  dv <- if (v == OZONE_MAIN) dt else load_panel(file.path(DERIVED_DIR, variant_dirs[[v]]))
  if (is.null(dv)) { message("A. Skipping ", v, ": panel not built yet"); next }
  dv <- dv[year %in% A_YEARS]
  means <- dv[, lapply(.SD, mean, na.rm = TRUE), by = year, .SDcols = unname(OUTCOMES[1:7])]
  means <- melt(means, id.vars = "year", variable.name = "variable", value.name = "mean_days")
  means[, outcome := names(OUTCOMES)[match(variable, OUTCOMES)]]
  pct3 <- dv[, .(pct_districts_3plus = 100 * mean(primary_days_atleast_3_hazards > 0, na.rm = TRUE),
                 pct_districts_ozone = 100 * mean(days_ozone_ge140_ugm3 > 0, na.rm = TRUE)), by = year]
  tr <- trend_models(dv, "District FE, linear year")
  rc <- race_models(dv, "State-year FE + log(pop density)")
  sens[[v]] <- list(means = cbind(variant = variants[[v]], means), pct = cbind(variant = variants[[v]], pct3),
                    trend = cbind(variant = variants[[v]], tr), race = cbind(variant = variants[[v]], rc))
}
if (length(sens)) {
  fwrite(rbindlist(lapply(sens, `[[`, "means")), file.path(rev_dir, "A_ozone_sensitivity_mean_days_by_year.csv"))
  fwrite(rbindlist(lapply(sens, `[[`, "pct")), file.path(rev_dir, "A_ozone_sensitivity_pct_districts_by_year.csv"))
  tr_all <- rbindlist(lapply(sens, `[[`, "trend"))
  tr_all[, cell := fmt(estimate, se, p)]
  fwrite(dcast(tr_all, outcome ~ variant, value.var = "cell"), file.path(rev_dir, "A_ozone_sensitivity_trends.csv"))
  fwrite(tr_all, file.path(rev_dir, "A_ozone_sensitivity_trends_long.csv"))
  rc_all <- rbindlist(lapply(sens, `[[`, "race"))
  rc_all[, cell := fmt(estimate, se, p)]
  fwrite(dcast(rc_all, outcome + term ~ variant, value.var = "cell"), file.path(rev_dir, "A_ozone_sensitivity_race.csv"))
  fwrite(rc_all, file.path(rev_dir, "A_ozone_sensitivity_race_long.csv"))
}

# ------------------------------------------------------------
# B. Benjamini-Hochberg q-values within model families
# ------------------------------------------------------------
add_q <- function(d, p_col, family_cols) {
  d <- copy(as.data.table(d))
  d[, q_bh := p.adjust(get(p_col), method = "BH"), by = family_cols]
  d[, `:=`(sig_p05 = get(p_col) < 0.05, sig_q05 = q_bh < 0.05)]
  d[]
}
race_dir <- file.path(RESULTS_DIR, paste0("race_disparity_outputs_", WINDOW_TAG, "_CONUS_DC_UPDATED"), "tables")
fin_dir  <- file.path(RESULTS_FINAL_DIR, "national_finance_heterogeneity_analysis_UPDATED", "tables")
b_out <- list()
f <- file.path(race_dir, "race_disparity_regression_results_all_models.csv")
if (file.exists(f)) {
  rr <- fread(f)[grepl("^race_|:race_|race_.*:", term)]
  b_out$race <- add_q(rr, "p_value", "model_name")[, family := paste("Race:", model_name)]
}
f <- file.path(race_dir, "race_disparity_stratified_results_region_nces.csv")
if (file.exists(f)) {
  rs <- fread(f)[grepl("^race_", term)]
  b_out$race_strat <- add_q(rs, "p_value", c("model_name", "group_value"))[, family := paste("Race stratified:", group_value)]
}
f <- file.path(fin_dir, "Table_National_finance_hazard_models_long.csv")
if (file.exists(f)) b_out$fin <- add_q(fread(f), "p", character())[, family := "Finance: national"]
f <- file.path(fin_dir, "Table_National_finance_heterogeneity_stratified_long.csv")
if (file.exists(f)) b_out$fin_strat <- add_q(fread(f), "p", "strata_value")[, family := paste("Finance stratified:", strata_value)]
f <- file.path(fin_dir, "Table_National_finance_race_interactions_long.csv")
if (file.exists(f)) b_out$fin_race <- add_q(fread(f), "interaction_p", "race_var")[, family := paste("Finance x race:", race_var)]
for (nm in names(b_out)) fwrite(b_out[[nm]], file.path(rev_dir, paste0("B_bh_qvalues_", nm, ".csv")))
b_sum <- rbindlist(lapply(b_out, function(d) d[, .(n_tests = .N, n_p05 = sum(sig_p05, na.rm = TRUE),
                                                     n_q05 = sum(sig_q05, na.rm = TRUE)), by = family]))
fwrite(b_sum, file.path(rev_dir, "B_bh_summary.csv"))

# ------------------------------------------------------------
# C. Composite index: trend and race models (the outcomes list already includes it)
# ------------------------------------------------------------
c_means <- dt[, .(composite_days = mean(composite_days, na.rm = TRUE),
                  composite_z = mean(composite_z, na.rm = TRUE)), by = year][order(year)]
fwrite(c_means, file.path(rev_dir, "C_composite_index_by_year.csv"))
c_models <- rbind(
  trend_models(dt, "District FE, linear year")[grepl("Composite", outcome)],
  race_models(dt, "State-year FE + log(pop density)")[grepl("Composite", outcome)], fill = TRUE)
c_models[, cell := fmt(estimate, se, p)]
fwrite(c_models, file.path(rev_dir, "C_composite_index_models.csv"))

# ------------------------------------------------------------
# D. Observed versus expected co-exposure days
# Under independence within a district-year, each hazard occurs on a day with probability
# p_h = days_h / days observed. The number of hazards on a day is then Poisson-binomial,
# which gives expected days with 2+ and 3+ hazards and expected days for each pair.
# ------------------------------------------------------------
dd_file <- file.path(COEXP_DIR, "district_day_2010_2023_hazards_coexposures.fst")
day_cols <- c(heat = "heat_eh_paper", ozone = "ozone_ge140_ugm3", smoke = "smoke_gt0",
              tc = "tc_storm_or_hurricane", burn = "wildfire_burn_any")
if (file.exists(dd_file)) {
  dd <- as.data.table(read_fst(dd_file, columns = c("join_id", "year", unname(day_cols))))
  dd <- dd[year %in% YEARS]
  dd[, join_id := std_join_id(join_id)]
  dd <- dd[substr(join_id, 1, 2) %in% names(state_abb)]
  # Districts without a heat baseline have unknown heat days, so they are left out here too.
  dd <- dd[paste(join_id, year) %in% dt[!is.na(days_heat_eh_paper), paste(join_id, year)]]
  for (cc in day_cols) dd[is.na(get(cc)), (cc) := 0L]
  dd[, n_haz := rowSums(.SD), .SDcols = unname(day_cols)]
  pairs <- combn(names(day_cols), 2, simplify = FALSE)
  for (pp in pairs) dd[, (paste0("pair_", pp[1], "_", pp[2])) := as.integer(get(day_cols[[pp[1]]]) == 1L & get(day_cols[[pp[2]]]) == 1L)]
  agg_cols <- c(unname(day_cols), grep("^pair_", names(dd), value = TRUE))
  dy <- dd[, c(list(n_days = .N, obs_2plus = sum(n_haz >= 2), obs_3plus = sum(n_haz >= 3)),
               lapply(.SD, sum)), by = .(join_id, year), .SDcols = agg_cols]
  rm(dd); gc()
  pm <- as.matrix(dy[, unname(day_cols), with = FALSE]) / dy$n_days
  # Poisson-binomial probabilities of 0 and 1 hazard on a day
  p0 <- apply(1 - pm, 1, prod)
  p1 <- rowSums(sapply(seq_len(ncol(pm)), function(k) pm[, k] * apply(1 - pm[, -k, drop = FALSE], 1, prod)))
  p2 <- rowSums(sapply(pairs, function(pp) {
    i <- match(pp, names(day_cols)); o <- setdiff(seq_len(ncol(pm)), i)
    pm[, i[1]] * pm[, i[2]] * apply(1 - pm[, o, drop = FALSE], 1, prod)
  }))
  dy[, exp_2plus := n_days * (1 - p0 - p1)]
  dy[, exp_3plus := n_days * (1 - p0 - p1 - p2)]
  for (pp in pairs) {
    nm <- paste0(pp[1], "_", pp[2])
    dy[, (paste0("exp_pair_", nm)) := n_days * pm[, match(pp[1], names(day_cols))] * pm[, match(pp[2], names(day_cols))]]
  }
  dy[, region := region_of(substr(join_id, 1, 2))]
  summ <- function(d) {
    out <- d[, .(n_district_years = .N,
                 obs_2plus = mean(obs_2plus), exp_2plus = mean(exp_2plus),
                 obs_3plus = mean(obs_3plus), exp_3plus = mean(exp_3plus))]
    out[, `:=`(ratio_2plus = obs_2plus / exp_2plus, ratio_3plus = obs_3plus / exp_3plus)]
    out
  }
  d_year <- dy[, summ(.SD), by = year][order(year)]
  d_region <- dy[!is.na(region), summ(.SD), by = region]
  d_all <- cbind(scope = paste("CONUS", WINDOW_LABEL), summ(dy))
  fwrite(rbind(cbind(scope = paste("CONUS", WINDOW_LABEL), year = NA_integer_, summ(dy)),
               cbind(scope = "CONUS", d_year), cbind(scope = d_region$region, year = NA_integer_, d_region[, -"region"]),
               fill = TRUE),
         file.path(rev_dir, "D_observed_vs_expected_coexposure.csv"))
  d_pairs <- rbindlist(lapply(pairs, function(pp) {
    nm <- paste0(pp[1], "_", pp[2])
    data.table(pair = paste(pp, collapse = " + "),
               observed_days = mean(dy[[paste0("pair_", nm)]]),
               expected_days = mean(dy[[paste0("exp_pair_", nm)]]))
  }))
  d_pairs[, ratio := observed_days / expected_days]
  fwrite(d_pairs, file.path(rev_dir, "D_observed_vs_expected_pairs.csv"))
}

# ------------------------------------------------------------
# E. Unified districts only, and log district area
# F. County fixed effects
# G. Child poverty (SAIPE ages 5-17 in poverty)
# ------------------------------------------------------------
main_race <- race_models(dt, "Main: state-year FE + log(pop density)")
efg <- rbind(
  main_race,
  race_models(dt[district_type == "unified"], "E: unified districts only"),
  race_models(dt, "E: + log district area", extra = "log_area_km2"),
  race_models(dt[!is.na(county) & county != ""], "F: county FE + state-year FE", fe = "county + state_year"),
  race_models(dt, "G: + child poverty share", extra = "child_poverty"),
  race_models(dt, "G: + child poverty share, county FE", extra = "child_poverty", fe = "county + state_year"),
  fill = TRUE
)
efg[, cell := fmt(estimate, se, p)]
fwrite(efg, file.path(rev_dir, "EFG_race_model_robustness_long.csv"))
fwrite(dcast(efg[term %in% RACE], outcome + term ~ spec, value.var = "cell"),
       file.path(rev_dir, "EFG_race_model_robustness_wide.csv"))
e_trend <- rbind(trend_models(dt, "All districts"), trend_models(dt[district_type == "unified"], "Unified districts only"))
e_trend[, cell := fmt(estimate, se, p)]
fwrite(dcast(e_trend, outcome ~ spec, value.var = "cell"), file.path(rev_dir, "E_trend_unified_only.csv"))
fwrite(dt[year == 2017, .N, by = district_type], file.path(rev_dir, "E_district_types_2017.csv"))

# ------------------------------------------------------------
# H. State case study generalizability
# ------------------------------------------------------------
h_vars <- c(unname(HAZ), "primary_days_atleast_2_hazards", "composite_days", "race_hispanic", "race_black",
            "race_white", "child_poverty", "log_pop_density_plus1", "rev_total_pp", "rev_local_pp",
            "rev_state_pp", "outlay_capital_total_pp", "enrollment")
h_vars <- intersect(h_vars, names(dt))
davg <- dt[year %in% ANALYSIS_YEARS, lapply(.SD, function(x) mean(as.numeric(x), na.rm = TRUE)),
           by = .(join_id, st, nces4), .SDcols = h_vars]
# Maryland and Florida were dropped from the paper. INCLUDE_MD_FL=1 adds them back.
davg[, group := fcase(st == "08", "Colorado", default = "Rest of U.S.")]
if (Sys.getenv("INCLUDE_MD_FL") == "1") davg[st %in% c("24", "12"), group := fifelse(st == "24", "Maryland", "Florida")]
long <- melt(davg, id.vars = c("join_id", "st", "nces4", "group"), variable.name = "variable", value.name = "value")
nat_q <- long[, .(nat_p25 = quantile(value, 0.25, na.rm = TRUE), nat_median = median(value, na.rm = TRUE),
                  nat_p75 = quantile(value, 0.75, na.rm = TRUE), nat_mean = mean(value, na.rm = TRUE)), by = variable]
long[, nat_pctile := 100 * ecdf(value[!is.na(value)])(value), by = variable]
h_tab <- long[group != "Rest of U.S.", .(n_districts = uniqueN(join_id), mean = mean(value, na.rm = TRUE),
                                          median = median(value, na.rm = TRUE),
                                          median_national_percentile = median(nat_pctile, na.rm = TRUE)),
              by = .(group, variable)]
h_tab <- merge(h_tab, nat_q, by = "variable")
setcolorder(h_tab, c("group", "variable"))
fwrite(h_tab[order(group, variable)], file.path(rev_dir, "H_state_generalizability.csv"))
fwrite(davg[, .N, by = .(group, nces4)][order(group, nces4)], file.path(rev_dir, "H_state_urbanicity_mix.csv"))

message("15_reviewer_analyses.R done. Outputs in ", rev_dir)
