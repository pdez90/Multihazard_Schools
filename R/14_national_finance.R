# ============================================================
# 14_national_finance.R
# National finance + heterogeneity analyses
#
# Lifted from SchoolDistricts.Rmd ("#National + Heterogeneity" lines 17791-18901).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (1 lines, each marked "# CHANGED").
#   - NEW CODE, not in the Rmd: a final section models the District Cost Database
#     funding gap and outcome gap against hazards, with race interactions and BH q-values.
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# #National + Heterogeneity  (Rmd lines 17791-18901)
# ---------------------------------------------------------------

# ============================================================
# NATIONAL FINANCE + HETEROGENEITY ANALYSES — UPDATED
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(stringr)
  library(ggplot2)
  library(fixest)
})

base_dir <- DERIVED_DIR  # CHANGED: path from R/00_config.R

final_dir <- file.path(
  base_dir,
  COEXP_SUBDIR,  # CHANGED: folder depends on OZONE_MAIN
  "final_analytic_panel"
)

panel_rdata <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.RData")
panel_fst   <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.fst")
panel_csv   <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.csv")

out_dir <- file.path(RESULTS_FINAL_DIR, "national_finance_heterogeneity_analysis_UPDATED")
tables_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
objects_dir <- file.path(out_dir, "objects")

for (dd in c(out_dir, tables_dir, fig_dir, objects_dir)) {
  dir.create(dd, recursive = TRUE, showWarnings = FALSE)
}

analysis_year_start <- as.integer(ANALYSIS_START)
analysis_year_end <- as.integer(ANALYSIS_END)

safe_num <- function(x) {
  if (is.numeric(x) || is.integer(x)) {
    out <- as.numeric(x)
  } else {
    x <- as.character(x)
    x <- gsub(",", "", x)
    x <- gsub("\\$", "", x)
    x <- gsub("%", "", x)
    x <- gsub("[^0-9\\.\\-]", "", x)
    x[x == ""] <- NA_character_
    out <- suppressWarnings(as.numeric(x))
  }
  out[!is.finite(out)] <- NA_real_
  out
}

std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.0+$", "", x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

pick_first <- function(candidates, nms) {
  candidates <- tolower(candidates)
  nms_lower <- tolower(nms)
  hit <- candidates[candidates %in% nms_lower]
  if (length(hit) == 0) return(NA_character_)
  nms[match(hit[1], nms_lower)]
}

make_region <- function(state_fips) {
  northeast <- c("09","23","25","33","34","36","42","44","50")
  midwest   <- c("17","18","19","20","26","27","29","31","38","39","46","55")
  south     <- c("01","05","10","11","12","13","21","22","24","28","37","40","45","47","48","51","54")
  west      <- c("04","06","08","16","30","32","35","41","49","53","56")

  fifelse(state_fips %in% northeast, "Northeast",
  fifelse(state_fips %in% midwest, "Midwest",
  fifelse(state_fips %in% south, "South",
  fifelse(state_fips %in% west, "West", NA_character_))))
}

fmt_est <- function(est, se, p, digits = 3) {
  stars <- ifelse(
    is.na(p), "",
    ifelse(p < 0.001, "***",
    ifelse(p < 0.01, "**",
    ifelse(p < 0.05, "*",
    ifelse(p < 0.10, "†", ""))))
  )

  ifelse(
    is.na(est) | is.na(se),
    "",
    paste0(
      sprintf(paste0("%.", digits, "f"), est),
      " (", sprintf(paste0("%.", digits, "f"), se), ")",
      stars
    )
  )
}

# ------------------------------------------------------------
# LOAD PANEL
# ------------------------------------------------------------

if (file.exists(panel_rdata)) {
  e <- new.env()
  load(panel_rdata, envir = e)
  objs <- ls(e)
  obj <- objs[vapply(objs, function(o) is.data.frame(e[[o]]) || is.data.table(e[[o]]), logical(1))]
  obj <- obj[which.max(vapply(obj, function(o) nrow(e[[o]]), integer(1)))]
  dt <- as.data.table(e[[obj]])
} else if (file.exists(panel_fst)) {
  dt <- as.data.table(read_fst(panel_fst))
} else if (file.exists(panel_csv)) {
  dt <- fread(panel_csv)
} else {
  stop("No analytic panel found.")
}

setnames(dt, names(dt), tolower(names(dt)))

id_col <- pick_first(
  c("join_id", "leaid", "ncesdistrictid", "nces_district_id", "district_id", "nces_id", "geoid"),
  names(dt)
)

if (is.na(id_col)) stop("Could not identify district ID column.")
if (id_col != "join_id") setnames(dt, id_col, "join_id")

dt[, join_id := std_join_id(join_id)]
dt[, year := as.integer(year)]
dt[, state_fips := substr(join_id, 1, 2)]

dt <- dt[!state_fips %in% c("02", "15", "72")]
# The panel keeps every analysis year. CCD finance outcomes are missing after 2020, so the
# finance models use FINANCE_YEARS automatically when they drop incomplete rows, while the
# District Cost Database models below use every analysis year (its data run through 2023).
dt <- dt[year >= analysis_year_start & year <= analysis_year_end]
dt[, region := make_region(state_fips)]

# ------------------------------------------------------------
# NCES URBANICITY
# ------------------------------------------------------------

nces_col <- pick_first(
  c("nces_urbanicity_4cat", "nces_locale_group4", "nces_urbanicity", "locale_4cat"),
  names(dt)
)

if (!is.na(nces_col) && nces_col != "nces_urbanicity_4cat") {
  setnames(dt, nces_col, "nces_urbanicity_4cat")
}

if (!("nces_urbanicity_4cat" %in% names(dt))) {
  dt[, nces_urbanicity_4cat := NA_character_]
}

dt[, nces_urbanicity_4cat := as.character(nces_urbanicity_4cat)]
dt[grepl("city", tolower(nces_urbanicity_4cat)), nces_urbanicity_4cat := "City"]
dt[grepl("suburb", tolower(nces_urbanicity_4cat)), nces_urbanicity_4cat := "Suburb"]
dt[grepl("town", tolower(nces_urbanicity_4cat)), nces_urbanicity_4cat := "Town"]
dt[grepl("rural", tolower(nces_urbanicity_4cat)), nces_urbanicity_4cat := "Rural"]

if (!("log_pop_density" %in% names(dt))) {
  pd_col <- pick_first(c("pop_density_per_km2", "population_density", "density_pop_per_km2"), names(dt))
  dt[, log_pop_density := if (!is.na(pd_col)) log1p(safe_num(get(pd_col))) else NA_real_]
}

# ------------------------------------------------------------
# VARIABLES
# ------------------------------------------------------------

hazard_vars <- c(
  "Heat" = "days_heat_eh_paper",
  "Ozone >=70 ppb" = "days_ozone_ge140_ugm3",
  "Smoke >0 ug/m3" = "days_smoke_gt0",
  "Tropical storm" = "days_tc_storm_or_hurricane",
  "Wildfire burn" = "days_wildfire_burn_any",
  "At least 2 hazards" = "primary_days_atleast_2_hazards",
  "At least 3 hazards" = "primary_days_atleast_3_hazards"
)

hazard_vars <- hazard_vars[hazard_vars %in% names(dt)]

finance_vars <- c(
  "rev_total_pp",
  "rev_local_pp",
  "rev_local_prop_tax_pp",
  "rev_state_pp",
  "rev_fed_pp",
  "outlay_capital_total_pp",
  "outlay_capital_construction_pp",
  "capital_outlay_share_of_total_revenue",
  "debt_interest_pp",
  "debt_longterm_issued_pp"
)

finance_vars <- finance_vars[finance_vars %in% names(dt)]

race_vars <- c(
  hispanic = "pct_hispanic",
  black = "pct_black",
  asian = "pct_asian",
  ai_an = "pct_aian",
  white = "pct_white"
)
race_vars <- race_vars[race_vars %in% names(dt)]

if (length(hazard_vars) == 0) stop("No hazard variables found.")
if (length(finance_vars) == 0) stop("No finance variables found.")

for (v in unname(hazard_vars)) dt[, (v) := safe_num(get(v))]
for (v in finance_vars) dt[, (v) := safe_num(get(v))]

# Dollars: per-pupil amounts are converted from current-year dollars to 2020 dollars with
# the CPI-U annual average (see R/00_config.R). The current-year values are kept as
# <variable>_nominal for the nominal-dollar sensitivity analysis below.
pp_vars <- grep("_pp$", finance_vars, value = TRUE)
for (v in pp_vars) {
  dt[, (paste0(v, "_nominal")) := get(v)]
  if (FINANCE_DOLLARS == "2020") dt[, (v) := get(v) * to_2020_factor(year)]
}
for (v in unname(race_vars)) {
  dt[, (v) := safe_num(get(v))]
  dt[get(v) > 1.5, (v) := get(v) / 100]
}

# Rescale share outcome to percentage points for easier interpretation
if ("capital_outlay_share_of_total_revenue" %in% finance_vars) {
  dt[, capital_outlay_share_pct := 100 * capital_outlay_share_of_total_revenue]
  finance_vars[finance_vars == "capital_outlay_share_of_total_revenue"] <- "capital_outlay_share_pct"
}

finance_labels <- c(
  rev_total_pp = "Total revenue per pupil",
  rev_local_pp = "Local revenue per pupil",
  rev_local_prop_tax_pp = "Local property tax revenue per pupil",
  rev_state_pp = "State revenue per pupil",
  rev_fed_pp = "Federal revenue per pupil",
  outlay_capital_total_pp = "Capital outlay per pupil",
  outlay_capital_construction_pp = "Construction outlay per pupil",
  capital_outlay_share_pct = "Capital outlay share of revenue (%)",
  debt_interest_pp = "Debt interest per pupil",
  debt_longterm_issued_pp = "Long-term debt issued per pupil"
)

var_inventory <- data.table(
  category = c(
    rep("hazard", length(hazard_vars)),
    rep("finance", length(finance_vars)),
    rep("race", length(race_vars))
  ),
  label = c(names(hazard_vars), finance_labels[finance_vars], names(race_vars)),
  variable = c(unname(hazard_vars), finance_vars, unname(race_vars))
)

fwrite(var_inventory, file.path(tables_dir, "CHECK_national_analysis_variable_inventory.csv"))
print(var_inventory)

# ------------------------------------------------------------
# MODEL FUNCTION
# ------------------------------------------------------------

run_finance_model <- function(y, x, data_use) {
  needed <- c(y, x, "join_id", "state_fips", "year", "log_pop_density", "nces_urbanicity_4cat")
  z <- copy(data_use[, intersect(needed, names(data_use)), with = FALSE])
  z <- z[is.finite(get(y)) & is.finite(get(x))]
  z <- z[complete.cases(z)]

  if (nrow(z) < 100 || uniqueN(z$join_id) < 30 || length(unique(z[[x]])) < 5) {
    return(data.table(
      outcome = y, hazard = x, n_obs = nrow(z), n_districts = uniqueN(z$join_id),
      estimate = NA_real_, se = NA_real_, p = NA_real_,
      ci_low = NA_real_, ci_high = NA_real_,
      status = "skipped_low_n_or_low_variation"
    ))
  }

  f <- as.formula(
    paste0(y, " ~ ", x, " + log_pop_density + i(nces_urbanicity_4cat) | state_fips + year")
  )

  mod <- tryCatch(feols(f, data = z, cluster = ~join_id), error = function(e) NULL)

  if (is.null(mod) || !(x %in% rownames(coeftable(mod)))) {
    return(data.table(
      outcome = y, hazard = x, n_obs = nrow(z), n_districts = uniqueN(z$join_id),
      estimate = NA_real_, se = NA_real_, p = NA_real_,
      ci_low = NA_real_, ci_high = NA_real_,
      status = "model_error_or_term_missing"
    ))
  }

  ct <- coeftable(mod)

  data.table(
    outcome = y,
    hazard = x,
    n_obs = nrow(z),
    n_districts = uniqueN(z$join_id),
    estimate = ct[x, "Estimate"],
    se = ct[x, "Std. Error"],
    p = ct[x, "Pr(>|t|)"],
    ci_low = ct[x, "Estimate"] - 1.96 * ct[x, "Std. Error"],
    ci_high = ct[x, "Estimate"] + 1.96 * ct[x, "Std. Error"],
    status = "ok"
  )
}

# ------------------------------------------------------------
# NATIONAL MODELS
# ------------------------------------------------------------

national_finance_results <- rbindlist(lapply(finance_vars, function(y) {
  rbindlist(lapply(unname(hazard_vars), function(x) {
    run_finance_model(y, x, dt)
  }), fill = TRUE)
}), fill = TRUE)
national_finance_results[, dollars := DOLLAR_LABEL]

# Sensitivity analyses for the dollar outcomes. The main models above use 2020 dollars with no
# trimming. One sensitivity keeps current-year (nominal) dollars, and the other trims each
# outcome to its 1st-99th percentile in 2020 dollars.
dt_nominal <- copy(dt)
for (v in pp_vars) dt_nominal[, (v) := get(paste0(v, "_nominal"))]
dt_trim <- copy(dt)
for (v in pp_vars) {
  qq <- quantile(dt_trim[year %in% FINANCE_YEARS][[v]], c(0.01, 0.99), na.rm = TRUE)
  dt_trim[get(v) < qq[1] | get(v) > qq[2], (v) := NA_real_]
}
sens_fit <- function(d) rbindlist(lapply(pp_vars, function(y) {
  rbindlist(lapply(unname(hazard_vars), function(x) run_finance_model(y, x, d)), fill = TRUE)
}), fill = TRUE)
s_nom <- sens_fit(dt_nominal); s_trim <- sens_fit(dt_trim)
finance_dollar_sensitivity <- Reduce(function(a, b) merge(a, b, by = c("outcome", "hazard"), all = TRUE), list(
  national_finance_results[outcome %in% pp_vars, .(outcome, hazard, main_2020_dollars = estimate, main_se = se, main_p = p, n_obs)],
  s_trim[, .(outcome, hazard, trimmed_2020_dollars = estimate, trimmed_se = se, trimmed_p = p, trimmed_n = n_obs)],
  s_nom[, .(outcome, hazard, nominal_dollars = estimate, nominal_se = se, nominal_p = p)]))
fwrite(finance_dollar_sensitivity, file.path(tables_dir, "Table_finance_sensitivity_2020_trimmed_nominal.csv"))
writeLines(c(paste0("Finance tables in this folder are in ", DOLLAR_LABEL, " per pupil unless a column says otherwise."),
             "Current-year dollars were converted with the BLS CPI-U annual average (CUUR0000SA0, 2020 = base year).",
             "Table_finance_sensitivity_2020_trimmed_nominal.csv compares the main estimates with a 1st-99th percentile trimmed",
             "version and a nominal-dollar version."), file.path(tables_dir, "README_dollars.txt"))
rm(dt_nominal, dt_trim)

national_finance_results[, outcome_label := finance_labels[outcome]]
national_finance_results[, hazard_label := names(hazard_vars)[match(hazard, unname(hazard_vars))]]
national_finance_results[, cell := fmt_est(estimate, se, p)]

fwrite(
  national_finance_results,
  file.path(tables_dir, "Table_National_finance_hazard_models_long.csv")
)

national_finance_wide <- dcast(
  national_finance_results[status == "ok"],
  outcome_label ~ hazard_label,
  value.var = "cell"
)

setnames(national_finance_wide, "outcome_label", "Outcome")

if (is.data.frame(national_finance_wide) && nrow(national_finance_wide) > 0) national_finance_wide$dollars <- DOLLAR_LABEL
fwrite(
  national_finance_wide,
  file.path(tables_dir, "Table_National_finance_hazard_models_wide_word_ready.csv")
)

# ------------------------------------------------------------
# STRATIFIED HETEROGENEITY
# ------------------------------------------------------------

run_stratified_models <- function(strata_var) {
  strata_vals <- sort(unique(na.omit(dt[[strata_var]])))

  rbindlist(lapply(strata_vals, function(sv) {
    z <- dt[get(strata_var) == sv]

    out <- rbindlist(lapply(finance_vars, function(y) {
      rbindlist(lapply(unname(hazard_vars), function(x) {
        run_finance_model(y, x, z)
      }), fill = TRUE)
    }), fill = TRUE)

    out[, `:=`(
      strata_variable = strata_var,
      strata_value = as.character(sv),
      outcome_label = finance_labels[outcome],
      hazard_label = names(hazard_vars)[match(hazard, unname(hazard_vars))]
    )]

    out
  }), fill = TRUE)
}

heterogeneity_region <- run_stratified_models("region")
heterogeneity_urbanicity <- run_stratified_models("nces_urbanicity_4cat")

heterogeneity_stratified <- rbindlist(
  list(heterogeneity_region, heterogeneity_urbanicity),
  fill = TRUE
)

if (is.data.frame(heterogeneity_stratified) && nrow(heterogeneity_stratified) > 0) heterogeneity_stratified$dollars <- DOLLAR_LABEL
fwrite(
  heterogeneity_stratified,
  file.path(tables_dir, "Table_National_finance_heterogeneity_stratified_long.csv")
)

# ------------------------------------------------------------
# RACE INTERACTIONS
# ------------------------------------------------------------

run_interaction_model <- function(y, x, race_var, data_use) {
  needed <- c(y, x, race_var, "join_id", "state_fips", "year", "log_pop_density", "nces_urbanicity_4cat")
  z <- copy(data_use[, intersect(needed, names(data_use)), with = FALSE])
  z <- z[is.finite(get(y)) & is.finite(get(x)) & is.finite(get(race_var))]
  z <- z[complete.cases(z)]

  if (nrow(z) < 100 || uniqueN(z$join_id) < 30 || length(unique(z[[x]])) < 5) {
    return(data.table(
      outcome = y, hazard = x, race_var = race_var,
      n_obs = nrow(z), n_districts = uniqueN(z$join_id),
      exposure_estimate = NA_real_, exposure_se = NA_real_,
      interaction_estimate = NA_real_, interaction_se = NA_real_,
      interaction_p = NA_real_,
      status = "skipped_low_n_or_low_variation"
    ))
  }

  f <- as.formula(
    paste0(y, " ~ ", x, " * ", race_var,
           " + log_pop_density + i(nces_urbanicity_4cat) | state_fips + year")
  )

  mod <- tryCatch(feols(f, data = z, cluster = ~join_id), error = function(e) NULL)

  if (is.null(mod)) {
    return(data.table(
      outcome = y, hazard = x, race_var = race_var,
      n_obs = nrow(z), n_districts = uniqueN(z$join_id),
      exposure_estimate = NA_real_, exposure_se = NA_real_,
      interaction_estimate = NA_real_, interaction_se = NA_real_,
      interaction_p = NA_real_,
      status = "model_error"
    ))
  }

  ct <- coeftable(mod)
  int_term <- intersect(c(paste0(x, ":", race_var), paste0(race_var, ":", x)), rownames(ct))

  if (!(x %in% rownames(ct)) || length(int_term) == 0) {
    return(data.table(
      outcome = y, hazard = x, race_var = race_var,
      n_obs = nrow(z), n_districts = uniqueN(z$join_id),
      exposure_estimate = NA_real_, exposure_se = NA_real_,
      interaction_estimate = NA_real_, interaction_se = NA_real_,
      interaction_p = NA_real_,
      status = "term_missing"
    ))
  }

  int_term <- int_term[1]

  data.table(
    outcome = y,
    hazard = x,
    race_var = race_var,
    n_obs = nrow(z),
    n_districts = uniqueN(z$join_id),
    exposure_estimate = ct[x, "Estimate"],
    exposure_se = ct[x, "Std. Error"],
    interaction_estimate = ct[int_term, "Estimate"],
    interaction_se = ct[int_term, "Std. Error"],
    interaction_p = ct[int_term, "Pr(>|t|)"],
    status = "ok"
  )
}

race_interaction_results <- NULL

if (length(race_vars) > 0) {
  race_interaction_results <- rbindlist(lapply(finance_vars, function(y) {
    rbindlist(lapply(unname(hazard_vars), function(x) {
      rbindlist(lapply(unname(race_vars), function(rv) {
        run_interaction_model(y, x, rv, dt)
      }), fill = TRUE)
    }), fill = TRUE)
  }), fill = TRUE)

  race_interaction_results[, outcome_label := finance_labels[outcome]]
  race_interaction_results[, hazard_label := names(hazard_vars)[match(hazard, unname(hazard_vars))]]
  race_interaction_results[, race_label := names(race_vars)[match(race_var, unname(race_vars))]]
  race_interaction_results[, interaction_cell := fmt_est(interaction_estimate, interaction_se, interaction_p)]

  if (is.data.frame(race_interaction_results) && nrow(race_interaction_results) > 0) race_interaction_results$dollars <- DOLLAR_LABEL
  fwrite(
    race_interaction_results,
    file.path(tables_dir, "Table_National_finance_race_interactions_long.csv")
  )
}

# ------------------------------------------------------------
# PLOTS
# ------------------------------------------------------------

plot_group <- function(outcomes, filename, title) {
  plot_dt <- national_finance_results[
    status == "ok" & outcome %in% outcomes
  ]

  if (nrow(plot_dt) == 0) return(NULL)

  plot_dt[, hazard_label := factor(hazard_label, levels = rev(names(hazard_vars)))]
  plot_dt[, outcome_label := factor(outcome_label, levels = finance_labels[outcomes])]

  p <- ggplot(plot_dt, aes(x = estimate, y = hazard_label)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0) +
    geom_point(size = 1.6) +
    facet_wrap(~ outcome_label, scales = "free_x") +
    labs(
      title = title,
      subtitle = "Models control for NCES urbanicity and log(population density + 1), with state and year fixed effects",
      x = paste0("Coefficient estimate with 95% CI (", DOLLAR_LABEL, " per pupil unless noted)"),
      y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold")
    )

  ggsave(file.path(fig_dir, paste0(filename, ".png")), p, width = 14, height = 8, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(filename, ".pdf")), p, width = 14, height = 8, bg = "white")

  p
}

plot_group(
  c("rev_total_pp", "rev_local_pp", "rev_local_prop_tax_pp", "rev_state_pp", "rev_fed_pp"),
  "Figure_National_revenue_hazard_coefficients",
  "National finance analysis: climate hazards and school district revenue"
)

plot_group(
  c("outlay_capital_total_pp", "outlay_capital_construction_pp", "capital_outlay_share_pct"),
  "Figure_National_capital_outlay_hazard_coefficients",
  "National finance analysis: climate hazards and school district capital investment"
)

plot_group(
  c("debt_interest_pp", "debt_longterm_issued_pp"),
  "Figure_National_debt_hazard_coefficients",
  "National finance analysis: climate hazards and school district debt"
)

# Cleaner heterogeneity plots: capital investment only
plot_het <- heterogeneity_stratified[
  status == "ok" &
    outcome %in% c("outlay_capital_total_pp", "outlay_capital_construction_pp", "capital_outlay_share_pct")
]

if (nrow(plot_het) > 0) {
  plot_het[, hazard_label := factor(hazard_label, levels = rev(names(hazard_vars)))]

  p_het <- ggplot(plot_het, aes(x = estimate, y = hazard_label)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0) +
    geom_point(size = 1.2) +
    facet_grid(strata_variable + strata_value ~ outcome_label, scales = "free_x") +
    labs(
      title = "Heterogeneity in capital investment–hazard associations",
      subtitle = "Models stratified by Census region and NCES urbanicity",
      x = paste0("Coefficient estimate with 95% CI (", DOLLAR_LABEL, " per pupil unless noted)"),
      y = NULL
    ) +
    theme_minimal(base_size = 9) +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold", size = 7)
    )

  ggsave(
    file.path(fig_dir, "Figure_National_capital_outlay_heterogeneity_stratified.png"),
    p_het,
    width = 18,
    height = 14,
    dpi = 300,
    bg = "white"
  )
}

# ------------------------------------------------------------
# SAVE OBJECTS
# ------------------------------------------------------------

save(
  dt,
  hazard_vars,
  finance_vars,
  finance_labels,
  race_vars,
  national_finance_results,
  national_finance_wide,
  heterogeneity_stratified,
  race_interaction_results,
  file = file.path(objects_dir, "national_finance_heterogeneity_objects_UPDATED.RData")
)

cat("\nDONE: Updated national finance + heterogeneity analyses saved to:\n")
cat(out_dir, "\n")

# ==========================================================
# COMPREHENSIVE SI TABLES + FIGURES
# Heterogeneity + race interactions for revenue, capital, debt
# ==========================================================

# -----------------------------
# 0) Outcome groups
# -----------------------------

revenue_outcomes <- c(
  "rev_total_pp",
  "rev_local_pp",
  "rev_local_prop_tax_pp",
  "rev_state_pp",
  "rev_fed_pp"
)

capital_outcomes <- c(
  "outlay_capital_total_pp",
  "outlay_capital_construction_pp",
  "capital_outlay_share_pct"
)

debt_outcomes <- c(
  "debt_interest_pp",
  "debt_longterm_issued_pp"
)

revenue_outcomes <- revenue_outcomes[revenue_outcomes %in% finance_vars]
capital_outcomes <- capital_outcomes[capital_outcomes %in% finance_vars]
debt_outcomes    <- debt_outcomes[debt_outcomes %in% finance_vars]

# -----------------------------
# 1) Word-ready national tables
# -----------------------------

make_national_word_table <- function(outcomes, file_stub) {
  z <- national_finance_results[
    status == "ok" & outcome %in% outcomes
  ]

  z[, cell := fmt_est(estimate, se, p)]

  wide <- dcast(
    z,
    outcome_label ~ hazard_label,
    value.var = "cell"
  )

  setnames(wide, "outcome_label", "Outcome")

  wide$Dollars <- DOLLAR_LABEL
  fwrite(
    wide,
    file.path(tables_dir, paste0(file_stub, ".csv"))
  )

  wide
}

table_s25_revenue <- make_national_word_table(
  revenue_outcomes,
  "Table_S25A_National_revenue_models_WORD_READY"
)

table_s25_capital <- make_national_word_table(
  capital_outcomes,
  "Table_S25B_National_capital_investment_models_WORD_READY"
)

table_s25_debt <- make_national_word_table(
  debt_outcomes,
  "Table_S25C_National_debt_models_WORD_READY"
)

# Combined national finance table, if you want one master SI table
table_s25_all <- make_national_word_table(
  c(revenue_outcomes, capital_outcomes, debt_outcomes),
  "Table_S25_National_finance_models_ALL_WORD_READY"
)

# -----------------------------
# 2) Word-ready heterogeneity tables
#    Region + urbanicity, all domains
# -----------------------------

make_heterogeneity_word_table <- function(outcomes, file_stub, p_filter = NULL) {
  z <- heterogeneity_stratified[
    status == "ok" & outcome %in% outcomes
  ]

  if (!is.null(p_filter)) {
    z <- z[p < p_filter]
  }

  z[, cell := fmt_est(estimate, se, p)]

  wide <- dcast(
    z,
    strata_variable + strata_value + hazard_label ~ outcome_label,
    value.var = "cell"
  )

  setnames(
    wide,
    c("strata_variable", "strata_value", "hazard_label"),
    c("Stratum type", "Stratum", "Hazard")
  )

  wide[, `Stratum type` := fifelse(
    `Stratum type` == "region", "Census region",
    fifelse(`Stratum type` == "nces_urbanicity_4cat", "NCES urbanicity", `Stratum type`)
  )]

  wide$Dollars <- DOLLAR_LABEL
  fwrite(
    wide,
    file.path(tables_dir, paste0(file_stub, ".csv"))
  )

  wide
}

# Full tables: every coefficient
table_s26a_revenue_full <- make_heterogeneity_word_table(
  revenue_outcomes,
  "Table_S26A_Heterogeneity_revenue_ALL_WORD_READY"
)

table_s26b_capital_full <- make_heterogeneity_word_table(
  capital_outcomes,
  "Table_S26B_Heterogeneity_capital_investment_ALL_WORD_READY"
)

table_s26c_debt_full <- make_heterogeneity_word_table(
  debt_outcomes,
  "Table_S26C_Heterogeneity_debt_ALL_WORD_READY"
)

# Condensed tables: p < 0.10 only, easier for manuscript/SI narrative
table_s26a_revenue_sig <- make_heterogeneity_word_table(
  revenue_outcomes,
  "Table_S26A_Heterogeneity_revenue_p10_WORD_READY",
  p_filter = 0.10
)

table_s26b_capital_sig <- make_heterogeneity_word_table(
  capital_outcomes,
  "Table_S26B_Heterogeneity_capital_investment_p10_WORD_READY",
  p_filter = 0.10
)

table_s26c_debt_sig <- make_heterogeneity_word_table(
  debt_outcomes,
  "Table_S26C_Heterogeneity_debt_p10_WORD_READY",
  p_filter = 0.10
)

# One comprehensive heterogeneity table, if needed
table_s26_all_full <- make_heterogeneity_word_table(
  c(revenue_outcomes, capital_outcomes, debt_outcomes),
  "Table_S26_Heterogeneity_ALL_OUTCOMES_WORD_READY"
)

table_s26_all_sig <- make_heterogeneity_word_table(
  c(revenue_outcomes, capital_outcomes, debt_outcomes),
  "Table_S26_Heterogeneity_ALL_OUTCOMES_p10_WORD_READY",
  p_filter = 0.10
)

# -----------------------------
# 3) Word-ready race interaction tables
#    Revenue + capital + debt
# -----------------------------

make_race_interaction_word_table <- function(outcomes, file_stub, keep_races = NULL, p_filter = NULL) {
  z <- race_interaction_results[
    status == "ok" & outcome %in% outcomes
  ]

  if (!is.null(keep_races)) {
    z <- z[race_label %in% keep_races]
  }

  if (!is.null(p_filter)) {
    z <- z[interaction_p < p_filter]
  }

  z[, interaction_cell := fmt_est(interaction_estimate, interaction_se, interaction_p)]

  wide <- dcast(
    z,
    outcome_label + hazard_label ~ race_label,
    value.var = "interaction_cell"
  )

  setnames(
    wide,
    c("outcome_label", "hazard_label"),
    c("Outcome", "Hazard")
  )

  wide$Dollars <- DOLLAR_LABEL
  fwrite(
    wide,
    file.path(tables_dir, paste0(file_stub, ".csv"))
  )

  wide
}

# Full EJ interaction tables for all available race/ethnicity groups
table_s27a_revenue_full <- make_race_interaction_word_table(
  revenue_outcomes,
  "Table_S27A_Race_interactions_revenue_ALL_WORD_READY"
)

table_s27b_capital_full <- make_race_interaction_word_table(
  capital_outcomes,
  "Table_S27B_Race_interactions_capital_investment_ALL_WORD_READY"
)

table_s27c_debt_full <- make_race_interaction_word_table(
  debt_outcomes,
  "Table_S27C_Race_interactions_debt_ALL_WORD_READY"
)

# Condensed EJ interaction tables: Hispanic, Black, Asian only
table_s27a_revenue_hba <- make_race_interaction_word_table(
  revenue_outcomes,
  "Table_S27A_Race_interactions_revenue_Hispanic_Black_Asian_WORD_READY",
  keep_races = c("hispanic", "black", "asian")
)

table_s27b_capital_hba <- make_race_interaction_word_table(
  capital_outcomes,
  "Table_S27B_Race_interactions_capital_investment_Hispanic_Black_Asian_WORD_READY",
  keep_races = c("hispanic", "black", "asian")
)

table_s27c_debt_hba <- make_race_interaction_word_table(
  debt_outcomes,
  "Table_S27C_Race_interactions_debt_Hispanic_Black_Asian_WORD_READY",
  keep_races = c("hispanic", "black", "asian")
)

# p < 0.10 only versions, useful if tables are too large
table_s27_revenue_sig <- make_race_interaction_word_table(
  revenue_outcomes,
  "Table_S27A_Race_interactions_revenue_p10_WORD_READY",
  p_filter = 0.10
)

table_s27_capital_sig <- make_race_interaction_word_table(
  capital_outcomes,
  "Table_S27B_Race_interactions_capital_investment_p10_WORD_READY",
  p_filter = 0.10
)

table_s27_debt_sig <- make_race_interaction_word_table(
  debt_outcomes,
  "Table_S27C_Race_interactions_debt_p10_WORD_READY",
  p_filter = 0.10
)

# -----------------------------
# 4) National coefficient figures
# -----------------------------

plot_national_group <- function(outcomes, filename, title) {
  z <- national_finance_results[
    status == "ok" & outcome %in% outcomes
  ]

  if (nrow(z) == 0) return(NULL)

  z[, hazard_label := factor(hazard_label, levels = rev(names(hazard_vars)))]
  z[, outcome_label := factor(outcome_label, levels = finance_labels[outcomes])]

  p <- ggplot(z, aes(x = estimate, y = hazard_label)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0) +
    geom_point(size = 1.8) +
    facet_wrap(~ outcome_label, scales = "free_x") +
    labs(
      title = title,
      subtitle = "Models control for NCES urbanicity and log(population density + 1), with state and year fixed effects",
      x = paste0("Coefficient estimate with 95% CI (", DOLLAR_LABEL, " per pupil unless noted)"),
      y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold")
    )

  ggsave(file.path(fig_dir, paste0(filename, ".png")), p, width = 14, height = 8, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(filename, ".pdf")), p, width = 14, height = 8, bg = "white")

  p
}

fig_s25a <- plot_national_group(
  revenue_outcomes,
  "Figure_S25A_National_revenue_hazard_coefficients",
  "National finance analysis: climate hazards and school district revenue"
)

fig_s25b <- plot_national_group(
  capital_outcomes,
  "Figure_S25B_National_capital_investment_hazard_coefficients",
  "National finance analysis: climate hazards and school district capital investment"
)

fig_s25c <- plot_national_group(
  debt_outcomes,
  "Figure_S25C_National_debt_hazard_coefficients",
  "National finance analysis: climate hazards and school district debt"
)

# -----------------------------
# 5) Stratified heterogeneity figures
#    Separate figures by domain and stratum type
# -----------------------------

plot_heterogeneity_domain <- function(outcomes, strata_type, filename, title) {
  z <- heterogeneity_stratified[
    status == "ok" &
      outcome %in% outcomes &
      strata_variable == strata_type
  ]

  if (nrow(z) == 0) return(NULL)

  z[, hazard_label := factor(hazard_label, levels = rev(names(hazard_vars)))]
  z[, outcome_label := factor(outcome_label, levels = finance_labels[outcomes])]

  z[, strata_label := strata_value]
  if (strata_type == "nces_urbanicity_4cat") {
    z[, strata_label := factor(strata_label, levels = c("City", "Suburb", "Town", "Rural"))]
  }
  if (strata_type == "region") {
    z[, strata_label := factor(strata_label, levels = c("Northeast", "Midwest", "South", "West"))]
  }

  p <- ggplot(z, aes(x = estimate, y = hazard_label)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0) +
    geom_point(size = 1.25) +
    facet_grid(strata_label ~ outcome_label, scales = "free_x") +
    labs(
      title = title,
      subtitle = "Models stratified by Census region or NCES urbanicity; controls include log(population density + 1), with state and year fixed effects",
      x = paste0("Coefficient estimate with 95% CI (", DOLLAR_LABEL, " per pupil unless noted)"),
      y = NULL
    ) +
    theme_minimal(base_size = 9) +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold", size = 8)
    )

  ggsave(file.path(fig_dir, paste0(filename, ".png")), p, width = 16, height = 10, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(filename, ".pdf")), p, width = 16, height = 10, bg = "white")

  p
}

# Region heterogeneity
fig_s26a_region_revenue <- plot_heterogeneity_domain(
  revenue_outcomes,
  "region",
  "Figure_S26A_Region_heterogeneity_revenue",
  "Regional heterogeneity in revenue–hazard associations"
)

fig_s26b_region_capital <- plot_heterogeneity_domain(
  capital_outcomes,
  "region",
  "Figure_S26B_Region_heterogeneity_capital_investment",
  "Regional heterogeneity in capital investment–hazard associations"
)

fig_s26c_region_debt <- plot_heterogeneity_domain(
  debt_outcomes,
  "region",
  "Figure_S26C_Region_heterogeneity_debt",
  "Regional heterogeneity in debt–hazard associations"
)

# Urbanicity heterogeneity
fig_s26d_urban_revenue <- plot_heterogeneity_domain(
  revenue_outcomes,
  "nces_urbanicity_4cat",
  "Figure_S26D_Urbanicity_heterogeneity_revenue",
  "Urbanicity heterogeneity in revenue–hazard associations"
)

fig_s26e_urban_capital <- plot_heterogeneity_domain(
  capital_outcomes,
  "nces_urbanicity_4cat",
  "Figure_S26E_Urbanicity_heterogeneity_capital_investment",
  "Urbanicity heterogeneity in capital investment–hazard associations"
)

fig_s26f_urban_debt <- plot_heterogeneity_domain(
  debt_outcomes,
  "nces_urbanicity_4cat",
  "Figure_S26F_Urbanicity_heterogeneity_debt",
  "Urbanicity heterogeneity in debt–hazard associations"
)

# -----------------------------
# 6) Race interaction figures
# -----------------------------

plot_race_interactions <- function(outcomes, filename, title, keep_races = NULL) {
  z <- race_interaction_results[
    status == "ok" & outcome %in% outcomes
  ]

  if (!is.null(keep_races)) {
    z <- z[race_label %in% keep_races]
  }

  if (nrow(z) == 0) return(NULL)

  z[, hazard_label := factor(hazard_label, levels = rev(names(hazard_vars)))]
  z[, outcome_label := factor(outcome_label, levels = finance_labels[outcomes])]

  z[, ci_low := interaction_estimate - 1.96 * interaction_se]
  z[, ci_high := interaction_estimate + 1.96 * interaction_se]

  race_labs <- c(
    hispanic = "Hispanic",
    black = "Black",
    asian = "Asian",
    ai_an = "AIAN",
    white = "White"
  )

  z[, race_label_pretty := race_labs[race_label]]
  z[is.na(race_label_pretty), race_label_pretty := race_label]

  p <- ggplot(z, aes(x = interaction_estimate, y = hazard_label)) +
    geom_vline(xintercept = 0, linetype = "dashed") +
    geom_errorbarh(aes(xmin = ci_low, xmax = ci_high), height = 0) +
    geom_point(size = 1.25) +
    facet_grid(race_label_pretty ~ outcome_label, scales = "free_x") +
    labs(
      title = title,
      subtitle = "Interaction models control for NCES urbanicity and log(population density + 1), with state and year fixed effects",
      x = paste0("Interaction coefficient with 95% CI (", DOLLAR_LABEL, " per pupil unless noted)"),
      y = NULL
    ) +
    theme_minimal(base_size = 9) +
    theme(
      plot.title = element_text(face = "bold"),
      strip.text = element_text(face = "bold", size = 8)
    )

  ggsave(file.path(fig_dir, paste0(filename, ".png")), p, width = 18, height = 12, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, paste0(filename, ".pdf")), p, width = 18, height = 12, bg = "white")

  p
}

fig_s27a_revenue_race <- plot_race_interactions(
  revenue_outcomes,
  "Figure_S27A_Race_interactions_revenue",
  "Environmental justice heterogeneity in revenue–hazard associations",
  keep_races = c("hispanic", "black", "asian", "ai_an")
)

fig_s27b_capital_race <- plot_race_interactions(
  capital_outcomes,
  "Figure_S27B_Race_interactions_capital_investment",
  "Environmental justice heterogeneity in capital investment–hazard associations",
  keep_races = c("hispanic", "black", "asian", "ai_an")
)

fig_s27c_debt_race <- plot_race_interactions(
  debt_outcomes,
  "Figure_S27C_Race_interactions_debt",
  "Environmental justice heterogeneity in debt–hazard associations",
  keep_races = c("hispanic", "black", "asian", "ai_an")
)

# -----------------------------
# 7) SI inventory table
# -----------------------------

si_output_inventory <- data.table(
  item = c(
    "Table S25A", "Table S25B", "Table S25C", "Table S25",
    "Table S26A", "Table S26B", "Table S26C", "Table S26",
    "Table S27A", "Table S27B", "Table S27C",
    "Figure S25A", "Figure S25B", "Figure S25C",
    "Figure S26A", "Figure S26B", "Figure S26C",
    "Figure S26D", "Figure S26E", "Figure S26F",
    "Figure S27A", "Figure S27B", "Figure S27C"
  ),
  description = c(
    "National revenue models",
    "National capital investment models",
    "National debt models",
    "All national finance models",
    "Regional/urbanicity heterogeneity in revenue models",
    "Regional/urbanicity heterogeneity in capital investment models",
    "Regional/urbanicity heterogeneity in debt models",
    "All regional/urbanicity heterogeneity models",
    "Race/ethnicity interactions for revenue models",
    "Race/ethnicity interactions for capital investment models",
    "Race/ethnicity interactions for debt models",
    "National revenue coefficient plot",
    "National capital investment coefficient plot",
    "National debt coefficient plot",
    "Regional heterogeneity in revenue associations",
    "Regional heterogeneity in capital investment associations",
    "Regional heterogeneity in debt associations",
    "Urbanicity heterogeneity in revenue associations",
    "Urbanicity heterogeneity in capital investment associations",
    "Urbanicity heterogeneity in debt associations",
    "Race/ethnicity interaction plot for revenue",
    "Race/ethnicity interaction plot for capital investment",
    "Race/ethnicity interaction plot for debt"
  )
)

fwrite(
  si_output_inventory,
  file.path(tables_dir, "SI_output_inventory_finance_heterogeneity.csv")
)


# ------------------------------------------------------------
# DISTRICT COST DATABASE ADEQUACY OUTCOMES  (NEW CODE, not in the Rmd)
# Step 10 merges the School Finance Indicators Database / District Cost Database
# (2026 release, years 2009-2023), but the Rmd never modeled it. The DCD funding gap is
# actual spending per pupil (ppcstot) minus the estimated cost of reaching national average
# test scores (predcost). Negative values mean the district spends less than that cost.
# The actual-to-required ratio equals 1 + gap share, so it is reported through gap share.
# Same specification and clustering as the finance models above, over every analysis year.
# ------------------------------------------------------------

dcd_vars <- c(
  dcd_fundinggap = paste0("DCD funding gap per pupil (", DOLLAR_LABEL, ", actual minus required)"),
  dcd_gap_pct = "DCD funding gap (% of required spending)",
  dcd_underfunded = "DCD underfunded district (gap < 0, percentage points)",
  dcd_outcomegap = "DCD outcome gap (test scores vs national average, SD)"
)

if ("dcd_fundinggap" %in% names(dt)) {
  dt[, dcd_fundinggap := safe_num(dcd_fundinggap)]
  # The DCD reports current-year dollars, so the funding gap is converted to 2020 dollars too.
  if (FINANCE_DOLLARS == "2020") dt[, dcd_fundinggap := dcd_fundinggap * to_2020_factor(year)]
  dt[, dcd_gap_pct := 100 * safe_num(dcd_funding_gap_pct_predcost)]
  dt[, dcd_underfunded := fifelse(is.finite(dcd_fundinggap), 100 * as.numeric(dcd_fundinggap < 0), NA_real_)]
  if ("dcd_outcomegap" %in% names(dt)) dt[, dcd_outcomegap := safe_num(dcd_outcomegap)]
  dcd_use <- names(dcd_vars)[names(dcd_vars) %in% names(dt)]

  dcd_results <- rbindlist(lapply(dcd_use, function(y) {
    rbindlist(lapply(unname(hazard_vars), function(x) run_finance_model(y, x, dt)), fill = TRUE)
  }), fill = TRUE)
  dcd_results[, outcome_label := dcd_vars[outcome]]
  dcd_results[, hazard_label := names(hazard_vars)[match(hazard, unname(hazard_vars))]]
  dcd_results[status == "ok", q_bh := p.adjust(p, method = "BH")]
  dcd_results[, cell := fmt_est(estimate, se, p)]
  fwrite(dcd_results, file.path(tables_dir, "Table_National_DCD_adequacy_hazard_models_long.csv"))
  dcd_wide <- dcast(dcd_results[status == "ok"], outcome_label ~ hazard_label, value.var = "cell")
  setnames(dcd_wide, "outcome_label", "Outcome")
  fwrite(dcd_wide, file.path(tables_dir, "Table_National_DCD_adequacy_hazard_models_wide_word_ready.csv"))

  if (length(race_vars) > 0) {
    dcd_race <- rbindlist(lapply(dcd_use, function(y) {
      rbindlist(lapply(unname(hazard_vars), function(x) {
        rbindlist(lapply(unname(race_vars), function(rv) run_interaction_model(y, x, rv, dt)), fill = TRUE)
      }), fill = TRUE)
    }), fill = TRUE)
    dcd_race[, outcome_label := dcd_vars[outcome]]
    dcd_race[, hazard_label := names(hazard_vars)[match(hazard, unname(hazard_vars))]]
    dcd_race[, race_label := names(race_vars)[match(race_var, unname(race_vars))]]
    dcd_race[status == "ok", q_bh := p.adjust(interaction_p, method = "BH")]
    dcd_race[, interaction_cell := fmt_est(interaction_estimate, interaction_se, interaction_p)]
    fwrite(dcd_race, file.path(tables_dir, "Table_National_DCD_adequacy_race_interactions_long.csv"))
  }
}

cat("\nDONE: Comprehensive SI finance tables and figures created.\n")
cat("Tables saved to:", tables_dir, "\n")
cat("Figures saved to:", fig_dir, "\n")
