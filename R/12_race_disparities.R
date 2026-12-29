# ============================================================
# 12_race_disparities.R
# Race disparity analyses (CONUS + DC, ANALYSIS_YEARS: 2010-2023 in the main run, 2013-2022 in the window sensitivity)
#
# ============================================================

source(here::here("R", "00_config.R"))
source(here::here("R", "model_helpers.R"))

# ---------------------------------------------------------------
# #Race disparities
# ---------------------------------------------------------------

# ============================================================
# RACE DISPARITIES + RACE × NCES URBANICITY
# Descriptive analyses, controlled models, interaction models,
# figures, and Word-ready tables
# Contiguous U.S. + DC only; removes AK, HI, PR
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fixest)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(fst)
  library(patchwork)
})

# ------------------------------------------------------------
# 0) PATHS
# ------------------------------------------------------------

base_dir  <- DERIVED_DIR
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # folder depends on OZONE_MAIN
final_dir <- file.path(coexp_dir, "final_analytic_panel")

out_dir <- file.path(RESULTS_DIR, paste0("race_disparity_outputs_", WINDOW_TAG, "_CONUS_DC_UPDATED"))
tables_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
models_dir <- file.path(out_dir, "models")

dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(models_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# 1) HELPERS
# ------------------------------------------------------------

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

# Text that is not a number is an error, not a value to repair (R/model_helpers.R)
safe_num <- function(x) parse_number_strict(x)

pick_existing <- function(paths) {
  paths <- unique(paths[!is.na(paths) & nzchar(paths)])
  hit <- paths[file.exists(paths)][1]
  if (length(hit) == 0 || is.na(hit)) NA_character_ else hit
}

pick_first <- function(candidates, nms) {
  candidates <- tolower(candidates)
  nms_lower <- tolower(nms)
  hit <- candidates[candidates %in% nms_lower]
  if (length(hit) == 0) return(NA_character_)
  nms[match(hit[1], nms_lower)]
}

state_from_join_id <- function(join_id) {
  lookup <- c(
    "01"="AL","02"="AK","04"="AZ","05"="AR","06"="CA","08"="CO","09"="CT","10"="DE","11"="DC","12"="FL",
    "13"="GA","15"="HI","16"="ID","17"="IL","18"="IN","19"="IA","20"="KS","21"="KY","22"="LA","23"="ME",
    "24"="MD","25"="MA","26"="MI","27"="MN","28"="MS","29"="MO","30"="MT","31"="NE","32"="NV","33"="NH",
    "34"="NJ","35"="NM","36"="NY","37"="NC","38"="ND","39"="OH","40"="OK","41"="OR","42"="PA","44"="RI",
    "45"="SC","46"="SD","47"="TN","48"="TX","49"="UT","50"="VT","51"="VA","53"="WA","54"="WV","55"="WI","56"="WY",
    "72"="PR"
  )
  unname(lookup[substr(std_join_id(join_id), 1, 2)])
}

region_from_state <- function(st) {
  st <- toupper(as.character(st))
  northeast <- c("CT","ME","MA","NH","RI","VT","NJ","NY","PA")
  midwest <- c("IL","IN","MI","OH","WI","IA","KS","MN","MO","NE","ND","SD")
  south <- c("DE","DC","FL","GA","MD","NC","SC","VA","WV","AL","KY","MS","TN","AR","LA","OK","TX")
  west <- c("AZ","CO","ID","MT","NV","NM","UT","WY","CA","OR","WA")
  fifelse(st %in% northeast, "Northeast",
          fifelse(st %in% midwest, "Midwest",
                  fifelse(st %in% south, "South",
                          fifelse(st %in% west, "West", NA_character_))))
}

standardize_nces <- function(x) {
  y <- tolower(trimws(as.character(x)))
  out <- fifelse(grepl("city", y), "City",
                 fifelse(grepl("suburb", y), "Suburb",
                         fifelse(grepl("town", y), "Town",
                                 fifelse(grepl("rural", y), "Rural", NA_character_))))
  factor(out, levels = c("City", "Suburb", "Town", "Rural"))
}

load_annual_panel_from_rdata <- function(path) {
  e <- new.env(parent = emptyenv())
  load(path, envir = e)
  objs <- ls(e)

  preferred <- c(
    "district_year_final_analytic_panel_directory_dcd",
    "district_year_final_analytic_panel",
    "district_year_dcd",
    "district_year_with_dcd",
    "merged_dt",
    "dt",
    "district_year"
  )

  for (obj in preferred) {
    if (obj %in% objs && (is.data.frame(e[[obj]]) || data.table::is.data.table(e[[obj]]))) {
      x <- as.data.table(copy(e[[obj]]))
      setnames(x, names(x), tolower(names(x)))
      if ("year" %in% names(x)) return(x)
    }
  }

  table_objs <- objs[vapply(objs, function(o) is.data.frame(e[[o]]) || data.table::is.data.table(e[[o]]), logical(1))]
  best <- table_objs[which.max(vapply(table_objs, function(o) nrow(e[[o]]), integer(1)))]
  x <- as.data.table(copy(e[[best]]))
  setnames(x, names(x), tolower(names(x)))
  x
}

make_quartiles <- function(x) {
  x <- safe_num(x)
  if (sum(!is.na(x)) < 10 || length(unique(x[!is.na(x)])) < 4) {
    return(rep(NA_integer_, length(x)))
  }
  as.integer(cut(
    x,
    breaks = unique(quantile(x, probs = seq(0, 1, 0.25), na.rm = TRUE)),
    include.lowest = TRUE,
    labels = FALSE
  ))
}

sig_stars <- function(p) {
  fifelse(p < 0.001, "***",
          fifelse(p < 0.01, "**",
                  fifelse(p < 0.05, "*",
                          fifelse(p < 0.10, "†", ""))))
}

tidy_fixest <- function(mod, model_name, outcome, spec, group_name = "National", group_value = "All") {
  co <- as.data.table(coeftable(mod), keep.rownames = "term")
  setnames(
    co,
    c("Estimate", "Std. Error", "t value", "Pr(>|t|)"),
    c("estimate", "std_error", "t_value", "p_value")
  )
  co[, `:=`(
    model_name = model_name,
    outcome = outcome,
    spec = spec,
    group_name = group_name,
    group_value = group_value,
    n_obs = nobs(mod),
    adj_r2 = as.numeric(fitstat(mod, "ar2")[[1]])
  )]
  if (length(mod$collin.var)) co <- rbind(co, data.table(term = mod$collin.var, model_name = model_name, outcome = outcome, spec = spec,
                                                         group_name = group_name, group_value = group_value, n_obs = nobs(mod)), fill = TRUE)
  co[, status := fifelse(is.na(estimate), "dropped as collinear", "ok")]
  co[, sig := sig_stars(p_value)]
  co[, estimate_se := paste0(sprintf("%.3f", estimate), " (", sprintf("%.3f", std_error), ")", sig)]
  co[, p_fmt := fifelse(p_value < 0.001, "<0.001", sprintf("%.3f", p_value))]
  co[]
}

run_feols_safe <- function(fml, data, cluster_var = "join_id") {
  cl <- if (cluster_var == "join_id") NAT_CL else as.formula(paste0("~", cluster_var))
  m <- withCallingHandlers(
    tryCatch(feols(fml, data = data, cluster = cl, notes = FALSE),
             error = function(e) { note_model_problem("model failed", conditionMessage(e), deparse(fml)); NULL }),
    warning = function(w) { note_model_problem("model warning", conditionMessage(w), deparse(fml)); invokeRestart("muffleWarning") })
  if (!is.null(m) && length(m$collin.var)) note_model_problem("terms dropped as collinear", paste(m$collin.var, collapse = ", "), deparse(fml))
  m
}

# ------------------------------------------------------------
# 2) LOAD ANNUAL PANEL
# ------------------------------------------------------------

annual_rdata <- pick_existing(c(
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.RData"),
  file.path(final_dir, "district_year_final_analytic_panel.RData")
))

annual_fst <- pick_existing(c(
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.fst"),
  file.path(final_dir, "district_year_final_analytic_panel.fst")
))

annual_csv <- pick_existing(c(
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.csv"),
  file.path(final_dir, "district_year_final_analytic_panel.csv")
))

if (!is.na(annual_rdata)) {
  dt <- load_annual_panel_from_rdata(annual_rdata)
  input_used <- annual_rdata
} else if (!is.na(annual_fst)) {
  dt <- as.data.table(fst::read_fst(annual_fst))
  setnames(dt, names(dt), tolower(names(dt)))
  input_used <- annual_fst
} else if (!is.na(annual_csv)) {
  dt <- fread(annual_csv)
  setnames(dt, names(dt), tolower(names(dt)))
  input_used <- annual_csv
} else {
  stop("Could not find annual analytic panel.")
}

if (!("join_id" %in% names(dt))) {
  id_guess <- pick_first(c("district_id", "nces_id", "leaid", "geoid", "ccd_dir_leaid", "dcd_leaid"), names(dt))
  if (is.na(id_guess)) stop("Could not identify district ID column.")
  setnames(dt, id_guess, "join_id")
}

dt[, join_id := std_join_id(join_id)]
dt[, year := as.integer(year)]
dt[, state_fips := substr(join_id, 1, 2)]
dt[, state := state_from_join_id(join_id)]

dt <- dt[
  !is.na(join_id) &
    year %in% ANALYSIS_YEARS &
    !(state_fips %in% c("02", "15", "72")) &
    !(state %in% c("AK", "HI", "PR"))
]

dt[, region := factor(region_from_state(state), levels = c("Northeast", "Midwest", "South", "West"))]
dt[, state_year := paste0(state, "_", year)]
dt[, year_centered := year - ANALYSIS_START]

nces_col <- pick_first(
  c("nces_urbanicity_4cat", "nces_locale_group4", "nces_urbanicity", "locale_4cat"),
  names(dt)
)
if (is.na(nces_col)) stop("Could not find NCES urbanicity column.")
dt[, nces_urbanicity := standardize_nces(get(nces_col))]
dt[, nces_urbanicity := relevel(nces_urbanicity, ref = "City")]

# ------------------------------------------------------------
# 3) RACE + CONTROL VARIABLES
# ------------------------------------------------------------

race_candidates <- list(
  white = c("pct_white", "share_white", "white_share", "race_pct_white", "pct_nonhisp_white", "share_nonhisp_white"),
  hispanic = c("pct_hispanic", "share_hispanic", "hispanic_share", "race_pct_hispanic"),
  black = c("pct_black", "share_black", "black_share", "race_pct_black", "pct_nonhisp_black", "share_nonhisp_black"),
  asian = c("pct_asian", "share_asian", "asian_share", "race_pct_asian", "pct_nonhisp_asian", "share_nonhisp_asian"),
  aian = c("pct_aian", "share_aian", "aian_share", "race_pct_aian", "pct_native", "share_native", "pct_american_indian", "share_american_indian")
)

race_cols <- lapply(race_candidates, pick_first, nms = names(dt))
if (any(is.na(unlist(race_cols)))) {
  stop("Could not find all race composition columns. Found:\n",
       paste(names(race_cols), unlist(race_cols), sep = " = ", collapse = "\n"))
}

dt[, race_white := safe_num(get(race_cols$white))]
dt[, race_hispanic := safe_num(get(race_cols$hispanic))]
dt[, race_black := safe_num(get(race_cols$black))]
dt[, race_asian := safe_num(get(race_cols$asian))]
dt[, race_aian := safe_num(get(race_cols$aian))]

for (v in c("race_white", "race_hispanic", "race_black", "race_asian", "race_aian")) {
  if (max(dt[[v]], na.rm = TRUE) > 1.5) dt[, (v) := get(v) / 100]
}

popdens_col <- pick_first(
  c("log_pop_density_plus1", "log_population_density_plus1", "log_pop_density",
    "population_density", "pop_density", "pop_density_km2", "persons_per_km2"),
  names(dt)
)

if (is.na(popdens_col)) {
  warning("No population density column found. Population-density models will be skipped.")
  dt[, log_pop_density_plus1 := NA_real_]
} else {
  tmp <- safe_num(dt[[popdens_col]])
  if (grepl("^log_", popdens_col)) dt[, log_pop_density_plus1 := tmp]
  else dt[, log_pop_density_plus1 := log(tmp + 1)]
}

enroll_col <- pick_first(
  c("enrollment_total", "race_total_enrollment_race_sum", "total_enrollment_race_sum", "total_enrollment",
    "enrollment", "membership", "students", "dcd_enroll"),
  names(dt)
)
if (!is.na(enroll_col)) dt[, log_enrollment := log(safe_num(get(enroll_col)) + 1)] else dt[, log_enrollment := NA_real_]

race_terms <- c("race_hispanic", "race_black", "race_asian", "race_aian")
race_labels <- c(
  race_hispanic = "Hispanic share",
  race_black = "Black share",
  race_asian = "Asian share",
  race_aian = "AIAN share"
)

# ------------------------------------------------------------
# 4) OUTCOMES
# ------------------------------------------------------------

exposure_vars <- c(
  "Heat" = "days_heat_eh_paper",
  "Ozone >=70 ppb" = "days_ozone_ge140_ugm3",
  "Smoke >0 ug/m3" = "days_smoke_gt0",
  "Tropical storm" = "days_tc_storm_or_hurricane",
  "Wildfire burn" = "days_wildfire_burn_any",
  "At least 2 hazards" = "primary_days_atleast_2_hazards",
  "At least 3 hazards" = "primary_days_atleast_3_hazards",
  "Exactly 2 hazards" = "primary_days_exactly_2_hazards",
  "Exactly 3 hazards" = "primary_days_exactly_3_hazards"
)

exposure_vars <- exposure_vars[exposure_vars %in% names(dt)]
if (length(exposure_vars) == 0) stop("No exposure outcome variables found.")

for (v in exposure_vars) dt[, (v) := safe_num(get(v))]

# ------------------------------------------------------------
# 5) DESCRIPTIVE QUARTILE ANALYSIS
# ------------------------------------------------------------

race_quartile_vars <- c(
  White = "race_white",
  Hispanic = "race_hispanic",
  Black = "race_black",
  Asian = "race_asian",
  AIAN = "race_aian"
)

for (r in names(race_quartile_vars)) {
  qv <- paste0("q_", tolower(r))
  dt[, (qv) := make_quartiles(get(race_quartile_vars[[r]]))]
}

quartile_summary <- rbindlist(lapply(names(race_quartile_vars), function(r) {
  qv <- paste0("q_", tolower(r))
  rbindlist(lapply(names(exposure_vars), function(lbl) {
    v <- exposure_vars[[lbl]]
    dt[!is.na(get(qv)), .(
      n_district_years = .N,
      n_districts = uniqueN(join_id),
      mean_days = mean(get(v), na.rm = TRUE),
      median_days = median(get(v), na.rm = TRUE),
      p75_days = as.numeric(quantile(get(v), 0.75, na.rm = TRUE)),
      p90_days = as.numeric(quantile(get(v), 0.90, na.rm = TRUE)),
      pct_any = 100 * mean(get(v) > 0, na.rm = TRUE)
    ), by = .(quartile = get(qv))][
      ,
      `:=`(
        race_group = r,
        exposure = lbl,
        variable = v
      )
    ]
  }), fill = TRUE)
}), fill = TRUE)

setorder(quartile_summary, race_group, exposure, quartile)
fwrite(quartile_summary, file.path(tables_dir, "race_quartile_descriptive_summary.csv"))

kw_tests <- rbindlist(lapply(names(race_quartile_vars), function(r) {
  qv <- paste0("q_", tolower(r))
  rbindlist(lapply(names(exposure_vars), function(lbl) {
    v <- exposure_vars[[lbl]]
    dd <- dt[!is.na(get(qv)) & !is.na(get(v)), .(y = get(v), q = factor(get(qv)))]
    if (nrow(dd) < 10 || length(unique(dd$q)) < 2) return(NULL)
    kt <- kruskal.test(y ~ q, data = dd)
    data.table(
      race_group = r,
      exposure = lbl,
      variable = v,
      test = "Kruskal-Wallis",
      statistic = unname(kt$statistic),
      p_value = kt$p.value,
      n = nrow(dd)
    )
  }), fill = TRUE)
}), fill = TRUE)

pairwise_tests <- rbindlist(lapply(names(race_quartile_vars), function(r) {
  qv <- paste0("q_", tolower(r))
  rbindlist(lapply(names(exposure_vars), function(lbl) {
    v <- exposure_vars[[lbl]]
    dd <- dt[!is.na(get(qv)) & !is.na(get(v)), .(y = get(v), q = factor(get(qv)))]
    if (nrow(dd) < 10 || length(unique(dd$q)) < 2) return(NULL)
    wt <- pairwise.wilcox.test(dd$y, dd$q, p.adjust.method = "BH", exact = FALSE)
    mat <- as.data.table(as.table(wt$p.value))
    setnames(mat, c("group1", "group2", "p_value"))
    mat[!is.na(p_value)][
      ,
      `:=`(
        race_group = r,
        exposure = lbl,
        variable = v,
        test = "Pairwise Wilcoxon BH-adjusted"
      )
    ]
  }), fill = TRUE)
}), fill = TRUE)

fwrite(kw_tests, file.path(tables_dir, "race_quartile_kruskal_wallis_tests.csv"))
fwrite(pairwise_tests, file.path(tables_dir, "race_quartile_pairwise_wilcoxon_tests.csv"))

# ------------------------------------------------------------
# 6) REGRESSION MODELS
# ------------------------------------------------------------

all_reg_results <- list()
all_models <- list()

for (lbl in names(exposure_vars)) {
  y <- exposure_vars[[lbl]]

  f1 <- as.formula(paste0(y, " ~ ", paste(race_terms, collapse = " + "), " | state_year"))
  m1 <- run_feols_safe(f1, dt)
  if (!is.null(m1)) {
    all_models[[paste0(y, "_state_year_fe")]] <- m1
    all_reg_results[[length(all_reg_results) + 1]] <- tidy_fixest(m1, "state_year_fe", lbl, "State-year FE")
  }

  if (sum(!is.na(dt$log_pop_density_plus1)) > 0) {
    f2 <- as.formula(paste0(
      y, " ~ ", paste(c(race_terms, "log_pop_density_plus1"), collapse = " + "),
      " | state_year"
    ))
    m2 <- run_feols_safe(f2, dt)
    if (!is.null(m2)) {
      all_models[[paste0(y, "_state_year_fe_popdens")]] <- m2
      all_reg_results[[length(all_reg_results) + 1]] <- tidy_fixest(m2, "state_year_fe_popdens", lbl, "State-year FE + log(pop density + 1)")
    }
  }

  f3 <- as.formula(paste0(
    y, " ~ ", paste(paste0(race_terms, " * year_centered"), collapse = " + "),
    " | state"
  ))
  m3 <- run_feols_safe(f3, dt)
  if (!is.null(m3)) {
    all_models[[paste0(y, "_race_by_year")]] <- m3
    all_reg_results[[length(all_reg_results) + 1]] <- tidy_fixest(m3, "race_by_year", lbl, "Race share × year; state FE")
  }

  f4 <- as.formula(paste0(
    y, " ~ ", paste(race_terms, collapse = " + "),
    " | join_id + state_year"
  ))
  m4 <- run_feols_safe(f4, dt)
  if (!is.null(m4)) {
    all_models[[paste0(y, "_district_fe_state_year_fe")]] <- m4
    all_reg_results[[length(all_reg_results) + 1]] <- tidy_fixest(m4, "district_fe_state_year_fe", lbl, "District FE + state-year FE")
  }

  f5 <- as.formula(paste0(
    y, " ~ (", paste(race_terms, collapse = " + "), ") * nces_urbanicity",
    if (sum(!is.na(dt$log_pop_density_plus1)) > 0) " + log_pop_density_plus1" else "",
    " | join_id + state_year"
  ))
  m5 <- run_feols_safe(f5, dt)
  if (!is.null(m5)) {
    all_models[[paste0(y, "_race_by_urbanicity_district_fe_state_year_fe")]] <- m5
    all_reg_results[[length(all_reg_results) + 1]] <- tidy_fixest(
      m5,
      "race_by_urbanicity_district_fe_state_year_fe",
      lbl,
      "Race × NCES urbanicity; district FE + state-year FE"
    )
  }
}

regression_results <- rbindlist(all_reg_results, fill = TRUE)
regression_results[, race_label := fifelse(term %in% names(race_labels), race_labels[term], term)]
fwrite(regression_results, file.path(tables_dir, "race_disparity_regression_results_all_models.csv"))
saveRDS(all_models, file.path(models_dir, "race_disparity_fixest_models.rds"))

# ------------------------------------------------------------
# 7) STRATIFIED MODELS BY REGION AND NCES URBANICITY
# ------------------------------------------------------------

run_stratified <- function(strat_var, strat_label) {
  groups <- na.omit(unique(dt[[strat_var]]))

  rbindlist(lapply(groups, function(g) {
    dd <- dt[get(strat_var) == g]
    if (nrow(dd) < 100 || uniqueN(dd$join_id) < 25) return(NULL)

    rbindlist(lapply(names(exposure_vars), function(lbl) {
      y <- exposure_vars[[lbl]]
      fml <- as.formula(paste0(
        y, " ~ ", paste(race_terms, collapse = " + "),
        if (sum(!is.na(dd$log_pop_density_plus1)) > 0) " + log_pop_density_plus1" else "",
        " | state_year"
      ))
      mod <- run_feols_safe(fml, dd)
      if (is.null(mod)) return(NULL)

      tidy_fixest(
        mod,
        model_name = paste0("stratified_", strat_var),
        outcome = lbl,
        spec = "State-year FE + log(pop density + 1), stratified",
        group_name = strat_label,
        group_value = as.character(g)
      )
    }), fill = TRUE)
  }), fill = TRUE)
}

region_results <- run_stratified("region", "Census region")
urbanicity_results <- run_stratified("nces_urbanicity", "NCES urbanicity")

stratified_results <- rbindlist(list(region_results, urbanicity_results), fill = TRUE)
stratified_results[, race_label := fifelse(term %in% names(race_labels), race_labels[term], term)]
fwrite(stratified_results, file.path(tables_dir, "race_disparity_stratified_results_region_nces.csv"))

# ------------------------------------------------------------
# 8) WORD-READY TABLES S8-S15 + FIGURES + DIAGNOSTICS
# ------------------------------------------------------------

main_terms <- race_terms

clean_sig <- function(x) {
  x <- as.character(x)
  x <- gsub("‚Ä†", "†", x)
  x
}

fmt_p <- function(p) {
  fifelse(is.na(p), "", fifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}

fmt_est <- function(est, se, p) {
  paste0(sprintf("%.3f", est), " (", sprintf("%.3f", se), ")", clean_sig(sig_stars(p)))
}

save_word_table <- function(x, name) {
  fwrite(x, file.path(tables_dir, paste0(name, ".csv")))
  fwrite(x, file.path(tables_dir, paste0(name, ".txt")), sep = "\t")
}

race_from_term <- function(term) {
  fifelse(grepl("race_hispanic", term), "Hispanic",
          fifelse(grepl("race_black", term), "Black",
                  fifelse(grepl("race_asian", term), "Asian",
                          fifelse(grepl("race_aian", term), "AIAN", NA_character_))))
}

race_col_order <- c("Hispanic", "Black", "Asian", "AIAN")

outcome_order <- c(
  "Heat",
  "Ozone >=70 ppb",
  "Smoke >0 ug/m3",
  "Tropical storm",
  "Wildfire burn",
  "At least 2 hazards",
  "At least 3 hazards",
  "Exactly 2 hazards",
  "Exactly 3 hazards"
)
outcome_order <- outcome_order[outcome_order %in% names(exposure_vars)]

# -----------------------------
# Table S8
# -----------------------------

table_s8_long <- copy(quartile_summary)
table_s8_long[, cell := paste0(
  sprintf("%.2f", mean_days),
  " [median ", sprintf("%.2f", median_days),
  "; P90 ", sprintf("%.2f", p90_days),
  "; any ", sprintf("%.1f", pct_any), "%]"
)]

table_s8 <- dcast(
  table_s8_long,
  race_group + exposure ~ paste0("Q", quartile),
  value.var = "cell"
)

setnames(table_s8, c("race_group", "exposure"), c("Race group", "Outcome"))
table_s8[, Outcome := factor(Outcome, levels = outcome_order)]
setorder(table_s8, `Race group`, Outcome)
table_s8[, Outcome := as.character(Outcome)]
save_word_table(table_s8, "Table_S8_descriptive_quartile_gradients_word_ready")

# -----------------------------
# Table S9
# -----------------------------

pairwise_summary <- pairwise_tests[
  ,
  .(
    `Pairwise comparisons p<0.05` = sum(p_value < 0.05, na.rm = TRUE),
    `Pairwise comparisons p<0.10` = sum(p_value < 0.10, na.rm = TRUE),
    `Total pairwise comparisons` = .N
  ),
  by = .(race_group, exposure)
]

table_s9 <- merge(
  kw_tests[
    ,
    .(
      race_group,
      exposure,
      `Kruskal-Wallis statistic` = round(statistic, 2),
      `Kruskal-Wallis p-value` = fmt_p(p_value),
      n
    )
  ],
  pairwise_summary,
  by = c("race_group", "exposure"),
  all.x = TRUE
)

setnames(table_s9, c("race_group", "exposure", "n"), c("Race group", "Outcome", "N"))
table_s9[, Outcome := factor(Outcome, levels = outcome_order)]
setorder(table_s9, `Race group`, Outcome)
table_s9[, Outcome := as.character(Outcome)]
save_word_table(table_s9, "Table_S9_quartile_distribution_tests_word_ready")

# -----------------------------
# Regression table helper
# -----------------------------

make_race_coef_table <- function(results_dt, model_filter, table_name) {
  tmp <- copy(results_dt[model_name == model_filter & term %in% names(race_labels)])

  if (nrow(tmp) == 0) {
    warning("No rows found for model_name = ", model_filter)
    return(data.table())
  }

  tmp[, race_group := factor(race_from_term(term), levels = race_col_order)]
  tmp[, cell := fmt_est(estimate, std_error, p_value)]
  tmp[, outcome := factor(outcome, levels = outcome_order)]

  out <- dcast(tmp, outcome ~ race_group, value.var = "cell")
  setnames(out, "outcome", "Outcome")
  setorder(out, Outcome)
  out[, Outcome := as.character(Outcome)]

  save_word_table(out, table_name)
  out
}

# -----------------------------
# Tables S10-S11
# -----------------------------

table_s10 <- make_race_coef_table(
  regression_results,
  "state_year_fe_popdens",
  "Table_S10_state_year_FE_popdensity_word_ready"
)

table_s11 <- make_race_coef_table(
  regression_results,
  "district_fe_state_year_fe",
  "Table_S11_district_FE_state_year_FE_word_ready"
)

# -----------------------------
# Table S12: race-by-year
# -----------------------------

table_s12_long <- copy(regression_results[
  model_name == "race_by_year" &
    grepl("race_", term) &
    grepl("year_centered", term)
])

table_s12_long[, race_group := factor(race_from_term(term), levels = race_col_order)]
table_s12_long[, cell := fmt_est(estimate, std_error, p_value)]
table_s12_long[, outcome := factor(outcome, levels = outcome_order)]

table_s12 <- dcast(table_s12_long, outcome ~ race_group, value.var = "cell")
setnames(table_s12, "outcome", "Outcome")
setorder(table_s12, Outcome)
table_s12[, Outcome := as.character(Outcome)]
save_word_table(table_s12, "Table_S12_race_by_year_interactions_word_ready")

# -----------------------------
# Table S13: region-stratified
# -----------------------------

table_s13_long <- copy(stratified_results[
  group_name == "Census region" &
    term %in% names(race_labels)
])

table_s13_long[, race_group := factor(race_from_term(term), levels = race_col_order)]
table_s13_long[, cell := fmt_est(estimate, std_error, p_value)]
table_s13_long[, outcome := factor(outcome, levels = outcome_order)]
table_s13_long[, group_value := factor(group_value, levels = c("South", "West", "Northeast", "Midwest"))]

table_s13 <- dcast(table_s13_long, group_value + outcome ~ race_group, value.var = "cell")
setnames(table_s13, c("group_value", "outcome"), c("Region", "Outcome"))
setorder(table_s13, Region, Outcome)
table_s13[, Outcome := as.character(Outcome)]
save_word_table(table_s13, "Table_S13_region_stratified_models_word_ready")

# -----------------------------
# Table S14: race-by-NCES urbanicity interaction
# -----------------------------

urban_int <- copy(regression_results[
  model_name == "race_by_urbanicity_district_fe_state_year_fe" &
    grepl("^race_", term)
])

urban_int[, race_group := race_from_term(term)]
urban_int[, urbanicity_contrast := fifelse(
  grepl("nces_urbanicitySuburb", term), "Suburb interaction",
  fifelse(grepl("nces_urbanicityTown", term), "Town interaction",
          fifelse(grepl("nces_urbanicityRural", term), "Rural interaction", "City main effect"))
)]

urban_int[, cell := fmt_est(estimate, std_error, p_value)]
urban_int[, outcome := factor(outcome, levels = outcome_order)]
urban_int[, race_group := factor(race_group, levels = race_col_order)]
urban_int[, urbanicity_contrast := factor(
  urbanicity_contrast,
  levels = c("City main effect", "Suburb interaction", "Town interaction", "Rural interaction")
)]

table_s14 <- dcast(
  urban_int,
  race_group + outcome ~ urbanicity_contrast,
  value.var = "cell"
)

setnames(table_s14, c("race_group", "outcome"), c("Race group", "Outcome"))
setorder(table_s14, `Race group`, Outcome)
table_s14[, Outcome := as.character(Outcome)]
save_word_table(table_s14, "Table_S14_race_by_NCES_urbanicity_interactions_word_ready")

# -----------------------------
# Table S15: NCES urbanicity-stratified
# -----------------------------

table_s15_long <- copy(stratified_results[
  group_name == "NCES urbanicity" &
    term %in% names(race_labels)
])

table_s15_long[, race_group := factor(race_from_term(term), levels = race_col_order)]
table_s15_long[, cell := fmt_est(estimate, std_error, p_value)]
table_s15_long[, outcome := factor(outcome, levels = outcome_order)]
table_s15_long[, group_value := factor(group_value, levels = c("City", "Suburb", "Town", "Rural"))]

table_s15 <- dcast(table_s15_long, group_value + outcome ~ race_group, value.var = "cell")
setnames(table_s15, c("group_value", "outcome"), c("NCES urbanicity", "Outcome"))
setorder(table_s15, `NCES urbanicity`, Outcome)
table_s15[, Outcome := as.character(Outcome)]
save_word_table(table_s15, "Table_S15_NCES_urbanicity_stratified_models_word_ready")

# -----------------------------
# Captions S8-S15
# -----------------------------

captions_s8_s15 <- data.table(
  Table = paste0("Table S", 8:15),
  Caption = c(
    paste0("Descriptive exposure gradients across quartiles of district racial/ethnic composition, ", WINDOW_LABEL, ". Values show mean annual exposure days [median; P90; percentage with any exposure]."),
    "Kruskal-Wallis and pairwise Wilcoxon tests for differences in exposure distributions across racial/ethnic composition quartiles. Pairwise p-values are Benjamini-Hochberg adjusted.",
    "State-year fixed-effects models of racial/ethnic composition and climate hazard exposure, controlling for log(population density + 1). White student share is omitted as the reference category.",
    "District fixed-effects models with state-year fixed effects estimating associations between racial/ethnic composition and climate hazard exposure. White student share is omitted as the reference category.",
    "Race-by-year interaction models estimating whether exposure trends changed differentially by district racial/ethnic composition. Positive coefficients indicate faster annual increases in exposure.",
    "Region-stratified associations between district racial/ethnic composition and climate hazard exposure. Models include state-year fixed effects and log(population density + 1).",
    "Race-by-NCES urbanicity interaction models of climate hazard exposure. District fixed-effects models with state-year fixed effects; City districts and White student share are omitted reference categories.",
    "NCES urbanicity-stratified associations between district racial/ethnic composition and climate hazard exposure. Models include state-year fixed effects and log(population density + 1)."
  )
)

save_word_table(captions_s8_s15, "Table_S8_to_S15_captions_word_ready")

# ------------------------------------------------------------
# 9) FIGURES
# ------------------------------------------------------------

plot_outcomes <- c(
  "Heat",
  "Ozone >=70 ppb",
  "Smoke >0 ug/m3",
  "At least 2 hazards",
  "At least 3 hazards"
)
plot_outcomes <- plot_outcomes[plot_outcomes %in% names(exposure_vars)]

# Figure A: descriptive quartile gradients
quartile_plot_dt <- quartile_summary[
  exposure %in% plot_outcomes &
    race_group %in% c("White", "Hispanic", "Black", "Asian", "AIAN")
]

p_quartile <- ggplot(
  quartile_plot_dt,
  aes(x = factor(quartile), y = mean_days, group = race_group, color = race_group)
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2) +
  facet_wrap(~exposure, scales = "free_y", ncol = 3) +
  labs(
    title = "Descriptive exposure gradients across racial/ethnic composition quartiles",
    subtitle = "Quartile 1 = lowest district share; Quartile 4 = highest district share",
    x = "Race/ethnicity share quartile",
    y = "Mean annual exposure days",
    color = "Quartile variable"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom"
  )

ggsave(file.path(fig_dir, "figure_race_quartile_descriptive_gradients.png"), p_quartile, width = 13, height = 8, dpi = 300, bg = "white")
ggsave(file.path(fig_dir, "figure_race_quartile_descriptive_gradients.pdf"), p_quartile, width = 13, height = 8, bg = "white")

# Figure B: controlled national estimates
# Race shares run from 0 to 1. The figures show estimates and intervals per 10 percentage points, as the text does.
per10 <- function(x) {
  x <- copy(x)[, `:=`(estimate = estimate / 10, std_error = std_error / 10)]
  x[, k := ci_mult(estimate, std_error, p_value)][, `:=`(ci_low = estimate - k * std_error, ci_high = estimate + k * std_error)][]
}

coef_plot_dt <- copy(regression_results[
  model_name == "state_year_fe_popdens" &
    term %in% main_terms &
    outcome %in% plot_outcomes
])

coef_plot_dt[, race_label := factor(race_labels[term], levels = race_labels)]

coef_plot_dt <- per10(coef_plot_dt)
p_coef <- ggplot(coef_plot_dt, aes(x = estimate, y = race_label)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = ci_low, xmax = ci_high)) +
  facet_wrap(~storm_label(outcome), scales = "free_x", ncol = 3) +
  labs(
    title = "Controlled associations between racial/ethnic composition and hazard exposure",
    subtitle = "State-year fixed effects + log(population density + 1); White share omitted as reference",
    x = "Difference in annual exposure days per 10-point higher student share",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

ggsave(file.path(fig_dir, "figure_controlled_race_coefficients_state_year_popdensity.png"), p_coef, width = 13, height = 8, dpi = 300, bg = "white")
ggsave(file.path(fig_dir, "figure_controlled_race_coefficients_state_year_popdensity.pdf"), p_coef, width = 13, height = 8, bg = "white")

# Figure C: race-by-year interaction
year_plot_dt <- copy(regression_results[
  model_name == "race_by_year" &
    grepl("race_", term) &
    grepl("year_centered", term) &
    outcome %in% plot_outcomes
])

year_plot_dt[, race_term := fifelse(
  grepl("race_hispanic", term), "race_hispanic",
  fifelse(grepl("race_black", term), "race_black",
          fifelse(grepl("race_asian", term), "race_asian",
                  fifelse(grepl("race_aian", term), "race_aian", NA_character_)))
)]

year_plot_dt[, race_label := factor(race_labels[race_term], levels = race_labels)]

year_plot_dt <- per10(year_plot_dt)
p_year <- ggplot(year_plot_dt, aes(x = estimate, y = race_label)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = ci_low, xmax = ci_high)) +
  facet_wrap(~storm_label(outcome), scales = "free_x", ncol = 3) +
  labs(
    title = "Race/ethnicity-by-year interactions in hazard exposure",
    subtitle = "Positive estimates indicate faster annual increases in districts serving larger shares of the group",
    x = "Additional annual change in exposure days per 10-point higher student share",
    y = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

ggsave(file.path(fig_dir, "figure_race_by_year_interactions.png"), p_year, width = 13, height = 8, dpi = 300, bg = "white")
ggsave(file.path(fig_dir, "figure_race_by_year_interactions.pdf"), p_year, width = 13, height = 8, bg = "white")

# ------------------------------------------------------------
# MAIN TEXT FIGURE 5: CONTROLLED DISPARITIES + CHANGE OVER TIME
# ------------------------------------------------------------

p5a <- p_coef +
  labs(
    title = "A. Controlled associations",
    subtitle = "State-year FE + log(population density + 1); White share omitted"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10)
  )

p5b <- p_year +
  labs(
    title = "B. Race/ethnicity-by-year interactions",
    subtitle = "Positive estimates indicate faster annual increases in exposure"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    plot.subtitle = element_text(size = 10)
  )

figure5_main <- p5a / p5b +
  plot_annotation(
    title = "Racial and ethnic disparities in school district climate hazard exposure",
    subtitle = "Panel A shows adjusted associations with annual exposure; Panel B shows whether exposure increased faster over time by district racial/ethnic composition.",
    theme = theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(size = 11)
    )
  )

ggsave(
  file.path(fig_dir, "Figure5_race_disparities_controlled_and_temporal.png"),
  figure5_main,
  width = 14,
  height = 15,
  dpi = 300,
  bg = "white"
)

ggsave(
  file.path(fig_dir, "Figure5_race_disparities_controlled_and_temporal.pdf"),
  figure5_main,
  width = 14,
  height = 15,
  bg = "white"
)

cat("\nMain-text Figure 5 saved:\n")
cat(file.path(fig_dir, "Figure5_race_disparities_controlled_and_temporal.png"), "\n")
cat(file.path(fig_dir, "Figure5_race_disparities_controlled_and_temporal.pdf"), "\n")

# Figure D: race × urbanicity interactions
urban_plot_dt <- copy(regression_results[
  model_name == "race_by_urbanicity_district_fe_state_year_fe" &
    grepl("^race_", term) &
    outcome %in% plot_outcomes
])

urban_plot_dt[, race_group := fifelse(
  grepl("race_hispanic", term), "Hispanic share",
  fifelse(grepl("race_black", term), "Black share",
          fifelse(grepl("race_asian", term), "Asian share",
                  fifelse(grepl("race_aian", term), "AIAN share", NA_character_)))
)]

urban_plot_dt[, urbanicity_term := fifelse(
  grepl("nces_urbanicitySuburb", term), "Suburb interaction",
  fifelse(grepl("nces_urbanicityTown", term), "Town interaction",
          fifelse(grepl("nces_urbanicityRural", term), "Rural interaction", "City main effect"))
)]

urban_plot_dt[, race_group := factor(race_group, levels = race_labels)]
urban_plot_dt[, urbanicity_term := factor(
  urbanicity_term,
  levels = c("City main effect", "Suburb interaction", "Town interaction", "Rural interaction")
)]

urban_plot_dt <- per10(urban_plot_dt)
p_urban <- ggplot(urban_plot_dt, aes(x = estimate, y = urbanicity_term)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = ci_low, xmax = ci_high)) +
  facet_grid(race_group ~ storm_label(outcome, wrap = TRUE), scales = "free_x") +
  labs(
    title = "Race/ethnicity × NCES urbanicity interactions",
    subtitle = "District FE + state-year FE; City is the reference urbanicity category",
    x = "Annual exposure days per 10-point higher student share",
    y = NULL
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

ggsave(file.path(fig_dir, "figure_race_by_nces_urbanicity_interactions.png"), p_urban, width = 15, height = 10, dpi = 300, bg = "white")
ggsave(file.path(fig_dir, "figure_race_by_nces_urbanicity_interactions.pdf"), p_urban, width = 15, height = 10, bg = "white")

# Figure E: region-stratified estimates
region_plot_dt <- copy(stratified_results[
  group_name == "Census region" &
    term %in% main_terms &
    outcome %in% plot_outcomes
])

region_plot_dt[, race_label := factor(race_labels[term], levels = race_labels)]
region_plot_dt[, group_value := factor(group_value, levels = c("South", "West", "Northeast", "Midwest"))]

region_plot_dt <- per10(region_plot_dt)
p_region <- ggplot(region_plot_dt, aes(x = estimate, y = race_label)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = ci_low, xmax = ci_high)) +
  facet_grid(group_value ~ storm_label(outcome, wrap = TRUE), scales = "free_x") +
  labs(
    title = "Region-stratified racial/ethnic associations with hazard exposure",
    subtitle = "State-year FE + log(population density + 1)",
    x = "Annual exposure days per 10-point higher student share",
    y = NULL
  ) +
  theme_minimal(base_size = 10) +
  theme(
    plot.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold")
  )

ggsave(file.path(fig_dir, "figure_region_stratified_race_coefficients.png"), p_region, width = 15, height = 10, dpi = 300, bg = "white")
ggsave(file.path(fig_dir, "figure_region_stratified_race_coefficients.pdf"), p_region, width = 15, height = 10, bg = "white")

# ------------------------------------------------------------
# 10) DIAGNOSTICS
# ------------------------------------------------------------

diagnostics <- data.table(
  item = c(
    "input_used",
    "n_rows",
    "n_districts",
    "years",
    "race_white_col",
    "race_hispanic_col",
    "race_black_col",
    "race_asian_col",
    "race_aian_col",
    "nces_col",
    "population_density_col",
    "enrollment_col",
    "exposure_vars",
    "interaction_reference_group",
    "geography_filter"
  ),
  value = c(
    input_used,
    as.character(nrow(dt)),
    as.character(uniqueN(dt$join_id)),
    paste(range(dt$year, na.rm = TRUE), collapse = "-"),
    race_cols$white,
    race_cols$hispanic,
    race_cols$black,
    race_cols$asian,
    race_cols$aian,
    nces_col,
    ifelse(is.na(popdens_col), "NONE", popdens_col),
    ifelse(is.na(enroll_col), "NONE", enroll_col),
    paste(names(exposure_vars), unname(exposure_vars), sep = "=", collapse = "; "),
    "White share omitted; City omitted for urbanicity interactions",
    "Contiguous U.S. + DC only; Alaska, Hawaii, and Puerto Rico removed."
  )
)

fwrite(diagnostics, file.path(tables_dir, "CHECK_race_disparity_diagnostics.csv"))

cat("\nDONE: updated race-disparity analyses complete.\n")
cat("Output directory: ", out_dir, "\n", sep = "")

cat("\nWord-ready tables:\n")
cat(file.path(tables_dir, "Table_S8_descriptive_quartile_gradients_word_ready.txt"), "\n")
cat(file.path(tables_dir, "Table_S9_quartile_distribution_tests_word_ready.txt"), "\n")
cat(file.path(tables_dir, "Table_S10_state_year_FE_popdensity_word_ready.txt"), "\n")
cat(file.path(tables_dir, "Table_S11_district_FE_state_year_FE_word_ready.txt"), "\n")
cat(file.path(tables_dir, "Table_S12_race_by_year_interactions_word_ready.txt"), "\n")
cat(file.path(tables_dir, "Table_S13_region_stratified_models_word_ready.txt"), "\n")
cat(file.path(tables_dir, "Table_S14_race_by_NCES_urbanicity_interactions_word_ready.txt"), "\n")
cat(file.path(tables_dir, "Table_S15_NCES_urbanicity_stratified_models_word_ready.txt"), "\n")

cat("\nFigures:\n")
cat(file.path(fig_dir, "figure_race_quartile_descriptive_gradients.png"), "\n")
cat(file.path(fig_dir, "figure_controlled_race_coefficients_state_year_popdensity.png"), "\n")
cat(file.path(fig_dir, "figure_race_by_year_interactions.png"), "\n")
cat(file.path(fig_dir, "figure_race_by_nces_urbanicity_interactions.png"), "\n")
cat(file.path(fig_dir, "figure_region_stratified_race_coefficients.png"), "\n")
