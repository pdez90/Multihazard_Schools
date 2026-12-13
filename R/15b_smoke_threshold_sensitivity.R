# ============================================================
# 15b_smoke_threshold_sensitivity.R
# Smoke sensitivity analyses, 2010-2023, following Hu et al. (2025, Science Advances):
#   main      smoke day when smoke PM2.5 is above 0 ug/m3, hazards co-occur on the same day
#   smoke >5  smoke day when smoke PM2.5 is above 5 ug/m3 (also the threshold of the original Rmd)
#   2-day     smoke >0, but two hazards count as co-occurring when they fall on the same day or
#             on adjacent days (run steps 08-15 with COEXP_DAYS=2)
#
# Run steps 08-15 with SMOKE_MAIN=gt5 first (see R/00_config.R). That run writes to a
# parallel folder ending _smokegt5 in which the smoke flag of the primary hazard set uses
# the >5 rule, so smoke days and every 2+ and 3+ hazard count follow it. Heat, ozone,
# storm and burn days are the same as in the main run, so only the smoke rule differs.
# The 2-day run (COEXP_DAYS=2) writes to a folder ending
# _window2day. This script sets the headline numbers from the three runs side by side.
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
})

main_dir <- file.path(DERIVED_DIR, "coexposure_outputs_liu")
gt5_dir  <- file.path(DERIVED_DIR, "coexposure_outputs_liu_smokegt5")
win_dir  <- file.path(DERIVED_DIR, "coexposure_outputs_liu_window2day")
rev_dir  <- file.path(OUTPUT_DIR, "revision")
if (!dir.exists(file.path(gt5_dir, "final_analytic_panel"))) stop("Run steps 08-15 with SMOKE_MAIN=gt5 first.")

rd <- function(path) if (file.exists(path)) fread(path) else data.table()
tag <- "2010_2023"
paths <- function(d, rev) list(
  panel = file.path(d, "final_analytic_panel", "district_year_final_analytic_panel.fst"),
  s4    = file.path(d, "final_analytic_panel", "updated_results_exposure_trends", "Table_S4_panel_FE_annual_trends.csv"),
  race  = file.path(d, paste0("race_disparity_outputs_", tag, "_CONUS_DC_UPDATED"), "tables", "race_disparity_regression_results_all_models.csv"),
  fin   = file.path(d, "final_analytic_panel", "national_finance_heterogeneity_analysis_UPDATED", "tables", "Table_National_finance_hazard_models_long.csv"),
  oe    = file.path(rev, "D_observed_vs_expected_coexposure.csv"),
  oep   = file.path(rev, "D_observed_vs_expected_pairs.csv"))
P <- list(main = paths(main_dir, rev_dir), gt5 = paths(gt5_dir, file.path(rev_dir, "smoke_gt5")),
          win = paths(win_dir, file.path(rev_dir, "window2day")))
# Observed against expected co-exposure compares same-day hazards, so it has no 2-day version.
P$win$oe <- P$win$oep <- ""

one_run <- function(p) {
  out <- list()
  add <- function(section, measure, est, se = NA_real_, pv = NA_real_) {
    out[[length(out) + 1L]] <<- data.table(section, measure, estimate = as.numeric(est)[1],
                                           se = as.numeric(se)[1], p = as.numeric(pv)[1])
  }
  d <- as.data.table(read_fst(p$panel, columns = c("join_id", "year", "state_fips", "days_smoke_gt0",
                                                   "primary_days_atleast_2_hazards", "primary_days_atleast_3_hazards")))
  d <- d[year %in% MAIN_YEARS & !(state_fips %in% c("02", "15", "72"))]
  for (y in c(2010, 2023)) {
    add("Smoke days", sprintf("Mean smoke days per district, %d", y), d[year == y, mean(days_smoke_gt0, na.rm = TRUE)])
    add("Smoke days", sprintf("Districts with at least one smoke day, %d (%%)", y), d[year == y, 100 * mean(days_smoke_gt0 > 0, na.rm = TRUE)])
  }
  add("Smoke days", "Mean smoke days per district-year, 2010-2023", d[, mean(days_smoke_gt0, na.rm = TRUE)])
  add("Multiple hazards", "Mean days with 2+ hazards per district-year", d[, mean(primary_days_atleast_2_hazards, na.rm = TRUE)])
  add("Multiple hazards", "Mean days with 3+ hazards per district-year", d[, mean(primary_days_atleast_3_hazards, na.rm = TRUE)])

  s4 <- rd(p$s4)
  for (v in c(smoke = "days_smoke_gt0", two = "primary_days_atleast_2_hazards", three = "primary_days_atleast_3_hazards")) {
    r <- s4[variable == v]
    lab <- c(days_smoke_gt0 = "smoke days", primary_days_atleast_2_hazards = "days with 2+ hazards",
             primary_days_atleast_3_hazards = "days with 3+ hazards")[[v]]
    if (nrow(r)) add("Trends (district FE)", paste("Annual change,", lab), r$annual_change_days, r$std_error, r$p_value)
  }

  oe <- rd(p$oe)
  if (nrow(oe)) {
    r <- oe[is.na(year) | as.character(year) == ""][1]
    add("Observed vs expected", "Days with 2+ hazards, observed / expected", r$ratio_2plus)
    add("Observed vs expected", "Days with 3+ hazards, observed / expected", r$ratio_3plus)
  }
  oep <- rd(p$oep)
  if (nrow(oep) && "pair" %in% names(oep)) {
    rr <- oep[grepl("smoke", pair, ignore.case = TRUE)]
    if ("year" %in% names(rr)) rr <- rr[is.na(year) | year == ""]
    if ("ratio" %in% names(rr)) for (k in seq_len(nrow(rr))) add("Observed vs expected", paste0(rr$pair[k], ", observed / expected"), rr$ratio[k])
  }

  race <- rd(p$race)
  race <- race[model_name == "state_year_fe_popdens" & group_name == "National"]   # main race model
  grp <- c(race_hispanic = "Hispanic", race_black = "Black", race_asian = "Asian", race_aian = "American Indian and Alaska Native")
  for (o in c("Smoke >0 ug/m3", "At least 2 hazards", "At least 3 hazards")) for (g in names(grp)) {
    r <- race[outcome == o & term == g]
    ol <- c(`Smoke >0 ug/m3` = "smoke days", `At least 2 hazards` = "days with 2+ hazards", `At least 3 hazards` = "days with 3+ hazards")[[o]]
    if (nrow(r)) add("Race (state-year FE + log density)", sprintf("%s share and %s", grp[[g]], ol), r$estimate, r$std_error, r$p_value)
  }
  ry <- rd(p$race)[model_name == "race_by_year" & group_name == "National"]
  for (o in c("Smoke >0 ug/m3", "At least 2 hazards")) for (g in c("race_hispanic", "race_black")) {
    r <- ry[outcome == o & grepl(g, term) & grepl("year_centered", term)]
    ol <- c(`Smoke >0 ug/m3` = "smoke days", `At least 2 hazards` = "days with 2+ hazards")[[o]]
    if (nrow(r)) add("Race x year", sprintf("%s share x year, %s", grp[[g]], ol), r$estimate, r$std_error, r$p_value)
  }

  fin <- rd(p$fin)[status == "ok"]
  for (h in c(smoke = "days_smoke_gt0", two = "primary_days_atleast_2_hazards", three = "primary_days_atleast_3_hazards")) {
    hl <- c(days_smoke_gt0 = "Smoke day", primary_days_atleast_2_hazards = "Day with 2+ hazards",
            primary_days_atleast_3_hazards = "Day with 3+ hazards")[[h]]
    for (o in c("rev_total_pp", "rev_local_pp", "rev_local_prop_tax_pp", "rev_state_pp", "rev_fed_pp", "outlay_capital_total_pp")) {
      r <- fin[hazard == h & outcome == o]
      if (nrow(r)) add("Finance (2020 dollars per pupil)", sprintf("%s, %s", hl, tolower(r$outcome_label[1])), r$estimate, r$se, r$p)
    }
  }
  rbindlist(out)
}

m <- one_run(P$main)
g <- one_run(P$gt5)
tab <- merge(m[, .(section, measure, smoke_gt0 = estimate, smoke_gt0_se = se, smoke_gt0_p = p)],
             g[, .(section, measure, smoke_gt5 = estimate, smoke_gt5_se = se, smoke_gt5_p = p)],
             by = c("section", "measure"), all = TRUE, sort = FALSE)
if (file.exists(P$win$panel)) {
  w <- one_run(P$win)
  tab <- merge(tab, w[, .(section, measure, window2day = estimate, window2day_se = se, window2day_p = p)],
               by = c("section", "measure"), all.x = TRUE, sort = FALSE)
} else tab[, `:=`(window2day = NA_real_, window2day_se = NA_real_, window2day_p = NA_real_)]
tab[, same_sign := sign(smoke_gt0) == sign(smoke_gt5)]
tab[, both_p_lt_0.05 := smoke_gt0_p < 0.05 & smoke_gt5_p < 0.05]
tab[, same_sign_window := sign(smoke_gt0) == sign(window2day)]
fwrite(tab, file.path(rev_dir, "Table_SI_smoke_threshold_sensitivity.csv"))

fmt <- function(e, s, p) ifelse(is.na(e), "", ifelse(is.na(s), formatC(e, digits = 3, format = "fg", flag = "#"),
  sprintf("%s (%s)%s", formatC(e, digits = 3, format = "fg", flag = "#"), formatC(s, digits = 2, format = "fg", flag = "#"),
          ifelse(is.na(p), "", ifelse(p < 0.001, "***", ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", "")))))))
word <- tab[, .(Section = section, Measure = measure,
                `Smoke > 0 ug/m3 (main)` = fmt(smoke_gt0, smoke_gt0_se, smoke_gt0_p),
                `Smoke > 5 ug/m3` = fmt(smoke_gt5, smoke_gt5_se, smoke_gt5_p),
                `Same or adjacent day` = fmt(window2day, window2day_se, window2day_p))]
fwrite(word, file.path(rev_dir, "Table_SI_smoke_threshold_sensitivity_word_ready.csv"))
writeLines(c(
  "Table SI. Smoke sensitivity analyses following Hu et al. (2025), contiguous US, 2010-2023 (finance 2010-2020, because federal finance data end in 2020).",
  "The main analysis counts a smoke day when smoke PM2.5 (Childs et al. 2022) in the 10 km grid cell at the district's centroid is above 0 ug/m3. The second column requires more than 5 ug/m3.",
  "In the first two columns, days with 2+ and 3+ hazards use that column's smoke rule. Heat, ozone, tropical storm and wildfire burn days are the same in every column.",
  "The third column keeps the main smoke rule but counts two hazards as co-occurring when they fall on the same day or on adjacent days, as in Hu et al. (2025). Single-hazard counts do not change, and observed against expected ratios have no 2-day version.",
  "Race models use state-by-year fixed effects and log population density, as in the main race models, with SEs clustered by district.",
  "Estimates show the coefficient with its standard error in parentheses. * p < 0.05, ** p < 0.01, *** p < 0.001. Finance values are in 2020 dollars per pupil.",
  "Heat days: days when the district's daily maximum temperature (PRISM, 800 m, averaged over the district) reached both 90 F and the district's own 95th percentile for May to September 2010-2014."),
  file.path(rev_dir, "Table_SI_smoke_threshold_sensitivity_notes.txt"))
print(word, nrows = 200)
