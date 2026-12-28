# 15k: robustness of the headline finance results
#
# Re-estimates the national finance models of R/14_national_finance.R for five headline outcomes
# (total revenue, property tax revenue, state revenue, capital outlay and long-term debt issued,
# all per pupil in 2020 dollars) against days with 2+ and 3+ hazards, under:
#   main          state and year fixed effects (as in R/14)
#   state_year    state-by-year fixed effects
#   county_year   county and year fixed effects
#   main_no2012   state and year fixed effects, 2012 left out
#   county_no2012 county and year fixed effects, 2012 left out
# Every model keeps the controls of R/14 (log population density and NCES urbanicity) and clusters
# standard errors by state (NAT_CL in R/00_config.R). Benjamini-Hochberg q-values are computed within each specification
# across its ten outcome-by-hazard models.
#
# Output: output/revision/finance_robustness/finance_robustness.csv and finance_2012_share.csv
# Run from the repository root:  Rscript R/15k_finance_robustness.R

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(data.table); library(fst); library(fixest) })
setFixest_nthreads(2)

panel_fst <- file.path(DERIVED_DIR, COEXP_SUBDIR, "final_analytic_panel",
                       "district_year_final_analytic_panel_directory_dcd.fst")
out_dir <- here::here("output", "revision", "finance_robustness")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

outcomes <- c(rev_total_pp = "Total revenue per pupil",
              rev_local_prop_tax_pp = "Property tax revenue per pupil",
              rev_state_pp = "State revenue per pupil",
              outlay_capital_total_pp = "Capital outlay per pupil",
              debt_longterm_issued_pp = "Long-term debt issued per pupil")
hazards <- c(primary_days_atleast_2_hazards = "Days with 2+ hazards",
             primary_days_atleast_3_hazards = "Days with 3+ hazards")

cols <- c("join_id", "year", "log_pop_density", "nces_locale_group4", "ccd_dir_county_code",
          names(outcomes), names(hazards))
d <- as.data.table(read_fst(panel_fst, columns = cols))
d[, join_id := sprintf("%07d", as.integer(gsub("[^0-9]", "", as.character(join_id))))]
d[, year := as.integer(year)]
d[, state_fips := substr(join_id, 1, 2)]
d <- d[!state_fips %in% c("02", "15", "72") & year %in% FINANCE_YEARS]
d[, nces_urbanicity_4cat := fcase(grepl("city", tolower(nces_locale_group4)), "City",
                                  grepl("suburb", tolower(nces_locale_group4)), "Suburb",
                                  grepl("town", tolower(nces_locale_group4)), "Town",
                                  grepl("rural", tolower(nces_locale_group4)), "Rural")]
d[, county := as.character(ccd_dir_county_code)]
d[county %in% c("", "NA"), county := NA_character_]
for (v in names(outcomes)) d[, (v) := as.numeric(get(v)) * to_2020_factor(year)]
for (v in names(hazards)) d[, (v) := as.numeric(get(v))]

specs <- list(
  main          = list(fe = "state_fips + year",  years = FINANCE_YEARS, label = "State and year FE (main)"),
  state_year    = list(fe = "state_fips^year",    years = FINANCE_YEARS, label = "State-by-year FE"),
  county_year   = list(fe = "county + year",      years = FINANCE_YEARS, label = "County and year FE"),
  main_no2012   = list(fe = "state_fips + year",  years = setdiff(FINANCE_YEARS, 2012), label = "State and year FE, without 2012"),
  county_no2012 = list(fe = "county + year",      years = setdiff(FINANCE_YEARS, 2012), label = "County and year FE, without 2012")
)

run <- function(y, x, s) {
  z <- d[year %in% s$years, c(y, x, "join_id", "state_fips", "year", "county",
                              "log_pop_density", "nces_urbanicity_4cat"), with = FALSE]
  z <- z[complete.cases(z) & is.finite(get(y)) & is.finite(get(x))]
  f <- as.formula(paste0(y, " ~ ", x, " + log_pop_density + i(nces_urbanicity_4cat) | ", s$fe))
  m <- feols(f, data = z, cluster = NAT_CL)
  ct <- coeftable(m)
  data.table(outcome = y, hazard = x, n_obs = nobs(m), n_districts = uniqueN(z$join_id),
             estimate = ct[x, "Estimate"], se = ct[x, "Std. Error"], p = ct[x, "Pr(>|t|)"])
}

res <- rbindlist(lapply(names(specs), function(k) {
  s <- specs[[k]]
  r <- rbindlist(lapply(names(outcomes), function(y) rbindlist(lapply(names(hazards), function(x) run(y, x, s)))))
  r[, `:=`(spec = k, spec_label = s$label, q = p.adjust(p, "BH"))]
  message(k, " done")
  r
}))
res[, `:=`(outcome_label = outcomes[outcome], hazard_label = hazards[hazard], dollars = "2020 dollars")]
setcolorder(res, c("spec", "spec_label", "outcome", "outcome_label", "hazard", "hazard_label"))
fwrite(res, file.path(out_dir, "finance_robustness.csv"))

# How much of the 3+ hazard exposure in the finance years falls in 2012
sh <- d[, .(mean_3plus = mean(primary_days_atleast_3_hazards, na.rm = TRUE),
            total_3plus = sum(primary_days_atleast_3_hazards, na.rm = TRUE),
            mean_2plus = mean(primary_days_atleast_2_hazards, na.rm = TRUE)), by = year][order(year)]
sh[, share_of_3plus_days := total_3plus / sum(total_3plus)]
fwrite(sh, file.path(out_dir, "finance_2012_share.csv"))

print(res[, .(spec, outcome, hazard = substr(hazard, 18, 30), est = round(estimate, 1), se = round(se, 1), q = signif(q, 2), n_obs)])
print(sh)
