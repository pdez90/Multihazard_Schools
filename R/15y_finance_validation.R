# 15y: independent check of the finance results in 15n (Figure 6)
#
# For days with 3+ and 2+ hazards and each finance outcome (2020 dollars per pupil, FINANCE_YEARS):
#   main                  the 15n model: exposure, density, urbanicity and the year indicators all split into district
#                         means, over the years in which that outcome was reported, and yearly values. The yearly
#                         term then equals district fixed effects.
#   exposure_only_split   only the exposure is split (the model reported before December 2026)
#   common_period         main, with the between term taken over every finance year with a known hazard count, so each
#                         district has one exposure value whatever finance years it reports
#   balanced_outcome      only districts that report that outcome in every finance year
#   balanced_all          only districts that report all five outcomes in every finance year
#   district_fe_same_controls  district and year fixed effects with log density and urbanicity (yearly term only)
#   district_fe           district and year fixed effects with log density (yearly term only)
#   district_fe_balanced  the same in the balanced_outcome sample
#   district_fe_state_year  district and state-by-year fixed effects
# Standard errors are clustered by state (NAT_CL). BH q-values are computed within check, hazard and term.
# A model that fails keeps its row, with the reason in the column `error`.
#
# Output: output/revision/finance_validation/finance_validation.csv, finance_validation_samples.csv
# Run from the repository root:  Rscript R/15y_finance_validation.R

source(here::here("R", "00_config.R"))
source(here::here("R", "model_helpers.R"))
suppressPackageStartupMessages({ library(data.table); library(fst); library(fixest) })
setFixest_nthreads(2); setFixest_notes(FALSE)
out_dir <- here::here("output", "revision", "finance_validation"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

outcomes <- c(rev_total_pp = "Total revenue", rev_local_prop_tax_pp = "Property tax revenue", rev_state_pp = "State revenue",
              outlay_capital_total_pp = "Capital outlay", debt_longterm_issued_pp = "Long-term debt issued")
hazards <- c(primary_days_atleast_3_hazards = "3+ hazards", primary_days_atleast_2_hazards = "2+ hazards")
panel_fst <- file.path(COEXP_DIR, "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")
d <- as.data.table(read_fst(panel_fst, columns = c("join_id", "year", "log_pop_density", "nces_locale_group4", names(outcomes), names(hazards))))
d[, join_id := sprintf("%07d", as.integer(gsub("[^0-9]", "", as.character(join_id))))]
d[, `:=`(year = as.integer(year), st = substr(join_id, 1, 2), ld = as.numeric(log_pop_density))]
d <- d[!st %in% c("02", "15", "72") & year %in% FINANCE_YEARS]
stopifnot(!anyDuplicated(d, by = c("join_id", "year")))
loc <- tolower(d$nces_locale_group4)
d[, urb := fcase(grepl("city", loc), "City", grepl("suburb", loc), "Suburb", grepl("town", loc), "Town", grepl("rural", loc), "Rural")]
for (v in names(outcomes)) d[, (v) := as.numeric(get(v)) * to_2020_factor(year)]
N_YEARS <- length(FINANCE_YEARS)
d[, n_all := sum(Reduce(`&`, lapply(.SD, is.finite))), by = join_id, .SDcols = names(outcomes)]

res <- list(); samp <- list()
add <- function(check, y, h, fml, data, terms) {
  r <- fit_or_record(fml, data, terms, cluster = NAT_CL)
  res[[length(res) + 1]] <<- cbind(data.table(check = check, outcome = y, hazard = h), r)
}
for (hz in names(hazards)) {
  set(d, j = "h", value = as.numeric(d[[hz]]))
  d[, hm_common := mean(h, na.rm = TRUE), by = join_id]
  for (oc in names(outcomes)) {
    z <- d[is.finite(d[[oc]]) & is.finite(h) & !is.na(ld) & !is.na(urb)]
    z[, y := .SD[[1]], .SDcols = oc]
    z[, `:=`(hm = mean(h), hw = h - mean(h), n_y = .N), by = join_id]
    full <- function(check, x, ...) { w <- within_between_data(x, "h", ...); add(check, oc, hz, within_between_formula(w, "y"), w, c(between = "hm", within = "hw")) }
    full("main", z)
    add("exposure_only_split", oc, hz, y ~ hm + hw + ld + i(urb) | st + year, z, c(between = "hm", within = "hw"))
    full("common_period", z, between = "hm_common")
    zb <- z[n_y == N_YEARS]
    full("balanced_outcome", zb)
    full("balanced_all", z[n_all == N_YEARS & n_y == N_YEARS])
    add("district_fe_same_controls", oc, hz, y ~ h + ld + i(urb) | join_id + year, z, c(within = "h"))
    add("district_fe", oc, hz, y ~ h + ld | join_id + year, z, c(within = "h"))
    add("district_fe_balanced", oc, hz, y ~ h + ld | join_id + year, zb, c(within = "h"))
    add("district_fe_state_year", oc, hz, y ~ h + ld | join_id + st^year, z, c(within = "h"))
    samp[[length(samp) + 1]] <- data.table(outcome = oc, hazard = hz, district_years = nrow(z), districts = uniqueN(z$join_id),
      balanced_districts = uniqueN(zb$join_id), balanced_all_districts = uniqueN(z[n_all == N_YEARS & n_y == N_YEARS, join_id]),
      mean_abs_shift_in_district_mean = z[, .(a = abs(hm[1] - hm_common[1])), by = join_id][, mean(a)],
      cor_mean_common = z[, .(a = hm[1], b = hm_common[1]), by = join_id][, cor(a, b)])
  }
  message(hz, " done")
}
res <- rbindlist(res)
res[, n_tests := .N, by = .(check, hazard, term)]
res[, q := p.adjust(p, "BH", n = .N), by = .(check, hazard, term)]
res[, `:=`(lo = estimate - ci_mult(estimate, se, p) * se, hi = estimate + ci_mult(estimate, se, p) * se, outcome_label = outcomes[outcome], hazard_label = hazards[hazard])]
fwrite(res, file.path(out_dir, "finance_validation.csv")); samp <- rbindlist(samp)
fwrite(samp, file.path(out_dir, "finance_validation_samples.csv"))

# 1) the main model must reproduce 15n; 2) its yearly term must equal district fixed effects
pub_file <- here::here("output", "revision", "finance_between_within", "finance_between_within.csv")
if (file.exists(pub_file)) {
  pub <- fread(pub_file)[model == "mundlak" & hazard %in% names(hazards)][, term := fifelse(grepl("^between", term), "between", "within")]
  m <- merge(res[check == "main"], pub[, .(outcome, hazard, term, est15n = estimate)], by = c("outcome", "hazard", "term"))
  cat("Largest difference from 15n:", m[, max(abs(estimate - est15n))], "\n"); stopifnot(nrow(m) == 20, m[, all(abs(estimate - est15n) < 0.05)])
}
eq <- merge(res[check == "main" & term == "within"], res[check == "district_fe_same_controls", .(outcome, hazard, fe = estimate)], by = c("outcome", "hazard"))
cat("Largest difference between the main yearly term and district fixed effects:", eq[, max(abs(estimate - fe))], "\n")
stopifnot(eq[, all(abs(estimate - fe) < 0.05)])
options(width = 220)
print(dcast(res[hazard == names(hazards)[1]], check + term ~ outcome_label, value.var = "estimate", fun.aggregate = function(x) round(x[1], 1)))
print(dcast(res[hazard == names(hazards)[1]], check + term ~ outcome_label, value.var = "q", fun.aggregate = function(x) signif(x[1], 2)))
print(samp)
if (res[!is.na(error), .N]) { cat("Models that failed:\n"); print(res[!is.na(error), .(check, outcome, hazard, term, error)]) }
