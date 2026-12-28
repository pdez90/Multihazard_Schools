# 15p: checks on the school-year smoke trend, the geographic scale of variation and the school-year
# change in the disparity estimates, with state-clustered standard errors (NAT_CL)
#
# A. Smoke-day trends over the calendar year and September-May, 2010-2023 and 2010-2020: district fixed
#    effects trend with errors clustered by state and two-way by district and year, and a trend fitted
#    to the national annual means (conventional and HC1 errors).
# B. Share of the variance of district mean annual days (2010-2023) that lies between states and between
#    counties (R-squared of state or county fixed effects in a regression of district means), for all districts
#    and for districts present in every year.
# C. Ratio of the September-May to the calendar-year race estimate (state-by-year FE, log density) for
#    Hispanic heat, Hispanic and Black multi-hazard days, Hispanic ozone and Black and Hispanic smoke, with a
#    state cluster bootstrap (300 resamples of whole states) for the percentile interval of each ratio.
#
# Outputs in output/revision/scale_checks/
# Run from the repository root:  Rscript R/15p_scale_checks.R

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(data.table); library(fst); library(fixest) })
setFixest_nthreads(2); setFixest_notes(FALSE)
out_dir <- here::here("output", "revision", "scale_checks"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
std <- function(x) sprintf("%07d", as.integer(gsub("[^0-9]", "", as.character(x))))

panel_fst <- file.path(DERIVED_DIR, COEXP_SUBDIR, "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")
race <- c("pct_hispanic", "pct_black", "pct_asian", "pct_aian")
cal <- as.data.table(read_fst(panel_fst, columns = c("join_id", "year", "log_pop_density", "ccd_dir_county_code", race,
  "days_heat_eh_paper", "days_ozone_ge140_ugm3", "days_smoke_gt0", "primary_days_atleast_2_hazards")))
cal[, `:=`(join_id = std(join_id), year = as.integer(year))]
cal <- cal[!substr(join_id, 1, 2) %in% c("02", "15", "72") & year %in% ANALYSIS_YEARS]
for (r in race) { x <- as.numeric(cal[[r]]); if (max(x, na.rm = TRUE) > 1.5) x <- x / 100; cal[, (r) := x] }
setnames(cal, c("days_heat_eh_paper", "days_ozone_ge140_ugm3", "days_smoke_gt0", "primary_days_atleast_2_hazards"),
         c("heat", "ozone", "smoke", "two_plus"))
sm <- fread(here::here("output", "revision", "school_year_windows", "district_year_sep_may.csv"))
sm[, `:=`(join_id = std(join_id), year = as.integer(year))]
sm <- sm[, .(join_id, year, heat_sy = days_heat, ozone_sy = days_ozone, smoke_sy = days_smoke, two_plus_sy = days_2plus)]
d <- merge(cal, sm, by = c("join_id", "year"))
d[, st := substr(join_id, 1, 2)][, state_year := paste(st, year)]

tidy <- function(m, term) { ct <- coeftable(m); data.table(estimate = ct[term, 1], se = ct[term, 2], p = ct[term, 4]) }

# ---------------- A. Smoke trends ----------------
A <- list()
for (w in c("smoke", "smoke_sy")) for (yrs in list(2010:2023, 2010:2020)) {
  z <- d[year %in% yrs & is.finite(get(w))]
  per <- paste0(min(yrs), "-", max(yrs))
  m <- feols(as.formula(paste(w, "~ year | join_id")), z, cluster = NAT_CL)
  A[[length(A) + 1]] <- cbind(data.table(outcome = w, period = per, method = "district FE", vcov = "state"), tidy(m, "year"))
  A[[length(A) + 1]] <- cbind(data.table(outcome = w, period = per, method = "district FE", vcov = "district + year"), tidy(summary(m, vcov = ~join_id + year), "year"))
  nm <- z[, .(v = mean(get(w))), by = year]
  mn <- feols(v ~ year, nm)
  for (v in c("iid", "hetero")) A[[length(A) + 1]] <- cbind(data.table(outcome = w, period = per, method = "national annual means", vcov = v), tidy(summary(mn, vcov = v), "year"))
}
A <- rbindlist(A)[, `:=`(lo = estimate - ci_mult(estimate, se, p) * se, hi = estimate + ci_mult(estimate, se, p) * se)]
fwrite(A, file.path(out_dir, "smoke_trends_calendar_school_year.csv"))

# ---------------- B. Between-state and between-county variance shares ----------------
# Districts that exist in only some years have means over other years than their neighbours. For smoke, which rose steeply, that looks
# like variation within counties. variance_shares_all_years.csv keeps only districts with a value for all four hazards in every year.
variance_shares <- function(x) {
  dm <- x[, .(heat = mean(heat, na.rm = TRUE), ozone = mean(ozone, na.rm = TRUE), smoke = mean(smoke, na.rm = TRUE),
              two_plus = mean(two_plus, na.rm = TRUE), county = ccd_dir_county_code[.N]), by = join_id]
  dm[, st := substr(join_id, 1, 2)][county %in% c("", "NA"), county := NA]
  rbindlist(lapply(c("heat", "ozone", "smoke", "two_plus"), function(h) {
    z <- dm[is.finite(get(h)) & !is.na(county)]
    data.table(hazard = h, districts = nrow(z), counties = uniqueN(z$county),
               share_between_states = r2(feols(as.formula(paste(h, "~ 1 | st")), z), "r2"),
               share_between_counties = r2(feols(as.formula(paste(h, "~ 1 | county")), z), "r2"))
  }))
}
full <- cal[is.finite(heat) & is.finite(ozone) & is.finite(smoke) & is.finite(two_plus), uniqueN(year), by = join_id][V1 == length(ANALYSIS_YEARS), join_id]
B <- variance_shares(cal); fwrite(B, file.path(out_dir, "variance_shares.csv"))
fwrite(variance_shares(cal[join_id %in% full]), file.path(out_dir, "variance_shares_all_years.csv"))

# ---------------- C. School-year ratios with a state cluster bootstrap ----------------
pairs <- list(c("heat", "pct_hispanic"), c("two_plus", "pct_hispanic"), c("ozone", "pct_hispanic"), c("smoke", "pct_hispanic"),
              c("smoke", "pct_black"), c("two_plus", "pct_black"))
rhs <- paste(c(race, "log_pop_density"), collapse = " + ")
dz <- d[complete.cases(d[, c(race, "log_pop_density"), with = FALSE])]
coefs <- function(z) sapply(pairs, function(p) {
  a <- coef(feols(as.formula(paste(p[1], "~", rhs, "| state_year")), z))[p[2]]
  b <- coef(feols(as.formula(paste0(p[1], "_sy ~ ", rhs, " | state_year")), z))[p[2]]
  c(a, b)
})
est <- coefs(dz)
states <- unique(dz$st); set.seed(20261216)
idx <- split(seq_len(nrow(dz)), dz$st)
boot <- replicate(300, {
  s <- sample(states, replace = TRUE)
  z <- dz[unlist(lapply(seq_along(s), function(k) idx[[s[k]]]))]
  z[, state_year := paste(rep(seq_along(s), lengths(idx[s])), year)]
  r <- coefs(z); r[2, ] / r[1, ]
})
C <- rbindlist(lapply(seq_along(pairs), function(k) {
  ms <- feols(as.formula(paste0(pairs[[k]][1], "_sy ~ ", rhs, " | state_year")), dz, cluster = NAT_CL)
  data.table(hazard = pairs[[k]][1], group = pairs[[k]][2], calendar = est[1, k], sep_may = est[2, k],
             sep_may_se_state = se(ms)[pairs[[k]][2]], sep_may_p_state = pvalue(ms)[pairs[[k]][2]],
             ratio = est[2, k] / est[1, k], ratio_lo = quantile(boot[k, ], 0.025, na.rm = TRUE), ratio_hi = quantile(boot[k, ], 0.975, na.rm = TRUE))
}))
C[, pct_change := 100 * (ratio - 1)]
fwrite(C, file.path(out_dir, "school_year_ratios.csv"))
print(A); print(B); print(C)
