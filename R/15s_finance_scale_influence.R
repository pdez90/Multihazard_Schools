# 15s: size and stability of the persistent-exposure finance associations
#
# A. Between-district (district means, and the Mundlak district-mean term) and within-district (Mundlak
#    deviation term) estimates for capital outlay, long-term debt issued, property tax revenue and state
#    revenue against days with 3+ hazards, 2010-2020, in 2020 dollars per pupil, with the complete
#    within-between model of R/15n (exposure, density, urbanicity and year all split). Each estimate
#    is also scaled to the interquartile range and to the 90th-to-10th-percentile difference in the
#    district long-run mean of 3+ hazard days.
# B. Stability of the between-district capital outlay and debt estimates: leave out the 1% most exposed
#    districts, California, each Census region in turn, the year 2012, winsorize the outcome at the 1st and
#    99th percentiles, use state-by-year fixed effects, and drop the urbanicity control. For each check it
#    reports the estimate, its state-clustered 95% interval, p, BH q within the check and the share of
#    the full-sample estimate retained.
#
# Outputs in output/revision/finance_scale_influence/
# Run from the repository root:  Rscript R/15s_finance_scale_influence.R

source(here::here("R", "00_config.R"))
source(here::here("R", "model_helpers.R"))
suppressPackageStartupMessages({ library(data.table); library(fst); library(fixest) })
setFixest_nthreads(2); setFixest_notes(FALSE)
out_dir <- here::here("output", "revision", "finance_scale_influence"); dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

panel_fst <- file.path(DERIVED_DIR, COEXP_SUBDIR, "final_analytic_panel", "district_year_final_analytic_panel_directory_dcd.fst")
outcomes <- c(outlay_capital_total_pp = "Capital outlay", debt_longterm_issued_pp = "Long-term debt issued",
              rev_local_prop_tax_pp = "Property tax revenue", rev_state_pp = "State revenue")
H <- "primary_days_atleast_3_hazards"
d0 <- as.data.table(read_fst(panel_fst, columns = c("join_id", "year", "log_pop_density", "nces_locale_group4", names(outcomes), H)))
d0[, join_id := sprintf("%07d", as.integer(gsub("[^0-9]", "", as.character(join_id))))]
d0[, `:=`(year = as.integer(year), st = substr(join_id, 1, 2))]
d0 <- d0[!st %in% c("02", "15", "72") & year %in% ANALYSIS_YEARS]
mean_3plus_all <- d0[, mean(as.numeric(get(H)), na.rm = TRUE)]
d0[, urb := fcase(grepl("city", tolower(nces_locale_group4)), "City", grepl("suburb", tolower(nces_locale_group4)), "Suburb",
                  grepl("town", tolower(nces_locale_group4)), "Town", grepl("rural", tolower(nces_locale_group4)), "Rural")]
for (v in names(outcomes)) d0[, (v) := as.numeric(get(v)) * to_2020_factor(year)]
d0[, `:=`(h = as.numeric(get(H)), log_pop_density = as.numeric(log_pop_density))]
REGION <- list(Northeast = c("09","23","25","33","34","36","42","44","50"),
               Midwest = c("17","18","19","20","26","27","29","31","38","39","46","55"),
               South = c("01","05","10","11","12","13","21","22","24","28","37","40","45","47","48","51","54"),
               West = c("04","06","08","16","30","32","35","41","49","53","56"))
d0[, region := names(REGION)[sapply(st, function(s) which(vapply(REGION, function(r) s %in% r, logical(1)))[1])]]
f <- d0[year %in% FINANCE_YEARS & is.finite(h) & !is.na(log_pop_density) & !is.na(urb)]

modal <- function(x) { x <- x[!is.na(x)]; if (!length(x)) NA_character_ else names(sort(table(x), decreasing = TRUE))[1] }
tidy <- function(m, term) { ct <- coeftable(m); data.table(estimate = ct[term, 1], se = ct[term, 2], p = ct[term, 4], n_obs = nobs(m)) }

fit_all <- function(z, y, fe = "st + year", urb_ctrl = TRUE) {
  z <- z[is.finite(get(y))]
  ctrl <- if (urb_ctrl) "+ ld + i(urb)" else "+ ld"
  b <- z[, .(yb = mean(get(y)), hb = mean(h), ld = mean(log_pop_density), urb = modal(urb), st = st[1]), by = join_id]
  mb <- feols(as.formula(paste("yb ~ hb", ctrl, "| st")), data = b, cluster = NAT_CL)
  z[, ld := log_pop_density]
  w <- within_between_data(z, "h", urbanicity = urb_ctrl)
  mm <- feols(within_between_formula(w, y, fe), data = w, cluster = NAT_CL)
  # with state-by-year effects the split no longer reproduces district fixed effects, so the within row is fitted with them
  mw <- if (fe == "st + year") mm else feols(as.formula(paste(y, "~ hw", ctrl, "| join_id +", fe)), data = w, cluster = NAT_CL)
  rbind(cbind(data.table(model = "district means"), tidy(mb, "hb")),
        cbind(data.table(model = "Mundlak between"), tidy(mm, "hm")),
        cbind(data.table(model = "Mundlak within"), tidy(mw, "hw")))
}

# ---------------- A. Scaled estimates ----------------
dm <- f[, .(hm = mean(h)), by = join_id]$hm
q <- quantile(dm, c(0.10, 0.25, 0.50, 0.75, 0.90))
scale_tab <- data.table(mean_3plus_2010_2023 = mean_3plus_all, mean_3plus_2010_2020 = mean(f$h),
                        district_mean_mean = mean(dm), p10 = q[1], p25 = q[2], median = q[3], p75 = q[4], p90 = q[5],
                        iqr = q[4] - q[2], p90_p10 = q[5] - q[1], share_districts_zero = mean(dm == 0), districts = length(dm))
fwrite(scale_tab, file.path(out_dir, "exposure_scale.csv"))
A <- rbindlist(lapply(names(outcomes), function(y) fit_all(copy(f), y)[, outcome := outcomes[y]]))
A[, q_bh := p.adjust(p, "BH"), by = model]
A[, `:=`(lo = estimate - ci_mult(estimate, se, p) * se, hi = estimate + ci_mult(estimate, se, p) * se)]
A[, `:=`(per_iqr = estimate * scale_tab$iqr, per_iqr_lo = lo * scale_tab$iqr, per_iqr_hi = hi * scale_tab$iqr,
         per_p90_p10 = estimate * scale_tab$p90_p10, per_p90_p10_lo = lo * scale_tab$p90_p10, per_p90_p10_hi = hi * scale_tab$p90_p10)]
# outcome means for context
A <- merge(A, rbindlist(lapply(names(outcomes), function(y) data.table(outcome = outcomes[y], outcome_mean = mean(f[[y]], na.rm = TRUE),
                                                                     outcome_median = median(f[[y]], na.rm = TRUE)))), by = "outcome")
fwrite(A, file.path(out_dir, "finance_scaled.csv"))

# ---------------- B. Stability checks ----------------
top1 <- f[, .(hm = mean(h)), by = join_id][hm > quantile(hm, 0.99), join_id]
wins <- function(z, y) { lim <- quantile(z[[y]], c(0.01, 0.99), na.rm = TRUE); z[, (y) := pmin(pmax(get(y), lim[1]), lim[2])]; z }
checks <- c(list(full = list(z = function() copy(f)),
                 drop_top1pct = list(z = function() f[!join_id %in% top1]),
                 drop_california = list(z = function() f[st != "06"]),
                 drop_2012 = list(z = function() f[year != 2012]),
                 winsorize_1_99 = list(z = function() copy(f), w = TRUE),
                 state_by_year_fe = list(z = function() copy(f), fe = "st^year"),
                 no_urbanicity = list(z = function() copy(f), urb = FALSE)),
            setNames(lapply(names(REGION), function(r) list(z = function() f[region != r])), paste0("drop_", tolower(names(REGION)))))
B <- rbindlist(lapply(names(checks), function(cn) {
  ck <- checks[[cn]]
  rbindlist(lapply(names(outcomes)[1:2], function(y) {
    z <- ck$z(); if (isTRUE(ck$w)) z <- wins(z, y)
    r <- fit_all(z, y, fe = if (is.null(ck$fe)) "st + year" else ck$fe, urb_ctrl = if (is.null(ck$urb)) TRUE else ck$urb)
    r[, `:=`(check = cn, outcome = outcomes[y], districts = uniqueN(z$join_id))]
  }))
}))
B[, q_bh := p.adjust(p, "BH"), by = .(check, model)]
B[, `:=`(lo = estimate - ci_mult(estimate, se, p) * se, hi = estimate + ci_mult(estimate, se, p) * se)]
full <- B[check == "full", .(model, outcome, full_estimate = estimate)]
B <- merge(B, full, by = c("model", "outcome"))
B[, share_retained := estimate / full_estimate]
fwrite(B[order(outcome, model, check)], file.path(out_dir, "finance_stability.csv"))
S <- B[check != "full", .(min_est = min(estimate), max_est = max(estimate), min_share = min(share_retained), max_share = max(share_retained),
                          checks_same_sign = sum(sign(estimate) == sign(full_estimate)), checks_ci_excl_0 = sum(lo > 0 | hi < 0),
                          checks_q_lt_05 = sum(q_bh < 0.05), n_checks = .N), by = .(outcome, model)]
fwrite(S, file.path(out_dir, "finance_stability_summary.csv"))

options(width = 200)
print(scale_tab)
print(A[, .(outcome, model, est = round(estimate), se = round(se), q = signif(q_bh, 2), per_iqr = round(per_iqr), per_p90_p10 = round(per_p90_p10))])
print(B[model != "Mundlak within", .(outcome, model, check, est = round(estimate), lo = round(lo), hi = round(hi), q = signif(q_bh, 2), share = round(share_retained, 2))])
print(S)
