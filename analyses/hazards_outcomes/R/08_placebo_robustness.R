# ============================================================
# 08_placebo_robustness.R -- placebo tests and robustness checks for the main findings.
#
# Writes
#   output/placebo_lead.csv           next-year (placebo) hazard days added to the main models
#   output/leave_one_state_out.csv    main findings refitted without each state in turn
#   output/leave_one_state_out_summary.csv
#   output/poverty_split.csv          main findings in lower- and higher-poverty districts
#
# 1. Placebo (lead) test. Hazard days in school year t+1 happen after the outcome in year t
#    is measured, so they cannot cause it. Each model below is refitted with the year-t
#    exposures and the same exposures in year t+1. A clear coefficient on the t+1 exposure
#    means the model is picking up something that trends with hazards in a district (the
#    worry behind the "wrong-sign" results), not an effect. The year-t coefficient is also
#    refitted without the lead on the same rows, so the two can be compared on one sample.
#    School year 2023 has no complete t+1 in the daily file, so it drops out of this test.
# 2. Leave one state out. Each finding is refitted dropping one state at a time.
# 3. Poverty split. Districts are split at the median of their average child poverty rate
#    (SAIPE, over the years in each sample); the exposure is interacted with the high-poverty
#    indicator, so both groups share the fixed effects and controls.
#
# Models covered (exposures as in steps 04-05, same controls, district and state-by-year
# fixed effects, standard errors clustered by district):
#   single       each of the five hazards, one per model (all three outcomes)
#   counts       exactly 1, exactly 2 and 3+ hazard days in one model
#   heat+smoke   heat, smoke and same-day heat+smoke days in one model ("adjusted")
#   smoke+ozone  smoke, ozone and same-day smoke+ozone days in one model ("adjusted")
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
source(file.path(HO_DIR, "R", "functions.R"))
log_file <- file.path(LOG_DIR, "08_placebo_robustness.log")
if (file.exists(log_file)) invisible(file.remove(log_file))

P <- load_panels(); sc <- P$scores; ab <- P$absence[sy %in% ABS_MAIN_YEARS]
OUT_ALL <- c(OUTCOMES_SCORES, OUTCOMES_ABSENCE)
data_for <- function(y) if (y %in% names(OUTCOMES_ABSENCE)) ab else sc

MODELS <- list(
  heat = "heat", smoke = "smoke", ozone = "ozone", storm = "storm", burn = "burn",
  counts = c("exactly_1", "exactly_2", "atleast_3"),
  heat_smoke_adjusted = c("heat", "smoke", "heat_smoke"),
  smoke_ozone_adjusted = c("smoke", "ozone", "smoke_ozone"))
lead_cols <- unique(paste0("days_", unlist(MODELS)))

# ---------------- hazard days in the following school year ----------------
# Same rules as step 03: complete school years only, and every heat-dependent count set to
# missing where the main panel has no heat baseline in either calendar year spanned.
hz <- fst::read_fst(file.path(DERIVED_DIR, "district_schoolyear_hazards.fst"), as.data.table = TRUE,
                    columns = c("leaid", "sy", "n_days", lead_cols))
hz <- hz[sy %in% SY_RANGE & n_days >= 365]
cov <- fst::read_fst(PANEL_FST, as.data.table = TRUE, columns = c("join_id", "year", "days_heat_eh_paper"))
heat_na <- cov[is.na(days_heat_eh_paper), .(leaid = join_id, year)]
na_key <- unique(rbind(heat_na[, .(leaid, sy = year)], heat_na[, .(leaid, sy = year + 1L)]))
hz <- merge(hz, na_key[, heat_missing := TRUE], by = c("leaid", "sy"), all.x = TRUE)
heat_dep <- grep("^days_(heat|exactly_|atleast_)", lead_cols, value = TRUE)
for (v in heat_dep) set(hz, i = which(hz$heat_missing %in% TRUE), j = v, value = NA_real_)
lead <- hz[, c("leaid", "sy", lead_cols), with = FALSE]
lead[, sy := sy - 1L]                                       # year t+1 values attached to year t
setnames(lead, lead_cols, sub("^days_", "days_lead_", lead_cols))
sc <- merge(sc, lead, by = c("leaid", "sy"), all.x = TRUE)
ab <- merge(ab, lead, by = c("leaid", "sy"), all.x = TRUE)
say("lead (t+1) hazard days attached: scores ", sum(!is.na(sc$days_lead_smoke)), " of ", nrow(sc),
    " district-years; absenteeism ", sum(!is.na(ab$days_lead_smoke)), " of ", nrow(ab), log = log_file)

# reporting units and labels for the lead variables follow the year-t variables
for (x in unlist(MODELS)) PER_DAYS[[paste0("lead_", x)]] <- unit_of(x)
relabel <- function(r) {
  r[, timing := ifelse(grepl("^lead_", exposure), "next year (placebo)", "this year")]
  r[, exposure := sub("^lead_", "", exposure)]
  r[, label := vapply(exposure, label_of, "")]
  r
}

# ---------------- 1. placebo ----------------
res <- list()
for (y in names(OUT_ALL)) for (mn in names(MODELS)) {
  xs <- MODELS[[mn]]; d <- data_for(y)
  d <- d[complete.cases(d[, paste0("days_lead_", xs), with = FALSE])]
  with_lead <- relabel(fit_fe(d, y, c(xs, paste0("lead_", xs))))
  with_lead[, spec := "with next-year days"]
  # the same rows (as used with the lead) without the lead
  same <- d[complete.cases(d[, c(y, paste0("days_", xs), paste0("days_lead_", xs), CONTROLS), with = FALSE])]
  no_lead <- relabel(fit_fe(same, y, xs)); no_lead[, spec := "this year only, same rows"]
  res[[length(res) + 1]] <- cbind(data.table(outcome = OUT_ALL[[y]], model = mn), rbind(with_lead, no_lead))
}
plac <- rbindlist(res)
# BH q-values over the placebo coefficients of each outcome
plac[timing == "next year (placebo)", q_bh := p.adjust(p, method = "BH"), by = outcome]
fwrite(plac, file.path(OUT_DIR, "placebo_lead.csv"))
say("placebo coefficients with p < 0.05: ", plac[timing == "next year (placebo)", sum(p < 0.05)], " of ",
    plac[timing == "next year (placebo)", .N], log = log_file)
print(plac[timing == "next year (placebo)", .(outcome, model, label, est = signif(estimate, 3), p = signif(p, 3))])

# ---------------- 2. leave one state out ----------------
# The findings the write-up leans on.
FINDINGS <- list(
  list(y = "cs_mn_avg_mth_ol", m = "ozone", x = "ozone"),
  list(y = "chronic_abs_pct",  m = "ozone", x = "ozone"),
  list(y = "chronic_abs_pct",  m = "storm", x = "storm"),
  list(y = "cs_mn_avg_mth_ol", m = "counts", x = "exactly_2"),
  list(y = "cs_mn_avg_rla_ol", m = "counts", x = "exactly_2"),
  list(y = "chronic_abs_pct",  m = "counts", x = "exactly_2"),
  list(y = "cs_mn_avg_mth_ol", m = "heat_smoke_adjusted", x = "heat_smoke"),
  list(y = "cs_mn_avg_rla_ol", m = "heat_smoke_adjusted", x = "heat_smoke"),
  list(y = "cs_mn_avg_mth_ol", m = "smoke_ozone_adjusted", x = "smoke_ozone"),
  list(y = "chronic_abs_pct",  m = "smoke_ozone_adjusted", x = "smoke_ozone"))
loso <- list()
for (f in FINDINGS) {
  d <- data_for(f$y)
  full <- fit_fe(d, f$y, MODELS[[f$m]], report = f$x)
  for (s in sort(unique(d$state_fips))) {
    r <- fit_fe(d[state_fips != s], f$y, MODELS[[f$m]], report = f$x)
    if (!nrow(r)) next
    loso[[length(loso) + 1]] <- cbind(data.table(outcome = OUT_ALL[[f$y]], model = f$m, dropped_state = s,
                                                 full_estimate = full$estimate, full_p = full$p), r)
  }
}
loso <- rbindlist(loso)
fwrite(loso, file.path(OUT_DIR, "leave_one_state_out.csv"))
loso_sum <- loso[, {
  i_min <- which.min(estimate); i_max <- which.max(estimate)
  .(full_estimate = full_estimate[1], full_p = full_p[1], n_states = .N,
    min_estimate = estimate[i_min], state_at_min = dropped_state[i_min],
    max_estimate = estimate[i_max], state_at_max = dropped_state[i_max],
    same_sign = sum(sign(estimate) == sign(full_estimate[1])), p_below_05 = sum(p < 0.05),
    max_p = max(p), state_at_max_p = dropped_state[which.max(p)])
}, by = .(outcome, model, exposure, label, per_days)]
fwrite(loso_sum, file.path(OUT_DIR, "leave_one_state_out_summary.csv"))
print(loso_sum)

# ---------------- 3. poverty split ----------------
fit_split <- function(d, y, xs, report) {
  cols <- paste0("days_", xs)
  dd <- d[complete.cases(d[, c(y, cols, CONTROLS, "leaid", "state_sy"), with = FALSE])]
  pov <- dd[, .(pov = mean(est_population_5_17_poverty_pct)), by = leaid]
  cut <- median(pov$pov)
  dd <- merge(dd, pov[, .(leaid, high_pov = as.integer(pov > cut))], by = "leaid")
  sx <- paste0("x_", xs)
  for (i in seq_along(xs)) set(dd, j = sx[i], value = dd[[cols[i]]] / unit_of(xs[i]))
  rhs <- c(sx, paste0(sx, ":high_pov"), CONTROLS)
  m <- feols(as.formula(paste0(y, " ~ ", paste(rhs, collapse = " + "), " | leaid + state_sy")),
             data = dd, cluster = "leaid")
  b <- coef(m); V <- vcov(m); x <- paste0("x_", report); xi <- paste0(x, ":high_pov")
  hi <- b[x] + b[xi]; hi_se <- sqrt(V[x, x] + V[xi, xi] + 2 * V[x, xi])
  df <- fixest::degrees_freedom(m, "t")
  data.table(exposure = report, label = label_of(report), per_days = unit_of(report),
             poverty_cut_pct = cut,
             low_estimate = b[x], low_se = sqrt(V[x, x]), low_p = 2 * pt(-abs(b[x] / sqrt(V[x, x])), df),
             high_estimate = hi, high_se = hi_se, high_p = 2 * pt(-abs(hi / hi_se), df),
             difference = b[xi], difference_p = 2 * pt(-abs(b[xi] / sqrt(V[xi, xi])), df),
             n_obs = nobs(m))
}
pov <- rbindlist(lapply(FINDINGS, function(f)
  cbind(data.table(outcome = OUT_ALL[[f$y]], model = f$m), fit_split(data_for(f$y), f$y, MODELS[[f$m]], f$x))))
fwrite(pov, file.path(OUT_DIR, "poverty_split.csv"))
print(pov[, .(outcome, label, low = signif(low_estimate, 3), low_p = signif(low_p, 2),
              high = signif(high_estimate, 3), high_p = signif(high_p, 2), diff_p = signif(difference_p, 2))])
say("step 08 done", log = log_file)
