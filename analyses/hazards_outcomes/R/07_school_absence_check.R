# ============================================================
# 07_school_absence_check.R -- school-level check of the chronic absenteeism results.
#
# CRDC chronic absenteeism for each school (2013-14, 2015-16, 2017-18) with the school's
# district hazard exposure (the hazard panel has no school-level exposure). School fixed
# effects and state-by-year fixed effects, schools weighted equally, standard errors clustered
# by district because exposure varies only between districts. Schools with fewer than 10
# students are left out (very small schools give extreme percentages).
# Writes output/school_level_absence_check.csv.
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
source(file.path(HO_DIR, "R", "functions.R"))
sch <- fst::read_fst(file.path(DERIVED_DIR, "crdc_school_chronic_absence.fst"), as.data.table = TRUE)
sch[, chronic_abs_pct := 100 * students_chronically_absent / enrollment_crdc]
sch <- sch[enrollment_crdc >= 10]
ab <- load_panels()$absence
xs <- c(names(HAZARDS), "smoke_gt5", "exactly_1", "exactly_2", "atleast_2", "atleast_3")
keep <- c("leaid", "sy", "state_fips", "state_sy", CONTROLS, paste0("days_", xs))
d <- merge(sch, unique(ab[, ..keep], by = c("leaid", "sy")), by = c("leaid", "sy"))

res <- rbindlist(lapply(xs, function(x) {
  col <- paste0("days_", x)
  dd <- d[complete.cases(d[, c(col, CONTROLS), with = FALSE])]
  dd[, xvar := get(col) / unit_of(x)]
  m <- feols(chronic_abs_pct ~ xvar + est_population_5_17_poverty_pct + log_pop517 | crdc_id + state_sy,
             data = dd, cluster = "leaid")
  ct <- coeftable(m); ci <- confint(m)
  dd <- dd[obs(m)]          # rows used (fixest leaves out schools observed in one year only)
  data.table(outcome = OUTCOMES_ABSENCE[[1]], spec = "school level (CRDC)", exposure = x, label = label_of(x),
             per_days = unit_of(x), estimate = ct["xvar", "Estimate"], se = ct["xvar", "Std. Error"],
             p = ct["xvar", "Pr(>|t|)"], ci_low = ci["xvar", 1], ci_high = ci["xvar", 2],
             n_obs = nobs(m), n_schools = uniqueN(dd$crdc_id), n_districts = uniqueN(dd$leaid))
}))
fwrite(res, file.path(OUT_DIR, "school_level_absence_check.csv"))
print(res[, .(label, per_days, estimate = signif(estimate, 3), ci_low = signif(ci_low, 3), ci_high = signif(ci_high, 3),
              p = signif(p, 3), n_obs, n_schools, n_districts)])
