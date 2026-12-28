# Compact tables of the chronic absence results for the write-up, from the model outputs
# that the outcomes page uses (scripts 12 to 16). Run from hazards_national_schools.
# Writes output/lea10/writeup/*.csv. Estimates are percentage points of chronic absence.
suppressPackageStartupMessages(library(data.table))
oc <- readRDS("../SchoolDistricts/app/data/outcomes.rds"); n <- oc$national; co <- oc$colorado
out <- "output/lea10/writeup"; dir.create(out, recursive = TRUE, showWarnings = FALSE)
ab <- "Chronic absence"
sg <- function(x) signif(x, 2); e <- function(x) round(x, 3)
tidy <- function(d, extra = NULL) {
  for (v in c("q_bh", "p_state")) if (!v %in% names(d)) d[, (v) := NA_real_]
  d[, c(extra, "exposure", "per_days", "estimate", "ci_low", "ci_high", "p", "q_bh", "p_state", "n_obs"), with = FALSE][
    , `:=`(estimate = e(estimate), ci_low = e(ci_low), ci_high = e(ci_high), p = sg(p), q_bh = sg(q_bh), p_state = sg(p_state))][]
}
save <- function(d, f) { fwrite(d, file.path(out, paste0(f, ".csv"))); cat("\n##", f, "\n"); fwrite(d, "") }
m <- function(t) copy(n[[t]][outcome_short == ab & spec == "main"])
save(tidy(m("single"), "model"), "single_hazards")
save(tidy(m("combos"), "model"), "combinations")
save(tidy(m("counts"), "model"), "hazard_counts")
save(tidy(m("day_types"), "model"), "day_types")
save(n$mixture[outcome_short == ab, .(spec, psi = e(psi), ci_low = e(ci_low), ci_high = e(ci_high), p = sg(p), n_obs)], "mixture")
save(n$poverty[outcome_short == ab, .(model, exposure, per_days, low = e(low_estimate), low_ci_low = e(low_estimate - ci_mult(low_estimate, low_se, low_p) * low_se), low_ci_high = e(low_estimate + ci_mult(low_estimate, low_se, low_p) * low_se), low_p = sg(low_p),
  high = e(high_estimate), high_ci_low = e(high_estimate - ci_mult(high_estimate, high_se, high_p) * high_se), high_ci_high = e(high_estimate + ci_mult(high_estimate, high_se, high_p) * high_se), high_p = sg(high_p), difference_p = sg(difference_p), n_obs)], "poverty_split")
save(tidy(m("pm25"), c("product", "model")), "pm25")
co_rows <- function(d, x) tidy(copy(d[outcome != "cmas" & spec == "main" & !grepl("modifier", family) & !is.na(per_days)]), x)
pm <- copy(co$pm25)[, outcome := fifelse(grepl("Chronic", outcome_label), "chronic", "absence")]
save(co_rows(co$models, c("outcome", "family")), "colorado_hazards")
save(co_rows(pm, c("outcome", "product", "family")), "colorado_pm25")
