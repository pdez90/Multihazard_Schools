# ============================================================
# 04_single_hazards.R -- each hazard on its own, and the five hazards in one model.
#
# Writes output/assoc_single_hazards.csv: one row per outcome x exposure x specification.
#   model "one hazard per model"      each hazard separately
#   model "five hazards in one model" mutually adjusted
# Specifications: main; standard errors clustered by state; September-May days only;
# scores 2011-2019 only; scores weighted by tests taken; each absenteeism source alone;
# absenteeism with 2020-21 added; smoke days above 5 ug/m3.
# Benjamini-Hochberg q-values are computed across the main one-hazard estimates
# (5 hazards x 3 outcomes).
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
source(file.path(HO_DIR, "R", "functions.R"))
P <- load_panels(); sc <- P$scores; ab <- P$absence
hz <- names(HAZARDS)
res <- list()
add <- function(spec, model, outcome, r) res[[length(res) + 1]] <<- cbind(data.table(spec = spec, model = model, outcome = outcome), r)

run_set <- function(spec, d, outcomes, ...) {
  for (y in names(outcomes)) {
    for (h in hz) add(spec, "one hazard per model", outcomes[[y]], fit_fe(d, y, h, ...))
    add(spec, "five hazards in one model", outcomes[[y]], fit_fe(d, y, hz, ...))
  }
}

# ---- test scores ----
run_set("main", sc, OUTCOMES_SCORES)
run_set("cluster by state", sc, OUTCOMES_SCORES, cluster = "state_fips")
run_set("September-May days", sc, OUTCOMES_SCORES, window = "_insession")
run_set("2011-2019 only", sc[sy <= 2019], OUTCOMES_SCORES)
for (y in names(OUTCOMES_SCORES)) {
  w <- if (y == "cs_mn_avg_mth_ol") "tot_asmts_mth" else "tot_asmts_rla"
  for (h in hz) add("weighted by tests taken", "one hazard per model", OUTCOMES_SCORES[[y]], fit_fe(sc, y, h, weights = w))
  add("smoke above 5 ug/m3", "one hazard per model", OUTCOMES_SCORES[[y]], fit_fe(sc, y, "smoke_gt5"))
}

# ---- chronic absenteeism ----
abm <- ab[sy %in% ABS_MAIN_YEARS]
run_set("main", abm, OUTCOMES_ABSENCE)
run_set("cluster by state", abm, OUTCOMES_ABSENCE, cluster = "state_fips")
run_set("September-May days", abm, OUTCOMES_ABSENCE, window = "_insession")
run_set("CRDC years only (2013-14, 2015-16, 2017-18)", ab[sy %in% c(2014, 2016, 2018)], OUTCOMES_ABSENCE)
run_set("EDFacts years only (2021-22, 2022-23)", ab[sy %in% c(2022, 2023)], OUTCOMES_ABSENCE)
run_set("adds 2020-21", ab[sy %in% c(ABS_MAIN_YEARS, 2021)], OUTCOMES_ABSENCE)
add("smoke above 5 ug/m3", "one hazard per model", OUTCOMES_ABSENCE[[1]], fit_fe(abm, "chronic_abs_pct", "smoke_gt5"))

out <- rbindlist(res)
main1 <- out$spec == "main" & out$model == "one hazard per model"
out[main1, q_bh := p.adjust(p, method = "BH")]
fwrite(out, file.path(OUT_DIR, "assoc_single_hazards.csv"))
print(out[main1, .(outcome, label, per_days, estimate = signif(estimate, 3), ci_low = signif(ci_low, 3),
                   ci_high = signif(ci_high, 3), p = signif(p, 3), q_bh = signif(q_bh, 3), n_obs)])
