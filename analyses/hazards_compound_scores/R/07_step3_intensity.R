# Step 3: does the excess survive heat and smoke intensity controls? Plus the Wen and Burke benchmark.
source(file.path(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"), "R", "00_config.R"))
D <- read_fst(file.path(DER, "model_panel.fst"), as.data.table = TRUE); res <- list()
SETS <- list(`base` = NULL, `+ degree-days` = "DD", `+ cumulative smoke` = "PM", `+ very hot days` = "VH", `+ high-smoke days` = "HP", `+ all four` = c("DD", "PM", "VH", "HP"),
  `+ all four and tmax bins` = c("DD", "PM", "VH", "HP", paste0("T", c(1:4, 6:8))))
for (smp in c("spring-testing", "all states")) for (o in names(YS)) for (w in c("A", "D")) {
  d <- if (smp == "all states") D else D[spring == TRUE]; v <- paste0(c("H", "S", "HS"), "_", w); b0 <- NULL
  for (k in names(SETS)) { ex <- if (length(SETS[[k]])) paste0(SETS[[k]], "_", w); r <- fit(d, YS[[o]], c(v, ex), hsx(v[1], v[2], v[3])[c("excess", "total")])
    if (is.null(b0)) b0 <- r$estimate; r[, share_of_base := estimate / b0]; res[[length(res) + 1]] <- cbind(sample = smp, outcome = o, window = WLAB[[w]], model = k, r) }
}
res <- rbindlist(res); save_csv(res, "step3_intensity_models.csv")
bench <- rbindlist(lapply(names(YS), function(o) rbindlist(lapply(c("state_sy", "region_sy", "sy"), function(tfe) { d <- D[sy <= 2016]; d[, PM10 := 10 * PMwd_C / 100]   # per 10 ug/m3, in % of an SD below
  d[, y100 := 100 * get(YS[[o]])]; d[, PM10 := PMwd_C / 10]
  cbind(outcome = o, time_effects = tfe, fit(d, "y100", c("PM10", paste0("T", c(1:4, 6:8), "_C")), list(`% of an SD per 10 ug/m3 cumulative smoke` = c(PM10 = 1)), fe = paste("leaid +", tfe))) }))))
save_csv(bench, "step3_benchmark_wen_burke.csv")
options(width = 200); print(res[term == "excess", .(sample = substr(sample, 1, 6), outcome, window, model, e = round(1000 * estimate, 2), lo = round(1000 * ci_low, 2), hi = round(1000 * ci_high, 2), ps = signif(p_state, 2), pd = signif(p_district, 2), share = round(share_of_base, 2), n)], nrows = 100); print(bench[, .(outcome, time_effects, estimate, ci_low, ci_high, p_state, p_district, n)])
