# ============================================================
# 07b_pair_totals.R -- added after seeing the results: the TOTAL association of one day with both hazards (pair term plus
# its two components, vs a day with neither), under the main checks. The pair coefficient in step 07 is only the excess over the components.
# Writes output/pair_totals_checks.csv
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R")); source(file.path(HN_DIR, "R", "functions.R")); options(width = 200)
d <- main_sample(load_panel())
tot <- function(z, k, check, win = "sch", src = "p", fe = FE0, wt = "enrollment", lead = FALSE) {
  v <- if (lead) c(paste0("lead_", MAIN[[k]], "_sch_p"), paste0(MAIN[[k]], "_sch_p")) else paste(MAIN[[k]], win, src, sep = "_"); z <- z[complete.cases(z[, ..v])]; z[, w := if (is.null(wt)) rep(1, .N) else as.numeric(get(wt))]
  m <- feols(as.formula(paste("pct ~", paste(v, collapse = "+"), "|", fe)), z, weights = ~w, cluster = ~geo); a <- v[1:3]; e <- sum(coef(m)[a]); s <- c(sqrt(sum(vcov(m)[a, a])), sqrt(sum(vcov(m, cluster = ~st)[a, a]))); df <- degrees_freedom(m, "t")
  data.table(test = k, check = check, estimate = e, ci_low = e - qt(.975, df) * s[1], ci_high = e + qt(.975, df) * s[1], p = 2 * pt(-abs(e / s[1]), df), p_state = 2 * pt(-abs(e / s[2]), uniqueN(z$st) - 1), n_obs = nobs(m)) }
R <- rbindlist(lapply(c("heat_smoke", "smoke_ozone"), function(k) rbind(tot(d, k, "main"), tot(d[sy != 2021], k, "without 2020-21"), tot(d[sy <= 2022], k, "placebo: next-year days", lead = TRUE), tot(d[st != "06"], k, "without California"), tot(d, k, "district-by-year effects", fe = "ncessch + geo_sy"),
  tot(d, k, "full year", win = "full"), tot(d, k, "September-May", win = "sepmay"), tot(d, k, "district exposure", src = "d"), tot(d, k, "unweighted", wt = NULL))))
fwrite(R, file.path(OUT_DIR, "pair_totals_checks.csv")); print(R[, .(test, check, est = fmt(estimate, ci_low, ci_high), p = signif(p, 2), p_state = signif(p_state, 2), n_obs)])
