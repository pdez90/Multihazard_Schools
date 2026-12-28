# ============================================================
# 06_mixture_qgcomp.R -- mixture analysis: quantile g-computation with fixed effects.
#
# Method: Keil, A. P., Buckley, J. P., O'Brien, K. M., Ferguson, K. K., Zhao, S. & White, A. J.
# (2020). A quantile-based g-computation approach to addressing the effects of exposure
# mixtures. Environmental Health Perspectives 128, 047004. https://doi.org/10.1289/EHP5838
#
# Each of the five hazards is turned into an ordered score 0-3 and all five scores enter one
# linear model with the same controls and fixed effects as the other models:
#   y ~ q_heat + q_smoke + q_ozone + q_storm + q_burn + controls | district + state-by-year
# The mixture effect psi is the sum of the five coefficients: the change in the outcome when
# every hazard moves up one score at the same time. Its standard error comes from the
# district-clustered covariance matrix, sqrt(1' V 1). Weights are each hazard's share of the
# positive (or of the negative) part of psi, as in the qgcomp package.
#
# The qgcomp package itself is not used because it cannot absorb 12,000 district effects; with
# a linear model its "noboot" estimator is exactly this sum of coefficients, which the check at
# the end confirms on a model without fixed effects when qgcomp is installed.
#
# Scores. Heat and smoke: quartiles of days (0-3). Ozone, storm and burn-zone days are zero in
# most district-years, so quartiles do not exist; for any hazard with more than 25% zeros the
# score is 0 for no days and 1-3 for tertiles of the non-zero days. Cut points are taken over
# all district-years in the model sample.
#
# Writes output/mixture_qgcomp.csv (psi) and output/mixture_qgcomp_weights.csv.
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
source(file.path(HO_DIR, "R", "functions.R"))
P <- load_panels(); sc <- P$scores; ab <- P$absence[sy %in% ABS_MAIN_YEARS]
hn <- names(HAZARDS)

# Ordered score 0..(q-1). Ties at a cut point go to the lower score.
quantize <- function(x, q = 4) {
  cut_scores <- function(v, k) {           # 0..k-1 by quantiles of v
    br <- unique(quantile(v, probs = seq(0, 1, length.out = k + 1), type = 7))
    if (length(br) < 2) return(rep(0L, length(v)))
    as.integer(cut(v, breaks = br, include.lowest = TRUE, labels = FALSE)) - 1L
  }
  if (mean(x == 0) > 1 / q) {
    s <- integer(length(x)); pos <- x > 0
    s[pos] <- 1L + cut_scores(x[pos], q - 1)
    attr(s, "rule") <- sprintf("0 = no days; 1-%d = tertiles of non-zero days", q - 1)
    s
  } else {
    s <- cut_scores(x, q); attr(s, "rule") <- "quartiles"; s
  }
}

qg_fit <- function(d, y, hazards = hn, window = "", cluster = "leaid") {
  cols <- paste0("days_", hazards, window)
  need <- c(y, cols, CONTROLS, "leaid", "state_sy", "state_fips")
  dd <- d[complete.cases(d[, ..need])]
  qx <- paste0("q_", hazards); rules <- character(length(hazards)); levels_used <- integer(length(hazards))
  for (i in seq_along(hazards)) {
    s <- quantize(dd[[cols[i]]]); rules[i] <- attr(s, "rule"); levels_used[i] <- uniqueN(s)
    set(dd, j = qx[i], value = as.numeric(s))
  }
  fml <- as.formula(paste0(y, " ~ ", paste(c(qx, CONTROLS), collapse = " + "), " | leaid + state_sy"))
  m <- feols(fml, data = dd, cluster = cluster)
  dd <- dd[obs(m)]          # rows used (fixest leaves out fixed-effect singletons)
  b <- coef(m)[qx]; V <- vcov(m)[qx, qx]
  psi <- sum(b); se <- sqrt(sum(V)); df <- degrees_freedom(m, type = "t")
  tcrit <- qt(0.975, df)
  pos <- b > 0
  w <- ifelse(pos, b / sum(b[pos]), b / sum(b[!pos]))
  ct <- coeftable(m)
  list(psi = data.table(psi = psi, se = se, ci_low = psi - tcrit * se, ci_high = psi + tcrit * se,
                        p = 2 * pt(-abs(psi / se), df), sum_positive = sum(b[pos]), sum_negative = sum(b[!pos]),
                        n_obs = nobs(m), n_districts = uniqueN(dd$leaid)),
       weights = data.table(hazard = hazards, label = HAZARD_LABELS[hazards], coefficient = unname(b),
                            se = ct[qx, "Std. Error"], p = ct[qx, "Pr(>|t|)"],
                            direction = ifelse(pos, "positive", "negative"), weight = unname(w),
                            score_rule = rules, score_levels = levels_used,
                            mean_days_by_score = vapply(seq_along(hazards), function(i)
                              paste(round(tapply(dd[[cols[i]]], dd[[qx[i]]], mean), 1), collapse = " / "), "")))
}

jobs <- list(list(d = sc, y = "cs_mn_avg_mth_ol", lab = OUTCOMES_SCORES[[1]]),
             list(d = sc, y = "cs_mn_avg_rla_ol", lab = OUTCOMES_SCORES[[2]]),
             list(d = ab, y = "chronic_abs_pct",  lab = OUTCOMES_ABSENCE[[1]]))
specs <- list(list(name = "main: five hazards", args = list()),
              list(name = "cluster by state", args = list(cluster = "state_fips")),
              list(name = "September-May days", args = list(window = "_insession")),
              list(name = "without ozone", args = list(hazards = setdiff(hn, "ozone"))),
              list(name = "heat, smoke and ozone only", args = list(hazards = c("heat", "smoke", "ozone"))))
psi <- list(); wts <- list()
for (J in jobs) for (S in specs) {
  r <- do.call(qg_fit, c(list(d = J$d, y = J$y), S$args))
  psi[[length(psi) + 1]] <- cbind(data.table(outcome = J$lab, spec = S$name), r$psi)
  wts[[length(wts) + 1]] <- cbind(data.table(outcome = J$lab, spec = S$name), r$weights)
}
psi <- rbindlist(psi); wts <- rbindlist(wts)
fwrite(psi, file.path(OUT_DIR, "mixture_qgcomp.csv"))
fwrite(wts, file.path(OUT_DIR, "mixture_qgcomp_weights.csv"))
print(psi[, .(outcome, spec, psi = signif(psi, 3), ci_low = signif(ci_low, 3), ci_high = signif(ci_high, 3), p = signif(p, 3), n_obs)])
print(wts[spec == "main: five hazards", .(outcome, label, coefficient = signif(coefficient, 3), p = signif(p, 3), direction,
                                          weight = round(weight, 2), score_rule, mean_days_by_score)])

# ---- check against the qgcomp package (only if it is installed) ----
# Same scores, no fixed effects: qgcomp.glm.noboot's psi must equal the sum of the lm coefficients.
if (requireNamespace("qgcomp", quietly = TRUE)) {
  dd <- sc[complete.cases(sc[, c("cs_mn_avg_mth_ol", paste0("days_", hn), CONTROLS), with = FALSE])]
  for (h in hn) set(dd, j = paste0("q_", h), value = as.numeric(quantize(dd[[paste0("days_", h)]])))
  f <- as.formula(paste("cs_mn_avg_mth_ol ~", paste(c(paste0("q_", hn), CONTROLS), collapse = " + ")))
  pk <- qgcomp::qgcomp.glm.noboot(f, expnms = paste0("q_", hn), data = as.data.frame(dd), family = gaussian(), q = NULL)
  mine <- sum(coef(lm(f, data = dd))[paste0("q_", hn)])
  cat(sprintf("\nqgcomp package check (no fixed effects): package psi = %.6f, sum of coefficients = %.6f\n", pk$psi, mine))
  stopifnot(abs(pk$psi - mine) < 1e-8)
} else cat("\nqgcomp package not installed; skipping the package check.\n")
