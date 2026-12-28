# Step 1: heat and smoke days by window of the school year.
source(file.path(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"), "R", "00_config.R"))
D <- read_fst(file.path(DER, "model_panel.fst"), as.data.table = TRUE); FULL <- 0.00142
res <- list(); sup <- list(); jt <- list()
for (smp in c("spring-testing", "all states")) for (o in names(YS)) {
  d0 <- if (smp == "all states") D else D[spring == TRUE]; y <- YS[[o]]
  d0 <- d0[complete.cases(d0[, c(y, "days_heat", "H_I", CONTROLS), with = FALSE])]
  for (w in names(WLAB)) {
    v <- paste0(c("H", "S", "HS"), "_", w); r <- fit(d0, y, v, hsx(v[1], v[2], v[3])); r[, mde := 2.8 * se_state]
    res[[length(res) + 1]] <- cbind(sample = smp, outcome = o, window = WLAB[[w]], r)
    x <- d0[[v[3]]]; rm <- feols(as.formula(paste(v[3], "~", paste(c(v[1:2], CONTROLS), collapse = "+"), "| leaid + state_sy")), d0); rf <- feols(as.formula(paste(v[3], "~ 1 | leaid + state_sy")), d0)
    sup[[length(sup) + 1]] <- data.table(sample = smp, outcome = o, window = WLAB[[w]], district_years = nrow(d0), exposed_district_years = sum(x > 0), share_exposed = mean(x > 0),
      exposed_districts = uniqueN(d0$leaid[x > 0]), states = uniqueN(d0$state_fips[x > 0]), years = uniqueN(d0$sy[x > 0]), mean_HS_days = mean(x), sd_total = sd(x), sd_after_effects = sd(resid(rf)), sd_after_effects_heat_smoke = sd(resid(rm)))
  }
  # all windows at once
  W <- c("D", "AprMay", "June", "H"); V <- as.vector(outer(c("H", "S", "HS"), W, paste, sep = "_"))
  cmb <- setNames(lapply(W, function(w) setNames(1, paste0("HS_", w))), paste("excess", WLAB[W]))
  dif <- function(a, b) setNames(c(1, -1), paste0("HS_", c(a, b))); tot <- function(w, s = 1) setNames(rep(s, 3), paste0(c("H", "S", "HS"), "_", w))
  cmb <- c(cmb, list(`excess: pre minus June` = dif("D", "June"), `excess: pre minus Apr-May` = dif("D", "AprMay"), `excess: pre minus preceding Jul-Aug` = dif("D", "H"),
    `total D Sep-Mar` = tot("D"), `total June` = tot("June"), `total: pre minus June` = c(tot("D"), tot("June", -1))))
  jt[[length(jt) + 1]] <- cbind(sample = smp, outcome = o, model = "joint", fit(d0, y, V, cmb))
  VI <- c(V, "H_I", "S_I", "HS_I"); cmbI <- c(cmb[1:4], list(`excess I following Jul-Aug` = c(HS_I = 1), `excess: pre minus June` = dif("D", "June"), `excess: pre minus following Jul-Aug` = dif("D", "I"), `excess: pre minus mean of June and following Jul-Aug` = c(HS_D = 1, HS_June = -.5, HS_I = -.5)))
  jt[[length(jt) + 1]] <- cbind(sample = smp, outcome = o, model = "joint + following Jul-Aug", fit(d0, y, VI, cmbI))
}
res <- rbindlist(res); sup <- rbindlist(sup); jt <- rbindlist(jt)
save_csv(res, "step1_windows.csv"); save_csv(sup, "step1_support.csv"); save_csv(jt, "step1_joint.csv")
p <- function(x) print(x[, .(sample = substr(sample, 1, 6), outcome, w = if ("window" %in% names(x)) window else paste(model, term), term, e = round(1000 * estimate, 2), lo = round(1000 * ci_low, 2), hi = round(1000 * ci_high, 2), ps = signif(p_state, 2), pd = signif(p_district, 2), n)], nrows = 300)
options(width = 200); p(res[term %in% c("excess", "total")]); p(jt); print(sup)
