# Final test of the preceding summer: five July-August periods in one model. The rule is in the addendum to output/ANALYSIS_PLAN.md.
source(file.path(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"), "R", "00_config.R")); suppressPackageStartupMessages(library(ggplot2))
D <- read_fst(file.path(DER, "model_panel.fst"), as.data.table = TRUE)
w <- read_fst(file.path(DER, "district_schoolyear_windows.fst"), columns = c("leaid", "sy", "H_H", "S_H", "HS_H"), as.data.table = TRUE)
# H_H of school year sy counts July-August of calendar year sy - 1
PER <- c(m2 = -2, m1 = -1, p0 = 0, p1 = 1, p2 = 2); PLAB <- c(m2 = "t-2: summer a year earlier", m1 = "t-1: preceding summer", p0 = "t: summer just after testing", p1 = "t+1: one year later", p2 = "t+2: two years later")
for (k in names(PER)) { x <- w[, .(leaid, sy = sy - 1L - as.integer(PER[[k]]), H_H, S_H, HS_H)]; setnames(x, 3:5, paste0(c("H_", "S_", "HS_"), k)); D <- merge(D, x, by = c("leaid", "sy"), all.x = TRUE) }
D[is.na(days_heat), (grep("^(H|HS)_(m2|m1|p0|p1|p2)$", names(D), value = TRUE)) := NA]   # no heat baseline: unknown, not zero
stopifnot(D[!is.na(HS_m1) & !is.na(HS_H), all(HS_m1 == HS_H)], D[!is.na(HS_p0) & !is.na(HS_I), all(HS_p0 == HS_I)])   # same as windows H and I
save_csv(data.table(period = PLAB, example_test_spring = 2015, summer = 2015 + PER), "final_summer_timing_example.csv")
hs <- paste0("HS_", names(PER)); V <- as.vector(outer(c("H", "S", "HS"), names(PER), paste, sep = "_")); one <- function(k, s = 1) setNames(s, paste0("HS_", k))
fut <- c(HS_p0 = -1/3, HS_p1 = -1/3, HS_p2 = -1/3); tot <- function(k) setNames(rep(1, 3), paste0(c("H_", "S_", "HS_"), k))
CMB <- c(setNames(lapply(names(PER), one), paste("excess", PLAB)), list(`excess: average of future summers` = -fut, `preceding minus average of future summers` = c(HS_m1 = 1, fut), `preceding minus t` = c(HS_m1 = 1, HS_p0 = -1),
  `preceding minus t+1` = c(HS_m1 = 1, HS_p1 = -1), `preceding minus t+2` = c(HS_m1 = 1, HS_p2 = -1), `preceding minus t-2` = c(HS_m1 = 1, HS_m2 = -1)), setNames(lapply(names(PER), tot), paste("total", PLAB)))
JOINT <- list(`future summers jointly zero` = c("HS_p0", "HS_p1", "HS_p2"))
B <- 9999
# restricted wild cluster bootstrap for R b = 0 (R may have several rows). Fixed effects and trends are nested in states, so the demeaned data can be reused.
wild <- function(d, y, fe, Rs) {
  X <- c(V, CONTROLS); M <- sapply(c(y, X), function(v) resid(feols(as.formula(paste(v, "~ 1 |", fe)), d, notes = FALSE, fixef.rm = "none", fixef.tol = 1e-8)))
  Y <- M[, 1]; X0 <- M[, -1]; A <- solve(crossprod(X0)); b <- drop(A %*% crossprod(X0, Y)); sg <- as.integer(factor(d$state_fips)); G <- max(sg)
  XX <- lapply(split(seq_along(sg), sg), function(i) crossprod(X0[i, , drop = FALSE])); S0 <- rowsum(X0 * drop(Y - X0 %*% b), sg)
  sapply(Rs, function(Rw) { R <- matrix(0, length(Rw), ncol(X0), dimnames = list(NULL, colnames(X0))); for (i in seq_along(Rw)) R[i, names(Rw[[i]])] <- Rw[[i]]
    stat <- function(b, S) { q <- S %*% A %*% t(R); r <- drop(R %*% b); drop(r %*% solve(crossprod(q), r)) }
    br <- b - drop(A %*% t(R) %*% solve(R %*% A %*% t(R), R %*% b)); Sr <- rowsum(X0 * drop(Y - X0 %*% br), sg); t0 <- stat(b, S0); set.seed(20261224)
    tb <- replicate(B, { g <- sample(c(-1, 1), G, TRUE); db <- drop(A %*% crossprod(Sr, g)); stat(db, Sr * g - t(vapply(XX, function(q) drop(q %*% db), db))) })
    mean(tb >= t0) })
}
RS <- list(`excess t-1: preceding summer` = list(CMB[["excess t-1: preceding summer"]]), `preceding minus average of future summers` = list(CMB[["preceding minus average of future summers"]]), `preceding minus t-2` = list(CMB[["preceding minus t-2"]]), `future summers jointly zero` = lapply(c("p0", "p1", "p2"), one))
res <- list(); jt <- list(); cr <- list(); smp <- list()
for (s in c("spring-testing", "all states", "spring-testing without California")) for (o in names(YS)) {
  y <- YS[[o]]; need <- c(y, V, CONTROLS); d <- D[(s == "all states" | spring) & (s != "spring-testing without California" | state_fips != "06") & complete.cases(D[, ..need])]
  repeat { n <- nrow(d); d <- d[, if (.N > 2) .SD, by = leaid][, if (.N > 1) .SD, by = state_sy]; if (nrow(d) == n) break }    # one sample for both models: three or more years per district
  smp[[length(smp) + 1]] <- data.table(sample = s, outcome = o, n = nrow(d), districts = uniqueN(d$leaid), states = uniqueN(d$state_fips), years = paste(sort(unique(d$sy)), collapse = " "), d[, lapply(.SD, function(x) mean(x > 0)), .SDcols = hs])
  for (tr in c("with district trends", "without trends")) { fe <- if (tr == "with district trends") "leaid[sy] + state_sy" else "leaid + state_sy"
    r <- fit(d, y, V, CMB, fe = fe, full = TRUE); m <- attr(r, "model"); attr(r, "model") <- NULL; r <- copy(r); r[, mdd := 2.8 * se_state]; stopifnot(r$n[1] == nrow(d))
    G <- uniqueN(d$state_fips); wt <- function(cl, g) { k <- JOINT[[1]]; b <- coef(m)[k]; f <- drop(b %*% solve(vcov(m, cluster = cl)[k, k], b)) / 3; c(f, pf(f, 3, g - 1, lower.tail = FALSE)) }
    a <- wt(~state_fips, G); a2 <- wt(~leaid, uniqueN(d$leaid)); pw <- if (s == "spring-testing" || tr == "with district trends") wild(d, y, fe, RS) else NULL
    r[, p_wild := if (is.null(pw)) NA_real_ else unname(pw[term])]
    res[[length(res) + 1]] <- cbind(sample = s, outcome = o, model = tr, r); jt[[length(jt) + 1]] <- data.table(sample = s, outcome = o, model = tr, test = names(JOINT), F_state = a[1], p_state = a[2], p_district = a2[2], p_wild = if (is.null(pw)) NA_real_ else pw[["future summers jointly zero"]], n = nrow(d))
    if (s == "spring-testing") { q <- sapply(hs, function(v) resid(feols(as.formula(paste(v, "~ 1 |", fe)), d, notes = FALSE, fixef.rm = "none"))); cr[[length(cr) + 1]] <- cbind(outcome = o, basis = paste("after effects,", tr), period = names(PER), as.data.table(cor(q)))
      if (tr == "without trends") cr[[length(cr) + 1]] <- cbind(outcome = o, basis = "raw", period = names(PER), as.data.table(cor(d[, ..hs]))) }
  }
}
res <- save_csv(rbindlist(res), "final_summer_estimates.csv"); jt <- save_csv(rbindlist(jt), "final_summer_joint_tests.csv"); cr <- save_csv(rbindlist(cr), "final_summer_correlations.csv"); smp <- save_csv(rbindlist(smp), "final_summer_samples.csv")
ru <- rbindlist(lapply(names(YS), function(o) { x <- res[sample == "spring-testing" & outcome == o & model == "with district trends"]; a <- x[term == "excess t-1: preceding summer"]; b <- x[term == "preceding minus average of future summers"]; j <- jt[sample == "spring-testing" & outcome == o & model == "with district trends"]
  data.table(outcome = o, rule1_negative_ci_excludes_zero = a$ci_high < 0, rule2_differs_from_future_average = b$p_state < .05, rule3_future_not_jointly_nonzero = j$p_state >= .05) }))
ru[, all_hold := rule1_negative_ci_excludes_zero & rule2_differs_from_future_average & rule3_future_not_jointly_nonzero]; save_csv(ru, "final_summer_decision.csv")
options(width = 200); print(smp); print(res[, .(s = sub("spring-testing", "spr", sample), outcome, m = substr(model, 1, 7), term, e = round(1000 * estimate, 2), lo = round(1000 * ci_low, 2), hi = round(1000 * ci_high, 2), ps = signif(p_state, 2), pd = signif(p_district, 2), pw = signif(p_wild, 2), mdd = round(1000 * mdd, 2))], nrows = 300)
print(jt); print(cr); print(ru)
g <- res[sample == "spring-testing" & grepl("^excess t", term)]; g[, `:=`(term = factor(sub("^excess ", "", term), rev(PLAB)), outcome = factor(c(reading = "Reading", math = "Math")[outcome], c("Reading", "Math")), model = factor(model, c("with district trends", "without trends"), c("With district trends", "Without trends")))]
ggsave(file.path(FIG, "final_summer_test.png"), ggplot(g, aes(1000 * estimate, term, colour = model)) + geom_vline(xintercept = 0, colour = "#999999") + geom_errorbar(aes(xmin = 1000 * ci_low, xmax = 1000 * ci_high), width = 0, linewidth = .8, orientation = "y", position = position_dodge(.6)) +
  geom_point(size = 2.6, position = position_dodge(.6)) + facet_wrap(~outcome) + scale_colour_manual(values = c("#1f5f8b", "#d95f02"), name = NULL) + labs(title = "Same-day heat and smoke in five summers, all in one model", subtitle = "Scores from spring of year t. Summers t, t+1 and t+2 come after the tests", x = "Thousandths of an SD per day, with 95% CI clustered by state", y = NULL) +
  theme_minimal(base_size = 12) + theme(legend.position = "top", legend.justification = "left", panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(), plot.title.position = "plot", strip.text = element_text(face = "bold", hjust = 0)), width = 10, height = 4.8, dpi = 300, bg = "white")
