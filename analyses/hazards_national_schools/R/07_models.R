# ============================================================
# 07_models.R -- main tests, joint models, mixture, total PM2.5, and every check on every main test.
# Writes output/main_tests.csv, exploratory_tests.csv, checks_all.csv, leave_one_state_out.csv, mixture_qgcomp.csv
# q-values: Benjamini-Hochberg across the 7 main tests, and separately across the exploratory tests.
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R")); source(file.path(HN_DIR, "R", "functions.R")); suppressPackageStartupMessages(library(parallel)); options(width = 230)
A <- load_panel(); d <- main_sample(A); has_all <- function(x) length(x) > 0
r3 <- function(x) x[, lapply(.SD, function(v) if (is.numeric(v)) signif(v, 3) else v)]
# ---- main tests ----
M <- run_main(d, "main"); M[, `:=`(q = p.adjust(p, "BH"), q_state = p.adjust(p_state, "BH"), label = LAB[test])]; fwrite(M, file.path(OUT_DIR, "main_tests.csv"))
cat("\n== main tests ==\n"); print(r3(M[, .(test, per_days, estimate, ci_low, ci_high, p, q, ci_low_state, ci_high_state, p_state, q_state, n_obs, n_schools, n_districts, mean_days, pct_exposed, schools_exposure_varies)]))
# sample accounting, and every term of the two pair models: a pair day's total = its two components + the pair term
B <- rbindlist(lapply(names(MAIN), function(k) { v <- paste0(MAIN[[k]], "_sch_p"); z <- d[complete.cases(d[, ..v])]
  m <- feols(as.formula(paste("pct ~", paste(v, collapse = "+"), "|", FE0)), z, weights = ~enrollment, cluster = ~geo); u <- z[obs(m)]
  a <- d[, .(panel = .N, missing_exposure = sum(!complete.cases(.SD))), by = sy, .SDcols = v]
  b <- merge(a, u[, .(used = .N, schools = uniqueN(ncessch), districts = uniqueN(geo)), by = sy], by = "sy"); b[, `:=`(test = k, seen_once_dropped = panel - missing_exposure - used)]; b }))
fwrite(B, file.path(OUT_DIR, "sample_by_year.csv")); cat("\n== sample by year ==\n"); print(B)
P <- rbindlist(lapply(c("heat_smoke", "smoke_ozone"), function(k) { v <- paste0(MAIN[[k]], "_sch_p")
  m <- feols(as.formula(paste("pct ~", paste(v, collapse = "+"), "|", FE0)), d, weights = ~enrollment, cluster = ~geo); b <- coef(m)[v]
  Vs <- list(vcov(m)[v, v], vcov(m, cluster = ~st)[v, v]); W <- list(c(1, 0, 0), c(0, 1, 0), c(0, 0, 1), c(1, 1, 1)); df <- degrees_freedom(m, "t"); ds <- uniqueN(d$st) - 1
  rbindlist(lapply(1:4, function(i) { w <- W[[i]]; e <- sum(w * b); s <- vapply(Vs, function(q) sqrt(c(w %*% q %*% w)), 1)
    data.table(model = k, term = c(v, "TOTAL: one pair day vs a day with neither")[i], estimate = e, ci_low = e - qt(.975, df) * s[1], ci_high = e + qt(.975, df) * s[1], p = 2 * pt(-abs(e / s[1]), df), p_state = 2 * pt(-abs(e / s[2]), ds)) })) }))
fwrite(P, file.path(OUT_DIR, "pair_components.csv")); cat("\n== pair models, all terms, per day ==\n"); print(r3(P))
# ---- exploratory ----
E <- list(cbind(model = "five hazards together", fit(d, HAZ, report = HAZ)), cbind(model = "exactly 1 and 2+ together", fit(d, c("exactly_1", "atleast_2"), report = c("exactly_1", "atleast_2"))))
ty <- grep("^only_.*_sch_p$", names(d), value = TRUE); sh <- vapply(ty, function(v) mean(d[[v]] > 0, na.rm = TRUE), 1); keep <- sub("_sch_p$", "", names(sh)[sh >= .01]); rare <- names(sh)[sh < .01]
d[, only_other_sch_p := rowSums(.SD), .SDcols = rare]; cat("\nday types pooled as other (under 1% of school-years):", sub("only_", "", sub("_sch_p", "", rare)), "\n")
E[[3]] <- cbind(model = "day types together", fit(d, c(keep, "only_other"), report = c(keep, "only_other")))
E[[4]] <- cbind(model = "exactly 1 alone", fit(d, "exactly_1")); E[[5]] <- cbind(model = "2+ alone", fit(d, "atleast_2")); E[[6]] <- cbind(model = "any hazard", fit(d, "any_hazard"))
for (v in c("pm_mean", "pm_gt35", "pm_gt15")) E[[length(E) + 1]] <- cbind(model = "total PM2.5 (GHAP), one measure per model", fit(d, v))
# 2+ minus exactly 1, per 10 days
dc <- d[!is.na(atleast_2_sch_p)]; m <- feols(pct ~ I(any_hazard_sch_p / 10) + I(atleast_2_sch_p / 10) | ncessch + state_sy, dc, weights = ~enrollment, cluster = ~geo); k <- coeftable(m)[2, ]; ci <- confint(m)[2, ]
E[[length(E) + 1]] <- data.table(model = "difference: a 2+ day minus an exactly-1 day", exposure = "atleast_2", per_days = 10, estimate = k[1], ci_low = ci[[1]], ci_high = ci[[2]], se = k[2], p = k[4], p_state = coeftable(m, cluster = ~st)[2, 4], n_obs = nobs(m))
# quantile g-computation, as hazards_outcomes R/06: scores 0-3 (hazards with over 25% zeros: 0, then tertiles of non-zero days)
quantize <- function(x, q = 4) { cs <- function(v, k) { br <- unique(quantile(v, seq(0, 1, length.out = k + 1))); if (length(br) < 2) return(rep(0L, length(v))); as.integer(cut(v, br, include.lowest = TRUE, labels = FALSE)) - 1L }
  if (mean(x == 0) > 1 / q) { s <- integer(length(x)); s[x > 0] <- 1L + cs(x[x > 0], q - 1); s } else cs(x, q) }
qg <- function(d, spec, hz = HAZ) { v <- paste0(hz, "_sch_p"); z <- d[complete.cases(d[, ..v])]; for (h in hz) set(z, j = paste0("q_", h), value = as.numeric(quantize(z[[paste0(h, "_sch_p")]]))); qx <- paste0("q_", hz)
  m <- feols(as.formula(paste("pct ~", paste(qx, collapse = "+"), "|", FE0)), z, weights = ~enrollment, cluster = ~geo); b <- coef(m)[qx]; g <- function(V) { s <- sqrt(sum(V[qx, qx])); c(s, 2 * pt(-abs(sum(b) / s), degrees_freedom(m, "t"))) }; a <- g(vcov(m)); s <- g(vcov(m, cluster = ~st)); tc <- qt(.975, degrees_freedom(m, "t"))
  cbind(data.table(model = paste("mixture (quantile g-computation),", spec), exposure = "all hazards up one score", per_days = NA, estimate = sum(b), ci_low = sum(b) - tc * a[1], ci_high = sum(b) + tc * a[1], se = a[1], p = a[2], p_state = s[2], n_obs = nobs(m)), as.data.table(as.list(round(b, 4)))) }
Q <- rbind(qg(d, "five hazards"), qg(d, "heat, smoke, ozone", HAZ[1:3]), fill = TRUE); fwrite(Q, file.path(OUT_DIR, "mixture_qgcomp.csv")); E[[length(E) + 1]] <- Q[, 1:10]
E <- rbindlist(E, fill = TRUE); E[, q := p.adjust(p, "BH")]; fwrite(E, file.path(OUT_DIR, "exploratory_tests.csv")); cat("\n== exploratory ==\n"); print(r3(E[, .(model, exposure, per_days, estimate, ci_low, ci_high, p, q, p_state, n_obs, pct_exposed, years, note)]), nrows = 80); cat("\nmixture\n"); print(Q)
# ---- checks ----
C <- list(M[, !c("q", "q_state", "label")], run_main(d[sy != 2021], "(i) without 2020-21"))
# (ii) next year's hazard days, with this year's in the model; school years whose next year is complete in the hazard files (to 2021-22)
dl <- d[sy <= 2022]; for (k in names(MAIN)) { x <- MAIN[[k]]; v <- c(paste0("lead_", x, "_sch_p"), paste0(x, "_sch_p")); z <- fit(dl, c(paste0("lead_", x), x), vv = v, report = c(paste0("lead_", x[1]), x[1])); C[[length(C) + 1]] <- cbind(check = c("(ii) placebo: next-year days", "(ii) this-year days, next year in the model"), test = k, z) }
C <- c(C, list(run_main(d, "(iv) district-by-year effects", fe = "ncessch + geo_sy"), run_main(d, "(v) full year, July-June", win = "full"), run_main(d, "(v) September-May", win = "sepmay"),
  run_main(A, "(vi) adds 2013-14, 2015-16; definition x state x year effects", fe = "ncessch + def_state_sy"), run_main(A[, ncessch_def := paste(ncessch, def10)], "(vi) same, school effect separate by definition", fe = "ncessch_def + def_state_sy"),
  run_main(d, "(vii) district exposure", src = "d"), run_main(d, "(viii) unweighted", wt = NULL), run_main(d[st != "06"], "(iii) without California")))
fl <- fread(file.path(OUT_DIR, "outcome_state_flags.csv"), colClasses = list(character = "st")); C[[length(C) + 1]] <- run_main(d[!paste(st, sy) %in% paste(fl$st, fl$sy)], "added: without flagged state-years"); C[[length(C) + 1]] <- run_main(d[!virtual %in% 1], "added: without fully virtual schools")
C <- rbindlist(C, fill = TRUE); fwrite(C, file.path(OUT_DIR, "checks_all.csv")); C[, res := fifelse(is.na(estimate), note, sprintf("%.3f (%.3f, %.3f) p=%.3g / state p=%.3g n=%d", estimate, ci_low, ci_high, p, p_state, n_obs))]
cat("\n== checks ==\n"); for (k in names(MAIN)) { cat("\n--", k, "per", unit_of(k), "day(s)\n"); print(C[test == k, .(check, res)], justify = "left") }
# (iii) leave one state out
S <- sort(unique(d$st)); j <- CJ(k = names(MAIN), s = S, sorted = FALSE); setDTthreads(1); setFixest_nthreads(1)
cols <- c("pct", "ncessch", "geo", "leaid", "st", "sy", "state_sy", "def_state_sy", "geo_sy", "enrollment", paste0(unique(unlist(MAIN)), "_sch_p")); ds <- d[, ..cols]
L <- mclapply(seq_len(nrow(j)), function(i) cbind(j[i], fit(ds[st != j$s[i]], MAIN[[j$k[i]]])), mc.cores = WORKERS); stopifnot(all(vapply(L, is.data.table, TRUE))); L <- rbindlist(L, fill = TRUE); fwrite(L, file.path(OUT_DIR, "leave_one_state_out.csv"))
cat("\n== (iii) leave one state out ==\n"); print(L[, .(states = .N, min = signif(min(estimate), 3), without = s[which.min(estimate)], max = signif(max(estimate), 3), without_ = s[which.max(estimate)], n_p05 = sum(p < .05), max_p = signif(max(p), 3), n_state_p05 = sum(p_state < .05)), by = .(test = k)])
