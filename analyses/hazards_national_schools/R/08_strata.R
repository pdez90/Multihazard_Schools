# ============================================================
# 08_strata.R -- main tests by school group. One model per test and stratum: every exposure in the model interacts with
# the group, all groups share school and state-by-year effects. The result of interest is the DIFFERENCE between groups:
#   poverty higher - lower; race/ethnicity Q4 - Q1 of the school's share; level vs elementary; locale vs city.
# q: Benjamini-Hochberg across all differences. Writes output/strata_groups.csv, strata_differences.csv
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R")); source(file.path(HN_DIR, "R", "functions.R")); suppressPackageStartupMessages(library(parallel)); options(width = 230)
d <- main_sample(load_panel()); V <- grep("^s_", names(d), value = TRUE); setDTthreads(1); setFixest_nthreads(1)
one <- function(k, v, grp_fe = FALSE) {
  xs <- MAIN[[k]]; cols <- paste0(xs, "_sch_p"); z <- d[complete.cases(d[, c(cols, v), with = FALSE]), c("pct", "ncessch", "geo", "st", "state_sy", "enrollment", cols, v), with = FALSE]; lev <- sort(unique(z[[v]])); nm <- character()
  for (i in seq_along(xs)) for (g in seq_along(lev)) { n <- sprintf("x%d_g%d", i, g); nm <- c(nm, n); set(z, j = n, value = z[[cols[i]]] / unit_of(xs[i]) * (z[[v]] == lev[g])) }
  m <- feols(as.formula(paste("pct ~", paste(nm, collapse = "+"), "|", if (grp_fe) paste0("ncessch + state_sy^", v) else FE0)), z, weights = ~enrollment, cluster = ~geo); b <- coef(m); VV <- vcov(m); VS <- vcov(m, cluster = ~st); df <- degrees_freedom(m, "t"); dfs <- uniqueN(z$st) - 1; u <- z[obs(m)]
  est <- function(w) { w <- w[names(b)]; w[is.na(w)] <- 0; e <- sum(w * b); s <- sqrt(c(w %*% VV %*% w)); ss <- sqrt(c(w %*% VS %*% w)); data.table(estimate = e, ci_low = e - qt(.975, df) * s, ci_high = e + qt(.975, df) * s, p = 2 * pt(-abs(e / s), df), ci_low_state = e - qt(.975, dfs) * ss, ci_high_state = e + qt(.975, dfs) * ss, p_state = 2 * pt(-abs(e / ss), dfs)) }
  gi <- sprintf("x1_g%d", seq_along(lev)); ok <- gi %in% names(b)
  G <- rbindlist(lapply(seq_along(lev), function(g) { x <- u[u[[v]] == lev[g]]; cbind(data.table(test = k, stratum = sub("^s_", "", v), group = lev[g], per_days = unit_of(xs[1])), if (ok[g]) est(setNames(1, gi[g])) else data.table(estimate = NA_real_), data.table(n_obs = nrow(x), schools = uniqueN(x$ncessch), districts = uniqueN(x$geo), mean_days = mean(x[[cols[1]]]))) }), fill = TRUE)
  tg <- if (grepl("black|hispanic|asian|white", v)) length(lev) else 2:length(lev)
  D <- rbindlist(lapply(tg, function(g) cbind(data.table(test = k, stratum = sub("^s_", "", v), contrast = paste(lev[g], "minus", lev[1]), per_days = unit_of(xs[1])), if (ok[g] && ok[1]) est(setNames(c(1, -1), gi[c(g, 1)])) else data.table(estimate = NA_real_), n_obs = nobs(m))), fill = TRUE); list(G, D)
}
j <- CJ(k = names(MAIN), v = V, sorted = FALSE); r <- mclapply(seq_len(nrow(j)), function(i) one(j$k[i], j$v[i]), mc.cores = WORKERS); bad <- vapply(r, inherits, TRUE, "try-error"); if (any(bad)) { print(r[bad][[1]]); stop("a stratum failed") }
# added check: group-by-state-by-year effects, so each group is compared only with the same group in the same state and year
r2 <- mclapply(seq_len(nrow(j)), function(i) one(j$k[i], j$v[i], TRUE), mc.cores = WORKERS); stopifnot(!any(vapply(r2, inherits, TRUE, "try-error")))
D2 <- rbindlist(lapply(r2, `[[`, 2), fill = TRUE); D2[, `:=`(q = p.adjust(p, "BH"), q_state = p.adjust(p_state, "BH"))]; fwrite(D2, file.path(OUT_DIR, "strata_differences_group_state_year.csv")); fwrite(rbindlist(lapply(r2, `[[`, 1), fill = TRUE), file.path(OUT_DIR, "strata_groups_group_state_year.csv"))
cat("\n== differences, group-by-state-by-year effects (added) ==\n"); print(D2[, .(test, stratum, contrast, diff = fmt(estimate, ci_low, ci_high), p = signif(p, 2), q = signif(q, 2), p_state = signif(p_state, 2), q_state = signif(q_state, 2), n_obs)], nrows = 200)
G <- rbindlist(lapply(r, `[[`, 1), fill = TRUE); D <- rbindlist(lapply(r, `[[`, 2), fill = TRUE); D[, `:=`(q = p.adjust(p, "BH"), q_state = p.adjust(p_state, "BH"))]; fwrite(G, file.path(OUT_DIR, "strata_groups.csv")); fwrite(D, file.path(OUT_DIR, "strata_differences.csv"))
cat("\n== differences ==\n"); print(D[, .(test, stratum, contrast, diff = fmt(estimate, ci_low, ci_high), p = signif(p, 2), q = signif(q, 2), p_state = signif(p_state, 2), q_state = signif(q_state, 2), n_obs)], nrows = 200)
cat("\n== groups ==\n"); print(G[, .(test, stratum, group, est = fmt(estimate, ci_low, ci_high), p = signif(p, 2), schools, days = round(mean_days, 2))], nrows = 300)
