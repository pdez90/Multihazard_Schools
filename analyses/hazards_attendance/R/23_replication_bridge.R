# ============================================================
# 23_replication_bridge.R -- REPLICATION, item 2. From our main model to the published one, one change at a time. Steps 0-2 change the sample (our full sample,
# their schools, their years); from step 2 on the analytical sample is fixed until the minimum-control rule. 95% CIs clustered by date at every step, so that the
# steps are comparable; the paper's jackknife is added at the end. RR for linear steps = 1 + b / (mean rate on smoke days without the effect).
# Output: replication_bridge.csv, replication_bridge_single_terms.csv
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R")); source(file.path(HA_DIR, "R", "functions.R")); source(file.path(HA_DIR, "R", "functions_replication.R"))
M <- main_data(); R <- rep_sample(); out <- list(); prev <- NULL
add <- function(step, change, m, d, lin, x = NULL) { b <- unname(coef(m)["s"]); i <- infl(m, d); s <- se_i(i); if (lin) { e <- d$s == 1; b0 <- weighted.mean(d$rate[e], d$enrolled[e]) - b; o <- data.table(rr = 1 + b / b0, lo = 1 + (b - 1.96 * s) / b0, hi = 1 + (b + 1.96 * s) / b0, points = b, points_lo = b - 1.96 * s, points_hi = b + 1.96 * s) } else { p <- points_(m, d, b); k <- function(v) (exp(v) - 1) * p["base_exposed"]; o <- data.table(rr = exp(b), lo = exp(b - 1.96 * s), hi = exp(b + 1.96 * s), points = k(b), points_lo = k(b - 1.96 * s), points_hi = k(b + 1.96 * s)) }
  o <- cbind(step = step, change = change, form = if (lin) "linear" else "Poisson", o, p = 2 * pnorm(-abs(b / s)), smoke_dates = length(smoke_dates(d)), school_days = nrow(d), schools = uniqueN(d$unit)); out[[length(out) + 1]] <<- o; cat(step, change, round(o$rr, 3), round(o$points, 2), "\n"); invisible(m) }
add("0", "our main model, corrected panel, 2010 to March 2020", mfit(M), M, TRUE)
A <- M[unit %in% R$unit]; add("1", "only their elementary, middle and high schools", mfit(A), A, TRUE); rm(M)
F_ <- merge(A[, c("unit", "date", "rate", "s", "week", MC, "mon", "dow", "sy"), with = FALSE], R[, .(unit, date, level, enrolled, y_np, y_rec, st = as.integer(s_tract > 0), temp, rh, holiday, days_rem, days_since, id)], by = c("unit", "date")); F_ <- add_basis(F_); rm(A)
add("2", "only 2011-12 to 2018-19 (sample fixed from here)", mfit(F_), F_, TRUE)
F_[, s := st]; add("3", "smoke from the tract file instead of the 10 km cell", mfit(F_), F_, TRUE)
F_[, id := .GRP, by = .(unit, sy, mon, dow)]; add("4", "school x year x month x weekday strata instead of our fixed effects", mfit(F_, fe = "id"), F_, TRUE)
F_[, rate_y := rate]; F_[, y := y_rec]; m5 <- feglm(as.formula(paste("rate ~ s +", rhs(MC), "| id")), F_, family = "poisson", weights = F_$enrolled, notes = FALSE, warn = FALSE, glm.tol = 1e-9, fixef.tol = 1e-8)
F2 <- copy(F_); b5 <- unname(coef(m5)["s"]); m5b <- pois(F_, cov = MC); add("5", "Poisson model of the rate, weighted by enrollment, instead of linear", m5b, F_, FALSE); out[[length(out)]][, note := sprintf("weighted-rate and count-with-offset forms give log RR %.6f and %.6f", b5, coef(m5b)["s"])]
add("6", "count with an enrollment offset instead of weights (algebraically the same)", m5b, F_, FALSE)
v <- setdiff(MC, "late_june"); add("7a", "drop our 17-30 June indicator", pois(F_, cov = v), F_, FALSE)
v <- setdiff(v, "first_week"); add("7b", "drop our first-week indicator", pois(F_, cov = v), F_, FALSE)
v <- setdiff(v, c("pre_break", "post_break")); add("7c", "drop our day before / after a break indicators", pois(F_, cov = v), F_, FALSE)
v <- setdiff(v, c("snow", "snow_prev", "cold")); add("7d", "drop snow and cold", pois(F_, cov = v), F_, FALSE)
add("7e", "drop precipitation (no covariates left)", pois(F_, cov = NULL), F_, FALSE)
add("7f", "add their temperature and humidity splines and holiday", pois(F_), F_, FALSE)
F_[, y := y_np]; add("8", "absent = enrolled minus present, instead of recorded absent", pois(F_), F_, FALSE)
G <- add_basis(keep_strata(copy(F_), rule = "counts")); add("9a", "at least 3 days in the stratum (matches the paper's counts)", pois(G), G, FALSE)
G <- add_basis(keep_strata(copy(F_), rule = "stated")); add("9b", "at least 3 smoke-free days in the stratum (as stated)", pois(G), G, FALSE); jj <- jk_se(jack_smoke(G)); b <- bs(G); o <- out[[length(out)]]; out[[length(out) + 1]] <- copy(o)[, `:=`(step = "10", change = "paper's jackknife over smoke dates instead of date clustering", lo = exp(b - 1.96 * jj), hi = exp(b + 1.96 * jj), points_lo = points * (exp(b - 1.96 * jj) - 1) / (exp(b) - 1), points_hi = points * (exp(b + 1.96 * jj) - 1) / (exp(b) - 1), p = 2 * pnorm(-abs(b / jj)))]
B <- rbindlist(out, fill = TRUE); B[, step_change_points := points - shift(points)]; fwrite(B, file.path(OUT_DIR, "replication_bridge.csv")); print(B[, .(step, change = substr(change, 1, 60), rr = round(rr, 3), lo = round(lo, 3), hi = round(hi, 3), points = round(points, 2), d = round(step_change_points, 2), p = signif(p, 2), smoke_dates, school_days)])
# --- the same terms one at a time, from both ends, with paired date-clustered intervals for the change
S <- list(); TERMS <- list(`17-30 June` = "late_june", `first five days` = "first_week", `day before / after a break` = c("pre_break", "post_break"), `snow and cold` = c("snow", "snow_prev", "cold"), precipitation = "ppt")
for (z in c("counts", "stated")) { G <- add_basis(keep_strata(copy(F_), rule = z)); m0 <- pois(G); i0 <- infl(m0, G); for (k in names(TERMS)) { m1 <- pois(G, cov = c(WXV, TERMS[[k]])); d_ <- unname(coef(m1)["s"] - coef(m0)["s"]); s <- pair_i(infl(m1, G), i0); S[[paste(z, k)]] <- data.table(model = MLAB[[z]], change = paste("add", k), before = exp(coef(m0)["s"]), after = exp(coef(m1)["s"]), ratio = exp(d_), ratio_lo = exp(d_ - 1.96 * s), ratio_hi = exp(d_ + 1.96 * s), p = 2 * pnorm(-abs(d_ / s)), unit = "RR") } }
m0 <- mfit(F_); i0 <- infl(m0, F_); for (k in names(TERMS)) { m1 <- mfit(F_, cov = setdiff(MC, TERMS[[k]])); d_ <- unname(coef(m1)["s"] - coef(m0)["s"]); s <- pair_i(infl(m1, F_), i0); S[[paste("m", k)]] <- data.table(model = MLAB[["main"]], change = paste("drop", k), before = coef(m0)["s"], after = coef(m1)["s"], ratio = d_, ratio_lo = d_ - 1.96 * s, ratio_hi = d_ + 1.96 * s, p = 2 * pnorm(-abs(d_ / s)), unit = "points (ratio columns = difference)") }
S <- rbindlist(S); fwrite(S, file.path(OUT_DIR, "replication_bridge_single_terms.csv")); print(S)
cat("check: influence-based and fixest date-clustered SE:", se_i(i0), se(m0, vcov = ~date)["s"], "\n")
