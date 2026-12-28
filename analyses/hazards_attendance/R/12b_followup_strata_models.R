# ============================================================
# 12b_followup_strata_models.R -- FOLLOW-UP, specified after the main results were seen. Stratified models, January 2010 - 13 March 2020.
# One model per exposure and stratum variable: exposure x stratum, with the main model's fixed effects shared by all strata and the
# calendar terms varying by stratum (shared for season, which is itself a calendar stratum). Weighted, clustered by unit and date.
#   fe = main   unit-by-year + month-by-year + weekday;   fe = date   unit-by-year + one effect per date (same-day comparison of strata)
# Reported: each stratum, its difference from the first stratum with a CI, and a joint Wald test that all strata are equal.
# A stratum with fewer than 5 exposed dates is "too few dates" and is left out of the joint test.
# Checks, for every exposure x stratum variable with a difference or joint test p < 0.05 in either model: without 17-30 June; placebo
# (the same exposure 5-10 school days ahead, by stratum, added to the model); months and weekdays that vary by stratum.
# DLNM by poverty (median split) and school level: cumulative effect over lags 0-7 at 85 and 90 F vs 65 F, with the two checks.
# q: Benjamini-Hochberg over all joint tests within city, level and fe.
# Usage: Rscript 12b_followup_strata_models.R   -> output/followup_D_strata.csv, followup_D_dlnm_strata.csv
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
source(file.path(HA_DIR, "R", "functions.R")); source(file.path(HA_DIR, "R", "functions_followup.R")); source(file.path(HA_DIR, "R", "functions_dlnm.R")); a <- commandArgs(TRUE); PD <- file.path(OUT_DIR, "parts_followup")
if (!length(a)) {
  sv <- c("poverty2", "poverty3", "black", "hispanic", "asian", "white", "level", "place", "season")
  J <- rbind(data.table(level = "school", pl = "NYC", v = c(sv, "cooling")), data.table(level = "school", pl = "RI", v = sv), CJ(level = "district", pl = c("NYC", "RI"), v = c("poverty2", "poverty3")), CJ(level = "school", pl = c("NYC", "RI"), v = c("dlnm_poverty2", "dlnm_level")))
  J <- J[order(pl != "NYC" | level != "school")]; fo <- function(k, i) file.path(PD, sprintf("%s_%s.csv", k, paste(unlist(J[i]), collapse = "_")))
  st <- unlist(parallel::mclapply(seq_len(nrow(J)), function(i) { lg <- file.path(LOG_DIR, sprintf("12b_%s.txt", paste(unlist(J[i]), collapse = "_"))); system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(HA_DIR, "R", "12b_followup_strata_models.R")), unlist(J[i])), stdout = lg, stderr = lg) }, mc.cores = 6, mc.preschedule = FALSE))
  if (any(st != 0)) { print(cbind(J, st)); stop("a part failed; see logs/12b_*.txt") }
  dl <- grepl("^dlnm", J$v); r <- rbindlist(lapply(which(!dl), function(i) fread(fo("D", i))), fill = TRUE); r[is.na(flag), flag := ""]
  r[, q := NA_real_]; r[check == "main" & quantity == "joint test of equality" & flag == "", q := p.adjust(p, "BH"), by = .(place, level, fe)]; r[, note := NOTE]; fwrite(r, file.path(OUT_DIR, "followup_D_strata.csv"))
  z <- rbindlist(lapply(which(dl), function(i) fread(fo("D", i))), fill = TRUE); z[is.na(flag), flag := ""]; z[, note := NOTE]; fwrite(z, file.path(OUT_DIR, "followup_D_dlnm_strata.csv")); cat("rows", nrow(r), nrow(z), "\n"); quit(save = "no")
}
setFixest_nthreads(3); lev <- a[1]; pl <- a[2]; v <- sub("^dlnm_", "", a[3]); isd <- grepl("^dlnm", a[3]); Z <- load_fu(lev, pl, "main"); d <- Z$d; X <- Z$X; out <- file.path(PD, sprintf("D_%s.csv", paste(a, collapse = "_"))); meta <- data.table(level = lev, place = pl, variable = v)
if (v == "season") d[, g := c("2 Dec-Feb", "2 Dec-Feb", "3 Mar-May", "3 Mar-May", "3 Mar-May", "4 June", NA, "1 Sep-Nov", "1 Sep-Nov", "1 Sep-Nov", "1 Sep-Nov", "2 Dec-Feb")[mon]] else {
  S <- fread(file.path(DERIVED_DIR, paste0("strata_", lev, ".csv")), colClasses = "character", na.strings = ""); key <- if (lev == "school") "unit" else "district"; S <- S[place == pl]; d[, g := S[[paste0("s_", v)]][match(d[[key]], S[[key]])]] }
cat("rows without a stratum:", round(100 * mean(is.na(d$g)), 2), "%\n"); d <- d[!is.na(g)]; GG <- sort(unique(d$g)); stopifnot(length(GG) >= 2); shared <- v == "season"
wald <- function(b, V, L, df) { q <- L %*% b; W <- as.numeric(t(q) %*% MASS::ginv(L %*% V %*% t(L)) %*% q) / nrow(L); c(W, pf(W, nrow(L), df, lower.tail = FALSE)) }
# feols with the two covariance matrices; a fit with a missing value in them (seen once in a parallel run, not repeatable) is run again and logged
fit_v <- function(f, D) { for (t in 1:4) { m <- feols(f, data = D, weights = ~enrolled, cluster = ~unit + date, nthreads = if (t == 1) 3 else 1); V <- vcov(m); Vw <- vcov(m, cluster = ~unit + week); if (all(is.finite(V)) && all(is.finite(Vw)) && all(is.finite(coef(m)))) return(list(m = m, V = V, Vw = Vw)); cat("REFIT", t, deparse(f)[1], "\n") }; stop("non-finite covariance after 4 fits") }
if (!isd) {
  LL <- read_fst(file.path(DERIVED_DIR, paste0("leads_added_", lev, "_", tolower(pl), ".fst")), as.data.table = TRUE); kk <- c(if (lev == "school") "pid" else "district", "sy", "date"); d[, L_pm_10 := LL[d, on = kk, x.pm_f5_10]]; rm(LL)
  hot <- (X$tmax >= 85) * 1L; smk <- (X$smoke > 0) * 1L; h3 <- roll_any(hot, 3); s3 <- roll_any(smk, 3); b3 <- h3 * s3
  # 5-10 school days ahead, within the school year
  sc <- match(Z$term$date, ALLD); sys <- Z$term$sy; pos <- match(d$j, sc); lead_ <- function(m) { o <- 0; for (k in 5:10) { q <- pos + k; q[q > length(sc)] <- NA; q[!is.na(q) & sys[q] != d$sy] <- NA; o <- o + m[cbind(d$r, sc[q])] }; o }
  d[, `:=`(hot85 = at_(hot, d), hs_heat = at_(h3 * (1L - s3), d), hs_smoke = at_((1L - h3) * s3, d), hs_both = at_(b3, d), pm_10 = pm / 10, L_heat = heat_f5_10, L_smoke = smoke_f5_10, L_ozone = ozone_f5_10, L_atleast_2 = atleast_2_f5_10)]
  d[, `:=`(L_hot85 = lead_(hot), L_hs_both = lead_(b3))]

  EX <- list(heat = "heat", hot85 = "hot85", smoke = "smoke", ozone = "ozone", atleast_2 = "atleast_2", hs_both = c("hs_both", "hs_heat", "hs_smoke"), pm_10 = "pm_10")
  LAB <- c(heat = "strict heat day", hot85 = "85 F or hotter", smoke = "smoke day", ozone = "ozone day", atleast_2 = "2 or more hazards", hs_both = "85 F or hotter and smoke, both within 3 days", pm_10 = "PM2.5 per 10 ug/m3")
  R <- list(); num <- function(e, z, k, l) z[[e]] * (z$g == GG[k])
  run <- function(e, fe, check) {
    z <- d; if (check == "without 17-30 June") z <- z[late_june == 0]; z <- z[!is.na(get(EX[[e]][1]))]; pc <- check == "placebo, 5-10 school days ahead"; ld <- paste0("L_", e); if (pc) z <- z[!is.na(get(ld))]
    G <- length(GG); D <- z[, c("rate", "enrolled", "unit", "sy", "mon", "dow", "date", "week", "g", WX), with = FALSE]; xs <- character()
    for (u in c(EX[[e]], if (pc) ld)) for (k in seq_len(G)) { x <- num(u, z, k); if (uniqueN(x) > 1) { n <- paste0("x_", u, "_", k); D[, (n) := x]; xs <- c(xs, n) } }
    cv <- if (check == "without 17-30 June") setdiff(CALV, "late_june") else CALV; cs <- character()
    if (shared) { if (fe == "main") { for (c0 in cv) D[, (c0) := z[[c0]]]; cs <- cv } } else for (c0 in cv) for (k in seq_len(G)[if (fe == "date") -1 else TRUE]) { n <- paste0(c0, "_", k); D[, (n) := z[[c0]] * (z$g == GG[k])]; cs <- c(cs, n) }
    vm <- check == "months and weekdays by stratum"; FE <- if (fe == "main") (if (vm) "unit^sy + mon^sy^g + dow^g" else FE_MAIN) else if (vm) "unit^sy + date + mon^sy^g + dow^g" else FE_DATE
    mm <- tryCatch(fit_v(as.formula(paste("rate ~", paste(c(xs, WX, cs), collapse = "+"), "|", FE)), D), error = function(err) { cat("model failed", e, fe, check, conditionMessage(err), "\n"); NULL }); if (is.null(mm)) return(invisible()); m <- mm$m
    b <- coef(m); V <- mm$V; Vw <- mm$Vw; df <- min(uniqueN(D$unit), uniqueN(D$date)) - 1; tg <- if (pc) ld else EX[[e]][1]; ks <- which(paste0("x_", tg, "_", seq_len(G)) %in% names(b)); nm <- function(k) paste0("x_", tg, "_", k)
    nd <- t(vapply(seq_len(G), function(k) { y <- z[g == GG[k]]; if (e == "pm_10") rep(uniqueN(y$date), 2) else ndates(y, tg) }, c(0, 0)))
    base <- cbind(meta, data.table(exposure = LAB[[e]], fe = fe, check = check)); add <- function(q, s, L, n) { est <- est_(L, b[names(L)], V[names(L), names(L), drop = FALSE], Vw[names(L), names(L), drop = FALSE], df); R[[length(R) + 1]] <<- cbind(base, data.table(quantity = q, stratum = s, n_dates = n[1], n_dates_10pct = n[2], n_obs = nobs(m), flag = if (n[1] < MIN_DATES) "too few dates" else ""), est) }
    for (k in seq_len(G)) if (k %in% ks) add("stratum", GG[k], setNames(1, nm(k)), nd[k, ]) else R[[length(R) + 1]] <<- cbind(base, data.table(quantity = "stratum", stratum = GG[k], n_dates = nd[k, 1], n_dates_10pct = nd[k, 2], flag = "too few dates"))
    if (length(ks) > 1) for (k in ks[-1]) add("difference", paste(GG[k], "minus", GG[ks[1]]), setNames(c(1, -1), c(nm(k), nm(ks[1]))), pmin(nd[k, ], nd[ks[1], ]))
    kk <- ks[nd[ks, 1] >= MIN_DATES]; if (length(kk) > 1) { L <- cbind(-1, diag(length(kk) - 1)); w <- wald(b[nm(kk)], V[nm(kk), nm(kk)], L, df); R[[length(R) + 1]] <<- cbind(base, data.table(quantity = "joint test of equality", stratum = paste(length(kk), "strata"), n_dates = min(nd[kk, 1]), n_dates_10pct = min(nd[kk, 2]), n_obs = nobs(m), flag = "", estimate = w[1], p = w[2])) }
  }
  for (e in names(EX)) { for (fe in c("main", "date")) run(e, fe, "main"); r <- rbindlist(R, fill = TRUE)[exposure == LAB[[e]] & check == "main" & flag == "" & quantity != "stratum"]
    if (any(r$p < 0.05, na.rm = TRUE)) for (ck in c("without 17-30 June", "placebo, 5-10 school days ahead", if (!shared) "months and weekdays by stratum")) for (fe in c("main", "date")) run(e, fe, ck); cat(e, "done\n") }
  fwrite(rbindlist(R, fill = TRUE), out)
} else {
  R <- list(); L <- 7; al <- lag_basis(L, 2); kn <- unname(quantile(at_(X$tmax, d), c(.10, .75, .90), na.rm = TRUE)); u <- range(X$tmax[, sort(unique(pmax(1, as.vector(outer(unique(d$j), 0:L, "-")))))], na.rm = TRUE); av <- list(fun = "ns", knots = kn, Boundary.knots = u); tv <- at_(X$tmax, d)
  for (ck in c("main", "without 17-30 June", "placebo, 7-14 days in the future")) { sel <- if (ck == "without 17-30 June") d$late_june == 0 else rep(TRUE, nrow(d)); z <- d[sel]; ft <- grepl("placebo", ck); C0 <- cb_cols(X$tmax, av, L, al, z$r, z$j, 0, NULL, "c"); if (ft) F0 <- cb_cols(X$tmax, av, L, al, z$r, z$j, 14, NULL, "f"); xs <- character(); D <- z[, .(rate, enrolled, unit, sy, mon, dow, date, week, ppt, snow, snow_prev)]
    for (k in seq_along(GG)) { w <- z$g == GG[k]; for (Q in c(list(C0), if (ft) list(F0))) { q <- Q * w; setnames(q, paste0(names(Q), "_g", k)); D <- cbind(D, q); xs <- c(xs, names(q)) }; for (c0 in if (ck == "without 17-30 June") setdiff(CALV, "late_june") else CALV) { n <- paste0(c0, "_", k); D[, (n) := z[[c0]] * w]; xs <- c(xs, n) } }
    D <- D[complete.cases(D)]; mm <- fit_v(as.formula(paste("rate ~", paste(c(xs, "ppt", "snow", "snow_prev"), collapse = "+"), "|", FE_MAIN)), D); m <- mm$m; b <- coef(m); V <- mm$V; Vw <- mm$Vw; df <- min(uniqueN(D$unit), uniqueN(D$date)) - 1
    for (pre in c("c", if (ft) "f")) for (x in c(85, 90)) { l <- lvec(x, REF, av, L, al)$cum; ix <- lapply(seq_along(GG), function(k) paste0(names(C0), "_g", k)); if (pre == "f") ix <- lapply(ix, function(q) sub("^c", "f", q)); if (!all(unlist(ix) %in% names(b))) stop("collinear")
      nd <- vapply(seq_along(GG), function(k) { h <- z[, .(s = mean((tv[sel][.I] >= x)[g == GG[k]])), by = date]; sum(h$s >= .10, na.rm = TRUE) }, 0); base <- cbind(meta, data.table(check = ck, exposure = if (pre == "f") "tmax 7-14 days in the future" else "tmax, lags 0-7", contrast = paste0(x, " F vs 65 F")))
      add <- function(q, s, LL, n) R[[length(R) + 1]] <<- cbind(base, data.table(quantity = q, stratum = s, n_dates_10pct = n, n_obs = nobs(m), flag = if (n < MIN_DATES) "too few dates" else ""), est_(LL, b[names(LL)], V[names(LL), names(LL)], Vw[names(LL), names(LL)], df))
      for (k in seq_along(GG)) add("stratum", GG[k], setNames(l, ix[[k]]), nd[k]); for (k in seq_along(GG)[-1]) add("difference", paste(GG[k], "minus", GG[1]), setNames(c(l, -l), c(ix[[k]], ix[[1]])), min(nd[c(1, k)]))
      M <- t(vapply(seq_along(GG)[-1], function(k) { q <- setNames(numeric(length(GG) * length(l)), unlist(ix)); q[ix[[k]]] <- l; q[ix[[1]]] <- -l; q }, numeric(length(GG) * length(l)))); w <- wald(b[colnames(M)], V[colnames(M), colnames(M)], M, df); R[[length(R) + 1]] <- cbind(base, data.table(quantity = "joint test of equality", stratum = paste(length(GG), "strata"), n_dates_10pct = min(nd), n_obs = nobs(m), flag = if (min(nd) < MIN_DATES) "too few dates" else "", estimate = w[1], p = w[2])) } ; cat(ck, "done\n") }
  fwrite(rbindlist(R, fill = TRUE), out)
}
cat("finished", a, "\n")
