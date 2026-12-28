# ============================================================
# 11_followup_dlnm.R -- FOLLOW-UP, specified after the main results were seen. Distributed lag non-linear models (package dlnm).
# Cross-bases use the full CALENDAR-day series at each location (weekends and holidays count), lags 0-7 days; attendance days are kept.
#   tmax   natural spline, knots at the 10th, 75th, 90th percentiles of school-day tmax; reference 65 F; replaces the cold control
#   smoke  linear, per 10 ug/m3;  ozone  linear above 50 ppb, per 10 ppb
#   lag    natural spline with intercept and 2 knots equally spaced on the log scale
# fixest::feols with the main model's fixed effects, controls, weights and two-way clustering by unit and date.
# Models: each exposure alone; all three together; tmax x any smoke in lags 0-3. Checks (each exposure alone): lags 0-14; 3 lag df;
# lags in school days; without 17-30 June; exposures 7-14 days in the FUTURE added; spline of date within school year for month effects.
# A temperature is "too few dates" when fewer than 5 school dates have at least 10% of locations that warm.
# Usage: Rscript 11_followup_dlnm.R                 runs all parts side by side and combines them
#   output/followup_C_dlnm.csv (estimates), followup_C_curves.csv (curves for the figures), followup_C_support.csv (dates by temperature)
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
source(file.path(HA_DIR, "R", "functions.R")); source(file.path(HA_DIR, "R", "functions_followup.R")); source(file.path(HA_DIR, "R", "functions_dlnm.R"))
a <- commandArgs(TRUE); PD <- file.path(OUT_DIR, "parts_followup"); dir.create(PD, showWarnings = FALSE)
CK <- c("main", "lag14", "lag3df", "schooldays", "nolatejune", "future", "season")
# added after the future-exposure control failed in NYC: the same control with other seasonal control, and the checks for tmax x smoke
CK2 <- c("future_nolatejune", "future_season", "interaction_nolatejune", "interaction_season", "interaction_schooldays", "interaction_future")
if (!length(a)) {
  S <- data.table(level = c("school", "school", "school", "district", "district"), pl = c("NYC", "RI", "RI", "NYC", "RI"), period = c("main", "main", "post", "main", "main"))
  J <- S[, .(part = if (level == "school") c("single", "joint", "interaction", CK[-1], CK2) else c("single", "joint", "interaction")), by = .(level, pl, period)]
  J <- J[order(pl != "NYC" | level != "school")]
  st <- unlist(parallel::mclapply(seq_len(nrow(J)), function(i) { lg <- file.path(LOG_DIR, sprintf("11_%s.txt", paste(unlist(J[i]), collapse = "_"))); system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(HA_DIR, "R", "11_followup_dlnm.R")), unlist(J[i])), stdout = lg, stderr = lg) }, mc.cores = 6, mc.preschedule = FALSE))
  print(cbind(J, st)); if (any(st != 0)) stop("a part failed; see logs/11_*.txt")
  for (k in c("est", "curve", "support")) { fs <- file.path(PD, sprintf("C_%s_%s.csv", k, apply(J, 1, paste, collapse = "_"))); r <- rbindlist(lapply(fs[file.exists(fs)], fread), fill = TRUE); if (k == "est") { r[is.na(flag), flag := ""]; r[, q := NA_real_]; r[model == "single" & lag == "cumulative" & flag == "", q := p.adjust(p, "BH"), by = .(place, level, period)] }
    r[, note := NOTE]; fwrite(r, file.path(OUT_DIR, paste0("followup_C_", c(est = "dlnm", curve = "curves", support = "support")[[k]], ".csv"))) }
  quit(save = "no")
}
setFixest_nthreads(3); part <- a[4]; Z <- load_fu(a[1], a[2], a[3]); d <- Z$d; X <- Z$X; tag <- paste(a, collapse = "_"); meta <- data.table(level = a[1], place = a[2], period = a[3], model = part)
if (grepl("nolatejune", part)) d <- d[late_june == 0]
sch <- ALLD %in% Z$term$date; tv <- at_(X$tmax, d); kn <- quantile(tv, c(.10, .75, .90), na.rm = TRUE)
L <- if (part == "lag14") 14 else 7; al <- lag_basis(L, if (part == "lag3df") 1 else 2); lin <- list(fun = "lin")
T <- X$tmax; K <- X$smoke / 10; O <- pmax(X$o3 - 50, 0) / 10; r <- d$r; j <- d$j; syo <- NULL
if (grepl("schooldays", part)) { cc <- which(sch); T <- T[, cc]; K <- K[, cc]; O <- O[, cc]; j <- match(d$j, cc); syo <- SYD[cc] }
u <- range(T[, sort(unique(pmax(1, as.vector(outer(unique(j), 0:L, "-")))))], na.rm = TRUE); avT <- list(fun = "ns", knots = unname(kn), Boundary.knots = u); AV <- list(tmax = avT, smoke = lin, ozone = lin); MM <- list(tmax = T, smoke = K, ozone = O)
CB <- function(e, shift = 0, nm = e) cb_cols(MM[[e]], AV[[e]], L, al, r, j, shift, syo, nm)
# dates behind each temperature: school dates with at least 10% of locations at or above it
sup <- function(sel = rep(TRUE, nrow(d))) rbindlist(lapply(c(70, 75, AT), function(x) { z <- d[, .(s = mean(tv[.I] >= x & sel[.I], na.rm = TRUE)), by = date]; data.table(tmax_F = x, dates_any = sum(z$s > 0), dates_10pct = sum(z$s >= .10)) }))
SP <- sup(); smd <- d[, .(k = mean(at_(X$smoke, d)[.I] > 0), o = mean(at_(X$o3, d)[.I] > 50)), by = date]; ND <- c(smoke = sum(smd$k >= .10), ozone = sum(smd$o >= .10))
if (part == "single") fwrite(cbind(meta, SP, knots_F = paste(round(kn, 1), collapse = ", "), school_dates = uniqueN(d$date)), file.path(PD, paste0("C_support_", tag, ".csv")))
season <- grepl("season", part)
if (season) { ds <- as.integer(d$date - as.IDate(paste0(d$sy - 1, "-09-01"))); B <- ns(ds, df = 7); colnames(B) <- paste0("se", 1:7); d <- cbind(d, as.data.table(unclass(B)[, ])) }
FEs <- if (season) paste0("unit^sy + sy[", paste0("se", 1:7, collapse = ","), "] + dow") else FE_MAIN
fitm <- function(cbs, ctl, extra = NULL) { D <- cbind(d[, c("rate", "enrolled", "unit", "sy", "mon", "dow", "date", "week", ctl, extra, if (season) paste0("se", 1:7)), with = FALSE], cbs); xs <- names(cbs); D <- D[complete.cases(D)]
  m <- feols(as.formula(paste("rate ~", paste(c(xs, extra, ctl), collapse = "+"), "|", FEs)), data = D, weights = ~enrolled, cluster = ~unit + date); if (length(setdiff(xs, names(coef(m))))) stop("collinear: ", paste(setdiff(xs, names(coef(m))), collapse = " "))
  list(b = coef(m), V = vcov(m), Vw = vcov(m, cluster = ~unit + week), df = min(uniqueN(D$unit), uniqueN(D$date)) - 1, n = nrow(D), dates = uniqueN(D$date)) }
E_ <- list(); add <- function(x) E_[[length(E_) + 1]] <<- cbind(meta, x); G <- list()
rep_ <- function(f, e, nm = e, lab = e, lags = TRUE) { ix <- grep(paste0("^", nm, "_v"), names(f$b)); b <- f$b[ix]; V <- f$V[ix, ix]; Vw <- f$Vw[ix, ix]; vals <- if (e == "tmax") AT else 1
  for (x in vals) { l <- lvec(x, if (e == "tmax") REF else 0, AV[[e]], L, al); nd <- if (e == "tmax") SP[tmax_F == x, dates_10pct] else ND[[e]]; m <- data.table(exposure = lab, contrast = if (e == "tmax") paste0(x, " F vs 65 F") else c(smoke = "per 10 ug/m3", ozone = "per 10 ppb above 50")[[e]], n_dates_10pct = nd, n_obs = f$n, flag = if (nd < MIN_DATES) "too few dates" else "")
    add(cbind(m, lag = "cumulative", est_(l$cum, b, V, Vw, f$df))); if (lags) for (i in 0:L) add(cbind(m, lag = as.character(i), est_(l$lag[i + 1, ], b, V, Vw, f$df))) }
  invisible(list(b = b, V = V, Vw = Vw)) }
curve_ <- function(f, e, nm = e, lab = e) { ix <- grep(paste0("^", nm, "_v"), names(f$b)); b <- f$b[ix]; V <- f$V[ix, ix]; if (e == "tmax") for (x in seq(ceiling(quantile(tv, .005)), floor(max(tv)), 1)) G[[length(G) + 1]] <<- cbind(meta, data.table(exposure = lab, kind = "cumulative", x = x), est_(lvec(x, REF, AV[[e]], L, al)$cum, b, V, V, f$df))
  l <- lvec(if (e == "tmax") 90 else 1, if (e == "tmax") REF else 0, AV[[e]], L, al); for (i in 0:L) G[[length(G) + 1]] <<- cbind(meta, data.table(exposure = lab, kind = "lag", x = i), est_(l$lag[i + 1, ], b, V, V, f$df)) }
CT <- function(e) c("ppt", "snow", "snow_prev", if (e != "tmax") "cold", CALV)
if (grepl("nolatejune", part)) CT <- function(e) c("ppt", "snow", "snow_prev", if (e != "tmax") "cold", setdiff(CALV, "late_june"))
if (season) CT <- function(e) c("ppt", "snow", "snow_prev", if (e != "tmax") "cold", CALV)
fut <- grepl("future", part); inter <- grepl("^interaction", part)
if (part == "single" || (part != "joint" && !inter)) for (e in names(AV)) { cbs <- CB(e); fu <- NULL
  if (fut) cbs <- cbind(cbs, CB(e, shift = 14, nm = paste0("fut", e)))      # lags 0-7 of the series 14 days ahead = 14 to 7 days in the future
  f <- fitm(cbs, CT(e)); rep_(f, e, lags = part == "single")
  if (fut) rep_(f, e, nm = paste0("fut", e), lab = paste(e, "7-14 days in the future"), lags = FALSE)
  if (part == "single") { curve_(f, e)
    # check against package dlnm on a sample of rows: same cross-basis columns and same crosspred result
    set.seed(1); s <- sample(which(j > L), 2000); Q <- vapply(0:L, function(l) MM[[e]][cbind(r[s], j[s] - l)], numeric(2000)); av <- AV[[e]]; cb <- crossbasis(Q, lag = L, argvar = av, arglag = al); stopifnot(max(abs(unclass(cb)[, ] - as.matrix(cbs)[s, ]), na.rm = TRUE) < 1e-6)
    cp <- crosspred(cb, coef = f$b[names(cbs)], vcov = f$V[names(cbs), names(cbs)], model.link = "identity", at = if (e == "tmax") AT else 1, cen = if (e == "tmax") REF else 0); mine <- rbindlist(E_, fill = TRUE)[exposure == e & lag == "cumulative"]; stopifnot(max(abs(cp$allfit - mine$estimate)) < 1e-6, max(abs(cp$allse - mine$se)) < 1e-6); cat(e, "agrees with dlnm::crossbasis and crosspred\n") } }
if (part == "joint") { f <- fitm(cbind(CB("tmax"), CB("smoke"), CB("ozone")), CT("tmax")); for (e in names(AV)) { rep_(f, e); curve_(f, e) } }
if (inter) {
  M3 <- roll_any((X$smoke > 0) * 1L, 3); d[, s3 := at_(M3, d)]; ex <- "s3"; cf <- NULL
  if (fut) { jf <- d$j + 14L; jf[jf > ncol(M3)] <- NA; d[, s3f := M3[cbind(d$r, jf)]]; ex <- c("s3", "s3f"); cf <- CB("tmax", shift = 14, nm = "futA"); cg <- cf * d$s3f; setnames(cg, sub("futA", "futB", names(cg))); cf <- cbind(cf, cg) }
  ; c0 <- CB("tmax"); c1 <- c0 * d$s3; setnames(c1, sub("tmax", "tmaxS", names(c1))); f <- fitm(if (is.null(cf)) cbind(c0, c1) else cbind(c0, c1, cf), CT("tmax"), ex)
  i0 <- grep("^tmax_v", names(f$b)); i1 <- grep("^tmaxS_v", names(f$b)); ii <- c(i0, i1); b <- f$b[ii]; V <- f$V[ii, ii]; Vw <- f$Vw[ii, ii]; n0 <- length(i0); s1 <- sup(d$s3 == 1); s0 <- sup(d$s3 == 0)
  for (x in c(85, 90)) { l <- lvec(x, REF, avT, L, al)$cum; z <- rep(0, n0); nd <- c(s0[tmax_F == x, dates_10pct], s1[tmax_F == x, dates_10pct]); mk <- function(lab, v, n) add(cbind(data.table(exposure = "tmax by recent smoke", contrast = paste0(x, " F vs 65 F, ", lab), n_dates_10pct = n, n_obs = f$n, flag = if (n < MIN_DATES) "too few dates" else "", lag = "cumulative"), est_(v, b, V, Vw, f$df)))
    mk("no smoke in the last 3 days", c(l, z), nd[1]); mk("smoke in the last 3 days", c(l, l), nd[2]); mk("difference", c(z, l), min(nd)) }
  if (fut) { ih <- grep("^futB_v", names(f$b)); for (x in c(85, 90)) { l <- lvec(x, REF, avT, L, al)$cum; n <- min(s0[tmax_F == x, dates_10pct], s1[tmax_F == x, dates_10pct]); add(cbind(data.table(exposure = "tmax by smoke, both 7-14 days in the future", contrast = paste0(x, " F vs 65 F, difference"), n_dates_10pct = n, n_obs = f$n, flag = if (n < MIN_DATES) "too few dates" else "", lag = "cumulative"), est_(l, f$b[ih], f$V[ih, ih], f$Vw[ih, ih], f$df))) } }
  g <- f$b[i1]; W <- as.numeric(t(g) %*% MASS::ginv(f$V[i1, i1]) %*% g) / length(g); add(data.table(exposure = "tmax by recent smoke", contrast = "joint Wald test: any difference by recent smoke", n_obs = f$n, flag = "", lag = "all", estimate = W, p = pf(W, length(g), f$df, lower.tail = FALSE))) }
fwrite(rbindlist(E_, fill = TRUE), file.path(PD, paste0("C_est_", tag, ".csv"))); if (length(G)) fwrite(rbindlist(G, fill = TRUE), file.path(PD, paste0("C_curve_", tag, ".csv"))); cat("finished", a, "\n")
