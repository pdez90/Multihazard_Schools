# Step 4: stricter comparisons, one- and two-year leads, wild cluster bootstrap and Conley errors.
# Run for one outcome and window at a time: OUTCOME=reading|math WINDOW=A|D
source(file.path(Sys.getenv("HCS_DIR", "~/Downloads/hazards_compound_scores"), "R", "00_config.R"))
o <- Sys.getenv("OUTCOME", "reading"); w <- Sys.getenv("WINDOW", "D"); y <- YS[[o]]
D <- read_fst(file.path(DER, "model_panel.fst"), as.data.table = TRUE); V <- paste0(c("H", "S", "HS"), "_", w); L1 <- paste0("L1", V); L2 <- paste0("L2", V)
TB <- paste0("T", c(1:4, 6:8), "_", w)
one <- function(v) setNames(1, v[3]); lab <- c(cur = "this year", l1 = "one-year lead", l2 = "two-year lead")
est <- function(d, yv, sets, fe, controls, tag) rbindlist(lapply(names(sets), function(k) { s <- sets[[k]]; cb <- setNames(lapply(s$t, function(t) one(t)), s$n)
  if (length(s$t) > 1) cb[["this year minus one-year lead"]] <- setNames(c(1, -1), c(s$t[[1]][3], s$t[[2]][3]))
  cbind(model = tag, exposures = k, fit(d, yv, unlist(s$t), cb, fe = fe, controls = controls)) }), fill = TRUE)
res <- list(); sup <- list(); inf <- list()
for (smp in c("spring-testing", "all states")) for (cs in c("L1", "L2")) {
  need <- c(y, V, L1, if (cs == "L2") L2, CONTROLS, TB); d <- D[(smp == "all states" | spring) & complete.cases(D[, ..need])]
  repeat { n <- nrow(d); d <- d[, if (.N > 1) .SD, by = leaid]; if (nrow(d) == n) break }
  if (cs == "L2") d <- d[sy <= 2019]
  sets <- list(`this year` = list(t = list(V), n = lab[["cur"]]), `one-year lead alone` = list(t = list(L1), n = lab[["l1"]]))
  if (cs == "L1") sets[["this year and one-year lead"]] <- list(t = list(V, L1), n = lab[c("cur", "l1")]) else {
    sets[["two-year lead alone"]] <- list(t = list(L2), n = lab[["l2"]]); sets[["this year and both leads"]] <- list(t = list(V, L1, L2), n = unname(lab)) }
  M <- list(`M1 current model` = list(d, "leaid + state_sy", CONTROLS), `M2 + district trends` = list(d, "leaid[sy] + state_sy", CONTROLS), `M3 region-by-year instead` = list(d, "leaid + region_sy", CONTROLS),
    `M4 county-by-year` = list(d[!is.na(county)], "leaid + county_sy", CONTROLS), `M5 + tmax bins` = list(d, "leaid + state_sy", c(CONTROLS, TB)))
  # first differences between consecutive school years
  z <- copy(d); setorder(z, leaid, sy); fv <- c(y, V, L1, if (cs == "L2") L2, CONTROLS); z[, gap := sy - shift(sy), by = leaid]; z[, (fv) := lapply(.SD, function(x) x - shift(x)), by = leaid, .SDcols = fv]
  M[["M6 first differences"]] <- list(z[gap == 1], "state_sy", CONTROLS)
  if (cs == "L1") M[["M7 2011-2019 only"]] <- list(d[sy <= 2019], "leaid + state_sy", CONTROLS)
  ny <- uniqueN(d$sy); M[["M8 districts seen every year"]] <- list(d[leaid %in% d[, .N, by = leaid][N == ny, leaid]], "leaid + state_sy", CONTROLS)
  for (k in names(M)) { x <- M[[k]]; res[[length(res) + 1]] <- cbind(sample = smp, common_sample = cs, est(x[[1]], y, sets, x[[2]], x[[3]], k))
    rm <- feols(as.formula(paste(V[3], "~", paste(c(V[1:2], x[[3]]), collapse = "+"), "|", x[[2]])), x[[1]], notes = FALSE); sup[[length(sup) + 1]] <- data.table(sample = smp, common_sample = cs, model = k, n = nobs(rm), sd_HS = sd(x[[1]][[V[3]]]), sd_HS_left = sd(resid(rm)), share_variance_left = var(resid(rm)) / var(x[[1]][[V[3]]])) }
  if (cs == "L1") {
    pts <- unique(d[!is.na(lat), .(leaid, lat, lon)]); r <- pi / 180; P3 <- cbind(cos(pts$lat * r) * cos(pts$lon * r), cos(pts$lat * r) * sin(pts$lon * r), sin(pts$lat * r))
    G <- 6371 * acos(pmin(pmax(tcrossprod(P3), -1), 1)); K <- lapply(c(300, 600), function(cut) pmax(1 - G / cut, 0)); rm(G)
    for (k in c("M1 current model", "M2 + district trends")) for (S in list(V, c(V, L1))) {
      fe <- M[[k]][[2]]; X <- c(S, CONTROLS); dd <- d[!is.na(lat)]
      R <- sapply(c(y, X), function(v) resid(feols(as.formula(paste(v, "~ 1 |", fe)), dd, notes = FALSE, fixef.rm = "none", fixef.tol = 1e-8)))
      Y <- R[, 1]; X0 <- R[, -1]; A <- solve(crossprod(X0)); b <- drop(A %*% crossprod(X0, Y)); u <- drop(Y - X0 %*% b); sg <- as.integer(factor(dd$state_fips)); Gs <- max(sg)
      XX <- lapply(split(seq_along(sg), sg), function(i) crossprod(X0[i, , drop = FALSE]))
      for (j in intersect(c(V[3], L1[3]), S)) {
        tstat <- function(U, bj) { sc <- rowsum(X0 * U, sg); VV <- A %*% crossprod(sc) %*% A; bj / sqrt(VV[j, j]) }
        X1 <- X0[, setdiff(colnames(X0), j)]; ur <- drop(Y - X1 %*% solve(crossprod(X1), crossprod(X1, Y))); Sg <- rowsum(X0 * ur, sg); t0 <- tstat(u, b[j])
        set.seed(20261224); tb <- replicate(9999, { wt <- sample(c(-1, 1), Gs, TRUE); db <- drop(A %*% crossprod(Sg, wt)); sc <- Sg * wt - t(vapply(XX, function(q) drop(q %*% db), numeric(ncol(X0)))); a <- A[match(j, colnames(X0)), ]; db[match(j, colnames(X0))] / sqrt(sum(drop(sc %*% a)^2)) })
        sc <- X0 * u; id <- match(dd$leaid, pts$leaid); se <- vapply(K, function(k0) { B <- matrix(0, ncol(X0), ncol(X0))
          for (t in unique(dd$sy)) { i <- which(dd$sy == t); B <- B + t(sc[i, ]) %*% (k0[id[i], id[i]] %*% sc[i, ]) }
          B <- B + crossprod(rowsum(sc, id)) - crossprod(sc); VV <- A %*% B %*% A; sqrt(VV[match(j, colnames(X0)), match(j, colnames(X0))]) }, 0)
        inf[[length(inf) + 1]] <- data.table(sample = smp, model = k, exposures = if (length(S) > 3) "this year and one-year lead" else "this year", term = if (j == V[3]) "this year" else "one-year lead", estimate = b[j], t_state = t0,
          p_wild = mean(abs(tb) >= abs(t0)), se_conley300 = se[1], p_conley300 = 2 * pnorm(-abs(b[j] / se[1])), se_conley600 = se[2], p_conley600 = 2 * pnorm(-abs(b[j] / se[2])), n = nrow(dd)) }
    } }
}
f <- function(x, nm) save_csv(cbind(outcome = o, window = WLAB[[w]], rbindlist(x, fill = TRUE)), sprintf("step4_%s_%s_%s.csv", nm, o, w))
res <- f(res, "models"); f(sup, "variation"); inf <- f(inf, "inference"); options(width = 200)
print(res[, .(s = substr(sample, 1, 6), cs = common_sample, model, exposures, term, e = round(1000 * estimate, 2), lo = round(1000 * ci_low, 2), hi = round(1000 * ci_high, 2), ps = signif(p_state, 2), pd = signif(p_district, 2), n)], nrows = 400); print(inf); print(rbindlist(sup))
