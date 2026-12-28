# ============================================================
# 22_replication_item1.R -- REPLICATION, item 1. The published model on our rebuilt sample, under both readings of the minimum-control rule
# (functions_replication.R), with (a) the paper's jackknife over smoke dates, (b) a jackknife over ALL dates, (c) date-clustered errors, (d) school-and-date
# clustered errors; adjusted and unadjusted; by school level; smoke thresholds 0, 1, 2.5, 5 with days below the threshold treated as unexposed; quartiles;
# the other outcome definition and our 10 km cell value. gnm::gnm (the paper's package) is compared with fixest on a subsample.
# Output: replication_item1.csv, replication_item1_vs_paper.csv, replication_gnm_check.csv, replication_smoke_dates.csv, data/derived/replication_jack.rds
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R")); source(file.path(HA_DIR, "R", "functions.R")); source(file.path(HA_DIR, "R", "functions_replication.R"))
D <- rep_sample(); n0 <- nrow(D); set.seed(20261224)
# --- gnm check: 60 schools, 2 school years
g <- prep(D[sy %in% 2012:2013 & unit %in% sample(unique(unit), 60)]); .libPaths(c(file.path(HA_DIR, "rlib"), .libPaths())); g <- g[id %in% g[, .(t = sum(y)), by = id][t > 0, id]]; g[, fid := factor(id)]; cv <- c(TV, HV)
gm <- suppressWarnings(gnm::gnm(as.formula(paste("y ~ s +", rhs(cv))), eliminate = fid, offset = log(enrolled), family = poisson, data = g)); fx <- pois(g, cov = cv); sg <- summary(gm)$coefficients
ck <- data.table(term = c("s", cv), gnm = coef(gm)[c("s", cv)], fepois = coef(fx)[c("s", cv)], se_gnm = sg[c("s", cv), 2], se_fepois = se(fx)[c("s", cv)]); ck[, diff := gnm - fepois]; print(ck); stopifnot(max(abs(ck$diff)) < 1e-4); fwrite(ck, file.path(OUT_DIR, "replication_gnm_check.csv"))
# --- one estimate with its intervals
J <- list()
est1 <- function(d, label, rule, cov = WXV, all_dates = FALSE) {
  m <- pois(d, cov = cov, se = ~date); b <- unname(coef(m)["s"]); j <- jack_smoke(d, cov = cov)
  se <- list(`jackknife, smoke dates (paper)` = jk_se(j), `clustered by date` = unname(se(m)["s"]), `clustered by school and date` = unname(se(m, vcov = ~unit + date)["s"]))
  if (all_dates) { ad <- sort(unique(d$date)); ja <- jack_smoke(d, dates = ad, cov = cov); se <- c(se[1], list(`jackknife, all dates` = jk_se(ja)), se[2:3]); J[[rule]] <<- list(smoke = data.table(date = smoke_dates(d), b = j), all = data.table(date = ad, b = ja), b = b) }
  pp <- points_(m, d, b); f <- function(r) (r - 1) / (exp(b) - 1); nd <- length(smoke_dates(d)); o <- rbindlist(lapply(names(se), function(k) cbind(analysis = label, rule = rule, interval = k, ci(b, se[[k]]))))
  o[, `:=`(points_all_days = pp["all"], points_smoke_days = pp["exposed"], points_lo = pp["all"] * f(lo), points_hi = pp["all"] * f(hi), baseline = pp["base_all"], smoke_dates = nd, school_days = nrow(d), schools = uniqueN(d$unit), note = few(nd))]; cat(format(Sys.time(), "%H:%M:%S"), label, "|", rule, "|", round(exp(b), 3), "\n"); o }
out <- list(); z <- D[s == 1, quantile(s_tract, c(.25, .5, .75))]; Q <- paste0("q", 1:4)
for (r in RULES) { d <- prep(D, rule = r)
  out[[paste(r, 1)]] <- est1(d, "adjusted (primary)", r, all_dates = TRUE); out[[paste(r, 2)]] <- est1(d, "unadjusted", r, cov = NULL)
  for (l in c("elementary", "middle", "high")) out[[paste(r, l)]] <- est1(prep(D[level == l], rule = r), l, r)
  for (h in c(1, 2.5, 5)) out[[paste(r, "t", h)]] <- est1(prep(copy(D)[, s := as.integer(s_tract >= h)], rule = r), paste0("smoke >= ", h), r)
  q <- copy(d)[, qs := fifelse(s == 0, 0L, 1L + findInterval(s_tract, z))]; for (k in 1:4) q[, (Q[k]) := as.integer(qs == k)]; bq <- pois(q, x = Q, coef_only = TRUE)[Q]; jq <- do.call(rbind, pm(as.list(smoke_dates(q)), function(a) unname(pois(q[date != a], x = Q, coef_only = TRUE)[Q])))
  for (k in 1:4) out[[paste(r, "q", k)]] <- cbind(analysis = paste0("smoke quartile ", k), rule = r, interval = "jackknife, smoke dates (paper)", ci(unname(bq[k]), jk_se(jq[, k])), smoke_dates = q[qs == k, uniqueN(date)], note = few(q[qs == k, uniqueN(date)]))
  out[[paste(r, 8)]] <- est1(prep(copy(D)[, y := y_rec], rule = r), "outcome: recorded absent only", r); out[[paste(r, 9)]] <- est1(prep(copy(D)[, s := as.integer(s_cell > 0)], rule = r), "smoke from our 10 km cell", r) }
res <- rbindlist(out, fill = TRUE); fwrite(res, file.path(OUT_DIR, "replication_item1.csv")); saveRDS(J, file.path(DERIVED_DIR, "replication_jack.rds"))
print(res[, .(analysis, rule, interval = substr(interval, 1, 28), rr = round(rr, 3), lo = round(lo, 3), hi = round(hi, 3), p = signif(p, 2), pts = round(points_all_days, 2), pts_s = round(points_smoke_days, 2), dates = smoke_dates, note)], nrows = 200)
# --- against the paper
A <- lapply(RULES, function(r) prep(D, rule = r)); names(A) <- RULES; P <- function(a, r) res[analysis == a & rule == r][1, sprintf("%.2f (%.2f, %.2f)", rr, lo, hi)]
cmp <- data.table(item = c("schools", "school-days before the control rule", "school-days in the model", "smoke dates before / after the control rule", "smoke dates at >= 1 / 2.5 / 5 (all school days)", "attendance, %", "temperature, C (SD)", "relative humidity, % (SD)", "% of school-days with smoke", "mean smoke on smoke days, ug/m3", "within-stratum temperature difference, C", "within-stratum humidity difference, points", "temperature on smoke / other days, C", "RR adjusted", "RR unadjusted", "RR elementary", "RR middle", "RR high", "RR smoke >= 5"),
  paper = c("1443", "2114086", "about 2013000", "79 / 78", "61 / 48 / 34", "90.2", "10.8 (8.4)", "62.5 (17.1)", "3.8", "6.1", "+2.3", "-6.8", "21.5 / 10.3", "1.12 (1.02, 1.23)", "1.16 (1.05, 1.28)", "1.18 (1.03, 1.34)", "1.14 (1.03, 1.27)", "1.06 (0.96, 1.18)", "1.11 (0.96, 1.28)"))
for (r in RULES) { d <- A[[r]]; t_ <- function(h) uniqueN(D[s_tract >= h, date]); w <- function(v) unname(coef(feols(as.formula(paste(v, "~ s | id")), d, notes = FALSE))["s"])
  cmp[[r]] <- c(uniqueN(d$unit), n0, nrow(d), paste(length(smoke_dates(D)), "/", length(smoke_dates(d))), paste(t_(1), "/", t_(2.5), "/", t_(5)), round(D[, 100 * mean(present / enrolled)], 1), sprintf("%.1f (%.1f)", mean(D$temp), sd(D$temp)), sprintf("%.1f (%.1f)", mean(D$rh), sd(D$rh)), round(100 * mean(D$s), 1), round(D[s == 1, mean(s_tract)], 1), sprintf("%+.1f", w("temp")), sprintf("%+.1f", w("rh")), sprintf("%.1f / %.1f", d[s == 1, mean(temp)], d[s == 0, mean(temp)]), P("adjusted (primary)", r), P("unadjusted", r), P("elementary", r), P("middle", r), P("high", r), P("smoke >= 5", r)) }
fwrite(cmp, file.path(OUT_DIR, "replication_item1_vs_paper.csv")); print(cmp)
sdt <- D[s == 1, .(schools = .N, mean_smoke = mean(s_tract), days_rem = days_rem[1], days_since = days_since[1]), by = date][order(date)]; for (r in RULES) sdt[, paste0("kept_", r) := date %in% smoke_dates(A[[r]])]; fwrite(sdt, file.path(OUT_DIR, "replication_smoke_dates.csv"))
