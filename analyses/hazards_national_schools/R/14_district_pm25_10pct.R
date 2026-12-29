# ============================================================
# 14_district_pm25_10pct.R -- daily total PM2.5 against test scores and chronic absence (10%-of-days years), with the placebo test.
#
# Same measures, models, controls, fixed effects and clustering as hazards_outcomes R/09, whose fit_fe is sourced. Products:
# USHighPM2.5 (to 2020) and GlobalHighPM2.5 (to 2022). Each covers the chronic absence years its dates allow:
#   USHighPM2.5      2016-17, 2017-18, 2018-19
#   GlobalHighPM2.5  2016-17, 2017-18, 2018-19, 2021-22
# Added here: the placebo test with next year's PM2.5 (school years whose next year is complete), leave one state out, the poverty
# split, and sensitivity samples. The published estimates on the old years are refitted first and must match.
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(fst) }); options(width = 230)
OUT10 <- file.path(OUT_DIR, "lea10", "models"); DER10 <- file.path(DERIVED_DIR, "lea10"); dir.create(OUT10, recursive = TRUE, showWarnings = FALSE)
cfg <- parse(file.path(HO_DIR, "R", "00_config.R")); cfg <- cfg[!vapply(cfg, function(e) is.call(e) && identical(e[[1]], as.name("for")), TRUE)]
H <- new.env(parent = globalenv()); for (e in c(as.list(cfg), as.list(parse(file.path(HO_DIR, "R", "functions.R"))))) eval(e, H)
setFixest_nthreads(4); fl <- readRDS(file.path(DER10, "state_flags.rds"))
prod <- Sys.getenv("PRODUCT"); stopifnot(prod %in% c("ushighpm25", "globalhighpm25"))
# ---- school-year measures from the daily file ----
f <- file.path(DER10, sprintf("district_schoolyear_pm25_%s.fst", prod))
if (!cache_ok(f, file.path(MAIN_DERIVED, "pm25", prod, "district_daily.fst"))) {
  pm <- read_fst(file.path(MAIN_DERIVED, "pm25", prod, "district_daily.fst"), columns = c("leaid", "date", "pm25_mean"), as.data.table = TRUE)
  setnames(pm, "pm25_mean", "pm25"); pm[, date := as.IDate(date)]; cal <- unique(pm[, .(date)])[, `:=`(sy = year(date) + (month(date) >= 7), ins = month(date) %in% c(9:12, 1:5))]
  pm[cal, on = "date", `:=`(sy = i.sy, ins = i.ins)]
  agg <- function(d) d[, .(n_pm_obs = sum(!is.na(pm25)), days_pm_gt35 = sum(pm25 > 35, na.rm = TRUE), days_pm_gt15 = sum(pm25 > 15, na.rm = TRUE), days_pm_mean = mean(pm25, na.rm = TRUE)), by = .(leaid, sy)]
  a <- agg(pm); b <- agg(pm[ins == TRUE]); setnames(b, 3:6, paste0(names(b)[3:6], "_insession"))
  w <- merge(a, b, by = c("leaid", "sy"), all.x = TRUE)[n_pm_obs >= 365]; w[, leaid := sprintf("%07d", as.integer(leaid))]
  w[, c("n_pm_obs", "n_pm_obs_insession") := NULL]; write_fst(w, f); rm(pm) }
w <- read_fst(f, as.data.table = TRUE); cat(prod, "complete school years:", sort(unique(w$sy)), "\n")
XS <- c("pm_gt35", "pm_gt15", "pm_mean")
H$PER_DAYS[["pm_gt35"]] <- 1; H$PER_DAYS[["pm_gt15"]] <- 10; H$PER_DAYS[["pm_mean"]] <- 1
for (x in XS) H$PER_DAYS[[paste0("lead_", x)]] <- H$PER_DAYS[[x]]
lab <- c(pm_gt35 = "PM2.5 > 35 ug/m3 (EPA 24-h standard)", pm_gt15 = "PM2.5 > 15 ug/m3 (WHO 24-h guideline)", pm_mean = "School-year mean PM2.5 (per 1 ug/m3)", smoke = "Smoke (any smoke PM2.5)")
nxt <- w[, c("leaid", "sy", paste0("days_", XS)), with = FALSE][, sy := sy - 1L]; setnames(nxt, paste0("days_", XS), paste0("days_lead_", XS))
P <- H$load_panels()
p10 <- read_fst(file.path(DER10, "panel_10pct.fst"), as.data.table = TRUE); p10[, state_sy := paste(state_fips, sy, sep = "_")]
att <- function(d) merge(merge(d, w, by = c("leaid", "sy")), nxt, by = c("leaid", "sy"), all.x = TRUE)
fit <- function(d, y, xs, ...) { r <- H$fit_fe(d, y, xs, ...); r[, label := lab[sub("^lead_", "", exposure)]]; ok <- complete.cases(d[, c(y, paste0("days_", xs), H$CONTROLS), with = FALSE]); r[, years := paste(sort(unique(d$sy[ok])), collapse = " ")]; r }
Y <- c(H$OUTCOMES_SCORES, H$OUTCOMES_ABSENCE); AB <- "chronic_abs_pct"
run <- function(sc, ab, same_ab, new) {
  res <- list(); add <- function(spec, model, y, r) res[[length(res) + 1]] <<- cbind(data.table(product = prod, spec = spec, model = model, outcome = Y[[y]]), r)
  both <- function(spec, model, y, d, xs, report = xs, ...) { r <- fit(d, y, xs, report = report, ...); s <- fit(d, y, xs, report = report, cluster = "state_fips"); if (new && !length(list(...))) r[, `:=`(p_state = s$p, ci_low_state = s$ci_low, ci_high_state = s$ci_high)]; add(spec, model, y, r) }
  for (y in names(Y)) { d <- if (y == AB) ab else sc
    for (x in XS) { both("main", "one PM2.5 measure per model", y, d, x); both("main", "adjusted for smoke days", y, d, c(x, "smoke"), x)
      add("cluster by state", "one PM2.5 measure per model", y, fit(d, y, x, cluster = "state_fips")); add("September-May days", "one PM2.5 measure per model", y, fit(d, y, x, window = "_insession")) }
    both("main", "days > 15 and days > 35 in one model", y, d, c("pm_gt15", "pm_gt35"))
    if (max(d$sy) > 2020) { d0 <- d[sy <= 2019 & (y != AB | sy %in% same_ab)]
      for (x in XS) { both("same school years as USHighPM2.5", "one PM2.5 measure per model", y, d0, x); add("same school years as USHighPM2.5, cluster by state", "one PM2.5 measure per model", y, fit(d0, y, x, cluster = "state_fips")) } } }
  if (new) { a <- att(p10[version == "main"]); a18 <- att(p10[version == "file18" | sy != 2018]); m <- unique(ab$sy)
    SENS <- list("without 2016-17" = ab[sy != 2017], "without flagged states" = ab[!state_fips %in% fl$FLAGGED], "without flagged and other doubtful states" = ab[!state_fips %in% c(fl$FLAGGED, fl$SUSPECT)], "2017-18 from the EDFacts district file" = a18[sy %in% m])
    if (2021 %in% a$sy) SENS[["adds 2020-21"]] <- a[sy %in% c(m, 2021)]
    for (k in names(SENS)) for (x in XS) both(k, "one PM2.5 measure per model", AB, SENS[[k]], x) }
  out <- rbindlist(res, fill = TRUE); m1 <- out$spec == "main" & out$model == "one PM2.5 measure per model"; out[m1, q_bh := p.adjust(p, "BH")]; out }
# ---- published numbers first ----
sc <- att(P$scores); old <- run(sc, att(P$absence[sy %in% H$ABS_MAIN_YEARS]), c(2014, 2016, 2018), FALSE)
pub <- fread(file.path(HO_DIR, "output", sprintf("assoc_pm25_%s.csv", prod))); K <- c("spec", "model", "outcome", "exposure")
z <- merge(pub, old, by = K, suffixes = c(".a", ".b")); dif <- sapply(c("estimate", "se", "p", "ci_low", "n_obs", "q_bh"), function(v) max(abs(z[[paste0(v, ".a")]] - z[[paste0(v, ".b")]]), na.rm = TRUE))
cat("published rows", nrow(pub), "matched", nrow(z), "largest differences:\n"); print(signif(dif, 2)); stopifnot(nrow(z) == nrow(pub), nrow(z) == nrow(old), all(dif < 1e-6))
# ---- 10% years ----
MAIN10 <- c(2017, 2018, 2019, 2022, 2023); ab <- att(p10[version == "main" & sy %in% MAIN10]); cat("chronic absence years with", prod, ":", sort(unique(ab$sy)), "\n")
new <- run(sc, ab, 2017:2019, TRUE); fwrite(new, file.path(OUT10, sprintf("assoc_pm25_%s.csv", prod)))
z <- merge(pub[!grepl("Chronic", outcome)], new, by = K, suffixes = c(".a", ".b")); stopifnot(nrow(z) == pub[!grepl("Chronic", outcome), .N], max(abs(z$estimate.a - z$estimate.b)) < 1e-9); cat("test score estimates unchanged:", nrow(z), "rows\n")
# ---- placebo: this year's and next year's exposure together ----
pl <- rbindlist(lapply(names(Y), function(y) { d0 <- if (y == AB) ab else sc; rbindlist(lapply(XS, function(x) { l <- paste0("lead_", x)
  d <- d0[complete.cases(d0[, c(y, paste0("days_", c(x, l)), H$CONTROLS), with = FALSE])]
  a <- fit(d, y, c(x, l)); s <- fit(d, y, c(x, l), cluster = "state_fips"); a[, `:=`(p_state = s$p, spec = "with next-year PM2.5")]
  b <- fit(d, y, x); b[, `:=`(p_state = fit(d, y, x, cluster = "state_fips")$p, spec = "this year only, same rows")]
  cbind(data.table(product = prod, outcome = Y[[y]], model = x), rbind(a, b)) })) }))
pl[, `:=`(timing = fifelse(grepl("^lead_", exposure), "next year (placebo)", "this year"), exposure = sub("^lead_", "", exposure))]
pl[timing != "this year", q_bh := p.adjust(p, "BH"), by = outcome]; fwrite(pl, file.path(OUT10, sprintf("placebo_pm25_%s.csv", prod)))
# ---- leave one state out ----
lo <- rbindlist(lapply(names(Y), function(y) { d <- if (y == AB) ab else sc; rbindlist(lapply(XS, function(x) { full <- fit(d, y, x)
  r <- rbindlist(lapply(sort(unique(d$state_fips)), function(s) cbind(dropped = s, H$fit_fe(d[state_fips != s], y, x))))
  r[, .(product = prod, outcome = Y[[y]], exposure = x, label = lab[[x]], per_days = per_days[1], full_estimate = full$estimate, n_states = .N, min_estimate = min(estimate), state_at_min = dropped[which.min(estimate)], max_estimate = max(estimate), state_at_max = dropped[which.max(estimate)],
        same_sign = sum(sign(estimate) == sign(full$estimate)), p_below_05 = sum(p < .05), max_p = max(p), state_at_max_p = dropped[which.max(p)])] })) }))
fwrite(lo, file.path(OUT10, sprintf("leave_one_state_out_pm25_%s.csv", prod)))
sh <- function(d) d[, .(outcome = substr(outcome, 1, 12), spec, model = substr(model, 1, 22), exposure, est = signif(estimate, 3), lo = signif(ci_low, 3), hi = signif(ci_high, 3), p = signif(p, 2), q = signif(q_bh, 2), p_state = signif(p_state, 2), n_obs, years)]
print(sh(new[grepl("Chronic", outcome)]), nrows = 100); print(pl[, .(outcome = substr(outcome, 1, 12), spec, exposure, timing, est = signif(estimate, 3), p = signif(p, 2), q = signif(q_bh, 2), p_state = signif(p_state, 2), n_obs, years)]); print(lo[, .(outcome = substr(outcome, 1, 12), exposure, full = signif(full_estimate, 3), min = signif(min_estimate, 3), state_at_min, max = signif(max_estimate, 3), state_at_max, same_sign, p_below_05, n_states)])
