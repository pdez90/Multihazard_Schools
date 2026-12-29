# ============================================================
# 16_extra_checks_10pct.R -- checks on the 10%-definition results that steps 13 to 15 do not cover.
#   A. every main absence model across the sensitivity samples, clustered by district and by state (output/lea10/models/absence_sensitivity.csv)
#   B. Colorado: do hazard-by-building differences in chronic absence survive a separate year effect for each building group?
#      The chronic absence years are 2017-18, 2021-22 and 2022-23, so a building group whose absence rose more after the pandemic looks
#      hazard-sensitive whenever hazards also changed over time (output/lea10/colorado/modifier_year_check.csv)
# ============================================================
source(file.path(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(fst); library(fixest) }); options(width = 230)
DER10 <- file.path(DERIVED_DIR, "lea10"); O <- file.path(OUT_DIR, "lea10"); fl <- readRDS(file.path(DER10, "state_flags.rds"))
cfg <- parse(file.path(HO_DIR, "R", "00_config.R")); cfg <- cfg[!vapply(cfg, function(e) is.call(e) && identical(e[[1]], as.name("for")), TRUE)]
H <- new.env(parent = globalenv()); for (e in c(as.list(cfg), as.list(parse(file.path(HO_DIR, "R", "functions.R"))))) eval(e, H); setFixest_nthreads(6)
p <- read_fst(file.path(DER10, "panel_10pct.fst"), as.data.table = TRUE); p[, state_sy := paste(state_fips, sy, sep = "_")]
M <- c(2017, 2018, 2019, 2022, 2023); m <- p[version == "main"]
SAMPLES <- list(main = m[sy %in% M], "without 2016-17" = m[sy %in% M[-1]], "before the pandemic only" = m[sy %in% 2017:2019], "2021-22 and 2022-23 only" = m[sy >= 2022], "adds 2020-21" = m[sy %in% c(M, 2021)],
  "without flagged states" = m[sy %in% M & !state_fips %in% fl$FLAGGED], "without flagged and other doubtful states" = m[sy %in% M & !state_fips %in% c(fl$FLAGGED, fl$SUSPECT)],
  "2017-18 from district file" = p[sy %in% M & (version == "file18" | sy != 2018)], "without California" = m[sy %in% M & state_fips != "06"])
MOD <- list(heat = "heat", smoke = "smoke", ozone = "ozone", storm = "storm", burn = "burn", exactly_2 = "exactly_2", atleast_2 = "atleast_2", heat_smoke = c("heat_smoke", "heat", "smoke"), smoke_ozone = c("smoke_ozone", "smoke", "ozone"), heat_ozone = c("heat_ozone", "heat", "ozone"))
A <- rbindlist(lapply(names(SAMPLES), function(s) rbindlist(lapply(names(MOD), function(k) rbindlist(lapply(c("", "_insession"), function(w) {
  if (w != "" && s != "main") return(NULL)
  r <- H$fit_fe(SAMPLES[[s]], "chronic_abs_pct", MOD[[k]], window = w, report = MOD[[k]][1]); q <- H$fit_fe(SAMPLES[[s]], "chronic_abs_pct", MOD[[k]], window = w, report = MOD[[k]][1], cluster = "state_fips")
  data.table(sample = if (w == "") s else "September-May days", model = k, per_days = r$per_days, estimate = r$estimate, ci_low = r$ci_low, ci_high = r$ci_high, p = r$p, p_state = q$p, n_obs = r$n_obs) }))))))
fwrite(A, file.path(O, "models", "absence_sensitivity.csv")); A[, cell := sprintf("%.3f p%.2g s%.2g", estimate, p, p_state)]; print(dcast(A, sample ~ model, value.var = "cell"))
# ---- B ----
CO <- path.expand(Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado"))
hz <- fread(file.path(CO, "data/derived/campus_schoolyear_hazards.csv"), colClasses = list(character = "ncessch"))[window == "att"]; setnames(hz, "ncessch", "hazard_point")
b <- fread(file.path(CO, "data/derived/campus_buildings.csv"), colClasses = list(character = c("join_id", "hazard_point")))[, .(campus_key, no_cooling = as.integer(no_cooling > 0), no_cooling_sens = as.integer(no_cooling_sens > 0), sci_high, fci_high, built_pre1970)]
d <- merge(merge(fread(file.path(DER10, "colorado", "panel_chronic_10pct.csv"), colClasses = list(character = c("cde_dist", "cde_sch", "hazard_point"))), hz, by = c("hazard_point", "sy")), b, by = "campus_key", all.x = TRUE)[!is.na(heat)]
pm <- fread(file.path(DER10, "colorado", "campus_schoolyear_pm25.csv"), colClasses = list(character = "ncessch"))[product == "globalhighpm25" & window == "att"]
d <- merge(d, pm[, .(hazard_point = ncessch, sy, pm25_gt35, pm25_gt15, pm25_mean)], by = c("hazard_point", "sy"), all.x = TRUE)
U <- c(heat = 1, heat90 = 10, smoke = 10, ozone = 1, atleast_2 = 1, any_hazard = 10, pm25_gt35 = 1, pm25_gt15 = 10, pm25_mean = 1); for (v in names(U)) d[, (paste0("x_", v)) := get(v) / U[[v]]]
B <- rbindlist(lapply(c("no_cooling", "no_cooling_sens", "sci_high", "fci_high", "built_pre1970"), function(mo) rbindlist(lapply(names(U), function(v) { z <- d[sy %in% c(2018, 2022, 2023) & !is.na(get(mo)) & !is.na(get(v))]; z[, g := get(mo)]
  f <- function(fe) { mm <- feols(as.formula(sprintf("chronic_pct ~ x_%s + x_%s:g | %s", v, v, fe)), z, cluster = ~cde_dist, notes = FALSE); r <- coeftable(mm); r[grep(":", rownames(r)), c(1, 4)] }
  a <- f("school_id + sy"); y <- f("school_id + sy^g"); data.table(modifier = mo, exposure = v, difference = a[1], p = a[2], difference_group_years = y[1], p_group_years = y[2]) }))))
B[, `:=`(q = p.adjust(p, "BH"), q_group_years = p.adjust(p_group_years, "BH")), by = .(modifier, grepl("pm25", exposure))]
# the same check on weekdays only, for central cooling (the one weekday difference that passes correction in step 15)
W <- fread(file.path(CO, "data/derived/campus_schoolyear_hazards.csv"), colClasses = list(character = "ncessch"))[window == "att_wkday"]; setnames(W, "ncessch", "hazard_point")
W <- merge(merge(fread(file.path(DER10, "colorado", "panel_chronic_10pct.csv"), colClasses = list(character = c("cde_dist", "cde_sch", "hazard_point"))), W, by = c("hazard_point", "sy")), b, by = "campus_key", all.x = TRUE)[!is.na(heat) & !is.na(no_cooling) & sy %in% c(2018, 2022, 2023)]
B2 <- rbindlist(lapply(c("heat", "heat90", "smoke", "ozone", "atleast_2", "any_hazard"), function(v) { W[, x := get(v) / U[[v]]]
  f <- function(fe) { mm <- feols(as.formula(paste("chronic_pct ~ x + x:no_cooling |", fe)), W, cluster = ~cde_dist, notes = FALSE); r <- coeftable(mm); r[grep(":", rownames(r)), c(1, 4)] }
  a <- f("school_id + sy"); y <- f("school_id + sy^no_cooling"); data.table(modifier = "no_cooling, weekdays only", exposure = v, difference = a[1], p = a[2], difference_group_years = y[1], p_group_years = y[2]) }))
B2[, `:=`(q = p.adjust(p, "BH"), q_group_years = p.adjust(p_group_years, "BH"))]; B <- rbind(B, B2)
fwrite(B, file.path(O, "colorado", "modifier_year_check.csv")); print(B[, lapply(.SD, function(x) if (is.numeric(x)) signif(x, 2) else x)])
print(d[!is.na(sci_high), .(chronic = round(mean(chronic_pct), 1), smoke = round(mean(smoke), 1), ozone = round(mean(ozone), 1)), by = .(sci_high, sy)][order(sci_high, sy)])
# ---- C. September to May PM2.5 and chronic absence, with and without California, clustered by district and by state ----
H$PER_DAYS <- c(H$PER_DAYS, pm_gt35 = 1, pm_gt15 = 10, pm_mean = 1); H$label_of <- function(x) x
C <- rbindlist(lapply(c("ushighpm25", "globalhighpm25"), function(pr) { w <- read_fst(file.path(DER10, sprintf("district_schoolyear_pm25_%s.fst", pr)), as.data.table = TRUE); z <- merge(m[sy %in% M], w, by = c("leaid", "sy"))
  rbindlist(lapply(c("all states", "without California"), function(s) rbindlist(lapply(c("pm_mean", "pm_gt15", "pm_gt35"), function(x) { zz <- if (s == "all states") z else z[state_fips != "06"]
    r <- H$fit_fe(zz, "chronic_abs_pct", x, window = "_insession"); q <- H$fit_fe(zz, "chronic_abs_pct", x, window = "_insession", cluster = "state_fips")
    data.table(product = pr, window = "September-May", states = s, exposure = x, per_days = r$per_days, estimate = r$estimate, ci_low = r$ci_low, ci_high = r$ci_high, p = r$p, p_state = q$p, n_obs = r$n_obs) })))) }))
fwrite(C, file.path(O, "models", "pm25_september_may_check.csv")); print(C)
