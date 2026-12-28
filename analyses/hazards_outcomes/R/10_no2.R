# ============================================================
# 10_no2.R -- surface NO2 and test scores / chronic absenteeism, and the hazard models
# adjusted for NO2.
#
# Question: more ozone days came out associated with BETTER test scores. Ozone is lower where
# fresh traffic NO destroys it, so ozone days could stand in for low NO2. If so, the ozone
# coefficient should shrink once NO2 is in the model.
#
# NO2 (SchoolDistricts/R/03g_no2_and_sedac.R), all annual (calendar year) district means, ppb:
#   no2_ait       AiT-NO2, 0.1 degree, 2010-2023 (main); public file is in ug/m3, converted to ppb in 03g
#   no2_anenberg  Mohegh & Anenberg, 1 km, 2010-2020 (sensitivity)
#   no2_sedac     NASA SEDAC, Di et al., 1 km, 2010-2016 (sensitivity). This is the annual mean of
#                 the DAILY 1-HOUR MAXIMUM, about twice an annual mean, so 1 ppb is a smaller step.
# School-year NO2 = average of the two calendar years the school year spans: for school year t
# (July t-1 to June t), (NO2[t-1] + NO2[t]) / 2. This is an approximation, because only annual
# NO2 is public: half of the averaging period lies outside the school year.
#
# Models as in step 04 (fit_fe): district and state-by-year fixed effects, child poverty, log
# school-age population, SEs clustered by district (state clustering as a check).
# Coefficients with and without NO2 always come from the same district-years.
#
# Writes output/assoc_no2.csv, output/assoc_hazards_adjusted_no2.csv and
# output/ozone_with_without_no2.csv. Stops if one exists, unless NO2_TAG adds a suffix.
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
source(file.path(HO_DIR, "R", "functions.R"))
tag <- Sys.getenv("NO2_TAG", "")
outf <- file.path(OUT_DIR, paste0(c("assoc_no2", "assoc_hazards_adjusted_no2", "ozone_with_without_no2"), tag, ".csv"))
if (any(file.exists(outf))) stop("output exists, not replaced: ", paste(basename(outf[file.exists(outf)]), collapse = ", "))

NO2 <- c(no2_ait = "ait", no2_anenberg = "anenberg", no2_sedac = "sedac")
for (n in names(NO2)) PER_DAYS[[n]] <- 1                      # per 1 ppb
P <- load_panels()
read_sy <- function(n) {
  x <- fst::read_fst(file.path(MAIN_REPO, "data/derived/no2", NO2[[n]], "district_year.fst"), as.data.table = TRUE)[, .(leaid, year, no2_mean)]
  y <- merge(x[, .(leaid, sy = year + 1L, a = no2_mean)], x[, .(leaid, sy = year, b = no2_mean)], by = c("leaid", "sy"))
  y[, .(leaid, sy, v = (a + b) / 2)]
}
S <- rbindlist(lapply(names(NO2), function(n) read_sy(n)[, src := n]))
S <- dcast(S, leaid + sy ~ src, value.var = "v"); setnames(S, names(NO2), paste0("days_", names(NO2)))   # fit_fe expects days_<x>
sc <- merge(P$scores, S, by = c("leaid", "sy"), all.x = TRUE)
ab <- merge(P$absence[sy %in% ABS_MAIN_YEARS], S, by = c("leaid", "sy"), all.x = TRUE)
OUTC <- c(OUTCOMES_SCORES, OUTCOMES_ABSENCE); hz <- names(HAZARDS)
D <- function(y) if (y %in% names(OUTCOMES_ABSENCE)) ab else sc
lab_no2 <- c(no2_ait = "NO2, AiT (per 1 ppb)", no2_anenberg = "NO2, Anenberg (per 1 ppb)", no2_sedac = "NO2 daily 1-h max, SEDAC (per 1 ppb)")
relabel <- function(r) { r[exposure %in% names(lab_no2), label := lab_no2[exposure]]; r }

# ---- NO2 alone ----
r1 <- rbindlist(lapply(names(OUTC), function(y) rbindlist(lapply(names(NO2), function(n) {
  d <- D(y); f <- function(spec, d, ...) cbind(data.table(spec = spec, outcome = OUTC[[y]]), relabel(fit_fe(d, y, n, ...)))
  o <- list(f("main", d), f("cluster by state", d, cluster = "state_fips"))
  if (n == "no2_ait") {                                     # AiT on the years the other products cover
    o <- c(o, list(f("school years covered by Anenberg", d[!is.na(days_no2_anenberg)]),
                   f("school years covered by SEDAC", d[!is.na(days_no2_sedac)])))
  }
  if (n == "no2_anenberg") o <- c(o, list(f("school years covered by SEDAC", d[!is.na(days_no2_sedac)])))
  rbindlist(o)
}))))
setnames(r1, c("mean_days", "within_district_sd_days"), c("mean_exposure", "within_district_sd"))
r1[, c("share_districtyears_exposed", "n_districtyears_exposed") := NULL]
fwrite(r1, outf[1])

# ---- hazards with and without NO2, same district-years ----
# Each block fixes a sample (district-years with that block's NO2 data) and adjusts for each product in it.
blocks <- list(list(sample = "all years with AiT NO2", keep = "no2_ait", adj = "no2_ait"),
               list(sample = "years with Anenberg NO2", keep = c("no2_ait", "no2_anenberg"), adj = c("no2_ait", "no2_anenberg")),
               list(sample = "years with SEDAC NO2", keep = names(NO2), adj = names(NO2)))
r2 <- rbindlist(lapply(blocks, function(b) rbindlist(lapply(names(OUTC), function(y) {
  d <- D(y); d <- d[rowSums(is.na(d[, paste0("days_", b$keep), with = FALSE])) == 0]
  rbindlist(lapply(c("leaid", "state_fips"), function(cl) rbindlist(lapply(c("none", b$adj), function(a) {
    extra <- if (a == "none") character() else a
    one  <- rbindlist(lapply(hz, function(h) fit_fe(d, y, c(h, extra), cluster = cl)[, `:=`(model = "one hazard per model", hazard_model = h)]))
    five <- fit_fe(d, y, c(hz, extra), cluster = cl)[, `:=`(model = "five hazards in one model", hazard_model = "all")]
    cbind(data.table(sample = b$sample, cluster = cl, outcome = OUTC[[y]], no2_adjustment = a), relabel(rbind(one, five)))
  }))))
}))))
fwrite(r2, outf[2])

# ---- ozone side by side ----
oz <- r2[exposure == "ozone"]
w <- dcast(oz, sample + cluster + model + outcome + n_obs + years ~ no2_adjustment, value.var = c("estimate", "ci_low", "ci_high", "p"))
for (n in names(NO2)) w[, (paste0("pct_change_", n)) := 100 * (get(paste0("estimate_", n)) / estimate_none - 1)]
fwrite(w, outf[3])
print(r1[, .(spec, outcome, label, est = signif(estimate, 3), lo = signif(ci_low, 3), hi = signif(ci_high, 3), p = signif(p, 2), years, n_obs)], nrows = 200)
print(oz[cluster == "leaid", .(sample, model, outcome, no2_adjustment, est = signif(estimate, 3), lo = signif(ci_low, 3), hi = signif(ci_high, 3), p = signif(p, 2), n_obs)], nrows = 200)
cat("step 10 done\n")
