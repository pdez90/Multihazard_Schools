# ============================================================
# 10_ozone_confounding.R -- why do ozone days go with HIGHER math scores? Three checks.
#
# Background: near roads, fresh NO from traffic destroys ozone (NO + O3 -> NO2 + O2), so
# ozone tends to be low where and when traffic pollution is high. High-ozone days are also
# hot, sunny days, and most fall in summer when school is out. The single-hazard ozone model
# of step 04 adjusts for none of this.
#
#  A. Co-pollutant adjustment: ozone days adjusted for heat days, smoke days and PM2.5
#     (USHighPM2.5 school-year mean and days above 15 ug/m3, from step 09). Every model in
#     this block is fitted on the same rows (those with PM2.5), so changes in the ozone
#     coefficient are due to the adjustment and not the sample. NO2 is not available yet.
#  B. Locale: the ozone coefficient separately for City, Suburb, Town and Rural districts
#     (NCES locale; each district keeps its most frequent locale). All four share the fixed
#     effects and controls. Same split by the urban/rural flag of the main panel.
#  C. Timing: ozone days counted by season of the school year -- July-August (before school
#     starts), September-November, December-February, March-May (the run-up to and the usual
#     window of state tests) and June (after tests) -- all in one model. Only ozone before
#     the test can affect scores; summer and June counts act as built-in placebos.
#
# Writes data/derived/district_schoolyear_ozone_seasons.fst and
# output/ozone_copollutant.csv, ozone_by_locale.csv, ozone_by_season.csv.
# Models otherwise as in step 04 (district and state-by-year fixed effects, child poverty,
# log school-age population, standard errors clustered by district).
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
source(file.path(HO_DIR, "R", "functions.R"))
log_file <- file.path(LOG_DIR, "10_ozone_confounding.log")
if (file.exists(log_file)) invisible(file.remove(log_file))

P <- load_panels(); sc <- P$scores; ab <- P$absence[sy %in% ABS_MAIN_YEARS]
OUT_ALL <- c(OUTCOMES_SCORES, OUTCOMES_ABSENCE)
data_for <- function(y) if (y %in% names(OUTCOMES_ABSENCE)) ab else sc
tag <- function(r, block, model, y, labels) {
  r[, label := labels[exposure]]
  cbind(data.table(block = block, model = model, outcome = OUT_ALL[[y]]), r)
}

# ---------------- C (first: it needs the daily file). Ozone days by season ----------------
SEASONS <- c(summer = "July-August (before school)", fall = "September-November",
             winter = "December-February", spring = "March-May (test window)", june = "June (after tests)")
season_of <- function(m) fifelse(m %in% 7:8, "summer", fifelse(m %in% 9:11, "fall",
                         fifelse(m %in% c(12, 1, 2), "winter", fifelse(m %in% 3:5, "spring", "june"))))
daily_fst <- Sys.getenv("DAILY_FST", DAILY_FST)
n_rows <- fst::metadata_fst(daily_fst)$nrOfRows
chunk <- as.numeric(Sys.getenv("CHUNK_ROWS", "10000000"))
starts <- seq(1, n_rows, by = chunk); parts <- vector("list", length(starts))
for (i in seq_along(starts)) {
  d <- fst::read_fst(daily_fst, columns = c("join_id", "date", HAZARDS[["ozone"]]), from = starts[i],
                     to = min(starts[i] + chunk - 1, n_rows), as.data.table = TRUE)
  setnames(d, HAZARDS[["ozone"]], "oz")
  d[, date := as.IDate(date)]
  d[, `:=`(sy = year(date) + (month(date) >= 7), season = season_of(month(date)))]
  parts[[i]] <- d[, .(n = .N, oz = sum(oz, na.rm = TRUE)), by = .(leaid = join_id, sy, season)]
  rm(d); gc(verbose = FALSE)
}
seas <- rbindlist(parts)[, .(n = sum(n), oz = sum(oz)), by = .(leaid, sy, season)]
stopifnot(sum(seas$n) == n_rows)
seas <- dcast(seas, leaid + sy ~ season, value.var = "oz", fill = 0)
setnames(seas, names(SEASONS), paste0("days_oz_", names(SEASONS)))
seas[, leaid := sprintf("%07d", as.integer(leaid))]
# check against the school-year totals of step 01
tot <- fst::read_fst(file.path(DERIVED_DIR, "district_schoolyear_hazards.fst"), columns = c("leaid", "sy", "days_ozone"),
                     as.data.table = TRUE)
chk <- merge(seas, tot, by = c("leaid", "sy"))
stopifnot(nrow(chk) == nrow(tot), all(rowSums(chk[, paste0("days_oz_", names(SEASONS)), with = FALSE]) == chk$days_ozone))
say("ozone days by season: ", nrow(seas), " district school-years; seasonal counts add up to the step-01 totals", log = log_file)
fst::write_fst(seas, file.path(DERIVED_DIR, "district_schoolyear_ozone_seasons.fst"), compress = 75)
tt <- chk[sy %in% SY_RANGE, lapply(.SD, sum), .SDcols = paste0("days_oz_", names(SEASONS))]
say("share of ozone days by season: ", paste(names(SEASONS), round(100 * unlist(tt) / sum(tt), 1), collapse = "%, "), "%", log = log_file)

sc <- merge(sc, seas, by = c("leaid", "sy"), all.x = TRUE)
ab <- merge(ab, seas, by = c("leaid", "sy"), all.x = TRUE)
sx <- paste0("oz_", names(SEASONS)); for (x in sx) PER_DAYS[[x]] <- 10
slab <- setNames(paste0("Ozone days, ", SEASONS), sx)
res_c <- list()
for (y in names(OUT_ALL)) {
  d <- data_for(y)
  res_c[[length(res_c) + 1]] <- tag(fit_fe(d, y, sx), "C. season", "five seasons in one model", y, slab)
  res_c[[length(res_c) + 1]] <- tag(fit_fe(d, y, c(sx, "heat", "smoke")), "C. season",
                                    "five seasons in one model, adjusted for heat and smoke days", y,
                                    c(slab, heat = "Extreme heat", smoke = "Smoke (any smoke PM2.5)"))
  res_c[[length(res_c) + 1]] <- tag(fit_fe(d, y, sx, cluster = "state_fips"), "C. season",
                                    "five seasons in one model, cluster by state", y, slab)
}
res_c <- rbindlist(res_c)[grepl("^oz_", exposure)]
fwrite(res_c, file.path(OUT_DIR, "ozone_by_season.csv"))

# ---------------- B. Locale ----------------
mode1 <- function(v) { v <- v[!is.na(v) & v != ""]; if (!length(v)) NA_character_ else names(which.max(table(v))) }
res_b <- list()
for (y in names(OUT_ALL)) for (g in c("nces_locale_group4", "urban_rural_status")) {
  d <- copy(data_for(y))
  loc <- d[, .(grp = mode1(get(g))), by = leaid]
  d <- merge(d, loc[!is.na(grp)], by = "leaid")
  lev <- sort(unique(d$grp)); xs <- paste0("ozone_", tolower(lev))
  for (k in seq_along(lev)) { set(d, j = paste0("days_", xs[k]), value = d$days_ozone * (d$grp == lev[k])); PER_DAYS[[xs[k]]] <- 10 }
  llab <- setNames(paste0("Ozone days, ", lev, " districts"), xs)
  for (adj in c(FALSE, TRUE)) {
    r <- fit_fe(d, y, c(xs, if (adj) c("heat", "smoke")), report = xs)
    r <- tag(r, "B. locale", paste0(g, if (adj) ", adjusted for heat and smoke days" else ""), y, llab)
    # the within-district spread and exposure share belong to that group's districts only
    for (k in seq_along(lev)) {
      dk <- d[grp == lev[k] & !is.na(days_ozone) & !is.na(get(y))]
      r[exposure == xs[k], `:=`(n_districts = uniqueN(dk$leaid), n_districtyears_group = nrow(dk),
                                 mean_days = mean(dk$days_ozone), share_districtyears_exposed = mean(dk$days_ozone > 0),
                                 within_district_sd_days = sd(dk$days_ozone - ave(dk$days_ozone, dk$leaid)))]
    }
    res_b[[length(res_b) + 1]] <- r
  }
}
res_b <- rbindlist(res_b, fill = TRUE)
fwrite(res_b, file.path(OUT_DIR, "ozone_by_locale.csv"))

# ---------------- A. Co-pollutant adjustment ----------------
pm_file <- file.path(DERIVED_DIR, "district_schoolyear_pm25_ushighpm25.fst")
if (!file.exists(pm_file)) {
  say("no USHighPM2.5 school-year file (run step 09 first); skipping block A", log = log_file)
} else {
  pm <- fst::read_fst(pm_file, columns = c("leaid", "sy", "days_pm_gt15", "days_pm_gt35", "pm_mean"), as.data.table = TRUE)
  pm[, days_pm_mean := pm_mean]
  PER_DAYS[["pm_gt15"]] <- 10; PER_DAYS[["pm_gt35"]] <- 1; PER_DAYS[["pm_mean"]] <- 1
  alab <- c(ozone = "Ozone (MDA8 >= 70 ppb)", heat = "Extreme heat", smoke = "Smoke (any smoke PM2.5)",
            pm_mean = "School-year mean PM2.5 (per 1 ug/m3)", pm_gt15 = "PM2.5 > 15 ug/m3", pm_gt35 = "PM2.5 > 35 ug/m3")
  SETS <- list("ozone only" = "ozone",
               "+ heat days" = c("ozone", "heat"),
               "+ heat and smoke days" = c("ozone", "heat", "smoke"),
               "+ mean PM2.5" = c("ozone", "pm_mean"),
               "+ heat, smoke, mean PM2.5" = c("ozone", "heat", "smoke", "pm_mean"),
               "+ heat, smoke, mean PM2.5, PM2.5 days > 15 and > 35" = c("ozone", "heat", "smoke", "pm_mean", "pm_gt15", "pm_gt35"))
  res_a <- list()
  for (y in names(OUT_ALL)) {
    d <- merge(data_for(y), pm, by = c("leaid", "sy"))
    need <- c(y, CONTROLS, paste0("days_", unique(unlist(SETS))))
    d <- d[complete.cases(d[, ..need])]                       # one sample for every model
    for (s in names(SETS)) res_a[[length(res_a) + 1]] <- tag(fit_fe(d, y, SETS[[s]]), "A. co-pollutants", s, y, alab)
    res_a[[length(res_a) + 1]] <- tag(fit_fe(d, y, SETS[[5]], cluster = "state_fips"), "A. co-pollutants",
                                      "+ heat, smoke, mean PM2.5; cluster by state", y, alab)
  }
  res_a <- rbindlist(res_a)
  fwrite(res_a, file.path(OUT_DIR, "ozone_copollutant.csv"))
  print(res_a[exposure == "ozone", .(model, outcome, estimate = signif(estimate, 3), p = signif(p, 2), n_obs)])
}
print(res_b[, .(model, outcome, label, estimate = signif(estimate, 3), p = signif(p, 2), n_districts)])
print(res_c[, .(model, outcome, label, estimate = signif(estimate, 3), p = signif(p, 2), mean_days = round(mean_days, 2))])
say("step 10 done", log = log_file)
