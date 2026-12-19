# ============================================================
# 15u_planning_numbers.R
# Descriptive planning numbers for schools: how many districts and students see at least a given
# number of smoke days or high PM2.5 days in school months, and, in Colorado, how smoke days
# compare across campuses with and without central air systems.
#
# These counts describe outdoor conditions at the district. They do not test whether filtration,
# ventilation or cooling is needed or works. All thresholds below were fixed before any count was
# computed, and every one of them is reported.
#
# Windows     September-May (main) and August-June, counted within each calendar year
# Smoke       days with smoke PM2.5 above 0 and above 5 ug/m3 at the district centroid cell
#             (Childs et al.), at least 10, 20, 30 and 45 days a year on average, for 2010-2023,
#             2019-2023, 2010-2020 and 2021-2023. 2021-2023 comes from the beta extension of the
#             smoke product, so the last two periods also differ in product version.
# PM2.5       days with district mean total PM2.5 above 35 ug/m3 (EPA 24-hour standard) and above
#             15 ug/m3 (WHO 2021 guideline), at least 1, 5 and 10 days a year on average, 2010-2020,
#             from USHighPM2.5, with GlobalHighPM2.5 as a check
# Students    each district's mean reported enrollment over 2019-2023, the same for every period and
#             threshold, so a change between periods reflects exposure and not enrollment. The
#             district set is every contiguous US district with a panel record and enrollment in
#             2019-2023 and the exposure periods compared.
#
# Colorado    The CDE inventory records each HVAC system's type, age and cost. It does not record
#             filter grade, outdoor air rates or ventilation performance. Two campus indicators:
#               central cooling   as in R/13d
#               central air       any central air handler, rooftop or packaged unit, ducted
#                                 furnace, all-air ventilation system or make-up air unit. A central
#                                 air system is a precondition for central filtration, not evidence
#                                 of it.
#             Smoke days are at the campus point. Differences use district-clustered errors.
#
# Outputs, in output/revision/planning_numbers/ (aggregates only, no campus records):
#   pn_distribution.csv, pn_thresholds.csv, pn_states.csv, pn_race.csv, pn_sample.csv
#   pn_co_groups.csv, pn_co_differences.csv, pn_co_top_quartile.csv
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
})
setDTthreads(4)
setFixest_notes(FALSE)
out_dir <- file.path(OUTPUT_DIR, "revision", "planning_numbers")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

SMOKE_T <- c(10, 20, 30, 45)
PM_T <- c(1, 5, 10)
WIN <- list(sep_may = c(1:5, 9:12), aug_jun = c(1:6, 8:12))
PERIODS <- list("2010-2023" = 2010:2023, "2019-2023" = 2019:2023, "2010-2020" = 2010:2020, "2021-2023" = 2021:2023)
ENROLL_YEARS <- 2019:2023
GROUPS <- c("hispanic", "black", "white", "asian", "aian")

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  ifelse(nchar(x) > 0 & nchar(x) < 7, formatC(as.integer(x), width = 7, flag = "0"), x)
}
CONUS_FIPS <- c("01","04","05","06","08","09","10","11","12","13","16","17","18","19","20","21","22","23","24","25",
                "26","27","28","29","30","31","32","33","34","35","36","37","38","39","40","41","42","44","45","46",
                "47","48","49","50","51","53","54","55","56")
# FIPS codes run in alphabetical order of state name
STATE <- setNames(sort(c(setdiff(state.name, c("Alaska", "Hawaii")), "District of Columbia")), CONUS_FIPS)

# ---------------- Enrollment ----------------
pan <- as.data.table(read_fst(file.path(FINAL_DIR, "district_year_final_analytic_panel_directory_dcd.fst"),
  columns = c("join_id", "year", "enrollment_total", paste0("enroll_", GROUPS))))
pan[, join_id := std_join_id(join_id)]
pan <- pan[year %in% ANALYSIS_YEARS & substr(join_id, 1, 2) %in% CONUS_FIPS]
num <- function(x) as.numeric(x)
en <- pan[year %in% ENROLL_YEARS & is.finite(num(enrollment_total)) & num(enrollment_total) > 0,
          c(list(students = mean(num(enrollment_total))),
            lapply(.SD, function(v) mean(num(v), na.rm = TRUE))), by = join_id, .SDcols = paste0("enroll_", GROUPS)]
keys <- pan[, paste(join_id, year)]

# ---------------- Smoke days by window and period ----------------
dd <- as.data.table(read_fst(file.path(COEXP_DIR, "district_day_2010_2023_hazards_coexposures.fst"),
                             columns = c("join_id", "date", "year", "smoke_gt0", "smoke_gt5")))
dd[, join_id := std_join_id(join_id)]
dd <- dd[year %in% ANALYSIS_YEARS]
dd[, m := month(as.IDate(date))]
for (v in c("smoke_gt0", "smoke_gt5")) set(dd, which(is.na(dd[[v]])), v, 0L)
sm <- dd[, .(smoke_gt0 = sum(smoke_gt0), smoke_gt5 = sum(smoke_gt5)), by = .(join_id, year, m)]
rm(dd); gc()
sm <- sm[paste(join_id, year) %in% keys]
by_win <- function(x, vars) rbindlist(lapply(names(WIN), function(w)
  x[m %in% WIN[[w]], lapply(.SD, sum), by = .(join_id, year), .SDcols = vars][, window := w][]))
sw <- by_win(sm, c("smoke_gt0", "smoke_gt5"))
by_period <- function(x, vars, periods) rbindlist(lapply(names(periods), function(p)
  melt(x[year %in% periods[[p]], lapply(.SD, mean), by = .(join_id, window), .SDcols = vars],
       id.vars = c("join_id", "window"), variable.name = "measure", value.name = "days")[, period := p][]))
smoke <- by_period(sw, c("smoke_gt0", "smoke_gt5"), PERIODS)

# ---------------- Total PM2.5 days, 2010-2020 ----------------
pm <- rbindlist(lapply(c("ushighpm25", "globalhighpm25"), function(p) {
  x <- as.data.table(read_fst(file.path(DERIVED_DIR, "pm25", p, "district_daily.fst"), columns = c("join_id", "date", "year", "gt35", "gt15")))
  x <- x[year %in% 2010:2020]
  x[, `:=`(join_id = std_join_id(join_id), m = month(as.IDate(date)))]
  x <- x[, .(n = .N, gt35 = sum(gt35, na.rm = TRUE), gt15 = sum(gt15, na.rm = TRUE)), by = .(join_id, year, m)]
  x <- x[paste(join_id, year) %in% keys]
  x <- x[, if (sum(n) >= 300) .SD, by = .(join_id, year)]          # as in R/15e
  y <- by_period(by_win(x, c("gt35", "gt15")), c("gt35", "gt15"), list("2010-2020" = 2010:2020))
  y[, measure := paste0(p, "_", measure)][]
}))
gc()

all <- merge(rbind(smoke, pm), en, by = "join_id")
all[, `:=`(fips = substr(join_id, 1, 2), measure = as.character(measure))]
# One district set: enrollment in 2019-2023 and smoke in every period
full <- smoke[window == "sep_may" & measure == "smoke_gt0", uniqueN(period), by = join_id][V1 == length(PERIODS), join_id]
all <- all[join_id %in% full]
base <- unique(all[, .(join_id, students)])
fwrite(data.table(districts_with_enrollment_2019_2023 = nrow(en), districts_used = nrow(base), students_used = sum(base$students),
                  districts_pm_ushigh = all[measure == "ushighpm25_gt35" & window == "sep_may", .N],
                  students_pm_ushigh = all[measure == "ushighpm25_gt35" & window == "sep_may", sum(students)],
                  districts_pm_ghap = all[measure == "globalhighpm25_gt35" & window == "sep_may", .N]), file.path(out_dir, "pn_sample.csv"))

wq <- function(x, w, p) { o <- order(x); x[o][which(cumsum(w[o]) / sum(w) >= p)[1]] }
dist <- all[, .(districts = .N, mean = mean(days), p50 = median(days), p75 = quantile(days, .75), p90 = quantile(days, .9), p95 = quantile(days, .95),
                mean_students = sum(days * students) / sum(students), p50_students = wq(days, students, .5), p90_students = wq(days, students, .9)),
            by = .(measure, period, window)]
fwrite(dist, file.path(out_dir, "pn_distribution.csv"))

TH <- function(ms) if (startsWith(ms, "smoke")) SMOKE_T else PM_T
thr <- all[, rbindlist(lapply(TH(measure), function(k) list(threshold = k, districts = sum(days >= k), pct_districts = 100 * mean(days >= k),
             students = sum(students[days >= k]), pct_students = 100 * sum(students[days >= k]) / sum(students)))), by = .(measure, period, window)]
fwrite(thr, file.path(out_dir, "pn_thresholds.csv"))

st <- all[startsWith(measure, "smoke"), rbindlist(lapply(c(20, 30), function(k) list(threshold = k, districts_total = .N, students_total = sum(students),
          districts = sum(days >= k), pct_districts = 100 * mean(days >= k), students = sum(students[days >= k]),
          pct_students = 100 * sum(students[days >= k]) / sum(students), mean_days = mean(days)))), by = .(fips, measure, period, window)]
st[, state := STATE[fips]]
fwrite(st, file.path(out_dir, "pn_states.csv"))

long <- melt(all, id.vars = c("join_id", "measure", "period", "window", "days"), measure.vars = c("students", paste0("enroll_", GROUPS)),
             variable.name = "group", value.name = "n")[is.finite(n)]
race <- long[, rbindlist(lapply(TH(measure), function(k) list(threshold = k, n_total = sum(n), n_above = sum(n[days >= k]),
             pct = 100 * sum(n[days >= k]) / sum(n)))), by = .(measure, period, window, group)]
fwrite(race, file.path(out_dir, "pn_race.csv"))
print(thr[window == "sep_may"])

# ---------------- Colorado campuses ----------------
hv_dir <- file.path(RESULTS_FINAL_DIR, "colorado_infrastructure_case_study_FINAL", "hvac_systems")
co_file <- file.path(dirname(CO_FACILITIES_XLSX), "261211-State_HVAC_Systems.xlsx")
if (!file.exists(co_file) || !file.exists(file.path(hv_dir, "campus_level", "campus_exposure_and_hvac.csv"))) {
  message("Colorado inventory or campus file not found, so the Colorado part is skipped.")
} else {
  sys <- as.data.table(readxl::read_excel(co_file, guess_max = 50000))
  sys <- sys[, .(district_name = trimws(`District/BOCES - District/BOCES Name`), campus_name = trimws(`Campus - Campus Name`),
                 nm = tolower(`System - System Name`))]
  air_pat <- paste(c("\\bahu\\b", "air.handling", "air.handler", "rooftop unit", "rooftop ac", "unitary ac", "furnace", "all air heating",
                     "make-up air", "makeup air", "packaged dx", "packaged cooling", "vav", "ductwork & accessories"), collapse = "|")
  not_air <- "exhaust|kitchen|computer room|piping|radon|dust|fume"
  sys[, air := grepl(air_pat, nm) & !grepl(not_air, nm)]
  print(sys[air == TRUE, .N, by = nm][order(-N)][1:40])
  air <- sys[, .(central_air = any(air)), by = .(district_name, campus_name)]
  cp <- fread(file.path(hv_dir, "campus_level", "campus_exposure_and_hvac.csv"), colClasses = list(character = c("ncessch", "join_id")))
  cp <- cp[, .(ncessch, join_id, district_name, campus_name, no_central_cooling = no_central_cooling > 0, cooling_tier)]
  cp <- merge(cp, air, by = c("district_name", "campus_name"))
  ca <- as.data.table(read_fst(file.path(DERIVED_DIR, "co_campus_daily_smoke_ozone_burn.fst"), columns = c("ncessch", "date", "smoke_pm", "smoke_day")))
  ca[, `:=`(y = year(as.IDate(date)), m = month(as.IDate(date)))]
  ca <- ca[y %in% ANALYSIS_YEARS & m %in% WIN$sep_may, .(s0 = sum(smoke_day), s5 = sum(smoke_pm > 5, na.rm = TRUE)), by = .(ncessch, y)]
  ca <- ca[, .(smoke_gt0 = mean(s0), smoke_gt5 = mean(s5), smoke_gt0_2019_2023 = mean(s0[y >= 2019]), smoke_gt5_2019_2023 = mean(s5[y >= 2019])), by = ncessch]
  cm <- as.data.table(read_fst(file.path(DERIVED_DIR, "pm25", "ushighpm25", "co_campus_daily.fst"), columns = c("ncessch", "date", "gt35", "gt15")))
  cm[, `:=`(y = year(as.IDate(date)), m = month(as.IDate(date)))]
  cm <- cm[m %in% WIN$sep_may, .(a = sum(gt35, na.rm = TRUE), b = sum(gt15, na.rm = TRUE)), by = .(ncessch, y)][, .(pm_gt35 = mean(a), pm_gt15 = mean(b)), by = ncessch]
  cp <- merge(merge(cp, ca, by = "ncessch"), cm, by = "ncessch", all.x = TRUE)
  V <- c("smoke_gt0", "smoke_gt5", "smoke_gt0_2019_2023", "smoke_gt5_2019_2023", "pm_gt35", "pm_gt15")
  grp <- function(g, lab) cp[, c(list(campuses = .N, districts = uniqueN(join_id)), lapply(.SD, mean, na.rm = TRUE)), by = g, .SDcols = V][, grouping := lab][]
  res <- rbind(grp("cooling_tier", "Cooling tier"), grp("central_air", "Central air system"), grp("no_central_cooling", "No central cooling"), cp[, c(list(campuses = .N, districts = uniqueN(join_id)), lapply(.SD, mean, na.rm = TRUE)), .SDcols = V][, grouping := "All"], fill = TRUE)
  fwrite(res, file.path(out_dir, "pn_co_groups.csv"))
  cp[, `:=`(no_central_air = !central_air)]
  dif <- rbindlist(lapply(c("no_central_cooling", "no_central_air"), function(x) rbindlist(lapply(V, function(y) {
    m <- feols(as.formula(paste0(y, " ~ as.numeric(", x, ")")), cp, cluster = ~join_id); ct <- coeftable(m)[2, ]
    data.table(indicator = x, outcome = y, difference = ct[[1]], se = ct[[2]], p = ct[[4]], n = nobs(m)) }))))
  dif[, q_bh := p.adjust(p, "BH")]          # one family of 12 comparisons
  fwrite(dif, file.path(out_dir, "pn_co_differences.csv"))
  cp[, top := smoke_gt0 >= quantile(smoke_gt0, 0.75)]
  fwrite(cp[, .(cutoff_days = min(smoke_gt0[top]), campuses = .N, top_quartile = sum(top), top_no_central_cooling = sum(top & no_central_cooling),
               top_no_central_air = sum(top & no_central_air), no_central_cooling = sum(no_central_cooling), no_central_air = sum(no_central_air),
               neither = sum(no_central_cooling & no_central_air), no_cooling_but_air = sum(no_central_cooling & central_air),
               top_neither = sum(top & no_central_cooling & no_central_air))], file.path(out_dir, "pn_co_top_quartile.csv"))
  print(res); print(dif); print(fread(file.path(out_dir, "pn_co_top_quartile.csv")))
}
message("15u complete: ", out_dir)
