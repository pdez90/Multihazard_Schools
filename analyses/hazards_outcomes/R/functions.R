# ============================================================
# functions.R -- model helpers shared by steps 04-07.
#
# Every model has the form
#   y_dt = b * exposure_dt + c1 * child_poverty_dt + c2 * log(school-age population)_dt
#          + district effect + state-by-school-year effect + e_dt
# fitted with fixest::feols. District effects remove stable differences between districts
# (place, demographics, typical climate). State-by-year effects remove anything common to a
# state in a year (state tests and cut scores, absence rules, COVID-era policy, statewide
# weather). So b compares a district with itself in years with more versus fewer hazard days,
# relative to other districts in its state that year.
# ============================================================
suppressPackageStartupMessages({ library(data.table); library(fixest); library(fst) })
setFixest_notes(FALSE)

CONTROLS <- c("est_population_5_17_poverty_pct", "log_pop517")
OUTCOMES_SCORES  <- c(cs_mn_avg_mth_ol = "Math score (SD)", cs_mn_avg_rla_ol = "Reading/ELA score (SD)")
OUTCOMES_ABSENCE <- c(chronic_abs_pct = "Chronic absenteeism (% of students)")
# Absenteeism: the main model leaves out the 2020-21 remote-learning year.
ABS_MAIN_YEARS <- c(2014, 2016, 2018, 2022, 2023)

load_panels <- function() {
  sc <- fst::read_fst(file.path(DERIVED_DIR, "panel_scores_district_sy.fst"), as.data.table = TRUE)
  ab <- fst::read_fst(file.path(DERIVED_DIR, "panel_absence_district_sy.fst"), as.data.table = TRUE)
  for (d in list(sc, ab)) d[, state_sy := paste(state_fips, sy, sep = "_")]
  list(scores = sc, absence = ab)
}

# Reporting unit in days for an exposure name such as "heat", "heat_smoke" or "only_smoke".
unit_of <- function(x) {
  key <- sub("^only_", "", x)
  if (x %in% names(PER_DAYS)) return(PER_DAYS[[x]])
  if (x == "only_smoke") return(10)                       # smoke-only days are common
  if (key %in% names(PER_DAYS) && !grepl("^only_", x)) return(PER_DAYS[[key]])
  1
}

# Readable label for an exposure name.
label_of <- function(x) {
  fixed <- c(smoke_gt5 = "Smoke (smoke PM2.5 > 5 ug/m3)", exactly_1 = "Days with exactly 1 hazard",
             exactly_2 = "Days with exactly 2 hazards", atleast_2 = "Days with 2+ hazards",
             atleast_3 = "Days with 3+ hazards", any_hazard = "Days with any hazard",
             only_other = "Other combinations (pooled)")
  if (x %in% names(fixed)) return(fixed[[x]])
  only <- grepl("^only_", x)
  parts <- strsplit(sub("^only_", "", x), "_")[[1]]
  short <- c(heat = "heat", smoke = "smoke", ozone = "ozone", storm = "storm", burn = "burn zone")
  if (length(parts) == 1 && !only) return(HAZARD_LABELS[[parts]])
  lab <- paste(short[parts], collapse = " + ")
  lab <- paste0(toupper(substr(lab, 1, 1)), substr(lab, 2, nchar(lab)))
  if (only) paste0(lab, " only") else paste0(lab, " on the same day")
}

# Fit one model and return one row per exposure in `xs`.
#   d       panel (data.table)
#   y       outcome column
#   xs      exposure names without the "days_" prefix; all enter the same model
#   window  "" for the whole school year (July-June) or "_insession" (September-May)
#   cluster "leaid" (main) or "state_fips"
#   weights optional weight column
#   report  which of xs to return (default all)
fit_fe <- function(d, y, xs, window = "", cluster = "leaid", weights = NULL, report = xs) {
  cols <- paste0("days_", xs, window)
  need <- c(y, cols, CONTROLS, "leaid", "state_sy", "state_fips", weights)
  dd <- d[complete.cases(d[, ..need])]
  if (!is.null(weights)) dd <- dd[get(weights) > 0]
  units <- vapply(xs, unit_of, numeric(1))
  sx <- paste0("x_", xs)
  for (i in seq_along(xs)) set(dd, j = sx[i], value = dd[[cols[i]]] / units[i])
  fml <- as.formula(paste0(y, " ~ ", paste(c(sx, CONTROLS), collapse = " + "), " | leaid + state_sy"))
  m <- if (is.null(weights)) feols(fml, data = dd, cluster = cluster)
       else feols(fml, data = dd, cluster = cluster, weights = dd[[weights]])
  ct <- coeftable(m); ci <- confint(m)
  # Describe the estimation sample: fixest leaves out fixed-effect singletons (for example a
  # district observed once), so take the rows it actually used.
  dd <- dd[obs(m)]
  rbindlist(lapply(which(xs %in% report), function(i) {
    if (!sx[i] %in% rownames(ct)) return(NULL)          # dropped for collinearity (no variation)
    days <- dd[[cols[i]]]
    within_sd <- sd(days - ave(days, dd$leaid))
    data.table(exposure = xs[i], label = label_of(xs[i]), per_days = units[i],
               estimate = ct[sx[i], "Estimate"], se = ct[sx[i], "Std. Error"], p = ct[sx[i], "Pr(>|t|)"],
               ci_low = ci[sx[i], 1], ci_high = ci[sx[i], 2],
               n_obs = nobs(m), n_districts = uniqueN(dd$leaid),
               years = paste0(min(dd$sy), "-", max(dd$sy)),
               mean_days = mean(days), within_district_sd_days = within_sd,
               share_districtyears_exposed = mean(days > 0),
               n_districtyears_exposed = sum(days > 0))
  }))
}

# Share of district-years in the model sample with at least one day of the exposure.
share_exposed <- function(d, y, x, window = "") {
  col <- paste0("days_", x, window)
  dd <- d[!is.na(get(y)) & !is.na(get(col))]
  mean(dd[[col]] > 0)
}

add_bh <- function(dt, by = NULL) {
  dt[, q_bh := p.adjust(p, method = "BH"), by = by]
  dt
}
