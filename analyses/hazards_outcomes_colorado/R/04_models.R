# ============================================================
# 04_models.R -- school-level hazard-outcome models for Colorado, with building effect modifiers.
#
# Each model compares a school with itself across years (school fixed effects) relative to
# other Colorado schools in the same year (year fixed effects), so stable differences between
# schools (place, typical climate, demographics, the building itself) drop out:
#
#   CMAS      mss_{s,j,g,t} = b * H_{s,t} + a_{s,j,g} + d_{t,j,g} + e        (j subject, g grade)
#             weighted by the number of valid scores, 2015-2019 and 2021-2023
#   absence   y_{s,t} = b * H_{s,t} + a_s + d_t + e                           (CDE absence rate, %)
#   chronic   y_{s,t} = b * H_{s,t} + a_s + d_t + e                           (CRDC chronic absence, %)
#
# H is the number of hazard days at the school's campus point in the exposure window
# (R/00_config.R), reported per 10 days for common hazards and per day for rare ones.
# Standard errors are clustered by CDE district (neighbouring schools share weather).
#
# Model families (Benjamini-Hochberg q-values within outcome x specification x family):
#   single       one hazard at a time
#   joint        heat, smoke and ozone together (burn added if it varies enough)
#   count        days with exactly 1 hazard and days with 2+ hazards, together
#   combination  days with each pair of hazards, adjusted for each hazard's own days, so the
#                estimate is the extra association of co-occurrence beyond each hazard alone
#   mixture      quantile g-computation (Keil et al. 2020): each hazard cut into quartiles of
#                its school-year distribution (scored 0-3), all entered together with the fixed
#                effects; psi = sum of the coefficients = change in the outcome when every
#                hazard rises by one quartile. With a linear model and no interactions this is
#                exactly qgcomp.noboot's estimate; here it keeps the fixed effects and the
#                district-clustered variance (psi's SE from the coefficient covariance).
#   modifier     each hazard (and the mixture) interacted with a time-invariant building
#                feature: little or no cooling (main: under $2 of cooling equipment per square
#                foot, or a Denver school listed without air conditioning), its strict name-rule
#                version, no central cooling, no refrigerated cooling, HVAC condition index above
#                the median, facility condition index above the median, built before 1970.
#                Reports the estimate in buildings without and with the feature
#                and their difference. The feature's own effect is absorbed by school FE.
#
# Outputs: output/Table_CO_school_hazard_models_long.csv (every estimate)
#          output/Table_CO_cooling_modification.csv (main effect-modification results, wide)
#          output/Table_CO_sample_summary.csv
# ============================================================
source(file.path(Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado"), "R", "00_config.R"))
suppressPackageStartupMessages(library(fixest))
log_file <- file.path(LOG_DIR, "04_models.log"); unlink(log_file)
setFixest_notes(FALSE)

hz <- fread(file.path(DERIVED_DIR, "campus_schoolyear_hazards.csv"), colClasses = list(character = "ncessch"))
bld <- fread(file.path(DERIVED_DIR, "campus_buildings.csv"), colClasses = list(character = c("join_id", "hazard_point")))
bld <- bld[, .(campus_key, little_cooling, little_cooling_strict, no_cooling, no_cooling_sens, sci_high, fci_high, built_pre1970)]
dps_no_ac <- fread(file.path(DERIVED_DIR, "school_campus_links.csv"))[dps_no_ac == 1, school_id]
# R/13d stores the cooling indicators in percentage points (0 or 100) for its linear probability models
for (v in c("no_cooling", "no_cooling_sens")) bld[, (v) := as.integer(get(v) > 0)]
MODIFIERS <- c(little_cooling = "Little or no cooling", little_cooling_strict = "Little or no cooling (strict name rule)",
               no_cooling = "No central cooling", no_cooling_sens = "No refrigerated cooling",
               sci_high = "HVAC condition index above median (worse)", fci_high = "Facility condition index above median (worse)",
               built_pre1970 = "Built before 1970")

attach_hz <- function(p, win) {
  h <- hz[window == win]; setnames(h, "ncessch", "hazard_point")
  x <- merge(p, h, by = c("hazard_point", "sy"))
  x <- merge(x, bld, by = "campus_key", all.x = TRUE)
  x[school_id %in% dps_no_ac, `:=`(little_cooling = 1L, little_cooling_strict = 1L)][]
}

# ---------------- Panels ----------------
cmas <- fread(file.path(DERIVED_DIR, "panel_cmas.csv"), colClasses = list(character = c("cde_dist", "cde_sch", "hazard_point")))
cmas[, `:=`(cell = paste(school_id, subject, grade), yjg = paste(sy, subject, grade))]
att  <- fread(file.path(DERIVED_DIR, "panel_attendance.csv"), colClasses = list(character = c("cde_dist", "cde_sch", "hazard_point")))
crdc <- fread(file.path(DERIVED_DIR, "panel_crdc.csv"), colClasses = list(character = c("cde_dist", "cde_sch", "hazard_point", "ncessch")))

# outcome x specification: data, outcome, fixed effects, weights, window
SPECS <- list(
  list(outcome = "cmas", label = "CMAS mean scale score (points)", spec = "main", y = "mss", fe = "cell + yjg", w = ~n_valid,
       data = function() attach_hz(cmas, "test")),
  list(outcome = "cmas", label = "CMAS mean scale score (points)", spec = "without 2021 (reduced testing)", y = "mss", fe = "cell + yjg", w = ~n_valid,
       data = function() attach_hz(cmas[sy != 2021], "test")),
  list(outcome = "cmas", label = "CMAS mean scale score (points)", spec = "pre-pandemic (2015-2019)", y = "mss", fe = "cell + yjg", w = ~n_valid,
       data = function() attach_hz(cmas[sy <= 2019], "test")),
  list(outcome = "cmas", label = "CMAS mean scale score (points)", spec = "weekdays only", y = "mss", fe = "cell + yjg", w = ~n_valid,
       data = function() attach_hz(cmas, "test_wkday")),
  list(outcome = "cmas", label = "CMAS mean scale score (points)", spec = "unweighted", y = "mss", fe = "cell + yjg", w = NULL,
       data = function() attach_hz(cmas, "test")),
  list(outcome = "absence", label = "Absence rate (% of possible days)", spec = "main", y = "absence_rate", fe = "school_id + sy", w = NULL,
       data = function() attach_hz(att, "att")),
  list(outcome = "absence", label = "Absence rate (% of possible days)", spec = "without 2019-20 and 2020-21 (pandemic)", y = "absence_rate", fe = "school_id + sy", w = NULL,
       data = function() attach_hz(att[sy >= 2022], "att")),
  list(outcome = "absence", label = "Absence rate (% of possible days)", spec = "weekdays only", y = "absence_rate", fe = "school_id + sy", w = NULL,
       data = function() attach_hz(att, "att_wkday")),
  list(outcome = "absence", label = "Absence rate (% of possible days)", spec = "whole school year (Jul-Jun)", y = "absence_rate", fe = "school_id + sy", w = NULL,
       data = function() attach_hz(att, "full")),
  list(outcome = "chronic", label = "Chronic absenteeism (% of students, CRDC)", spec = "main", y = "chronic_pct", fe = "school_id + sy", w = NULL,
       data = function() attach_hz(crdc[sy <= 2018], "att")),
  list(outcome = "chronic", label = "Chronic absenteeism (% of students, CRDC)", spec = "adds 2020-21", y = "chronic_pct", fe = "school_id + sy", w = NULL,
       data = function() attach_hz(crdc, "att")),
  list(outcome = "chronic", label = "Chronic absenteeism (% of students, CRDC)", spec = "weekdays only", y = "chronic_pct", fe = "school_id + sy", w = NULL,
       data = function() attach_hz(crdc[sy <= 2018], "att_wkday")),
  list(outcome = "chronic", label = "Chronic absenteeism (% of students, CRDC)", spec = "whole school year (Jul-Jun)", y = "chronic_pct", fe = "school_id + sy", w = NULL,
       data = function() attach_hz(crdc[sy <= 2018], "full")),
  # whole districts report 0 chronically absent students in some years, which may mean not reported
  list(outcome = "chronic", label = "Chronic absenteeism (% of students, CRDC)", spec = "without zero counts at schools of 100+ students", y = "chronic_pct", fe = "school_id + sy", w = NULL,
       data = function() attach_hz(crdc[sy <= 2018 & !(chronic == 0 & enrollment >= 100)], "att"))
)

SINGLE <- c("heat", "heat90", "smoke", "ozone", "burn", "any_hazard", "atleast_2")
PAIRS  <- c("heat_smoke", "heat_ozone", "smoke_ozone", "heat_burn", "smoke_burn", "ozone_burn")
MIN_NONZERO <- 30   # an exposure enters a model only if at least this many school-years have a nonzero count

scale_x <- function(d, vars) { for (v in vars) d[, (paste0("x_", v)) := get(v) / PER_DAYS[[v]]]; d }
within_sd <- function(d, v, unit) { x <- d[[v]]; sd(x - ave(x, d$unit_id)) }

fit <- function(d, rhs, s) {
  f <- as.formula(paste0(s$y, " ~ ", rhs, " | ", s$fe))
  args <- list(fml = f, data = d, cluster = ~cde_dist)
  if (!is.null(s$w)) args$weights <- s$w
  tryCatch(do.call(feols, args), error = function(e) { say("  model failed: ", deparse(f), ": ", conditionMessage(e), log = log_file); NULL })
}
lincom <- function(m, w) {                 # w: named weights on coefficients
  b <- coef(m)[names(w)]; V <- vcov(m)[names(w), names(w), drop = FALSE]
  est <- sum(w * b); se <- sqrt(drop(t(w) %*% V %*% w))
  dfr <- fixest::degrees_freedom(m, "t")
  p <- 2 * pt(-abs(est / se), dfr); q <- qt(0.975, dfr)
  list(estimate = est, se = se, p = p, ci_low = est - q * se, ci_high = est + q * se)
}
row <- function(s, d, m, family, exposure, term, w, modifier = NA_character_, per = NA_real_, extra = list()) {
  r <- lincom(m, w)
  d <- d[fixest::obs(m)]                   # the rows used (feols drops schools seen only once)
  as.data.table(c(list(outcome = s$outcome, outcome_label = s$label, spec = s$spec, family = family, exposure = exposure,
                       exposure_label = if (exposure %in% names(HAZARD_LABELS)) HAZARD_LABELS[[exposure]] else exposure,
                       per_days = per, term = term, modifier = modifier), r,
                  list(n_obs = nobs(m), n_schools = uniqueN(d$school_id), n_districts = uniqueN(d$cde_dist),
                       years = paste(range(d$sy), collapse = "-"), mean_y = mean(d[[s$y]], na.rm = TRUE)), extra))
}

# 0-3 by quartile of ref, the school-year distribution (one value per school and year, so CMAS
# schools with more grades do not weigh more); ties collapse breaks as in qgcomp::quantize
quartile_score <- function(x, ref) {
  br <- unique(quantile(ref, probs = seq(0, 1, 0.25), na.rm = TRUE, type = 7))
  # a hazard absent in most school-years has no quartiles: score it 0 (no days) / 1 (any day)
  if (length(br) < 3) return(as.numeric(x > 0))
  as.numeric(cut(x, breaks = br, include.lowest = TRUE, labels = FALSE)) - 1
}

results <- list(); samples <- list()
for (s in SPECS) {
  d <- s$data()
  d[, unit_id := if (s$outcome == "cmas") cell else school_id]
  hz_ok <- !is.na(d$heat)
  d <- d[hz_ok]   # the four campus points without PRISM tmax drop out of every model
  if (!nrow(d)) { say("no rows for ", s$outcome, " / ", s$spec, log = log_file); next }
  d <- scale_x(d, c(SINGLE, PAIRS, "exactly_1"))
  # an exposure is modelled only if enough school-years (not rows) have it
  varies <- function(v) uniqueN(d[get(v) > 0, .(school_id, sy)]) >= MIN_NONZERO && within_sd(d, v) > 0
  say(sprintf("%s / %s: %d rows, %d schools, %d districts, years %s", s$outcome, s$spec, nrow(d), uniqueN(d$school_id),
              uniqueN(d$cde_dist), paste(sort(unique(d$sy)), collapse = ",")), log = log_file)
  sv <- c(SINGLE, "exactly_1", PAIRS)
  samples[[length(samples) + 1]] <- cbind(
    data.table(outcome = s$outcome, spec = s$spec, rows = nrow(d), schools = uniqueN(d$school_id), districts = uniqueN(d$cde_dist),
               years = paste(sort(unique(d$sy)), collapse = ","), mean_y = mean(d[[s$y]]), sd_y = sd(d[[s$y]])),
    as.data.table(setNames(lapply(sv, function(v) mean(d[[v]])), paste0("mean_", sv))),
    as.data.table(setNames(lapply(sv, function(v) within_sd(d, v)), paste0("within_sd_", sv))),
    as.data.table(setNames(lapply(sv, function(v) uniqueN(d[get(v) > 0, .(school_id, sy)])), paste0("school_years_nonzero_", sv))))
  is_main <- s$spec == "main"

  # single hazards
  for (v in SINGLE) {
    if (!varies(v)) { say("  skip ", v, ": too few nonzero school-years", log = log_file); next }
    m <- fit(d, paste0("x_", v), s); if (is.null(m)) next
    results[[length(results) + 1]] <- row(s, d, m, "single", v, "hazard", setNames(1, paste0("x_", v)), per = PER_DAYS[[v]],
                                          extra = list(within_sd_days = within_sd(d, v)))
  }
  # joint
  jv <- Filter(varies, c("heat", "smoke", "ozone", "burn"))
  m <- fit(d, paste0("x_", jv, collapse = " + "), s)
  if (!is.null(m)) for (v in jv) results[[length(results) + 1]] <- row(s, d, m, "joint", v, "hazard", setNames(1, paste0("x_", v)), per = PER_DAYS[[v]])
  # count of hazards per day
  m <- fit(d, "x_exactly_1 + x_atleast_2", s)
  if (!is.null(m)) for (v in c("exactly_1", "atleast_2")) results[[length(results) + 1]] <- row(s, d, m, "count", v, "hazard", setNames(1, paste0("x_", v)), per = PER_DAYS[[v]])
  # combinations
  for (pv in PAIRS) {
    parts <- strsplit(pv, "_")[[1]]
    if (!varies(pv) || !all(vapply(parts, varies, logical(1)))) { say("  skip combination ", pv, ": too few nonzero school-years", log = log_file); next }
    m <- fit(d, paste0("x_", c(pv, parts), collapse = " + "), s); if (is.null(m)) next
    results[[length(results) + 1]] <- row(s, d, m, "combination", pv, "co-occurrence beyond each hazard", setNames(1, paste0("x_", pv)), per = PER_DAYS[[pv]])
  }
  # mixture (quantile g-computation)
  mv <- Filter(varies, c("heat", "smoke", "ozone", "burn"))
  school_years <- unique(d, by = c("school_id", "sy"))
  for (v in mv) d[, (paste0("q_", v)) := quartile_score(get(v), school_years[[v]])]
  mv <- mv[vapply(mv, function(v) uniqueN(d[[paste0("q_", v)]]) > 1, logical(1))]
  m <- fit(d, paste0("q_", mv, collapse = " + "), s)
  if (!is.null(m)) {
    b <- coef(m)[paste0("q_", mv)]
    # qgcomp-style weights: each component's share of the positive (or negative) partial effect,
    # shown with the sign of its direction
    wts <- ifelse(b >= 0, b / sum(b[b >= 0]), -b / sum(b[b < 0]))
    results[[length(results) + 1]] <- row(s, d, m, "mixture", paste(mv, collapse = "+"), "psi (all hazards up one quartile)",
                                          setNames(rep(1, length(mv)), paste0("q_", mv)),
                                          extra = list(weights = paste(sprintf("%s %+.2f", mv, wts), collapse = "; ")))
    for (v in mv) results[[length(results) + 1]] <- row(s, d, m, "mixture", v, "component (one quartile)", setNames(1, paste0("q_", v)))
  }
  # effect modification by building features
  mods <- if (is_main) names(MODIFIERS) else c("little_cooling", "no_cooling")
  for (mo in mods) {
    dm <- d[!is.na(get(mo))]
    if (uniqueN(dm[[mo]]) < 2) next
    for (v in c("heat", "heat90", "smoke", "ozone", "atleast_2", "any_hazard")) {
      if (!varies(v)) next
      m <- fit(dm, sprintf("x_%s + x_%s:%s", v, v, mo), s); if (is.null(m)) next
      xi <- paste0("x_", v); xm <- grep(paste0("^x_", v, ":", mo, "$|^", mo, ":x_", v, "$"), names(coef(m)), value = TRUE)
      if (!length(xm)) next
      results[[length(results) + 1]] <- row(s, dm, m, "modifier", v, "without feature", setNames(1, xi), MODIFIERS[[mo]], PER_DAYS[[v]])
      results[[length(results) + 1]] <- row(s, dm, m, "modifier", v, "with feature", setNames(c(1, 1), c(xi, xm)), MODIFIERS[[mo]], PER_DAYS[[v]])
      results[[length(results) + 1]] <- row(s, dm, m, "modifier", v, "difference (with - without)", setNames(1, xm), MODIFIERS[[mo]], PER_DAYS[[v]])
    }
    # mixture by modifier
    if (length(mv)) {
      rhs <- paste(c(paste0("q_", mv), paste0("q_", mv, ":", mo)), collapse = " + ")
      m <- fit(dm, rhs, s)
      if (!is.null(m)) {
        cn <- names(coef(m)); qi <- paste0("q_", mv)
        qm <- vapply(mv, function(v) grep(paste0("^q_", v, ":", mo, "$|^", mo, ":q_", v, "$"), cn, value = TRUE)[1], character(1))
        if (!anyNA(qm)) {
          lab <- paste(mv, collapse = "+")
          results[[length(results) + 1]] <- row(s, dm, m, "modifier", paste0("mixture ", lab), "without feature", setNames(rep(1, length(qi)), qi), MODIFIERS[[mo]])
          results[[length(results) + 1]] <- row(s, dm, m, "modifier", paste0("mixture ", lab), "with feature", setNames(rep(1, 2 * length(qi)), c(qi, qm)), MODIFIERS[[mo]])
          results[[length(results) + 1]] <- row(s, dm, m, "modifier", paste0("mixture ", lab), "difference (with - without)", setNames(rep(1, length(qm)), qm), MODIFIERS[[mo]])
        }
      }
    }
    say(sprintf("  modifier %s: %d schools with the feature, %d without", mo, uniqueN(dm[get(mo) == 1, school_id]), uniqueN(dm[get(mo) == 0, school_id])), log = log_file)
  }
}

# ---------------- PM2.5 and absenteeism ----------------
# Total PM2.5 includes wildfire smoke, so it is modelled on its own, never inside the hazard
# counts, combinations or mixture. Exposures (R/02b): days above 35 ug/m3 (EPA 24-hour NAAQS
# level), days above 15 ug/m3 (WHO 2021 24-hour guideline) and mean daily PM2.5 in the
# attendance window. Each product is run separately (USHighPM2.5 is the main one), on the
# school years it covers completely:
#   chronic  CRDC chronic absence 2013-14, 2015-16, 2017-18 (all products)
#   absence  CDE absence rate, the 2019-20 to 2022-23 years the product covers; needs at least
#            two years (USHighPM2.5 ends in 2020, so only NACR and GlobalHighPM2.5 qualify)
# Families: pm25_single (one PM measure), pm25_smoke_adj (adds smoke days, so the estimate is
# PM2.5 beyond the smoke-day count), pm25_modifier (by building feature, main window only).
pm_file <- file.path(DERIVED_DIR, "campus_schoolyear_pm25.csv")
PM_VARS <- c("pm25_gt35", "pm25_gt15", "pm25_mean")
if (!file.exists(pm_file)) {
  say("no PM2.5 school-year file (run R/02b after the PM2.5 extraction): PM2.5 models skipped", log = log_file)
} else {
  pmy <- fread(pm_file, colClasses = list(character = "ncessch")); setnames(pmy, "ncessch", "hazard_point")
  get_spec <- function(o) SPECS[[which(vapply(SPECS, function(s) s$outcome == o && s$spec == "main", logical(1)))]]
  for (prod in intersect(PM25_PRODUCTS, unique(pmy$product))) {
    pyrs <- sort(unique(pmy[product == prod & window == "att", sy]))
    for (o in c("chronic", "absence")) {
      base <- if (o == "chronic") crdc[sy <= 2018] else att
      base <- base[sy %in% pyrs]
      if (uniqueN(base$sy) < 2) { say(sprintf("PM2.5 %s / %s: %d year(s) overlap, not modelled", prod, o, uniqueN(base$sy)), log = log_file); next }
      for (ps in list(list(spec = "main", win = "att"), list(spec = "weekdays only", win = "att_wkday"))) {
        s <- get_spec(o); s$spec <- ps$spec
        d <- attach_hz(base, ps$win)
        d <- merge(d, pmy[product == prod & window == ps$win, c("hazard_point", "sy", PM_VARS), with = FALSE], by = c("hazard_point", "sy"))
        if (!nrow(d)) next
        d[, unit_id := school_id]
        d <- scale_x(d, c(PM_VARS, "smoke"))
        varies <- function(v) uniqueN(d[get(v) > 0, .(school_id, sy)]) >= MIN_NONZERO && within_sd(d, v) > 0
        tag <- list(product = prod)
        say(sprintf("PM2.5 %s / %s / %s: %d rows, %d schools, years %s; mean days >35 %.2f, >15 %.1f, mean PM2.5 %.1f",
                    prod, o, ps$spec, nrow(d), uniqueN(d$school_id), paste(sort(unique(d$sy)), collapse = ","),
                    mean(d$pm25_gt35), mean(d$pm25_gt15), mean(d$pm25_mean)), log = log_file)
        samples[[length(samples) + 1]] <- data.table(outcome = o, spec = sprintf("PM2.5 %s, %s", prod, ps$spec), rows = nrow(d),
          schools = uniqueN(d$school_id), districts = uniqueN(d$cde_dist), years = paste(sort(unique(d$sy)), collapse = ","),
          mean_y = mean(d[[s$y]]), sd_y = sd(d[[s$y]]), mean_pm25_gt35 = mean(d$pm25_gt35), mean_pm25_gt15 = mean(d$pm25_gt15),
          mean_pm25_mean = mean(d$pm25_mean), within_sd_pm25_gt35 = within_sd(d, "pm25_gt35"), within_sd_pm25_gt15 = within_sd(d, "pm25_gt15"),
          within_sd_pm25_mean = within_sd(d, "pm25_mean"), school_years_nonzero_pm25_gt35 = sum(d$pm25_gt35 > 0), school_years_nonzero_pm25_gt15 = sum(d$pm25_gt15 > 0))
        for (v in PM_VARS) {
          if (!varies(v)) { say("  skip ", v, ": too few nonzero school-years", log = log_file); next }
          xi <- setNames(1, paste0("x_", v))
          m <- fit(d, paste0("x_", v), s)
          if (!is.null(m)) results[[length(results) + 1]] <- row(s, d, m, "pm25_single", v, "PM2.5", xi, per = PER_DAYS[[v]],
                                                                  extra = c(tag, list(within_sd_days = within_sd(d, v))))
          if (varies("smoke")) {
            m <- fit(d, paste0("x_", v, " + x_smoke"), s)
            if (!is.null(m)) results[[length(results) + 1]] <- row(s, d, m, "pm25_smoke_adj", v, "PM2.5, adjusted for smoke days", xi,
                                                                    per = PER_DAYS[[v]], extra = tag)
          }
          if (ps$spec != "main") next
          for (mo in names(MODIFIERS)) {
            dm <- d[!is.na(get(mo))]
            if (uniqueN(dm[[mo]]) < 2) next
            m <- fit(dm, sprintf("x_%s + x_%s:%s", v, v, mo), s); if (is.null(m)) next
            xm <- grep(paste0("^x_", v, ":", mo, "$|^", mo, ":x_", v, "$"), names(coef(m)), value = TRUE)
            if (!length(xm)) next
            results[[length(results) + 1]] <- row(s, dm, m, "pm25_modifier", v, "without feature", xi, MODIFIERS[[mo]], PER_DAYS[[v]], tag)
            results[[length(results) + 1]] <- row(s, dm, m, "pm25_modifier", v, "with feature", setNames(c(1, 1), c(names(xi), xm)), MODIFIERS[[mo]], PER_DAYS[[v]], tag)
            results[[length(results) + 1]] <- row(s, dm, m, "pm25_modifier", v, "difference (with - without)", setNames(1, xm), MODIFIERS[[mo]], PER_DAYS[[v]], tag)
          }
        }
      }
    }
  }
}

res <- rbindlist(results, fill = TRUE)
# Benjamini-Hochberg within outcome x spec x family (modifier family: within modifier, difference terms only)
res[, q_bh := NA_real_]
if (!"product" %in% names(res)) res[, product := NA_character_]
res[!family %in% c("modifier", "pm25_modifier") & !(family == "mixture" & term != "psi (all hazards up one quartile)"), q_bh := p.adjust(p, "BH"), by = .(outcome, spec, family, product)]
res[family %in% c("modifier", "pm25_modifier") & term == "difference (with - without)", q_bh := p.adjust(p, "BH"), by = .(outcome, spec, family, product, modifier)]
fwrite(res, file.path(OUT_DIR, "Table_CO_school_hazard_models_long.csv"))
fwrite(rbindlist(samples, fill = TRUE), file.path(OUT_DIR, "Table_CO_sample_summary.csv"))

# Wide table: cooling effect modification, main specification
fmt <- function(e, l, h, q = NA) sprintf("%.2f (%.2f, %.2f)%s", e, l, h, ifelse(is.na(q), "", sprintf(" q=%.2f", q)))
cm <- res[spec == "main" & family == "modifier" & modifier == MODIFIERS[["little_cooling"]]]
cm[, cell := fmt(estimate, ci_low, ci_high, q_bh)]
wide <- dcast(cm, outcome_label + exposure ~ term, value.var = "cell")
fwrite(wide, file.path(OUT_DIR, "Table_CO_cooling_modification.csv"))
pmr <- res[grepl("^pm25", family)]
if (nrow(pmr)) {
  pmr[, cell := fmt(estimate, ci_low, ci_high, q_bh)]
  pmr[, main_product := product == PM25_MAIN]
  fwrite(pmr[order(-main_product, product, outcome)][, .(product, main_product, outcome_label, spec, family, exposure, exposure_label, per_days, modifier, term, estimate, se, ci_low, ci_high, p, q_bh,
                 n_obs, n_schools, years, mean_y, cell)], file.path(OUT_DIR, "Table_CO_pm25_absenteeism.csv"))
  print(pmr[family != "pm25_modifier" | term == "difference (with - without)",
            .(product, outcome, spec, family, exposure, modifier = substr(modifier, 1, 18), term = substr(term, 1, 12), est = round(estimate, 3), se = round(se, 3), p = signif(p, 2), q = signif(q_bh, 2), n_obs)])
}
say("wrote ", nrow(res), " estimates", log = log_file)
print(res[spec == "main" & family %in% c("single", "count", "mixture") & term %in% c("hazard", "psi (all hazards up one quartile)"),
          .(outcome, family, exposure, per_days, est = round(estimate, 3), se = round(se, 3), p = signif(p, 2), q = signif(q_bh, 2), n_obs)])
print(cm[, .(outcome, exposure, term, est = round(estimate, 3), se = round(se, 3), p = signif(p, 2), q = signif(q_bh, 2))])
