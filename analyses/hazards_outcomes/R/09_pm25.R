# ============================================================
# 09_pm25.R -- daily PM2.5 (all sources) and test scores / chronic absenteeism.
#
# Input: the district-day PM2.5 files built by the main pipeline, one folder per product
# under SchoolDistricts/data/derived/pm25/<product>/district_daily.fst (set PM25_DIR to
# use another folder). Columns used: leaid, date, pm25_mean (area-weighted district mean).
#   ushighpm25      USHighPM2.5 (Zenodo record 7884640), 2010-2020 -- main product
#   nacr            2010-2021
#   globalhighpm25  GHAP, 2010-2022
# Every product found is analysed the same way; products not there yet are skipped.
# NACR's licence is unclear, so its derived results should stay out of anything public.
#
# PM2.5 includes wildfire smoke, so it is analysed on its own and is NOT added to the hazard
# counts of steps 01-08.
#   days_pm_gt35  days with district mean PM2.5 above 35 ug/m3 (EPA 24-hour NAAQS)
#   days_pm_gt15  days with district mean PM2.5 above 15 ug/m3 (WHO 2021 24-hour guideline)
#   pm_mean       school-year mean PM2.5 (ug/m3)
# School years run 1 July to 30 June (labelled by the spring year), as in step 01; only school
# years with every day observed are kept, so each product covers the school years its dates
# allow (USHighPM2.5: scores 2011-2019 and the three CRDC absenteeism years; GHAP adds
# 2021-22 for both). Absenteeism uses the main years of step 04 (2020-21 left out).
#
# Writes data/derived/district_schoolyear_pm25_<product>.fst, output/assoc_pm25.csv
# (one row per product x outcome x measure x specification) and one file per product,
# output/assoc_pm25_<product>.csv. Products that reach past 2020 are also fitted on the
# school years USHighPM2.5 covers, so differences between products are not differences in years.
# Models as in step 04: district and state-by-year fixed effects, child poverty and log
# school-age population, standard errors clustered by district.
# ============================================================
source(file.path(Sys.getenv("HO_DIR", "~/Downloads/hazards_outcomes"), "R", "00_config.R"))
source(file.path(HO_DIR, "R", "functions.R"))
log_file <- file.path(LOG_DIR, "09_pm25.log")
if (file.exists(log_file)) invisible(file.remove(log_file))

# ---------------- find and read the daily file ----------------
PM25_DIR <- Sys.getenv("PM25_DIR", file.path(MAIN_REPO, "data", "derived", "pm25"))
PRODUCTS <- c("ushighpm25", "nacr", "globalhighpm25")          # first = main
have <- PRODUCTS[file.exists(file.path(PM25_DIR, PRODUCTS, "district_daily.fst"))]
say("PM2.5 products found in ", PM25_DIR, ": ", if (length(have)) paste(have, collapse = ", ") else "none", log = log_file)
if (!length(have)) { say("skipping step 09", log = log_file); quit(save = "no", status = 0) }
P <- load_panels()
res <- list()
for (prod in have) {
pm_file <- file.path(PM25_DIR, prod, "district_daily.fst")
say(prod, ": ", pm_file, log = log_file)
# read only the three columns needed (the daily files hold ~55 million rows)
nm <- if (grepl("\\.fst$", pm_file)) fst::metadata_fst(pm_file)$columnNames else names(fread(pm_file, nrows = 5))
pick <- function(patterns, what) {
  for (p in patterns) { hit <- grep(p, nm, ignore.case = TRUE, value = TRUE); if (length(hit)) return(hit[1]) }
  stop("Cannot find the ", what, " column in ", pm_file, " (columns: ", paste(nm, collapse = ", "), ")", call. = FALSE)
}
c_id   <- pick(c("^leaid$", "^join_id$", "geoid", "lea"), "district id")
c_date <- pick(c("^date$", "date"), "date")
c_mean <- pick(c("^pm25_mean$", "pm25.*(mean|area|avg)", "^pm25$"), "area-weighted mean PM2.5")
say(prod, ": columns used: id = ", c_id, ", date = ", c_date, ", PM2.5 = ", c_mean, log = log_file)
pm <- if (grepl("\\.fst$", pm_file)) {
  fst::read_fst(pm_file, columns = c(c_id, c_date, c_mean), as.data.table = TRUE)
} else {
  fread(pm_file, select = c(c_id, c_date, c_mean))
}
setnames(pm, c(c_id, c_date, c_mean), c("leaid", "date", "pm25"))
pm[, `:=`(date = as.IDate(date), pm25 = as.numeric(pm25))]
pm[, leaid := sprintf("%07d", as.integer(leaid))]
say(prod, ": district-days: ", nrow(pm), "; districts: ", uniqueN(pm$leaid), "; dates ", min(pm$date), " to ", max(pm$date),
    "; missing PM2.5: ", sum(is.na(pm$pm25)), log = log_file)

# ---------------- school-year counts ----------------
# Thresholds are applied here to the area-weighted daily mean, so they are the same whatever
# flags the input carries; days above 35 are a subset of days above 15.
pm[, `:=`(sy = year(date) + (month(date) >= 7), insession = month(date) %in% c(9:12, 1:5))]
agg <- function(d) d[, .(n_days = .N, n_pm_obs = sum(!is.na(pm25)),
                         days_pm_gt35 = sum(pm25 > 35, na.rm = TRUE), days_pm_gt15 = sum(pm25 > 15, na.rm = TRUE),
                         pm_mean = mean(pm25, na.rm = TRUE)), by = .(leaid, sy)]
full <- agg(pm); ins <- agg(pm[insession == TRUE])
setnames(ins, c("n_days", "n_pm_obs", "days_pm_gt35", "days_pm_gt15", "pm_mean"),
         paste0(c("n_days", "n_pm_obs", "days_pm_gt35", "days_pm_gt15", "pm_mean"), "_insession"))
sy <- merge(full, ins, by = c("leaid", "sy"), all.x = TRUE)
n0 <- nrow(sy)
sy <- sy[n_pm_obs >= 365]                                   # every day of the school year observed
say(prod, ": district school-years: ", n0, "; with every day observed: ", nrow(sy), " (school years ",
    paste(sort(unique(sy$sy)), collapse = " "), ")", log = log_file)
fst::write_fst(sy, file.path(DERIVED_DIR, paste0("district_schoolyear_pm25_", prod, ".fst")), compress = 75)

# ---------------- models ----------------
PER_DAYS[["pm_gt35"]] <- 1; PER_DAYS[["pm_gt15"]] <- 10; PER_DAYS[["pm_mean"]] <- 1
lab <- c(pm_gt35 = "PM2.5 > 35 ug/m3 (EPA 24-h standard)", pm_gt15 = "PM2.5 > 15 ug/m3 (WHO 24-h guideline)",
         pm_mean = "School-year mean PM2.5 (per 1 ug/m3)", smoke = "Smoke (any smoke PM2.5)")
sc <- merge(P$scores, sy[, !c("n_days", "n_pm_obs", "n_days_insession", "n_pm_obs_insession")], by = c("leaid", "sy"))
ab <- merge(P$absence[sy %in% ABS_MAIN_YEARS], sy[, !c("n_days", "n_pm_obs", "n_days_insession", "n_pm_obs_insession")],
            by = c("leaid", "sy"))
# fit_fe expects days_<x>; the mean is stored under that prefix only for fitting
for (d in list(sc, ab)) { d[, days_pm_mean := pm_mean]; d[, days_pm_mean_insession := pm_mean_insession] }
say(prod, ": score district-years with PM2.5: ", nrow(sc), " (", paste(sort(unique(sc$sy)), collapse = " "),
    "); absenteeism: ", nrow(ab), " (", paste(sort(unique(ab$sy)), collapse = " "), ")", log = log_file)
add <- function(spec, model, y, r) {
  r[, label := lab[exposure]]
  res[[length(res) + 1]] <<- cbind(data.table(product = prod, spec = spec, model = model,
                                              outcome = c(OUTCOMES_SCORES, OUTCOMES_ABSENCE)[[y]]), r)
}
for (y in c(names(OUTCOMES_SCORES), names(OUTCOMES_ABSENCE))) {
  d <- if (y %in% names(OUTCOMES_ABSENCE)) ab else sc
  for (x in c("pm_gt35", "pm_gt15", "pm_mean")) {
    add("main", "one PM2.5 measure per model", y, fit_fe(d, y, x))
    add("main", "adjusted for smoke days", y, fit_fe(d, y, c(x, "smoke"), report = x))
    add("cluster by state", "one PM2.5 measure per model", y, fit_fe(d, y, x, cluster = "state_fips"))
    add("September-May days", "one PM2.5 measure per model", y, fit_fe(d, y, x, window = "_insession"))
  }
  # both thresholds together: days above 35 then add to days above 15
  add("main", "days > 15 and days > 35 in one model", y, fit_fe(d, y, c("pm_gt15", "pm_gt35")))
  # products that reach past 2020: the same school years as USHighPM2.5, so the products can
  # be compared on one sample (scores to 2018-19, absenteeism the three CRDC years)
  if (max(d$sy) > 2020) {
    d0 <- d[sy <= 2019 & (!y %in% names(OUTCOMES_ABSENCE) | sy %in% c(2014, 2016, 2018))]
    for (x in c("pm_gt35", "pm_gt15", "pm_mean")) {
      add("same school years as USHighPM2.5", "one PM2.5 measure per model", y, fit_fe(d0, y, x))
      add("same school years as USHighPM2.5, cluster by state", "one PM2.5 measure per model", y,
          fit_fe(d0, y, x, cluster = "state_fips"))
    }
  }
}
}  # products
out <- rbindlist(res, fill = TRUE)
m1 <- out$spec == "main" & out$model == "one PM2.5 measure per model"
out[m1, q_bh := p.adjust(p, method = "BH"), by = product]
fwrite(out, file.path(OUT_DIR, "assoc_pm25.csv"))
for (pr in unique(out$product)) fwrite(out[product == pr], file.path(OUT_DIR, paste0("assoc_pm25_", pr, ".csv")))
print(out[spec == "main", .(product, model, outcome, label, per_days, estimate = signif(estimate, 3), p = signif(p, 3),
              mean_days = round(mean_days, 1), share = round(share_districtyears_exposed, 2), n_obs)])
say("step 09 done", log = log_file)
