# ============================================================
# 13h_colorado_campus_models.R
#
# Campus-level supplement to the Colorado HVAC case study (R/13d). It measures hazards at
# each located campus (R/13e, R/13f, R/13g) and asks whether campuses with more exposure
# differ in cooling and HVAC condition.
#
# Campus exposure, averaged over the analysis window (2010-2023 by default):
#   heat days        the paper's definition at the campus point: daily maximum at or above
#                    both the campus's own May-September 2010-2014 95th percentile and 90 F
#   days >= 90 F and days >= 95 F
#                    absolute heat. The relative definition counts a hot day in a cool
#                    mountain town the same as one in a hot plains town, so the absolute
#                    counts show how much heat a building actually has to handle.
#   smoke, ozone, burn days and days with 2+ hazards, as in R/13g
#   elevation (m)    USGS 3DEP elevation at the campus point, from the USGS Elevation Point
#                    Query Service, cached locally
#
# Models (one exposure at a time, Benjamini-Hochberg q-values within each family):
#   between campuses:  outcome ~ exposure + log population density + urbanicity
#                      + campus building year + log campus area, district-clustered SEs
#   + elevation:       the same with campus elevation, which separates heat from altitude
#   within districts:  outcome ~ exposure + building year + log area | district,
#                      district-clustered SEs. This compares campuses in the same district,
#                      where exposure varies little, so estimates are noisy.
# Outcomes: no cooling (the COOLING_MAIN measure from R/00_config.R), HVAC systems past age-based life, cost-weighted SCI and
# renewal cost per sq ft, as in R/13d.
#
# Outputs (campus data local only): <13d hvac_systems>/campus_level/
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(fixest)
  library(ggplot2)
  library(jsonlite)
})
source(here::here("R", "00_config.R"))
source(here::here("R", "model_helpers.R"))

hv_dir <- file.path(RESULTS_FINAL_DIR, "colorado_infrastructure_case_study_FINAL", "hvac_systems")
out_dir <- file.path(hv_dir, "campus_level")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

loc <- fread(file.path(hv_dir, "campus_locations.csv"), colClasses = list(character = c("ncessch", "join_id")))
pts <- unique(loc[, .(ncessch, latitude, longitude)])

# ---------------- Heat at campus points ----------------
tmax_files <- list.files(file.path(DERIVED_DIR, "prism_co_campus_points"), "^campus_tmax_\\d{4}-\\d{2}\\.csv$", full.names = TRUE)
expected <- length(seq(as.Date("2010-03-01"), as.Date("2023-11-01"), by = "month")[as.integer(format(seq(as.Date("2010-03-01"), as.Date("2023-11-01"), by = "month"), "%m")) %in% 3:11])
if (length(tmax_files) < expected) stop("R/13f has finished ", length(tmax_files), " of ", expected, " months. Rerun it first.")
tmax <- rbindlist(lapply(tmax_files, fread, colClasses = list(character = "ncessch")))
tmax[, `:=`(date = as.IDate(date), tmax_f = tmax_c * 9 / 5 + 32)]
tmax[, date := date - 1L]   # PRISM labels a day by the morning it ends (12 UTC), so the maximum labelled D is the afternoon of D - 1
p95 <- tmax[year(date) %in% 2010:2014 & month(date) %in% 5:9, .(p95 = quantile(tmax_c, 0.95, na.rm = TRUE)), by = ncessch]
tmax <- merge(tmax, p95, by = "ncessch")
tmax[, `:=`(heat = as.integer(tmax_c >= p95 & tmax_f >= 90), heat90 = as.integer(tmax_f >= 90), heat95 = as.integer(tmax_f >= 95))]

daily <- as.data.table(read_fst(file.path(DERIVED_DIR, "co_campus_daily_smoke_ozone_burn.fst")))
daily[, date := as.IDate(date)]
daily <- merge(daily, tmax[, .(ncessch, date, heat, heat90, heat95)], by = c("ncessch", "date"), all.x = TRUE)
for (v in c("heat", "heat90", "heat95")) daily[is.na(get(v)), (v) := 0L]   # December-February: no 90 F days
# campuses with no PRISM value at their point have unknown heat, not zero
{ no_heat <- tmax[, .(ok = any(!is.na(tmax_c))), by = ncessch][ok == FALSE, ncessch]; no_heat <- union(no_heat, setdiff(daily$ncessch, tmax$ncessch)); message("campuses without heat data: ", length(no_heat)); daily[ncessch %in% no_heat, c("heat", "heat90", "heat95") := NA_integer_] }
daily[, n_haz := heat + smoke_day + fcoalesce(ozone_day, 0L) + burn]
daily <- daily[year(date) %in% ANALYSIS_YEARS]
expo <- daily[, .(heat = sum(heat), heat90 = sum(heat90), heat95 = sum(heat95), smoke = sum(smoke_day),
                  ozone = sum(ozone_day, na.rm = TRUE), burn = sum(burn), multi = sum(n_haz >= 2)),
              by = .(ncessch, year = year(date))][, lapply(.SD, mean), by = ncessch, .SDcols = -"year"]

# ---------------- Elevation ----------------
elev_cache <- file.path(DERIVED_DIR, "co_campus_elevation_usgs.csv")
elev <- if (file.exists(elev_cache)) fread(elev_cache, colClasses = list(character = "ncessch")) else data.table(ncessch = character(), elevation_m = numeric())
todo <- pts[!ncessch %in% elev$ncessch]
# Saved every 100 points, so an interrupted run picks up where it stopped
# Set CAMPUS_SKIP_ELEVATION=1 to fit the models with whatever elevations are cached so far.
if (Sys.getenv("CAMPUS_SKIP_ELEVATION") == "1") todo <- todo[0]
for (k in if (nrow(todo)) seq(1, nrow(todo), by = 100) else integer()) {
  chunk <- todo[k:min(k + 99, nrow(todo))]
  new <- rbindlist(lapply(seq_len(nrow(chunk)), function(i) {
    u <- sprintf("https://epqs.nationalmap.gov/v1/json?x=%.6f&y=%.6f&units=Meters&wkid=4326", chunk$longitude[i], chunk$latitude[i])
    v <- tryCatch(as.numeric(fromJSON(u)$value), error = function(e) NA_real_)
    Sys.sleep(0.2)
    data.table(ncessch = chunk$ncessch[i], elevation_m = v)
  }))
  elev <- rbind(elev, new[is.finite(elevation_m)])
  fwrite(elev, elev_cache)
  message("Elevations: ", nrow(elev), " of ", nrow(pts))
}

# ---------------- Campus table ----------------
campus <- fread(file.path(hv_dir, "campus_hvac_indicators.csv"), colClasses = list(character = "join_id"))
campus <- merge(campus, loc[, .(district_name, campus_name, ncessch)], by = c("district_name", "campus_name"))
campus <- merge(campus, expo, by = "ncessch")
campus <- merge(campus, elev, by = "ncessch", all.x = TRUE)
campus[, `:=`(log_area = log(fifelse(campus_sqft >= 1000, campus_sqft, NA_real_)),
              elevation_100m = elevation_m / 100)]
fwrite(campus, file.path(out_dir, "campus_exposure_and_hvac.csv"))   # local only

# Absolute heat groups for the figure and summaries
campus[, heat90_group := cut(heat90, c(-Inf, 0.5, 5, 15, Inf), labels = c("Under 1 day", "1-5 days", "5-15 days", "Over 15 days"))]
summ <- campus[!is.na(heat90), .(campuses = .N, pct_no_cooling = mean(no_cooling), pct_no_cooling_sens = mean(no_cooling_sens), pct_evaporative = mean(evaporative),
                   mean_heat_days = mean(heat), mean_days_90f = mean(heat90), median_elevation_m = median(elevation_m, na.rm = TRUE),
                   pct_past_age_life = mean(pct_past_age_life, na.rm = TRUE), mean_sci = mean(sci, na.rm = TRUE)),
               by = heat90_group][order(heat90_group)]
fwrite(summ, file.path(out_dir, "Table_SI_CO_campus_cooling_by_days_over_90F.csv"))
fwrite(campus[, .(campuses = .N, districts = uniqueN(join_id),
                  cor_heat_district_vs_campus = cor(heat, heat_days, use = "complete.obs"),
                  cor_smoke_district_vs_campus = cor(smoke, smoke_days, use = "complete.obs"),
                  mean_heat_campus = mean(heat, na.rm = TRUE), mean_heat_district = mean(heat_days),
                  mean_days_90f = mean(heat90, na.rm = TRUE), mean_days_95f = mean(heat95, na.rm = TRUE))],
       file.path(out_dir, "Table_SI_CO_campus_vs_district_exposure.csv"))

# ---------------- Models ----------------
outcomes <- c(no_cooling = COOLING_LABELS[[COOLING_MAIN]],
              no_cooling_sens = COOLING_LABELS[[COOLING_SENS]],
              pct_past_age_life = "HVAC systems past age-based life (%)",
              sci = "HVAC system condition index (cost-weighted)",
              renewal_cost_per_sqft = "HVAC renewal cost per sq ft ($)")
exposures <- c("Heat days (paper definition)" = "heat", "Days at or above 90 F" = "heat90", "Days at or above 95 F" = "heat95",
               "Smoke days" = "smoke", "Ozone days" = "ozone", "2+ hazard days" = "multi")
specs <- list(
  "Between campuses" = list(ctrl = "log_pop_density + i(urbanicity) + year_built + log_area", fe = NULL),
  "Between campuses, with elevation" = list(ctrl = "log_pop_density + i(urbanicity) + year_built + log_area + elevation_100m", fe = NULL),
  "Within districts" = list(ctrl = "year_built + log_area", fe = "join_id")
)
models <- rbindlist(lapply(names(specs), function(sp) {
  res <- rbindlist(lapply(names(outcomes), function(y) rbindlist(lapply(names(exposures), function(xl) {
    x <- exposures[[xl]]
    f <- as.formula(paste0(y, " ~ ", x, " + ", specs[[sp]]$ctrl, if (!is.null(specs[[sp]]$fe)) paste0(" | ", specs[[sp]]$fe) else ""))
    m <- tryCatch(feols(f, data = campus, cluster = ~join_id, warn = FALSE, notes = FALSE), error = model_failed)
    if (is.null(m) || !x %in% names(coef(m))) return(NULL)
    ct <- coeftable(m)[x, ]
    data.table(spec = sp, outcome = outcomes[[y]], exposure = xl, estimate = ct[[1]], se = ct[[2]], p = ct[[4]], n = nobs(m))
  }))))
  if (!nrow(res)) return(NULL)
  res[, q_bh := p.adjust(p, "BH")][]
}))
models[, cell := sprintf("%.3f (%.3f)%s", estimate, se, fcase(q_bh < 0.001, "***", q_bh < 0.01, "**", q_bh < 0.05, "*", default = ""))]
fwrite(models, file.path(out_dir, "Table_SI_CO_campus_models_long.csv"))
for (sp in names(specs)) {
  w <- dcast(models[spec == sp], exposure ~ outcome, value.var = "cell")[match(names(exposures), exposure)]
  fwrite(w, file.path(out_dir, sprintf("Table_SI_CO_campus_models_%s.csv", gsub("[^a-z]+", "_", tolower(sp)))))
}

# ---------------- Figure ----------------
p <- ggplot(summ, aes(x = heat90_group, y = pct_no_cooling)) +
  geom_col(fill = "#1f5f8b", width = 0.7) +
  geom_text(aes(label = sprintf("%.0f%%\n(n=%d)", pct_no_cooling, campuses)), vjust = -0.3, size = 3.2, lineheight = 0.9) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title = paste("Colorado campuses", COOLING_SHORT[[COOLING_MAIN]], "by heat at the school"),
       subtitle = sprintf("Average days a year at or above 90 F at the campus location, %s", WINDOW_LABEL),
       x = NULL, y = paste0("Campuses ", COOLING_SHORT[[COOLING_MAIN]], " (%)")) +
  theme_minimal(base_size = 11) + theme(plot.title = element_text(face = "bold"))
ggsave(file.path(out_dir, "Figure_SI_CO_campus_cooling_by_90F_days.png"), p, width = 8, height = 5, dpi = 300, bg = "white")

print(summ)
print(models[grepl("cooling", outcome), .(spec, exposure, est = signif(estimate, 3), se = signif(se, 2), q = signif(q_bh, 2), n)])
