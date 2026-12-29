# Climate hazards and US school districts: companion site
# Reads the precomputed files in data/ (built by R/17_build_app_data.R).

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(leaflet)
  library(plotly)
  library(ggplot2)
  library(DT)
  library(sf)
  library(fst)
  library(data.table)
  library(htmlwidgets)
  library(markdown)
})

# ------------------------------------------------------------
# Data
# ------------------------------------------------------------
dd <- function(f) file.path("data", f)

# The site's main analysis window and the window it is compared with. They must match
# MAIN_YEARS and SENSITIVITY_YEARS in R/00_config.R and a window in R/18_trend_windows.R.
# The text below uses them, so swapping the two lines switches the whole site.
TREND_WINDOW   <- "2010-2023"
COMPARE_WINDOW <- "2013-2022"
win_years <- function(w) as.integer(strsplit(w, "-")[[1]])
MAIN_START <- win_years(TREND_WINDOW)[1]
MAIN_END   <- win_years(TREND_WINDOW)[2]
MAIN_TEXT  <- sprintf("%d to %d", MAIN_START, MAIN_END)
FIN_TEXT   <- sprintf("%d to %d", MAIN_START, min(MAIN_END, 2020L))
# The pipeline calls the cyclone wind measure tropical storm. The site shows it as cyclone-associated strong wind.
cyclone_labels <- function(x) {
  one <- function(v) {
    v[v %in% c("Tropical storm", "Tropical storm or hurricane", "Tropical cyclone / storm")] <- "Cyclone-associated strong wind"
    v[v %in% "Tropical storm days"] <- "Cyclone-associated strong-wind days"
    v <- sub("^Storm (?=only|[+])", "Cyclone wind ", v, perl = TRUE)
    gsub("+ storm", "+ cyclone wind", v, fixed = TRUE)
  }
  if (is.character(x)) return(one(x))
  if (is.factor(x)) { levels(x) <- one(levels(x)); return(x) }
  if (is.data.table(x)) { for (j in names(x)[vapply(x, function(v) is.character(v) || is.factor(v), TRUE)]) set(x, j = j, value = cyclone_labels(x[[j]])); return(x) }
  if (is.list(x)) x[] <- lapply(x, cyclone_labels)
  x
}
read_site <- function(f) cyclone_labels(readRDS(dd(f)))
districts <- readRDS(dd("districts.rds"))
# Every map draws the same district shapes. Sending them with each map took R about ten seconds a map, so the browser gets them once,
# from one file written here when the app starts. Each ring holds its first point and then the steps between points, in 0.00001 degrees.
write_shapes <- function(d, file) {
  p <- as.data.table(st_coordinates(d)); p[, `:=`(x = as.integer(round(X * 1e5)), y = as.integer(round(Y * 1e5)))]
  p[, `:=`(x = c(x[1], diff(x)), y = c(y[1], diff(y))), by = .(L3, L2, L1)]
  p[, xy := paste(x, y, sep = ",")]
  r <- p[, .(r = paste(xy, collapse = ",")), by = .(L3, L2, L1)][, .(s = paste0("[[", paste(r, collapse = "],["), "]]")), by = L3]
  stopifnot(identical(as.integer(r$L3), seq_len(nrow(d))))
  json <- function(v) as.character(jsonlite::toJSON(v))
  writeLines(paste0('{"id":', json(d$join_id), ',"label":', json(as.character(htmltools::htmlEscape(paste0(d$district_name, ", ", d$state)))),
                    ',"shapes":[', paste(r$s, collapse = ","), "]}"), file, useBytes = TRUE)
}
shape_dir <- file.path(tempdir(), "shapes"); dir.create(shape_dir, showWarnings = FALSE)
write_shapes(districts, file.path(shape_dir, "districts.json"))
addResourcePath("shapes", shape_dir)
dy        <- as.data.table(read_fst(dd("district_year.fst")))
trends    <- read_site("trends.rds")
disp      <- read_site("disparities.rds")
fin       <- read_site("finance.rds")
states    <- read_site("states_models.rds")
oz        <- readRDS(dd("ozone.rds"))
has_smoke <- file.exists(dd("smoke.rds"))
if (has_smoke) smk <- readRDS(dd("smoke.rds"))
sm_black <- function(r, m = c("Smoke days > 0", "Smoke days > 5 ug/m3", "Annual mean smoke PM2.5")) smk$allocation[term == "race_black" & startsWith(rule, r)][match(m, measure), estimate]
has_pm25 <- file.exists(dd("pm25.rds"))
if (has_pm25) pmk <- readRDS(dd("pm25.rds"))
dict      <- fread(dd("data_dictionary.csv"))[, lapply(.SD, function(v) if (is.character(v)) sub("[(]the earlier [a-z]+ is on", "(the original 2006 to 2020 release is on", v) else v)]
# District-level facility maps appear only when their data file is present (see R/17_build_app_data.R).
has_state_maps <- file.exists(dd("states_maps.rds"))
if (has_state_maps) {
  sm <- readRDS(dd("states_maps.rds"))
  for (s in names(states)) states[[s]] <- c(states[[s]], sm[[s]])
}
# Scores and absence page (outcomes_page.R, data from R/20_build_outcomes_app_data.R)
source("outcomes_page.R", local = TRUE)
# EPA standards page (validation_page.R, data from R/22_build_validation_app_data.R)
source("validation_page.R", local = TRUE)

result_tables <- list(
  "Trends: national averages by year" = function() trends$national,
  "Trends: averages by census region" = function() trends$region,
  "Trends: averages by type of place" = function() trends$urbanicity,
  "Trends: yearly change per hazard, by year window" = function() trends$windows,
  "Trends: how often hazards coincide compared with chance" = function() rbind(trends$obs_exp, trends$obs_exp_pairs, fill = TRUE),
  "Overlapping hazards: observed and expected, across the year and within months" = function() read_site("overlap.rds")$seasonal,
  "Overlapping hazards: pairs, across the year and within months" = function() read_site("overlap.rds")$seasonal_pairs,
  "Overlapping hazards: regions, across the year and within months" = function() read_site("overlap.rds")$seasonal_region,
  "School calendar: average hazard days in each window" = function() read_site("overlap.rds")$window_means,
  "School calendar: average hazard days in each window, by year" = function() read_site("overlap.rds")$window_by_year,
  "School calendar: trends in each window" = function() read_site("overlap.rds")$window_trends,
  "School calendar: disparities in each window" = function() read_site("overlap.rds")$window_race,
  "School calendar: co-occurrence in each window" = function() read_site("overlap.rds")$window_ratio,
  "Disparities: widening under three specifications" = function() read_site("overlap.rds")$widening,
  "Disparities: main and within-county estimates" = function() read_site("overlap.rds")$geography,
  "Finance: stricter comparisons for days with 2+ and 3+ hazards" = function() read_site("overlap.rds")$finance_checks,
  "Finance: between-district and within-district associations" = function() read_site("overlap.rds")$finance_between_within,
  "Uncertainty: estimates under alternative standard errors" = function() read_site("overlap.rds")$inference_checks,
  "Uncertainty: national trends under alternative standard errors" = function() read_site("overlap.rds")$trend_inference,
  "Disparities: estimates for each model" = function() disp$race,
  "Disparities: robustness checks (county, poverty, size)" = function() disp$robust,
  "Disparities: estimates by region and type of place" = function() disp$strat,
  "Finance: hazards and revenue, all districts" = function() fin$national,
  "Finance: hazards and revenue by region and type of place" = function() fin$strat,
  "Finance: race interactions" = function() fin$race,
  "Funding adequacy: hazards and the funding gap" = function() fin$dcd,
  "Funding adequacy: race interactions" = function() fin$dcd_race,
  "Finance explorer: median revenue by exposure group" = function() fin$explorer,
  "Ozone data: national averages under each measure" = function() oz$yearly,
  "Ozone data: agreement with EPA monitors" = function() oz$monitor,
  "Ozone data: key estimates under each measure" = function() oz$coefs,
  "Smoke data: national averages under each product" = function() if (has_smoke) smk$yearly else data.table(),
  "Smoke data: agreement with station smoke estimates, 2020" = function() if (has_smoke) smk$station else data.table(),
  "Smoke data: agreement with Childs et al." = function() if (has_smoke) smk$agreement else data.table(),
  "Smoke data: key estimates under each product" = function() if (has_smoke) smk$coefs else data.table(),
  "Smoke data: Childs et al. by centroid cell, area-weighted mean and highest cell" = function() if (has_smoke) smk$allocation else data.table(),
  "PM₂.₅ data: national averages under each product" = function() if (has_pm25) pmk$yearly else data.table(),
  "PM₂.₅ data: agreement with EPA monitors" = function() if (has_pm25) pmk$monitor else data.table(),
  "PM₂.₅ data: agreement between products" = function() if (has_pm25) pmk$agreement else data.table(),
  "PM₂.₅ data: district average against highest cell" = function() if (has_pm25) pmk$mean_vs_max else data.table(),
  "PM₂.₅ data: key estimates under each measure" = function() if (has_pm25) pmk$coefs else data.table(),
  "State case study: Colorado facility models" = function() states$CO$models,
  "State case study: Colorado HVAC models" = function() states$CO$hvac_models,
  "State case study: Colorado HVAC by exposure group" = function() states$CO$hvac_quartiles,
  "State case study: Colorado campuses without central cooling, by group" = function() states$CO$hvac_systems
)
result_tables <- c(result_tables, oc_result_tables, va_result_tables)

hazard_labels <- c(
  heat = "Extreme heat days",
  smoke = "Days with detectable wildfire smoke",
  ozone = "High ozone days (8-hour ozone ≥ 70 ppb)",
  burn = "Wildfire burn days",
  storm = "Cyclone-associated strong-wind days",
  at2 = "Days with 2+ hazards",
  at3 = "Days with 3+ hazards",
  composite = "Composite hazard-days (sum of the five)"
)
hazard_choices <- setNames(names(hazard_labels), hazard_labels)

# What counts as a hazard day, shown beside the map for the selected hazard
hazard_defs <- list(
  heat = c("What counts as an extreme heat day?",
           "A day when the district's average maximum temperature reached at least 90°F and was among the hottest 5% of days during the May to September 2010-2014 reference period. This definition accounts for differences in local climate."),
  smoke = c("What counts as a day with detectable wildfire smoke?",
            "A day when the estimated wildfire contribution to outdoor PM₂.₅ at the district's location was above zero. Even very low concentrations count, so a smoke day does not necessarily mean unhealthy air quality."),
  ozone = c("What counts as a high ozone day?",
            "A day when the district's average maximum daily eight-hour ozone concentration reached at least 70 ppb, the level of the current national air quality standard."),
  burn = c("What counts as a wildfire burn day?",
           "A day when part of the district lay inside the burn zone of an active wildfire."),
  storm = c("What counts as a cyclone-associated strong-wind day?",
            "A date when modelled winds of at least 18 m/s (about 40 mph) reached some part of the district at an hourly time point and the storm's own recorded maximum wind was also at least 18 m/s in the same hour. This threshold is slightly above the official tropical storm threshold of 34 knots (about 17.5 m/s). We include track points whether or not the storm was classed as tropical at the time. An hourly time point does not show that the wind lasted an hour, and wind in part of a district does not mean that every school was exposed. The measure misses flooding and power outages from cyclones whose winds in the district stayed below the threshold, and all storms that are not in the cyclone track records, such as thunderstorms. The wind model gives no winds beyond 2.5 degrees from the storm's eye (about 280 km from north to south), so we can miss strong winds farther out. Dates follow each district's own local clock time, including daylight saving time."),
  at2 = c("What counts as a day with two or more hazards?",
          "A day when at least two of the five hazards occurred in the district on the same day. Most of these days pair wildfire smoke with extreme heat or high ozone."),
  at3 = c("What counts as a day with three or more hazards?",
          "A day when at least three of the five hazards occurred in the district on the same day. These days are rare, and districts in the West experience them most often."),
  composite = c("What are composite hazard days?",
                "The sum of a district's days for each of the five hazards, so a day with two hazards counts twice.")
)

# Labels used in the result tables
model_hazard <- c(heat = "Heat", ozone = "Ozone >=70 ppb", smoke = "Smoke >0 ug/m3",
                  storm = "Cyclone-associated strong wind", burn = "Wildfire burn",
                  at2 = "At least 2 hazards", at3 = "At least 3 hazards")
model_hazard_choices <- setNames(names(model_hazard), hazard_labels[names(model_hazard)])
race_labels <- c(hispanic = "Hispanic", black = "Black", asian = "Asian", aian = "American Indian / Alaska Native")
race_label_names <- c(hispanic = "Hispanic", black = "Black", asian = "Asian", ai_an = "American Indian / Alaska Native",
                      aian = "American Indian / Alaska Native", white = "White")
nice_race <- function(x) ifelse(x %in% names(race_label_names), race_label_names[x], x)

avg_years <- MAIN_START:MAIN_END
dy_avg <- dy[year %in% avg_years, lapply(.SD, mean, na.rm = TRUE), by = join_id, .SDcols = names(hazard_labels)]
dy_avg[, year := 0L]
map_values <- rbind(dy[, c("join_id", "year", names(hazard_labels)), with = FALSE], dy_avg, use.names = TRUE)
setkey(map_values, year)

district_meta <- dy[order(-year), .(district_name = district_name[1], state = state[1], region = region[1],
                                    urbanicity = urbanicity[1], enrollment = enrollment[1]), by = join_id]
search_choices <- setNames(district_meta$join_id, paste0(district_meta$district_name, ", ", district_meta$state))

# Map color scales, computed once per hazard and year and shared by every visitor
map_pal_cache <- new.env()
map_pal_for <- function(hazard, yr_sel, win = "calendar") {
  key <- paste(hazard, yr_sel, win)
  if (is.null(map_pal_cache[[key]])) {
    v <- mv_for(win)[J(as.integer(yr_sel)), get(hazard)]
    pos <- v[is.finite(v) & v > 0]
    br <- unique(c(0, quantile(pos, c(0.2, 0.4, 0.6, 0.8, 0.95), na.rm = TRUE), max(v, na.rm = TRUE)))
    if (length(br) < 3) br <- c(0, 0.5, max(1, max(v, na.rm = TRUE)))
    map_pal_cache[[key]] <- colorBin("YlOrRd", domain = c(0, max(br)), bins = br, na.color = "#eeeeee", right = TRUE)
  }
  map_pal_cache[[key]]
}

# Ozone page: district values with an all-years average (year 0), built once
oz_cols <- c(liu = "#1f5f8b", liumax = "#7fb3d5", wang = "#d95f02")
oz_names <- c(liu = "Liu et al., district average", liumax = "Liu et al., highest cell", wang = "Wang et al., district average")
oz_avg <- oz$district_year[, lapply(.SD, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)), by = join_id, .SDcols = c("liu", "liumax", "wang")]
oz_avg[, year := 0L]
oz_vals <- rbind(oz$district_year, oz_avg, use.names = TRUE)
setkey(oz_vals, year)
oz_pal_for <- function(products, yr_sel) {
  v <- unlist(oz_vals[J(as.integer(yr_sel)), unique(products), with = FALSE])
  br <- unique(c(0, 0.5, 1, 2, 5, 10, 20, max(20.1, max(v, na.rm = TRUE))))
  colorBin("YlOrRd", domain = c(0, max(br)), bins = br, na.color = "#eeeeee", right = FALSE)
}
oz_scatter_data <- merge(oz$district_year[year %in% 2013:2022, .(liu = mean(liu), wang = mean(wang)), by = join_id][is.finite(liu) & is.finite(wang)],
                         district_meta[, .(join_id, district_name, state)], by = "join_id")

# Smoke page: district values with an all-years average (year 0), built once
sm_names <- c(childs = "Childs et al. (main)", hu_gfed = "Hu et al., GFED", hu_qfed = "Hu et al., QFED",
              wilkins = "Wilkins and Connolly, CMAQ")
sm_cols <- c(childs = "#1f5f8b", hu_gfed = "#d95f02", hu_qfed = "#e6ab02", wilkins = "#1b9e77", hms = "#7570b3")
sm_metrics <- c("Smoke days above 5 µg/m³" = "days_smoke_gt5", "Annual mean smoke PM₂.₅ (µg/m³)" = "mean_smoke_pm")
if (has_smoke) {
  sm_value_cols <- grep("^(days_smoke_gt5|mean_smoke_pm)_", names(smk$district_year), value = TRUE)
  sm_avg <- smk$district_year[, lapply(.SD, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)), by = join_id, .SDcols = sm_value_cols]
  sm_avg[, year := 0L]
  sm_vals <- rbind(smk$district_year[, c("join_id", "year", sm_value_cols), with = FALSE], sm_avg, use.names = TRUE)
  setkey(sm_vals, year)
  sm_scatter_data <- merge(smk$district_year[year %in% 2010:2023, .(childs = mean(mean_smoke_pm_childs, na.rm = TRUE),
                                                                    hu = mean(mean_smoke_pm_hu_gfed, na.rm = TRUE)), by = join_id][is.finite(childs) & is.finite(hu)],
                           district_meta[, .(join_id, district_name, state)], by = "join_id")
}
sm_pal_for <- function(cols, yr_sel, metric) {
  v <- unlist(sm_vals[J(as.integer(yr_sel)), unique(cols), with = FALSE])
  br <- if (metric == "days_smoke_gt5") unique(c(0, 1, 2, 5, 10, 20, 40, max(40.1, max(v, na.rm = TRUE))))
        else unique(c(0, 0.25, 0.5, 1, 2, 4, 8, max(8.1, max(v, na.rm = TRUE))))
  colorBin("YlOrRd", domain = c(0, max(br)), bins = br, na.color = "#eeeeee", right = FALSE)
}

# PM2.5 page
pm_names <- c(ushighpm25 = "USHighPM2.5 (main)", globalhighpm25 = "GlobalHighPM2.5")
# A measure is a product with a district value: the area-weighted average or the highest cell, as on the ozone page
pm_measures <- c(ushighpm25 = "USHighPM2.5, district average (main)", ushighpm25max = "USHighPM2.5, highest cell",
                 globalhighpm25 = "GlobalHighPM2.5, district average", globalhighpm25max = "GlobalHighPM2.5, highest cell")
pm_cols <- c(ushighpm25 = "#1f5f8b", ushighpm25max = "#7fb2d5", globalhighpm25 = "#d95f02", globalhighpm25max = "#f4a582")
pm_metrics <- c("Days above 35 µg/m³ (EPA 24-hour standard)" = "days_pm25_gt35", "Days above 15 µg/m³ (WHO 24-hour guideline)" = "days_pm25_gt15")
pm_col <- function(measure, metric) paste0(metric, ifelse(grepl("max$", measure), "_max", ""), "_", sub("max$", "", measure))
if (has_pm25) {
  pm_names <- pm_names[names(pm_names) %in% pmk$yearly$product]
  pm_measures <- pm_measures[sub("max$", "", names(pm_measures)) %in% names(pm_names)]
  pm_value_cols <- grep("^days_pm25_gt(35|15)", names(pmk$district_year), value = TRUE)
  # district maps only for measures with district values in the data file
  pm_map_measures <- pm_measures[pm_col(names(pm_measures), "days_pm25_gt35") %in% pm_value_cols]
  pm_right_default <- if ("globalhighpm25" %in% names(pm_map_measures)) "globalhighpm25" else names(pm_map_measures)[min(2, length(pm_map_measures))]
  pm_avg <- pmk$district_year[, lapply(.SD, function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)), by = join_id, .SDcols = pm_value_cols]
  pm_avg[, year := 0L]
  pm_vals <- rbind(pmk$district_year[, c("join_id", "year", pm_value_cols), with = FALSE], pm_avg, use.names = TRUE)
  setkey(pm_vals, year)
  pm_ag <- pmk$agreement[product_a == "ushighpm25"]
  pm_ag_txt <- function(b, fmt) { r <- pm_ag[product_b == b]; if (nrow(r)) sprintf(fmt, r$spearman_gt15, r$spearman_gt35, r$pearson_annual_mean) else "" }
  pm_agree_text <- paste0(
    pm_ag_txt("globalhighpm25", " Across district-years in 2010-2020, USHighPM2.5 and GlobalHighPM2.5 rank districts with Spearman correlations of %.2f for days above 15 µg/m³ and %.2f for days above 35 µg/m³, and their annual means correlate at %.2f."))
  pm_mon <- pmk$monitor[window == "2010-2020" & scope == "CONUS"]
  pm_r_text <- paste(pm_mon[, sprintf("%s %.2f", pm_names[product], r)], collapse = ", ")
}

race_from_term <- function(term) {
  out <- rep(NA_character_, length(term))
  for (r in names(race_labels)) out[grepl(paste0("race_", r), term)] <- r
  out
}

# Half-width of a 95% interval. Standard errors are clustered by state, so it uses the t distribution with clusters - 1 degrees of freedom.
ci_half <- function(se, clusters) qt(0.975, clusters - 1) * se
sig_label <- function(q) fifelse(!is.na(q) & q < 0.05, "Holds after correcting for multiple tests", "Does not hold after correction")

theme_site <- bs_theme(
  version = 5, bootswatch = "flatly", primary = "#1f5f8b",
  base_font = font_google("Source Sans 3"), heading_font = font_google("Source Sans 3")
)

# Display units for labels that come from the results tables
nice_units <- function(x) gsub("ug/m3", "µg/m³", gsub("(?<![A-Za-z])PM2\\.5", "PM₂.₅", x, perl = TRUE))
note <- function(...) div(class = "text-muted small mb-2", ...)
summary_box <- function(...) div(class = "px-3 py-2 mb-2 border rounded bg-light", style = "font-size: 1.02rem; line-height: 1.45;", p(class = "mb-0", ...))
bh_note <- note("Because we run many tests at once, we adjust each p-value with the Benjamini-Hochberg method. A result with an adjusted p-value below 0.05 holds up after that correction.")

# Leaflet draws a map only while its page is showing. If a visitor leaves before the map arrives, nothing draws it when they come
# back, and recoloring it would fail. This draws the map on their return, then runs the latest change that was waiting for it.
# Used inside onRender(), where `map` and `el` exist.
WHEN_DRAWN <- "var waiting = {};
  var whenDrawn = function(key, run) { if (map.leafletr.hasRendered) run(); else waiting[key] = run; };
  if (!map.leafletr.hasRendered) { var timer = setInterval(function() {
    if (!el.isConnected || $(el).data('leaflet-map') !== map) { clearInterval(timer); return; }
    if (!map.leafletr.hasRendered && el.offsetWidth > 0 && el.offsetHeight > 0) HTMLWidgets.find('#' + el.id).resize(el.offsetWidth, el.offsetHeight);
    if (map.leafletr.hasRendered) { clearInterval(timer); Object.keys(waiting).forEach(function(k) { waiting[k](); }); waiting = {}; } }, 200); }"

# Loads the shapes on first use and shares them between the maps of a page
SHAPES_JS <- "window.districtShapes = function() {
  if (!window.districtShapesLoading) window.districtShapesLoading = fetch('shapes/districts.json').then(function(r) {
    if (!r.ok) throw new Error('District shapes did not load: ' + r.status); return r.json(); }).then(function(s) {
    s.shapes = s.shapes.map(function(rings) { return [rings.map(function(q) {
      var lng = [], lat = [], x = 0, y = 0;
      for (var i = 0; i < q.length; i += 2) { x += q[i]; y += q[i + 1]; lng.push(x / 1e5); lat.push(y / 1e5); }
      return {lng: lng, lat: lat}; })]; });
    return s; }).catch(function(e) { window.districtShapesLoading = null; throw e; });
  return window.districtShapesLoading; };"
# Draws all districts as addPolygons() would, with one fill color per district in the order of `districts`. `js` is code for the
# map's own message handlers, and `ready` names the input that tells the server that the districts are drawn.
add_districts <- function(map, cols, ..., js = "", ready = NULL) {
  a <- addPolygons(leaflet(districts[1, ]), fillColor = cols, ...)$x$calls[[1]]$args
  onRender(map, paste0("function(el, x, d) { var map = this; ", WHEN_DRAWN, js, "
    districtShapes().then(function(s) { whenDrawn('districts', function() {
      LeafletWidget.methods.addPolygons.call(map, s.shapes, s.id, null, d.options, null, null, s.label, d.label, d.highlight);
      ", if (!is.null(ready)) sprintf("Shiny.setInputValue('%s', Date.now());", ready), " }); }); }"),
    data = list(options = a[[4]], label = a[[8]], highlight = a[[9]]))
}
restyle_js <- function(handler) sprintf("
    Shiny.addCustomMessageHandler('%s', function(msg) { whenDrawn('restyle', function() {
      for (var i = 0; i < msg.ids.length; i++) { var l = map.layerManager.getLayer('shape', msg.ids[i]); if (l) l.setStyle({fillColor: msg.colors[i]}); } }); });", handler)

# Page layout helpers: a finding-led headline with a short introduction, question-led section
# headings, and a visible caveat box.
page_intro <- function(title, ..., label = NULL) {
  div(class = "page-intro",
      if (!is.null(label)) span(class = "badge text-bg-warning mb-2", label),
      h2(class = "page-title", title),
      div(class = "page-lede", ...))
}
section_head <- function(title, ...) div(class = "section-head", h4(title), if (length(list(...))) p(class = "text-muted mb-2", ...))
caveat_box <- function(...) div(class = "caveat-box", ...)
smoke_note <- "Smoke days include any estimated wildfire contribution to outdoor PM₂.₅, even at low concentrations. They do not necessarily indicate unhealthy air quality."
# Context from the seasonal and smoke analyses (output/revision/seasonal_coexposure/seasonal_obs_vs_expected.csv and
# output/revision/smoke_vs_pm25/smoke_vs_pm25_2010_2020.csv, built by R/15f and R/15i)
season_note <- "Much of this overlap reflects hazards sharing the same season."
smoke_trend_note <- "Much of the rise in smoke came after 2020. From 2010 to 2020, smoke days rose by about 1 day a year. All smoke estimates come from version 2.0 beta of the Childs et al. (2025) data. The same version covers every year from 2006 to 2023, so a change of version does not explain the rise."
calendar_note <- "Hazard days count every calendar day of the year, including summers, weekends and holidays, not only days when students were in school."

site_css <- "
.page-intro { max-width: 62rem; margin: 0.25rem 0 1rem 0; }
.page-title { font-size: 1.6rem; font-weight: 600; margin-bottom: 0.5rem; color: #1b3a52; }
.page-lede p { font-size: 1.05rem; line-height: 1.5; margin-bottom: 0.5rem; }
.section-head { margin: 1.5rem 0 0.5rem 0; border-bottom: 2px solid #dbe5ee; }
.section-head h4 { font-size: 1.25rem; font-weight: 600; color: #1f5f8b; margin-bottom: 0.3rem; }
.caveat-box { border-left: 4px solid #d95f02; background: #fdf3ec; padding: 0.6rem 0.9rem; margin: 0.5rem 0 1rem 0; font-size: 0.98rem; max-width: 62rem; }
.hero-subtitle { font-size: 1.15rem; color: #555; font-style: italic; margin-bottom: 1.2rem; }
.hero-question { font-size: 1.75rem; font-weight: 600; color: #1b3a52; line-height: 1.25; margin-bottom: 0.75rem; }
.stat-card { border: 1px solid #dbe5ee; border-radius: 0.5rem; padding: 1rem 1.1rem; background: #f6f9fc; height: 100%; }
.stat-value { font-size: 2.3rem; font-weight: 700; color: #1f5f8b; line-height: 1.1; }
.stat-label { font-size: 0.98rem; color: #333; margin-top: 0.3rem; }
.finding-card { border-left: 4px solid #1f5f8b; padding: 0.4rem 0.9rem; height: 100%; }
.finding-card h5 { font-size: 1.08rem; font-weight: 600; margin-bottom: 0.3rem; }
.finding-card p { margin-bottom: 0.3rem; }
.navbar-brand { font-weight: 600; font-size: 0.95rem; white-space: normal; max-width: 14rem; line-height: 1.2; }
.navbar .navbar-brand { display: inline-block; width: 13rem; max-width: 13rem !important; white-space: normal !important; font-size: 0.92rem; flex-shrink: 0; }
.navbar .nav-link { white-space: nowrap; }
.navbar .nav-link { font-size: 0.92rem; padding-left: 0.45rem !important; padding-right: 0.45rem !important; }
"

# Headline numbers, read from the app data so the text follows the results
ov_n_districts <- uniqueN(dy$join_id)
ov_smoke_slope <- trends$windows[grepl("^Wildfire smoke", hazard) & startsWith(window, TREND_WINDOW), slope_days_per_year][1]
tr_main <- function(h, v) trends$windows[startsWith(hazard, h) & startsWith(window, TREND_WINDOW)][[v]][1]
ov_smoke_start <- trends$national[hazard == "smoke" & year == MAIN_START, mean_days]
ov_smoke_end   <- trends$national[hazard == "smoke" & year == MAIN_END, mean_days]
ov_ratio2 <- trends$obs_exp[scope == paste("CONUS", TREND_WINDOW), ratio_2plus]
ov_ratio3 <- trends$obs_exp[scope == paste("CONUS", TREND_WINDOW), ratio_3plus]
ov_co_nocool <- if (!is.null(states$CO$hvac_systems)) states$CO$hvac_systems[grouping == "All campuses", pct_no_cooling][1] else NA_real_
ov_fin <- fin$national[hazard_label == "At least 3 hazards"]
ov_fin_val <- function(o) ov_fin[outcome == o, estimate][1]
# Overlapping hazards, the school calendar, and the disparity and finance checks (R/21_build_overlap_app_data.R)
ovl <- read_site("overlap.rds")
has_sep_may_map <- !is.null(ovl$district_sep_may)
# September to May district counts for the map, in the same columns as map_values
map_values_win <- list(calendar = map_values)
if (has_sep_may_map) {
  sm <- copy(ovl$district_sep_may)
  sm[, join_id := as.character(join_id)]
  sm <- sm[, .(join_id, year = as.integer(year), heat = days_heat, smoke = days_smoke, ozone = days_ozone,
               burn = days_burn, storm = days_tc, at2 = days_2plus, at3 = days_3plus)]
  sm[, composite := heat + smoke + ozone + burn + storm]
  sm_avg <- sm[year %in% avg_years, lapply(.SD, mean, na.rm = TRUE), by = join_id, .SDcols = names(hazard_labels)]
  sm_avg[, year := 0L]
  map_values_win$sep_may <- rbind(sm[, c("join_id", "year", names(hazard_labels)), with = FALSE], sm_avg, use.names = TRUE)
  setkey(map_values_win$sep_may, year)
  rm(sm, sm_avg)
}
mv_for <- function(win) map_values_win[[if (!is.null(win) && win %in% names(map_values_win)) win else "calendar"]]
cal_windows <- c(calendar = "Calendar year", aug_jun = "August to June", sep_may = "September to May")
wm <- ovl$window_means
win_kept <- function(col, w = "sep_may") wm[window == w][[col]] / wm[window == "calendar"][[col]]
wr <- ovl$window_ratio
ratio_m2 <- wr[window == "calendar", ratio_2plus_month]
ratio_m3 <- wr[window == "calendar", ratio_3plus_month]
ratio_sm_m2 <- wr[window == "sep_may", ratio_2plus_month]
pair_month <- function(pr) ovl$seasonal_pairs[pair == pr, ratio_month]
race_win <- function(outcome_, term_, w) ovl$window_race[outcome == outcome_ & term == term_ & window == w, estimate_per10]
race_kept_w <- function(outcome_, term_, w) race_win(outcome_, term_, w) / race_win(outcome_, term_, "calendar")
race_kept <- function(outcome_, term_) race_win(outcome_, term_, "sep_may") / race_win(outcome_, term_, "calendar")
wid <- function(outcome_, race_, sp = "State-by-year FE + log density") ovl$widening[outcome == outcome_ & race == race_ & spec == sp, estimate_per10]
WID_STATE <- "State FE + log density"   # both models control for log density
wid_drop <- function(outcome_, race_) 1 - wid(outcome_, race_) / wid(outcome_, race_, WID_STATE)
geo <- function(outcome_, race_, m) ovl$geography[outcome == outcome_ & race == race_ & grepl(m, model), estimate_per10]
fin_chk <- function(sp, o) ovl$finance_checks[spec == sp & outcome == o & hazard == "primary_days_atleast_3_hazards"]
# Between-district (district average) and within-district (yearly deviation) finance estimates, days with 3+ hazards
fin_bw <- function(o, part = c("between", "within"), model_ = "mundlak") {
  part <- match.arg(part)
  ovl$finance_between_within[model == model_ & outcome == o & hazard == "primary_days_atleast_3_hazards" & startsWith(term, part)]
}
# The within-district association when districts are compared within the same state and year, if the results have it
fin_within_sy <- function(o) { d <- ovl$finance_between_within[outcome == o & hazard == "primary_days_atleast_3_hazards" & startsWith(term, "within") & grepl("state_year", model)]; if (nrow(d) == 1) sprintf(", but the estimate falls to $%.0f (p = %.2f) when we compare districts within the same state and year", d$estimate, d$p) else "" }
# Districts and students averaging at least 20 smoke days from September to May (same rule as R/15u_planning_numbers.R)
pn <- if (has_sep_may_map) {
  a <- ovl$district_sep_may[, .(smoke = mean(days_smoke, na.rm = TRUE)), by = .(join_id = as.character(join_id))]
  e <- dy[year %in% 2019:2023, .(students = mean(enrollment, na.rm = TRUE)), by = .(join_id = as.character(join_id))]
  merge(a, e[is.finite(students) & students > 0], by = "join_id")[is.finite(smoke)]
}
pn_text <- if (is.null(pn)) "" else pn[, sprintf(" Averaged over %d to %d, districts that enroll %.1f million students (%.0f%%) had at least 20 smoke days a year from September to May, although most of those days carried low concentrations.",
                                                  MAIN_START, MAIN_END, sum(students[smoke >= 20]) / 1e6, 100 * sum(students[smoke >= 20]) / sum(students))]
# National share of students in districts averaging 10+ days of smoke above 5 ug/m3 from September to May
# (R/15u via R/21, national figures only). Shown ahead of the any-smoke figure above.
pn_get <- function(m, thr) { d <- ovl$planning_thresholds; if (is.null(d)) return(NULL); d[measure == m & period == TREND_WINDOW & window == "sep_may" & threshold == thr] }
pn5 <- pn_get("smoke_gt5", 10)
pn_txt <- if (!is.null(pn5) && nrow(pn5)) sprintf("Averaged over %d to %d, from September to May, %.0f%% of students (%.1f million) attended districts that averaged 10 or more days a year with smoke above 5 µg/m³.", MAIN_START, MAIN_END, pn5$pct_students, pn5$students / 1e6) else ""
fmt_q <- function(q, digits = 2) if (q < 0.001) "below 0.001" else sprintf("%.*f", digits, q)
fin_csy <- function(o) ovl$finance_between_within[model == "county_state_year" & outcome == o & hazard == "primary_days_atleast_3_hazards"]

# ------------------------------------------------------------
# UI
# ------------------------------------------------------------
ui <- page_navbar(
  id = "main_nav",
  title = "Environmental Hazard Exposure, School Investment, and Cooling Infrastructure in U.S. School Districts",
  window_title = "Environmental Hazard Exposure, School Investment, and Cooling Infrastructure in U.S. School Districts",
  theme = theme_site,
  header = tagList(useBusyIndicators(spinners = TRUE, pulse = TRUE), tags$head(tags$style(HTML(site_css)), tags$script(HTML(SHAPES_JS)))),
  fillable = "explore",

  nav_panel(
    "Overview", value = "overview",
    div(class = "container-fluid", style = "max-width: 1250px;",
      div(class = "page-intro",
        div(class = "hero-question mt-3", "Wildfire smoke is the most common climate hazard in U.S. school districts, and districts serving more Hispanic students face more extreme heat."),
        div(class = "page-lede",
          p(sprintf("We tracked extreme heat, wildfire smoke, high ozone, wildfires and strong cyclone winds across %s U.S. public school districts from %d to %d.",
                    format(ov_n_districts, big.mark = ","), MAIN_START, MAIN_END)),
          p(sprintf("The average district had %.0f days a year with detectable wildfire smoke, and smoke was the only hazard whose national increase held under every uncertainty check. Most of that increase came after 2020. Hazards overlapped most in the West and in summer. Districts serving more Hispanic students had more extreme heat days and, less certainly, more multi-hazard days than other districts in their state.", wm[window == "calendar", days_smoke])),
          p("Most of the heat gap fell in summer, while smoke extended into the school year. Relative to average exposure, the heat gap changed much less. Most disparities were much smaller among districts within the same county, and these patterns point to regional planning for school climate adaptation. Our estimates also depend on when exposure is counted, where districts are compared and how gaps are expressed."),
          p("Explore your district's exposure and see how climate hazards relate to school funding, building conditions and educational outcomes."))
      ),
      layout_column_wrap(
        width = 1/4, fill = FALSE, class = "mb-2",
        div(class = "stat-card", div(class = "stat-value", format(ov_n_districts, big.mark = ",")),
            div(class = "stat-label", "Public school districts studied")),
        div(class = "stat-card", div(class = "stat-value", sprintf("%.0f", wm[window == "calendar", days_smoke])),
            div(class = "stat-label", "Days a year with detectable wildfire smoke in the average district")),
        div(class = "stat-card", div(class = "stat-value", sprintf("%.0f%%", 100 * win_kept("days_smoke"))),
            div(class = "stat-label", "Of wildfire smoke days occurred between September and May")),
        div(class = "stat-card", div(class = "stat-value", sprintf("%.0f%%", 100 * (1 - win_kept("days_2plus")))),
            div(class = "stat-label", "Of multi-hazard days occurred in summer (June, July and August)"))
      ),
      note("Multi-hazard days are days with two or more hazards. September to May covers the months when most schools are in session. Elsewhere on this site, hazard days count every calendar day unless a page says otherwise."),
      card(
        card_header("Find your school district"),
        layout_columns(
          col_widths = c(4, 8),
          div(
            selectizeInput("ov_search", NULL, choices = NULL, width = "100%",
                           options = list(placeholder = "Type a school district name")),
            p(class = "small", "Choose a district to see its full record of extreme heat, wildfire smoke, high ozone, wildfires and strong cyclone winds on the Explore your district page."),
            p(class = "small text-muted", sprintf("The map shows the average number of days a year with two or more hazards, %s. Click any district to open its record.", MAIN_TEXT)),
            actionButton("ov_open_map", "Open the full map", class = "btn-primary btn-sm")
          ),
          leafletOutput("ov_map", height = "430px")
        )
      ),
      h3(class = "mt-4 mb-3", style = "font-size: 1.4rem; font-weight: 600;", "Key findings"),
      layout_column_wrap(
        width = 1/2, fill = FALSE,
        div(class = "finding-card",
            h5("Wildfire smoke was the most common hazard and showed the clearest increase."),
            p(sprintf("The average district experienced %.0f days with detectable wildfire smoke in %d and %.0f in %d.", ov_smoke_start, MAIN_START, ov_smoke_end, MAIN_END)),
            p(paste0(pn_txt, pn_text)),
            p(class = "small text-muted", "Much of the rise came after 2020. All smoke estimates come from version 2.0 beta of the Childs et al. (2025) data. The same version covers every year from 2006 to 2023, so a change of version does not explain the rise. ", smoke_note),
            actionLink("go_trends", "See how hazards changed over time")),
        div(class = "finding-card",
            h5("Hazards overlapped most in the West and in summer."),
            p(sprintf("%.0f%% of days with two or more hazards fell in June, July or August. These days occurred %.1f times as often as expected if hazards fell on random days of the year, but only %.1f times as often as random days in the same month would predict, so much of the overlap reflects shared seasons.", 100 * (1 - win_kept("days_2plus")), ov_ratio2, ratio_m2)),
            actionLink("go_overlap", "See which hazards occur together")),
        div(class = "finding-card",
            h5("Districts serving more Hispanic students had more extreme heat."),
            p("They also had more days with multiple hazards, but only the heat disparity stays clear under every method we used to estimate uncertainty. Districts serving more Black students had more wildfire smoke, an estimate we read as suggestive. Both the heat and the smoke disparity shrink when we compare districts within the same county."),
            actionLink("go_exposed", "See who is most exposed")),
        div(class = "finding-card",
            h5("Most of the heat gap fell in summer, while smoke extended into the school year."),
            p(sprintf("The Hispanic heat disparity was %.0f%% smaller when we counted August to June and %.0f%% smaller when we counted September to May. Relative to average exposure, it varied considerably less and did not differ significantly from the calendar year. About %.0f%% of the Black wildfire smoke disparity fell from September to May, although that estimate is uncertain.",
                      100 * (1 - race_kept_w("Heat", "race_hispanic", "aug_jun")), 100 * (1 - race_kept("Heat", "race_hispanic")), 100 * race_kept("Smoke >0 ug/m3", "race_black"))),
            actionLink("go_calendar", "See the school calendar results")),
        div(class = "finding-card",
            h5("Exposure varied mainly between counties."),
            p(sprintf("Most disparities shrank when we compared districts within the same county. The Hispanic heat disparity fell from %.2f to %.3f days a year per 10 percentage points, and the Black smoke disparity from %.2f to %.3f. These patterns point to regional planning for school climate adaptation, since the largest differences lie between places rather than between neighboring districts.",
                      geo("Heat", "Hispanic", "Main"), geo("Heat", "Hispanic", "Within county"), geo("Smoke >0 ug/m3", "Black", "Main"), geo("Smoke >0 ug/m3", "Black", "Within county"))),
            actionLink("go_exposed2", "See how disparities change within counties"))
      ),
      div(class = "mb-4")
    )
  ),

  nav_panel(
    "Explore your district", value = "explore",
    page_intro("Explore climate hazards in your school district",
      p(sprintf("Search for a school district or select one on the map to see how often it experienced extreme heat, wildfire smoke, high ozone, wildfires and strong cyclone winds between %d and %d. Select a year to explore individual events or view the annual average across the study period.", MAIN_START, MAIN_END)),
      if (has_sep_may_map) p("Choose September to May to count only the months when school is usually in session.")),
    layout_sidebar(
      sidebar = sidebar(
        width = 340,
        selectInput("map_hazard", "Hazard", hazard_choices),
        selectInput("map_year", "Year", c(setNames(0, paste(TREND_WINDOW, "average")), setNames(2023:2010, 2023:2010))),
        if (has_sep_may_map) radioButtons("map_window", "Days counted",
                                          c("Every day of the year" = "calendar", "September to May only" = "sep_may"), inline = TRUE),
        selectizeInput("map_search", "Find a district", choices = NULL,
                       options = list(placeholder = "Type a district name")),
        uiOutput("map_definition"),
        uiOutput("district_card"),
        plotlyOutput("district_ts", height = "260px"),
        accordion(
          open = FALSE,
          accordion_panel(
            "How we measured each hazard",
            p(class = "small", "Extreme heat uses daily maximum temperature from PRISM at 800 m resolution, averaged over the district's boundary and weighted by the share of each grid cell inside it. PRISM dates each file by the morning on which its day ends (12:00 UTC), so we assigned each daily maximum to the day before the file's date, when the afternoon high occurred. Each district's threshold is the 95th percentile of its own May to September daily maximum temperatures from 2010 to 2014, with a floor of 90°F. Because that reference period includes the very hot summers of 2011 and 2012, later years show fewer heat days than a cooler baseline would give."),
            p(class = "small", "High ozone uses the daily estimates of Liu et al. (2026) on a grid of about 1 km, averaged over the district. Wildfire smoke uses the 10 km estimates of Childs et al. (2025), version 2.0 beta, at the cell containing the district's centroid. Cyclone-associated strong-wind days use IBTrACS storm tracks with wind fields modelled by the StormR package. We count a date when modelled winds of at least 18 m/s (about 40 mph) reached some part of the district at an hourly time point and the storm's own recorded maximum wind was also at least 18 m/s in the same hour. This threshold is slightly above the official tropical storm threshold of 34 knots (about 17.5 m/s). We include track points whether or not the storm was classed as tropical at the time. An hourly time point does not show that the wind lasted an hour, and wind in part of a district does not mean that every school was exposed. The measure misses flooding and power outages from cyclones whose winds in the district stayed below the threshold, and all storms that are not in the cyclone track records, such as thunderstorms. The wind model gives no winds beyond 2.5 degrees from the storm's eye (about 280 km from north to south), so we can miss strong winds farther out. IBTrACS records times in UTC, so we converted them to each district's own local clock time, including daylight saving time, before assigning dates. Wildfire burn days use the burn zones mapped by Wilner et al. (2025)."),
            p(class = "small", "We use each year's NCES school district boundaries, except for burn zones, which we match to each district's most recent boundary. ", calendar_note)
          )
        )
      ),
      card(full_screen = TRUE, leafletOutput("map", height = "100%"))
    )
  ),

  nav_panel(
    "Changes over time", value = "trends",
    page_intro("Wildfire smoke was the most common hazard and the only one that clearly increased",
      p(sprintf("From %d to %d, the average school district experienced nearly seven additional days with detectable wildfire smoke each year. The increase over %d to %d held under every uncertainty check, although from 2010 to 2020 the rise was small, about 1 day a year, and could not be distinguished from year-to-year variation. Most of the rise came in 2021 to 2023. All smoke estimates come from version 2.0 beta of the Childs et al. (2025) data. The same version covers every year from 2006 to 2023, so a change of version does not explain the rise.", MAIN_START, MAIN_END, MAIN_START, MAIN_END)),
      p("Trends in extreme heat were more sensitive to the years included. The study began with two exceptionally hot summers in 2011 and 2012, contributing to a slight decline over the full period. Extreme heat increased when we restricted the analysis to 2013-2022."),
      p(sprintf("Days with two or more hazards show no clear trend from %d to %d. We estimate a rise of %.2f days a year (p = %.3f), which depends on the years included and largely reflects the exceptional conditions in 2023. Among districts whose boundaries barely changed, the estimate falls to %s days a year (p = %s).", MAIN_START, MAIN_END, tr_main("Days with 2+", "slope_days_per_year"), tr_main("Days with 2+", "p_value"), "0.095", "0.20")),
      p(sprintf("Cyclone-associated strong-wind days are rare, at %.2f a year in the average district, and rose by %.3f days a year (p = %.3f). We find no clear rise from September to May (p = %.2f). The rise in wildfire smoke is the only increase that remains clear when we allow for weather shared by districts across the country in the same year.", wm[window == "calendar", days_tc], tr_main("Cyclone-associated strong", "slope_days_per_year"), tr_main("Cyclone-associated strong", "p_value"), ovl$window_trends[window == "sep_may" & outcome == "Cyclone-associated strong wind", p]))),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        selectInput("tr_hazard", "Hazard", hazard_choices),
        radioButtons("tr_metric", "Measure", c("Average days per district" = "mean_days", "Share of districts with at least one day (%)" = "pct_any")),
        uiOutput("tr_definition"),
        note("Averages cover every district in the contiguous US with hazard data in that year. Because the 2010-2014 heat baseline includes the hot summers of 2011 and 2012, later years show fewer heat days than a cooler baseline would give."),
        note(calendar_note)
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("How has the average district's exposure changed?"), plotlyOutput("tr_nat")),
        card(card_header("Does the trend depend on the years included?"),
             plotlyOutput("tr_win", height = "380px"),
             note(sprintf("Each bar shows the average yearly change in a district's hazard days, with a 95%% confidence interval, comparing each district with itself over time. Smoke rises in every study period we examined. Heat days rise from %s but dip slightly from %s, because the longer period starts with the hot years 2011 and 2012. Without 2023, days with two or more hazards show almost no change. Standard errors are clustered by state.", COMPARE_WINDOW, TREND_WINDOW)))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("By census region"), plotlyOutput("tr_reg")),
        card(card_header("By type of place"), plotlyOutput("tr_urb"),
             note("City, suburb, town and rural follow the National Center for Education Statistics locale codes."))
      ),
      card(card_header("Yearly change in hazard days under each study period"),
           DTOutput("tr_fe"),
           downloadLink("dl_page_trends", "Download these results (CSV)"))
    )
  ),

  nav_panel(
    "Overlapping hazards", value = "overlap",
    page_intro("Climate hazards occur together more often than expected",
      p("A school district experiencing extreme heat may also face high ozone or wildfire smoke on the same day. We examined how frequently these hazards coincided and compared those frequencies with what we would expect if each hazard occurred independently."),
      p(sprintf("Districts experienced %.1f times as many days with two or more hazards and approximately %.0f times as many days with three or more hazards as expected if each hazard fell on random days of the year. Most of this clustering reflects hazards sharing the same season. Compared with random days in the same month, the ratios fall to %.1f and %.1f, so some excess co-occurrence remains after accounting for seasonality.",
                ov_ratio2, ov_ratio3, ratio_m2, ratio_m3)),
      p(sprintf("School-year co-exposure is much less frequent in absolute terms but more strongly clustered relative to its expected frequency. Only %.0f%% of days with two or more hazards fell between September and May, yet within those months they occurred %.2f times as often as random days in the same month would predict, compared with %.2f times across the whole year.",
                100 * win_kept("days_2plus"), ratio_sm_m2, ratio_m2))),
    section_head("Which hazards occur together most frequently?"),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Days a year when each pair of hazards occurred together, average district"),
           plotlyOutput("ol_pairs", height = "330px")),
      div(class = "pt-2",
          p(sprintf("Heat and wildfire smoke coincide most often, on about %.1f days a year in the average district. Because smoke days are so common, most days with two or more hazards include smoke.",
                    trends$obs_exp_pairs[pair == "heat + smoke", observed_days])),
          p(sprintf("Heat and high ozone coincide less often, on about %.1f days a year, but %.0f times as often as random days of the year would predict, or about %.1f times once we account for the month.",
                    trends$obs_exp_pairs[pair == "heat + ozone", observed_days], trends$obs_exp_pairs[pair == "heat + ozone", ratio], pair_month("heat + ozone"))),
          note("Cyclone-associated strong winds rarely coincide with the other hazards, so pairs that include them are left out of the chart when they occur on fewer than 0.01 days a year."))
    ),
    section_head("Where are overlapping hazards most common?"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Average days a year with two or more hazards, by census region"),
           plotlyOutput("ol_region", height = "300px"),
           note(sprintf("Labels give how many times as often as random days of the year, and then as random days in the same month, the region's districts experienced two or more hazards on the same day. Within months the ratios range from %.1f to %.1f.",
                        min(ovl$seasonal_region$ratio_2plus_month), max(ovl$seasonal_region$ratio_2plus_month)))),
      card(card_header("Average days a year with two or more hazards, by type of place"),
           plotlyOutput("ol_urban", height = "300px"),
           note(sprintf("Each bar averages the yearly means from %s.", MAIN_TEXT)))
    ),
    div(class = "mb-2", actionButton("ol_open_map", "Map days with two or more hazards in every district", class = "btn-outline-primary btn-sm")),
    section_head("How much more frequently do they coincide than expected?"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Observed compared with expected, across the year and within the same month"),
           plotlyOutput("tr_obsexp", height = "420px"),
           note(paste0("Dark bars compare how often a combination happened from ", MAIN_TEXT, " with how often it would happen if each hazard fell on random days of the year. Light bars compare it with random days in the same month, which removes the shared seasonal pattern. A value of 1 means no more often than expected. Combinations that occur on fewer than 0.01 days a year are left out."))),
      card(card_header("Days with two or more hazards compared with expected, by year"),
           plotlyOutput("ol_ratio_year", height = "420px"),
           note("Both ratios stay above 1 in every year, so the excess is not driven by one unusual summer."))
    ),
    section_head("How often do they occur during the school year?"),
    layout_columns(
      col_widths = c(7, 5),
      card(card_header("Hazard days from September to May, as a share of the calendar-year total"),
           plotlyOutput("ol_school", height = "330px")),
      div(class = "pt-2",
          p(sprintf("Extreme heat and overlapping hazards are concentrated in summer. Only %.0f%% of extreme heat days and %.0f%% of days with two or more hazards fell between September and May. Wildfire smoke is spread more evenly, with %.0f%% of smoke days in those months.",
                    100 * win_kept("days_heat"), 100 * win_kept("days_2plus"), 100 * win_kept("days_smoke"))),
          actionLink("go_calendar2", "See how the school calendar changes exposure and disparities"))
    ),
    downloadLink("dl_page_overlap", "Download these results (CSV)"),
    div(class = "mb-4")
  ),

  nav_panel(
    "Who is most exposed?", value = "exposed",
    page_intro("Climate hazards are unevenly distributed across school districts",
      p("Districts serving larger shares of Hispanic students experienced more extreme heat and more days with multiple hazards. Districts serving larger shares of Black students may have experienced more wildfire smoke, although that estimate is suggestive. Differences in high ozone, cyclone-associated strong wind and wildfire burns were too uncertain to report as findings."),
      p(sprintf("For each 10-percentage-point increase in a district's share of Hispanic students, districts experienced %.2f more extreme heat days a year than otherwise similar districts in the same state and year. For each 10-point increase in the share of Black students, they experienced %.2f more days with detectable wildfire smoke. The Hispanic heat disparity remains clear under every method we used to estimate uncertainty. The Hispanic multi-hazard disparity is less certain. When we also allow for conditions shared by districts across the country in the same year, it is not significant after correcting for multiple tests (adjusted p = %.3f). The Black smoke disparity is also uncertain and is best read as suggestive.",
                geo("Heat", "Hispanic", "Main"), geo("Smoke >0 ug/m3", "Black", "Main"),
                ovl$inference_checks[family == "disparity" & vcov == "state_year_twoway" & outcome == "primary_days_atleast_2_hazards" & term == "pct_hispanic", q])),
      p(sprintf("Most disparities were much smaller among districts within the same county. The Hispanic heat disparity fell to %.3f days per 10 points, no longer distinguishable from zero, and the Black smoke disparity fell to %.3f. Environmental inequality therefore operates at several geographic scales. A disparity that largely disappears within counties can still matter nationally, and its scale suggests which institutions might address it. Within-county comparisons also draw on less variation, so not all of the attenuation necessarily reflects geography. Adjusting for child poverty had little effect on the estimated disparity.",
                geo("Heat", "Hispanic", "Within county"), geo("Smoke >0 ug/m3", "Black", "Within county"))),
      p(sprintf("We found no clear evidence that these disparities widened between %d and %d. Comparing districts within the same state and year, the Hispanic heat disparity changed by %.3f days a year per 10 points, but this trend is too uncertain to rule out no change. Models that compare districts within states only, without separate annual changes for each state, suggest faster widening.",
                MAIN_START, MAIN_END, wid("Heat", "Hispanic")))),
    div(class = "caveat-box",
        strong("How to read the estimates. "),
        "Each estimate gives the extra hazard days a year for each 10-percentage-point increase in a district's share of students in a group, compared with otherwise similar districts in the same state and year. A value of 0.3 means about three more hazard days a year for a district whose share is 100 points higher. Race shares are shares of students with a reported race."),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 320,
        selectInput("dp_hazard", "Hazard", model_hazard_choices),
        selectInput("dp_model", "Comparison", c(
          "Within the same state and year" = "state_year_fe",
          "Same, also accounting for population density (main)" = "main",
          "Each district compared with itself over time" = "district_fe",
          "Within the same county" = "county",
          "Main, also accounting for child poverty" = "poverty",
          "Main, unified districts only" = "unified",
          "Main, also accounting for district size" = "area"
        ), selected = "main"),
        note("The comparison of each district with itself follows each district over time instead of comparing districts with each other."),
        note("Comparing districts within the same county shows how much of a disparity remains between neighbouring districts. When the estimate shrinks there, the disparity depends on the geographic scale of comparison.")
      ),
      layout_columns(
        col_widths = c(6, 6, 6, 6),
        card(card_header("How does exposure differ by student demographics?"), plotlyOutput("dp_coef"),
             note("Extra hazard days a year for each 10-percentage-point increase in the group's share of students with a reported race. Lines show 95% confidence intervals. An interval that crosses zero means we cannot rule out no difference. Standard errors are clustered by state.")),
        card(card_header("Are exposure disparities widening?"), plotlyOutput("dp_year"),
             note(paste0("How fast each disparity grew or shrank each year from ", MAIN_TEXT, ", in days per 10 percentage points. Positive values mean the disparity widened. Both sets of bars account for population density. Dark bars compare districts within the same state and year (main). Light bars compare districts within the same state only, without separate annual changes for each state, and give much larger estimates. Lines show 95% confidence intervals. Standard errors are clustered by state."))),
        card(card_header("How much of the disparity reflects geography?"), plotlyOutput("dp_geo", height = "360px"),
             note("The same estimate under three comparisons: districts in the same state (main), districts in the same county, and the main comparison adjusted for child poverty. When the within-county estimate is much smaller, the disparity depends on the geographic scale of comparison.")),
        card(card_header("Where is each disparity largest?"), plotlyOutput("dp_strat", height = "360px"),
             note("Each cell repeats the analysis within one region or one type of place, in days per 10 percentage points. Red cells mean more exposure for districts serving that group, and blue cells mean less. Stars mark p-values below 0.05 (*), 0.01 (**) and 0.001 (***)."),
             downloadLink("dl_page_disp", "Download these results (CSV)"))
      )
    )
  ),

  nav_panel(
    "School calendar", value = "calendar",
    page_intro("Most of the heat gap falls in summer, while smoke extends into the school year",
      p("Most hazard days fall in summer, when many schools are closed. We counted each hazard over the whole calendar year and again over September to May, the months when most schools are in session. The two counts answer different questions. Calendar-year counts describe the hazards that school buildings and infrastructure must withstand throughout the year. September to May counts describe potential exposure during the months when most schools are in session."),
      p(sprintf("Counting only September to May removes %.0f%% of extreme heat days, %.0f%% of days with two or more hazards, %.0f%% of high ozone days and %.0f%% of days with detectable wildfire smoke.",
                100 * (1 - win_kept("days_heat")), 100 * (1 - win_kept("days_2plus")), 100 * (1 - win_kept("days_ozone")), 100 * (1 - win_kept("days_smoke")))),
      p(sprintf("The disparities shrink too, but by how much depends on how the school year is defined. About %.0f%% of the Hispanic heat disparity remains from September to May and about %.0f%% from August to June. Relative to average exposure, the Hispanic heat disparity varied considerably less across calendar definitions, and we found no statistically significant differences from the calendar-year estimates. The Hispanic multi-hazard disparity keeps about %.0f%% of its size from September to May. About %.0f%% of the Black wildfire smoke disparity falls from September to May, although that estimate is uncertain.",
                100 * race_kept("Heat", "race_hispanic"), 100 * race_kept_w("Heat", "race_hispanic", "aug_jun"), 100 * race_kept("At least 2 hazards", "race_hispanic"), 100 * race_kept("Smoke >0 ug/m3", "race_black"))),
      p(sprintf("Wildfire smoke stands out because it extends into the school year and is growing there too. From September to May, smoke days rose by about %.1f a year from %d to %d. Most of that rise came in 2021 to 2023, and the rise before 2021 was much smaller and less certain.%s",
                ovl$window_trends[window == "sep_may" & outcome == "Smoke >0 ug/m3", estimate], MAIN_START, MAIN_END, pn_text))),
    note("September to May means January to May and September to December of each calendar year. It still includes weekends and holidays, and school calendars vary. The download includes a version restricted to weekdays."),
    section_head("How much exposure falls during the school year?"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Average days a year in each window, average district"), DTOutput("cal_means")),
      card(card_header("Share of calendar-year hazard days that remain in each window"), plotlyOutput("cal_kept", height = "330px"))
    ),
    section_head("How do the disparities change during the school year?"),
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 260,
        radioButtons("cal_race", "Group", c("Hispanic" = "race_hispanic", "Black" = "race_black", "Asian" = "race_asian", "American Indian / Alaska Native" = "race_aian")),
        note("Each estimate gives the extra hazard days a year for each 10-percentage-point increase in a district's share of students in the group, compared with otherwise similar districts in the same state and year.")
      ),
      plotlyOutput("cal_race_plot", height = "420px")
    ),
    section_head("Do hazards cluster more during the school year?"),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Days with two or more hazards compared with expected, by window"), plotlyOutput("cal_ratio", height = "300px")),
      div(class = "pt-2",
          p(sprintf("Across the whole year, days with two or more hazards occurred %.1f times as often as random days in the same month would predict. From September to May the ratio is %.2f. Overlap during the school year is rare, but when hazards do strike in those months they are more likely to arrive together.", ratio_m2, ratio_sm_m2)),
          note("We do not test why the excess remains, so we do not attribute it to particular weather patterns."))
    ),
    section_head("How has school-year exposure changed?"),
    card(card_header("Yearly change in hazard days, calendar year compared with September to May"), plotlyOutput("cal_trend", height = "360px"),
         note("Each bar shows the average yearly change from 2010 to 2023, comparing each district with itself over time. Smoke days rose in both windows. All smoke estimates come from version 2.0 beta of the Childs et al. (2025) data. The same version covers every year from 2006 to 2023, so a change of version does not explain the rise.")),
    downloadLink("dl_page_calendar", "Download these results (CSV)"),
    div(class = "mb-4")
  ),

  nav_menu(
    "Schools and resources",
  nav_panel(
    "School funding", value = "funding",
    page_intro("Exploratory: school finance and persistent exposure to multiple hazards", label = "Exploratory analysis",
      p("School districts differ in their ability to raise local revenue and invest in buildings and infrastructure. We examined whether these financial differences corresponded to differences in environmental exposure. These results are exploratory and more uncertain than the exposure findings."),
      p(sprintf("Districts with more days with three or more hazards in an average year spent about $%.0f less per pupil on capital improvements for each additional day, in 2020 dollars. This difference lies between districts rather than within them. It keeps its sign across our robustness checks but becomes imprecise when California or the West is left out. A lower borrowing estimate rests largely on California, so we make no claim about it.",
                abs(fin_bw("outlay_capital_total_pp", "between")$estimate))),
      p(sprintf("More exposed districts also tended to collect less local property tax revenue, about $%s less per pupil for each additional day of average exposure, but this estimate is too uncertain to rule out no difference (adjusted p = %s). We found no clear change in property tax revenue within a district in unusually hazardous years.",
                format(round(abs(fin_bw("rev_local_prop_tax_pp", "between")$estimate)), big.mark = ","), fmt_q(fin_bw("rev_local_prop_tax_pp", "between")$q))),
      p(sprintf("State aid tells a mixed story. In our main model, each additional day with three or more hazards came with about $%.0f more state aid per pupil, but this association does not hold after we correct for multiple tests (p = %.3f, adjusted p = %.2f). Within a district, state aid rose by about $%.0f per pupil for each such day above its own average (adjusted p = %s)%s. Across districts the association was uncertain, and the main estimate fell to $%.0f per day (adjusted p = %s) when we compared districts within the same county and allowed each state its own annual changes.",
                ov_fin[outcome == "rev_state_pp", estimate], ov_fin[outcome == "rev_state_pp", p], ov_fin[outcome == "rev_state_pp", q_bh], fin_bw("rev_state_pp", "within")$estimate, fmt_q(fin_bw("rev_state_pp", "within")$q, 3), fin_within_sy("rev_state_pp"), fin_csy("rev_state_pp")$estimate, fmt_q(fin_csy("rev_state_pp")$q))),
      p("We cluster standard errors by state because districts in the same state share weather events and funding systems. Many finance associations become uncertain under this approach, so we treat these results as exploratory.")),
    caveat_box(strong("Interpreting these results. "), "These comparisons describe differences across school districts. They cannot establish whether environmental hazards caused differences in school funding."),
    navset_card_tab(
      nav_panel(
        "Where does school funding come from?",
        layout_sidebar(
          sidebar = sidebar(
            selectInput("fn_hazard", "Hazard", model_hazard_choices),
            selectInput("fn_scope", "Districts", c("All districts" = "National", "Midwest", "Northeast", "South", "West",
                                                   "City", "Suburb", "Town", "Rural")),
            note(paste0("Each estimate shows how revenue, spending or debt per pupil differs with one more hazard day a year, comparing districts with similar population density and type of place, with state and year fixed effects, ", FIN_TEXT, ". All dollar amounts are in 2020 dollars, adjusted for inflation with the Consumer Price Index (CPI-U). Federal finance data end in 2020.")),
            bh_note
          ),
          plotlyOutput("fn_coef", height = "420px"),
          DTOutput("fn_table"),
          downloadLink("dl_page_fin", "Download these results (CSV)")
        )
      ),
      nav_panel(
        "Do these associations hold under stricter comparisons?",
        layout_sidebar(
          sidebar = sidebar(
            radioButtons("fc_hazard", "Hazard", c("Days with 3+ hazards" = "primary_days_atleast_3_hazards", "Days with 2+ hazards" = "primary_days_atleast_2_hazards")),
            note("Each estimate shows how a finance measure per pupil differs with one more hazard day a year, in 2020 dollars, under five comparisons. The main model compares districts within the same state, with year effects. State-by-year effects also absorb statewide changes in each year. County and year effects compare nearby districts in the same county. The last two leave out 2012, which holds ", sprintf("%.0f%%", 100 * dy[year == 2012, sum(at3, na.rm = TRUE)] / dy[year %in% 2010:2020, sum(at3, na.rm = TRUE)]), " of all days with three or more hazards in 2010-2020. Lines show 95% confidence intervals. Standard errors are clustered by state."),
            bh_note
          ),
          plotlyOutput("fc_plot", height = "900px"),
          section_head("Persistent differences or unusual years?",
            "Each pair of estimates splits the association for days with three or more hazards into a difference between districts, using each district's average exposure, and a change within a district when its exposure in a year departs from its own average. Lines show 95% confidence intervals. Standard errors are clustered by state."),
          plotlyOutput("bw_plot", height = "420px")
        )
      ),
      nav_panel(
        "How does funding vary by student demographics?",
        layout_sidebar(
          sidebar = sidebar(selectInput("fr_hazard", "Hazard", model_hazard_choices),
                            note("Each value shows how the association between a hazard and a finance measure changes as a district's share of students from a group rises from none to all. A negative value means the hazard was associated with less money in districts serving a larger share of students from that group."),
                            bh_note),
          DTOutput("fr_table")
        )
      ),
      nav_panel(
        "Is funding sufficient to meet educational needs?",
        layout_sidebar(
          sidebar = sidebar(
            selectInput("fa_hazard", "Hazard", model_hazard_choices),
            note("The funding gap from the District Cost Database is actual spending per pupil minus the estimated cost of reaching established educational performance targets (national-average test scores), in 2020 dollars. Negative values mean a shortfall. The models cover 2010 to 2023. We use the District Cost Database for non-commercial research. Source: Baker, Bruce D., Di Carlo, Matthew, Srikanth, Ajay, and Weber, Mark A. 2026. School Finance Indicators Database: District Cost Database 2026 (6th Release). Washington, DC: Albert Shanker Institute. Retrieved from: http://www.schoolfinancedata.org."),
            bh_note
          ),
          plotlyOutput("fa_coef", height = "320px"),
          card(card_header("How race shapes the link between hazards and the funding gap"), DTOutput("fa_race"),
               downloadLink("dl_page_dcd", "Download these results (CSV)"))
        )
      ),
      nav_panel(
        "Compare districts by exposure",
        layout_sidebar(
          sidebar = sidebar(
            selectInput("fx_hazard", "Group districts by exposure to", hazard_choices),
            selectInput("fx_var", "Finance measure", c(
              "Total revenue per pupil" = "rev_total_pp", "Local revenue per pupil" = "rev_local_pp",
              "Property tax revenue per pupil" = "rev_local_prop_tax_pp", "State revenue per pupil" = "rev_state_pp",
              "Federal revenue per pupil" = "rev_fed_pp", "Funding gap per pupil" = "dcd_fundinggap")),
            note(paste0("We group districts by their average exposure from ", MAIN_TEXT, ", from the least exposed quarter (Q1) to the most exposed (Q4). Lines follow the typical district in each group. Where many districts have no exposure at all, the groups are 'None' and thirds of the exposed districts."))
          ),
          plotlyOutput("fx_plot", height = "460px")
        )
      )
    )
  ),

  nav_panel(
    "School buildings in Colorado", value = "colorado",
    page_intro("Where do Colorado schools lack central cooling?", label = "Applied case study",
      p("About one in six Colorado school campuses (17.5%) lacked central cooling when assessed by the state. These campuses were concentrated in cooler mountain communities and in Denver."),
      p("Campuses in hotter areas were generally more likely to have central cooling, although much of this relationship reflected differences in elevation."),
      p("Across Colorado, we found little evidence that districts facing greater environmental hazards also had older buildings, poorer facilities or greater HVAC repair needs. Repair needs were substantial across the state, reaching approximately 70% of HVAC replacement costs in the median district.")),
    uiOutput("co_ui")
  ),

  oc_panel()
  ),

  nav_menu(
    "Data and methods",
    nav_panel(
      "Ozone", value = "cmp_ozone",
      page_intro("Does the choice of ozone dataset change our conclusions?",
        p("Different ozone datasets generally agree on which school districts experience the highest concentrations. They disagree, however, on whether the number of high-ozone days has increased or decreased over time."),
        p("Estimates also depend on how exposure is measured within a district. Using the highest-exposure grid cell instead of the district average more than doubles the estimated number of high-ozone days."),
        p("The disparity affecting districts serving larger shares of Hispanic students appears consistently across datasets.")),
      section_head("Which datasets did we compare?"),
      card(tags$table(class = "table table-sm small mb-1",
             tags$thead(tags$tr(tags$th("Measure"), tags$th("Grid"), tags$th("High ozone day"), tags$th("Years"), tags$th("Role"), tags$th("Source and license"))),
             tags$tbody(
               tags$tr(tags$td("Liu et al., district average"), tags$td("0.01 degree (about 1 km)"), tags$td("Daily maximum 8-hour average (MDA8) at or above 70 ppb"), tags$td("2010-2023"), tags$td("Main analysis"),
                       tags$td(HTML('Liu, Chu, Deziel & Chen (2026), <i>Environmental Science & Technology</i> 60, 14292-14306. Data: <a href="https://doi.org/10.60600/YU/M1WT9R" target="_blank">doi:10.60600/YU/M1WT9R</a>, CC BY 4.0'))),
               tags$tr(tags$td("Liu et al., highest-exposure cell"), tags$td("Same grid, using the district's highest cell each day"), tags$td("MDA8 at or above 70 ppb"), tags$td("2010-2023"), tags$td("Sensitivity"),
                       tags$td("Same data as above, CC BY 4.0")),
               tags$tr(tags$td("Wang et al., district average"), tags$td("0.1 degree (about 10 km)"), tags$td(HTML("MDA8 at or above 137.2 &micro;g/m&sup3;, which equals 70 ppb at 25 C")), tags$td("2013-2022"), tags$td("Sensitivity"),
                       tags$td(HTML('Wang et al. (2025), <i>Scientific Data</i> 12, 1710. Data: <a href="https://doi.org/10.5281/zenodo.16683952" target="_blank">doi:10.5281/zenodo.16683952</a>, CC BY 4.0')))
             )),
           note("We read the Wang et al. files with their longitudes in east-west order, as the files store them.")),
      section_head("How well do they agree with monitoring stations?"),
      layout_columns(
        col_widths = c(7, 5),
        card(card_header("Share of days at or above 70 ppb at EPA monitors that each product also identified"),
             plotlyOutput("oz_monitor", height = "320px")),
        div(class = "pt-2",
            p("Liu et al. identified 65% of the days when EPA monitors recorded eight-hour ozone at or above 70 ppb. Wang et al. identified 41% of those days. Across all monitor days, Liu et al. correlates with monitors at 0.98 and Wang et al. at 0.90."),
            note("We matched each EPA Air Quality System monitor to the grid cell that contains it for 2013, 2017 and 2022."))
      ),
      section_head("Do they identify the same places and trends?"),
      card(card_header("High ozone days per district under two measures"),
           layout_columns(col_widths = c(4, 4, 4),
             selectInput("oz_left", "Left map", c("Liu et al., district average" = "liu", "Liu et al., highest-exposure cell" = "liumax", "Wang et al., district average" = "wang"), "liu"),
             selectInput("oz_right", "Right map", c("Liu et al., district average" = "liu", "Liu et al., highest-exposure cell" = "liumax", "Wang et al., district average" = "wang"), "wang"),
             selectInput("oz_year", "Year", c("Average of the years each measure covers" = "0", setNames(2010:2023, 2010:2023)), "0")),
           layout_columns(col_widths = c(6, 6),
             leafletOutput("oz_map_left", height = "380px"), leafletOutput("oz_map_right", height = "380px")),
           note("Both maps share one color scale. Wang et al. has no data before 2013 or after 2022, so those years show in gray.")),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("District averages, Liu et al. against Wang et al., 2013-2022"),
             plotlyOutput("oz_scatter", height = "340px"),
             note("Each point is one district. Points above the line have more high ozone days under Liu et al. The two products' district averages correlate at 0.90.")),
        card(card_header("Average high ozone days per district, by year"), plotlyOutput("oz_trend", height = "340px"),
             note("Wang et al. shows high ozone days creeping up while Liu et al. shows them falling. Averages cover every district in the contiguous US with data in that year. Each year about 150 districts have no Wang et al. estimates, and we leave them out instead of counting zero days."))
      ),
      section_head("Do our conclusions change?"),
      card(plotOutput("oz_coefs", height = "780px"),
           note("Every measure points to more high ozone days in districts serving larger shares of Hispanic students, and to less local revenue and more state aid in districts with more ozone days, although several of these estimates are uncertain. Dots show estimates and lines show 95% confidence intervals. Standard errors are clustered by state. Race and trend models use 2013-2022, the years all three measures share. Finance models use each measure's own years through 2020. The q-value beside each line is the Benjamini-Hochberg adjusted p-value."),
           downloadLink("dl_page_oz", "Download these results (CSV)"))
    ),

    if (has_smoke) nav_panel(
      "Wildfire smoke", value = "cmp_smoke",
      page_intro("How consistently do different datasets identify wildfire smoke?",
        p("Smoke datasets broadly agree on where wildfire smoke is heaviest, but they disagree on how quickly it increased. Childs et al. (2025), our main dataset, shows the fastest rise. The average district had 6 days with smoke above 5 µg/m³ in 2010 and 55 in 2023, while the two Y. Hu et al. products rise less or fall slightly."),
        p("Our conclusions about who is exposed hold across datasets. Every product that covers several years finds more smoke in districts serving a larger share of Black students, and every product finds more days with two or more hazards in districts serving larger shares of Hispanic or Black students.")),
      section_head("Which datasets did we compare?"),
      card(tags$table(class = "table table-sm small mb-1",
             tags$thead(tags$tr(tags$th("Product"), tags$th("What it estimates"), tags$th("Grid"), tags$th("Years"), tags$th("Role"), tags$th("Source and license"))),
             tags$tbody(
               tags$tr(tags$td("Childs et al."), tags$td("Wildfire smoke PM₂.₅ from monitors, satellite smoke plumes and machine learning"), tags$td("10 km"), tags$td("2010-2023"), tags$td("Main analysis"),
                       tags$td(HTML('Childs et al. (2022), <i>Environmental Science & Technology</i> 56, 13607-13621, <a href="https://doi.org/10.1021/acs.est.2c02934" target="_blank">doi:10.1021/acs.est.2c02934</a>. Version 2.0 beta: Childs et al. (2025), <i>EarthArXiv</i> preprint, <a href="https://doi.org/10.31223/X57H95" target="_blank">doi:10.31223/X57H95</a>'))),
               tags$tr(tags$td("Hu et al., GFED and QFED"), tags$td("PM₂.₅ from all fires in the emission inventory, including prescribed and agricultural burns, from GEOS-Chem corrected with machine learning. The two versions use different fire emission inventories."), tags$td("0.25 degree (about 25 km)"), tags$td("2010-2023"), tags$td("Sensitivity"),
                       tags$td(HTML('Y. Hu et al. (2025), <i>Earth System Science Data</i> 17, 3741-3756. Data: <a href="https://doi.org/10.5281/zenodo.15493914" target="_blank">doi:10.5281/zenodo.15493914</a> and <a href="https://doi.org/10.5281/zenodo.15496596" target="_blank">doi:10.5281/zenodo.15496596</a>, CC BY 4.0'))),
               tags$tr(tags$td("Wilkins and Connolly, CMAQ"), tags$td("PM₂.₅ from wildfires and prescribed burns, from the EPA CMAQ model"), tags$td("12 km"), tags$td("2010-2018"), tags$td("Sensitivity"),
                       tags$td(HTML('Wilkins and Connolly (2024), Dryad, <a href="https://doi.org/10.5061/dryad.sxksn03b3" target="_blank">doi:10.5061/dryad.sxksn03b3</a>, CC0'))),
               tags$tr(tags$td("Qiu et al., GEOS-Chem and CMAQ"), tags$td("Smoke PM₂.₅ from two chemical transport models"), tags$td("10 km (Childs grid)"), tags$td("2020"), tags$td("Check against stations"),
                       tags$td(HTML('Qiu et al. (2024), <i>Environmental Science & Technology</i> 58, 22880-22893, <a href="https://doi.org/10.1021/acs.est.4c05922" target="_blank">doi:10.1021/acs.est.4c05922</a>. Data linked from <a href="https://github.com/mhqiu/smokePM_mortality_evaluate" target="_blank">GitHub</a>, MIT license'))),
               tags$tr(tags$td("NOAA HMS plumes"), tags$td("Smoke plumes that analysts draw from satellite images, rated light, medium or heavy. They show smoke anywhere in the air column, not only at the ground."), tags$td("Polygons"), tags$td("2010-2023"), tags$td("Sensitivity"),
                       tags$td(HTML('NOAA Hazard Mapping System, <a href="https://www.ospo.noaa.gov/products/land/hms.html" target="_blank">ospo.noaa.gov</a>, public domain')))
             )),
           note("Childs et al. estimate wildfire smoke from monitors and satellite images, while the models behind Y. Hu et al. and Wilkins and Connolly count PM₂.₅ from every fire in their emission inventories. Those models put a little smoke almost everywhere almost every day, so this page compares days above 5 µg/m³ and the annual mean rather than days above zero. Every product uses the same rule as the main analysis: a district takes the value at its centroid, using that year's boundary.")),
      section_head("How well do they agree with monitoring stations?"),
      layout_columns(
        col_widths = c(7, 5),
        card(card_header("Share of station days above 5 µg/m³ that each product also identified, January to November 2020"),
             plotlyOutput("sm_station", height = "320px")),
        div(class = "pt-2",
            p("Against station smoke estimates for January to November 2020, Childs et al. identified 92% of the days above 5 µg/m³, partly because it was trained on those monitors. The model products identified 65% to 77%. In the East, where smoke was lighter that year, the model products identified only 5% to 32% of those days."),
            note("Qiu et al. (2024) estimated smoke PM₂.₅ at EPA monitors as the monitor's PM₂.₅ on a smoke day minus its usual level. Each bar shows the share of station days above 5 µg/m³ on which the product, at the station's 10 km cell, was also above 5 µg/m³."))
      ),
      section_head("Do they identify the same places and trends?"),
      card(card_header("Smoke per district under two products"),
           layout_columns(col_widths = c(3, 3, 3, 3),
             selectInput("sm_left", "Left map", setNames(names(sm_names), sm_names), "childs"),
             selectInput("sm_right", "Right map", setNames(names(sm_names), sm_names), "hu_gfed"),
             selectInput("sm_metric", "Measure", sm_metrics, "days_smoke_gt5"),
             selectInput("sm_year", "Year", c("Average of the years each product covers" = "0", setNames(2010:2023, 2010:2023)), "0")),
           layout_columns(col_widths = c(6, 6),
             leafletOutput("sm_map_left", height = "380px"), leafletOutput("sm_map_right", height = "380px")),
           note("Both maps share one color scale. Wilkins and Connolly has no data after 2018, so those years show in gray.")),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("District averages, Childs et al. against Hu et al. (GFED), 2010-2023"),
             plotlyOutput("sm_scatter", height = "340px"),
             note("Each point is one district's average annual mean smoke PM₂.₅. Points above the line have more smoke under Childs et al. The other products' district averages correlate with Childs et al. at 0.55 to 0.69.")),
        card(card_header("Average smoke per district, by year"),
             plotlyOutput("sm_trend", height = "340px"),
             note("The measure follows the choice above the maps. Averages cover every district in the contiguous US with data in that year."))
      ),
      section_head("Do our conclusions change?"),
      card(plotOutput("sm_coefs", height = "1150px"),
           note("Dots show estimates and lines show 95% confidence intervals. Standard errors are clustered by state. All models use 2010-2018, the years every product covers. Trend models compare each district with itself, and race models compare districts in the same state and year with similar population density, as in the main analysis. Days with 2+ hazards swap the main smoke measure for the product's days above 5 µg/m³ (for HMS, a medium or heavy plume) and keep heat, ozone, cyclone wind and burn zones as they are. The q-value beside each line is the Benjamini-Hochberg adjusted p-value."),
           note(sprintf("How we assign smoke to a district matters little for the trend and for how districts rank, but it can matter for disparities. The centroid cell, our main method, and the area-weighted mean give nearly the same disparities for days above 5 µg/m³ and for annual mean smoke. They differ for days with any smoke, where the Black disparity is %.2f days per 10 percentage points with our main method and %.2f with the area-weighted mean. The highest-exposure cell gives a larger Black disparity for all three measures, %.1f to %.1f times our main estimate.", sm_black("Centroid", "Smoke days > 0") / 10, sm_black("Area", "Smoke days > 0") / 10, min(sm_black("Highest") / sm_black("Centroid")), max(sm_black("Highest") / sm_black("Centroid")))),
           downloadLink("dl_page_sm", "Download these results (CSV)"))
    ),

    if (has_pm25) nav_panel(
      "Fine particulate matter", value = "cmp_pm25",
      page_intro("How much do estimates of fine particle pollution differ?",
        p("Estimates of fine particle pollution (PM₂.₅) differ considerably, especially in how many days they place above health-based thresholds. GlobalHighPM2.5 places more days above both thresholds than USHighPM2.5, our main measure."),
        p("How exposure is measured within a district also matters. A district's average misses about half the days when a monitor inside it exceeds the EPA standard of 35 µg/m³, while its highest-exposure grid cell identifies almost all of them."),
        p("The datasets agree on the broad patterns. Under both, days above the WHO guideline of 15 µg/m³ fell over the decade and then jumped in the smoke year of 2020, and every measure points to more such days in districts serving larger shares of Black or Hispanic students.")),
      section_head("Which datasets did we compare?"),
      card(tags$table(class = "table table-sm small mb-1",
             tags$thead(tags$tr(tags$th("Measure"), tags$th("Grid"), tags$th("What it estimates"), tags$th("Years"), tags$th("Role"), tags$th("Source and license"))),
             tags$tbody(
               tags$tr(tags$td("USHighPM2.5, district average"), tags$td("0.01 degree (about 1 km)"), tags$td("Daily total PM₂.₅ from monitors, satellites, reanalysis and machine learning, with no gaps"), tags$td("2010-2020"), tags$td("Main PM₂.₅ measure"),
                       tags$td(HTML('Wei, Wang, Li et al. (2023), <i>The Lancet Planetary Health</i> 7, e963-e975. Data: <a href="https://doi.org/10.5281/zenodo.7884640" target="_blank">doi:10.5281/zenodo.7884640</a>, CC BY 4.0'))),
               tags$tr(tags$td("USHighPM2.5, highest-exposure cell"), tags$td("Same grid, using the district's highest cell each day"), tags$td("As above"), tags$td("2010-2020"), tags$td("Sensitivity"),
                       tags$td("Same data as above, CC BY 4.0")),
               tags$tr(tags$td("GlobalHighPM2.5, district average and highest-exposure cell"), tags$td("0.01 degree (about 1 km)"), tags$td("The same team's global daily product, cut to the US"), tags$td("2010-2022"),
                       tags$td("Sensitivity"),
                       tags$td(HTML('Wei, Li, Lyapustin et al. (2023), <i>Nature Communications</i> 14, 8349. Data: <a href="https://doi.org/10.5281/zenodo.21975240" target="_blank">doi:10.5281/zenodo.21975240</a>, CC BY 4.0'))),
               tags$tr(tags$td("EPA monitors"), tags$td("Monitor sites"), tags$td("Measured daily PM₂.₅ (parameter 88101)"), tags$td("2010-2022"), tags$td("Reference"),
                       tags$td(HTML('US EPA Air Quality System, <a href="https://aqs.epa.gov/aqsweb/airdata/download_files.html" target="_blank">pre-generated daily files</a>, public domain')))
             )),
           note("A district takes the area-weighted mean of the grid cells inside its boundary that year, or the highest of those cells. A day counts when that value is above 35 µg/m³, the EPA 24-hour standard, or above 15 µg/m³, the WHO 2021 24-hour guideline. Total PM₂.₅ includes wildfire smoke, so it does not enter the counts of days with two or more hazards.")),
      section_head("How well do they agree with monitoring stations?"),
      layout_columns(
        col_widths = c(7, 5),
        card(card_header("Share of monitor days above each threshold that each measure also identified, 2010-2020"),
             plotlyOutput("pm_monitor", height = "320px")),
        div(class = "pt-2",
            p(paste0("Across all monitor days, the district averages correlate with EPA monitors at ", pm_r_text, ". GlobalHighPM2.5 places more days above the WHO guideline than USHighPM2.5 in every year, and its highest-exposure cell sits much further above the district average.")),
            note("We matched each EPA Air Quality System monitor day with the district that contains the monitor."))
      ),
      section_head("Do they identify the same places and trends?"),
      card(card_header("High PM₂.₅ days per district under two measures"),
           layout_columns(col_widths = c(3, 3, 3, 3),
             selectInput("pm_left", "Left map", setNames(names(pm_map_measures), pm_map_measures), "ushighpm25"),
             selectInput("pm_right", "Right map", setNames(names(pm_map_measures), pm_map_measures), pm_right_default),
             selectInput("pm_metric", "Measure", pm_metrics, "days_pm25_gt15"),
             selectInput("pm_year", "Year", c("Average of the years each measure covers" = "0", setNames(2010:2022, 2010:2022)), "0")),
           layout_columns(col_widths = c(6, 6),
             leafletOutput("pm_map_left", height = "380px"), leafletOutput("pm_map_right", height = "380px")),
           note("Both maps share one color scale. USHighPM2.5 has no data after 2020, so those years show in gray.")),
      layout_columns(
        col_widths = c(6, 6),
        card(card_header("District averages under the two measures chosen above"),
             plotlyOutput("pm_scatter", height = "340px"),
             note(paste0("Each point is one district's average over the years each measure covers, for the threshold chosen above the maps. Points above the line have more days under the right-hand map's measure.", pm_agree_text))),
        card(card_header("Average high PM₂.₅ days per district, by year"), plotlyOutput("pm_trend", height = "340px"),
             note("The threshold follows the choice above the maps. Averages cover every district in the contiguous US with data in that year."))
      ),
      section_head("Do our conclusions change?"),
      card(plotOutput("pm_coefs", height = "900px"),
           note("Dots show estimates and lines show 95% confidence intervals. Standard errors are clustered by state. All models use 2010-2020, the years every product covers. Trend models compare each district with itself, and race models compare districts in the same state and year with similar population density, as in the main analysis. The q-value beside each line is the Benjamini-Hochberg adjusted p-value."),
           downloadLink("dl_page_pm", "Download these results (CSV)"))
    ),

    va_panel(),

  nav_panel(
    "Download data", value = "download",
    page_intro("Download the data and results", p("Everything on this site is free to download. You can take the district-year hazard data for any states and years, the boundaries we used for the map, and every results table behind the charts. Please cite our paper and the original data sources below when you use them. Because the smoke data carry a share-alike license, the district hazard file is shared under CC BY-SA 4.0.")),
    layout_columns(
      col_widths = c(6, 6, 6, 6),
      card(
        card_header("District hazard data, 2010-2023"),
        p("One row per district and year, with each hazard's days, days with two or more and three or more hazards, the enrollment total each district reports, each group's share of students with a reported race, child poverty and revenue per pupil. Revenue covers 2010 to 2020."),
        selectizeInput("dl_states", "States (leave empty for all)", choices = sort(unique(dy$state)), multiple = TRUE),
        sliderInput("dl_years", "Years", min = 2010, max = 2023, value = c(2010, 2023), sep = "", step = 1),
        textOutput("dl_count"),
        downloadButton("dl_panel", "Download CSV", class = "mt-2 btn-primary")
      ),
      card(
        card_header("Results tables"),
        p("The estimates behind each chart, with standard errors, p-values and adjusted p-values. In the Colorado table of building differences with separate year effects, no_cooling marks schools without central cooling and no_cooling_sens marks schools without refrigerated cooling."),
        selectInput("dl_table", "Table", names(result_tables)),
        downloadButton("dl_results", "Download CSV", class = "mt-2 btn-primary")
      ),
      card(
        card_header("District boundaries"),
        p("NCES school district boundaries for 2023, simplified for the web. Each district carries the same ID (join_id) as the hazard data."),
        downloadButton("dl_geo", "Download GeoJSON", class = "mt-2 btn-primary")
      ),
      card(
        card_header("Data dictionary"),
        p("Each column in the district hazard file, with its units and source."),
        downloadButton("dl_dict", "Download CSV", class = "mt-2 btn-primary")
      )
    ),
    card(card_header("Columns in the district hazard file"), DTOutput("dict_table")),
    card(
      card_header("Sources and terms of use"),
      tags$ul(
        tags$li("Ozone: Liu, R., Chu, L., Deziel, N. C. & Chen, K. (2026), Environmental Science & Technology 60, 14292-14306. Data on Yale Dataverse (doi:10.60600/YU/M1WT9R) under CC BY 4.0."),
        tags$li("Ozone sensitivity analysis: Wang, R. et al. (2025), Scientific Data 12, 1710. Data on Zenodo (doi:10.5281/zenodo.16683952) under CC BY 4.0."),
        tags$li("Extreme heat: PRISM Climate Group, Oregon State University, daily 800 m maximum temperature. PRISM's terms allow free reproduction and distribution with credit to PRISM, its web address and the date of access."),
        tags$li("Wildfire smoke: Childs, M. L. et al. (2022), Environmental Science & Technology 56, 13607-13621, and Childs, M. et al. (2025), EarthArXiv preprint (doi:10.31223/X57H95). We use version 2.0 beta from the Stanford ECHO Lab. The original 2006 to 2020 release is on Harvard Dataverse (doi:10.7910/DVN/DJVMTV) under CC BY-SA 4.0, so tables that include our smoke values are shared under the same license."),
        tags$li("Wildfire burn zones: Wilner, L. et al. (2025), Scientific Data 12, 1948. Data on Harvard Dataverse (doi:10.7910/DVN/DWILBW) under CC0 1.0."),
        tags$li("Cyclone tracks and winds: Knapp, K. R. et al. (2010), Bulletin of the American Meteorological Society 91, 363-376 (IBTrACS, NOAA NCEI, open access), with wind fields from the StormR R package."),
        tags$li("Boundaries, enrollment, poverty and finance: NCES EDGE, the Common Core of Data and Census SAIPE, through the Urban Institute Education Data Portal under the Open Data Commons Attribution License (ODC-By) 1.0."),
        tags$li("Funding gaps: Baker, Bruce D., Di Carlo, Matthew, Srikanth, Ajay, and Weber, Mark A. 2026. School Finance Indicators Database: District Cost Database 2026 (6th Release). Washington, DC: Albert Shanker Institute. Retrieved from: http://www.schoolfinancedata.org. We use these data for non-commercial research under the database's data use agreement. The district file leaves these columns out, so please download them from schoolfinancedata.org. Our results tables include our estimates only."),
        tags$li("Test scores: Reardon, S. F., Fahle, E. M., Ho, A. D., Shear, B. R., Saliba, J., Min, J., Shim, J. & Kalogrides, D. (2026). Stanford Education Data Archive (Version SEDA 2025.2), doi:10.25740/np279jm6134. We use SEDA under its data use agreement and share our model estimates only, not SEDA's district scores."),
        tags$li("Chronic absence (students who missed at least 10% of school days): US Department of Education, ED Data Express (EDFacts FS195, 2016-17, 2018-19 and 2020-21 to 2022-23), and Office for Civil Rights, Civil Rights Data Collection (2017-18), through the Urban Institute Education Data Portal."),
        tags$li("Colorado school outcomes: Colorado Department of Education, CMAS math and ELA school results (2015-2019, 2021-2023) and attendance rates by school (2019-20 to 2022-23)."),
        tags$li("Mixture analysis: Keil, A. P. et al. (2020), Environmental Health Perspectives 128, 047004."),
        tags$li("State facility data: the Colorado Department of Education's Statewide Facility Assessment and its statewide HVAC systems inventory. We share our model results and group summaries here, not the facility records themselves.")
      )
    )
  ),

  nav_panel(
    "About the study", value = "about",
    div(class = "container", style = "max-width: 900px;", includeMarkdown("about.md"))
  ),
  nav_item(tags$a(class = "dropdown-item", "Code on GitHub", href = "https://github.com/pdez90/Multihazard_Schools", target = "_blank"))
  )
)

# ------------------------------------------------------------
# Server
# ------------------------------------------------------------
server <- function(input, output, session) {

  updateSelectizeInput(session, "map_search", choices = search_choices, server = TRUE, selected = character(0))
  selected <- reactiveVal(NULL)
  updateSelectizeInput(session, "ov_search", choices = search_choices, server = TRUE, selected = character(0))

  # ---------------- Overview and links between pages ----------------
  pending_zoom <- reactiveVal(NULL)
  zoom_to <- function(id) {
    bb <- st_bbox(districts[districts$join_id == id, ])
    # The JavaScript handler waits for the map to have its size before fitting, so a zoom
    # sent just after switching pages lands correctly
    session$sendCustomMessage("zoomto", list(xmin = bb[["xmin"]], ymin = bb[["ymin"]], xmax = bb[["xmax"]], ymax = bb[["ymax"]]))
  }
  open_district <- function(id) {
    selected(id)
    pending_zoom(id)
    nav_select("main_nav", "explore")
  }
  # The main map may not exist until its page is first shown, so the zoom waits for it
  observeEvent(list(input$main_nav, input$map_ready), {
    req(identical(input$main_nav, "explore"), input$map_ready, pending_zoom())
    zoom_to(pending_zoom())
    pending_zoom(NULL)
  })
  observeEvent(input$ov_search, {
    req(nzchar(input$ov_search))
    open_district(input$ov_search)
  })
  observeEvent(input$ov_map_shape_click, open_district(input$ov_map_shape_click$id))
  observeEvent(input$ov_open_map, nav_select("main_nav", "explore"))
  observeEvent(input$go_trends, nav_select("main_nav", "trends"))
  observeEvent(input$go_overlap, nav_select("main_nav", "overlap"))
  observeEvent(input$go_exposed, nav_select("main_nav", "exposed"))
  observeEvent(input$go_exposed2, nav_select("main_nav", "exposed"))
  observeEvent(input$go_funding, nav_select("main_nav", "funding"))
  observeEvent(input$go_calendar, nav_select("main_nav", "calendar"))
  observeEvent(input$go_calendar2, nav_select("main_nav", "calendar"))
  observeEvent(input$ol_open_map, {
    updateSelectInput(session, "map_hazard", selected = "at2")
    updateSelectInput(session, "map_year", selected = "0")
    nav_select("main_nav", "explore")
  })
  output$ov_map <- renderLeaflet({
    f0 <- map_fill("at2", "0")
    leaflet(options = leafletOptions(preferCanvas = TRUE, scrollWheelZoom = FALSE)) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      setView(-96, 38.5, 4) |>
      addLegend("bottomright", pal = f0$pal, values = f0$v, opacity = 0.9,
                title = HTML(paste0("Days a year with<br>2+ hazards, ", TREND_WINDOW)), labFormat = labelFormat(digits = 1, between = " to ")) |>
      add_districts(f0$cols, weight = 0.2, color = "#666666", fillOpacity = 0.8,
                    highlightOptions = highlightOptions(weight = 1.5, color = "#000000", bringToFront = FALSE))
  })
  def_box <- function(h) {
    d <- hazard_defs[[h]]
    if (is.null(d)) return(NULL)
    div(class = "small mb-2 p-2 border rounded bg-light",
        strong(d[1]), p(class = "mb-0 mt-1", d[2]),
        if (h %in% c("smoke", "at2", "at3", "composite")) p(class = "mb-0 mt-1 text-muted", smoke_note))
  }
  output$map_definition <- renderUI(def_box(input$map_hazard))
  output$tr_definition <- renderUI(def_box(input$tr_hazard))

  # ---------------- Map ----------------
  # The polygons are drawn once. Changing the hazard or year only restyles them,
  # through a small JavaScript handler, so the browser never reloads the geometry.
  # The first view is colored in renderLeaflet itself, so the map never shows gray
  # polygons while the server is still busy. Later changes go through the restyle handler.
  map_fill <- function(hazard, yr_sel, win = "calendar") {
    vals <- mv_for(win)[J(as.integer(yr_sel)), c("join_id", hazard), with = FALSE]
    setnames(vals, 2, "v")
    vals <- vals[match(districts$join_id, join_id)]
    pal <- map_pal_for(hazard, yr_sel, win)
    cols <- pal(vals$v); cols[is.na(cols)] <- "#eeeeee"
    list(cols = cols, pal = pal, v = vals$v)
  }
  map_legend_title <- function(hazard, year, win = "calendar") {
    yr <- if (year == "0") paste(TREND_WINDOW, "average") else year
    if (identical(win, "sep_may")) yr <- paste0(yr, ", September to May")
    HTML(paste0(hazard_labels[[hazard]], "<br>", yr))
  }
  output$map <- renderLeaflet({
    h0 <- isolate(input$map_hazard) %||% names(hazard_labels)[1]
    y0 <- isolate(input$map_year) %||% "0"
    f0 <- map_fill(h0, y0)
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |>
      setView(-96, 38.5, 4) |>
      addLegend("bottomright", pal = f0$pal, values = f0$v, opacity = 0.9,
                title = map_legend_title(h0, y0), labFormat = labelFormat(digits = 1, between = " to ")) |>
      add_districts(f0$cols, weight = 0.2, color = "#666666", fillOpacity = 0.8,
                    highlightOptions = highlightOptions(weight = 1.5, color = "#000000", bringToFront = FALSE),
                    ready = "map_ready", js = paste0(restyle_js("restyle"), "
    Shiny.addCustomMessageHandler('zoomto', function(b) { whenDrawn('zoomto', function() {
      setTimeout(function() {
        map.invalidateSize();
        map.fitBounds([[b.ymin, b.xmin], [b.ymax, b.xmax]], {maxZoom: 10, padding: [30, 30]});
      }, 400);
    }); });"))
  })

  observeEvent(list(input$map_ready, input$map_hazard, input$map_year, input$map_window), {
    req(input$map_ready, input$map_hazard, input$map_year)
    f <- map_fill(input$map_hazard, input$map_year, input$map_window %||% "calendar")
    session$sendCustomMessage("restyle", list(ids = districts$join_id, colors = f$cols))
    leafletProxy("map") |> clearControls() |>
      addLegend("bottomright", pal = f$pal, values = f$v, opacity = 0.9,
                title = map_legend_title(input$map_hazard, input$map_year, input$map_window %||% "calendar"), labFormat = labelFormat(digits = if (input$map_hazard == "storm") 2 else 1, between = " to "))
  }, ignoreInit = TRUE)

  observeEvent(input$map_shape_click, selected(input$map_shape_click$id))
  observeEvent(input$map_search, {
    req(nzchar(input$map_search))
    selected(input$map_search)
    zoom_to(input$map_search)
  })

  output$district_card <- renderUI({
    id <- selected()
    if (is.null(id)) return(NULL)
    m <- district_meta[join_id == id]
    yr <- as.integer(input$map_year)
    v <- mv_for(input$map_window)[J(yr)][join_id == id]
    rows <- lapply(names(hazard_labels), function(h) tags$tr(tags$td(hazard_labels[[h]]), tags$td(style = "text-align:right", if (nrow(v)) format(round(v[[h]], 1), nsmall = 1) else "")))
    card(
      card_header(paste0(m$district_name, ", ", m$state)),
      p(class = "small mb-1", paste0(m$urbanicity, " district in the ", m$region,
                                      if (is.finite(m$enrollment)) paste0(", ", format(round(m$enrollment), big.mark = ","), " students") else "")),
      tags$table(class = "table table-sm small mb-0",
                 tags$thead(tags$tr(tags$th("Hazard"), tags$th(style = "text-align:right", paste0(if (yr == 0) "Average" else yr, if (identical(input$map_window, "sep_may")) ", Sep to May" else "")))),
                 tags$tbody(rows))
    )
  })

  output$district_ts <- renderPlotly({
    id <- selected()
    req(id)
    d <- melt(dy[join_id == id, c("year", "heat", "smoke", "ozone", "storm", "burn", "at2"), with = FALSE],
              id.vars = "year", variable.name = "hazard", value.name = "days")
    d[, hazard := hazard_labels[as.character(hazard)]]
    plot_ly(d, x = ~year, y = ~days, color = ~hazard, type = "scatter", mode = "lines+markers") |>
      layout(legend = list(orientation = "h", font = list(size = 9)), yaxis = list(title = "Days"), xaxis = list(title = ""),
             margin = list(l = 40, r = 10, t = 10, b = 10))
  })

  # ---------------- Trends ----------------
  line_plot <- function(d, y, group = NULL) {
    p <- if (is.null(group)) plot_ly(d, x = ~year, y = as.formula(paste0("~", y)), type = "scatter", mode = "lines+markers")
         else plot_ly(d, x = ~year, y = as.formula(paste0("~", y)), color = as.formula(paste0("~", group)), type = "scatter", mode = "lines+markers")
    p |> layout(xaxis = list(title = ""), yaxis = list(title = if (y == "pct_any") "% of districts" else "Days per district"))
  }
  output$tr_nat <- renderPlotly(line_plot(trends$national[hazard == input$tr_hazard][order(year)], input$tr_metric))
  output$tr_reg <- renderPlotly(line_plot(trends$region[hazard == input$tr_hazard][order(group, year)], "mean_days", "group"))
  output$tr_urb <- renderPlotly(line_plot(trends$urbanicity[hazard == input$tr_hazard][order(group, year)], "mean_days", "group"))
  output$tr_obsexp <- renderPlotly({
    o <- ovl$seasonal[scope == paste("CONUS", TREND_WINDOW)]
    pr <- ovl$seasonal_pairs
    d <- rbind(data.table(measure = c("Any 2 or more hazards", "Any 3 or more hazards"), observed = c(o$obs_2plus, o$obs_3plus),
                          annual = c(o$ratio_2plus_annual, o$ratio_3plus_annual), month = c(o$ratio_2plus_month, o$ratio_3plus_month)),
               data.table(measure = pair_names(pr$pair), observed = pr$observed_days, annual = pr$ratio_annual, month = pr$ratio_month))
    d <- d[observed > 0.01 & annual > 0]
    d <- d[order(annual)]
    d[, measure := factor(measure, levels = measure)]
    plot_ly(d, y = ~measure, x = ~annual, type = "bar", orientation = "h", name = "Random days of the year", marker = list(color = "#1f5f8b"),
            hovertext = ~sprintf("%s: %.2f times as often as random days of the year", measure, annual), hoverinfo = "text") |>
      add_trace(x = ~month, name = "Random days in the same month", marker = list(color = "#9bb8cf"),
                hovertext = ~sprintf("%s: %.2f times as often as random days in the same month", measure, month)) |>
      layout(barmode = "group", xaxis = list(title = "Times as often as expected", type = "log"), yaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.15, traceorder = "normal"),
             shapes = list(list(type = "line", x0 = 1, x1 = 1, y0 = -0.5, y1 = nrow(d) - 0.5, line = list(dash = "dash", color = "#888888"))),
             margin = list(l = 110, r = 40))
  })
  # ---------------- Overlapping hazards ----------------
  pair_names <- function(x) {
    x <- gsub("\\btc\\b", "cyclone-associated strong wind", x)
    x <- gsub("\\bburn\\b", "wildfire burn", x)
    x <- sub("^heat", "extreme heat", x)
    x <- gsub(" \\+ ", " and ", x)
    paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
  }
  output$ol_pairs <- renderPlotly({
    d <- copy(trends$obs_exp_pairs)[observed_days >= 0.01]
    d[, lab := pair_names(pair)]
    d <- d[order(observed_days)]
    d[, lab := factor(lab, levels = lab)]
    plot_ly(d, y = ~lab, x = ~observed_days, type = "bar", orientation = "h", marker = list(color = "#1f5f8b"),
            text = ~sprintf("%.2f", observed_days), textposition = "outside", cliponaxis = FALSE,
            hovertext = ~sprintf("%s: %.2f days a year (%.1f times as often as random days of the year)", lab, observed_days, ratio), hoverinfo = "text") |>
      layout(xaxis = list(title = "Days a year in the average district", range = c(0, max(d$observed_days) * 1.18)),
             yaxis = list(title = ""), margin = list(l = 10, r = 20))
  })
  output$ol_region <- renderPlotly({
    d <- trends$obs_exp[scope %in% c("Midwest", "Northeast", "South", "West")]
    d <- merge(d, ovl$seasonal_region[, .(scope = region, ratio_month = ratio_2plus_month)], by = "scope")[order(obs_2plus)]
    d[, scope := factor(scope, levels = scope)]
    plot_ly(d, y = ~scope, x = ~obs_2plus, type = "bar", orientation = "h", marker = list(color = "#1f5f8b"),
            text = ~sprintf("%.1f days (%.1f×, %.1f× within month)", obs_2plus, ratio_2plus, ratio_month), textposition = "outside", cliponaxis = FALSE,
            hoverinfo = "text", hovertext = ~sprintf("%s: %.2f days a year, %.1f times as often as on random days of the year", scope, obs_2plus, ratio_2plus)) |>
      layout(xaxis = list(title = "Days a year with two or more hazards", range = c(0, max(d$obs_2plus) * 1.7)),
             yaxis = list(title = ""), margin = list(l = 10, r = 20))
  })
  output$ol_urban <- renderPlotly({
    d <- trends$urbanicity[hazard == "at2" & year %in% avg_years, .(days = mean(mean_days)), by = group][order(days)]
    d[, group := factor(group, levels = group)]
    plot_ly(d, y = ~group, x = ~days, type = "bar", orientation = "h", marker = list(color = "#1f5f8b"),
            text = ~sprintf("%.1f days", days), textposition = "outside", cliponaxis = FALSE, hoverinfo = "text",
            hovertext = ~sprintf("%s: %.2f days a year", group, days)) |>
      layout(xaxis = list(title = "Days a year with two or more hazards", range = c(0, max(d$days) * 1.3)),
             yaxis = list(title = ""), margin = list(l = 10, r = 20))
  })
  output$ol_ratio_year <- renderPlotly({
    d <- ovl$seasonal[scope == "CONUS" & !is.na(year)][order(year)]
    plot_ly(d, x = ~year, y = ~ratio_2plus_annual, type = "scatter", mode = "lines+markers", name = "Random days of the year",
            line = list(color = "#1f5f8b"), marker = list(color = "#1f5f8b"), hoverinfo = "text",
            hovertext = ~sprintf("%d: %.2f times as often as random days of the year", year, ratio_2plus_annual)) |>
      add_trace(y = ~ratio_2plus_month, name = "Random days in the same month", line = list(color = "#9bb8cf"), marker = list(color = "#9bb8cf"),
                hovertext = ~sprintf("%d: %.2f times as often as random days in the same month", year, ratio_2plus_month)) |>
      layout(xaxis = list(title = ""), yaxis = list(title = "Times as often as expected", rangemode = "tozero"),
             legend = list(orientation = "h", y = -0.12),
             shapes = list(list(type = "line", x0 = min(d$year), x1 = max(d$year), y0 = 1, y1 = 1, line = list(dash = "dash", color = "#888888"))))
  })
  cal_cols <- c(days_heat = "Extreme heat", days_ozone = "High ozone", days_smoke = "Wildfire smoke", days_tc = "Cyclone-associated strong wind",
                days_burn = "Wildfire burn", days_2plus = "2 or more hazards", days_3plus = "3 or more hazards")
  cal_outcomes <- c("Heat" = "Extreme heat", "Ozone >=70 ppb" = "High ozone", "Smoke >0 ug/m3" = "Wildfire smoke", "Cyclone-associated strong wind" = "Cyclone-associated strong wind",
                    "Wildfire burn" = "Wildfire burn", "At least 2 hazards" = "2 or more hazards", "At least 3 hazards" = "3 or more hazards")
  win_cols <- c(calendar = "#1f5f8b", aug_jun = "#7fb2d5", sep_may = "#d95f02")
  kept_long <- function() {
    d <- melt(wm[window %in% names(cal_windows), c("window", names(cal_cols)), with = FALSE], id.vars = "window", variable.name = "col", value.name = "days")
    d[, kept := 100 * days / days[window == "calendar"], by = col]
    d[, `:=`(hazard = factor(cal_cols[as.character(col)], levels = rev(cal_cols)), win = factor(cal_windows[window], levels = cal_windows))]
    d
  }
  output$ol_school <- renderPlotly({
    d <- kept_long()[window == "sep_may"]
    plot_ly(d, y = ~hazard, x = ~kept, type = "bar", orientation = "h", marker = list(color = "#d95f02"),
            text = ~sprintf("%.0f%%", kept), textposition = "outside", cliponaxis = FALSE, hoverinfo = "text",
            hovertext = ~sprintf("%s: %.2f days from September to May (%.0f%% of the calendar-year total)", hazard, days, kept)) |>
      layout(xaxis = list(title = "September to May days as a share of calendar-year days (%)", range = c(0, 100)), yaxis = list(title = ""),
             margin = list(l = 10, r = 30))
  })
  output$cal_means <- renderDT({
    d <- dcast(kept_long(), hazard ~ win, value.var = "days")
    d <- d[order(-as.integer(hazard))]
    d[, `Reduction, September to May` := sprintf("%.0f%%", 100 * (1 - `September to May` / `Calendar year`))]
    for (w in cal_windows) set(d, j = w, value = signif(d[[w]], 3))
    setnames(d, "hazard", "Hazard")
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 10))
  })
  output$cal_kept <- renderPlotly({
    d <- kept_long()[window != "calendar"]
    plot_ly(d, y = ~hazard, x = ~kept, color = ~win, colors = unname(win_cols[c("aug_jun", "sep_may")]), type = "bar", orientation = "h",
            hoverinfo = "text", hovertext = ~sprintf("%s, %s: %.0f%% of calendar-year days", hazard, win, kept)) |>
      layout(barmode = "group", xaxis = list(title = "Share of calendar-year days (%)", range = c(0, 100)), yaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.28, traceorder = "reversed"))
  })
  output$cal_race_plot <- renderPlotly({
    d <- ovl$window_race[term == input$cal_race & window %in% names(cal_windows) & outcome %in% names(cal_outcomes)]
    validate(need(nrow(d) > 0, "No estimates for this group."))
    d[, `:=`(hazard = factor(cal_outcomes[outcome], levels = rev(cal_outcomes)), win = factor(cal_windows[window], levels = rev(cal_windows)))]
    setorder(d, win)   # plotly takes the error bars in row order, so rows follow the order of the colours
    plot_ly(d, x = ~estimate_per10, y = ~hazard, color = ~win, colors = unname(rev(win_cols)), type = "scatter", mode = "markers",
            marker = list(size = 9), error_x = list(type = "data", array = ci_half(d$se_per10, d$state_clusters)),
            hoverinfo = "text", hovertext = ~sprintf("%s, %s: %.3f days a year per 10 points (adjusted p %.2g)", hazard, win, estimate_per10, q_bh)) |>
      layout(xaxis = list(title = "Extra hazard days a year per 10-percentage-point increase in enrollment share", zeroline = TRUE),
             yaxis = list(title = ""), legend = list(orientation = "h", y = -0.2, traceorder = "reversed"), margin = list(l = 10))
  })
  output$cal_ratio <- renderPlotly({
    d <- wr[window %in% names(cal_windows)]
    d[, win := factor(cal_windows[window], levels = cal_windows)]
    plot_ly(d, x = ~win, y = ~ratio_2plus_month, type = "bar", marker = list(color = unname(win_cols[d$window])),
            text = ~sprintf("%.2f×", ratio_2plus_month), textposition = "outside", cliponaxis = FALSE, hoverinfo = "text",
            hovertext = ~sprintf("%s: %.2f times as often as random days in the same month (%.2f observed days a year)", win, ratio_2plus_month, obs_2plus)) |>
      layout(yaxis = list(title = "Observed ÷ expected (same month)", range = c(0, max(d$ratio_2plus_month) * 1.25)), xaxis = list(title = ""),
             shapes = list(list(type = "line", x0 = -0.5, x1 = 2.5, y0 = 1, y1 = 1, line = list(dash = "dash", color = "#888888"))))
  })
  output$cal_trend <- renderPlotly({
    d <- ovl$window_trends[window %in% c("calendar", "sep_may") & outcome %in% names(cal_outcomes)]
    d[, `:=`(hazard = factor(cal_outcomes[outcome], levels = rev(cal_outcomes)), win = factor(cal_windows[window], levels = rev(cal_windows[c("calendar", "sep_may")])))]
    setorder(d, win)   # plotly takes the error bars in row order, so rows follow the order of the colours
    plot_ly(d, y = ~hazard, x = ~estimate, color = ~win, colors = unname(rev(win_cols[c("calendar", "sep_may")])), type = "bar", orientation = "h",
            error_x = list(type = "data", array = ci_half(d$se, d$state_clusters), color = "#444444"),
            hoverinfo = "text", hovertext = ~sprintf("%s, %s: %+.2f days a year", hazard, win, estimate)) |>
      layout(barmode = "group", xaxis = list(title = "Change in days per year"), yaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.2, traceorder = "reversed"), margin = list(l = 10))
  })

  win <- copy(trends$windows)[, years := sub(" .*", "", window)]
  output$tr_win <- renderPlotly({
    d <- win[years %in% c(TREND_WINDOW, COMPARE_WINDOW)]
    d[, hazard := factor(hazard, levels = rev(unique(win$hazard)))]
    d[, years := factor(years, levels = c(COMPARE_WINDOW, TREND_WINDOW))]
    setorder(d, years)   # plotly takes the error bars in row order, so rows follow the order of the colours
    plot_ly(d, y = ~hazard, x = ~slope_days_per_year, color = ~years, colors = c("#9bb8cf", "#1f5f8b"),
            type = "bar", orientation = "h",
            error_x = list(type = "data", array = ci_half(d$std_error, d$state_clusters), color = "#444444"),
            hovertext = ~sprintf("%s, %s: %+.2f days per year", hazard, years, slope_days_per_year), hoverinfo = "text") |>
      layout(barmode = "group", xaxis = list(title = "Change in days per year", zeroline = TRUE),
             yaxis = list(title = ""), legend = list(orientation = "h", y = 1.08, traceorder = "reversed"),
             margin = list(l = 150))
  })
  output$tr_fe <- renderDT({
    d <- win[years %in% c(TREND_WINDOW, COMPARE_WINDOW),
             .(cell = sprintf("%+.2f (%+.2f to %+.2f)", slope_days_per_year, ci_low, ci_high)), by = .(Hazard = hazard, years)]
    d <- dcast(d, Hazard ~ years, value.var = "cell")[match(unique(win$hazard), Hazard)]
    setcolorder(d, c("Hazard", TREND_WINDOW, COMPARE_WINDOW))
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 20))
  })

  # ---------------- Disparities ----------------
  disp_coefs <- reactive({
    h <- model_hazard[[input$dp_hazard]]
    m <- input$dp_model
    if (m %in% c("state_year_fe", "district_fe")) {
      mn <- if (m == "state_year_fe") "state_year_fe" else "district_fe_state_year_fe"
      d <- disp$race[model_name == mn & outcome == h & group_name == "National" & !grepl(":", term),
                     .(term, estimate, se = std_error, q = q_bh, state_clusters)]
    } else {
      spec_sel <- switch(m, main = "Main: state-year FE + log(pop density)", county = "county FE + state-year FE",
                         poverty = "+ child poverty share", unified = "unified districts only", area = "+ log district area")
      d <- disp$robust[spec == spec_sel & outcome == h, .(term, estimate, se, q = p, state_clusters)]
    }
    d[, `:=`(estimate = estimate / 10, se = se / 10)]   # per 10 percentage points
    d[, race := race_from_term(term)][!is.na(race)]
  })
  output$dp_coef <- renderPlotly({
    d <- disp_coefs()
    validate(need(nrow(d) > 0, "No estimates for this combination."))
    d[, group := race_labels[race]]
    plot_ly(d, x = ~estimate, y = ~group, type = "scatter", mode = "markers",
            error_x = list(type = "data", array = ci_half(d$se, d$state_clusters)), marker = list(size = 10)) |>
      layout(xaxis = list(title = list(text = "Extra hazard days a year per 10 percentage points", standoff = 10), zeroline = TRUE, automargin = TRUE),
             yaxis = list(title = "", automargin = TRUE), margin = list(b = 60, l = 10, r = 20))
  })
  output$dp_geo <- renderPlotly({
    h <- model_hazard[[input$dp_hazard]]
    specs <- c("Main: state-year FE + log(pop density)" = "Same state (main)", "county FE + state-year FE" = "Same county",
               "+ child poverty share" = "Main, adjusted for child poverty")
    d <- disp$robust[spec %in% names(specs) & outcome == h, .(term, spec, estimate = estimate / 10, se = se / 10, state_clusters)]
    d[, race := race_from_term(term)]
    d <- d[!is.na(race)]
    validate(need(nrow(d) > 0, "No estimates for this hazard."))
    d[, group := race_labels[race]]
    d[, comparison := factor(specs[spec], levels = rev(unname(specs)))]
    setorder(d, comparison)   # plotly takes the error bars in row order, so rows follow the order of the colours
    plot_ly(d, x = ~estimate, y = ~group, color = ~comparison, colors = c("#9bb8cf", "#d95f02", "#1f5f8b"),
            type = "scatter", mode = "markers", marker = list(size = 9),
            error_x = list(type = "data", array = ci_half(d$se, d$state_clusters)),
            hovertext = ~sprintf("%s, %s: %.3f days a year per 10 points", group, comparison, estimate), hoverinfo = "text") |>
      layout(xaxis = list(title = "Extra hazard days a year per 10 percentage points", zeroline = TRUE), yaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.25, traceorder = "reversed"), margin = list(l = 10, r = 20))
  })
  output$dp_year <- renderPlotly({
    h <- model_hazard[[input$dp_hazard]]
    specs <- setNames(c("Same state and year (main)", "Same state only"), c("State-by-year FE + log density", WID_STATE))
    d <- ovl$widening[outcome == h & spec %in% names(specs)]
    validate(need(nrow(d) > 0, "No estimates for this hazard."))
    d[, group := c(Hispanic = "Hispanic", Black = "Black", Asian = "Asian", AIAN = "American Indian / Alaska Native")[race]]
    d[, comparison := factor(specs[spec], levels = specs)]
    setorder(d, comparison)   # plotly takes the error bars in row order, so rows follow the order of the colours
    plot_ly(d, x = ~group, y = ~estimate_per10, color = ~comparison, colors = c("#1f5f8b", "#c6d6e3"), type = "bar",
            error_y = list(type = "data", array = ci_half(d$se_per10, d$state_clusters), color = "#444444"),
            hovertext = ~sprintf("%s, %s: %.4f days a year per 10 points (adjusted p %.2g)", group, comparison, estimate_per10, q_bh), hoverinfo = "text") |>
      layout(barmode = "group", yaxis = list(title = "Change in the disparity per year (days per 10 points)"), xaxis = list(title = ""),
             legend = list(orientation = "h", y = -0.2))
  })
  output$dp_strat <- renderPlotly({
    h <- model_hazard[[input$dp_hazard]]
    d <- copy(disp$strat[outcome == h & grepl("^race_", term)])[, `:=`(estimate = estimate / 10, std_error = std_error / 10)]
    d[, group := race_labels[race_from_term(term)]]
    d <- d[!is.na(group)]
    validate(need(nrow(d) > 0, "No stratified estimates for this hazard."))
    stars <- function(p) fcase(p < 0.001, "***", p < 0.01, "**", p < 0.05, "*", default = "")
    d[, lab := sprintf("%.3f%s", estimate, stars(p_value))]
    d[, hov := sprintf("%s, %s: %.3f (standard error %.3f), adjusted p = %.3g", group, group_value, estimate, std_error, q_bh)]
    cap <- quantile(abs(d$estimate), 0.9, na.rm = TRUE)
    d[, z := pmax(pmin(estimate, cap), -cap)]
    plot_ly(d, x = ~group_value, y = ~group, z = ~z, zmin = -cap, zmax = cap,
            type = "heatmap", colors = c("#4393c3", "#f7f7f7", "#d6604d"), text = ~hov, hoverinfo = "text",
            showscale = FALSE) |>
      add_annotations(data = d, x = ~group_value, y = ~group, text = ~lab, showarrow = FALSE, font = list(size = 10)) |>
      layout(xaxis = list(title = ""), yaxis = list(title = ""))
  })

  # ---------------- Finance ----------------
  coef_dot <- function(d, xlab) {
    d[, sig := sig_label(q_bh)]
    setorder(d, sig)   # plotly takes the error bars in row order, so rows follow the order of the colours
    plot_ly(d, x = ~estimate, y = ~outcome_label, color = ~sig, colors = c("#999999", "#1f5f8b"),
            type = "scatter", mode = "markers", marker = list(size = 10),
            error_x = list(type = "data", array = ci_half(d$se, d$state_clusters), color = "#999999")) |>
      layout(xaxis = list(title = xlab, zeroline = TRUE), yaxis = list(title = ""),
             legend = list(orientation = "h", x = 0, y = 1.1), margin = list(t = 40))
  }
  fin_sel <- reactive({
    h <- model_hazard[[input$fn_hazard]]
    if (input$fn_scope == "National") fin$national[hazard_label == h]
    else fin$strat[hazard_label == h & strata_value == input$fn_scope]
  })
  output$fn_coef <- renderPlotly(coef_dot(copy(fin_sel()), "2020 dollars per pupil per hazard day"))
  output$fc_plot <- renderPlotly({
    d <- copy(ovl$finance_checks[hazard == input$fc_hazard])
    lv <- c("State and year FE (main)", "State-by-year FE", "County and year FE", "State and year FE, without 2012", "County and year FE, without 2012")
    nice <- c("State and year (main)", "State-by-year", "County and year", "State and year, without 2012", "County and year, without 2012")
    d[, comparison := factor(nice[match(spec_label, lv)], levels = rev(nice))]
    d[, sig := sig_label(q)]
    d[, txt := sprintf("%s, %s: %+.1f dollars per pupil (adjusted p %.2g)", outcome_label, comparison, estimate, q)]
    g <- ggplot(d, aes(x = estimate, y = comparison, colour = sig, text = txt)) +
      geom_vline(xintercept = 0, colour = "#bbbbbb") +
      geom_errorbarh(aes(xmin = estimate - ci_half(se, state_clusters), xmax = estimate + ci_half(se, state_clusters)), height = 0, colour = "#999999") +
      geom_point(size = 2.6) +
      facet_wrap(~outcome_label, ncol = 1, scales = "free_x") +
      scale_colour_manual(values = c("Does not hold after correction" = "#999999", "Holds after correcting for multiple tests" = "#1f5f8b"), name = NULL) +
      labs(x = "2020 dollars per pupil per hazard day", y = NULL) +
      theme_minimal(base_size = 12)
    ggplotly(g, tooltip = "text") |> layout(legend = list(orientation = "h", y = 1.08))
  })
  output$bw_plot <- renderPlotly({
    d <- copy(ovl$finance_between_within[model == "mundlak" & hazard == "primary_days_atleast_3_hazards"])
    validate(need(nrow(d) > 0, "Between-district and within-district estimates are not available."))
    d[, part := fifelse(startsWith(term, "between"), "Between districts (per day of average exposure)", "Within a district (per extra day in a year)")]
    d[, sig := sig_label(q)]
    d[, txt := sprintf("%s, %s: %+.0f dollars per pupil (adjusted p %.2g)", outcome_label, part, estimate, q)]
    g <- ggplot(d, aes(x = estimate, y = outcome_label, colour = part, text = txt)) +
      geom_vline(xintercept = 0, colour = "#bbbbbb") +
      geom_errorbarh(aes(xmin = estimate - ci_half(se, state_clusters), xmax = estimate + ci_half(se, state_clusters)), height = 0, position = position_dodge(width = 0.5)) +
      geom_point(size = 2.6, position = position_dodge(width = 0.5)) +
      scale_colour_manual(values = c("Between districts (per day of average exposure)" = "#1f5f8b", "Within a district (per extra day in a year)" = "#d95f02"), name = NULL) +
      labs(x = "2020 dollars per pupil", y = NULL) + theme_minimal(base_size = 12)
    ggplotly(g, tooltip = "text") |> layout(legend = list(orientation = "h", y = -0.2))
  })
  fc_outcomes <- c("rev_state_pp", "rev_local_prop_tax_pp", "outlay_capital_total_pp", "debt_longterm_issued_pp", "rev_total_pp")
  output$fn_table <- renderDT({
    d <- fin_sel()[, .(Outcome = outcome_label, Estimate = round(estimate, 2), SE = round(se, 2),
                       `p-value` = signif(p, 2), `Adjusted p (BH)` = signif(q_bh, 2), `District-years` = n_obs)]
    datatable(d, rownames = FALSE, options = list(dom = "t", pageLength = 20))
  })
  output$fr_table <- renderDT({
    h <- model_hazard[[input$fr_hazard]]
    d <- fin$race[hazard_label == h & race_label != "white",
                  .(Outcome = outcome_label, Group = nice_race(race_label), Interaction = round(interaction_estimate, 1),
                    SE = round(interaction_se, 1), `Adjusted p (BH)` = signif(q_bh, 2))]
    datatable(d, rownames = FALSE, filter = "top", options = list(pageLength = 15))
  })
  output$fa_coef <- renderPlotly({
    validate(need(nrow(fin$dcd) > 0, "Funding gap models are not available."))
    coef_dot(copy(fin$dcd[hazard_label == model_hazard[[input$fa_hazard]]]), "Change per hazard day")
  })
  output$fa_race <- renderDT({
    validate(need(nrow(fin$dcd_race) > 0, "Funding gap race interactions are not available."))
    d <- fin$dcd_race[hazard_label == model_hazard[[input$fa_hazard]] & race_label != "white",
                      .(Outcome = outcome_label, Group = nice_race(race_label), Interaction = signif(interaction_estimate, 3),
                        SE = signif(interaction_se, 2), `Adjusted p (BH)` = signif(q_bh, 2))]
    datatable(d, rownames = FALSE, options = list(pageLength = 20, dom = "tp"))
  })
  output$fx_plot <- renderPlotly({
    d <- fin$explorer[hazard == input$fx_hazard]
    validate(need(input$fx_var %in% names(d), "This measure is not available."))
    plot_ly(d[order(quartile, year)], x = ~year, y = as.formula(paste0("~", input$fx_var)), color = ~quartile,
            type = "scatter", mode = "lines+markers") |>
      layout(xaxis = list(title = ""), yaxis = list(title = "Median district, 2020 dollars per pupil"),
             legend = list(title = list(text = "Exposure group")))
  })

  # ---------------- Downloads ----------------
  dl_subset <- reactive({
    d <- dy[year >= input$dl_years[1] & year <= input$dl_years[2]]
    if (length(input$dl_states)) d <- d[state %in% input$dl_states]
    d[, c("join_id", "district_name", "state", "st", "region", "urbanicity", "year", setdiff(dict$column, c("join_id", "district_name", "state", "st", "region", "urbanicity", "year"))), with = FALSE]
  })
  output$dl_count <- renderText(sprintf("%s rows selected", format(nrow(dl_subset()), big.mark = ",")))
  output$dl_panel <- downloadHandler(
    filename = function() sprintf("school_district_hazards_%s_%s.csv", input$dl_years[1], input$dl_years[2]),
    content = function(file) fwrite(dl_subset(), file)
  )
  output$dl_results <- downloadHandler(
    filename = function() paste0(gsub("[^a-z0-9]+", "_", tolower(input$dl_table)), ".csv"),
    content = function(file) fwrite(result_tables[[input$dl_table]](), file)
  )
  output$dl_dict <- downloadHandler(filename = "data_dictionary.csv", content = function(file) fwrite(dict, file))
  output$dl_geo <- downloadHandler(
    filename = "school_district_boundaries_2023_simplified.geojson",
    content = function(file) sf::st_write(districts[, c("join_id", "district_name", "state")], file, driver = "GeoJSON", quiet = TRUE)
  )
  output$dict_table <- renderDT(datatable(dict, rownames = FALSE, class = "compact stripe", options = list(pageLength = 30, dom = "t", scrollX = TRUE)))
  page_download <- function(tables) downloadHandler(
    filename = function() paste0(gsub("[^a-z0-9]+", "_", tolower(tables[1])), ".csv"),
    content = function(file) fwrite(rbindlist(lapply(tables, function(t) copy(result_tables[[t]]())[, table := t]), fill = TRUE), file)
  )
  output$dl_page_overlap <- page_download(c("Trends: how often hazards coincide compared with chance", "Overlapping hazards: observed and expected, across the year and within months",
                                            "Overlapping hazards: pairs, across the year and within months", "Overlapping hazards: regions, across the year and within months"))
  output$dl_page_calendar <- page_download(c("School calendar: average hazard days in each window", "School calendar: average hazard days in each window, by year",
                                             "School calendar: trends in each window", "School calendar: disparities in each window", "School calendar: co-occurrence in each window"))
  output$dl_page_trends  <- page_download(c("Trends: national averages by year", "Trends: yearly change per hazard, by year window"))
  output$dl_page_disp    <- page_download(c("Disparities: estimates for each model", "Disparities: robustness checks (county, poverty, size)"))
  output$dl_page_fin     <- page_download(c("Finance: hazards and revenue, all districts", "Finance: race interactions"))
  output$dl_page_dcd     <- page_download(c("Funding adequacy: hazards and the funding gap", "Funding adequacy: race interactions"))


  # ---------------- Ozone data ----------------
  oz_fill <- function(product, yr_sel, pal) {
    vals <- oz_vals[J(as.integer(yr_sel)), c("join_id", product), with = FALSE]
    setnames(vals, 2, "v")
    cols <- pal(vals[match(districts$join_id, join_id)]$v); cols[is.na(cols)] <- "#eeeeee"
    cols
  }
  oz_map_base <- function(id, input_id, default) renderLeaflet({
    p0 <- isolate(input[[input_id]]) %||% default
    y0 <- isolate(input$oz_year) %||% "0"
    pal0 <- oz_pal_for(c(isolate(input$oz_left) %||% "liu", isolate(input$oz_right) %||% "wang"), y0)
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas) |> setView(-97, 38.5, 4) |>
      addLegend("bottomright", pal = pal0, values = c(0, 20), opacity = 0.9, title = HTML(paste0(oz_names[[p0]], "<br>ozone days")), labFormat = labelFormat(digits = 1, between = " to ")) |>
      add_districts(oz_fill(p0, y0, pal0), weight = 0.1, color = "#888888", fillOpacity = 0.85,
                    js = restyle_js(paste0("restyle_", id)), ready = paste0(id, "_ready"))
  })
  output$oz_map_left  <- oz_map_base("oz_map_left", "oz_left", "liu")
  output$oz_map_right <- oz_map_base("oz_map_right", "oz_right", "wang")
  oz_restyle <- function(id, product) {
    pal <- oz_pal_for(c(input$oz_left, input$oz_right), input$oz_year)
    session$sendCustomMessage(paste0("restyle_", id), list(ids = districts$join_id, colors = oz_fill(product, input$oz_year, pal)))
    leafletProxy(id) |> clearControls() |>
      addLegend("bottomright", pal = pal, values = c(0, 20), opacity = 0.9, title = HTML(paste0(oz_names[[product]], "<br>ozone days")), labFormat = labelFormat(digits = 1, between = " to "))
  }
  observeEvent(list(input$oz_map_left_ready, input$oz_left, input$oz_year, input$oz_right), { req(input$oz_map_left_ready, input$oz_left, input$oz_year); oz_restyle("oz_map_left", input$oz_left) }, ignoreInit = TRUE)
  observeEvent(list(input$oz_map_right_ready, input$oz_right, input$oz_year, input$oz_left), { req(input$oz_map_right_ready, input$oz_right, input$oz_year); oz_restyle("oz_map_right", input$oz_right) }, ignoreInit = TRUE)

  output$oz_monitor <- renderPlotly({
    d <- melt(oz$monitor[scope %in% c("CONUS", "West", "South", "Midwest", "Northeast")], id.vars = "scope",
              measure.vars = c("hit_rate_liu_ge70", "hit_rate_wang_ge70"), variable.name = "product", value.name = "rate")
    d[, product := fifelse(product == "hit_rate_liu_ge70", "Liu et al.", "Wang et al.")]
    d[, scope := factor(fifelse(scope == "CONUS", "All US", scope), levels = c("All US", "West", "South", "Midwest", "Northeast"))]
    plot_ly(d, x = ~scope, y = ~100 * rate, color = ~product, colors = c("#1f5f8b", "#d95f02"), type = "bar",
            text = ~sprintf("%.0f%%", 100 * rate), textposition = "outside", hoverinfo = "text") |>
      layout(barmode = "group", yaxis = list(title = "Monitor exceedance days identified (%)", range = c(0, 100)), xaxis = list(title = ""),
             legend = list(orientation = "h", y = 1.12)) |> config(displayModeBar = FALSE)
  })
  output$oz_scatter <- renderPlotly({
    d <- oz_scatter_data
    mx <- max(d$liu, d$wang)
    plot_ly(d, x = ~wang, y = ~liu, type = "scatter", mode = "markers", marker = list(size = 4, color = "#1f5f8b", opacity = 0.4),
            text = ~sprintf("%s, %s<br>Liu %.1f, Wang %.1f", district_name, state, liu, wang), hoverinfo = "text") |>
      add_lines(x = c(0, mx), y = c(0, mx), line = list(color = "#999999", dash = "dash"), inherit = FALSE, hoverinfo = "none") |>
      layout(showlegend = FALSE, xaxis = list(title = "Wang et al., ozone days a year"), yaxis = list(title = "Liu et al., ozone days a year")) |>
      config(displayModeBar = FALSE)
  })
  output$oz_trend <- renderPlotly({
    d <- copy(oz$yearly)[, name := oz_names[as.character(product)]]
    plot_ly(d, x = ~year, y = ~mean_days, color = ~name, colors = unname(oz_cols[c("liu", "liumax", "wang")][order(oz_names)]),
            type = "scatter", mode = "lines+markers") |>
      layout(yaxis = list(title = "Ozone days per district"), xaxis = list(title = ""), legend = list(orientation = "h", y = 1.15)) |>
      config(displayModeBar = FALSE)
  })
  output$oz_coefs <- renderPlot({
    d <- copy(oz$coefs)[, `:=`(lo = estimate - ci_half(se, state_clusters), hi = estimate + ci_half(se, state_clusters),
                              name = factor(oz_names[product], levels = rev(oz_names)))]
    d[, qlab := fifelse(q < 0.001, "q<0.001", sprintf("q=%.2g", q))]
    d[, label := factor(nice_units(label), levels = nice_units(unique(oz$coefs$label)))]
    # Room to the right of each panel for the q labels
    pad <- d[, .(x = max(hi) + 0.45 * (max(hi) - min(lo, 0)), name = name[1]), by = label]
    ggplot(d, aes(x = estimate, y = name, colour = product)) +
      geom_vline(xintercept = 0, colour = "#bbbbbb") +
      geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, orientation = "y", colour = "#555555") +
      geom_point(size = 3) +
      geom_text(aes(x = hi, label = qlab), hjust = -0.15, size = 3.1, colour = "#555555") +
      geom_blank(data = pad, aes(x = x, y = name), inherit.aes = FALSE) +
      facet_wrap(~ label, ncol = 1, scales = "free_x") +
      scale_colour_manual(values = oz_cols, guide = "none") +
      labs(x = NULL, y = NULL) +
      theme_minimal(base_size = 13) + theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.minor = element_blank(),
                                            panel.spacing.y = unit(1.2, "lines"), plot.margin = margin(5, 20, 5, 5))
  }, res = 96)
  output$dl_page_oz <- page_download(c("Ozone data: national averages under each measure", "Ozone data: agreement with EPA monitors", "Ozone data: key estimates under each measure"))

  # ---------------- Smoke data ----------------
  if (has_smoke) {
    sm_col <- function(product, metric) paste0(metric, "_", product)
    sm_fill <- function(product, yr_sel, metric, pal) {
      vals <- sm_vals[J(as.integer(yr_sel)), c("join_id", sm_col(product, metric)), with = FALSE]
      setnames(vals, 2, "v")
      cols <- pal(vals[match(districts$join_id, join_id)]$v); cols[is.na(cols)] <- "#eeeeee"
      cols
    }
    sm_legend <- function(product, metric) HTML(paste0(sm_names[[product]], "<br>", if (metric == "days_smoke_gt5") "days above 5 µg/m³" else "mean µg/m³"))
    sm_map_base <- function(id, input_id, default) renderLeaflet({
      p0 <- isolate(input[[input_id]]) %||% default
      y0 <- isolate(input$sm_year) %||% "0"
      m0 <- isolate(input$sm_metric) %||% "days_smoke_gt5"
      pal0 <- sm_pal_for(sm_col(c(isolate(input$sm_left) %||% "childs", isolate(input$sm_right) %||% "hu_gfed"), m0), y0, m0)
      leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
        addProviderTiles(providers$Esri.WorldGrayCanvas) |> setView(-97, 38.5, 4) |>
        addLegend("bottomright", pal = pal0, values = c(0, 1), opacity = 0.9, title = sm_legend(p0, m0), labFormat = labelFormat(digits = 1, between = " to ")) |>
        add_districts(sm_fill(p0, y0, m0, pal0), weight = 0.1, color = "#888888", fillOpacity = 0.85,
                      js = restyle_js(paste0("restyle_", id)), ready = paste0(id, "_ready"))
    })
    output$sm_map_left  <- sm_map_base("sm_map_left", "sm_left", "childs")
    output$sm_map_right <- sm_map_base("sm_map_right", "sm_right", "hu_gfed")
    sm_restyle <- function(id, product) {
      pal <- sm_pal_for(sm_col(c(input$sm_left, input$sm_right), input$sm_metric), input$sm_year, input$sm_metric)
      session$sendCustomMessage(paste0("restyle_", id), list(ids = districts$join_id, colors = sm_fill(product, input$sm_year, input$sm_metric, pal)))
      leafletProxy(id) |> clearControls() |>
        addLegend("bottomright", pal = pal, values = c(0, 1), opacity = 0.9, title = sm_legend(product, input$sm_metric), labFormat = labelFormat(digits = 1, between = " to "))
    }
    observeEvent(list(input$sm_map_left_ready, input$sm_left, input$sm_right, input$sm_year, input$sm_metric),
                 { req(input$sm_map_left_ready, input$sm_left, input$sm_year, input$sm_metric); sm_restyle("sm_map_left", input$sm_left) }, ignoreInit = TRUE)
    observeEvent(list(input$sm_map_right_ready, input$sm_left, input$sm_right, input$sm_year, input$sm_metric),
                 { req(input$sm_map_right_ready, input$sm_right, input$sm_year, input$sm_metric); sm_restyle("sm_map_right", input$sm_right) }, ignoreInit = TRUE)

    output$sm_station <- renderPlotly({
      req(nrow(smk$station) > 0)
      d <- copy(smk$station)[, name := c(childs = "Childs et al.", hu_gfed = "Hu et al., GFED", hu_qfed = "Hu et al., QFED",
                                        qiu_gc = "Qiu et al., GEOS-Chem", qiu_cmaq = "Qiu et al., CMAQ")[product]]
      d[, scope := factor(scope, levels = c("All US", "West", "East"))]
      plot_ly(d, x = ~scope, y = ~100 * hit_rate_gt5, color = ~name,
              colors = c("#1f5f8b", "#d95f02", "#e6ab02", "#66a61e", "#a6761d"), type = "bar",
              text = ~sprintf("%s: %.0f%% caught, r = %.2f on smoke days", name, 100 * hit_rate_gt5, r_smoke_days), hoverinfo = "text") |>
        layout(barmode = "group", yaxis = list(title = "Station days above 5 µg/m³ identified (%)", range = c(0, 100)), xaxis = list(title = ""),
               legend = list(orientation = "h", y = 1.18)) |> config(displayModeBar = FALSE)
    })
    output$sm_scatter <- renderPlotly({
      d <- sm_scatter_data
      mx <- max(d$childs, d$hu)
      plot_ly(d, x = ~hu, y = ~childs, type = "scatter", mode = "markers", marker = list(size = 4, color = "#1f5f8b", opacity = 0.4),
              text = ~sprintf("%s, %s<br>Childs %.2f, Hu %.2f", district_name, state, childs, hu), hoverinfo = "text") |>
        add_lines(x = c(0, mx), y = c(0, mx), line = list(color = "#999999", dash = "dash"), inherit = FALSE, hoverinfo = "none") |>
        layout(showlegend = FALSE, xaxis = list(title = "Hu et al. (GFED), mean µg/m³"), yaxis = list(title = "Childs et al., mean µg/m³")) |>
        config(displayModeBar = FALSE)
    })
    output$sm_trend <- renderPlotly({
      v <- if (input$sm_metric == "days_smoke_gt5") "days_gt5" else "mean_pm"
      d <- copy(smk$yearly)[product %in% names(sm_names)][, `:=`(name = sm_names[product], y = get(v))]
      plot_ly(d, x = ~year, y = ~y, color = ~name, colors = unname(sm_cols[names(sm_names)][order(sm_names)]),
              type = "scatter", mode = "lines+markers") |>
        layout(yaxis = list(title = names(sm_metrics)[sm_metrics == input$sm_metric]), xaxis = list(title = ""), legend = list(orientation = "h", y = 1.15)) |>
        config(displayModeBar = FALSE)
    })
    output$sm_coefs <- renderPlot({
      lab <- c(sm_names, hms = "NOAA HMS plumes")
      d <- copy(smk$coefs)[, `:=`(lo = estimate - ci_half(se, state_clusters), hi = estimate + ci_half(se, state_clusters),
                                 name = factor(lab[product], levels = rev(lab)))]
      d[, qlab := fifelse(q < 0.001, "q<0.001", sprintf("q=%.2g", q))]
      d[, label := factor(nice_units(label), levels = nice_units(unique(smk$coefs$label)))]
      pad <- d[, .(x = max(hi) + 0.45 * (max(hi) - min(lo, 0)), name = name[1]), by = label]
      ggplot(d, aes(x = estimate, y = name, colour = product)) +
        geom_vline(xintercept = 0, colour = "#bbbbbb") +
        geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, orientation = "y", colour = "#555555") +
        geom_point(size = 3) +
        geom_text(aes(x = hi, label = qlab), hjust = -0.15, size = 3.1, colour = "#555555") +
        geom_blank(data = pad, aes(x = x, y = name), inherit.aes = FALSE) +
        facet_wrap(~ label, ncol = 3, scales = "free", labeller = label_wrap_gen(34)) +
        scale_colour_manual(values = sm_cols, guide = "none") +
        labs(x = NULL, y = NULL) +
        theme_minimal(base_size = 13) + theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.minor = element_blank(),
                                              panel.spacing.y = unit(1.6, "lines"), panel.spacing.x = unit(1.4, "lines"), plot.margin = margin(5, 20, 5, 5))
    }, res = 96)
    output$dl_page_sm <- page_download(c("Smoke data: national averages under each product", "Smoke data: agreement with station smoke estimates, 2020",
                                         "Smoke data: agreement with Childs et al.", "Smoke data: key estimates under each product",
                                         "Smoke data: Childs et al. by centroid cell, area-weighted mean and highest cell"))
  }

  # ---------------- PM2.5 data ----------------
  if (has_pm25) {
    pm_pal <- function(metric) {
      br <- if (metric == "days_pm25_gt35") c(0, 0.5, 1, 2, 4, 8, 16, 400) else c(0, 1, 5, 10, 20, 40, 80, 400)
      colorBin("YlOrRd", domain = c(0, 400), bins = br, na.color = "#eeeeee", right = FALSE)
    }
    pm_fill <- function(measure, yr_sel, metric) {
      vals <- pm_vals[J(as.integer(yr_sel)), c("join_id", pm_col(measure, metric)), with = FALSE]
      setnames(vals, 2, "v")
      cols <- pm_pal(metric)(vals[match(districts$join_id, join_id)]$v); cols[is.na(cols)] <- "#eeeeee"
      cols
    }
    pm_legend <- function(measure) HTML(paste0(pm_measures[[measure]], "<br>days per year"))
    pm_map_base <- function(id, input_id, default) renderLeaflet({
      p0 <- isolate(input[[input_id]]) %||% default
      y0 <- isolate(input$pm_year) %||% "0"
      m0 <- isolate(input$pm_metric) %||% "days_pm25_gt15"
      leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
        addProviderTiles(providers$Esri.WorldGrayCanvas) |> setView(-97, 38.5, 4) |>
        addLegend("bottomright", pal = pm_pal(m0), values = c(0, 1), opacity = 0.9, title = pm_legend(p0)) |>
        add_districts(pm_fill(p0, y0, m0), weight = 0.1, color = "#888888", fillOpacity = 0.85,
                      js = restyle_js(paste0("restyle_", id)), ready = paste0(id, "_ready"))
    })
    output$pm_map_left  <- pm_map_base("pm_map_left", "pm_left", "ushighpm25")
    output$pm_map_right <- pm_map_base("pm_map_right", "pm_right", pm_right_default)
    pm_restyle <- function(id, measure) {
      session$sendCustomMessage(paste0("restyle_", id), list(ids = districts$join_id, colors = pm_fill(measure, input$pm_year, input$pm_metric)))
      leafletProxy(id) |> clearControls() |>
        addLegend("bottomright", pal = pm_pal(input$pm_metric), values = c(0, 1), opacity = 0.9, title = pm_legend(measure))
    }
    observeEvent(list(input$pm_map_left_ready, input$pm_left, input$pm_year, input$pm_metric),
                 { req(input$pm_map_left_ready, input$pm_left, input$pm_year, input$pm_metric); pm_restyle("pm_map_left", input$pm_left) }, ignoreInit = TRUE)
    observeEvent(list(input$pm_map_right_ready, input$pm_right, input$pm_year, input$pm_metric),
                 { req(input$pm_map_right_ready, input$pm_right, input$pm_year, input$pm_metric); pm_restyle("pm_map_right", input$pm_right) }, ignoreInit = TRUE)

    output$pm_monitor <- renderPlotly({
      m <- pm_mon[product %in% names(pm_names)]
      d <- rbind(m[, .(measure = product, threshold = "Days above 35 µg/m³", caught = share_monitor_gt35_flagged, confirmed = share_product_gt35_confirmed)],
                 m[, .(measure = paste0(product, "max"), threshold = "Days above 35 µg/m³", caught = share_monitor_gt35_flagged_max, confirmed = share_product_gt35_confirmed_max)],
                 m[, .(measure = product, threshold = "Days above 15 µg/m³", caught = share_monitor_gt15_flagged, confirmed = share_product_gt15_confirmed)],
                 m[, .(measure = paste0(product, "max"), threshold = "Days above 15 µg/m³", caught = share_monitor_gt15_flagged_max, confirmed = share_product_gt15_confirmed_max)])
      d <- d[measure %in% names(pm_measures)][, `:=`(name = factor(pm_measures[measure], levels = pm_measures),
                                                     threshold = factor(threshold, levels = c("Days above 35 µg/m³", "Days above 15 µg/m³")))]
      plot_ly(d, x = ~threshold, y = ~100 * caught, color = ~name, colors = unname(pm_cols[names(pm_measures)]), type = "bar",
              text = ~sprintf("%s: %.0f%% of monitor days caught, %.0f%% of its own days confirmed by the monitor", name, 100 * caught, 100 * confirmed), hoverinfo = "text") |>
        layout(barmode = "group", yaxis = list(title = "Monitor days identified (%)", range = c(0, 100)), xaxis = list(title = ""),
               legend = list(orientation = "h", y = -0.12)) |> config(displayModeBar = FALSE)
    })
    output$pm_scatter <- renderPlotly({
      req(input$pm_left, input$pm_right, input$pm_metric)
      cx <- pm_col(input$pm_left, input$pm_metric); cy <- pm_col(input$pm_right, input$pm_metric)
      d <- pm_vals[J(0L), c("join_id", cx, cy), with = FALSE]; setnames(d, c("join_id", "x", "y"))
      d <- d[!is.na(x) & !is.na(y)]
      d[, `:=`(district_name = districts$district_name[match(join_id, districts$join_id)], state = districts$state[match(join_id, districts$join_id)])]
      mx <- max(d$x, d$y)
      plot_ly(d, x = ~x, y = ~y, type = "scatter", mode = "markers", marker = list(size = 4, color = "#1f5f8b", opacity = 0.4),
              text = ~sprintf("%s, %s<br>%.1f and %.1f days", district_name, state, x, y), hoverinfo = "text") |>
        add_lines(x = c(0, mx), y = c(0, mx), line = list(color = "#999999", dash = "dash"), inherit = FALSE, hoverinfo = "none") |>
        layout(showlegend = FALSE, xaxis = list(title = paste0(pm_measures[[input$pm_left]], ", days per year")),
               yaxis = list(title = paste0(pm_measures[[input$pm_right]], ", days per year"))) |>
        config(displayModeBar = FALSE)
    })
    output$pm_trend <- renderPlotly({
      v <- if (input$pm_metric == "days_pm25_gt35") "days_gt35" else "days_gt15"
      y <- copy(pmk$yearly)[product %in% names(pm_names)]
      d <- rbind(y[, .(measure = product, year, y = get(v))], y[, .(measure = paste0(product, "max"), year, y = get(paste0(v, "_max")))])
      d <- d[measure %in% names(pm_measures)][, name := factor(pm_measures[measure], levels = pm_measures)]
      plot_ly(d, x = ~year, y = ~y, color = ~name, colors = unname(pm_cols[names(pm_measures)]),
              type = "scatter", mode = "lines+markers") |>
        layout(yaxis = list(title = names(pm_metrics)[pm_metrics == input$pm_metric]), xaxis = list(title = ""), legend = list(orientation = "h", y = -0.12)) |>
        config(displayModeBar = FALSE)
    })
    output$pm_coefs <- renderPlot({
      d <- copy(pmk$coefs)[measure %in% names(pm_measures)][, `:=`(lo = estimate - ci_half(se, state_clusters), hi = estimate + ci_half(se, state_clusters),
                                                                  name = factor(sub(" \\(main\\)", "", sub("district average", "average", pm_measures[measure])), levels = rev(sub(" \\(main\\)", "", sub("district average", "average", pm_measures)))))]
      d[, qlab := fifelse(q < 0.001, "q<0.001", sprintf("q=%.2g", q))]
      d[, label := factor(nice_units(label), levels = nice_units(unique(pmk$coefs$label)))]
      pad <- d[, .(x = max(hi) + 0.45 * (max(hi) - min(lo, 0)), name = name[1]), by = label]
      ggplot(d, aes(x = estimate, y = name, colour = measure)) +
        geom_vline(xintercept = 0, colour = "#bbbbbb") +
        geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.25, orientation = "y", colour = "#555555") +
        geom_point(size = 3) +
        geom_text(aes(x = hi, label = qlab), hjust = -0.15, size = 3.1, colour = "#555555") +
        geom_blank(data = pad, aes(x = x, y = name), inherit.aes = FALSE) +
        facet_wrap(~ label, ncol = 2, scales = "free", labeller = label_wrap_gen(26)) +
        scale_colour_manual(values = pm_cols, guide = "none") +
        labs(x = NULL, y = NULL) +
        theme_minimal(base_size = 13) + theme(strip.text = element_text(face = "bold", hjust = 0), panel.grid.minor = element_blank(),
                                              panel.spacing.y = unit(1.6, "lines"), panel.spacing.x = unit(1.4, "lines"), plot.margin = margin(5, 20, 5, 5))
    }, res = 96)
    output$dl_page_pm <- page_download(c("PM₂.₅ data: national averages under each product", "PM₂.₅ data: agreement with EPA monitors",
                                         "PM₂.₅ data: agreement between products", "PM₂.₅ data: district average against highest cell",
                                         "PM₂.₅ data: key estimates under each measure"))
  }

  # ---------------- Scores and absence ----------------
  oc_server(input, output, session, page_download)
  va_server(input, output, session, page_download)

  # ---------------- State case studies ----------------
  state_metrics <- list(
    CO = c("Mean facility condition index" = "fci_mean", "Poor-condition facilities (%)" = "poor_condition_pct",
           "Mean adequacy index" = "adequacy_mean", "Mean facility age" = "facility_age_mean",
           "HVAC system condition index" = "hvac_sci", "HVAC needs per pupil ($)" = "hvac_needs_per_pupil")
  )
  hazard_avg_cols <- c("Heat days (yearly average)" = "avg_Heat", "Smoke days" = "avg_Smoke..0.ug.m3",
                       "Ozone days" = "avg_Ozone...70.ppb", "Days with 2+ hazards" = "avg_At.least.2.hazards")

  state_ui <- function(s, intro) {
    has_sys <- s == "CO" && !is.null(states$CO$hvac_systems) && nrow(states$CO$hvac_systems)
    tagList(
      if (has_sys) tagList(
        section_head("Which campuses lack central cooling?"),
        layout_columns(
          col_widths = c(8, 4),
          card(card_header("Campuses without central cooling, from Colorado's statewide HVAC inventory"),
               DTOutput("CO_hvac_sys"),
               note(paste0("We count a campus as having central cooling when it has a chiller, cooling tower, chilled water, a rooftop or packaged unit over 5 tons, a furnace with air conditioning or a similar system. Small split units, window units and kitchen refrigeration do not count. The refrigerated cooling column uses the looser test of any refrigerated system. We group campuses by their district's average hazard days from ", MAIN_TEXT, " or by district demographics. The table shows group shares only."))),
          div(class = "caveat-box",
              h5(style = "font-size: 1.05rem; font-weight: 600;", "When were these campuses assessed?"),
              p("The inspection dates in the state's HVAC inventory run from August 2016 to November 2026. For most Denver Public Schools campuses, the state estimated the HVAC systems from models rather than inspecting them, and it dates most of those estimates to 2020."),
              p("Since then, Denver has installed air conditioning in many schools through its 2020 and 2024 bond programs. The inventory therefore likely overstates the current cooling gap in Denver, and it describes conditions at the time of assessment rather than today."),
              p(class = "mb-0", "Campuses exposed to greater heat were somewhat more likely to have central cooling, but this association shrank by more than half after adjusting for elevation."))
        )
      ),
      section_head("Do more exposed districts have older or poorer facilities?"),
      layout_sidebar(
        fillable = FALSE,
        sidebar = sidebar(
          if (has_state_maps) selectInput(paste0(s, "_metric"), "Map", c(state_metrics[[s]], hazard_avg_cols)),
          note(intro)
        ),
        layout_columns(
          col_widths = c(5, 7),
          if (has_state_maps) card(full_screen = TRUE, leafletOutput(paste0(s, "_map"), height = "420px"))
          else card(card_header("District map"), p("The district map for this state will appear once we confirm the terms for sharing the state's facility records. The model results on the right use the full data.")),
          card(card_header(paste0("How facility measures relate to average hazard days, ", MAIN_TEXT)), DTOutput(paste0(s, "_models")),
               note("Each row compares districts with more and fewer hazard days, accounting for population density and type of place. After correcting for multiple tests, no hazard shows a clear association with facility condition, adequacy or age. Greater smoke exposure and more days with two or more hazards each showed a modest association with lower facility adequacy before that correction."), bh_note)
        )
      ),
      if (s == "CO") tagList(
        section_head("How large are HVAC repair needs?"),
        layout_columns(
          col_widths = c(6, 6),
          card(card_header("How HVAC condition relates to hazard days"), DTOutput("CO_hvac_models")),
          card(card_header("HVAC condition by heat and smoke exposure group"), DTOutput("CO_hvac_q"),
               note("The HVAC system condition index divides HVAC repair needs by replacement cost, so higher values mean worse systems. In the median district, repair needs reached about 70% of replacement costs."))
        )
      )
    )
  }
  output$co_ui <- renderUI(state_ui("CO", "Colorado's statewide assessment rates every public school campus. The state estimates about a third of campuses from models rather than inspecting them. Leaving those campuses out does not change our conclusions about facility condition, adequacy or age, but it changes two results for HVAC systems. In districts where inspectors assessed most of the floor area, more wildfire burn days go with higher total HVAC repair needs (adjusted p = 0.0003, compared with 0.35 across all districts), although we find no clear association with repair needs per square foot or per pupil. Among inspected campuses, those in districts with more heat days are more likely to have central cooling (adjusted p = 0.001, compared with 0.60 across all campuses). The HVAC measures come from the Colorado Department of Education's district summary, where the condition index divides HVAC repair needs by replacement cost, so higher values mean worse systems."))

  make_state_map <- function(s) {
    renderLeaflet({
      met <- input[[paste0(s, "_metric")]]
      req(met, has_state_maps)
      dat <- states[[s]]$data
      if (s == "CO" && met %in% names(states$CO$hvac)) dat <- merge(dat, states$CO$hvac[, c("join_id", met), with = FALSE], by = "join_id", all.x = TRUE)
      g <- merge(districts[districts$join_id %in% dat$join_id, ], dat[, c("join_id", met), with = FALSE], by = "join_id")
      v <- g[[met]]
      br <- unique(quantile(v, seq(0, 1, 0.2), na.rm = TRUE))
      pal <- if (length(br) >= 3) colorBin("YlOrRd", v, bins = br, na.color = "#eeeeee") else colorNumeric("YlOrRd", v, na.color = "#eeeeee")
      lab <- names(c(state_metrics[[s]], hazard_avg_cols))[c(state_metrics[[s]], hazard_avg_cols) == met]
      leaflet(g) |> addProviderTiles(providers$Esri.WorldGrayCanvas) |>
        addPolygons(fillColor = pal(v), fillOpacity = 0.85, weight = 0.5, color = "#555555",
                    label = paste0(g$district_name, ": ", round(v, 2))) |>
        addLegend("bottomright", pal = pal, values = v, title = lab, labFormat = labelFormat(digits = 2, between = " to "))
    })
  }
  output$CO_map <- make_state_map("CO")

  model_table <- function(d) {
    if ("spec" %in% names(d)) d <- d[spec == "main"]
    d <- d[status == "ok"]
    q <- if ("q_bh" %in% names(d)) d$q_bh else p.adjust(d$p, "BH")
    datatable(d[, .(Outcome = outcome_label, Hazard = hazard, Estimate = signif(estimate, 3), SE = signif(se, 2),
                    `p-value` = signif(p, 2), `Adjusted p (BH)` = signif(q, 2), Districts = n)],
              rownames = FALSE, class = "compact stripe nowrap", options = list(pageLength = 8, dom = "ftp", scrollX = TRUE, autoWidth = TRUE))
  }
  output$CO_models <- renderDT(model_table(states$CO$models))
  output$CO_hvac_models <- renderDT(model_table(states$CO$hvac_models))
  output$CO_hvac_q <- renderDT({
    d <- states$CO$hvac_quartiles[, .(Hazard = hazard, Group = quartile, Districts = districts,
                                       `Mean days` = round(mean_hazard_days, 1), `Mean HVAC SCI` = round(mean_hvac_sci, 2),
                                       `Mean needs per pupil ($)` = round(mean_needs_per_pupil))]
    datatable(d, rownames = FALSE, class = "compact stripe", options = list(dom = "t", scrollX = TRUE))
  })
  output$CO_hvac_sys <- renderDT({
    d <- states$CO$hvac_systems[, .(Grouping = grouping, Group = group, Campuses = campuses, Districts = districts,
                                    `No central cooling (%)` = round(pct_no_cooling, 1),
                                    `No refrigerated cooling (%)` = round(pct_no_cooling_sens, 1),
                                    `Evaporative cooling (%)` = round(pct_evaporative, 1),
                                    `Systems past expected life (%)` = round(pct_past_age_life, 1),
                                    `Median renewal cost per sq ft ($)` = round(median_renewal_cost_per_sqft))]
    datatable(d, rownames = FALSE, class = "compact stripe", options = list(dom = "t", pageLength = 30, scrollX = TRUE))
  })
}

shinyApp(ui, server)
