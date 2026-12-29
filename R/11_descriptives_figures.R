# ============================================================
# 11_descriptives_figures.R
# Ozone QA, contextual maps, descriptive tables, Casey tables 1-2 and figures 1-4, methods area numbers
#
# Notes:
#   - The raw ozone QA section counts values at or above both 140 and 70 in the raw file's own units.
#     It is a diagnostic only, and no paper table or figure uses it.
# ============================================================

source(here::here("R", "00_config.R"))

# The pdf copies of the district maps need about 20 GB of temporary disk space. Only the main analysis uses them, so the alternative
# settings write the png versions only. SAVE_PDF=1 or SAVE_PDF=0 overrides this.
SAVE_PDF <- Sys.getenv("SAVE_PDF", if (COEXP_SUBDIR == "coexposure_outputs_liu" && ANALYSIS_WINDOW == "main") "1" else "0") == "1"
ggsave <- function(filename, ...) if (SAVE_PDF || !grepl("\\.pdf$", filename)) ggplot2::ggsave(filename, ...)
source(here::here("R", "model_helpers.R"))

# ---------------------------------------------------------------
# #Ozone check (QA)
# ---------------------------------------------------------------

# ============================================================
# OZONE VALIDATION / QA
# Purpose:
#   Diagnose whether ozone exceedance patterns are correct,
#   especially whether low West ozone is due to:
#     1) annual panel variable,
#     2) daily co-exposure aggregation,
#     3) raw ozone units / threshold,
#     4) join_id mismatch,
#     5) geometry/map join.
#
# Geography:
#   Contiguous U.S. + DC only
#   Removes AK, HI, PR
#
# Expected key variables:
#   Annual panel: days_ozone_ge140_ugm3
#   Daily coexposure file: ozone_ge140_ugm3
#   Raw ozone file, optional: mean_ozone
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(sf)
  library(fst)
  library(ggplot2)
  library(scales)
  library(stringr)
  library(patchwork)
})

options(timeout = 600)
sf::sf_use_s2(FALSE)

# ------------------------------------------------------------
# 0) PATHS
# ------------------------------------------------------------

base_dir  <- DERIVED_DIR
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # folder depends on OZONE_MAIN
final_dir <- file.path(coexp_dir, "final_analytic_panel")

out_dir <- file.path(RESULTS_FINAL_DIR, "ozone_validation_QA")
tables_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(tables_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

years_use <- ANALYSIS_YEARS
nonconus_fips <- c("02", "15", "72") # Alaska, Hawaii, Puerto Rico

# Annual final analytic panel
annual_rdata_candidates <- c(
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.RData"),
  file.path(final_dir, "district_year_final_analytic_panel.RData"),
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.rdata"),
  file.path(final_dir, "district_year_final_analytic_panel.rdata")
)

annual_fst_candidates <- c(
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.fst"),
  file.path(final_dir, "district_year_final_analytic_panel.fst")
)

annual_csv_candidates <- c(
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.csv"),
  file.path(final_dir, "district_year_final_analytic_panel.csv")
)

# Daily co-exposure panel
daily_fst_candidates <- c(
  file.path(coexp_dir, "district_day_2010_2023_hazards_coexposures.fst"),
  file.path(final_dir, "district_day_2010_2023_hazards_coexposures.fst"),
  list.files(
    coexp_dir,
    pattern = "district_day_2010_2023_hazards_coexposures.*\\.fst$|district.*day.*hazards.*coexposures.*\\.fst$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
)

daily_csv_candidates <- c(
  file.path(coexp_dir, "district_day_2010_2023_hazards_coexposures.csv"),
  file.path(final_dir, "district_day_2010_2023_hazards_coexposures.csv"),
  list.files(
    coexp_dir,
    pattern = "district_day_2010_2023_hazards_coexposures.*\\.csv$|district.*day.*hazards.*coexposures.*\\.csv$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
)

# Raw ozone daily mean file from ozone NetCDF extraction
# The raw ozone QA uses the same ozone product as the run.
raw_ozone_daily_candidates <- c(
  OZONE_DAILY_CSV,
  file.path(base_dir, "district_ozone_daily_mean.csv"),
  file.path(base_dir, "district_ozone_daily_mean.RData"),
  file.path(base_dir, "district_ozone_daily_mean.fst"),
  list.files(
    base_dir,
    pattern = "district_ozone_daily_mean.*\\.(csv|fst|RData|rdata)$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
)

# Annual raw ozone mean file from ozone extraction
raw_ozone_annual_candidates <- c(
  file.path(base_dir, switch(OZONE_MAIN, liu = "district_year_ozone_liu.csv", liumax = "district_year_ozone_liu_max.csv",
                             wang = "district_year_ozone_mean.csv")),
  file.path(base_dir, "district_year_ozone_mean.csv"),
  file.path(base_dir, "district_year_ozone_mean.RData"),
  file.path(base_dir, "district_year_ozone_mean.fst"),
  list.files(
    base_dir,
    pattern = "district_year_ozone_mean.*\\.(csv|fst|RData|rdata)$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
)

# Geometry file
geom_gpkg_candidates <- c(
  file.path(coexp_dir, "district_geometry_2023_with_hazard_summaries.gpkg"),
  file.path(final_dir, "district_geometry_2023_with_hazard_summaries.gpkg"),
  file.path(coexp_dir, "district_geometry_2023_with_burn.gpkg"),
  file.path(final_dir, "district_geometry_2023_with_burn.gpkg"),
  file.path(base_dir, "district_geometry_2023_with_burn.gpkg"),
  file.path(base_dir, "district_geometry_2023.gpkg"),
  list.files(
    coexp_dir,
    pattern = "district_geometry_2023.*\\.gpkg$|district.*geometry.*hazard.*\\.gpkg$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
)

# ------------------------------------------------------------
# 1) HELPERS
# ------------------------------------------------------------

pick_existing <- function(paths) {
  paths <- unique(paths[!is.na(paths) & nzchar(paths)])
  hit <- paths[file.exists(paths)][1]
  if (length(hit) == 0 || is.na(hit)) NA_character_ else hit
}

std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.0+$", "", x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

# Text that is not a number is an error, not a value to repair (R/model_helpers.R)
safe_num <- function(x) parse_number_strict(x)

state_from_join_id <- function(join_id) {
  lookup <- c(
    "01"="AL","02"="AK","04"="AZ","05"="AR","06"="CA","08"="CO","09"="CT","10"="DE","11"="DC","12"="FL",
    "13"="GA","15"="HI","16"="ID","17"="IL","18"="IN","19"="IA","20"="KS","21"="KY","22"="LA","23"="ME",
    "24"="MD","25"="MA","26"="MI","27"="MN","28"="MS","29"="MO","30"="MT","31"="NE","32"="NV","33"="NH",
    "34"="NJ","35"="NM","36"="NY","37"="NC","38"="ND","39"="OH","40"="OK","41"="OR","42"="PA","44"="RI",
    "45"="SC","46"="SD","47"="TN","48"="TX","49"="UT","50"="VT","51"="VA","53"="WA","54"="WV","55"="WI","56"="WY",
    "72"="PR"
  )
  unname(lookup[substr(std_join_id(join_id), 1, 2)])
}

region_from_state <- function(st) {
  st <- toupper(as.character(st))
  northeast <- c("CT","ME","MA","NH","RI","VT","NJ","NY","PA")
  midwest   <- c("IL","IN","MI","OH","WI","IA","KS","MN","MO","NE","ND","SD")
  south     <- c("DE","DC","FL","GA","MD","NC","SC","VA","WV","AL","KY","MS","TN","AR","LA","OK","TX")
  west      <- c("AZ","CO","ID","MT","NV","NM","UT","WY","CA","OR","WA")
  fifelse(
    st %in% northeast, "Northeast",
    fifelse(st %in% midwest, "Midwest",
            fifelse(st %in% south, "South",
                    fifelse(st %in% west, "West", NA_character_)))
  )
}

remove_nonconus_dt <- function(x) {
  x[, join_id := std_join_id(join_id)]
  x[, state_fips := substr(join_id, 1, 2)]
  x[, state := state_from_join_id(join_id)]
  x[
    !is.na(join_id) &
      !(state_fips %in% nonconus_fips)
  ]
}

make_outline_sf <- function(x) {
  x_proj <- sf::st_transform(sf::st_make_valid(x), 5070)
  u_proj <- sf::st_union(x_proj)
  sf::st_transform(
    sf::st_as_sf(data.frame(id = 1, geometry = sf::st_sfc(u_proj, crs = 5070))),
    sf::st_crs(x)
  )
}

load_rdata_table <- function(path, preferred = character()) {
  e <- new.env(parent = emptyenv())
  load(path, envir = e)
  objs <- ls(e)

  for (obj in preferred) {
    if (obj %in% objs && (is.data.frame(e[[obj]]) || data.table::is.data.table(e[[obj]]))) {
      x <- as.data.table(copy(e[[obj]]))
      setnames(x, names(x), tolower(names(x)))
      return(x)
    }
  }

  table_objs <- objs[vapply(
    objs,
    function(o) is.data.frame(e[[o]]) || data.table::is.data.table(e[[o]]),
    logical(1)
  )]

  if (length(table_objs) == 0) stop("No table-like object found in: ", path)

  sizes <- vapply(table_objs, function(o) nrow(e[[o]]), integer(1))
  best <- table_objs[which.max(sizes)]

  x <- as.data.table(copy(e[[best]]))
  setnames(x, names(x), tolower(names(x)))
  x
}

read_table_any <- function(path, preferred = character()) {
  if (is.na(path) || !file.exists(path)) return(NULL)

  ext <- tolower(tools::file_ext(path))

  if (ext == "fst") {
    x <- as.data.table(fst::read_fst(path))
    setnames(x, names(x), tolower(names(x)))
    return(x)
  }

  if (ext %in% c("csv", "txt")) {
    x <- fread(path)
    setnames(x, names(x), tolower(names(x)))
    return(x)
  }

  if (ext %in% c("rdata", "rda")) {
    return(load_rdata_table(path, preferred = preferred))
  }

  stop("Unsupported file type: ", path)
}

safe_quantile <- function(x, p) {
  x <- safe_num(x)
  if (all(is.na(x))) return(NA_real_)
  as.numeric(quantile(x, p, na.rm = TRUE, names = FALSE))
}

# ------------------------------------------------------------
# 2) LOAD INPUTS
# ------------------------------------------------------------

annual_path <- pick_existing(c(annual_rdata_candidates, annual_fst_candidates, annual_csv_candidates))
daily_path <- pick_existing(c(daily_fst_candidates, daily_csv_candidates))
raw_daily_path <- pick_existing(raw_ozone_daily_candidates)
raw_annual_path <- pick_existing(raw_ozone_annual_candidates)
geom_path <- pick_existing(geom_gpkg_candidates)

if (is.na(annual_path)) stop("Could not find annual final analytic panel.")
if (is.na(daily_path)) warning("Could not find daily co-exposure panel; daily comparison will be skipped.")
if (is.na(raw_daily_path)) warning("Could not find raw district_ozone_daily_mean file; unit/threshold sensitivity will be skipped.")
if (is.na(geom_path)) warning("Could not find geometry file; map/join QA will be skipped.")

annual_dt <- read_table_any(
  annual_path,
  preferred = c(
    "district_year_final_analytic_panel_directory_dcd",
    "district_year_final_analytic_panel",
    "district_year_dcd",
    "dt"
  )
)

if (!("join_id" %in% names(annual_dt))) stop("Annual panel missing join_id.")
if (!("year" %in% names(annual_dt))) stop("Annual panel missing year.")

annual_dt[, join_id := std_join_id(join_id)]
annual_dt[, year := as.integer(year)]
annual_dt <- annual_dt[year %in% years_use]
annual_dt <- remove_nonconus_dt(annual_dt)
annual_dt[, region := factor(region_from_state(state), levels = c("Northeast", "Midwest", "South", "West"))]

daily_dt <- NULL
if (!is.na(daily_path)) {
  daily_dt <- read_table_any(daily_path)
  if (all(c("join_id", "date") %in% names(daily_dt))) {
    daily_dt[, join_id := std_join_id(join_id)]
    daily_dt[, date := as.Date(date)]
    daily_dt[, year := as.integer(format(date, "%Y"))]
    daily_dt <- daily_dt[year %in% years_use]
    daily_dt <- remove_nonconus_dt(daily_dt)
    daily_dt[, region := factor(region_from_state(state), levels = c("Northeast", "Midwest", "South", "West"))]
  } else {
    warning("Daily co-exposure file does not contain join_id/date; daily comparison skipped.")
    daily_dt <- NULL
  }
}

raw_daily_dt <- NULL
if (!is.na(raw_daily_path)) {
  raw_daily_dt <- read_table_any(
    raw_daily_path,
    preferred = c("district_ozone_daily_mean", "dt")
  )

  if (all(c("join_id", "year", "mean_ozone") %in% names(raw_daily_dt))) {
    raw_daily_dt[, join_id := std_join_id(join_id)]
    raw_daily_dt[, year := as.integer(year)]
    if ("date" %in% names(raw_daily_dt)) raw_daily_dt[, date := as.Date(date)]
    raw_daily_dt <- raw_daily_dt[year %in% years_use]
    raw_daily_dt <- remove_nonconus_dt(raw_daily_dt)
    raw_daily_dt[, region := factor(region_from_state(state), levels = c("Northeast", "Midwest", "South", "West"))]
    raw_daily_dt[, mean_ozone := safe_num(mean_ozone)]
  } else {
    warning("Raw daily ozone file missing join_id/year/mean_ozone; raw threshold QA skipped.")
    raw_daily_dt <- NULL
  }
}

raw_annual_dt <- NULL
if (!is.na(raw_annual_path)) {
  raw_annual_dt <- read_table_any(
    raw_annual_path,
    preferred = c("district_year_ozone_mean", "dt")
  )

  if (all(c("join_id", "year") %in% names(raw_annual_dt))) {
    raw_annual_dt[, join_id := std_join_id(join_id)]
    raw_annual_dt[, year := as.integer(year)]
    raw_annual_dt <- raw_annual_dt[year %in% years_use]
    raw_annual_dt <- remove_nonconus_dt(raw_annual_dt)
    raw_annual_dt[, region := factor(region_from_state(state), levels = c("Northeast", "Midwest", "South", "West"))]
  }
}

districts_sf <- NULL
if (!is.na(geom_path)) {
  districts_sf <- sf::st_read(geom_path, quiet = TRUE)
  setnames(districts_sf, names(districts_sf), tolower(names(districts_sf)))
  if (!("join_id" %in% names(districts_sf))) {
    warning("Geometry file missing join_id; map QA skipped.")
    districts_sf <- NULL
  } else {
    districts_sf$join_id <- std_join_id(districts_sf$join_id)
    districts_sf$state_fips <- substr(districts_sf$join_id, 1, 2)
    districts_sf <- districts_sf[!(districts_sf$state_fips %in% nonconus_fips), ]
    districts_sf <- sf::st_make_valid(districts_sf)
    districts_sf <- districts_sf[!sf::st_is_empty(districts_sf), ]
    districts_sf <- districts_sf[!duplicated(districts_sf$join_id), ]
  }
}

input_paths <- data.table(
  input = c("annual_panel", "daily_coexposure", "raw_daily_ozone", "raw_annual_ozone", "geometry"),
  path = c(annual_path, daily_path, raw_daily_path, raw_annual_path, geom_path),
  exists = c(file.exists(annual_path), file.exists(daily_path), file.exists(raw_daily_path), file.exists(raw_annual_path), file.exists(geom_path))
)

fwrite(input_paths, file.path(tables_dir, "QA_input_paths.csv"))
print(input_paths)

# ------------------------------------------------------------
# 3) ANNUAL PANEL OZONE CHECKS
# ------------------------------------------------------------

annual_o3_var <- "days_ozone_ge140_ugm3"

if (!(annual_o3_var %in% names(annual_dt))) {
  stop("Annual final panel missing ", annual_o3_var)
}

annual_dt[, ozone_days_panel := safe_num(get(annual_o3_var))]

annual_o3_by_year <- annual_dt[
  ,
  .(
    n_districts = uniqueN(join_id),
    mean_days = mean(ozone_days_panel, na.rm = TRUE),
    median_days = median(ozone_days_panel, na.rm = TRUE),
    p90_days = safe_quantile(ozone_days_panel, 0.90),
    p95_days = safe_quantile(ozone_days_panel, 0.95),
    max_days = max(ozone_days_panel, na.rm = TRUE),
    pct_any = 100 * mean(ozone_days_panel > 0, na.rm = TRUE),
    total_district_days = sum(ozone_days_panel, na.rm = TRUE)
  ),
  by = year
][order(year)]

annual_o3_by_region_year <- annual_dt[
  ,
  .(
    n_districts = uniqueN(join_id),
    mean_days = mean(ozone_days_panel, na.rm = TRUE),
    median_days = median(ozone_days_panel, na.rm = TRUE),
    p90_days = safe_quantile(ozone_days_panel, 0.90),
    p95_days = safe_quantile(ozone_days_panel, 0.95),
    max_days = max(ozone_days_panel, na.rm = TRUE),
    pct_any = 100 * mean(ozone_days_panel > 0, na.rm = TRUE),
    total_district_days = sum(ozone_days_panel, na.rm = TRUE)
  ),
  by = .(region, year)
][order(year, region)]

annual_o3_total_region <- annual_dt[
  ,
  .(
    n_district_years = .N,
    n_districts = uniqueN(join_id),
    mean_annual_days = mean(ozone_days_panel, na.rm = TRUE),
    total_district_days = sum(ozone_days_panel, na.rm = TRUE),
    pct_district_years_any = 100 * mean(ozone_days_panel > 0, na.rm = TRUE),
    p95_annual_days = safe_quantile(ozone_days_panel, 0.95),
    max_annual_days = max(ozone_days_panel, na.rm = TRUE)
  ),
  by = region
][order(-mean_annual_days)]

annual_o3_total_state <- annual_dt[
  ,
  .(
    n_district_years = .N,
    n_districts = uniqueN(join_id),
    mean_annual_days = mean(ozone_days_panel, na.rm = TRUE),
    total_district_days = sum(ozone_days_panel, na.rm = TRUE),
    pct_district_years_any = 100 * mean(ozone_days_panel > 0, na.rm = TRUE),
    max_annual_days = max(ozone_days_panel, na.rm = TRUE)
  ),
  by = state
][order(-mean_annual_days)]

fwrite(annual_o3_by_year, file.path(tables_dir, "QA_annual_panel_ozone_by_year.csv"))
fwrite(annual_o3_by_region_year, file.path(tables_dir, "QA_annual_panel_ozone_by_region_year.csv"))
fwrite(annual_o3_total_region, file.path(tables_dir, "QA_annual_panel_ozone_total_by_region.csv"))
fwrite(annual_o3_total_state, file.path(tables_dir, "QA_annual_panel_ozone_total_by_state.csv"))

print(annual_o3_by_year)
print(annual_o3_total_region)
print(head(annual_o3_total_state, 20))

# ------------------------------------------------------------
# 4) COMPARE ANNUAL PANEL TO DAILY CO-EXPOSURE PANEL
# ------------------------------------------------------------

if (!is.null(daily_dt) && "ozone_ge140_ugm3" %in% names(daily_dt)) {

  daily_dt[, ozone_flag_daily_panel := as.integer(safe_num(ozone_ge140_ugm3) > 0)]

  ozone_from_daily_panel <- daily_dt[
    ,
    .(
      days_ozone_from_daily_panel = sum(ozone_flag_daily_panel, na.rm = TRUE),
      n_daily_rows = .N,
      n_nonmissing_daily_flags = sum(!is.na(ozone_flag_daily_panel))
    ),
    by = .(join_id, year)
  ]

  compare_annual_vs_daily <- merge(
    annual_dt[, .(join_id, year, state, region, ozone_days_panel)],
    ozone_from_daily_panel,
    by = c("join_id", "year"),
    all.x = TRUE
  )

  compare_annual_vs_daily[
    ,
    diff_panel_minus_daily := ozone_days_panel - days_ozone_from_daily_panel
  ]

  compare_summary_year <- compare_annual_vs_daily[
    ,
    .(
      n_rows = .N,
      n_missing_daily_recalc = sum(is.na(days_ozone_from_daily_panel)),
      mean_annual_panel = mean(ozone_days_panel, na.rm = TRUE),
      mean_recalc_daily = mean(days_ozone_from_daily_panel, na.rm = TRUE),
      mean_diff = mean(diff_panel_minus_daily, na.rm = TRUE),
      max_abs_diff = max(abs(diff_panel_minus_daily), na.rm = TRUE),
      n_mismatch = sum(abs(diff_panel_minus_daily) > 0, na.rm = TRUE)
    ),
    by = year
  ][order(year)]

  compare_summary_region_year <- compare_annual_vs_daily[
    ,
    .(
      n_rows = .N,
      mean_annual_panel = mean(ozone_days_panel, na.rm = TRUE),
      mean_recalc_daily = mean(days_ozone_from_daily_panel, na.rm = TRUE),
      mean_diff = mean(diff_panel_minus_daily, na.rm = TRUE),
      max_abs_diff = max(abs(diff_panel_minus_daily), na.rm = TRUE),
      n_mismatch = sum(abs(diff_panel_minus_daily) > 0, na.rm = TRUE)
    ),
    by = .(region, year)
  ][order(year, region)]

  fwrite(compare_annual_vs_daily, file.path(tables_dir, "QA_compare_annual_panel_vs_daily_coexposure.csv"))
  fwrite(compare_summary_year, file.path(tables_dir, "QA_compare_annual_panel_vs_daily_coexposure_by_year.csv"))
  fwrite(compare_summary_region_year, file.path(tables_dir, "QA_compare_annual_panel_vs_daily_coexposure_by_region_year.csv"))

  print(compare_summary_year)

} else {
  warning("Daily ozone flag ozone_ge140_ugm3 not found; annual-vs-daily-panel check skipped.")
}

# ------------------------------------------------------------
# 5) RAW OZONE UNIT / THRESHOLD SENSITIVITY
# ------------------------------------------------------------

if (!is.null(raw_daily_dt)) {

  raw_daily_dt[, mean_ozone := safe_num(mean_ozone)]

  raw_dist <- raw_daily_dt[
    !is.na(mean_ozone),
    .(
      n_obs = .N,
      n_districts = uniqueN(join_id),
      mean_raw_o3 = mean(mean_ozone, na.rm = TRUE),
      p50_raw_o3 = median(mean_ozone, na.rm = TRUE),
      p90_raw_o3 = safe_quantile(mean_ozone, 0.90),
      p95_raw_o3 = safe_quantile(mean_ozone, 0.95),
      p99_raw_o3 = safe_quantile(mean_ozone, 0.99),
      max_raw_o3 = max(mean_ozone, na.rm = TRUE)
    ),
    by = year
  ][order(year)]

  raw_dist_region_year <- raw_daily_dt[
    !is.na(mean_ozone),
    .(
      n_obs = .N,
      n_districts = uniqueN(join_id),
      mean_raw_o3 = mean(mean_ozone, na.rm = TRUE),
      p95_raw_o3 = safe_quantile(mean_ozone, 0.95),
      p99_raw_o3 = safe_quantile(mean_ozone, 0.99),
      max_raw_o3 = max(mean_ozone, na.rm = TRUE)
    ),
    by = .(region, year)
  ][order(year, region)]

  # If raw mean_ozone is ug/m3, 140 is roughly equivalent to 70 ppb.
  # If raw mean_ozone is ppb, then 70 is the comparable threshold and 140 is too high.
  thresholds <- c(60, 65, 70, 75, 80, 100, 120, 140, 160)

  threshold_sensitivity <- rbindlist(lapply(thresholds, function(th) {
    raw_daily_dt[
      ,
      .(
        threshold = th,
        mean_days_per_district = sum(mean_ozone >= th, na.rm = TRUE) / uniqueN(join_id),
        pct_district_days_exceed = 100 * mean(mean_ozone >= th, na.rm = TRUE),
        n_districts_any = uniqueN(join_id[mean_ozone >= th]),
        pct_districts_any = 100 * uniqueN(join_id[mean_ozone >= th]) / uniqueN(join_id)
      ),
      by = year
    ]
  }), fill = TRUE)[order(threshold, year)]

  threshold_sensitivity_region <- rbindlist(lapply(thresholds, function(th) {
    raw_daily_dt[
      ,
      .(
        threshold = th,
        mean_days_per_district = sum(mean_ozone >= th, na.rm = TRUE) / uniqueN(join_id),
        pct_district_days_exceed = 100 * mean(mean_ozone >= th, na.rm = TRUE),
        n_districts_any = uniqueN(join_id[mean_ozone >= th]),
        pct_districts_any = 100 * uniqueN(join_id[mean_ozone >= th]) / uniqueN(join_id)
      ),
      by = .(region, year)
    ]
  }), fill = TRUE)[order(threshold, year, region)]

  # Recalculate annual ozone days at 70 and 140 from raw mean_ozone
  raw_recalc_annual <- raw_daily_dt[
    ,
    .(
      days_ge70_raw = sum(mean_ozone >= 70, na.rm = TRUE),
      days_ge140_raw = sum(mean_ozone >= 140, na.rm = TRUE),
      n_raw_obs = sum(!is.na(mean_ozone)),
      max_raw_ozone = max(mean_ozone, na.rm = TRUE),
      mean_raw_ozone = mean(mean_ozone, na.rm = TRUE)
    ),
    by = .(join_id, year)
  ]

  raw_compare <- merge(
    annual_dt[, .(join_id, year, state, region, ozone_days_panel)],
    raw_recalc_annual,
    by = c("join_id", "year"),
    all.x = TRUE
  )

  raw_compare[
    ,
    `:=`(
      diff_panel_minus_raw_ge140 = ozone_days_panel - days_ge140_raw,
      diff_panel_minus_raw_ge70 = ozone_days_panel - days_ge70_raw
    )
  ]

  raw_compare_summary <- raw_compare[
    ,
    .(
      n_rows = .N,
      mean_panel_days = mean(ozone_days_panel, na.rm = TRUE),
      mean_raw_ge70_days = mean(days_ge70_raw, na.rm = TRUE),
      mean_raw_ge140_days = mean(days_ge140_raw, na.rm = TRUE),
      mean_diff_panel_minus_ge140 = mean(diff_panel_minus_raw_ge140, na.rm = TRUE),
      max_abs_diff_panel_minus_ge140 = max(abs(diff_panel_minus_raw_ge140), na.rm = TRUE),
      n_mismatch_panel_vs_ge140 = sum(abs(diff_panel_minus_raw_ge140) > 0, na.rm = TRUE),
      mean_diff_panel_minus_ge70 = mean(diff_panel_minus_raw_ge70, na.rm = TRUE)
    ),
    by = year
  ][order(year)]

  raw_compare_region_summary <- raw_compare[
    ,
    .(
      n_rows = .N,
      mean_panel_days = mean(ozone_days_panel, na.rm = TRUE),
      mean_raw_ge70_days = mean(days_ge70_raw, na.rm = TRUE),
      mean_raw_ge140_days = mean(days_ge140_raw, na.rm = TRUE),
      mean_diff_panel_minus_ge140 = mean(diff_panel_minus_raw_ge140, na.rm = TRUE),
      mean_diff_panel_minus_ge70 = mean(diff_panel_minus_raw_ge70, na.rm = TRUE)
    ),
    by = .(region, year)
  ][order(year, region)]

  fwrite(raw_dist, file.path(tables_dir, "QA_raw_daily_ozone_distribution_by_year.csv"))
  fwrite(raw_dist_region_year, file.path(tables_dir, "QA_raw_daily_ozone_distribution_by_region_year.csv"))
  fwrite(threshold_sensitivity, file.path(tables_dir, "QA_raw_ozone_threshold_sensitivity_by_year.csv"))
  fwrite(threshold_sensitivity_region, file.path(tables_dir, "QA_raw_ozone_threshold_sensitivity_by_region_year.csv"))
  fwrite(raw_recalc_annual, file.path(tables_dir, "QA_raw_ozone_recalculated_annual_days.csv"))
  fwrite(raw_compare, file.path(tables_dir, "QA_compare_annual_panel_vs_raw_recalc.csv"))
  fwrite(raw_compare_summary, file.path(tables_dir, "QA_compare_annual_panel_vs_raw_recalc_by_year.csv"))
  fwrite(raw_compare_region_summary, file.path(tables_dir, "QA_compare_annual_panel_vs_raw_recalc_by_region_year.csv"))

  print(raw_dist)
  print(raw_compare_summary)

  # Unit warning table
  unit_check <- data.table(
    check = c(
      "If raw ozone is ug/m3, threshold 140 should match panel days.",
      "If raw ozone is ppb, threshold 70 should be closer to intended 70-ppb ozone exceedance.",
      "If panel matches raw >=140 exactly, panel is using raw units threshold 140.",
      "If West appears only under raw >=70 but not raw >=140, possible unit mismatch."
    ),
    value = c(
      "Compare QA_compare_annual_panel_vs_raw_recalc_by_year.csv",
      "Compare QA_raw_ozone_threshold_sensitivity_by_region_year.csv",
      "Check n_mismatch_panel_vs_ge140",
      "Inspect regional threshold sensitivity"
    )
  )

  fwrite(unit_check, file.path(tables_dir, "QA_ozone_unit_interpretation_notes.csv"))

} else {
  warning("Raw daily ozone unavailable; threshold sensitivity skipped.")
}

# ------------------------------------------------------------
# 6) GEOMETRY JOIN QA + MAPS
# ------------------------------------------------------------

if (!is.null(districts_sf)) {

  map_dt <- annual_dt[
    ,
    .(
      ozone_days_window = sum(ozone_days_panel, na.rm = TRUE),
      mean_annual_ozone_days = mean(ozone_days_panel, na.rm = TRUE),
      max_annual_ozone_days = max(ozone_days_panel, na.rm = TRUE),
      n_years = uniqueN(year)
    ),
    by = join_id
  ]

  join_check <- data.table(
    source = c("annual_ozone_ids", "geometry_ids", "intersection"),
    n_join_id = c(
      uniqueN(map_dt$join_id),
      length(unique(districts_sf$join_id)),
      length(intersect(unique(map_dt$join_id), unique(districts_sf$join_id)))
    )
  )

  annual_no_geom <- map_dt[!(join_id %in% districts_sf$join_id)]
  geom_no_annual <- data.table(join_id = districts_sf$join_id)[!(join_id %in% map_dt$join_id)]

  fwrite(join_check, file.path(tables_dir, "QA_join_counts_annual_ozone_vs_geometry.csv"))
  fwrite(annual_no_geom, file.path(tables_dir, "QA_annual_ozone_ids_missing_geometry.csv"))
  fwrite(geom_no_annual, file.path(tables_dir, "QA_geometry_ids_missing_annual_ozone.csv"))

  print(join_check)

  ozone_map_sf <- merge(
    districts_sf[, "join_id"],
    as.data.frame(map_dt),
    by = "join_id",
    all.x = FALSE
  )

  us_outline <- make_outline_sf(districts_sf)

  p_total <- ggplot() +
    geom_sf(data = ozone_map_sf, aes(fill = ozone_days_window), linewidth = 0) +
    geom_sf(data = us_outline, fill = NA, color = "grey35", linewidth = 0.18) +
    scale_fill_viridis_c(option = "magma", trans = "sqrt", na.value = "grey95", labels = comma) +
    labs(
      title = paste0("QA map: total ozone exceedance days by district, ", WINDOW_LABEL, ""),
      subtitle = "Annual panel variable: days_ozone_ge140_ugm3; contiguous U.S. + DC only",
      fill = "Days"
    ) +
    coord_sf(datum = NA) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_blank(),
      axis.title = element_blank(),
      plot.title = element_text(face = "bold")
    )

  ggsave(file.path(fig_dir, "QA_map_total_ozone_days_window.png"),
         p_total, width = 11, height = 7, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, "QA_map_total_ozone_days_window.pdf"),
         p_total, width = 11, height = 7, bg = "white")

  year_map_dt <- annual_dt[
    ,
    .(ozone_days = sum(ozone_days_panel, na.rm = TRUE)),
    by = .(join_id, year)
  ]

  ozone_year_sf <- merge(
    districts_sf[, "join_id"],
    as.data.frame(year_map_dt),
    by = "join_id",
    all.x = FALSE
  )

  ozone_year_sf$year <- factor(ozone_year_sf$year, levels = years_use)

  p_year <- ggplot() +
    geom_sf(data = ozone_year_sf, aes(fill = ozone_days), linewidth = 0) +
    geom_sf(data = us_outline, fill = NA, color = "grey35", linewidth = 0.12) +
    facet_wrap(~year, ncol = 5) +
    scale_fill_viridis_c(option = "magma", trans = "sqrt", na.value = "grey95", labels = comma) +
    labs(
      title = "QA map: annual ozone exceedance days by district",
      subtitle = "Annual panel variable: days_ozone_ge140_ugm3; contiguous U.S. + DC only",
      fill = "Days"
    ) +
    coord_sf(datum = NA) +
    theme_minimal(base_size = 10) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_blank(),
      axis.title = element_blank(),
      strip.text = element_text(face = "bold"),
      plot.title = element_text(face = "bold")
    )

  ggsave(file.path(fig_dir, "QA_map_annual_ozone_days_by_year.png"),
         p_year, width = 14, height = 8, dpi = 300, bg = "white")
  ggsave(file.path(fig_dir, "QA_map_annual_ozone_days_by_year.pdf"),
         p_year, width = 14, height = 8, bg = "white")
}

# ------------------------------------------------------------
# 7) PLOTS: REGIONAL TIME SERIES + THRESHOLD SENSITIVITY
# ------------------------------------------------------------

p_region <- ggplot(
  annual_o3_by_region_year,
  aes(x = year, y = mean_days, color = region, group = region)
) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = years_use) +
  labs(
    title = "QA: ozone exceedance days by Census region",
    subtitle = "Annual panel variable: days_ozone_ge140_ugm3",
    x = NULL,
    y = "Mean ozone exceedance days per district-year",
    color = NULL
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

ggsave(file.path(fig_dir, "QA_region_time_series_annual_panel_ozone.png"),
       p_region, width = 9, height = 5.5, dpi = 300, bg = "white")

if (exists("threshold_sensitivity_region")) {
  p_thresh <- ggplot(
    threshold_sensitivity_region[threshold %in% c(70, 100, 120, 140)],
    aes(x = year, y = mean_days_per_district, color = region, group = region)
  ) +
    geom_line(linewidth = 1) +
    geom_point(size = 1.8) +
    facet_wrap(~threshold, scales = "free_y", labeller = label_both) +
    scale_x_continuous(breaks = years_use) +
    labs(
      title = "QA: raw ozone threshold sensitivity by region",
      subtitle = "If raw ozone is ppb, threshold 70 may be more appropriate than 140",
      x = NULL,
      y = "Mean exceedance days per district-year",
      color = NULL
    ) +
    theme_bw(base_size = 11) +
    theme(
      legend.position = "bottom",
      plot.title = element_text(face = "bold")
    )

  ggsave(file.path(fig_dir, "QA_raw_ozone_threshold_sensitivity_region.png"),
         p_thresh, width = 11, height = 7, dpi = 300, bg = "white")
}

# ------------------------------------------------------------
# 8) FINAL DIAGNOSTIC SUMMARY
# ------------------------------------------------------------

diagnostic_summary <- data.table(
  item = c(
    "annual_path",
    "daily_path",
    "raw_daily_ozone_path",
    "raw_annual_ozone_path",
    "geometry_path",
    "annual_rows_conus_dc",
    "annual_districts_conus_dc",
    "annual_ozone_variable",
    paste0("annual_ozone_", ANALYSIS_START, "_mean_days"),
    paste0("annual_ozone_", ANALYSIS_END, "_mean_days"),
    paste0("annual_ozone_", ANALYSIS_START, "_pct_any"),
    paste0("annual_ozone_", ANALYSIS_END, "_pct_any"),
    "region_with_highest_mean_annual_ozone_days"
  ),
  value = c(
    annual_path,
    ifelse(is.na(daily_path), "NOT FOUND", daily_path),
    ifelse(is.na(raw_daily_path), "NOT FOUND", raw_daily_path),
    ifelse(is.na(raw_annual_path), "NOT FOUND", raw_annual_path),
    ifelse(is.na(geom_path), "NOT FOUND", geom_path),
    as.character(nrow(annual_dt)),
    as.character(uniqueN(annual_dt$join_id)),
    annual_o3_var,
    as.character(annual_o3_by_year[year == ANALYSIS_START, mean_days]),
    as.character(annual_o3_by_year[year == ANALYSIS_END, mean_days]),
    as.character(annual_o3_by_year[year == ANALYSIS_START, pct_any]),
    as.character(annual_o3_by_year[year == ANALYSIS_END, pct_any]),
    as.character(annual_o3_total_region[1, region])
  )
)

fwrite(diagnostic_summary, file.path(tables_dir, "QA_FINAL_diagnostic_summary.csv"))

cat("\nOZONE VALIDATION COMPLETE.\n")
cat("Outputs saved to:\n", out_dir, "\n\n")
cat("Most important files:\n")
cat(file.path(tables_dir, "QA_annual_panel_ozone_total_by_region.csv"), "\n")
cat(file.path(tables_dir, "QA_annual_panel_ozone_total_by_state.csv"), "\n")
cat(file.path(tables_dir, "QA_compare_annual_panel_vs_daily_coexposure_by_year.csv"), "\n")
cat(file.path(tables_dir, "QA_raw_ozone_threshold_sensitivity_by_region_year.csv"), "\n")
cat(file.path(tables_dir, "QA_compare_annual_panel_vs_raw_recalc_by_year.csv"), "\n")
cat(file.path(fig_dir, "QA_map_total_ozone_days_window.png"), "\n")
cat(file.path(fig_dir, "QA_raw_ozone_threshold_sensitivity_region.png"), "\n\n")

print(diagnostic_summary)

# ---------------------------------------------------------------
# #Maps contextual
# ---------------------------------------------------------------

# ============================================================
# MAP FIGURES: URBANICITY / DENSITY / ENROLLMENT,
# RACE COMPOSITION, AND FINANCE VARIABLES
# Contiguous U.S. + DC only: removes AK, HI, PR
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(dplyr)
  library(ggplot2)
  library(patchwork)
  library(fst)
  library(scales)
  library(viridis)
  library(grid)
})

sf::sf_use_s2(FALSE)

base_dir  <- DERIVED_DIR
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # folder depends on OZONE_MAIN
final_dir <- file.path(coexp_dir, "final_analytic_panel")

in_final_rdata <- file.path(final_dir, "district_year_final_analytic_panel.RData")
in_final_fst   <- file.path(final_dir, "district_year_final_analytic_panel.fst")
in_final_csv   <- file.path(final_dir, "district_year_final_analytic_panel.csv")
district_geom_rdata <- file.path(base_dir, "district_saipe_panel_final.RData")

out_dir <- file.path(RESULTS_FINAL_DIR, "maps_descriptives")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

fig1_png <- file.path(out_dir, "figure_urbanicity_density_enrollment_2020.png")
fig2_png <- file.path(out_dir, paste0("figure_race_composition_mean_", WINDOW_TAG, ".png"))
fig3_png <- file.path(out_dir, sprintf("figure_finance_mean_%d_%d.png", min(FINANCE_YEARS), max(FINANCE_YEARS)))

fig1_pdf <- sub("\\.png$", ".pdf", fig1_png)
fig2_pdf <- sub("\\.png$", ".pdf", fig2_png)
fig3_pdf <- sub("\\.png$", ".pdf", fig3_png)

diag_csv <- file.path(out_dir, "map_variable_diagnostics.csv")

# ------------------------------------------------------------
# HELPERS
# ------------------------------------------------------------
std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

safe_num <- function(x) {
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- NA_real_
  out
}

winsor_upper <- function(x, p = 0.99) {
  x <- safe_num(x)
  cap <- quantile(x, probs = p, na.rm = TRUE, names = FALSE)
  x[x > cap] <- cap
  x
}

pick_existing <- function(candidates, nms, label) {
  hit <- candidates[candidates %in% nms]
  if (length(hit) == 0) {
    stop("Could not find required variable for: ", label,
         "\nTried: ", paste(candidates, collapse = ", "))
  }
  hit[1]
}

theme_map <- function() {
  theme_void(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 11, hjust = 0),
      legend.position = "bottom",
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 8),
      plot.margin = margin(4, 4, 4, 4)
    )
}

make_cont_map <- function(sf_obj, var, title, legend_title,
                          palette = "viridis", label_percent = FALSE) {
  p <- ggplot(sf_obj) +
    geom_sf(aes(fill = .data[[var]]), color = NA) +
    theme_map() +
    labs(title = title, fill = legend_title)

  if (label_percent) {
    p <- p +
      scale_fill_viridis_c(
        option = palette,
        na.value = "grey90",
        labels = label_percent(accuracy = 1)
      )
  } else {
    p <- p +
      scale_fill_viridis_c(
        option = palette,
        na.value = "grey90",
        labels = comma
      )
  }

  p
}

make_cont_map_short_legend <- function(sf_obj, var, title, legend_title,
                                       palette = "viridis") {
  ggplot(sf_obj) +
    geom_sf(aes(fill = .data[[var]]), color = NA) +
    theme_map() +
    labs(title = title, fill = legend_title) +
    scale_fill_viridis_c(
      option = palette,
      na.value = "grey90",
      labels = label_number(scale_cut = cut_short_scale()),
      breaks = pretty_breaks(n = 4)
    ) +
    guides(
      fill = guide_colorbar(
        title.position = "top",
        title.hjust = 0.5,
        barwidth = unit(4.2, "cm"),
        barheight = unit(0.35, "cm")
      )
    )
}

make_cat_map <- function(sf_obj, var, title, legend_title) {
  ggplot(sf_obj) +
    geom_sf(aes(fill = .data[[var]]), color = NA) +
    theme_map() +
    labs(title = title, fill = legend_title) +
    scale_fill_brewer(palette = "Set2", na.value = "grey90")
}

save_map <- function(plot_obj, png_path, pdf_path, width, height) {
  ggsave(png_path, plot_obj, width = width, height = height, dpi = 300, bg = "white")
  ggsave(pdf_path, plot_obj, width = width, height = height, bg = "white")
}

# ------------------------------------------------------------
# 1) LOAD FINAL ANALYTIC PANEL
# ------------------------------------------------------------
if (file.exists(in_final_rdata)) {
  load(in_final_rdata)
  if (!exists("district_year_final_analytic_panel")) {
    stop("RData loaded but object district_year_final_analytic_panel not found.")
  }
  dt <- as.data.table(district_year_final_analytic_panel)
} else if (file.exists(in_final_fst)) {
  dt <- as.data.table(read_fst(in_final_fst))
} else if (file.exists(in_final_csv)) {
  dt <- fread(in_final_csv)
} else {
  stop("Could not find final analytic panel in RData, FST, or CSV.")
}

setnames(dt, names(dt), tolower(names(dt)))
dt[, join_id := std_join_id(join_id)]
dt[, year := as.integer(year)]

if (!("state_fips" %in% names(dt))) {
  dt[, state_fips := substr(join_id, 1, 2)]
}
dt[, state_fips := sprintf("%02d", as.integer(state_fips))]
dt <- dt[!(state_fips %in% c("02", "15", "72"))]

# Finance per-pupil amounts in 2020 dollars (CPI-U, see R/00_config.R).
if (FINANCE_DOLLARS == "2020") {
  for (v in grep("_pp$", names(dt), value = TRUE)) dt[, (v) := suppressWarnings(as.numeric(get(v))) * to_2020_factor(year)]
}

# ------------------------------------------------------------
# 2) LOAD 2020 GEOMETRY
# ------------------------------------------------------------
load(district_geom_rdata)
stopifnot(exists("district_saipe_panel_final"))

geom2020 <- district_saipe_panel_final %>%
  st_make_valid() %>%
  st_transform(5070) %>%
  mutate(
    join_id = std_join_id(join_id),
    year = as.integer(year),
    state_fips = sprintf("%02d", as.integer(state_fips))
  ) %>%
  filter(
    year == 2020,
    !(state_fips %in% c("02", "15", "72"))
  ) %>%
  group_by(join_id) %>%
  slice(1) %>%
  ungroup() %>%
  select(join_id, state_fips, geometry)

# ------------------------------------------------------------
# 3) FIGURE 1: 2020 URBANICITY, DENSITY, ENROLLMENT
# ------------------------------------------------------------
urban_var <- pick_existing(
  c("nces_locale_group4", "nces_urban_rural_status", "urban_rural_status"),
  names(dt), "NCES urbanicity"
)

density_var <- pick_existing(
  c("pop_density_per_km2", "population_density_per_km2", "density_per_km2"),
  names(dt), "population density"
)

enroll_var <- pick_existing(
  c("enrollment_total", "race_total_enrollment_reported",
    "race_total_enrollment_race_sum", "enrollment"),
  names(dt), "student enrollment"
)

map2020_dt <- dt[
  year == 2020,
  .(
    join_id,
    nces_urbanicity = as.character(get(urban_var)),
    pop_density_per_km2 = safe_num(get(density_var)),
    enrollment_total = safe_num(get(enroll_var))
  )
]

map2020_dt <- map2020_dt[
  ,
  .(
    nces_urbanicity = na.omit(nces_urbanicity)[1],
    pop_density_per_km2 = mean(pop_density_per_km2, na.rm = TRUE),
    enrollment_total = mean(enrollment_total, na.rm = TRUE)
  ),
  by = join_id
]

map2020_dt[!is.finite(pop_density_per_km2), pop_density_per_km2 := NA_real_]
map2020_dt[!is.finite(enrollment_total), enrollment_total := NA_real_]
map2020_dt[, log_pop_density_plus1 := log1p(pop_density_per_km2)]
map2020_dt[, enrollment_total_plot := winsor_upper(enrollment_total, 0.99)]

map2020_sf <- geom2020 %>%
  left_join(as.data.frame(map2020_dt), by = "join_id")

fig1 <- (
  make_cat_map(
    map2020_sf,
    "nces_urbanicity",
    "A) NCES urbanicity, 2020",
    "Urbanicity"
  ) |
    make_cont_map(
      map2020_sf,
      "log_pop_density_plus1",
      "B) log(population density + 1), 2020",
      "log(persons/km² + 1)"
    ) |
    make_cont_map_short_legend(
      map2020_sf,
      "enrollment_total_plot",
      "C) Student enrollment, 2020",
      "Students, capped at p99"
    )
) +
  plot_annotation(
    title = "District urbanicity, population density, and enrollment, 2020"
  )

save_map(fig1, fig1_png, fig1_pdf, width = 15, height = 5)

# ------------------------------------------------------------
# 4) FIGURE 2: RACE SHARES, MEAN OVER THE ANALYSIS WINDOW (2010-2023 in the main run)
# ------------------------------------------------------------
race_vars <- c(
  pct_white = pick_existing(c("pct_white"), names(dt), "% White"),
  pct_black = pick_existing(c("pct_black"), names(dt), "% Black"),
  pct_hispanic = pick_existing(c("pct_hispanic"), names(dt), "% Hispanic"),
  pct_asian = pick_existing(c("pct_asian"), names(dt), "% Asian"),
  pct_aian = pick_existing(c("pct_aian"), names(dt), "% AIAN")
)

race_dt <- dt[
  year %in% ANALYSIS_YEARS,
  .(
    pct_white = mean(safe_num(get(race_vars["pct_white"])), na.rm = TRUE),
    pct_black = mean(safe_num(get(race_vars["pct_black"])), na.rm = TRUE),
    pct_hispanic = mean(safe_num(get(race_vars["pct_hispanic"])), na.rm = TRUE),
    pct_asian = mean(safe_num(get(race_vars["pct_asian"])), na.rm = TRUE),
    pct_aian = mean(safe_num(get(race_vars["pct_aian"])), na.rm = TRUE)
  ),
  by = join_id
]

for (v in names(race_dt)) {
  if (v != "join_id") race_dt[!is.finite(get(v)), (v) := NA_real_]
}

race_sf <- geom2020 %>%
  left_join(as.data.frame(race_dt), by = "join_id")

fig2 <- (
  make_cont_map(race_sf, "pct_white", "A) % White", "Mean share", label_percent = TRUE) |
    make_cont_map(race_sf, "pct_black", "B) % Black", "Mean share", label_percent = TRUE) |
    make_cont_map(race_sf, "pct_hispanic", "C) % Hispanic", "Mean share", label_percent = TRUE)
) /
  (
    make_cont_map(race_sf, "pct_asian", "D) % Asian", "Mean share", label_percent = TRUE) |
      make_cont_map(race_sf, "pct_aian", "E) % AIAN", "Mean share", label_percent = TRUE) |
      plot_spacer()
  ) +
  plot_annotation(
    title = paste0("Mean district racial/ethnic composition, ", WINDOW_LABEL, "")
  )

save_map(fig2, fig2_png, fig2_pdf, width = 15, height = 9)

# ------------------------------------------------------------
# 5) FIGURE 3: FINANCE VARIABLES, MEAN OVER FINANCE_YEARS (2010-2020 in the main run)
# ------------------------------------------------------------
finance_vars <- c(
  rev_total_pp = pick_existing(c("rev_total_pp"), names(dt), "total revenue per pupil"),
  rev_fed_pp = pick_existing(c("rev_fed_pp"), names(dt), "federal revenue per pupil"),
  rev_state_pp = pick_existing(c("rev_state_pp"), names(dt), "state revenue per pupil"),
  rev_local_pp = pick_existing(c("rev_local_pp"), names(dt), "local revenue per pupil"),
  rev_local_prop_tax_pp = pick_existing(c("rev_local_prop_tax_pp"), names(dt), "local property tax revenue per pupil"),
  debt_longterm_issued_pp = pick_existing(c("debt_longterm_issued_pp"), names(dt), "long-term debt issued per pupil"),
  outlay_capital_total_pp = pick_existing(c("outlay_capital_total_pp"), names(dt), "capital outlay per pupil"),
  outlay_capital_construction_pp = pick_existing(c("outlay_capital_construction_pp"), names(dt), "capital outlay construction per pupil"),
  capital_outlay_share_of_total_revenue = pick_existing(
    c("capital_outlay_share_of_total_revenue"),
    names(dt),
    "capital outlay share of total revenue"
  )
)

finance_dt <- dt[
  year %in% FINANCE_YEARS,
  .(
    rev_total_pp = mean(safe_num(get(finance_vars["rev_total_pp"])), na.rm = TRUE),
    rev_fed_pp = mean(safe_num(get(finance_vars["rev_fed_pp"])), na.rm = TRUE),
    rev_state_pp = mean(safe_num(get(finance_vars["rev_state_pp"])), na.rm = TRUE),
    rev_local_pp = mean(safe_num(get(finance_vars["rev_local_pp"])), na.rm = TRUE),
    rev_local_prop_tax_pp = mean(safe_num(get(finance_vars["rev_local_prop_tax_pp"])), na.rm = TRUE),
    debt_longterm_issued_pp = mean(safe_num(get(finance_vars["debt_longterm_issued_pp"])), na.rm = TRUE),
    outlay_capital_total_pp = mean(safe_num(get(finance_vars["outlay_capital_total_pp"])), na.rm = TRUE),
    outlay_capital_construction_pp = mean(safe_num(get(finance_vars["outlay_capital_construction_pp"])), na.rm = TRUE),
    capital_outlay_share_of_total_revenue = mean(safe_num(get(finance_vars["capital_outlay_share_of_total_revenue"])), na.rm = TRUE)
  ),
  by = join_id
]

finance_plot_vars <- setdiff(names(finance_dt), "join_id")
for (v in finance_plot_vars) {
  finance_dt[!is.finite(get(v)), (v) := NA_real_]
  if (v != "capital_outlay_share_of_total_revenue") {
    finance_dt[, paste0(v, "_plot") := winsor_upper(get(v), 0.99)]
  }
}

finance_sf <- geom2020 %>%
  left_join(as.data.frame(finance_dt), by = "join_id")

fig3 <- (
  make_cont_map(finance_sf, "rev_total_pp_plot", "A) Total revenue/pupil", paste0("$/pupil (", DOLLAR_LABEL, "), p99 cap")) |
    make_cont_map(finance_sf, "rev_fed_pp_plot", "B) Federal revenue/pupil", paste0("$/pupil (", DOLLAR_LABEL, "), p99 cap")) |
    make_cont_map(finance_sf, "rev_state_pp_plot", "C) State revenue/pupil", paste0("$/pupil (", DOLLAR_LABEL, "), p99 cap"))
) /
  (
    make_cont_map(finance_sf, "rev_local_pp_plot", "D) Local revenue/pupil", paste0("$/pupil (", DOLLAR_LABEL, "), p99 cap")) |
      make_cont_map(finance_sf, "rev_local_prop_tax_pp_plot", "E) Local property tax revenue/pupil", paste0("$/pupil (", DOLLAR_LABEL, "), p99 cap")) |
      make_cont_map(finance_sf, "debt_longterm_issued_pp_plot", "F) Long-term debt issued/pupil", paste0("$/pupil (", DOLLAR_LABEL, "), p99 cap"))
  ) /
  (
    make_cont_map(finance_sf, "outlay_capital_total_pp_plot", "G) Capital outlay/pupil", paste0("$/pupil (", DOLLAR_LABEL, "), p99 cap")) |
      make_cont_map(finance_sf, "outlay_capital_construction_pp_plot", "H) Capital outlay for construction/pupil", paste0("$/pupil (", DOLLAR_LABEL, "), p99 cap")) |
      make_cont_map(
        finance_sf,
        "capital_outlay_share_of_total_revenue",
        "I) Capital outlay share of total revenue",
        "Mean share",
        label_percent = TRUE
      )
  ) +
  plot_annotation(
    title = sprintf("Mean district finance variables, %d-%d (%s)", min(FINANCE_YEARS), max(FINANCE_YEARS), DOLLAR_LABEL)
  )

save_map(fig3, fig3_png, fig3_pdf, width = 15, height = 13)

# ------------------------------------------------------------
# 6) DIAGNOSTICS
# ------------------------------------------------------------
diag_dt <- rbindlist(list(
  data.table(
    figure = "Figure 1",
    variable = c("nces_urbanicity", "log_pop_density_plus1", "enrollment_total"),
    n_nonmissing = c(
      sum(!is.na(map2020_sf$nces_urbanicity)),
      sum(!is.na(map2020_sf$log_pop_density_plus1)),
      sum(!is.na(map2020_sf$enrollment_total))
    ),
    n_total = nrow(map2020_sf)
  ),
  data.table(
    figure = "Figure 2",
    variable = c("pct_white", "pct_black", "pct_hispanic", "pct_asian", "pct_aian"),
    n_nonmissing = c(
      sum(!is.na(race_sf$pct_white)),
      sum(!is.na(race_sf$pct_black)),
      sum(!is.na(race_sf$pct_hispanic)),
      sum(!is.na(race_sf$pct_asian)),
      sum(!is.na(race_sf$pct_aian))
    ),
    n_total = nrow(race_sf)
  ),
  data.table(
    figure = "Figure 3",
    variable = c(
      "rev_total_pp",
      "rev_fed_pp",
      "rev_state_pp",
      "rev_local_pp",
      "rev_local_prop_tax_pp",
      "debt_longterm_issued_pp",
      "outlay_capital_total_pp",
      "outlay_capital_construction_pp",
      "capital_outlay_share_of_total_revenue"
    ),
    n_nonmissing = c(
      sum(!is.na(finance_sf$rev_total_pp)),
      sum(!is.na(finance_sf$rev_fed_pp)),
      sum(!is.na(finance_sf$rev_state_pp)),
      sum(!is.na(finance_sf$rev_local_pp)),
      sum(!is.na(finance_sf$rev_local_prop_tax_pp)),
      sum(!is.na(finance_sf$debt_longterm_issued_pp)),
      sum(!is.na(finance_sf$outlay_capital_total_pp)),
      sum(!is.na(finance_sf$outlay_capital_construction_pp)),
      sum(!is.na(finance_sf$capital_outlay_share_of_total_revenue))
    ),
    n_total = nrow(finance_sf)
  )
), fill = TRUE)

diag_dt[, pct_nonmissing := round(100 * n_nonmissing / n_total, 2)]
fwrite(diag_dt, diag_csv)

cat("\nDONE: maps saved\n")
cat("Figure 1 PNG:", fig1_png, "\n")
cat("Figure 1 PDF:", fig1_pdf, "\n")
cat("Figure 2 PNG:", fig2_png, "\n")
cat("Figure 2 PDF:", fig2_pdf, "\n")
cat("Figure 3 PNG:", fig3_png, "\n")
cat("Figure 3 PDF:", fig3_pdf, "\n")
cat("Diagnostics:", diag_csv, "\n")

print(diag_dt)

# ---------------------------------------------------------------
# #Descriptive Statistics
# ---------------------------------------------------------------

# ============================================================
# Notes:
# Exposure trends, Figure 2, Tables S1-S7 replacement outputs
# Contiguous U.S. + DC only: removes AK, HI, PR
# Method:
#   1) Figure 2A uses max annual hazard-count category
#   2) FE trend models use district FE only
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(fixest)
  library(fst)
  library(readr)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(patchwork)
})

# ------------------------------------------------------------
# PATHS
# ------------------------------------------------------------
base_dir  <- DERIVED_DIR
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # folder depends on OZONE_MAIN
final_dir <- file.path(coexp_dir, "final_analytic_panel")

in_final_rdata <- file.path(final_dir, "district_year_final_analytic_panel.RData")
in_final_fst   <- file.path(final_dir, "district_year_final_analytic_panel.fst")
in_final_csv   <- file.path(final_dir, "district_year_final_analytic_panel.csv")

out_dir <- file.path(RESULTS_FINAL_DIR, "updated_results_exposure_trends")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# HELPERS
# ------------------------------------------------------------
safe_num <- function(x) {
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- NA_real_
  out
}

std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

pick_existing <- function(candidates, nms, label, required = TRUE) {
  hit <- candidates[candidates %in% nms]
  if (length(hit) == 0 && required) {
    stop("Could not find variable for ", label,
         "\nTried: ", paste(candidates, collapse = ", "))
  }
  if (length(hit) == 0) return(NA_character_)
  hit[1]
}

remove_nonconus <- function(x) {
  if (!("state_fips" %in% names(x))) {
    x[, state_fips := substr(join_id, 1, 2)]
  }
  x[, state_fips := sprintf("%02d", as.integer(state_fips))]
  x[!(state_fips %in% c("02", "15", "72"))]
}

# ------------------------------------------------------------
# LOAD FINAL PANEL
# ------------------------------------------------------------
if (file.exists(in_final_rdata)) {
  load(in_final_rdata)
  stopifnot(exists("district_year_final_analytic_panel"))
  dt <- as.data.table(district_year_final_analytic_panel)
} else if (file.exists(in_final_fst)) {
  dt <- as.data.table(read_fst(in_final_fst))
} else if (file.exists(in_final_csv)) {
  dt <- fread(in_final_csv)
} else {
  stop("Could not find final analytic panel.")
}

setnames(dt, names(dt), tolower(names(dt)))
dt[, join_id := std_join_id(join_id)]
dt[, year := as.integer(year)]

dt <- remove_nonconus(dt)
dt <- dt[year %in% ANALYSIS_YEARS]

# ------------------------------------------------------------
# KEY VARIABLES
# ------------------------------------------------------------
enroll_var <- pick_existing(
  c("enrollment_total", "race_total_enrollment_reported",
    "race_total_enrollment_race_sum", "enrollment"),
  names(dt),
  "student enrollment"
)

urban_var <- pick_existing(
  c("nces_locale_group4", "nces_urbanicity", "urbanicity",
    "nces_urban_rural_status", "urban_rural_status"),
  names(dt),
  "NCES urbanicity",
  required = FALSE
)

dt[, enrollment_use := safe_num(get(enroll_var))]
dt[is.na(enrollment_use) | enrollment_use < 0, enrollment_use := NA_real_]

if (!is.na(urban_var)) {
  dt[, nces_urbanicity_use := as.character(get(urban_var))]
} else {
  dt[, nces_urbanicity_use := NA_character_]
}

# Census region from state FIPS
northeast <- c("09", "23", "25", "33", "44", "50", "34", "36", "42")
midwest   <- c("18", "17", "26", "39", "55", "19", "20", "27", "29", "31", "38", "46")
south     <- c("10", "11", "12", "13", "24", "37", "45", "51", "54",
               "01", "21", "28", "47", "05", "22", "40", "48")
west      <- c("04", "08", "16", "30", "32", "35", "49", "56",
               "06", "41", "53")

dt[, census_region := fifelse(
  state_fips %in% northeast, "Northeast",
  fifelse(state_fips %in% midwest, "Midwest",
          fifelse(state_fips %in% south, "South",
                  fifelse(state_fips %in% west, "West", NA_character_)))
)]

# ------------------------------------------------------------
# EXPOSURE VARIABLES
# ------------------------------------------------------------
tc_var <- pick_existing(
  c("days_tc_storm_or_hurricane", "days_tc_storm",
    "days_tropical_storm", "days_tropical_cyclone",
    "tc_days", "tropical_cyclone_days"),
  names(dt),
  "tropical cyclone / tropical storm exposure",
  required = FALSE
)

main_hazard_vars <- c(
  heat = "days_heat_eh_paper",
  ozone = "days_ozone_ge140_ugm3",
  smoke = "days_smoke_gt0",
  wildfire_burn = "days_wildfire_burn_any"
)

if (!is.na(tc_var)) {
  main_hazard_vars <- c(main_hazard_vars, tropical_cyclone = tc_var)
}

primary_coexp_vars <- c(
  atleast_2 = "primary_days_atleast_2_hazards",
  atleast_3 = "primary_days_atleast_3_hazards",
  atleast_4 = "primary_days_atleast_4_hazards",
  atleast_5 = "primary_days_atleast_5_hazards",
  exactly_0 = "primary_days_exactly_0_hazards",
  exactly_1 = "primary_days_exactly_1_hazards",
  exactly_2 = "primary_days_exactly_2_hazards",
  exactly_3 = "primary_days_exactly_3_hazards",
  exactly_4 = "primary_days_exactly_4_hazards",
  exactly_5 = "primary_days_exactly_5_hazards"
)

main_hazard_vars <- main_hazard_vars[main_hazard_vars %in% names(dt)]
primary_coexp_vars <- primary_coexp_vars[primary_coexp_vars %in% names(dt)]
exposure_vars <- unique(c(unname(main_hazard_vars), unname(primary_coexp_vars)))

for (v in exposure_vars) {
  dt[, (v) := safe_num(get(v))]
}

exposure_labels <- c(
  days_heat_eh_paper = "Extreme heat",
  days_ozone_ge140_ugm3 = "Ozone >= 70 ppb",
  days_smoke_gt0 = "Wildfire smoke > 0 ug/m3",
  days_smoke_gt5 = "Wildfire smoke > 5 ug/m3",
  days_wildfire_burn_any = "Wildfire burn",
  primary_days_atleast_2_hazards = "At least 2 hazards",
  primary_days_atleast_3_hazards = "At least 3 hazards",
  primary_days_atleast_4_hazards = "At least 4 hazards",
  primary_days_atleast_5_hazards = "At least 5 hazards",
  primary_days_exactly_0_hazards = "Exactly 0 hazards",
  primary_days_exactly_1_hazards = "Exactly 1 hazard",
  primary_days_exactly_2_hazards = "Exactly 2 hazards",
  primary_days_exactly_3_hazards = "Exactly 3 hazards",
  primary_days_exactly_4_hazards = "Exactly 4 hazards",
  primary_days_exactly_5_hazards = "Exactly 5 hazards"
)

if (!is.na(tc_var)) {
  exposure_labels[tc_var] <- "Tropical cyclone / storm"
}

# ------------------------------------------------------------
# CREATE MAX ANNUAL HAZARD-COUNT CATEGORY
# This fixes Figure 2A.
# Category = highest simultaneous hazard count observed on any day
# within the district-year.
# ------------------------------------------------------------
needed_exact <- c(
  "primary_days_exactly_0_hazards",
  "primary_days_exactly_1_hazards",
  "primary_days_exactly_2_hazards",
  "primary_days_exactly_3_hazards",
  "primary_days_exactly_4_hazards",
  "primary_days_exactly_5_hazards"
)

missing_exact <- setdiff(needed_exact, names(dt))
if (length(missing_exact) > 0) {
  stop("Missing exact hazard-count variables: ", paste(missing_exact, collapse = ", "))
}

dt[
  ,
  max_hazard_count := fifelse(
    primary_days_exactly_5_hazards > 0, 5L,
    fifelse(primary_days_exactly_4_hazards > 0, 4L,
            fifelse(primary_days_exactly_3_hazards > 0, 3L,
                    fifelse(primary_days_exactly_2_hazards > 0, 2L,
                            fifelse(primary_days_exactly_1_hazards > 0, 1L, 0L))))
  )
]

dt[
  ,
  hazard_count_category := factor(
    fifelse(max_hazard_count == 0, "0 hazards",
            fifelse(max_hazard_count == 1, "1 hazard",
                    fifelse(max_hazard_count == 2, "2 hazards", "3+ hazards"))),
    levels = c("0 hazards", "1 hazard", "2 hazards", "3+ hazards")
  )
]

dt[, any_3plus_exact_days := max_hazard_count >= 3]

# ------------------------------------------------------------
# TABLE S1: EXTENSIVE MARGIN
# ------------------------------------------------------------
table_s1 <- dt[
  ,
  .(
    n_districts = uniqueN(join_id),
    n_districts_category = uniqueN(join_id),
    pct_districts_category = 100 * .N / .N
  ),
  by = .(year, hazard_count_category)
]

# Districts whose heat days are unknown (no baseline) have no hazard count, so they are in neither the categories nor the denominator
year_denoms <- dt[!is.na(max_hazard_count), .(n_districts_year = uniqueN(join_id)), by = year]

table_s1 <- dt[
  !is.na(max_hazard_count),
  .(n_districts_category = uniqueN(join_id)),
  by = .(year, hazard_count_category)
][
  year_denoms,
  on = "year"
][
  ,
  pct_districts_category := 100 * n_districts_category / n_districts_year
][
  order(year, hazard_count_category)
]

fwrite(table_s1, file.path(out_dir, "Table_S1_extensive_margin_max_hazard_category_by_year.csv"))

# Also keep original exact-day table for transparency
exact_vars <- needed_exact[needed_exact %in% names(dt)]

table_s1_exact_days <- rbindlist(lapply(exact_vars, function(v) {
  dt[
    ,
    .(
      n_districts = uniqueN(join_id),
      n_districts_any_days = sum(get(v) > 0, na.rm = TRUE),
      pct_districts_any_days = 100 * mean(get(v) > 0, na.rm = TRUE),
      mean_days = mean(get(v), na.rm = TRUE),
      total_district_days = sum(get(v), na.rm = TRUE),
      student_days = sum(get(v) * enrollment_use, na.rm = TRUE)
    ),
    by = year
  ][, exposure := exposure_labels[v]]
}), fill = TRUE)

setcolorder(
  table_s1_exact_days,
  c("exposure", "year", setdiff(names(table_s1_exact_days), c("exposure", "year")))
)

fwrite(table_s1_exact_days, file.path(out_dir, "Table_S1b_exact_hazard_day_categories_by_year.csv"))

# ------------------------------------------------------------
# TABLE S2: INTENSIVE MARGIN + INDIVIDUAL HAZARDS
# ------------------------------------------------------------
table_s2_all_years <- rbindlist(lapply(exposure_vars, function(v) {
  dt[
    ,
    .(
      n_districts = uniqueN(join_id),
      mean_district_days = mean(get(v), na.rm = TRUE),
      median_district_days = median(get(v), na.rm = TRUE),
      p90_district_days = quantile(get(v), 0.90, na.rm = TRUE),
      p95_district_days = quantile(get(v), 0.95, na.rm = TRUE),
      pct_districts_any = 100 * mean(get(v) > 0, na.rm = TRUE),
      total_district_days = sum(get(v), na.rm = TRUE),
      total_student_days = sum(get(v) * enrollment_use, na.rm = TRUE),
      mean_student_days_per_district = mean(get(v) * enrollment_use, na.rm = TRUE)
    ),
    by = year
  ][, exposure := exposure_labels[v]]
}), fill = TRUE)

setcolorder(
  table_s2_all_years,
  c("exposure", "year", setdiff(names(table_s2_all_years), c("exposure", "year")))
)

fwrite(table_s2_all_years, file.path(out_dir, "Table_S2_exposure_intensity_all_years.csv"))

table_s2_window <- table_s2_all_years[year %in% c(ANALYSIS_START, ANALYSIS_END)]
fwrite(table_s2_window, file.path(out_dir, paste0("Table_S2_exposure_intensity_", WINDOW_TAG, ".csv")))

# ------------------------------------------------------------
# TABLE S3: EARLY VS LATE PERIOD
# ------------------------------------------------------------
dt[, period := fifelse(year %in% EARLY_YEARS, "early",
                       fifelse(year %in% LATE_YEARS, "late", NA_character_))]

table_period <- rbindlist(lapply(exposure_vars, function(v) {
  dt[
    !is.na(period),
    .(
      n_district_years = .N,
      n_districts = uniqueN(join_id),
      mean_district_days = mean(get(v), na.rm = TRUE),
      median_district_days = median(get(v), na.rm = TRUE),
      pct_districts_any = 100 * mean(get(v) > 0, na.rm = TRUE),
      total_district_days = sum(get(v), na.rm = TRUE),
      total_student_days = sum(get(v) * enrollment_use, na.rm = TRUE),
      mean_student_days_per_district = mean(get(v) * enrollment_use, na.rm = TRUE)
    ),
    by = period
  ][, exposure := exposure_labels[v]]
}), fill = TRUE)

table_period_wide <- dcast(
  table_period,
  exposure ~ period,
  value.var = c("mean_district_days", "pct_districts_any", "mean_student_days_per_district")
)

if (all(c("mean_district_days_early", "mean_district_days_late") %in% names(table_period_wide))) {
  table_period_wide[
    ,
    pct_change_mean_district_days :=
      100 * (`mean_district_days_late` - `mean_district_days_early`) /
      `mean_district_days_early`
  ]
}

fwrite(table_period, file.path(out_dir, "Table_S3_early_late_period_long.csv"))
fwrite(table_period_wide, file.path(out_dir, "Table_S3_early_late_period_wide.csv"))

# ------------------------------------------------------------
# TABLE S4: PANEL FIXED-EFFECTS TREND MODELS
# district FE only because state-year FE absorbs year trend
# ------------------------------------------------------------
dt[, year_centered := year - ANALYSIS_START]

trend_vars <- c(
  "days_heat_eh_paper",
  "days_ozone_ge140_ugm3",
  "days_smoke_gt0",
  "days_wildfire_burn_any",
  "days_tc_storm_or_hurricane",
  "primary_days_atleast_2_hazards",
  "primary_days_atleast_3_hazards",
  "primary_days_atleast_4_hazards"
)

trend_vars <- trend_vars[trend_vars %in% names(dt)]

trend_models <- list()
skipped_trend_models <- list()

table_fe_trends <- rbindlist(lapply(trend_vars, function(v) {

  y <- dt[[v]]
  y_nonmiss <- y[!is.na(y)]

  if (length(unique(y_nonmiss)) < 2) {
    skipped_trend_models[[v]] <<- data.table(
      exposure = exposure_labels[v],
      variable = v,
      reason = "dependent variable is constant or all missing",
      n_obs_nonmissing = length(y_nonmiss)
    )
    return(NULL)
  }

  fml <- as.formula(paste0(v, " ~ year_centered | join_id"))

  mod <- tryCatch(
    feols(fml, data = dt, cluster = NAT_CL, warn = FALSE, notes = FALSE),
    error = function(e) e
  )

  if (inherits(mod, "error")) {
    skipped_trend_models[[v]] <<- data.table(
      exposure = exposure_labels[v],
      variable = v,
      reason = conditionMessage(mod),
      n_obs_nonmissing = length(y_nonmiss)
    )
    return(NULL)
  }

  trend_models[[v]] <<- mod

  co <- as.data.table(coeftable(mod), keep.rownames = "term")
  co <- co[term == "year_centered"]

  data.table(
    exposure = exposure_labels[v],
    variable = v,
    annual_change_days = co$Estimate,
    std_error = co$`Std. Error`,
    t_value = co$`t value`,
    p_value = co$`Pr(>|t|)`,
    n_obs = nobs(mod),
    within_r2 = fitstat(mod, "wr2")[[1]]
  )
}), fill = TRUE)

skipped_trend_models_dt <- rbindlist(skipped_trend_models, fill = TRUE)
if (!ncol(skipped_trend_models_dt)) skipped_trend_models_dt <- data.table(exposure = character(), reason = character())   # none skipped: the file still has to replace an older one

fwrite(table_fe_trends, file.path(out_dir, "Table_S4_panel_FE_annual_trends.csv"))
fwrite(skipped_trend_models_dt, file.path(out_dir, "Table_S4_panel_FE_annual_trends_skipped.csv"))
saveRDS(trend_models, file.path(out_dir, "panel_FE_annual_trend_models.rds"))

# ------------------------------------------------------------
# FIGURE 2: EXTENSIVE + INTENSIVE MARGINS
# Panel B uses distinct colors from Panel A
# Panel A = stacked bars showing max annual hazard-count category
# Panel B = mean annual district-days with >=2 and >=3 hazards
# ------------------------------------------------------------

# Make sure max annual hazard category exists
dt[
  ,
  max_hazard_count := fifelse(
    primary_days_exactly_5_hazards > 0, 5L,
    fifelse(primary_days_exactly_4_hazards > 0, 4L,
            fifelse(primary_days_exactly_3_hazards > 0, 3L,
                    fifelse(primary_days_exactly_2_hazards > 0, 2L,
                            fifelse(primary_days_exactly_1_hazards > 0, 1L, 0L))))
  )
]

dt[
  ,
  hazard_count_category := factor(
    fifelse(max_hazard_count == 0, "0 hazards",
            fifelse(max_hazard_count == 1, "1 hazard",
                    fifelse(max_hazard_count == 2, "2 hazards", "3+ hazards"))),
    levels = c("0 hazards", "1 hazard", "2 hazards", "3+ hazards")
  )
]

year_denoms <- dt[!is.na(max_hazard_count), .(n_districts_year = uniqueN(join_id)), by = year]

fig2_a <- dt[
  !is.na(max_hazard_count),
  .(n_districts = uniqueN(join_id)),
  by = .(year, hazard_count_category)
][
  year_denoms,
  on = "year"
][
  ,
  pct_districts := 100 * n_districts / n_districts_year
][
  order(year, hazard_count_category)
]

# Ensure missing categories show as zero in stacked bars
fig2_a <- CJ(
  year = sort(unique(dt$year)),
  hazard_count_category = levels(dt$hazard_count_category)
)[
  fig2_a,
  on = .(year, hazard_count_category)
]

fig2_a[is.na(n_districts), n_districts := 0]
fig2_a[is.na(n_districts_year), n_districts_year := year_denoms[.SD, on = "year", x.n_districts_year]]
fig2_a[is.na(pct_districts), pct_districts := 0]

# Panel B data
fig2_b_vars <- c(
  "primary_days_atleast_2_hazards",
  "primary_days_atleast_3_hazards"
)

fig2_b <- rbindlist(lapply(fig2_b_vars, function(v) {
  dt[
    ,
    .(
      mean_district_days = mean(get(v), na.rm = TRUE),
      pct_districts_any = 100 * mean(get(v) > 0, na.rm = TRUE),
      n_districts_any = sum(get(v) > 0, na.rm = TRUE)
    ),
    by = year
  ][, exposure := exposure_labels[v]]
}), fill = TRUE)

fig2_b[
  ,
  exposure := factor(
    exposure,
    levels = c("At least 2 hazards", "At least 3 hazards")
  )
]

# Data behind both panels; R/15z combines panel B with the school calendar means
fwrite(fig2_a, file.path(out_dir, "Figure_2_panel_a_data.csv"))
fwrite(fig2_b, file.path(out_dir, "Figure_2_panel_b_data.csv"))

# Panel A colors
panel_a_cols <- c(
  "0 hazards" = "grey65",
  "1 hazard"  = "#56B4E9",
  "2 hazards" = "#E69F00",
  "3+ hazards" = "#D55E00"
)

# Panel B distinct colors, intentionally not matching Panel A
panel_b_cols <- c(
  "At least 2 hazards" = "black",
  "At least 3 hazards" = "#CC0000"
)

p_a <- ggplot(fig2_a, aes(x = factor(year), y = pct_districts, fill = hazard_count_category)) +
  geom_col(width = 0.82) +
  scale_fill_manual(values = panel_a_cols, drop = FALSE) +
  scale_y_continuous(labels = percent_format(scale = 1), expand = c(0, 0)) + coord_cartesian(ylim = c(0, 100)) +
  labs(
    title = "A) Extensive margin: maximum annual hazard-count category",
    x = NULL,
    y = "Districts (%)",
    fill = NULL
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )

p_b <- ggplot(fig2_b, aes(x = year, y = mean_district_days, color = exposure, shape = exposure)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_color_manual(values = panel_b_cols, drop = FALSE) +
  scale_shape_manual(values = c("At least 2 hazards" = 16, "At least 3 hazards" = 17), drop = FALSE) +
  scale_x_continuous(breaks = ANALYSIS_YEARS) +
  labs(
    title = "B) Intensive margin: days with overlapping hazards",
    x = NULL,
    y = "Mean days per district-year",
    color = NULL,
    shape = NULL
  ) +
  theme_bw(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank()
  )

# Panel A on its own, for the Supporting Information
ggsave(file.path(out_dir, "Figure_SI_max_annual_hazard_category.png"), p_a + labs(title = NULL), width = 9, height = 4.8, dpi = 300, bg = "white")

fig2 <- p_a / p_b +
  plot_annotation(
    title = "Extensive and intensive margins of climate hazard co-exposure",
    subtitle = paste0("Main hazards: extreme heat, ozone >= 70 ppb, wildfire smoke > ", if (SMOKE_MAIN == "gt5") 5 else 0, " ug/m3, cyclone-associated strong wind, and wildfire burn"),
    theme = theme(
      plot.title = element_text(face = "bold", size = 18),
      plot.subtitle = element_text(size = 12)
    )
  )

ggsave(
  file.path(out_dir, "Figure_2_extensive_intensive_margins_reviewer_fixed.png"),
  fig2,
  width = 10.5,
  height = 9,
  dpi = 300,
  bg = "white"
)

ggsave(
  file.path(out_dir, "Figure_2_extensive_intensive_margins_reviewer_fixed.pdf"),
  fig2,
  width = 10.5,
  height = 9,
  bg = "white"
)

# ------------------------------------------------------------
# NUMBERS FOR DESCRIPTIVE RESULTS TEXT
# ------------------------------------------------------------

main_text_numbers <- data.table(
  metric = c(
    paste0("Pct districts max 3+ hazards, ", ANALYSIS_START),
    paste0("Pct districts max 3+ hazards, ", ANALYSIS_END),
    paste0("N districts max 3+ hazards, ", ANALYSIS_START),
    paste0("N districts max 3+ hazards, ", ANALYSIS_END),
    paste0("Pct districts max 1 hazard, ", ANALYSIS_START),
    paste0("Pct districts max 1 hazard, ", ANALYSIS_END),
    paste0("Pct districts max 2 hazards, ", ANALYSIS_START),
    paste0("Pct districts max 2 hazards, ", ANALYSIS_END),
    paste0("Pct districts any >=2 hazard days, ", ANALYSIS_START),
    paste0("Pct districts any >=2 hazard days, ", ANALYSIS_END),
    paste0("Pct districts any >=3 hazard days, ", ANALYSIS_START),
    paste0("Pct districts any >=3 hazard days, ", ANALYSIS_END),
    paste0("Mean days >=2 hazards, ", ANALYSIS_START),
    paste0("Mean days >=2 hazards, ", ANALYSIS_END),
    paste0("Mean days >=3 hazards, ", ANALYSIS_START),
    paste0("Mean days >=3 hazards, ", ANALYSIS_END)
  ),
  value = c(
    fig2_a[hazard_count_category == "3+ hazards" & year == ANALYSIS_START, pct_districts],
    fig2_a[hazard_count_category == "3+ hazards" & year == ANALYSIS_END, pct_districts],
    fig2_a[hazard_count_category == "3+ hazards" & year == ANALYSIS_START, n_districts],
    fig2_a[hazard_count_category == "3+ hazards" & year == ANALYSIS_END, n_districts],
    fig2_a[hazard_count_category == "1 hazard" & year == ANALYSIS_START, pct_districts],
    fig2_a[hazard_count_category == "1 hazard" & year == ANALYSIS_END, pct_districts],
    fig2_a[hazard_count_category == "2 hazards" & year == ANALYSIS_START, pct_districts],
    fig2_a[hazard_count_category == "2 hazards" & year == ANALYSIS_END, pct_districts],
    fig2_b[exposure == "At least 2 hazards" & year == ANALYSIS_START, pct_districts_any],
    fig2_b[exposure == "At least 2 hazards" & year == ANALYSIS_END, pct_districts_any],
    fig2_b[exposure == "At least 3 hazards" & year == ANALYSIS_START, pct_districts_any],
    fig2_b[exposure == "At least 3 hazards" & year == ANALYSIS_END, pct_districts_any],
    fig2_b[exposure == "At least 2 hazards" & year == ANALYSIS_START, mean_district_days],
    fig2_b[exposure == "At least 2 hazards" & year == ANALYSIS_END, mean_district_days],
    fig2_b[exposure == "At least 3 hazards" & year == ANALYSIS_START, mean_district_days],
    fig2_b[exposure == "At least 3 hazards" & year == ANALYSIS_END, mean_district_days]
  )
)

main_text_numbers[
  ,
  value_rounded := fifelse(
    grepl("^N districts", metric),
    as.character(round(value, 0)),
    as.character(round(value, 2))
  )
]

fwrite(
  main_text_numbers,
  file.path(out_dir, "main_text_replacement_numbers_figure2_reviewer_fixed.csv")
)

print(main_text_numbers)

# ------------------------------------------------------------
# TABLE S5 + FIGURE S4: REGIONAL SUMMARIES
# ------------------------------------------------------------
region_coexp_vars <- c(
  "primary_days_atleast_2_hazards",
  "primary_days_atleast_3_hazards"
)
region_coexp_vars <- region_coexp_vars[region_coexp_vars %in% names(dt)]

region_summary <- rbindlist(lapply(exposure_vars, function(v) {
  dt[
    !is.na(census_region),
    .(
      n_districts = uniqueN(join_id),
      mean_district_days = mean(get(v), na.rm = TRUE),
      pct_districts_any = 100 * mean(get(v) > 0, na.rm = TRUE),
      total_district_days = sum(get(v), na.rm = TRUE),
      mean_student_days_per_district = mean(get(v) * enrollment_use, na.rm = TRUE)
    ),
    by = .(year, census_region)
  ][, exposure := exposure_labels[v]]
}), fill = TRUE)

fwrite(region_summary, file.path(out_dir, "Table_S5_regional_exposure_summary.csv"))

region_fig_dt <- region_summary[exposure %in% exposure_labels[region_coexp_vars]]

fig_s4 <- ggplot(region_fig_dt, aes(x = year, y = mean_district_days, color = census_region)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  facet_wrap(~ exposure, scales = "free_y") +
  scale_x_continuous(breaks = ANALYSIS_YEARS) +
  labs(
    title = "Main-hazard co-exposure trends by region",
    x = NULL,
    y = "Mean days per district-year",
    color = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

ggsave(file.path(out_dir, "Figure_S4_region_coexposure_trends.png"),
       fig_s4, width = 10, height = 5.5, dpi = 300, bg = "white")

ggsave(file.path(out_dir, "Figure_S4_region_coexposure_trends.pdf"),
       fig_s4, width = 10, height = 5.5, bg = "white")

# ------------------------------------------------------------
# TABLE S6 + FIGURE S5: COMBINATION EXPOSURES BY REGION
# ------------------------------------------------------------
combo_vars <- grep("^primary_.*__and__", names(dt), value = TRUE)

combo_labels <- function(x) {
  x |>
    str_replace("^primary_", "") |>
    str_replace_all("__and__", " + ") |>
    str_replace_all("heat_eh_paper", "Heat") |>
    str_replace_all("ozone_ge140_ugm3", "Ozone >= 70 ppb") |>
    str_replace_all("smoke_gt0", "Smoke > 0") |>
    str_replace_all("tc_storm_or_hurricane", STORM_LABEL) |>
    str_replace_all("wildfire_burn_any", "Wildfire burn")
}

combo_summary <- rbindlist(lapply(combo_vars, function(v) {
  dt[
    !is.na(census_region),
    .(
      total_district_days = sum(get(v), na.rm = TRUE),
      mean_district_days = mean(get(v), na.rm = TRUE)
    ),
    by = census_region
  ][
    ,
    `:=`(
      variable = v,
      combination = combo_labels(v),
      n_hazards = str_count(v, "__and__") + 1
    )
  ]
}), fill = TRUE)

fwrite(combo_summary, file.path(out_dir, "Table_S6_combination_exposures_by_region.csv"))

pair_top <- combo_summary[n_hazards == 2][
  order(census_region, -total_district_days)
][
  ,
  head(.SD, 5),
  by = census_region
]

fig_s5 <- ggplot(
  pair_top,
  aes(x = reorder(combination, total_district_days), y = total_district_days)
) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ census_region, scales = "free") +
  scale_y_continuous(labels = comma) +
  labs(
    title = paste0("Most common pairwise main-hazard co-exposures by region, ", WINDOW_LABEL, ""),
    x = NULL,
    y = "Total district-days"
  ) +
  theme_bw(base_size = 10) +
  theme(plot.title = element_text(face = "bold"))

ggsave(file.path(out_dir, "Figure_S5_pairwise_combinations_by_region.png"),
       fig_s5, width = 11, height = 7, dpi = 300, bg = "white")

ggsave(file.path(out_dir, "Figure_S5_pairwise_combinations_by_region.pdf"),
       fig_s5, width = 11, height = 7, bg = "white")

# ------------------------------------------------------------
# TABLE S7 + FIGURE S8: URBANICITY SUMMARIES
# ------------------------------------------------------------
urban_summary <- rbindlist(lapply(exposure_vars, function(v) {
  dt[
    !is.na(nces_urbanicity_use),
    .(
      n_districts = uniqueN(join_id),
      mean_district_days = mean(get(v), na.rm = TRUE),
      pct_districts_any = 100 * mean(get(v) > 0, na.rm = TRUE),
      total_district_days = sum(get(v), na.rm = TRUE),
      mean_student_days_per_district = mean(get(v) * enrollment_use, na.rm = TRUE)
    ),
    by = .(year, nces_urbanicity = nces_urbanicity_use)
  ][, exposure := exposure_labels[v]]
}), fill = TRUE)

fwrite(urban_summary, file.path(out_dir, "Table_S7_urbanicity_exposure_summary.csv"))

urban_fig_dt <- urban_summary[exposure %in% exposure_labels[region_coexp_vars]]

fig_s8 <- ggplot(urban_fig_dt, aes(x = year, y = mean_district_days, color = nces_urbanicity)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.8) +
  facet_wrap(~ exposure, scales = "free_y") +
  scale_x_continuous(breaks = ANALYSIS_YEARS) +
  labs(
    title = "Main-hazard co-exposure trends by NCES urbanicity",
    x = NULL,
    y = "Mean days per district-year",
    color = NULL
  ) +
  theme_bw(base_size = 11) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

ggsave(file.path(out_dir, "Figure_S8_urbanicity_coexposure_trends.png"),
       fig_s8, width = 10, height = 5.5, dpi = 300, bg = "white")

ggsave(file.path(out_dir, "Figure_S8_urbanicity_coexposure_trends.pdf"),
       fig_s8, width = 10, height = 5.5, bg = "white")

# ------------------------------------------------------------
# MAIN TEXT REPLACEMENT NUMBERS
# ------------------------------------------------------------
main_text_numbers <- data.table(
  metric = c(
    paste0("Pct districts max 3+ hazards, ", ANALYSIS_START),
    paste0("Pct districts max 3+ hazards, ", ANALYSIS_END),
    paste0("N districts max 3+ hazards, ", ANALYSIS_START),
    paste0("N districts max 3+ hazards, ", ANALYSIS_END),
    paste0("Pct districts max exactly 1 hazard, ", ANALYSIS_START),
    paste0("Pct districts max exactly 1 hazard, ", ANALYSIS_END),
    paste0("Pct districts max exactly 2 hazards, ", ANALYSIS_START),
    paste0("Pct districts max exactly 2 hazards, ", ANALYSIS_END),
    paste0("Mean days >=2 hazards, ", ANALYSIS_START),
    paste0("Mean days >=2 hazards, ", ANALYSIS_END),
    paste0("Mean days >=3 hazards, ", ANALYSIS_START),
    paste0("Mean days >=3 hazards, ", ANALYSIS_END)
  ),
  value = c(
    fig2_a[hazard_count_category == "3+ hazards" & year == ANALYSIS_START, pct_districts],
    fig2_a[hazard_count_category == "3+ hazards" & year == ANALYSIS_END, pct_districts],
    fig2_a[hazard_count_category == "3+ hazards" & year == ANALYSIS_START, n_districts],
    fig2_a[hazard_count_category == "3+ hazards" & year == ANALYSIS_END, n_districts],
    fig2_a[hazard_count_category == "1 hazard" & year == ANALYSIS_START, pct_districts],
    fig2_a[hazard_count_category == "1 hazard" & year == ANALYSIS_END, pct_districts],
    fig2_a[hazard_count_category == "2 hazards" & year == ANALYSIS_START, pct_districts],
    fig2_a[hazard_count_category == "2 hazards" & year == ANALYSIS_END, pct_districts],
    table_s2_all_years[exposure == "At least 2 hazards" & year == ANALYSIS_START, mean_district_days],
    table_s2_all_years[exposure == "At least 2 hazards" & year == ANALYSIS_END, mean_district_days],
    table_s2_all_years[exposure == "At least 3 hazards" & year == ANALYSIS_START, mean_district_days],
    table_s2_all_years[exposure == "At least 3 hazards" & year == ANALYSIS_END, mean_district_days]
  )
)

main_text_numbers[
  ,
  value_rounded := fifelse(
    grepl("^N districts", metric),
    as.character(round(value, 0)),
    as.character(round(value, 2))
  )
]

fwrite(main_text_numbers, file.path(out_dir, "main_text_replacement_numbers.csv"))

# ------------------------------------------------------------
# FINAL OUTPUT
# ------------------------------------------------------------
cat("\nDONE. Outputs saved to:\n", out_dir, "\n\n")
cat("Main outputs:\n")
cat("Figure_2_extensive_intensive_margins.png/pdf\n")
cat("Table_S1_extensive_margin_max_hazard_category_by_year.csv\n")
cat("Table_S1b_exact_hazard_day_categories_by_year.csv\n")
cat("Table_S2_exposure_intensity_all_years.csv\n")
cat(paste0("Table_S2_exposure_intensity_", WINDOW_TAG, ".csv\n"))
cat("Table_S3_early_late_period_wide.csv\n")
cat("Table_S4_panel_FE_annual_trends.csv\n")
cat("Table_S5_regional_exposure_summary.csv\n")
cat("Table_S6_combination_exposures_by_region.csv\n")
cat("Table_S7_urbanicity_exposure_summary.csv\n")
cat("main_text_replacement_numbers.csv\n\n")

print(main_text_numbers)
print(table_fe_trends)

# ============================================================
# WORD-READY SUPPLEMENT TABLES S1-S7
# Uses NCES urbanicity categories, not binary urban/rural
# Outputs:
#   - TSV files you can paste into Word
#   - optional DOCX with all tables if officer/flextable installed
# ============================================================

word_dir <- file.path(out_dir, "word_ready_tables")
dir.create(word_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# Helpers
# ------------------------------------------------------------

fmt_n <- function(x) formatC(as.integer(round(x)), format = "d", big.mark = ",")
fmt_pct <- function(x, digits = 1) paste0(formatC(x, format = "f", digits = digits), "%")
fmt_num <- function(x, digits = 2) formatC(x, format = "f", digits = digits, big.mark = ",")
fmt_signed <- function(x, digits = 2) {
  paste0(ifelse(x >= 0, "+", ""), formatC(x, format = "f", digits = digits, big.mark = ","))
}

clean_exposure_label <- function(x) {
  dplyr::recode(
    x,
    "Extreme heat" = "Heat",
    "Ozone >= 70 ppb" = "Ozone ≥ 70 ppb",
    "Wildfire smoke > 0 ug/m3" = "Smoke > 0 μg/m³",
    "Wildfire smoke > 5 ug/m3" = "Smoke > 5 μg/m³",
    "Tropical cyclone / storm" = STORM_LABEL,
    "Wildfire burn" = "Wildfire Burn",
    "At least 2 hazards" = "≥2 hazards",
    "At least 3 hazards" = "≥3 hazards",
    "At least 4 hazards" = "≥4 hazards",
    "At least 5 hazards" = "≥5 hazards",
    .default = x
  )
}

write_word_tsv <- function(x, filename) {
  data.table::fwrite(
    x,
    file.path(word_dir, filename),
    sep = "\t",
    quote = FALSE,
    na = ""
  )
}

# Standardize NCES categories
dt[, nces_urbanicity_word := as.character(nces_urbanicity_use)]
dt[
  grepl("city", tolower(nces_urbanicity_word)), nces_urbanicity_word := "City"
]
dt[
  grepl("suburb", tolower(nces_urbanicity_word)), nces_urbanicity_word := "Suburb"
]
dt[
  grepl("town", tolower(nces_urbanicity_word)), nces_urbanicity_word := "Town"
]
dt[
  grepl("rural", tolower(nces_urbanicity_word)), nces_urbanicity_word := "Rural"
]
dt[
  !(nces_urbanicity_word %in% c("City", "Suburb", "Town", "Rural")),
  nces_urbanicity_word := NA_character_
]

# ------------------------------------------------------------
# TABLE S1: Extensive margin
# ------------------------------------------------------------

table_s1_word <- copy(table_s1)

table_s1_word[
  ,
  cell := paste0(
    fmt_n(n_districts_category),
    " (",
    fmt_pct(pct_districts_category),
    ")"
  )
]

table_s1_word <- dcast(
  table_s1_word,
  year ~ hazard_count_category,
  value.var = "cell"
)

setnames(table_s1_word, "year", "Year")

for (cc in c("0 hazards", "1 hazard", "2 hazards", "3+ hazards")) {
  if (!(cc %in% names(table_s1_word))) table_s1_word[, (cc) := "0 (0.0%)"]
}

setcolorder(table_s1_word, c("Year", "0 hazards", "1 hazard", "2 hazards", "3+ hazards"))

write_word_tsv(table_s1_word, "Table_S1_extensive_margin_word_ready.tsv")

# ------------------------------------------------------------
# TABLE S2: Hazard exposure intensity, first and last analysis year (2010 and 2023 in the main run)
# ------------------------------------------------------------

table_s2_keep <- c(
  "Extreme heat",
  "Ozone >= 70 ppb",
  "Wildfire smoke > 0 ug/m3",
  "Tropical cyclone / storm",
  "Wildfire burn",
  "At least 2 hazards",
  "At least 3 hazards"
)

table_s2_tmp <- table_s2_all_years[
  exposure %in% table_s2_keep & year %in% c(ANALYSIS_START, ANALYSIS_END)
]

table_s2_word <- dcast(
  table_s2_tmp,
  exposure ~ year,
  value.var = c(
    "mean_district_days",
    "pct_districts_any",
    "mean_student_days_per_district"
  )
)

table_s2_word[
  ,
  Exposure := clean_exposure_label(exposure)
]

# Columns for the first and last year of the analysis window
y0 <- as.character(ANALYSIS_START)
y1 <- as.character(ANALYSIS_END)
table_s2_word <- table_s2_word[, .(
  Exposure,
  d0 = fmt_num(get(paste0("mean_district_days_", y0)), 2),
  d1 = fmt_num(get(paste0("mean_district_days_", y1)), 2),
  i0 = fmt_pct(get(paste0("pct_districts_any_", y0)), 1),
  i1 = fmt_pct(get(paste0("pct_districts_any_", y1)), 1),
  p0 = fmt_n(get(paste0("mean_student_days_per_district_", y0))),
  p1 = fmt_n(get(paste0("mean_student_days_per_district_", y1)))
)]
setnames(table_s2_word, c("d0", "d1", "i0", "i1", "p0", "p1"),
         paste(rep(c("District-days", "Impacted", "Person-days"), each = 2), c(y0, y1)))

write_word_tsv(table_s2_word, paste0("Table_S2_hazard_intensity_", WINDOW_TAG, "_word_ready.tsv"))

# ------------------------------------------------------------
# TABLE S3: Early vs late + FE trend
# ------------------------------------------------------------

table_s3_keep <- c(
  "Extreme heat",
  "Ozone >= 70 ppb",
  "Wildfire smoke > 0 ug/m3",
  "Tropical cyclone / storm",
  "Wildfire burn",
  "At least 2 hazards",
  "At least 3 hazards"
)

table_s3_base <- table_period_wide[exposure %in% table_s3_keep]

table_s3_base[
  ,
  Difference := `mean_district_days_late` - `mean_district_days_early`
]

table_s3_base <- merge(
  table_s3_base,
  table_fe_trends[, .(exposure, annual_change_days)],
  by = "exposure",
  all.x = TRUE
)

table_s3_base[
  ,
  Exposure := clean_exposure_label(exposure)
]

table_s3_word <- table_s3_base[
  ,
  .(
    Exposure,
    early_mean = fmt_num(`mean_district_days_early`, 2),
    late_mean = fmt_num(`mean_district_days_late`, 2),
    Difference = fmt_signed(Difference, 2),
    `% change` = paste0(fmt_signed(pct_change_mean_district_days, 1), "%"),
    `FE annual trend` = fmt_signed(annual_change_days, 2)
  )
]

setnames(table_s3_word, c("early_mean", "late_mean"), paste(c(EARLY_LABEL, LATE_LABEL), "mean"))
write_word_tsv(table_s3_word, "Table_S3_time_trend_tests_word_ready.tsv")

# ------------------------------------------------------------
# TABLE S4: Primary pairwise main-hazard co-exposures
# ------------------------------------------------------------

primary_pair_vars <- grep("^primary_.*__and__", names(dt), value = TRUE)
primary_pair_vars <- primary_pair_vars[stringr::str_count(primary_pair_vars, "__and__") == 1]

label_primary_pair <- function(x) {
  x |>
    stringr::str_replace("^primary_", "") |>
    stringr::str_replace_all("__and__", " + ") |>
    stringr::str_replace_all("heat_eh_paper", "Heat") |>
    stringr::str_replace_all("ozone_ge140_ugm3", "Ozone ≥ 70 ppb") |>
    stringr::str_replace_all("smoke_gt0", "Smoke > 0 μg/m³") |>
    stringr::str_replace_all("tc_storm_or_hurricane", STORM_LABEL) |>
    stringr::str_replace_all("wildfire_burn_any", "Wildfire Burn")
}

table_s4 <- rbindlist(lapply(primary_pair_vars, function(v) {
  x <- safe_num(dt[[v]])
  data.table(
    `Co-exposure` = label_primary_pair(v),
    `District-days raw` = sum(x, na.rm = TRUE),
    `Mean days raw` = mean(x, na.rm = TRUE),
    `P95 days raw` = as.numeric(quantile(x, 0.95, na.rm = TRUE, names = FALSE)),
    `% district-years raw` = 100 * mean(x > 0, na.rm = TRUE),
    `Districts affected raw` = uniqueN(dt[x > 0, join_id])
  )
}), fill = TRUE)

setorder(table_s4, -`District-days raw`)
table_s4[, Rank := seq_len(.N)]

table_s4_word <- table_s4[
  ,
  .(
    Rank,
    `Co-exposure`,
    `District-days` = fmt_n(`District-days raw`),
    `Mean days` = fmt_num(`Mean days raw`, 2),
    `P95 days` = fmt_num(`P95 days raw`, 1),
    `% district-years` = fmt_pct(`% district-years raw`, 1),
    `Districts affected` = fmt_n(`Districts affected raw`)
  )
]

write_word_tsv(table_s4_word, "Table_S4_primary_pairwise_word_ready.tsv")

# ------------------------------------------------------------
# TABLE S5: Sensitivity pairwise co-exposures
# ------------------------------------------------------------

supp_pair_vars <- grep("^supp_.*__and__", names(dt), value = TRUE)
supp_pair_vars <- supp_pair_vars[stringr::str_count(supp_pair_vars, "__and__") == 1]

label_supp_pair <- function(x) {
  x |>
    stringr::str_replace("^supp_", "") |>
    stringr::str_replace_all("__and__", " + ") |>
    stringr::str_replace_all("heat_eh_paper", "Heat") |>
    stringr::str_replace_all("ozone_ge140_ugm3", "Ozone ≥ 70 ppb") |>
    stringr::str_replace_all("smoke_gt5", "Smoke > 5 μg/m³") |>
    stringr::str_replace_all("tc_hurricane", "Cyclone-associated hurricane-force wind") |>
    stringr::str_replace_all("wildfire_burn_any", "Wildfire Burn")
}

table_s5 <- rbindlist(lapply(supp_pair_vars, function(v) {
  x <- safe_num(dt[[v]])
  data.table(
    `Co-exposure` = label_supp_pair(v),
    `District-days raw` = sum(x, na.rm = TRUE),
    `Mean days raw` = mean(x, na.rm = TRUE),
    `P95 days raw` = as.numeric(quantile(x, 0.95, na.rm = TRUE, names = FALSE)),
    `% district-years raw` = 100 * mean(x > 0, na.rm = TRUE),
    `Districts affected raw` = uniqueN(dt[x > 0, join_id])
  )
}), fill = TRUE)

setorder(table_s5, -`District-days raw`)
table_s5[, Rank := seq_len(.N)]

table_s5_word <- table_s5[
  ,
  .(
    Rank,
    `Co-exposure`,
    `District-days` = fmt_n(`District-days raw`),
    `Mean days` = fmt_num(`Mean days raw`, 2),
    `P95 days` = fmt_num(`P95 days raw`, 1),
    `% district-years` = fmt_pct(`% district-years raw`, 1),
    `Districts affected` = fmt_n(`Districts affected raw`)
  )
]

write_word_tsv(table_s5_word, "Table_S5_sensitivity_pairwise_word_ready.tsv")

# ------------------------------------------------------------
# TABLE S6: Top five primary pairwise co-exposures by Census region
# ------------------------------------------------------------

region_denoms <- dt[
  !is.na(census_region),
  .(n_district_years_region = .N),
  by = census_region
]

table_s6 <- rbindlist(lapply(primary_pair_vars, function(v) {
  xlab <- label_primary_pair(v)

  dt[
    !is.na(census_region),
    .(
      `District-days raw` = sum(safe_num(get(v)), na.rm = TRUE),
      `% district-years raw` = 100 * mean(safe_num(get(v)) > 0, na.rm = TRUE),
      `Districts affected raw` = uniqueN(join_id[safe_num(get(v)) > 0])
    ),
    by = census_region
  ][
    ,
    `Co-exposure` := xlab
  ]
}), fill = TRUE)

table_s6 <- table_s6[
  ,
  head(.SD[order(-`District-days raw`)], 5),
  by = census_region
]

table_s6[
  ,
  Rank := seq_len(.N),
  by = census_region
]

setnames(table_s6, "census_region", "Region")

table_s6_word <- table_s6[
  order(Region, Rank),
  .(
    Region,
    Rank,
    `Co-exposure`,
    `District-days` = fmt_n(`District-days raw`),
    `% district-years` = fmt_pct(`% district-years raw`, 1),
    `Districts affected` = fmt_n(`Districts affected raw`)
  )
]

write_word_tsv(table_s6_word, "Table_S6_top_pairwise_by_region_word_ready.tsv")

# ------------------------------------------------------------
# TABLE S7: Mean annual hazard exposure by NCES urbanicity, LATE_YEARS (2017-2023 in the main run)
# ------------------------------------------------------------

table_s7_vars <- c(
  "Heat (days)" = "days_heat_eh_paper",
  "Ozone ≥ 70 ppb (days)" = "days_ozone_ge140_ugm3",
  "Wildfire smoke > 0 μg/m³ (days)" = "days_smoke_gt0",
  "Cyclone-associated strong wind (days)" = tc_var,
  "Wildfire burn (days)" = "days_wildfire_burn_any",
  "≥2 hazards (days)" = "primary_days_atleast_2_hazards",
  "≥3 hazards (days)" = "primary_days_atleast_3_hazards"
)

table_s7_vars <- table_s7_vars[!is.na(table_s7_vars) & table_s7_vars %in% names(dt)]

table_s7_long <- rbindlist(lapply(names(table_s7_vars), function(lbl) {
  v <- table_s7_vars[[lbl]]

  dt[
    year %in% LATE_YEARS & !is.na(nces_urbanicity_word),
    .(
      mean_days = mean(safe_num(get(v)), na.rm = TRUE)
    ),
    by = nces_urbanicity_word
  ][
    ,
    Hazard := lbl
  ]
}), fill = TRUE)

table_s7_word <- dcast(
  table_s7_long,
  Hazard ~ nces_urbanicity_word,
  value.var = "mean_days"
)

for (cc in c("City", "Suburb", "Town", "Rural")) {
  if (!(cc %in% names(table_s7_word))) table_s7_word[, (cc) := NA_real_]
}

table_s7_word <- table_s7_word[
  ,
  .(
    Hazard,
    City = fmt_num(City, 2),
    Suburb = fmt_num(Suburb, 2),
    Town = fmt_num(Town, 2),
    Rural = fmt_num(Rural, 2)
  )
]

write_word_tsv(table_s7_word, paste0("Table_S7_NCES_urbanicity_mean_exposure_", sub("-", "_", LATE_LABEL), "_word_ready.tsv"))

# ------------------------------------------------------------
# Optional: one DOCX with all Word-ready tables
# ------------------------------------------------------------

if (requireNamespace("officer", quietly = TRUE) &&
    requireNamespace("flextable", quietly = TRUE)) {

  library(officer)
  library(flextable)

  doc <- read_docx()

  add_table <- function(doc, title, note, tbl) {
    doc <- body_add_par(doc, title, style = "heading 2")
    if (!is.null(note) && nzchar(note)) {
      doc <- body_add_par(doc, note, style = "Normal")
    }
    ft <- flextable(tbl)
    ft <- autofit(ft)
    ft <- fontsize(ft, size = 9, part = "all")
    ft <- bold(ft, part = "header")
    doc <- body_add_flextable(doc, ft)
    doc <- body_add_par(doc, "", style = "Normal")
    doc
  }

  doc <- add_table(
    doc,
    paste0("Table S1. Extensive margin: distribution of districts by number of main hazards, ", WINDOW_LABEL, ""),
    "Values are the number of districts and the percentage of districts.",
    table_s1_word
  )

  doc <- add_table(
    doc,
    paste0("Table S2. Hazard exposure intensity and population-weighted exposure, ", ANALYSIS_START, " and ", ANALYSIS_END, ""),
    "District-days are mean days per district-year. Person-days are mean student-days per district-year. Impacted refers to the percentage of districts with any exposure.",
    table_s2_word
  )

  doc <- add_table(
    doc,
    "Table S3. Time-trend tests for main exposures",
    "Fixed-effects trend coefficients represent the annual change in days per district-year.",
    table_s3_word
  )

  doc <- add_table(
    doc,
    paste0("Table S4. Most common pairwise main-hazard co-exposures, ", WINDOW_LABEL, ""),
    "Ranked by total district-days.",
    table_s4_word
  )

  doc <- add_table(
    doc,
    paste0("Table S5. Supplementary pairwise co-exposures, ", WINDOW_LABEL, ""),
    "Supplementary definitions include smoke >5 μg/m³ and cyclone-associated hurricane-force wind.",
    table_s5_word
  )

  doc <- add_table(
    doc,
    paste0("Table S6. Top five pairwise main-hazard co-exposures by region, ", WINDOW_LABEL, ""),
    "",
    table_s6_word
  )

  doc <- add_table(
    doc,
    paste0("Table S7. Mean annual hazard exposure by NCES urbanicity, ", LATE_LABEL, ""),
    "",
    table_s7_word
  )

  print(doc, target = file.path(word_dir, "Supplement_Tables_S1_S7_word_ready.docx"))
}

cat("\nDONE: Word-ready tables saved to:\n", word_dir, "\n")
cat("TSV files can be opened or copied directly into Word.\n")

# ---------------------------------------------------------------
# #Casey Table 1,2, Figures 1-4
# ---------------------------------------------------------------

# ============================================================
# DISTRICT-DAY HAZARD OVERLAP TABLES + FIGURES
# CONTIGUOUS U.S. + DC ONLY
# Adds primary + sensitivity specific 3+ hazard-combination maps
# Primary: smoke >0 + cyclone-associated strong wind
# Sensitivity: smoke >5 + cyclone-associated hurricane-force wind
# Shows zero-day combinations as blank maps
# Removes Alaska, Hawaii, Puerto Rico from annual, daily, and map data
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(stringr)
  library(lubridate)
  library(fst)
  library(ggplot2)
  library(scales)
  library(patchwork)
})

options(timeout = 600)
sf::sf_use_s2(FALSE)

# ------------------------------------------------------------
# 0) PATHS
# ------------------------------------------------------------

base_dir <- DERIVED_DIR
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # folder depends on OZONE_MAIN
final_dir <- file.path(coexp_dir, "final_analytic_panel")

out_dir <- file.path(
  RESULTS_DIR,
  paste0("district_overlap_outputs_", WINDOW_TAG, "_INTENSIVE_EXTENSIVE_NCES_CONUS_DC")
)

tables_dir <- file.path(out_dir, "tables")
fig_dir <- file.path(out_dir, "figures")
objects_dir <- file.path(out_dir, "objects")

for (dd in c(
  out_dir, tables_dir, fig_dir, objects_dir,
  file.path(fig_dir, "yearly_single"),
  file.path(fig_dir, "yearly_pairwise_primary"),
  file.path(fig_dir, "yearly_pairwise_sensitivity"),
  file.path(fig_dir, "yearly_threeplus_primary"),
  file.path(fig_dir, "yearly_threeplus_specific"),
  file.path(fig_dir, "yearly_threeplus_specific_sensitivity")
)) {
  dir.create(dd, recursive = TRUE, showWarnings = FALSE)
}

year_start <- as.integer(ANALYSIS_START)
year_end <- as.integer(ANALYSIS_END)
years_use <- year_start:year_end
date_start <- as.Date(sprintf("%d-01-01", year_start))
date_end <- as.Date(sprintf("%d-12-31", year_end))

daily_fst_candidates <- c(
  file.path(coexp_dir, "district_day_2010_2023_hazards_coexposures.fst"),
  file.path(final_dir, "district_day_2010_2023_hazards_coexposures.fst"),
  list.files(
    coexp_dir,
    pattern = "district_day_2010_2023_hazards_coexposures.*\\.fst$|district.*day.*hazards.*coexposures.*\\.fst$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
)

daily_csv_candidates <- c(
  file.path(coexp_dir, "district_day_2010_2023_hazards_coexposures.csv"),
  file.path(final_dir, "district_day_2010_2023_hazards_coexposures.csv"),
  list.files(
    coexp_dir,
    pattern = "district_day_2010_2023_hazards_coexposures.*\\.csv$|district.*day.*hazards.*coexposures.*\\.csv$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
)

annual_rdata_candidates <- c(
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.RData"),
  file.path(final_dir, "district_year_final_analytic_panel.RData"),
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.rdata"),
  file.path(final_dir, "district_year_final_analytic_panel.rdata")
)

annual_fst_candidates <- c(
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.fst"),
  file.path(final_dir, "district_year_final_analytic_panel.fst")
)

annual_csv_candidates <- c(
  file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.csv"),
  file.path(final_dir, "district_year_final_analytic_panel.csv")
)

geom_gpkg_candidates <- c(
  file.path(coexp_dir, "district_geometry_2023_with_hazard_summaries.gpkg"),
  file.path(final_dir, "district_geometry_2023_with_hazard_summaries.gpkg"),
  file.path(coexp_dir, "district_geometry_2023_with_burn.gpkg"),
  file.path(final_dir, "district_geometry_2023_with_burn.gpkg"),
  file.path(base_dir, "district_geometry_2023_with_burn.gpkg"),
  file.path(base_dir, "district_geometry_2023.gpkg"),
  list.files(
    coexp_dir,
    pattern = "district_geometry_2023.*\\.gpkg$|district.*geometry.*hazard.*\\.gpkg$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
)

pick_existing <- function(paths) {
  paths <- unique(paths[!is.na(paths) & nzchar(paths)])
  hit <- paths[file.exists(paths)][1]
  if (length(hit) == 0 || is.na(hit)) NA_character_ else hit
}

find_existing <- function(paths, label) {
  hit <- pick_existing(paths)
  if (is.na(hit)) {
    stop("Could not find ", label, ". Checked:\n", paste(paths, collapse = "\n"))
  }
  hit
}

daily_fst <- pick_existing(daily_fst_candidates)
daily_csv <- pick_existing(daily_csv_candidates)
annual_rdata <- pick_existing(annual_rdata_candidates)
annual_fst <- pick_existing(annual_fst_candidates)
annual_csv <- pick_existing(annual_csv_candidates)
geom_gpkg <- find_existing(geom_gpkg_candidates, "district geometry GeoPackage")

if (is.na(daily_fst) && is.na(daily_csv)) {
  stop("Could not find existing district-day hazard/co-exposure FST or CSV in: ", coexp_dir)
}
if (is.na(annual_rdata) && is.na(annual_fst) && is.na(annual_csv)) {
  stop("Could not find existing final annual analytic panel in: ", final_dir)
}

# ------------------------------------------------------------
# 1) HELPERS
# ------------------------------------------------------------

std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.0+$", "", x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

# Text that is not a number is an error, not a value to repair (R/model_helpers.R)
safe_num <- function(x) parse_number_strict(x)

pick_first <- function(candidates, nms) {
  candidates <- tolower(as.character(candidates))
  nms_lower <- tolower(as.character(nms))
  hit <- candidates[candidates %in% nms_lower]
  if (length(hit) == 0) return(NA_character_)
  nms[match(hit[1], nms_lower)]
}

state_from_join_id <- function(join_id) {
  lookup <- c(
    "01"="AL","02"="AK","04"="AZ","05"="AR","06"="CA","08"="CO","09"="CT","10"="DE","11"="DC","12"="FL",
    "13"="GA","15"="HI","16"="ID","17"="IL","18"="IN","19"="IA","20"="KS","21"="KY","22"="LA","23"="ME",
    "24"="MD","25"="MA","26"="MI","27"="MN","28"="MS","29"="MO","30"="MT","31"="NE","32"="NV","33"="NH",
    "34"="NJ","35"="NM","36"="NY","37"="NC","38"="ND","39"="OH","40"="OK","41"="OR","42"="PA","44"="RI",
    "45"="SC","46"="SD","47"="TN","48"="TX","49"="UT","50"="VT","51"="VA","53"="WA","54"="WV","55"="WI","56"="WY",
    "72"="PR"
  )
  unname(lookup[substr(std_join_id(join_id), 1, 2)])
}

region_from_state <- function(st) {
  st <- toupper(as.character(st))
  northeast <- c("CT","ME","MA","NH","RI","VT","NJ","NY","PA")
  midwest <- c("IL","IN","MI","OH","WI","IA","KS","MN","MO","NE","ND","SD")
  south <- c("DE","DC","FL","GA","MD","NC","SC","VA","WV","AL","KY","MS","TN","AR","LA","OK","TX")
  west <- c("AZ","CO","ID","MT","NV","NM","UT","WY","CA","OR","WA")
  fifelse(
    st %in% northeast, "Northeast",
    fifelse(st %in% midwest, "Midwest",
            fifelse(st %in% south, "South",
                    fifelse(st %in% west, "West", NA_character_)))
  )
}

nonconus_fips <- c("02", "15", "72")
nonconus_states <- c("AK", "HI", "PR")

remove_nonconus_dt <- function(x) {
  if (!("join_id" %in% names(x))) stop("Dataset must contain join_id.")
  x[, join_id := std_join_id(join_id)]

  if (!("state_fips" %in% names(x))) {
    x[, state_fips := substr(join_id, 1, 2)]
  }

  x[, state_fips := sprintf("%02d", as.integer(state_fips))]

  if (!("state" %in% names(x))) {
    x[, state := state_from_join_id(join_id)]
  }

  x[, state := toupper(as.character(state))]

  x[
    !(state_fips %in% nonconus_fips) &
      !(state %in% nonconus_states)
  ]
}

remove_nonconus_sf <- function(x) {
  if (!("join_id" %in% names(x))) stop("SF object must contain join_id.")
  x$join_id <- std_join_id(x$join_id)
  x$state_fips <- sprintf("%02d", as.integer(substr(x$join_id, 1, 2)))
  x$state <- toupper(as.character(state_from_join_id(x$join_id)))

  x[
    !(x$state_fips %in% nonconus_fips) &
      !(x$state %in% nonconus_states),
  ]
}

fmt_num <- function(x, digits = 2) formatC(x, format = "f", digits = digits, big.mark = ",")
fmt_pct <- function(x, digits = 1) paste0(formatC(x, format = "f", digits = digits), "%")
fmt_n <- function(x) formatC(as.integer(round(x)), format = "d", big.mark = ",")
wrap_levels <- function(x, width = 28) stringr::str_wrap(x, width = width)

compact_axis <- function(x) {
  dplyr::case_when(
    abs(x) >= 1e6 ~ paste0(round(x / 1e6, 1), "M"),
    abs(x) >= 1e3 ~ paste0(round(x / 1e3, 0), "k"),
    TRUE ~ as.character(round(x, 0))
  )
}

safe_make_valid <- function(x) {
  x <- sf::st_make_valid(x)

  if (any(sf::st_geometry_type(x, by_geometry = TRUE) == "GEOMETRYCOLLECTION")) {
    x <- suppressWarnings(sf::st_collection_extract(x, "POLYGON"))
  }

  if (nrow(x) > 0 && all(sf::st_geometry_type(x, by_geometry = TRUE) %in% c("POLYGON", "MULTIPOLYGON"))) {
    x <- suppressWarnings(sf::st_cast(x, "MULTIPOLYGON"))
  }

  x[!sf::st_is_empty(x), ]
}

make_outline_sf <- function(x) {
  x_proj <- sf::st_transform(sf::st_make_valid(x), 5070)
  u_proj <- sf::st_union(x_proj)

  sf::st_transform(
    sf::st_as_sf(data.frame(id = 1, geometry = sf::st_sfc(u_proj, crs = 5070))),
    sf::st_crs(x)
  )
}

load_annual_panel_from_rdata <- function(path) {
  e <- new.env(parent = emptyenv())
  load(path, envir = e)
  objs <- ls(e)

  preferred <- c(
    "district_year_final_analytic_panel_directory_dcd",
    "district_year_dcd",
    "district_year_with_dcd",
    "district_year_final_analytic_panel",
    "merged_dt",
    "dt",
    "district_year"
  )

  for (obj in preferred) {
    if (obj %in% objs && (is.data.frame(e[[obj]]) || data.table::is.data.table(e[[obj]]))) {
      x <- as.data.table(copy(e[[obj]]))
      setnames(x, names(x), tolower(names(x)))
      if ("year" %in% names(x)) return(x)
    }
  }

  table_objs <- objs[vapply(objs, function(o) is.data.frame(e[[o]]) || data.table::is.data.table(e[[o]]), logical(1))]

  info <- data.table(
    object = table_objs,
    nrow = vapply(table_objs, function(o) nrow(e[[o]]), integer(1)),
    has_year = vapply(table_objs, function(o) "year" %in% tolower(names(e[[o]])), logical(1)),
    has_hazard = vapply(table_objs, function(o) any(grepl("^days_|^primary_days_|^supp_", tolower(names(e[[o]])))), logical(1))
  )

  fwrite(info, file.path(tables_dir, "CHECK_rdata_candidate_objects.csv"))

  best <- info[has_year == TRUE & has_hazard == TRUE, object[which.max(nrow)]]

  if (length(best) == 0 || is.na(best)) {
    stop("Could not identify annual analytic panel object in RData.")
  }

  x <- as.data.table(copy(e[[best]]))
  setnames(x, names(x), tolower(names(x)))
  x
}

standardize_nces_4cat <- function(x) {
  y <- trimws(as.character(x))
  y_low <- tolower(y)

  out <- fifelse(grepl("city", y_low), "City",
                 fifelse(grepl("suburb", y_low), "Suburb",
                         fifelse(grepl("town", y_low), "Town",
                                 fifelse(grepl("rural", y_low), "Rural", NA_character_))))

  factor(out, levels = c("City", "Suburb", "Town", "Rural"))
}

# ------------------------------------------------------------
# 2) READ FINAL ANNUAL PANEL
# ------------------------------------------------------------

if (!is.na(annual_rdata) && file.exists(annual_rdata)) {
  annual_dt <- load_annual_panel_from_rdata(annual_rdata)
  annual_input_used <- annual_rdata
} else if (!is.na(annual_fst) && file.exists(annual_fst)) {
  annual_dt <- as.data.table(fst::read_fst(annual_fst))
  setnames(annual_dt, names(annual_dt), tolower(names(annual_dt)))
  annual_input_used <- annual_fst
} else {
  annual_dt <- fread(annual_csv)
  setnames(annual_dt, names(annual_dt), tolower(names(annual_dt)))
  annual_input_used <- annual_csv
}

if (!("join_id" %in% names(annual_dt))) {
  id_guess <- pick_first(c("district_id", "nces_id", "leaid", "geoid", "ccd_dir_leaid", "dcd_leaid"), names(annual_dt))
  if (is.na(id_guess)) stop("Could not identify district ID column in annual panel.")
  setnames(annual_dt, id_guess, "join_id")
}

if (!("year" %in% names(annual_dt))) stop("Annual panel must contain year.")

annual_dt[, join_id := std_join_id(join_id)]
annual_dt[, year := as.integer(year)]

n_nonconus_annual <- annual_dt[
  substr(std_join_id(join_id), 1, 2) %in% nonconus_fips,
  .N
]

annual_dt <- annual_dt[!is.na(join_id) & year %in% years_use]
annual_dt <- remove_nonconus_dt(annual_dt)

annual_dt[, region := region_from_state(state)]
annual_dt[, region := factor(as.character(region), levels = c("Northeast", "Midwest", "South", "West"))]

nces_col <- pick_first(
  c("nces_urbanicity_4cat", "nces_locale_group4", "nces_urbanicity", "locale_4cat"),
  names(annual_dt)
)

if (is.na(nces_col)) {
  stop("Could not find NCES 4-category urbanicity column in annual panel.")
}

annual_dt[, nces_urbanicity_4cat := standardize_nces_4cat(get(nces_col))]

enroll_col <- pick_first(
  c("enrollment_total", "race_total_enrollment_race_sum", "total_enrollment_race_sum", "total_enrollment",
    "enrollment", "membership", "students", "dcd_enroll"),
  names(annual_dt)
)

if (is.na(enroll_col)) {
  annual_dt[, enrollment_for_person_days := NA_real_]
} else {
  annual_dt[, enrollment_for_person_days := safe_num(get(enroll_col))]
}

annual_dt[
  !is.finite(enrollment_for_person_days) | enrollment_for_person_days <= 0,
  enrollment_for_person_days := NA_real_
]

# ------------------------------------------------------------
# 3) READ DAILY PANEL
# ------------------------------------------------------------

if (!is.na(daily_fst) && file.exists(daily_fst)) {
  daily_dt <- as.data.table(fst::read_fst(daily_fst))
  daily_input_used <- daily_fst
} else {
  daily_dt <- fread(daily_csv)
  daily_input_used <- daily_csv
}

setnames(daily_dt, names(daily_dt), tolower(names(daily_dt)))

if (!("join_id" %in% names(daily_dt))) stop("Daily panel must contain join_id.")
if (!("date" %in% names(daily_dt))) stop("Daily panel must contain date.")

daily_dt[, join_id := std_join_id(join_id)]
daily_dt[, date := as.Date(date)]
daily_dt <- daily_dt[!is.na(join_id) & !is.na(date) & date >= date_start & date <= date_end]
daily_dt[, year := lubridate::year(date)]
daily_dt[, month := lubridate::month(date)]

n_nonconus_daily <- daily_dt[
  substr(std_join_id(join_id), 1, 2) %in% nonconus_fips,
  .N
]

daily_dt <- remove_nonconus_dt(daily_dt)

if (!("ozone_ge140_ugm3" %in% names(daily_dt))) {
  if ("ozone_ge140" %in% names(daily_dt)) {
    daily_dt[, ozone_ge140_ugm3 := safe_num(ozone_ge140)]
  } else {
    stop("Daily panel missing corrected ozone indicator: ozone_ge140_ugm3.")
  }
}

if (!("tc_storm_or_hurricane" %in% names(daily_dt)) && "tc_storm_day" %in% names(daily_dt)) {
  daily_dt[, tc_storm_or_hurricane := tc_storm_day]
}

if (!("tc_hurricane" %in% names(daily_dt)) && "tc_hurricane_day" %in% names(daily_dt)) {
  daily_dt[, tc_hurricane := tc_hurricane_day]
}

# ------------------------------------------------------------
# 4) HAZARD / CO-EXPOSURE DEFINITIONS
# ------------------------------------------------------------

annual_main_hazards <- c(
  "Heat" = "days_heat_eh_paper",
  "Ozone >=70 ppb" = "days_ozone_ge140_ugm3",
  "Smoke >0 ug/m3" = "days_smoke_gt0",
  "Cyclone-associated Strong Wind" = "days_tc_storm_or_hurricane",
  "Wildfire Burn" = "days_wildfire_burn_any"
)

missing_annual_main <- setdiff(unname(annual_main_hazards), names(annual_dt))
if (length(missing_annual_main) > 0) {
  stop("Annual panel missing required main hazard variables: ", paste(missing_annual_main, collapse = ", "))
}

annual_supp_hazards <- c(
  "Smoke >5 ug/m3" = "days_smoke_gt5",
  "Cyclone-associated Hurricane-force Wind" = "days_tc_hurricane"
)
annual_supp_hazards <- annual_supp_hazards[annual_supp_hazards %in% names(annual_dt)]

annual_aggregate <- c(
  "Any 2+ simultaneous hazards" = "primary_days_atleast_2_hazards",
  "Any 3+ simultaneous hazards" = "primary_days_atleast_3_hazards",
  "Any 2+ simultaneous hazards, sensitivity" = "supp_days_atleast_2_hazards",
  "Any 3+ simultaneous hazards, sensitivity" = "supp_days_atleast_3_hazards"
)
annual_aggregate <- annual_aggregate[annual_aggregate %in% names(annual_dt)]

annual_main_pairs <- c(
  "Heat + Smoke >0 ug/m3" = "primary_heat_eh_paper__and__smoke_gt0",
  "Smoke >0 ug/m3 + Ozone >=70 ppb" = "primary_smoke_gt0__and__ozone_ge140_ugm3",
  "Heat + Ozone >=70 ppb" = "primary_heat_eh_paper__and__ozone_ge140_ugm3",
  "Smoke >0 ug/m3 + Wildfire Burn" = "primary_smoke_gt0__and__wildfire_burn_any",
  "Heat + Wildfire Burn" = "primary_heat_eh_paper__and__wildfire_burn_any",
  "Ozone >=70 ppb + Wildfire Burn" = "primary_ozone_ge140_ugm3__and__wildfire_burn_any",
  "Smoke >0 ug/m3 + Cyclone-associated Strong Wind" = "primary_smoke_gt0__and__tc_storm_or_hurricane",
  "Heat + Cyclone-associated Strong Wind" = "primary_heat_eh_paper__and__tc_storm_or_hurricane",
  "Ozone >=70 ppb + Cyclone-associated Strong Wind" = "primary_ozone_ge140_ugm3__and__tc_storm_or_hurricane",
  "Cyclone-associated Strong Wind + Wildfire Burn" = "primary_tc_storm_or_hurricane__and__wildfire_burn_any"
)
annual_main_pairs <- annual_main_pairs[annual_main_pairs %in% names(annual_dt)]

annual_supp_pairs <- c(
  "Heat + Smoke >5 ug/m3" = "supp_heat_eh_paper__and__smoke_gt5",
  "Smoke >5 ug/m3 + Ozone >=70 ppb" = "supp_smoke_gt5__and__ozone_ge140_ugm3",
  "Heat + Cyclone-associated Hurricane-force Wind" = "supp_heat_eh_paper__and__tc_hurricane",
  "Smoke >5 ug/m3 + Cyclone-associated Hurricane-force Wind" = "supp_smoke_gt5__and__tc_hurricane",
  "Ozone >=70 ppb + Cyclone-associated Hurricane-force Wind" = "supp_ozone_ge140_ugm3__and__tc_hurricane",
  "Smoke >5 ug/m3 + Wildfire Burn" = "supp_smoke_gt5__and__wildfire_burn_any",
  "Cyclone-associated Hurricane-force Wind + Wildfire Burn" = "supp_tc_hurricane__and__wildfire_burn_any"
)
annual_supp_pairs <- annual_supp_pairs[annual_supp_pairs %in% names(annual_dt)]

annual_main_threeplus <- c(
  "Heat + Ozone >=70 ppb + Cyclone-associated Strong Wind" =
    "primary_heat_eh_paper__and__ozone_ge140_ugm3__and__tc_storm_or_hurricane",
  "Heat + Ozone >=70 ppb + Wildfire Burn" =
    "primary_heat_eh_paper__and__ozone_ge140_ugm3__and__wildfire_burn_any",
  "Heat + Smoke >0 ug/m3 + Ozone >=70 ppb" =
    "primary_heat_eh_paper__and__smoke_gt0__and__ozone_ge140_ugm3",
  "Heat + Smoke >0 ug/m3 + Cyclone-associated Strong Wind" =
    "primary_heat_eh_paper__and__smoke_gt0__and__tc_storm_or_hurricane",
  "Heat + Smoke >0 ug/m3 + Wildfire Burn" =
    "primary_heat_eh_paper__and__smoke_gt0__and__wildfire_burn_any",
  "Heat + Cyclone-associated Strong Wind + Wildfire Burn" =
    "primary_heat_eh_paper__and__tc_storm_or_hurricane__and__wildfire_burn_any",
  "Ozone >=70 ppb + Cyclone-associated Strong Wind + Wildfire Burn" =
    "primary_ozone_ge140_ugm3__and__tc_storm_or_hurricane__and__wildfire_burn_any",
  "Smoke >0 ug/m3 + Ozone >=70 ppb + Cyclone-associated Strong Wind" =
    "primary_smoke_gt0__and__ozone_ge140_ugm3__and__tc_storm_or_hurricane",
  "Smoke >0 ug/m3 + Ozone >=70 ppb + Wildfire Burn" =
    "primary_smoke_gt0__and__ozone_ge140_ugm3__and__wildfire_burn_any",
  "Smoke >0 ug/m3 + Cyclone-associated Strong Wind + Wildfire Burn" =
    "primary_smoke_gt0__and__tc_storm_or_hurricane__and__wildfire_burn_any",
  "Heat + Smoke >0 ug/m3 + Ozone >=70 ppb + Cyclone-associated Strong Wind" =
    "primary_heat_eh_paper__and__smoke_gt0__and__ozone_ge140_ugm3__and__tc_storm_or_hurricane",
  "Heat + Smoke >0 ug/m3 + Ozone >=70 ppb + Wildfire Burn" =
    "primary_heat_eh_paper__and__smoke_gt0__and__ozone_ge140_ugm3__and__wildfire_burn_any",
  "Heat + Smoke >0 ug/m3 + Cyclone-associated Strong Wind + Wildfire Burn" =
    "primary_heat_eh_paper__and__smoke_gt0__and__tc_storm_or_hurricane__and__wildfire_burn_any",
  "Heat + Ozone >=70 ppb + Cyclone-associated Strong Wind + Wildfire Burn" =
    "primary_heat_eh_paper__and__ozone_ge140_ugm3__and__tc_storm_or_hurricane__and__wildfire_burn_any",
  "Smoke >0 ug/m3 + Ozone >=70 ppb + Cyclone-associated Strong Wind + Wildfire Burn" =
    "primary_smoke_gt0__and__ozone_ge140_ugm3__and__tc_storm_or_hurricane__and__wildfire_burn_any",
  "Heat + Smoke >0 ug/m3 + Ozone >=70 ppb + Cyclone-associated Strong Wind + Wildfire Burn" =
    "primary_heat_eh_paper__and__smoke_gt0__and__ozone_ge140_ugm3__and__tc_storm_or_hurricane__and__wildfire_burn_any"
)
annual_main_threeplus <- annual_main_threeplus[annual_main_threeplus %in% names(annual_dt)]

annual_supp_threeplus <- c(
  "Heat + Ozone >=70 ppb + Cyclone-associated Hurricane-force Wind" =
    "supp_heat_eh_paper__and__ozone_ge140_ugm3__and__tc_hurricane",
  "Heat + Ozone >=70 ppb + Wildfire Burn" =
    "supp_heat_eh_paper__and__ozone_ge140_ugm3__and__wildfire_burn_any",
  "Heat + Smoke >5 ug/m3 + Ozone >=70 ppb" =
    "supp_heat_eh_paper__and__smoke_gt5__and__ozone_ge140_ugm3",
  "Heat + Smoke >5 ug/m3 + Cyclone-associated Hurricane-force Wind" =
    "supp_heat_eh_paper__and__smoke_gt5__and__tc_hurricane",
  "Heat + Smoke >5 ug/m3 + Wildfire Burn" =
    "supp_heat_eh_paper__and__smoke_gt5__and__wildfire_burn_any",
  "Heat + Cyclone-associated Hurricane-force Wind + Wildfire Burn" =
    "supp_heat_eh_paper__and__tc_hurricane__and__wildfire_burn_any",
  "Ozone >=70 ppb + Cyclone-associated Hurricane-force Wind + Wildfire Burn" =
    "supp_ozone_ge140_ugm3__and__tc_hurricane__and__wildfire_burn_any",
  "Smoke >5 ug/m3 + Ozone >=70 ppb + Cyclone-associated Hurricane-force Wind" =
    "supp_smoke_gt5__and__ozone_ge140_ugm3__and__tc_hurricane",
  "Smoke >5 ug/m3 + Ozone >=70 ppb + Wildfire Burn" =
    "supp_smoke_gt5__and__ozone_ge140_ugm3__and__wildfire_burn_any",
  "Smoke >5 ug/m3 + Cyclone-associated Hurricane-force Wind + Wildfire Burn" =
    "supp_smoke_gt5__and__tc_hurricane__and__wildfire_burn_any",
  "Heat + Smoke >5 ug/m3 + Ozone >=70 ppb + Cyclone-associated Hurricane-force Wind" =
    "supp_heat_eh_paper__and__smoke_gt5__and__ozone_ge140_ugm3__and__tc_hurricane",
  "Heat + Smoke >5 ug/m3 + Ozone >=70 ppb + Wildfire Burn" =
    "supp_heat_eh_paper__and__smoke_gt5__and__ozone_ge140_ugm3__and__wildfire_burn_any",
  "Heat + Smoke >5 ug/m3 + Cyclone-associated Hurricane-force Wind + Wildfire Burn" =
    "supp_heat_eh_paper__and__smoke_gt5__and__tc_hurricane__and__wildfire_burn_any",
  "Heat + Ozone >=70 ppb + Cyclone-associated Hurricane-force Wind + Wildfire Burn" =
    "supp_heat_eh_paper__and__ozone_ge140_ugm3__and__tc_hurricane__and__wildfire_burn_any",
  "Smoke >5 ug/m3 + Ozone >=70 ppb + Cyclone-associated Hurricane-force Wind + Wildfire Burn" =
    "supp_smoke_gt5__and__ozone_ge140_ugm3__and__tc_hurricane__and__wildfire_burn_any",
  "Heat + Smoke >5 ug/m3 + Ozone >=70 ppb + Cyclone-associated Hurricane-force Wind + Wildfire Burn" =
    "supp_heat_eh_paper__and__smoke_gt5__and__ozone_ge140_ugm3__and__tc_hurricane__and__wildfire_burn_any"
)
annual_supp_threeplus <- annual_supp_threeplus[annual_supp_threeplus %in% names(annual_dt)]

daily_primary_terms <- c(
  "Cyclone-associated Strong Wind" = "tc_storm_or_hurricane",
  "Heat" = "heat_eh_paper",
  "Wildfire Smoke >0" = "smoke_gt0",
  "Wildfire Burn" = "wildfire_burn_any",
  "Ozone Exceedances" = "ozone_ge140_ugm3"
)

missing_daily_primary <- setdiff(unname(daily_primary_terms), names(daily_dt))
if (length(missing_daily_primary) > 0) {
  stop("Daily panel missing required individual hazard flags: ", paste(missing_daily_primary, collapse = ", "))
}

daily_primary_pairs <- c(
  "Heat + Smoke >0 ug/m3" = "primary_heat_eh_paper__and__smoke_gt0",
  "Smoke >0 ug/m3 + Ozone >=70 ppb" = "primary_smoke_gt0__and__ozone_ge140_ugm3",
  "Heat + Ozone >=70 ppb" = "primary_heat_eh_paper__and__ozone_ge140_ugm3",
  "Smoke >0 ug/m3 + Wildfire Burn" = "primary_smoke_gt0__and__wildfire_burn_any",
  "Heat + Wildfire Burn" = "primary_heat_eh_paper__and__wildfire_burn_any",
  "Ozone >=70 ppb + Wildfire Burn" = "primary_ozone_ge140_ugm3__and__wildfire_burn_any",
  "Smoke >0 ug/m3 + Cyclone-associated Strong Wind" = "primary_smoke_gt0__and__tc_storm_or_hurricane",
  "Heat + Cyclone-associated Strong Wind" = "primary_heat_eh_paper__and__tc_storm_or_hurricane",
  "Ozone >=70 ppb + Cyclone-associated Strong Wind" = "primary_ozone_ge140_ugm3__and__tc_storm_or_hurricane",
  "Cyclone-associated Strong Wind + Wildfire Burn" = "primary_tc_storm_or_hurricane__and__wildfire_burn_any"
)
daily_primary_pairs <- daily_primary_pairs[daily_primary_pairs %in% names(daily_dt)]

daily_supp_pairs <- c(
  "Heat + Smoke >5 ug/m3" = "supp_heat_eh_paper__and__smoke_gt5",
  "Smoke >5 ug/m3 + Ozone >=70 ppb" = "supp_smoke_gt5__and__ozone_ge140_ugm3",
  "Heat + Cyclone-associated Hurricane-force Wind" = "supp_heat_eh_paper__and__tc_hurricane",
  "Smoke >5 ug/m3 + Cyclone-associated Hurricane-force Wind" = "supp_smoke_gt5__and__tc_hurricane",
  "Ozone >=70 ppb + Cyclone-associated Hurricane-force Wind" = "supp_ozone_ge140_ugm3__and__tc_hurricane",
  "Smoke >5 ug/m3 + Wildfire Burn" = "supp_smoke_gt5__and__wildfire_burn_any",
  "Cyclone-associated Hurricane-force Wind + Wildfire Burn" = "supp_tc_hurricane__and__wildfire_burn_any"
)
daily_supp_pairs <- daily_supp_pairs[daily_supp_pairs %in% names(daily_dt)]

all_annual_vars <- unique(c(
  annual_main_hazards,
  annual_supp_hazards,
  annual_aggregate,
  annual_main_pairs,
  annual_supp_pairs,
  annual_main_threeplus,
  annual_supp_threeplus
))

for (v in all_annual_vars) {
  annual_dt[, (v) := safe_num(get(v))]
}

all_daily_vars <- unique(c(
  daily_primary_terms,
  daily_primary_pairs,
  daily_supp_pairs,
  "primary_atleast_2_hazards",
  "primary_atleast_3_hazards",
  "primary_days_atleast_2_hazards",
  "primary_days_atleast_3_hazards",
  "supp_atleast_2_hazards",
  "supp_atleast_3_hazards",
  "supp_days_atleast_2_hazards",
  "supp_days_atleast_3_hazards"
))
all_daily_vars <- all_daily_vars[all_daily_vars %in% names(daily_dt)]

for (v in all_daily_vars) {
  daily_dt[, (v) := as.integer(safe_num(get(v)) > 0)]
}

# ------------------------------------------------------------
# 5) DIAGNOSTICS
# ------------------------------------------------------------

path_check <- data.table(
  input = c("daily_fst", "daily_csv", "annual_rdata", "annual_fst", "annual_csv", "geometry", "out_dir"),
  path = c(daily_fst, daily_csv, annual_rdata, annual_fst, annual_csv, geom_gpkg, out_dir),
  used = c(
    daily_input_used == daily_fst,
    daily_input_used == daily_csv,
    annual_input_used == annual_rdata,
    annual_input_used == annual_fst,
    annual_input_used == annual_csv,
    TRUE,
    TRUE
  ),
  exists = c(
    file.exists(daily_fst),
    file.exists(daily_csv),
    file.exists(annual_rdata),
    file.exists(annual_fst),
    file.exists(annual_csv),
    file.exists(geom_gpkg),
    dir.exists(out_dir)
  )
)

nces_diag <- annual_dt[
  ,
  .(n_rows = .N, n_districts = uniqueN(join_id)),
  by = .(year, nces_urbanicity_4cat)
][order(year, nces_urbanicity_4cat)]

var_diag <- data.table(
  variable_group = c(
    "annual_main_hazards",
    "annual_supp_hazards",
    "annual_aggregate",
    "annual_main_pairs",
    "annual_supp_pairs",
    "annual_main_threeplus",
    "annual_supp_threeplus",
    "daily_primary_pairs",
    "daily_supp_pairs"
  ),
  variables = c(
    paste(paste(names(annual_main_hazards), annual_main_hazards, sep = "="), collapse = "; "),
    paste(paste(names(annual_supp_hazards), annual_supp_hazards, sep = "="), collapse = "; "),
    paste(paste(names(annual_aggregate), annual_aggregate, sep = "="), collapse = "; "),
    paste(paste(names(annual_main_pairs), annual_main_pairs, sep = "="), collapse = "; "),
    paste(paste(names(annual_supp_pairs), annual_supp_pairs, sep = "="), collapse = "; "),
    paste(paste(names(annual_main_threeplus), annual_main_threeplus, sep = "="), collapse = "; "),
    paste(paste(names(annual_supp_threeplus), annual_supp_threeplus, sep = "="), collapse = "; "),
    paste(paste(names(daily_primary_pairs), daily_primary_pairs, sep = "="), collapse = "; "),
    paste(paste(names(daily_supp_pairs), daily_supp_pairs, sep = "="), collapse = "; ")
  )
)

fwrite(path_check, file.path(tables_dir, "CHECK_paths_used.csv"))
fwrite(nces_diag, file.path(tables_dir, "CHECK_nces_urbanicity_distribution.csv"))
fwrite(var_diag, file.path(tables_dir, "CHECK_variables_used.csv"))

# ------------------------------------------------------------
# 6) SUMMARY FUNCTIONS
# ------------------------------------------------------------

make_margin_summary <- function(dt_in, var_map, class_label, group_vars = character(0)) {
  if (length(var_map) == 0) return(data.table())

  rbindlist(lapply(names(var_map), function(label) {
    v <- unname(var_map[[label]])
    if (!(v %in% names(dt_in))) return(NULL)

    ans <- dt_in[
      ,
      .(
        n_district_years = .N,
        n_districts = uniqueN(join_id),
        extensive_n = sum(safe_num(get(v)) > 0, na.rm = TRUE),
        extensive_pct = 100 * mean(safe_num(get(v)) > 0, na.rm = TRUE),
        intensive_total_district_days = sum(safe_num(get(v)), na.rm = TRUE),
        intensive_mean_days_all = mean(safe_num(get(v)), na.rm = TRUE),
        intensive_mean_days_exposed = mean(safe_num(get(v))[safe_num(get(v)) > 0], na.rm = TRUE),
        intensive_p95_days = as.numeric(quantile(safe_num(get(v)), 0.95, na.rm = TRUE, names = FALSE)),
        person_days = sum(safe_num(get(v)) * enrollment_for_person_days, na.rm = TRUE)
      ),
      by = group_vars
    ]

    ans[, `:=`(
      exposure = label,
      exposure_raw = v,
      exposure_class = class_label
    )]

    ans
  }), fill = TRUE)
}

main_vars_for_summary <- c(annual_main_hazards, annual_supp_hazards, annual_aggregate)
pair_vars_for_summary <- c(annual_main_pairs, annual_supp_pairs)
threeplus_vars_for_summary <- c(annual_main_threeplus, annual_supp_threeplus)
all_vars_for_summary <- c(main_vars_for_summary, pair_vars_for_summary, threeplus_vars_for_summary)

summary_national <- make_margin_summary(annual_dt, all_vars_for_summary, "all_exposures")
summary_year <- make_margin_summary(annual_dt, all_vars_for_summary, "all_exposures", group_vars = "year")
summary_state <- make_margin_summary(annual_dt, all_vars_for_summary, "all_exposures", group_vars = "state")
summary_state_year <- make_margin_summary(annual_dt, all_vars_for_summary, "all_exposures", group_vars = c("state", "year"))
summary_region <- make_margin_summary(annual_dt, all_vars_for_summary, "all_exposures", group_vars = "region")
summary_nces <- make_margin_summary(annual_dt, all_vars_for_summary, "all_exposures", group_vars = "nces_urbanicity_4cat")
summary_nces_year <- make_margin_summary(annual_dt, all_vars_for_summary, "all_exposures", group_vars = c("nces_urbanicity_4cat", "year"))

fwrite(summary_national, file.path(tables_dir, "margin_summary_national_intensive_extensive.csv"))
fwrite(summary_year, file.path(tables_dir, "margin_summary_by_year_intensive_extensive.csv"))
fwrite(summary_state, file.path(tables_dir, "margin_summary_by_state_intensive_extensive.csv"))
fwrite(summary_state_year, file.path(tables_dir, "margin_summary_by_state_year_intensive_extensive.csv"))
fwrite(summary_region, file.path(tables_dir, "margin_summary_by_region_intensive_extensive.csv"))
fwrite(summary_nces, file.path(tables_dir, "margin_summary_by_nces_urbanicity_intensive_extensive.csv"))
fwrite(summary_nces_year, file.path(tables_dir, "margin_summary_by_nces_urbanicity_year_intensive_extensive.csv"))

# ------------------------------------------------------------
# 7) OVERLAP TABLES
# ------------------------------------------------------------

make_overlap_table <- function(dt_in, var_map, out_label) {
  if (length(var_map) == 0) return(data.table())

  out <- rbindlist(lapply(names(var_map), function(label) {
    v <- var_map[[label]]
    x <- safe_num(dt_in[[v]])

    data.table(
      overlap_set = out_label,
      `Co-exposure` = label,
      exposure_raw = v,
      `District-days` = sum(x, na.rm = TRUE),
      `Mean days` = mean(x, na.rm = TRUE),
      `Mean days among exposed` = mean(x[x > 0], na.rm = TRUE),
      `P95 days` = as.numeric(quantile(x, 0.95, na.rm = TRUE, names = FALSE)),
      `% district-years exposed` = 100 * mean(x > 0, na.rm = TRUE),
      `Districts affected` = uniqueN(dt_in[x > 0]$join_id),
      `Person-days` = sum(x * dt_in$enrollment_for_person_days, na.rm = TRUE)
    )
  }), fill = TRUE)

  setorder(out, -`District-days`, `Co-exposure`)
  out[, Rank := seq_len(.N)]
  setcolorder(out, c("overlap_set", "Rank", "Co-exposure", "exposure_raw"))
  out
}

primary_pair_table <- make_overlap_table(annual_dt, annual_main_pairs, "primary_pairwise")
supp_pair_table <- make_overlap_table(annual_dt, annual_supp_pairs, "sensitivity_pairwise")
specific_threeplus_table <- make_overlap_table(annual_dt, annual_main_threeplus, "primary_specific_3plus")
specific_supp_threeplus_table <- make_overlap_table(annual_dt, annual_supp_threeplus, "sensitivity_specific_3plus")

fwrite(primary_pair_table, file.path(tables_dir, "table_primary_pairwise_overlap_intensive_extensive.csv"))
fwrite(supp_pair_table, file.path(tables_dir, "table_sensitivity_pairwise_overlap_intensive_extensive.csv"))
fwrite(specific_threeplus_table, file.path(tables_dir, "table_specific_3plus_overlap_primary_intensive_extensive.csv"))
fwrite(specific_supp_threeplus_table, file.path(tables_dir, "table_specific_3plus_overlap_sensitivity_intensive_extensive.csv"))

make_district_year_long <- function(var_map, subset_size, class_label) {
  if (length(var_map) == 0) return(data.table())

  rbindlist(lapply(names(var_map), function(label) {
    v <- var_map[[label]]

    annual_dt[
      ,
      .(
        join_id,
        state,
        region,
        nces_urbanicity_4cat,
        year,
        subset_name = label,
        subset_size = subset_size,
        overlap_class = class_label,
        days = safe_num(get(v)),
        exposure_raw = v
      )
    ]
  }), fill = TRUE)
}

district_year_overlap_days_long <- rbindlist(
  list(
    make_district_year_long(annual_main_pairs, 2L, "primary_pairwise"),
    make_district_year_long(annual_supp_pairs, 2L, "sensitivity_pairwise"),
    make_district_year_long(annual_main_threeplus, 3L, "primary_specific_3plus"),
    make_district_year_long(annual_supp_threeplus, 3L, "sensitivity_specific_3plus"),
    make_district_year_long(annual_aggregate, NA_integer_, "aggregate")
  ),
  fill = TRUE
)

national_year_overlap_days_long <- district_year_overlap_days_long[
  ,
  .(
    days = sum(days, na.rm = TRUE),
    n_district_years_exposed = sum(days > 0, na.rm = TRUE)
  ),
  by = .(year, subset_name, subset_size, overlap_class, exposure_raw)
]

state_year_overlap_days_long <- district_year_overlap_days_long[
  ,
  .(
    days = sum(days, na.rm = TRUE),
    n_district_years_exposed = sum(days > 0, na.rm = TRUE)
  ),
  by = .(state, year, subset_name, subset_size, overlap_class, exposure_raw)
]

nces_year_overlap_days_long <- district_year_overlap_days_long[
  ,
  .(
    days = sum(days, na.rm = TRUE),
    n_district_years_exposed = sum(days > 0, na.rm = TRUE)
  ),
  by = .(nces_urbanicity_4cat, year, subset_name, subset_size, overlap_class, exposure_raw)
]

fwrite(district_year_overlap_days_long, file.path(tables_dir, "district_year_overlap_days_long.csv"))
fwrite(national_year_overlap_days_long, file.path(tables_dir, "national_year_overlap_days_long.csv"))
fwrite(state_year_overlap_days_long, file.path(tables_dir, "state_year_overlap_days_long.csv"))
fwrite(nces_year_overlap_days_long, file.path(tables_dir, "nces_year_overlap_days_long.csv"))

# ------------------------------------------------------------
# 8) GEOMETRY + MAP DATA
# ------------------------------------------------------------

districts_sf <- sf::st_read(geom_gpkg, quiet = TRUE)
setnames(districts_sf, names(districts_sf), tolower(names(districts_sf)))

if (!("join_id" %in% names(districts_sf))) stop("Geometry file must contain join_id.")

districts_sf <- remove_nonconus_sf(districts_sf)
districts_sf <- safe_make_valid(districts_sf)
districts_sf <- districts_sf[!duplicated(districts_sf$join_id), ]

districts_map_sf <- districts_sf[, "join_id"]
us_outline <- make_outline_sf(districts_sf)

# A total is unknown (NA) for a district with no known value in any year, and is drawn in grey, not as zero
known_sum <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
unknown_layer <- function(d) if (anyNA(d$days)) geom_sf(data = d[is.na(d$days), ], fill = "grey70", colour = NA)
UNKNOWN_NOTE <- "White: no days. Grey: not known, because the district has no heat baseline."

map_total_one <- function(var_map, map_label) {
  if (length(var_map) == 0) return(data.table())

  rbindlist(lapply(names(var_map), function(label) {
    v <- var_map[[label]]

    annual_dt[
      ,
      .(days = known_sum(safe_num(get(v)))),
      by = join_id
    ][
      ,
      `:=`(
        subset_name = label,
        exposure_raw = v,
        map_group = map_label
      )
    ]
  }), fill = TRUE)
}

single_map_dt <- map_total_one(c(annual_main_hazards, annual_supp_hazards), "individual_hazards")
primary_pair_map_dt <- map_total_one(annual_main_pairs, "primary_pairwise")
supp_pair_map_dt <- map_total_one(annual_supp_pairs, "sensitivity_pairwise")
threeplus_aggregate_map_dt <- map_total_one(
  annual_aggregate[grepl("3", names(annual_aggregate))],
  "aggregate_3plus"
)

save_map_pages <- function(
    map_dt,
    out_base,
    title_text,
    subtitle_text = NULL,
    per_page = 12,
    ncol = 4,
    width = 15,
    height = 10,
    wrap_width = 28,
    keep_zero_panels = TRUE,
    free_scales = FALSE
) {
  if (nrow(map_dt) == 0) return(invisible(NULL))

  level_table <- map_dt[
    ,
    .(total_days = sum(days, na.rm = TRUE)),
    by = subset_name
  ][order(-total_days, subset_name)]

  if (!keep_zero_panels) level_table <- level_table[total_days > 0]

  levels_use <- level_table$subset_name
  if (length(levels_use) == 0) return(invisible(NULL))

  full_grid <- CJ(
    join_id = districts_map_sf$join_id,
    subset_name = levels_use,
    unique = TRUE
  )

  full_grid <- merge(
    full_grid,
    map_dt[, .(join_id, subset_name, days, exposure_raw, map_group)],
    by = c("join_id", "subset_name"),
    all.x = TRUE
  )

  sf_dt <- merge(
    districts_map_sf,
    as.data.frame(full_grid),
    by = "join_id",
    all.x = FALSE
  )

  sf_dt$days_plot <- sf_dt$days
  sf_dt$days_plot[which(sf_dt$days_plot == 0)] <- NA_real_

  page_id <- ceiling(seq_along(levels_use) / per_page)
  pages <- split(levels_use, page_id)

  for (i in seq_along(pages)) {
    levs <- pages[[i]]
    dsub <- sf_dt[sf_dt$subset_name %in% levs, ]

    dsub$subset_name_wrapped <- factor(
      wrap_levels(dsub$subset_name, wrap_width),
      levels = wrap_levels(levs, wrap_width)
    )

    p <- ggplot() +
      geom_sf(data = dsub, aes(fill = days_plot), linewidth = 0) +
      unknown_layer(dsub) +
      geom_sf(data = us_outline, fill = NA, color = "grey35", linewidth = 0.18) +
      facet_wrap(~subset_name_wrapped, ncol = ncol) +
      scale_fill_viridis_c(
        option = "magma",
        trans = "sqrt",
        na.value = "white",
        labels = comma
      ) +
      labs(
        title = title_text,
        subtitle = subtitle_text,
        fill = "Days"
      ) +
      coord_sf(datum = NA) +
      theme_minimal(base_size = 11) +
      theme(
        panel.grid = element_blank(),
        axis.text = element_blank(),
        axis.title = element_blank(),
        strip.text = element_text(face = "bold", size = 9, lineheight = 0.9),
        plot.title = element_text(face = "bold"),
        plot.subtitle = element_text(size = 10)
      )

    # With free_scales, each hazard gets its own color scale and legend, so hazards with few
    # days (storms, burns) are not washed out by smoke.
    if (free_scales) {
      panels <- lapply(levs, function(lv) {
        d1 <- dsub[dsub$subset_name == lv, ]
        ggplot() +
          geom_sf(data = d1, aes(fill = days_plot), linewidth = 0) +
          unknown_layer(d1) +
          geom_sf(data = us_outline, fill = NA, color = "grey35", linewidth = 0.18) +
          scale_fill_viridis_c(option = "magma", trans = "sqrt", na.value = "white", labels = comma,
                               # Two or three round breaks, so labels do not crowd at the top of
                               # the square-root scale.
                               breaks = function(l) { b <- scales::breaks_pretty(3)(c(0, l[2])); b[b > 0 & b <= l[2]] },
                               guide = guide_colorbar(barwidth = unit(6, "cm"), barheight = unit(0.3, "cm"),
                                                      title.position = "left", title.vjust = 0.9)) +
          labs(title = paste(strwrap(lv, wrap_width), collapse = "\n"), fill = "Days") +
          coord_sf(datum = NA) +
          theme_minimal(base_size = 11) +
          theme(
            panel.grid = element_blank(),
            axis.text = element_blank(),
            axis.title = element_blank(),
            legend.position = "bottom",
            plot.title = element_text(face = "bold", size = 10, hjust = 0.5)
          )
      })
      p <- patchwork::wrap_plots(panels, ncol = ncol) +
        patchwork::plot_annotation(
          title = title_text, subtitle = subtitle_text,
          theme = theme(plot.title = element_text(face = "bold"), plot.subtitle = element_text(size = 10))
        )
    }

    ggsave(sprintf("%s_page%02d.png", out_base, i), p, width = width, height = height, dpi = 300, bg = "white")
    ggsave(sprintf("%s_page%02d.pdf", out_base, i), p, width = width, height = height, bg = "white")
  }
}

# Standard maps
save_map_pages(
  single_map_dt,
  file.path(fig_dir, "figureS1_total_single_hazard_days"),
  paste0("Total individual hazard days by district, ", WINDOW_LABEL, ""),
  paste("Contiguous U.S. and DC.", UNKNOWN_NOTE),
  per_page = 8,
  ncol = 3,
  width = 13.5,
  height = 9.5,
  keep_zero_panels = TRUE,
  free_scales = TRUE
)

save_map_pages(
  primary_pair_map_dt,
  file.path(fig_dir, "figureS2_total_pairwise_overlap_days_primary"),
  paste0("Total pairwise overlap days by district, ", WINDOW_LABEL, ""),
  paste0("Primary definitions: smoke >", if (SMOKE_MAIN == "gt5") 5 else 0, " µg/m3 and cyclone-associated strong wind. Contiguous U.S. + DC only. ", UNKNOWN_NOTE),
  per_page = 10,
  ncol = 4,
  width = 15.5,
  height = 9.5,
  keep_zero_panels = TRUE
)

save_map_pages(
  supp_pair_map_dt,
  file.path(fig_dir, "figureS3_total_pairwise_overlap_days_sensitivity"),
  paste0("Total pairwise overlap days by district, ", WINDOW_LABEL, ""),
  paste("Sensitivity definitions: smoke >5 µg/m3 and cyclone-associated hurricane-force wind. Contiguous U.S. + DC only.", UNKNOWN_NOTE),
  per_page = 10,
  ncol = 4,
  width = 15.5,
  height = 9.5,
  keep_zero_panels = TRUE
)

save_map_pages(
  threeplus_aggregate_map_dt,
  file.path(fig_dir, "figureS4_total_threeplus_overlap_days_aggregate"),
  paste0("Total aggregate 3+ overlap days by district, ", WINDOW_LABEL, ""),
  paste("Contiguous U.S. + DC only; aggregate 3+ co-exposure columns.", UNKNOWN_NOTE),
  per_page = 4,
  ncol = 2,
  width = 14,
  height = 8,
  keep_zero_panels = TRUE
)

# ------------------------------------------------------------
# 8B) SINGLE MAPS: ALL NONZERO SPECIFIC 3+ COMBINATIONS
# ------------------------------------------------------------

make_all_nonzero_specific_3plus_map <- function(
    var_map,
    map_label,
    out_stub,
    title_text,
    subtitle_text
) {

  if (length(var_map) == 0) {
    warning("No specific 3+ variables supplied for ", map_label)
    return(invisible(NULL))
  }

  combo_totals <- rbindlist(lapply(names(var_map), function(label) {
    v <- var_map[[label]]
    x <- safe_num(annual_dt[[v]])

    data.table(
      combination = label,
      exposure_raw = v,
      total_district_days = sum(x, na.rm = TRUE),
      n_districts_with_any = annual_dt[x > 0, uniqueN(join_id)]
    )
  }))

  combo_totals <- combo_totals[total_district_days > 0]
  setorder(combo_totals, -total_district_days, combination)

  fwrite(
    combo_totals,
    file.path(tables_dir, paste0("table_", out_stub, "_included_nonzero_combinations.csv"))
  )

  if (nrow(combo_totals) == 0) {
    warning("All specific 3+ combinations are zero for ", map_label)
    return(invisible(NULL))
  }

  nonzero_vars <- combo_totals$exposure_raw

  map_dt <- annual_dt[
    ,
    .(
      all_nonzero_specific_3plus_days = rowSums(.SD)
    ),
    by = join_id,
    .SDcols = nonzero_vars
  ][
    ,
    .(
      days = known_sum(all_nonzero_specific_3plus_days)
    ),
    by = join_id
  ]

  map_dt[, days_plot := fifelse(days > 0, days, NA_real_)]

  fwrite(
    map_dt,
    file.path(tables_dir, paste0("district_", out_stub, "_all_nonzero_specific_3plus_days.csv"))
  )

  map_sf <- merge(
    districts_map_sf,
    as.data.frame(map_dt),
    by = "join_id",
    all.x = TRUE
  )

  map_sf$days_plot[which(map_sf$days == 0)] <- NA_real_

  p <- ggplot() +
    geom_sf(data = map_sf, aes(fill = days_plot), linewidth = 0) +
    unknown_layer(map_sf) +
    geom_sf(data = us_outline, fill = NA, color = "grey35", linewidth = 0.18) +
    scale_fill_viridis_c(
      option = "magma",
      trans = "sqrt",
      na.value = "white",
      labels = comma
    ) +
    labs(
      title = title_text,
      subtitle = subtitle_text,
      fill = "Days"
    ) +
    coord_sf(datum = NA) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_blank(),
      axis.title = element_blank(),
      plot.title = element_text(face = "bold", size = 15),
      plot.subtitle = element_text(size = 11),
      legend.position = "right"
    )

  ggsave(
    file.path(fig_dir, paste0(out_stub, ".png")),
    p,
    width = 12,
    height = 7.5,
    dpi = 300,
    bg = "white"
  )

  ggsave(
    file.path(fig_dir, paste0(out_stub, ".pdf")),
    p,
    width = 12,
    height = 7.5,
    bg = "white"
  )

  summary_dt <- data.table(
    map_label = map_label,
    n_nonzero_combinations = nrow(combo_totals),
    total_specific_3plus_district_days = sum(map_dt$days, na.rm = TRUE),
    n_districts_with_any_specific_3plus = map_dt[days > 0, .N],
    max_days_in_any_district = max(map_dt$days, na.rm = TRUE)
  )

  fwrite(
    summary_dt,
    file.path(tables_dir, paste0("summary_", out_stub, ".csv"))
  )

  print(summary_dt)

  invisible(list(
    map = p,
    included_combinations = combo_totals,
    district_map_data = map_dt,
    summary = summary_dt
  ))
}

primary_specific_3plus_single_map <- make_all_nonzero_specific_3plus_map(
  var_map = annual_main_threeplus,
  map_label = "Primary specific 3+ combinations",
  out_stub = "figureS5_all_nonzero_specific_3plus_days_primary_single_map",
  title_text = paste0("Total specific 3+ hazard overlap days by district, ", WINDOW_LABEL, ""),
  subtitle_text = paste0("Contiguous U.S. + DC only; sums all nonzero specific 3+ primary hazard combinations. ", UNKNOWN_NOTE)
)

sensitivity_specific_3plus_single_map <- make_all_nonzero_specific_3plus_map(
  var_map = annual_supp_threeplus,
  map_label = "Sensitivity specific 3+ combinations",
  out_stub = "figureS5b_all_nonzero_specific_3plus_days_sensitivity_single_map",
  title_text = paste0("Total specific 3+ hazard overlap days by district, ", WINDOW_LABEL, ""),
  subtitle_text = paste0("Sensitivity definitions: smoke >5 µg/m3 and cyclone-associated hurricane-force wind. ", UNKNOWN_NOTE)
)

# ------------------------------------------------------------
# 9) MAIN FIGURE — TWO MOST COMMON PRIMARY PAIRWISE OVERLAPS BY YEAR
# ------------------------------------------------------------

top_primary_pairs <- primary_pair_table[order(-`District-days`)][1:min(2, .N), `Co-exposure`]
fig_main_dt <- district_year_overlap_days_long[subset_name %in% top_primary_pairs]

if (length(top_primary_pairs) > 0 && nrow(fig_main_dt) > 0) {
  fig_main_sf <- merge(
    districts_map_sf,
    as.data.frame(fig_main_dt[, .(join_id, year, subset_name, days)]),
    by = "join_id",
    all.x = FALSE
  )

  fig_main_sf$year <- factor(fig_main_sf$year, levels = years_use)

  make_year_panel <- function(sf_obj, pair_name, outline_sf) {
    dsub <- sf_obj[sf_obj$subset_name == pair_name, ]

    ggplot() +
      geom_sf(data = dsub, aes(fill = days), linewidth = 0) +
      unknown_layer(dsub) +
      geom_sf(data = outline_sf, fill = NA, color = "grey35", linewidth = 0.18) +
      facet_wrap(~year, ncol = 5) +
      scale_fill_viridis_c(option = "magma", trans = "sqrt", na.value = "white", labels = comma) +
      labs(title = wrap_levels(pair_name, 30), fill = "Days") +
      coord_sf(datum = NA) +
      theme_minimal(base_size = 10) +
      theme(
        panel.grid = element_blank(),
        axis.text = element_blank(),
        axis.title = element_blank(),
        strip.text = element_text(face = "bold", size = 9),
        plot.title = element_text(face = "bold", size = 11, hjust = 0),
        legend.position = "right"
      )
  }

  p_main_1 <- make_year_panel(fig_main_sf, top_primary_pairs[1], us_outline)

  if (length(top_primary_pairs) >= 2) {
    p_main_2 <- make_year_panel(fig_main_sf, top_primary_pairs[2], us_outline)

    p_main <- p_main_1 / p_main_2 +
      plot_annotation(
        title = "Spatial distribution of the most common pairwise hazard overlaps by year",
        subtitle = paste0("Contiguous U.S. and DC, main hazards, ", WINDOW_LABEL, ". Grey: not known, because the district has no heat baseline."),
        theme = theme(
          plot.title = element_text(face = "bold", size = 14),
          plot.subtitle = element_text(size = 11)
        )
      )

    ggsave(file.path(fig_dir, "figure1_main_yearly_most_common_primary_pairwise.png"),
           p_main, width = 16, height = 9.5, dpi = 300, bg = "white")
    ggsave(file.path(fig_dir, "figure1_main_yearly_most_common_primary_pairwise.pdf"),
           p_main, width = 16, height = 9.5, bg = "white")
  }
}

# ------------------------------------------------------------
# 10) MONTHLY OVERLAP PERCENTAGES — PAIRWISE + SPECIFIC 3+
# ------------------------------------------------------------

monthly_pair_long <- rbindlist(lapply(names(daily_primary_pairs), function(label) {
  v <- daily_primary_pairs[[label]]
  daily_dt[, .(days = sum(safe_num(get(v)) > 0, na.rm = TRUE)), by = month][
    , .(subset_name = label, month, days)
  ]
}), fill = TRUE)

daily_primary_threeplus <- annual_main_threeplus
daily_primary_threeplus <- daily_primary_threeplus[daily_primary_threeplus %in% names(daily_dt)]

monthly_threeplus_long <- rbindlist(lapply(names(daily_primary_threeplus), function(label) {
  v <- daily_primary_threeplus[[label]]
  daily_dt[, .(days = sum(safe_num(get(v)) > 0, na.rm = TRUE)), by = month][
    , .(subset_name = label, month, days)
  ]
}), fill = TRUE)

if (nrow(monthly_pair_long) > 0) {
  top_month_pairs <- monthly_pair_long[
    , .(total_days = sum(days, na.rm = TRUE)), by = subset_name
  ][order(-total_days)][1:min(8, .N), subset_name]

  fig_s5_pairs <- monthly_pair_long[subset_name %in% top_month_pairs]
  fig_s5_pairs[, pct := 100 * days / sum(days), by = subset_name]
  fig_s5_pairs[, month_lab := factor(month.abb[month], levels = month.abb)]

  twoplus_col <- pick_first(
    c("primary_atleast_2_hazards", "primary_days_atleast_2_hazards"),
    names(daily_dt)
  )

  any_twoplus_monthly <- data.table()
  if (!is.na(twoplus_col)) {
    any_twoplus_monthly <- daily_dt[safe_num(get(twoplus_col)) > 0, .(days = .N), by = month]
    any_twoplus_monthly[, pct := 100 * days / sum(days)]
    any_twoplus_monthly[, month_lab := factor(month.abb[month], levels = month.abb)]
  }

  p_s5a <- ggplot(fig_s5_pairs, aes(x = month_lab, y = pct, color = subset_name, group = subset_name)) +
    geom_line(linewidth = 1) +
    geom_point(size = 1.8) +
    { if (nrow(any_twoplus_monthly) > 0)
      geom_line(data = any_twoplus_monthly, aes(x = month_lab, y = pct, group = 1),
                inherit.aes = FALSE, linewidth = 1.2, color = "black", linetype = "dashed") } +
    { if (nrow(any_twoplus_monthly) > 0)
      geom_point(data = any_twoplus_monthly, aes(x = month_lab, y = pct),
                 inherit.aes = FALSE, color = "black", size = 1.6) } +
    labs(
      title = "Monthly percentage of pairwise overlap district-days",
      subtitle = "Colored lines show specific pairwise combinations; black dashed line = any 2+ hazards",
      x = NULL,
      y = "Percent of overlap district-days",
      color = "Pairwise overlap"
    ) +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"), legend.position = "bottom")

  p_s5b <- NULL
  if (nrow(monthly_threeplus_long) > 0) {
    top_month_threeplus <- monthly_threeplus_long[
      , .(total_days = sum(days, na.rm = TRUE)), by = subset_name
    ][total_days > 0][order(-total_days)][1:min(8, .N), subset_name]

    fig_s5_threeplus <- monthly_threeplus_long[subset_name %in% top_month_threeplus]
    fig_s5_threeplus[, pct := 100 * days / sum(days), by = subset_name]
    fig_s5_threeplus[, month_lab := factor(month.abb[month], levels = month.abb)]

    p_s5b <- ggplot(fig_s5_threeplus, aes(x = month_lab, y = pct, color = subset_name, group = subset_name)) +
      geom_line(linewidth = 1) +
      geom_point(size = 1.8) +
      labs(
        title = "Monthly percentage of specific 3+ overlap district-days",
        subtitle = "Colored lines show specific 3+ hazard combinations",
        x = NULL,
        y = "Percent of 3+ overlap district-days",
        color = "Specific 3+ overlap"
      ) +
      theme_minimal(base_size = 11) +
      theme(plot.title = element_text(face = "bold"), legend.position = "bottom")
  }

  p_s5 <- if (!is.null(p_s5b)) p_s5a / p_s5b else p_s5a

  ggsave(
    file.path(fig_dir, "figureS6_monthly_pairwise_and_specific_3plus_percentages.png"),
    p_s5, width = 14, height = if (!is.null(p_s5b)) 10 else 6, dpi = 300, bg = "white"
  )

  ggsave(
    file.path(fig_dir, "figureS6_monthly_pairwise_and_specific_3plus_percentages.pdf"),
    p_s5, width = 14, height = if (!is.null(p_s5b)) 10 else 6, bg = "white"
  )
}

# ------------------------------------------------------------
# 11) SAVE OBJECTS + FINAL DIAGNOSTICS
# ------------------------------------------------------------

final_diagnostics <- data.table(
  item = c(
    "daily_input_used",
    "annual_input_used",
    "geometry_input_used",
    paste0("n_daily_rows_", WINDOW_TAG, "_conus_dc"),
    paste0("n_annual_rows_", WINDOW_TAG, "_conus_dc"),
    "n_annual_districts_conus_dc",
    "n_nonconus_annual_removed",
    "n_nonconus_daily_removed",
    "nces_column_used",
    "enrollment_column_used",
    "correct_daily_ozone_column",
    "correct_annual_ozone_column",
    "n_primary_pairwise_columns",
    "n_sensitivity_pairwise_columns",
    "n_primary_specific_3plus_columns",
    "n_sensitivity_specific_3plus_columns",
    "geography_filter",
    "map_zero_policy",
    "specific_3plus_map_policy",
    "coexposure_policy"
  ),
  value = c(
    daily_input_used,
    annual_input_used,
    geom_gpkg,
    as.character(nrow(daily_dt)),
    as.character(nrow(annual_dt)),
    as.character(uniqueN(annual_dt$join_id)),
    as.character(n_nonconus_annual),
    as.character(n_nonconus_daily),
    nces_col,
    ifelse(is.na(enroll_col), "NONE", enroll_col),
    "ozone_ge140_ugm3",
    "days_ozone_ge140_ugm3",
    as.character(length(annual_main_pairs)),
    as.character(length(annual_supp_pairs)),
    as.character(length(annual_main_threeplus)),
    as.character(length(annual_supp_threeplus)),
    "Contiguous U.S. + DC only; Alaska, Hawaii, and Puerto Rico removed.",
    "Zero-day values are plotted as white/blank.",
    "Specific 3+ maps sum all nonzero specific 3+ combinations into one primary map and one sensitivity map.",
    "Uses existing annual/daily primary_* and supp_* columns only; no co-exposures regenerated."
  )
)

fwrite(final_diagnostics, file.path(tables_dir, "FINAL_diagnostics.csv"))

save(
  annual_dt,
  daily_dt,
  districts_sf,
  districts_map_sf,
  us_outline,
  annual_main_hazards,
  annual_supp_hazards,
  annual_aggregate,
  annual_main_pairs,
  annual_supp_pairs,
  annual_main_threeplus,
  annual_supp_threeplus,
  daily_primary_pairs,
  daily_supp_pairs,
  summary_national,
  summary_year,
  summary_state,
  summary_state_year,
  summary_region,
  summary_nces,
  summary_nces_year,
  primary_pair_table,
  supp_pair_table,
  specific_threeplus_table,
  specific_supp_threeplus_table,
  district_year_overlap_days_long,
  national_year_overlap_days_long,
  state_year_overlap_days_long,
  nces_year_overlap_days_long,
  final_diagnostics,
  primary_specific_3plus_single_map,
  sensitivity_specific_3plus_single_map,
  file = file.path(objects_dir, paste0("district_overlap_outputs_", WINDOW_TAG, "_intensive_extensive_nces_CONUS_DC_WITH_SINGLE_3PLUS_MAPS.RData"))
)

cat("\nDONE — updated district-day overlap figures/tables complete.\n")
cat("Output directory: ", out_dir, "\n", sep = "")
cat("Daily input used: ", daily_input_used, "\n", sep = "")
cat("Annual input used: ", annual_input_used, "\n", sep = "")
cat("Rows daily, contiguous U.S. + DC only: ", format(nrow(daily_dt), big.mark = ","), "\n", sep = "")
cat("Rows annual, contiguous U.S. + DC only: ", format(nrow(annual_dt), big.mark = ","), "\n", sep = "")
cat("Annual non-CONUS rows removed: ", format(n_nonconus_annual, big.mark = ","), "\n", sep = "")
cat("Daily non-CONUS rows removed: ", format(n_nonconus_daily, big.mark = ","), "\n", sep = "")
cat("NCES urbanicity variable used: ", nces_col, "\n", sep = "")
cat("Enrollment variable used: ", ifelse(is.na(enroll_col), "NONE", enroll_col), "\n", sep = "")
cat("Primary pairwise annual columns found: ", length(annual_main_pairs), "\n", sep = "")
cat("Sensitivity pairwise annual columns found: ", length(annual_supp_pairs), "\n", sep = "")
cat("Primary specific 3+ annual columns found: ", length(annual_main_threeplus), "\n", sep = "")
cat("Sensitivity specific 3+ annual columns found: ", length(annual_supp_threeplus), "\n", sep = "")

cat("\nKey outputs:\n")
cat(file.path(tables_dir, "table_specific_3plus_overlap_primary_intensive_extensive.csv"), "\n")
cat(file.path(tables_dir, "table_specific_3plus_overlap_sensitivity_intensive_extensive.csv"), "\n")
cat(file.path(fig_dir, "figureS5_all_nonzero_specific_3plus_days_primary_single_map.png"), "\n")
cat(file.path(fig_dir, "figureS5b_all_nonzero_specific_3plus_days_sensitivity_single_map.png"), "\n")
cat(file.path(tables_dir, "table_figureS5_all_nonzero_specific_3plus_days_primary_single_map_included_nonzero_combinations.csv"), "\n")
cat(file.path(tables_dir, "summary_figureS5_all_nonzero_specific_3plus_days_primary_single_map.csv"), "\n")
cat(file.path(tables_dir, "margin_summary_national_intensive_extensive.csv"), "\n")
cat(file.path(tables_dir, "district_year_overlap_days_long.csv"), "\n")

# ---------------------------------------------------------------
# #Calculate area
# ---------------------------------------------------------------

# ============================================================
# DISTRICT AREA + METHODS NUMBERS — CONUS + DC, STUDY PERIOD ONLY
# Creates numbers for Methods "School Districts" paragraph
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(stringr)
  library(units)
  library(readr)
  library(data.table)
  library(fst)
})

options(timeout = 600)
sf::sf_use_s2(FALSE)

base_dir <- DERIVED_DIR
final_dir <- file.path(base_dir, COEXP_SUBDIR, "final_analytic_panel")  # folder depends on OZONE_MAIN

out_dir <- file.path(RESULTS_FINAL_DIR, "methods_district_area_numbers")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

district_panel_rdata <- file.path(base_dir, "district_saipe_panel_final.RData")

final_panel_rdata <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.RData")
final_panel_fst   <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.fst")
final_panel_csv   <- file.path(final_dir, "district_year_final_analytic_panel_directory_dcd.csv")

study_years <- ANALYSIS_YEARS
aea_crs <- 5070

# 48 contiguous states + DC
conus_fips <- c(
  "01","04","05","06","08","09","10","11","12","13",
  "16","17","18","19","20","21","22","23","24","25",
  "26","27","28","29","30","31","32","33","34","35",
  "36","37","38","39","40","41","42","44","45","46",
  "47","48","49","50","51","53","54","55","56"
)

std_join_id <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.0+$", "", x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

pad_state <- function(x) {
  x <- as.character(x)
  x <- gsub("\\.0+$", "", x)
  x <- gsub("[^0-9]", "", x)
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%02d", as.integer(x[keep]))
  out
}

safe_make_valid <- function(x) {
  x <- sf::st_make_valid(x)
  x <- x[!sf::st_is_empty(x), ]

  if (any(sf::st_geometry_type(x) == "GEOMETRYCOLLECTION")) {
    x <- suppressWarnings(sf::st_collection_extract(x, "POLYGON"))
  }

  if (all(sf::st_geometry_type(x) %in% c("POLYGON", "MULTIPOLYGON"))) {
    x <- suppressWarnings(sf::st_cast(x, "MULTIPOLYGON"))
  }

  x
}

pick_first <- function(candidates, nms) {
  candidates <- tolower(as.character(candidates))
  nms_lower <- tolower(as.character(nms))
  hit <- candidates[candidates %in% nms_lower]
  if (length(hit) == 0) return(NA_character_)
  nms[match(hit[1], nms_lower)]
}

load_final_panel <- function() {
  if (file.exists(final_panel_rdata)) {
    e <- new.env(parent = emptyenv())
    load(final_panel_rdata, envir = e)

    objs <- ls(e)
    candidate_objs <- objs[
      vapply(objs, function(o) {
        is.data.frame(e[[o]]) || data.table::is.data.table(e[[o]])
      }, logical(1))
    ]

    candidate_info <- data.table(
      object = candidate_objs,
      nrow = vapply(candidate_objs, function(o) nrow(e[[o]]), integer(1)),
      has_year = vapply(candidate_objs, function(o) "year" %in% tolower(names(e[[o]])), logical(1)),
      has_id = vapply(candidate_objs, function(o) {
        any(tolower(names(e[[o]])) %in% c(
          "join_id", "leaid", "ncesdistrictid", "nces_district_id",
          "district_id", "nces_id", "geoid", "ccd_dir_leaid", "dcd_leaid"
        ))
      }, logical(1))
    )

    fwrite(candidate_info, file.path(out_dir, "CHECK_final_panel_candidate_objects.csv"))

    best_obj <- candidate_info[
      has_year == TRUE & has_id == TRUE,
      object[which.max(nrow)]
    ]

    if (length(best_obj) == 0 || is.na(best_obj)) {
      stop("Could not identify final panel object inside RData.")
    }

    dt <- as.data.table(e[[best_obj]])
    message("Loaded final panel object: ", best_obj)
    return(dt)
  }

  if (file.exists(final_panel_fst)) {
    message("Loaded final panel FST.")
    return(as.data.table(read_fst(final_panel_fst)))
  }

  if (file.exists(final_panel_csv)) {
    message("Loaded final panel CSV.")
    return(fread(final_panel_csv))
  }

  stop("No final analytic panel found in: ", final_dir)
}

# ------------------------------------------------------------
# 1) Load final analytic panel for exact analytic-sample counts
# ------------------------------------------------------------

final_panel <- load_final_panel()
setnames(final_panel, names(final_panel), tolower(names(final_panel)))

id_col <- pick_first(
  c("join_id", "leaid", "ncesdistrictid", "nces_district_id",
    "district_id", "nces_id", "geoid", "ccd_dir_leaid", "dcd_leaid"),
  names(final_panel)
)

if (is.na(id_col)) stop("Could not identify district ID column in final panel.")
if (id_col != "join_id") setnames(final_panel, id_col, "join_id")

final_panel[, join_id := std_join_id(join_id)]
final_panel[, year := as.integer(year)]
final_panel[, state_fips := substr(join_id, 1, 2)]

final_panel_study <- unique(
  final_panel[
    year %in% study_years &
      state_fips %in% conus_fips &
      !is.na(join_id),
    .(join_id, year, state_fips)
  ]
)

district_counts_by_year <- final_panel_study[
  ,
  .(
    n_districts = uniqueN(join_id)
  ),
  by = year
][order(year)]

# ------------------------------------------------------------
# 2) Load district geometry and calculate area only for analytic sample
# ------------------------------------------------------------

if (!file.exists(district_panel_rdata)) {
  stop("district_saipe_panel_final.RData not found: ", district_panel_rdata)
}

e <- new.env(parent = emptyenv())
load(district_panel_rdata, envir = e)

if (!("district_saipe_panel_final" %in% ls(e))) {
  stop("district_saipe_panel_final not found inside RData.")
}

districts_sf <- e$district_saipe_panel_final
if (!inherits(districts_sf, "sf")) {
  stop("district_saipe_panel_final exists but is not an sf object.")
}

districts_sf <- districts_sf %>%
  safe_make_valid() %>%
  st_transform(4326) %>%
  mutate(
    join_id = std_join_id(join_id),
    year = as.integer(year),
    state_fips = if ("state_fips" %in% names(.)) pad_state(state_fips) else substr(join_id, 1, 2),
    district_name = if ("district_name" %in% names(.)) as.character(district_name) else NA_character_,
    district_type = if ("district_type" %in% names(.)) as.character(district_type) else NA_character_
  ) %>%
  filter(
    year %in% study_years,
    state_fips %in% conus_fips,
    !is.na(join_id)
  ) %>%
  group_by(year, join_id) %>%
  slice(1) %>%
  ungroup()

# Keep only districts actually in final analytic panel
districts_sf <- districts_sf %>%
  inner_join(
    as_tibble(final_panel_study),
    by = c("join_id", "year", "state_fips")
  )

district_area_all <- districts_sf %>%
  safe_make_valid() %>%
  st_transform(aea_crs) %>%
  mutate(
    area_m2 = as.numeric(st_area(.)),
    area_km2 = as.numeric(set_units(st_area(.), km^2))
  ) %>%
  st_drop_geometry() %>%
  filter(
    is.finite(area_km2),
    area_km2 > 0
  ) %>%
  select(
    year,
    join_id,
    state_fips,
    district_name,
    district_type,
    area_m2,
    area_km2
  )

setDT(district_area_all)

# ------------------------------------------------------------
# 3) Output Methods numbers
# ------------------------------------------------------------

area_overall_methods <- district_area_all[
  ,
  .(
    n_district_years = .N,
    n_unique_districts = uniqueN(join_id),
    mean_area_km2 = mean(area_km2, na.rm = TRUE),
    median_area_km2 = median(area_km2, na.rm = TRUE),
    min_area_km2 = min(area_km2, na.rm = TRUE),
    max_area_km2 = max(area_km2, na.rm = TRUE),
    n_lt10km2 = sum(area_km2 < 10, na.rm = TRUE),
    pct_lt10km2 = 100 * mean(area_km2 < 10, na.rm = TRUE),
    n_lt1km2 = sum(area_km2 < 1, na.rm = TRUE),
    pct_lt1km2 = 100 * mean(area_km2 < 1, na.rm = TRUE)
  )
]

methods_numbers <- data.table(
  item = c(
    "study_year_start",
    "study_year_end",
    "district_year_observations",
    "unique_districts_overall",
    "annual_district_min",
    "annual_district_max",
    "annual_district_min_year",
    "annual_district_max_year",
    "mean_area_km2",
    "median_area_km2",
    "min_area_km2",
    "max_area_km2",
    "pct_lt10km2",
    "pct_lt1km2"
  ),
  value = c(
    min(study_years),
    max(study_years),
    area_overall_methods$n_district_years,
    area_overall_methods$n_unique_districts,
    min(district_counts_by_year$n_districts, na.rm = TRUE),
    max(district_counts_by_year$n_districts, na.rm = TRUE),
    district_counts_by_year[which.min(n_districts), year],
    district_counts_by_year[which.max(n_districts), year],
    round(area_overall_methods$mean_area_km2, 1),
    round(area_overall_methods$median_area_km2, 1),
    round(area_overall_methods$min_area_km2, 2),
    round(area_overall_methods$max_area_km2, 1),
    round(area_overall_methods$pct_lt10km2, 2),
    round(area_overall_methods$pct_lt1km2, 2)
  )
)

methods_sentence <- sprintf(
  paste0(
    "Across the study period, the analytic sample included %s district-year observations ",
    "representing %s unique districts, with annual district counts ranging from %s to %s. ",
    "Across all district-year observations, the mean district area was %s km2 ",
    "(median: %s km2), ranging from %s km2 to %s km2. Overall, %s%% of ",
    "district-year observations were smaller than 10 km2, approximately corresponding ",
    "to the spatial resolution of the coarsest exposure datasets used in this study, ",
    "while only %s%% were smaller than 1 km2."
  ),
  format(area_overall_methods$n_district_years, big.mark = ","),
  format(area_overall_methods$n_unique_districts, big.mark = ","),
  format(min(district_counts_by_year$n_districts, na.rm = TRUE), big.mark = ","),
  format(max(district_counts_by_year$n_districts, na.rm = TRUE), big.mark = ","),
  format(round(area_overall_methods$mean_area_km2, 1), big.mark = ","),
  format(round(area_overall_methods$median_area_km2, 1), big.mark = ","),
  format(round(area_overall_methods$min_area_km2, 2), big.mark = ","),
  format(round(area_overall_methods$max_area_km2, 1), big.mark = ","),
  round(area_overall_methods$pct_lt10km2, 2),
  round(area_overall_methods$pct_lt1km2, 2)
)

methods_sentence_dt <- data.table(methods_sentence = methods_sentence)

# ------------------------------------------------------------
# 4) Save outputs
# ------------------------------------------------------------

fwrite(district_counts_by_year, file.path(out_dir, paste0("district_counts_by_year_", WINDOW_TAG, ".csv")))
fwrite(district_area_all, file.path(out_dir, paste0("district_area_all_analytic_sample_", WINDOW_TAG, ".csv")))
fwrite(area_overall_methods, file.path(out_dir, "district_area_overall_methods_numbers.csv"))
fwrite(methods_numbers, file.path(out_dir, "METHODS_numbers_to_insert.csv"))
fwrite(methods_sentence_dt, file.path(out_dir, "METHODS_ready_sentence.txt"), sep = "\t")

# ------------------------------------------------------------
# 5) Print outputs
# ------------------------------------------------------------

cat("\n==================================================\n")
cat("DONE: METHODS DISTRICT AREA NUMBERS\n")
cat("==================================================\n")
cat("Output directory: ", out_dir, "\n\n", sep = "")

cat("District counts by year:\n")
print(district_counts_by_year)

cat("\nOverall area/methods numbers:\n")
print(area_overall_methods)

cat("\nNumbers to insert:\n")
print(methods_numbers)

cat("\nReady-to-paste sentence:\n")
cat(methods_sentence, "\n")
