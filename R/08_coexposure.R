# ============================================================
# 08_coexposure.R
# Daily heat, smoke, ozone, TC, wildfire burn -> district-day co-exposure and district-year dataset
#
# Lifted from SchoolDistricts.Rmd ("#Creating co-exposures" lines 4059-4991, "#Evalauting spatial context (states + territories)" lines 4994-5258, "#Creating district-year dataset" lines 5261-5937).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (4 lines, each marked "# CHANGED").
#   - The wildfire burn zone file is now required. The Rmd silently set burn exposure to zero
#     when the file was missing. The script also names the ignition and containment date
#     columns instead of guessing them.
# ============================================================

source(here::here("R", "00_config.R"))
require_input(WFBZ_GEOJSON, "Download wfbz_disasters_2000-2025.geojson from Harvard Dataverse (https://doi.org/10.7910/DVN/DWILBW) and put it in data/raw/wfbz.")  # CHANGED

# ---------------------------------------------------------------
# #Creating co-exposures  (Rmd lines 4059-4991)
# ---------------------------------------------------------------


# ============================================================
# DISTRICT x DAY HAZARD + WILDFIRE BURN + CO-EXPOSURES
#
# Uses already-created:
#   - district_saipe_panel_final.RData
#   - PRISM daily CSVs
#   - district_smoke_daily.RData / CSV
#   - district_ozone_daily_mean.RData / CSV
#   - district_tc_stormr_outputs.RData
#   - ibtracs_NA_EP_clean_valid_for_stormr.csv
#   - wfbz_disasters_2000-2025.geojson
#
# Ozone exposure:
#   ozone_ge140_ugm3 = 1 if mean_ozone >= 140 ug/m3
# ============================================================

suppressPackageStartupMessages({
  library(sf)
  library(data.table)
  library(dplyr)
  library(lubridate)
  library(fst)
})

options(timeout = 600)
sf::sf_use_s2(FALSE)

# ------------------------------------------------------------
# PATHS
# ------------------------------------------------------------
base_dir <- DERIVED_DIR  # CHANGED: path from R/00_config.R

district_panel_rdata <- file.path(base_dir, "district_saipe_panel_final.RData")
prism_base_dir <- file.path(base_dir, "prism_district_outputs_all_years")

smoke_rdata <- file.path(base_dir, "district_smoke_daily.RData")
smoke_csv   <- file.path(base_dir, "district_smoke_daily.csv")

ozone_rdata <- file.path(base_dir, "district_ozone_daily_mean.RData")
ozone_csv   <- file.path(base_dir, "district_ozone_daily_mean.csv")

tc_rdata <- file.path(base_dir, "tc_stormr_district/district_tc_stormr_outputs.RData")
ib_clean_valid_csv <- file.path(base_dir, "tc_stormr_district/ibtracs_NA_EP_clean_valid_for_stormr.csv")

wfbz_path <- WFBZ_GEOJSON  # CHANGED: path from R/00_config.R

coexp_dir <- file.path(base_dir, "coexposure_outputs")
dir.create(coexp_dir, recursive = TRUE, showWarnings = FALSE)

out_daily_fst <- file.path(coexp_dir, "district_day_2010_2023_hazards_coexposures.fst")
out_daily_csv <- file.path(coexp_dir, "district_day_2010_2023_hazards_coexposures.csv")

out_year_fst <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023.fst")
out_year_csv <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023.csv")
out_year_rdata <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023.RData")

out_diag_csv <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023_diagnostics.csv")
out_burn_csv <- file.path(coexp_dir, "wildfire_burn_daily_districts_2010_2023.csv")
out_geom_gpkg <- file.path(coexp_dir, "district_geometry_2023_with_hazard_summaries.gpkg")

date_start <- as.Date("2010-01-01")
date_end   <- as.Date("2023-12-31")

ozone_threshold_ugm3 <- 140

# ------------------------------------------------------------
# HELPERS
# ------------------------------------------------------------
std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

pad_state <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%02d", as.integer(x[keep]))
  out
}

safe_num <- function(x) {
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- NA_real_
  out
}

fix_geom <- function(x) {
  x <- st_make_valid(x)
  x <- x[!st_is_empty(x), ]

  if (any(st_geometry_type(x) == "GEOMETRYCOLLECTION")) {
    x <- suppressWarnings(st_collection_extract(x, "POLYGON"))
  }

  if (all(st_geometry_type(x) %in% c("POLYGON", "MULTIPOLYGON"))) {
    x <- suppressWarnings(st_cast(x, "MULTIPOLYGON"))
  }

  x
}

make_combo_name <- function(prefix, vars) {
  paste0(prefix, "_", paste(vars, collapse = "__and__"))
}

add_combo_set <- function(dt, vars_use, prefix) {
  vars_use <- vars_use[vars_use %in% names(dt)]

  if (length(vars_use) < 2) {
    warning("Fewer than 2 variables for ", prefix, "; skipping combinations.")
    return(dt)
  }

  count_col <- paste0(prefix, "_hazard_count")

  dt[
    ,
    (count_col) := rowSums(.SD == 1L, na.rm = TRUE),
    .SDcols = vars_use
  ]

  for (k in 0:length(vars_use)) {
    nm <- paste0(prefix, "_exactly_", k, "_hazards")
    dt[, (nm) := as.integer(get(count_col) == k)]
  }

  for (k in 2:length(vars_use)) {
    nm <- paste0(prefix, "_atleast_", k, "_hazards")
    dt[, (nm) := as.integer(get(count_col) >= k)]
  }

  for (k in 2:length(vars_use)) {
    combo_list <- combn(vars_use, k, simplify = FALSE)

    for (vars_i in combo_list) {
      nm <- make_combo_name(prefix, vars_i)

      dt[
        ,
        (nm) := as.integer(rowSums(.SD == 1L, na.rm = TRUE) == length(vars_i)),
        .SDcols = vars_i
      ]
    }
  }

  dt[, (count_col) := NULL]
  dt
}

# ------------------------------------------------------------
# 1) DISTRICT-DAY SKELETON
# ------------------------------------------------------------
load(district_panel_rdata)
stopifnot(exists("district_saipe_panel_final"))

districts_panel <- district_saipe_panel_final %>%
  st_make_valid() %>%
  st_transform(4326) %>%
  mutate(
    join_id = std_join_id(join_id),
    district_id = as.character(district_id),
    state_fips = pad_state(state_fips),
    year = as.integer(year),
    district_uid = paste0(year, "_", join_id)
  ) %>%
  filter(
    year >= year(date_start),
    year <= year(date_end),
    !is.na(join_id)
  ) %>%
  group_by(district_uid, year, join_id, district_id) %>%
  slice(1) %>%
  ungroup()

district_lookup <- as.data.table(st_drop_geometry(districts_panel))[
  ,
  .(
    district_uid,
    year,
    join_id,
    district_id,
    district_name,
    state_fips,
    district_type,
    est_population_total,
    est_population_5_17,
    est_population_5_17_poverty,
    est_population_5_17_poverty_pct,
    est_population_5_17_pct
  )
]

district_day <- CJ(
  district_uid = district_lookup$district_uid,
  date = seq(date_start, date_end, by = "day"),
  unique = TRUE
)

district_day <- merge(district_day, district_lookup, by = "district_uid", all.x = TRUE)

district_day[, panel_year := year(date)]
district_day <- district_day[panel_year == year]
district_day[, panel_year := NULL]

cat("District-day skeleton rows:", format(nrow(district_day), big.mark = ","), "\n")

# ------------------------------------------------------------
# 2) HEAT FROM PRISM
# ------------------------------------------------------------
prism_files <- list.files(
  prism_base_dir,
  pattern = "^district_prism_daily_.*\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

if (length(prism_files) == 0) {
  stop("No PRISM daily CSV files found in: ", prism_base_dir)
}

read_one_prism <- function(f) {
  x <- fread(f)
  setnames(x, names(x), tolower(names(x)))

  need <- c("join_id", "date", "tmax_daily")
  miss <- setdiff(need, names(x))

  if (length(miss) > 0) {
    stop("Missing PRISM columns in ", basename(f), ": ", paste(miss, collapse = ", "))
  }

  x[, join_id := std_join_id(join_id)]
  x[, date := as.Date(date)]
  x[, tmax_c := safe_num(tmax_daily)]
  x[, tmax_f := tmax_c * 9 / 5 + 32]

  x[
    date >= date_start & date <= date_end,
    .(join_id, date, tmax_c, tmax_f)
  ]
}

heat_daily <- rbindlist(
  lapply(prism_files, read_one_prism),
  use.names = TRUE,
  fill = TRUE
)

heat_daily[, year := year(date)]
heat_daily[, month := month(date)]

baseline <- heat_daily[
  year %in% 2010:2014 &
    month %in% 5:9 &
    !is.na(tmax_c),
  .(p95_tmax_c = as.numeric(quantile(tmax_c, 0.95, na.rm = TRUE, type = 7))),
  by = join_id
]

heat_daily <- merge(heat_daily, baseline, by = "join_id", all.x = TRUE)

heat_daily[, heat_eh_paper := as.integer(
  !is.na(p95_tmax_c) &
    !is.na(tmax_c) &
    !is.na(tmax_f) &
    tmax_c >= p95_tmax_c &
    tmax_f >= 90
)]

heat_daily <- heat_daily[, .(join_id, date, heat_eh_paper)]

cat("Heat rows:", format(nrow(heat_daily), big.mark = ","), "\n")

# ------------------------------------------------------------
# 3) SMOKE DAILY
# ------------------------------------------------------------
if (file.exists(smoke_rdata)) {
  load(smoke_rdata)
  smoke_daily <- as.data.table(copy(district_smoke_daily))
} else if (file.exists(smoke_csv)) {
  smoke_daily <- fread(smoke_csv)
} else {
  stop("Missing smoke daily file.")
}

setnames(smoke_daily, names(smoke_daily), tolower(names(smoke_daily)))

smoke_col <- intersect(
  c("smokepm_pred", "smokepm", "smoke_pm", "smokepm_daily"),
  names(smoke_daily)
)[1]

if (is.na(smoke_col)) {
  stop("Could not find smoke PM column.")
}

smoke_daily[, join_id := std_join_id(join_id)]
smoke_daily[, date := as.Date(date)]
smoke_daily[, smoke_value := safe_num(get(smoke_col))]

smoke_daily <- smoke_daily[
  date >= date_start & date <= date_end,
  .(
    join_id,
    date,
    smoke_gt0 = as.integer(!is.na(smoke_value) & smoke_value > 0),
    smoke_gt5 = as.integer(!is.na(smoke_value) & smoke_value > 5)
  )
]

cat("Smoke rows:", format(nrow(smoke_daily), big.mark = ","), "\n")

# ------------------------------------------------------------
# 4) OZONE DAILY — READ EXISTING DAILY MDA8 MEAN OZONE OUTPUT
# ------------------------------------------------------------
# Manuscript definition:
#   ozone exposure = district-days when daily MDA8 ozone >= 140 ug/m3.
#
# This section assumes the ozone file contains daily district-level area-weighted
# MDA8 ozone in ug/m3. It creates the exceedance indicator at the DAILY level,
# then the annual aggregation later sums ozone_ge140_ugm3 to
# days_ozone_ge140_ugm3.

if (file.exists(ozone_rdata)) {

  load(ozone_rdata)

  if (exists("district_ozone_daily_mean")) {
    ozone_daily <- as.data.table(copy(district_ozone_daily_mean))
  } else {
    stop("district_ozone_daily_mean not found inside: ", ozone_rdata)
  }

} else if (file.exists(ozone_csv)) {

  message("Ozone RData not found. Reading ozone CSV instead: ", ozone_csv)
  ozone_daily <- fread(ozone_csv)

} else {

  stop(
    "Could not find ozone daily mean file.\n",
    "Missing both:\n",
    ozone_rdata, "\n",
    ozone_csv
  )
}

setDT(ozone_daily)
setnames(ozone_daily, names(ozone_daily), tolower(names(ozone_daily)))

# Prefer explicit ug/m3 MDA8 names if they exist; otherwise use mean_ozone.
ozone_value_col <- intersect(
  c(
    "mean_ozone_ugm3",
    "mda8_ozone_ugm3",
    "mda8_o3_ugm3",
    "mean_mda8_ozone_ugm3",
    "mean_ozone"
  ),
  names(ozone_daily)
)[1]

if (is.na(ozone_value_col)) {
  stop(
    "Ozone daily file must contain a daily MDA8 district mean ozone column, ",
    "for example mean_ozone_ugm3, mda8_ozone_ugm3, or mean_ozone. Available columns:\n",
    paste(names(ozone_daily), collapse = ", ")
  )
}

need_ozone <- c("join_id", "date", ozone_value_col)
miss_ozone <- setdiff(need_ozone, names(ozone_daily))

if (length(miss_ozone) > 0) {
  stop("Ozone daily file missing: ", paste(miss_ozone, collapse = ", "))
}

ozone_daily[, join_id := std_join_id(join_id)]
ozone_daily[, date := as.Date(date)]
ozone_daily[, mean_ozone_ugm3 := safe_num(get(ozone_value_col))]

# Keep one row per district-day. This prevents accidental duplicated ozone rows
# from inflating annual exceedance-day counts.
ozone_daily <- ozone_daily[
  date >= date_start &
    date <= date_end &
    !is.na(join_id) &
    !is.na(date),
  .(
    mean_ozone_ugm3 = mean(mean_ozone_ugm3, na.rm = TRUE)
  ),
  by = .(join_id, date)
]

ozone_daily[!is.finite(mean_ozone_ugm3), mean_ozone_ugm3 := NA_real_]

# Correct manuscript exceedance indicator:
# daily district MDA8 ozone >= 140 ug/m3.
ozone_daily[
  ,
  ozone_ge140_ugm3 := as.integer(
    !is.na(mean_ozone_ugm3) &
      mean_ozone_ugm3 >= ozone_threshold_ugm3
  )
]

# Backward-compatible alias used in annual summary sections.
ozone_daily[, mean_ozone := mean_ozone_ugm3]

ozone_daily <- ozone_daily[
  ,
  .(
    join_id,
    date,
    mean_ozone,
    mean_ozone_ugm3,
    ozone_ge140_ugm3
  )
]

ozone_daily_diag <- ozone_daily[
  ,
  .(
    n_district_days = .N,
    n_nonmissing_ozone = sum(!is.na(mean_ozone_ugm3)),
    pct_nonmissing_ozone = mean(!is.na(mean_ozone_ugm3)),
    mean_ozone_ugm3 = mean(mean_ozone_ugm3, na.rm = TRUE),
    p95_ozone_ugm3 = as.numeric(quantile(mean_ozone_ugm3, 0.95, na.rm = TRUE, names = FALSE)),
    max_ozone_ugm3 = max(mean_ozone_ugm3, na.rm = TRUE),
    n_exceedance_days = sum(ozone_ge140_ugm3 == 1L, na.rm = TRUE),
    pct_exceedance_district_days = 100 * mean(ozone_ge140_ugm3 == 1L, na.rm = TRUE)
  ),
  by = .(year = year(date))
][order(year)]

cat("Ozone rows:", format(nrow(ozone_daily), big.mark = ","), "\n")
cat("Ozone value column used:", ozone_value_col, "\n")
cat("Ozone threshold used:", ozone_threshold_ugm3, "ug/m3\n")
cat("Ozone years:", paste(sort(unique(format(ozone_daily$date, "%Y"))), collapse = ", "), "\n")
cat("\nOzone daily exceedance diagnostics:\n")
print(ozone_daily_diag)

# ------------------------------------------------------------
# 5) TROPICAL CYCLONE DAILY
# ------------------------------------------------------------
load(tc_rdata)

tc_obj_name <- NULL

for (obj in c("district_tc_storm_exposure_stormr", "district_tc_exposure", "tc_storm_exposure")) {
  if (exists(obj)) {
    tc_obj_name <- obj
    break
  }
}

if (is.null(tc_obj_name)) {
  stop("No storm-level TC exposure object found.")
}

tc_exp <- as.data.table(copy(get(tc_obj_name)))
setnames(tc_exp, names(tc_exp), tolower(names(tc_exp)))

tc_exp[, join_id := std_join_id(join_id)]

storm_id_col_tc <- intersect(c("storm_id", "storm_uid"), names(tc_exp))[1]
if (is.na(storm_id_col_tc)) {
  stop("TC exposure object must contain storm_id or storm_uid.")
}
tc_exp[, storm_id := as.character(get(storm_id_col_tc))]

tc_exp[, tc_storm_or_hurricane := as.integer(
  if ("tc_area_frac_exp18" %in% names(tc_exp)) {
    !is.na(tc_area_frac_exp18) & tc_area_frac_exp18 > 0
  } else if ("tc_exposed_ts" %in% names(tc_exp)) {
    tc_exposed_ts == 1
  } else {
    FALSE
  }
)]

tc_exp[, tc_hurricane := as.integer(
  if ("tc_area_frac_exp33" %in% names(tc_exp)) {
    !is.na(tc_area_frac_exp33) & tc_area_frac_exp33 > 0
  } else if ("tc_exposed_cat1" %in% names(tc_exp)) {
    tc_exposed_cat1 == 1
  } else {
    FALSE
  }
)]

tc_exp <- unique(
  tc_exp[
    tc_storm_or_hurricane == 1 | tc_hurricane == 1,
    .(join_id, storm_id, tc_storm_or_hurricane, tc_hurricane)
  ],
  by = c("join_id", "storm_id")
)

ib <- fread(ib_clean_valid_csv)
setnames(ib, names(ib), tolower(names(ib)))

storm_id_col <- intersect(c("storm_uid", "storm_id"), names(ib))[1]
time_col <- intersect(c("iso_time", "isotime", "time", "iso_datetime"), names(ib))[1]

if (is.na(storm_id_col) || is.na(time_col)) {
  stop("Could not identify storm ID or time column in IBTrACS valid file.")
}

ib[, storm_id := as.character(get(storm_id_col))]
ib[, storm_time := as.POSIXct(get(time_col), tz = "UTC")]

storm_dates <- ib[
  !is.na(storm_id) & !is.na(storm_time),
  .(
    storm_start = as.Date(min(storm_time, na.rm = TRUE)),
    storm_end = as.Date(max(storm_time, na.rm = TRUE))
  ),
  by = storm_id
]

tc_exp <- merge(tc_exp, storm_dates, by = "storm_id", all.x = TRUE)
tc_exp <- tc_exp[!is.na(storm_start) & !is.na(storm_end)]

if (nrow(tc_exp) == 0) {

  tc_daily <- data.table(
    join_id = character(),
    date = as.Date(character()),
    tc_storm_or_hurricane = integer(),
    tc_hurricane = integer()
  )

} else {

  tc_daily <- rbindlist(lapply(seq_len(nrow(tc_exp)), function(i) {
    rr <- tc_exp[i]

    data.table(
      join_id = rr$join_id,
      date = seq(rr$storm_start, rr$storm_end, by = "day"),
      tc_storm_or_hurricane = rr$tc_storm_or_hurricane,
      tc_hurricane = rr$tc_hurricane
    )
  }), fill = TRUE)

  tc_daily <- tc_daily[date >= date_start & date <= date_end]

  tc_daily <- tc_daily[
    ,
    .(
      tc_storm_or_hurricane = as.integer(any(tc_storm_or_hurricane == 1, na.rm = TRUE)),
      tc_hurricane = as.integer(any(tc_hurricane == 1, na.rm = TRUE))
    ),
    by = .(join_id, date)
  ]
}

cat("TC daily rows:", format(nrow(tc_daily), big.mark = ","), "\n")

# ------------------------------------------------------------
# 6) WILDFIRE BURN DAILY
# ------------------------------------------------------------
if (!file.exists(wfbz_path)) {

  warning("Wildfire burn file not found. Creating zero burn exposure.")

  burn_daily <- data.table(
    join_id = character(),
    date = as.Date(character()),
    wildfire_burn_any = integer()
  )

} else {

  wfbz <- st_read(wfbz_path, quiet = TRUE)
  names(wfbz) <- tolower(names(wfbz))
  wfbz <- fix_geom(wfbz)

  # CHANGED: name the date columns explicitly. The Rmd guessed them with regular
  # expressions, which picked these same two columns from the 2000-2025 release.
  ign_col <- "wildfire_ignition_date"     # earliest recorded ignition date
  con_col <- "wildfire_containment_date"  # earliest recorded containment date
  if (!all(c(ign_col, con_col) %in% names(wfbz))) ign_col <- NA_character_  # CHANGED: falls through to the existing check below

  if (is.na(ign_col) || is.na(con_col)) {
    stop(
      "Could not identify wildfire start/end columns. Available columns:\n",
      paste(names(wfbz), collapse = ", ")
    )
  }

  wfbz[[ign_col]] <- as.Date(wfbz[[ign_col]])
  wfbz[[con_col]] <- as.Date(wfbz[[con_col]])

  wfbz[[ign_col]][is.na(wfbz[[ign_col]])] <- wfbz[[con_col]][is.na(wfbz[[ign_col]])]
  wfbz[[con_col]][is.na(wfbz[[con_col]])] <- wfbz[[ign_col]][is.na(wfbz[[con_col]])]

  wfbz <- wfbz[
    !is.na(wfbz[[ign_col]]) &
      !is.na(wfbz[[con_col]]) &
      wfbz[[con_col]] >= wfbz[[ign_col]] &
      wfbz[[con_col]] >= date_start &
      wfbz[[ign_col]] <= date_end,
  ]

  if (nrow(wfbz) == 0) {

    burn_daily <- data.table(
      join_id = character(),
      date = as.Date(character()),
      wildfire_burn_any = integer()
    )

  } else {

    districts_burn <- districts_panel %>%
      dplyr::select(join_id, year, geometry) %>%
      group_by(join_id) %>%
      slice_max(order_by = year, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      st_transform(5070) %>%
      fix_geom()

    wfbz_aea <- wfbz %>%
      st_transform(5070) %>%
      fix_geom()

    hits <- suppressWarnings(st_intersects(districts_burn, wfbz_aea))

    burn_pairs <- rbindlist(lapply(seq_along(hits), function(i) {
      if (length(hits[[i]]) == 0) return(NULL)

      data.table(
        join_id = districts_burn$join_id[i],
        fire_row = hits[[i]]
      )
    }), fill = TRUE)

    if (is.null(burn_pairs) || nrow(burn_pairs) == 0) {

      burn_daily <- data.table(
        join_id = character(),
        date = as.Date(character()),
        wildfire_burn_any = integer()
      )

    } else {

      fire_dates <- data.table(
        fire_row = seq_len(nrow(wfbz_aea)),
        fire_start = as.Date(wfbz_aea[[ign_col]]),
        fire_end = as.Date(wfbz_aea[[con_col]])
      )

      burn_pairs <- merge(burn_pairs, fire_dates, by = "fire_row", all.x = TRUE)

      burn_pairs <- burn_pairs[
        !is.na(fire_start) &
          !is.na(fire_end) &
          fire_end >= date_start &
          fire_start <= date_end
      ]

      burn_daily <- rbindlist(lapply(seq_len(nrow(burn_pairs)), function(i) {
        rr <- burn_pairs[i]

        data.table(
          join_id = rr$join_id,
          date = seq(
            max(rr$fire_start, date_start),
            min(rr$fire_end, date_end),
            by = "day"
          ),
          wildfire_burn_any = 1L
        )
      }), fill = TRUE)

      burn_daily <- unique(burn_daily, by = c("join_id", "date"))
    }
  }
}

fwrite(burn_daily, out_burn_csv)

cat("Burn daily rows:", format(nrow(burn_daily), big.mark = ","), "\n")

# ------------------------------------------------------------
# 7) MERGE DAILY HAZARDS
# ------------------------------------------------------------
daily <- merge(district_day, heat_daily, by = c("join_id", "date"), all.x = TRUE)
daily <- merge(daily, smoke_daily, by = c("join_id", "date"), all.x = TRUE)
daily <- merge(daily, ozone_daily, by = c("join_id", "date"), all.x = TRUE)
daily <- merge(daily, tc_daily, by = c("join_id", "date"), all.x = TRUE)
daily <- merge(daily, burn_daily, by = c("join_id", "date"), all.x = TRUE)

hazard_flags <- c(
  "heat_eh_paper",
  "smoke_gt0",
  "smoke_gt5",
  "ozone_ge140_ugm3",
  "tc_storm_or_hurricane",
  "tc_hurricane",
  "wildfire_burn_any"
)

for (cc in hazard_flags) {
  if (!(cc %in% names(daily))) {
    daily[, (cc) := 0L]
  }

  daily[is.na(get(cc)), (cc) := 0L]
  daily[, (cc) := as.integer(get(cc))]
}

# ------------------------------------------------------------
# 8) CREATE DAILY CO-EXPOSURES
# ------------------------------------------------------------
primary_hazards <- c(
  "heat_eh_paper",
  "smoke_gt0",
  "ozone_ge140_ugm3",
  "tc_storm_or_hurricane",
  "wildfire_burn_any"
)

supplementary_hazards <- c(
  "heat_eh_paper",
  "smoke_gt5",
  "ozone_ge140_ugm3",
  "tc_hurricane",
  "wildfire_burn_any"
)

daily <- add_combo_set(daily, primary_hazards, "primary")
daily <- add_combo_set(daily, supplementary_hazards, "supplementary")

daily[, any_primary_hazard := as.integer(
  heat_eh_paper == 1L |
    smoke_gt0 == 1L |
    ozone_ge140_ugm3 == 1L |
    tc_storm_or_hurricane == 1L |
    wildfire_burn_any == 1L
)]

daily[, any_supplementary_hazard := as.integer(
  heat_eh_paper == 1L |
    smoke_gt5 == 1L |
    ozone_ge140_ugm3 == 1L |
    tc_hurricane == 1L |
    wildfire_burn_any == 1L
)]

daily[, total_hazard_days_main := any_primary_hazard]

# ------------------------------------------------------------
# 9) AGGREGATE TO DISTRICT-YEAR
# ------------------------------------------------------------
id_cols <- c(
  "district_uid",
  "year",
  "join_id",
  "district_id",
  "district_name",
  "state_fips",
  "district_type",
  "est_population_total",
  "est_population_5_17",
  "est_population_5_17_poverty",
  "est_population_5_17_poverty_pct",
  "est_population_5_17_pct"
)

flag_cols <- names(daily)[
  names(daily) %in% c(
    hazard_flags,
    "any_primary_hazard",
    "any_supplementary_hazard",
    "total_hazard_days_main"
  ) |
    grepl("^primary_", names(daily)) |
    grepl("^supplementary_", names(daily))
]

district_year_hazard_coexposure <- daily[
  ,
  lapply(.SD, function(x) sum(x == 1L, na.rm = TRUE)),
  by = id_cols,
  .SDcols = flag_cols
]

# Rename simple hazard day counts
rename_map <- c(
  heat_eh_paper = "days_heat_eh_paper",
  smoke_gt0 = "days_smoke_gt0",
  smoke_gt5 = "days_smoke_gt5",
  ozone_ge140_ugm3 = "days_ozone_ge140_ugm3",
  tc_storm_or_hurricane = "days_tc_storm_or_hurricane",
  tc_hurricane = "days_tc_hurricane",
  wildfire_burn_any = "days_wildfire_burn_any",
  any_primary_hazard = "days_any_primary_hazard",
  any_supplementary_hazard = "days_any_supplementary_hazard",
  total_hazard_days_main = "total_hazard_days_main"
)

for (old in names(rename_map)) {
  if (old %in% names(district_year_hazard_coexposure)) {
    setnames(district_year_hazard_coexposure, old, rename_map[[old]])
  }
}

# Keep original daily ozone MDA8 annual summaries too.
# Annual exceedance days are already stored as days_ozone_ge140_ugm3 above
# because ozone_ge140_ugm3 is included in hazard_flags and summed in Step 9.
ozone_annual_from_daily <- daily[
  ,
  .(
    mean_ozone_ugm3 = mean(mean_ozone_ugm3, na.rm = TRUE),
    mean_ozone = mean(mean_ozone, na.rm = TRUE),
    max_daily_mean_ozone_ugm3 = max(mean_ozone_ugm3, na.rm = TRUE),
    max_daily_mean_ozone = max(mean_ozone, na.rm = TRUE),
    n_obs_ozone = sum(!is.na(mean_ozone_ugm3)),
    n_days_ozone_ge140_ugm3_check = sum(ozone_ge140_ugm3 == 1L, na.rm = TRUE)
  ),
  by = .(district_uid, year, join_id)
]

ozone_annual_from_daily[!is.finite(mean_ozone_ugm3), mean_ozone_ugm3 := NA_real_]
ozone_annual_from_daily[!is.finite(mean_ozone), mean_ozone := NA_real_]
ozone_annual_from_daily[!is.finite(max_daily_mean_ozone_ugm3), max_daily_mean_ozone_ugm3 := NA_real_]
ozone_annual_from_daily[!is.finite(max_daily_mean_ozone), max_daily_mean_ozone := NA_real_]

district_year_hazard_coexposure <- merge(
  district_year_hazard_coexposure,
  ozone_annual_from_daily,
  by = c("district_uid", "year", "join_id"),
  all.x = TRUE
)

# ------------------------------------------------------------
# 10) DIAGNOSTICS
# ------------------------------------------------------------
diag_year <- district_year_hazard_coexposure[
  ,
  .(
    n_districts = .N,
    mean_days_heat = mean(days_heat_eh_paper, na.rm = TRUE),
    mean_days_smoke_gt0 = mean(days_smoke_gt0, na.rm = TRUE),
    mean_days_smoke_gt5 = mean(days_smoke_gt5, na.rm = TRUE),
    mean_days_ozone_ge140_ugm3 = mean(days_ozone_ge140_ugm3, na.rm = TRUE),
    mean_days_tc = mean(days_tc_storm_or_hurricane, na.rm = TRUE),
    mean_days_hurricane = mean(days_tc_hurricane, na.rm = TRUE),
    mean_days_burn = mean(days_wildfire_burn_any, na.rm = TRUE),
    mean_days_atleast_2 = mean(primary_atleast_2_hazards, na.rm = TRUE),
    mean_days_atleast_3 = mean(primary_atleast_3_hazards, na.rm = TRUE),
    mean_total_hazard_days_main = mean(total_hazard_days_main, na.rm = TRUE)
  ),
  by = year
][order(year)]

cat("\nDistrict-year diagnostics:\n")
print(diag_year)

# ------------------------------------------------------------
# 11) SAVE OUTPUTS
# ------------------------------------------------------------
write_fst(daily, out_daily_fst)
fwrite(daily, out_daily_csv)

write_fst(district_year_hazard_coexposure, out_year_fst)
fwrite(district_year_hazard_coexposure, out_year_csv)
fwrite(diag_year, out_diag_csv)

if (exists("ozone_daily_diag")) {
  fwrite(
    ozone_daily_diag,
    file.path(coexp_dir, "district_ozone_daily_exceedance_diagnostics.csv")
  )
}

save(
  daily,
  district_year_hazard_coexposure,
  diag_year,
  file = out_year_rdata
)

# Optional 2023 geometry with latest annual hazards attached
geom_2023 <- districts_panel %>%
  filter(year == 2023) %>%
  group_by(join_id) %>%
  slice(1) %>%
  ungroup()

geom_2023 <- merge(
  geom_2023,
  as.data.frame(district_year_hazard_coexposure[year == 2023]),
  by = c("district_uid", "year", "join_id", "district_id", "district_name", "state_fips"),
  all.x = TRUE
)

if (file.exists(out_geom_gpkg)) {
  file.remove(out_geom_gpkg)
}

st_write(
  geom_2023,
  out_geom_gpkg,
  layer = "district_2023_hazards",
  append = FALSE,
  quiet = TRUE
)

cat("\nDONE.\n")
cat("Saved daily FST: ", out_daily_fst, "\n", sep = "")
cat("Saved daily CSV: ", out_daily_csv, "\n", sep = "")
cat("Saved annual FST: ", out_year_fst, "\n", sep = "")
cat("Saved annual CSV: ", out_year_csv, "\n", sep = "")
cat("Saved annual RData: ", out_year_rdata, "\n", sep = "")
cat("Saved diagnostics CSV: ", out_diag_csv, "\n", sep = "")
cat("Saved burn daily CSV: ", out_burn_csv, "\n", sep = "")
cat("Saved 2023 geometry GPKG: ", out_geom_gpkg, "\n", sep = "")

print(district_year_hazard_coexposure[1:min(10, .N)])



# ---------------------------------------------------------------
# #Evalauting spatial context (states + territories)  (Rmd lines 4994-5258)
# ---------------------------------------------------------------

# ============================================================
# RIGOROUS AK / HI / TERRITORY / CONUS HAZARD COVERAGE CHECK
# Run after co-exposure + urban_density chunks
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
})

base_dir <- DERIVED_DIR  # CHANGED: path from R/00_config.R
coexp_dir <- file.path(base_dir, "coexposure_outputs")

in_fst <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023_urban_density.fst")
in_csv <- file.path(coexp_dir, "district_year_hazard_combo_counts_2010_2023_urban_density.csv")

out_dir <- file.path(coexp_dir, "rigorous_state_territory_coverage_check")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

std_join_id <- function(x) {
  x <- gsub("[^0-9]", "", as.character(x))
  x[x == ""] <- NA_character_
  out <- rep(NA_character_, length(x))
  keep <- !is.na(x)
  out[keep] <- sprintf("%07d", as.integer(x[keep]))
  out
}

state_from_join_id <- function(join_id) {
  lookup <- c(
    "01"="AL","02"="AK","04"="AZ","05"="AR","06"="CA","08"="CO",
    "09"="CT","10"="DE","11"="DC","12"="FL","13"="GA","15"="HI",
    "16"="ID","17"="IL","18"="IN","19"="IA","20"="KS","21"="KY",
    "22"="LA","23"="ME","24"="MD","25"="MA","26"="MI","27"="MN",
    "28"="MS","29"="MO","30"="MT","31"="NE","32"="NV","33"="NH",
    "34"="NJ","35"="NM","36"="NY","37"="NC","38"="ND","39"="OH",
    "40"="OK","41"="OR","42"="PA","44"="RI","45"="SC","46"="SD",
    "47"="TN","48"="TX","49"="UT","50"="VT","51"="VA","53"="WA",
    "54"="WV","55"="WI","56"="WY","60"="AS","66"="GU","69"="MP",
    "72"="PR","78"="VI"
  )
  unname(lookup[substr(std_join_id(join_id), 1, 2)])
}

safe_num <- function(x) {
  out <- suppressWarnings(as.numeric(x))
  out[!is.finite(out)] <- NA_real_
  out
}

if (file.exists(in_fst)) {
  dt <- as.data.table(read_fst(in_fst))
  input_used <- in_fst
} else if (file.exists(in_csv)) {
  dt <- fread(in_csv)
  input_used <- in_csv
} else {
  stop("Could not find urban_density final hazard panel.")
}

setnames(dt, names(dt), tolower(names(dt)))

dt[, join_id := std_join_id(join_id)]
dt[, year := as.integer(year)]
dt[, state_fips := substr(join_id, 1, 2)]
dt[, state := state_from_join_id(join_id)]

hazard_vars <- c(
  heat = "days_heat_eh_paper",
  wildfire_smoke = "days_smoke_gt0",
  ozone = "days_ozone_ge140_ugm3",
  tropical_cyclone = "days_tc_storm_or_hurricane",
  wildfire_burn = "days_wildfire_burn_any"
)

missing_hazard_vars <- setdiff(hazard_vars, names(dt))
if (length(missing_hazard_vars) > 0) {
  stop("Missing hazard variables: ", paste(missing_hazard_vars, collapse = ", "))
}

for (v in hazard_vars) dt[, (v) := safe_num(get(v))]

# ------------------------------------------------------------
# 1) Final-panel coverage and observed exposure
# ------------------------------------------------------------

state_panel_coverage <- dt[
  ,
  .(
    n_district_years = .N,
    n_districts = uniqueN(join_id),
    year_min = min(year, na.rm = TRUE),
    year_max = max(year, na.rm = TRUE),

    heat_nonmissing = sum(!is.na(days_heat_eh_paper)),
    smoke_nonmissing = sum(!is.na(days_smoke_gt0)),
    ozone_nonmissing = sum(!is.na(days_ozone_ge140_ugm3)),
    tc_nonmissing = sum(!is.na(days_tc_storm_or_hurricane)),
    burn_nonmissing = sum(!is.na(days_wildfire_burn_any)),

    heat_positive_district_years = sum(days_heat_eh_paper > 0, na.rm = TRUE),
    smoke_positive_district_years = sum(days_smoke_gt0 > 0, na.rm = TRUE),
    ozone_positive_district_years = sum(days_ozone_ge140_ugm3 > 0, na.rm = TRUE),
    tc_positive_district_years = sum(days_tc_storm_or_hurricane > 0, na.rm = TRUE),
    burn_positive_district_years = sum(days_wildfire_burn_any > 0, na.rm = TRUE),

    total_days_heat = sum(days_heat_eh_paper, na.rm = TRUE),
    total_days_smoke = sum(days_smoke_gt0, na.rm = TRUE),
    total_days_ozone = sum(days_ozone_ge140_ugm3, na.rm = TRUE),
    total_days_tc = sum(days_tc_storm_or_hurricane, na.rm = TRUE),
    total_days_burn = sum(days_wildfire_burn_any, na.rm = TRUE)
  ),
  by = .(state_fips, state)
][order(state)]

state_panel_coverage[
  ,
  `:=`(
    final_panel_all5_nonmissing =
      heat_nonmissing == n_district_years &
      smoke_nonmissing == n_district_years &
      ozone_nonmissing == n_district_years &
      tc_nonmissing == n_district_years &
      burn_nonmissing == n_district_years,

    observed_all5_somewhere =
      heat_positive_district_years > 0 &
      smoke_positive_district_years > 0 &
      ozone_positive_district_years > 0 &
      tc_positive_district_years > 0 &
      burn_positive_district_years > 0
  )
]

# ------------------------------------------------------------
# 2) CONUS / AK / HI / territory status
# ------------------------------------------------------------

conus_fips <- c(
  "01","04","05","06","08","09","10","11","12","13","16","17","18","19",
  "20","21","22","23","24","25","26","27","28","29","30","31","32","33",
  "34","35","36","37","38","39","40","41","42","44","45","46","47","48",
  "49","50","51","53","54","55","56"
)

state_panel_coverage[
  ,
  geography_group := fifelse(
    state_fips %in% conus_fips, "CONUS_or_DC",
    fifelse(state_fips == "02", "Alaska",
    fifelse(state_fips == "15", "Hawaii",
    fifelse(state_fips %in% c("60","66","69","72","78"), "Territory", "Other")))
  )
]

conus_check <- data.table(
  item = c(
    "n_conus_plus_dc_expected",
    "n_conus_plus_dc_present",
    "missing_conus_plus_dc",
    "alaska_present",
    "hawaii_present",
    "territories_present"
  ),
  value = c(
    length(conus_fips),
    state_panel_coverage[state_fips %in% conus_fips, uniqueN(state_fips)],
    paste(setdiff(conus_fips, state_panel_coverage$state_fips), collapse = ", "),
    "02" %in% state_panel_coverage$state_fips,
    "15" %in% state_panel_coverage$state_fips,
    paste(state_panel_coverage[geography_group == "Territory", state], collapse = ", ")
  )
)

# ------------------------------------------------------------
# 3) Source-native flags based on your pipeline
# ------------------------------------------------------------
# Important:
# Your TC standalone chunk set exclude_nonconus <- TRUE.
# Therefore AK, HI, and PR may have final-panel zeros after merge,
# but they were not natively processed by StormR in that chunk.

state_panel_coverage[
  ,
  `:=`(
    heat_source_native_likely = TRUE,
    smoke_source_native_likely = TRUE,
    ozone_source_native_likely = TRUE,
    burn_source_native_likely = TRUE,
    tc_source_native_likely = !(state_fips %in% c("02", "15", "72", "60", "66", "69", "78"))
  )
]

state_panel_coverage[
  ,
  all5_source_native_likely :=
    heat_source_native_likely &
    smoke_source_native_likely &
    ozone_source_native_likely &
    burn_source_native_likely &
    tc_source_native_likely
]

# ------------------------------------------------------------
# 4) AK / HI / territories detail table
# ------------------------------------------------------------

ak_hi_territory_detail <- state_panel_coverage[
  state_fips %in% c("02", "15", "60", "66", "69", "72", "78")
][order(state)]

# ------------------------------------------------------------
# 5) Save and print
# ------------------------------------------------------------

fwrite(state_panel_coverage, file.path(out_dir, "state_panel_coverage_rigorous.csv"))
fwrite(conus_check, file.path(out_dir, "conus_ak_hi_territory_check.csv"))
fwrite(ak_hi_territory_detail, file.path(out_dir, "ak_hi_territory_detail.csv"))

cat("\n============================================================\n")
cat("RIGOROUS STATE / TERRITORY COVERAGE CHECK\n")
cat("============================================================\n")
cat("Input used: ", input_used, "\n", sep = "")

cat("\nCONUS / AK / HI / TERRITORY CHECK:\n")
print(conus_check)

cat("\nAK / HI / TERRITORY DETAIL:\n")
print(ak_hi_territory_detail)

cat("\nStates with all five final-panel hazard variables nonmissing:\n")
print(
  state_panel_coverage[
    final_panel_all5_nonmissing == TRUE,
    .(state_fips, state, geography_group, n_districts, year_min, year_max)
  ][order(state)]
)

cat("\nStates with observed exposure to all five hazards somewhere:\n")
print(
  state_panel_coverage[
    observed_all5_somewhere == TRUE,
    .(
      state_fips,
      state,
      n_districts,
      total_days_heat,
      total_days_smoke,
      total_days_ozone,
      total_days_tc,
      total_days_burn
    )
  ][order(state)]
)

cat("\nIMPORTANT TC NOTE:\n")
cat("Your Tropical Cyclone StormR chunk used exclude_nonconus <- TRUE.\n")
cat("So AK, HI, PR, and other territories may have final-panel TC zeros after merging,\n")
cat("but they were not natively processed for TC exposure in that StormR chunk.\n")

cat("\nSaved outputs to:\n")
cat(out_dir, "\n")
cat("============================================================\n")

# ---------------------------------------------------------------
# #Creating district-year dataset  (Rmd lines 5261-5937)
# ---------------------------------------------------------------

# ============================================================
# AGGREGATE DISTRICT-DAY HAZARD PANEL TO DISTRICT-YEAR
# WITH PRIMARY + SUPPLEMENTARY CO-EXPOSURE COMBINATIONS
#
# FIXED:
# - Includes ozone_ge140_ugm3
# - Prevents repeated i.* duplicate metadata columns
# - Uses clean merge() joins by district_uid/year/join_id
# - Pairwise and higher-order named combinations count days when the selected
#   hazards are present, even if additional hazards are also present.
#   Exact-k and at-least-k summary columns are still generated separately.
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(fst)
  library(lubridate)
})

gc()

# ------------------------------------------------------------
# PATHS
# ------------------------------------------------------------
in_dir <- file.path(DERIVED_DIR, "coexposure_outputs")  # CHANGED: path from R/00_config.R

in_fst <- file.path(
  in_dir,
  "district_day_2010_2023_hazards_coexposures.fst"
)

in_csv <- file.path(
  in_dir,
  "district_day_2010_2023_hazards_coexposures.csv"
)

out_rdata <- file.path(
  in_dir,
  "district_year_hazard_combo_counts_2010_2023.RData"
)

out_csv <- file.path(
  in_dir,
  "district_year_hazard_combo_counts_2010_2023.csv"
)

out_fst <- file.path(
  in_dir,
  "district_year_hazard_combo_counts_2010_2023.fst"
)

out_diag <- file.path(
  in_dir,
  "district_year_hazard_combo_counts_2010_2023_diagnostics.csv"
)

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

make_combo_name <- function(prefix, vars) {
  paste0(prefix, "_", paste(vars, collapse = "__AND__"))
}

make_exact_name <- function(prefix, k) {
  paste0(prefix, "_days_exactly_", k, "_hazards")
}

make_atleast_name <- function(prefix, k) {
  paste0(prefix, "_days_atleast_", k, "_hazards")
}

clean_merge <- function(x, y, key_cols) {
  y_extra <- setdiff(names(y), c(key_cols, setdiff(names(y), key_cols)))

  merge(
    x,
    y,
    by = key_cols,
    all.x = TRUE,
    sort = FALSE
  )
}

drop_duplicate_i_cols <- function(dt) {
  bad_cols <- grep("^i\\.", names(dt), value = TRUE)

  if (length(bad_cols) > 0) {
    dt[, (bad_cols) := NULL]
  }

  dt
}

# ------------------------------------------------------------
# 1) LOAD DAILY PANEL
# ------------------------------------------------------------
if (file.exists(in_fst)) {

  avail_cols <- names(read_fst(in_fst, from = 1, to = 1))

  needed_vars <- c(
    "district_uid",
    "join_id",
    "district_id",
    "district_name",
    "state_fips",
    "district_type",
    "est_population_total",
    "est_population_5_17",
    "est_population_5_17_poverty",
    "est_population_5_17_poverty_pct",
    "est_population_5_17_pct",
    "date",
    "year",
    "heat_eh_paper",
    "smoke_gt0",
    "smoke_gt5",
    "ozone_ge140_ugm3",
    "tc_storm_or_hurricane",
    "tc_hurricane",
    "wildfire_burn_any"
  )

  read_cols <- intersect(needed_vars, avail_cols)

  district_day <- as.data.table(
    read_fst(in_fst, columns = read_cols)
  )

} else if (file.exists(in_csv)) {

  message("FST not found. Reading CSV instead: ", in_csv)

  district_day <- fread(in_csv)

} else {

  stop(
    "Could not find daily coexposure input.\n",
    "Missing both:\n",
    in_fst, "\n",
    in_csv
  )
}

district_day <- drop_duplicate_i_cols(district_day)

if (!("join_id" %in% names(district_day))) {
  stop("join_id missing in input daily panel.")
}

if (!("date" %in% names(district_day)) && !("year" %in% names(district_day))) {
  stop("Need date or year in input daily panel.")
}

district_day[, join_id := std_join_id(join_id)]

if ("district_uid" %in% names(district_day)) {
  district_day[, district_uid := as.character(district_uid)]
} else {
  if (!("year" %in% names(district_day))) {
    district_day[, year := lubridate::year(as.Date(date))]
  }
  district_day[, district_uid := paste0(year, "_", join_id)]
}

if ("date" %in% names(district_day)) {
  district_day[, date := as.Date(date)]
}

if (!("year" %in% names(district_day))) {
  district_day[, year := lubridate::year(date)]
} else {
  district_day[, year := as.integer(year)]
}

hazard_vars_all <- intersect(
  c(
    "heat_eh_paper",
    "smoke_gt0",
    "smoke_gt5",
    "ozone_ge140_ugm3",
    "tc_storm_or_hurricane",
    "tc_hurricane",
    "wildfire_burn_any"
  ),
  names(district_day)
)

for (v in hazard_vars_all) {
  district_day[, (v) := as.integer(as.numeric(get(v)) > 0)]
  district_day[is.na(get(v)), (v) := 0L]
}

cat("Loaded daily panel.\n")
cat("Rows:", format(nrow(district_day), big.mark = ","), "\n")
cat("Districts:", uniqueN(district_day$join_id), "\n")
cat("Years:", paste(range(district_day$year, na.rm = TRUE), collapse = " - "), "\n")
cat("Hazard vars available:\n")
print(hazard_vars_all)

gc()

# ------------------------------------------------------------
# 2) DEFINE PRIMARY + SUPPLEMENTARY HAZARD SETS
# ------------------------------------------------------------
primary_vars <- c(
  "heat_eh_paper",
  "smoke_gt0",
  "ozone_ge140_ugm3",
  "tc_storm_or_hurricane",
  "wildfire_burn_any"
)

supp_vars <- c(
  "heat_eh_paper",
  "smoke_gt5",
  "ozone_ge140_ugm3",
  "tc_hurricane",
  "wildfire_burn_any"
)

primary_vars <- intersect(primary_vars, names(district_day))
supp_vars <- intersect(supp_vars, names(district_day))

if (length(primary_vars) < 2) {
  stop("Primary hazard set has fewer than 2 available variables.")
}

if (length(supp_vars) < 2) {
  stop("Supplementary hazard set has fewer than 2 available variables.")
}

cat("\nPrimary hazard set:\n")
print(primary_vars)

cat("\nSupplementary hazard set:\n")
print(supp_vars)

# ------------------------------------------------------------
# 3) START DISTRICT-YEAR PANEL
# ------------------------------------------------------------
id_cols <- intersect(
  c(
    "district_uid",
    "year",
    "join_id",
    "district_id",
    "district_name",
    "state_fips",
    "district_type",
    "est_population_total",
    "est_population_5_17",
    "est_population_5_17_poverty",
    "est_population_5_17_poverty_pct",
    "est_population_5_17_pct"
  ),
  names(district_day)
)

key_cols <- c("district_uid", "year", "join_id")

district_year <- district_day[
  ,
  .(n_days_observed = .N),
  by = id_cols
]

district_year <- drop_duplicate_i_cols(district_year)

# ------------------------------------------------------------
# 4) INDIVIDUAL HAZARD DAY COUNTS
# ------------------------------------------------------------
indiv_dt <- district_day[
  ,
  lapply(.SD, sum, na.rm = TRUE),
  by = key_cols,
  .SDcols = hazard_vars_all
]

setnames(
  indiv_dt,
  old = hazard_vars_all,
  new = paste0("days_", hazard_vars_all)
)

district_year <- merge(
  district_year,
  indiv_dt,
  by = key_cols,
  all.x = TRUE,
  sort = FALSE
)

district_year <- drop_duplicate_i_cols(district_year)

rm(indiv_dt)
gc()

# ------------------------------------------------------------
# 5) FUNCTION TO ADD COMBINATION COUNTS
# ------------------------------------------------------------
add_combo_set <- function(dt_daily, dt_year, vars_use, prefix, key_cols) {

  count_col <- paste0(prefix, "_hazard_count")

  dt_daily[
    ,
    (count_col) := rowSums(.SD, na.rm = TRUE),
    .SDcols = vars_use
  ]

  # Exact-k counts
  for (k in 0:length(vars_use)) {
    nm <- make_exact_name(prefix, k)

    exact_dt <- dt_daily[
      ,
      .(tmp = sum(get(count_col) == k, na.rm = TRUE)),
      by = key_cols
    ]

    setnames(exact_dt, "tmp", nm)

    dt_year <- merge(
      dt_year,
      exact_dt,
      by = key_cols,
      all.x = TRUE,
      sort = FALSE
    )

    dt_year <- drop_duplicate_i_cols(dt_year)

    rm(exact_dt)
    gc()
  }

  # At-least-k counts
  for (k in 2:length(vars_use)) {
    nm <- make_atleast_name(prefix, k)

    atleast_dt <- dt_daily[
      ,
      .(tmp = sum(get(count_col) >= k, na.rm = TRUE)),
      by = key_cols
    ]

    setnames(atleast_dt, "tmp", nm)

    dt_year <- merge(
      dt_year,
      atleast_dt,
      by = key_cols,
      all.x = TRUE,
      sort = FALSE
    )

    dt_year <- drop_duplicate_i_cols(dt_year)

    rm(atleast_dt)
    gc()
  }

  # All possible combinations size 2..length(vars_use)
  for (k in 2:length(vars_use)) {

    combo_list <- combn(vars_use, k, simplify = FALSE)

    cat(
      "\nBuilding",
      prefix,
      k,
      "-hazard combinations:",
      length(combo_list),
      "columns\n"
    )

    for (vars_i in combo_list) {

      combo_name <- make_combo_name(prefix, vars_i)

      # Named combinations are NOT mutually exclusive.
      # They count days when all selected hazards are present, even if
      # additional hazards also occur on the same day.
      #
      # Example:
      #   A day with Heat + Smoke + Ozone counts toward:
      #     Heat + Smoke
      #     Heat + Ozone
      #     Smoke + Ozone
      #     Heat + Smoke + Ozone
      #
      # Exact-k burden is already captured separately by:
      #   prefix_days_exactly_k_hazards
      dt_daily[
        ,
        combo_tmp := as.integer(
          rowSums(.SD == 1L, na.rm = TRUE) >= length(vars_i)
        ),
        .SDcols = vars_i
      ]

      combo_dt <- dt_daily[
        ,
        .(tmp = sum(combo_tmp, na.rm = TRUE)),
        by = key_cols
      ]

      setnames(combo_dt, "tmp", combo_name)

      dt_year <- merge(
        dt_year,
        combo_dt,
        by = key_cols,
        all.x = TRUE,
        sort = FALSE
      )

      dt_year <- drop_duplicate_i_cols(dt_year)

      dt_daily[, combo_tmp := NULL]

      rm(combo_dt)
      gc()
    }
  }

  dt_daily[, (count_col) := NULL]

  list(
    dt_daily = dt_daily,
    dt_year = dt_year
  )
}

# ------------------------------------------------------------
# 6) PRIMARY COMBINATIONS
# ------------------------------------------------------------
res_primary <- add_combo_set(
  dt_daily = district_day,
  dt_year = district_year,
  vars_use = primary_vars,
  prefix = "primary",
  key_cols = key_cols
)

district_day <- res_primary$dt_daily
district_year <- res_primary$dt_year

rm(res_primary)
gc()

# ------------------------------------------------------------
# 7) SUPPLEMENTARY COMBINATIONS
# ------------------------------------------------------------
res_supp <- add_combo_set(
  dt_daily = district_day,
  dt_year = district_year,
  vars_use = supp_vars,
  prefix = "supp",
  key_cols = key_cols
)

district_day <- res_supp$dt_daily
district_year <- res_supp$dt_year

rm(res_supp)
gc()

# ------------------------------------------------------------
# 8) FILL COUNT NAS WITH ZERO
# ------------------------------------------------------------
count_cols <- setdiff(
  names(district_year),
  id_cols
)

for (cc in count_cols) {
  if (is.numeric(district_year[[cc]]) || is.integer(district_year[[cc]])) {
    set(
      district_year,
      which(is.na(district_year[[cc]])),
      cc,
      0
    )
  }
}

# ------------------------------------------------------------
# 9) ORDER COLUMNS
# ------------------------------------------------------------
base_cols <- intersect(
  c(
    "district_uid",
    "year",
    "join_id",
    "district_id",
    "district_name",
    "state_fips",
    "district_type",
    "est_population_total",
    "est_population_5_17",
    "est_population_5_17_poverty",
    "est_population_5_17_poverty_pct",
    "est_population_5_17_pct",
    "n_days_observed"
  ),
  names(district_year)
)

indiv_cols <- intersect(
  paste0("days_", hazard_vars_all),
  names(district_year)
)

primary_cols <- grep("^primary_", names(district_year), value = TRUE)
supp_cols <- grep("^supp_", names(district_year), value = TRUE)

setcolorder(
  district_year,
  c(
    base_cols,
    sort(indiv_cols),
    sort(primary_cols),
    sort(supp_cols)
  )
)

# ------------------------------------------------------------
# 10) DIAGNOSTICS
# ------------------------------------------------------------
dup_i_cols <- grep("^i\\.", names(district_year), value = TRUE)

if (length(dup_i_cols) > 0) {
  stop(
    "Duplicate i.* columns still present: ",
    paste(dup_i_cols[1:min(10, length(dup_i_cols))], collapse = ", ")
  )
}

diag_overall <- data.table(
  metric = c(
    "n_rows",
    "n_districts",
    "n_years",
    "n_individual_hazard_cols",
    "n_primary_combo_related_cols",
    "n_supp_combo_related_cols",
    "n_duplicate_i_cols",
    "named_combo_definition"
  ),
  value = as.character(c(
    nrow(district_year),
    uniqueN(district_year$join_id),
    uniqueN(district_year$year),
    length(indiv_cols),
    length(primary_cols),
    length(supp_cols),
    length(dup_i_cols),
    "selected hazards present; combinations are not mutually exclusive; exact-k columns are separate"
  ))
)

diag_year <- district_year[
  ,
  .(
    n_rows = as.integer(.N),
    n_districts = as.integer(uniqueN(join_id)),
    mean_days_observed = as.numeric(mean(as.numeric(n_days_observed), na.rm = TRUE)),
    median_days_observed = as.numeric(median(as.numeric(n_days_observed), na.rm = TRUE))
  ),
  by = year
][order(year)]

diag_hazard_means <- district_year[
  ,
  lapply(.SD, function(x) as.numeric(mean(as.numeric(x), na.rm = TRUE))),
  .SDcols = indiv_cols
]

diag_hazard_means <- melt(
  cbind(
    data.table(stat = "mean_days_per_district_year"),
    diag_hazard_means
  ),
  id.vars = "stat",
  variable.name = "hazard",
  value.name = "value"
)

# Sanity diagnostics for non-mutually-exclusive named combinations.
# Pairwise named combinations can exceed exact-2 counts because they include
# days with 3+ simultaneous hazards. This is expected and desired.
combo_sanity <- data.table(
  metric = c(
    "primary_exact2_total",
    "primary_atleast2_total",
    "primary_atleast3_total",
    "supp_exact2_total",
    "supp_atleast2_total",
    "supp_atleast3_total"
  ),
  value = c(
    if ("primary_days_exactly_2_hazards" %in% names(district_year)) sum(district_year$primary_days_exactly_2_hazards, na.rm = TRUE) else NA_real_,
    if ("primary_days_atleast_2_hazards" %in% names(district_year)) sum(district_year$primary_days_atleast_2_hazards, na.rm = TRUE) else NA_real_,
    if ("primary_days_atleast_3_hazards" %in% names(district_year)) sum(district_year$primary_days_atleast_3_hazards, na.rm = TRUE) else NA_real_,
    if ("supp_days_exactly_2_hazards" %in% names(district_year)) sum(district_year$supp_days_exactly_2_hazards, na.rm = TRUE) else NA_real_,
    if ("supp_days_atleast_2_hazards" %in% names(district_year)) sum(district_year$supp_days_atleast_2_hazards, na.rm = TRUE) else NA_real_,
    if ("supp_days_atleast_3_hazards" %in% names(district_year)) sum(district_year$supp_days_atleast_3_hazards, na.rm = TRUE) else NA_real_
  )
)


fwrite(diag_overall, out_diag)
fwrite(diag_year, sub("\\.csv$", "_by_year.csv", out_diag))
fwrite(diag_hazard_means, sub("\\.csv$", "_hazard_means.csv", out_diag))
fwrite(combo_sanity, sub("\\.csv$", "_combo_sanity.csv", out_diag))

# ------------------------------------------------------------
# 11) SAVE
# ------------------------------------------------------------
save(
  district_year,
  primary_vars,
  supp_vars,
  diag_overall,
  diag_year,
  diag_hazard_means,
  combo_sanity,
  file = out_rdata
)

fwrite(district_year, out_csv)

write_fst(
  as.data.frame(district_year),
  out_fst,
  compress = 50
)

# ------------------------------------------------------------
# 12) FINAL SUMMARY
# ------------------------------------------------------------
cat("\n==================================================\n")
cat("DONE: CREATED CLEAN DISTRICT-YEAR HAZARD + COMBINATION COUNTS\n")
cat("==================================================\n")
cat("Input FST: ", in_fst, "\n", sep = "")
cat("Input CSV fallback: ", in_csv, "\n", sep = "")
cat("Output rows: ", nrow(district_year), "\n", sep = "")
cat("Unique districts: ", uniqueN(district_year$join_id), "\n", sep = "")
cat("Years: ", paste(range(district_year$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")
cat("Primary hazards: ", paste(primary_vars, collapse = ", "), "\n", sep = "")
cat("Supplementary hazards: ", paste(supp_vars, collapse = ", "), "\n", sep = "")
cat("Duplicate i.* columns: ", length(dup_i_cols), "\n", sep = "")
cat("Named combination definition: selected hazards present, non-mutually exclusive\n", sep = "")
cat("Saved RData: ", out_rdata, "\n", sep = "")
cat("Saved CSV: ", out_csv, "\n", sep = "")
cat("Saved FST: ", out_fst, "\n", sep = "")
cat("Saved diagnostics: ", out_diag, "\n", sep = "")

print(district_year[1:min(10, .N)])
