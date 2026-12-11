# ============================================================
# 09b_spatial_coverage_check.R
# Hazard coverage check for CONUS, Alaska, Hawaii and the territories
#
# Lifted from SchoolDistricts.Rmd ("#Evalauting spatial context (states + territories)" lines 4994-5258).
# CHANGES vs the Rmd:
#   - This chunk sat inside the co-exposure section of the Rmd but reads the urban density
#     panel from step 09, so it now runs as its own step after 09.
#   - The script sources R/00_config.R, and config variables replace the hardcoded paths.
# ============================================================

source(here::here("R", "00_config.R"))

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
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # CHANGED: folder depends on OZONE_MAIN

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

