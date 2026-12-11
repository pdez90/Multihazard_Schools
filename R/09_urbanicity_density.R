# ============================================================
# 09_urbanicity_density.R
# Census 2020 urban areas, NCES locale, population density
#
# Lifted from SchoolDistricts.Rmd ("#Join with urban/rural, create pop density" lines 5940-6883).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (2 lines, each marked "# CHANGED").
#   - the Census urban-area download folder is data/raw/tmp_urban_areas_2020.
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# #Join with urban/rural, create pop density  (Rmd lines 5940-6883)
# ---------------------------------------------------------------

# ============================================================
# ADD NCES URBANICITY + AREA + POPULATION DENSITY
# TO CLEAN DISTRICT-YEAR HAZARD COMBINATION PANEL
# ============================================================

suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(sf)
  library(fst)
  library(educationdata)
})

sf::sf_use_s2(FALSE)
gc()

# ------------------------------------------------------------
# PATHS
# ------------------------------------------------------------
base_dir <- DERIVED_DIR  # CHANGED: path from R/00_config.R
coexp_dir <- file.path(base_dir, COEXP_SUBDIR)  # CHANGED: folder depends on OZONE_MAIN

in_hazard_rdata <- file.path(
  coexp_dir,
  "district_year_hazard_combo_counts_2010_2023.RData"
)

in_hazard_fst <- file.path(
  coexp_dir,
  "district_year_hazard_combo_counts_2010_2023.fst"
)

district_panel_rdata <- file.path(
  base_dir,
  "district_saipe_panel_final.RData"
)

out_rdata <- file.path(
  coexp_dir,
  "district_year_hazard_combo_counts_2010_2023_urban_density.RData"
)

out_csv <- file.path(
  coexp_dir,
  "district_year_hazard_combo_counts_2010_2023_urban_density.csv"
)

out_fst <- file.path(
  coexp_dir,
  "district_year_hazard_combo_counts_2010_2023_urban_density.fst"
)

out_lookup_csv <- file.path(
  coexp_dir,
  "district_urban_rural_density_lookup.csv"
)

out_nces_locale_csv <- file.path(
  coexp_dir,
  "nces_ccd_district_locale_2010_2023.csv"
)

out_diag_csv <- file.path(
  coexp_dir,
  "district_urban_rural_density_diagnostics.csv"
)

tmp_dir <- URBAN_TMP_DIR  # CHANGED: path from R/00_config.R
dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------
# SETTINGS
# ------------------------------------------------------------
years_use <- 2010:2023
urban_overlap_threshold <- 0.50
aea_crs <- 2163

urban_zip_url <- "https://www2.census.gov/geo/tiger/GENZ2020/shp/cb_2020_us_ua20_500k.zip"
urban_zip_file <- file.path(tmp_dir, "cb_2020_us_ua20_500k.zip")
urban_unzip_dir <- file.path(tmp_dir, "cb_2020_us_ua20_500k")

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

safe_divide <- function(num, den) {
  num <- as.numeric(num)
  den <- as.numeric(den)

  out <- rep(NA_real_, length(num))

  ok <- !is.na(num) &
    !is.na(den) &
    is.finite(num) &
    is.finite(den) &
    den > 0

  out[ok] <- num[ok] / den[ok]
  out
}

download_if_needed <- function(url, destfile) {
  if (!file.exists(destfile) || file.info(destfile)$size <= 0) {
    download.file(url, destfile = destfile, mode = "wb", quiet = FALSE)
  }

  if (!file.exists(destfile) || file.info(destfile)$size <= 0) {
    stop("Urban area download failed: ", url)
  }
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

drop_duplicate_i_cols <- function(dt) {
  bad_cols <- grep("^i\\.", names(dt), value = TRUE)

  if (length(bad_cols) > 0) {
    dt[, (bad_cols) := NULL]
  }

  dt
}


pick_first <- function(candidates, nm) {
  candidates <- tolower(as.character(candidates))
  nm_lower <- tolower(as.character(nm))

  hit <- candidates[candidates %in% nm_lower]
  if (length(hit) == 0) return(NA_character_)

  nm[match(hit[1], nm_lower)]
}

check_unique_keys <- function(dt, keys, label, stop_on_duplicate = TRUE, out_dir = NULL) {
  setDT(dt)

  dup <- dt[, .N, by = keys][N > 1]

  if (nrow(dup) > 0) {
    msg <- paste0(
      label,
      " has duplicate key rows on ",
      paste(keys, collapse = " + "),
      ": ",
      nrow(dup),
      " duplicate keys."
    )

    if (!is.null(out_dir)) {
      fwrite(
        dup,
        file.path(
          out_dir,
          paste0(
            "CHECK_duplicate_keys_",
            gsub("[^A-Za-z0-9]+", "_", tolower(label)),
            ".csv"
          )
        )
      )
    }

    if (stop_on_duplicate) stop(msg) else warning(msg)
  }

  invisible(dup)
}

left_join_checked <- function(x, y, by, label_y) {
  n_before <- nrow(x)

  check_unique_keys(
    y,
    keys = by,
    label = label_y,
    stop_on_duplicate = TRUE,
    out_dir = coexp_dir
  )

  out <- merge(
    x,
    y,
    by = by,
    all.x = TRUE,
    sort = FALSE
  )

  if (nrow(out) != n_before) {
    stop(
      "Join with ", label_y,
      " changed row count from ", n_before,
      " to ", nrow(out),
      ". Check duplicate keys."
    )
  }

  out
}

collapse_nces_locale <- function(locale_text, locale_code = NA) {
  txt <- tolower(as.character(locale_text))
  code <- suppressWarnings(as.integer(locale_code))

  out4 <- fifelse(
    grepl("city", txt) | code %in% 11:13, "City",
    fifelse(
      grepl("suburb", txt) | code %in% 21:23, "Suburb",
      fifelse(
        grepl("town", txt) | code %in% 31:33, "Town",
        fifelse(grepl("rural", txt) | code %in% 41:43, "Rural", NA_character_)
      )
    )
  )

  out2 <- fifelse(
    out4 %in% c("City", "Suburb"),
    "urban",
    fifelse(out4 %in% c("Town", "Rural"), "rural", NA_character_)
  )

  list(locale_group4 = out4, urban_rural = out2)
}

first_nonmissing <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & x != ""]
  if (length(x) == 0) NA_character_ else x[1]
}

# ------------------------------------------------------------
# 1) LOAD CLEAN DISTRICT-YEAR HAZARD COMBO PANEL
# ------------------------------------------------------------
hazard_dt <- NULL

if (file.exists(in_hazard_rdata)) {

  e <- new.env(parent = emptyenv())
  load(in_hazard_rdata, envir = e)

  if ("district_year" %in% ls(e)) {
    hazard_dt <- as.data.table(copy(e$district_year))
    cat("Loaded clean district_year from hazard combo RData.\n")
  } else if ("district_year_hazard_coexposure" %in% ls(e)) {
    hazard_dt <- as.data.table(copy(e$district_year_hazard_coexposure))
    cat("Loaded district_year_hazard_coexposure from hazard combo RData.\n")
  } else {
    stop(
      "Hazard RData found, but no expected object found. Objects available: ",
      paste(ls(e), collapse = ", ")
    )
  }

} else if (file.exists(in_hazard_fst)) {

  hazard_dt <- as.data.table(read_fst(in_hazard_fst))
  cat("Loaded hazard combo panel from FST.\n")

} else {

  stop(
    "Could not load hazard combo panel from:\n",
    in_hazard_rdata, "\n",
    in_hazard_fst
  )
}

hazard_dt <- drop_duplicate_i_cols(hazard_dt)

hazard_dt[, join_id := std_join_id(join_id)]
hazard_dt[, year := as.integer(year)]
hazard_dt <- hazard_dt[year %in% years_use]

check_unique_keys(
  hazard_dt,
  keys = c("join_id", "year"),
  label = "hazard_dt",
  stop_on_duplicate = TRUE,
  out_dir = coexp_dir
)

cat("Hazard panel rows: ", nrow(hazard_dt), "\n", sep = "")
cat("Hazard panel districts: ", uniqueN(hazard_dt$join_id), "\n", sep = "")
cat("Hazard panel years: ", paste(range(hazard_dt$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")
cat("Duplicate i.* columns remaining: ", length(grep("^i\\.", names(hazard_dt), value = TRUE)), "\n", sep = "")

hazard_ids <- unique(hazard_dt[, .(join_id)])

# ------------------------------------------------------------
# 2) LOAD DISTRICT SAIPE PANEL FOR POPULATION + GEOMETRY
# ------------------------------------------------------------
load(district_panel_rdata)

stopifnot(exists("district_saipe_panel_final"))

if (!inherits(district_saipe_panel_final, "sf")) {
  stop("district_saipe_panel_final is not an sf object.")
}

if (!("est_population_total" %in% names(district_saipe_panel_final))) {
  stop("est_population_total not found in district_saipe_panel_final.")
}

pop_sf <- district_saipe_panel_final %>%
  st_make_valid() %>%
  st_transform(4326) %>%
  mutate(
    join_id = std_join_id(join_id),
    year = as.integer(year),
    est_population_total = as.numeric(est_population_total)
  ) %>%
  filter(
    join_id %in% hazard_ids$join_id,
    year %in% years_use
  )

# one geometry per district, using latest available geometry
districts_sf <- pop_sf %>%
  arrange(join_id, desc(year)) %>%
  group_by(join_id) %>%
  slice(1) %>%
  ungroup() %>%
  st_make_valid()

check_unique_keys(
  as.data.table(st_drop_geometry(districts_sf)),
  keys = "join_id",
  label = "districts_sf latest geometry lookup",
  stop_on_duplicate = TRUE,
  out_dir = coexp_dir
)

# district-year population table
pop_dt <- as.data.table(st_drop_geometry(pop_sf))[
  ,
  .(
    est_population_total_saipe = mean(
      suppressWarnings(as.numeric(est_population_total)),
      na.rm = TRUE
    )
  ),
  by = .(join_id, year)
]

pop_dt[!is.finite(est_population_total_saipe), est_population_total_saipe := NA_real_]

check_unique_keys(
  pop_dt,
  keys = c("join_id", "year"),
  label = "pop_dt SAIPE population",
  stop_on_duplicate = TRUE,
  out_dir = coexp_dir
)

cat("Population panel districts after restriction: ", uniqueN(pop_dt$join_id), "\n", sep = "")
cat("Hazard districts with population rows: ", uniqueN(intersect(hazard_dt$join_id, pop_dt$join_id)), "\n", sep = "")

gc()

# ------------------------------------------------------------
# 3) DOWNLOAD NCES CCD DISTRICT URBAN-CENTRIC LOCALE
# ------------------------------------------------------------
# This gives the education-standard urbanicity classification.
# We retain both:
#   nces_locale_group4: City / Suburb / Town / Rural
#   nces_urban_rural_status: urban for City/Suburb; rural for Town/Rural

cat("Downloading NCES CCD district directory locale data...\n")

nces_list <- lapply(years_use, function(yy) {
  message("  CCD directory year: ", yy)

  x <- tryCatch(
    as.data.table(
      get_education_data(
        level = "school-districts",
        source = "ccd",
        topic = "directory",
        filters = list(year = yy),
        add_labels = TRUE,
        csv = TRUE
      )
    ),
    error = function(e) {
      message("    Failed for ", yy, ": ", conditionMessage(e))
      NULL
    }
  )

  if (is.null(x) || nrow(x) == 0) return(NULL)

  setnames(x, names(x), tolower(names(x)))

  id_col <- pick_first(
    c("leaid", "ncesdistrictid", "nces_district_id", "district_id", "agency_id"),
    names(x)
  )

  if (is.na(id_col)) {
    message("    No ID column found for ", yy)
    return(NULL)
  }

  locale_text_col <- pick_first(
    c(
      "urban_centric_locale",
      "urban_centric_locale_label",
      "locale_label",
      "ulocale_label"
    ),
    names(x)
  )

  locale_code_col <- pick_first(
    c(
      "urban_centric_locale_code",
      "locale_code",
      "ulocale_code",
      "locale",
      "ulocale"
    ),
    names(x)
  )

  name_col <- pick_first(c("agency_name", "lea_name", "name", "district_name"), names(x))
  state_col <- pick_first(c("state", "state_abbr", "state_name"), names(x))

  out <- data.table(
    join_id = std_join_id(x[[id_col]]),
    year = as.integer(yy),
    nces_district_name = if (!is.na(name_col)) as.character(x[[name_col]]) else NA_character_,
    nces_state = if (!is.na(state_col)) as.character(x[[state_col]]) else NA_character_,
    nces_locale_raw = if (!is.na(locale_text_col)) as.character(x[[locale_text_col]]) else NA_character_,
    nces_locale_code_raw = if (!is.na(locale_code_col)) as.character(x[[locale_code_col]]) else NA_character_
  )

  loc <- collapse_nces_locale(
    locale_text = out$nces_locale_raw,
    locale_code = out$nces_locale_code_raw
  )

  out[, nces_locale_group4 := loc$locale_group4]
  out[, nces_urban_rural_status := loc$urban_rural]

  out
})

nces_locale_dt <- rbindlist(nces_list, fill = TRUE)

if (nrow(nces_locale_dt) == 0) {
  warning("No NCES locale data downloaded. NCES urbanicity fields will be missing.")
  nces_locale_dt <- data.table(
    join_id = character(),
    year = integer(),
    nces_district_name = character(),
    nces_state = character(),
    nces_locale_raw = character(),
    nces_locale_code_raw = character(),
    nces_locale_group4 = character(),
    nces_urban_rural_status = character()
  )
}

nces_locale_dt <- nces_locale_dt[
  !is.na(join_id) &
    year %in% years_use
]

nces_locale_dups <- nces_locale_dt[, .N, by = .(join_id, year)][N > 1]

if (nrow(nces_locale_dups) > 0) {
  fwrite(
    nces_locale_dups,
    file.path(coexp_dir, "CHECK_duplicate_keys_nces_locale_before_collapse.csv")
  )

  warning(
    "NCES locale data had duplicate join_id-year keys. ",
    "Collapsing with first nonmissing value; see CHECK_duplicate_keys_nces_locale_before_collapse.csv"
  )
}

nces_locale_dt <- nces_locale_dt[
  ,
  .(
    nces_district_name = first_nonmissing(nces_district_name),
    nces_state = first_nonmissing(nces_state),
    nces_locale_raw = first_nonmissing(nces_locale_raw),
    nces_locale_code_raw = first_nonmissing(nces_locale_code_raw),
    nces_locale_group4 = first_nonmissing(nces_locale_group4),
    nces_urban_rural_status = first_nonmissing(nces_urban_rural_status)
  ),
  by = .(join_id, year)
]

check_unique_keys(
  nces_locale_dt,
  keys = c("join_id", "year"),
  label = "nces_locale_dt",
  stop_on_duplicate = TRUE,
  out_dir = coexp_dir
)

fwrite(nces_locale_dt, out_nces_locale_csv)

cat("NCES locale rows: ", nrow(nces_locale_dt), "\n", sep = "")
cat("NCES locale districts: ", uniqueN(nces_locale_dt$join_id), "\n", sep = "")
cat("NCES locale years: ", paste(range(nces_locale_dt$year, na.rm = TRUE), collapse = " - "), "\n", sep = "")

gc()

# ------------------------------------------------------------
# 4) DOWNLOAD + READ 2020 CENSUS URBAN AREAS
# ------------------------------------------------------------
cat("Downloading/reading 2020 Census urban areas...\n")

download_if_needed(urban_zip_url, urban_zip_file)

if (!dir.exists(urban_unzip_dir)) {
  dir.create(urban_unzip_dir, recursive = TRUE, showWarnings = FALSE)
  unzip(urban_zip_file, exdir = urban_unzip_dir)
}

urban_shp <- list.files(
  urban_unzip_dir,
  pattern = "\\.shp$",
  full.names = TRUE
)

if (length(urban_shp) == 0) {
  stop("No urban area shapefile found after unzip.")
}

urban_sf <- st_read(urban_shp[1], quiet = TRUE) %>%
  st_make_valid()

cat("Urban area polygons loaded: ", nrow(urban_sf), "\n", sep = "")

# ------------------------------------------------------------
# 4) PROJECT TO EQUAL-AREA CRS
# ------------------------------------------------------------
districts_aea <- districts_sf %>%
  st_transform(aea_crs) %>%
  st_make_valid()

urban_aea <- urban_sf %>%
  st_transform(aea_crs) %>%
  st_make_valid()

# ------------------------------------------------------------
# 5) DISTRICT AREA
# ------------------------------------------------------------
districts_aea$district_area_m2 <- as.numeric(st_area(districts_aea))
districts_aea$district_area_km2 <- districts_aea$district_area_m2 / 1e6

# ------------------------------------------------------------
# 6) DISTRICT-URBAN OVERLAP
# ------------------------------------------------------------
cat("Calculating district-urban overlap...\n")

urban_keep_names <- intersect(names(urban_aea), c("GEOID20", "UACE20", "NAME20"))

if (length(urban_keep_names) == 0) {
  urban_aea_small <- urban_aea %>%
    dplyr::select(geometry)
} else {
  urban_aea_small <- urban_aea %>%
    dplyr::select(all_of(urban_keep_names), geometry)
}

district_urban_int <- suppressWarnings(
  st_intersection(
    districts_aea %>%
      dplyr::select(join_id, district_area_m2, district_area_km2, geometry),
    urban_aea_small
  )
)

if (nrow(district_urban_int) == 0) {

  warning("No district-urban intersections found. All districts classified as rural.")

  overlap_dt <- data.table(
    join_id = districts_aea$join_id,
    district_area_m2 = districts_aea$district_area_m2,
    district_area_km2 = districts_aea$district_area_km2,
    urban_overlap_area_m2 = 0,
    n_urban_areas_intersected = 0L
  )

} else {

  district_urban_int$int_area_m2 <- as.numeric(st_area(district_urban_int))

  id_col <- if ("UACE20" %in% names(district_urban_int)) {
    "UACE20"
  } else if ("GEOID20" %in% names(district_urban_int)) {
    "GEOID20"
  } else {
    NULL
  }

  if (!is.null(id_col)) {
    overlap_dt <- as.data.table(st_drop_geometry(district_urban_int))[
      ,
      .(
        urban_overlap_area_m2 = sum(int_area_m2, na.rm = TRUE),
        district_area_m2 = unique(district_area_m2)[1],
        district_area_km2 = unique(district_area_km2)[1],
        n_urban_areas_intersected = uniqueN(get(id_col))
      ),
      by = join_id
    ]
  } else {
    overlap_dt <- as.data.table(st_drop_geometry(district_urban_int))[
      ,
      .(
        urban_overlap_area_m2 = sum(int_area_m2, na.rm = TRUE),
        district_area_m2 = unique(district_area_m2)[1],
        district_area_km2 = unique(district_area_km2)[1],
        n_urban_areas_intersected = .N
      ),
      by = join_id
    ]
  }
}

check_unique_keys(
  overlap_dt,
  keys = "join_id",
  label = "overlap_dt Census urban overlap",
  stop_on_duplicate = TRUE,
  out_dir = coexp_dir
)

# ------------------------------------------------------------
# 8) DISTRICT LOOKUP
# ------------------------------------------------------------
district_lookup <- as.data.table(st_drop_geometry(districts_aea))[
  ,
  .(
    join_id,
    district_area_m2,
    district_area_km2
  )
]

district_lookup <- merge(
  district_lookup,
  overlap_dt[
    ,
    .(
      join_id,
      urban_overlap_area_m2,
      n_urban_areas_intersected
    )
  ],
  by = "join_id",
  all.x = TRUE,
  sort = FALSE
)

district_lookup[is.na(urban_overlap_area_m2), urban_overlap_area_m2 := 0]
district_lookup[is.na(n_urban_areas_intersected), n_urban_areas_intersected := 0L]

district_lookup[, urban_overlap_share := safe_divide(urban_overlap_area_m2, district_area_m2)]
district_lookup[, any_urban_overlap := as.integer(urban_overlap_share > 0)]

district_lookup[, census_urban_majority_overlap := as.integer(
  urban_overlap_share >= urban_overlap_threshold
)]

district_lookup[, census_urban_rural_status := fifelse(
  urban_overlap_share >= urban_overlap_threshold,
  "urban",
  "rural"
)]

# ------------------------------------------------------------
# 9) JOIN POPULATION + AREA + NCES LOCALE TO HAZARD MASTER
# ------------------------------------------------------------
hazard_plus_dt <- left_join_checked(
  hazard_dt,
  pop_dt,
  by = c("join_id", "year"),
  label_y = "pop_dt"
)

if (!("est_population_total" %in% names(hazard_plus_dt))) {
  setnames(hazard_plus_dt, "est_population_total_saipe", "est_population_total")
} else {
  hazard_plus_dt[
    is.na(est_population_total),
    est_population_total := est_population_total_saipe
  ]
  hazard_plus_dt[, est_population_total_saipe := NULL]
}

check_unique_keys(
  district_lookup,
  keys = "join_id",
  label = "district_lookup final",
  stop_on_duplicate = TRUE,
  out_dir = coexp_dir
)

hazard_plus_dt <- left_join_checked(
  hazard_plus_dt,
  district_lookup[
    ,
    .(
      join_id,
      district_area_m2,
      district_area_km2,
      urban_overlap_area_m2,
      urban_overlap_share,
      n_urban_areas_intersected,
      any_urban_overlap,
      census_urban_majority_overlap,
      census_urban_rural_status
    )
  ],
  by = "join_id",
  label_y = "district_lookup"
)

hazard_plus_dt <- left_join_checked(
  hazard_plus_dt,
  nces_locale_dt,
  by = c("join_id", "year"),
  label_y = "nces_locale_dt"
)

hazard_plus_dt[, pop_density_per_km2 := safe_divide(est_population_total, district_area_km2)]
hazard_plus_dt[, log_pop_density := log1p(pop_density_per_km2)]

# Preferred model urban/rural status:
#   Use NCES urban-centric locale where available.
#   Fall back to Census area-overlap status only where NCES is missing.
hazard_plus_dt[
  ,
  urban_rural_status := fifelse(
    !is.na(nces_urban_rural_status),
    nces_urban_rural_status,
    census_urban_rural_status
  )
]

hazard_plus_dt[
  ,
  urban_rural_source := fifelse(
    !is.na(nces_urban_rural_status),
    "NCES CCD urban-centric locale",
    fifelse(
      !is.na(census_urban_rural_status),
      "Census 2020 urban area majority land-overlap",
      NA_character_
    )
  )
]

# ------------------------------------------------------------
# 9) DIAGNOSTICS
# ------------------------------------------------------------
diag_overall <- hazard_plus_dt[
  ,
  .(
    n_rows = .N,
    n_districts = uniqueN(join_id),
    n_years = uniqueN(year),
    n_nces_urban = uniqueN(join_id[urban_rural_status == "urban" & urban_rural_source == "NCES CCD urban-centric locale"]),
    n_nces_rural = uniqueN(join_id[urban_rural_status == "rural" & urban_rural_source == "NCES CCD urban-centric locale"]),
    n_fallback_census_overlap = uniqueN(join_id[urban_rural_source == "Census 2020 urban area majority land-overlap"]),
    n_census_overlap_urban = uniqueN(join_id[census_urban_rural_status == "urban"]),
    n_census_overlap_rural = uniqueN(join_id[census_urban_rural_status == "rural"]),
    pct_rows_with_population = mean(!is.na(est_population_total)),
    pct_rows_with_density = mean(!is.na(pop_density_per_km2)),
    pct_rows_with_nces_locale = mean(!is.na(nces_locale_group4)),
    pct_rows_with_urban_rural_status = mean(!is.na(urban_rural_status)),
    mean_pop_density = mean(pop_density_per_km2, na.rm = TRUE),
    median_pop_density = median(pop_density_per_km2, na.rm = TRUE),
    mean_log_pop_density = mean(log_pop_density, na.rm = TRUE),
    median_log_pop_density = median(log_pop_density, na.rm = TRUE)
  )
]

diag_year <- hazard_plus_dt[
  ,
  .(
    n_rows = .N,
    n_districts = uniqueN(join_id),
    pct_rows_with_population = mean(!is.na(est_population_total)),
    pct_rows_with_density = mean(!is.na(pop_density_per_km2)),
    pct_rows_with_nces_locale = mean(!is.na(nces_locale_group4)),
    pct_rows_with_urban_rural_status = mean(!is.na(urban_rural_status)),
    n_urban = uniqueN(join_id[urban_rural_status == "urban"]),
    n_rural = uniqueN(join_id[urban_rural_status == "rural"]),
    mean_pop_density = mean(pop_density_per_km2, na.rm = TRUE),
    median_pop_density = median(pop_density_per_km2, na.rm = TRUE),
    mean_log_pop_density = mean(log_pop_density, na.rm = TRUE),
    median_log_pop_density = median(log_pop_density, na.rm = TRUE)
  ),
  by = year
][order(year)]

diag_nces_locale <- hazard_plus_dt[
  ,
  .N,
  by = .(nces_locale_group4, nces_urban_rural_status)
][order(nces_locale_group4, nces_urban_rural_status)]

diag_urban_source <- hazard_plus_dt[
  ,
  .N,
  by = urban_rural_source
][order(urban_rural_source)]

diag_overlap_bins <- district_lookup[
  ,
  .N,
  by = .(
    overlap_bin = cut(
      urban_overlap_share,
      breaks = c(-Inf, 0, 0.01, 0.25, 0.50, 0.75, 1),
      include.lowest = TRUE
    )
  )
][order(overlap_bin)]

density_breaks <- unique(
  quantile(
    hazard_plus_dt$pop_density_per_km2,
    probs = seq(0, 1, 0.2),
    na.rm = TRUE
  )
)

if (length(density_breaks) > 1) {
  diag_density_bins <- hazard_plus_dt[
    ,
    .N,
    by = .(
      density_bin = cut(
        pop_density_per_km2,
        breaks = density_breaks,
        include.lowest = TRUE
      )
    )
  ][order(density_bin)]
} else {
  diag_density_bins <- hazard_plus_dt[
    ,
    .N,
    by = .(density_bin = "all_same_or_missing")
  ]
}

fwrite(district_lookup, out_lookup_csv)
fwrite(diag_overall, out_diag_csv)
fwrite(diag_year, sub("\\.csv$", "_by_year.csv", out_diag_csv))
fwrite(diag_nces_locale, sub("\\.csv$", "_nces_locale.csv", out_diag_csv))
fwrite(diag_urban_source, sub("\\.csv$", "_urban_source.csv", out_diag_csv))
fwrite(diag_overlap_bins, sub("\\.csv$", "_overlap_bins.csv", out_diag_csv))
fwrite(diag_density_bins, sub("\\.csv$", "_density_bins.csv", out_diag_csv))

# ------------------------------------------------------------
# 10) SAVE
# ------------------------------------------------------------
district_year_hazard_combo_counts_urban_density <- copy(hazard_plus_dt)

save(
  district_year_hazard_combo_counts_urban_density,
  district_lookup,
  nces_locale_dt,
  diag_overall,
  diag_year,
  diag_nces_locale,
  diag_urban_source,
  diag_overlap_bins,
  diag_density_bins,
  file = out_rdata
)

fwrite(district_year_hazard_combo_counts_urban_density, out_csv)

write_fst(
  as.data.frame(district_year_hazard_combo_counts_urban_density),
  out_fst,
  compress = 50
)

# ------------------------------------------------------------
# 11) FINAL SUMMARY
# ------------------------------------------------------------
cat("\n==================================================\n")
cat("DONE: ADDED NCES URBANICITY + CENSUS OVERLAP + POPULATION DENSITY\n")
cat("==================================================\n")
cat("Hazard input rows: ", nrow(hazard_dt), "\n", sep = "")
cat("Hazard input districts: ", uniqueN(hazard_dt$join_id), "\n", sep = "")
cat("Population source: district_saipe_panel_final\n")
cat("Population districts after restriction: ", uniqueN(pop_dt$join_id), "\n", sep = "")
cat("Unique districts classified: ", nrow(district_lookup), "\n", sep = "")
cat("NCES locale rows: ", nrow(nces_locale_dt), "\n", sep = "")
cat("NCES locale districts: ", uniqueN(nces_locale_dt$join_id), "\n", sep = "")
cat("Preferred urban/rural source: NCES CCD urban-centric locale; Census overlap fallback only if NCES missing\n")
cat("Census urban threshold: ", urban_overlap_threshold, "\n", sep = "")
cat("Pct rows with NCES locale: ", round(100 * diag_overall$pct_rows_with_nces_locale, 2), "%\n", sep = "")
cat("Pct rows with urban/rural status: ", round(100 * diag_overall$pct_rows_with_urban_rural_status, 2), "%\n", sep = "")
cat("Pct rows with population: ", round(100 * diag_overall$pct_rows_with_population, 2), "%\n", sep = "")
cat("Pct rows with density: ", round(100 * diag_overall$pct_rows_with_density, 2), "%\n", sep = "")
cat("Saved RData: ", out_rdata, "\n", sep = "")
cat("Saved CSV: ", out_csv, "\n", sep = "")
cat("Saved FST: ", out_fst, "\n", sep = "")
cat("Saved lookup table: ", out_lookup_csv, "\n", sep = "")
cat("Saved NCES locale table: ", out_nces_locale_csv, "\n", sep = "")
cat("Saved diagnostics: ", out_diag_csv, "\n", sep = "")

print(district_year_hazard_combo_counts_urban_density[1:min(10, .N)])
