# ============================================================
# 01_district_panel.R
# NCES EDGE composite district boundaries 2010-2023 + SAIPE -> district_saipe_panel_final.RData
#
# Lifted from SchoolDistricts.Rmd ("#Function to read in education data .. #Create final matched panel" lines 12-327).
# CHANGES vs the Rmd:
#   - The script sources R/00_config.R, and config variables replace the
#     hardcoded absolute paths (2 lines, each marked "# CHANGED").
#   - NCES zips are cached in data/raw/nces_districts_raw (was ./nces_districts_raw relative to the working dir).
#   - the final count(year) is wrapped in print() so it shows under Rscript.
# ============================================================

source(here::here("R", "00_config.R"))

# ---------------------------------------------------------------
# #Function to read in education data .. #Create final matched panel  (Rmd lines 12-327)
# ---------------------------------------------------------------

library(sf)
library(dplyr)
library(stringr)

options(timeout = 600)

get_nces_composite_url <- function(year) {
  url_map <- c(
    "2010" = "https://nces.ed.gov/programs/edge/data/SCHOOLDISTRICT_SY0910_TL10.zip",
    "2011" = "https://nces.ed.gov/programs/edge/data/SCHOOLDISTRICT_SY0910_TL11.zip",
    "2012" = "https://nces.ed.gov/programs/edge/data/SCHOOLDISTRICT_SY1112_TL12.zip",
    "2013" = "https://nces.ed.gov/programs/edge/data/SCHOOLDISTRICT_SY1112_TL13.zip",
    "2014" = "https://nces.ed.gov/programs/edge/data/SCHOOLDISTRICT_SY1314_TL14.zip",
    "2015" = "https://nces.ed.gov/programs/edge/data/SCHOOLDISTRICT_SY1314_TL15.zip",
    "2016" = "https://nces.ed.gov/programs/edge/data/EDGE_SCHOOLDISTRICT_TL16_SY1516.zip",
    "2017" = "https://nces.ed.gov/programs/edge/data/EDGE_SCHOOLDISTRICT_TL17_SY1516.zip",
    "2018" = "https://nces.ed.gov/programs/edge/data/EDGE_SCHOOLDISTRICT_TL18_SY1718.zip",
    "2019" = "https://nces.ed.gov/programs/edge/data/EDGE_SCHOOLDISTRICT_TL19_SY1819.zip",
    "2020" = "https://nces.ed.gov/programs/edge/data/EDGE_SCHOOLDISTRICT_TL20_SY1920.zip",
    "2021" = "https://nces.ed.gov/programs/edge/data/EDGE_SCHOOLDISTRICT_TL21_SY2021.zip",
    "2022" = "https://nces.ed.gov/programs/edge/data/EDGE_SCHOOLDISTRICT_TL22_SY2122.zip",
    "2023" = "https://nces.ed.gov/programs/edge/data/EDGE_SCHOOLDISTRICT_TL23_SY2223.zip"
  )
  unname(url_map[as.character(year)])
}

read_nces_spatial <- function(unzip_dir) {
  shp_files <- list.files(unzip_dir, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)
  if (length(shp_files) > 0) {
    return(st_read(shp_files[1], quiet = TRUE))
  }

  gdb_dirs <- list.files(unzip_dir, pattern = "\\.gdb$", full.names = TRUE, recursive = TRUE)
  if (length(gdb_dirs) > 0) {
    lyr <- st_layers(gdb_dirs[1])
    layer_name <- lyr$name[1]
    return(st_read(gdb_dirs[1], layer = layer_name, quiet = TRUE))
  }

  gpkg_files <- list.files(unzip_dir, pattern = "\\.gpkg$", full.names = TRUE, recursive = TRUE)
  if (length(gpkg_files) > 0) {
    return(st_read(gpkg_files[1], quiet = TRUE))
  }

  stop(
    "No readable spatial file found. Contents:\n",
    paste(list.files(unzip_dir, recursive = TRUE), collapse = "\n")
  )
}

download_nces_districts_year <- function(year,
                                         dest_dir = NCES_RAW_DIR,  # CHANGED: path from R/00_config.R
                                         force_redownload = FALSE) {
  dir.create(dest_dir, showWarnings = FALSE, recursive = TRUE)

  zip_path  <- file.path(dest_dir, paste0("districts_", year, ".zip"))
  unzip_dir <- file.path(dest_dir, paste0("districts_", year))
  url       <- get_nces_composite_url(year)

  message("Downloading NCES composite districts for ", year)
  message("URL: ", url)

  if (force_redownload && file.exists(zip_path)) file.remove(zip_path)
  if (force_redownload && dir.exists(unzip_dir)) unlink(unzip_dir, recursive = TRUE)

  if (!file.exists(zip_path)) {
    download.file(url, zip_path, mode = "wb", method = "libcurl")
  }

  zip_listing <- tryCatch(unzip(zip_path, list = TRUE), error = function(e) NULL)
  if (is.null(zip_listing) || nrow(zip_listing) == 0) {
    stop("ZIP file is incomplete or unreadable for year ", year)
  }

  if (!dir.exists(unzip_dir)) {
    dir.create(unzip_dir, recursive = TRUE)
    unzip(zip_path, exdir = unzip_dir)
  }

  sf_obj <- read_nces_spatial(unzip_dir)

  nm_low <- tolower(names(sf_obj))

  geoid_col <- names(sf_obj)[nm_low %in% c(
    "geoid", "geoid10", "geoid11", "geoid12", "geoid13", "geoid14",
    "geoid15", "geoid16", "geoid17", "geoid18", "geoid19", "geoid20",
    "geoid21", "geoid22", "geoid23", "geoid24", "geoid25"
  )][1]

  if (is.na(geoid_col)) {
    print(names(sf_obj))
    stop("No GEOID column found for year ", year)
  }

  mtfcc_col <- names(sf_obj)[nm_low %in% c(
    "mtfcc", "mtfcc10", "mtfcc11", "mtfcc12", "mtfcc13", "mtfcc14",
    "mtfcc15", "mtfcc16", "mtfcc17", "mtfcc18", "mtfcc19", "mtfcc20",
    "mtfcc21", "mtfcc22", "mtfcc23", "mtfcc24", "mtfcc25"
  )][1]

  sf_obj <- sf_obj %>%
    mutate(
      geoid = as.character(.data[[geoid_col]]),
      leaid = str_sub(geoid, 3, 7),
      leaid = str_pad(leaid, 5, pad = "0"),
      year = year
    )

  if (!is.na(mtfcc_col)) {
    sf_obj <- sf_obj %>%
      mutate(
        district_type = case_when(
          .data[[mtfcc_col]] == "G5400" ~ "elementary",
          .data[[mtfcc_col]] == "G5410" ~ "secondary",
          .data[[mtfcc_col]] == "G5420" ~ "unified",
          TRUE ~ NA_character_
        )
      )
  }

  sf_obj
}

#Download 2010-2023
years <- 2010:2023

district_shapes_list <- setNames(
  lapply(years, function(y) {
    message("----- DISTRICTS ", y, " -----")
    download_nces_districts_year(y, force_redownload = FALSE)
  }),
  years
)

#SAIPE
library(educationdata)

get_saipe_year <- function(year) {
  get_education_data(
    level = "school-districts",
    source = "saipe",
    filters = list(year = year)
  ) %>%
    mutate(
      leaid = str_pad(as.character(leaid), width = 5, pad = "0"),
      year = year
    )
}

saipe_list <- setNames(lapply(years, get_saipe_year), years)

#Join
# Join on 7-digit ID:
# NCES geoid = state FIPS + 5-digit district code
# SAIPE leaid = same 7-digit ID

district_shapes_list2 <- lapply(district_shapes_list, function(x) {
  x %>%
    mutate(
      join_id = str_pad(as.character(geoid), width = 7, side = "left", pad = "0")
    )
})

saipe_list2 <- lapply(saipe_list, function(x) {
  x %>%
    mutate(
      join_id = str_pad(as.character(leaid), width = 7, side = "left", pad = "0")
    )
})

joined_list <- setNames(
  lapply(as.character(years), function(y) {
    message("Joining year ", y)

    district_shapes_list2[[y]] %>%
      left_join(
        saipe_list2[[y]],
        by = c("join_id", "year")
      )
  }),
  years
)

#Diagnostics
join_diag <- bind_rows(lapply(as.character(years), function(y) {
  x <- joined_list[[y]] %>% st_drop_geometry()

  tibble(
    year = as.integer(y),
    n_shapes = nrow(x),
    matched = sum(!is.na(x$district_id)),
    unmatched = sum(is.na(x$district_id)),
    pct_matched = mean(!is.na(x$district_id))
  )
}))

print(join_diag)

#Examine unmatched
unmatched_all <- bind_rows(lapply(as.character(years), function(y) {
  x <- joined_list[[y]] %>% st_drop_geometry()
  name_col <- names(x)[grepl("^NAME", names(x))][1]

  x %>%
    filter(is.na(district_id)) %>%
    transmute(
      year = as.integer(y),
      join_id,
      geoid,
      district_type,
      nces_name = .data[[name_col]]
    )
}))

head(unmatched_all, 100)

#Key overlap
key_diag <- bind_rows(lapply(as.character(years), function(y) {
  shp_keys <- district_shapes_list2[[y]] %>%
    st_drop_geometry() %>%
    distinct(join_id)

  saipe_keys <- saipe_list2[[y]] %>%
    distinct(join_id)

  tibble(
    year = as.integer(y),
    n_shape_keys = nrow(shp_keys),
    n_saipe_keys = nrow(saipe_keys),
    n_overlap = nrow(inner_join(shp_keys, saipe_keys, by = "join_id")),
    n_shape_not_in_saipe = nrow(anti_join(shp_keys, saipe_keys, by = "join_id")),
    n_saipe_not_in_shape = nrow(anti_join(saipe_keys, shp_keys, by = "join_id"))
  )
}))

print(key_diag)

#Standardize columns so all years can be stacked
standardize_joined_sf <- function(x) {
  nm <- names(x)

  name_col <- nm[grepl("^NAME", nm)][1]
  statefp_col <- nm[grepl("^STATEFP", nm)][1]
  geoid_raw_col <- nm[grepl("^GEOID", nm)][1]
  lograde_col <- nm[grepl("^LOGRADE", nm)][1]
  higrade_col <- nm[grepl("^HIGRADE", nm)][1]
  aland_col <- nm[grepl("^ALAND", nm)][1]
  awater_col <- nm[grepl("^AWATER", nm)][1]
  funcstat_col <- nm[grepl("^FUNCSTAT", nm)][1]
  sdtyp_col <- nm[grepl("^SDTYP", nm)][1]
  mtfcc_col <- nm[grepl("^MTFCC", nm)][1]

  x %>%
    transmute(
      year = year,
      join_id = join_id,
      geoid = geoid,
      leaid_shape = leaid.x,
      district_type = district_type,

      nces_name = if (!is.na(name_col)) .data[[name_col]] else NA_character_,
      state_fips = if (!is.na(statefp_col)) as.character(.data[[statefp_col]]) else substr(geoid, 1, 2),
      geoid_raw = if (!is.na(geoid_raw_col)) as.character(.data[[geoid_raw_col]]) else geoid,
      lograde = if (!is.na(lograde_col)) as.character(.data[[lograde_col]]) else NA_character_,
      higrade = if (!is.na(higrade_col)) as.character(.data[[higrade_col]]) else NA_character_,
      aland = if (!is.na(aland_col)) as.numeric(.data[[aland_col]]) else NA_real_,
      awater = if (!is.na(awater_col)) as.numeric(.data[[awater_col]]) else NA_real_,
      funcstat = if (!is.na(funcstat_col)) as.character(.data[[funcstat_col]]) else NA_character_,
      sdtyp = if (!is.na(sdtyp_col)) as.character(.data[[sdtyp_col]]) else NA_character_,
      mtfcc = if (!is.na(mtfcc_col)) as.character(.data[[mtfcc_col]]) else NA_character_,

      district_id = district_id,
      district_name = district_name,
      leaid_saipe = leaid.y,
      fips = fips,
      est_population_total = est_population_total,
      est_population_5_17 = est_population_5_17,
      est_population_5_17_poverty = est_population_5_17_poverty,
      est_population_5_17_poverty_pct = est_population_5_17_poverty_pct,
      est_population_5_17_pct = est_population_5_17_pct,

      geometry = geometry
    )
}

#Create final matched panel
joined_list_final_std <- lapply(joined_list, function(x) {
  x %>%
    filter(!is.na(district_id)) %>%
    standardize_joined_sf()
})

district_saipe_panel_final <- dplyr::bind_rows(joined_list_final_std)

district_saipe_panel_final %>%
  st_drop_geometry() %>%
  count(year)

save(district_saipe_panel_final, file=DISTRICT_PANEL_RDATA)  # CHANGED: path from R/00_config.R
print(as.data.frame(district_saipe_panel_final %>% st_drop_geometry() %>% count(year)))  # CHANGED: print under Rscript
