# ============================================================
# 08_provenance.R -- source address, date, size and MD5 checksum of every input file, package versions.
#   output/provenance_files.csv      one row per file (raw downloads and SchoolDistricts inputs)
#   logs/sessionInfo.txt, logs/package_versions.csv
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R")); source(file.path(HA_DIR, "R", "shared_inputs.R"))
pk <- c("data.table", "fst", "fixest", "terra", "sf", "ncdf4", "httr2", "xml2", "jsonlite", "educationdata", "stringdist", "timeDate", "ggplot2")
for (p in pk) suppressPackageStartupMessages(library(p, character.only = TRUE))
capture.output(sessionInfo(), file = file.path(LOG_DIR, "sessionInfo.txt"))
.libPaths(c(.libPaths(), Sys.getenv("DLNM_LIB", "/Library/Frameworks/R.framework/Versions/4.5-arm64/Resources/library"))); pk <- c(pk, "dlnm")
fwrite(data.table(package = pk, version = vapply(pk, function(p) as.character(packageVersion(p)), "")), file.path(LOG_DIR, "package_versions.csv"))
ls_ <- function(d, pat = NULL) list.files(d, pat, recursive = TRUE, full.names = TRUE)
F <- rbindlist(list(
  data.table(source = "https://data.cityofnewyork.us/api/v3/views/<id>/export.csv (id = end of file name)", made_by = "01a_download_nyc.R", path = ls_(file.path(RAW_DIR, "nyc"), "csv$")),
  data.table(source = "https://data.cityofnewyork.us/resource/<id>.csv (id = end of file name)", made_by = "01a_download_nyc.R", path = ls_(file.path(RAW_DIR, "nyc_reference"), "csv$")),
  data.table(source = ERIDE_URL, made_by = "01b_download_ri.R", path = ls_(file.path(RAW_DIR, "ri"), "csv$")),
  data.table(source = "https://data.prism.oregonstate.edu/time_series/us/an/ (cropped)", made_by = "01c_download_weather.R", path = ls_(file.path(RAW_DIR, "prism_box"), "tif$")),
  data.table(source = "https://www.ncei.noaa.gov/data/global-historical-climatology-network-daily/access/", made_by = "01c_download_weather.R", path = ls_(file.path(RAW_DIR, "ghcn"), "csv$")),
  data.table(source = "https://educationdata.urban.org (CCD schools directory)", made_by = "02a_download_ccd.R", path = file.path(RAW_DIR, "ccd_directory_nyc_ri_2009_2023.csv")),
  data.table(source = "https://educationdata.urban.org (CCD directory and enrollment by race)", made_by = "02d_download_ccd_strata.R", path = ls_(file.path(RAW_DIR, "ccd_strata"), "_[0-9]{4}\\.csv$")),
  data.table(source = "https://council.nyc.gov/budget (air-conditioning reports)", made_by = "02e_download_cooling.R", path = ls_(file.path(RAW_DIR, "cooling"), "pdf$")),
  data.table(source = "replication inputs: tract smoke PM2.5 (Childs et al.), NOAA hourly stations, NYC Open Data snapshots, Census tracts; addresses in R/20_replication_download.R", made_by = "20_replication_download.R", path = grep("/regents/", ls_(file.path(RAW_DIR, "replication")), value = TRUE, invert = TRUE)),
  data.table(source = "New York State Education Department exam calendars; addresses in R/21b_replication_exam_dates.R", made_by = "21b_replication_exam_dates.R", path = ls_(file.path(RAW_DIR, "replication", "regents"))),
  data.table(source = "held-out period: NYC and RI attendance, PRISM, CCD, NOAA hourly; addresses in R/30_round2_download.R", made_by = "30_round2_download.R", path = ls_(file.path(RAW_DIR, "round2"))),
  data.table(source = "SchoolDistricts: Childs et al. smoke PM2.5", made_by = "supplied file, see SchoolDistricts data/raw/README.md", path = c(SMOKE_PRED_RDS, SMOKE_GRID_SHP)),
  data.table(source = "SchoolDistricts: Liu et al. ozone, doi:10.60600/YU/M1WT9R", made_by = "SchoolDistricts R/download_ozone.R", path = ls_(OZONE_LIU_DIR, "\\.nc$")),
  data.table(source = "SchoolDistricts: USHighPM2.5, Zenodo 7884640", made_by = "SchoolDistricts R/download_pm25.R", path = ls_(USHIGH_DIR, "zip$")),
  data.table(source = "SchoolDistricts: GlobalHighPM2.5 cropped to CONUS", made_by = "SchoolDistricts R/download_globalhighpm25.R", path = ls_(GHAP_DIR, "tif$")),
  data.table(source = "SchoolDistricts: wildfire burn zones, doi:10.7910/DVN/DWILBW", made_by = "supplied file, see SchoolDistricts data/raw/README.md", path = WFBZ_GEOJSON),
  data.table(source = "SchoolDistricts: district-day hazards", made_by = "SchoolDistricts R/08_coexposure.R (storms from R/04_tropical_cyclones.R)", path = DISTRICT_DAY_FST),
  data.table(source = "SchoolDistricts: district boundaries", made_by = "SchoolDistricts R/01_district_panel.R", path = file.path(MAIN_DERIVED, "district_saipe_panel_final.RData")),
  data.table(source = "SchoolDistricts: EPA air monitors, https://aqs.epa.gov/aqsweb/airdata/download_files.html", made_by = "SchoolDistricts data/raw/aqs", path = list.files(AQS_DIR, "zip$", full.names = TRUE)),
  data.table(source = "SchoolDistricts: storm tracks, NOAA IBTrACS v04r01", made_by = "SchoolDistricts R/04_tropical_cyclones.R", path = IBTRACS_CSV),
  data.table(source = "hazards_national_schools: national estimates", made_by = "hazards_national_schools", path = NATIONAL_TESTS)))
F[, `:=`(bytes = file.size(path), file_date = format(file.mtime(path), "%Y-%m-%d"))]
F[, md5 := unlist(parallel::mclapply(path, function(p) unname(tools::md5sum(p)), mc.cores = 8))]
stopifnot(!anyNA(F$md5)); F[, path := sub(path.expand("~"), "~", path, fixed = TRUE)]
U <- fread(SHARED_USED, colClasses = "character"); for (k in names(SHARED)) { f <- SHARED[[k]]$files(); n <- one_sum(f, F$md5[match(sub(path.expand("~"), "~", f, fixed = TRUE), F$path)]); if (any(U[input == k, md5] != n)) stop("shared input ", k, " is not the version used by step(s) ", paste(U[input == k & md5 != n, step], collapse = " "), "; run run_all.R again") }
fwrite(F, file.path(OUT_DIR, "provenance_files.csv")); print(F[, .(files = .N, GB = round(sum(bytes) / 1e9, 2), dates = paste(range(file_date), collapse = " to ")), by = .(made_by, source)])
