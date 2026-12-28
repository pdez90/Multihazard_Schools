# ============================================================
# download_pm25.R
# Daily total PM2.5 inputs for R/03f_pm25_products.R and R/15e_pm25_products.R.
#   ushighpm25  USHighPM2.5 daily 1 km zips, 2010-2020, Zenodo doi:10.5281/zenodo.7884640
#               (CC BY 4.0), checked against Zenodo's MD5s. About 16 GB.
#   nacr        NACR 1.0 daily total PM2.5 NetCDF, 2010-2021, plus the provider README,
#               GMU Dataverse doi:10.13021/ORC2020/PME0RX, checked against Dataverse MD5s. About 2 GB.
#   aqs         EPA AQS pre-generated daily PM2.5 files (parameter 88101), 2010-2023.
# GlobalHighPM2.5 has its own script (R/download_globalhighpm25.R).
# Files that already pass their check are skipped.
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(jsonlite); library(tools) })

fetch <- function(url, dest, md5 = NA) {
  ok <- function() file.exists(dest) && (is.na(md5) || md5sum(dest) == md5)
  for (i in 1:6) {
    if (ok()) return(TRUE)
    system2("curl", c("-sS", "-L", "-C", "-", "--retry", "5", "--retry-delay", "15", "-o", shQuote(dest), shQuote(url)))
    if (ok()) return(TRUE)
    if (i >= 3) unlink(dest)
    Sys.sleep(30 * i)
  }
  FALSE
}
failed <- character(0)
report <- function(name, ok) { message(name, if (ok) " ok" else " FAILED"); if (!ok) failed <<- c(failed, name) }
what <- commandArgs(trailingOnly = TRUE)
if (!length(what)) what <- c("ushighpm25", "nacr", "aqs")

if ("ushighpm25" %in% what) {
  d <- file.path(RAW_DIR, "ushighpm25"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  f <- as.data.frame(fromJSON("https://zenodo.org/api/records/7884640")$files)
  f <- f[grepl("^USHAP_PM2.5_D1K_20(1[0-9]|20)_V1\\.zip$", f$key), ]
  for (i in seq_len(nrow(f)))
    report(f$key[i], fetch(f$links$self[i], file.path(d, f$key[i]), sub("^md5:", "", f$checksum[i])))
}

if ("nacr" %in% what) {
  d <- file.path(RAW_DIR, "nacr_pm25"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  v <- fromJSON("https://dataverse.orc.gmu.edu/api/datasets/:persistentId/?persistentId=doi:10.13021/ORC2020/PME0RX")$data$latestVersion$files$dataFile
  v <- v[grepl("PM25_TOT_surface_AQF5X_20(1[0-9]|2[01])_daily|^README", v$filename), ]
  for (i in seq_len(nrow(v)))
    report(v$filename[i], fetch(sprintf("https://dataverse.orc.gmu.edu/api/access/datafile/%d", v$id[i]), file.path(d, v$filename[i]), v$md5[i]))
}

if ("aqs" %in% what) {
  d <- file.path(RAW_DIR, "aqs"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  for (y in 2010:2023) {
    z <- file.path(d, sprintf("daily_88101_%d.zip", y))
    if (!file.exists(z)) fetch(sprintf("https://aqs.epa.gov/aqsweb/airdata/daily_88101_%d.zip", y), z)
    report(basename(z), file.exists(z) && file.size(z) > 0)
  }
}
if (length(failed)) stop(length(failed), " files failed, run again: ", paste(failed, collapse = ", "))
