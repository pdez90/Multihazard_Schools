# ============================================================
# 11_download_edfacts_lea.R -- EDFacts chronic absence (FS195 / DG814) district (LEA) files, 2016-17 to 2018-19.
#
# ED Data Express publishes only district files for 2016-17 and 2018-19, not school files. Each zip is
# saved as downloaded, unpacked into a folder of its own, and listed with its checksum in
# data/raw/edfacts_lea/download_log.csv. Files already downloaded are kept.
# Run from SchoolDistricts:  Rscript ~/Downloads/hazards_national_schools/R/11_download_edfacts_lea.R
# ============================================================
HN <- path.expand(Sys.getenv("HN_DIR", "~/Downloads/hazards_national_schools"))
DEST <- file.path(HN, "data", "raw", "edfacts_lea"); dir.create(DEST, recursive = TRUE, showWarnings = FALSE)
BASE <- "https://eddataexpress.ed.gov/sites/default/files/data_download"
FILES <- c(SY1617 = "EID_5263/SY1617_FS195_DG814_LEA_data_files.zip",
           SY1718 = "EID_2525/SY1718_FS195_DG814_LEA_data_files.zip",
           SY1819 = "EID_5264/SY1819_FS195_DG814_LEA_data_files.zip")
options(timeout = 600)
log <- do.call(rbind, lapply(names(FILES), function(k) {
  url <- file.path(BASE, FILES[[k]]); z <- file.path(DEST, basename(url))
  if (!file.exists(z)) {
    part <- paste0(z, ".part")
    status <- tryCatch(download.file(url, part, mode = "wb", quiet = TRUE), error = function(e) stop("The site refused ", url, ": ", conditionMessage(e), call. = FALSE))
    if (status != 0 || rawToChar(readBin(part, "raw", 2)) != "PK") stop("Not a zip file: ", url, call. = FALSE)
    file.rename(part, z)
  }
  unzip(z, exdir = file.path(DEST, k), overwrite = FALSE)
  data.frame(school_year = k, url = url, file = basename(z), bytes = file.size(z), md5 = unname(tools::md5sum(z)), downloaded = format(file.mtime(z), "%Y-%m-%d %H:%M"))
}))
write.csv(log, file.path(DEST, "download_log.csv"), row.names = FALSE)
print(log[, c("file", "bytes", "md5")])
print(list.files(DEST, recursive = TRUE))
