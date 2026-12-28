# ============================================================
# download_smoke_alt.R
# Downloads the alternative smoke PM2.5 products for the smoke data comparison into
# data/raw/smoke_alt/<dataset>/ and writes a README in each folder.
#
#   Rscript R/download_smoke_alt.R hu_gfed   # Hu et al. 2025 ESSD, GFED4.1s version, 2010-2023
#   Rscript R/download_smoke_alt.R hu_qfed   # Hu et al. 2025 ESSD, QFED2.5 version, 2010-2023
#   Rscript R/download_smoke_alt.R qiu       # Qiu et al. 2024 ES&T, Dropbox folder (GEOS-Chem, CMAQ, ML)
#   Rscript R/download_smoke_alt.R hms       # NOAA HMS smoke plume polygons, 2010-2023
#
# Zenodo files are checked against the MD5 checksums the repository publishes. Every
# download resumes with the curl R package, so the script can be stopped and started again.
# Wilkins and Connolly (2024, Dryad doi:10.5061/dryad.sxksn03b3) is not here, because
# Dryad refuses scripted downloads. Download its yearly *_fireonly.tif files by hand
# from https://doi.org/10.5061/dryad.sxksn03b3 into data/raw/smoke_alt/wilkins_connolly_2024/.
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages(library(jsonlite))

ALT_DIR <- file.path(RAW_DIR, "smoke_alt")
YEARS <- 2010:2023
# HU_YEARS (e.g. "2010:2013") limits the Hu et al. download to some years, so several
# processes can fetch different years at once.
HU_YEARS <- if (nzchar(Sys.getenv("HU_YEARS"))) eval(parse(text = Sys.getenv("HU_YEARS"))) else YEARS

md5_ok <- function(path, md5) file.exists(path) && identical(unname(tools::md5sum(path)), md5)

fetch <- function(url, dest, md5 = NA) {
  if (file.exists(dest) && (is.na(md5) || md5_ok(dest, md5))) {
    message(format(Sys.time()), "  ok (already complete): ", basename(dest)); return(invisible(dest))
  }
  part <- paste0(dest, ".part")
  for (attempt in 1:5) {
    message(format(Sys.time()), "  downloading ", basename(dest), " (attempt ", attempt, ")")
    res <- tryCatch(curl::multi_download(url, part, resume = TRUE, progress = FALSE,
                                         useragent = "SchoolDistricts research download"),
                    error = function(e) data.frame(success = FALSE, status_code = NA))
    # multi_download reports success for any HTTP reply, so check the status too. 206 is a
    # resumed download and 416 means the partial file was already complete.
    status <- if (isTRUE(res$success[1]) && isTRUE(res$status_code[1] %in% c(200, 206, 416))) 0L else 1L
    if (status == 0 && (is.na(md5) || md5_ok(part, md5))) {
      file.rename(part, dest)
      message(format(Sys.time()), "  done: ", basename(dest), " (", round(file.info(dest)$size / 1e6, 1), " MB)")
      return(invisible(dest))
    }
    if (status == 0) { message("  checksum mismatch, restarting ", basename(dest)); unlink(part) }
    Sys.sleep(30 * attempt)
  }
  warning("Could not download ", url)
  invisible(NULL)
}

write_readme <- function(dir, lines) {
  writeLines(c(lines, "", paste("Accessed:", format(Sys.Date()))), file.path(dir, "README.md"))
}

hu <- function(version = c("gfed", "qfed")) {
  version <- match.arg(version)
  rec <- c(gfed = "15493914", qfed = "15496596")[[version]]
  dir <- file.path(ALT_DIR, paste0("hu_2025_", version))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  js <- fromJSON(sprintf("https://zenodo.org/api/records/%s", rec), simplifyVector = FALSE)
  write_readme(dir, c(
    sprintf("# Hu et al. (2025) fire-sourced PM2.5, %s version", toupper(version)),
    "",
    "Hu, Y., Tian, C., Yue, X., Lei, Y., Cao, Y., Xu, R., and Guo, Y. (2025). Global high-resolution fire-sourced PM2.5",
    "concentrations for 2000-2023. Earth System Science Data 17, 3741-3756. https://doi.org/10.5194/essd-17-3741-2025",
    sprintf("Data: Zenodo record %s, https://doi.org/10.5281/zenodo.%s. License: CC BY 4.0.", rec, rec),
    "Global, daily, 0.25 degree, GEOS-Chem with machine-learning bias correction. Fire-sourced PM2.5 includes all",
    "fire emissions in the inventory (wildfires, prescribed burns and agricultural burning).",
    "Only 2010-2023 were downloaded."))
  for (f in js$files) {
    y <- as.integer(substr(f$key, 1, 4))
    if (!y %in% HU_YEARS) next
    fetch(f$links$self, file.path(dir, f$key), sub("^md5:", "", f$checksum))
  }
}

qiu <- function() {
  dir <- file.path(ALT_DIR, "qiu_2024")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  write_readme(dir, c(
    "# Qiu et al. (2024) smoke PM2.5 from chemical transport and machine learning models",
    "",
    "Qiu, M., Kelp, M., Heft-Neal, S., Jin, X., Gould, C. F., Tong, D. Q., and Burke, M. (2024). Evaluating chemical",
    "transport and machine learning models for wildfire smoke PM2.5: Implications for assessment of health impacts.",
    "Environmental Science & Technology. https://doi.org/10.1021/acs.est.4c05922",
    "Data: Dropbox folder linked from https://github.com/mhqiu/smokePM_mortality_evaluate (MIT license).",
    "Daily GEOS-Chem, CMAQ and machine-learning smoke PM2.5 regridded to the Childs et al. 10 km grid."))
  url <- "https://www.dropbox.com/scl/fo/lcfulvl4mhym0lanb1n8g/AG_0M2T5mBMAu-JxhydMW38?rlkey=nembvraooos85bn4u3o9w1ico&dl=1"
  z <- file.path(dir, "qiu_2024_dropbox.zip")
  fetch(url, z)
  if (file.exists(z)) utils::unzip(z, exdir = dir)
}

hms <- function() {
  dir <- file.path(ALT_DIR, "noaa_hms")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  write_readme(dir, c(
    "# NOAA Hazard Mapping System (HMS) smoke plume polygons",
    "",
    "NOAA NESDIS Office of Satellite and Product Operations. Hazard Mapping System Fire and Smoke Product.",
    "https://www.ospo.noaa.gov/products/land/hms.html. Daily shapefiles from",
    "https://satepsanone.nesdis.noaa.gov/pub/FIRE/web/HMS/Smoke_Polygons/Shapefile/. US government work, public domain.",
    "Analysts draw smoke plumes from satellite imagery and label them light, medium or heavy. Plumes show smoke in",
    "the air column, not necessarily at the surface."))
  for (d in seq(as.Date(sprintf("%d-01-01", min(YEARS))), as.Date(sprintf("%d-12-31", max(YEARS))), by = "day")) {
    d <- as.Date(d)
    yy <- format(d, "%Y"); mm <- format(d, "%m")
    f <- sprintf("hms_smoke%s.zip", format(d, "%Y%m%d"))
    sub <- file.path(dir, yy); dir.create(sub, showWarnings = FALSE)
    dest <- file.path(sub, f)
    if (file.exists(dest)) next
    url <- sprintf("https://satepsanone.nesdis.noaa.gov/pub/FIRE/web/HMS/Smoke_Polygons/Shapefile/%s/%s/%s", yy, mm, f)
    res <- tryCatch(curl::curl_download(url, dest, quiet = TRUE), error = function(e) NULL)
    if (is.null(res)) { unlink(dest); cat(format(d), "\n", file = file.path(dir, "missing_days.txt"), append = TRUE) }
  }
}

args <- commandArgs(trailingOnly = TRUE)
for (a in args) switch(a, hu_gfed = hu("gfed"), hu_qfed = hu("qfed"), qiu = qiu(), hms = hms(),
                       stop("Unknown dataset: ", a))
