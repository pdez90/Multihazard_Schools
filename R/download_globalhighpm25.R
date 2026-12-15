# ============================================================
# download_globalhighpm25.R
# GlobalHighPM2.5 v2 (Wei et al. 2023, Nat Commun 14, 8349, doi:10.1038/s41467-023-43862-3),
# daily 1 km global PM2.5, released as one Zenodo record per year (CC BY 4.0).
# For each monthly daily-product zip: download, check the Zenodo MD5, unzip, cut each day to
# the contiguous US (plus a 1 degree buffer) and save it as a GeoTIFF, then delete the global
# files. Resumable: finished months leave a marker and are skipped on rerun.
# Output: data/raw/globalhighpm25_conus/<year>/GHAP_PM2.5_D1K_<yyyymmdd>.tif (ug/m3)
# Years: GHPM25_YEARS (default 2021, 2022, then 2010-2020).
# ============================================================

source(here::here("R", "00_config.R"))
suppressPackageStartupMessages({ library(jsonlite); library(ncdf4); library(terra); library(tools) })

records <- c(`2010` = 21921054, `2011` = 21919863, `2012` = 21961612, `2013` = 21895945, `2014` = 21887944,
             `2015` = 21862153, `2016` = 21862241, `2017` = 10403497, `2018` = 10402824, `2019` = 10402723,
             `2020` = 10402639, `2021` = 10398385, `2022` = 10795661)   # links from the concept record 21975240
years <- if (nzchar(Sys.getenv("GHPM25_YEARS"))) eval(parse(text = Sys.getenv("GHPM25_YEARS"))) else c(2021, 2022, 2010:2020)

out_root <- file.path(RAW_DIR, "globalhighpm25_conus")
tmp_root <- file.path(RAW_DIR, "globalhighpm25_tmp")
dir.create(out_root, recursive = TRUE, showWarnings = FALSE)
dir.create(tmp_root, recursive = TRUE, showWarnings = FALSE)
bbox <- c(xmin = -126, xmax = -66, ymin = 23, ymax = 51)

crop_day <- function(nc_file, out_tif) {
  nc <- nc_open(nc_file); on.exit(nc_close(nc))
  var <- setdiff(names(nc$var), c("lon", "lat", "crs"))[1]
  lon <- ncvar_get(nc, "lon"); lat <- ncvar_get(nc, "lat")
  ix <- which(lon >= bbox["xmin"] & lon <= bbox["xmax"]); iy <- which(lat >= bbox["ymin"] & lat <= bbox["ymax"])
  vd <- vapply(nc$var[[var]]$dim, function(d) d$name, "")
  start <- rep(1L, length(vd)); count <- rep(1L, length(vd))      # extra dims (time) take one step
  start[vd == "lon"] <- min(ix); count[vd == "lon"] <- length(ix)
  start[vd == "lat"] <- min(iy); count[vd == "lat"] <- length(iy)
  v <- ncvar_get(nc, var, start = start, count = count, collapse_degen = TRUE)
  vd <- vd[vd %in% c("lon", "lat")]
  m <- if (vd[1] == "lon") t(v) else v
  la <- lat[min(iy):max(iy)]; lo <- lon[min(ix):max(ix)]
  if (la[1] < la[length(la)]) m <- m[nrow(m):1, , drop = FALSE]
  rx <- abs(diff(range(lo))) / (length(lo) - 1); ry <- abs(diff(range(la))) / (length(la) - 1)
  r <- rast(m, crs = "EPSG:4326", extent = ext(min(lo) - rx / 2, max(lo) + rx / 2, min(la) - ry / 2, max(la) + ry / 2))
  writeRaster(r, out_tif, overwrite = TRUE, datatype = "FLT4S", gdal = c("COMPRESS=DEFLATE", "PREDICTOR=3"))
  units <- nc$var[[var]]$units
  if (!is.null(units) && !grepl("g", units)) warning("Unexpected units in ", basename(nc_file), ": ", units)
}

fetch <- function(url, dest, md5) {
  for (i in 1:6) {
    if (file.exists(dest) && md5sum(dest) == md5) return(TRUE)
    system2("curl", c("-sS", "-L", "-C", "-", "--retry", "5", "--retry-delay", "15", "-o", shQuote(dest), shQuote(url)))
    if (file.exists(dest) && md5sum(dest) == md5) return(TRUE)
    if (i >= 3) unlink(dest)
    Sys.sleep(30 * i)
  }
  FALSE
}

for (y in years) {
  rec <- NULL
  for (i in 1:10) {   # the Zenodo API sometimes times out
    rec <- tryCatch(fromJSON(sprintf("https://zenodo.org/api/records/%d", records[[as.character(y)]])), error = function(e) NULL)
    if (!is.null(rec)) break
    Sys.sleep(60 * i)
  }
  if (is.null(rec)) { message(y, ": Zenodo record not reachable, skipped"); next }
  f <- as.data.frame(rec$files)
  f <- f[grepl("_D1K_", f$key), ]
  f <- f[order(f$key), ]
  ydir <- file.path(out_root, y); dir.create(ydir, showWarnings = FALSE)
  message(y, ": record ", rec$id, ", ", nrow(f), " monthly zips, ", round(sum(f$size) / 1e9, 1), " GB")
  for (i in seq_len(nrow(f))) {
    marker <- file.path(ydir, paste0(f$key[i], ".done"))
    if (file.exists(marker)) next
    z <- file.path(tmp_root, f$key[i]); t0 <- Sys.time()
    ok <- fetch(f$links$self[i], z, sub("^md5:", "", f$checksum[i]))
    if (!ok) { message("  FAILED ", f$key[i]); next }
    ex <- file.path(tmp_root, sub("\\.zip$", "", f$key[i])); unlink(ex, recursive = TRUE)
    unzip(z, exdir = ex)
    ncs <- list.files(ex, "\\.nc$", recursive = TRUE, full.names = TRUE)
    for (n in ncs) {
      d <- regmatches(basename(n), regexpr("\\d{8}", basename(n)))
      crop_day(n, file.path(ydir, sprintf("GHAP_PM2.5_D1K_%s.tif", d)))
    }
    ntif <- length(list.files(ydir, sprintf("_%s\\d{2}\\.tif$", substr(sub(".*_D1K_(\\d{6}).*", "\\1", f$key[i]), 1, 6))))
    if (ntif == length(ncs) && length(ncs) >= 28) {
      writeLines(c(f$checksum[i], format(Sys.time())), marker)
      unlink(c(z, ex), recursive = TRUE)
      message("  ", f$key[i], ": ", length(ncs), " days cropped in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
    } else message("  ", f$key[i], ": only ", ntif, " of ", length(ncs), " days written, kept for rerun")
  }
}
message("Done: ", paste(years, collapse = " "))
