# 01b_download_hrrr_smoke.R -- daily near-surface wildfire smoke over Colorado, NOAA HRRR-Smoke (3 km).
# HRRR carries smoke emitted by satellite-detected fires, so its 8 m smoke mass density (MASSDEN,
# kg/m3) is fire smoke only. Days are Colorado calendar days in Mountain Standard Time (UTC-7), the
# clock the monitor files use: the analyses at 09,12,15,18,21 UTC that day and 00,03,06 UTC the next
# (2 am to 11 pm). They are read by byte range, cropped to Colorado, averaged and saved as one GeoTIFF
# (layer 1 = mean smoke, layer 2 = hours used). Files that exist are skipped, so it can be restarted.
# A day is saved with fewer than eight hours only when NOAA has no file for the others. If a download fails, the day is not
# saved and the script stops at the end, so a rerun fetches it again. Step 02 decides how many hours a day needs.
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R"))
suppressMessages({ library(curl); library(terra); library(parallel) })
hd <- file.path(RAW_DIR, "hrrr_co_mst"); dir.create(hd, showWarnings = FALSE)
days <- rev(format(do.call(c, lapply(SCHOOL_YEARS, window_dates)), "%Y%m%d"))
one_hour <- function(d, h, dir) {
  u <- sprintf("https://noaa-hrrr-bdp-pds.s3.amazonaws.com/hrrr.%s/conus/hrrr.t%02dz.wrfsfcf00.grib2", d, h)
  for (k in 1:3) { ok <- tryCatch({
    i <- curl_fetch_memory(paste0(u, ".idx")); if (i$status_code == 404) return(NULL); if (i$status_code != 200) stop("index not read")
    L <- strsplit(rawToChar(i$content), "\n")[[1]]; m <- grep(":MASSDEN:8 m above ground:", L)[1]; if (is.na(m)) return(NULL)
    off <- as.numeric(vapply(strsplit(L, ":"), `[`, "", 2))
    b <- curl_fetch_memory(u, new_handle(range = sprintf("%.0f-%.0f", off[m], off[m + 1] - 1))); if (b$status_code != 206) stop("grib")
    f <- file.path(dir, sprintf("%02d.grib2", h)); writeBin(b$content, f)
    x <- rast(f); co <- ext(project(ext(-109.3, -101.8, 36.8, 41.2), "EPSG:4326", crs(x))); r <- crop(x, co) * 1; names(r) <- "smoke"; r }, error = function(e) { Sys.sleep(k); NULL })
    if (!is.null(ok)) return(ok) }
  NA }                                                   # NULL: NOAA has no such file; NA: the download failed
one_day <- function(d) { f <- file.path(hd, paste0(d, ".tif")); if (file.exists(f)) return(1L)
  dir <- tempfile(); dir.create(dir); on.exit(unlink(dir, recursive = TRUE))
  v <- lapply(c(9, 12, 15, 18, 21, 24, 27, 30), function(h) one_hour(format(as.Date(d, "%Y%m%d") + h %/% 24, "%Y%m%d"), h %% 24, dir))
  if (any(vapply(v, function(z) !is.null(z) && !inherits(z, "SpatRaster"), TRUE))) return(-1L)
  v <- Filter(Negate(is.null), v); if (!length(v)) return(0L)
  r <- rast(v); o <- c(mean(r, na.rm = TRUE), init(r[[1]], length(v))); names(o) <- c("smoke", "hours")
  t <- sub("\\.tif$", "_part.tif", f); writeRaster(o, t, overwrite = TRUE); file.rename(t, f); 1L }
r <- unlist(mclapply(days, one_day, mc.cores = as.integer(Sys.getenv("HRRR_CORES", "10")), mc.preschedule = FALSE))
cat("days requested", length(days), "saved", sum(file.exists(file.path(hd, paste0(days, ".tif")))), "\n")
if (any(r == 0)) cat("no smoke file at NOAA for", sum(r == 0), "days:", days[r == 0], "\n")
if (length(r) < length(days) || any(r == -1L)) stop("smoke downloads failed for ", length(days) - sum(r >= 0), " days; run this step again")
