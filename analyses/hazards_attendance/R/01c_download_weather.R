# ============================================================
# 01c_download_weather.R -- weather inputs that are not on disk.
#   PRISM 800 m daily tmax, 2010-2023 (same product as SchoolDistricts R/02 and R/13f, which
#     deleted the rasters). Each national file is cropped to a box around NYC and RI and deleted;
#     the crops are kept, one GeoTIFF per month, so points can be re-read without downloading.
#   PRISM 4 km daily tmin and precipitation, 2010-2023 (controls only), cropped the same way.
#   GHCN-Daily snowfall and snow depth: Central Park, LaGuardia, JFK, Providence.
# Usage: Rscript 01c_download_weather.R <tmax|tmin|ppt|ghcn> [years, e.g. 2010:2014]
# Finished months are skipped on a rerun.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
suppressPackageStartupMessages(library(terra))
options(timeout = 600)
a <- commandArgs(TRUE); v <- if (length(a)) a[1] else "all"; yrs <- if (length(a) > 1) eval(parse(text = a[2])) else 2010:2023
if (v == "all") {      # four R processes on separate years, then a check that every month is on disk
  jobs <- c("ghcn", paste("ppt", c("2010:2016", "2017:2023")), paste("tmin", c("2010:2016", "2017:2023")), paste("tmax", c("2010:2013", "2014:2017", "2018:2020", "2021:2023")))
  st <- unlist(parallel::mclapply(strsplit(jobs, " "), function(j) system2(file.path(R.home("bin"), "Rscript"), c(shQuote(file.path(HA_DIR, "R", "01c_download_weather.R")), j)), mc.cores = 4, mc.preschedule = FALSE))
  n <- vapply(c("tmax_800m", "tmin_4km", "ppt_4km"), function(k) length(list.files(file.path(RAW_DIR, "prism_box", k), "_\\d{4}-\\d{2}\\.tif$")), 1L); print(n)
  if (any(st != 0) || any(n != 168)) stop("weather files incomplete; rerun to retry")
  # every month must hold exactly its own days, with readable values
  bad <- unlist(lapply(c("tmax_800m", "tmin_4km", "ppt_4km"), function(k) Filter(function(f) { r <- rast(f); m <- sub(".*_(\\d{4}-\\d{2})\\.tif", "\\1", f)
    d <- seq(as.Date(paste0(m, "-01")), by = "day", length.out = 31); d <- d[format(d, "%Y-%m") == m]; !identical(names(r), format(d)) || anyNA(global(r, "max", na.rm = TRUE)[, 1]) },
    list.files(file.path(RAW_DIR, "prism_box", k), "_\\d{4}-\\d{2}\\.tif$", full.names = TRUE))))
  if (length(bad)) stop("damaged weather files: ", paste(bad, collapse = ", "))
  fwrite(data.table(product = names(n), months = n), file.path(RAW_DIR, "prism_box", "weather_complete.csv")); quit(save = "no")
}
if (v == "ghcn") {
  d <- file.path(RAW_DIR, "ghcn"); dir.create(d, showWarnings = FALSE)
  for (s in c("USW00094728", "USW00014732", "USW00094789", "USW00014765")) {
    f <- file.path(d, paste0(s, ".csv"))
    if (!file.exists(f)) download.file(paste0("https://www.ncei.noaa.gov/data/global-historical-climatology-network-daily/access/", s, ".csv"), f, quiet = TRUE)
  }
  quit(save = "no")
}
res <- if (v == "tmax") c("800m", "30s") else c("4km", "25m")
out <- file.path(RAW_DIR, "prism_box", paste0(v, "_", res[1])); dir.create(out, recursive = TRUE, showWarnings = FALSE)
tmp <- file.path(tempdir(), "p"); dir.create(tmp)
one <- function(d) {
  u <- sprintf("https://data.prism.oregonstate.edu/time_series/us/an/%s/%s/daily/%s/prism_%s_us_%s_%s.zip", res[1], v, format(d, "%Y"), v, res[2], format(d, "%Y%m%d"))
  z <- file.path(tmp, basename(u))
  for (k in 1:4) {
    ok <- tryCatch(download.file(u, z, mode = "wb", quiet = TRUE) == 0 && file.size(z) > 1e5, error = function(e) FALSE, warning = function(w) FALSE)
    if (ok) break
    Sys.sleep(20 * k)
  }
  if (!ok) return(NULL)
  ex <- file.path(tmp, format(d, "%Y%m%d")); unzip(z, exdir = ex)
  r <- crop(rast(list.files(ex, "\\.(tif|bil)$", full.names = TRUE)[1]), ext(BOX)) * 1
  names(r) <- format(d); unlink(c(z, ex), recursive = TRUE); r
}
for (y in yrs) for (m in 1:12) {
  f <- file.path(out, sprintf("%s_%d-%02d.tif", v, y, m)); if (file.exists(f)) next
  d0 <- as.Date(sprintf("%d-%02d-01", y, m)); days <- seq(d0, by = "day", length.out = 31); days <- days[format(days, "%m") == format(d0, "%m")]
  l <- lapply(days, function(d) { r <- one(d); Sys.sleep(0.5); r })
  if (any(vapply(l, is.null, TRUE))) { message(v, " ", y, "-", m, ": failed days, month not saved; rerun to retry"); next }
  writeRaster(rast(l), sub("\\.tif$", "_part.tif", f), overwrite = TRUE, gdal = "COMPRESS=DEFLATE"); file.rename(sub("\\.tif$", "_part.tif", f), f)
  message(format(Sys.time(), "%H:%M:%S "), basename(f))
}
