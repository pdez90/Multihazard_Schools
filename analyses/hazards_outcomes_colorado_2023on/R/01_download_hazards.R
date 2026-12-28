# 01_download_hazards.R -- daily hazard inputs (no login needed).
#   NOAA nClimGrid-Daily v1-0-0 (about 5 km): daily tmax. 2010-2014 May-Sep sets each school's
#     95th percentile (October too, because the high of 30 September is in the file labelled 1 October); July 2022 onward is the study period
#   EPA AirNow daily monitor files: PM2.5 24-h mean and ozone 8-h maximum
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R"))
library(jsonlite); library(curl); options(timeout = 600)
read_api <- function(u) { for (k in 1:5) { j <- tryCatch(fromJSON(u), error = function(e) NULL); if (!is.null(j)) return(j); Sys.sleep(5 * k) }; stop('API failed: ', u) }
# The servers drop some requests when many run at once, so files are fetched 40 at a time and
# whatever failed is tried again, up to 8 rounds.
get_all <- function(urls, dest) {
  for (round in 1:8) { todo <- which(!file.exists(dest) | file.size(dest) == 0); if (!length(todo)) break
    for (k in split(todo, ceiling(seq_along(todo) / 40))) {
      r <- multi_download(urls[k], paste0(dest[k], ".part"), progress = FALSE, multiplex = FALSE)
      ok <- r$success %in% TRUE & r$status_code %in% 200; file.rename(r$destfile[ok], dest[k][ok]); unlink(r$destfile[!ok]) } }
  miss <- !file.exists(dest); cat(sum(!miss), "present,", sum(miss), "missing\n"); if (any(miss)) print(urls[miss]) }
ym <- c(outer(2010:2014, 5:10, function(y, m) sprintf("%d%02d", y, m)), format(seq(as.Date("2022-07-01"), as.Date("2026-06-01"), by = "month"), "%Y%m"))
nc <- file.path(RAW_DIR, "nclimgrid"); dir.create(nc, showWarnings = FALSE)
get_all(sprintf("https://noaa-nclimgrid-daily-pds.s3.amazonaws.com/access/grids/%s/ncdd-%s-grd-scaled.nc", substr(ym, 1, 4), ym), file.path(nc, paste0(ym, ".nc")))
an <- file.path(RAW_DIR, "airnow"); dir.create(an, showWarnings = FALSE)
dd <- format(seq(as.Date("2022-08-01"), as.Date("2026-06-30"), by = "day"), "%Y%m%d")
get_all(sprintf("https://s3-us-west-1.amazonaws.com//files.airnowtech.org/airnow/%s/%s/daily_data_v2.dat", substr(dd, 1, 4), dd), file.path(an, paste0(dd, ".dat")))
