# download_no2_sedac.R: NASA SEDAC AQDH v1.10 (Di et al.) GeoTIFF zips. Needs a free Earthdata login saved in ~/.netrc.
# No credentials are stored or printed here.
#   Rscript R/download_no2_sedac.R annual       annual NO2 and PM2.5 (2000-2016, one zip each)
#   Rscript R/download_no2_sedac.R daily_pm25   daily PM2.5, one zip per month, 2010-2016
#   Rscript R/download_no2_sedac.R daily_no2    daily NO2 (1-hour maximum), one zip per month, 2010-2016
# The daily sets are large, so the script stops when less than 100 GB of disk is free.

source(here::here("R", "download_helpers.R"))

what <- commandArgs(trailingOnly = TRUE)
if (length(what) != 1 || !what %in% c("annual", "daily_pm25", "daily_no2")) stop("Say annual, daily_pm25 or daily_no2")
if (!file.exists("~/.netrc")) stop("Save your Earthdata login in ~/.netrc first (machine urs.earthdata.nasa.gov)")

out <- here::here("data", "raw", "sedac_aqdh")
base <- "https://data.earthdata.nasa.gov/nasa-earth/human-dimensions/sedac-root/downloads/data/aqdh"
no2 <- "aqdh-no2-concentrations-contiguous-us-1-km-v1-10-2000-2016"
pm <- "aqdh-pm2-5-concentrations-contiguous-us-1-km-v1-10-2000-2016"

cookies <- tempfile()
login <- function() curl::new_handle(netrc = 1L, followlocation = TRUE, cookiefile = cookies, cookiejar = cookies)   # netrc 1: use the saved login where a server asks
free_gb <- function() { x <- system2("df", c("-Pk", shQuote(here::here())), stdout = TRUE); as.numeric(strsplit(x[length(x)], " +")[[1]][4]) / 1024^2 }
get_zip <- function(set, part, dir) fetch(sprintf("%s/%s/%s-%s-geotiff.zip", base, set, set, part), file.path(out, dir, sprintf("%s-%s-geotiff.zip", set, part)), handle = login, tries = 5)

if (what == "annual") {
  ok <- c(get_zip(no2, "annual", "no2"), get_zip(pm, "annual", "pm25"))
} else {
  set <- if (what == "daily_pm25") pm else no2; dir <- if (what == "daily_pm25") "pm25/daily" else "no2/daily"
  months <- sprintf("%d%02d", rep(2010:2016, each = 12), rep(1:12, times = 7))
  ok <- vapply(months, function(m) { if (free_gb() < 100) stop("Stopped: less than 100 GB free"); get_zip(set, m, dir) }, NA)
}
finish(ok, what)
