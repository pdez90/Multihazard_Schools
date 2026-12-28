# 00b_download_schools.R -- NCES CCD directory (Urban Institute API): school coordinates and CDE codes, 2022-2024
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R"))
library(jsonlite); library(curl); options(timeout = 600)
read_api <- function(u) { for (k in 1:5) { j <- tryCatch(fromJSON(u), error = function(e) NULL); if (!is.null(j)) return(j); Sys.sleep(5 * k) }; stop('API failed: ', u) }
urb <- file.path(RAW_DIR, "ccd"); dir.create(urb, showWarnings = FALSE)
invisible(parallel::mclapply(2022:2024, function(y) { f <- file.path(urb, sprintf("ccd_co_%d.csv", y)); if (!file.exists(f)) {
  u <- sprintf("https://educationdata.urban.org/api/v1/schools/ccd/directory/%d/?fips=8", y); o <- list()
  while (length(u) && !is.null(u)) { j <- read_api(u); o[[length(o) + 1]] <- as.data.table(j$results); u <- j[["next"]] }
  fwrite(rbindlist(o, fill = TRUE)[, .(year, ncessch, seasch, leaid, state_leaid, lea_name, school_name, latitude, longitude, school_level, school_status, charter, virtual, enrollment, free_or_reduced_price_lunch, county_code)], f) }  }, mc.cores = 3))
