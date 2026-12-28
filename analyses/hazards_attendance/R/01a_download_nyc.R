# ============================================================
# 01a_download_nyc.R -- NYC Department of Education historical daily attendance by school (five
# files) and two school location files used to check the NCES match, all from NYC Open Data, no login.
# The v3 export address is used; the older rows.csv address returns HTTP 410. Each attendance CSV is
# checked against the row count the Socrata API reports. Files already on disk are kept.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
options(timeout = 3600)
get_file <- function(url, f) {
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(f)) { stopifnot(download.file(url, paste0(f, ".part"), mode = "wb", quiet = TRUE) == 0); file.rename(paste0(f, ".part"), f) }
  f
}
for (id in c("wg9x-4ke6", "p6h4-mpyy"))      # 2019-20 and 2017-18 school locations
  get_file(sprintf("https://data.cityofnewyork.us/resource/%s.csv?$limit=50000", id), file.path(RAW_DIR, "nyc_reference", paste0("school_locations_", id, ".csv")))
chk <- rbindlist(lapply(names(NYC_IDS), function(k) {
  id <- NYC_IDS[[k]]
  f <- get_file(sprintf("https://data.cityofnewyork.us/api/v3/views/%s/export.csv?accessType=DOWNLOAD", id), file.path(RAW_DIR, "nyc", paste0("nyc_daily_attendance_", k, "_", id, ".csv")))
  api <- jsonlite::fromJSON(sprintf("https://data.cityofnewyork.us/resource/%s.json?$select=count(*)", id))
  x <- fread(f, colClasses = "character")
  data.table(file = k, id = id, rows_csv = nrow(x), rows_api = as.integer(api[[1]]), columns = paste(names(x), collapse = "|"), downloaded = format(file.mtime(f), "%Y-%m-%d"))
}))
chk[, match := rows_csv == rows_api]
fwrite(chk, file.path(OUT_DIR, "nyc_download_check.csv")); print(chk); stopifnot(all(chk$match))
