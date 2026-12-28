# ============================================================
# 01_download.R -- CDC "Prolonged Unplanned School Closures: USA, 2011-2019" from the public Socrata API.
# Writes the CSV as served, its metadata, and data/raw/cdc/sources.csv (URL, date, MD5, rows).
# ============================================================
source(file.path(Sys.getenv("SC_DIR", "~/Downloads/hazards_storm_closures"), "R", "00_config.R")); options(timeout = 300)
u <- c(sprintf("https://data.cdc.gov/resource/%s.csv?$limit=50000&$order=uniqueid", CDC_ID), sprintf("https://data.cdc.gov/api/views/%s.json", CDC_ID)); f <- c(CDC_CSV, CDC_META)
for (i in 1:2) if (!file.exists(f[i])) { t <- paste0(f[i], ".part"); stopifnot(download.file(u[i], t, mode = "wb", quiet = TRUE) == 0); file.rename(t, f[i]) }
x <- fread(CDC_CSV, colClasses = "character"); stopifnot(nrow(x) > 2000, uniqueN(x$uniqueid) == nrow(x))
fwrite(data.table(file = basename(f), url = u, downloaded = format(file.mtime(f)), md5 = unname(tools::md5sum(f)), bytes = file.size(f), rows = c(nrow(x), NA)), file.path(RAW_DIR, "cdc", "sources.csv")); print(fread(file.path(RAW_DIR, "cdc", "sources.csv")))
