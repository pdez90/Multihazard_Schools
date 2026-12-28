# ============================================================
# 20_replication_download.R -- REPLICATION of Lim et al. 2026 (Environment International, doi:10.1016/j.envint.2026.110299). Extra inputs:
#   hourly temperature and dew point at the three NYC airport / park stations (NOAA global-hourly, NCEI access service), Sep 2011 - Jun 2019
#   NYC DOE demographic snapshots with enrollment by grade (NYC Open Data), 2006-12, 2013-18 and 2014-19
#   census tracts (TIGER 2019, 2010 tracts); tract-level smoke PM2.5 of Childs et al. 2022 (the authors' public folder, linked from
#   github.com/echolab-stanford/daily-10km-smokePM), 2006-2020. The tract file is optional: without it, step 21 averages the 10 km cells over tracts.
# Files already on disk are kept.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R")); suppressPackageStartupMessages(library(httr2))
D <- file.path(RAW_DIR, "replication"); dir.create(D, showWarnings = FALSE)
get_ <- function(u, f, to = 600) { if (file.exists(f)) return(TRUE); p <- paste0(f, ".part"); ok <- tryCatch({ request(u) |> req_user_agent("R httr2") |> req_headers(`Accept-Encoding` = "identity") |> req_timeout(to) |> req_retry(max_tries = 4, backoff = function(i) 10 * i, retry_on_failure = TRUE) |> req_perform(path = p); TRUE }, error = function(e) { message(basename(f), ": ", conditionMessage(e)); FALSE }); if (ok) file.rename(p, f); ok }
ST <- c(JFK = "74486094789", LGA = "72503014732", NYC = "72505394728"); ok <- TRUE
for (s in names(ST)) for (y in 2011:2019) ok <- get_(sprintf("https://www.ncei.noaa.gov/access/services/data/v1?dataset=global-hourly&stations=%s&startDate=%d-01-01&endDate=%d-12-31&dataTypes=TMP,DEW&format=csv", ST[[s]], y, y), file.path(D, sprintf("hourly_%s_%d.csv", s, y))) && ok
for (i in c("ihfw-zy9j", "s52a-8aq6", "45j8-f6um")) ok <- get_(sprintf("https://data.cityofnewyork.us/resource/%s.csv?$limit=50000", i), file.path(D, paste0("snapshot_", i, ".csv"))) && ok
ok <- get_("https://www2.census.gov/geo/tiger/TIGER2019/TRACT/tl_2019_36_tract.zip", file.path(D, "tl_2019_36_tract.zip")) && ok
stopifnot(ok)
if (!get_("https://www.dropbox.com/sh/uw81pu5eh6o4q5v/AACZJplCr-EiLruAIFn0nm5Na?dl=1", file.path(D, "childs_tract_smoke.zip"), 3600)) message("tract-level smoke file not downloaded; step 21 will use the 10 km cells")
f <- list.files(D, full.names = TRUE); fwrite(data.table(file = basename(f), mb = round(file.size(f) / 1e6, 2)), file.path(OUT_DIR, "replication_downloads.csv")); print(fread(file.path(OUT_DIR, "replication_downloads.csv")))
# gnm (the paper's package) goes into a separate library, used only to check fixest::fepois against it
RL <- file.path(HA_DIR, "rlib"); dir.create(RL, showWarnings = FALSE)
if (!requireNamespace("gnm", lib.loc = c(RL, .libPaths()), quietly = TRUE)) install.packages("gnm", lib = RL, repos = "https://cloud.r-project.org", quiet = TRUE)
