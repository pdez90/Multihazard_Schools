# download_aqs_events.R: EPA AQS pre-generated files, 2010-2023. Daily PM2.5 (88502) and ozone (44201), with the Event Type
# column, and hourly PM2.5 (88101, 88502) and ozone, whose Qualifier column carries the fire codes. No registration needed.
# Files already in data/raw/aqs_events are kept.

source(here::here("R", "download_helpers.R"))

out <- here::here("data", "raw", "aqs_events")
g <- expand.grid(year = 2010:2023, set = c("daily_88502", "daily_44201", "hourly_88101", "hourly_88502", "hourly_44201"), stringsAsFactors = FALSE)
f <- sprintf("%s_%d.zip", g$set, g$year)
ok <- vapply(f, function(x) fetch(paste0("https://aqs.epa.gov/aqsweb/airdata/", x), file.path(out, x)), NA)
finish(ok, "EPA AQS event files")
