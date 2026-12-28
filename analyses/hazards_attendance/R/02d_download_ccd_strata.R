# 02d_download_ccd_strata.R -- FOLLOW-UP. School characteristics for the stratified models (step 12), NYC and RI, 2009-2023:
# free / reduced-price lunch, direct certification, locale and enrollment (CCD directory) and enrollment by race/ethnicity
# (CCD enrollment, all grades, both sexes), from the Urban Institute Education Data Portal API (year = fall of the school year).
# Requests run one after another: forked R processes crash when they use the network on macOS.
# One file per year and state in data/raw/ccd_strata/, so an interrupted run resumes.
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
suppressPackageStartupMessages(library(httr2)); D <- file.path(RAW_DIR, "ccd_strata"); dir.create(D, showWarnings = FALSE)
ids <- unique(fread(file.path(RAW_DIR, "ccd_directory_nyc_ri_2009_2023.csv"), colClasses = "character")$ncessch); U <- "https://educationdata.urban.org/api/v1/schools/ccd/"
pull <- function(url) { out <- list(); while (!is.null(url)) { r <- request(url) |> req_user_agent("R httr2") |> req_timeout(150) |> req_retry(max_tries = 6, backoff = function(i) 8 * i, retry_on_failure = TRUE, is_transient = function(x) resp_status(x) %in% c(429, 500, 502, 503, 504)) |> req_perform() |> resp_body_json(simplifyVector = TRUE)
  out[[length(out) + 1]] <- as.data.table(r$results); url <- r[["next"]] }; rbindlist(out, fill = TRUE) }
V <- c("year", "ncessch", "leaid", "school_level", "enrollment", "free_lunch", "reduced_price_lunch", "free_or_reduced_price_lunch", "direct_certification", "lunch_program", "urban_centric_locale")
g <- CJ(kind = c("directory", "race"), s = c(36, 44), y = 2009:2023); g[, f := file.path(D, sprintf("%s_%d_%d.csv", kind, s, y))]
ok <- lapply(which(!file.exists(g$f)), function(i) tryCatch({ x <- pull(if (g$kind[i] == "directory") sprintf("%sdirectory/%d/?fips=%d", U, g$y[i], g$s[i]) else sprintf("%senrollment/%d/grade-99/race/?fips=%d&sex=99", U, g$y[i], g$s[i]))
  if (!nrow(x)) { message("no rows: ", g$f[i]); return(FALSE) }; x <- x[ncessch %in% ids]; fwrite(x[, intersect(if (g$kind[i] == "directory") V else c("year", "ncessch", "race", "enrollment"), names(x)), with = FALSE], g$f[i]); TRUE }, error = function(e) { message(g$f[i], ": ", conditionMessage(e)); FALSE }))
g[, got := file.exists(f)]; print(g[got == FALSE, .(kind, s, y)]); options(width = 180)
a <- rbindlist(lapply(g[kind == "directory" & got, f], fread, colClasses = list(character = c("ncessch", "leaid"))), fill = TRUE)
print(a[, .(schools = .N, frpl_ok = sum(free_or_reduced_price_lunch >= 0, na.rm = TRUE), dc_ok = if ("direct_certification" %in% names(a)) sum(direct_certification >= 0, na.rm = TRUE) else NA_integer_, locale_ok = sum(urban_centric_locale > 0, na.rm = TRUE), pct = round(100 * sum(free_or_reduced_price_lunch[free_or_reduced_price_lunch >= 0 & enrollment > 0], na.rm = TRUE) / sum(enrollment[free_or_reduced_price_lunch >= 0 & enrollment > 0], na.rm = TRUE), 1)), by = .(st = substr(ncessch, 1, 2), year)][order(st, year)])
if (any(!g$got)) stop("some years are missing; run again")
fwrite(g[, .(kind, fips = s, year = y, file = basename(f), date = format(file.mtime(f), "%Y-%m-%d"))], file.path(D, "complete.csv"))
