# ============================================================
# 01_download_outcomes.R -- download the school-level outcome files and the school ID crosswalk.
#
#   CDE CMAS Math and ELA District and School Overall Results, springs 2015-2019 and 2021-2023
#   CDE Attendance and Truancy Rates by School, 2019-20 to 2022-23
#   CRDC chronic absenteeism and enrollment for Colorado schools (Urban Institute Education
#     Data Portal API), 2013-14, 2015-16, 2017-18 and 2020-21
#   NCES Common Core of Data school directory for Colorado (Urban Institute Education Data
#     Portal API), for the state school ID (seasch = "CDE district code-CDE school code")
#
# Files already present are not downloaded again. Every file is public; CDE files are
# downloaded from the links on CDE's data pages (see R/00_config.R for the pages and dates).
# ============================================================
source(file.path(Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado"), "R", "00_config.R"))
suppressPackageStartupMessages(library(jsonlite))
log_file <- file.path(LOG_DIR, "01_download_outcomes.log"); unlink(log_file)
options(timeout = max(600, getOption("timeout")))

# CDE's links redirect to its file host (resources.finalsite.net), which can refuse R's default
# client name. So each download tries R with a browser-like User-Agent first, then the system
# curl, and the log records why an attempt failed.
UA <- "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36"
try_r <- function(url, tmp) {
  tryCatch({
    suppressWarnings(download.file(url, tmp, mode = "wb", quiet = TRUE, method = "libcurl", headers = c(`User-Agent` = UA)))
    if (file.exists(tmp) && file.size(tmp) > 0) "" else "empty file"
  }, error = function(e) conditionMessage(e))
}
try_curl <- function(url, tmp) {
  curl <- Sys.which("curl")
  if (!nzchar(curl)) return("no system curl")
  out <- suppressWarnings(system2(curl, c("-sSL", "--fail", "--retry", "2", "-A", shQuote(UA), "-o", shQuote(tmp), shQuote(url)),
                                  stdout = TRUE, stderr = TRUE))
  st <- attr(out, "status")
  if (is.null(st) && file.exists(tmp) && file.size(tmp) > 0) "" else paste("curl:", paste(out, collapse = " "))
}
get_file <- function(url, dest) {
  if (file.exists(dest) && file.size(dest) > 0) return(invisible(dest))
  tmp <- paste0(dest, ".part"); why <- character()
  for (attempt in 1:2) {
    for (f in list(try_r, try_curl)) {
      unlink(tmp)
      msg <- f(url, tmp)
      # every CDE file here is an .xlsx (a zip archive); a web page instead means the link moved or was refused
      if (msg == "" && grepl("\\.xlsx$", dest) && !identical(readBin(tmp, "raw", 2), as.raw(c(0x50, 0x4b)))) {
        msg <- paste0("received a ", file.size(tmp), "-byte file that is not an Excel workbook: ",
                      substr(gsub("\\s+", " ", paste(readLines(tmp, n = 5, warn = FALSE), collapse = " ")), 1, 200))
      }
      if (msg == "") { file.rename(tmp, dest); say("downloaded ", basename(dest), " (", round(file.size(dest) / 1e6, 1), " MB)", log = log_file); return(invisible(dest)) }
      why <- c(why, msg); say("  attempt failed for ", basename(dest), ": ", msg, log = log_file)
    }
    Sys.sleep(5)
  }
  unlink(tmp)
  stop("could not download ", url, "\n  reasons: ", paste(unique(why), collapse = " | "),
       "\n  You can also save the file from that link in a browser as ", dest, " and run again.")
}

cde_dir <- file.path(RAW_DIR, "cde"); dir.create(cde_dir, showWarnings = FALSE)
# A copy saved from a browser into DOWNLOADS_DIR (under CDE's own file name) is used first.
from_downloads <- function(name, dest) {
  stem <- sub("\\.xlsx$", "", name)
  hits <- list.files(DOWNLOADS_DIR[dir.exists(DOWNLOADS_DIR)], paste0("^", gsub("([.()+\\[\\]^$])", "\\\\\\1", stem), "( \\(\\d+\\))?\\.xlsx$"), full.names = TRUE)
  hits <- hits[vapply(hits, function(h) identical(readBin(h, "raw", 2), as.raw(c(0x50, 0x4b))), logical(1))]
  if (!length(hits)) return(FALSE)
  file.copy(hits[1], dest, overwrite = TRUE)
  say("copied ", basename(hits[1]), " from ", dirname(hits[1]), " to ", basename(dest), log = log_file)
  TRUE
}
cde_files <- rbind(data.table(url = paste0(CDE_RM, CMAS_IDS), name = CMAS_NAMES[names(CMAS_IDS)],
                              dest = file.path(cde_dir, sprintf("cmas_ela_math_school_%s.xlsx", names(CMAS_IDS))),
                              what = paste("CMAS", names(CMAS_IDS))),
                   data.table(url = paste0(CDE_RM, ATT_IDS), name = ATT_NAMES[names(ATT_IDS)],
                              dest = file.path(cde_dir, sprintf("attendance_by_school_%s.xlsx", names(ATT_IDS))),
                              what = paste("Attendance", names(ATT_IDS))))
if (Sys.getenv("SKIP_CDE") != "1") {   # SKIP_CDE=1 is only for testing without access to CDE
  missing <- integer()
  for (i in seq_len(nrow(cde_files))) {
    f <- cde_files[i]
    if (file.exists(f$dest) && file.size(f$dest) > 0) next
    if (from_downloads(f$name, f$dest)) next
    ok <- tryCatch({ get_file(f$url, f$dest); TRUE }, error = function(e) FALSE)
    if (!ok) missing <- c(missing, i)
  }
  if (length(missing)) {
    msg <- paste0("CDE refused the scripted download of ", length(missing), " file(s). Open each link below in a browser ",
                  "and save it in ", DOWNLOADS_DIR[1], ", then run the same command again:\n",
                  paste(sprintf("  %-15s %s", cde_files$what[missing], cde_files$url[missing]), collapse = "\n"))
    say(msg, log = log_file)
    stop("missing CDE files (links above)", call. = FALSE)
  }
}

# ---------------- Urban Institute Education Data Portal ----------------
api_get <- function(url) {
  out <- list()
  while (!is.null(url) && length(url) && nzchar(url)) {
    for (attempt in 1:5) {
      d <- tryCatch(fromJSON(url, simplifyVector = TRUE), error = function(e) NULL)
      if (!is.null(d)) break
      Sys.sleep(5 * attempt)
    }
    if (is.null(d)) stop("Education Data Portal request failed: ", url)
    out[[length(out) + 1]] <- as.data.table(d$results)
    url <- d[["next"]]
  }
  rbindlist(out, fill = TRUE)
}
api <- "https://educationdata.urban.org/api/v1/schools"
urb_dir <- file.path(RAW_DIR, "urban"); dir.create(urb_dir, showWarnings = FALSE)
for (y in CRDC_YEARS) for (ep in c("chronic-absenteeism", "enrollment")) {
  f <- file.path(urb_dir, sprintf("crdc_%s_co_%d.csv", ep, y))
  if (file.exists(f)) next
  x <- api_get(sprintf("%s/crdc/%s/%d/race/sex/?fips=8&race=99&sex=99", api, ep, y))
  fwrite(x, f); say("CRDC ", ep, " ", y, ": ", nrow(x), " rows", log = log_file)
}
f <- file.path(urb_dir, sprintf("ccd_directory_co_%d.csv", CCD_YEAR))
if (!file.exists(f)) {
  x <- api_get(sprintf("%s/ccd/directory/%d/?fips=8", api, CCD_YEAR))
  fwrite(x[, .(year, ncessch, seasch, leaid, state_leaid, school_name, school_level, school_type, charter,
               lowest_grade_offered, highest_grade_offered, enrollment, latitude, longitude)], f)
  say("CCD directory ", CCD_YEAR, ": ", nrow(x), " schools", log = log_file)
}
# Earlier CCD years, so schools that closed or changed codes before 2022 can still be linked
for (y in c(2014, 2016, 2018, 2020)) {
  f <- file.path(urb_dir, sprintf("ccd_directory_co_%d.csv", y))
  if (file.exists(f)) next
  x <- api_get(sprintf("%s/ccd/directory/%d/?fips=8", api, y))
  fwrite(x[, .(year, ncessch, seasch, leaid, state_leaid, school_name, school_level, latitude, longitude)], f)
  say("CCD directory ", y, ": ", nrow(x), " schools", log = log_file)
}
say("downloads complete", log = log_file)
