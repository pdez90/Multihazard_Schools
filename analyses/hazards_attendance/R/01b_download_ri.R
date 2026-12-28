# ============================================================
# 01b_download_ri.R -- Rhode Island daily attendance reports by school (RIDE eRIDE, public page).
#
# The page shows one month at a time and only accepts a step to the previous or next month, so the
# script walks back from the current month to January 2010, and for each listed school day asks
# for the page's own spreadsheet export (a CSV: date, district, school, enrollment, absent,
# percent absent; "NR" = listed but not reported).
# One request at a time, at least 1 second apart. Every file is kept in data/raw/ri/daily, so a
# rerun continues where it stopped. The script stops if the site refuses (HTTP 401, 403, 429).
# ri_calendar.csv records, for every month, the days for which the site lists a report; a weekday
# that is not listed has no report at all.
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
suppressPackageStartupMessages({ library(httr2); library(xml2) })
day_dir <- file.path(RAW_DIR, "ri", "daily"); dir.create(day_dir, recursive = TRUE, showWarnings = FALSE)
cal_dir <- file.path(RAW_DIR, "ri", "calendar"); dir.create(cal_dir, showWarnings = FALSE)
log_file <- file.path(LOG_DIR, "01b_download_ri.log")
jar <- tempfile()
base_req <- function() request(ERIDE_URL) |> req_cookie_preserve(jar) |> req_timeout(120) |>
  req_user_agent("R httr2 (academic research download)") |> req_error(is_error = function(r) FALSE)
perform <- function(rq) {
  for (k in 1:4) {
    Sys.sleep(1)
    r <- tryCatch(req_perform(rq), error = function(e) NULL)
    if (!is.null(r)) {
      if (resp_status(r) %in% c(401, 403, 429)) { say("STOP: site refused, HTTP ", resp_status(r), log = log_file); quit(save = "no", status = 3) }
      if (resp_status(r) == 200) return(r)
    }
    Sys.sleep(10 * k)
  }
  NULL
}
hidden <- function(h) { n <- xml_find_all(h, "//input[@type='hidden']"); setNames(as.list(xml_attr(n, "value")), xml_attr(n, "name")) }
post <- function(f) perform(do.call(req_body_form, c(list(base_req()), f)))
month_of <- function(h) as.Date(paste("1", xml_text(xml_find_first(h, "//table[@class='TitleStyle']//td[2]"))), "%d %B %Y")
grid <- function(h) {
  x <- xml_find_all(h, "//table[@id='GridView1']//tr[td]")
  if (!length(x)) return(data.table(date = as.Date(character()), btn = character()))
  lab <- trimws(gsub("[\\s\u00a0]+", " ", xml_text(x), perl = TRUE))
  data.table(date = as.Date(lab, "%A, %B %d, %Y"),
             btn = vapply(x, function(z) xml_attr(xml_find_first(z, ".//input[contains(@src,'xls')]"), "name"), ""))[!is.na(date)]
}
start <- function() { r <- perform(base_req()); if (is.null(r)) stop("page not reachable"); resp_body_html(r) }
back  <- function(h) {
  a <- xml_attr(xml_find_first(h, "//a[@title='Go to the previous month']"), "href")
  f <- hidden(h); f$`__EVENTTARGET` <- "calDateSelection"; f$`__EVENTARGUMENT` <- sub(".*'(V[0-9-]+)'.*", "\\1", a)
  r <- post(f); if (is.null(r)) stop("month step failed at ", format(month_of(h), "%Y-%m")); resp_body_html(r)
}
h <- start(); n_new <- 0L; fails <- 0L
while (month_of(h) >= as.Date("2010-01-01")) {
  m <- month_of(h)
  if (m <= as.Date("2023-12-31")) {
    g <- grid(h)
    fwrite(g[, .(date)], file.path(cal_dir, paste0(format(m, "%Y-%m"), ".csv")))
    g <- g[!format(date, "%m") %in% "07"]
    for (i in seq_len(nrow(g))) {
      f_out <- file.path(day_dir, paste0(format(g$date[i], "%Y%m%d"), ".csv"))
      if (file.exists(f_out)) next
      f <- hidden(h); f[[paste0(g$btn[i], ".x")]] <- "5"; f[[paste0(g$btn[i], ".y")]] <- "5"
      r <- post(f); b <- if (is.null(r)) raw(0) else resp_body_raw(r)
      ok <- length(b) > 60 && grepl("AttendanceDate", rawToChar(head(b[b != as.raw(0)], 60)), fixed = TRUE)
      if (!ok) { fails <- fails + 1L; say(format(g$date[i]), ": no CSV returned (", length(b), " bytes)", log = log_file); next }
      writeBin(b, paste0(f_out, ".part")); file.rename(paste0(f_out, ".part"), f_out); n_new <- n_new + 1L
    }
    say(format(Sys.time(), "%H:%M:%S "), format(m, "%Y-%m"), ": ", nrow(g), " reports listed; new files so far ", n_new, "; failures ", fails, log = log_file)
  }
  h <- back(h)
}
say("RI download finished: ", length(list.files(day_dir, "\\.csv$")), " daily files; failures ", fails, log = log_file)
