# 02e_download_cooling.R -- FOLLOW-UP. Public NYC school air-conditioning reports (NYC Council budget site), kept as downloaded.
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R"))
D <- file.path(RAW_DIR, "cooling"); dir.create(D, showWarnings = FALSE); B <- "https://council.nyc.gov/budget/wp-content/uploads/sites/54/"
u <- c("nyc_ac_2016_10.pdf" = "2016/06/October-2016_Air-Conditioning-Report.pdf", "nyc_ac_2017_01.pdf" = "2016/06/2017-January_Semi-Annual-DOE-Air-Conditioning-Report.pdf", "nyc_ac_2021_02_summary1.pdf" = "2021/02/Department-of-Education-%E2%80%93-Air-Conditioning-Report-Summary-1-of-2.pdf")
for (i in names(u)) if (!file.exists(file.path(D, i))) tryCatch(download.file(paste0(B, u[[i]]), file.path(D, i), mode = "wb", quiet = TRUE), error = function(e) message(i, ": ", conditionMessage(e)))
print(data.table(file = list.files(D), mb = round(file.size(list.files(D, full.names = TRUE)) / 1e6, 2)))
