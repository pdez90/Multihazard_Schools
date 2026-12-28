# ============================================================
# 21b_replication_exam_dates.R -- REPLICATION, calendar ladder M7. Regents examination days (January and June 2012-2019), read from the date printed on the examination papers in the
# state's own archive (nysedregents.org): the papers of all subjects are downloaded one after another and their printed dates collected; a session runs from the first to the last
# printed date, except early-June single examinations, which are kept as separate days. Needs poppler's pdftotext. Output: output/replication_exam_dates.csv
# ============================================================
source(file.path(Sys.getenv("HA_DIR", "~/Downloads/hazards_attendance"), "R", "00_config.R")); suppressPackageStartupMessages(library(httr2)); D <- file.path(RAW_DIR, "replication", "regents"); dir.create(D, showWarnings = FALSE)
q <- function(u, path = NULL) tryCatch({ r <- request(u) |> req_user_agent("R httr2") |> req_timeout(90) |> req_retry(max_tries = 3) |> req_error(is_error = function(x) FALSE) |> req_perform(path = path); Sys.sleep(.3); if (resp_status(r) == 200) r else NULL }, error = function(e) NULL)
S <- c("hsela", "algebraone", "geometryre", "algebratwo", "GlobalHistoryGeography", "LivingEnvironment", "EarthScience", "Chemistry", "Physics", "USHistoryGov", "IntegratedAlgebra", "Geometry", "a2trig", "ComprehensiveEnglish")
L <- rbindlist(lapply(S, function(s) { f <- file.path(D, paste0("index_", s, ".html")); if (!file.exists(f)) { r <- q(paste0("https://www.nysedregents.org/", s, "/"), f); if (is.null(r)) { if (file.exists(f)) file.rename(f, paste0(f, ".failed")); return(NULL) } }; h <- paste(readLines(f, warn = FALSE), collapse = " "); l <- unique(gsub("href=|\"", "", regmatches(h, gregexpr("href=\"[^\"]+\\.pdf\"", h))[[1]])); l <- l[grepl("^(home/)?[16]1[2-9]/.*exam", l) & !grepl("lt|sp|ch|ko|ru|hc", sub(".*/", "", sub("examlt", "lt", l)))]; if (length(l)) data.table(subject = s, link = l, session = sub(".*?([16]1[2-9])/.*", "\\1", l)) }))
L <- L[, .SD[1], by = .(subject, session)]; L[, file := file.path(D, paste0(subject, "_", session, ".pdf"))]
for (i in which(!file.exists(L$file))) { p <- paste0(L$file[i], ".part"); if (!is.null(q(paste0("https://www.nysedregents.org/", L$subject[i], "/", L$link[i]), p))) file.rename(p, L$file[i]) }
MN <- "(January|June)"; pd <- function(f) { if (!file.exists(f)) return(NA_character_); t <- paste(suppressWarnings(system2("pdftotext", c("-l", "3", shQuote(f), "-"), stdout = TRUE, stderr = FALSE)), collapse = " "); m <- regmatches(t, regexpr(paste0("(Mon|Tues|Wednes|Thurs|Fri)day,?\\s+", MN, "\\s+[0-9]{1,2},?\\s+20[0-9]{2}"), t)); if (length(m)) m else NA_character_ }
L[, printed := vapply(file, pd, "")]; L[, date := as.IDate(as.Date(gsub("\\s+", " ", gsub(",", " ", sub("^[A-Za-z]+day,?\\s+", "", printed))), "%B %d %Y"))]; L[, ok := !is.na(date) & sprintf("%d%d", month(date), year(date) %% 100L) == session]; print(L[, .(papers = .N, read = sum(ok), dates = paste(format(sort(unique(date[ok])), "%d %b"), collapse = ", ")), by = session][order(substr(session, 2, 3), session)])
R <- L[ok == TRUE, .(session, date)][, `:=`(papers = .N), by = session]; R <- unique(R)[order(date)]; R[, spell := cumsum(c(1L, as.integer(diff(as.integer(date)) > 5L)))]
rg <- R[, { d <- seq(min(date), max(date), by = 1L); .(date = d[!wday(d) %in% c(1, 7)], papers_in_session = papers[1]) }, by = .(session, spell)]
E8 <- fread("year,subject,from,to,source
2012,ELA,2012-04-17,2012-04-19,NYSUT notice of the state memo December 2011
2012,mathematics,2012-04-25,2012-04-27,NYSUT notice of the state memo December 2011
2013,ELA,2013-04-16,2013-04-18,NYSED technical report 2013
2013,mathematics,2013-04-24,2013-04-26,NYSED technical report 2013
2014,ELA,2014-04-01,2014-04-03,NYSED technical report 2014
2014,mathematics,2014-04-30,2014-05-02,NYSED technical report 2014
2015,ELA,2015-04-14,2015-04-16,NYSED technical report 2015 (ERIC ED591459)
2015,mathematics,2015-04-22,2015-04-24,NYSED technical report 2015 (ERIC ED591459)
2016,ELA,2016-04-04,2016-04-07,NYSED technical report 2016
2016,mathematics,2016-04-13,2016-04-15,NYSED technical report 2016
2017,ELA,2017-03-28,2017-03-30,NYSED technical report 2017
2017,mathematics,2017-05-02,2017-05-04,NYSED technical report 2017
2018,ELA,2018-04-11,2018-04-13,NYSED technical report 2018 (ERIC ED601171)
2018,mathematics,2018-05-01,2018-05-03,NYSED technical report 2018 (ERIC ED601171)
2019,ELA,2019-04-02,2019-04-04,NYSED parent guide 2019 (paper tests)
2019,mathematics,2019-05-01,2019-05-03,NYSED parent guide 2019 (paper tests)")
TR <- c(tech2015.pdf = "https://files.eric.ed.gov/fulltext/ED591459.pdf", tech2016.pdf = "https://www.nysed.gov/sites/default/files/programs/state-assessment/3-8-technical-report-2016w.pdf")
for (k in names(TR)) { f <- file.path(D, k); if (!file.exists(f)) q(TR[[k]], f); t <- system2("pdftotext", c("-layout", shQuote(f), "-"), stdout = TRUE); i <- grep("testing window|test window", t)[1:2]; i <- i[!is.na(i)]; cat(k, trimws(t[sort(unique(c(i, i + 1, i + 2)))]), sep = "\n") }
e8 <- E8[, .(date = seq(as.IDate(from), as.IDate(to), by = 1L)), by = .(year, subject, source)]; o <- rbind(rg[, .(exam = "Regents", date, source = "date printed on the examination papers, nysedregents.org")], e8[, .(exam = paste("grades 3-8", subject), date, source)]); fwrite(o[order(date)], file.path(OUT_DIR, "replication_exam_dates.csv")); print(o[, .N, by = .(exam, y = year(date), m = month(date))][order(exam, y, m)], nrows = 80)
