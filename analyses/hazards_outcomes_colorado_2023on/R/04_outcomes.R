# 04_outcomes.R -- school-level outcomes from CDE workbooks, joined to buildings.
#   absence rate, excused and unexcused absence (% of possible days), 2021-22 to 2025-26
#   chronic absenteeism (% of K-12 students), 2023-24 to 2025-26 (CDE's first school-level years)
#   CMAS mean scale score, ELA and math, grades 3-8, springs 2022-2026 (Spanish Language Arts is left out)
# CDE's site refuses scripted downloads, so the 12 workbooks are saved from a browser into CDE_DIR.
source(file.path(Sys.getenv("CO2_DIR", "."), "R", "00_config.R")); library(readxl)
num <- function(x) suppressWarnings(as.numeric(gsub("[ ,%]", "", x))); nh <- function(x) tolower(trimws(gsub("[*]", "", gsub("\\s+", " ", x))))
pad4 <- function(x) { v <- suppressWarnings(as.integer(x)); ifelse(is.na(v), NA_character_, formatC(v, width = 4, flag = "0")) }
rd <- function(f, sheet = 1) { r <- suppressMessages(as.data.table(read_excel(file.path(CDE_DIR, f), sheet = sheet, col_names = FALSE, col_types = "text", .name_repair = "minimal")))
  hi <- which(apply(r[1:40], 1, function(z) any(nh(z) == "school code")))[1]; h <- nh(unlist(r[hi])); h[is.na(h) | h == ""] <- "blank"; b <- r[-(1:hi)]; setnames(b, make.unique(h)); b }
col <- function(d, p) { j <- grep(p, names(d)); if (!length(j)) stop("no column ", p, " in ", paste(names(d), collapse = "|")); d[[j[1]]] }
att <- rbindlist(lapply(2022:2026, function(y) { d <- if (y == 2026) rd("attendance_workbook_2026.xlsx", "Truancy And Attendance Rates") else rd(sprintf("attendance_by_school_%d.xlsx", y))
  data.table(sy = y, cde_dist = pad4(d$`district code`), cde_sch = pad4(d$`school code`), school = d$`school name`, students = num(col(d, "student count$|students counted")), days_in_session = num(col(d, "days in session")),
             attended = num(col(d, "total days attended")), excused = num(col(d, "days excused")), unexcused = num(col(d, "days unexcused")), possible = num(col(d, "days possible"))) }))
att <- att[!is.na(cde_sch) & cde_sch != "0000" & possible > 0 & students >= 10]
att[, `:=`(absence = 100 * (1 - attended / possible), excused_pct = 100 * excused / possible, unexcused_pct = 100 * unexcused / possible)]
chr <- rbindlist(lapply(2024:2026, function(y) { d <- if (y == 2026) rd("attendance_workbook_2026.xlsx", "Chronic Absenteeism") else rd(sprintf("chronic_by_school_%d.xlsx", y))
  data.table(sy = y, cde_dist = pad4(d$`district code`), cde_sch = pad4(d$`school code`), k12 = num(col(d, "student count$")), chronic_n = num(col(d, "absent count")), rate = num(col(d, "absent rate"))) }))
chr <- chr[!is.na(cde_sch) & cde_sch != "0000"]; chr[, chronic := 100 * fifelse(is.na(chronic_n), rate, chronic_n / k12)]
p <- merge(att, chr[, .(sy, cde_dist, cde_sch, k12, chronic)], by = c("sy", "cde_dist", "cde_sch"), all.x = TRUE)
p <- p[absence > 0 & absence <= 60]   # exactly 0% all year means absences were not reported
p[, school_id := paste(cde_dist, cde_sch, sep = "-")]
stopifnot(!anyDuplicated(p, by = c("sy", "school_id")))
cm <- rbindlist(lapply(2022:2026, function(y) { d <- rd(sprintf("cmas_ela_math_school_%d.xlsx", y))
  d <- d[toupper(level) == "SCHOOL"]; x <- data.table(sy = y, cde_dist = pad4(d$`district code`), cde_sch = pad4(d$`school code`), content = tolower(col(d, "^content")), grade = col(d, "^grade|^test"), n = num(col(d, "valid scores")), mss = num(col(d, "^mean scale score$")))
  x[, `:=`(subject = fcase(grepl("math", content), "math", grepl("^english", content), "ela", default = NA_character_), g = suppressWarnings(as.integer(sub(".*?(\\d+)\\D*$", "\\1", grade))))]
  x[!is.na(subject) & grepl("\\d", grade) & g %in% 3:8 & !is.na(mss) & n > 0, .(sy, cde_dist, cde_sch, subject, grade = g, n, mss)] }))
cm <- cm[, if (.N == 1) .SD, by = .(sy, cde_dist, cde_sch, subject, grade)]; cm[, school_id := paste(cde_dist, cde_sch, sep = "-")]
b <- fread(file.path(DER_DIR, "school_buildings.csv"), colClasses = list(character = c("ncessch", "cde_dist", "cde_sch")))
cat("attendance school-years by year:\n"); print(p[, .(schools = .N, linked = sum(school_id %in% b$school_id), absence = weighted.mean(absence, possible), chronic = weighted.mean(chronic, k12, na.rm = TRUE), n_chronic = sum(!is.na(chronic))), by = sy])
print(cm[, .(rows = .N, schools = uniqueN(school_id), linked = uniqueN(school_id[school_id %in% b$school_id]), mss = weighted.mean(mss, n)), by = sy])
fwrite(p, file.path(DER_DIR, "panel_attendance.csv")); fwrite(cm, file.path(DER_DIR, "panel_cmas.csv"))
