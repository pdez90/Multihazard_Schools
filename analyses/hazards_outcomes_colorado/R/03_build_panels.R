# ============================================================
# 03_build_panels.R -- link schools to campuses and build the school-year outcome panels.
#
# Linking. CDE reports outcomes by CDE district code and CDE school code. CDE's facility files
# report campuses (buildings), which R/13e located by matching each campus to an NCES school
# (campus_locations.csv). The NCES school's state school ID in the Common Core of Data
# (seasch, "district code-school code") gives its CDE codes. Some campuses hold several
# schools: where the facility workbook lists a campus under several CDE school codes joined by
# "_" (for example "1921_1929_2195" or "N9725_9733"; the leading N is not part of the code) and
# one of them is the located school's code, the other listed schools are linked to that campus
# too, but only if the code belongs to a school in that district in the CCD and that school's
# name is in the campus name. The check is needed because the workbook's Campus Code column is
# out of step with the campus names on most rows without the N. A school linked to more than one
# campus keeps the campus with its own name (match distance <= 0.02 in R/13e), otherwise the
# largest (floor area). CRDC reports by NCES ID and links through the same table.
#
# Panels written to data/derived/:
#   panel_cmas.csv         school x subject (ELA, math) x grade (3-8) x spring, 2015-2019, 2021-2023:
#                          mean scale score and number of valid scores
#   panel_attendance.csv   school x school year, 2019-20 to 2022-23: absence rate (%)
#   panel_crdc.csv         school x school year, 2013-14, 2015-16, 2017-18, 2020-21:
#                          chronic absenteeism (% of enrolled students)
#   campus_buildings.csv   campus building features used as effect modifiers
# ============================================================
source(file.path(Sys.getenv("CO_DIR", "~/Downloads/hazards_outcomes_colorado"), "R", "00_config.R"))
suppressPackageStartupMessages(library(readxl))
log_file <- file.path(LOG_DIR, "03_build_panels.log"); unlink(log_file)
cde_dir <- file.path(RAW_DIR, "cde"); urb_dir <- file.path(RAW_DIR, "urban")
pad4 <- function(x) { v <- suppressWarnings(as.integer(x)); ifelse(is.na(v), trimws(as.character(x)), formatC(v, width = 4, flag = "0")) }

# ---------------- Campus building features ----------------
camp <- fread(file.path(HV_DIR, "campus_hvac_indicators.csv"), colClasses = list(character = "join_id"))
loc  <- fread(file.path(HV_DIR, "campus_locations.csv"), colClasses = list(character = c("join_id", "ncessch")))
fac  <- as.data.table(read_excel(FACILITY_XLSX, sheet = 1))
setnames(fac, c("District/BOCES Name", "Campus Code", "Campus Name", "Campus Area (SF)", "Campus FCI", "Campus Adequacy Index", "Year Constructed"),
         c("district_name", "campus_code", "campus_name", "area_sf", "fci", "adequacy_index", "year_built_fac"))
fac <- fac[, .(district_name = trimws(district_name), campus_name = trimws(campus_name), campus_code = as.character(campus_code),
               area_sf = suppressWarnings(as.numeric(area_sf)), year_built_fac = suppressWarnings(as.numeric(year_built_fac)),
               fci = suppressWarnings(as.numeric(fci)), adequacy_index = suppressWarnings(as.numeric(adequacy_index)))]
stopifnot(!anyDuplicated(fac, by = c("district_name", "campus_name")))

# Cooling equipment per square foot, from the HVAC inventory (definition in R/00_config.R)
hv <- as.data.table(read_excel(HVAC_XLSX, sheet = "result"))
hv <- hv[, .(district_name = trimws(`District/BOCES - District/BOCES Name`), campus_name = trimws(`Campus - Campus Name`),
             asset_year = `Asset - Year Constructed`, nm = `System - System Name`, cost = `System - Replacement Cost`)]
stopifnot(!anyNA(hv$cost))
has <- function(p, x) grepl(p, x, ignore.case = TRUE)
hv[, `:=`(computer = has(COOL_COMPUTER, nm), central = has(COOL_CENTRAL, nm), heat_only = has(COOL_NOT, nm),
          both = has(COOL_HEAT_AND_COOL, nm), room = has(COOL_ROOM, nm))]
hv[, `:=`(cooling = !computer & ((central & !heat_only) | both | room),
          cooling_strict = !computer & ((central & !heat_only) | room))]
hv_camp <- hv[, .(cooling_cost = sum(cost[cooling]), cooling_cost_strict = sum(cost[cooling_strict]),
                  asset_years = list(unique(asset_year))), by = .(district_name, campus_name)]
fwrite(hv[, .(systems = .N, replacement_cost = sum(cost)), by = .(counted_as_cooling = cooling, counted_strict = cooling_strict, system_name = nm)][order(-counted_as_cooling, -replacement_cost)],
       file.path(DERIVED_DIR, "hvac_system_names_cooling.csv"))
say(sprintf("HVAC systems counted as cooling: %d of %d; units whose name says both cooling and heat kept by the exception: %d",
            sum(hv$cooling), nrow(hv), sum(hv$cooling & !hv$cooling_strict)), log = log_file)
# Are the workbook's other columns in step with the campus names? Compare its year built with the
# years the HVAC inventory gives for the buildings on the campus of the same name.
stp <- merge(fac[!is.na(year_built_fac)], hv_camp, by = c("district_name", "campus_name"))
stp[, hit := mapply(function(a, b) a %in% b, year_built_fac, asset_years)]
say(sprintf("facility workbook check: year built agrees with the HVAC inventory for %.0f%% of %d campuses matched by name (Denver %.0f%%)",
            100 * mean(stp$hit), nrow(stp), 100 * stp[grepl("^Denver", district_name), mean(hit)]), log = log_file)
bld <- merge(camp[, .(join_id, district_name, campus_name, no_cooling, no_cooling_sens, evaporative, sci,
                      pct_past_age_life, campus_sqft, year_built, share_modeled)],
             loc[, .(district_name, campus_name, hazard_point = ncessch, match_distance, latitude, longitude)],
             by = c("district_name", "campus_name"))
bld <- merge(bld, fac[, !"year_built_fac"], by = c("district_name", "campus_name"), all.x = TRUE)
bld <- merge(bld, hv_camp[, !"asset_years"], by = c("district_name", "campus_name"), all.x = TRUE)
# No cooling equipment at all is under the cutoff whatever the area. Areas under 1,000 sq ft are
# placeholders (as in R/13d), so the cost per square foot is missing there.
little <- function(cost, sf) fifelse(cost == 0, 1L, as.integer(cost / fifelse(sf >= 1000, sf, NA_real_) < LITTLE_COOLING_USD_SQFT))
bld[, `:=`(little_cooling = little(cooling_cost, area_sf), little_cooling_strict = little(cooling_cost_strict, area_sf))]
stopifnot(!anyDuplicated(bld, by = c("district_name", "campus_name")))
if (file.exists(ELEV_CSV)) bld <- merge(bld, fread(ELEV_CSV, colClasses = list(character = "ncessch"))[, .(hazard_point = ncessch, elevation_m)],
                                        by = "hazard_point", all.x = TRUE)
bld[, campus_key := paste(district_name, campus_name, sep = " | ")]
say("located campuses with HVAC indicators: ", nrow(bld), " (facility FCI found for ", sum(!is.na(bld$fci)), ")", log = log_file)
# Binary modifiers. SCI and FCI are cost ratios where higher means worse condition; split at the
# median of located campuses. Older building: built before 1970.
say(sprintf("little or no cooling (under $%g of cooling equipment per sq ft): %d of %d located campuses, %d unknown; %d under the strict name rule",
            LITTLE_COOLING_USD_SQFT, sum(bld$little_cooling == 1, na.rm = TRUE), nrow(bld), sum(is.na(bld$little_cooling)),
            sum(bld$little_cooling_strict == 1, na.rm = TRUE)), log = log_file)
bld[, `:=`(sci_high = as.integer(sci > median(sci, na.rm = TRUE)),
           fci_high = as.integer(fci > median(fci, na.rm = TRUE)),
           built_pre1970 = as.integer(year_built < 1970))]
fwrite(bld, file.path(DERIVED_DIR, "campus_buildings.csv"))

# ---------------- School -> campus links ----------------
ccd <- rbindlist(lapply(list.files(urb_dir, "^ccd_directory_co_\\d{4}\\.csv$", full.names = TRUE), fread,
                        colClasses = list(character = c("ncessch", "seasch", "leaid", "state_leaid"))), fill = TRUE)
ccd <- ccd[!is.na(seasch) & nzchar(seasch)]
ccd[, `:=`(cde_dist = fifelse(grepl("-", seasch), sub("-.*", "", seasch), sub("^CO-", "", state_leaid)),
           cde_sch = sub(".*-", "", seasch))]
ccd[, `:=`(cde_dist = pad4(cde_dist), cde_sch = pad4(cde_sch))]
ccd <- ccd[order(-year)][, .SD[1], by = ncessch]                 # latest record per NCES school

# 1) the located school of each campus
lk <- merge(bld[, .(campus_key, campus_name, hazard_point, match_distance, campus_code, campus_sqft)],
            ccd[, .(hazard_point = ncessch, cde_dist, cde_sch)], by = "hazard_point")
lk[, how := "located school"]
# 2) other schools listed in a multi-school campus code that contains the located school's code
multi <- lk[grepl("_", campus_code)]
n_multi <- nrow(multi)
multi <- multi[, .(cde_sch_extra = pad4(sub("^N", "", trimws(strsplit(campus_code, "_")[[1]])))),
               by = .(campus_key, campus_name, hazard_point, campus_code, campus_sqft, cde_dist, cde_sch)]
multi[, in_step := any(cde_sch_extra == cde_sch), by = campus_key]
# the listed code's school name in the CCD, same district
multi <- merge(multi, ccd[order(-year)][, .(ccd_name = school_name[1]), by = .(cde_dist, cde_sch_extra = cde_sch)],
               by = c("cde_dist", "cde_sch_extra"), all.x = TRUE)
# words of a school's name other than its level or type
core <- function(x) lapply(strsplit(gsub("[^a-z0-9]+", " ", tolower(x)), " "), function(w) setdiff(w, c("", "school", "elementary",
  "middle", "high", "junior", "senior", "jr", "sr", "undivided", "charter", "campus", "the", "of", "and", "es", "ms", "hs", "k", "pk", "pre", "8", "12", "k8")))
multi[, name_ok := !is.na(ccd_name) & mapply(function(s, c) length(s) > 0 && all(s %in% c), core(ccd_name), core(campus_name))]
fwrite(multi[order(campus_key)], file.path(DERIVED_DIR, "check_multi_school_codes.csv"))
say(sprintf("campuses with a multi-school code: %d, of which %d list their located school's code; other schools listed there: %d, name in the campus name: %d (kept), not: %d (dropped)",
            n_multi, uniqueN(multi[in_step == TRUE, campus_key]), multi[in_step & cde_sch_extra != cde_sch, .N],
            multi[in_step & cde_sch_extra != cde_sch & name_ok, .N], multi[in_step & cde_sch_extra != cde_sch & !name_ok, .N]), log = log_file)
extra <- multi[in_step & name_ok & cde_sch_extra != cde_sch, .(campus_key, hazard_point, campus_sqft, match_distance = NA_real_, cde_dist, cde_sch = cde_sch_extra,
                                                              how = "multi-school campus code")]
links <- rbind(lk[, .(campus_key, hazard_point, campus_sqft, match_distance, cde_dist, cde_sch, how)], extra)
# one campus per school: the campus with the school's own name if there is one, otherwise the largest
links[, own_name := !is.na(match_distance) & match_distance <= 0.02]
n_largest_wrong <- links[order(cde_dist, cde_sch, -campus_sqft), .(w = any(own_name) && !own_name[1]), by = .(cde_dist, cde_sch)][, sum(w)]
say("schools whose largest linked campus is a different school's building (now linked to the campus with their name): ", n_largest_wrong, log = log_file)
links <- links[order(cde_dist, cde_sch, -own_name, -campus_sqft)][, .SD[1], by = .(cde_dist, cde_sch)]
links[, dps_no_ac := as.integer(cde_dist == "0880" & cde_sch %in% DPS_NO_AC)]
chk <- merge(links[dps_no_ac == 1], bld[, .(campus_key, little_cooling, no_cooling)], by = "campus_key")
say(sprintf("Denver schools listed without air conditioning: %d, linked to a campus %d; the inventory alone finds %d with little cooling and %d with no central cooling",
            length(DPS_NO_AC), nrow(chk), sum(chk$little_cooling == 1, na.rm = TRUE), sum(chk$no_cooling > 0, na.rm = TRUE)), log = log_file)
links[, school_id := paste(cde_dist, cde_sch, sep = "-")]
say("schools linked to a located campus: ", nrow(links), " (", sum(links$how == "located school"), " located directly, ",
    sum(links$how != "located school"), " through multi-school campus codes)", log = log_file)
fwrite(links, file.path(DERIVED_DIR, "school_campus_links.csv"))

# ---------------- Excel helpers ----------------
num <- function(x) suppressWarnings(as.numeric(gsub("[ ,%]", "", x)))
norm_h <- function(x) tolower(trimws(gsub("\\s+", " ", x)))
# Reads every sheet that has a "School Code" header row (and, if given, a column matching
# require_col) and stacks them: the 2016 CMAS workbook puts ELA and math on separate sheets.
read_table <- function(path, header_pattern = "^school code$", require_col = NULL) {
  out <- list(); used <- character()
  for (sh in excel_sheets(path)) {
    raw <- suppressMessages(as.data.table(read_excel(path, sheet = sh, col_names = FALSE, col_types = "text", .name_repair = "minimal")))
    if (!nrow(raw)) next
    hi <- which(apply(raw[seq_len(min(60, nrow(raw)))], 1, function(r) any(grepl(header_pattern, norm_h(r)))))
    if (!length(hi)) next
    hdr <- norm_h(unlist(raw[hi[1]]))
    hdr[is.na(hdr) | hdr == ""] <- paste0("blank", seq_len(sum(is.na(hdr) | hdr == "")))
    if (!is.null(require_col) && !any(grepl(require_col, hdr))) next
    body <- raw[-(seq_len(hi[1]))]
    setnames(body, make.unique(hdr))
    body <- body[rowSums(!is.na(body)) > 0]       # drop blank formatted rows
    out[[length(out) + 1]] <- body; used <- c(used, sh)
  }
  if (!length(out)) stop("no table with a 'School Code' column in ", basename(path))
  list(sheet = paste(used, collapse = " + "), data = rbindlist(out, fill = TRUE))
}
pick <- function(nms, patterns) {             # first column matching any pattern, in order
  for (p in patterns) { j <- grep(p, nms); if (length(j)) return(nms[j[1]]) }
  NA_character_
}

# ---------------- CMAS ----------------
cmas_files <- list.files(cde_dir, "^cmas_ela_math_school_\\d{4}\\.xlsx$", full.names = TRUE)
if (length(cmas_files) < length(CMAS_IDS)) stop("CMAS files missing in ", cde_dir, ": run R/01_download_outcomes.R")
cmas <- rbindlist(lapply(cmas_files, function(f) {
  yr <- as.integer(sub(".*_(\\d{4})\\.xlsx$", "\\1", f))
  t <- read_table(f, require_col = "^mean scale score$"); d <- t$data; nms <- names(d)
  cols <- c(level = pick(nms, "^level$"), dist = pick(nms, "^district code$"), sch = pick(nms, "^school code$"),
            subj = pick(nms, c("^content area$", "^content$", "^subject$")),
            grade = pick(nms, c("^grade$", "^test/grade$", "^test$")),
            n = pick(nms, c("^number of valid scores$", "^# of valid scores$", "valid scores")),
            mss = pick(nms, "^mean scale score$"))
  if (anyNA(cols)) stop("CMAS ", yr, ": columns not found: ", paste(names(cols)[is.na(cols)], collapse = ", "))
  x <- d[, ..cols]; setnames(x, names(cols))
  x <- x[toupper(trimws(level)) %in% c("SCHOOL", "SCH")]   # 2015 writes SCH
  x[, subject := fcase(grepl("^(ela|english)", tolower(subj)), "ela", grepl("^math", tolower(subj)), "math", default = NA_character_)]
  x[, grade_num := suppressWarnings(as.integer(sub(".*?(\\d{1,2})\\s*$", "\\1", trimws(grade))))]
  x[!grepl("\\d", grade), grade_num := NA_integer_]
  out <- x[!is.na(subject) & grade_num %in% 3:8,
           .(sy = yr, cde_dist = pad4(dist), cde_sch = pad4(sch), subject, grade = grade_num, n_valid = num(n), mss = num(mss))]
  say(sprintf("CMAS %d (sheet '%s'): %d school x subject x grade rows, mean scale score for %d", yr, t$sheet, nrow(out),
              sum(!is.na(out$mss))), log = log_file)
  out
}))
# a school-subject-grade should appear once a year
dup <- cmas[, .N, by = .(sy, cde_dist, cde_sch, subject, grade)][N > 1]
if (nrow(dup)) { say("CMAS duplicate rows dropped: ", nrow(dup), log = log_file); cmas <- cmas[!dup, on = .(sy, cde_dist, cde_sch, subject, grade)] }
cmas <- merge(cmas[!is.na(mss) & n_valid > 0], links[, .(cde_dist, cde_sch, school_id, campus_key, hazard_point)], by = c("cde_dist", "cde_sch"))
say("CMAS rows linked to a located campus with a score: ", nrow(cmas), " (", uniqueN(cmas$school_id), " schools)", log = log_file)
fwrite(cmas, file.path(DERIVED_DIR, "panel_cmas.csv"))

# ---------------- CDE attendance ----------------
att_files <- list.files(cde_dir, "^attendance_by_school_\\d{4}\\.xlsx$", full.names = TRUE)
if (length(att_files) < length(ATT_IDS)) stop("attendance files missing in ", cde_dir, ": run R/01_download_outcomes.R")
att <- rbindlist(lapply(att_files, function(f) {
  yr <- as.integer(sub(".*_(\\d{4})\\.xlsx$", "\\1", f))
  t <- read_table(f); d <- t$data; nms <- names(d)
  cols <- c(dist = pick(nms, "^district code$"), sch = pick(nms, "^school code$"),
            students = pick(nms, c("students counted", "^student count$")),
            attended = pick(nms, "^total days attended"), possible = pick(nms, "^total days possible"),
            days = pick(nms, "^total days in session"))
  if (anyNA(cols)) stop("attendance ", yr, ": columns not found: ", paste(names(cols)[is.na(cols)], collapse = ", "))
  x <- d[, ..cols]; setnames(x, names(cols))
  out <- x[!is.na(num(sch)), .(sy = yr, cde_dist = pad4(dist), cde_sch = pad4(sch), students = num(students),
                              days_in_session = num(days), attended = num(attended), possible = num(possible))]
  out[, absence_rate := 100 * (1 - attended / possible)]
  say(sprintf("attendance %d: %d schools", yr, nrow(out)), log = log_file)
  out
}))
# Days attended of 0, or equal to every possible day, mean absences were not reported, not a 100%
# or 0% absence rate (for example two elementary schools of 250-360 pupils with no absence in 4 years).
bad <- att[students >= 10 & possible > 0 & (attended == 0 | attended == possible)]
say("attendance rows with no or all possible days attended, dropped as not reported: ", nrow(bad), " (", uniqueN(bad[, .(cde_dist, cde_sch)]), " schools, statewide)", log = log_file)
att <- att[is.finite(absence_rate) & possible > 0 & students >= 10 & attended > 0 & attended < possible]
att <- merge(att, links[, .(cde_dist, cde_sch, school_id, campus_key, hazard_point)], by = c("cde_dist", "cde_sch"))
say("attendance school-years linked to a located campus: ", nrow(att), " (", uniqueN(att$school_id), " schools)", log = log_file)
fwrite(att, file.path(DERIVED_DIR, "panel_attendance.csv"))

# ---------------- CRDC chronic absenteeism ----------------
crdc <- rbindlist(lapply(CRDC_YEARS, function(y) {
  ca <- fread(file.path(urb_dir, sprintf("crdc_chronic-absenteeism_co_%d.csv", y)), colClasses = list(character = c("crdc_id", "ncessch", "leaid")))
  if ("homeless" %in% names(ca)) ca <- ca[is.na(homeless) | homeless == 99]
  ca <- ca[disability == 99 & lep == 99]
  en <- fread(file.path(urb_dir, sprintf("crdc_enrollment_co_%d.csv", y)), colClasses = list(character = c("crdc_id", "ncessch", "leaid")))
  en <- en[disability == 99 & lep == 99]
  x <- merge(ca[, .(crdc_id, chronic = students_chronically_absent)], en[, .(crdc_id, enrollment = enrollment_crdc)], by = "crdc_id")
  x <- x[grepl("^[0-9]+$", crdc_id)]                    # drops state-operated placeholder IDs (08SOP...)
  x[, `:=`(sy = y + 1L, ncessch = formatC(as.numeric(crdc_id), width = 12, flag = "0", format = "f", digits = 0))]
  x
}))
crdc <- crdc[chronic >= 0 & enrollment >= 10 & chronic <= enrollment]   # negative values are Urban missing codes
crdc[, chronic_pct := 100 * chronic / enrollment]
crdc <- merge(crdc, ccd[, .(ncessch, cde_dist, cde_sch)], by = "ncessch")
crdc <- merge(crdc, links[, .(cde_dist, cde_sch, school_id, campus_key, hazard_point)], by = c("cde_dist", "cde_sch"))
say("CRDC school-years linked to a located campus: ", nrow(crdc), " (", uniqueN(crdc$school_id), " schools); by year: ",
    paste(crdc[, .N, by = sy][order(sy), paste0(sy, "=", N)], collapse = " "), log = log_file)
fwrite(crdc, file.path(DERIVED_DIR, "panel_crdc.csv"))
